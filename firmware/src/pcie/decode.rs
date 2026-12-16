use alloc::{
    collections::{btree_map::BTreeMap, vec_deque::VecDeque},
    vec::Vec,
};
use itertools::Itertools as _;

use crate::pcie::{RawSnifferRecord, descriptors::Descriptor};

#[derive(Debug)]
pub struct Tlp {
    pub time: u64,
    pub desc: Descriptor,
    pub payload: Vec<u8>,
}

fn filter_data(data: impl IntoIterator<Item = u8>, mask: u32) -> impl Iterator<Item = u8> {
    data.into_iter()
        .enumerate()
        .filter_map(move |(i, b)| if mask & (1 << i) == 0 { None } else { Some(b) })
}

fn dw_mask(keep: u8) -> u32 {
    (if keep & 1 != 0 { 0xf } else { 0x0 })
        | (if keep & 2 != 0 { 0xf0 } else { 0x0 })
        | (if keep & 4 != 0 { 0xf00 } else { 0x0 })
        | (if keep & 8 != 0 { 0xf000 } else { 0x0 })
}

impl Tlp {
    pub fn decode_stream(
        pkts: impl IntoIterator<Item = RawSnifferRecord>,
    ) -> impl Iterator<Item = Self> {
        pkts.into_iter().batching(|it| {
            let start = it.next()?;

            let desc = Descriptor::from_start_packet(&start);
            let mut payload = Vec::new();

            // For completions, the first fragment contains the first DW.
            let mask = match &desc {
                Descriptor::RC(_) | Descriptor::CC(_) => 0xf000,
                Descriptor::CQ(_) | Descriptor::RQ(_) => 0x0000,
            };
            payload.extend(filter_data(start.data, mask));

            // Add following data fragments.
            let mut frag = start.clone();
            while !frag.last_kind_keep.last() {
                frag = it.next()?;
                assert_eq!(
                    frag.last_kind_keep.kind().get(),
                    start.last_kind_keep.kind().get()
                );
                // Only apply DW-level masks here. First/last BE is handled later.
                let mask = dw_mask(frag.last_kind_keep.keep().get());
                if !frag.last_kind_keep.last() {
                    assert_eq!(mask, 0xffff);
                }
                payload.extend(filter_data(frag.data, mask));
            }

            Some(Tlp {
                time: start.timestamp(),
                desc,
                payload,
            })
        })
    }
}

fn calc_start_skip(first_be: u8) -> usize {
    // Zero-length write
    if first_be == 0 {
        return 0;
    }

    let mut skip = 0;
    for i in 0..4 {
        if first_be & (1 << i) == 0 {
            skip += 1;
        } else {
            break;
        }
    }

    skip
}

fn calc_end_skip(last_be: u8) -> usize {
    // Zero- or one-DW write
    if last_be == 0 {
        return 0;
    }

    let mut skip = 0;
    for i in (0..4).into_iter().rev() {
        if last_be & (1 << i) == 0 {
            skip += 1;
        } else {
            break;
        }
    }

    skip
}

fn trim_first_last_be(first_be: u8, last_be: u8, dword_count: u16, payload: &mut Vec<u8>) {
    // Zero-length write
    if first_be == 0 {
        assert_eq!(last_be, 0);
        assert_eq!(dword_count, 1);
        payload.clear();
        return;
    }

    // Trim start
    let mut remove_idx = 0;
    for i in 0..4 {
        if first_be & (1 << i) == 0 {
            payload.remove(remove_idx);
        } else {
            remove_idx += 1;
        }
    }

    // Trim end
    if last_be == 0 {
        assert_eq!(dword_count, 1);
    } else {
        let mut remove_idx = payload.len() - 1;
        for i in (0..4).into_iter().rev() {
            if last_be & (1 << i) == 0 {
                payload.remove(remove_idx);
            }
            remove_idx -= 1;
        }
    }
}

#[derive(Debug)]
pub struct BarWriteOperation {
    pub time: u64,
    pub address: u64,
    pub address_in_bar: u64,
    pub requester: u16,
    pub tag: u8,
    pub function: u8,
    pub bar: u8,
    pub payload: Vec<u8>,
}

impl BarWriteOperation {
    fn from(tlp: Tlp) -> Self {
        let Descriptor::CQ(cq) = tlp.desc else {
            panic!("Wrong TLP type");
        };
        assert_eq!(cq.a.address_type.get(), 0);
        assert_eq!(cq.b.req_type.get(), 1);
        assert!(!cq.user.discontinue);

        let addr_dw = cq.a.address_dw.get() << 2;
        let address = addr_dw + calc_start_skip(cq.user.first_be.get()) as u64;
        let dword_count = cq.b.dword_count.get();

        let mut payload = tlp.payload;
        assert_eq!(payload.len(), dword_count as usize * 4);
        trim_first_last_be(
            cq.user.first_be.get(),
            cq.user.last_be.get(),
            dword_count,
            &mut payload,
        );

        Self {
            time: tlp.time,
            address,
            address_in_bar: address & ((1 << cq.c.bar_aperture.get()) - 1),
            requester: cq.b.requester.get(),
            tag: cq.c.tag.get(),
            function: cq.c.function.get(),
            bar: cq.c.bar.get(),
            payload,
        }
    }
}

#[derive(Debug)]
pub struct BarReadOperation {
    pub req_time: u64,
    pub rsp_time: u64,
    pub address: u64,
    pub address_in_bar: u64,
    pub requester: u16,
    pub tag: u8,
    pub function: u8,
    pub bar: u8,
    pub payload: Vec<u8>,
}

impl BarReadOperation {
    fn from(request: Tlp, response: Tlp) -> Self {
        let Descriptor::CQ(cq) = request.desc else {
            panic!("Wrong TLP type");
        };
        assert_eq!(cq.a.address_type.get(), 0);
        assert_eq!(cq.b.req_type.get(), 0);
        assert!(!cq.user.discontinue);
        assert!(request.payload.is_empty());

        let addr_dw = cq.a.address_dw.get() << 2;
        let address = addr_dw + calc_start_skip(cq.user.first_be.get()) as u64;
        let dword_count = cq.b.dword_count.get();

        let Descriptor::CC(cc) = response.desc else {
            panic!("Wrong response TLP type");
        };
        assert_eq!(cq.a.address_type.get(), cc.a.address_type.get());
        assert_eq!(cq.b.dword_count.get(), cc.b.dword_count.get()); // No multi-completion support yet
        assert_eq!(cc.b.status.get(), 0);
        assert!(!cc.b.poisoned);
        assert_eq!(cq.b.requester.get(), cc.b.requester.get());
        assert_eq!(cq.c.tag.get(), cc.c.tag.get());
        assert_eq!(cq.c.function.get(), cc.c.completer_func.get());

        let mut payload = response.payload;
        assert_eq!(payload.len(), dword_count as usize * 4);
        trim_first_last_be(
            cq.user.first_be.get(),
            cq.user.last_be.get(),
            dword_count,
            &mut payload,
        );

        assert_eq!(cc.a.lower_addr.get(), (address & 0x7f) as u8);
        assert_eq!(cc.a.byte_count.get() as usize, payload.len());

        Self {
            req_time: request.time,
            rsp_time: response.time,
            address,
            address_in_bar: address & ((1 << cq.c.bar_aperture.get()) - 1),
            requester: cq.b.requester.get(),
            tag: cq.c.tag.get(),
            function: cq.c.function.get(),
            bar: cq.c.bar.get(),
            payload,
        }
    }
}

#[derive(Debug)]
pub struct DmaWriteOperation {
    pub time: u64,
    pub address: u64,
    pub tag: u8,
    pub function: u8,
    pub payload: Vec<u8>,
}

impl DmaWriteOperation {
    fn from(tlp: Tlp) -> Self {
        let Descriptor::RQ(rq) = tlp.desc else {
            panic!("Wrong TLP type");
        };
        assert_eq!(rq.a.address_type.get(), 0);
        assert_eq!(rq.b.req_type.get(), 1);
        assert!(!rq.user.discontinue);

        let addr_dw = rq.a.address_dw.get() << 2;
        let address = addr_dw + calc_start_skip(rq.user.first_be.get()) as u64;
        let dword_count = rq.b.dword_count.get();

        let mut payload = tlp.payload;
        assert_eq!(payload.len(), dword_count as usize * 4);
        trim_first_last_be(
            rq.user.first_be.get(),
            rq.user.last_be.get(),
            dword_count,
            &mut payload,
        );

        Self {
            time: tlp.time,
            address,
            tag: rq.c.tag.get(),
            function: rq.b.requester.get() as u8,
            payload,
        }
    }
}

#[derive(Debug)]
pub struct DmaReadOperation {
    pub req_time: u64,
    pub rsp_time: u64,
    pub address: u64,
    pub completer: u16,
    pub tag: u8,
    pub function: u8,
    pub payload: Vec<u8>,
}

impl DmaReadOperation {
    fn from(request: Tlp, responses: impl IntoIterator<Item = Tlp>) -> Self {
        let Descriptor::RQ(rq) = request.desc else {
            panic!("Wrong TLP type");
        };
        assert_eq!(rq.a.address_type.get(), 0);
        assert_eq!(rq.b.req_type.get(), 0);
        assert!(!rq.user.discontinue);
        assert!(request.payload.is_empty());

        let addr_dw = rq.a.address_dw.get() << 2;
        let start_skip = calc_start_skip(rq.user.first_be.get());
        let address = addr_dw + start_skip as u64;
        let dword_count = rq.b.dword_count.get();

        let mut payload = Vec::new();
        let expected_bytes = 4 * (dword_count as usize)
            - calc_start_skip(rq.user.first_be.get())
            - calc_end_skip(rq.user.last_be.get());
        let mut is_completed = false;
        let mut completer = None;
        let mut rsp_time = None;
        for response in responses {
            let Descriptor::RC(rc) = response.desc else {
                panic!("Wrong response TLP type");
            };
            let base = match rsp_time {
                Some(_) => addr_dw,
                None => address,
            };
            assert_eq!(
                rc.a.lower_addr.get(),
                (base + payload.len() as u64) as u16 & 0xfff
            );
            assert_eq!(rc.a.error_code.get(), 0);
            let existing_len = match rsp_time {
                Some(_) => payload.len() - start_skip,
                None => 0,
            };
            assert_eq!(
                rc.a.byte_count.get() as usize,
                expected_bytes - existing_len
            );
            assert!(!is_completed);
            is_completed = rc.a.request_completed;
            assert_eq!(response.payload.len(), rc.b.dword_count.get() as usize * 4);
            assert!(!rc.user.discontinue);
            assert_eq!(rc.b.status.get(), 0);
            assert!(!rc.b.poisoned);
            if let Some(prev_completer) = completer.replace(rc.c.completer.get()) {
                assert_eq!(prev_completer, rc.c.completer.get());
            }
            assert_eq!(rq.c.tag.get(), rc.c.tag.get());
            assert_eq!(rq.b.requester.get() & 0xff, rc.b.requester.get() & 0xff);

            rsp_time.get_or_insert(response.time);
            payload.extend(response.payload);
        }
        assert!(is_completed);

        assert_eq!(payload.len(), dword_count as usize * 4);
        trim_first_last_be(
            rq.user.first_be.get(),
            rq.user.last_be.get(),
            dword_count,
            &mut payload,
        );

        Self {
            req_time: request.time,
            rsp_time: rsp_time.unwrap(),
            address,
            completer: completer.unwrap(),
            tag: rq.c.tag.get(),
            function: rq.b.requester.get() as u8,
            payload,
        }
    }
}

#[derive(Debug)]
pub enum Operation {
    BarRead(BarReadOperation),
    BarWrite(BarWriteOperation),
    DmaRead(DmaReadOperation),
    DmaWrite(DmaWriteOperation),
    Other(Tlp),
}

impl Operation {
    pub fn decode(iter: impl IntoIterator<Item = RawSnifferRecord>) -> Vec<Operation> {
        let mut tlps = Vec::from_iter(Tlp::decode_stream(iter));
        tlps.sort_by_key(|f| f.time);

        let mut bar_reads = Vec::new();
        let mut dma_reads = Vec::new();

        let mut bar_completions: BTreeMap<_, VecDeque<_>> = BTreeMap::new();
        let mut dma_completions: BTreeMap<_, VecDeque<_>> = BTreeMap::new();

        let mut operations = Vec::new();
        for tlp in tlps {
            match &tlp.desc {
                Descriptor::CQ(cq) => {
                    assert!(cq.user.sop);
                    let tag = cq.c.tag.get();
                    let func = cq.c.function.get();
                    if cq.b.req_type.get() == 0 {
                        bar_reads.push((tlp, tag, func));
                    } else if cq.b.req_type.get() == 1 {
                        operations.push(Operation::BarWrite(BarWriteOperation::from(tlp)))
                    } else {
                        operations.push(Operation::Other(tlp));
                    }
                }
                Descriptor::CC(cc) => {
                    let tag = cc.c.tag.get();
                    let func = cc.c.completer_func.get();
                    bar_completions
                        .entry((tag, func))
                        .or_default()
                        .push_back(tlp);
                }
                Descriptor::RQ(rq) => {
                    let tag = rq.c.tag.get();
                    let func = rq.b.requester.get() as u8;
                    if rq.b.req_type.get() == 0 {
                        dma_reads.push((tlp, tag, func));
                    } else if rq.b.req_type.get() == 1 {
                        operations.push(Operation::DmaWrite(DmaWriteOperation::from(tlp)))
                    } else {
                        operations.push(Operation::Other(tlp));
                    }
                }
                Descriptor::RC(rc) => {
                    let tag = rc.c.tag.get();
                    let func = rc.b.requester.get() as u8;
                    let complete = rc.a.request_completed;
                    dma_completions
                        .entry((tag, func))
                        .or_default()
                        .push_back((tlp, complete));
                }
            }
        }

        for (req, tag, func) in bar_reads {
            let all_rsps = bar_completions.get_mut(&(tag, func)).unwrap();
            operations.push(Operation::BarRead(BarReadOperation::from(
                req,
                all_rsps.pop_front().unwrap(),
            )));
        }
        for (req, tag, func) in dma_reads {
            let all_rsps = dma_completions.get_mut(&(tag, func)).unwrap();
            let my_rsps = all_rsps
                .extract_if(.., |_| true)
                .take_while_inclusive(|(_, complete)| !*complete)
                .map(|(tlp, _)| tlp);
            operations.push(Operation::DmaRead(DmaReadOperation::from(req, my_rsps)));
        }

        operations.sort_by_key(|op| match op {
            Operation::BarRead(op) => op.req_time,
            Operation::BarWrite(op) => op.time,
            Operation::DmaRead(op) => op.req_time,
            Operation::DmaWrite(op) => op.time,
            Operation::Other(op) => op.time,
        });

        operations
    }

    pub fn timestamp(&self) -> u64 {
        match self {
            Operation::BarRead(op) => op.req_time,
            Operation::BarWrite(op) => op.time,
            Operation::DmaRead(op) => op.req_time,
            Operation::DmaWrite(op) => op.time,
            Operation::Other(op) => op.time,
        }
    }

    pub fn payload(&self) -> &[u8] {
        match self {
            Operation::BarRead(op) => &op.payload,
            Operation::BarWrite(op) => &op.payload,
            Operation::DmaRead(op) => &op.payload,
            Operation::DmaWrite(op) => &op.payload,
            Operation::Other(op) => &op.payload,
        }
    }
}

pub trait PayloadExt {
    fn u8(&self) -> u8;
    fn u16(&self) -> u16;
    fn u32(&self) -> u32;
}

impl PayloadExt for [u8] {
    fn u8(&self) -> u8 {
        assert_eq!(self.len(), 1);
        self[0]
    }

    fn u16(&self) -> u16 {
        u16::from_le_bytes(self.try_into().unwrap())
    }

    fn u32(&self) -> u32 {
        u32::from_le_bytes(self.try_into().unwrap())
    }
}

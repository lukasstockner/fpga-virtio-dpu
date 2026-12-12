use core::pin::Pin;

use alloc::boxed::Box;
use dpu_fw::pcie::RawSnifferRecord;
use dpu_pac::Dpu0;
use futures::Stream;

const SNIFF_BUFFER_SIZE: usize = 1 << 20;

pub struct Sniffer<'a> {
    dpu: &'a Dpu0,
    #[allow(unused)]
    data: Pin<Box<[RawSnifferRecord; SNIFF_BUFFER_SIZE]>>,
    read: *const RawSnifferRecord,
    write: *const RawSnifferRecord,
    enabled: bool,
}

impl<'a> Sniffer<'a> {
    pub fn new(dpu: &'a Dpu0) -> Sniffer<'a> {
        let data: Pin<Box<[RawSnifferRecord; SNIFF_BUFFER_SIZE]>> =
            Pin::new(unsafe { Box::new_zeroed().assume_init() });
        let range = data.as_ptr_range();
        dpu.sniffer_end()
            .write(|w| unsafe { w.bits(range.end as u32) });
        dpu.sniffer_start()
            .write(|w| unsafe { w.bits(range.start as u32) });
        Sniffer {
            data,
            dpu,
            read: range.start,
            write: range.start,
            enabled: false,
        }
    }

    fn enable(&mut self) {
        if !self.enabled {
            self.read = unsafe { self.data.as_ptr_range().end.sub(1) };
            self.write = self.data.as_ptr_range().start;
            self.dpu
                .sniffer_read()
                .write(|w| unsafe { w.bits(self.read as u32) });
            self.dpu.control().modify(|_, w| w.sniffer().set_bit());
            self.enabled = true;
        }
    }

    fn disable(&mut self) {
        if self.enabled {
            self.dpu.control().modify(|_, w| w.sniffer().clear_bit());
            self.enabled = false;
        }
    }

    pub async fn get(&mut self) -> RawSnifferRecord {
        // Compute next read position
        self.read = match unsafe { self.read.add(1) } {
            i if i == self.data.as_ptr_range().end => self.data.as_ptr_range().start,
            i => i,
        };
        // If the ring is empty, wait for it to fill up
        while self.write == self.read {
            embassy_futures::yield_now().await;
            let ptr = self.dpu.status_sniffer0().read().ring_write().bits();
            // Align down in case we're in the middle of a write
            let ofs = self.data.as_ptr_range().start as u32;
            let size = size_of::<RawSnifferRecord>() as u32;
            let ptr = (ptr - ofs) / size * size + ofs;
            self.write = ptr as *const RawSnifferRecord;
        }
        // Pop packet
        let pkt = unsafe { core::ptr::read_volatile(self.read) };
        self.dpu
            .sniffer_read()
            .write(|w| unsafe { w.bits(self.read as u32) });
        pkt
    }

    pub fn as_stream(&mut self) -> impl Stream<Item = RawSnifferRecord> {
        futures::stream::unfold(self, |me| async { Some((me.get().await, me)) })
    }
}

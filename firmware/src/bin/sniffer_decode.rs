#![feature(debug_closure_helpers)]
use dpu_fw::pcie::decode::{Operation, PayloadExt};

use log::{info, warn};
use std::fmt::Debug;

#[bitpiece::bitpiece(16, all)]
struct VirtDescriptorFlags {
    next: bool,
    write: bool,
    indirect: bool,
    pad0: bitpiece::B4,
    avail: bool,
    pad1: bitpiece::B7,
    used: bool,
}

impl Debug for VirtDescriptorFlagsFields {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("VirtDescriptorFlagsFields")
            .field("next", &self.next)
            .field("write", &self.write)
            .field("indirect", &self.indirect)
            .field("avail", &self.avail)
            .field("used", &self.used)
            .finish()
    }
}

#[repr(C)]
struct VirtDescriptor {
    addr: u64,
    len: u32,
    id: u16,
    flags: VirtDescriptorFlags,
}

impl VirtDescriptor {
    fn from_bytes(value: &[u8]) -> Self {
        VirtDescriptor {
            addr: u64::from_le_bytes(value[0..8].try_into().unwrap()),
            len: u32::from_le_bytes(value[8..12].try_into().unwrap()),
            id: u16::from_le_bytes(value[12..14].try_into().unwrap()),
            flags: VirtDescriptorFlags::from_bits(u16::from_le_bytes(
                value[14..16].try_into().unwrap(),
            )),
        }
    }
}

impl Debug for VirtDescriptor {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("VirtDescriptor")
            .field_with("addr", |w| write!(w, "{:016x}", &self.addr))
            .field("len", &self.len)
            .field("id", &self.id)
            .field("flags", &self.flags.to_fields())
            .finish()
    }
}

fn virtio_config_info(payload: &[u8], addr: u64) -> String {
    match addr {
        0 => format!("selected device features: {}", payload.u32()),
        4 => format!("device features: {:08x}", payload.u32()),
        8 => format!("selected driver features: {}", payload.u32()),
        12 => format!("driver features: {:08x}", payload.u32()),
        16 => format!("common MSI-X: {:04x}", payload.u16()),
        18 => format!("queue count: {}", payload.u16()),
        20 => format!("device status: {:08b}", payload.u8()),
        21 => format!("config generation: {:08b}", payload.u8()),
        22 => format!("selected queue: {}", payload.u16()),
        24 => format!("queue size: {}", payload.u16()),
        26 => format!("queue MSI-X: {:04x}", payload.u16()),
        28 => format!("queue enable: {}", payload.u16()),
        30 => format!("queue notify offset: {}", payload.u16()),
        32 => format!("queue desc lower: {:08x}", payload.u32()),
        36 => format!("queue desc upper: {:08x}", payload.u32()),
        40 => format!("queue driver lower: {:08x}", payload.u32()),
        44 => format!("queue driver upper: {:08x}", payload.u32()),
        48 => format!("queue device lower: {:08x}", payload.u32()),
        52 => format!("queue device upper: {:08x}", payload.u32()),
        idx if (0x3000..0x4000).contains(&idx) => {
            format!("Config Space {:03x}: {:?}", idx - 0x3000, payload)
        }
        other => format!("unknown field {other}: {:?}", payload),
    }
}

pub fn decode_op(op: &Operation) {
    match &op {
        Operation::BarWrite(op) if op.bar == 2 && op.address_in_bar & 0x3fff == 0x1000 => {
            info!(
                "{:012}  Kick Func{} Queue{}",
                op.time,
                op.function,
                op.payload.u16()
            );
        }
        Operation::DmaWrite(op) if op.tag == 4 => {
            info!(
                "{:012}  MSI-X Func{} Vec{}",
                op.time,
                op.function,
                op.payload.u32()
            );
        }
        Operation::DmaWrite(op) if op.tag == 3 => {
            info!(
                "{:012}  UsedDesc Func{} {:016x}: {:?}",
                op.time,
                op.function,
                op.address,
                VirtDescriptor::from_bytes(&op.payload)
            );
        }
        Operation::DmaWrite(op) if op.tag == 5 => {
            info!(
                "{:012}  Write Func{} {:016x}: Bytes {}: {}",
                op.time,
                op.function,
                op.address,
                op.payload.len(),
                op.payload
                    .iter()
                    .map(|b| format!("{:02x}", b))
                    .collect::<String>()
            );
        }
        Operation::DmaRead(op) if op.tag == 1 => {
            info!(
                "{:012}  ReadDesc Func{} {:016x}: {:?}",
                op.req_time,
                op.function,
                op.address,
                VirtDescriptor::from_bytes(&op.payload)
            );
        }
        Operation::DmaRead(op) if op.tag >= 16 => {
            info!(
                "{:012}  Fetch Func{} {:016x}: Tag{} Bytes {}: {}",
                op.req_time,
                op.function,
                op.address,
                op.tag,
                op.payload.len(),
                op.payload
                    .iter()
                    .map(|b| format!("{:02x}", b))
                    .collect::<String>()
            );
        }
        Operation::BarRead(op) if op.bar == 2 => {
            info!(
                "{:012}  Query Func{} {}",
                op.req_time,
                op.function,
                virtio_config_info(&op.payload, op.address_in_bar)
            );
        }
        Operation::BarRead(read) if read.bar == 1 => info!(
            "{:012}  Interrupt Cfg Read Func{}",
            read.req_time, read.function
        ),
        Operation::BarWrite(op) if op.bar == 2 => {
            info!(
                "{:012}  Set Func{} {}",
                op.time,
                op.function,
                virtio_config_info(&op.payload, op.address_in_bar)
            );
        }
        Operation::BarWrite(op) if op.bar == 1 => {
            info!("{:012}  Interrupt Cfg Write Func{}", op.time, op.function)
        }
        op => warn!("Missing decode for {op:?}"),
    }
}

struct PrintlnLogger;
impl log::Log for PrintlnLogger {
    fn enabled(&self, _metadata: &log::Metadata) -> bool {
        true
    }

    fn log(&self, record: &log::Record) {
        println!("{} - {}", record.level(), record.args());
    }

    fn flush(&self) {}
}

pub fn main() {
    log::set_logger(&PrintlnLogger).unwrap();
    log::set_max_level(log::LevelFilter::Debug);

    let file = std::fs::read(std::env::args().nth(1).unwrap()).unwrap();
    let pkts = file
        .as_chunks::<36>()
        .0
        .iter()
        .map(|p| unsafe { core::mem::transmute(*p) });
    Operation::decode(pkts).iter().for_each(decode_op);
}

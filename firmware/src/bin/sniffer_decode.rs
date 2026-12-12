use dpu_fw::pcie::decode::Operation;

use log::{info, warn};
use std::fmt::Debug;

#[bitpiece::bitpiece(16, all)]
#[derive(Debug)]
struct VirtDescriptorFlags {
    next: bool,
    write: bool,
    indirect: bool,
    pad0: bitpiece::B4,
    avail: bool,
    pad1: bitpiece::B7,
    used: bool,
}

#[repr(C)]
#[derive(Debug)]
struct VirtDescriptor {
    addr: u64,
    len: u32,
    id: u16,
    flags: VirtDescriptorFlagsFields,
}

impl VirtDescriptor {
    fn from_bytes(value: &[u8]) -> Self {
        VirtDescriptor {
            addr: u64::from_le_bytes(value[0..8].try_into().unwrap()),
            len: u32::from_le_bytes(value[8..12].try_into().unwrap()),
            id: u16::from_le_bytes(value[12..14].try_into().unwrap()),
            flags: VirtDescriptorFlags::from_bits(u16::from_le_bytes(
                value[14..16].try_into().unwrap(),
            ))
            .to_fields(),
        }
    }
}

pub fn decode_op(op: Operation) {
    match op {
        Operation::BarWrite(op) if op.bar == 2 && op.address_in_bar & 0x3fff == 0x1000 => {
            info!(
                "{:012}  Kick Func{} Queue{}",
                op.time,
                op.function,
                u16::from_le_bytes(op.payload.try_into().unwrap())
            );
        }
        Operation::DmaWrite(op) if op.tag == 4 => {
            info!(
                "{:012}  MSI-X Func{} Vec{}",
                op.time,
                op.function,
                u32::from_le_bytes(op.payload.try_into().unwrap())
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
    Operation::decode(pkts).into_iter().for_each(decode_op);
}

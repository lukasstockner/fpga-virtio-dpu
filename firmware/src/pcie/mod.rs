pub mod decode;
pub mod descriptors;
pub mod raw_bits;

#[bitpiece::bitpiece(8, all)]
#[derive(Debug)]
pub struct Info {
    pub keep: bitpiece::B4,
    pub kind: bitpiece::B3,
    pub last: bool,
}

#[repr(C, align(4))]
#[derive(Clone)]
pub struct RawSnifferRecord {
    pub data: [u8; 16],
    pub time_lo: u32,
    pub time_hi: u16,
    pub user: [u8; 13],
    pub last_kind_keep: Info,
}

impl RawSnifferRecord {
    pub fn timestamp(&self) -> u64 {
        ((self.time_hi as u64) << 32) | (self.time_lo as u64)
    }
}

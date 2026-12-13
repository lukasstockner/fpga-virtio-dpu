#![no_std]
#![feature(vec_deque_extract_if)]

use core::fmt::LowerHex;
extern crate alloc;

pub mod pcie;

pub struct HexDump<'a, T>(pub &'a [T], pub usize);
impl<'a, T: LowerHex> core::fmt::Display for HexDump<'a, T> {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        let chunk_size = 16 / self.1;
        for (i, chunk) in self.0.chunks(chunk_size).enumerate() {
            write!(f, "{:04x}  ", chunk_size * i)?;
            for word in chunk {
                write!(f, " {word:0pad$x}", pad = 2 * self.1)?;
            }
            writeln!(f)?;
        }
        Ok(())
    }
}

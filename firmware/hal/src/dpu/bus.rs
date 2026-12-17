unsafe extern "C" {
    static mut _dpu0_START: u32;
    static mut _dpu0_END: u32;
}

pub const GTY_DRP_OFFSET: usize = 0x0000;
pub const GTY_DRP_STRIDE: usize = 0x0400;

pub const PCIE_DRP_OFFSET: usize = 0x4000;

pub const DPU_OFFSET: usize = 0x4400;

pub const FUNCTION_OFFSET: usize = 0x5000;
pub const FUNCTION_STRIDE: usize = 0x0010;

pub const DEVICE_CONFIG_OFFSET: usize = 0x6000;
pub const DEVICE_CONFIG_STRIDE: usize = 0x0020;

pub const DMA_DEVICE_OFFSET: usize = 0x8000;

pub struct MemMap<const N: usize> {
    base: *mut u32,
}

impl<const N: usize> MemMap<N> {
    pub(crate) fn new(offset: usize) -> Self {
        let base = unsafe { (&raw mut _dpu0_START).add(offset) };
        assert!(unsafe { base.add(N) } <= (&raw mut _dpu0_END));
        Self { base }
    }

    pub fn get32(&self, ofs: usize) -> u32 {
        assert!(ofs < 4 * N);
        unsafe {
            core::ptr::read_volatile(self.base.add(ofs.div_exact(4).expect("Must be aligned")))
        }
    }

    pub fn get16(&self, ofs: usize) -> u16 {
        assert!(ofs < 4 * N);
        unsafe {
            core::ptr::read_volatile(
                (self.base as *mut u16).add(ofs.div_exact(2).expect("Must be aligned")),
            )
        }
    }

    pub fn get8(&self, ofs: usize) -> u8 {
        assert!(ofs < 4 * N);
        unsafe { core::ptr::read_volatile((self.base as *mut u8).add(ofs)) }
    }

    pub fn set32(&mut self, ofs: usize, val: u32) {
        assert!(ofs < 4 * N);
        unsafe {
            core::ptr::write_volatile(
                self.base.add(ofs.div_exact(4).expect("Must be aligned")),
                val,
            )
        }
    }

    pub fn set16(&mut self, ofs: usize, val: u16) {
        assert!(ofs < 4 * N);
        unsafe {
            core::ptr::write_volatile(
                (self.base as *mut u16).add(ofs.div_exact(2).expect("Must be aligned")),
                val,
            )
        }
    }

    pub fn set8(&mut self, ofs: usize, val: u8) {
        assert!(ofs < 4 * N);
        unsafe { core::ptr::write_volatile(self.base.add(ofs) as *mut u8, val) }
    }
}

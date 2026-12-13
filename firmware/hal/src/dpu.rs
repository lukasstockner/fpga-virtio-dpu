unsafe extern "C" {
    static mut _dpu0_START: u32;
    static mut _dpu0_END: u32;
}

struct Bus<const N: usize> {
    base: *mut u32,
}

impl<const N: usize> Bus<N> {
    pub(crate) fn new(offset: usize) -> Self {
        let base = unsafe { (&raw mut _dpu0_START).add(offset) };
        assert!(unsafe { base.add(N) } <= (&raw mut _dpu0_END));
        Self { base }
    }

    fn get32(&self, ofs: usize) -> u32 {
        assert!(ofs < 4 * N);
        unsafe {
            core::ptr::read_volatile(self.base.add(ofs.div_exact(4).expect("Must be aligned")))
        }
    }

    fn get16(&self, ofs: usize) -> u16 {
        assert!(ofs < 4 * N);
        unsafe {
            core::ptr::read_volatile(
                (self.base as *mut u16).add(ofs.div_exact(2).expect("Must be aligned")),
            )
        }
    }

    fn get8(&self, ofs: usize) -> u8 {
        assert!(ofs < 4 * N);
        unsafe { core::ptr::read_volatile((self.base as *mut u8).add(ofs)) }
    }

    fn set32(&mut self, ofs: usize, val: u32) {
        assert!(ofs < 4 * N);
        unsafe {
            core::ptr::write_volatile(
                self.base.add(ofs.div_exact(4).expect("Must be aligned")),
                val,
            )
        }
    }

    fn set16(&mut self, ofs: usize, val: u16) {
        assert!(ofs < 4 * N);
        unsafe {
            core::ptr::write_volatile(
                (self.base as *mut u16).add(ofs.div_exact(2).expect("Must be aligned")),
                val,
            )
        }
    }

    fn set8(&mut self, ofs: usize, val: u8) {
        assert!(ofs < 4 * N);
        unsafe { core::ptr::write_volatile(self.base.add(ofs) as *mut u8, val) }
    }
}

const GTY_DRP_OFFSET: usize = 0x0000;
const GTY_DRP_STRIDE: usize = 0x0400;

const PCIE_DRP_OFFSET: usize = 0x4000;

const DPU_OFFSET: usize = 0x4400;

const FUNCTION_OFFSET: usize = 0x5000;
const FUNCTION_STRIDE: usize = 0x0010;

pub struct VirtioDevice {
    bus: Bus<FUNCTION_STRIDE>,
}

impl VirtioDevice {
    pub(crate) fn new(func: usize) -> Self {
        Self {
            bus: Bus::new(FUNCTION_OFFSET + func * FUNCTION_STRIDE),
        }
    }

    pub fn get_device_features(&self) -> u64 {
        (self.bus.get32(4) as u64) << 32 | (self.bus.get32(0) as u64)
    }

    pub fn set_device_features(&mut self, features: u64) {
        self.bus.set32(0, features as u32);
        self.bus.set32(4, (features >> 32) as u32);
    }

    pub fn get_mandatory_features(&self) -> u64 {
        (self.bus.get32(12) as u64) << 32 | (self.bus.get32(8) as u64)
    }

    pub fn set_mandatory_features(&mut self, features: u64) {
        self.bus.set32(8, features as u32);
        self.bus.set32(12, (features >> 32) as u32);
    }

    pub fn get_driver_features(&self) -> u64 {
        (self.bus.get32(20) as u64) << 32 | (self.bus.get32(16) as u64)
    }

    pub fn set_driver_features(&mut self, features: u64) {
        self.bus.set32(16, features as u32);
        self.bus.set32(20, (features >> 32) as u32);
    }

    pub fn get_num_queues(&self) -> u16 {
        self.bus.get16(24)
    }

    pub fn set_num_queues(&mut self, num: u16) {
        self.bus.set16(24, num)
    }

    pub fn get_queue_offset(&self) -> u16 {
        self.bus.get16(26)
    }

    pub fn set_queue_offset(&mut self, ofs: u16) {
        self.bus.set16(26, ofs)
    }

    pub fn get_device_status(&self) -> u8 {
        self.bus.get8(28)
    }

    pub fn set_device_status(&mut self, status: u8) {
        self.bus.set8(28, status)
    }

    pub fn get_config_generation(&self) -> u8 {
        self.bus.get8(29)
    }

    pub fn set_config_generation(&mut self, status: u8) {
        self.bus.set8(29, status)
    }

    pub fn get_msix_vector(&self) -> u16 {
        self.bus.get16(30)
    }

    pub fn set_msix_vector(&mut self, status: u16) {
        self.bus.set16(30, status)
    }
}

pub struct Virtio {
    bus: Bus<15>,
}

#[derive(Debug)]
pub struct VirtioConfig {
    pub num_functions: u8,
    pub num_queues: u16,
    pub read_buffer_length: u32,
    pub message_slot_count: u16,
    pub descriptors_per_message: u16,
    pub queue_size: u16,
    pub msix_vectors: u16,
}

impl Virtio {
    pub(crate) fn new() -> Self {
        Self {
            bus: Bus::new(DPU_OFFSET),
        }
    }

    pub fn get_config(&self) -> VirtioConfig {
        VirtioConfig {
            num_functions: self.bus.get8(0),
            num_queues: self.bus.get16(2),
            read_buffer_length: self.bus.get32(4),
            message_slot_count: self.bus.get16(8),
            descriptors_per_message: self.bus.get16(10),
            queue_size: self.bus.get16(12),
            msix_vectors: self.bus.get16(14),
        }
    }

    pub fn get_pcie_vid(&self) -> u16 {
        self.bus.get16(16)
    }

    pub fn set_pcie_vid(&mut self, vid: u16) {
        self.bus.set16(16, vid)
    }

    pub fn get_pcie_subvid(&self) -> u16 {
        self.bus.get16(18)
    }

    pub fn set_pcie_subvid(&mut self, vid: u16) {
        self.bus.set16(18, vid)
    }

    pub fn get_pcie_did(&self, pf: usize) -> u16 {
        self.bus.get16(20 + 4 * pf)
    }

    pub fn set_pcie_did(&mut self, pf: usize, did: u16) {
        self.bus.set16(20 + 4 * pf, did)
    }

    pub fn get_pcie_subdid(&self, pf: usize) -> u16 {
        self.bus.get16(22 + 4 * pf)
    }

    pub fn set_pcie_subdid(&mut self, pf: usize, did: u16) {
        self.bus.set16(22 + 4 * pf, did)
    }

    pub fn get_pcie_rev(&self, pf: usize) -> u8 {
        self.bus.get8(36 + pf)
    }

    pub fn set_pcie_rev(&mut self, pf: usize, rev: u8) {
        self.bus.set8(36 + pf, rev)
    }
}

pub struct Drp {
    bus: Bus<1024>,
}

impl Drp {
    pub fn read_raw(&self, addr: usize) -> u16 {
        self.bus.get16(addr * 4)
    }

    pub fn dump_raw(&self, data: &mut [u16]) {
        assert!(data.len() <= 1024);
        data.iter_mut()
            .enumerate()
            .for_each(|(i, data)| *data = self.read_raw(i));
    }

    /// # SAFETY
    /// DRP space is often undocumented, so poking at random addresses might mess things up.
    pub unsafe fn write_raw(&mut self, addr: usize, data: u16) {
        self.bus.set16(addr * 4, data)
    }
}

pub struct GtyDrp {
    pub drp: Drp,
}

impl GtyDrp {
    pub(crate) fn new(lane: usize) -> Self {
        Self {
            drp: Drp {
                bus: Bus::new(GTY_DRP_OFFSET + lane * GTY_DRP_STRIDE),
            },
        }
    }
}

pub struct PcieDrp {
    pub drp: Drp,
}

impl PcieDrp {
    pub(crate) fn new() -> Self {
        Self {
            drp: Drp {
                bus: Bus::new(PCIE_DRP_OFFSET),
            },
        }
    }

    pub fn set_vf_did(&mut self, pf: usize, did: u16) {
        assert!(pf < 4);
        let addr = 0x108 + pf;
        unsafe { self.drp.write_raw(addr, did) }
    }
}

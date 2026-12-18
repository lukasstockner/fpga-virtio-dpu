mod bus;
pub mod dma_device;

pub struct VirtioDevice {
    func_mem: bus::MemMap<{ bus::FUNCTION_STRIDE }>,
    conf_mem: bus::MemMap<{ bus::DEVICE_CONFIG_STRIDE }>,
}

impl VirtioDevice {
    pub(crate) fn new(func: usize) -> Self {
        Self {
            func_mem: bus::MemMap::new(bus::FUNCTION_OFFSET + func * bus::FUNCTION_STRIDE),
            conf_mem: bus::MemMap::new(
                bus::DEVICE_CONFIG_OFFSET + func * bus::DEVICE_CONFIG_STRIDE,
            ),
        }
    }

    pub fn get_device_features(&self) -> u64 {
        (self.func_mem.get32(4) as u64) << 32 | (self.func_mem.get32(0) as u64)
    }

    pub fn set_device_features(&mut self, features: u64) {
        self.func_mem.set32(0, features as u32);
        self.func_mem.set32(4, (features >> 32) as u32);
    }

    pub fn get_mandatory_features(&self) -> u64 {
        (self.func_mem.get32(12) as u64) << 32 | (self.func_mem.get32(8) as u64)
    }

    pub fn set_mandatory_features(&mut self, features: u64) {
        self.func_mem.set32(8, features as u32);
        self.func_mem.set32(12, (features >> 32) as u32);
    }

    pub fn get_driver_features(&self) -> u64 {
        (self.func_mem.get32(20) as u64) << 32 | (self.func_mem.get32(16) as u64)
    }

    pub fn set_driver_features(&mut self, features: u64) {
        self.func_mem.set32(16, features as u32);
        self.func_mem.set32(20, (features >> 32) as u32);
    }

    pub fn get_num_queues(&self) -> u16 {
        self.func_mem.get16(24)
    }

    pub fn set_num_queues(&mut self, num: u16) {
        self.func_mem.set16(24, num)
    }

    pub fn get_queue_offset(&self) -> u16 {
        self.func_mem.get16(26)
    }

    pub fn set_queue_offset(&mut self, ofs: u16) {
        self.func_mem.set16(26, ofs)
    }

    pub fn get_device_status(&self) -> u8 {
        self.func_mem.get8(28)
    }

    pub fn set_device_status(&mut self, status: u8) {
        self.func_mem.set8(28, status)
    }

    pub fn get_config_generation(&self) -> u8 {
        self.func_mem.get8(29)
    }

    pub fn set_config_generation(&mut self, status: u8) {
        self.func_mem.set8(29, status)
    }

    pub fn get_msix_vector(&self) -> u16 {
        self.func_mem.get16(30)
    }

    pub fn set_msix_vector(&mut self, status: u16) {
        self.func_mem.set16(30, status)
    }

    pub fn device_config(&self) -> &bus::MemMap<{ bus::DEVICE_CONFIG_STRIDE }> {
        &self.conf_mem
    }

    pub fn device_config_mut(&mut self) -> &mut bus::MemMap<{ bus::DEVICE_CONFIG_STRIDE }> {
        &mut self.conf_mem
    }
}

pub struct Virtio {
    mem: bus::MemMap<15>,
}

#[derive(Debug)]
pub struct VirtioInfo {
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
            mem: bus::MemMap::new(bus::DPU_OFFSET),
        }
    }

    pub fn get_info(&self) -> VirtioInfo {
        VirtioInfo {
            num_functions: self.mem.get8(0),
            num_queues: self.mem.get16(2),
            read_buffer_length: self.mem.get32(4),
            message_slot_count: self.mem.get16(8),
            descriptors_per_message: self.mem.get16(10),
            queue_size: self.mem.get16(12),
            msix_vectors: self.mem.get16(14),
        }
    }

    pub fn get_pcie_vid(&self) -> u16 {
        self.mem.get16(16)
    }

    pub fn set_pcie_vid(&mut self, vid: u16) {
        self.mem.set16(16, vid)
    }

    pub fn get_pcie_subvid(&self) -> u16 {
        self.mem.get16(18)
    }

    pub fn set_pcie_subvid(&mut self, vid: u16) {
        self.mem.set16(18, vid)
    }

    pub fn get_pcie_did(&self, pf: usize) -> u16 {
        self.mem.get16(20 + 4 * pf)
    }

    pub fn set_pcie_did(&mut self, pf: usize, did: u16) {
        self.mem.set16(20 + 4 * pf, did)
    }

    pub fn get_pcie_subdid(&self, pf: usize) -> u16 {
        self.mem.get16(22 + 4 * pf)
    }

    pub fn set_pcie_subdid(&mut self, pf: usize, did: u16) {
        self.mem.set16(22 + 4 * pf, did)
    }

    pub fn get_pcie_rev(&self, pf: usize) -> u8 {
        self.mem.get8(36 + pf)
    }

    pub fn set_pcie_rev(&mut self, pf: usize, rev: u8) {
        self.mem.set8(36 + pf, rev)
    }
}

pub struct Drp {
    mem: bus::MemMap<1024>,
}

impl Drp {
    pub fn read_raw(&self, addr: usize) -> u16 {
        self.mem.get16(addr * 4)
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
        self.mem.set16(addr * 4, data)
    }
}

pub struct GtyDrp {
    pub drp: Drp,
}

impl GtyDrp {
    pub(crate) fn new(lane: usize) -> Self {
        Self {
            drp: Drp {
                mem: bus::MemMap::new(bus::GTY_DRP_OFFSET + lane * bus::GTY_DRP_STRIDE),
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
                mem: bus::MemMap::new(bus::PCIE_DRP_OFFSET),
            },
        }
    }

    pub fn set_vf_did(&mut self, pf: usize, did: u16) {
        assert!(pf < 4);
        let addr = 0x108 + pf;
        unsafe { self.drp.write_raw(addr, did) }
    }
}

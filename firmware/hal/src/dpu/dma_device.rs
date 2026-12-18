use core::cmp::{max, min};

use alloc::{boxed::Box, vec::Vec};
use log::debug;

use super::{VirtioInfo, bus};

pub struct DmaDeviceQueue {
    queue: u16,
    mem: bus::MemMap<1>,
    #[allow(unused)]
    buffer: Box<[u8]>,
}

pub struct DmaDeviceRequest<'a> {
    queue: u16,
    buffer: &'a mut [u8],
    read_len: usize,
    host_write_len: usize,
}

pub struct DmaDeviceResponse<'a> {
    buffer: &'a mut [u8],
}

impl DmaDeviceQueue {
    fn new(queue: u16, max_write_length: usize, info: &VirtioInfo) -> Self {
        assert!(queue < info.num_queues);
        let mut mem = bus::MemMap::new(bus::DMA_DEVICE_OFFSET + 1 + (queue as usize));

        let buffer_length = max(max_write_length, info.read_buffer_length as usize);
        debug!("Allocating {buffer_length} bytes for DMA buffer");
        let mut buffer = alloc::vec![0; 12 + buffer_length].into_boxed_slice();

        assert_eq!(mem.get32(0), 0);
        mem.set32(0, buffer.as_mut_ptr() as u32);

        Self { queue, mem, buffer }
    }

    async fn process(
        &mut self,
        mut handler: impl AsyncFnMut(DmaDeviceRequest<'_>) -> (u8, DmaDeviceResponse<'_>),
    ) {
        let read_len = u16::from_le_bytes(self.buffer[2..4].try_into().unwrap()) as usize;
        let host_write_len = u32::from_le_bytes(self.buffer[4..8].try_into().unwrap()) as usize;
        let req = DmaDeviceRequest {
            queue: self.queue,
            buffer: &mut self.buffer[12..],
            read_len,
            host_write_len,
        };
        let (func, rsp) = handler(req).await;
        let write_len = rsp.buffer.len() as u32;
        self.buffer[4..8].copy_from_slice(&write_len.to_le_bytes());
        self.buffer[9] = func;
    }
}

impl<'a> DmaDeviceRequest<'a> {
    /// The readable data provided by the host.
    pub fn read_buffer(&self) -> &[u8] {
        &self.buffer[..self.read_len]
    }

    /// The queue number this request is from.
    pub fn queue(&self) -> u16 {
        self.queue
    }

    /// The maximum write length provided by the host.
    /// Might not be fully usable if the DMA buffer is too small.
    pub fn host_write_len(&self) -> usize {
        self.host_write_len
    }

    /// Start responding to the request.
    /// The actual length might be less than requested, depending on
    /// the allocated DMA buffer size and the host-provided iovecs.
    pub fn respond_up_to(self, length: usize) -> DmaDeviceResponse<'a> {
        let write_len = min(min(length, self.host_write_len), self.buffer.len());
        DmaDeviceResponse {
            buffer: &mut self.buffer[..write_len],
        }
    }

    /// Start responding to the request.
    /// If the requested length is too large, returns [`Err(self)`].
    pub fn respond_exact(self, length: usize) -> Result<DmaDeviceResponse<'a>, Self> {
        if length > self.host_write_len || length > self.buffer.len() {
            return Err(self);
        }
        Ok(DmaDeviceResponse {
            buffer: &mut self.buffer[..length],
        })
    }

    /// Start responding to the request.
    pub fn respond_empty(self) -> DmaDeviceResponse<'a> {
        DmaDeviceResponse { buffer: &mut [] }
    }
}

impl<'a> DmaDeviceResponse<'a> {
    /// The writable buffer.
    pub fn write_buffer(&mut self) -> &mut [u8] {
        self.buffer
    }
}

impl Drop for DmaDeviceQueue {
    fn drop(&mut self) {
        self.mem.set32(0, 0);
    }
}

pub struct DmaDevice {
    mem: bus::MemMap<2048>,
    info: VirtioInfo,
    queues: Vec<Option<DmaDeviceQueue>>,
}

impl DmaDevice {
    pub(crate) fn new(info: VirtioInfo) -> Self {
        let queues = Vec::from_fn(info.num_queues as usize, |_| None);
        Self {
            mem: bus::MemMap::new(bus::DMA_DEVICE_OFFSET),
            info,
            queues,
        }
    }

    pub async fn process(
        &mut self,
        handler: impl AsyncFnMut(DmaDeviceRequest<'_>) -> (u8, DmaDeviceResponse<'_>),
    ) -> bool {
        let queue_id = self.mem.get32(0);
        if queue_id == u32::MAX {
            return false;
        }
        self.queues[queue_id as usize]
            .as_mut()
            .unwrap()
            .process(handler)
            .await;
        self.mem.set32(0, queue_id);
        true
    }

    /// Sets up the given queue for operation.
    pub fn setup_queue(&mut self, queue: u16, max_write_length: usize) {
        let entry = &mut self.queues[queue as usize];
        assert!(entry.is_none());
        *entry = Some(DmaDeviceQueue::new(queue, max_write_length, &self.info));
    }

    pub fn dump(&self) {
        debug!(
            "{} {:016b} {:016b} {:016b} {:016b} {}",
            self.mem.get32(1024),
            self.mem.get32(1028),
            self.mem.get32(1032),
            self.mem.get32(1036),
            self.mem.get32(1040),
            self.mem.get32(1044)
        );
    }
}

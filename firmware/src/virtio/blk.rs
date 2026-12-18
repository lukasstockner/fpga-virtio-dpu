use dpu_hal::{
    dpu::{
        VirtioDevice, VirtioInfo,
        dma_device::{DmaDeviceRequest, DmaDeviceResponse},
    },
    spisdcard::SpiSdCard,
};
use log::{info, warn};

mod features {
    #[allow(unused)]
    pub const SIZE_MAX: u64 = 1 << 1;
    pub const SEG_MAX: u64 = 1 << 2;
    pub const GEOMETRY: u64 = 1 << 4;
    pub const RO: u64 = 1 << 5;
    pub const BLK_SIZE: u64 = 1 << 6;
    pub const FLUSH: u64 = 1 << 9;
    pub const TOPOLOGY: u64 = 1 << 10;
    pub const CONFIG_WCE: u64 = 1 << 11;
    pub const MQ: u64 = 1 << 12;
    pub const DISCARD: u64 = 1 << 13;
    pub const WRITE_ZEROES: u64 = 1 << 14;
    pub const LIFETIME: u64 = 1 << 15;
    pub const SECURE_ERASE: u64 = 1 << 16;
    pub const ZONED: u64 = 1 << 17;
}

mod types {
    #[allow(unused)]
    pub const IN: u32 = 0;
    pub const OUT: u32 = 1;
    pub const FLUSH: u32 = 4;
    pub const GET_ID: u32 = 8;
    pub const GET_LIFETIME: u32 = 10;
    pub const DISCARD: u32 = 11;
    pub const WRITE_ZEROES: u32 = 13;
    pub const SECURE_ERASE: u32 = 14;
}

mod status {
    #[allow(unused)]
    pub const OK: u8 = 0;
    pub const IOERR: u8 = 1;
    pub const UNSUPP: u8 = 2;
}

const DEVICE_ID: &[u8] = b"FPGA virtio-blk";
const _: () = assert!(DEVICE_ID.len() <= 20);

const SECTOR_SIZE: usize = 512;

pub const FEATURES: u64 = features::SIZE_MAX | features::SEG_MAX;
pub const MANDATORY_FEATURES: u64 = 0;

pub trait BlockDevice {
    async fn sectors(&mut self) -> u64;
    async fn read(&mut self, sector: u64, buf: &mut [[u8; SECTOR_SIZE]]) -> bool;
    async fn write(&mut self, sector: u64, buf: &[[u8; SECTOR_SIZE]]) -> bool;
}

pub struct VirtioBlk<D: BlockDevice> {
    device: D,
    sectors: u64,
}

#[derive(Debug)]
enum Error {
    IoError,
    Unsupported,
}

fn to_status(res: Result<(), Error>) -> u8 {
    match res {
        Ok(()) => status::OK,
        Err(Error::IoError) => status::IOERR,
        Err(Error::Unsupported) => status::UNSUPP,
    }
}

impl<D: BlockDevice> VirtioBlk<D> {
    pub async fn new(mut device: D) -> Self {
        let sectors = device.sectors().await;
        Self { device, sectors }
    }

    fn check_req<'a>(
        &mut self,
        req_type: u32,
        sector: u64,
        in_length: usize,
        out_length: usize,
    ) -> Result<(), Error> {
        match req_type {
            types::IN => {
                info!("Blk read, sector 0x{sector:016x}, length 0x{out_length:04x}");
                if in_length != 0 {
                    return Err(Error::Unsupported);
                }
                let Some(out_sectors) = out_length.div_exact(SECTOR_SIZE) else {
                    return Err(Error::Unsupported);
                };
                if (sector + out_sectors as u64) > self.sectors {
                    return Err(Error::IoError);
                }
                Ok(())
            }
            types::OUT => {
                info!("Blk write, sector 0x{sector:016x}, length 0x{in_length:04x}");
                if out_length != 0 {
                    return Err(Error::Unsupported);
                }
                let Some(in_sectors) = in_length.div_exact(SECTOR_SIZE) else {
                    return Err(Error::Unsupported);
                };
                if (sector + in_sectors as u64) > self.sectors {
                    return Err(Error::IoError);
                }
                Ok(())
            }
            types::GET_ID => {
                info!("Blk ID request, length {out_length}");
                if out_length != 20 {
                    return Err(Error::Unsupported);
                }
                Ok(())
            }
            other => {
                log::error!("Unknown virtio-blk request type {other}");
                Err(Error::Unsupported)
            }
        }
    }

    async fn process_in<'a>(
        &mut self,
        req_type: u32,
        sector: u64,
        buf: &[u8],
    ) -> Result<(), Error> {
        match req_type {
            types::OUT => match self.device.write(sector, buf.as_chunks().0).await {
                true => Ok(()),
                false => Err(Error::IoError),
            },
            _ => Ok(()),
        }
    }

    async fn process_out<'a>(
        &mut self,
        req_type: u32,
        sector: u64,
        buf: &mut [u8],
    ) -> Result<(), Error> {
        match req_type {
            types::IN => match self.device.read(sector, buf.as_chunks_mut().0).await {
                true => Ok(()),
                false => Err(Error::IoError),
            },
            types::GET_ID => {
                buf.fill(0);
                buf[0..DEVICE_ID.len()].copy_from_slice(DEVICE_ID);
                Ok(())
            }
            _ => Ok(()),
        }
    }

    pub async fn process<'a>(&mut self, req: DmaDeviceRequest<'a>) -> DmaDeviceResponse<'a> {
        let read_buf = req.read_buffer();
        if read_buf.len() < 16 {
            log::error!("Read buffer is too short");
            return req.respond_empty();
        }

        // TODO: Add a way to detect oversized read iovecs (that get clamped by the hardware)
        let in_length = read_buf.len() - 16;
        let out_length = req.host_write_len() - 1;

        let req_type = u32::from_le_bytes(read_buf[0..4].try_into().unwrap());
        let sector = u64::from_le_bytes(read_buf[8..16].try_into().unwrap());

        let res = match self.check_req(req_type, sector, in_length, out_length) {
            Ok(()) => self.process_in(req_type, sector, &read_buf[16..]).await,
            Err(e) => {
                log::warn!("Invalid operation: {e:?}");
                Err(e)
            }
        };

        match req.respond_exact(out_length + 1) {
            Ok(mut rsp) => {
                let res = match res {
                    Ok(()) => {
                        self.process_out(req_type, sector, &mut rsp.write_buffer()[..out_length])
                            .await
                    }
                    Err(e) => Err(e),
                };
                *rsp.write_buffer().last_mut().unwrap() = to_status(res);
                rsp
            }
            Err(req) => {
                log::error!("Write buffer is too short");
                req.respond_empty()
            }
        }
    }

    pub fn setup_config(&self, dev: &mut VirtioDevice, info: &VirtioInfo) {
        let config = dev.device_config_mut();
        config.set32(0, self.sectors as u32);
        config.set32(4, 0);
        // Need to fit the header as well
        config.set32(8, info.read_buffer_length - 16);
        // Limit to single-segment for now, there's no way to express total size :(
        config.set32(12, 1);
    }
}

impl<D: BlockDevice> BlockDevice for Option<D> {
    async fn sectors(&mut self) -> u64 {
        match self {
            Some(dev) => dev.sectors().await,
            None => 0,
        }
    }

    async fn read(&mut self, sector: u64, buf: &mut [[u8; SECTOR_SIZE]]) -> bool {
        match self {
            Some(dev) => dev.read(sector, buf).await,
            None => false,
        }
    }

    async fn write(&mut self, sector: u64, buf: &[[u8; SECTOR_SIZE]]) -> bool {
        match self {
            Some(dev) => dev.write(sector, buf).await,
            None => false,
        }
    }
}

impl BlockDevice for SpiSdCard {
    async fn sectors(&mut self) -> u64 {
        match self.capacity().await {
            Ok(sectors) => sectors,
            Err(e) => {
                warn!("SD card capacity error: {e:?}");
                0
            }
        }
    }

    async fn read(&mut self, sector: u64, buf: &mut [[u8; SECTOR_SIZE]]) -> bool {
        match self.read_sectors(sector as u32, buf).await {
            Ok(()) => true,
            Err(e) => {
                warn!("SD card IO error: {e:?}");
                false
            }
        }
    }

    async fn write(&mut self, _: u64, _: &[[u8; SECTOR_SIZE]]) -> bool {
        false
    }
}

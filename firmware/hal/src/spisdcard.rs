use embassy_time::Timer;

use crate::CLOCK_FREQUENCY;

pub struct SpiSdCard {
    dev: dpu_pac::Spisdcard,
    ccs: Option<bool>,
}

#[derive(Debug)]
pub enum SpiSdCardError {
    SelectTimeout,
    RxBlockTimeout,
    CmdTimeout(u8),
    InitTimeout,
    InitError,
    ReadSectorError,
    CapacityError,
}

impl SpiSdCard {
    pub(crate) fn new(dev: dpu_pac::Spisdcard) -> Self {
        Self { dev, ccs: None }
    }

    fn set_freq(&mut self, freq: u64) {
        let divider = CLOCK_FREQUENCY / freq + 1;
        let divider = divider.clamp(2, 256) as u16;
        self.dev
            .clk_divider()
            .write(|w| unsafe { w.clk_divider().bits(divider) });
    }

    async fn wait_done(&self) {
        while self.dev.status().read().done().bit_is_clear() {
            embassy_futures::yield_now().await;
        }
    }

    async fn xfer(&mut self, byte: u8) -> u8 {
        self.dev.mosi().write(|w| unsafe { w.mosi().bits(byte) });
        self.dev
            .control()
            .write(|w| unsafe { w.start().set_bit().length().bits(8) });
        self.wait_done().await;
        self.dev.miso().read().miso().bits()
    }

    async fn deselect(&mut self) {
        self.dev.cs().write(|w| w.sel().clear_bit());
        self.xfer(0xff).await;
    }

    async fn select(&mut self) -> Result<(), SpiSdCardError> {
        self.dev.cs().write(|w| w.sel().set_bit());
        self.xfer(0xff).await;
        for _ in 0..500 {
            if self.xfer(0xff).await == 0xff {
                return Ok(());
            }
            Timer::after_millis(1).await;
        }
        self.deselect().await;
        Err(SpiSdCardError::SelectTimeout)
    }

    async fn write(&mut self, data: &[u8]) {
        for byte in data {
            self.xfer(*byte).await;
        }
    }

    async fn read<const N: usize>(&mut self) -> [u8; N] {
        let mut data = [0; N];
        for byte in data.iter_mut() {
            *byte = self.xfer(0xff).await;
        }
        data
    }

    async fn rx_block<const N: usize>(&mut self) -> Result<[u8; N], SpiSdCardError> {
        let mut time = 0;
        loop {
            if self.xfer(0xff).await == 0xfe {
                break;
            }
            Timer::after_micros(1).await;
            time += 1;
            if time == 100000 {
                return Err(SpiSdCardError::RxBlockTimeout);
            }
        }

        self.dev.mosi().write(|w| unsafe { w.mosi().bits(0xff) });
        let mut data = [0; _];
        for byte in data.iter_mut() {
            self.dev
                .control()
                .write(|w| unsafe { w.start().set_bit().length().bits(8) });
            self.wait_done().await;
            *byte = self.dev.miso().read().miso().bits();
        }
        self.xfer(0xff).await;
        self.xfer(0xff).await;
        Ok(data)
    }

    async fn cmd_impl(&mut self, cmd: u8, arg: u32) -> Result<u8, SpiSdCardError> {
        if ![12, 0].contains(&cmd) {
            self.deselect().await;
            self.select().await?;
        }

        let mut buf = [
            0x40 | cmd,
            0,
            0,
            0,
            0,
            match cmd {
                0 => 0x95,
                8 => 0x87,
                _ => 0x01,
            },
        ];
        buf[1..5].copy_from_slice(&arg.to_be_bytes());
        self.write(&buf).await;

        if cmd == 12 {
            self.read::<1>().await;
        }

        let mut byte = 0;
        for _ in 0..10 {
            byte = self.read::<1>().await[0];
            if byte & 0x80 == 0 {
                return Ok(byte);
            }
        }
        Err(SpiSdCardError::CmdTimeout(byte))
    }

    async fn cmd(&mut self, cmd: u8, arg: u32) -> Result<u8, SpiSdCardError> {
        if cmd & 0x80 != 0 {
            self.cmd_impl(55, 0).await?;
        }
        self.cmd_impl(cmd & 0x7f, arg).await
    }

    async fn init_impl(&mut self) -> Result<(), SpiSdCardError> {
        self.set_freq(400000);

        let mut attempts = 0;
        loop {
            self.dev.cs().write(|w| w.sel().clear_bit());
            for _ in 0..10 {
                self.xfer(0xff).await;
            }
            self.dev.cs().write(|w| w.sel().set_bit());
            if self.cmd(0, 0).await? == 1 {
                break;
            }
            attempts += 1;
            if attempts == 1000 {
                return Err(SpiSdCardError::InitTimeout);
            }
        }

        if self.cmd(8, 0x1AA).await? != 1 {
            return Err(SpiSdCardError::InitError);
        }
        self.read::<4>().await;

        let mut attempts = 0;
        loop {
            if self.cmd(0x80 | 41, 1 << 30).await? == 0 {
                break;
            }
            Timer::after_millis(1).await;
            attempts += 1;
            if attempts == 1000 {
                return Err(SpiSdCardError::InitTimeout);
            }
        }

        if self.cmd(58, 0).await? != 0 {
            return Err(SpiSdCardError::InitError);
        }
        self.ccs = Some((self.read::<4>().await[0] >> 6) & 0x1 != 0);

        self.set_freq(20000000);
        Ok(())
    }

    pub async fn init(&mut self) -> Result<(), SpiSdCardError> {
        assert!(self.ccs.is_none());
        let res = self.init_impl().await;
        self.deselect().await;
        res
    }

    pub async fn capacity(&mut self) -> Result<u64, SpiSdCardError> {
        if self.cmd(9, 0).await? != 0 {
            return Err(SpiSdCardError::CapacityError);
        }
        let csd = u128::from_be_bytes(self.rx_block().await?);
        match csd & 0xc0 {
            0 => {
                let read_bl_len = ((csd >> 80) & 0xf) as u16;
                let c_size = ((csd >> 62) & 0xfff) as u64;
                let c_size_mult = ((csd >> 47) & 0x7) as u16;
                Ok((c_size + 1) * (1 << (c_size_mult + read_bl_len - 7) as u64))
            }
            0xc0 => {
                let c_size = ((csd >> 48) & 0x3fffff) as u64;
                Ok((c_size + 1) << 10)
            }
            _ => Err(SpiSdCardError::CapacityError),
        }
    }

    async fn read_sectors_impl(
        &mut self,
        sector: u32,
        buf: &mut [[u8; 512]],
    ) -> Result<(), SpiSdCardError> {
        let cmd = if buf.len() == 512 { 17 } else { 18 };
        let addr = if self.ccs.unwrap() {
            sector
        } else {
            sector * 512
        };
        if self.cmd(cmd, addr).await? != 0 {
            return Err(SpiSdCardError::ReadSectorError);
        }
        for chunk in buf {
            chunk.copy_from_slice(&self.rx_block::<512>().await?);
        }
        if cmd == 18 {
            self.cmd(12, 0).await?;
        }
        Ok(())
    }

    pub async fn read_sectors(
        &mut self,
        sector: u32,
        buf: &mut [[u8; 512]],
    ) -> Result<(), SpiSdCardError> {
        assert!(!buf.is_empty());
        let res = self.read_sectors_impl(sector, buf).await;
        self.deselect().await;
        res
    }
}

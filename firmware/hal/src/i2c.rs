use embassy_time::Timer;
use embedded_hal_async::i2c::{self, Operation};

pub struct I2c {
    bitbang: dpu_pac::Dpu0I2c,
    /// A quarter of an I2C clock period
    delay_ns: u32,
}

impl I2c {
    pub fn new(bitbang: dpu_pac::Dpu0I2c, freq: u32) -> Self {
        Self {
            bitbang,
            delay_ns: 1000000000 / (4 * freq),
        }
    }
    fn drive(&mut self, scl: bool, sda: Option<bool>) {
        self.bitbang.w().write(|w| {
            w.oe()
                .bit(sda.is_some())
                .scl()
                .bit(scl)
                .sda()
                .bit(sda.unwrap_or(true))
        });
    }
    fn read(&mut self) -> bool {
        self.bitbang.r().read().sda().bit()
    }
    async fn tick(&mut self, ticks: u32) {
        Timer::after_nanos((self.delay_ns * ticks) as u64).await
    }

    // Convention: Functions exit in the middle of the low SCL period, where the next action is to set SDA (except stop of course)
    async fn start(&mut self) {
        self.drive(true, Some(true));
        self.tick(3).await; // Some buffer just for safety, 1 should theoretically be fine
        self.drive(true, Some(false));
        self.tick(1).await;
        self.drive(false, Some(false));
        self.tick(1).await;
    }
    async fn repeated_start(&mut self) {
        self.drive(false, Some(true));
        self.tick(1).await;
        self.drive(true, Some(true));
        self.tick(1).await;
        self.drive(true, Some(false));
        self.tick(1).await;
        self.drive(false, Some(false));
        self.tick(1).await;
    }
    async fn send_bit(&mut self, bit: bool) {
        self.drive(false, Some(bit));
        self.tick(1).await;
        self.drive(true, Some(bit));
        self.tick(2).await;
        self.drive(false, Some(bit));
        self.tick(1).await;
    }
    async fn recv_bit(&mut self) -> bool {
        // Rising clock transition
        self.drive(false, None);
        self.tick(1).await;
        self.drive(true, None);
        self.tick(1).await;
        // Middle of high SCL period -> read bus
        let val = self.read();
        // Falling clock transition
        self.tick(1).await;
        self.drive(false, None);
        self.tick(1).await;
        val
    }
    async fn send_byte(&mut self, mut byte: u8) -> bool {
        // Send 8 bits, MSB first
        for _ in 0..8 {
            self.send_bit(byte & 0x80 != 0).await;
            byte <<= 1;
        }
        // Successful if ACK is low
        !self.recv_bit().await
    }
    async fn recv_byte(&mut self, ack: bool) -> u8 {
        let mut byte = 0u8;
        // Receive 8 bits, MSB first
        for _ in 0..8 {
            byte <<= 1;
            if self.recv_bit().await {
                byte |= 0x1;
            }
        }
        self.send_bit(!ack).await;
        byte
    }
    async fn stop(&mut self) {
        self.drive(false, Some(false));
        self.tick(1).await;
        self.drive(true, Some(false));
        self.tick(1).await;
        self.drive(true, Some(true));
        self.tick(3).await; // Some buffer just for safety, 1 should theoretically be fine
        // Release
        self.drive(true, None);
    }
    pub async fn poll(&mut self, addr: u8) -> bool {
        self.start().await;
        let write_ack = self.send_byte(addr << 1).await;
        self.stop().await;
        if write_ack {
            return true;
        }

        self.start().await;
        let read_ack = self.send_byte(addr << 1 | 0x1).await;
        self.recv_byte(false).await;
        self.stop().await;
        read_ack
    }
}

impl i2c::ErrorType for I2c {
    type Error = i2c::ErrorKind;
}

impl i2c::I2c<i2c::SevenBitAddress> for I2c {
    async fn transaction(
        &mut self,
        address: i2c::SevenBitAddress,
        operations: &mut [Operation<'_>],
    ) -> Result<(), Self::Error> {
        let mut ops = operations.iter_mut().peekable();
        let mut prev_op = None;

        self.start().await;
        while let Some(op) = ops.next() {
            // Set R/W bit accordingly
            let addr = match op {
                Operation::Read(_) => address << 1 | 0x1,
                Operation::Write(_) => address << 1,
            };
            // Send normal or repeated start if needed
            let acked = match (prev_op, &*op) {
                // First op -> start
                (None, _) => {
                    self.start().await;
                    self.send_byte(addr).await
                }
                // Same op -> seamless
                (Some(&Operation::Read(_)), &Operation::Read(_))
                | (Some(Operation::Write(_)), Operation::Write(_)) => true,
                // New op -> repeated start
                _ => {
                    self.repeated_start().await;
                    self.send_byte(addr).await
                }
            };
            // Check if the address got acked
            if !acked {
                return Err(i2c::ErrorKind::NoAcknowledge(
                    i2c::NoAcknowledgeSource::Address,
                ));
            }

            // Perform read/write
            match op {
                Operation::Write(data) => {
                    for byte in data.iter() {
                        if !self.send_byte(*byte).await {
                            return Err(i2c::ErrorKind::NoAcknowledge(
                                i2c::NoAcknowledgeSource::Data,
                            ));
                        }
                    }
                }
                Operation::Read(data) => {
                    let mut data = data.iter_mut().peekable();
                    while let Some(byte) = data.next() {
                        let should_nak = data.peek().is_none() && ops.peek().is_none();
                        *byte = self.recv_byte(!should_nak).await;
                    }
                }
            }

            prev_op = Some(op);
        }
        self.stop().await;
        Ok(())
    }
}

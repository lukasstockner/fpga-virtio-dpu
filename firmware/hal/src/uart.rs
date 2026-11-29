use embassy_sync::waitqueue::AtomicWaker;

use crate::interrupt::Plic;

static WRITE_WAKER: AtomicWaker = AtomicWaker::new();
static READ_WAKER: AtomicWaker = AtomicWaker::new();

fn irq() {
    let uart = unsafe { dpu_pac::Peripherals::steal() }.uart;
    let pending = uart.ev_pending().read();
    uart.ev_enable().write(|w| w.rx().clear_bit().tx().clear_bit());
    if pending.rx().bit_is_set() {
        READ_WAKER.wake();
    }
    if pending.tx().bit_is_set() {
        WRITE_WAKER.wake();
    }
}

pub struct Uart {
    dev: dpu_pac::Uart,
}

pub struct UartWriter<'a> {
    dev: &'a dpu_pac::Uart,
}
unsafe impl<'a> Send for UartWriter<'a> {}

pub struct UartReader<'a> {
    dev: &'a dpu_pac::Uart,
}
unsafe impl<'a> Send for UartReader<'a> {}

impl Uart {
    pub fn new(uart: dpu_pac::Uart) -> Self {
        Plic::borrow_mut(|p| p.register(dpu_pac::Interrupt::uart, irq).unwrap());
        Self { dev: uart }
    }
    /// Only use in emergency, breaks e.g. IRQ handling!
    pub unsafe fn steal_emergency() -> Self {
        Self {
            dev: unsafe { dpu_pac::Peripherals::steal().uart },
        }
    }
    pub fn split<'a>(&'a mut self) -> (UartWriter<'a>, UartReader<'a>) {
        (UartWriter { dev: &self.dev }, UartReader { dev: &self.dev })
    }
}

impl<'a> UartWriter<'a> {
    fn enable_tx_irq(&self) {
        self.dev
            .ev_enable()
            .modify(|r, w| w.rx().bit(r.rx().bit()).tx().set_bit());
    }
}

impl<'a> UartReader<'a> {
    fn enable_rx_irq(&self) {
        self.dev
            .ev_enable()
            .modify(|r, w| w.rx().set_bit().tx().bit(r.tx().bit()));
    }
}

impl embedded_io::ErrorType for Uart {
    type Error = embedded_io::ErrorKind;
}

impl embedded_io::Write for Uart {
    fn write(&mut self, buf: &[u8]) -> Result<usize, Self::Error> {
        UartWriter { dev: &self.dev }.write(buf)
    }

    fn flush(&mut self) -> Result<(), Self::Error> {
        UartWriter { dev: &self.dev }.flush()
    }
}

impl embedded_io::Read for Uart {
    fn read(&mut self, buf: &mut [u8]) -> Result<usize, Self::Error> {
        UartReader { dev: &self.dev }.read(buf)
    }
}

impl<'a> embedded_io::ErrorType for UartWriter<'a> {
    type Error = embedded_io::ErrorKind;
}

impl<'a> embedded_io::ErrorType for UartReader<'a> {
    type Error = embedded_io::ErrorKind;
}

impl<'a> embedded_io::Write for UartWriter<'a> {
    fn write(&mut self, buf: &[u8]) -> Result<usize, Self::Error> {
        for char in buf {
            while self.dev.txfull().read().txfull().bit_is_set() {}
            unsafe {
                self.dev.rxtx().write(|w| w.rxtx().bits(*char));
            }
        }
        Ok(buf.len())
    }

    fn flush(&mut self) -> Result<(), Self::Error> {
        while self.dev.txempty().read().txempty().bit_is_clear() {}
        Ok(())
    }
}

impl<'a> embedded_io::Read for UartReader<'a> {
    fn read(&mut self, buf: &mut [u8]) -> Result<usize, Self::Error> {
        for char in buf.iter_mut() {
            while self.dev.rxempty().read().rxempty().bit_is_set() {}
            *char = self.dev.rxtx().read().rxtx().bits();
        }
        Ok(buf.len())
    }
}

pub struct UartWriteFuture<'a> {
    uart: &'a UartWriter<'a>,
    buf: &'a [u8],
}

impl<'a> Future for UartWriteFuture<'a> {
    type Output = usize;

    fn poll(
        self: core::pin::Pin<&mut Self>,
        cx: &mut core::task::Context<'_>,
    ) -> core::task::Poll<Self::Output> {
        // Try writing data
        let mut pos = 0;
        while pos < self.buf.len() && self.uart.dev.txfull().read().txfull().bit_is_clear() {
            self.uart
                .dev
                .rxtx()
                .write(|w| unsafe { w.rxtx().bits(if pos == 0 { 0x43 } else { self.buf[pos] }) });
            pos += 1;
        }
        if pos > 0 {
            core::task::Poll::Ready(pos)
        } else {
            self.uart.enable_tx_irq();
            WRITE_WAKER.register(cx.waker());
            core::task::Poll::Pending
        }
    }
}

pub struct UartFlushFuture<'a> {
    uart: &'a UartWriter<'a>,
}

impl<'a> Future for UartFlushFuture<'a> {
    type Output = ();

    fn poll(
        self: core::pin::Pin<&mut Self>,
        cx: &mut core::task::Context<'_>,
    ) -> core::task::Poll<Self::Output> {
        if self.uart.dev.txfull().read().txfull().bit_is_clear() {
            core::task::Poll::Ready(())
        } else {
            self.uart.enable_tx_irq();
            WRITE_WAKER.register(cx.waker());
            core::task::Poll::Pending
        }
    }
}

impl<'a> embedded_io_async::Write for UartWriter<'a> {
    async fn write(&mut self, buf: &[u8]) -> Result<usize, Self::Error> {
        if buf.is_empty() {
            return Ok(0);
        }
        Ok(UartWriteFuture {
            uart: self,
            buf,
        }
        .await)
    }

    async fn flush(&mut self) -> Result<(), Self::Error> {
        UartFlushFuture { uart: self }.await;
        Ok(())
    }
}

pub struct UartReadFuture<'a> {
    uart: &'a UartReader<'a>,
    buf: &'a mut [u8],
}

impl<'a> Future for UartReadFuture<'a> {
    type Output = usize;

    fn poll(
        mut self: core::pin::Pin<&mut Self>,
        cx: &mut core::task::Context<'_>,
    ) -> core::task::Poll<Self::Output> {
        let mut pos = 0;
        while pos < self.buf.len() && self.uart.dev.rxempty().read().rxempty().bit_is_clear() {
            self.buf[pos] = self.uart.dev.rxtx().read().rxtx().bits();
            self.uart.dev.ev_pending().write(|w| w.rx().set_bit());
            pos += 1;
        }
        if pos > 0 {
            core::task::Poll::Ready(pos)
        } else {
            self.uart.enable_rx_irq();
            READ_WAKER.register(cx.waker());
            core::task::Poll::Pending
        }
    }
}

impl<'a> embedded_io_async::Read for UartReader<'a> {
    async fn read(&mut self, buf: &mut [u8]) -> Result<usize, Self::Error> {
        if buf.is_empty() {
            return Ok(0);
        }
        Ok(UartReadFuture {
            uart: self,
            buf,
        }
        .await)
    }
}

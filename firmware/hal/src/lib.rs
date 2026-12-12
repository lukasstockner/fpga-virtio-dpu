#![no_std]

use dpu_pac::Dpu0;
use embedded_alloc::LlffHeap;
use embedded_io::Write as _;
use riscv::interrupt::Interrupt::MachineTimer;

use crate::{eth::Eth, interrupt::Plic, uart::Uart};

pub mod eth;
pub mod interrupt;
pub mod log;
pub mod timer;
pub mod uart;

#[global_allocator]
static HEAP: LlffHeap = LlffHeap::empty();

pub struct Reset(dpu_pac::Ctrl);
impl Reset {
    pub fn reset(&mut self) -> ! {
        loop {
            self.0.reset().write(|w| w.soc_rst().set_bit());
        }
    }
}

pub struct Platform {
    pub uart: Uart,
    pub dpu: Dpu0,
    pub eth: Eth,
    pub reset: Reset,
}

impl Platform {
    pub fn init() -> Self {
        // Let's take some time to set up things first
        riscv::interrupt::disable();

        // Set up heap as soon as possible to avoid a panic when we try to use it
        unsafe {
            embedded_alloc::init!(HEAP, 128 * 1024 * 1024);
        }

        // Set up interrupt handlers
        Plic::setup();

        // Acquire peripherals
        let peripherals = dpu_pac::Peripherals::take().unwrap();

        // Set up HAL wrappers
        let mut uart = Uart::new(peripherals.uart);
        uart.write_all(b"Hello world!\n").unwrap();
        let reset = Reset(peripherals.ctrl);
        let dpu = peripherals.dpu0;
        let eth = Eth::new(peripherals.ethmac, peripherals.ethphy);

        // Enable interrupts
        unsafe { riscv::interrupt::enable() };
        unsafe {
            riscv::interrupt::enable_interrupt(MachineTimer);
        }
        Plic::borrow_mut(|p| p.enable());

        Platform {
            uart,
            eth,
            dpu,
            reset,
        }
    }
}

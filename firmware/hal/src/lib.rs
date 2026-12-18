#![no_std]
#![feature(exact_div)]
#![feature(vec_from_fn)]
extern crate alloc;

use dpu_pac::Dpu0;
use embedded_alloc::LlffHeap;
use embedded_io::Write as _;
use riscv::interrupt::Interrupt::MachineTimer;

use crate::{
    dpu::{GtyDrp, PcieDrp, Virtio, VirtioDevice, dma_device::DmaDevice},
    eth::Eth,
    i2c::I2c,
    interrupt::Plic,
    spisdcard::SpiSdCard,
    uart::Uart,
};

pub mod dpu;
pub mod eth;
pub mod i2c;
pub mod interrupt;
pub mod log;
pub mod spisdcard;
pub mod timer;
pub mod uart;

pub const CLOCK_FREQUENCY: u64 = 300000000;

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
    pub qsfp_i2c: I2c,
    pub reset: Reset,
    pub virtio: Virtio,
    pub virtio_devices: [VirtioDevice; 8],
    pub virtio_dma: DmaDevice,
    pub drp_gty: [GtyDrp; 8],
    pub drp_pcie: PcieDrp,
    pub spisdcard: SpiSdCard,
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
        let qsfp_i2c = I2c::new(peripherals.dpu0_i2c, 100000);
        let virtio = Virtio::new();
        let virtio_devices = core::array::from_fn(VirtioDevice::new);
        let virtio_dma = DmaDevice::new(virtio.get_info());
        let drp_gty = core::array::from_fn(GtyDrp::new);
        let drp_pcie = PcieDrp::new();
        let spisdcard = SpiSdCard::new(peripherals.spisdcard);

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
            qsfp_i2c,
            reset,
            virtio,
            virtio_devices,
            virtio_dma,
            drp_gty,
            drp_pcie,
            spisdcard,
        }
    }
}

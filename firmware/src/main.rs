#![no_std]
#![no_main]

extern crate alloc;

use core::cell::RefCell;
use critical_section::Mutex;
use dpu_pac::Dpu0;
use embassy_executor::Spawner;
use embassy_time::Timer;
use log::{info, warn};
use static_cell::StaticCell;

use dpu_hal::{
    Platform,
    uart::{Uart, UartWriter},
};

mod nic;
mod panic;

static UART: StaticCell<Uart> = StaticCell::new();
static UART_WRITER: StaticCell<Mutex<RefCell<UartWriter>>> = StaticCell::new();

static DPU: StaticCell<Dpu0> = StaticCell::new();

#[embassy_executor::main]
async fn embassy_main(_spawner: Spawner) {
    let platform = Platform::init();

    let (uart_writer, _) = UART.init(platform.uart).split();
    let uart_writer = UART_WRITER.init(Mutex::new(RefCell::new(uart_writer)));
    dpu_hal::log::setup_logger(uart_writer);

    info!("Basic setup complete!");

    let dpu = DPU.init(platform.dpu);

    nic::reset(dpu).await;
    nic::acquire_40g(dpu).await;
    info!("40G link is up");

    let mut pcie_up = false;
    loop {
        let cur_pcie_up = dpu.status_link().read().user_lnk_up().bit();
        if cur_pcie_up != pcie_up {
            if cur_pcie_up {
                info!("PCIe link is up");
            } else {
                warn!("PCIe link is down");
            }
            pcie_up = cur_pcie_up;
        }
        Timer::after_millis(100).await;
    }
}

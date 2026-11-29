#![no_std]
#![no_main]

extern crate alloc;

use core::cell::RefCell;
use critical_section::Mutex;
use embassy_executor::Spawner;
use embassy_time::Timer;
use log::info;
use static_cell::StaticCell;

use dpu_hal::{Platform, uart::{Uart, UartWriter}};

mod panic;

static UART: StaticCell<Uart> = StaticCell::new();
static UART_WRITER: StaticCell<Mutex<RefCell<UartWriter>>> = StaticCell::new();

#[embassy_executor::main]
async fn embassy_main(_spawner: Spawner) {
    let platform = Platform::init();

    let (uart_writer, _) = UART.init(platform.uart).split();
    let uart_writer = UART_WRITER.init(Mutex::new(RefCell::new(uart_writer)));
    dpu_hal::log::setup_logger(uart_writer);

    info!("Basic setup complete!");

    loop {
        Timer::after_millis(1000).await;
    }
}

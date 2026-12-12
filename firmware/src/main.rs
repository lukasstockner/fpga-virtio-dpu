#![no_std]
#![no_main]

extern crate alloc;

use alloc::string::String;
use core::cell::RefCell;
use critical_section::Mutex;
use dpu_pac::Dpu0;
use embassy_executor::Spawner;
use embassy_time::Timer;
use embedded_io_async::Read as _;
use log::{info, warn};
use static_cell::StaticCell;

use dpu_hal::{
    Platform,
    i2c::I2c,
    uart::{Uart, UartReader, UartWriter},
};

mod eth;
mod nic;
mod panic;
mod sfp;
mod sniffer;

static UART: StaticCell<Uart> = StaticCell::new();
static UART_WRITER: StaticCell<Mutex<RefCell<UartWriter>>> = StaticCell::new();

static DPU: StaticCell<Dpu0> = StaticCell::new();

#[embassy_executor::task]
async fn cmd_task(
    mut uart_reader: UartReader<'static>,
    mut reset: dpu_hal::Reset,
    dpu: &'static Dpu0,
    mut i2c: Option<I2c>,
) {
    let mut cmd = [0; 1024];
    let mut cmd_len = 0;
    loop {
        if let Ok(n) = uart_reader.read(&mut cmd[cmd_len..]).await {
            cmd_len += n;
            if cmd_len == 1024 {
                log::error!("Command buffer overflow, processing...");
            } else if cmd[cmd_len - 1] != b'\r' && cmd[cmd_len - 1] != b'\n' {
                continue;
            }
            let cmd = String::from_utf8_lossy(&cmd[0..cmd_len]);
            cmd_len = 0;
            match cmd.trim() {
                "reset soc" => {
                    log::warn!("Resetting SoC...");
                    reset.reset();
                }
                "reset nic" => {
                    log::warn!("Resetting NIC...");
                    nic::reset(dpu).await;
                    nic::acquire_40g(dpu).await;
                    info!("40G link is up");
                }
                "oprom on" => {
                    dpu.control().modify(|_, w| w.oprom().set_bit());
                }
                "oprom off" => {
                    dpu.control().modify(|_, w| w.oprom().clear_bit());
                }
                "i2c dump" => {
                    if let Some(i2c) = i2c.as_mut() {
                        sfp::dump_module(i2c).await;
                    }
                }
                other => {
                    log::error!("Unknown command {other}");
                }
            }
        }
    }
}

#[embassy_executor::task]
async fn sniffer_task(dpu: &'static Dpu0, net: embassy_net::Stack<'static>) {
    let mut sniffer = sniffer::Sniffer::new(dpu);
    loop {
        sniffer.serve(net).await;
    }
}

#[embassy_executor::main]
async fn embassy_main(spawner: Spawner) {
    let platform = Platform::init();

    let (uart_writer, uart_reader) = UART.init(platform.uart).split();
    let uart_writer = UART_WRITER.init(Mutex::new(RefCell::new(uart_writer)));
    dpu_hal::log::setup_logger(uart_writer);

    info!("Basic setup complete!");

    let net = eth::setup(&spawner, platform.eth).await;

    let dpu = DPU.init(platform.dpu);

    // Perform I2C bus scan
    let mut i2c = platform.qsfp_i2c;
    let i2c = if sfp::detect_module(&mut i2c).await {
        sfp::configure_cdr(&mut i2c, false).await;
        Some(i2c)
    } else {
        None
    };

    spawner.spawn(cmd_task(uart_reader, platform.reset, dpu, i2c).unwrap());

    nic::reset(dpu).await;
    nic::acquire_40g(dpu).await;
    info!("40G link is up");

    spawner.spawn(sniffer_task(dpu, net).unwrap());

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
        let err = dpu.status_err().read();
        if err.cfg_err_nonfatal_out().bit()
            || err.cfg_err_fatal_out().bit()
            || err.cfg_local_error_out().bits() != 0
        {
            log::error!("PCIe error: {err:?}");
        }
        Timer::after_millis(500).await;
    }
}

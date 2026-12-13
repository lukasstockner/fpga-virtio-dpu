#![no_std]
#![no_main]

extern crate alloc;

use alloc::string::String;
use core::cell::RefCell;
use critical_section::Mutex;
use dpu_fw::HexDump;
use dpu_pac::Dpu0;
use embassy_executor::Spawner;
use embassy_time::Timer;
use embedded_io_async::Read as _;
use log::{info, warn};
use static_cell::StaticCell;

use dpu_hal::{
    Platform,
    dpu::{GtyDrp, PcieDrp, Virtio, VirtioDevice},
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

static PERIPHERALS: StaticCell<Peripherals> = StaticCell::new();

struct Peripherals {
    dpu: Dpu0,
    virtio: Mutex<RefCell<Virtio>>,
    virtio_devices: [Mutex<RefCell<VirtioDevice>>; 8],
    pcie_drp: Mutex<RefCell<PcieDrp>>,
    gty_drp: [Mutex<RefCell<GtyDrp>>; 8],
}

#[embassy_executor::task]
async fn cmd_task(
    mut uart_reader: UartReader<'static>,
    mut reset: dpu_hal::Reset,
    peripherals: &'static Peripherals,
    mut i2c: Option<I2c>,
) {
    let dpu = &peripherals.dpu;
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
                "virtio info" => {
                    let config =
                        critical_section::with(|cs| peripherals.virtio.borrow_ref(cs).get_config());
                    info!("Virtio config: {config:?}");
                }
                "virtio dump" => {
                    for (i, dev) in peripherals.virtio_devices.iter().enumerate() {
                        let (status, feat, queue_num) = critical_section::with(|cs| {
                            let dev = dev.borrow_ref(cs);
                            (
                                dev.get_device_status(),
                                dev.get_driver_features(),
                                dev.get_num_queues(),
                            )
                        });
                        info!(
                            "Device {i}: Status {status:08b}, Features {feat:016x}, QueueNum {queue_num}"
                        );
                    }
                }
                "drp gty dump" => {
                    let mut data = [0; 1024];
                    for (i, drp) in peripherals.gty_drp.iter().enumerate() {
                        critical_section::with(|cs| drp.borrow_ref_mut(cs).drp.dump_raw(&mut data));
                        info!("DRP dump for GTY {i}:\n{}", HexDump(&data, 2));
                    }
                }
                "drp pcie dump" => {
                    let mut data = [0; 1024];
                    critical_section::with(|cs: critical_section::CriticalSection<'_>| {
                        peripherals
                            .pcie_drp
                            .borrow_ref_mut(cs)
                            .drp
                            .dump_raw(&mut data)
                    });
                    info!("DRP dump for PCIe:\n{}", HexDump(&data, 2));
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

#[embassy_executor::task]
async fn watch_pcie_error(dpu: &'static Dpu0) {
    loop {
        if dpu.status_link().read().user_lnk_up().bit() {
            let err = dpu.status_err().read();
            if err.cfg_err_nonfatal_out().bit()
                || err.cfg_err_fatal_out().bit()
                || err.cfg_local_error_out().bits() != 0
            {
                log::error!("PCIe error: {err:?}");
            }
        }
        Timer::after_secs(1).await;
    }
}

fn configure_virtio(virtio: &mut Virtio, pcie_drp: &mut PcieDrp) {
    virtio.set_pcie_vid(0x1AF4);
    virtio.set_pcie_subvid(0x0000);
    for (pf, did) in [0x1041, 0x1041, 0x1041, 0x1042].into_iter().enumerate() {
        virtio.set_pcie_did(pf, did);
        virtio.set_pcie_rev(pf, 1);
        virtio.set_pcie_subdid(pf, did);
        pcie_drp.set_vf_did(pf, did);
    }
}

#[embassy_executor::task]
async fn watch_pcie(peripherals: &'static Peripherals) {
    let mut prev_pcie_up = false;
    loop {
        let pcie_up = peripherals.dpu.status_link().read().user_lnk_up().bit();
        if pcie_up != prev_pcie_up {
            if pcie_up {
                critical_section::with(|cs| {
                    configure_virtio(
                        &mut peripherals.virtio.borrow_ref_mut(cs),
                        &mut peripherals.pcie_drp.borrow_ref_mut(cs),
                    )
                });
                info!("PCIe link is up");
            } else {
                warn!("PCIe link is down");
            }
        }
        prev_pcie_up = pcie_up;
        Timer::after_millis(10).await;
    }
}

#[embassy_executor::main]
async fn embassy_main(spawner: Spawner) {
    let platform = Platform::init();

    let (uart_writer, uart_reader) = UART.init(platform.uart).split();
    let uart_writer = UART_WRITER.init(Mutex::new(RefCell::new(uart_writer)));
    dpu_hal::log::setup_logger(uart_writer);

    info!("Basic setup complete!");

    let peripherals = PERIPHERALS.init(Peripherals {
        dpu: platform.dpu,
        virtio: Mutex::new(RefCell::new(platform.virtio)),
        virtio_devices: platform.virtio_devices.map(|d| Mutex::new(RefCell::new(d))),
        pcie_drp: Mutex::new(RefCell::new(platform.drp_pcie)),
        gty_drp: platform.drp_gty.map(|d| Mutex::new(RefCell::new(d))),
    });

    let dpu = &peripherals.dpu;
    let net = eth::setup(&spawner, platform.eth).await;

    spawner.spawn(watch_pcie_error(dpu).unwrap());
    spawner.spawn(watch_pcie(peripherals).unwrap());
    spawner.spawn(sniffer_task(dpu, net).unwrap());

    // Perform I2C bus scan
    let mut i2c = platform.qsfp_i2c;
    let i2c = if sfp::detect_module(&mut i2c).await {
        sfp::configure_cdr(&mut i2c, false).await;
        Some(i2c)
    } else {
        None
    };

    spawner.spawn(cmd_task(uart_reader, platform.reset, peripherals, i2c).unwrap());

    nic::reset(dpu).await;
    nic::acquire_40g(dpu).await;
    info!("40G link is up");
}

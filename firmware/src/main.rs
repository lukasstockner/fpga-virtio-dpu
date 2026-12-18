#![no_std]
#![no_main]
#![feature(exact_div)]

extern crate alloc;

use alloc::string::String;
use core::cell::RefCell;
use critical_section::Mutex;
use dpu_fw::HexDump;
use dpu_pac::Dpu0;
use embassy_executor::Spawner;
use embassy_futures::select;
use embassy_sync::{
    blocking_mutex::raw::{CriticalSectionRawMutex, RawMutex},
    signal::Signal,
};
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

use crate::virtio::blk::{BlockDevice, VirtioBlk};

mod eth;
mod nic;
mod panic;
mod sfp;
mod sniffer;
mod virtio;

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

fn configure_virtio<D: BlockDevice>(
    virtio: &mut Virtio,
    pcie_drp: &mut PcieDrp,
    dev: &mut VirtioDevice,
    blk: &mut VirtioBlk<D>,
) {
    virtio.set_pcie_vid(0x1AF4);
    virtio.set_pcie_subvid(0x0000);
    for (pf, did) in [0x1041, 0x1041, 0x1041, 0x1042].into_iter().enumerate() {
        virtio.set_pcie_did(pf, did);
        virtio.set_pcie_rev(pf, 1);
        virtio.set_pcie_subdid(pf, did);
        pcie_drp.set_vf_did(pf, did);
    }

    dev.set_num_queues(1);
    dev.set_mandatory_features(virtio::MANDATORY_FEATURES | virtio::blk::MANDATORY_FEATURES);
    dev.set_device_features(virtio::FEATURES | virtio::blk::FEATURES);

    blk.setup_config(dev, &virtio.get_info());
}

static PCIE_UP: Signal<CriticalSectionRawMutex, bool> = Signal::new();

// TODO: Replace with an interrupt
#[embassy_executor::task]
async fn watch_pcie(peripherals: &'static Peripherals) {
    let mut prev_pcie_up = false;
    loop {
        let pcie_up = peripherals.dpu.status_link().read().user_lnk_up().bit();
        if pcie_up != prev_pcie_up {
            PCIE_UP.signal(pcie_up);
            if pcie_up {
                info!("PCIe link is up");
            } else {
                warn!("PCIe link is down");
            }
        }
        prev_pcie_up = pcie_up;
        Timer::after_millis(10).await;
    }
}

#[embassy_executor::task]
async fn bring_up_nic(dpu: &'static Dpu0) {
    nic::reset(dpu).await;
    nic::acquire_40g(dpu).await;
    info!("40G link is up");
}

async fn wait_timer_or_signal<M: RawMutex, T>(timer: Timer, signal: &Signal<M, T>) -> Option<T> {
    match select::select(timer, signal.wait()).await {
        select::Either::First(_) => None,
        select::Either::Second(v) => Some(v),
    }
}

async fn wait_for_pcie_down(timer: Timer) -> bool {
    wait_timer_or_signal(timer, &PCIE_UP).await == Some(false)
}

#[embassy_executor::main]
async fn embassy_main(spawner: Spawner) {
    let platform = Platform::init();

    let (uart_writer, uart_reader) = UART.init(platform.uart).split();
    let uart_writer = UART_WRITER.init(Mutex::new(RefCell::new(uart_writer)));
    dpu_hal::log::setup_logger(uart_writer);

    info!("Basic setup complete!");

    info!("Virtio info: {:?}", platform.virtio.get_info());

    let mut spisdcard = platform.spisdcard;
    let spisdcard = match spisdcard.init().await {
        Ok(()) => {
            info!("SD card initialized");
            Some(spisdcard)
        }
        Err(e) => {
            warn!("Failed to initialize SD card: {e:?}");
            None
        }
    };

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

    spawner.spawn(bring_up_nic(dpu).unwrap());
    spawner.spawn(cmd_task(uart_reader, platform.reset, peripherals, i2c).unwrap());

    let mut dma = platform.virtio_dma;
    let mut virtio_blk = VirtioBlk::new(spisdcard).await;
    loop {
        if PCIE_UP.wait().await {
            critical_section::with(|cs| {
                configure_virtio(
                    &mut peripherals.virtio.borrow_ref_mut(cs),
                    &mut peripherals.pcie_drp.borrow_ref_mut(cs),
                    &mut peripherals.virtio_devices[3].borrow_ref_mut(cs),
                    &mut virtio_blk,
                )
            });

            // Wait for block device to be up
            // TODO: Should be an interrupt
            while critical_section::with(|cs| {
                peripherals.virtio_devices[3]
                    .borrow_ref(cs)
                    .get_device_status()
            }) != 0xf
            {
                if wait_for_pcie_down(Timer::after_millis(10)).await {
                    break;
                }
            }
            info!("Block device is ready!");

            dma.setup_queue(6, 4097);
            loop {
                // Process request if we have one.
                // TODO: Should be an interrupt
                dma.process(async |req| (3, virtio_blk.process(req).await))
                    .await;
                if PCIE_UP.signaled() && !PCIE_UP.wait().await {
                    break;
                }
                embassy_futures::yield_now().await;
            }
            info!("Block device stopped!");
        }
    }
}

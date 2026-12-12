use embassy_futures::select::{Either, select};
use embassy_net_driver_channel::Runner;
use embassy_sync::waitqueue::AtomicWaker;
use embassy_time::Timer;

use crate::interrupt::Plic;

static TX_WAKER: AtomicWaker = AtomicWaker::new();
static RX_WAKER: AtomicWaker = AtomicWaker::new();

const MTU: usize = 1514;

unsafe extern "C" {
    static mut _ethmac_rx_START: u8;
    static mut _ethmac_rx_END: u8;
    static mut _ethmac_tx_START: u8;
    static mut _ethmac_tx_END: u8;
}
const ETHMAC_SLOT_SIZE: usize = 2048;
const ETHMAC_NUM_SLOTS: usize = 2;

fn irq() {
    let mac = unsafe { dpu_pac::Peripherals::steal() }.ethmac;
    // RX interrupt: Is triggered while there's a RX packet to be read, remains active until there no longer is.
    // Acknowledging it pops the packet from the MAC.
    // Therefore: Don't blindly acknowledge here.
    if mac.sram_writer_ev_pending().read().available().bit_is_set() {
        // Disable RX ready IRQ, unless handler re-enables it
        mac.sram_writer_ev_enable()
            .write(|w| w.available().clear_bit());
        // Handle
        RX_WAKER.wake();
    }
    // TX interrupt: Gets triggered (pending -> high) when a packet is done sending (so the slot can be reused).
    // Remains pending until acknowledged.
    // Therefore: If there's a future waiting for a free TX slot, wake it.
    while mac.sram_reader_ev_pending().read().event0().bit_is_set() {
        // Disable TX ready IRQ, unless handler re-enables it
        mac.sram_reader_ev_enable()
            .write(|w| w.event0().clear_bit());
        // Acknowledge
        mac.sram_reader_ev_pending().write(|w| w.event0().set_bit());
        // Handle
        TX_WAKER.wake();
    }
}

struct RxReadyFuture<'a>(&'a dpu_pac::Ethmac);
impl<'a> Future for RxReadyFuture<'a> {
    type Output = ();

    fn poll(
        self: core::pin::Pin<&mut Self>,
        cx: &mut core::task::Context<'_>,
    ) -> core::task::Poll<Self::Output> {
        match self
            .0
            .sram_writer_ev_pending()
            .read()
            .available()
            .bit_is_set()
        {
            true => core::task::Poll::Ready(()),
            false => {
                // Enable RX ready IRQ
                self.0
                    .sram_writer_ev_enable()
                    .write(|w| w.available().set_bit());
                RX_WAKER.register(cx.waker());
                core::task::Poll::Pending
            }
        }
    }
}

struct RxFuture<'m, 'd>(&'m dpu_pac::Ethmac, &'d mut [u8]);
impl<'m, 'd> Future for RxFuture<'m, 'd> {
    type Output = usize;

    fn poll(
        mut self: core::pin::Pin<&mut Self>,
        cx: &mut core::task::Context<'_>,
    ) -> core::task::Poll<Self::Output> {
        if self
            .0
            .sram_writer_ev_pending()
            .read()
            .available()
            .bit_is_set()
        {
            let slot_id = match self.0.sram_writer_slot().read().sram_writer_slot().bit() {
                false => 0,
                true => 1,
            };
            let len = self
                .0
                .sram_writer_length()
                .read()
                .sram_writer_length()
                .bits() as usize;
            let packet = unsafe {
                core::slice::from_raw_parts(
                    (&raw const _ethmac_rx_START).add(ETHMAC_SLOT_SIZE * slot_id),
                    len,
                )
            };
            self.1[0..len].copy_from_slice(packet);
            // Acknowledge
            self.0
                .sram_writer_ev_pending()
                .write(|w| w.available().set_bit());
            core::task::Poll::Ready(len)
        } else {
            // Enable RX ready IRQ
            self.0
                .sram_writer_ev_enable()
                .write(|w| w.available().set_bit());
            RX_WAKER.register(cx.waker());
            core::task::Poll::Pending
        }
    }
}

struct TxFuture<'e, 'd>(&'e mut Eth, &'d [u8]);
impl<'e, 'd> Future for TxFuture<'e, 'd> {
    type Output = ();

    fn poll(
        mut self: core::pin::Pin<&mut Self>,
        cx: &mut core::task::Context<'_>,
    ) -> core::task::Poll<Self::Output> {
        if self
            .0
            .mac
            .sram_reader_ready()
            .read()
            .sram_reader_ready()
            .bit_is_set()
        {
            let len = self.1.len();
            let slot = self.0.tx_slot;
            let slot_id = match slot {
                false => 0,
                true => 1,
            };
            let packet = unsafe {
                core::slice::from_raw_parts_mut(
                    (&raw mut _ethmac_tx_START).add(ETHMAC_SLOT_SIZE * slot_id),
                    len,
                )
            };
            packet.copy_from_slice(self.1);
            self.0
                .mac
                .sram_reader_slot()
                .write(|w| w.sram_reader_slot().bit(slot));
            self.0
                .mac
                .sram_reader_length()
                .write(|w| unsafe { w.sram_reader_length().bits(len as u16) });
            self.0
                .mac
                .sram_reader_start()
                .write(|w| w.sram_reader_start().set_bit());
            self.0.tx_slot = !slot;
            core::task::Poll::Ready(())
        } else {
            // Enable TX ready IRQ
            self.0
                .mac
                .sram_reader_ev_enable()
                .write(|w| w.event0().set_bit());
            TX_WAKER.register(cx.waker());
            core::task::Poll::Pending
        }
    }
}

pub struct Eth {
    mac: dpu_pac::Ethmac,
    phy: dpu_pac::Ethphy,
    tx_slot: bool,
}

impl Eth {
    pub fn new(mac: dpu_pac::Ethmac, phy: dpu_pac::Ethphy) -> Self {
        /* Sanity check */
        assert!(
            unsafe { (&raw const _ethmac_rx_END).offset_from(&raw const _ethmac_rx_START) }
                == (ETHMAC_NUM_SLOTS * ETHMAC_SLOT_SIZE).try_into().unwrap()
        );
        assert!(
            unsafe { (&raw const _ethmac_tx_END).offset_from(&raw const _ethmac_tx_START) }
                == (ETHMAC_NUM_SLOTS * ETHMAC_SLOT_SIZE).try_into().unwrap()
        );
        Self {
            mac,
            phy,
            tx_slot: false,
        }
    }

    pub async fn init(&mut self) {
        // Reset PHY (TODO: Is 200ms really needed? Is taken from LiteX driver.)
        self.phy.crg_reset().write(|w| w.crg_reset().set_bit());
        Timer::after_millis(200).await;
        self.phy.crg_reset().write(|w| w.crg_reset().clear_bit());
        Timer::after_millis(200).await;

        // Check mode
        if self
            .phy
            .mode_detection_mode()
            .read()
            .mode_detection_mode()
            .bit_is_set()
        {
            log::info!("Eth port is in MII mode");
        } else {
            log::info!("Eth port is in GMII mode");
        }

        // Set TX slot
        self.tx_slot = false;
        self.mac
            .sram_reader_slot()
            .write(|w| w.sram_reader_slot().bit(self.tx_slot));

        // Clear pending IRQ
        self.mac
            .sram_reader_ev_pending()
            .write(|w| w.event0().set_bit());
        self.mac
            .sram_writer_ev_pending()
            .write(|w| w.available().set_bit());
        // Enable RX IRQ
        self.mac
            .sram_writer_ev_enable()
            .write(|w| w.available().set_bit());
        // Register IRQ
        Plic::borrow_mut(|p| p.register(dpu_pac::Interrupt::ethmac, irq).unwrap());
    }

    fn tx(&mut self, data: &[u8]) -> impl Future<Output = ()> {
        TxFuture(self, data)
    }

    fn wait_for_rx(&self) -> impl Future<Output = ()> {
        RxReadyFuture(&self.mac)
    }

    fn rx<'d, 's: 'd>(&'s self, data: &'d mut [u8]) -> impl Future<Output = usize> + 'd {
        RxFuture(&self.mac, data)
    }
}

pub struct State(embassy_net_driver_channel::State<MTU, 16, 16>);
impl State {
    pub fn new() -> Self {
        Self(embassy_net_driver_channel::State::new())
    }
}

impl Default for State {
    fn default() -> Self {
        Self::new()
    }
}

pub struct Driver<'a> {
    runner: Runner<'a, MTU>,
    eth: Eth,
}

pub type Device<'a> = embassy_net_driver_channel::Device<'a, MTU>;

impl<'a> Driver<'a> {
    pub fn build(eth: Eth, state: &'a mut State) -> (Self, Device<'a>) {
        let (runner, device) = embassy_net_driver_channel::new(
            &mut state.0,
            embassy_net_driver_channel::driver::HardwareAddress::Ethernet([0xb2; 6]),
        );
        (Driver { runner, eth }, device)
    }

    pub async fn run(mut self) -> () {
        let (state, mut rx, mut tx) = self.runner.split();
        state.set_link_state(embassy_net_driver_channel::driver::LinkState::Up);
        loop {
            match select(
                async {
                    self.eth.wait_for_rx().await;
                    rx.rx_buf().await
                },
                tx.tx_buf(),
            )
            .await
            {
                Either::First(buf) => {
                    let n = self.eth.rx(buf).await;
                    rx.rx_done(n);
                }
                Either::Second(buf) => {
                    self.eth.tx(buf).await;
                    tx.tx_done();
                }
            }
        }
    }
}

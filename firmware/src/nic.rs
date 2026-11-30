use core::fmt::{Binary, Debug};

use dpu_pac::{
    Dpu0,
    generic::{R as PacR, RegisterSpec},
};
use embassy_time::Timer;
use log::debug;

async fn check_status<S: RegisterSpec<Ux: Binary>>(
    step: &str,
    mut read: impl FnMut() -> PacR<S>,
    check: impl Fn(&PacR<S>) -> bool,
) where
    PacR<S>: Debug,
{
    loop {
        let status = read();
        if check(&status) {
            debug!("Have {step}!");
            break;
        }
        debug!("Waiting for {step}, status is {:x?}", status);
        Timer::after_millis(100).await;
    }
}

pub async fn reset(dpu: &Dpu0) {
    dpu.command().modify(|_, w| w.reset_pma().set_bit());
    Timer::after_millis(10).await;
    dpu.command().modify(|_, w| w.reset_pma().clear_bit());
    Timer::after_millis(10).await;
}

/// Acquire 40GBASE-R signal
pub async fn acquire_40g(dpu: &Dpu0) {
    let pma = || dpu.status_pma().read();
    let pcs = || dpu.status_pcs().read();
    dpu.command().modify(|_, w| w.autoneg().clear_bit());
    check_status("QPLL", || dpu.status_pma().read(), |s| s.qpll_lock().bit()).await;
    check_status("TX clock", pma, |s| s.tx_clock().bit()).await;
    check_status("TX", pma, |s| s.tx_running().bits() == 0xf).await;
    check_status("RX clock", pma, |s| s.rx_clock().bits() == 0xf).await;
    check_status("RX", pma, |s| s.rx_running().bits() == 0xf).await;
    check_status("block", pcs, |s| s.block_lock().bits() == 0xf).await;
    check_status("marker", pcs, |s| s.marker_lock().bits() == 0xf).await;
    check_status("alignment", pcs, |s| s.aligned().bit()).await;
}

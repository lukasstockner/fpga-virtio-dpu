use core::{cell::RefCell, task::Waker};

use embassy_sync::blocking_mutex::{Mutex, raw::CriticalSectionRawMutex};
use embassy_time_driver::Driver as _;
use embassy_time_queue_utils::Queue;
use riscv_peripheral::clint_codegen;

clint_codegen!(CLINT, base 0xf0010000, mtime_freq 300_000_000); // TODO: Pull from config somehow!

pub fn setup() {
    let clint = CLINT::new();
    clint.mtimer().mtimecmp0().write(u64::MAX);
    unsafe { clint.mtimer().enable() };
}

struct LitexTimer{
    queue: Mutex<CriticalSectionRawMutex, RefCell<Queue>>,
}

impl LitexTimer {
    fn set_alarm(&self, ts: u64) -> bool {
        if ts <= self.now() {
            false
        } else {
            CLINT::new().mtimer().mtimecmp0().write(ts);
            ts > self.now()
        }
    }
}

impl embassy_time_driver::Driver for LitexTimer {
    fn now(&self) -> u64 {
        CLINT::new().mtimer().mtime().read()
    }

    fn schedule_wake(&self, at: u64, waker: &Waker) {
        critical_section::with(|cs| {
            let mut queue = self.queue.borrow(cs).borrow_mut();
            if queue.schedule_wake(at, waker) {
                while !self.set_alarm(queue.next_expiration(self.now())) {}
            }
        })
    }
}

#[riscv_rt::core_interrupt(riscv::interrupt::Interrupt::MachineTimer)]
fn clint_timer_isr() {
    CLINT::new().mtimer().mtimecmp0().write(u64::MAX);
    critical_section::with(|cs| {
        let mut queue = DRIVER.queue.borrow(cs).borrow_mut();
        while !DRIVER.set_alarm(queue.next_expiration(DRIVER.now())) {}
    });
}

embassy_time_driver::time_driver_impl!(static DRIVER: LitexTimer = LitexTimer{queue: Mutex::new(RefCell::new(Queue::new()))});

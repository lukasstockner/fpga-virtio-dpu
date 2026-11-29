pub unsafe fn reset_soc() -> ! {
    loop {
        unsafe { dpu_pac::Peripherals::steal() }
            .ctrl
            .reset()
            .write(|w| w.soc_rst().set_bit());
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn abort() -> ! {
    riscv::interrupt::disable();

    let peripherals = unsafe { dpu_pac::Peripherals::steal() };
    peripherals.timer0.reload().write(|w| unsafe { w.bits(0) });
    const TICKS_PER_BLINK: u32 = 50_000_000;
    loop {
        for val in [0x0, 0xff] {
            unsafe {
                peripherals.timer0.en().write(|w| w.bits(0));
                peripherals.timer0.load().write(|w| w.bits(TICKS_PER_BLINK));
                peripherals.timer0.en().write(|w| w.bits(1));
                peripherals.timer0.update_value().write(|w| w.bits(1));
                while peripherals.timer0.value().read().bits() > 0 {
                    peripherals.timer0.update_value().write(|w| w.bits(1));
                }
            }
            peripherals
                .leds
                .out()
                .write(|w| unsafe { w.out().bits(val) });
        }
    }
}

#[panic_handler]
fn panic(info: &core::panic::PanicInfo) -> ! {
    riscv::interrupt::disable();

    log::error!("\n\n\n===== ENCOUNTERED PANIC =====\n\n{info}\n");

    unsafe { reset_soc() };
}

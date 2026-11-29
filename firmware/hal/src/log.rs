use core::cell::RefCell;

use embedded_io::Write as _;
use static_cell::StaticCell;

use crate::uart::{UartWriter};

struct UartLogger {
    uart: &'static critical_section::Mutex<RefCell<UartWriter<'static>>>,
}

impl log::Log for UartLogger {
    fn enabled(&self, _metadata: &log::Metadata) -> bool {
        true
    }

    fn log(&self, record: &log::Record) {
        const RESET: &str = "\u{001B}[0m";
        const RED: &str = "\u{001B}[31m";
        const GREEN: &str = "\u{001B}[32m";
        const YELLOW: &str = "\u{001B}[33m";
        const BLUE: &str = "\u{001B}[34m";
        const CYAN: &str = "\u{001B}[35m";

        let color = match record.level() {
            log::Level::Error => RED,
            log::Level::Warn => YELLOW,
            log::Level::Info => GREEN,
            log::Level::Debug => BLUE,
            log::Level::Trace => CYAN,
        };

        critical_section::with(|cs| {
            self.uart.borrow_ref_mut(cs).write_fmt(format_args!(
                "{}{} - {}{}\n",
                color,
                record.level(),
                record.args(),
                RESET
            ))
            .unwrap();
        });
    }

    fn flush(&self) {
        critical_section::with(|cs| {
            self.uart.borrow_ref_mut(cs).flush().unwrap();
        });
    }
}

static LOGGER: StaticCell<UartLogger> = StaticCell::new();

pub fn setup_logger(uart: &'static critical_section::Mutex<RefCell<UartWriter<'static>>>) {
    log::set_logger(LOGGER.init(UartLogger {uart})).unwrap();
    log::set_max_level(log::LevelFilter::Debug);
}

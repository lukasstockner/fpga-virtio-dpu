use core::{cell::RefCell, fmt::Debug};
use embedded_io::Write as _;
use dpu_pac::interrupt::Interrupt as InterruptCode;
use riscv::interrupt::Interrupt::MachineExternal;

const PLIC_BASE: *mut u32 = 0xf0c00000 as *mut u32;
const PLIC_ENABLED: *mut u32 = 0xf0c02000 as *mut u32;
const PLIC_THRSHLD: *mut u32 = 0xf0e00000 as *mut u32;
const PLIC_CLAIM: *mut u32 = 0xf0e00004 as *mut u32;

const NUM_INTERRUPTS: usize = 32;

static PLIC: critical_section::Mutex<RefCell<Option<Plic>>> =
    critical_section::Mutex::new(RefCell::new(None));

pub struct Plic {
    handlers: [Option<fn()>; NUM_INTERRUPTS],
}

pub enum InterruptError {
    CodeTooBig,
}
impl Debug for InterruptError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            Self::CodeTooBig => write!(f, "CodeTooBig"),
        }
    }
}

impl Plic {
    fn new() -> Self {
        for i in 0..NUM_INTERRUPTS {
            if let Ok(code) = i.try_into()
                && InterruptCode::try_from(code).is_ok()
            {
                unsafe { core::ptr::write_volatile(PLIC_BASE.add(code as usize), 1) };
            }
        }
        unsafe { core::ptr::write_volatile(PLIC_ENABLED, 0) };
        unsafe { core::ptr::write_volatile(PLIC_THRSHLD, 0) };
        Plic {
            handlers: [None; _],
        }
    }

    pub fn borrow(f: impl Fn(&Self)) {
        critical_section::with(|cs| {
            if let Some(plic) = PLIC.borrow_ref(cs).as_ref() {
                f(plic)
            }
        })
    }

    pub fn borrow_mut(f: impl Fn(&mut Self)) {
        critical_section::with(|cs| {
            if let Some(plic) = PLIC.borrow_ref_mut(cs).as_mut() {
                f(plic)
            }
        })
    }

    pub fn setup() -> bool {
        critical_section::with(|cs| {
            let mut plic_ref = PLIC.borrow_ref_mut(cs);
            match plic_ref.as_ref() {
                Some(_) => false,
                None => {
                    plic_ref.replace(Self::new());
                    true
                }
            }
        })
    }

    pub fn enable(&mut self) {
        unsafe { riscv::register::mie::set_mext() };
    }

    pub fn disable(&mut self) {
        unsafe { riscv::register::mie::clear_mext() };
    }

    pub fn register(&mut self, code: InterruptCode, handler: fn()) -> Result<(), InterruptError> {
        match self.handlers.get_mut(code as usize) {
            Some(entry) => *entry = Some(handler),
            None => return Err(InterruptError::CodeTooBig),
        };
        let enabled = unsafe { core::ptr::read_volatile(PLIC_ENABLED) };
        let enabled = enabled | 1 << (code as usize);
        unsafe { core::ptr::write_volatile(PLIC_ENABLED, enabled) };
        Ok(())
    }

    pub fn deregister(&mut self, code: InterruptCode) -> Result<(), InterruptError> {
        match self.handlers.get_mut(code as usize) {
            Some(entry) => *entry = None,
            None => return Err(InterruptError::CodeTooBig),
        };
        self.handlers[code as usize] = None;
        let enabled = unsafe { core::ptr::read_volatile(PLIC_ENABLED) };
        let enabled = enabled & !(1 << (code as usize));
        unsafe { core::ptr::write_volatile(PLIC_ENABLED, enabled) };
        Ok(())
    }

    fn isr(&self) {
        loop {
            // Fetch next
            let claim = unsafe { core::ptr::read_volatile(PLIC_CLAIM) };
            if claim == 0 {
                break;
            };
            if let Ok(claim) = claim.try_into()
                && let Some(Some(handler)) = self.handlers.get::<usize>(claim)
            {
                handler();
            } else {
                unsafe { crate::uart::Uart::steal_emergency() }
                    .write_fmt(format_args!("UNKNOWN PLIC IRQ {claim}\n"))
                    .unwrap();
            }
            // Acknowledge
            unsafe {
                core::ptr::write_volatile(PLIC_CLAIM, claim);
            }
        }
    }
}

#[riscv_rt::core_interrupt(MachineExternal)]
fn plic_isr() {
    critical_section::with(|cs| {
        if let Some(plic) = PLIC.borrow_ref(cs).as_ref() {
            plic.isr()
        }
    })
}

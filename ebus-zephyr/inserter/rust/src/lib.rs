//! C interface to ebus-core, declared in ../../src/ebus.h.

#![no_std]

use core::cell::UnsafeCell;
use core::fmt::{self, Write};
use core::slice;
use ebus_core::{parse, Framer, InfluxLines, Line, DEFINITIONS};

const NONE: i32 = 0;
const FRAME: i32 = 1;
const OVERFLOW: i32 = -1;

const DECODED: i32 = 0;
const UNKNOWN: i32 = 1;
const INVALID: i32 = 2;

const NO_SPACE: i32 = -1;

extern "C" {
    fn ebus_panic(line: u32) -> !;
}

#[panic_handler]
fn panic(info: &core::panic::PanicInfo) -> ! {
    let line = info.location().map_or(0, |l| l.line());
    unsafe { ebus_panic(line) }
}

struct Global(UnsafeCell<Framer>);

// ebus.h requires all calls of ebus_push() to come from one thread.
unsafe impl Sync for Global {}

static FRAMER: Global = Global(UnsafeCell::new(Framer::new()));

/// Writes a NUL-terminated string and cuts it off when the buffer is full.
struct CString<'a> {
    buffer: &'a mut [u8],
    len: usize,
}

impl Write for CString<'_> {
    fn write_str(&mut self, s: &str) -> fmt::Result {
        let free = self.buffer.len() - self.len - 1;
        let n = s.len().min(free);
        self.buffer[self.len..self.len + n].copy_from_slice(&s.as_bytes()[..n]);
        self.len += n;
        self.buffer[self.len] = 0;
        if n < s.len() {
            return Err(fmt::Error);
        }
        Ok(())
    }
}

/// # Safety
/// See ebus.h: `data` and `len` are valid pointers, all calls come from one thread.
#[no_mangle]
pub unsafe extern "C" fn ebus_push(byte: u8, data: *mut *const u8, len: *mut usize) -> i32 {
    let framer = &mut *FRAMER.0.get();
    match framer.push(byte) {
        None => NONE,
        Some(Err(_)) => OVERFLOW,
        Some(Ok(frame)) => {
            *data = frame.as_ptr();
            *len = frame.len();
            FRAME
        }
    }
}

/// # Safety
/// See ebus.h: `data` has `len` bytes, `text` has room for `size` > 0 bytes.
#[no_mangle]
pub unsafe extern "C" fn ebus_decode(
    data: *const u8,
    len: usize,
    text: *mut u8,
    size: usize,
) -> i32 {
    text.write_bytes(0, size);
    let mut out = CString {
        buffer: slice::from_raw_parts_mut(text, size),
        len: 0,
    };
    // The only possible error is text that was cut off
    match parse(slice::from_raw_parts(data, len)) {
        Err(err) => {
            let _ = write!(out, "{:x?}", err);
            INVALID
        }
        Ok(telegram) => match DEFINITIONS.packet(telegram.primary, telegram.secondary) {
            None => {
                let _ = write!(out, "{:?}", telegram);
                UNKNOWN
            }
            Some(packet) => {
                let _ = write!(
                    out,
                    "{}",
                    Line {
                        definitions: &DEFINITIONS,
                        packet,
                        telegram: &telegram,
                    }
                );
                DECODED
            }
        },
    }
}

/// # Safety
/// See ebus.h: `data` has `len` bytes, `text` has room for `size` > 0 bytes.
#[no_mangle]
pub unsafe extern "C" fn ebus_influx_lines(
    data: *const u8,
    len: usize,
    time: u64,
    text: *mut u8,
    size: usize,
) -> i32 {
    text.write_bytes(0, 1);
    let telegram = match parse(slice::from_raw_parts(data, len)) {
        Err(_) => return 0,
        Ok(telegram) => telegram,
    };
    let packet = match DEFINITIONS.packet(telegram.primary, telegram.secondary) {
        None => return 0,
        Some(packet) => packet,
    };
    let mut out = CString {
        buffer: slice::from_raw_parts_mut(text, size),
        len: 0,
    };
    let lines = InfluxLines {
        definitions: &DEFINITIONS,
        packet,
        telegram: &telegram,
        time: Some(time),
    };
    match write!(out, "{}", lines) {
        Ok(()) => out.len as i32,
        Err(_) => {
            out.buffer[0] = 0;
            NO_SPACE
        }
    }
}

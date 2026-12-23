//! eBUS telegram parser and decoder.
//!
//! Works without std and without heap, so that the same code runs in the
//! command line tool and on a microcontroller. The packet definitions are
//! generated from ebus-xml/ebus.xml at build time.

#![cfg_attr(not(any(test, feature = "xml")), no_std)]

mod buffer;
mod crc;
pub mod decode;
pub mod definitions;
mod framer;
mod influx;
mod line;
pub mod telegram;
#[cfg(feature = "xml")]
pub mod xml;

pub use framer::{Framer, Overflow};
pub use influx::InfluxLines;
pub use line::Line;
pub use telegram::{parse, Telegram};

/// Longest supported telegram in bytes as seen on the wire, without SYN.
/// eBUS allows 16 data bytes per direction; the longest one in the recorded
/// dumps has 28 bytes in total.
pub const MAX_TELEGRAM: usize = 128;

pub const SYN: u8 = 0xaa;

/// The definitions from ebus-xml/ebus.xml.
pub static DEFINITIONS: definitions::Definitions<'static> = {
    use definitions::*;
    include!(concat!(env!("OUT_DIR"), "/definitions.rs"))
};

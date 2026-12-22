use crate::decode::decode;
use crate::definitions::{Definitions, Packet};
use crate::telegram::Telegram;
use core::fmt;

/// Shows a decoded telegram as one line of text.
pub struct Line<'a> {
    pub definitions: &'a Definitions<'a>,
    pub packet: &'a Packet<'a>,
    pub telegram: &'a Telegram,
}

struct DeviceName<'a>(&'a Definitions<'a>, u8);

impl fmt::Display for DeviceName<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0.device_name(self.1) {
            Some(name) => f.write_str(name),
            None => write!(f, "{:#02x}", self.1),
        }
    }
}

impl fmt::Display for Line<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{} -> {}: {} ",
            DeviceName(self.definitions, self.telegram.source),
            DeviceName(self.definitions, self.telegram.destination),
            self.packet.name
        )?;
        for (i, field) in self.packet.fields.iter().enumerate() {
            if i > 0 {
                f.write_str(", ")?;
            }
            match decode(field, self.telegram) {
                Some(value) => write!(f, "{}={}", field.name, value)?,
                None => write!(f, "{}=<>", field.name)?,
            }
        }
        Ok(())
    }
}

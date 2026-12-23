use crate::decode::{decode, enum_value, Value};
use crate::definitions::{Definitions, Field, Kind, Packet};
use crate::telegram::Telegram;
use core::fmt;

/// Formats a decoded telegram for InfluxDB, one line per value:
///
/// `heizkreisregler2.sollwertuebertragungRegler.TK_soll,type=data2b value=51.10`
///
/// The lines are the same as those of ebus-racket, so that existing databases and
/// queries can still be used. Like there, text and replacement values (Ersatzwert)
/// are left out, and so are telegrams from unknown devices.
pub struct InfluxLines<'a> {
    pub definitions: &'a Definitions<'a>,
    pub packet: &'a Packet<'a>,
    pub telegram: &'a Telegram,
    /// Nanoseconds since 1970. Without it InfluxDB uses the time of arrival.
    pub time: Option<u64>,
}

fn type_name(kind: Kind) -> Option<&'static str> {
    match kind {
        Kind::Byte => Some("byte"),
        Kind::Data1b => Some("data1b"),
        Kind::Data1c => Some("data1c"),
        Kind::Data2b => Some("data2b"),
        Kind::Data2c => Some("data2c"),
        Kind::ByteEnum(_) => Some("byteEnum"),
        Kind::Bcd => Some("bcd"),
        Kind::Bit => Some("bit"),
        Kind::Word => Some("word"),
        Kind::Text(_) => None,
    }
}

impl InfluxLines<'_> {
    fn line(
        &self,
        f: &mut fmt::Formatter<'_>,
        source: &str,
        field: &Field,
        type_name: &str,
        value: fmt::Arguments,
    ) -> fmt::Result {
        write!(
            f,
            "{}.{}.{},type={} value={}",
            source, self.packet.name, field.name, type_name, value
        )?;
        if let Some(time) = self.time {
            write!(f, " {}", time)?;
        }
        f.write_str("\n")
    }
}

impl fmt::Display for InfluxLines<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let source = match self.definitions.device_name(self.telegram.source) {
            Some(name) => name,
            None => return Ok(()),
        };
        for field in self.packet.fields {
            let type_name = match type_name(field.kind) {
                Some(name) => name,
                None => continue,
            };
            let mut line = |value: fmt::Arguments| self.line(f, source, field, type_name, value);
            match decode(field, self.telegram) {
                Some(Value::Bool(v)) => line(format_args!("{}", v as u8))?,
                Some(Value::I8(v)) => line(format_args!("{}", v))?,
                Some(Value::U8(v)) => line(format_args!("{}", v))?,
                Some(Value::U16(v)) => line(format_args!("{}", v))?,
                Some(Value::F32(v)) => line(format_args!("{:.2}", v))?,
                // ebus-racket doubles the quotes, so in the database they are
                // part of the value: "heizbetrieb"
                Some(Value::Name(v)) => line(format_args!("\"\"{}\"\"", v))?,
                Some(Value::Text(_)) => (),
                None => {
                    if let Some(v) = enum_value(field, self.telegram) {
                        line(format_args!("\"\"<undefined:{}>\"\"", v))?
                    }
                }
            }
        }
        Ok(())
    }
}

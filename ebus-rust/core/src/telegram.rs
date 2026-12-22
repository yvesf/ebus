use crate::buffer::Buffer;
use crate::crc;
use core::fmt;

const EBUS_ESCAPE: u8 = 0xa9;
const EBUS_ACKOK: u8 = 0x00;

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Error {
    /// The telegram ends too early.
    Truncated,
    /// 0xa9 is followed by something other than 0x00 or 0x01.
    InvalidEscape,
    /// Wrong CRC in the master's part.
    Crc { expected: u8 },
    /// Wrong CRC in the slave's answer.
    SlaveCrc { expected: u8 },
}

/// The slave's answer
#[derive(Clone)]
pub struct Answer {
    /// Un-escaped payload
    pub payload: Buffer,
    pub crc: u8,
}

/// A telegram with valid CRCs
#[derive(Clone)]
pub struct Telegram {
    pub source: u8,
    pub destination: u8,
    pub primary: u8,
    pub secondary: u8,
    /// Un-escaped payload
    pub payload: Buffer,
    pub crc: u8,
    pub answer: Option<Answer>,
}

impl fmt::Debug for Telegram {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut s = f.debug_struct("Packet");
        s.field("source", &format_args!("{:#04x}", self.source))
            .field("destination", &format_args!("{:#04x}", self.destination))
            .field("primary", &format_args!("{:#04x}", self.primary))
            .field("secondary", &format_args!("{:#04x}", self.secondary))
            .field("payload", &format_args!("{:02x?}", self.payload))
            .field("crc", &format_args!("{:#04x}", self.crc));
        if let Some(answer) = &self.answer {
            s.field("payload_slave", &format_args!("{:02x?}", answer.payload))
                .field("crc_slave", &format_args!("{:#04x}", answer.crc));
        }
        s.finish()
    }
}

/// Reads un-escaped bytes. An escape sequence stands for one byte, also in
/// the length of a payload, but the CRC covers the bytes as sent on the bus.
struct Reader<'a> {
    data: &'a [u8],
    crc: u8,
}

impl<'a> Reader<'a> {
    fn new(data: &'a [u8]) -> Self {
        Reader { data, crc: 0 }
    }

    fn raw(&mut self) -> Result<u8, Error> {
        let (first, rest) = self.data.split_first().ok_or(Error::Truncated)?;
        self.data = rest;
        self.crc = crc::update(self.crc, *first);
        Ok(*first)
    }

    fn byte(&mut self) -> Result<u8, Error> {
        match self.raw()? {
            EBUS_ESCAPE => match self.raw()? {
                0x00 => Ok(EBUS_ESCAPE),
                0x01 => Ok(crate::SYN),
                _ => Err(Error::InvalidEscape),
            },
            byte => Ok(byte),
        }
    }

    fn payload(&mut self) -> Result<Buffer, Error> {
        let mut payload = Buffer::new();
        for _ in 0..self.byte()? {
            if !payload.push(self.byte()?) {
                return Err(Error::Truncated);
            }
        }
        Ok(payload)
    }

    /// Reads a CRC byte. Returns it together with the expected value.
    fn crc(&mut self) -> Result<(u8, u8), Error> {
        let expected = self.crc;
        let crc = self.byte()?;
        self.crc = 0;
        Ok((crc, expected))
    }
}

/// Parses the bytes between two SYNs and checks the CRCs.
pub fn parse(data: &[u8]) -> Result<Telegram, Error> {
    let mut r = Reader::new(data);
    let source = r.byte()?;
    let destination = r.byte()?;
    let primary = r.byte()?;
    let secondary = r.byte()?;
    let payload = r.payload()?;
    let (crc, expected) = r.crc()?;
    if crc != expected {
        return Err(Error::Crc { expected });
    }

    // A missing ACK is tolerated
    let rest = r.data.strip_prefix(&[EBUS_ACKOK]).unwrap_or(r.data);
    let answer = if rest.is_empty() {
        None
    } else {
        let mut r = Reader::new(rest);
        let payload = r.payload()?;
        let (crc, expected) = r.crc()?;
        if crc != expected {
            return Err(Error::SlaveCrc { expected });
        }
        Some(Answer { payload, crc })
    };

    Ok(Telegram {
        source,
        destination,
        primary,
        secondary,
        payload,
        crc,
        answer,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn master_to_master() {
        let t = parse(&[
            0x03, 0xf1, 0x08, 0x00, 0x08, 0x00, 0x14, 0x00, 0x13, 0x80, 0x00, 0x00, 0x0f, 0xc7,
            0x00,
        ])
        .unwrap();
        assert_eq!(t.source, 0x03);
        assert_eq!(t.destination, 0xf1);
        assert_eq!(t.primary, 0x08);
        assert_eq!(t.secondary, 0x00);
        assert_eq!(t.crc, 0xc7);
        assert_eq!(*t.payload, [0x00, 0x14, 0x00, 0x13, 0x80, 0x00, 0x00, 0x0f]);
        assert!(t.answer.is_none());
    }

    #[test]
    fn valid_crcs() {
        let telegrams = [
            &[
                0x10, 0x03, 0x08, 0x00, 0x08, 0x00, 0x05, 0x00, 0x13, 0x80, 0x40, 0x00, 0x0a, 0x71,
                0x00,
            ][..],
            &[
                0x10, 0x03, 0x05, 0x07, 0x09, 0x00, 0x01, 0x50, 0x00, 0x01, 0x00, 0xff, 0x14, 0xff,
                0xa6, 0x00,
            ][..],
            &[
                0xf1, 0xfe, 0x05, 0x03, 0x08, 0x01, 0x00, 0x40, 0xff, 0x30, 0xff, 0x00, 0x13, 0xd8,
                0x00,
            ][..],
            &[
                0x03, 0xfe, 0x05, 0x03, 0x08, 0x01, 0x00, 0x00, 0x00, 0x30, 0x17, 0x33, 0x13, 0x82,
                0x00,
            ][..],
            // broadcast without ACK
            &[
                0xf1, 0xfe, 0x08, 0x00, 0x08, 0xcd, 0x34, 0x80, 0x04, 0x00, 0xa0, 0x00, 0x32, 0xbc,
            ][..],
        ];
        for t in &telegrams {
            assert!(parse(t).is_ok(), "{:02x?}", t);
        }
    }

    #[test]
    fn escape_counts_as_one_byte() {
        // from doc/dump_2011-12-17_23-04-00.bin, length 9
        let t = parse(&[
            0x10, 0x03, 0x05, 0x07, 0x09, 0xa9, 0x01, 0x01, 0x88, 0x02, 0x00, 0x80, 0xff, 0x14,
            0xff, 0xb4, 0x00,
        ])
        .unwrap();
        assert_eq!(
            *t.payload,
            [0xaa, 0x01, 0x88, 0x02, 0x00, 0x80, 0xff, 0x14, 0xff]
        );
    }

    #[test]
    fn escape_in_answer() {
        // from doc/sample_dump_2.bin
        let t = parse(&[
            0x30, 0x76, 0x50, 0x22, 0x03, 0x57, 0x44, 0x03, 0xa9, 0x01, 0x00, 0x02, 0x00, 0x80,
            0xac, 0x00,
        ])
        .unwrap();
        assert_eq!(*t.payload, [0x57, 0x44, 0x03]);
        assert_eq!(t.crc, 0xaa);
        assert_eq!(*t.answer.unwrap().payload, [0x00, 0x80]);
    }

    #[test]
    fn errors() {
        let good = [
            0x70, 0x51, 0x50, 0x14, 0x07, 0x13, 0x00, 0x31, 0xcd, 0x1f, 0x00, 0x64, 0x3a, 0x00,
            0x09, 0x00, 0xa1, 0xcd, 0x31, 0x00, 0xd8, 0x06, 0x96, 0x00, 0xbf, 0x00,
        ];
        assert_eq!(parse(&good).unwrap().answer.unwrap().payload.len(), 9);

        let mut master = good;
        master[7] ^= 1;
        assert!(matches!(parse(&master), Err(Error::Crc { .. })));

        let mut slave = good;
        slave[17] ^= 1;
        assert!(matches!(parse(&slave), Err(Error::SlaveCrc { .. })));

        assert_eq!(parse(&good[..10]).err(), Some(Error::Truncated));
        assert_eq!(parse(&[]).err(), Some(Error::Truncated));
        assert_eq!(
            parse(&[0x10, 0x03, 0xa9, 0x02]).err(),
            Some(Error::InvalidEscape)
        );
    }
}

//! Devices and packets, as described in ebus-xml/ebus.xml.
//!
//! Also included by build.rs, which generates `DEFINITIONS` in lib.rs.

/// Which part of a packet a field is read from: the master's payload
/// or the payload of the slave's answer (`from="slave"`).
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Source {
    Master,
    Slave,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct EnumOption<'a> {
    pub value: u8,
    pub name: &'a str,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Kind<'a> {
    Byte,
    Data1b,
    Data1c,
    Data2b,
    Data2c,
    ByteEnum(&'a [EnumOption<'a>]),
    Bcd,
    Bit,
    Word,
    /// Text with the given length in bytes
    Text(u8),
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Field<'a> {
    pub offset: u8,
    pub name: &'a str,
    pub source: Source,
    pub kind: Kind<'a>,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Packet<'a> {
    pub primary: u8,
    pub secondary: u8,
    pub name: &'a str,
    pub fields: &'a [Field<'a>],
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Device<'a> {
    pub address: u8,
    pub name: &'a str,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Definitions<'a> {
    pub devices: &'a [Device<'a>],
    pub packets: &'a [Packet<'a>],
}

impl<'a> Definitions<'a> {
    pub fn device_name(&self, address: u8) -> Option<&'a str> {
        self.devices
            .iter()
            .find(|d| d.address == address)
            .map(|d| d.name)
    }

    pub fn packet(&self, primary: u8, secondary: u8) -> Option<&'a Packet<'a>> {
        self.packets
            .iter()
            .find(|p| p.primary == primary && p.secondary == secondary)
    }
}

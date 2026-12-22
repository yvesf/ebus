//! The XML file format of ebus-xml/ebus.xml.
//!
//! Also included by build.rs.

use super::definitions;
use quick_xml::de::from_reader;
use serde::Deserialize;

pub fn read_config(xml: &[u8]) -> Result<Ebus, String> {
    let ebus_configuration = from_reader(xml).map_err(|e| format!("failed to read xml: {}", e))?;
    Ok(ebus_configuration)
}

#[derive(Debug, Deserialize, PartialEq)]
pub struct Description {
    pub lang: String,
    #[serde(rename = "$value")]
    pub text: String,
}

#[derive(Debug, Deserialize, PartialEq)]
#[serde(rename_all = "lowercase")]
pub enum DeviceType {
    Master,
    Slave,
    Broadcast,
}

#[derive(Debug, Deserialize, PartialEq)]
pub struct Device {
    pub address: u8,
    #[serde(rename = "type", default)]
    pub device_type: Option<DeviceType>,
    pub name: String,
    #[serde(rename = "description", default)]
    pub descriptions: Vec<Description>,
}

#[derive(Debug, Deserialize, PartialEq)]
pub struct Devices {
    #[serde(rename = "device", default)]
    pub devices: Vec<Device>,
}

#[derive(Debug, Deserialize, PartialEq, Clone)]
pub struct ByteEnumOption {
    pub value: u8,
    pub name: String,
}

#[derive(Debug, Deserialize, PartialEq, Clone)]
pub struct ByteEnumList(pub Vec<ByteEnumOption>);

/// Which part of a packet a field is read from: the master's payload
/// (the default) or the payload of the slave's answer (`from="slave"`).
#[derive(Debug, Deserialize, PartialEq, Clone, Copy)]
#[serde(rename_all = "lowercase")]
pub enum FieldSource {
    Master,
    Slave,
}

impl Default for FieldSource {
    fn default() -> Self {
        FieldSource::Master
    }
}

#[derive(Debug, Deserialize, PartialEq, Clone)]
pub enum PacketField {
    #[serde(rename = "byte")]
    Byte {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
    },
    #[serde(rename = "data1b")]
    Data1b {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
    },
    #[serde(rename = "data1c")]
    Data1c {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
    },
    #[serde(rename = "data2b")]
    Data2b {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
    },
    #[serde(rename = "data2c")]
    Data2c {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
    },
    #[serde(rename = "byteEnum")]
    ByteEnum {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
        #[serde(rename = "option")]
        options: ByteEnumList,
    },
    #[serde(rename = "bcd")]
    Bcd {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
    },
    #[serde(rename = "bit")]
    Bit {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
    },
    #[serde(rename = "word")]
    Word {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
    },
    #[serde(rename = "string")]
    String {
        offset: u8,
        name: String,
        #[serde(default)]
        from: FieldSource,
        length: u8,
    },
}

#[derive(Debug, Deserialize, PartialEq)]
pub struct PacketFields {
    #[serde(rename = "$value")]
    pub fields: Option<Vec<PacketField>>,
}

#[derive(Debug, Deserialize, PartialEq)]
pub struct Packet {
    pub primary: u8,
    pub secondary: u8,
    pub name: String,
    #[serde(rename = "description", default)]
    pub descriptions: Vec<Description>,
    pub fields: PacketFields,
}

#[derive(Debug, Deserialize, PartialEq)]
pub struct Packets {
    #[serde(rename = "packet", default)]
    pub packets: Vec<Packet>,
}

#[derive(Debug, Deserialize, PartialEq)]
pub struct Ebus {
    pub devices: Devices,
    pub packets: Packets,
}

fn leak<T>(items: Vec<T>) -> &'static [T] {
    Box::leak(items.into_boxed_slice())
}

fn leak_str(s: String) -> &'static str {
    Box::leak(s.into_boxed_str())
}

impl Ebus {
    /// Converts to the form used for decoding. The definitions are needed
    /// until the program ends, so their memory is never freed.
    pub fn into_definitions(self) -> definitions::Definitions<'static> {
        definitions::Definitions {
            devices: leak(
                self.devices
                    .devices
                    .into_iter()
                    .map(|d| definitions::Device {
                        address: d.address,
                        name: leak_str(d.name),
                    })
                    .collect(),
            ),
            packets: leak(
                self.packets
                    .packets
                    .into_iter()
                    .map(|p| definitions::Packet {
                        primary: p.primary,
                        secondary: p.secondary,
                        name: leak_str(p.name),
                        fields: leak(
                            p.fields
                                .fields
                                .unwrap_or_default()
                                .into_iter()
                                .map(PacketField::into_definition)
                                .collect(),
                        ),
                    })
                    .collect(),
            ),
        }
    }
}

impl PacketField {
    fn into_definition(self) -> definitions::Field<'static> {
        use definitions::Kind;
        let (offset, name, from, kind) = match self {
            PacketField::Byte { offset, name, from } => (offset, name, from, Kind::Byte),
            PacketField::Data1b { offset, name, from } => (offset, name, from, Kind::Data1b),
            PacketField::Data1c { offset, name, from } => (offset, name, from, Kind::Data1c),
            PacketField::Data2b { offset, name, from } => (offset, name, from, Kind::Data2b),
            PacketField::Data2c { offset, name, from } => (offset, name, from, Kind::Data2c),
            PacketField::Bcd { offset, name, from } => (offset, name, from, Kind::Bcd),
            PacketField::Bit { offset, name, from } => (offset, name, from, Kind::Bit),
            PacketField::Word { offset, name, from } => (offset, name, from, Kind::Word),
            PacketField::String {
                offset,
                name,
                from,
                length,
            } => (offset, name, from, Kind::Text(length)),
            PacketField::ByteEnum {
                offset,
                name,
                from,
                options,
            } => {
                let options = options
                    .0
                    .into_iter()
                    .map(|o| definitions::EnumOption {
                        value: o.value,
                        name: leak_str(o.name),
                    })
                    .collect();
                (offset, name, from, Kind::ByteEnum(leak(options)))
            }
        };
        definitions::Field {
            offset,
            name: leak_str(name),
            source: match from {
                FieldSource::Master => definitions::Source::Master,
                FieldSource::Slave => definitions::Source::Slave,
            },
            kind,
        }
    }
}

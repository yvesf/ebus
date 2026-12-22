extern crate bytes;
extern crate env_logger;
extern crate log;
extern crate structopt;

use bytes::{BufMut, BytesMut};
use ebus_core::decode::{decode, Value};
use ebus_core::definitions::{Definitions, Packet};
use ebus_core::{xml, Framer, Line, Telegram, DEFINITIONS};
use std::fs::File;
use std::io;
use std::io::Read;
use std::path::Path;
use std::thread;
use std::time;
use structopt::StructOpt;

#[derive(Debug, StructOpt)]
struct Opts {
    #[structopt(
        short,
        long,
        default_value = "",
        help = "if not set internal copy will be used"
    )]
    config: String,
    #[structopt(short, long, help = "Use the adapter.ebusd.eu enhanced protocol")]
    enhanced: bool,
    #[structopt(subcommand)]
    subcmd: Command,
}

#[derive(Debug, StructOpt)]
enum Command {
    Dump(Dump),
    DumpL2(DumpL2),
    ParseL2(ParseL2),
    ParseL7(ParseL7),
    Influxdb(Influxdb),
}

impl Command {
    fn run(&self, opts: &Opts) {
        match self {
            Command::Dump(..) => dump(opts),
            Command::DumpL2(..) => dump_l2(opts),
            Command::ParseL2(..) => parse_l2(opts, &|p| println!("{:?}", p)),
            Command::ParseL7(..) => parse_l7(opts, &|_, _, _| ()),
            Command::Influxdb(cfg) => influxdb(opts, cfg),
        }
    }
}

#[derive(Debug, StructOpt)]
#[structopt(about = "Dump the configuration from XML to stdout")]
struct Dump {}

#[derive(Debug, StructOpt)]
#[structopt(about = "Dump raw data")]
struct DumpL2 {}

#[derive(Debug, StructOpt)]
#[structopt(about = "Parse and dump L2 from stdin")]
struct ParseL2 {}

#[derive(Debug, StructOpt)]
#[structopt(about = "Parse and dump L7 from stdin")]
struct ParseL7 {}

#[derive(Debug, StructOpt)]
#[structopt(about = "Parse from stdin and write to influxdb")]
struct Influxdb {
    #[structopt(short, long, default_value = "http://localhost:8086")]
    url: String,
    #[structopt(short, long, default_value = "ebus")]
    db: String,
    #[structopt(short, long, default_value = "ebus")]
    measurement: String,
}

fn main() {
    env_logger::init();
    let opts: Opts = Opts::from_args();

    log::info!("Enhanced protocol is status: {}", opts.enhanced);

    opts.subcmd.run(&opts);
}

fn read_xml(path: &str) -> xml::Ebus {
    let path = Path::new(path);
    let mut file = File::open(&path)
        .map_err(|e| format!("could not open file: {}", e))
        .unwrap();
    let mut data = Vec::new();
    file.read_to_end(&mut data)
        .map_err(|e| format!("could not read: {}", e))
        .unwrap();
    xml::read_config(&data).unwrap()
}

fn definitions(opts: &Opts) -> Definitions<'static> {
    if opts.config.is_empty() {
        DEFINITIONS
    } else {
        read_xml(&opts.config).into_definitions()
    }
}

fn dump(opts: &Opts) {
    let conf = if opts.config.is_empty() {
        xml::read_config(include_bytes!("../../ebus-xml/ebus.xml")).unwrap()
    } else {
        read_xml(&opts.config)
    };
    for dev in conf.devices.devices {
        println!("device: address={} name={}", dev.address, dev.name);
        for d in dev.descriptions {
            println!("        {}: {}", d.lang, d.text)
        }
    }
    for p in conf.packets.packets {
        println!(
            "packet: primary={:02} secondary={:02} name={}",
            p.primary, p.secondary, p.name
        );
        for d in p.descriptions {
            println!("        {}: {}", d.lang, d.text);
        }
        for f in p.fields.fields.unwrap_or_default() {
            match f {
                xml::PacketField::Byte { offset, name, .. } => {
                    println!("        [{:02}] Byte: {}", offset, name);
                }
                xml::PacketField::Data1b { offset, name, .. } => {
                    println!("        [{:02}] Data1b: {}", offset, name)
                }
                xml::PacketField::Data1c { offset, name, .. } => {
                    println!("        [{:02}] Data1c: {}", offset, name)
                }
                xml::PacketField::Data2b { offset, name, .. } => {
                    println!("        [{:02}] Data2b: {}", offset, name)
                }
                xml::PacketField::Data2c { offset, name, .. } => {
                    println!("        [{:02}] Data1c: {}", offset, name)
                }
                xml::PacketField::ByteEnum {
                    offset,
                    name,
                    options,
                    ..
                } => {
                    println!("        [{:02}] ByteEnum: {}", offset, name);
                    for o in options.0 {
                        println!("             [{:02}] {}", o.value, o.name);
                    }
                }
                xml::PacketField::Bcd { offset, name, .. } => {
                    println!("        [{:02}] Bcd: {}", offset, name)
                }
                xml::PacketField::Bit { offset, name, .. } => {
                    println!("        [{:02}] Bit: {}", offset, name)
                }
                xml::PacketField::Word { offset, name, .. } => {
                    println!("        [{:02}] Word: {}", offset, name)
                }
                xml::PacketField::String {
                    offset,
                    name,
                    length,
                    ..
                } => {
                    println!("        [{:02}] String: {} / {}", offset, name, length)
                }
            }
        }
    }
}

fn dump_l2(opts: &Opts) {
    let mut buf = BytesMut::with_capacity(1024);
    let mut other: u8 = 0;
    let mut sync = false;

    for b in io::stdin().bytes() {
        let mut b = b.unwrap();
        if opts.enhanced && b >= 0x80 {
            if other == 0 {
                if b & 0xc0 == 0xc0 {
                    other = b;
                }
                continue;
            } else {
                //  byte-1   byte-2
                // 76543210 76543210
                // 11ccccdd 10dddddd
                // c: command (0x01 = receive)
                // d: data (here b)
                b = (other & 0x03) << 6 | b & 0x3f;
                other = 0;
            }
        }
        if !sync {
            if b == 0xaa {
                sync = true;
            }
            continue;
        }
        buf.put_u8(b);

        if b == 0xaa {
            if buf.len() > 1 {
                println!(
                    "{:#02x?}",
                    buf.iter()
                        .map(|v| format!("0x{:02x}", v))
                        .collect::<Vec<String>>()
                        .join(", ")
                );
            }
            buf.clear()
        }
    }
}

fn hex(data: &[u8]) -> String {
    data.iter()
        .map(|v| format!("0x{:02x}", v))
        .collect::<Vec<String>>()
        .join(", ")
}

fn parse_l2(opts: &Opts, cb: &dyn Fn(Telegram)) {
    let mut framer = Framer::new();
    let mut other: u8 = 0;
    for b in io::stdin().bytes() {
        let mut b = b.unwrap();
        if opts.enhanced && b >= 0x80 {
            if other == 0 {
                if b & 0xc0 == 0xc0 {
                    other = b;
                }
                continue;
            } else {
                //  byte-1   byte-2
                // 76543210 76543210
                // 11ccccdd 10dddddd
                // c: command (0x01 = receive)
                // d: data (here b)
                b = (other & 0x03) << 6 | b & 0x3f;
                other = 0;
            }
        }
        match framer.push(b) {
            None => (),
            Some(Err(_)) => log::info!("Discard:  telegram too long"),
            Some(Ok(data)) => match ebus_core::parse(data) {
                Ok(telegram) => {
                    log::debug!("{:?} from {}", telegram, hex(data));
                    cb(telegram);
                }
                // single bytes are failed arbitrations
                Err(_) if data.len() < 2 => (),
                Err(err) => log::info!("Discard:  {:x?} [{}]", err, hex(data)),
            },
        }
    }
}

fn device_name(defs: &Definitions, address: u8) -> String {
    defs.device_name(address)
        .map(String::from)
        .unwrap_or_else(|| format!("{:#02x}", address))
}

fn parse_l7(opts: &Opts, cb: &dyn Fn(&Definitions, &Packet, &Telegram)) {
    let defs = definitions(opts);

    parse_l2(
        opts,
        &|telegram| match defs.packet(telegram.primary, telegram.secondary) {
            None => log::info!("No definition: {:?}", telegram),
            Some(packet) => {
                log::info!(
                    "{}",
                    Line {
                        definitions: &defs,
                        packet,
                        telegram: &telegram,
                    }
                );
                cb(&defs, packet, &telegram);
            }
        },
    )
}

fn field_value(value: Value) -> rinfluxdb::line_protocol::FieldValue {
    use rinfluxdb::line_protocol::FieldValue;
    match value {
        Value::Bool(v) => FieldValue::from(v),
        Value::I8(v) => FieldValue::from(v as i64),
        Value::U8(v) => FieldValue::from(v as u64),
        Value::U16(v) => FieldValue::from(v as u64),
        Value::F32(v) => FieldValue::from(v as f64),
        Value::Name(v) => FieldValue::from(v.to_string()),
        Value::Text(v) => FieldValue::from(v.to_string()),
    }
}

fn influxdb(opts: &Opts, cfg: &Influxdb) {
    use rinfluxdb::line_protocol;
    use rinfluxdb::line_protocol::blocking::Client;
    use rinfluxdb::line_protocol::LineBuilder;
    use url::Url;

    let url = Url::parse(&cfg.url).unwrap();
    let client = Client::new(url, Some(("", ""))).unwrap();

    parse_l7(opts, &|defs, packet, telegram| {
        let source = device_name(defs, telegram.source);
        let destination = device_name(defs, telegram.destination);
        let lines = packet
            .fields
            .iter()
            // filter ersatzwert values
            .filter_map(|field| decode(field, telegram).map(|value| (field, value)))
            .map(|(field, value)| {
                let l = LineBuilder::new(cfg.measurement.clone())
                    .insert_tag("source", source.clone())
                    .insert_tag("destination", destination.clone())
                    .insert_field(
                        format!("{}.{}", packet.name, field.name),
                        field_value(value),
                    )
                    .build();
                log::debug!("{:?}", l);
                l
            })
            .collect::<Vec<line_protocol::Line>>();

        match client.send(&cfg.db, &lines) {
            Ok(_) => (),
            Err(err) => {
                log::error!("Sleep 1s after error sending values to influxdb: {}", err);
                thread::sleep(time::Duration::from_millis(1000));
            }
        };
    });
}

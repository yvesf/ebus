//! Turns ebus-xml/ebus.xml into constant tables, so that no XML has to be
//! parsed at runtime.

#[allow(dead_code)]
#[path = "src/definitions.rs"]
mod definitions;
#[allow(dead_code)]
#[path = "src/xml.rs"]
mod xml;

use definitions::{Definitions, Kind};
use std::fmt::Write;
use std::path::Path;
use std::{env, fs};

const EBUS_XML: &str = "../../ebus-xml/ebus.xml";

fn generate(defs: &Definitions) -> String {
    let mut out = String::from("Definitions {\n    devices: &[\n");
    for d in defs.devices {
        writeln!(out, "        {:?},", d).unwrap();
    }
    out += "    ],\n    packets: &[\n";
    for p in defs.packets {
        writeln!(
            out,
            "        Packet {{ primary: {}, secondary: {}, name: {:?}, fields: &[",
            p.primary, p.secondary, p.name
        )
        .unwrap();
        for f in p.fields {
            let kind = match f.kind {
                Kind::ByteEnum(options) => format!("ByteEnum(&{:?})", options),
                kind => format!("{:?}", kind),
            };
            writeln!(
                out,
                "            Field {{ offset: {}, name: {:?}, source: Source::{:?}, kind: Kind::{} }},",
                f.offset, f.name, f.source, kind
            )
            .unwrap();
        }
        out += "        ] },\n";
    }
    out += "    ],\n}\n";
    out
}

fn main() {
    println!("cargo:rerun-if-changed={}", EBUS_XML);
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed=src/definitions.rs");
    println!("cargo:rerun-if-changed=src/xml.rs");

    let xml = fs::read(EBUS_XML).unwrap_or_else(|e| panic!("{}: {}", EBUS_XML, e));
    let defs = xml::read_config(&xml).unwrap().into_definitions();
    let out = Path::new(&env::var("OUT_DIR").unwrap()).join("definitions.rs");
    fs::write(out, generate(&defs)).unwrap();
}

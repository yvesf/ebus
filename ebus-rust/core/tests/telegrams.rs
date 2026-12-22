use ebus_core::{parse, Framer, Line, DEFINITIONS};

fn line(data: &[u8]) -> String {
    let telegram = parse(data).unwrap();
    let packet = DEFINITIONS
        .packet(telegram.primary, telegram.secondary)
        .unwrap();
    Line {
        definitions: &DEFINITIONS,
        packet,
        telegram: &telegram,
    }
    .to_string()
}

#[test]
fn field_types() {
    assert_eq!(
        "heizkreisregler10 -> broadcast: betriebsdatenRegler1 stellgradKesselleistung=<>, \
         kesselTemperatur=39, ruecklaufTemperatur=<>, boilerTemperatur=53, aussenTemperatur=11",
        line(&[
            0xf1, 0xfe, 0x5, 0x3, 0x08, 0x01, 0x01, 0x10, 0xff, 0x4e, 0xff, 0x35, 0x0b, 0x92, 0x00,
        ])
    );
    assert_eq!(
        "feuerungsautomat1 -> heizkreisregler10: sollwertuebertragungRegler TK_soll=40.5, \
         TA_ist=2.8984375, L_zwang=0, Status=false, TB_soll=10",
        line(&[
            0x03, 0xf1, 0x08, 0x00, 0x08, 0x80, 0x28, 0xe6, 0x02, 0x00, 0x02, 0x00, 0x0a, 0x80,
            0x00,
        ])
    );
}

#[test]
fn field_from_slave() {
    // 50h 14h: the setpoint is in the master's payload, the measured
    // value in the answer of the mixer module
    let data = [
        0x70, 0x51, 0x50, 0x14, 0x07, // source, destination, command, length
        0x03, 0x00, 0x26, 0x9a, 0x1f, 0x00, 0x64, // payload master
        0x88, 0x00, 0x09, // crc, ack, length slave
        0x00, 0xa1, 0x80, 0x25, 0x00, 0xd8, 0x06, 0x96, 0x00, // payload slave
        0xe0, 0x00, // crc, ack
    ];
    assert!(line(&data).ends_with(" vorlauftemperaturIst=37.5, vorlauftemperaturSoll=38"));

    // without an answer only the setpoint is known
    assert!(line(&data[..14]).ends_with(" vorlauftemperaturIst=<>, vorlauftemperaturSoll=38"));
}

#[test]
fn recorded_dump() {
    let dump = include_bytes!("../../../doc/sample_dump_2.bin");
    let mut framer = Framer::new();
    let (mut ok, mut escaped, mut failed) = (0, 0, 0);
    for b in dump.iter() {
        if let Some(Ok(data)) = framer.push(*b) {
            match parse(data) {
                Ok(_) => {
                    ok += 1;
                    escaped += data.contains(&0xa9) as u32;
                }
                // single bytes are failed arbitrations
                Err(_) if data.len() < 2 => (),
                Err(_) => failed += 1,
            }
        }
    }
    // the failed ones lack bytes in the recording
    assert_eq!((ok, escaped, failed), (5729, 25, 4));
}

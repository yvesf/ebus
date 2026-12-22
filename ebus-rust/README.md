# ebus-rust

- `core/`: telegram parser and decoder without std and heap, also meant for
  microcontrollers. `build.rs` turns `ebus-xml/ebus.xml` into constant tables.
- `src/`: the command line tool

Run the tests of both with `cargo test --workspace`.

Record dumps with software flow control off (`stty raw`). Otherwise the serial
port swallows the bytes `0x11` and `0x13`, as in
`doc/sample-ebus-dump-started-2014-08-02`, and the CRC check fails.

### Dumping sample to stdout
```shell
RUST_LOG=info cargo run parse-l7 < ../doc/sample_dump_2.bin
```

### Running against influxdb
Start influxdb:
```shell
influxdb run
```

At first time:
```shell
influx -execute 'create database ebus'
```
(default data directory is `$HOME/.influxdb`).

Insert dump:
```shell
RUST_LOG=info cargo run influxdb < ../doc/sample_dump_2.bin
```

Verify:
```sql
influx
> show databases
> use ebus
> show measurements
> SELECT * FROM ebus LIMIT 5;
```

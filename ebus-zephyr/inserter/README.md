# eBUS inserter for Zephyr

Zephyr app for the [eBUS Adapter Shield C6](https://adapter.ebusd.eu/v5-c6/).
So far it only listens: it logs each telegram, raw and decoded, at debug level
and toggles the red LED.

- `src/main.c`: the app: UART, logging
- `src/wifi.c`: connects to the stored Wi-Fi network
- `rust/`: C interface (`src/ebus.h`) to the decoder in
  [ebus-rust/core](../../ebus-rust/core), built by CMake with cargo
- `boards/ebus/ebus_adapter_c6`: board definition

## Build and flash

Set up the workspace as described in the [main README](../../README.md), then run
from the workspace directory:

```sh
rustup target add riscv32imac-unknown-none-elf   # once
west build -p -b ebus_adapter_c6/esp32c6/hpcore ebus/ebus-zephyr/inserter
```

Flashing replaces the firmware that came with the adapter. Save it first:

```sh
esptool --chip esp32c6 read-flash 0 ALL ebus-adapter-backup.bin
west flash
```

The backup contains the WiFi password, so do not commit it.

## Shell and settings

The log and a shell share the USB-C port:

```sh
screen /dev/ttyACM0
```

The telegrams get in the way while typing. This turns them off until the next
restart, and on again:

```
log disable ebus_inserter
log enable dbg ebus_inserter
```

Settings are stored with ZMS in the `storage` partition, which `west flash` leaves
alone. `settings list` shows the names of the stored settings, `settings delete`
removes one. They are not encrypted: anyone with access to the USB port can read
them.

## Wi-Fi

The adapter speaks IPv6 only and supports WPA3. It gets its address from the
router advertisements in the network. Store the network in the shell, once:

```
wifi cred add -s "<SSID>" -p "<passphrase>" -k 5
wifi cred auto_connect
```

`-k 5` allows WPA3 only, `-k 1` is for WPA2. The log then shows `connected` and
the addresses. After a restart the adapter connects by itself.

- `wifi scan` lists the networks in range, `wifi status` shows the connection
- only one network can be stored: to change it, first run
  `wifi cred delete "<SSID>"`
- `wifi cred list` shows the passphrase in plain text

## Simulator

The app also runs in the simulator (`-b native_sim/native/64`) with an overlay
that sets the alias `ebus-uart` to `&uart1` and enables it. It has no Wi-Fi.

## Pins

| GPIO  | Function            | Devicetree               |
|-------|---------------------|--------------------------|
| 14    | eBUS RX, 2400 8N1, inverted | `uart1`, alias `ebus-uart` |
| 15    | eBUS TX             | not configured           |
| 16    | red LED, active low | alias `led0`             |
| 23    | RGB LED             | alias `led-strip`        |
| 9     | button              | alias `sw0`              |
| 12/13 | USB                 | `usb_serial`, console    |

eBUS TX is left out on purpose. The adapter documentation does not give the idle
level, and the wrong one could block the bus.

## Troubleshooting

Many `discarded` telegrams: check what powers the adapter. On the USB port of a
computer that was also connected to the bus through a second eBUS adapter, 6 to
20 % of the telegrams were discarded. On a laptop with no other connection to the
bus it was none out of 405. The cause is short spikes on the receive signal, from
a ground loop or a noisy power supply. `board.c` turns on the UART's glitch
filter, which removes most of them but not all.

`no SYN received` with the bus connected, right after replacing the original
firmware: unplug the adapter and plug it in again. The original firmware can leave
a UART clock divider set (`PCR_UART1_SCLK_DIV_A/B`) that survives the reset after
flashing and makes the baud rate about 7 % too slow.

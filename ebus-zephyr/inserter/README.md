# eBUS inserter for Zephyr

Zephyr app for the [eBUS Adapter Shield C6](https://adapter.ebusd.eu/v5-c6/).
It listens on the bus and sends the values to InfluxDB. It also logs each telegram,
raw and decoded, at debug level and toggles the red LED.

- `src/main.c`: the app: UART, logging
- `src/wifi.c`: connects to the stored Wi-Fi network
- `src/network.c`: lets Wi-Fi and Ethernet take over from each other
- `src/ssh.c`: the shell over SSH
- `src/update.c`: firmware update over SSH
- `src/trial.c`: goes back to the previous firmware if nobody confirms the new one
- `src/clock.c`: time from an NTP server
- `src/influx.c`: sends the values to InfluxDB
- `src/queue.c`: telegrams that have not been sent yet
- `src/commands.c`: the other `ebus` shell commands
- `rust/`: C interface (`src/ebus.h`) to the decoder in
  [ebus-rust/core](../../ebus-rust/core), built by CMake with cargo
- `boards/ebus/ebus_adapter_c6`: board definition

## Build and flash

Set up the workspace as described in the [main README](../../README.md), then run
from the workspace directory:

```sh
rustup target add riscv32imac-unknown-none-elf   # once
west build -p --sysbuild -b ebus_adapter_c6/esp32c6/hpcore ebus/ebus-zephyr/inserter
```

This builds the app and the bootloader MCUboot and needs a [signing key](#signing-key).
Without `--sysbuild` you get an app without bootloader, which cannot be updated
over SSH.

Flashing replaces the firmware that came with the adapter. Save it first:

```sh
esptool --chip esp32c6 read-flash 0 ALL ebus-adapter-backup.bin
west flash
```

The backup contains the WiFi password, so do not commit it.

If the adapter stays silent after flashing, it is still in the bootloader. Reset
it once more:

```sh
esptool --chip esp32c6 run
```

### Signing key

MCUboot only starts firmware that is signed with your key. Create it once, from the
workspace directory:

```sh
mkdir -p -m 700 ~/.config/ebus-inserter
(umask 077; python bootloader/mcuboot/scripts/imgtool.py keygen -t ed25519 \
  -k ~/.config/ebus-inserter/signing-key.pem)
```

Keep a backup and do not commit it. Without the key, new firmware can only be
installed over USB, together with a bootloader for a new key.

To use another path, add
`-- -DSB_CONFIG_BOOT_SIGNATURE_KEY_FILE='"/path/to/key.pem"'` to `west build`.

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
  `wifi cred delete "<SSID>"` and `wifi disconnect` in the USB shell and wait for
  `disconnected` in the log
- `wifi cred list` shows the passphrase in plain text

## Ethernet

Ethernet needs a [USR-ES1 module with a W5500](https://adapter.ebusd.eu/v5-c6/#ethernet)
on W1 and USRL. Unplug the adapter before adding it: a module in the wrong position can
destroy the adapter. The other kind of W5500 module, for USRL and W2, is not supported.
Neither are versions of the board with MISO on GPIO21 instead of GPIO0.

There is nothing to configure. The log shows whether the module was found, and the
address:

```
W5500 Initialized
Ethernet: link up
Ethernet: address 2001:db8::1
```

The adapter looks for the module only when it starts. `net iface` shows both interfaces.

Wi-Fi stays on and has its own address. SSH works with either address, and the answers
take the same way back. If both are in the same network, the adapter sends the values to
InfluxDB through Wi-Fi while that is connected. If one of the two loses its link, the
other one takes over; SSH sessions over the lost one end.
`wifi disconnect` turns Wi-Fi off until the next restart, `wifi cred delete "<SSID>"`
permanently.

## SSH

The shell is also available over SSH, with a key only. Without a stored key the
SSH server stays off. The key has to be RSA, Zephyr supports no other type:

```sh
ssh-keygen -t rsa -b 3072 -f ~/.ssh/id_ebus
ssh-keygen -e -f ~/.ssh/id_ebus.pub -m PKCS8
```

The second command prints the public key in the format that the adapter reads.
Store it in the USB shell:

1. `log disable ebus_inserter`, so that the telegrams do not get in the way
2. `net ssh_key pub import 1`, then paste the key, including the `BEGIN` and
   `END` lines, and press Ctrl+C
3. `net ssh_key save 1 pub authorized`
4. `kernel reboot cold`

On the first start the adapter generates its own host key. This took between 1
and more than 8 minutes, the log shows `SSH server started` when it is done.
Later starts use the stored key.

```sh
ssh -i ~/.ssh/id_ebus ebus@<address>
```

Any user name works. The login takes 2 to 4 seconds. To check the fingerprint that
`ssh` shows on the first login, run `net ssh_key pub export 0` in the USB shell
and pass the output to `ssh-keygen -l`:

```sh
ssh-keygen -i -m PKCS8 -f exported.pem | ssh-keygen -l -f -
```

An SSH session starts without the log. `ebus log on` shows it, `ebus log off`
hides it again.

- To replace the authorized key, first run `net ssh_key free 1`, then repeat
  the steps above. If something goes wrong before step 3, a restart brings back the old
  key.
- To turn SSH off, run `settings delete ssh/keys/authorized` and restart.
- Two connections are possible at the same time. One that does not log in is
  closed after about 30 seconds.
- Zephyr's SSH server is experimental. Do not make it reachable from the
  internet: the adapter can have a public IPv6 address, so check that the router
  blocks incoming connections.

## Update over SSH

The first installation needs USB, because the bootloader cannot be installed over
the network. After that:

```sh
ssh -i ~/.ssh/id_ebus ebus@<address> update < build/inserter/zephyr/zephyr.signed.bin
```

This takes about 30 seconds. The adapter stores the image next to the running
firmware and restarts. The bootloader then needs another 30 seconds to swap the two,
and the new firmware runs on trial. Log in again and keep it:

```
ebus version
mcuboot confirm
```

Without `mcuboot confirm`, the adapter goes back to the previous firmware on the
next restart. It restarts by itself after 10 minutes, after a crash, or if it hangs,
also while it is starting. So if you cannot log in any more, just wait.

- An interrupted transfer does not affect the running firmware.
- An image that is incomplete, too large or signed with a different key is refused.
- `mcuboot` shows whether the running firmware is confirmed. It cannot read the
  previous firmware in the second slot, the error -5 there is normal.
- This needs changes to Zephyr's SSH server, which is why `west.yml` uses a
  fork.

## InfluxDB

The adapter sends the values to an InfluxDB 1.x server, in the same format as
[ebus-racket](../../ebus-racket). It starts as soon as a URL is stored:

```
ebus influx url http://<server>:<port>/write?db=<database>
ebus influx token <token>
ebus influx status
```

The token is sent in the `Authorization` header. If the server expects it in the
URL, write `{token}` there, for example `http://<server>/write/{token}?db=<database>`.
`ebus influx status` never shows the token. It could also be written directly into the
URL, so the part after the server is not shown either.

Every 10 seconds the adapter sends what it has received. If the server cannot be
reached or refuses the request, it keeps the telegrams and tries again, at the latest
after a minute. There is room for about 600 telegrams, roughly 10 minutes. After that
the oldest ones are dropped. A restart loses them, too.

`ebus influx status` shows whether sending works, and otherwise the reason:

- `waiting`: received, but not sent yet
- `dropped`: lost, because there was no more room
- `rejected`: lost, because the server did not accept the values (HTTP status 400, 413
  or 422)

- The server needs an IPv6 address. Without a name, write it in brackets:
  `http://[2001:db8::1]:8086/write?db=<database>`.
- Only `http://`: there is not enough memory for TLS. The token and the values are
  sent unencrypted, so use this in your own network only.
- `settings delete influx/url` stops sending, `settings delete influx/token` removes
  the token.
- Do not let a second reader write the same values to the same database.

## Time

The values need the time at which they were received. The adapter gets it from
`2.pool.ntp.org` after each start and then once an hour. To use another server, add
`-- -DCONFIG_EBUS_INSERTER_NTP_SERVER='"<name>"'` to `west build`. It has to have an
IPv6 address.

`ebus time` shows the time in UTC. If it stays `not set`, check the DNS server:

```
net dns
net dns query 2.pool.ntp.org AAAA
```

The adapter takes the DNS server from the router advertisements (RDNSS), it does
not use DHCPv6.

## Simulator

The app also runs in the simulator (`-b native_sim/native/64`) with an overlay
that sets the alias `ebus-uart` to `&uart1` and enables it. It has no
network and no SSH.

## Pins

| GPIO  | Function            | Devicetree               |
|-------|---------------------|--------------------------|
| 14    | eBUS RX, 2400 8N1, inverted | `uart1`, alias `ebus-uart` |
| 15    | eBUS TX             | not configured           |
| 16    | red LED, active low | alias `led0`             |
| 23    | RGB LED             | alias `led-strip`        |
| 9     | button              | alias `sw0`              |
| 12/13 | USB                 | `usb_serial`, console    |
| 3     | Ethernet SCLK       | `spi2`                   |
| 2     | Ethernet MOSI       | `spi2`                   |
| 0     | Ethernet MISO       | `spi2`                   |
| 18    | Ethernet chip select | `spi2`                  |
| 19    | Ethernet interrupt  | `w5500`                  |
| 1     | Ethernet reset      | `w5500`                  |
| 7     | 3.3 V from the Ethernet module, do not use | not configured |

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

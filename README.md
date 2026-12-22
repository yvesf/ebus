# eBus

- [ebus-racket](ebus-racket/) eBus protocol parser written in racket
- [ebus-rust](ebus-rust/) eBus protocol parser writtin in rust
- [ebus-xml](ebus-xml/) eBus protocol specification (devices, packets, fields) in xml.
- [ebus-zephyr](ebus-zephyr/inserter/) Zephyr app for the eBUS Adapter Shield C6

## Usage of ebus-rust on nixos

```
    inputs.ebus.url = "github:yvesf/ebus";
    inputs.ebus.inputs.nixpkgs.follows = "template/nixpkgs";
    ...
    # add module
    ebus.nixosModules.ebus-rust
    ...
    # configure module
    services.ebus-rust.enable = true;
    services.ebus-rust.user = settings.username;
    services.ebus-rust.device = "/dev/ttyUSB0";
    ...
```

## Zephyr workspace (ESP32-C6)

[west.yml](west.yml) is the west manifest for the Zephyr port. It needs the
Zephyr SDK 1.0.1 with the `riscv64-zephyr-elf` toolchain.

Create the workspace:

```sh
python3 -m venv zephyr-workspace-ebus-inserter/.venv
. zephyr-workspace-ebus-inserter/.venv/bin/activate
pip install west

west init -m git@github.com:yvesf/ebus.git zephyr-workspace-ebus-inserter
cd zephyr-workspace-ebus-inserter
west update --narrow -o=--depth=1

# must run before "west blobs", which needs the requests module
pip install -r zephyr/scripts/requirements-base.txt \
            -r modules/hal/espressif/zephyr/requirements.txt \
            -r bootloader/mcuboot/scripts/requirements.txt

# radio firmware, needed for Wi-Fi and Bluetooth
west blobs fetch hal_espressif
```

Build and flash a sample to check the setup (ESP32-C6-DevKitC):

```sh
west build -p -b esp32c6_devkitc/esp32c6/hpcore zephyr/samples/hello_world
west flash
```

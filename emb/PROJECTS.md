# jolt-emb project matrix

The project ladder (see ../JOLT-EMB-PROJECT-IDEAS-SUPPORT.md) treated as
platform validation gates: climb only when the previous gate passes cleanly
in QEMU (`qemu-system-xtensa -M esp32`). Each rung ships its jolt code, its
QEMU command line, and a host-side assertion script — the script *is* the
regression test. CI (`.github/workflows/jolt-emb.yml`) runs the gates on
every push.

Model-status legend: **native** = QEMU models it, **stub/mock** = host-side
substitute behind a HAL seam, **missing** = needs a QEMU device model.

| Project | QEMU machine | Peripherals needed | Model status | Gate status |
|---|---|---|---|---|
| Phase 0 — call0 platform gate | esp32 | UART0 (tx) | native | **PASS** (below) |
| Phase 1 — blink / button / PWM fade | esp32 | GPIO, LEDC timer | native (GPIO modeled) | pending |
| Phase 2 — UART echo + REPL | esp32 | UART0 rx+tx | native | **PASS** (below) |
| Phase 3 — web server / temp logger / DMA scope | esp32 | ETH (open_eth native), SPI flash, RTC | native — probe done (below) | pending |
| Phase 4 — DHT11 / HC-SR04 / MAX7219 / camera / AI | esp32 | I²C sensors, GPIO timing | missing → HAL mock or QEMU device | pending |
| Phase 5 — logic analyzer / balancing car | esp32 | DMA, timers, mock IMU | partial + host harness | pending |

## Phase 0 — platform gate (PASS, 2026-11-22, commit on jolt-emb)

All four checks pass on `bin/jolt-emb build esp32 emb/demo/hello.jolt` +
`qemu-system-xtensa -M esp32 -nographic -bios none -kernel prog.elf`:

| Step | Result |
|---|---|
| 0.1 call0 build, no windowed relocations | PASS — link uses `-nostdlib`; zero members of the toolchain windowed `libc.a`/`libnosys.a` in the map (they used to be pulled in via newlib's `errno` macro → windowed `__errno`/`__getreent`) |
| 0.2 `PS.WOE == 0` at main | PASS — reset vector clears PS.WOE (`rsr a2, PS` / `wsr a2, PS`, bit 18) and re-reads it, hanging on failure; QEMU resets esp32 with PS=0x1f (WOE already clear), silicon's bootloader does not, so the clear is what makes real hardware safe |
| 0.3 `objdump -d` scan: zero `entry`/`retw` | PASS — 0 matches in the final elf (was 4: windowed `__errno` + `__getreent`) |
| 0.4 `qemu -d int`: no `do_interrupt(10/12)`, no `ill` | PASS — 0 hits |

Earlier fixes still holding: DPORT IRAM0 cache enable in the reset vector
(`0x3ff00040 = 0x08`, `0x3ff00044 = 0x00`); firmware boots from the ELF's
load segments under `-kernel` (vectors at the head of the R+E segment).

Reproduce:

    bin/jolt-emb build esp32 emb/demo/hello.jolt /tmp/p0
    xtensa-esp32-elf-objdump -d /tmp/p0/prog.elf | grep -cE '\b(entry|retw)\b'   # 0
    timeout 8 qemu-system-xtensa -M esp32 -nographic -bios none -kernel /tmp/p0/prog.elf -d int 2>&1 | grep -c 'do_interrupt\|ill'  # 0

## Phase 3 device-availability probe (2026-11-22, espressif/qemu @ 093b0c34)

`qemu-system-xtensa -M esp32` machine source (`hw/xtensa/esp32.c`) +
`-device help`. Model status for the Phase 3 table:

| Peripheral | Status | Evidence |
|---|---|---|
| UART0/1/2 | native | `TYPE_ESP32_UART` children, `-serial` works |
| GPIO | native | `TYPE_ESP32_GPIO` + iomux (`hw/gpio/esp32_gpio.c`) |
| LEDC (PWM) | native | `TYPE_ESP32_LEDC` (`hw/misc/esp32_ledc.c`) |
| TIMG/FRC timers | native | `TYPE_ESP32_TIMG`, `TYPE_ESP32_FRC_TIMER` |
| SPI (controllers) | native | `TYPE_ESP32_SPI` children |
| SPI flash + PSRAM | native | `esp32_machine_init_spi_flash`, `TYPE_SSI_PSRAM` |
| I2C controller | native | `hw/i2c/esp32_i2c.c` (controller only, no sensors on the bus) |
| RTC / RTC_CNTL | native | `TYPE_ESP32_RTC_CNTL` |
| RNG / SHA / AES / RSA | native | crypto children realized |
| SDMMC | native | `TYPE_DWC_SDMMC` (+ optional SD card drive) |
| Ethernet | **native via open_eth** | `esp32_machine_init_openeth`: `open_eth` NIC at `DR_REG_EMAC_BASE`, descriptor region at +0x400, IRQ via intmatrix |
| WiFi | missing | no wlan model; use open_eth or a host-forwarded socket |
| ADC | missing | no model — synthetic sample source or host offload |
| DMA | missing | no model |
| I2C sensors (DHT11 etc.) | missing | controller exists, no device models — HAL mock or QEMU device |

So the web-server rung can use **open_eth natively** (better than the stub the
plan assumed); the temp/humidity logger needs a mock I2C sensor (strategy 2:
HAL `sensor_read()` with mock/real backends); the DMA/ADC scope needs a
synthetic sample source.

## Conventions for every rung

- One rung per PR: jolt code + QEMU command line + host assertion script.
- Never start a project whose gate precondition is red (e.g. a failing
  0.3 scan blocks all project work).
- Device-availability probe before any Phase 3 project:
  `qemu-system-xtensa -M esp32 -device help` + read the machine source for
  the peripheral; record native/stub/mock/missing here.
- QEMU esp32 UART0 register map (Espressif's model, `hw/char/esp32_uart.c`):
  FIFO at +0x00 (read = pop RX, write = push TX), STATUS at +0x1C with
  RXFIFO_CNT in bits 0..7 and TXFIFO_CNT in bits 16..23. Verify against
  `uart_types.h` before trusting these offsets on silicon.

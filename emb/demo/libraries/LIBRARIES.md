# Popular Arduino libraries: port status for the jolt-emb test suite

Star counts from the GitHub API (2026-12-23); the Arduino library index
(docs.arduino.cc/libraries) sorts client-side and lists 10k+ entries, so this
is the well-known heavyweights, not a complete ranking.

## Ported (real library code runs under jolt-emb)

The suite opens with a zero-friction proof of the seam itself: the `ffi-host`
rung calls a tiny C library from jolt on the host target, needing only a C
compiler and jolt. The machinery is thus demonstrated before any hardware
toolchain is involved, and real libraries then stack on the same path:

| library | stars | tier | status |
|---------|-------|------|--------|
| Arduino-PID-Library (br3ttb) | ~2.2k | 1: link + shim | **done**, `pid` rung, simavr-verified |
| TinyGPSPlus (mikalhart) | ~1.3k | 1: link + shim | **done**, `gps` rung, simavr-verified |

## Candidates, by tier

### Tier 1: link the real library (pure logic or shim-able core API)

| library | stars | license | notes |
|---------|-------|---------|-------|
| u8g2 (olikraus) | ~6.8k | (custom, see repo) | display stack; large, needs a framebuffer + panel shim |
| Adafruit GFX (adafruit) | ~2.9k | MIT | same shape as u8g2; pair with a panel model |
| HX711 (bogde) | ~1.0k | MIT | load-cell amp; bit-bang timing, needs a simavr/QEMU GPIO model or a deterministic shim |
| RTClib (adafruit) | ~0.9k | MIT | I2C DS3231/DS1307; pairs with a QEMU I2C sensor model (cf. tmp105 rung) |
| OneWire (paulstoffregen) | ~0.7k | MIT | bit-bang protocol; timing-sensitive under emulation |
| DallasTemperature | ~0.9k | LGPL | builds on OneWire |

### Tier 2: port the logic to jolt source

| library | stars | notes |
|---------|-------|-------|
| DHT sensor library (Adafruit) | ~2.2k | bit-bang timing protocol; the checksum and bit-decode logic ports cleanly, the timing needs a cycle-accurate model |
| Kalman / estimator libraries | various | pure math; direct ports |

### Tier 3: needs a peripheral model first

| library | stars | blocker |
|---------|-------|---------|
| Adafruit NeoPixel (adafruit) | ~3.5k | needs a WS2812 timing model in QEMU/simavr |
| Adafruit SSD1306 / BME280 | ~2.1k / ~0.4k | I2C panel/sensor models |
| MFRC522 (miguelbalrascones) | ~0.5k | SPI RFID; no emulator model |
| Keypad (Chris--A) | ~0.3k | GPIO matrix w/ pullups; QEMU GPIO loopback could work |
| Servo / Stepper (arduino-libraries) | ~0.3k / — | PWM/GPIO sequence output; observable via loopback |

### Built-in core libraries (Wire, SPI, Servo, LiquidCrystal, Ethernet, SD, ...)

These ship with the Arduino core, not the index; several are already
covered by jolt-emb rungs at the hardware level (the tmp105 rung drives the
real I2C controller that Wire would use; the eth0 rung drives the EMAC that
Ethernet wraps). Porting them means porting the *wrapper*, which only makes
sense once the rung below exercises the same silicon.

## Adding a rung

1. Add the library to the `emb-vendor` target in the Makefile (a shallow
   `git clone --depth 1` into `vendor/`, guarded so it is idempotent). Libraries
   are gitignored, never committed, and not run in CI — they are fetched locally
   with `make emb-vendor`. Note provenance and license here.
2. Write the shim under a sibling directory: `Arduino.h` (the core API the
   library touches — types, math helpers, `millis()`) plus a `<name>_shim.cpp`
   with `extern "C"` entry points, deterministic where the test asserts.
3. Publish the bindings in `<name>/ffi.jolt`: a `(def-ffi ...)` table plus a
   `(def-ffn ...)` per entry. The demo then just `(:require [<name>.ffi])` and
   calls the names — no FFI machinery in the demo (see the README).
4. Write `tools/emb-verify-<name>.sh` that skips gracefully (a `: SKIP` line)
   when its toolchain or vendored source is absent, and register it in the
   `RUNGS` list at the top of `tools/emb-test-libraries.sh` so
   `make emb-libraries` picks it up.
5. Triangulate: hand-compute or host-build the reference, assert the emulated
   firmware against it.

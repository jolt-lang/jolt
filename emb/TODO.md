# jolt-emb TODO

## AVR 0-series simulation — Arduino Nano Every / ATmega4809

The `nano-every` target is a **build-only** baseline: avr-gcc compiles and links
the jolt runtime for the ATmega4809 (with `emb/bsp/bsp_avr0.c`), but no
open-source simulator can *run* it. simavr is classic-AVR-only, and no other open
emulator supports the AVR 0-series (the `simulavr` in apt is a 2016 build that
predates it).

Revisit these when 0-series **peripheral** emulation lands — the core ISA/memory
work is in progress in the forks below, but peripherals (what a real UART "hello"
needs) are not done yet. At that point the Nano Every baseline can become runnable:

- maltaisn/simavrxt — https://github.com/maltaisn/simavrxt
  (0/1/2-series "avrxt" cores; the author moved to higher-level simulation)
- gatk555/simavr — https://github.com/gatk555/simavr
  (interrupt + register/memory-map changes; "no peripheral code so far")
- gatk555/gsimavr — https://github.com/gatk555/gsimavr
- Tracking: buserror/simavr issue #463 (closed as dup of #336) —
  https://github.com/buserror/simavr/issues/463 and
  https://github.com/buserror/simavr/issues/336

Blocker detail (from issue #463): the 0-series has a unified 64 kB memory map,
~4352 I/O registers (vs 280 on classic AVR), the DIR/DIRSET/DIRTGL/OUT/OUTSET port
scheme, level-triggered interrupts, registers not mapped into data space, and new
peripherals (Event system, RTC, CCL, DAC).

## CI toolchain — 4809-capable avr-gcc for the Nano Every baseline

The `nano-every` CI leg currently **skips**: CI runs on ubuntu-22.04, whose
`gcc-avr` is 5.4.0 (ubuntu-24.04 only has 7.3.0), and both predate the ATmega4809
(a 2020 part; GCC AVR added it around v10+). The build baseline is verified
locally where `gcc-avr 14.2` (Debian) is present, but not in CI yet.

To make it build in CI, pick one:
- Run the verify job on a runner whose `gcc-avr` is >= 10 (ubuntu-26.04 ships
  `gcc-avr 14.2.0`), or
- Pin a prebuilt 4809-capable avr-gcc toolchain as a build step, or
- Build avr-gcc from source in CI (slow; last resort).

Until then `tools/emb-verify-nano-every.sh` detects the missing
`device-specs/specs-atmega4809` and skips (exit 0) instead of failing.

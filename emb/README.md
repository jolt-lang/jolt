# jolt-emb — Jolt on microcontrollers and bare metal

`jolt.backend-c` (the third backend in `jolt-core/jolt/backend_c.clj`) compiles
the host-neutral IR to C. `emb/` is the embedded side: a freestanding runtime,
per-target board support, and a build tool.

## Build

```
bin/jolt-emb build <target> [out-dir]
```

Targets and what they produce:

| target      | toolchain                         | output        | proven |
|-------------|-----------------------------------|---------------|--------|
| `host`      | `cc`                              | native ELF    | runs (prints `42`) |
| `arduino`   | `avr-gcc` (ATmega328P)            | `.elf` + `.hex` | **runs in simavr** (prints `42`) |
| `esp32`     | `xtensa-esp-elf-gcc` (ESP32)      | `.elf`        | builds 18 KB; flash with `esptool` |
| `baremetal` | `arm-none-eabi-gcc` (Cortex-M4)   | `.elf`        | builds; boots clean under QEMU |

The M1 demo program is hand-built IR in `tools/emb-build.clj` (a source→IR front
end is the next layer). It reads `JOLT_EMB_TARGET` and `JOLT_EMB_OUT`.

## Layout

- `runtime/jolt_emb.{h,c}` — freestanding object model. **No stdio/printf/inttypes**:
  integer/double rendering is hand-rolled (`je_itoa`/`je_dtoa`) so the same core
  compiles for avr-libc, newlib, and picolibc. Output goes through the
  BSP-provided `je_out_putc`; `je_boot` is BSP init. `je_alloc` (malloc) and
  `je_halt` (loop) are weak defaults a BSP may override. M1 memory model:
  malloc, never free the program objects (no GC yet).
- `bsp/bsp_host.c` — stdio + `exit` (dev/smoke path).
- `bsp/bsp_avr.c` — ATmega328P UART0, 9600 baud @ 16 MHz (`-DF_CPU`, `-DJE_BAUD`).
- `bsp/bsp_esp32.c` — ESP32 UART0 (`UART_FIFO`@0x00 write, `UART_STATUS`@0x1C
  `TXFIFO_CNT` bits 16..23) @ base `0x3ff40000` (freestanding, no ESP-IDF;
  `-DJE_UART_BASE` for S3/C3). Matches QEMU's `hw/char/esp32_uart.c` and ESP-IDF.
- `bsp/bsp_arm.c` — Cortex-M4 semihosting console output (real hardware/OpenOCD).
- `bsp/bsp_arm_qemu.c` — Cortex-M4 console-to-RAM-buffer for QEMU verification
  (QEMU's cortex-m machines vector `swi` as SVCall instead of trapping
  semihosting, so output lands in `je_qemu_serial` and `tools/emb-verify-arm.sh`
  reads it back over the gdbstub).
- `bsp/bsp_syscalls.c` — static bump-heap `sbrk`/`_sbrk` + `errno` so malloc works
  freestanding (ESP32 picolibc, ARM newlib).
- `bsp/startup_cm4.c` + `bsp/cm4.ld` — Cortex-M4 vector table + linker script.

## Toolchains (Debian; installed via apt)

```
sudo apt install gcc-avr avr-libc avrdude \
                 gcc-arm-none-eabi binutils-arm-none-eabi libnewlib-arm-none-eabi \
                 esptool simavr qemu-system-arm
```

ESP32 uses the Espressif `xtensa-esp-elf` toolchain (crosstool-NG, picolibc),
extracted to `/tmp/esp/xtensa-esp-elf` (override with `XTENSA_DIR`). Link ESP32
with `-specs=default.specs` against picolibc's `esp32/libc.a`.

## Verify

```
jolt run tools/emb-smoke.clj                      # host: PASS — all 14 checks
simavr -m atmega328p -f 16000000 emb/build/prog.elf   # arduino: prints 42
```

## Notes / next

- AVR is the fully-proven target (IR → C → avr-gcc → hex → simavr prints `42`).
- ESP32 reaches build+link; flashing needs a board + `esptool`.
- ARM boots cleanly under QEMU; semihosting console output needs a board/OpenOCD
  setup (the SWI path is stubbed, not yet live).
- M1 semantics: `/` yields a double (no rationals), `&` rest params bind to a
  vector, no exceptions (`je_fail` halts). The `emb_gate` analyzer pass that
  rejects out-of-subset Clojure at compile time is the next build step.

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
| `esp32`     | `xtensa-esp-elf-gcc` (ESP32)      | `.elf`        | **runs under QEMU** (call0 ABI; prints `42\n42`) — see Notes |
| `baremetal` | `arm-none-eabi-gcc` (Cortex-M4)   | `.elf`        | **runs under QEMU** (prints `42\n42\n`, read back via gdbstub) |
| `rp2040`    | `arm-none-eabi-gcc` (Cortex-M0+)  | `.elf`        | **build-only** (upstream QEMU has no rp2040 machine; vector table + arch verified) |
| `freertos`  | `arm-none-eabi-gcc` (Cortex-M4)   | `.elf`        | **runs under QEMU** (a jolt program as a FreeRTOS task; kernel fetched via `make emb-vendor-rtos`) — see emb/demo/rtos |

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
- `bsp/bsp_syscalls.c` — static bump-heap `sbrk`/`_sbrk` + malloc/realloc/free/calloc so the runtime's alloc works (no errno: return values only)
  freestanding (ESP32 picolibc, ARM newlib).
- `bsp/startup_esp32_call0.S` + `bsp/esp32_helpers.c` — the call0 ESP32 path:
  reset vector (DPORT IRAM0 cache enable, SP via `mov`, call main) and call0
  replacements for the windowed libgcc helpers (64-bit div/mod/shift, double
  divide).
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

Build and run an image under its emulator with one command:

```
bin/jolt-emb run <target> <source.jolt>    # e.g. run host / arduino / esp32 / uno-r4 / allwinner ...
```

`run` builds, then executes the image streaming output (host natively, arduino
under simavr, esp32/esp32s3 under qemu-system-xtensa, uno-r4/teensy4/freertos
under qemu-system-arm, allwinner under qemu-system-arm). The `freertos` target
runs a jolt program as a FreeRTOS task; fetch its kernel first with
`make emb-vendor-rtos` (see emb/demo/rtos). Firmware that loops forever
is killed after `JOLT_EMB_RUN_TIMEOUT` seconds (default 30) with a note, not a
failure. Build-only targets (nano-every, nora-w306, rp2040) say so and pass.
The per-target verify scripts below assert more (specific outputs, registers):

```
jolt run tools/emb-smoke.clj                      # host: PASS — all 14 checks
simavr -m atmega328p -f 16000000 emb/build/prog.elf   # arduino: prints 42
tools/emb-verify-arm.sh emb/build/prog.elf           # arm: prints 42\n42\n under QEMU
tools/emb-verify-esp32.sh                            # esp32: prints 42\n42 under QEMU (call0)
tools/emb-verify-rp2040.sh                           # rp2040: build-only vector/arch checks
```

## Notes / next

- **host**, **AVR**, **ARM**, and **ESP32** are all execution-proven under
  emulation (host smoke test / simavr / qemu-system-arm / qemu-system-xtensa).
- **ESP32 uses the call0 ABI.** The Espressif xtensa-esp-elf picolibc/libgcc ship
  windowed (`entry`/`retw`), which faults under QEMU's esp32 model. The way around it is to
  build the app, runtime, and picolibc with `-mabi=call0` and supply call0
  replacements for the libgcc helpers (`emb/bsp/esp32_helpers.c`: 64-bit
  div/mod/shift + double divide). `tools/emb-verify-esp32.sh` builds against a
  call0 picolibc (build picolibc with `-Dmultilib=false` and a cross file whose
  `c = ['<gcc>', '-mabi=call0', '-nostdlib']`) and runs it under QEMU. The reset
  vector (`emb/bsp/startup_esp32_call0.S`) enables the IRAM0 cache via DPORT and
  sets SP with `mov` (`movsp` traps on this model).
- M1 semantics: `/` yields a double (no rationals), `&` rest params bind to a
  vector, no exceptions (`je_fail` halts). The `emb_gate` analyzer pass that
  rejects out-of-subset Clojure at compile time, and the source→IR front end,
  are the next build steps.

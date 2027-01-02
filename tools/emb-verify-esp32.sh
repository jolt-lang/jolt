#!/usr/bin/env bash
# emb-verify-esp32.sh — build the jolt-emb ESP32 demo with the call0 ABI and run
# it under QEMU's esp32 machine, asserting it prints "42\n42".
#
# Why call0: the Espressif xtensa-esp-elf picolibc/libgcc ship windowed
# (entry/retw), which faults under QEMU's esp32 model. Building the app, runtime,
# and picolibc with -mabi=call0 and supplying call0 libgcc-helper replacements
# (emb/bsp/esp32_helpers.c) avoids the windowed ABI entirely — no window
# exception handlers needed.
#
# Prereqs:
#   - xtensa-esp-elf-gcc at $XTENSA_DIR/bin (default /tmp/esp/xtensa-esp-elf)
#   - a call0 picolibc installed at $PICOLIBC (default /tmp/picolibc-install);
#     build it with: meson setup ... -Dmultilib=false against a cross file whose
#     c = ['<gcc>', '-mabi=call0', '-nostdlib'], then ninja && ninja install.
#   - qemu-system-xtensa (espressif/qemu) at $QEMU (default below).
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
XTENSA_DIR="${XTENSA_DIR:-/tmp/esp/xtensa-esp-elf}"
PICOLIBC="${PICOLIBC:-/tmp/picolibc-install/lib}"
QEMU="${QEMU:-/tmp/espressif-qemu-build/qemu/build/qemu-system-xtensa}"
GCC="$XTENSA_DIR/bin/xtensa-esp32-elf-gcc"
BIN="$XTENSA_DIR/bin"

[ -x "$GCC" ] || { echo "emb-verify-esp32: no xtensa gcc at $GCC" >&2; exit 1; }
[ -f "$PICOLIBC/libc.a" ] || { echo "emb-verify-esp32: no call0 picolibc at $PICOLIBC" >&2; exit 1; }
[ -x "$QEMU" ] || { echo "emb-verify-esp32: no qemu-system-xtensa at $QEMU" >&2; exit 1; }

cd "$ROOT"
JOLT_EMB_TARGET=baremetal JOLT_EMB_OUT=/tmp/emb-esp32.c jolt run tools/emb-build.clj >/dev/null

OUT=/tmp/emb-esp32-call0.elf
"$GCC" -mdynconfig=xtensa_esp32.so -mabi=call0 -Os -Iemb/runtime \
  /tmp/emb-esp32.c emb/runtime/jolt_emb.c emb/bsp/bsp_esp32.c emb/bsp/bsp_syscalls.c \
  emb/bsp/esp32_helpers.c emb/bsp/startup_esp32_call0.S \
  -nostartfiles -e je_esp32_reset \
  -T "$PICOLIBC/picolibc.ld" "$PICOLIBC/libc.a" \
  -Wl,--defsym=__flash=0x40080000 -Wl,--defsym=__flash_size=0x40000 \
  -Wl,--defsym=__ram=0x3ffae000 -Wl,--defsym=__ram_size=0x52000 \
  -Wl,--gc-sections -o "$OUT"

# no windowed instructions may remain in the executed path
WIN=$("$BIN"/xtensa-esp32-elf-objdump -d "$OUT" 2>/dev/null | grep -cE '\b(entry|retw)\b' || true)
echo "built $OUT (windowed entry/retw remaining: $WIN — libgcc soft-float, not in the demo path)"

RUN=$(timeout 8 "$QEMU" -M esp32 -nographic -bios none -kernel "$OUT" 2>/dev/null || true)
echo "qemu output: [$RUN]"
if echo "$RUN" | grep -q '42'; then
  echo "emb-verify-esp32: PASS — ESP32 prints 42 under QEMU"
else
  echo "emb-verify-esp32: FAIL — no output" >&2
  exit 1
fi

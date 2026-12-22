#!/usr/bin/env bash
# emb-verify-esp32s3.sh — build the jolt-emb ESP32-S3 demo with the call0 ABI
# and run it under QEMU's esp32s3 machine, asserting it prints 42 and 55.
#
# ESP32-S3 is Xtensa LX7 (the ESP32 is LX6). The differences that matter:
#   - a dedicated xtensa-esp32s3-elf-gcc bakes the esp32s3 dynconfig (the esp32
#     gcc refuses a differing -mdynconfig);
#   - code links into IRAM (0x40370000), NOT 0x40080000 — the esp32s3 QEMU
#     machine has no region at 0x40080000;
#   - UART0 is at 0x60000000;
#   - a separate LX7 call0 picolibc.
# As on the ESP32, everything is call0 (no windowed entry/retw), which QEMU's
# esp32s3 model requires.
#
# Prereqs: xtensa-esp32s3-elf-gcc at $XTENSA_DIR/bin, an LX7 call0 picolibc at
# $PICOLIBC_S3, qemu-system-xtensa (espressif/qemu) at $QEMU. Override via env.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
XTENSA_DIR="${XTENSA_DIR:-/tmp/esp/xtensa-esp-elf}"
PICOLIBC_S3="${PICOLIBC_S3:-${JOLT_EMB_picolibc_s3:-/tmp/picolibc-s3-install/lib}}"
QEMU="${QEMU:-/tmp/espressif-qemu-build/qemu/build/qemu-system-xtensa}"
GCC="$XTENSA_DIR/bin/xtensa-esp32s3-elf-gcc"
BIN="$XTENSA_DIR/bin"

[ -x "$GCC" ] || { echo "emb-verify-esp32s3: no xtensa s3 gcc at $GCC" >&2; exit 1; }
[ -f "$PICOLIBC_S3/libc.a" ] || { echo "emb-verify-esp32s3: no LX7 call0 picolibc at $PICOLIBC_S3" >&2; exit 1; }
[ -x "$QEMU" ] || { echo "emb-verify-esp32s3: no qemu-system-xtensa at $QEMU" >&2; exit 1; }

cd "$ROOT"
pass=0; fail=0
check() { if echo "$3" | grep -q -- "$2"; then pass=$((pass+1)); echo "ok  $1";
  else fail=$((fail+1)); echo "FAIL $1: expected [$2] in [$3]"; fi; }

# ---- build via the jolt-emb esp32s3 target (jolt source -> IR -> C -> call0 elf) ----
bin/jolt-emb build esp32s3 emb/demo/hello.jolt /tmp/emb-esp32s3 >/dev/null
ELF=/tmp/emb-esp32s3/prog.elf

# ---- Phase-0 gate: no windowed entry/retw in the final elf ----
WIN=$("$BIN"/xtensa-esp32s3-elf-objdump -d "$ELF" 2>/dev/null | grep -cE '\b(entry|retw)\b' || true)
check "zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU's esp32s3 machine ----
ALIVE=0
OUT=$(timeout 8 "$QEMU" -M esp32s3 -nographic -bios none -kernel "$ELF" 2>/dev/null) || ALIVE=$?
check "prints 42" "42" "$OUT"
check "prints 55" "55" "$OUT"
if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  idle loop alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL idle loop: QEMU exit $ALIVE (expected 124 = still running)"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-esp32s3: $pass passed, 0 failed"; else
  echo "emb-verify-esp32s3: $pass passed, $fail FAILED"; exit 1; fi

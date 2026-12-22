#!/usr/bin/env bash
# emb-verify-tmp105.sh — the jolt-emb I2C bus expansion: a real jolt I2C
# driver reading a real temperature sensor over the ESP32's hardware I2C
# controller.
#
# QEMU's esp32 machine attaches a real TMP105 I2C temperature sensor (address
# 0x48, set to 25.0°C) to the ESP32's native I2C controller. This script
# builds emb/demo/tmp105.jolt — a jolt driver that programs the controller's
# CMD registers, TX/RX FIFOs, and TRANS_START trigger to run a genuine I2C
# transaction — and asserts the sensor reads back 25°C with a clean
# transaction (TRANS_COMPLETE, no ACK_ERR), from serial output alone.
#
# The TMP105 stands for the popular I2C temperature-sensor class (TMP102,
# MCP9808, LM75); the same driver talks to the real part on hardware.
# Prereqs: xtensa-esp-elf-gcc, call0 picolibc, qemu-system-xtensa. Override
# paths via XTENSA_DIR / PICOLIBC / QEMU.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
XTENSA_DIR="${XTENSA_DIR:-/tmp/esp/xtensa-esp-elf}"
PICOLIBC="${PICOLIBC:-/tmp/picolibc-install/lib}"
QEMU="${QEMU:-/tmp/espressif-qemu-build/qemu/build/qemu-system-xtensa}"
cd "$ROOT"

pass=0; fail=0
check() { # check <label> <expected-substring> <actual>
  if echo "$3" | grep -q -- "$2"; then pass=$((pass+1)); echo "ok  $1";
  else fail=$((fail+1)); echo "FAIL $1: expected [$2] in [$3]"; fi
}

# ---- build (jolt source -> IR -> C -> call0 elf) ----
bin/jolt-emb build esp32 emb/demo/tmp105.jolt /tmp/emb-tmp105 >/dev/null
ELF=/tmp/emb-tmp105/prog.elf

# ---- Phase 0 gate: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU: the transaction runs, then idle until the soak timeout ----
ALIVE=0
OUT=$(timeout 15 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" 2>/dev/null) || ALIVE=$?

check "temperature read" "tmp105: temperature=25C"  "$OUT"
check "transaction OK"   "tmp105: i2c transaction OK (TRANS_COMPLETE, no ACK_ERR)" "$OUT"
check "clean finish"     "tmp105: done"             "$OUT"

# ---- no I2C errors / runtime failures ----
if echo "$OUT" | grep -q "error:\|je_fail\|illegal\|FAILED"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  10s soak: alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL soak: QEMU exit $ALIVE (expected 124 = still running at timeout)"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-tmp105: $pass passed, 0 failed"; else
  echo "emb-verify-tmp105: $pass passed, $fail FAILED"; exit 1; fi

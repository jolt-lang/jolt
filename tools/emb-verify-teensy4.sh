#!/usr/bin/env bash
# emb-verify-teensy4.sh — run a jolt-emb Teensy 4.0 (i.MX RT1062, Cortex-M7) ELF
# under QEMU and assert its console output.
#
# The `teensy4` target builds the jolt runtime for cortex-m7 (the RT1062's core)
# with the bsp_arm_cm.c semihosting driver (bkpt 0xAB). QEMU has no RT1062 model,
# so we run on the generic cortex-m7 machine mps2-an500 with -semihosting; the
# jolt runtime + semihosting console path are what's verified. On real hardware
# the same image runs on the RT1062 with a UART driver.
#
# Prereqs: arm-none-eabi-gcc, qemu-system-arm. Override via ARM_GCC / QEMU_ARM /
# MACHINE / DEMO.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
ARM_GCC="${ARM_GCC:-arm-none-eabi-gcc}"
QEMU_ARM="${QEMU_ARM:-qemu-system-arm}"
MACHINE="${MACHINE:-mps2-an500}"
DEMO="${DEMO:-emb/demo/hello.jolt}"
cd "$ROOT"

pass=0; fail=0
check() { if echo "$3" | grep -q -- "$2"; then pass=$((pass+1)); echo "ok  $1";
  else fail=$((fail+1)); echo "FAIL $1: expected [$2] in [$3]"; fi; }

command -v "$ARM_GCC" >/dev/null || { echo "emb-verify-teensy4: no $ARM_GCC" >&2; exit 1; }
command -v "$QEMU_ARM" >/dev/null || { echo "emb-verify-teensy4: no $QEMU_ARM" >&2; exit 1; }

# ---- build via the jolt-emb teensy4 target (jolt source -> IR -> C -> cortex-m7 elf) ----
bin/jolt-emb build teensy4 "$DEMO" /tmp/emb-teensy4 >/dev/null
ELF=/tmp/emb-teensy4/prog.elf

# ---- run under QEMU's cortex-m7 machine with semihosting ----
# QEMU routes the ARM semihosting console to stderr, so capture the merged
# stream (2>&1); stdout alone would be empty.
ALIVE=0
OUT=$(timeout 8 "$QEMU_ARM" -machine "$MACHINE" -nographic -semihosting -bios none -kernel "$ELF" 2>&1) || ALIVE=$?
check "prints 42" "42" "$OUT"
check "prints 55" "55" "$OUT"
if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then
  pass=$((pass+1)); echo "ok  idle loop alive at timeout (no exception)"
else
  fail=$((fail+1)); echo "FAIL idle loop: QEMU exit $ALIVE (expected 124 = still running)"
  echo "---- qemu diagnostics (exit $ALIVE) ----"
  echo "qemu: $("$QEMU_ARM" --version 2>&1 | head -1)"
fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-teensy4: $pass passed, 0 failed"; else
  echo "emb-verify-teensy4: $pass passed, $fail FAILED"; exit 1; fi

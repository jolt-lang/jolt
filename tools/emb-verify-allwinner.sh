#!/usr/bin/env bash
# emb-verify-allwinner.sh — build the jolt-emb Allwinner (sunxi H3) demo and run
# it under QEMU's Orange Pi PC machine, asserting it prints 42 and 55.
#
# The Allwinner target compiles the jolt runtime for cortex-a7 (ARM mode) and
# links it into the H3's SDRAM window (emb/bsp/awsunxi.ld); the sunxi UART0
# (base 0x01c28000) is the console (emb/bsp/bsp_awsunxi.c). QEMU's sunxi machines
# boot a -kernel ELF directly — do NOT pass -bios none (they reject it).
#
# This is the Allwinner baseline; richer examples (GPIO, I2C, the sunxi
# peripherals) hang off it. Prereqs: arm-none-eabi-gcc, qemu-system-arm.
# Override via ARM_GCC / QEMU_ARM / MACHINE.
#
# NOTE: this script deliberately uses QEMU_ARM, NOT QEMU. The esp32 CI job sets
# a job-level QEMU=.../qemu-system-xtensa for the xtensa steps; reading $QEMU
# here would pick up that xtensa-only binary, which has no "orangepi-pc" machine.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
ARM_GCC="${ARM_GCC:-arm-none-eabi-gcc}"
QEMU_ARM="${QEMU_ARM:-qemu-system-arm}"
MACHINE="${MACHINE:-orangepi-pc}"
cd "$ROOT"

pass=0; fail=0
check() { if echo "$3" | grep -q -- "$2"; then pass=$((pass+1)); echo "ok  $1";
  else fail=$((fail+1)); echo "FAIL $1: expected [$2] in [$3]"; fi; }

command -v "$ARM_GCC" >/dev/null || { echo "emb-verify-allwinner: no $ARM_GCC" >&2; exit 1; }
command -v "$QEMU_ARM" >/dev/null || { echo "emb-verify-allwinner: no $QEMU_ARM" >&2; exit 1; }

# ---- build via the jolt-emb allwinner target (jolt source -> IR -> C -> elf) ----
bin/jolt-emb build allwinner emb/demo/hello.jolt /tmp/emb-allwinner >/dev/null
ELF=/tmp/emb-allwinner/prog.elf

# ---- run under QEMU's Orange Pi PC (Allwinner H3); -kernel, no -bios none ----
# Capture qemu's stderr to a file so a failure shows WHY qemu exited (missing
# machine, bad option, kernel load error) instead of an empty [].
ALIVE=0
QEMU_ERR=/tmp/emb-allwinner-qemu.err
OUT=$(timeout 8 "$QEMU_ARM" -machine "$MACHINE" -nographic -kernel "$ELF" 2>"$QEMU_ERR") || ALIVE=$?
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
  echo "qemu stderr:"; sed 's/^/  /' "$QEMU_ERR" 2>/dev/null | head -8
  echo "allwinner/sunxi machines this qemu knows:"
  "$QEMU_ARM" -machine help 2>/dev/null | grep -iE 'orangepi|allwinner|sunxi|cubie|bananapi|lime|santics|pcplus' | sed 's/^/  /' | head -8 || true
fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-allwinner: $pass passed, 0 failed"; else
  echo "emb-verify-allwinner: $pass passed, $fail FAILED"; exit 1; fi

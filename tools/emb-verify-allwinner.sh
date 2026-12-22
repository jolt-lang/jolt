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
# Override via ARM_GCC / QEMU / MACHINE.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
ARM_GCC="${ARM_GCC:-arm-none-eabi-gcc}"
QEMU="${QEMU:-qemu-system-arm}"
MACHINE="${MACHINE:-orangepi-pc}"
cd "$ROOT"

pass=0; fail=0
check() { if echo "$3" | grep -q -- "$2"; then pass=$((pass+1)); echo "ok  $1";
  else fail=$((fail+1)); echo "FAIL $1: expected [$2] in [$3]"; fi; }

command -v "$ARM_GCC" >/dev/null || { echo "emb-verify-allwinner: no $ARM_GCC" >&2; exit 1; }
command -v "$QEMU" >/dev/null || { echo "emb-verify-allwinner: no $QEMU" >&2; exit 1; }

# ---- build via the jolt-emb allwinner target (jolt source -> IR -> C -> elf) ----
bin/jolt-emb build allwinner emb/demo/hello.jolt /tmp/emb-allwinner >/dev/null
ELF=/tmp/emb-allwinner/prog.elf

# ---- run under QEMU's Orange Pi PC (Allwinner H3); -kernel, no -bios none ----
ALIVE=0
OUT=$(timeout 8 "$QEMU" -machine "$MACHINE" -nographic -kernel "$ELF" 2>/dev/null) || ALIVE=$?
check "prints 42" "42" "$OUT"
check "prints 55" "55" "$OUT"
if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  idle loop alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL idle loop: QEMU exit $ALIVE (expected 124 = still running)"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-allwinner: $pass passed, 0 failed"; else
  echo "emb-verify-allwinner: $pass passed, $fail FAILED"; exit 1; fi

#!/usr/bin/env bash
# emb-verify-arm.sh — run a jolt-emb ARM (Cortex-M) ELF under QEMU and read its
# console output back from the RAM buffer that emb/bsp/bsp_arm_qemu.c writes to.
#
# QEMU's cortex-m machines raise SVCall on `swi` instead of trapping ARM
# semihosting, and gdb's `continue` to a flash breakpoint is unreliable on this
# stub, so this harness single-steps to main's halt loop and reads je_qemu_n /
# je_qemu_serial back over the gdbstub. On real hardware use emb/bsp/bsp_arm.c
# (semihosting) or a UART driver.
#
# usage: emb-verify-arm.sh <elf> [machine] [port] [steps]
set -euo pipefail
ELF="${1:?usage: emb-verify-arm.sh <elf> [machine] [port] [steps]}"
MACHINE="${2:-netduinoplus2}"
PORT="${3:-1234}"
STEPS="${4:-1500}"

SERIAL=$(arm-none-eabi-nm "$ELF" | awk '/ je_qemu_serial$/{print "0x"$1}')
NCOUNT=$(arm-none-eabi-nm "$ELF" | awk '/ je_qemu_n$/{print "0x"$1}')
[ -n "$SERIAL" ] && [ -n "$NCOUNT" ] || { echo "emb-verify-arm: no je_qemu_serial/je_qemu_n (build with bsp_arm_qemu.c)" >&2; exit 1; }

qemu-system-arm -machine "$MACHINE" -nographic -semihosting -bios none \
  -kernel "$ELF" -s -S >/tmp/emb-arm-qemu.log 2>&1 &
QPID=$!
trap 'kill $QPID 2>/dev/null || true; wait $QPID 2>/dev/null || true' EXIT
sleep 1

OUT=$(timeout 90 gdb-multiarch -batch \
    -ex 'set pagination off' -ex 'target remote localhost:'"$PORT" \
    -ex "stepi $STEPS" \
    -ex 'printf "je_qemu_n=%d\\n", *(int*)'"$NCOUNT" \
    -ex 'x/s (char*)'"$SERIAL" \
    -ex 'detach' -ex 'quit' "$ELF" 2>&1)

N=$(echo "$OUT" | sed -n 's/^je_qemu_n=\([0-9]*\).*/\1/p')
STR=$(echo "$OUT" | grep -o '"[^"]*"' | tail -1)
echo "machine=$MACHINE je_qemu_n=$N output=$STR"
[ -n "$N" ] && [ "$N" != "0" ] || { echo "emb-verify-arm: no output produced" >&2; exit 1; }

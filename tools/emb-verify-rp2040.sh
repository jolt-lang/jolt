#!/usr/bin/env bash
# emb-verify-rp2040.sh — the RP2040 (Cortex-M0+) build-only baseline.
#
# Upstream QEMU has no rp2040 machine (and no generic Cortex-M0+ machine), so —
# like the nano-every/ATmega4809 baseline — this target is verified by
# compile+link, not execution. This script builds emb/demo/hello.jolt for the
# rp2040 target and asserts the built image is structurally sound for the M0+:
#
#   - the vector table: word 0 is the initial SP (inside the RP2040's SRAM
#     window), word 1 is the reset handler (inside the XIP flash window) with
#     the Thumb bit set — M0+ is Thumb-only;
#   - the runtime's entry points are linked in (main, je_boot, je_out_putc,
#     reset_handler, _estack);
#   - the ELF is stamped for the Thumb-1 ARMv6-M target (readelf -A) — the
#     compiler's authoritative confirmation this is a Cortex-M0+ image.
#
# Execution on real hardware is the follow-up rung: picotool load the elf (or
# openocd), with the clock-tree/boot TODOs in emb/bsp/bsp_rp2040.c.
#
# usage: emb-verify-rp2040.sh   (DEMO=<source.jolt> to build something else)
# Prereqs: arm-none-eabi-gcc. Override via ARM_GCC.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DEMO="${DEMO:-emb/demo/hello.jolt}"
ARM_GCC="${ARM_GCC:-arm-none-eabi-gcc}"
cd "$ROOT"

pass=0; fail=0
ok()   { pass=$((pass+1)); echo "ok  $1"; }
bad()  { fail=$((fail+1)); echo "FAIL $1"; }

# ---- graceful skip when the toolchain is absent (nano-every style) ----
if ! command -v "$ARM_GCC" >/dev/null 2>&1; then
  echo "SKIP: emb-verify-rp2040 needs $ARM_GCC (sudo apt install gcc-arm-none-eabi)"
  echo "emb-verify-rp2040: SKIP - no arm-none-eabi-gcc (0 failed)"
  exit 0
fi

OUT=/tmp/emb-verify-rp2040
rm -rf "$OUT"
# ---- build the M0+ image (jolt source -> IR -> C -> cortex-m0plus elf) ----
if ! bin/jolt-emb build rp2040 "$DEMO" "$OUT" >"$OUT-build.log" 2>&1; then
  echo "FAIL: rp2040 build (see $OUT-build.log)"
  tail -5 "$OUT-build.log"
  echo "emb-verify-rp2040: 0 passed, 1 failed"
  exit 1
fi
ELF="$OUT/prog.elf"
[ -f "$ELF" ] || { echo "FAIL: no elf produced"; echo "emb-verify-rp2040: 0 passed, 1 failed"; exit 1; }
ok "rp2040 image builds and links"

NM="$(command -v arm-none-eabi-nm || echo "${ARM_GCC%-gcc}-nm")"
OBJCOPY="$(command -v arm-none-eabi-objcopy || echo "${ARM_GCC%-gcc}-objcopy")"
READELF="$(command -v arm-none-eabi-readelf || echo "${ARM_GCC%-gcc}-readelf")"

# ---- vector table: word 0 = SP in SRAM, word 1 = reset in flash + Thumb ----
# Dump just the .text section (the vector table is KEEP'd first in it) to raw
# bytes and read the first two words, assembled little-endian byte by byte so
# this is endian-safe and never pipes a huge disassembly into head.
"$OBJCOPY" -O binary -j .text "$ELF" "$OUT/vec.bin"
BYTES=$(od -A n -t x1 -N 8 "$OUT/vec.bin" | tr -d ' \n')
W0=$(( 0x${BYTES:6:2}${BYTES:4:2}${BYTES:2:2}${BYTES:0:2} ))
W1=$(( 0x${BYTES:14:2}${BYTES:12:2}${BYTES:10:2}${BYTES:8:2} ))
if [ "$W0" -ge $((0x20000000)) ] && [ "$W0" -le $((0x20042000)) ]; then
  ok "vector[0] initial SP in SRAM (0x$(printf %x "$W0"))"
else
  bad "vector[0] initial SP not in SRAM window: 0x$(printf %x "$W0")"
fi
if [ "$W1" -ge $((0x10000000)) ] && [ "$W1" -lt $((0x10200000)) ] && [ $((W1 & 1)) -eq 1 ]; then
  ok "vector[1] reset handler in XIP flash, Thumb bit set (0x$(printf %x "$W1"))"
else
  bad "vector[1] reset not a Thumb flash address: 0x$(printf %x "$W1")"
fi

# ---- runtime entry points linked in ----
for sym in main je_boot je_out_putc reset_handler _estack; do
  if "$NM" "$ELF" | grep -q " $sym\$"; then
    ok "symbol $sym linked"
  else
    bad "symbol $sym missing"
  fi
done

# ---- ISA check: the ELF must be stamped for the Thumb-1 ARMv6-M (Cortex-M0+)
# target. readelf -A reports the compiler's authoritative target attributes;
# this is robust (objdump's linear-sweep disasm desyncs over data and reports
# phantom ldm/stm) and directly confirms the M0+ build.
ATTRS=$("$READELF" -A "$ELF")
if echo "$ATTRS" | grep -qE 'Tag_CPU_arch: v6[S]?-M'; then
  ok "ELF CPU arch is ARMv6-M (Cortex-M0+ family)"
else
  bad "ELF CPU arch is not ARMv6-M: $(echo "$ATTRS" | grep 'Tag_CPU_arch:' || echo missing)"
fi
if echo "$ATTRS" | grep -q 'Tag_THUMB_ISA_use: Thumb-1'; then
  ok "ELF uses the Thumb-1 ISA (M0+ is Thumb-only)"
else
  bad "ELF is not stamped Thumb-1"
fi

echo
echo "emb-verify-rp2040: $pass passed, $fail failed"
[ "$fail" -eq 0 ]

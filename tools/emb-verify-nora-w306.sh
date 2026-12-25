#!/usr/bin/env bash
# emb-verify-nora-w306.sh — BUILD baseline for the SparkFun Thing Plus nORA W306
# (Realtek RTL8720DF, Cortex-M33 main core + Cortex-M23 low-power core).
#
# This is a build-only baseline: the jolt runtime compiles and links cleanly for
# cortex-m33 (the RTL8720DF's main core), proving the runtime + toolchain support
# the chip. QEMU's cortex-m33 machines (mps2-an505/an521, musca-b1) do NOT
# execute the image — the RTL8720DF is a dual-core TrustZone part and QEMU has no
# RTL8720DF model — so there is no QEMU run step here. On real hardware the image
# runs on the RTL8720DF with a UART driver (via the Realtek/ambd Arduino core).
#
# Prereqs: arm-none-eabi-gcc. Override via ARM_GCC / DEMO.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
ARM_GCC="${ARM_GCC:-arm-none-eabi-gcc}"
DEMO="${DEMO:-emb/demo/hello.jolt}"
cd "$ROOT"

pass=0; fail=0
check() { if echo "$3" | grep -q -- "$2"; then pass=$((pass+1)); echo "ok  $1";
  else fail=$((fail+1)); echo "FAIL $1: expected [$2] in [$3]"; fi; }

command -v "$ARM_GCC" >/dev/null || { echo "emb-verify-nora-w306: no $ARM_GCC" >&2; exit 1; }

# ---- build via the jolt-emb nora-w306 target (jolt source -> IR -> C -> cortex-m33 elf) ----
if bin/jolt-emb build nora-w306 "$DEMO" /tmp/emb-nora-w306 >/tmp/emb-nora-build.log 2>&1; then
  pass=$((pass+1)); echo "ok  cortex-m33 build links"
else
  fail=$((fail+1)); echo "FAIL cortex-m33 build"; sed 's/^/  /' /tmp/emb-nora-build.log | tail -6
fi
ELF=/tmp/emb-nora-w306/prog.elf

# ---- the elf is a real cortex-m33 (v8-M.main) image ----
if [ -f "$ELF" ]; then
  pass=$((pass+1)); echo "ok  elf produced"
  ARCH=$(arm-none-eabi-readelf -A "$ELF" 2>/dev/null | grep -iE 'Tag_CPU_arch|Tag_CPU_raw_name' | head -2)
  check "targets v8-M.main (cortex-m33)" "v8-M.main" "$ARCH"
else
  fail=$((fail+1)); echo "FAIL no elf produced"
fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-nora-w306: $pass passed, 0 failed (build-only baseline)"; else
  echo "emb-verify-nora-w306: $pass passed, $fail FAILED"; exit 1; fi

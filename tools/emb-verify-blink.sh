#!/usr/bin/env bash
# emb-verify-blink.sh — Phase 1 of the jolt-emb project ladder: the GPIO rung.
#
# Builds emb/demo/blink.jolt (a real jolt program: def/loop/recur/if/str +
# mmio-read/mmio-write) for esp32 and asserts, from serial output alone, that
# GPIO2 blinks through the QEMU GPIO model: output-enabled pins loop back into
# IN reads, so "on N in=4" / "off N in=0" IS the pin state the firmware wrote.
#
# Prereqs: xtensa-esp-elf-gcc, call0 picolibc, qemu-system-xtensa with
# emb/patches/qemu-esp32-gpio-offsets.patch applied (CI applies it after the
# espressif/qemu checkout; without it the GPIO registers are inert and the
# in= checks fail with 0 — the patch is the platform gate for this rung).
# Override paths via XTENSA_DIR / PICOLIBC / QEMU.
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
count_is() { # count_is <label> <expected> <pattern> <actual>
  local n
  n=$(echo "$4" | grep -c -- "$3" || true)
  if [ "$n" = "$2" ]; then pass=$((pass+1)); echo "ok  $1 ($n)";
  else fail=$((fail+1)); echo "FAIL $1: expected $2 lines matching [$3], got $n"; fi
}

# ---- build (jolt source -> IR -> C -> call0 elf) ----
bin/jolt-emb build esp32 emb/demo/blink.jolt /tmp/emb-blink >/dev/null
ELF=/tmp/emb-blink/prog.elf

# ---- Phase 0 gate on this program: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU: 10 blinks complete, then the idle loop spins until the
# soak timeout kills it — exit 124 means "still alive, never faulted" ----
ALIVE=0
OUT=$(timeout 12 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" 2>/dev/null) || ALIVE=$?

check "boot line"           "blink: GPIO2 enabled" "$OUT"
count_is "10 lit cycles"    10 "^on .* in=4$"      "$OUT"
count_is "10 dark cycles"   10 "^off .* in=0$"     "$OUT"
check "loop result printed" "^10$"                 "$OUT"
check "clean finish"        "blink done"           "$OUT"
if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  10s soak: alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL soak: QEMU exit $ALIVE (expected 124 = still running at timeout)"; fi

# strict alternation: the on/off stream must be exactly on 0, off 0, ... on 9, off 9
ACTUAL=$(echo "$OUT" | grep -E '^(on|off) ' | awk '{print $1, $2}')
EXPECTED=$(for n in 0 1 2 3 4 5 6 7 8 9; do echo "on $n"; echo "off $n"; done)
if [ "$ACTUAL" = "$EXPECTED" ]; then pass=$((pass+1)); echo "ok  strict on/off alternation 0..9";
else fail=$((fail+1)); echo "FAIL alternation: got [$ACTUAL], expected [$EXPECTED]"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-blink: $pass passed, 0 failed"; else
  echo "emb-verify-blink: $pass passed, $fail FAILED"; exit 1; fi

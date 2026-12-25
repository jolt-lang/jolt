#!/usr/bin/env bash
# emb-verify-button.sh — Phase 1 of the jolt-emb project ladder: button rung.
#
# Builds emb/demo/button.jolt (debounce state machine + LED on the real GPIO
# model) for esp32 and asserts, from serial output alone, that the debounce
# commits exactly two transitions — press @18, release @28 — with the scripted
# bounces (12, 15, 22, 25) never reaching the threshold, and that the LED pin
# state follows the commits (IN readback: 4 while lit, 0 while dark).
#
# QEMU's GPIO model has no input-injection seam, so the raw button is a
# scripted chatter pattern behind the raw-button seam (strategy 2: HAL mock,
# LED toggle on the real model). Same script shape as emb-verify-blink.sh.
# Prereqs: xtensa-esp-elf-gcc, call0 picolibc, qemu-system-xtensa with
# emb/patches/qemu-esp32-gpio-offsets.patch applied. Override paths via
# XTENSA_DIR / PICOLIBC / QEMU.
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
bin/jolt-emb build esp32 emb/demo/button.jolt /tmp/emb-button >/dev/null
ELF=/tmp/emb-button/prog.elf

# ---- Phase 0 gate on this program: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU: 30 ticks complete, then the idle loop spins until the
# soak timeout kills it — exit 124 means "still alive, never faulted" ----
ALIVE=0
OUT=$(timeout 12 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" 2>/dev/null) || ALIVE=$?

check "boot line"            "button: GPIO2 enabled, debounce=3" "$OUT"
check "press commit @18"     "commit press @18 led=1 in=4"       "$OUT"
check "release commit @28"   "commit release @28 led=0 in=0"     "$OUT"
check "loop result printed"  "^2$"                                "$OUT"
check "final state line"     "final: commits=2 led=0 in=0"       "$OUT"
check "clean finish"         "button done"                        "$OUT"
# exactly two commits: no bounce ever crossed the threshold
NC=$(echo "$OUT" | grep -c "^commit " || true)
if [ "$NC" = "2" ]; then pass=$((pass+1)); echo "ok  exactly 2 commits (bounces filtered)";
else fail=$((fail+1)); echo "FAIL commit count: expected 2, got $NC"; fi
if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  10s soak: alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL soak: QEMU exit $ALIVE (expected 124 = still running at timeout)"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-button: $pass passed, 0 failed"; else
  echo "emb-verify-button: $pass passed, $fail FAILED"; exit 1; fi

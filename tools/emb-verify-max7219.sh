#!/usr/bin/env bash
# emb-verify-max7219.sh — Phase 4 of the jolt-emb project ladder: MAX7219 8x8
# LED matrix display driver.
#
# Builds emb/demo/max7219.jolt for esp32 and asserts the rendered frame from
# serial output alone: the driver extracts each pixel with bitwise ops and
# renders an 8x8 smiley face, then counts the lit pixels. The exact ASCII art
# and the pixels-lit total (22) are asserted.
#
# QEMU models neither SPI nor the MAX7219, so the display is a HAL mock
# (strategy 2); on silicon `max7219-row` becomes SPI writes to the MAX7219's
# row registers after the init sequence, the render logic is identical.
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
bin/jolt-emb build esp32 emb/demo/max7219.jolt /tmp/emb-max7219 >/dev/null
ELF=/tmp/emb-max7219/prog.elf

# ---- Phase 0 gate: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU: frame renders, then idle until the soak timeout ----
ALIVE=0
OUT=$(timeout 15 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" 2>/dev/null) || ALIVE=$?

check "init line"    "max7219: init decode-mode=0 scan-limit=7 intensity=4 display-on" "$OUT"
check "clean finish" "max7219 done"                                                     "$OUT"
check "pixels lit"   "max7219: pixels-lit=22"                                           "$OUT"

# ---- the exact 8x8 frame (smiley), row by row ----
EXPECTED_ROWS=(
  "row 0 |........|"
  "row 1 |..####..|"
  "row 2 |.#....#.|"
  "row 3 |#.#..#.#|"
  "row 4 |#......#|"
  "row 5 |#.#..#.#|"
  "row 6 |.#....#.|"
  "row 7 |..####..|"
)
NR=$(echo "$OUT" | grep -c '^row [0-7] |' || true)
if [ "$NR" = "8" ]; then pass=$((pass+1)); echo "ok  8 row lines";
else fail=$((fail+1)); echo "FAIL row lines: got $NR, expected 8"; fi
for i in 0 1 2 3 4 5 6 7; do
  want="${EXPECTED_ROWS[$i]}"
  got=$(echo "$OUT" | grep "^row $i |" || true)
  if [ "$got" = "$want" ]; then pass=$((pass+1)); echo "ok  $want";
  else fail=$((fail+1)); echo "FAIL row $i: got [$got], expected [$want]"; fi
done

if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  10s soak: alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL soak: QEMU exit $ALIVE (expected 124 = still running at timeout)"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-max7219: $pass passed, 0 failed"; else
  echo "emb-verify-max7219: $pass passed, $fail FAILED"; exit 1; fi

#!/usr/bin/env bash
# emb-verify-scope.sh — Phase 3 of the jolt-emb project ladder: DMA scope.
#
# Builds emb/demo/scope.jolt for esp32 and asserts the capture from serial
# output alone: 16 samples of the deterministic mock-ADC triangle waveform
# (0,24,...,168,168,...,24,0), strictly increasing microsecond timestamps
# from TIMG0 timer0 (a real ESP32 peripheral — T0UPDATE latches the 1MHz
# counter into T0LO/T0HI, exactly as on silicon), and the correct summary
# statistics (sum=1344 min=0 max=168 mean=84).
#
# QEMU models neither DMA nor an ADC, so the sample source is a HAL mock
# (strategy 2 — the capture pipeline around it is what the rung proves).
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
bin/jolt-emb build esp32 emb/demo/scope.jolt /tmp/emb-scope >/dev/null
ELF=/tmp/emb-scope/prog.elf

# ---- Phase 0 gate on this program: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU: 16 samples complete, then the idle loop spins until the
# soak timeout kills it — exit 124 means "still alive, never faulted" ----
ALIVE=0
OUT=$(timeout 15 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" 2>/dev/null) || ALIVE=$?

check "boot line"    "scope: TIMG0 @1MHz, mock ADC triangle, 16 samples" "$OUT"
check "loop result"  "^16$"                                               "$OUT"
check "clean finish" "scope done"                                         "$OUT"

# ---- the waveform: 16 samples, exact triangle 0..168..0 ----
EXPECTED_VALS="0 24 48 72 96 120 144 168 168 144 120 96 72 48 24 0"
ACTUAL_VALS=$(echo "$OUT" | grep '^sample ' | sed 's/.*v=//')
ACTUAL_VALS=$(echo "$ACTUAL_VALS" | paste -sd' ' -)
if [ "$ACTUAL_VALS" = "$EXPECTED_VALS" ]; then
  pass=$((pass+1)); echo "ok  16 samples, exact triangle 0..168..0"
else
  fail=$((fail+1)); echo "FAIL waveform: got [$ACTUAL_VALS], expected [$EXPECTED_VALS]"
fi
NS=$(echo "$OUT" | grep -c '^sample [0-9]* t=' || true)
if [ "$NS" = "16" ]; then pass=$((pass+1)); echo "ok  16 sample lines";
else fail=$((fail+1)); echo "FAIL sample lines: got $NS, expected 16"; fi

# ---- timestamps: strictly increasing (real TIMG0 counter) ----
TS=$(echo "$OUT" | grep '^sample ' | sed 's/.*t=\([0-9]*\) .*/\1/')
MONO=$(echo "$TS" | awk 'NR==1{prev=$1; ok=1; next} {if ($1 <= prev) ok=0; prev=$1} END{print ok}')
if [ "$MONO" = "1" ]; then pass=$((pass+1)); echo "ok  timestamps strictly increasing (TIMG0)";
else fail=$((fail+1)); echo "FAIL timestamps not monotonic: [$TS]"; fi
NONZERO=$(echo "$TS" | awk '$1 > 0 {n++} END{print n+0}')
if [ "$NONZERO" = "16" ]; then pass=$((pass+1)); echo "ok  all 16 timestamps non-zero";
else fail=$((fail+1)); echo "FAIL timestamps: $NONZERO/16 non-zero"; fi

# ---- summary statistics ----
check "summary stats" "summary: n=16 sum=1344 min=0 max=168 mean=84" "$OUT"

if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  10s soak: alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL soak: QEMU exit $ALIVE (expected 124 = still running at timeout)"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-scope: $pass passed, 0 failed"; else
  echo "emb-verify-scope: $pass passed, $fail FAILED"; exit 1; fi

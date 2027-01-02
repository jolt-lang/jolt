#!/usr/bin/env bash
# emb-verify-templog.sh — Phase 3 of the jolt-emb project ladder: temp logger.
#
# Builds emb/demo/templog.jolt for esp32 and asserts the log from serial
# output alone: 8 samples with the deterministic mock-sensor curve
# (22.5..23.9°C in 0.2°C steps) and strictly increasing microsecond
# timestamps from TIMG0 timer0 (a real ESP32 peripheral — T0UPDATE latches
# the running 1MHz counter into T0LO/T0HI, exactly as on silicon).
#
# The sensor is a HAL mock (strategy 2 — QEMU has no I2C sensor models); on
# silicon `sensor-read` becomes an I2C transaction, the logging pipeline is
# identical. Prereqs: xtensa-esp-elf-gcc, call0 picolibc, qemu-system-xtensa.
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

# ---- build (jolt source -> IR -> C -> call0 elf) ----
bin/jolt-emb build esp32 emb/demo/templog.jolt /tmp/emb-templog >/dev/null
ELF=/tmp/emb-templog/prog.elf

# ---- Phase 0 gate on this program: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU: 8 samples complete, then the idle loop spins until the
# soak timeout kills it — exit 124 means "still alive, never faulted" ----
ALIVE=0
OUT=$(timeout 15 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" 2>/dev/null) || ALIVE=$?

check "boot line"    "templog: TIMG0 timer0 @1MHz, mock sensor, 8 samples" "$OUT"
check "loop result"  "^8$"                                                  "$OUT"
check "clean finish" "templog done"                                         "$OUT"

# ---- the log: 8 samples, k=0..7, exact mock-sensor curve ----
EXPECTED_TEMPS="22.5 22.7 22.9 23.1 23.3 23.5 23.7 23.9"
ACTUAL_TEMPS=$(echo "$OUT" | grep '^sample ' | sed 's/.*temp=//')
ACTUAL_TEMPS=$(echo "$ACTUAL_TEMPS" | paste -sd' ' -)
if [ "$ACTUAL_TEMPS" = "$EXPECTED_TEMPS" ]; then
  pass=$((pass+1)); echo "ok  8 samples, exact sensor curve 22.5..23.9"
else
  fail=$((fail+1)); echo "FAIL sensor curve: got [$ACTUAL_TEMPS], expected [$EXPECTED_TEMPS]"
fi
NS=$(echo "$OUT" | grep -c '^sample [0-7] t=' || true)
if [ "$NS" = "8" ]; then pass=$((pass+1)); echo "ok  8 sample lines";
else fail=$((fail+1)); echo "FAIL sample lines: got $NS, expected 8"; fi

# ---- timestamps: strictly increasing (real TIMG0 counter) ----
TS=$(echo "$OUT" | grep '^sample ' | sed 's/.*t=\([0-9]*\) .*/\1/')
MONO=$(echo "$TS" | awk 'NR==1{prev=$1; ok=1; next} {if ($1 <= prev) ok=0; prev=$1} END{print ok}')
if [ "$MONO" = "1" ]; then pass=$((pass+1)); echo "ok  timestamps strictly increasing (TIMG0)";
else fail=$((fail+1)); echo "FAIL timestamps not monotonic: [$TS]"; fi
NONZERO=$(echo "$TS" | awk '$1 > 0 {n++} END{print n+0}')
if [ "$NONZERO" = "8" ]; then pass=$((pass+1)); echo "ok  all 8 timestamps non-zero";
else fail=$((fail+1)); echo "FAIL timestamps: $NONZERO/8 non-zero"; fi

if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  10s soak: alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL soak: QEMU exit $ALIVE (expected 124 = still running at timeout)"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-templog: $pass passed, 0 failed"; else
  echo "emb-verify-templog: $pass passed, $fail FAILED"; exit 1; fi

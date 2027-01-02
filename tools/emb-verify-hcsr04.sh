#!/usr/bin/env bash
# emb-verify-hcsr04.sh — Phase 4 of the jolt-emb project ladder: HC-SR04
# ultrasonic distance logger with proximity alarm.
#
# Builds emb/demo/hcsr04.jolt for esp32 and asserts the log from serial output
# alone: 8 distance samples on the deterministic mock curve (200,145,90,35,30,
# 80,130,180 cm), an ALARM marker on exactly the two sub-50cm samples (k=3,4),
# total alarms=2, and strictly increasing microsecond timestamps from TIMG0
# timer0 (a real ESP32 peripheral — T0UPDATE latches the running 1MHz counter).
#
# Phase 4 devices (ultrasonic sensors) are not modelled in QEMU, so the sensor
# is a HAL mock (strategy 2); on silicon `sensor-distance-cm` becomes an HC-SR04
# trigger/echo measurement, the logging + alarm pipeline is identical. Prereqs:
# xtensa-esp-elf-gcc, call0 picolibc, qemu-system-xtensa. Override paths via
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
bin/jolt-emb build esp32 emb/demo/hcsr04.jolt /tmp/emb-hcsr04 >/dev/null
ELF=/tmp/emb-hcsr04/prog.elf

# ---- Phase 0 gate: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU: 8 samples complete, then idle until the soak timeout ----
ALIVE=0
OUT=$(timeout 15 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" 2>/dev/null) || ALIVE=$?

check "boot line"    "hcsr04: TIMG0 timer0 @1MHz, mock ultrasonic, alarm < 50cm" "$OUT"
check "clean finish" "hcsr04 done"                                                 "$OUT"
check "total alarms" "hcsr04: total alarms=2"                                      "$OUT"

# ---- the log: 8 samples, exact mock distance curve ----
EXPECTED="200 145 90 35 30 80 130 180"
ACTUAL=$(echo "$OUT" | grep '^sample ' | sed 's/.*dist=\([0-9]*\).*/\1/')
ACTUAL=$(echo "$ACTUAL" | paste -sd' ' -)
if [ "$ACTUAL" = "$EXPECTED" ]; then
  pass=$((pass+1)); echo "ok  8 samples, exact distance curve 200..180"
else
  fail=$((fail+1)); echo "FAIL distance curve: got [$ACTUAL], expected [$EXPECTED]"
fi
NS=$(echo "$OUT" | grep -c '^sample [0-7] t=' || true)
if [ "$NS" = "8" ]; then pass=$((pass+1)); echo "ok  8 sample lines";
else fail=$((fail+1)); echo "FAIL sample lines: got $NS, expected 8"; fi

# ---- ALARM on exactly the two close samples (k=3,4), nowhere else ----
NA=$(echo "$OUT" | grep -c 'ALARM' || true)
if [ "$NA" = "2" ]; then pass=$((pass+1)); echo "ok  exactly 2 ALARM markers";
else fail=$((fail+1)); echo "FAIL ALARM count: got $NA, expected 2"; fi
check "ALARM on k=3" "sample 3 .*dist=35 ALARM" "$(echo "$OUT" | grep '^sample 3 ')"
check "ALARM on k=4" "sample 4 .*dist=30 ALARM" "$(echo "$OUT" | grep '^sample 4 ')"
if echo "$OUT" | grep '^sample ' | grep -v 'ALARM' | grep -qE 'dist=(35|30) '; then
  fail=$((fail+1)); echo "FAIL a close sample lacks ALARM"
else pass=$((pass+1)); echo "ok  no close sample missing ALARM"; fi

# ---- timestamps: strictly increasing (real TIMG0 counter) ----
TS=$(echo "$OUT" | grep '^sample ' | sed 's/^sample [0-7]* t=\([0-9]*\) .*/\1/')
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
if [ "$fail" = 0 ]; then echo "emb-verify-hcsr04: $pass passed, 0 failed"; else
  echo "emb-verify-hcsr04: $pass passed, $fail FAILED"; exit 1; fi

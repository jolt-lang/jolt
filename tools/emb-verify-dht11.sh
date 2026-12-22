#!/usr/bin/env bash
# emb-verify-dht11.sh — Phase 4 of the jolt-emb project ladder: DHT11
# temperature+humidity sensor with the real driver's integrity check.
#
# Builds emb/demo/dht11.jolt for esp32 and asserts the log from serial output
# alone: 8 samples on the deterministic mock curve (humidity 40..54 %RH,
# temperature 20..27°C), the driver's checksum recomputation marking exactly
# one sample CRC-ERR (the corrupted sample 5) and the other seven VALID, the
# summary valid=7 crc-errors=1, and strictly increasing microsecond timestamps
# from TIMG0 timer0 (a real ESP32 peripheral — T0UPDATE latches the running
# 1MHz counter).
#
# QEMU models no DHT11, so the sensor is a HAL mock (strategy 2); on silicon
# the packet fields become a single-wire read, the integrity check is identical.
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
bin/jolt-emb build esp32 emb/demo/dht11.jolt /tmp/emb-dht11 >/dev/null
ELF=/tmp/emb-dht11/prog.elf

# ---- Phase 0 gate: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU: 8 samples complete, then idle until the soak timeout ----
ALIVE=0
OUT=$(timeout 15 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" 2>/dev/null) || ALIVE=$?

check "boot line"    "dht11: TIMG0 timer0 @1MHz, mock sensor, checksum validation" "$OUT"
check "clean finish" "dht11 done"                                                    "$OUT"
check "summary"      "dht11: valid=7 crc-errors=1"                                   "$OUT"

# ---- the log: 8 samples, exact mock humidity/temperature curve ----
EXPECTED_HUM="40 42 44 46 48 50 52 54"
EXPECTED_TMP="20 21 22 23 24 25 26 27"
AH=$(echo "$OUT" | grep '^sample ' | sed 's/.*hum=\([0-9]*\)%.*/\1/' | paste -sd' ' -)
AT=$(echo "$OUT" | grep '^sample ' | sed 's/.*temp=\([0-9]*\)C.*/\1/' | paste -sd' ' -)
if [ "$AH" = "$EXPECTED_HUM" ]; then
  pass=$((pass+1)); echo "ok  8 samples, humidity curve 40..54"
else
  fail=$((fail+1)); echo "FAIL humidity curve: got [$AH], expected [$EXPECTED_HUM]"
fi
if [ "$AT" = "$EXPECTED_TMP" ]; then
  pass=$((pass+1)); echo "ok  8 samples, temperature curve 20..27"
else
  fail=$((fail+1)); echo "FAIL temperature curve: got [$AT], expected [$EXPECTED_TMP]"
fi
NS=$(echo "$OUT" | grep -c '^sample [0-7] t=' || true)
if [ "$NS" = "8" ]; then pass=$((pass+1)); echo "ok  8 sample lines";
else fail=$((fail+1)); echo "FAIL sample lines: got $NS, expected 8"; fi

# ---- integrity check: exactly one CRC-ERR (sample 5), seven VALID ----
NV=$(echo "$OUT" | grep -c ' VALID$' || true)
NE=$(echo "$OUT" | grep -c ' CRC-ERR$' || true)
if [ "$NV" = "7" ]; then pass=$((pass+1)); echo "ok  7 VALID samples";
else fail=$((fail+1)); echo "FAIL VALID count: got $NV, expected 7"; fi
if [ "$NE" = "1" ]; then pass=$((pass+1)); echo "ok  1 CRC-ERR sample";
else fail=$((fail+1)); echo "FAIL CRC-ERR count: got $NE, expected 1"; fi
check "CRC-ERR is sample 5" "sample 5 .*chk=99 CRC-ERR" "$(echo "$OUT" | grep '^sample 5 ')"
if echo "$OUT" | grep -q 'sample [0-467] .*CRC-ERR'; then
  fail=$((fail+1)); echo "FAIL a non-corrupted sample marked CRC-ERR"
else pass=$((pass+1)); echo "ok  no false CRC-ERR on clean samples"; fi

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
if [ "$fail" = 0 ]; then echo "emb-verify-dht11: $pass passed, 0 failed"; else
  echo "emb-verify-dht11: $pass passed, $fail FAILED"; exit 1; fi

#!/usr/bin/env bash
# verify-gps-lib.sh — Arduino library test suite: the TinyGPSPlus rung.
#
# Builds emb/demo/libraries/gps-demo.jolt — a real jolt program that calls the
# vendored TinyGPSPlus NMEA parser (mikalhart, LGPL-2.1+) through the jolt.ffi
# seam — for the Arduino (ATmega328P) target with the library + shim linked in
# via JOLT_EMB_LIB_SRC, runs the firmware under simavr, and asserts the parsed
# values it prints over UART (latitude, longitude, altitude, satellites, speed)
# against the same library+shim compiled for the host.
#
# This rung is what proves the Arduino-library seam on a second, substantial
# library (a real string/parsing library, not just math): jolt source ->
# jolt.ffi binding -> C dispatcher -> real TinyGPSPlus code under emulation.
#
# Prereqs: the vendored TinyGPSPlus (run `make emb-vendor`), avr-gcc/avr-g++,
# simavr, g++. Override GXX / SIMAVR.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
LIBDIR="$ROOT/emb/demo/libraries/gps"
VENDOR="$ROOT/emb/demo/libraries/vendor/TinyGPSPlus"
SIMAVR="${SIMAVR:-simavr}"
GXX="${GXX:-g++}"
cd "$ROOT"

pass=0; fail=0
ok()   { pass=$((pass+1)); echo "ok  $1"; }
bad()  { fail=$((fail+1)); echo "FAIL $1"; }
check() { if echo "$3" | grep -q -- "$2"; then ok "$1"; else bad "$1: expected [$2] in [$3]"; fi; }
close_to() { # close_to <label> <a> <b> — within 1% relative
  awk -v a="$2" -v b="$3" 'BEGIN {
    d = a - b; if (d < 0) d = -d
    r = (b < 0 ? -b : b); if (r < 1) r = 1
    exit (d <= 0.01 * r) ? 0 : 1
  }' && ok "$1 ($2)" || bad "$1: $2 vs $3"
}

# ---- graceful skip when prereqs are absent (nano-every style) ----
missing=()
command -v jolt      >/dev/null 2>&1 || missing+=("jolt")
command -v cc        >/dev/null 2>&1 || missing+=("cc")
command -v avr-gcc   >/dev/null 2>&1 || missing+=("avr-gcc")
command -v avr-g++   >/dev/null 2>&1 || missing+=("avr-g++")
command -v "$SIMAVR" >/dev/null 2>&1 || missing+=("simavr")
command -v "$GXX"    >/dev/null 2>&1 || missing+=("g++")
[ -f "$VENDOR/src/TinyGPS++.cpp" ] || missing+=("vendor/TinyGPSPlus (run: make emb-vendor)")
if [ ${#missing[@]} -gt 0 ]; then
  echo "SKIP: emb-verify-gps-lib needs: ${missing[*]}"
  echo "SKIP: install the toolchain with: sudo apt install gcc-avr avr-libc simavr"
  echo "SKIP: fetch the library with:     make emb-vendor"
  echo "SKIP: (the zero-friction ffi proof, tools/emb-verify-ffi-host.sh, needs none of these)"
  echo "emb-verify-gps-lib: SKIP - missing prereqs (0 failed)"
  exit 0
fi

# ---- reference: same library + shim, host-compiled ----
REFDIR="$(mktemp -d /tmp/emb-gps-ref-XXXXXX)"
cat > "$REFDIR/ref-main.cpp" <<'EOF'
#include <stdio.h>
extern "C" void je_gps_parse_sample();
extern "C" double je_gps_lat();
extern "C" double je_gps_lng();
extern "C" double je_gps_alt();
extern "C" long long je_gps_sats();
extern "C" double je_gps_speed();
int main() {
  je_gps_parse_sample();
  printf("%.6f\n%.6f\n%.6f\n%lld\n%.6f\n",
         je_gps_lat(), je_gps_lng(), je_gps_alt(), je_gps_sats(), je_gps_speed());
  return 0;
}
EOF
"$GXX" -DARDUINO -Os -I"$LIBDIR" -I"$VENDOR/src" \
  "$REFDIR/ref-main.cpp" "$LIBDIR/gps_shim.cpp" "$VENDOR/src/TinyGPS++.cpp" \
  -o "$REFDIR/gps-ref" || { echo "FAIL: host reference build"; exit 1; }
read -r Rlat Rlng Ralt Rsats Rspd < <("$REFDIR/gps-ref" | tr '\n' ' ') || true

# Triangulate the reference against the known sample-fix values.
close_to "reference sanity lat (48.1173)"   "$Rlat" "48.1173"
close_to "reference sanity lng (11.516667)" "$Rlng" "11.516667"
close_to "reference sanity alt (545.4)"     "$Ralt" "545.4"
close_to "reference sanity sats (8)"        "$Rsats" "8"
close_to "reference sanity speed (22.4)"    "$Rspd" "22.4"

# ---- firmware: jolt source -> C -> ATmega328P elf with the library linked ----
JOLT_EMB_LIB_SRC="$VENDOR/src/TinyGPS++.cpp $LIBDIR/gps_shim.cpp" \
JOLT_EMB_LIB_INC="$LIBDIR $VENDOR/src" \
  bin/jolt-emb build arduino "$ROOT/emb/demo/libraries/gps-demo.jolt" /tmp/emb-gps >/dev/null
ELF=/tmp/emb-gps/prog.elf

# ---- run under simavr; simavr sends UART to stderr and colors it ----
OUT="$(timeout 15 "$SIMAVR" -m atmega328p -f 16000000 "$ELF" 2>&1 >/dev/null | sed -E 's/\x1b\[[0-9;]*m//g')" || true

check "completion marker" "gps rung done" "$OUT"
nums=()
while read -r n; do nums+=("${n%.}"); done < <(echo "$OUT" | grep -E '^[0-9]+(\.[0-9]+)?\.?$|^-[0-9]+(\.[0-9]+)?\.?$' || true)
if [ "${#nums[@]}" -eq 5 ]; then ok "five numeric outputs"
else bad "expected 5 numeric outputs, got ${#nums[@]} in [$OUT]"; fi
if [ "${#nums[@]}" -eq 5 ]; then
  close_to "gps lat"    "${nums[0]}" "$Rlat"
  close_to "gps lng"    "${nums[1]}" "$Rlng"
  close_to "gps alt"    "${nums[2]}" "$Ralt"
  close_to "gps sats"   "${nums[3]}" "$Rsats"
  close_to "gps speed"  "${nums[4]}" "$Rspd"
fi

echo
echo "$pass passed, $fail failed"
[ "$fail" -eq 0 ]

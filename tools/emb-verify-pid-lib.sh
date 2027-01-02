#!/usr/bin/env bash
# verify-pid.sh — Arduino library test suite: the Arduino-PID-Library rung.
#
# Builds emb/demo/libraries/pid-demo.jolt — a real jolt program that calls
# the vendored Arduino-PID-Library (br3ttb, MIT) through the jolt.ffi seam
# — for the Arduino (ATmega328P) target with the library + shim linked in
# via JOLT_EMB_LIB_SRC, runs the firmware under simavr, and asserts the PID
# outputs it prints over UART.
#
# Triangulation: the same library + shim sources are compiled for the host
# with -Ddouble=float -ffp-contract=off, which makes host arithmetic
# binary32 — the precision avr-gcc's 32-bit double uses — and the
# firmware's outputs are compared against that reference (which is itself
# sanity-checked against the hand-computed 72, 53.5, 34.5).
#
# This rung is what proves the Arduino-library seam end to end: jolt source
# -> jolt.ffi/__cfn binding -> C dispatcher -> real Arduino library code
# under emulation.
#
# Prereqs: avr-gcc (gcc-avr), avr-g++, simavr. Override GXX / SIMAVR.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
LIBDIR="$ROOT/emb/demo/libraries/pid"
VENDOR="$ROOT/emb/demo/libraries/vendor/Arduino-PID-Library"
SIMAVR="${SIMAVR:-simavr}"
GXX="${GXX:-g++}"
cd "$ROOT"

pass=0; fail=0
ok()   { pass=$((pass+1)); echo "ok  $1"; }
bad()  { fail=$((fail+1)); echo "FAIL $1"; }
check() { # check <label> <expected-substring> <actual>
  if echo "$3" | grep -q -- "$2"; then ok "$1"; else bad "$1: expected [$2] in [$3]"; fi
}
close_to() { # close_to <label> <a> <b> — within 1% relative
  awk -v a="$2" -v b="$3" 'BEGIN {
    d = a - b; if (d < 0) d = -d
    r = (b < 0 ? -b : b); if (r < 1) r = 1
    exit (d <= 0.01 * r) ? 0 : 1
  }' && ok "$1 ($2)" || bad "$1: $2 vs $3"
}

# ---- graceful skip when this rung's toolchain is absent (nano-every style) ----
# The pid rung drives a real ATmega328P firmware under simavr, so it needs the
# AVR toolchain and an emulator. When they are not installed, say so and what to
# install, and pass — a missing toolchain is not a jolt failure.
missing=()
command -v jolt      >/dev/null 2>&1 || missing+=("jolt")
command -v cc        >/dev/null 2>&1 || missing+=("cc")
command -v avr-gcc   >/dev/null 2>&1 || missing+=("avr-gcc")
command -v avr-g++   >/dev/null 2>&1 || missing+=("avr-g++")
command -v "$SIMAVR" >/dev/null 2>&1 || missing+=("simavr")
command -v "$GXX"    >/dev/null 2>&1 || missing+=("g++")
if [ ${#missing[@]} -gt 0 ]; then
  echo "SKIP: emb-verify-pid-lib needs: ${missing[*]}"
  echo "SKIP: on Debian/Ubuntu, install the AVR toolchain and emulator with:"
  echo "SKIP:   sudo apt install gcc-avr avr-libc simavr"
  echo "SKIP: (the zero-friction ffi proof, tools/emb-verify-ffi-host.sh, needs none of these)"
  echo "emb-verify-pid-lib: SKIP - missing prereqs (0 failed)"
  exit 0
fi

# ---- reference: same library + shim, host-compiled, binary32-matched ----
REFDIR="$(mktemp -d /tmp/emb-pid-ref-XXXXXX)"
cat > "$REFDIR/ref-main.cpp" <<'EOF'
#include <stdio.h>
extern "C" void je_pid_configure(double, double, double);
extern "C" double je_pid_compute(double, double);
int main() {
  je_pid_configure(2.0, 0.5, 0.1);
  printf("%.6f\n", je_pid_compute(50.0, 10.0));
  printf("%.6f\n", je_pid_compute(50.0, 20.0));
  printf("%.6f\n", je_pid_compute(50.0, 30.0));
  return 0;
}
EOF
"$GXX" -Os -I"$LIBDIR" -I"$VENDOR" \
  "$REFDIR/ref-main.cpp" "$LIBDIR/pid_shim.cpp" "$VENDOR/PID_v1.cpp" \
  -o "$REFDIR/pid-ref" || { echo "FAIL: host reference build"; exit 1; }
read -r R1 R2 R3 < <("$REFDIR/pid-ref" | tr '\n' ' ') || true

# The reference itself is triangulated against the hand computation.
close_to "reference sanity 1 (hand: 72)"   "$R1" "72"
close_to "reference sanity 2 (hand: 53.5)" "$R2" "53.5"
close_to "reference sanity 3 (hand: 34.5)" "$R3" "34.5"

# ---- firmware: jolt source -> C -> ATmega328P elf with the library linked ----
JOLT_EMB_LIB_SRC="$VENDOR/PID_v1.cpp $LIBDIR/pid_shim.cpp" \
JOLT_EMB_LIB_INC="$VENDOR $LIBDIR" \
  bin/jolt-emb build arduino "$ROOT/emb/demo/libraries/pid-demo.jolt" /tmp/emb-pid >/dev/null
ELF=/tmp/emb-pid/prog.elf

# ---- run under simavr; the firmware prints its outputs then finishes ----
# simavr sends emulated UART output to stderr; stdout carries its own
# loader chatter. Capture stderr for the firmware's serial stream. simavr
# also colors the UART stream when it detects a terminal — strip ANSI so the
# numeric assertions below can anchor on the digits.
OUT="$(timeout 15 "$SIMAVR" -m atmega328p -f 16000000 "$ELF" 2>&1 >/dev/null | sed -E 's/\x1b\[[0-9;]*m//g')" || true

check "completion marker" "pid rung done" "$OUT"
nums=()
while read -r n; do nums+=("${n%.}"); done < <(echo "$OUT" | grep -E '^[0-9]+(\.[0-9]+)?\.?$' || true)
if [ "${#nums[@]}" -eq 3 ]; then ok "three numeric outputs"
else bad "expected 3 numeric outputs, got ${#nums[@]} in [$OUT]"; fi
if [ "${#nums[@]}" -eq 3 ]; then
  close_to "pid output 1 (hand: 72)"    "${nums[0]}" "$R1"
  close_to "pid output 2 (hand: 53.5)"  "${nums[1]}" "$R2"
  close_to "pid output 3 (hand: 34.5)"  "${nums[2]}" "$R3"
fi

echo
echo "$pass passed, $fail failed"
[ "$fail" -eq 0 ]

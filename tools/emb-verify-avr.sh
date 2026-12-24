#!/usr/bin/env bash
# emb-verify-avr.sh — run a jolt-emb AVR (ATmega328P) ELF under simavr and
# assert its UART0 output.
#
# The `arduino` target builds a freestanding ATmega328P image (avr-gcc + the
# bsp_avr.c UART0 driver). simavr emulates the ATmega328P and prints the
# firmware's UART0 TX to stderr (its own loader messages go to stdout), so this
# harness captures stderr and asserts the demo's output.
#
# Boards covered: any ATmega328P Arduino — Uno R3, Nano, Pro Mini, SparkFun FIO
# (the FIO's XBee/sleep circuitry is orthogonal to the jolt runtime). The Nano
# Every is ATmega4809 and uses the atmega4809 target variant.
#
# Prereqs: avr-gcc, simavr. Override the demo via DEMO.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DEMO="${DEMO:-emb/demo/hello.jolt}"
MCU="${MCU:-atmega328p}"
FREQ="${FREQ:-16000000}"
cd "$ROOT"

pass=0; fail=0
check() { # check <label> <expected-substring> <actual>
  if echo "$3" | grep -q -- "$2"; then pass=$((pass+1)); echo "ok  $1";
  else fail=$((fail+1)); echo "FAIL $1: expected [$2] in [$3]"; fi
}

# ---- build (jolt source -> IR -> C -> AVR elf) ----
bin/jolt-emb build arduino "$DEMO" /tmp/emb-avr >/dev/null
ELF=/tmp/emb-avr/prog.elf

# ---- run under simavr; the firmware's UART0 TX lands on stderr ----
timeout 8 simavr -m "$MCU" -f "$FREQ" "$ELF" 2>/tmp/emb-avr-uart.log >/dev/null || true
OUT=$(cat /tmp/emb-avr-uart.log 2>/dev/null || true)

# hello.jolt prints 42 then 55.
check "prints 42" "42" "$OUT"
check "prints 55" "55" "$OUT"

# ---- no runtime failures ----
if echo "$OUT" | grep -q "error\|fail\|assert"; then
  fail=$((fail+1)); echo "FAIL error markers in UART output"
else pass=$((pass+1)); echo "ok  no error markers"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-avr: $pass passed, 0 failed"; else
  echo "emb-verify-avr: $pass passed, $fail FAILED"; exit 1; fi

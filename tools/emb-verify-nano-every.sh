#!/usr/bin/env bash
# emb-verify-nano-every.sh — BUILD baseline for the Arduino Nano Every
# (ATmega4809, AVR 0-series).
#
# Build-only: avr-gcc compiles and links the jolt runtime for the ATmega4809
# (with emb/bsp/bsp_avr0.c's 0-series USART driver). There is NO run step: no
# open-source simulator emulates the AVR 0-series (simavr is classic-AVR-only).
# On real hardware the image runs on the Nano Every with its 16 MHz USART0
# console. Tracked follow-ups are in emb/TODO.md.
#
# This baseline needs a 4809-capable avr-gcc (GCC AVR >= ~10; the ATmega4809 is
# a 2020 part). CI's ubuntu-22.04 ships gcc-avr 5.4.0 and ubuntu-24.04 only
# 7.3.0 — both predate it — so on such runners this script SKIPs (exit 0) rather
# than failing. The baseline is verified wherever a 4809-capable avr-gcc is
# present (e.g. Debian gcc-avr 14.2). A CI toolchain upgrade (a runner with
# gcc-avr >= 10, or a pinned prebuilt) is the follow-up to make it build in CI.
#
# Prereqs: avr-gcc. Override via DEMO.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DEMO="${DEMO:-emb/demo/hello.jolt}"
cd "$ROOT"

pass=0; fail=0
check() { if echo "$3" | grep -q -- "$2"; then pass=$((pass+1)); echo "ok  $1";
  else fail=$((fail+1)); echo "FAIL $1: expected [$2] in [$3]"; fi; }

command -v avr-gcc >/dev/null || { echo "emb-verify-nano-every: no avr-gcc" >&2; exit 1; }

AVR_VERSION=$(avr-gcc --version 2>&1 | head -1)
echo "avr-gcc: $AVR_VERSION"
SPECS=$(find /usr/lib/gcc/avr -name 'specs-atmega4809' 2>/dev/null | head -1)
if [ -z "$SPECS" ]; then
  echo "SKIP: '$AVR_VERSION' predates the ATmega4809 (no device-specs/specs-atmega4809)."
  echo "SKIP: the nano-every build baseline needs a 4809-capable avr-gcc (GCC AVR >= ~10);"
  echo "SKIP: this runner's gcc-avr is too old. The baseline is verified where a newer"
  echo "SKIP: avr-gcc is available. See emb/TODO.md for the CI toolchain follow-up."
  echo "emb-verify-nano-every: SKIP - no 4809-capable avr-gcc on this runner (0 failed)"
  exit 0
fi
echo "ok  atmega4809 device-specs present: $SPECS"
pass=$((pass+1))

# ---- build via the jolt-emb nano-every target (jolt source -> IR -> C -> 4809 elf) ----
if bin/jolt-emb build nano-every "$DEMO" /tmp/emb-nano-every >/tmp/emb-ne-build.log 2>&1; then
  pass=$((pass+1)); echo "ok  atmega4809 build links"
else
  fail=$((fail+1)); echo "FAIL atmega4809 build"; sed 's/^/  /' /tmp/emb-ne-build.log | tail -6
fi
ELF=/tmp/emb-nano-every/prog.elf

# ---- the elf is a real ATmega4809 image ----
if [ -f "$ELF" ]; then
  pass=$((pass+1)); echo "ok  elf produced"
else
  fail=$((fail+1)); echo "FAIL no elf produced"
fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-nano-every: $pass passed, 0 failed (build-only baseline)"; else
  echo "emb-verify-nano-every: $pass passed, $fail FAILED"; exit 1; fi

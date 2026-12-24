#!/usr/bin/env bash
# emb-verify-pwm.sh — Phase 1 of the jolt-emb project ladder: PWM fade rung.
#
# Builds emb/demo/pwm.jolt (LEDC channel 0, 10-bit resolution) for esp32 and
# asserts the fade through QEMU's native LEDC model: every duty write drives
# the model's TYPE_LED child, whose led_set_intensity trace event prints the
# resulting percentage. Expected ramp up: 0,12,25,37,50,62,75,87% then down.
# No QEMU patch needed — the fork's LEDC offsets are correct (esp32 base
# 0x3FF59000, HSTIMER0 CONF=0x140, HSCH0 CONF0=0x000 / DUTY=0x008).
#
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
bin/jolt-emb build esp32 emb/demo/pwm.jolt /tmp/emb-pwm >/dev/null
ELF=/tmp/emb-pwm/prog.elf

# ---- Phase 0 gate on this program: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU with the LED intensity trace enabled ----
ALIVE=0
OUT=$(timeout 12 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" \
        -trace enable=led_set_intensity 2>&1) || ALIVE=$?

check "boot line"        "pwm: LEDC ch0, res=10 bits" "$OUT"
check "loop result"      "^16$"                       "$OUT"
check "clean finish"     "pwm done"                   "$OUT"

# ---- the fade ramp: 8 up steps then 8 down steps, in order ----
EXPECTED_RAMP="0% 12% 25% 37% 50% 62% 75% 87% 87% 75% 62% 50% 37% 25% 12% 0%"
ACTUAL_RAMP=$(echo "$OUT" | grep -o 'intensity: [0-9]*%' | awk '{printf "%s ", $2}')
ACTUAL_RAMP=$(echo "$ACTUAL_RAMP" | sed 's/ $//')
if [ "$ACTUAL_RAMP" = "$EXPECTED_RAMP" ]; then
  pass=$((pass+1)); echo "ok  fade ramp 0->87%->0 in order (16 trace events)"
else
  fail=$((fail+1)); echo "FAIL fade ramp: got [$ACTUAL_RAMP], expected [$EXPECTED_RAMP]"
fi

# ---- serial lines agree with the trace: 8 up + 8 down steps ----
NU=$(echo "$OUT" | grep -c '^up [0-7] duty=' || true)
ND=$(echo "$OUT" | grep -c '^dn [0-7] duty=' || true)
if [ "$NU" = "8" ] && [ "$ND" = "8" ]; then
  pass=$((pass+1)); echo "ok  8 up + 8 down serial steps"
else
  fail=$((fail+1)); echo "FAIL step counts: up=$NU dn=$ND (expected 8/8)"
fi
check "peak duty line" "up 4 duty=512" "$OUT"

if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  10s soak: alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL soak: QEMU exit $ALIVE (expected 124 = still running at timeout)"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-pwm: $pass passed, 0 failed"; else
  echo "emb-verify-pwm: $pass passed, $fail FAILED"; exit 1; fi

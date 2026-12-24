#!/usr/bin/env bash
# verify-freertos.sh — the jolt-on-FreeRTOS proof.
#
# Builds emb/demo/rtos/freertos/freertos-demo.jolt for the freertos target — a
# jolt program compiled to run as a FreeRTOS task on bare-metal Cortex-M4 — and
# runs it under QEMU's netduinoplus2 machine (bkpt semihosting console). The
# firmware prints a bootstrap line, a scheduler tick marker (proving the SysTick
# tick and the ARM_CM3 port's context switch are live), the jolt program's own
# output (42, 55), and a completion marker; this script asserts all of them.
#
# This is the proof that jolt-emb's freestanding runtime runs *under* an RTOS:
# je_alloc is backed by FreeRTOS heap_4, je_halt suspends the task via
# vTaskSuspend, and the scheduler is driven by the FreeRTOS ARM_CM3 port.
#
# Prereqs: arm-none-eabi-gcc, qemu-system-arm, and the fetched FreeRTOS kernel
# (run `make emb-vendor-rtos`). Override QEMU_ARM / DEMO.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DEMO="${DEMO:-emb/demo/rtos/freertos/freertos-demo.jolt}"
QEMU_ARM="${QEMU_ARM:-qemu-system-arm}"
KERNEL="$ROOT/emb/demo/rtos/vendor/FreeRTOS-Kernel"
cd "$ROOT"

pass=0; fail=0
ok()   { pass=$((pass+1)); echo "ok  $1"; }
bad()  { fail=$((fail+1)); echo "FAIL $1"; }
check() { if echo "$3" | grep -q -- "$2"; then ok "$1"; else bad "$1: expected [$2] in [$3]"; fi; }

# ---- graceful skip when a prereq is absent (nano-every style) ----
missing=()
command -v jolt           >/dev/null 2>&1 || missing+=("jolt")
command -v arm-none-eabi-gcc >/dev/null 2>&1 || missing+=("arm-none-eabi-gcc")
command -v "$QEMU_ARM"    >/dev/null 2>&1 || missing+=("qemu-system-arm")
[ -d "$KERNEL" ]          || missing+=("vendor/FreeRTOS-Kernel (run: make emb-vendor-rtos)")
if [ ${#missing[@]} -gt 0 ]; then
  echo "SKIP: emb-verify-freertos needs: ${missing[*]}"
  echo "SKIP: install the toolchain with: sudo apt install gcc-arm-none-eabi qemu-system-arm"
  echo "SKIP: fetch the kernel with:      make emb-vendor-rtos"
  echo "emb-verify-freertos: SKIP - missing prereqs (0 failed)"
  exit 0
fi

# ---- build (jolt source -> C -> Cortex-M4 elf with FreeRTOS linked) ----
if ! bin/jolt-emb build freertos "$DEMO" /tmp/emb-freertos >/tmp/emb-freertos-build.log 2>&1; then
  bad "build: see /tmp/emb-freertos-build.log"
  echo "emb-verify-freertos: 0 passed, 1 failed"
  exit 1
fi
ELF=/tmp/emb-freertos/prog.elf

# ---- run under QEMU; the scheduler tick + jolt output land on the console ----
# The jolt task spins after finishing, so a timeout is the normal ending; the
# output is what matters. bkpt semihosting writes to stdout here.
OUT="$(timeout 12 "$QEMU_ARM" -machine netduinoplus2 -nographic -semihosting -bios none -kernel "$ELF" 2>&1)" || true

check "bootstrap line"        "jolt-on-freertos: bootstrap, starting scheduler" "$OUT"
check "scheduler tick live"   "jolt-on-freertos: task started, ticks="          "$OUT"
check "jolt program body"     "jolt-on-freertos: program body running"          "$OUT"
check "jolt output 42"        "42"                                              "$OUT"
check "jolt output 55"        "55"                                              "$OUT"
check "completion marker"     "jolt-on-freertos: program done"                  "$OUT"

echo
echo "emb-verify-freertos: $pass passed, $fail failed"
[ "$fail" -eq 0 ]

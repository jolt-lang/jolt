#!/usr/bin/env bash
# emb-verify-repl.sh — Phase 2 of the jolt-emb project ladder: the UART REPL.
#
# Builds the REPL image for BOTH host and esp32, drives it with a scripted
# session, and asserts the results. The esp32 leg runs under QEMU with the
# session piped to the machine's UART0 stdin (the REPL's je_in_getc reads it);
# the host leg uses stdin. Same C, same results — that is the point.
#
# Prereqs: xtensa-esp-elf-gcc, call0 picolibc, qemu-system-xtensa (esp32 leg);
# cc (host leg). Override paths via XTENSA_DIR / PICOLIBC / QEMU.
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

SESSION='(+ 1 2)
(/ 10 4)
(str "qemu" 42)
(str "hello world")
(quot 7 2)
(not nil)
(- 0 5)
(nope)
(quit)
'

# ---- host leg ----
bin/jolt-emb build host-repl "" /tmp/emb-repl-host >/dev/null
HOST_OUT=$(printf '%s' "$SESSION" | timeout 5 /tmp/emb-repl-host/repl.elf 2>/dev/null || true)
check "host: addition"        "^3$"                    "$HOST_OUT"
check "host: M1 division"     "2.5"                    "$HOST_OUT"
check "host: str concat"      '"qemu42"'               "$HOST_OUT"
check "host: long string"     '"hello world"'          "$HOST_OUT"
check "host: quot"            "3"                      "$HOST_OUT"
check "host: not nil"         "true"                   "$HOST_OUT"
check "host: neg"             "-5"                     "$HOST_OUT"
check "host: error kept alive" "error: unknown op: nope" "$HOST_OUT"
check "host: quit"            "bye"                    "$HOST_OUT"

# ---- esp32 leg ----
bin/jolt-emb build esp32-repl "" /tmp/emb-repl-esp >/dev/null
ESP_OUT=$(printf '%s' "$SESSION" | timeout 25 "$QEMU" -M esp32 -nographic -bios none \
  -kernel /tmp/emb-repl-esp/repl.elf 2>/dev/null || true)
check "esp32: addition"        "^3$"                    "$ESP_OUT"
check "esp32: M1 division"     "2.5"                    "$ESP_OUT"
check "esp32: str concat"      '"qemu42"'               "$ESP_OUT"
check "esp32: long string"     '"hello world"'          "$ESP_OUT"
check "esp32: quot"            "3"                      "$ESP_OUT"
check "esp32: not nil"         "true"                   "$ESP_OUT"
check "esp32: neg"             "-5"                     "$ESP_OUT"
check "esp32: error kept alive" "error: unknown op: nope" "$ESP_OUT"
check "esp32: quit"            "bye"                    "$ESP_OUT"

# ---- platform gates still hold (Phase 0) ----
OBJDUMP="$XTENSA_DIR/bin/xtensa-esp32-elf-objdump"
WIN=$("$OBJDUMP" -d /tmp/emb-repl-esp/repl.elf 2>/dev/null | grep -cE '\b(entry|retw)\b' || true)
check "esp32 repl: no windowed entry/retw" "^0$" "$WIN"

echo
echo "emb-verify-repl: $pass passed, $fail failed"
[ "$fail" -eq 0 ] || exit 1

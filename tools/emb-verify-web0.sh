#!/usr/bin/env bash
# emb-verify-web0.sh — Phase 3 of the jolt-emb project ladder: web server,
# foundation rung — network reachability / ARP responder.
#
# Builds emb/demo/web0.jolt (a continuous RX loop that answers ARP and logs
# inbound frames) for esp32 and asserts, from serial output alone, that the
# guest is genuinely reachable on the QEMU user-mode network:
#   * a host client connecting through `-nic user,hostfwd=tcp::PORT-:80` makes
#     slirp ARP for the guest (10.0.2.15);
#   * the guest answers (serial shows "ARP reply sent");
#   * slirp then delivers an IPv4 frame to the guest (serial shows
#     "frame eth=8" — ethertype 0x0800), proving the guest receives IP traffic.
#
# A full TCP/HTTP stack is the follow-up increment; this rung proves the
# guest can participate in IP networking at all.
#
# INVOCATION MATTERS: `-nic user` (legacy) populates QEMU's nd_table so the
# esp32 machine creates open_eth; a bare -netdev does not and EMAC access
# double-faults (see emb/PROJECTS.md). hostfwd exposes the guest's port 80.
#
# Prereqs: xtensa-esp-elf-gcc, call0 picolibc, qemu-system-xtensa with slirp.
# Override paths via XTENSA_DIR / PICOLIBC / QEMU.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
XTENSA_DIR="${XTENSA_DIR:-/tmp/esp/xtensa-esp-elf}"
PICOLIBC="${PICOLIBC:-/tmp/picolibc-install/lib}"
QEMU="${QEMU:-/tmp/espressif-qemu-build/qemu/build/qemu-system-xtensa}"
PORT=18099
cd "$ROOT"

pass=0; fail=0
check() { # check <label> <expected-substring> <actual>
  if echo "$3" | grep -q -- "$2"; then pass=$((pass+1)); echo "ok  $1";
  else fail=$((fail+1)); echo "FAIL $1: expected [$2] in [$3]"; fi
}

# ---- build (jolt source -> IR -> C -> call0 elf) ----
bin/jolt-emb build esp32 emb/demo/web0.jolt /tmp/emb-web0 >/dev/null
ELF=/tmp/emb-web0/prog.elf

# ---- Phase 0 gate on this program: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU with slirp + hostfwd; a client connection triggers ARP ----
"$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" \
        -nic "user,hostfwd=tcp::${PORT}-:80" >/tmp/emb-web0-run.out 2>&1 &
QPID=$!
sleep 7
# The client has no TCP server to talk to yet, so curl fails — but the attempt
# makes slirp ARP for the guest, which is what we assert on.
curl -s -m 4 "http://127.0.0.1:${PORT}/" >/dev/null 2>&1 || true
sleep 2
kill "$QPID" 2>/dev/null || true
wait "$QPID" 2>/dev/null || true
OUT=$(strings /tmp/emb-web0-run.out 2>/dev/null || cat /tmp/emb-web0-run.out)

check "RX ring armed"        "web0: RX ring armed (wrapped), ARP responder live" "$OUT"
check "guest answered ARP"   "web0: ARP reply sent"                              "$OUT"
check "guest received IP frame" "web0: frame eth=8"                             "$OUT"

if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-web0: $pass passed, 0 failed"; else
  echo "emb-verify-web0: $pass passed, $fail FAILED"; exit 1; fi

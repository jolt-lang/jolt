#!/usr/bin/env bash
# emb-verify-eth0.sh — Phase 3 of the jolt-emb project ladder: Ethernet smoke.
#
# Builds emb/demo/eth0.jolt for esp32 and asserts a real open_eth TX -> RX
# round trip under QEMU, from serial output alone:
#   * the firmware arms the RX ring and transmits a 42-byte ARP request for the
#     slirp gateway (10.0.2.2) from the model's default MAC, all through the
#     jolt mmio seam (no C app code);
#   * slirp's ARP REPLY lands in the RX ring — the script checks the landed
#     frame's EtherType (0x0608 = 1544 = ARP) and opcode (2 = reply), which is
#     only possible if the guest's request actually reached slirp and the reply
#     came back through the NIC's descriptor ring.
#
# INVOCATION MATTERS: the esp32 machine creates open_eth itself via
# qemu_create_nic_device, which needs a NIC entry in QEMU's nd_table. Launch
# with `-nic user` (the legacy option). A bare `-netdev user,id=net0` leaves
# nd_table empty, open_eth is never created, and touching the EMAC addresses
# double-faults the bare-metal image (see emb/PROJECTS.md). This script uses
# `-nic user` for that reason.
#
# QEMU models no ADC/DMA for the sample source, but open_eth is fully modeled;
# the frame buffers are plain RAM. Prereqs: xtensa-esp-elf-gcc, call0 picolibc,
# qemu-system-xtensa. Override paths via XTENSA_DIR / PICOLIBC / QEMU.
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
bin/jolt-emb build esp32 emb/demo/eth0.jolt /tmp/emb-eth0 >/dev/null
ELF=/tmp/emb-eth0/prog.elf

# ---- Phase 0 gate on this program: no windowed entry/retw in the final elf ----
WIN=$("$XTENSA_DIR"/bin/xtensa-esp32-elf-objdump -d "$ELF" | grep -cE '\b(entry|retw)\b' || true)
check "final elf: zero windowed entry/retw" "^0$" "$WIN"

# ---- run under QEMU with -nic user (see header: bare -netdev double-faults) ----
# The firmware transmits, then polls the RX ring; after "eth0 done" it spins in
# its idle loop until the timeout kills it — exit 124 means "still alive, never
# faulted".
ALIVE=0
OUT=$(timeout 25 "$QEMU" -M esp32 -nographic -bios none -kernel "$ELF" -nic user 2>/dev/null) || ALIVE=$?

check "RX ring armed"      "eth0: RX ring armed (4 descriptors)" "$OUT"
check "MODER + TX armed"   "eth0: MODER=35 TX len_flags=2752512" "$OUT"
# A frame landed (length > 0): slirp's ARP reply arrived through the ring.
check "a frame landed"     "eth0: landed=[1-9]"                   "$OUT"
# The landed frame is ARP (EtherType 0x0608 = 1544) and a REPLY (opcode 2) —
# only possible if the guest's request reached slirp and the reply came back.
check "landed frame is ARP"     "eth0: ethertype=1544"   "$OUT"
check "landed frame is a reply" "eth0: arp-opcode=2"     "$OUT"
check "clean finish"             "eth0 done"             "$OUT"

if echo "$OUT" | grep -q "error:\|je_fail\|illegal"; then
  fail=$((fail+1)); echo "FAIL error markers in output"
else pass=$((pass+1)); echo "ok  no error markers"; fi
if [ "$ALIVE" = "124" ]; then pass=$((pass+1)); echo "ok  20s soak: alive at timeout (no exception)";
else fail=$((fail+1)); echo "FAIL soak: QEMU exit $ALIVE (expected 124 = still running at timeout)"; fi

echo
if [ "$fail" = 0 ]; then echo "emb-verify-eth0: $pass passed, 0 failed"; else
  echo "emb-verify-eth0: $pass passed, $fail FAILED"; exit 1; fi

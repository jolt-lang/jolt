#!/bin/sh
# A collection that marks the referents of one dirty card of old weak pairs into
# two generations records the younger in the card's dirty byte
# (host/chez/chez-patches/0017-weak-pair-dirty-youngest.patch; jolt-lang/jolt#2266).
#
# test/chez/weak-pair-dirty-card-probe.ss runs in a child under Chez's heap
# verifier, which aborts the process at a card that under-records. Stock Chez
# 10.4.1 has the bug, so a kernel without jolt's patches reports and passes,
# unless JOLT_REQUIRE_LOCKFREE_CHEZ=1 says it must carry them (CI).
#
#   JOLT_CHEZ=<scheme> sh test/chez/weak-pair-dirty-card-test.sh
set -u
chez="${JOLT_CHEZ:-${CHEZ:-scheme}}"
probe=test/chez/weak-pair-dirty-card-probe.ss
# the red case aborts the child: no core file for it
ulimit -c 0 2>/dev/null

# 0001's entry marks a kernel built from jolt's patches
patched=$(echo '(display (if (foreign-entry? "(cs)lockfree_activation") "yes" "no"))' | "$chez" -q 2>/dev/null)
if [ "$patched" != "yes" ]; then
  if [ "${JOLT_REQUIRE_LOCKFREE_CHEZ:-}" = "1" ]; then
    echo "weak-pair-dirty-card: FAIL: this Chez lacks jolt's patches and JOLT_REQUIRE_LOCKFREE_CHEZ=1"
    exit 1
  fi
  echo "weak-pair-dirty-card: skipped: this Chez lacks jolt's patches"
  exit 0
fi

out=$("$chez" -q --script "$probe" 2>&1)
status=$?
if [ $status -eq 0 ] && echo "$out" | grep -q "^weak-pair-dirty-card: OK"; then
  echo "weak-pair-dirty-card: OK"
  exit 0
fi
echo "weak-pair-dirty-card: FAIL (exit $status): a dirty weak-pair card under-records its youngest referent"
echo "$out" | grep -m6 "INVALID\|^from\|^to\|heap check\|FAIL"
exit 1

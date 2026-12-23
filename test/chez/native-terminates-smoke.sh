#!/bin/sh
# test/chez/native-terminates.clj under a time limit: every region in it is one
# whose compile once looped for ever. The limit is far above the few seconds a
# source-mode run takes; the last line printed names the region before the one
# that hung.
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root" || exit 1
CAP=${NATIVE_TERMINATES_CAP:-240}

want='a variable that climbs and steps back: [0 50 110 109 107]
the same by two recurs: [0 3 12 11 10 13]
a loop behind a false test: 7
the same through native-fn: 8
a loop a specialized value rules out: [200 100 200 200]'

got=$(perl -e 'alarm shift; exec @ARGV' "$CAP" bin/jolt run test/chez/native-terminates.clj < /dev/null 2>&1)
rc=$?
if [ "$rc" = 142 ]; then
  echo "native-terminates: FAIL: a region was still compiling after ${CAP}s; before it:"; echo "$got"; exit 1
fi
if [ "$rc" != 0 ] || [ "$got" != "$want" ]; then
  echo "native-terminates: FAIL (exit $rc)"; echo "--- want ---"; echo "$want"; echo "--- got ---"; echo "$got"; exit 1
fi
echo "native-terminates: OK"

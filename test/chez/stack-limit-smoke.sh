#!/bin/sh
# stack-limit-smoke.sh — JOLT_STACK_LIMIT and the default it overrides, through a
# built jolt (test/stack_limit_test.clj has the per-mode programs). The limit is
# read once at startup, so every setting is its own process.
#
#   sh test/chez/stack-limit-smoke.sh [jolt-binary]
set -u
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"
J="${1:-target/release/jolt}"
T=test/stack_limit_test.clj
CAP=120
pass=0; fail=0
errf=$(mktemp)
trap 'rm -f "$errf"' EXIT

# run MODE [VAR=VALUE...] -> out, err, rc (142 = killed at CAP seconds). J is the jolt.
# Capture stderr separately so async worker error output cannot interleave into stdout lines.
run() {
  mode="$1"; shift
  out=$(env JOLT_NO_USER_DEPS=1 "$@" perl -e 'alarm shift; exec @ARGV' "$CAP" "$J" run "$T" "$mode" < /dev/null 2>"$errf")
  rc=$?
  err=$(cat "$errf")
}
ok() { pass=$((pass+1)); }
bad() { fail=$((fail+1)); echo "FAIL stacklimit: $1 — rc=$rc out=[$out] err=[$err]"; }
# expect LABEL WANT-LINE-REGEX MODE [VAR=VALUE...]
expect() {
  label="$1"; want="$2"; shift 2
  run "$@"
  if [ "$rc" = 0 ] && printf '%s\n' "$out" | grep -Eq -- "$want"; then ok; else bad "$label"; fi
}

# 1. Runaway recursion under a small limit: the Error, its catch semantics, the
#    trace, a future, and ten in a row with every throwable kept under a heap
#    ceiling only an unwound stack fits in.
expect "runaway under 64m" '^runaway ok$' runaway JOLT_STACK_LIMIT=64m JOLT_MAX_HEAP=384m
printf '%s\n' "$out" | grep '^elapsed-ms' | sed 's/^/stacklimit: runaway x12 under 64m: /'

# 1b. Runaways through a try, a finally, a binding, a lazy seq and a delay end at
#     the default stack limit, not at the heap ceiling.
expect "every shape under the default" '^shapes ok$' shapes JOLT_MAX_HEAP=1g
printf '%s\n' "$out" | grep '^shape ' | sed 's/^/stacklimit: /'

# 1c. Large flat collections use no stack by the element.
expect "flat data" '^flat ok$' flat JOLT_STACK_LIMIT=16m JOLT_GC_TRIP_BYTES=8m JOLT_MAX_HEAP=2g

# 1c'. Nor do large literals, compiled or through the on-demand analyzer.
expect "large literals" '^literals ok$' literals JOLT_STACK_LIMIT=4m JOLT_GC_TRIP_BYTES=8m JOLT_MAX_HEAP=2g
expect "large literals, on demand" '^literals ok$' literals JOLT_ON_DEMAND=1 JOLT_STACK_LIMIT=4m JOLT_GC_TRIP_BYTES=8m JOLT_MAX_HEAP=2g

# 1d. The heap ceiling's own Error gives its memory back once caught.
expect "a caught OutOfMemoryError" '^oom ok$' oom JOLT_MAX_HEAP=256m JOLT_STACK_LIMIT=off

# 1e. Either Error is found wherever the thread is when a collection comes, and thrown
#     only where the runtime is not in the middle of something.
T=test/limits_safe_point_test.clj
expect "limits found at an unsafe point" '^limits ok$' all JOLT_GC_TRIP_BYTES=1m JOLT_MAX_HEAP=256m

# 1f. The runtime's own threads hold both Errors off around the program's code, and lose
#     no task to one.
T=test/worker_threads_test.clj
expect "limits found on the runtime's own threads" '^workers ok$' all JOLT_GC_TRIP_BYTES=1m
T=test/stack_limit_test.clj

# 2. Legitimate depth under the default.
expect "1M frames under the default" '^1000000$' deep

# 3. -1, 0, off and none disable; the same recursion that overflows a small
#    limit completes.
for v in -1 0 off OFF none; do
  expect "$v reads back as no limit" '^nil$' limit JOLT_STACK_LIMIT=$v
done
expect "-1: 10M frames complete" '^10000000$' bounded JOLT_STACK_LIMIT=-1 JOLT_MAX_HEAP=1g
expect "16m: 10M frames overflow" '^:stack-overflow$' bounded JOLT_STACK_LIMIT=16m

# 4. Spellings: k/m/g in either case, plain bytes.
expect "512k" '^524288$' limit JOLT_STACK_LIMIT=512k
expect "64M" '^67108864$' limit JOLT_STACK_LIMIT=64M
expect "2g" '^2147483648$' limit JOLT_STACK_LIMIT=2g
expect "1048576" '^1048576$' limit JOLT_STACK_LIMIT=1048576

# 5. A bad value is refused by name at startup, the way JOLT_MAX_HEAP's are.
for v in abc -2 1.5g 12x offf; do
  run limit JOLT_STACK_LIMIT="$v"
  if [ "$rc" != 0 ] && printf '%s\n%s' "$out" "$err" | grep -q "JOLT_STACK_LIMIT=$v is not valid"; then ok; else bad "invalid $v refused"; fi
done

# 6. The default is an eighth of the heap ceiling, from 64MB to 1GB, and under 80%
#    of a ceiling smaller than that. The fallbacks under it (rlimits, RAM) are
#    pinned in stack-limit-test.ss.
expect "JOLT_MAX_HEAP=16g -> 1GB" '^\[1073741824 17179869184\]$' limits JOLT_MAX_HEAP=16g
expect "JOLT_MAX_HEAP=4g -> 512MB" '^\[536870912 4294967296\]$' limits JOLT_MAX_HEAP=4g
expect "JOLT_MAX_HEAP=384m -> 64MB" '^\[67108864 402653184\]$' limits JOLT_MAX_HEAP=384m
expect "JOLT_MAX_HEAP=64m -> 80% of it" '^\[53687091 67108864\]$' limits JOLT_MAX_HEAP=64m
expect "an explicit limit ignores the ceiling" '^\[134217728 1073741824\]$' limits JOLT_MAX_HEAP=1g JOLT_STACK_LIMIT=128m

# 7. Source mode has the ceiling and the limit too. It installed no collector
#    policy, so JOLT_MAX_HEAP was ignored and a runaway grew until the kernel
#    killed it (#2408).
J=bin/jolt
expect "source mode: the ceiling and the limit" '^\[67108864 536870912\]$' limits JOLT_NO_DEVCACHE=1 JOLT_MAX_HEAP=512m
expect "source mode: out of heap" '^oom ok$' oom JOLT_NO_DEVCACHE=1 JOLT_MAX_HEAP=512m JOLT_STACK_LIMIT=off

echo "stacklimit: $pass passed, $fail failed"
[ "$fail" = 0 ]

#!/bin/sh
# A memory fault reports what it was doing and keeps the frames under it
# (host/chez/chez-patches/0016-fault-context.patch; jolt-lang/jolt#2259, #2266).
#
# Chez answers SIGSEGV by resetting the thread's stack and raising "invalid
# memory reference. Some debugging context lost". The patched kernel first
# writes the fault's context to stderr (address, the code the pc is in, the
# Scheme frames under it) and saves those frames as a continuation the error
# carries. JOLT_FAULT=abort lets the fault take its default action instead,
# JOLT_FAULT=off keeps stock behaviour.
#
# Each case runs test/chez/fault-context-probe.ss in a child, since a fault is
# what is being tested. A kernel without the patch reports and passes, unless
# JOLT_REQUIRE_LOCKFREE_CHEZ=1 says it must carry the patches (CI).
#
#   JOLT_CHEZ=<scheme> sh test/chez/fault-context-test.sh
set -u
# A wild read is SIGSEGV on Linux; macOS raises SIGBUS for some (as
# build-lib-smoke.sh notes), and the report names whichever arrived.
fault='(invalid memory reference \(SIGSEGV\)|bus error \(SIGBUS\))'
# the exit status of a process SIGBUS killed: 128 + 10 on macOS, + 7 on Linux
case "$(uname -s)" in Darwin) bus=138 ;; *) bus=135 ;; esac
chez="${JOLT_CHEZ:-${CHEZ:-scheme}}"
probe=test/chez/fault-context-probe.ss
tmp=$(mktemp -d "${TMPDIR:-/tmp}/fault-context.XXXXXX")
trap 'rm -rf "$tmp"' EXIT

patched=$(echo '(display (if (foreign-entry? "(cs)jolt_fault_count") "yes" "no"))' | "$chez" -q 2>/dev/null)
if [ "$patched" != "yes" ]; then
  if [ "${JOLT_REQUIRE_LOCKFREE_CHEZ:-}" = "1" ]; then
    echo "fault-context: FAIL: this Chez lacks chez-patches/0016 and JOLT_REQUIRE_LOCKFREE_CHEZ=1"
    exit 1
  fi
  echo "fault-context: skipped: this Chez lacks chez-patches/0016"
  exit 0
fi

total=0; fails=0
check() { # name, grep -E pattern, file
  total=$((total + 1))
  if ! grep -Eq -- "$2" "$3"; then
    fails=$((fails + 1)); echo "FAIL: $1 (no /$2/ in $(basename "$3"), which starts:)"
    head -n 5 "$3" | sed 's/^/    /'
  fi
}
check_not() {
  total=$((total + 1))
  if grep -Eq -- "$2" "$3"; then
    fails=$((fails + 1)); echo "FAIL: $1 (/$2/ in $(basename "$3"))"
  fi
}
check_eq() {
  total=$((total + 1))
  if [ "$2" != "$3" ]; then fails=$((fails + 1)); echo "FAIL: $1 (got '$2', want '$3')"; fi
}
run() { # case, env..., writes $tmp/<case>.out/.err, sets $status
  c=$1; shift
  env "$@" FAULT_CASE="$c" "$chez" --script "$probe" >"$tmp/$c.out" 2>"$tmp/$c.err"
  status=$?
}

# a. the report: address, the faulting procedure, the frames under it; the
#    error is still raised (and caught) with Chez's own message
run frames
check "a: report header" "^jolt: $fault #1 at"' address 0x[0-9a-f]+, pc 0x[0-9a-f]+, thread main' "$tmp/frames.err"
check "a: collections" '^jolt:   after [0-9]+ collections' "$tmp/frames.err"
check "a: faulting procedure" '^jolt:   in inner\+0x' "$tmp/frames.err"
check "a: caller" '^jolt:   from middle\+0x' "$tmp/frames.err"
check "a: caller's caller" '^jolt:   from outer\+0x' "$tmp/frames.err"
check "a: message unchanged" '^message invalid memory reference\.  Some debugging context lost$' "$tmp/frames.out"
check_eq "a: recovers" "$status" 0
# b. the saved frames: a continuation from the faulting procedure's caller
#    down, which lives through collections
check "b: frames saved" '^saved yes$' "$tmp/frames.out"
check "b: frames" '^frames \("middle" "outer"\)$' "$tmp/frames.out"
check "b: frames after collections" '^after-gc \("middle" "outer"\)$' "$tmp/frames.out"
check "b: counted" '^count 1$' "$tmp/frames.out"

# c. frames over several stack segments
run deep
check "c: deep stack saved whole" '^depth [0-9]{5,}$' "$tmp/deep.out"

#    and through code that lies at the start of a heap segment
run segment
check "c: the layout was made" '^first-in-segment some$' "$tmp/segment.out"
check "c: frames saved through it" '^saved all$' "$tmp/segment.out"

# d. at most three reports a process; every fault counted
run many
check_eq "d: three reports" "$(grep -Ec "^jolt: $fault" "$tmp/many.err")" 3
check "d: cap noted" '^jolt: further memory faults are not reported' "$tmp/many.err"
check "d: all counted" '^count 5$' "$tmp/many.out"

# e. a fault in C names where, and walks from the frame that called out
run c
check "e: in C" '^jolt:   in C ' "$tmp/c.err"

# f. another thread's fault, reported and saved on that thread
run thread
check "f: other thread" 'thread other' "$tmp/thread.err"
check "f: thread frames" '^thread-frames \("middle" "outer"\)$' "$tmp/thread.out"

# g. JOLT_FAULT=off: stock behaviour, nothing written, nothing saved
run frames JOLT_FAULT=off
check_not "g: silent" '^jolt:' "$tmp/frames.err"
check "g: no frames" '^saved no$' "$tmp/frames.out"
check "g: still counted" '^count 1$' "$tmp/frames.out"

# h. JOLT_FAULT=abort: report, then the signal's default action
run frames JOLT_FAULT=abort
check "h: report" '^jolt:   in inner\+0x' "$tmp/frames.err"
check "h: abort noted" '^jolt: JOLT_FAULT=abort' "$tmp/frames.err"
case "$status" in "$bus") status=139 ;; esac
check_eq "h: killed by the fault's signal" "$status" 139

# i. a sent signal (kill, raise) says so rather than naming a bogus address,
#    and under JOLT_FAULT=abort still ends the process: returning from the
#    handler does not fault again as a faulting instruction does
run sent JOLT_FAULT=abort
check "i: sent noted" '^jolt: invalid memory reference \(SIGSEGV\) #1 sent by kill or raise' "$tmp/sent.err"
check_not "i: no survival" '^survived$' "$tmp/sent.out"
check_eq "i: killed by SIGSEGV" "$status" 139
run sent JOLT_FAULT=abort FAULT_SIG=$((bus - 128))
check "i: sent SIGBUS noted" '^jolt: bus error \(SIGBUS\) #1 sent by kill or raise' "$tmp/sent.err"
check_not "i: no survival of SIGBUS" '^survived$' "$tmp/sent.out"
check_eq "i: killed by SIGBUS" "$status" "$bus"

# k. the same from another process, where the signal stops the thread anywhere.
#    Blocked in a system call it is always told from a fault. A busy thread on
#    macOS can still read as faulting at an access whose page fault was handled
#    (jolt_fault_sent), so only the report and the death are asked of it there.
sent_to() { # case, signal number, env...; as run, and kills the child itself
  c=$1; n=$2; shift 2
  : >"$tmp/$c.out"
  env "$@" FAULT_CASE="$c" "$chez" --script "$probe" >"$tmp/$c.out" 2>"$tmp/$c.err" &
  pid=$!
  tries=0
  until grep -q '^ready$' "$tmp/$c.out" || [ "$tries" -ge 100 ]; do sleep 0.1; tries=$((tries + 1)); done
  sleep 0.3
  kill -"$n" "$pid"
  wait "$pid" 2>/dev/null
  status=$?
}
for n in 11 $((bus - 128)); do
  if [ "$n" = 11 ]; then name='invalid memory reference \(SIGSEGV\)'; else name='bus error \(SIGBUS\)'; fi
  sent_to blocked "$n" JOLT_FAULT=abort
  check "k: signal $n to a blocked process" "^jolt: $name #1 sent by kill or raise" "$tmp/blocked.err"
  check_eq "k: blocked process killed by signal $n" "$status" $((128 + n))
  sent_to busy "$n" JOLT_FAULT=abort
  case "$(uname -s)" in Darwin) how='(sent by kill or raise|at address)' ;; *) how='sent by kill or raise' ;; esac
  check "k: signal $n to a busy process" "^jolt: $name #1 $how" "$tmp/busy.err"
  check_eq "k: busy process killed by signal $n" "$status" $((128 + n))
done
#    without abort it is Chez's error, as any other
sent_to blocked 11
check "k: reported" '^jolt: .* sent by kill or raise' "$tmp/blocked.err"
check "k: raised as an error" '^survived 1$' "$tmp/blocked.out"

# j. saving frames never corrupts the heap (Chez's verifier aborts if it does)
run stress
check "j: verified heap" '^stress kept 120 errors 0$' "$tmp/stress.out"
check_eq "j: exit" "$status" 0

if [ "$fails" -eq 0 ]; then
  echo "fault-context: $total/$total passed"
else
  echo "fault-context: $fails of $total FAILED"
  exit 1
fi

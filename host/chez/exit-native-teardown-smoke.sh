#!/bin/sh
# exit-native-teardown smoke: the process ends with the status it asked for
# while another thread is inside a native library that tears its state down
# from a C exit handler. OpenSSL is the library this came from: it registers an
# atexit handler that frees its globals, and a thread still building an SSL_CTX
# then read freed memory, so about one exit in ten during a TLS handshake died
# with SIGSEGV instead of the status the program gave.
#
# The fixture is that shape without the chance: its exit handler marks the
# state gone and waits, and its worker aborts once it sees the mark. Ending
# through C exit() therefore always dies with SIGABRT.
#
# Ending through _exit leaves C stdio to jolt (stub/jolt_exe.h), so the rest is
# about that flush: every way a process ends does it, and it doesn't wait on a
# stream that another thread holds.
set -eu

root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"
jolt="${JOLT_BIN:-bin/jolt}"
case "$jolt" in /*) ;; *) jolt="$root/$jolt" ;; esac

if ! command -v cc >/dev/null 2>&1; then
  echo "exit-native-teardown smoke: skipped (no C compiler)"
  exit 0
fi

case "$(uname -s)" in
  Darwin) soext="dylib"; shared="-dynamiclib" ;;
  MINGW*|MSYS*|CYGWIN*)
    echo "exit-native-teardown smoke: skipped (POSIX fixture)"
    exit 0 ;;
  *)      soext="so";    shared="-shared -fPIC" ;;
esac

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

cat > "$work/fx.c" <<'CEOF'
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>
static volatile int torn = 0;
static void teardown(void) { torn = 1; usleep(300000); }
void fx_init(void) { atexit(teardown); }
/* a worker that never returns, and dies the way a use-after-free does */
void fx_work(void) { for (;;) { if (torn) abort(); usleep(1000); } }
/* C stdio the program never flushes itself */
void fx_say(void) { printf("from-c\n"); }
/* waits for input that never comes, holding its stream's lock as fgets does */
void fx_read(void) {
  int fds[2];
  char line[8];
  FILE *in;
  if (pipe(fds) != 0 || (in = fdopen(fds[0], "r")) == NULL) abort();
  if (fgets(line, sizeof line, in) == NULL) abort();
}
CEOF
# shellcheck disable=SC2086
cc $shared "$work/fx.c" -o "$work/libfx.$soext"

prelude="(require '[jolt.ffi :as ffi])
(ffi/load-library \"$work/libfx.$soext\")
(ffi/defcfn fx-init \"fx_init\" [] :void)
(ffi/defcfn fx-work \"fx_work\" [] :void :blocking)
(ffi/defcfn fx-say \"fx_say\" [] :void)
(ffi/defcfn fx-read \"fx_read\" [] :void :blocking)
(defn daemon [f] (doto (Thread. f) (.setDaemon true) (.start)))
(fx-init)
(daemon (fn [] (fx-work)))
(Thread/sleep 100)"

# A run that hangs is ended by SIGALRM, so it reports 142.
run() { perl -e 'alarm shift; exec @ARGV or exit 127' "${CAP:-60}" "$@"; }

# The cases share nothing, so they run a few at a time; each failure is a line
# in its own case directory. case_begin sets d, that directory for the case's files.
n=0
case_begin() {
  if [ $((n % 4)) -eq 0 ]; then wait; fi
  n=$((n + 1))
  d="$work/case$n"
  mkdir "$d"
}
# verdict LABEL RC WANT-RC WANT-OUT, on the output in $d
verdict() {
  if [ "$2" != "$3" ] || { [ -n "$4" ] && ! grep -q -- "$4" "$d/out.txt"; }; then
    echo "FAIL: $1 — rc=$2 (want $3) out=[$(cat "$d/out.txt")] err=[$(head -3 "$d/err.txt")]" > "$d/fail"
  fi
}
# check LABEL WANT-RC WANT-OUT PROGRAM-TAIL
check() {
  case_begin
  printf '%s\n%s\n' "$prelude" "$4" > "$d/case.clj"
  (
    rc=0
    run "$jolt" "$d/case.clj" > "$d/out.txt" 2> "$d/err.txt" || rc=$?
    verdict "$1" "$rc" "$2" "$3"
  ) &
}

check "System/exit 0 on the main thread" 0 "" '(System/exit 0)'
check "System/exit keeps its status" 7 "" '(System/exit 7)'
check "the script's own end" 0 ":end" '(println :end)'
check "an uncaught throw still exits 1" 1 "" '(throw (ex-info "boom" {}))'
check "shutdown hooks still run" 0 ":hook" \
  '(.addShutdownHook (Runtime/getRuntime) (Thread. (fn [] (println :hook)))) (System/exit 0)'
# stdout is a file here, so C stdio is fully buffered: the line is lost unless
# the exit flushes it
check "C stdio is flushed" 0 "from-c" '(fx-say) (System/exit 0)'
check "System/exit on another thread" 5 "" \
  '(.start (Thread. (fn [] (System/exit 5)))) (Thread/sleep 30000)'
check "C stdio is flushed by System/exit on another thread" 5 "from-c" \
  '(fx-say) (.start (Thread. (fn [] (System/exit 5)))) (Thread/sleep 30000)'
check "C stdio is flushed by Runtime.halt" 6 "from-c" \
  '(fx-say) (.halt (Runtime/getRuntime) 6)'
check "C stdio is flushed by a signal's exit" 143 "from-c" \
  '(fx-say) (.start (ProcessBuilder. ["kill" (str (.pid (java.lang.ProcessHandle/current)))])) (Thread/sleep 30000)'
# The flush takes each stream's lock, and a thread waiting in fgets has one: the
# process hung there for as long as the input took.
reader='(daemon (fn [] (fx-read))) (Thread/sleep 200) (fx-say)'
check "a thread waiting on a C stream" 7 "from-c" "$reader (System/exit 7)"
check "a thread waiting on a C stream, off the main thread" 5 "from-c" \
  "$reader (.start (Thread. (fn [] (System/exit 5)))) (Thread/sleep 30000)"

# A reader that has gone away doesn't replace the status: SIGPIPE has its default
# action back by the time the flush writes.
case_begin
printf '%s\n%s\n' "$prelude" '(fx-say) (Thread/sleep 1000) (System/exit 7)' > "$d/case.clj"
(
  : > "$d/out.txt"
  { rc=0; run "$jolt" "$d/case.clj" 2> "$d/err.txt" || rc=$?; echo "$rc" > "$d/rc"; } | true
  verdict "C stdio to a closed pipe" "$(cat "$d/rc")" 7 ""
) &

# A built app ends through its own C main: the launcher stub by default, and a
# cc-linked main under --signable.
app="$work/app"
mkdir -p "$app/src/app"
echo '{:paths ["src"]}' > "$app/deps.edn"
cat > "$app/src/app/core.clj" <<EOF2
(ns app.core (:require [jolt.ffi :as ffi]))
(ffi/defcfn fx-init "fx_init" [] :void)
(ffi/defcfn fx-work "fx_work" [] :void :blocking)
(defn -main [& _]
  (ffi/load-library "$work/libfx.$soext")
  (fx-init)
  (doto (Thread. (fn [] (fx-work))) (.setDaemon true) (.start))
  (Thread/sleep 100)
  (System/exit 7))
EOF2
# built LABEL BUILD-FLAG
built() {
  case_begin
  (
    # shellcheck disable=SC2086
    if ! JOLT_PWD="$app" "$jolt" build -m app.core -o "$d/bin" $2 > "$d/build.log" 2>&1; then
      echo "FAIL: built app ($1) did not build — $(tail -3 "$d/build.log")" > "$d/fail"
      exit 0
    fi
    rc=0
    run "$d/bin" > "$d/out.txt" 2> "$d/err.txt" || rc=$?
    verdict "built app ($1)" "$rc" 7 ""
  ) &
}
built default ""
built signable "--signable"
wait

fails=0
for f in "$work"/case*/fail; do
  [ -f "$f" ] || continue
  cat "$f"
  fails=$((fails + 1))
done
if [ "$fails" -gt 0 ]; then
  echo "exit-native-teardown smoke: $fails of $n FAILED"
  exit 1
fi
echo "exit-native-teardown smoke: passed ($n cases)"

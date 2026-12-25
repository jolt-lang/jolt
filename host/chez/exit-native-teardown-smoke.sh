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
CEOF
# shellcheck disable=SC2086
cc $shared "$work/fx.c" -o "$work/libfx.$soext"

prelude="(require '[jolt.ffi :as ffi])
(ffi/load-library \"$work/libfx.$soext\")
(ffi/defcfn fx-init \"fx_init\" [] :void)
(ffi/defcfn fx-work \"fx_work\" [] :void :blocking)
(ffi/defcfn fx-say \"fx_say\" [] :void)
(fx-init)
(doto (Thread. (fn [] (fx-work))) (.setDaemon true) (.start))
(Thread/sleep 100)"

fails=0
# check LABEL WANT-RC WANT-OUT PROGRAM-TAIL
check() {
  printf '%s\n%s\n' "$prelude" "$4" > "$work/case.clj"
  set +e
  "$jolt" "$work/case.clj" > "$work/out.txt" 2> "$work/err.txt"
  rc=$?
  set -e
  if [ "$rc" != "$2" ] || { [ -n "$3" ] && ! grep -q -- "$3" "$work/out.txt"; }; then
    echo "FAIL: $1 — rc=$rc (want $2) out=[$(cat "$work/out.txt")] err=[$(head -3 "$work/err.txt")]"
    fails=$((fails + 1))
  fi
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
  '(.start (Thread. (fn [] (System/exit 5)))) (Thread/sleep 5000)'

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
  out="$work/bin-$1"
  # shellcheck disable=SC2086
  if ! JOLT_PWD="$app" "$jolt" build -m app.core -o "$out" $2 > "$work/build.log" 2>&1; then
    echo "FAIL: built app ($1) did not build — $(tail -3 "$work/build.log")"
    fails=$((fails + 1))
    return
  fi
  set +e
  "$out" > "$work/out.txt" 2> "$work/err.txt"
  rc=$?
  set -e
  if [ "$rc" != 7 ]; then
    echo "FAIL: built app ($1) — rc=$rc (want 7) err=[$(head -3 "$work/err.txt")]"
    fails=$((fails + 1))
  fi
}
built default ""
built signable "--signable"

if [ "$fails" -gt 0 ]; then
  echo "exit-native-teardown smoke: $fails FAILED"
  exit 1
fi
echo "exit-native-teardown smoke: passed"

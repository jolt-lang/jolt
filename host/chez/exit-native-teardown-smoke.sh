#!/bin/sh
# exit-native-teardown smoke: the end of the process runs a native library's C
# exit handlers, whichever way it ends, and no jolt thread is inside the library
# while they run. OpenSSL is the library this came from: its handler frees its
# globals, and a thread still building an SSL_CTX then read freed memory, so about
# one exit in ten during a TLS handshake died with SIGSEGV instead of the status
# the program gave. Ending through _exit instead kept the status and lost every
# library's cleanup. The JVM does both, on each of these paths.
#
# The fixture is that shape without the chance: its handler marks the state gone,
# waits, and then says it has finished, and its workers abort once they see the
# mark. A run passes with its own status and the handler's line.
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
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
static volatile int torn = 0, stop = 0;
static pthread_mutex_t mu = PTHREAD_MUTEX_INITIALIZER;
static pthread_t own;
/* the library's own thread, which its teardown stops and joins */
static void *own_loop(void *a) { while (!stop) usleep(1000); return a; }
static void teardown(void) {
  pthread_mutex_lock(&mu);
  torn = 1;
  usleep(300000);
  stop = 1;
  pthread_join(own, NULL);
  printf("torn-down\n");
  pthread_mutex_unlock(&mu);
}
void fx_init(void) {
  if (pthread_create(&own, NULL, own_loop, NULL) != 0) abort();
  atexit(teardown);
}
static void use(void) { if (torn) abort(); }
/* a worker that never returns, and dies the way a use-after-free does */
void fx_work(void) { for (;;) { use(); usleep(1000); } }
/* a short call that is always inside the library's lock, and is busy there */
void fx_step(void) {
  volatile int i;
  pthread_mutex_lock(&mu);
  use();
  for (i = 0; i < 200000; i++) { }
  use();
  pthread_mutex_unlock(&mu);
}
/* sleeps with the library's lock, and lets go of it a second later */
void fx_hog(void) {
  pthread_mutex_lock(&mu);
  sleep(1);
  pthread_mutex_unlock(&mu);
  for (;;) pause();
}
/* a teardown that never finishes */
static void stuck(void) { for (;;) pause(); }
void fx_stuck(void) { atexit(stuck); }
/* an exit handler the program brings */
void fx_atexit(void (*f)(void)) { atexit(f); }
/* C stdio the program never flushes itself */
void fx_say(void) { printf("from-c\n"); }
/* has stdout's lock nearly all the time, as a thread that prints a lot does */
void fx_print(void) {
  for (;;) {
    flockfile(stdout); use(); usleep(20000); use(); funlockfile(stdout);
    usleep(1000);
  }
}
/* waits for input that never comes, holding its stream's lock as fgets does */
void fx_read(void) {
  int fds[2];
  char line[8];
  FILE *in;
  if (pipe(fds) != 0 || (in = fdopen(fds[0], "r")) == NULL) abort();
  if (fgets(line, sizeof line, in) == NULL) abort();
}
/* waits in dprintf, whose stream has no lock at all in glibc until 2.37 */
void fx_dprintf(void) {
  int fds[2];
  char *big = malloc(1 << 20);
  if (big == NULL || pipe(fds) != 0) abort();
  memset(big, 'x', (1 << 20) - 1);
  big[(1 << 20) - 1] = 0;
  dprintf(fds[1], "%s", big);
  abort();
}
/* the library's own threads writing one C stream, which its teardown joins: they
   run on during the exit, and each has to let go of the stream for the next */
static FILE *log_file;
static int log_fds[2];
static volatile int log_stop = 0;
static pthread_t log_threads[4];
static void *log_write(void *a) {
  static const char text[8192];
  while (!log_stop) fwrite(text, 1, sizeof text, log_file);
  return a;
}
static void *log_read(void *a) {
  char text[4096];
  while (read(log_fds[0], text, sizeof text) > 0) usleep(500);
  return a;
}
static void log_end(void) {
  int i;
  log_stop = 1;
  for (i = 0; i < 3; i++) pthread_join(log_threads[i], NULL);
  close(log_fds[1]);
  pthread_join(log_threads[3], NULL);
  printf("log-ended\n");
}
void fx_log(void) {
  int i;
  if (pipe(log_fds) != 0 || (log_file = fdopen(log_fds[1], "w")) == NULL) abort();
  setvbuf(log_file, NULL, _IONBF, 0);
  for (i = 0; i < 4; i++)
    if (pthread_create(&log_threads[i], NULL, i < 3 ? log_write : log_read, NULL) != 0) abort();
  atexit(log_end);
}
CEOF
# shellcheck disable=SC2086
cc $shared "$work/fx.c" -pthread -o "$work/libfx.$soext"

setup="(require '[jolt.ffi :as ffi])
(ffi/load-library \"$work/libfx.$soext\")
(ffi/defcfn fx-init \"fx_init\" [] :void)
(ffi/defcfn fx-work \"fx_work\" [] :void :blocking)
(ffi/defcfn fx-step \"fx_step\" [] :void)
(ffi/defcfn fx-hog \"fx_hog\" [] :void :blocking)
(ffi/defcfn fx-stuck \"fx_stuck\" [] :void)
(ffi/defcfn fx-atexit \"fx_atexit\" [:pointer] :void)
(ffi/defcfn fx-say \"fx_say\" [] :void)
(ffi/defcfn fx-read \"fx_read\" [] :void :blocking)
(ffi/defcfn fx-print \"fx_print\" [] :void :blocking)
(ffi/defcfn fx-dprintf \"fx_dprintf\" [] :void :blocking)
(ffi/defcfn fx-log \"fx_log\" [] :void)
(defn daemon [f] (doto (Thread. f) (.setDaemon true) (.start)))
(fx-init)"
prelude="$setup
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
# check LABEL WANT-RC WANT-OUT PROGRAM-TAIL: WANT-OUT "" is the handler's own line
check() {
  case_begin
  printf '%s\n%s\n' "$prelude" "$4" > "$d/case.clj"
  (
    rc=0
    run "$jolt" "$d/case.clj" > "$d/out.txt" 2> "$d/err.txt" || rc=$?
    verdict "$1" "$rc" "$2" torn-down
    [ -z "$3" ] || verdict "$1" "$rc" "$2" "$3"
  ) &
}

check "System/exit 0 on the main thread" 0 "" '(System/exit 0)'
check "System/exit keeps its status" 7 "" '(System/exit 7)'
check "the script's own end" 0 ":end" '(println :end)'
check "an uncaught throw still exits 1" 1 "" '(throw (ex-info "boom" {}))'
check "shutdown hooks still run" 0 ":hook" \
  '(.addShutdownHook (Runtime/getRuntime) (Thread. (fn [] (println :hook)))) (System/exit 0)'
check "System/exit on another thread" 5 "" \
  '(.start (Thread. (fn [] (System/exit 5)))) (Thread/sleep 30000)'
check "Runtime.halt" 6 "" '(.halt (Runtime/getRuntime) 6)'
check "a signal's exit" 143 "" \
  '(.start (ProcessBuilder. ["kill" (str (.pid (java.lang.ProcessHandle/current)))])) (Thread/sleep 30000)'
check "two threads exiting at once" 5 "" \
  '(dotimes [_ 4] (daemon (fn [] (System/exit 5)))) (System/exit 5)'
# with a thread that keeps asking for collections meanwhile
check "four threads exiting while another allocates (GC race)" 5 "" \
  '(dotimes [_ 4] (daemon (fn [] (System/exit 5))))
   (daemon (fn [] (loop [] (vec (range 200)) (recur))))
   (Thread/sleep 50) (System/exit 5)'
check "main-thread exit with live background threads allocating" 0 "" \
  '(dotimes [_ 3] (daemon (fn [] (loop [] (vec (range 100)) (recur)))))
   (Thread/sleep 50) (System/exit 0)'
# stdout is a file here, so C stdio is fully buffered: the line is lost unless
# the exit flushes it
check "C stdio is flushed" 0 "from-c" '(fx-say) (System/exit 0)'

# Threads that call into the library all the time: each has to finish the call it
# is in, or the teardown waits for the lock it holds.
check "threads busy in short calls" 7 "" \
  '(dotimes [_ 4] (daemon (fn [] (loop [] (fx-step) (recur))))) (Thread/sleep 300) (System/exit 7)'
check "threads busy in short calls, off the main thread" 5 "" \
  '(dotimes [_ 4] (daemon (fn [] (loop [] (fx-step) (recur)))))
   (daemon (fn [] (Thread/sleep 300) (System/exit 5))) (loop [] (fx-step) (recur))'
check "a thread busy in Clojure" 7 "" '(daemon (fn [] (loop [] (recur)))) (System/exit 7)'
# A thread stopped with the lock: the hold on it ends, and the teardown gets there.
# Without the worker, which would be let go too and see the mark.
with_worker="$prelude"
prelude="$setup"
check "a thread asleep with the library's lock" 7 "" \
  '(daemon (fn [] (fx-hog))) (Thread/sleep 100) (System/exit 7)'
prelude="$with_worker"
# A handler that calls back into jolt doesn't wait for the threads that are stopped.
handler='(fx-atexit (ffi/foreign-callable (fn [] (println (reduce + (range 100000))) (flush)) [] :void))
  (daemon (fn [] (loop [] (vec (range 100)) (recur))))'
check "a jolt function as an exit handler" 7 4999950000 "$handler (System/exit 7)"
check "a jolt function as an exit handler, off the main thread" 5 4999950000 \
  "$handler (daemon (fn [] (System/exit 5))) (Thread/sleep 30000)"
check "threads that end during the exit" 7 "" \
  '(dotimes [i 200] (daemon (fn [] (Thread/sleep (long i))))) (Thread/sleep 50) (System/exit 7)'
# exit() flushes every stream, and doesn't wait for one that a thread in fgets has
# the lock of.
reader='(daemon (fn [] (fx-read))) (Thread/sleep 200) (fx-say)'
check "a thread waiting on a C stream" 7 "from-c" "$reader (System/exit 7)"
check "a thread waiting on a C stream, off the main thread" 5 "from-c" \
  "$reader (.start (Thread. (fn [] (System/exit 5)))) (Thread/sleep 30000)"
check "several threads, each waiting on a C stream" 7 "from-c" \
  '(dotimes [_ 6] (daemon (fn [] (fx-read)))) (fx-log) (Thread/sleep 200) (fx-say) (System/exit 7)'
# The teardown prints too: no thread is stopped with stdout's lock.
check "a thread busy with stdout" 7 "" '(daemon (fn [] (fx-print))) (Thread/sleep 200) (System/exit 7)'
check "a thread waiting in dprintf" 7 "" '(daemon (fn [] (fx-dprintf))) (Thread/sleep 200) (System/exit 7)'
check "a library's own threads busy with one C stream" 7 "log-ended" \
  '(fx-log) (Thread/sleep 200) (System/exit 7)'

# A handler that exits ends the process there, with its own status, and what it
# printed is not lost. The library's teardown comes after it, and doesn't run.
handler_exits() {
  case_begin
  printf '%s\n(fx-atexit (ffi/foreign-callable (fn [] (fx-say) (System/exit 9)) [] :void))\n%s\n' \
    "$prelude" "$2" > "$d/case.clj"
  (
    rc=0
    run "$jolt" "$d/case.clj" > "$d/out.txt" 2> "$d/err.txt" || rc=$?
    verdict "$1" "$rc" 9 from-c
  ) &
}
handler_exits "an exit handler that exits" '(System/exit 7)'
handler_exits "an exit handler that exits, off the main thread" \
  '(daemon (fn [] (System/exit 7))) (Thread/sleep 30000)'

# A teardown that never finishes can still be interrupted.
case_begin
printf '%s\n%s\n' "$prelude" '(fx-stuck) (println (.pid (java.lang.ProcessHandle/current))) (System/exit 0)' > "$d/case.clj"
(
  run "$jolt" "$d/case.clj" > "$d/out.txt" 2> "$d/err.txt" &
  pid=$!
  i=0
  while [ ! -s "$d/out.txt" ] && [ $i -lt 100 ]; do i=$((i + 1)); sleep 0.2; done
  sleep 1
  kill "$(head -1 "$d/out.txt")" || true
  rc=0
  wait "$pid" || rc=$?
  verdict "SIGTERM during a teardown that hangs" "$rc" 143 ""
) &

# Shutdown signals that come while the hooks run don't replace the status, and the
# library's teardown still runs. The hook waits for a file, so all three have been sent
# before it returns.
case_begin
printf '%s\n%s\n' "$prelude" "(.addShutdownHook (Runtime/getRuntime)
  (Thread. (fn [] (println (.pid (java.lang.ProcessHandle/current))) (flush)
                  (while (not (.exists (java.io.File. \"$d/go\"))) (Thread/sleep 10)))))
(System/exit 7)" > "$d/case.clj"
(
  run "$jolt" "$d/case.clj" > "$d/out.txt" 2> "$d/err.txt" &
  pid=$!
  i=0
  while [ ! -s "$d/out.txt" ] && [ $i -lt 300 ]; do i=$((i + 1)); sleep 0.2; done
  for sig in TERM INT HUP; do kill -s "$sig" "$(head -1 "$d/out.txt")" || true; done
  : > "$d/go"
  rc=0
  wait "$pid" || rc=$?
  verdict "signals while the shutdown hooks run" "$rc" 7 torn-down
) &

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
  ;; and no finally runs at the exit, which would give it another status
  (try (System/exit 7) (finally (System/exit 8))))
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
    verdict "built app ($1)" "$rc" 7 torn-down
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

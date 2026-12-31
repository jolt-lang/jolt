#!/bin/sh
# watch-smoke.sh — `jolt watch` (#1968): run a program and reload the project's
# namespaces as their files change, through jolt.reload. The program here keeps
# writing what app.core/value returns; each edit to app.core must show up in
# what it writes without a restart, a broken edit must leave the program
# running on the old code, and the fix after it must load.
#
# JOLT_BIN overrides the binary under test (defaults to bin/jolt source mode).
set -u
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"
JOLT="${JOLT_BIN:-$root/bin/jolt}"
case "$JOLT" in /*) ;; *) JOLT="$root/$JOLT" ;; esac
pass=0; fail=0
tmp="$(mktemp -d)"
pid=""
trap '[ -n "$pid" ] && kill "$pid" 2>/dev/null; rm -rf "$tmp"' EXIT

ok() { pass=$((pass+1)); }
bad() { fail=$((fail+1)); echo "FAIL: $1"; [ -f "$tmp/log" ] && sed 's/^/  log: /' "$tmp/log"; }

# wait-for FILE WANT SECONDS: until FILE holds exactly WANT
wait_for() {
  i=0
  while [ "$i" -lt $(($3 * 10)) ]; do
    [ "$(cat "$1" 2>/dev/null)" = "$2" ] && return 0
    sleep 0.1; i=$((i+1))
  done
  return 1
}

# an edit has to land on a different mtime than the scan before it saw
edit() { sleep 1.1; printf '%s\n' "$2" > "$1"; }

p="$tmp/proj"
mkdir -p "$p/src/app"
printf '{:paths ["src"]}\n' > "$p/deps.edn"
printf '(ns app.core)\n(defn value [] 1)\n' > "$p/src/app/core.clj"
cat > "$p/src/app/main.clj" <<'CLJ'
(ns app.main (:require [app.core :as core]))
(defn -main [& args]
  (loop []
    (spit "out.txt" (str (core/value) (first args)))
    (Thread/sleep 50)
    (recur)))
CLJ

(cd "$p" && exec "$JOLT" watch --interval 100 -m app.main ! > "$tmp/log" 2>&1) &
pid=$!

if wait_for "$p/out.txt" "1!" 60; then ok; else bad "the program did not start under watch"; fi

# the thread that reloads has the vars a file may set! too, as the program's entry had
edit "$p/src/app/core.clj" '(ns app.core)
(set! *print-length* 5)
(defn value [] 2)'
if wait_for "$p/out.txt" "2!" 20; then ok; else bad "an edit was not reloaded into the running program"; fi

edit "$p/src/app/core.clj" '(ns app.core)
(defn value [] (inc)'
sleep 2
if kill -0 "$pid" 2>/dev/null && [ "$(cat "$p/out.txt")" = "2!" ]; then ok
else bad "a broken edit did not leave the program running on the old code"; fi
if grep -q "app.core" "$tmp/log"; then ok; else bad "a broken edit was not reported"; fi

edit "$p/src/app/core.clj" '(ns app.core)
(defn value [] 3)'
if wait_for "$p/out.txt" "3!" 20; then ok; else bad "the fix after a broken edit was not reloaded"; fi

kill "$pid" 2>/dev/null; wait "$pid" 2>/dev/null; pid=""

# a script run by path, in a directory with no deps.edn: it is no namespace
# jolt.reload tracks, so saving it used to change nothing
s="$tmp/script"
mkdir -p "$s"
printf '(spit "out.txt" "one")\n' > "$s/hello.clj"
(cd "$s" && exec "$JOLT" watch --interval 100 hello.clj > "$tmp/log" 2>&1) &
pid=$!
if wait_for "$s/out.txt" "one" 60; then ok; else bad "the script did not run under watch"; fi

edit "$s/hello.clj" '(spit "out.txt" (str "two " (ns-name *ns*)))'
if wait_for "$s/out.txt" "two user" 20; then ok; else bad "an edit to the watched script was not run, or not in user"; fi

edit "$s/hello.clj" '(spit "out.txt" (inc))'
sleep 2
if kill -0 "$pid" 2>/dev/null && grep -q "hello.clj" "$tmp/log"; then ok
else bad "a broken script edit was not reported, or ended the watch"; fi

edit "$s/hello.clj" '(ns hello) (spit "out.txt" "three")'
if wait_for "$s/out.txt" "three" 20; then ok; else bad "the fix after a broken script edit was not run"; fi

kill "$pid" 2>/dev/null; wait "$pid" 2>/dev/null; pid=""

# a script that blocks (a server's main, a keep-alive deref) is still running
# when it changes: running it again would hang the watch thread, so the edit
# is reported and the watch goes on
b="$tmp/blocking"
mkdir -p "$b"
printf '(spit "out.txt" "one")\n@(promise)\n' > "$b/main.clj"
(cd "$b" && exec "$JOLT" watch --interval 100 main.clj > "$tmp/log" 2>&1) &
pid=$!
if wait_for "$b/out.txt" "one" 60; then ok; else bad "the blocking script did not run under watch"; fi
edit "$b/main.clj" '(spit "out.txt" "two") @(promise)'
sleep 2
if [ "$(cat "$b/out.txt")" = "one" ] && grep -q "still running" "$tmp/log"; then ok
else bad "an edit to a script still running was run again, or not reported"; fi
kill "$pid" 2>/dev/null; wait "$pid" 2>/dev/null; pid=""

# listed, with its usage
if "$JOLT" help | grep -q '^  watch '; then ok; else bad "jolt help does not list watch"; fi
if "$JOLT" watch --help | grep -q 'reload'; then ok; else bad "jolt watch --help prints no usage"; fi

echo "watch smoke: $pass passed, $fail failed"
[ "$fail" -eq 0 ]

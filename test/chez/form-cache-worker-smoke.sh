#!/bin/sh
# The per-form compile cache's stores go to the AOT worker (loader.ss
# jolt-form-cache-run, formc-run-job!). A built jolt hands a form it compiles for
# the second time to a copy of itself, which rebuilds the form's datum from the
# job line, compiles it under the parent's settings and stores the entry.
#
# Only a form that holds a closure or a loop is cached (a defn is deferred and
# interpreted), and in a traced run no defn carries an inline mark, so scale is
# the form both modes cache. For traced and untraced runs alike:
#   1. a run loading a file twice queues its forms and stores none itself
#   2. once that worker is done, a new run loading the file once misses
#      nothing, gets the right values, and a throw from cached traced code
#      still names the line it came from
#
# JOLT_BIN is the jolt under test (a built binary: source mode has no worker).
jolt="${JOLT_BIN:-target/release/jolt}"
case "$(uname -s)" in MINGW*|MSYS*|CYGWIN*) windows=1 ;; *) windows= ;; esac
native() { if [ -n "$windows" ]; then cygpath -m "$1"; else printf '%s' "$1"; fi; }

fails=0
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
src="$tmp/fcw.clj"
cat > "$src" <<'EOF'
(ns fcw.core)
(defn sq [x] (* x x))
(def table (mapv sq (range 5)))
(defn total [] (reduce + table))
(defrecord Pt [x y])
(defn pt-sum [] (let [p (->Pt 3 4)] (+ (:x p) (:y p))))
(defn boom []
  (throw (ex-info "boom" {})))
(def scale (let [k 2] (fn [x] (* k x))))
EOF
f="$(native "$src")"

# the counts the loads add: the -e text's own forms go through the cache too
load_stats() {   # $1 load-file forms -> one Clojure form printing STATS
  printf '(let [a (jolt.host/form-cache-stats)] %s (let [b (jolt.host/form-cache-stats) d (fn [k] (- (k b) (k a)))] (println "STATS" (d :hits) (d :misses) (d :stores) (d :queued))))' "$1"
}
await_clean() {
  i=0
  while [ -n "$(find "$1" -name 'aot-jobs-*.edn' 2>/dev/null)" ] && [ $i -lt 240 ]; do
    sleep 0.5; i=$((i+1))
  done
}
check() {   # $1 label, $2 condition result (0 = pass), $3 detail
  if [ "$2" -eq 0 ]; then echo "PASS: $1"; else echo "FAIL: $1 ($3)"; fails=$((fails+1)); fi
}

for mode in traced untraced; do
  c="$tmp/cache-$mode"; mkdir -p "$c"
  flag=; [ "$mode" = untraced ] && flag=--no-trace
  out="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
    $(load_stats "(load-file \"$f\") (load-file \"$f\")")" 2>&1)"
  set -- $(printf '%s\n' "$out" | grep '^STATS')
  check "$mode 1. two loads queue their forms" "$( [ "${5:-0}" -gt 0 ]; echo $?)" "$out"
  check "$mode 1. and store none in process" "$( [ "${4:-x}" = 0 ]; echo $?)" "$out"

  await_clean "$c"
  out="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
    $(load_stats "(load-file \"$f\")")
    (println \"VALUES\" (fcw.core/total) (fcw.core/pt-sum) (fcw.core/scale 5))
    (println \"LINE\" (try (fcw.core/boom)
                         (catch Exception e
                           (some (fn [el] (when (= \"fcw.core\$boom\" (.getClassName el)) (.getLineNumber el)))
                                 (.getStackTrace e)))))" 2>&1)"
  set -- $(printf '%s\n' "$out" | grep '^STATS')
  check "$mode 2. a new run hits" "$( [ "${2:-0}" -gt 0 ]; echo $?)" "$out"
  check "$mode 2. and misses nothing" "$( [ "${3:-x}" = 0 ]; echo $?)" "$out"
  check "$mode 2. cached code computes the same values" \
    "$(printf '%s\n' "$out" | grep -qx 'VALUES 30 7 10'; echo $?)" "$out"
  if [ "$mode" = traced ]; then
    check "$mode 2. a throw from cached code names its line" \
      "$(printf '%s\n' "$out" | grep -qx 'LINE 8'; echo $?)" "$out"
  fi
done

[ "$fails" -eq 0 ] && echo "form-cache worker smoke: passed" || { echo "form-cache worker smoke: $fails failure(s)"; exit 1; }

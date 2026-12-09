#!/bin/sh
# aot-two-stage smoke: a namespace's first miss under a key loads without
# emitting its Scheme and writes only the sidecars and a first-miss marker; the
# second miss under the same key publishes the artifact; the third run hits
# (loader.ss aot-two-stage?, #2167).
#
# The property that makes this work is that the key a run computes BEFORE it
# loads a namespace (from the sidecars) is the key the previous run wrote the
# marker under AFTER loading it. A dependency chain checks that for a namespace
# whose key folds its deps, and an edit checks that a moved key starts over.
set -e

pass=0
fails=0
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
jolt="${JOLT_BIN:-$root/target/release/jolt}"
cache="$(mktemp -d)"
tmp="$(cd "$(mktemp -d)" && pwd -P)"
trap 'rm -rf "$cache" "$tmp"' EXIT
mkdir -p "$tmp/proj/src/ts"

cat > "$tmp/proj/src/ts/macros.clj" <<'EOF'
(ns ts.macros)
(defmacro twice [x] `(* 2 ~x))
EOF
cat > "$tmp/proj/src/ts/util.clj" <<'EOF'
(ns ts.util (:require [ts.macros :refer [twice]]))
(defn f [n] (twice (inc n)))
(defn unused [n] (* n 10))
EOF
cat > "$tmp/proj/src/ts/main.clj" <<'EOF'
(ns ts.main (:require [ts.util :as u]))
(defn run [] (u/f 20))
EOF
echo '{:paths ["src"]}' > "$tmp/proj/deps.edn"
expr='(require (quote jolt.scheme))
(require (quote ts.main))
(println (ts.main/run))
(println "T0STATS" (jolt.scheme/eval-string "(let ((s (jolt-tier0-stats))) (jolt-vector (cdr (assq (quote lazy-created) s)) (cdr (assq (quote lazy-materialized) s))))"))'

# JOLT_AOT_ASYNC=0: a publishing miss compiles its .so in-process, so the run
# after it is a hit rather than racing a detached worker.
run() {
  (cd "$tmp/proj" && JOLT_AOT_ASYNC=0 JOLT_CACHE_DIR="$cache" JOLT_DEBUG=1 \
     JOLT_QUIET=1 "$jolt" -e "$expr" 2>"$tmp/log")
}
count() { find "$cache" -name "*.$1" | wc -l | tr -d ' '; }
logged() { grep -c "\[jolt.aot\] $1 ts\." "$tmp/log" || true; }
answer() { printf '%s\n' "$out" | sed -n '1p'; }
created() { printf '%s\n' "$out" | awk '/^T0STATS / { gsub(/\[/, "", $2); print $2 }'; }
materialized() { printf '%s\n' "$out" | awk '/^T0STATS / { gsub(/\]/, "", $3); print $3 }'; }
first_miss_counters() {
  if [ "${JOLT_LAZY_FN:-0}" = 1 ]; then
    [ "$(created)" -gt "$(materialized)" ] && [ "$(created)/$(materialized)" = 3/2 ]
  else
    [ "$(created)/$(materialized)" = 0/0 ]
  fi
}

ok() { echo "PASS: $1"; pass=$((pass+1)); }
bad() { echo "FAIL: $1"; sed 's/^/    /' "$tmp/log" | grep 'jolt.aot' | head -12; fails=$((fails+1)); }

# (a) the first run: every namespace is a first miss, nothing is published
run_status=0
out="$(run)" || run_status=$?
if [ "$run_status" -eq 0 ] && [ "$(answer)" = 42 ] && [ "$(logged first-miss)" = 3 ] && [ "$(count so)" = 0 ] \
   && [ "$(count scm)" = 0 ] && [ "$(count t0)" = 3 ] && [ "$(count deps)" -ge 3 ] \
   && first_miss_counters; then
  ok "(a) a first miss has the requested lazy/eager behavior and publishes nothing"
else
  bad "(a) out=$out first-miss=$(logged first-miss) so=$(count so) scm=$(count scm) t0=$(count t0) deps=$(count deps) lazy=$(created)/$(materialized)"
fi

# (b) the second run finds each marker under the key it computes, and publishes
run_status=0
out="$(run)" || run_status=$?
if [ "$run_status" -eq 0 ] && [ "$(answer)" = 42 ] && [ "$(logged miss)" = 3 ] && [ "$(logged first-miss)" = 0 ] \
   && [ "$(count so)" = 3 ] && [ "$(created)/$(materialized)" = 0/0 ]; then
  ok "(b) the second miss analyzes every definition eagerly and publishes"
else
  bad "(b) out=$out miss=$(logged miss) first-miss=$(logged first-miss) so=$(count so) lazy=$(created)/$(materialized)"
fi

# (c) the third run is served from the cache
run_status=0
out="$(run)" || run_status=$?
if [ "$run_status" -eq 0 ] && [ "$(answer)" = 42 ] && [ "$(logged hit)" = 3 ] && [ "$(created)/$(materialized)" = 0/0 ]; then
  ok "(c) the third run hits without lazy execution"
else
  bad "(c) out=$out hit=$(logged hit) lazy=$(created)/$(materialized)"
fi

# (d) an edited macro namespace moves its key and every consumer's: each is a
# first miss again, and the answer follows the edit
sed -i.bak 's/(\* 2 ~x)/(* 3 ~x)/' "$tmp/proj/src/ts/macros.clj"
run_status=0
out="$(run)" || run_status=$?
if [ "$run_status" -eq 0 ] && [ "$(answer)" = 63 ] && [ "$(logged first-miss)" -ge 2 ] && [ "$(logged hit)" = 0 ] \
   && first_miss_counters; then
  ok "(d) a moved key starts over at a first miss"
else
  bad "(d) out=$out first-miss=$(logged first-miss) hit=$(logged hit) lazy=$(created)/$(materialized)"
fi

# (e) JOLT_AOT_TWO_STAGE=0 publishes on the first miss (the edited source: 63)
rm -rf "$cache"; mkdir -p "$cache"
run_status=0
out="$(cd "$tmp/proj" && JOLT_AOT_TWO_STAGE=0 JOLT_AOT_ASYNC=0 JOLT_CACHE_DIR="$cache" \
         JOLT_QUIET=1 "$jolt" -e "$expr" 2>/dev/null)" || run_status=$?
if [ "$run_status" -eq 0 ] && [ "$(answer)" = 63 ] && [ "$(count so)" = 3 ] && [ "$(count t0)" = 0 ] \
   && [ "$(created)/$(materialized)" = 0/0 ]; then
  ok "(e) JOLT_AOT_TWO_STAGE=0 analyzes eagerly and publishes on the first miss"
else
  echo "FAIL: (e) out=$out so=$(count so) t0=$(count t0) lazy=$(created)/$(materialized)"; fails=$((fails+1))
fi

# (f) the rollout default stays eager independently of the caller's environment
rm -rf "$cache"; mkdir -p "$cache"
run_status=0
out="$(cd "$tmp/proj" && unset JOLT_LAZY_FN && JOLT_AOT_ASYNC=0 JOLT_CACHE_DIR="$cache" \
         JOLT_QUIET=1 "$jolt" -e "$expr" 2>/dev/null)" || run_status=$?
if [ "$run_status" -eq 0 ] && [ "$(answer)" = 63 ] && [ "$(created)/$(materialized)" = 0/0 ]; then
  ok "(f) an ordinary default run creates no lazy sites"
else
  echo "FAIL: (f) out=$out lazy=$(created)/$(materialized)"; fails=$((fails+1))
fi

# (g) the explicit eager escape hatch also wins over an inherited opt-in
rm -rf "$cache"; mkdir -p "$cache"
run_status=0
out="$(cd "$tmp/proj" && JOLT_LAZY_FN=0 JOLT_AOT_ASYNC=0 JOLT_CACHE_DIR="$cache" \
         JOLT_QUIET=1 "$jolt" -e "$expr" 2>/dev/null)" || run_status=$?
if [ "$run_status" -eq 0 ] && [ "$(answer)" = 63 ] && [ "$(created)/$(materialized)" = 0/0 ]; then
  ok "(g) JOLT_LAZY_FN=0 keeps every definition eager"
else
  echo "FAIL: (g) out=$out lazy=$(created)/$(materialized)"; fails=$((fails+1))
fi

echo "aot-two-stage smoke: $pass passed, $fails failed"
[ "$fails" = 0 ]

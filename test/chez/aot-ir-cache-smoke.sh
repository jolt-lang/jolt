#!/bin/sh
# aot-ir-cache smoke: verify single-file binary IR caching (.jirc) on Run 1
# and immediate warm hits on Run 2, including invalidation, env/resource reads,
# data readers, *file*/*source-path*, corrupt-file recovery, read-only cache,
# refer-replacement warnings, :reload, and Tier-0 tier-up.
set -e

pass=0
fails=0
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
jolt="${JOLT_BIN:-$root/target/release/jolt}"
cache="$(mktemp -d)"
tmp="$(cd "$(mktemp -d)" && pwd -P)"
trap 'chmod -R u+w "$cache" "$tmp" 2>/dev/null || true; rm -rf "$cache" "$tmp"' EXIT

ok()  { echo "PASS: $1"; pass=$((pass+1)); }
bad() { echo "FAIL: $1"; [ -s "$tmp/log" ] && sed 's/^/    /' "$tmp/log" | tail -20; fails=$((fails+1)); }

# --- Project 1: macro + util + main + inert leaf -----------------------------
mkdir -p "$tmp/p1/src/ic"
cat > "$tmp/p1/src/ic/macros.clj" <<'EOF'
(ns ic.macros)
(defmacro twice [x] `(* 2 ~x))
EOF
cat > "$tmp/p1/src/ic/leaf.clj" <<'EOF'
(ns ic.leaf)
(defn add1 [x] (+ x 1))
EOF
cat > "$tmp/p1/src/ic/util.clj" <<'EOF'
(ns ic.util (:require [ic.macros :refer [twice]] [ic.leaf :as leaf]))
(defn f [n] (twice (leaf/add1 n)))
EOF
cat > "$tmp/p1/src/ic/main.clj" <<'EOF'
(ns ic.main (:require [ic.util :as u]))
(def my-file *file*)
(defn run [] (u/f 20))
EOF
echo '{:paths ["src"]}' > "$tmp/p1/deps.edn"

p1_expr='(require (quote ic.main)) (println (ic.main/run))'
run_p1() {
  (cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_DEBUG=1 \
     JOLT_QUIET=1 "$jolt" -e "$p1_expr" 2>"$tmp/log") || true
}
cnt() { find "$cache" -name "*.$1" | wc -l | tr -d ' '; }
logged() { grep -c "\[jolt.aot\] $1 ic\." "$tmp/log" || true; }

# (a) Run 1 writes 1 .jirc per ns, 0 .so/.scm/.t0/.deps
out="$(run_p1)"
if [ "$out" = 42 ] && [ "$(logged miss-ir)" = 4 ] && [ "$(logged cached-ir)" = 4 ] \
   && [ "$(cnt jirc)" = 4 ] && [ "$(cnt so)" = 0 ] && [ "$(cnt scm)" = 0 ] \
   && [ "$(cnt t0)" = 0 ] && [ "$(cnt deps)" = 0 ]; then
  ok "(a) Run 1 writes single .jirc per ns (no .so/.scm/.t0/.deps)"
else
  bad "(a) out=$out miss-ir=$(logged miss-ir) cached-ir=$(logged cached-ir) jirc=$(cnt jirc) so=$(cnt so) t0=$(cnt t0) deps=$(cnt deps)"
fi

# (b) Run 2 hits all 4 namespaces immediately
out="$(run_p1)"
if [ "$out" = 42 ] && [ "$(logged hit-ir)" = 4 ] && [ "$(logged miss-ir)" = 0 ]; then
  ok "(b) Run 2 hits 4/4 .jirc immediately"
else
  bad "(b) out=$out hit-ir=$(logged hit-ir) miss-ir=$(logged miss-ir)"
fi

# (c) Editing inert leaf body (same surface) invalidates ONLY leaf; consumers hit!
sleep 1
cat > "$tmp/p1/src/ic/leaf.clj" <<'EOF'
(ns ic.leaf)
(defn add1 [x] (+ x 2))
EOF
out="$(run_p1)"
if [ "$out" = 44 ] && [ "$(logged hit-ir)" = 3 ] && [ "$(logged miss-ir)" = 1 ]; then
  ok "(c) inert leaf edit invalidates only leaf (3 hits, 1 miss, out=44)"
else
  bad "(c) out=$out hit-ir=$(logged hit-ir) miss-ir=$(logged miss-ir)"
fi

# (d) Editing macro invalidates macro + util (and main if relevant), updates expansion
sleep 1
cat > "$tmp/p1/src/ic/macros.clj" <<'EOF'
(ns ic.macros)
(defmacro twice [x] `(* 3 ~x))
EOF
out="$(run_p1)"
if [ "$out" = 66 ] && [ "$(logged miss-ir)" -ge 2 ]; then
  ok "(d) macro edit invalidates consumers and reflects new expansion (out=66)"
else
  bad "(d) out=$out hit-ir=$(logged hit-ir) miss-ir=$(logged miss-ir)"
fi

# (e) Corrupt/truncated .jirc recovers cleanly and next run hits again
f_jirc="$(find "$cache" -name '*ic.main*.jirc' | head -1)"
printf 'JOLTIR01corrupt' > "$f_jirc"
out="$(run_p1)"
if [ "$out" = 66 ] && grep -q "corrupt ir-cache\|miss-ir ic.main" "$tmp/log"; then
  out2="$(run_p1)"
  if [ "$out2" = 66 ] && [ "$(logged hit-ir)" = 4 ]; then
    ok "(e) corrupt .jirc recovers cleanly and repopulates valid cache"
  else
    bad "(e) second run after recovery: out2=$out2 hit-ir=$(logged hit-ir)"
  fi
else
  bad "(e) corrupt recovery failed: out=$out"
fi

# (f) *file* inside .jirc-cached namespace names its own file, not the requirer
out="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 \
       "$jolt" -e '(require (quote ic.main)) (println ic.main/my-file)' 2>"$tmp/log" || true)"
case "$out" in
  *ic/main.clj) ok "(f) *file* preserved on .jirc hit ($out)" ;;
  *) bad "(f) wrong *file* on .jirc hit: '$out'" ;;
esac

# (g) Env var read in macro: PROBE=one / two / unset / back-to-one hits!
mkdir -p "$tmp/p2/src/ep"
cat > "$tmp/p2/src/ep/envns.clj" <<'EOF'
(ns ep.envns)
(defmacro probe-env [] (or (System/getenv "PROBE") "unset"))
(defn expanded [] (probe-env))
EOF
cat > "$tmp/p2/src/ep/user.clj" <<'EOF'
(ns ep.user (:require [ep.envns :as e]))
(defn via [] (e/expanded))
EOF
echo '{:paths ["src"]}' > "$tmp/p2/deps.edn"
c2="$(mktemp -d)"
run_env() {
  pr="$1"
  (cd "$tmp/p2"
   if [ "$pr" = "-" ]; then unset PROBE; else PROBE="$pr"; export PROBE; fi
   JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c2" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e '(require (quote ep.user)) (println (ep.user/via))' 2>"$tmp/log") || true
}
o1="$(run_env one)"
o2="$(run_env two)"
o3="$(run_env -)"
o4="$(run_env one)"
h4="$(grep -c '\[jolt.aot\] hit-ir ep\.envns' "$tmp/log" || true)"
o5="$(run_env two)"
h5="$(grep -c '\[jolt.aot\] hit-ir ep\.envns' "$tmp/log" || true)"
rm -rf "$c2"
if [ "$o1" = one ] && [ "$o2" = two ] && [ "$o3" = unset ] && [ "$o4" = one ] \
   && [ "$h4" = 1 ] && [ "$o5" = two ] && [ "$h5" = 1 ]; then
  ok "(g) env-var macro invalidates per value and hits both variants on toggle"
else
  bad "(g) o1=$o1 o2=$o2 o3=$o3 o4=$o4 h4=$h4 o5=$o5 h5=$h5"
fi

# (h) Read-only cache directory fails gracefully without error
ro="$(mktemp -d)"
chmod 555 "$ro"
out="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$ro" JOLT_QUIET=1 \
       "$jolt" -e "$p1_expr" 2>"$tmp/log" || true)"
chmod 755 "$ro"; rm -rf "$ro"
if [ "$out" = 66 ]; then
  ok "(h) read-only cache dir falls back cleanly (out=66)"
else
  bad "(h) read-only cache failed: out='$out'"
fi

# (i) Refer-replacement warning replays on .jirc hit
mkdir -p "$tmp/p3/src/rw"
cat > "$tmp/p3/src/rw/core.clj" <<'EOF'
(ns rw.core)
(defn map [x] (+ x 1))
EOF
echo '{:paths ["src"]}' > "$tmp/p3/deps.edn"
c3="$(mktemp -d)"
w1="$(cd "$tmp/p3" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c3" JOLT_QUIET=1 "$jolt" -e '(require (quote rw.core)) (println (rw.core/map 9))' 2>&1 || true)"
w2="$(cd "$tmp/p3" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c3" JOLT_QUIET=1 "$jolt" -e '(require (quote rw.core)) (println (rw.core/map 9))' 2>&1 || true)"
rm -rf "$c3"
if echo "$w1" | grep -q "WARNING: map already refers" \
   && echo "$w2" | grep -q "WARNING: map already refers" \
   && echo "$w2" | grep -q "^10$"; then
  ok "(i) refer-replacement warning replays identically on .jirc hit"
else
  bad "(i) w1='$w1' w2='$w2'"
fi

# (j) Hot-function Tier-0 tier-up still works after loading from .jirc
out="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 \
       "$jolt" -e '(require (quote ic.main)) (println (reduce + (map (fn [_] (ic.main/run)) (range 3000))))' 2>"$tmp/log" || true)"
if [ "$out" = 198000 ]; then
  ok "(j) hot function loaded from .jirc executes & tiers up accurately (198000)"
else
  bad "(j) hot function failed: out='$out'"
fi

echo "aot-ir-cache smoke: $pass passed, $fails failed"
[ "$fails" = 0 ]

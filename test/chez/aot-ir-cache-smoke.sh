#!/bin/sh
# aot-ir-cache smoke: verify single-file binary IR caching (.jirc) on Run 1
# and immediate warm hits on Run 2, including invalidation, env/resource reads,
# *file*, :reload, corrupt payload recovery, read-only cache, refer-replacement
# warnings, Tier-0 tier-up, map mode/order and evaluation order across tier-up,
# macro expansion replay across tier-up, legacy .t0/.so fallback, multi-variant
# coexistence, :reenv user data round-trip, full-key mismatch safety,
# encoding-error fallback, and a second .jirc hit publishing the .scm/.so the
# legacy path publishes.
set -e

pass=0
fails=0
# A namespace's second .jirc hit publishes its .scm and, through the worker some
# time later, its .so. The cases that assert on the .jirc path alone turn that
# off; the ones that follow a namespace to its .so unset it again.
JOLT_AOT_IR_UPGRADE=0; export JOLT_AOT_IR_UPGRADE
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

# (e) Truncating a valid .jirc's payload passes header validation and triggers
# corrupt-payload recovery ("corrupt ir-cache ... recompiling"), then hits again.
# (d)'s macro edit left ic.main two entries, one per full key: the live one is
# the one written last
f_jirc="$(ls -t $(find "$cache" -name '*ic.main*.jirc') | head -1)"
sz="$(wc -c < "$f_jirc" | tr -d ' ')"
dd if="$f_jirc" of="$f_jirc.trunc" bs=1 count=$((sz - 1)) 2>/dev/null
mv "$f_jirc.trunc" "$f_jirc"
out="$(run_p1)"
if [ "$out" = 66 ] && grep -q "\[jolt.aot\] corrupt ir-cache for ic\.main, recompiling" "$tmp/log"; then
  out2="$(run_p1)"
  if [ "$out2" = 66 ] && [ "$(logged hit-ir)" = 4 ]; then
    ok "(e) corrupt .jirc payload triggers recovery and repopulates valid cache"
  else
    bad "(e) second run after recovery: out2=$out2 hit-ir=$(logged hit-ir)"
  fi
else
  bad "(e) corrupt payload recovery failed: out=$out"
fi

# (f) *file* preserved on .jirc hit and :reload bypasses cache
out="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 \
       "$jolt" -e '(require (quote ic.main)) (println ic.main/my-file)' 2>"$tmp/log" || true)"
rel="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_DEBUG=1 JOLT_QUIET=1 \
       "$jolt" -e '(require (quote ic.leaf)) (let [a (ic.leaf/add1 1)] (spit "src/ic/leaf.clj" "(ns ic.leaf)\n(defn add1 [x] (+ x 10))\n") (require (quote ic.leaf) :reload) (println a (ic.leaf/add1 1)))' 2>"$tmp/log" || true)"
# Restore ic.leaf to (+ x 2) and re-warm cache so subsequent p1 cases see 66
cat > "$tmp/p1/src/ic/leaf.clj" <<'EOF'
(ns ic.leaf)
(defn add1 [x] (+ x 2))
EOF
run_p1 >/dev/null
case "$out" in
  *ic/main.clj)
    if [ "$rel" = "3 11" ]; then
      ok "(f) *file* preserved on .jirc hit ($out) and :reload picks up source edit"
    else
      bad "(f) :reload failed: rel='$rel'"
    fi ;;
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

# (h) Populated read-only cache hits existing .jirc entries; empty read-only falls back cleanly
ro_pop="$(mktemp -d)"
cp -R "$cache"/. "$ro_pop"/
chmod -R a-w "$ro_pop"
out_ro="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$ro_pop" JOLT_DEBUG=1 JOLT_QUIET=1 \
          "$jolt" -e "$p1_expr" 2>"$tmp/log" || true)"
h_ro="$(logged hit-ir)"
m_ro="$(logged miss-ir)"
chmod -R u+w "$ro_pop"; rm -rf "$ro_pop"

ro_empty="$(mktemp -d)"
chmod 555 "$ro_empty"
out_empty="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$ro_empty" JOLT_QUIET=1 \
             "$jolt" -e "$p1_expr" 2>"$tmp/log" || true)"
chmod 755 "$ro_empty"; rm -rf "$ro_empty"
if [ "$out_ro" = 66 ] && [ "$h_ro" = 4 ] && [ "$m_ro" = 0 ] && [ "$out_empty" = 66 ]; then
  ok "(h) populated read-only cache hits 4/4 .jirc and empty read-only falls back cleanly"
else
  bad "(h) out_ro='$out_ro' h_ro=$h_ro m_ro=$m_ro out_empty='$out_empty'"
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

# (j) Hot-function Tier-0 tier-up actually fires after loading from .jirc
out="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_DEBUG=1 JOLT_QUIET=1 \
       "$jolt" -e '(require (quote ic.main) (quote jolt.scheme))
                   (let [t0 (jolt.scheme/eval-string "(cdr (assq (quote tiered-up) (jolt-tier0-stats)))")
                         s  (reduce + (map (fn [_] (ic.main/run)) (range 3000)))
                         t1 (jolt.scheme/eval-string "(cdr (assq (quote tiered-up) (jolt-tier0-stats)))")
                         tf (jolt.scheme/eval-string "(cdr (assq (quote tier-failed) (jolt-tier0-stats)))")]
                     (println s (> t1 t0) (= tf 0)))' 2>"$tmp/log" || true)"
if [ "$out" = "198000 true true" ] && [ "$(logged hit-ir)" = 4 ]; then
  ok "(j) hot function loaded from .jirc tiers up (sum=198000, tiered-up>0, tier-failed=0)"
else
  bad "(j) hot function tier-up failed: out='$out' hit-ir=$(logged hit-ir)"
fi

# (k) Map mode/order and t0-live-consts identity preserved cold vs warm
mkdir -p "$tmp/p4/src/mo"
cat > "$tmp/p4/src/mo/core.clj" <<'EOF'
(ns mo.core)
(def m1 (quote {:k1 1 :k2 2 :k3 3 :k4 4 :k5 5 :k6 6 :k7 7 :k8 8 :k9 9 :k10 10 :k11 11}))
(defmacro qhmap [] (list (quote quote) (hash-map 0 0 1 1 2 2)))
(def m-hm (qhmap))
(defn mk [x] {:k1 x :k2 2 :k3 3 :k4 4 :k5 5 :k6 6 :k7 7 :k8 8 :k9 9 :k10 10 :k11 11})
(defn eval-ord-kw [acc]
  {:k1 (swap! acc conj 1) :k2 (swap! acc conj 2) :k3 (swap! acc conj 3)
   :k4 (swap! acc conj 4) :k5 (swap! acc conj 5) :k6 (swap! acc conj 6)
   :k7 (swap! acc conj 7) :k8 (swap! acc conj 8) :k9 (swap! acc conj 9)})
(defn eval-ord-str [acc]
  {"s1" (swap! acc conj 1) "s2" (swap! acc conj 2) "s3" (swap! acc conj 3)
   "s4" (swap! acc conj 4) "s5" (swap! acc conj 5) "s6" (swap! acc conj 6)
   "s7" (swap! acc conj 7) "s8" (swap! acc conj 8) "s9" (swap! acc conj 9)})
(defn live-lit [] {:a 1 :b 2})
(defn live-q [] (quote (1 2 3)))
EOF
echo '{:paths ["src"]}' > "$tmp/p4/deps.edn"
c4="$(mktemp -d)"
p4_expr='(require (quote mo.core) (quote jolt.scheme))
         (let [t0 (jolt.scheme/eval-string "(cdr (assq (quote tiered-up) (jolt-tier0-stats)))")
               r0 (pr-str (mo.core/mk 0))
               _  (dotimes [_ 2000] (mo.core/mk 1))
               r1 (pr-str (mo.core/mk 0))
               a1 (atom []) _ (mo.core/eval-ord-kw a1)
               _  (dotimes [_ 2000] (mo.core/eval-ord-kw (atom [])))
               a2 (atom []) _ (mo.core/eval-ord-kw a2)
               s1 (atom []) _ (mo.core/eval-ord-str s1)
               _  (dotimes [_ 2000] (mo.core/eval-ord-str (atom [])))
               s2 (atom []) _ (mo.core/eval-ord-str s2)
               v0 (mo.core/live-lit) _ (dotimes [_ 2000] (mo.core/live-lit)) v1 (mo.core/live-lit)
               q0 (mo.core/live-q)   _ (dotimes [_ 2000] (mo.core/live-q))   q1 (mo.core/live-q)
               t1 (jolt.scheme/eval-string "(cdr (assq (quote tiered-up) (jolt-tier0-stats)))")]
           (println (pr-str mo.core/m1))
           (println (pr-str mo.core/m-hm))
           (println (= r0 r1) r1)
           (println @a1 @a2)
           (println @s1 @s2)
           (println (identical? v0 v1) (identical? q0 q1) (> t1 t0)))'
mo1="$(cd "$tmp/p4" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c4" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$p4_expr" 2>"$tmp/log" || true)"
mo2="$(cd "$tmp/p4" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c4" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$p4_expr" 2>"$tmp/log" || true)"
h_mo="$(grep -c '\[jolt.aot\] hit-ir mo\.core' "$tmp/log" || true)"
rm -rf "$c4"
expected_m1='{:k1 1, :k2 2, :k3 3, :k4 4, :k5 5, :k6 6, :k7 7, :k8 8, :k9 9, :k10 10, :k11 11}'
if [ "$mo1" = "$mo2" ] && [ "$h_mo" = 1 ] \
   && echo "$mo2" | grep -Fq "$expected_m1" \
   && echo "$mo2" | grep -Fq "{0 0, 1 1, 2 2}" \
   && echo "$mo2" | grep -Fq "true {:k1 0, :k2 2, :k3 3, :k4 4, :k5 5, :k6 6, :k7 7, :k8 8, :k9 9, :k10 10, :k11 11}" \
   && echo "$mo2" | grep -Fq "[1 2 3 4 5 6 7 8 9] [1 2 3 4 5 6 7 8 9]" \
   && echo "$mo2" | grep -Fq "true true true"; then
  ok "(k) map mode/order, map-literal eval order, and live-const identity preserved cold vs warm across tier-up"
else
  bad "(k) map order/tier-up mismatch: h_mo=$h_mo mo1='$mo1' mo2='$mo2'"
fi

# (l) Non-IR-cacheable namespaces (FFI, quoted sorted-map, quoted record instance)
# fall back to legacy .t0 -> .scm -> .so and reach a cache hit on Run 3.
mkdir -p "$tmp/p5/src/fb"
cat > "$tmp/p5/src/fb/ffins.clj" <<'EOF'
(ns fb.ffins (:require [jolt.ffi :as ffi]))
(ffi/defcfn c-abs "abs" [:int] :int)
(defn run [] (c-abs -7))
EOF
cat > "$tmp/p5/src/fb/sm.clj" <<'EOF'
(ns fb.sm)
(defmacro qsm [] (list (quote quote) (sorted-map :b 2 :a 1)))
(def m (qsm))
(defn run [] (vec (keys m)))
EOF
cat > "$tmp/p5/src/fb/rec.clj" <<'EOF'
(ns fb.rec)
(defrecord Pt [x y])
(defmacro qpt [] (list (quote quote) (->Pt 3 4)))
(def p (qpt))
(defn run [] (+ (:x p) (:y p)))
EOF
echo '{:paths ["src"]}' > "$tmp/p5/deps.edn"
c5="$(mktemp -d)"
p5_expr='(require (quote fb.ffins) (quote fb.sm) (quote fb.rec)) (println (fb.ffins/run) (fb.sm/run) (fb.rec/run))'
run_p5() {
  (cd "$tmp/p5" && JOLT_AOT_CACHE=1 JOLT_AOT_ASYNC=0 JOLT_CACHE_DIR="$c5" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e "$p5_expr" 2>"$tmp/log") || true
}
fb1="$(run_p5)"
fb2="$(run_p5)"
fb3="$(run_p5)"
h_fb3="$(grep -c '\[jolt.aot\] hit fb\.' "$tmp/log" || true)"
rm -rf "$c5"
if [ "$fb1" = "7 [:a :b] 7" ] && [ "$fb2" = "7 [:a :b] 7" ] && [ "$fb3" = "7 [:a :b] 7" ] && [ "$h_fb3" = 3 ]; then
  ok "(l) FFI, sorted-map, and record-instance namespaces fall back to .so and hit 3/3 by Run 3"
else
  bad "(l) fallback failed: fb1='$fb1' fb2='$fb2' fb3='$fb3' h_fb3=$h_fb3"
fi

# (m) Macro side effects do not re-run at tier-up on a warm .jirc load
mkdir -p "$tmp/p6/src/mx"
cat > "$tmp/p6/src/mx/core.clj" <<'EOF'
(ns mx.core)
(def expand-count (atom 0))
(defmacro inner [x]
  (swap! expand-count inc)
  (println "EXPAND-INNER" @expand-count)
  (list (quote +) x 1))
(defmacro outer [x]
  (swap! expand-count inc)
  (println "EXPAND-OUTER" @expand-count)
  (list (quote inner) x))
(defn hot [x] (outer x))
EOF
echo '{:paths ["src"]}' > "$tmp/p6/deps.edn"
c6="$(mktemp -d)"
p6_expr='(require (quote mx.core) (quote jolt.scheme))
         (let [t0 (jolt.scheme/eval-string "(cdr (assq (quote tiered-up) (jolt-tier0-stats)))")
               c0 @mx.core/expand-count
               _  (dotimes [i 2000] (mx.core/hot i))
               c1 @mx.core/expand-count
               t1 (jolt.scheme/eval-string "(cdr (assq (quote tiered-up) (jolt-tier0-stats)))")]
           (println :res c0 c1 (mx.core/hot 41) (> t1 t0)))'
mx1="$(cd "$tmp/p6" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c6" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$p6_expr" 2>"$tmp/log" || true)"
mx2="$(cd "$tmp/p6" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c6" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$p6_expr" 2>"$tmp/log" || true)"
h_mx="$(grep -c '\[jolt.aot\] hit-ir mx\.core' "$tmp/log" || true)"
rm -rf "$c6"
if [ "$mx2" = ":res 0 0 42 true" ] && [ "$h_mx" = 1 ] \
   && echo "$mx1" | grep -q "EXPAND-OUTER 1" \
   && ! echo "$mx2" | grep -q "EXPAND-"; then
  ok "(m) macro expansions replay from .jirc at tier-up without re-running macro side effects"
else
  bad "(m) macro tier-up re-ran: h_mx=$h_mx mx1='$mx1' mx2='$mx2'"
fi

# (n) Multi-variant coexistence: ct-state variant (PROBE) and res-ctx variant (shared lib)
# both settle to hit-ir without overwriting primary or thrashing.
mkdir -p "$tmp/p7/src/vr"
cat > "$tmp/p7/src/vr/m.clj" <<'EOF'
(ns vr.m)
(defmacro maybe-def []
  (when (= "two" (System/getenv "PROBE"))
    (list (quote def) (quote extra) 2)))
EOF
cat > "$tmp/p7/src/vr/x.clj" <<'EOF'
(ns vr.x (:require [vr.m :as m]))
(m/maybe-def)
(defn has-extra? [] (some? (ns-resolve (quote vr.x) (quote extra))))
EOF
echo '{:paths ["src"]}' > "$tmp/p7/deps.edn"
c7="$(mktemp -d)"
run_vr() {
  (cd "$tmp/p7" && PROBE="$1" JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c7" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e '(require (quote vr.x)) (println (vr.x/has-extra?))' 2>"$tmp/log") || true
}
v1="$(run_vr one)"
v2="$(run_vr two)"
v3="$(run_vr one)"; hv3="$(grep -c '\[jolt.aot\] hit-ir vr\.x' "$tmp/log" || true)"
v4="$(run_vr two)"; hv4="$(grep -c '\[jolt.aot\] hit-ir vr\.x' "$tmp/log" || true)"

mkdir -p "$tmp/shlib/src/shlib" "$tmp/shA/src-a" "$tmp/shB/src-b"
cat > "$tmp/shlib/src/shlib/core.clj" <<'EOF'
(ns shlib.core (:require [clojure.java.io :as io]))
(defmacro read-cfg [] (clojure.string/trim (slurp (io/resource "cfg.txt"))))
(defn cfg-val [] (read-cfg))
EOF
echo "alpha" > "$tmp/shA/src-a/cfg.txt"
echo "beta"  > "$tmp/shB/src-b/cfg.txt"
printf '{:paths ["src-a" "%s/shlib/src"]}\n' "$tmp" > "$tmp/shA/deps.edn"
printf '{:paths ["src-b" "%s/shlib/src"]}\n' "$tmp" > "$tmp/shB/deps.edn"
run_sh() {
  (cd "$tmp/$1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c7" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e '(require (quote shlib.core)) (println (shlib.core/cfg-val))' 2>"$tmp/log") || true
}
s1="$(run_sh shA)"
s2="$(run_sh shB)"
s3="$(run_sh shA)"; hs3="$(grep -c '\[jolt.aot\] hit-ir shlib\.core' "$tmp/log" || true)"
s4="$(run_sh shB)"; hs4="$(grep -c '\[jolt.aot\] hit-ir shlib\.core' "$tmp/log" || true)"
rm -rf "$c7"
if [ "$v1" = false ] && [ "$v2" = true ] && [ "$v3" = false ] && [ "$hv3" = 1 ] \
   && [ "$v4" = true ] && [ "$hv4" = 1 ] \
   && [ "$s1" = alpha ] && [ "$s2" = beta ] && [ "$s3" = alpha ] && [ "$hs3" = 1 ] \
   && [ "$s4" = beta ] && [ "$hs4" = 1 ]; then
  ok "(n) ct-state and res-ctx variants coexist and settle to hit-ir for both"
else
  bad "(n) variants thrashed: v=$v1/$v2/$v3($hv3)/$v4($hv4) s=$s1/$s2/$s3($hs3)/$s4($hs4)"
fi

# (o) User data maps containing :reenv / :op :fn keys round-trip untouched
mkdir -p "$tmp/p8/src/re"
cat > "$tmp/p8/src/re/core.clj" <<'EOF'
(ns re.core)
(def m1 (quote {:reenv {:jloop 1 :aot-eval 2 :x 3}}))
(def m2 (quote {:op :fn :reenv {:jloop 1 :aot-eval 2 :x 3}}))
EOF
echo '{:paths ["src"]}' > "$tmp/p8/deps.edn"
c8="$(mktemp -d)"
re_expr='(require (quote re.core)) (println (pr-str re.core/m1) "|" (pr-str re.core/m2))'
re1="$(cd "$tmp/p8" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c8" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$re_expr" 2>"$tmp/log" || true)"
re2="$(cd "$tmp/p8" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c8" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$re_expr" 2>"$tmp/log" || true)"
h_re="$(grep -c '\[jolt.aot\] hit-ir re\.core' "$tmp/log" || true)"
rm -rf "$c8"
expected_re='{:reenv {:jloop 1, :aot-eval 2, :x 3}} | {:op :fn, :reenv {:jloop 1, :aot-eval 2, :x 3}}'
if [ "$re1" = "$expected_re" ] && [ "$re2" = "$expected_re" ] && [ "$h_re" = 1 ]; then
  ok "(o) user data with :reenv keys round-trips untouched on .jirc hit"
else
  bad "(o) :reenv user data corrupted: h_re=$h_re re1='$re1' re2='$re2'"
fi

# (p) Full-key mismatch on primary .jirc is a plain miss (does not log corrupt or delete primary)
mkdir -p "$tmp/p9/src/rc"
cat > "$tmp/p9/src/rc/b.clj" <<'EOF'
(ns rc.b)
(defmacro pb [] (or (System/getenv "PROBE") "unset"))
(defn v [] (pb))
EOF
cat > "$tmp/p9/src/rc/a.clj" <<'EOF'
(ns rc.a)
(when-let [src (System/getenv "SWAP_FROM")]
  (let [dst (System/getenv "SWAP_TO")]
    (java.nio.file.Files/copy
      (.toPath (java.io.File. src))
      (.toPath (java.io.File. dst))
      (into-array java.nio.file.CopyOption [java.nio.file.StandardCopyOption/REPLACE_EXISTING]))))
(require (quote rc.b))
(defn go [] (rc.b/v))
EOF
echo '{:paths ["src"]}' > "$tmp/p9/deps.edn"
c9a="$(mktemp -d)"
c9b="$(mktemp -d)"
(cd "$tmp/p9" && PROBE=one JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c9a" JOLT_QUIET=1 "$jolt" -e '(require (quote rc.a)) (rc.a/go)' >/dev/null 2>&1) || true
(cd "$tmp/p9" && PROBE=two JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c9b" JOLT_QUIET=1 "$jolt" -e '(require (quote rc.b)) (rc.b/v)' >/dev/null 2>&1) || true
rp1="$(find "$c9a" -name '*rc.b*.jirc' | head -1)"
rp2="$(find "$c9b" -name '*rc.b*.jirc' | head -1)"
rc_out="$(cd "$tmp/p9" && PROBE=one SWAP_FROM="$rp2" SWAP_TO="$rp1" JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c9a" JOLT_DEBUG=1 JOLT_QUIET=1 \
          "$jolt" -e '(require (quote rc.a)) (println (rc.a/go))' 2>"$tmp/log" || true)"
if [ "$rc_out" = one ] && cmp -s "$rp1" "$rp2" \
   && ! grep -q "corrupt ir-cache for rc\.b" "$tmp/log"; then
  ok "(p) full-key mismatch on primary degrades to plain miss without deleting valid artifact"
else
  bad "(p) full-key mismatch deleted/corrupted primary: rc_out='$rc_out'"
fi
rm -rf "$c9a" "$c9b"

# (q) Unrealized/throwing lazy-seq in dead branch degrades to ir-fallback without failing require
mkdir -p "$tmp/p10/src/lz"
cat > "$tmp/p10/src/lz/core.clj" <<'EOF'
(ns lz.core)
(defmacro dead-lazy []
  (list (quote if) false (list (quote quote) (lazy-seq (throw (ex-info "lazy-boom" {})))) :ok))
(defn run [] (dead-lazy))
EOF
echo '{:paths ["src"]}' > "$tmp/p10/deps.edn"
c10="$(mktemp -d)"
lz_out="$(cd "$tmp/p10" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c10" JOLT_DEBUG=1 JOLT_QUIET=1 \
          "$jolt" -e '(require (quote lz.core)) (println (lz.core/run))' 2>"$tmp/log" || true)"
rm -rf "$c10"
if [ "$lz_out" = ":ok" ] && grep -q '\[jolt.aot\] ir-fallback lz\.core' "$tmp/log"; then
  ok "(q) encoding bail on unrealized lazy-seq degrades to ir-fallback without failing require"
else
  bad "(q) encoding bail failed: lz_out='$lz_out'"
fi

# (r) Decoded element counts exceeding remaining payload bytes fail cleanly before allocating
cnt_out="$(JOLT_AOT_CACHE=0 JOLT_QUIET=1 "$jolt" -e '
  (require (quote jolt.scheme))
  (println (jolt.scheme/eval-string
    "(and (not (jirc-decode-payload (u8-list->bytevector (list #xFF #xFF #xFF #xFF #x07 #x00)) 0 6))
          (not (jirc-decode-payload (u8-list->bytevector (list #x00 #xFF #xFF #xFF #xFF #x07 #x00)) 0 7))
          (not (jirc-decode-payload (u8-list->bytevector (list #x00 #x00 #xFF #xFF #xFF #xFF #x07 #x00)) 0 8)))"))' 2>"$tmp/log" || true)"
if [ "$cnt_out" = "true" ]; then
  ok "(r) oversized element counts in payload reject cleanly before vector allocation"
else
  bad "(r) oversized count check failed: cnt_out='$cnt_out'"
fi

# --- Project 10: a second .jirc hit becomes a .so ------------------------------
mkdir -p "$tmp/p10/src/up"
cat > "$tmp/p10/src/up/macros.clj" <<'EOF'
(ns up.macros)
(defmacro defadder [nm n] `(defn ~nm [x#] (let [y# (+ x# ~n)] y#)))
EOF
cat > "$tmp/p10/src/up/util.clj" <<'EOF'
(ns up.util (:require [up.macros :refer [defadder]] [clojure.string :as str]))
(defadder add3 3)
(defrecord Pt [x y])
(defprotocol Shown (show [this]))
(extend-type Pt Shown (show [p] (str "pt:" (:x p) "," (:y p))))
(def table {:k1 1 :k2 2 :k3 3 :k4 4 :k5 5 :k6 6 :k7 7 :k8 8 :k9 9 :k10 10 :k11 11})
(defn label [s] (str/upper-case (str s #"a+b")))
EOF
cat > "$tmp/p10/src/up/main.clj" <<'EOF'
(ns up.main (:require [up.util :as u]))
(println "loading up.main")
(def here *file*)
(defn run []
  (println (u/add3 39) (u/show (u/->Pt 1 2)) (keys u/table) (u/label "x")
           (reduce + (map (fn [i] (u/add3 i)) (range 5000)))))
EOF
echo '{:paths ["src"]}' > "$tmp/p10/deps.edn"
c10="$(mktemp -d)"; c10l="$(mktemp -d)"
p10_expr='(require (quote up.main)) (up.main/run)'
run_p10() {
  (unset JOLT_AOT_IR_UPGRADE
   cd "$tmp/p10" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c10" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e "$p10_expr" 2>"$tmp/log") || true
}
up_logged() { grep -c "\[jolt.aot\] $1 up\." "$tmp/log" || true; }
up_cnt() { find "$c10" -name "*.$1" | wc -l | tr -d ' '; }
# run 1 misses, run 2 is the first hit and leaves a marker, run 3 is the second
# hit and emits, run 4 comes while the .so may still be compiling and must not
# emit again, and once the worker is done run 5 hits the .so
u1="$(run_p10)"
u2="$(run_p10)"; u2_hit_ir="$(up_logged hit-ir)"; u2_emit="$(up_logged emit-ir)"
u2_marks="$(up_cnt hit)"; u2_scm="$(up_cnt scm)"
u3="$(run_p10)"; u3_hit_ir="$(up_logged hit-ir)"; u3_emit="$(up_logged emit-ir)"; u3_scm="$(up_cnt scm)"
u4="$(run_p10)"; u4_emit="$(up_logged emit-ir)"
# the worker outlives the run: wait for it to publish and clean up after itself
i=0
while [ "$i" -lt 240 ]; do
  if [ "$(up_cnt so)" = 3 ] && [ "$(up_cnt edn)" = 0 ]; then break; fi
  sleep 0.5; i=$((i+1))
done
u_so="$(up_cnt so)"
u5="$(run_p10)"; u5_hit="$(up_logged hit)"; u5_hit_ir="$(up_logged hit-ir)"; u5_emit="$(up_logged emit-ir)"
scm_of() { find "$1" -name '*.scm' | sort | while read -r f; do echo "== $(basename "$f")"; cat "$f"; done; }
# with the upgrade off a namespace stays on its .jirc and leaves no marker
c10o="$(mktemp -d)"
for _ in 1 2 3; do
  (cd "$tmp/p10" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c10o" JOLT_QUIET=1 "$jolt" -e "$p10_expr" >/dev/null 2>&1) || true
done
u_off="$(find "$c10o" -name '*.hit' -o -name '*.scm' -o -name '*.so' | wc -l | tr -d ' ')"
u_off_jirc="$(find "$c10o" -name '*.jirc' | wc -l | tr -d ' ')"
# a .scm whose compile never landed, found after the settle window, is compiled
# again and not emitted again: take the .so away and age the .scm and marker
scm_of "$c10" > "$tmp/scm.before"
find "$c10" -name '*.so' -exec rm -f {} +
find "$c10" \( -name '*.scm' -o -name '*.hit' \) -exec touch -t 202001010000 {} +
u6="$(run_p10)"; u6_emit="$(up_logged emit-ir)"; u6_again="$(up_logged recompile-ir)"
i=0
while [ "$i" -lt 240 ]; do
  if [ "$(up_cnt so)" = 3 ] && [ "$(up_cnt edn)" = 0 ]; then break; fi
  sleep 0.5; i=$((i+1))
done
u6_so="$(up_cnt so)"
u7="$(run_p10)"; u7_hit="$(up_logged hit)"
# the same project through the legacy path, publishing on its first miss
(cd "$tmp/p10" && JOLT_AOT_CACHE=1 JOLT_AOT_IR_CACHE=0 JOLT_AOT_TWO_STAGE=0 JOLT_AOT_ASYNC=0 \
   JOLT_CACHE_DIR="$c10l" JOLT_QUIET=1 "$jolt" -e "$p10_expr" >/dev/null 2>&1) || true
scm_of "$c10" > "$tmp/scm.up"; scm_of "$c10l" > "$tmp/scm.legacy"
if [ -n "$u1" ] && [ "$u1" = "$u2" ] && [ "$u1" = "$u3" ] && [ "$u1" = "$u4" ] && [ "$u1" = "$u5" ] \
   && [ "$u2_hit_ir" = 3 ] && [ "$u2_emit" = 0 ] && [ "$u2_marks" = 3 ] && [ "$u2_scm" = 0 ] \
   && [ "$u3_hit_ir" = 3 ] && [ "$u3_emit" = 3 ] && [ "$u3_scm" = 3 ] \
   && [ "$u4_emit" = 0 ] && [ "$u_so" = 3 ] \
   && [ "$u5_hit" = 3 ] && [ "$u5_hit_ir" = 0 ] && [ "$u5_emit" = 0 ] \
   && [ "$u_off" = 0 ] && [ "$u_off_jirc" = 3 ] \
   && [ "$u1" = "$u6" ] && [ "$u6_emit" = 0 ] && [ "$u6_again" = 3 ] && [ "$u6_so" = 3 ] \
   && [ "$u1" = "$u7" ] && [ "$u7_hit" = 3 ] && cmp -s "$tmp/scm.before" "$tmp/scm.up" \
   && [ -s "$tmp/scm.legacy" ] && cmp -s "$tmp/scm.up" "$tmp/scm.legacy"; then
  ok "(s) a second .jirc hit publishes the legacy path's .scm and .so once, a lost compile is started again without an emit, and the .so is hit"
else
  bad "(s) out='$u1'/'$u2'/'$u3'/'$u4'/'$u5' hit-ir2=$u2_hit_ir emit2=$u2_emit marks2=$u2_marks scm2=$u2_scm hit-ir3=$u3_hit_ir emit3=$u3_emit scm3=$u3_scm emit4=$u4_emit so=$u_so hit5=$u5_hit hit-ir5=$u5_hit_ir emit5=$u5_emit off=$u_off/$u_off_jirc emit6=$u6_emit again6=$u6_again so6=$u6_so hit7=$u7_hit scm-same=$(cmp -s "$tmp/scm.up" "$tmp/scm.legacy" && echo yes || echo no)"
  diff "$tmp/scm.up" "$tmp/scm.legacy" | head -20
fi
rm -rf "$c10" "$c10l" "$c10o"

# (t) Object identity of repeated meta-less symbols and strings preserved across
# source, .jirc replay, and upgraded .so (and upgraded .scm matches legacy)
mkdir -p "$tmp/p11/src/id"
cat > "$tmp/p11/src/id/core.clj" <<'EOF'
(ns id.core)
(defn same-sym? [] (let [a (quote foo) b (quote foo)] (identical? a b)))
(defn same-str? [] (let [a "foo" b "foo"] (identical? a b)))
(defn same-qstr? [] (let [x (quote ("foo" "foo"))] (identical? (first x) (second x))))
(defmacro dup-sym [] (let [s (quote bar)] `(let [a# '~s b# '~s] (identical? a# b#))))
(defn shared-sym? [] (dup-sym))
(defmacro dup-str [] (let [s "baz"] `(let [a# ~s b# ~s] (identical? a# b#))))
(defn shared-str? [] (dup-str))
(defn run [] [(same-sym?) (same-str?) (same-qstr?)])
EOF
echo '{:paths ["src"]}' > "$tmp/p11/deps.edn"
c11="$(mktemp -d)"; c11l="$(mktemp -d)"
p11_expr='(require (quote id.core)) (println (id.core/run) (id.core/shared-str?))'
run_p11() {
  (unset JOLT_AOT_IR_UPGRADE
   cd "$tmp/p11" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c11" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e "$p11_expr" 2>"$tmp/log") || true
}
id_logged() { grep -c "\[jolt.aot\] $1 id\." "$tmp/log" || true; }
id_cnt() { find "$c11" -name "*.$1" | wc -l | tr -d ' '; }
t1="$(run_p11)"
t2="$(run_p11)"; t2_hit_ir="$(id_logged hit-ir)"
t2b="$(run_p11)"; t2b_emit="$(id_logged emit-ir)"
i=0
while [ "$i" -lt 240 ]; do
  if [ "$(id_cnt so)" = 1 ] && [ "$(id_cnt edn)" = 0 ]; then break; fi
  sleep 0.5; i=$((i+1))
done
t3="$(cd "$tmp/p11" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c11" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e '(require (quote id.core)) (println (id.core/run) (id.core/shared-sym?))' 2>"$tmp/log" || true)"
t3_hit="$(id_logged hit)"; t3_hit_ir="$(id_logged hit-ir)"
(cd "$tmp/p11" && JOLT_AOT_CACHE=1 JOLT_AOT_IR_CACHE=0 JOLT_AOT_TWO_STAGE=0 JOLT_AOT_ASYNC=0 \
   JOLT_CACHE_DIR="$c11l" JOLT_QUIET=1 "$jolt" -e "$p11_expr" >/dev/null 2>&1) || true
scm_of "$c11" > "$tmp/id.scm.up"; scm_of "$c11l" > "$tmp/id.scm.legacy"
if [ "$t1" = "[false false false] true" ] && [ "$t2" = "[false false false] true" ] \
   && [ "$t2_hit_ir" = 1 ] && [ "$t2b" = "$t2" ] && [ "$t2b_emit" = 1 ] \
   && [ "$t3" = "[false false false] true" ] \
   && [ "$t3_hit" = 1 ] && [ "$t3_hit_ir" = 0 ] \
   && [ -s "$tmp/id.scm.legacy" ] && cmp -s "$tmp/id.scm.up" "$tmp/id.scm.legacy"; then
  ok "(t) repeated symbol/string identity and macro-spliced sharing preserved across source, .jirc, and upgraded .so"
else
  bad "(t) t1='$t1' t2='$t2' hit-ir2=$t2_hit_ir t2b='$t2b' emit2b=$t2b_emit t3='$t3' hit3=$t3_hit hit-ir3=$t3_hit_ir scm-same=$(cmp -s "$tmp/id.scm.up" "$tmp/id.scm.legacy" && echo yes || echo no)"
  diff "$tmp/id.scm.up" "$tmp/id.scm.legacy" | head -20
fi
rm -rf "$c11" "$c11l"

# (u) Refer-replacement warning survives upgrade from .jirc to .so (and upgraded
# .scm matches legacy)
mkdir -p "$tmp/p12/src/rwu"
cat > "$tmp/p12/src/rwu/core.clj" <<'EOF'
(ns rwu.core)
(defn map [x] (+ x 1))
EOF
echo '{:paths ["src"]}' > "$tmp/p12/deps.edn"
c12="$(mktemp -d)"; c12l="$(mktemp -d)"
p12_expr='(require (quote rwu.core)) (println (rwu.core/map 9))'
run_p12() {
  (unset JOLT_AOT_IR_UPGRADE
   cd "$tmp/p12" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c12" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e "$p12_expr" 2>"$tmp/log") || true
}
rwu_cnt() { find "$c12" -name "*.$1" | wc -l | tr -d ' '; }
rwu1="$(run_p12)"; rwu1_w="$(grep -c 'WARNING: map already refers' "$tmp/log" || true)"
rwu2="$(run_p12)"; rwu2_w="$(grep -c 'WARNING: map already refers' "$tmp/log" || true)"
rwu2_hi="$(grep -c '\[jolt.aot\] hit-ir rwu\.core' "$tmp/log" || true)"
rwu2b="$(run_p12)"; rwu2b_w="$(grep -c 'WARNING: map already refers' "$tmp/log" || true)"
rwu2b_e="$(grep -c '\[jolt.aot\] emit-ir rwu\.core' "$tmp/log" || true)"
i=0
while [ "$i" -lt 240 ]; do
  if [ "$(rwu_cnt so)" = 1 ] && [ "$(rwu_cnt edn)" = 0 ]; then break; fi
  sleep 0.5; i=$((i+1))
done
rwu3="$(run_p12)"; rwu3_w="$(grep -c 'WARNING: map already refers' "$tmp/log" || true)"
rwu3_h="$(grep -c '\[jolt.aot\] hit rwu\.core' "$tmp/log" || true)"
rwu3_hi="$(grep -c '\[jolt.aot\] hit-ir rwu\.core' "$tmp/log" || true)"
(cd "$tmp/p12" && JOLT_AOT_CACHE=1 JOLT_AOT_IR_CACHE=0 JOLT_AOT_TWO_STAGE=0 JOLT_AOT_ASYNC=0 \
   JOLT_CACHE_DIR="$c12l" JOLT_QUIET=1 "$jolt" -e "$p12_expr" >/dev/null 2>&1) || true
scm_of "$c12" > "$tmp/rwu.scm.up"; scm_of "$c12l" > "$tmp/rwu.scm.legacy"
if [ "$rwu1" = 10 ] && [ "$rwu2" = 10 ] && [ "$rwu3" = 10 ] \
   && [ "$rwu1_w" = 1 ] && [ "$rwu2_w" = 1 ] && [ "$rwu2_hi" = 1 ] \
   && [ "$rwu2b" = 10 ] && [ "$rwu2b_w" = 1 ] && [ "$rwu2b_e" = 1 ] \
   && [ "$rwu3_w" = 1 ] && [ "$rwu3_h" = 1 ] && [ "$rwu3_hi" = 0 ] \
   && [ -s "$tmp/rwu.scm.legacy" ] && cmp -s "$tmp/rwu.scm.up" "$tmp/rwu.scm.legacy"; then
  ok "(u) refer-replacement warning is in the published .scm and prints on the miss, both .jirc hits, and the .so hit"
else
  bad "(u) out=$rwu1/$rwu2/$rwu2b/$rwu3 warn=$rwu1_w/$rwu2_w/$rwu2b_w/$rwu3_w emit2b=$rwu2b_e hit-ir2=$rwu2_hi hit3=$rwu3_h hit-ir3=$rwu3_hi scm-same=$(cmp -s "$tmp/rwu.scm.up" "$tmp/rwu.scm.legacy" && echo yes || echo no)"
  diff "$tmp/rwu.scm.up" "$tmp/rwu.scm.legacy" | head -20
fi
rm -rf "$c12" "$c12l"

# (v) User exception during .jirc replay is not treated as cache corruption:
# .jirc stays intact, earlier top-level side effects run once, and the error
# text matches a cache-off source load.
mkdir -p "$tmp/p13/src/sx"
cat > "$tmp/p13/src/sx/core.clj" <<'EOF'
(ns sx.core)
(println "BEFORE-THROW")
(def line (or (read-line) (throw (ex-info "no input" {}))))
EOF
cat > "$tmp/p13/src/sx/expr.clj" <<'EOF'
(ns sx.expr)
(println "BEFORE-EXPR")
(when-not (read-line) (throw (ex-info "no expr input" {})))
EOF
echo '{:paths ["src"]}' > "$tmp/p13/deps.edn"
c13="$(mktemp -d)"
# Cache-off baselines (empty stdin)
sx_off_out="$(cd "$tmp/p13" && JOLT_AOT_CACHE=0 JOLT_QUIET=1 "$jolt" -e '(require (quote sx.core))' </dev/null 2>"$tmp/sx.off.err" || true)"
sxe_off_err="$(cd "$tmp/p13" && JOLT_AOT_CACHE=0 JOLT_QUIET=1 "$jolt" -e '(require (quote sx.expr))' </dev/null 2>&1 >/dev/null || true)"
# Warm both .jirc artifacts with non-empty stdin
(cd "$tmp/p13" && printf 'ok\n' | JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c13" JOLT_QUIET=1 "$jolt" -e '(require (quote sx.core))' >/dev/null 2>&1) || true
(cd "$tmp/p13" && printf 'ok\n' | JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c13" JOLT_QUIET=1 "$jolt" -e '(require (quote sx.expr))' >/dev/null 2>&1) || true
# Warm .jirc hit with empty stdin
sx_warm_out="$(cd "$tmp/p13" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c13" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e '(require (quote sx.core))' </dev/null 2>"$tmp/log" || true)"
grep -v '^\[jolt\.' "$tmp/log" > "$tmp/sx.warm.err" || true
sx_hi="$(grep -c '\[jolt.aot\] hit-ir sx\.core' "$tmp/log" || true)"
sx_corrupt="$(grep -c 'corrupt ir-cache for sx\.core' "$tmp/log" || true)"
sx_before="$(printf '%s\n' "$sx_warm_out" | grep -c '^BEFORE-THROW$' || true)"
sx_jirc="$(find "$c13" -name '*sx.core*.jirc' | wc -l | tr -d ' ')"
sxe_warm_err="$(cd "$tmp/p13" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c13" JOLT_QUIET=1 "$jolt" -e '(require (quote sx.expr))' </dev/null 2>&1 >/dev/null || true)"
sxe_jirc="$(find "$c13" -name '*sx.expr*.jirc' | wc -l | tr -d ' ')"
if [ "$sx_hi" = 1 ] && [ "$sx_corrupt" = 0 ] && [ "$sx_before" = 1 ] \
   && [ "$sx_jirc" = 1 ] && [ "$sxe_jirc" = 1 ] \
   && [ "$sx_warm_out" = "$sx_off_out" ] \
   && cmp -s "$tmp/sx.off.err" "$tmp/sx.warm.err" \
   && [ "$sxe_warm_err" = "$sxe_off_err" ]; then
  ok "(v) user throw during .jirc replay preserves artifact, runs side effects once, and matches cache-off error report"
else
  bad "(v) hi=$sx_hi corrupt=$sx_corrupt before=$sx_before jirc=$sx_jirc/$sxe_jirc out='$sx_warm_out' vs '$sx_off_out' err-same=$(cmp -s "$tmp/sx.off.err" "$tmp/sx.warm.err" && echo yes || echo no) expr-same=$([ "$sxe_warm_err" = "$sxe_off_err" ] && echo yes || echo no)"
  diff -u "$tmp/sx.off.err" "$tmp/sx.warm.err" | head -20
fi
rm -rf "$c13"

# (w) Variants differing in deps or resources (including mixed .jirc + .t0/.so
# fallback) settle to hits and keep hitting when alternating.
mkdir -p "$tmp/p14/src/dv" "$tmp/p15/src/dr" "$tmp/p16/src/dm"
cat > "$tmp/p14/src/dv/extra.clj" <<'EOF'
(ns dv.extra)
(def v 2)
EOF
cat > "$tmp/p14/src/dv/m.clj" <<'EOF'
(ns dv.m)
(defmacro maybe-req []
  (when (= "two" (System/getenv "PROBE"))
    (quote (require (quote dv.extra)))))
EOF
cat > "$tmp/p14/src/dv/x.clj" <<'EOF'
(ns dv.x (:require [dv.m :as m]))
(m/maybe-req)
(defn out [] (if-let [n (find-ns (quote dv.extra))] @(ns-resolve n (quote v)) 1))
EOF
echo '{:paths ["src"]}' > "$tmp/p14/deps.edn"
c14="$(mktemp -d)"
run_dv() {
  (cd "$tmp/p14" && PROBE="$1" JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c14" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e '(require (quote dv.x)) (println (dv.x/out))' 2>"$tmp/log") || true
}
dv1="$(run_dv one)"
dv2="$(run_dv two)"
dv3="$(run_dv two)"; h_dv3="$(grep -c '\[jolt.aot\] hit-ir dv\.x' "$tmp/log" || true)"
dv4="$(run_dv two)"; h_dv4="$(grep -c '\[jolt.aot\] hit-ir dv\.x' "$tmp/log" || true)"
dv5="$(run_dv one)"; h_dv5="$(grep -c '\[jolt.aot\] hit-ir dv\.x' "$tmp/log" || true)"
dv6="$(run_dv two)"; h_dv6="$(grep -c '\[jolt.aot\] hit-ir dv\.x' "$tmp/log" || true)"
rm -rf "$c14"

# Resource-difference variant: PROBE=two reads extra.txt at compile time
echo "res-v1" > "$tmp/p15/extra.txt"
cat > "$tmp/p15/src/dr/core.clj" <<'EOF'
(ns dr.core)
(defmacro maybe-read []
  (if (= "two" (System/getenv "PROBE"))
    (clojure.string/trim (slurp "extra.txt"))
    "one-val"))
(defn out [] (maybe-read))
EOF
echo '{:paths ["src"]}' > "$tmp/p15/deps.edn"
c15="$(mktemp -d)"
run_dr() {
  (cd "$tmp/p15" && PROBE="$1" JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c15" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e '(require (quote dr.core)) (println (dr.core/out))' 2>"$tmp/log") || true
}
dr1="$(run_dr one)"
dr2="$(run_dr two)"
dr3="$(run_dr two)"; h_dr3="$(grep -c '\[jolt.aot\] hit-ir dr\.core' "$tmp/log" || true)"
dr4="$(run_dr one)"; h_dr4="$(grep -c '\[jolt.aot\] hit-ir dr\.core' "$tmp/log" || true)"
dr5="$(run_dr two)"; h_dr5="$(grep -c '\[jolt.aot\] hit-ir dr\.core' "$tmp/log" || true)"
echo "res-v2" > "$tmp/p15/extra.txt"
dr6="$(run_dr two)"; m_dr6="$(grep -c '\[jolt.aot\] miss-ir dr\.core' "$tmp/log" || true)"
rm -rf "$c15"

# Mixed variant: PROBE=one is IR-cacheable (.jirc), PROBE=two adds dep + sorted-map (.t0/.so fallback)
cat > "$tmp/p16/src/dm/extra.clj" <<'EOF'
(ns dm.extra)
(def v 2)
EOF
cat > "$tmp/p16/src/dm/m.clj" <<'EOF'
(ns dm.m)
(defmacro maybe-req []
  (when (= "two" (System/getenv "PROBE"))
    (list (quote do)
          (quote (require (quote dm.extra)))
          (list (quote def) (quote sm) (list (quote quote) (sorted-map :b 2 :a 1))))))
EOF
cat > "$tmp/p16/src/dm/x.clj" <<'EOF'
(ns dm.x (:require [dm.m :as m]))
(m/maybe-req)
(defn out [] (if-let [n (find-ns (quote dm.extra))] @(ns-resolve n (quote v)) 1))
EOF
echo '{:paths ["src"]}' > "$tmp/p16/deps.edn"
c16="$(mktemp -d)"
run_dm() {
  (cd "$tmp/p16" && PROBE="$1" JOLT_AOT_CACHE=1 JOLT_AOT_ASYNC=0 JOLT_CACHE_DIR="$c16" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e '(require (quote dm.x)) (println (dm.x/out))' 2>"$tmp/log") || true
}
dm1="$(run_dm one)"
dm2="$(run_dm two)"
dm3="$(run_dm two)"
dm4="$(run_dm two)"; h_dm4="$(grep -c '\[jolt.aot\] hit dm\.x' "$tmp/log" || true)"
dm5="$(run_dm one)"; h_dm5="$(grep -c '\[jolt.aot\] hit-ir dm\.x' "$tmp/log" || true)"
dm6="$(run_dm two)"; h_dm6="$(grep -c '\[jolt.aot\] hit dm\.x' "$tmp/log" || true)"
rm -rf "$c16"

if [ "$dv1" = 1 ] && [ "$dv2" = 2 ] && [ "$dv3" = 2 ] && [ "$h_dv3" = 1 ] \
   && [ "$dv4" = 2 ] && [ "$h_dv4" = 1 ] && [ "$dv5" = 1 ] && [ "$h_dv5" = 1 ] \
   && [ "$dv6" = 2 ] && [ "$h_dv6" = 1 ] \
   && [ "$dr1" = one-val ] && [ "$dr2" = res-v1 ] && [ "$dr3" = res-v1 ] && [ "$h_dr3" = 1 ] \
   && [ "$dr4" = one-val ] && [ "$h_dr4" = 1 ] && [ "$dr5" = res-v1 ] && [ "$h_dr5" = 1 ] \
   && [ "$dr6" = res-v2 ] && [ "$m_dr6" = 1 ] \
   && [ "$dm1" = 1 ] && [ "$dm2" = 2 ] && [ "$dm3" = 2 ] && [ "$dm4" = 2 ] && [ "$h_dm4" = 1 ] \
   && [ "$dm5" = 1 ] && [ "$h_dm5" = 1 ] && [ "$dm6" = 2 ] && [ "$h_dm6" = 1 ]; then
  ok "(w) variants differing in deps, resources, or IR/fallback mode settle to hits and alternate without thrashing"
else
  bad "(w) dv=$dv1/$dv2/$dv3($h_dv3)/$dv4($h_dv4)/$dv5($h_dv5)/$dv6($h_dv6) dr=$dr1/$dr2/$dr3($h_dr3)/$dr4($h_dr4)/$dr5($h_dr5)/$dr6($m_dr6) dm=$dm1/$dm2/$dm3/$dm4($h_dm4)/$dm5($h_dm5)/$dm6($h_dm6)"
fi

echo "aot-ir-cache smoke: $pass passed, $fails failed"
[ "$fails" = 0 ]

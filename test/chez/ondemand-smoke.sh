#!/bin/sh
# ondemand-smoke.sh — parity and non-vacuity smoke gate for JOLT_ON_DEMAND=1.
#
# Runs every test/chez/ondemand/*.clj both plain (JOLT_ON_DEMAND
# unset) and under JOLT_ON_DEMAND=1 (both JOLT_AOT_CACHE=0),
# requiring exit 0 and byte-identical stdout, and verifies via
# jolt-ondemand-stats that on-demand actually executed (and stayed off when
# unset).
#
# Usage:
#   sh test/chez/ondemand-smoke.sh
#   JOLT_BIN=target/release/jolt sh test/chez/ondemand-smoke.sh

set -eu

root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="${JOLT_BIN:-target/release/jolt}"
if [ ! -x "$jolt" ]; then
  echo "FAIL: ondemand-smoke: binary not executable: $jolt" >&2
  exit 1
fi

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

run_jolt_file() {
  if [ -d test/chez/ondemand/src ]; then
    "$jolt" -Sdeps '{:paths ["test/chez/ondemand/src"]}' run "$1"
  else
    "$jolt" run "$1"
  fi
}

run_jolt_eval() {
  if [ -d test/chez/ondemand/src ]; then
    "$jolt" -Sdeps '{:paths ["test/chez/ondemand/src"]}' -e "$1"
  else
    "$jolt" -e "$1"
  fi
}

pass=0
fails=0
cases=0
probe_case=""

for f in test/chez/ondemand/*.clj; do
  if [ ! -f "$f" ]; then
    continue
  fi
  cases=$((cases + 1))
  if [ -z "$probe_case" ]; then
    probe_case="$f"
  fi

  plain_out="$tmp/plain.out"
  plain_err="$tmp/plain.err"
  od_out="$tmp/od.out"
  od_err="$tmp/od.err"

  plain_rc=0
  (unset JOLT_ON_DEMAND; JOLT_AOT_CACHE=0 JOLT_NO_USER_DEPS=1 run_jolt_file "$f") >"$plain_out" 2>"$plain_err" || plain_rc=$?

  od_rc=0
  (JOLT_ON_DEMAND=1 JOLT_AOT_CACHE=0 JOLT_NO_USER_DEPS=1 run_jolt_file "$f") >"$od_out" 2>"$od_err" || od_rc=$?

  if [ "$plain_rc" -ne 0 ]; then
    echo "FAIL: $f (plain exited $plain_rc)" >&2
    cat "$plain_err" >&2
    fails=$((fails + 1))
  elif [ "$od_rc" -ne 0 ]; then
    echo "FAIL: $f (on-demand exited $od_rc)" >&2
    cat "$od_err" >&2
    fails=$((fails + 1))
  elif ! cmp -s "$plain_out" "$od_out"; then
    echo "FAIL: $f (stdout differs between plain and on-demand)" >&2
    diff -u "$plain_out" "$od_out" >&2 || true
    fails=$((fails + 1))
  else
    echo "PASS: $f"
    pass=$((pass + 1))
  fi
done

if [ "$cases" -eq 0 ]; then
  echo "FAIL: ondemand-smoke: no test/chez/ondemand/*.clj cases found" >&2
  exit 1
fi

# Verify jolt-ondemand-stats stays zero when unset and records top-forms > 0
# when JOLT_ON_DEMAND=1, so the gate cannot silently pass with OD disabled.
stats_expr='(require (quote jolt.scheme)) (load-file "'"$probe_case"'") (println "OD_STATS" (jolt.scheme/eval-string "(let ((s (jolt-ondemand-stats))) (format \"~a ~a ~a ~a\" (cdr (assq (quote top-forms) s)) (cdr (assq (quote fns-created) s)) (cdr (assq (quote arities-compiled) s)) (cdr (assq (quote punts) s))))"))'

plain_stats_out="$tmp/plain-stats.out"
plain_stats_err="$tmp/plain-stats.err"
plain_stats_rc=0
(unset JOLT_ON_DEMAND; JOLT_AOT_CACHE=0 JOLT_NO_USER_DEPS=1 run_jolt_eval "$stats_expr") >"$plain_stats_out" 2>"$plain_stats_err" || plain_stats_rc=$?

if [ "$plain_stats_rc" -ne 0 ]; then
  echo "FAIL: ondemand-stats (plain exited $plain_stats_rc)" >&2
  cat "$plain_stats_err" >&2
  fails=$((fails + 1))
else
  line="$(grep '^OD_STATS ' "$plain_stats_out" | tail -n 1 | tr -d '\r' || true)"
  set -- $line
  if [ "$#" -ne 5 ] || [ "$2" != "0" ] || [ "$3" != "0" ] || [ "$4" != "0" ] || [ "$5" != "0" ]; then
    echo "FAIL: ondemand-stats (JOLT_ON_DEMAND unset): got '$line', want 'OD_STATS 0 0 0 0'" >&2
    fails=$((fails + 1))
  else
    echo "PASS: ondemand-stats (unset: top-forms=0)"
    pass=$((pass + 1))
  fi
fi

od_stats_out="$tmp/od-stats.out"
od_stats_err="$tmp/od-stats.err"
od_stats_rc=0
(JOLT_ON_DEMAND=1 JOLT_AOT_CACHE=0 JOLT_NO_USER_DEPS=1 run_jolt_eval "$stats_expr") >"$od_stats_out" 2>"$od_stats_err" || od_stats_rc=$?

if [ "$od_stats_rc" -ne 0 ]; then
  echo "FAIL: ondemand-stats (on-demand exited $od_stats_rc)" >&2
  cat "$od_stats_err" >&2
  fails=$((fails + 1))
else
  line="$(grep '^OD_STATS ' "$od_stats_out" | tail -n 1 | tr -d '\r' || true)"
  set -- $line
  if [ "$#" -ne 5 ] || ! [ "$2" -gt 0 ] 2>/dev/null; then
    echo "FAIL: ondemand-stats (JOLT_ON_DEMAND=1): got '$line', want 'OD_STATS <top-forms > 0> <fns> <arities> <punts>'" >&2
    fails=$((fails + 1))
  else
    echo "PASS: ondemand-stats (enabled: top-forms=$2 fns=$3 arities=$4 punts=$5)"
    pass=$((pass + 1))
  fi
fi

# `jolt script FILE` turns the mode (and the AOT cache off) on for its own
# process: on-demand runs with JOLT_ON_DEMAND unset, the args reach the script,
# and neither switch is left in the environment a child process inherits.
script_file="$tmp/script-cmd.clj"
cat >"$script_file" <<'CLJ'
(require 'jolt.scheme)
(defn sq [x] (* x x))
(println "SCRIPT" (pr-str *command-line-args*) (reduce + (map sq (range 10)))
         (jolt.scheme/eval-string "(cdr (assq 'top-forms (jolt-ondemand-stats)))")
         (pr-str (System/getenv "JOLT_ON_DEMAND")) (pr-str (System/getenv "JOLT_AOT_CACHE")))
CLJ
script_rc=0
script_line="$( (unset JOLT_ON_DEMAND JOLT_AOT_CACHE; JOLT_NO_USER_DEPS=1 "$jolt" script "$script_file" a b) 2>"$tmp/script.err" | grep '^SCRIPT ' | tr -d '\r')" || script_rc=$?
set -- $script_line
if [ "$script_rc" -ne 0 ] || [ "$#" -ne 7 ] || [ "$2 $3 $4" != '("a" "b") 285' ] \
   || ! [ "$5" -gt 0 ] 2>/dev/null || [ "$6 $7" != 'nil nil' ]; then
  echo "FAIL: jolt script: got '$script_line', want 'SCRIPT (\"a\" \"b\") 285 <top-forms > 0> nil nil'" >&2
  cat "$tmp/script.err" >&2
  fails=$((fails + 1))
else
  echo "PASS: jolt script (top-forms=$5, environment untouched)"
  pass=$((pass + 1))
fi

# SCI copies var metadata into large quoted maps. One Class in a macro's
# expansion used to send the entire enclosing form to the full compiler.
cat >"$tmp/class.clj" <<'CLJ'
(require 'jolt.scheme)
(defmacro tags [] (list 'quote [{:tag String} {:tag (class :k)}]))
(defn read-tags [] (tags))
(println (= (read-tags) [{:tag String} {:tag (class :k)}])
         (jolt.scheme/eval-string "(let ((reasons (cdr (assq 'punt-reasons (jolt-ondemand-stats))))) (cond ((assq 'embedded-value reasons) => cdr) (else 0)))"))
CLJ
classes="$(JOLT_NO_USER_DEPS=1 "$jolt" script "$tmp/class.clj" 2>&1)"
if [ "$classes" = "true 0" ]; then
  echo "PASS: quoted class metadata stays on demand"
  pass=$((pass+1))
else
  echo "FAIL: quoted class metadata: $classes" >&2
  fails=$((fails+1))
fi

# Parity alone cannot catch compiling a whole function just to step a
# loop counter or add the result of a macro that expands to a literal.
cat >"$tmp/counter.clj" <<'CLJ'
(require 'jolt.scheme)
(def expansions (atom 0))
(defmacro value [x] (swap! expansions inc) x)
(defn count-up [n]
  (loop [i 0 j n]
    (if (< i n) (recur (inc i) (+ j (value 2))) [i j])))
(defn count-down []
  (loop [i 3] (if (pos? i) (recur (clojure.core/dec i)) i)))
(println (count-up 5) (count-down) @expansions
         (jolt.scheme/eval-string "(let ((reasons (cdr (assq 'punt-reasons (jolt-ondemand-stats))))) (cond ((assq 'numeric-kind reasons) => cdr) (else 0)))"))
CLJ
counter="$(JOLT_NO_USER_DEPS=1 "$jolt" script "$tmp/counter.clj" 2>&1)"
if [ "$counter" = "[5 15] 0 1 0" ]; then
  echo "PASS: counter steps and macro operands stay on demand"
  pass=$((pass+1))
else
  echo "FAIL: on-demand counters and macro operands: $counter" >&2
  fails=$((fails+1))
fi

# Unambiguous StringBuilder.append, String/valueOf, and ArrayList.add stay on
# demand without resolved-method / resolved-static punts; hot-arity tier-up
# fires (arities-tiered > 0), never fails on an untaken broken branch, and
# never expands an untaken foreign macro (including in non-head position).
cat >"$tmp/fast-and-tier.clj" <<'CLJ'
(require 'jolt.scheme)
(def untaken-macro-runs (atom 0))
(defmacro untaken-side-effect
  ([] (swap! untaken-macro-runs inc) 999)
  ([x] (swap! untaken-macro-runs inc) `(+ ~x 999)))
(defn safe-append [x]
  (let [sb (StringBuilder.)
        al (java.util.ArrayList.)]
    (.append sb "<a>")
    (.append sb (or x ""))
    (.append sb (str "!"))
    (.add al (String/valueOf (or x "")))
    [(.toString sb) (count al)]))
(defn broken-untaken [flag x]
  (if flag (no-such-var-ever-xyz x) (+ x 1)))
(defn foreign-untaken [flag x]
  (let [v (if flag (untaken-side-effect) (+ x 2))] v))
(defn threaded-untaken [flag x]
  (let [v (if flag (-> x untaken-side-effect) (+ x 3))] v))
(def r1 (safe-append "ok"))
(def r2 (reduce + (for [i (range 100)] (broken-untaken false i))))
(def r3 (reduce + (for [i (range 100)] (foreign-untaken false i))))
(def r4 (reduce + (for [i (range 100)] (threaded-untaken false i))))
(def hot-r (reduce + (map (fn [x] (+ x 1)) (range 100))))
(println r1 r2 r3 r4 hot-r @untaken-macro-runs
         (jolt.scheme/eval-string "(let* ((s (jolt-ondemand-stats)) (rs (cdr (assq 'punt-reasons s)))) (format \"~a ~a\" (+ (cond ((assq 'resolved-method rs) => cdr) (else 0)) (cond ((assq 'resolved-static rs) => cdr) (else 0))) (if (> (cdr (assq 'arities-tiered s)) 0) 1 0)))"))
CLJ
fast_tier="$(JOLT_NO_USER_DEPS=1 "$jolt" script "$tmp/fast-and-tier.clj" 2>&1)"
if [ "$fast_tier" = "[<a>ok! 1] 5050 5150 5250 5050 0 0 1" ]; then
  echo "PASS: safe host calls stay on demand and tier-up fires safely"
  pass=$((pass+1))
else
  echo "FAIL: safe host calls / tier-up: $fast_tier" >&2
  fails=$((fails+1))
fi

# Constant collections (vector, nested vector, map, set, quoted list, macro
# expansion, lazy branch, >20 constants, outer capture) preserve object
# identity across tier-up AND actually tier up (zero const-coll /
# const-coll-unmatched refusals); punted branches/catches with constants
# refuse cleanly with punted-const while preserving identity.
cat >"$tmp/const-tier-stats.clj" <<'CLJ'
(require 'jolt.scheme)
(defmacro c-mac [x] `(cond (= ~x 0) [:m0 0] :else [:m1 1]))
(defn c-vec [] [:a 1])
(defn c-nested [] [:a [:b 2]])
(defn c-map [] {:k :v})
(defn c-set [] #{:a :b})
(defn c-qlist [] '(1 2))
(defn c-macro [x] (c-mac x))
(defn c-branch [f] (if f [:t 1] [:u 2]))
(defn c-cap [k] (fn [x] [[:cap 1] (+ k x)]))
(defn c-25 [i]
  (let [c0  [:v 0]  c1  [:v 1]  c2  [:v 2]  c3  [:v 3]  c4  [:v 4]
        c5  [:v 5]  c6  [:v 6]  c7  [:v 7]  c8  [:v 8]  c9  [:v 9]
        c10 [:v 10] c11 [:v 11] c12 [:v 12] c13 [:v 13] c14 [:v 14]
        c15 [:v 15] c16 [:v 16] c17 [:v 17] c18 [:v 18] c19 [:v 19]
        c20 [:v 20] c21 [:v 21] c22 [:v 22] c23 [:v 23] c24 [:v 24]]
    (nth [c0 c1 c2 c3 c4 c5 c6 c7 c8 c9
          c10 c11 c12 c13 c14 c15 c16 c17 c18 c19
          c20 c21 c22 c23 c24] i)))
(defn id-ok [f]
  (let [a (f)]
    (dotimes [_ 80] (f))
    (identical? a (f))))
(let [ok1 (and (id-ok c-vec) (id-ok c-nested) (id-ok c-map) (id-ok c-set) (id-ok c-qlist))
      m0 (c-macro 0) _ (dotimes [_ 80] (c-macro 0)) ok2 (identical? m0 (c-macro 0))
      b0 (c-branch true) _ (dotimes [_ 80] (c-branch true)) ok3 (identical? b0 (c-branch true))
      cf (c-cap 5) [cv0 _] (cf 1) _ (dotimes [i 80] (cf i)) [cv1 _] (cf 2) ok4 (identical? cv0 cv1)
      v0 (c-25 0) v24 (c-25 24) _ (dotimes [i 80] (c-25 (mod i 25)))
      ok5 (and (identical? v0 (c-25 0)) (identical? v24 (c-25 24)))]
  (println ok1 ok2 ok3 ok4 ok5
           (jolt.scheme/eval-string
             "(let* ((s (jolt-ondemand-stats))
                     (rs (cdr (assq 'tier-refuse-reasons s)))
                     (ref (lambda (k) (cond ((assq k rs) => cdr) (else 0)))))
                (format \"~a ~a ~a\"
                        (if (>= (cdr (assq 'arities-tiered s)) 9) 1 0)
                        (ref 'const-coll)
                        (ref 'const-coll-unmatched)))")))
CLJ
const_tier_stats="$(JOLT_NO_USER_DEPS=1 "$jolt" script "$tmp/const-tier-stats.clj" 2>&1)"
if [ "$const_tier_stats" = "true true true true true 1 0 0" ]; then
  echo "PASS: constant collections preserve identity and tier up without refusal"
  pass=$((pass+1))
else
  echo "FAIL: constant collection tier-up stats: $const_tier_stats" >&2
  fails=$((fails+1))
fi

cat >"$tmp/punted-const-stats.clj" <<'CLJ'
(require 'jolt.scheme)
(defn pb [flag x]
  (if flag (do (let [^long y x] y) [:pb 1]) x))
(defn pc [x]
  (try (throw (ex-info "e" {}))
       (catch Exception _ (let [^long y x] y) [:pc 1])))
(let [a (pb true 1) _ (dotimes [i 80] (pb true i)) ok1 (identical? a (pb true 2))
      c (pc 1) _ (dotimes [i 80] (pc i)) ok2 (identical? c (pc 2))]
  (println ok1 ok2
           (jolt.scheme/eval-string
             "(let* ((s (jolt-ondemand-stats))
                     (rs (cdr (assq 'tier-refuse-reasons s))))
                (cond ((assq 'punted-const rs) => cdr) (else 0)))")))
CLJ
punted_const_stats="$(JOLT_NO_USER_DEPS=1 "$jolt" script "$tmp/punted-const-stats.clj" 2>&1)"
if [ "$punted_const_stats" = "true true 2" ]; then
  echo "PASS: punted branch/catch constants refuse tier-up cleanly with punted-const"
  pass=$((pass+1))
else
  echo "FAIL: punted branch/catch const stats: $punted_const_stats" >&2
  fails=$((fails+1))
fi

# Why a hot arity stays on demand, by reason; an ordinary one does not.
cat >"$tmp/refuse.clj" <<'CLJ'
(require 'jolt.scheme)
(defmacro five [] 5)
(defn names [x] (second x))
(names [1 2])
(defn second [_] :mine)
(defn ltv [] (jolt.host/load-time-value (Object.)))
(defn branch [c x] (let [r (if c (let [^long y x] (+ y (five))) 0)] r))
(defn plain [x] (if (odd? x) (inc x) x))
(dotimes [i 200] (names [1 2]) (ltv) (branch true i) (plain i))
(println (jolt.scheme/eval-string "(let* ((s (jolt-ondemand-stats)) (rs (cdr (assq 'tier-refuse-reasons s))) (n (lambda (k) (cond ((assq k rs) => cdr) (else 0))))) (format \"~a ~a ~a ~a ~a\" (n 'names-changed) (n 'load-time-value) (n 'punted-macro) (cdr (assq 'tier-failed s)) (cdr (assq 'arities-tiered s))))"))
CLJ
refuse="$(JOLT_NO_USER_DEPS=1 "$jolt" script "$tmp/refuse.clj" 2>/dev/null)"
if [ "$refuse" = "1 1 1 0 1" ]; then
  echo "PASS: tier-up is refused where it would show, and only there"
  pass=$((pass+1))
else
  echo "FAIL: tier-up refusals: got '$refuse', want '1 1 1 0 1'" >&2
  fails=$((fails+1))
fi

# An interrupt that reaches a fiber while it tiers an arity up waits for the
# compile: taken for a compile that failed, it was lost.
{
  echo "(require '[jolt.fibers :as fb] 'jolt.scheme)"
  i=1
  while [ $i -le 60 ]; do
    echo "(defn f$i [x] (let [y (+ x 1)] (if (even? y) (let [a (* y 2) b (+ a 1)] (+ a b)) (cond (> y 50) (let [q (- y 1) r (* q 2)] (+ r q)) :else y))))"
    i=$((i+1))
  done
  cat <<'CLJ'
(def fs (mapv #(deref (resolve (symbol (str "f" %)))) (range 1 61)))
(defn work [] (reduce (fn [a f] (reduce (fn [a i] (+ a (f i))) a (range 100))) 0 fs))
(def fibs (mapv (fn [_] (fb/spawn (fn [] (try (work) (work) (catch InterruptedException _ nil))))) (range 40)))
(doseq [f fibs] (Thread/sleep 1) (fb/interrupt! f (InterruptedException. "stop")))
(doseq [f fibs] (try (fb/join f) (catch InterruptedException _ nil)))
(work)
(println (jolt.scheme/eval-string "(let ((s (jolt-ondemand-stats))) (format \"~a ~a\" (cdr (assq 'tier-failed s)) (if (> (cdr (assq 'arities-tiered s)) 0) 1 0)))"))
CLJ
} >"$tmp/interrupt.clj"
interrupted="$(JOLT_NO_USER_DEPS=1 "$jolt" script "$tmp/interrupt.clj" 2>&1)"
if [ "$interrupted" = "0 1" ]; then
  echo "PASS: a fiber interrupt does not fail a tier-up"
  pass=$((pass+1))
else
  echo "FAIL: fiber interrupt during tier-up: got '$interrupted', want '0 1'" >&2
  fails=$((fails+1))
fi

# On-demand keeps the AOT cache off, even with JOLT_AOT_CACHE=1: a load the cache
# captures compiles eagerly, so a macro redefined before a fn's first call would
# answer 2 on the first run and 1 once cached. Three runs of unchanged source must
# agree and write no namespace artifact. The plain runs after them show that the
# same project does fill the cache, so the empty-cache check is not vacuous.
proj="$tmp/cacheproj"
mkdir -p "$proj/src"
echo '{:paths ["src"]}' >"$proj/deps.edn"
cat >"$proj/src/odcache.clj" <<'CLJ'
(ns odcache)
(defmacro version [] 1)
(defn answer [] (version))
(defmacro version [] 2)
(defn -main [& _] (println (answer)))
CLJ
case "$jolt" in /*) jolt_abs="$jolt" ;; *) jolt_abs="$root/$jolt" ;; esac
run_cacheproj() {
  (cd "$proj" && JOLT_NO_USER_DEPS=1 JOLT_AOT_CACHE=1 \
    JOLT_CACHE_DIR="$tmp/aot" "$jolt_abs" run -m odcache) 2>>"$tmp/cacheproj.err" | tr -d '\r'
}
cached_artifacts() { find "$tmp/aot" -name 'odcache*' 2>/dev/null | wc -l | tr -d ' '; }
od_runs="$(export JOLT_ON_DEMAND=1; for _ in 1 2 3; do run_cacheproj; done | tr '\n' ' ')"
od_artifacts="$(cached_artifacts)"
plain_runs="$(unset JOLT_ON_DEMAND; for _ in 1 2 3; do run_cacheproj; done | tr '\n' ' ')"
plain_artifacts="$(cached_artifacts)"
if [ "$od_runs" != '2 2 2 ' ] || [ "$od_artifacts" -ne 0 ] \
   || [ "$plain_runs" != '1 1 1 ' ] || [ "$plain_artifacts" -eq 0 ]; then
  echo "FAIL: on-demand with the AOT cache: got '$od_runs' ($od_artifacts cached), plain '$plain_runs' ($plain_artifacts cached); want '2 2 2 ' (0), '1 1 1 ' (> 0)" >&2
  cat "$tmp/cacheproj.err" >&2
  fails=$((fails + 1))
else
  echo "PASS: on-demand keeps the AOT cache off (3 runs agree)"
  pass=$((pass + 1))
fi

echo "ondemand-smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

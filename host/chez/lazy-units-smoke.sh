#!/bin/sh
# The seed's lazy units load on first use (#2196, ns.ss register-lazy-ns-unit!).
#
# compiler-back:
# The jolt binary inlines only the front of the compiler image (the analyzer and
# what Tier-0 calls) and carries the rest -- the passes and the emitter -- as the
# embedded fasl "lazy:compiler-back" (build.ss bld-emit-image-split!), loaded by
# compile-eval.ss jolt-ensure-compiler-back! when something first compiles.
# Against target/release/jolt:
#   (a) an eval-only run never loads it, and says so
#   (b) a tier-up loads it and the compiled fn answers
#   (c) a direct-linked eval loads it and answers
#   (d) require / find-ns of one of its namespaces loads it
#   (e) eight threads compiling at once all get it, loaded once
#   (f) a profile switch made before the load reaches the emitter
#   (f2) a qualified var of a back namespace resolves without a require
#
# prelude-tools: clojure.pprint, clojure.repl and clojure.main, out of the
# prelude (build.ss bld-emit-seed-split!)
#   (g) a run that uses none of them loads no unit at all
#   (h) a require, and a qualified call with no require, both load it
#   (i) the doc attaches that moved with it still land on its vars
#   (j) loaded from inside another namespace, it interns nothing there
#
# interp.ss (Tier-0), a lazy host file the CLI declares (cli.ss), loaded by
# compile-eval.ss ce-tier0-ensure! at the first form a run evaluates
#   (k) an -e run loads it
#   (l) a project run whose code all comes from the AOT cache never does, and a
#       cold one (a cache miss compiles) answers the same

root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="${JOLT_BIN:-target/release/jolt}"
case "$jolt" in /*) jolt_abs="$jolt" ;; *) jolt_abs="$root/$jolt" ;; esac
fails=0
pass=0

if [ ! -x "$jolt" ]; then
  echo "FAIL: $jolt not built — run 'make jolt-release' first" >&2
  exit 1
fi

check() {
  name="$1"; want="$2"; got="$3"
  if [ "$got" = "$want" ]; then
    echo "PASS: $name"; pass=$((pass+1))
  else
    echo "FAIL: $name"
    echo "  want: $want"
    echo "  got:  $got"
    fails=$((fails+1))
  fi
}

loads() {
  # how many times the unit $2 (default compiler-back) loaded in a run of EXPR
  JOLT_DEBUG_LAZY_UNITS=1 "$jolt" -e "$1" 2>&1 >/dev/null | grep -c "loading lazy unit ${2:-compiler-back}" || true
}

# (a) eval only: defs, a closure, a loop, a map, printing
expr_a='(defn f [x] (* x 2)) (let [g (fn [y] (+ y 1))] (loop [i 0 acc 0] (if (< i 10) (recur (inc i) (+ acc (g (f i)))) (println acc (jolt.host/compiler-back-loaded?)))))'
check "(a) an eval-only run leaves the back unloaded" "100 false" "$("$jolt" -e "$expr_a" 2>&1)"
check "(a) and never loads it" "0" "$(loads "$expr_a")"

# (b) a hot loop tiers up, which compiles
expr_b='(defn h [n] (loop [i 0 s 0] (if (< i n) (recur (inc i) (+ s i)) s))) (dotimes [_ 50] (h 100000)) (println (h 1000) (jolt.host/compiler-back-loaded?))'
check "(b) a tier-up loads the back and the compiled fn answers" "499500 true" "$("$jolt" -e "$expr_b" 2>&1)"

# (c) a direct-linked eval always compiles
expr_c='(binding [*compiler-options* {:direct-linking true}] (eval (quote (defn dl [x] (+ x 40))))) (println (dl 2) (jolt.host/compiler-back-loaded?))'
check "(c) a direct-linked eval loads the back and answers" "42 true" "$("$jolt" -e "$expr_c" 2>&1)"

# (d) the back's namespaces are there to ask for
expr_d='(println (some? (find-ns (quote jolt.passes.inline))) (jolt.host/compiler-back-loaded?))'
check "(d) find-ns of a back namespace loads it" "true true" "$("$jolt" -e "$expr_d" 2>&1)"
expr_d2='(require (quote jolt.backend-scheme)) (println (fn? @(resolve (quote jolt.backend-scheme/emit-top-form))))'
check "(d) require of a back namespace loads it" "true" "$("$jolt" -e "$expr_d2" 2>&1)"
# the binary embeds jolt-core's source: a require must not compile a second
# copy of a back namespace over the image's, and its alias must resolve
expr_d3='(require (quote [jolt.backend-scheme.hoist :as h])) (println (var? (var h/*const-pool*)) (contains? (loaded-libs) (quote jolt.backend-scheme.hoist)))'
check "(d) require of a back namespace and its alias work" "true true" "$("$jolt" -e "$expr_d3" 2>&1)"
check "(d) and compile no source for it" "0" "$(JOLT_TRACE_LOAD=1 "$jolt" -e "$expr_d3" 2>&1 | grep -c 'Loading jolt.backend-scheme' || true)"

# (e) concurrent first compiles
expr_e='(let [fs (mapv (fn [i] (future (binding [*compiler-options* {:direct-linking true}] ((eval (list (quote fn) [] (list (quote +) i 100))))))) (range 8))] (println (mapv deref fs)) (shutdown-agents))'
check "(e) eight threads compiling at once all answer" "[100 101 102 103 104 105 106 107]" "$("$jolt" -e "$expr_e" 2>&1)"
check "(e) and the back loads once" "1" "$(loads "$expr_e")"

# (f) trace frames set while the back is pending (the launcher turns tracing
# on at start) reach the emitter: a compiled fn's error names its frame
expr_f='(binding [*compiler-options* {:direct-linking true}] (eval (quote (defn boom [] (throw (ex-info "x" {})))))) (try (boom) (catch Exception e (println (boolean (some #(re-find #"boom" (str %)) (.getStackTrace e))))))'
check "(f) the trace setting queued before the load reaches the emitter" "true" "$("$jolt" -e "$expr_f" 2>&1)"

# (f2) a qualified var of a back namespace, named with no require, resolves
expr_f2='(println (fn? jolt.backend-scheme/emit-top-form))'
check "(f2) a qualified back var with no require loads the back" "true" "$("$jolt" -e "$expr_f2" 2>&1)"

# (g) no unit at all for a plain run
check "(g) an eval-only run loads no lazy unit" "0" "$(JOLT_DEBUG_LAZY_UNITS=1 "$jolt" -e "$expr_a" 2>&1 >/dev/null | grep -c 'loading lazy unit' || true)"

# (h) both ways in
expr_h='(require (quote clojure.pprint)) (clojure.pprint/pprint {:a [1 2]})'
check "(h) a require of clojure.pprint loads it" "{:a [1 2]}" "$("$jolt" -e "$expr_h" 2>&1)"
expr_h2='(clojure.pprint/pprint {:b 2}) (println (clojure.repl/demunge "a_b"))'
check "(h) a qualified call with no require loads it" "{:b 2}
a-b" "$("$jolt" -e "$expr_h2" 2>&1)"
check "(h) once" "1" "$(loads "$expr_h2" prelude-tools)"

# (i) docs
expr_i='(println (:doc (meta (resolve (quote clojure.pprint/*print-base*)))))'
check "(i) the moved doc attaches reach the unit's vars" "The base to use for printing integers and rationals." "$("$jolt" -e "$expr_i" 2>&1)"

# (j) the unit's forms run in the namespace they were part of the boot in
expr_j='(ns zz.user) (clojure.pprint/pprint 1) (println (count (ns-interns (quote zz.user))) (str *ns*))'
check "(j) loading from another namespace interns nothing there" "1
0 zz.user" "$("$jolt" -e "$expr_j" 2>&1)"

# (k) / (l): interp.ss's status, read without evaluating a Clojure form
t0_status='(jolt.scheme/eval-string "(format \"~a\" (cdr (assoc \"host/chez/interp.ss\" (lazy-shims-status))))")'
check "(k) an -e run loads interp.ss" "loaded" "$("$jolt" -e "(require (quote jolt.scheme)) (println $t0_status)" 2>&1)"
proj="$(mktemp -d "${TMPDIR:-/tmp}/jolt-lazy-units.XXXXXX")"
mkdir -p "$proj/src/lzu"
printf '{:paths ["src"]}\n' > "$proj/deps.edn"
printf '(ns lzu.core (:require [jolt.scheme]))\n(defn -main [& _] (println (reduce + (range 10)) %s))\n' "$t0_status" > "$proj/src/lzu/core.clj"
# JOLT_AOT_TWO_STAGE=0: the first miss publishes, so the second run is a hit
check "(l) a cold project run (a cache miss) answers" "45" "$(cd "$proj" && JOLT_AOT_TWO_STAGE=0 "$jolt_abs" run -m lzu.core 2>&1 | cut -d' ' -f1)"
check "(l) a warm one, all from the AOT cache, never does" "45 pending" "$(cd "$proj" && JOLT_AOT_TWO_STAGE=0 "$jolt_abs" run -m lzu.core 2>&1)"
rm -rf "$proj"

echo "lazy-units smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

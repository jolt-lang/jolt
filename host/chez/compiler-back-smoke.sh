#!/bin/sh
# The compiler's back half loads on first compile (#2196).
#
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
#   (g) a qualified var of a back namespace resolves without a require
#   (h) all-ns lists the back's namespaces before it loads, and their vars load it

root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="${JOLT_BIN:-target/release/jolt}"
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
  # how many times the back half loaded in a run of EXPR
  JOLT_DEBUG_COMPILER_BACK=1 "$jolt" -e "$1" 2>&1 >/dev/null | grep -c 'loading the compiler back half' || true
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

# (g) a qualified var of a back namespace, named with no require, resolves
expr_g='(println (fn? jolt.backend-scheme/emit-top-form))'
check "(g) a qualified back var with no require loads the back" "true" "$("$jolt" -e "$expr_g" 2>&1)"

# (h) all-ns answers the same before the first compile as after it, without
# loading the back; reading a listed namespace's vars loads it
expr_h='(println (contains? (set (map ns-name (all-ns))) (quote jolt.passes.inline)) (jolt.host/compiler-back-loaded?))'
check "(h) all-ns lists a back namespace without loading it" "true false" "$("$jolt" -e "$expr_h" 2>&1)"
expr_h2='(let [n (first (filter #(= (quote jolt.passes.inline) (ns-name %)) (all-ns)))] (println (pos? (count (ns-publics n))) (jolt.host/compiler-back-loaded?)))'
check "(h) ns-publics of a listed back namespace loads it" "true true" "$("$jolt" -e "$expr_h2" 2>&1)"

echo "compiler-back smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

#!/bin/sh
# The seed's lazy units load on first use (#2196, ns.ss register-lazy-ns-unit!).
#
# The compiler lives in the boot image. clojure.pprint, clojure.repl and
# clojure.main load together from the embedded prelude-tools fasl.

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
  JOLT_DEBUG_LAZY_UNITS=1 "$jolt" -e "$1" 2>&1 >/dev/null | grep -c 'loading lazy unit prelude-tools' || true
}

# (b) strict evaluation compiles from the first form
expr_b='(defn h [n] (loop [i 0 s 0] (if (< i n) (recur (inc i) (+ s i)) s))) (dotimes [_ 50] (h 100000)) (println (h 1000))'
check "(b) strict evaluation runs the compiled fn" "499500" "$("$jolt" -e "$expr_b" 2>&1)"

# (c) a direct-linked eval always compiles
expr_c='(binding [*compiler-options* {:direct-linking true}] (eval (quote (defn dl [x] (+ x 40))))) (println (dl 2))'
check "(c) a direct-linked eval answers" "42" "$("$jolt" -e "$expr_c" 2>&1)"

# (d) the compiler namespaces are available without recompilation
expr_d='(println (some? (find-ns (quote jolt.passes.inline))))'
check "(d) find-ns sees a compiler namespace" "true" "$("$jolt" -e "$expr_d" 2>&1)"
expr_d2='(require (quote jolt.backend-scheme)) (println (fn? @(resolve (quote jolt.backend-scheme/emit-top-form))))'
check "(d) require sees the compiler" "true" "$("$jolt" -e "$expr_d2" 2>&1)"
# the binary embeds jolt-core's source: a require must not compile a second
# copy of a compiler namespace over the image's, and its alias must resolve
expr_d3='(require (quote [jolt.backend-scheme.hoist :as h])) (println (var? (var h/*const-pool*)) (contains? (loaded-libs) (quote jolt.backend-scheme.hoist)))'
check "(d) require of a compiler namespace and its alias work" "true true" "$("$jolt" -e "$expr_d3" 2>&1)"
check "(d) and compile no source for it" "0" "$(JOLT_TRACE_LOAD=1 "$jolt" -e "$expr_d3" 2>&1 | grep -c 'Loading jolt.backend-scheme' || true)"

# (e) concurrent compiles from a script
expr_e='(let [fs (mapv (fn [i] (future (binding [*compiler-options* {:direct-linking true}] ((eval (list (quote fn) [] (list (quote +) i 100))))))) (range 8))] (println (mapv deref fs)) (shutdown-agents))'
check "(e) eight threads compiling at once all answer" "[100 101 102 103 104 105 106 107]" "$(JOLT_ON_DEMAND=1 "$jolt" -e "$expr_e" 2>&1)"
# (f) a compiled function's error names its frame
expr_f='(binding [*compiler-options* {:direct-linking true}] (eval (quote (defn boom [] (throw (ex-info "x" {})))))) (try (boom) (catch Exception e (println (boolean (some #(re-find #"boom" (str %)) (.getStackTrace e))))))'
check "(f) the trace setting reaches the emitter" "true" "$("$jolt" -e "$expr_f" 2>&1)"

# (f2) a qualified var of a compiler namespace, named with no require, resolves
expr_f2='(println (fn? jolt.backend-scheme/emit-top-form))'
check "(f2) a qualified compiler var resolves without a require" "true" "$("$jolt" -e "$expr_f2" 2>&1)"

# (g) neither a plain script nor strict evaluation needs the prelude tools
expr_g='(defn f [x] (* x 2)) (println (f 50))'
check "(g) an on-demand run loads no lazy unit" "0" "$(JOLT_ON_DEMAND=1 loads "$expr_g")"
check "(g) strict evaluation loads no lazy unit" "0" "$(loads "$expr_g")"

# (h) both ways in
expr_h='(require (quote clojure.pprint)) (clojure.pprint/pprint {:a [1 2]})'
check "(h) a require of clojure.pprint loads it" "{:a [1 2]}" "$("$jolt" -e "$expr_h" 2>&1)"
expr_h2='(clojure.pprint/pprint {:b 2}) (println (clojure.repl/demunge "a_b"))'
check "(h) a qualified call with no require loads it" "{:b 2}
a-b" "$("$jolt" -e "$expr_h2" 2>&1)"
check "(h) once" "1" "$(loads "$expr_h2")"

# (i) docs
expr_i='(println (:doc (meta (resolve (quote clojure.pprint/*print-base*)))))'
check "(i) the moved doc attaches reach the unit's vars" "The base to use for printing integers and rationals." "$("$jolt" -e "$expr_i" 2>&1)"

# (j) the unit's forms run in the namespace they were part of the boot in
expr_j='(ns zz.user) (clojure.pprint/pprint 1) (println (count (ns-interns (quote zz.user))) (str *ns*))'
check "(j) loading from another namespace interns nothing there" "1
0 zz.user" "$("$jolt" -e "$expr_j" 2>&1)"

# (k) all-ns answers the same before a unit loads as after it, without loading
# it; reading a listed namespace's vars loads it
expr_k='(println (contains? (set (map ns-name (all-ns))) (quote clojure.pprint)))'
check "(k) all-ns lists clojure.pprint" "true" "$("$jolt" -e "$expr_k" 2>&1)"
check "(k) and loads no unit" "0" "$(loads "$expr_k")"
expr_k2='(let [n (first (filter #(= (quote clojure.pprint) (ns-name %)) (all-ns)))] (println (pos? (count (ns-publics n)))))'
check "(k) ns-publics of a listed namespace loads it" "true" "$("$jolt" -e "$expr_k2" 2>&1)"
expr_k3='(println (contains? (ns-publics (quote clojure.pprint)) (quote pprint)))'
check "(k) ns-publics of clojure.pprint with no require loads it" "true" "$("$jolt" -e "$expr_k3" 2>&1)"

echo "lazy-units smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

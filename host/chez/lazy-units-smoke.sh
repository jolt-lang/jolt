#!/bin/sh
# The seed's lazy units load on first use (#2196, ns.ss register-lazy-ns-unit!).
#
# Both the prelude tools (clojure.pprint, clojure.repl, clojure.main -> unit
# "prelude-tools") and the full compiler image (seed/image.ss -> unit
# "compiler") load on demand from embedded fasls in the jolt binary.

root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="${JOLT_BIN:-target/release/jolt}"
tmp_dir="$(mktemp -d)"
trap 'rm -rf "$tmp_dir"' EXIT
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

loads_unit() {
  unit="$1"; expr="$2"
  JOLT_DEBUG_LAZY_UNITS=1 "$jolt" -e "$expr" 2>&1 >/dev/null | grep -c "loading lazy unit $unit" || true
}

loads() {
  loads_unit prelude-tools "$1"
}

# (a) --version loads no lazy units at all
ver_dbg="$(JOLT_DEBUG_LAZY_UNITS=1 "$jolt" --version 2>&1 >/dev/null)"
check "(a) --version loads no prelude-tools unit" "0" "$(printf '%s\n' "$ver_dbg" | grep -c 'loading lazy unit prelude-tools' || true)"
check "(a) --version loads no compiler unit" "0" "$(printf '%s\n' "$ver_dbg" | grep -c 'loading lazy unit compiler' || true)"

# (a2) JOLT_ON_DEMAND=1 script with defn + calls below tier threshold loads 0 lazy units
expr_od='(defn add1 [x] (+ x 1)) (println (add1 41) (jolt.host/compiler-loaded?))'
od_err="$tmp_dir/od.err"
od_out="$(JOLT_ON_DEMAND=1 JOLT_DEBUG_LAZY_UNITS=1 "$jolt" -e "$expr_od" 2>"$od_err")"
check "(a2) on-demand defn below tier threshold answers and keeps compiler unloaded" "42 false" "$od_out"
check "(a2) on-demand loads no prelude-tools unit" "0" "$(grep -c 'loading lazy unit prelude-tools' "$od_err" || true)"
check "(a2) on-demand loads no compiler unit" "0" "$(grep -c 'loading lazy unit compiler' "$od_err" || true)"

# (a3) jolt script hot-arity tier-up (70 calls, past explicit threshold 64) loads compiler once
cat >"$tmp_dir/hot.clj" <<'CLJ'
(defn bump [x] (+ x 1))
(dotimes [_ 70] (bump 1))
(println (bump 41) (jolt.host/compiler-loaded?))
CLJ
hot_err="$tmp_dir/hot.err"
hot_out="$(JOLT_NO_USER_DEPS=1 JOLT_OD_TIER_THRESHOLD=64 JOLT_DEBUG_LAZY_UNITS=1 "$jolt" script "$tmp_dir/hot.clj" 2>"$hot_err")"
check "(a3) jolt script hot-arity tier-up answers and loads compiler" "42 true" "$hot_out"
check "(a3) hot-arity tier-up loads compiler once" "1" "$(grep -c 'loading lazy unit compiler' "$hot_err" || true)"

# (a4) warm AOT cache jolt run loads 0 compiler units on the 2nd run
mkdir -p "$tmp_dir/src" "$tmp_dir/cache"
cat >"$tmp_dir/src/warm_mod.clj" <<'CLJ'
(ns warm-mod)
(defn greet [x] (+ x 10))
(defn -main [] (println (greet 32) (jolt.host/compiler-loaded?)))
CLJ
run1_out="$(JOLT_NO_USER_DEPS=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$tmp_dir/cache" "$jolt" -Sdeps "{:paths [\"$tmp_dir/src\"]}" run -m warm-mod 2>/dev/null)"
check "(a4) cold AOT cache jolt run answers" "42 true" "$run1_out"
warm_err="$tmp_dir/warm.err"
run2_out="$(JOLT_NO_USER_DEPS=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$tmp_dir/cache" JOLT_DEBUG_LAZY_UNITS=1 "$jolt" -Sdeps "{:paths [\"$tmp_dir/src\"]}" run -m warm-mod 2>"$warm_err")"
check "(a4) warm AOT cache jolt run answers without loading compiler" "42 false" "$run2_out"
check "(a4) warm AOT cache jolt run loads 0 compiler units" "0" "$(grep -c 'loading lazy unit compiler' "$warm_err" || true)"

# (b) strict evaluation compiles from the first form (loads compiler once)
expr_b='(defn h [n] (loop [i 0 s 0] (if (< i n) (recur (inc i) (+ s i)) s))) (dotimes [_ 50] (h 100000)) (println (h 1000))'
check "(b) strict evaluation runs the compiled fn" "499500" "$("$jolt" -e "$expr_b" 2>&1)"
check "(b) strict evaluation loads compiler once" "1" "$(loads_unit compiler "$expr_b")"

# (c) a direct-linked eval always compiles (loads compiler once)
expr_c='(binding [*compiler-options* {:direct-linking true}] (eval (quote (defn dl [x] (+ x 40))))) (println (dl 2))'
check "(c) a direct-linked eval answers" "42" "$("$jolt" -e "$expr_c" 2>&1)"
check "(c) direct-linked eval under on-demand loads compiler once" "1" "$(JOLT_ON_DEMAND=1 loads_unit compiler "$expr_c")"

# (d) the compiler namespaces are available without recompilation
expr_d='(println (some? (find-ns (quote jolt.passes.inline))))'
check "(d) find-ns sees a compiler namespace" "true" "$("$jolt" -e "$expr_d" 2>&1)"
check "(d) find-ns under on-demand loads compiler once" "1" "$(JOLT_ON_DEMAND=1 loads_unit compiler "$expr_d")"
expr_d2='(require (quote jolt.backend-scheme)) (println (fn? @(resolve (quote jolt.backend-scheme/emit-top-form))))'
check "(d) require sees the compiler" "true" "$("$jolt" -e "$expr_d2" 2>&1)"
check "(d) require under on-demand loads compiler once" "1" "$(JOLT_ON_DEMAND=1 loads_unit compiler "$expr_d2")"
# the binary embeds jolt-core's source: a require must not compile a second
# copy of a compiler namespace over the image's, and its alias must resolve
expr_d3='(require (quote [jolt.backend-scheme.hoist :as h])) (println (var? (var h/*const-pool*)) (contains? (loaded-libs) (quote jolt.backend-scheme.hoist)))'
check "(d) require of a compiler namespace and its alias work" "true true" "$("$jolt" -e "$expr_d3" 2>&1)"
check "(d) and compile no source for it" "0" "$(JOLT_TRACE_LOAD=1 "$jolt" -e "$expr_d3" 2>&1 | grep -c 'Loading jolt.backend-scheme' || true)"

# (e) concurrent compiles from a script load compiler once and all answer
expr_e='(let [fs (mapv (fn [i] (future (binding [*compiler-options* {:direct-linking true}] ((eval (list (quote fn) [] (list (quote +) i 100))))))) (range 8))] (println (mapv deref fs)) (shutdown-agents))'
e_err="$tmp_dir/e.err"
e_out="$(JOLT_ON_DEMAND=1 JOLT_DEBUG_LAZY_UNITS=1 "$jolt" -e "$expr_e" 2>"$e_err")"
check "(e) eight threads compiling at once all answer" "[100 101 102 103 104 105 106 107]" "$e_out"
check "(e) eight concurrent threads load compiler once" "1" "$(grep -c 'loading lazy unit compiler' "$e_err" || true)"

# (f) a compiled function's error names its frame
expr_f='(binding [*compiler-options* {:direct-linking true}] (eval (quote (defn boom [] (throw (ex-info "x" {})))))) (try (boom) (catch Exception e (println (boolean (some #(re-find #"boom" (str %)) (.getStackTrace e))))))'
check "(f) the trace setting reaches the emitter" "true" "$("$jolt" -e "$expr_f" 2>&1)"

# (f2) a qualified var of a compiler namespace, named with no require, resolves
expr_f2='(println (fn? jolt.backend-scheme/emit-top-form))'
check "(f2) a qualified compiler var resolves without a require" "true" "$("$jolt" -e "$expr_f2" 2>&1)"
check "(f2) qualified compiler var under on-demand loads compiler once" "1" "$(JOLT_ON_DEMAND=1 loads_unit compiler "$expr_f2")"

# (g) neither a plain script nor strict evaluation needs the prelude tools
expr_g='(defn f [x] (* x 2)) (println (f 50))'
check "(g) an on-demand run loads no prelude-tools unit" "0" "$(JOLT_ON_DEMAND=1 loads "$expr_g")"
check "(g) an on-demand run loads no compiler unit" "0" "$(JOLT_ON_DEMAND=1 loads_unit compiler "$expr_g")"
check "(g) strict evaluation loads no prelude-tools unit" "0" "$(loads "$expr_g")"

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
check "(k) and loads no prelude-tools unit" "0" "$(loads "$expr_k")"
expr_k2='(let [n (first (filter #(= (quote clojure.pprint) (ns-name %)) (all-ns)))] (println (pos? (count (ns-publics n)))))'
check "(k) ns-publics of a listed namespace loads it" "true" "$("$jolt" -e "$expr_k2" 2>&1)"
expr_k3='(println (contains? (ns-publics (quote clojure.pprint)) (quote pprint)))'
check "(k) ns-publics of clojure.pprint with no require loads it" "true" "$("$jolt" -e "$expr_k3" 2>&1)"

# (l) fibers runtime hooks bound once (M1 regression check after dedup)
expr_l='(println (jolt.host/scheme-eval-string "(and (eq? jolt-slice-stack-param dyn-binding-stack) (eq? jolt-slice-ns-param chez-current-ns-param) (eq? jolt-slice-txn-param *txn*) (eq? jolt-finally-marker jolt-finally-in) (eq? jolt-interrupt-owner-wake jolt-fiber-iwait-wake!))"))'
check "(l) fibers runtime hooks are bound to real definitions" "true" "$("$jolt" -e "$expr_l" 2>&1)"
expr_l2='(def ^:dynamic *x* :root) (let [res (atom []) fs (mapv (fn [i] (Thread/startVirtualThread (fn [] (binding [*x* i] (Thread/sleep 2) (swap! res conj (= *x* i)))))) (range 20))] (doseq [t fs] (.join t)) (println (frequencies @res)))'
check "(l) virtual threads preserve dynamic bindings across sleep" "{true 20}" "$("$jolt" -e "$expr_l2" 2>&1)"

# (m) od-static-op-specs matches jolt.op-registry (S4 parity check)
expr_m='(require (quote jolt.op-registry))
(let [cvp @(resolve (quote jolt.op-registry/core-value-procs))
      nops @(resolve (quote jolt.op-registry/native-ops))
      oari @(resolve (quote jolt.op-registry/op-arity))
      fops @(resolve (quote jolt.op-registry/fixed-arity-ops))
      cmp1 @(resolve (quote jolt.op-registry/cmp1-ops))
      check-one (jolt.host/scheme-eval-string
        "(lambda (nm nsym vsym ar-seq fa-seq c1?)
           (let ((row (assoc nm od-static-op-specs)))
             (if (not row)
                 (list '\''missing nm)
                 (let* ((call-s (symbol->string (cadr row)))
                        (val-sym (caddr row))
                        (inline-only? (cadddr row))
                        (want-val (and (not inline-only?) (symbol->string (or val-sym (cadr row)))))
                        (ap (od-arity-spec->pred (list-ref row 4)))
                        (got-ar (if ap (filter ap '\''(0 1 2 3 4 5 6 7 8)) '\''()))
                        (want-ar (if (jolt-nil? ar-seq) '\''() (seq->list ar-seq)))
                        (got-fa (list-sort (lambda (a b) (< (car a) (car b)))
                                  (map (lambda (p) (cons (car p) (symbol->string (cdr p))))
                                       (list-ref row 5))))
                        (want-fa (if (jolt-nil? fa-seq)
                                     '\''()
                                     (map (lambda (p) (let ((xs (seq->list p))) (cons (car xs) (cadr xs))))
                                          (seq->list fa-seq))))
                        (want-n (if (jolt-nil? nsym) #f nsym))
                        (want-v (if (jolt-nil? vsym) #f vsym))
                        (got-c1 (and (list-ref row 6) #t)))
                   (cond
                     ((and want-n (not (string=? call-s want-n))) (list '\''native nm call-s want-n))
                     ((not (equal? want-val want-v)) (list '\''value nm want-val want-v))
                     ((not (equal? got-ar want-ar)) (list '\''arity nm got-ar want-ar))
                     ((not (equal? got-fa want-fa)) (list '\''fixed nm got-fa want-fa))
                     ((not (eq? got-c1 (and c1? #t))) (list '\''cmp1 nm got-c1 c1?))
                     (else jolt-nil))))))")
      spec-names (jolt.host/scheme-eval-string "(list->cseq (map car od-static-op-specs))")
      all-names (sort (into (set (keys nops)) (keys cvp)))
      all-set (set all-names)
      diffs (keep (fn [nm]
                    (let [nv (get nops nm)
                          vv (get cvp nm)
                          ap (get oari nm)
                          ar (when ap (seq (filter #(ap %) (range 0 9))))
                          fa (seq (for [[k v] (sort (get fops nm))] [k (str v)]))
                          c1 (contains? cmp1 nv)]
                      (check-one nm (when nv (str nv)) (when vv (str vv)) ar fa c1)))
                  all-names)
      extras (remove all-set spec-names)]
  (println (cond
             (< (count all-names) 100) (str "TOO_FEW:" (count all-names))
             (seq diffs) (pr-str diffs)
             (seq extras) (str "EXTRA:" (pr-str extras))
             :else "OK")))'
check "(m) od-static-op-specs matches jolt.op-registry" "OK" "$(JOLT_ON_DEMAND=1 "$jolt" -e "$expr_m" 2>&1)"

echo "lazy-units smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

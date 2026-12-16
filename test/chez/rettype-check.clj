;; The return-type claims the compiler trusts, checked against the runtime.
;; Loaded form by form by test/chez/rettype-test.ss.
;;
;; The types pass and the checker read hand-written tables: an op-registry
;; :num-result? op types its call :num, a :bool? op answers a boolean, a
;; :num-args? op rejects a non-number, a :dbl-contagion? op answers a flonum
;; over a flonum operand, and lattice's vector-/str-/string-ns-ret-fns type
;; their calls :vec/:str. Conditional keyword results are checked against the
;; runtime below. A wrong entry is a silent miscompile: (nil? (+ x))
;; folded to false, though (+ nil) is nil. So, after Baker's Nimble inferencer
;; (§6.4), each claim is tested the way it was meant: run the actual function on
;; representative values of every lattice class, at every arity the registry
;; admits, and require each call that RETURNS to answer inside its claim. A call
;; that throws satisfies every claim (the inference only types values that exist).

(ns rettype-check
  (:require [jolt.op-registry :as reg]
            [clojure.math]
            [jolt.passes.types.lattice :as lat]
            [jolt.passes.types.check :as chk]))

(def num-reps
  [0 1 -1 2 7 -7 1.5 -0.5 0.0 -0.0 ##NaN ##Inf ##-Inf 1/2 -3/4 (bigint 5)
   9223372036854775807 -9223372036854775808 1152921504606846975 1152921504606846976
   100000000000000000000N 1.5M (float 2.5)])
(def other-reps [nil true false "s" "" :k 'sym \a [1 2] '(1) {:a 1} #{1} (range 3) (Object.)])
(def reps (into num-reps other-reps))

(defn tuples [vals n]
  (if (zero? n) [[]] (for [t (tuples vals (dec n)) v vals] (conj t v))))

;; arity 3 runs over the numbers only: every claim on a 3-arg call is numeric,
;; and the full product is 37^3 calls an op
(defn arg-tuples [n] (tuples (if (< n 3) reps num-reps) n))

(defn call [f args]
  (try {:ok (apply f args)} (catch Throwable _ {:threw true})))

;; The one known exception to a :num-args? claim, and the JVM's own: min/max
;; answer a NaN operand without comparing the other, so (min ##NaN "s") and
;; (min nil ##NaN) are ##NaN there too. The checker only rejects a PROVEN
;; non-number, and a NaN beside one is no program anybody writes, so the flag stays.
(defn nan-minmax? [op args]
  (and (contains? #{"min" "max"} op)
       (some (fn [a] (and (double? a) (not (== a a)))) args)))

(defn spec-problems
  "[claim op args result] for every call of `f` that returns outside a claim
  `spec` makes. Arity 1 of an arg1-identity op answers its argument, so the
  number claims start at arity 2 there."
  [op f spec]
  (for [n (filter (or (:arity spec) (constantly true)) [0 1 2 3])
        args (arg-tuples n)
        :let [r (call f args) v (:ok r)
              id1? (and (= n 1) (:arg1-identity? spec))]
        :when (contains? r :ok)
        claim [:num-result :bool :num-args :dbl-contagion :arg1-identity]
        :when (case claim
                :num-result (and (:num-result? spec) (not id1?) (not (number? v)))
                :bool (and (:bool? spec) (not (boolean? v)))
                :num-args (and (:num-args? spec) (not id1?) (some (complement number?) args)
                               (not (nan-minmax? op args)))
                :dbl-contagion (and (:dbl-contagion? spec) (seq args) (every? number? args)
                                    (some double? args) (not (some decimal? args))
                                    (not (double? v)))
                :arg1-identity (and id1? (not (identical? v (nth args 0)))
                                    ;; a number is answered as itself, but a
                                    ;; boxed copy is no identity failure
                                    (not (and (number? v) (= v (nth args 0))))))]
    [claim op args v]))

(defn core-fn [ns-name nm]
  (let [v (resolve (symbol ns-name nm))] (when v (let [f @v] (when (fn? f) f)))))

(defn registry-problems [registry]
  (mapcat (fn [[op spec]] (when-let [f (core-fn "clojure.core" op)] (spec-problems op f spec)))
          registry))

(defn set-problems [claim pred ns-name names]
  (for [nm names
        :let [f (core-fn ns-name nm)] :when f
        n [0 1 2 3]
        args (tuples (if (< n 3) reps [1 "s" :k [1]]) n)
        :let [r (call f args)]
        :when (and (contains? r :ok) (not (pred (:ok r))))]
    [claim (str ns-name "/" nm) args (:ok r)]))

(def keyword-ret-cases
  [[["one"] keyword?]
   [[""] keyword?]
   [[:already] keyword?]
   [[nil] nil?]
   [[nil "one"] keyword?]
   [["ns" "one"] keyword?]])

(defn keyword-ret-problems []
  (for [[args pred] keyword-ret-cases
        :let [r (call keyword args)]
        :when (or (not (contains? r :ok)) (not (pred (:ok r))))]
    [:keyword-ret args r]))

(defrecord Rec [a])

;; --- the checker's error domains -----------------------------------------------
;; jolt.passes.types.check fails the COMPILE of a call whose argument is proven
;; to be in an op's error domain, so each domain has to be exact on the throwing
;; side: every value of every rejected class, at every position and arity, must
;; make the call throw. A rejected call that returns is a compile error on a
;; program that runs. One representative per lattice class each rule names:
;; not-number? is :str :kw :phm struct vec (which also covers seqs) set;
;; not-seqable? is :num :kw; not-callable? is :num :str.
(def not-number-reps ["s" "" :k {:a 1} (->Rec 1) [1 2] '(1) (range 3) #{1}])
(def not-seqable-reps [0 -7 1.5 ##NaN 1/2 (bigint 5) 1.5M :k])
(def not-callable-reps [0 1.5 1/2 "s" ""])
;; the other arguments of a num-op call: numbers, and never NaN, which lets
;; min/max answer without comparing (the checker warns there instead)
(def num-fill [1 -2 2.5])

(defn returned [f args]
  (let [r (call f args)] (when (contains? r :ok) [args (:ok r)])))

(defn num-domain-problems []
  (for [op (sort reg/num-arg-ops)
        :let [f (core-fn "clojure.core" op) spec (get reg/op-registry op)] :when f
        n (filter (or (:arity spec) (constantly true)) [1 2 3])
        :when (not (and (= n 1) (:arg1-identity? spec)))
        i (range n) bad not-number-reps fill num-fill
        :let [args (assoc (vec (repeat n fill)) i bad) r (returned f args)] :when r]
    [:num-domain op (nth r 0) (nth r 1)]))

(defn seq-domain-problems []
  (for [op (sort chk/seq-ops) :let [f (core-fn "clojure.core" op)] :when f
        bad not-seqable-reps
        :let [args (if (= op "nth") [bad 0] [bad]) r (returned f args)] :when r]
    [:seq-domain op (nth r 0) (nth r 1)]))

(defn call-domain-problems []
  (for [v not-callable-reps n [0 1 2]
        :let [r (call (fn [] (apply v (repeat n 1))) [])] :when (contains? r :ok)]
    [:call-domain (pr-str v) n (:ok r)]))

(defn domain-problems []
  (concat (num-domain-problems) (seq-domain-problems) (call-domain-problems)))

;; --- calls typed :double from what the JVM would call ------------------------
;; jolt.passes.numeric types a java.lang.Math call :double when the signature
;; table resolves it to a double-returning overload (the analyzer's
;; :jvm-prim-ret), and a var call :double when every
;; arglist carries ^double (clojure.math's, host-contract.ss hc-cell-num-ret). A
;; guard checks the answer before an fl op takes it, so a shim that answered an
;; exact number would cost a conversion, but it would be wrong on its own: the
;; value is a double on the JVM. Each must answer a flonum for every number.
(defn math-static-fn [member n]
  (eval (list 'fn (vec (take n '[a b])) (cons (symbol "Math" member) (take n '[a b])))))

;; small ratios too: a series a shim sums for a small argument stays exact over
;; an exact one
(def dbl-reps (into num-reps [1/3 -1/4]))

(defn dbl-ret-problems [label f n]
  (for [args (tuples dbl-reps n)
        :let [r (call f args)]
        :when (and (contains? r :ok) (not (double? (:ok r))))]
    [:dbl-ret label args (:ok r)]))

(defn double-arglists? [v]
  (let [al (:arglists (meta v))]
    (and (seq al) (every? (fn [a] (= 'double (:tag (meta a)))) al))))

(defn dbl-ret-var-problems [ns-name]
  (for [[s v] (sort-by key (ns-publics (symbol ns-name)))
        :when (and (double-arglists? v) (fn? @v))
        arglist (:arglists (meta v))
        p (dbl-ret-problems (str ns-name "/" s) @v (count arglist))]
    p))

;; java.lang.Math members whose every overload returns a double, as name -> the
;; method's arity: whatever the argument, the call types :double.
(def math-dbl-ret
  {"sqrt" 1 "cbrt" 1 "pow" 2 "hypot" 2 "exp" 1 "expm1" 1 "log" 1 "log10" 1
   "log1p" 1 "sin" 1 "cos" 1 "tan" 1 "asin" 1 "acos" 1 "atan" 1 "atan2" 2
   "sinh" 1 "cosh" 1 "tanh" 1 "floor" 1 "ceil" 1 "rint" 1 "toRadians" 1
   "toDegrees" 1 "IEEEremainder" 2 "random" 0})

(defn dbl-ret-all-problems []
  (concat (mapcat (fn [[m n]] (dbl-ret-problems (str "Math/" m) (math-static-fn m n) n))
                  (sort-by key math-dbl-ret))
          (dbl-ret-var-problems "clojure.math")))

(defn all-problems []
  (concat (domain-problems)
          (dbl-ret-all-problems)
          (registry-problems reg/op-registry)
          (set-problems :vec-ret vector? "clojure.core" lat/vector-ret-fns)
          (set-problems :str-ret string? "clojure.core" lat/str-ret-fns)
          (set-problems :str-ret string? "clojure.string" lat/string-ns-ret-fns)
          (keyword-ret-problems)))

(defn summary
  "One line per [claim op]: the count and the first offending call."
  [problems]
  (map (fn [[k g]] (str k " x" (count g) ", e.g. " (pr-str (nth (first g) 2))
                        " => " (pr-str (nth (first g) 3))))
       (group-by (fn [p] [(nth p 0) (nth p 1)]) problems)))

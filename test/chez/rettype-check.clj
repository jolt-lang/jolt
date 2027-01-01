;; What the compiler claims of a call, checked against the runtime.
;; Loaded form by form by test/chez/rettype-test.ss.
;;
;; The types pass and the checker read hand-written tables: a signature
;; (jolt.passes.types.signatures) says which kinds of value a fn takes and what it
;; answers, an op-registry :num-result? op types its call :num, a :num-args? op
;; rejects a non-number, a :dbl-contagion? op answers a flonum over a flonum
;; operand. A wrong entry is a silent miscompile, as when (nil? (+ x)) folded to
;; false though (+ nil) is nil, or a compile error on a program that runs. So, after
;; Baker's Nimble inferencer (§6.4), each claim is tested the way it was meant: run
;; the actual function on representative values of every kind, and require each call
;; that RETURNS to answer inside its claim. A call that throws satisfies every claim
;; (the inference only types values that exist).

(ns rettype-check
  (:require [jolt.op-registry :as reg]
            [clojure.math]
            [clojure.set]
            [clojure.string]
            [jolt.passes.types :as types]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :as lat]
            [jolt.passes.types.signatures :as sigs]))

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

;; --- every signature, on values of every kind ------------------------------------
;; A call is built as the IR of (f x0 x1 …), with a scalar argument as the literal it
;; would be and any other as a local of the value's own type, and typed and checked as
;; a program's would be. When the call answers, its value has to be of the inferred
;; type, and the checker may not have said that it throws.

(defrecord Rec [a])
(deftype Plain [a])
;; every interface a core fn asks for, short of being a collection
(deftype Rich [v]
  clojure.lang.IDeref (deref [_] v)
  clojure.lang.Counted (count [_] 1)
  clojure.lang.Seqable (seq [_] (list v))
  clojure.lang.ILookup (valAt [_ k] v) (valAt [_ k d] v)
  clojure.lang.IFn (invoke [_] v) (invoke [_ a] v) (invoke [_ a b] v) (applyTo [_ xs] v)
  clojure.lang.Named (getName [_] "n") (getNamespace [_] "ns")
  clojure.lang.IObj (meta [_] nil) (withMeta [this m] this)
  java.lang.Iterable (iterator [_] (.iterator ^Iterable [v]))
  java.lang.Comparable (compareTo [_ o] 0)
  Object (toString [_] "rich"))
(deftype VecType [v]
  clojure.lang.IPersistentVector
  (length [_] 1) (assocN [this i x] this) (cons [this x] this)
  (assoc [this k x] this) (containsKey [_ k] true) (entryAt [_ k] nil)
  (count [_] 1) (empty [this] this) (equiv [this o] (identical? this o)) (seq [_] (list v))
  (valAt [_ k] v) (valAt [_ k d] v) (peek [_] v) (pop [this] this)
  (nth [_ i] v) (nth [_ i d] v) (rseq [_] (list v))
  clojure.lang.IFn (invoke [_ a] v))
(deftype MapType [v]
  clojure.lang.IPersistentMap
  (assoc [this k x] this) (assocEx [this k x] this) (without [this k] nil)
  (containsKey [_ k] true) (entryAt [_ k] nil) (count [_] 1) (cons [this x] nil)
  (empty [this] this) (equiv [this o] (identical? this o)) (seq [_] (list (first {:a v})))
  (valAt [_ k] v) (valAt [_ k d] v) (iterator [_] (.iterator ^Iterable {:a v})))
;; editable collections and transients whose methods answer nil, or a V of their
;; choice, as the interfaces they implement let them
(deftype Editable [v]
  clojure.lang.IEditableCollection (asTransient [_] v))
(deftype TransVec [v]
  clojure.lang.ITransientVector
  (conj [_ x] nil) (assoc [_ k x] nil) (assocN [_ i x] nil) (pop [_] nil) (persistent [_] v)
  (count [_] 1) (valAt [_ k] nil) (valAt [_ k d] d) (nth [_ i] v) (nth [_ i d] v))
(deftype TransMap [v]
  clojure.lang.ITransientMap
  (conj [_ x] nil) (assoc [_ k x] nil) (without [_ k] nil) (persistent [_] v)
  (count [_] 1) (valAt [_ k] nil) (valAt [_ k d] d))
(def a-var 1)

;; [kind, a fn making a value of it]: a fn may change the one it is handed
(def makers
  (for [[kind fs] {:nil [(fn [] nil)] :false [(fn [] false)] :true [(fn [] true)]
                   :double [(fn [] 1.5) (fn [] 0.0) (fn [] ##NaN)]
                   :number [(fn [] 0) (fn [] 1) (fn [] 1/2) (fn [] 1.5M) (fn [] (float 1.5))]
                   :char [(fn [] \a)]
                   :string [(fn [] "") (fn [] "ab") (fn [] "12")]
                   :keyword [(fn [] :a)] :symbol [(fn [] 'a) (fn [] 'n/a)]
                   :vector [(fn [] []) (fn [] [1 2]) (fn [] [[:a 2]]) (fn [] ["a" nil]) (fn [] (first {:a 1}))]
                   :seq [(fn [] ()) (fn [] '(1 2)) (fn [] (map inc [1 2])) (fn [] '([:a 2])) (fn [] (seq [1 2]))]
                   :map [(fn [] {}) (fn [] {:a 1}) (fn [] {"a" nil 1 2}) (fn [] (sorted-map 1 2))]
                   :set [(fn [] #{}) (fn [] #{1 :a}) (fn [] (sorted-set 1))]
                   :fn [(fn [] str) (fn [] (fn [& xs] (last xs))) (fn [] inc)]
                   :record [(fn [] (->Rec 1))]
                   :object [(fn [] (->Plain 1)) (fn [] (->Rich 1)) (fn [] (->VecType 1)) (fn [] (->MapType 1))
                            (fn [] (->Editable nil)) (fn [] (->TransVec nil)) (fn [] (->TransVec '(1)))
                            (fn [] (->TransMap nil))
                            (fn [] (atom 1)) (fn [] (volatile! 1)) (fn [] #'a-var) (fn [] (delay 1))
                            (fn [] #"a") (fn [] (doto (re-matcher #"a" "a") re-find))
                            (fn [] (transient [])) (fn [] (transient {:a 1})) (fn [] (transient #{1}))
                            (fn [] (object-array 1)) (fn [] (java.util.ArrayList. [1]))
                            (fn [] (java.util.HashMap. {:a 1})) (fn [] (reduced 1)) (fn [] String)
                            (fn [] (java.util.concurrent.atomic.AtomicLong. 1))
                            (fn [] (StringBuilder. "ab")) (fn [] (Object.))]}
        f fs]
    [kind f]))

(defn user-type? [v] (or (instance? Rich v) (instance? VecType v) (instance? MapType v)))
(defn kind-of [v]
  (cond (nil? v) :nil (false? v) :false (true? v) :true (double? v) :double (number? v) :number
        (char? v) :char (string? v) :string (keyword? v) :keyword (symbol? v) :symbol
        (record? v) :record (user-type? v) :object
        (vector? v) :vector (seq? v) :seq (map? v) :map (set? v) :set (fn? v) :fn :else :object))

(declare type-of)
(defn- joined [vs] (reduce lat/join :throws (map type-of vs)))
(defn literal? [v] (or (nil? v) (boolean? v) (number? v) (char? v) (string? v) (keyword? v)))
(defn type-of
  "The type inference has for a literal of V, or for a value it knows as exactly."
  [v]
  (case (kind-of v)
    :nil :nil :double :double :number :num :string :str :keyword :kw
    :vector (lat/mk-vec (joined v)) :seq (lat/mk-seq (joined v)) :set (lat/mk-set (joined v))
    :map (if (and (every? literal? (keys v)) (not (sorted? v))) (lat/mk-map (update-vals v type-of)) lat/map-t)
    :record {:struct {:a :any} :shape [:a] :type "rettype-check.Rec"}
    (lat/from-kinds (k/mask (kind-of v)))))

(defn- keyword-keys [m] (filter keyword? (keys m)))
(defn fits?
  "Is V a value of type T? A seq may have no end, so only its first items are asked,
  and a map only for its keywords, the keys inference reads."
  [v t]
  (cond
    (= :any t) true
    (lat/bottom? t) false
    (not (k/overlap? (k/mask (kind-of v)) (lat/kinds-of t))) false
    (nil? v) true
    (lat/nilable? t) (fits? v (lat/strip-nilable t))
    (lat/vec-type? t) (every? (fn [x] (fits? x (lat/velem t))) (take 4 v))
    (lat/set-type? t) (every? (fn [x] (fits? x (lat/selem t))) v)
    (lat/struct-type? t) (let [fs (lat/sfields t)]
                           (and (every? (fn [f] (fits? (get v f) (get fs f))) (keyword-keys fs))
                                (or (not (:closed t)) (every? (fn [f] (contains? fs f)) (keyword-keys v)))))
    :else true))

(defn- arg-node [i v]
  (if (literal? v) {:op :const :val v} {:op :local :name (str "x" i)}))
(def ^:private unit (types/new-unit))
(defn claim
  "What the compiler says of a call of CALLEE, an IR node, with ARGS: [type, the levels
  of its diagnostics]."
  [callee args]
  (let [diags (atom [])
        tenv (into {} (map-indexed (fn [i v] [(str "x" i) (type-of v)])) args)
        node {:op :invoke :fn callee :args (vec (map-indexed arg-node args))}
        [t] (types/infer-body unit node tenv {:checking? true :diags diags})]
    [t (mapv :level @diags)]))

(defn- nan? [v] (and (double? v) (not (== v v))))
(defn call-problem
  "[claim op args result] when a call of F that answers is not what the compiler says
  of CALLEE called so, or nil. A NaN lets min and max answer, which the checker says."
  [label f callee args]
  (let [shown (pr-str args) r (call f args)]
    (when (contains? r :ok)
      (let [[t levels] (claim callee args)
            ;; reading a lazy answer may throw, and then it has no item of the wrong type
            fit (call fits? [(:ok r) t])]
        (cond (seq (if (some nan? args) (remove #{:warn} levels) levels)) [:rejects label shown (:ok r)]
              (false? (:ok fit)) [(str "type " (pr-str t)) label shown (:ok r)])))))

;; Calls of three arguments and more that answer. Each is run with every value in each
;; of its positions.
(def seed-calls
  {"assoc" [[{:a 1} :b "s"] [nil :a 1] [[1] 0 nil] [{"a" 1} "a" :k] [{:a 1} :b 2 :c 3]]
   "assoc-in" [[{:a 1} [:b] 2] [nil [:a :b] 1] [{:a {:b 1}} [:a :b] "s"]]
   "update" [[{:a 1} :a str] [{:a 1} :b vector] [nil :a list] [[1] 0 str] [{:a 1} :a + 1]]
   "update-in" [[{:a {:b 1}} [:a :b] str] [nil [:a] vector] [{:a 1} [:a] + 1]]
   "reduce" [[+ 0 [1 2]] [conj [] '(1)] [str nil {}]]
   "reduce-kv" [[(fn [a k v] v) 0 {:a 1}] [(fn [a k v] k) nil [1]] [(fn [a k v] a) :i nil]]
   "transduce" [[(map inc) + [1 2]] [(map inc) conj #{} nil]]
   "into" [[[] (map inc) [1 2]] [nil (map inc) nil]]
   "sort-by" [[identity < [2 1]]] "zipmap" [[[:a] [1]]] "subvec" [[[1 2] 0 1] [[1 2 3] 1 2]]
   "nth" [[[1 2] 5 :d] [nil 0 1] ["ab" 0 nil]] "get" [[{:a 1} :b 2] [nil :a 1]]
   "subs" [["abc" 1 2] ["ab" 0 1]] "aset" [[(object-array 1) 0 1]]
   "assoc!" [[(transient {}) :a 1]] "pop!" [[(transient [1])]] "tree-seq" [[vector? seq [1 [2]]]]
   "compare-and-set!" [[(atom 1) 1 2]] "swap!" [[(atom 1) + 1 2]] "swap-vals!" [[(atom 1) + 1]]
   "max-key" [[- 1 2]] "min-key" [[- 1 2]] "apply" [[+ 1 [2]] [str 1 2 nil]]
   "mapv" [[+ [1] [2]] [vector nil [2]]] "map" [[+ [1] [2]]] "mapcat" [[list [1] [2]]]
   "filterv" [[odd? [1 2]]] "every?" [[odd? [1]]] "conj" [[[1] 2 3] [{:a 1} [:b 1] nil]]
   "dissoc" [[{:a 1 :b 2} :a :b] [nil :a :b]] "disj" [[#{1 2} 1 2]]
   "merge" [[{:a 1} {:a "s"} {:b 2}] [nil nil {:a 1}]] "partition" [[2 1 [1 2 3]] [2 1 nil [1 2]]]
   "partition-all" [[2 1 [1 2 3]]] "range" [[0 3 1]] "concat" [[[1] nil "a"]] "interleave" [[[1] [2] [3]]]
   "list*" [[1 2 [3]]] "juxt" [[inc dec str]] "comp" [[inc dec str]] "partial" [[+ 1 2]]
   "completing" [[+ -]] "not=" [[1 1 1]] "distinct?" [[1 2 3]] "keyword" [["n" "a"]]
   "vary-meta" [['a assoc :b 1]] "alter-meta!" [[(atom 1) assoc :b 1]] "add-watch" [[(atom 1) :k list]]
   "re-pattern" [["a"]] "trampoline" [[+ 1 2]] "iterate" [[inc 1]] "cons" [[1 nil]]
   "bit-and" [[1 2 3]] "+" [[1 2 3]] "<" [[1 2 3] [2 1 3]] "min" [[1 2 3]] "sorted-map-by" [[compare 1 2]]
   "sorted-set-by" [[compare 1 2]] "hash-map" [[:a 1 :b 2]] "sorted-map" [[1 2 3 4]] "array-map" [[:a 1]]
   "clojure.string/replace" [["ab" "a" "b"] ["ab" #"a" "b"] ["ab" \a \b]]
   "clojure.string/replace-first" [["ab" "a" "b"] ["ab" #"a" "b"]]
   "clojure.string/split" [["a b" #" " 1]] "clojure.string/join" [["," [1 2]]]
   "clojure.string/index-of" [["ab" "b" 0]] "clojure.string/last-index-of" [["ab" "b" 2]]
   "clojure.string/starts-with?" [["ab" "a"]] "clojure.string/ends-with?" [["ab" "a"]]
   "clojure.string/includes?" [["ab" "a"]] "clojure.string/escape" [["ab" {\a "b"}]]
   "clojure.set/union" [[#{1} #{2} #{3}]] "clojure.set/intersection" [[#{1} #{1} #{1}]]
   "clojure.set/difference" [[#{1} #{2} #{3}]] "clojure.set/rename-keys" [[{:a 1} {:a :b}]]})

;; one tuple of makers for each call: a value of a seed is handed on as it is, but for
;; the ones a call changes
(defn- same-maker [v]
  (cond (instance? clojure.lang.Atom v) (fn [] (atom 1))
        (= (class v) (class (object-array 0))) (fn [] (object-array 1))
        (= (class v) (class (transient {}))) (fn [] (transient {}))
        (= (class v) (class (transient [1]))) (fn [] (transient [1]))
        :else (fn [] v)))
(defn- neighbours [args]
  (let [ms (mapv same-maker args)]
    (cons ms (for [i (range (count ms)) [_ m] makers] (assoc ms i m)))))
;; what a fn of two arguments wants beside the one that may be wrong
(def ^:private partners
  [(fn [] nil) (fn [] 1) (fn [] :a) (fn [] "ab") (fn [] str) (fn [] [1 2]) (fn [] '(1 2)) (fn [] {:a 1})
   (fn [] #{1}) (fn [] ##NaN) (fn [] (->Rich 1)) (fn [] (atom 1)) (fn [] #"a") (fn [] (transient {:a 1}))
   (fn [] (transient #{1})) (fn [] (object-array 1))])
(defn- takes? [f n]
  (try (apply f (repeat n nil)) true
       (catch clojure.lang.ArityException _ false)
       (catch Throwable _ true)))
(defn- maker-tuples [op f]
  (let [ms (map second makers)]
    (concat (when (takes? f 0) [[]])
            (when (takes? f 1) (map vector ms))
            (when (takes? f 2) (concat (for [a ms b partners] [a b]) (for [a partners b ms] [a b])))
            (mapcat neighbours (get seed-calls op)))))

(defn signature-problems
  "Every call of the fn NM of NS-NAME that the compiler is wrong about."
  [ns-name nm]
  (when-let [f (core-fn ns-name nm)]
    (let [op (if (= "clojure.core" ns-name) nm (str ns-name "/" nm))
          callee {:op :var :ns ns-name :name nm}]
      (binding [*out* (java.io.StringWriter.)]
        (doall (keep (fn [ms] (call-problem op f callee (mapv (fn [m] (m)) ms))) (maker-tuples op f)))))))

(defn- answers? [ns-name nm]
  (let [f (core-fn ns-name nm) op (if (= "clojure.core" ns-name) nm (str ns-name "/" nm))]
    (or (nil? f)
        (binding [*out* (java.io.StringWriter.)]
          (boolean (some (fn [ms] (contains? (call f (mapv (fn [m] (m)) ms)) :ok)) (maker-tuples op f)))))))

(def signature-tables
  {"clojure.core" (into sigs/core (map (fn [nm] [nm nil])) ["conj" "into" "assoc" "dissoc" "update" "merge"
                                                            "assoc-in" "update-in"])
   "clojure.string" sigs/string-fns "clojure.set" sigs/set-fns})
(defn all-signature-problems []
  (for [[ns-name table] signature-tables nm (sort (keys table)) p (signature-problems ns-name nm)] p))
(defn unanswered
  "The fns with a signature that no call above gets an answer from, so nothing tests
  what it claims."
  []
  (vec (for [[ns-name table] signature-tables nm (sort (keys table)) :when (not (answers? ns-name nm))]
         (str ns-name "/" nm))))

;; reading a keyword off a value of each kind, and calling one
(defn lookup-problems []
  (concat
    (for [[_ m] makers args [[(m)] [(m) nil] [(m) "d"]]
          :let [p (call-problem ":a" :a {:op :const :val :a} args)] :when p]
      p)
    (for [[_ m] makers args [[(m) :a] [(m) :a nil] [(m) :a "d"]]
          :let [p (call-problem "get" get {:op :var :ns "clojure.core" :name "get"} args)] :when p]
      p)
    (for [[_ m] makers n [0 1 2]
          :let [v (m) r (call (fn [] (apply v (repeat n 1))) [])
                diags (atom [])]
          :when (contains? r :ok)
          :let [_ (types/infer-body unit {:op :invoke :fn {:op :local :name "f"} :args (vec (repeat n {:op :const :val 1}))}
                                    {"f" (type-of v)} {:checking? true :diags diags})]
          :when (seq @diags)]
      [:uncallable (pr-str v) n (:ok r)])))

;; --- instance? ------------------------------------------------------------------
;; Records that say they are of an interface, as a record may.
(defrecord FnRec [a]
  clojure.lang.IFn (invoke [_] 1) (invoke [_ x] 1)
  java.lang.Runnable (run [_] nil)
  java.util.concurrent.Callable (call [_] 1))
(defrecord NamedRec [a]
  clojure.lang.Named (getName [_] "n") (getNamespace [_] nil)
  clojure.lang.IDeref (deref [_] 1)
  java.lang.CharSequence (length [_] 1) (charAt [_ i] \a) (subSequence [_ i j] "a"))
(defrecord SeqRec [a]
  clojure.lang.ISeq (first [_] 1) (next [_] nil) (more [_] ())
  clojure.lang.IMapEntry (key [_] 1) (val [_] 1))
(def instance-values
  (into [(->FnRec 1) (->NamedRec 1) (->SeqRec 1) (ex-info "x" {}) (Exception. "x") (java.util.Date.) (java.util.UUID/randomUUID)
         (java.io.File. "x") (lazy-seq nil) (cons 1 nil) 12345678901234567890N (java.math.BigInteger. "1") (proxy [clojure.lang.IFn] [] (invoke [] 1))
         (reify clojure.lang.IDeref (deref [_] 1)) (reify clojure.lang.Sequential)]
        (map (fn [[_ m]] (m))) makers))
(defn class-problems
  "The values instance? answers for the class named NM as [YES NO], the kinds it may
  answer true and false for, says it does not."
  [nm [yes no]]
  (let [instance-of? (eval (list 'fn '[x] (list 'instance? (symbol nm) 'x)))]
    (for [v instance-values
          :let [answer (instance-of? v)]
          :when (not (k/overlap? (k/mask (kind-of v)) (if answer yes no)))]
      [:instance? nm [v] answer])))
(defn dispatch-problems
  "The values that have a method of a protocol extended to the class named NM alone, and are
  of a kind none of its instances is by [YES NO]. The check of a program's calls says of such
  a value that it has none (jolt.passes.types.impls receivers)."
  [nm [yes _]]
  (let [proto (gensym "Asked") method (gensym "asked")
        asked (eval (list 'do (list 'defprotocol proto (list method '[x]))
                          (list 'extend-type (symbol nm) proto (list method '[_] true))
                          method))]
    (for [v instance-values
          :when (and (contains? (call asked [v]) :ok) (not (k/overlap? (k/mask (kind-of v)) yes)))]
      [:dispatch nm [v] true])))
(defn all-class-problems []
  (concat (mapcat (fn [[nm row]] (concat (class-problems nm row) (dispatch-problems nm row))) (sort-by key k/classes))
          ;; no class has nil for an instance
          (mapcat (fn [nm] (let [row [(k/without k/all k/nil-kind) k/all]]
                             (concat (class-problems nm row) (dispatch-problems nm row))))
                  ["java.lang.Object" "java.lang.Comparable" "clojure.lang.IObj" "clojure.lang.Counted"])))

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
  (concat (all-signature-problems)
          (lookup-problems)
          (all-class-problems)
          (dbl-ret-all-problems)
          (registry-problems reg/op-registry)
          (set-problems :vec-ret vector? "clojure.core" lat/vector-ret-fns)
          (set-problems :str-ret string? "clojure.core" lat/str-ret-fns)
          (set-problems :str-ret string? "clojure.string" lat/string-ns-ret-fns)))

(defn summary
  "One line per [claim op]: the count and the first offending call."
  [problems]
  (map (fn [[k g]] (str k " x" (count g) ", e.g. " (pr-str (nth (first g) 2))
                        " => " (pr-str (nth (first g) 3))))
       (group-by (fn [p] [(nth p 0) (nth p 1)]) problems)))

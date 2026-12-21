(ns jolt.passes.types.narrow
  "Predicate folding and flow narrowing for jolt.passes.types: which type
  predicates a proven operand type settles at compile time, the nil narrowing an
  `if` test buys its branches, and the declared-^Record guards the optimizing
  passes wrap around a hinted arity. Pure over types and IR — the inference walk
  (jolt.passes.types) consults these; they never recurse into it."
  (:require [jolt.ir :refer [map-ir-children]]
            [jolt.passes.types.lattice :refer
             [union-type? umembers nilable? strip-nilable decl-of type-depth
              subtract-type]]
            [jolt.passes.fold :refer [type-test-preds]]
            [jolt.passes.types.constraint :refer [var-type?]]
            [jolt.passes.types.records :refer [record-type-from-entry record-t?]]))

;; Predicate folding: a type predicate whose argument's type is
;; PROVEN folds to a compile-time boolean. Only the precise tags are folded —
;; :num/:str/:kw mean exactly that scalar, and a record carries its defrecord
;; :type tag. NOT folded: vector?/set?/map?, because the :vec tag conflates a
;; real vector with a range/seq (so vector? could be wrong) — left for when the
;; lattice distinguishes them. :any and :truthy carry no structural info (a
;; value known only non-nil could be any concrete type), so every predicate is
;; unknown on them. nil?/some? fold because every concrete type here is
;; provably non-nil.
;;
;; record? and seq? on a struct ask WHICH kind of struct: a deftype has a shape
;; too, and is no record; it may also implement ISeq. Both fold only for a type
;; DEFREC? (the shape registry's :record flag) says is a defrecord — which is
;; never a seq, so the (if (seq? m) … m) map destructuring opens with folds away
;; and the field reads after it stay slot reads.
(def fold-preds
  #{"number?" "string?" "keyword?" "record?" "nil?" "some?" "seq?"})
(declare pred-on)
;; a type no predicate can be proven on: no structural info (:any/:truthy), a
;; DECLARED ^String/^Keyword (the value may be anything), or a nilable struct (it
;; might be nil — nil?/some?/record? can't be proven, so the runtime guard must
;; stay; this is what makes the narrowing sound).
(defn- unprovable-type? [t]
  (or (= t :any) (= t :truthy) (some? (decl-of t)) (nilable? t)
      (var-type? t)))
;; a bounded scalar union folds only when every member agrees
(defn- pred-on-union [pname t defrec?]
  (let [vs (map (fn [m] (pred-on pname m defrec?)) (umembers t))]
    (if (and (seq vs) (not (nil? (first vs))) (apply = vs)) (first vs) nil)))
(defn- defrec-t? [t defrec?] (and (record-t? t) (defrec? (get t :type))))
;; the case table for a concrete, provably non-nil type
(defn- pred-on-concrete [pname t defrec?]
  (case pname
    "number?"  (or (= t :num) (= t :double))
    "string?"  (= t :str)
    "keyword?" (= t :kw)
    "record?"  (defrec-t? t defrec?)
    ;; a defrecord or a scalar is never a seq; anything else may be one
    "seq?"     (when (or (= t :num) (= t :double) (= t :str) (= t :kw)
                         (defrec-t? t defrec?))
                 false)
    "nil?"     false
    "some?"    true
    nil))
(defn pred-on [pname t defrec?]
  (cond
    (unprovable-type? t) nil
    ;; a provably-nil operand (a nil const initializer reaches the case table
    ;; because :any/:truthy/nilable?/union? all miss it): nil? is true, some? and
    ;; every type predicate are false. Without this arm the case table below folds
    ;; nil?->false / some?->true — the wrong constants, since it assumes every
    ;; concrete type is non-nil.
    (= t :nil) (= pname "nil?")
    (union-type? t) (pred-on-union pname t defrec?)
    :else (pred-on-concrete pname t defrec?)))
;; Is TAG (a struct's :type) a defrecord? Read off the shape registry, so a tag
;; with no shape — or one whose shape predates the flag — answers false, which
;; only declines to fold.
(defn defrec-tag-fn [env]
  (let [shapes (get env :record-shapes)]
    (fn [tag] (boolean (some (fn [e] (let [s (val e)] (and (= tag (get s :type)) (get s :record))))
                             shapes)))))
;; Side-effect-free node whose evaluation can be dropped when its predicate
;; folds away (a wider purity analysis can broaden this later).
(defn pure-node? [n] (let [op (get n :op)] (or (= op :const) (= op :local))))

;; Flow-sensitive nil narrowing: in (if (some? x) ..) / (if x ..) / (if (nil? x) ..)
;; a nilable local x is proven non-nil in one branch. Struct field reads then
;; bare-index and unbox; scalar/container uses can specialize on the restored base.
;; Only a nilable local narrows — nothing else changes.
(defn- test-local [test pred-name]
  (when (= :invoke (get test :op))
    (let [f (get test :fn) args (get test :args)]
      (when (and (= :var (get f :op)) (= "clojure.core" (get f :ns))
                 (= pred-name (get f :name))
                 (= 1 (count args)) (= :local (get (nth args 0) :op)))
        (get (nth args 0) :name)))))
;; a type test narrows a local whose type says nothing it would contradict: no
;; structural info, a declared hint, a scalar union, or :num tested by double?
(defn- narrowable? [cur t]
  (or (nil? cur) (= cur :any) (= cur :truthy) (some? (decl-of cur)) (union-type? cur)
      (and (= cur :num) (= t :double))
      ;; a type test on a nilable scalar/container proves the tested type (and
      ;; non-nil) in the then branch, e.g. (if (string? s) ...) on str-or-nil.
      (nilable? cur)
      (var-type? cur)))
;; What a local is where (PRED x) held. The value passed the test, so it IS of
;; the tested type: a narrowable type becomes it outright. A nilable type whose
;; base already settles the test only loses its nil arm, as (number? x) on a
;; double-or-nil leaves a double. A union member is not filtered: :num may be a
;; double and :truthy may be anything non-nil, so (double? x) on a num-or-string
;; is :double, never "nothing".
(defn- positive-type [cur pname target]
  (cond
    (and (nilable? cur) (pred-on pname (strip-nilable cur) (constantly false))) (strip-nilable cur)
    (narrowable? cur target) target
    :else cur))

(defn- core-call? [node name n]
  (and (= :invoke (get node :op))
       (= :var (get (get node :fn) :op))
       (= "clojure.core" (get (get node :fn) :ns))
       (= name (get (get node :fn) :name))
       (= n (count (get node :args)))))

;; An `and`/`or` the macro expanded: (let* [g a] (if g b g)) is (and a b), and
;; (let* [g a] (if g g b)) is (or a b).
(defn- boolean-let [node]
  (when (and (= :let (get node :op))
             (= 1 (count (get node :bindings)))
             (= :if (get (get node :body) :op)))
    (let [binding (first (get node :bindings))
          temp (nth binding 0)
          body (get node :body)
          local-temp? (fn [n] (and (= :local (get n :op))
                                   (= temp (get n :name))))]
      (when (local-temp? (get body :test))
        (cond
          (local-temp? (get body :else))
          {:kind :and :first (nth binding 1) :second (get body :then)}
          (local-temp? (get body :then))
          {:kind :or :first (nth binding 1) :second (get body :else)})))))

;; TENV refined by knowing TEST came out TRUTHY? (true or false): a type test on
;; a local narrows it, positively (positive-type) or by removing the tested type
;; from it (subtract-type); `not` flips; a true `and` and a false `or` hold each
;; of their parts. nil when that outcome is impossible: the test is one the
;; predicate fold settles (pred-on) the other way, so the branch never runs.
(defn- refine-test [test tenv truthy?]
  (let [pname (when (and (= :invoke (get test :op))
                         (= :var (get (get test :fn) :op))
                         (= "clojure.core" (get (get test :fn) :ns))
                         (contains? type-test-preds (get (get test :fn) :name)))
                (get (get test :fn) :name))
        local (when (and pname (= 1 (count (get test :args)))
                         (= :local (get (first (get test :args)) :op)))
                (get (first (get test :args)) :name))]
    (cond
      (nil? tenv) nil

      local
      (let [cur (get tenv local)
            target (get type-test-preds pname)
            settled (pred-on pname cur (constantly false))
            t (if truthy? (positive-type cur pname target) (subtract-type cur target))]
        (cond (and (some? settled) (not= settled truthy?)) nil
              (= t cur) tenv
              :else (assoc tenv local t)))

      (core-call? test "not" 1)
      (refine-test (first (get test :args)) tenv (not truthy?))

      :else
      (if-let [{:keys [kind first second]} (boolean-let test)]
        (cond
          (and (= kind :and) truthy?)
          (refine-test second (refine-test first tenv true) true)
          (and (= kind :or) (not truthy?))
          (refine-test second (refine-test first tenv false) false)
          :else tenv)
        tenv))))

(defn- narrow-nonnil [tenv nm]
  (let [t (get tenv nm)] (if (nilable? t) (assoc tenv nm (strip-nilable t)) tenv)))
;; --- declared ^Record params ------------------------------------------------
;; A ^Record hint the program wrote (:uphints) is a declaration, not a proof:
;; Clojure's (:x p), record? and nil? look at the value whatever p is hinted, and
;; a caller may pass a map, nil or another record. Seeding the param with the
;; record type made (:x p) a fixed-slot read with no check, which crashed the
;; binary on anything else. So the optimizing passes wrap a hinted arity's body
;; in a test of the param's record type:
;;
;;   (if (jolt.host/rec-type? p "app.core.Point") body plain-body)
;;
;; The then-branch PROVES p is that record (if-narrow), so it keeps the bare slot
;; reads, devirtualized protocol calls and ^double field arithmetic the hint was
;; there for; the else-branch is the plain body (below). When inference
;; already proves the argument (a whole-program seed, a spliced call with a
;; constructed record), the test folds to true and const-fold drops the copy.
;; The guard args are [local tag ...]; :rec-guard holds the ctor key of each pair
;; by position. Names are read from the args, not stored, because the inline
;; splicer substitutes them.
(def ^:private rec-guard-var {:op :var :ns "jolt.host" :name "rec-type?"})
(defn- rec-guard-pairs [test]
  (when (and (= :invoke (get test :op)) (some? (get test :rec-guard)))
    (let [args (get test :args) cks (get test :rec-guard)]
      (mapv (fn [i] [(nth args (* 2 i)) (get (nth args (inc (* 2 i))) :val) (nth cks i)])
            (range (count cks))))))
(defn- strip-uphints
  "node with every arity's :uphints dropped: the body jolt run compiles, where a
  declared hint types nothing."
  [node]
  (let [node (map-ir-children strip-uphints node)]
    (if (= :fn (get node :op))
      (assoc node :arities (mapv (fn [a] (dissoc a :uphints)) (get node :arities)))
      node)))
;; The else-branch is that plain body, not a second guarded copy. It is the
;; fallback for a value the hint was wrong about, and it answers what jolt run
;; does. Guarding the hinted fns nested in it as well put every nested guard in
;; both branches of every enclosing one, so a nest of hinted fns emitted
;; 2^depth copies of the innermost body. With the else-branch plain, each level
;; adds one guarded copy and one plain copy of what is below it.
(defn guard-declared-records
  "Replace each arity's :uphints with a record-type test around its body (see
  above). `shapes` is the ctor-key -> record shape registry; a hint whose record
  the build doesn't know is dropped, leaving the param untyped."
  [node shapes]
  (let [orig node
        node (map-ir-children (fn [c] (guard-declared-records c shapes)) node)]
    (if (= :fn (get node :op))
      (assoc node :arities
             (mapv (fn [a oa]
                     (let [uh (get a :uphints)]
                       (if (nil? uh)
                         a
                         (let [pairs (reduce (fn [acc pr] (if (some? (get shapes (nth pr 1))) (conj acc pr) acc))
                                             [] uh)
                               a (dissoc a :uphints)]
                           (if (empty? pairs)
                             a
                             (assoc a :body
                                    {:op :if
                                     :test {:op :invoke :fn rec-guard-var
                                            :args (reduce (fn [acc pr]
                                                            (conj acc {:op :local :name (nth pr 0)}
                                                                  {:op :const :val (get (get shapes (nth pr 1)) :type)}))
                                                          [] pairs)
                                            :rec-guard (mapv (fn [pr] (nth pr 1)) pairs)}
                                     :then (get a :body)
                                     :else (strip-uphints (get oa :body))}))))))
                   (get node :arities) (get orig :arities)))
      node)))

;; [then-tenv else-tenv] for an `if` whose test narrows a nilable local, is a
;; declared-record guard (each tested local is that record in the then-branch),
;; or type-tests locals (refine-test, both branches). A branch the test proves
;; never runs gets nil.
(declare if-narrow-nil)
(defn if-narrow [test tenv env]
  (let [r (if-narrow-nil test tenv env)]
    [(refine-test test (nth r 0) true)
     (refine-test test (nth r 1) false)]))
(defn- if-narrow-nil [test tenv env]
  (let [somev (test-local test "some?")
        nilv (test-local test "nil?")
        rg (rec-guard-pairs test)]
    (cond
      (= :local (get test :op)) [(narrow-nonnil tenv (get test :name)) tenv]
      somev [(narrow-nonnil tenv somev) tenv]
      nilv [tenv (narrow-nonnil tenv nilv)]
      rg (let [shapes (get env :record-shapes)]
           [(reduce (fn [te g]
                      (let [x (nth g 0) ck (nth g 2) ent (get shapes ck)]
                        (if (and ent (= :local (get x :op)))
                          (assoc te (get x :name) (record-type-from-entry ent ck type-depth shapes))
                          te)))
                    tenv rg)
            tenv])
      :else [tenv tenv])))

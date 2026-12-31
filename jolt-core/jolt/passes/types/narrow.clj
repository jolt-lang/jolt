(ns jolt.passes.types.narrow
  "Predicate folding and flow narrowing for jolt.passes.types: which type tests a
  proven operand type settles at compile time, what an `if`'s test proves in its
  branches, and the declared-^Record guards the optimizing passes wrap around a
  hinted arity. Pure over types and IR — the inference walk (jolt.passes.types)
  consults these; they never recurse into it."
  (:require [jolt.ir :refer [map-ir-children]]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer [kinds-of nilable? restrict type-depth]]
            [jolt.passes.outcomes :refer [branches class-test]]
            [jolt.passes.types.constraint :refer [var-type?]]
            [jolt.passes.types.records :refer [class-ctor-key record-type-from-entry]]))

(defn- settled
  "What a test that answers [YES NO] (jolt.passes.types.kinds predicates) says of a value
  of type T: true or false when T's kinds settle it, else nil."
  [[yes no] t]
  (let [ks (kinds-of t)]
    (cond (zero? ks) nil
          (not (k/overlap? ks no)) true
          (not (k/overlap? ks yes)) false
          :else nil)))
(defn pred-on
  "What the core type predicate PNAME answers of a value of type T, or nil when T does
  not settle it."
  [pname t]
  (when-let [row (get k/predicates pname)] (settled row t)))

(defn- class-type
  "The type of an instance of the record or deftype of SHAPES named CLASS, or nil."
  [class shapes]
  (when-let [ck (class-ctor-key shapes class)]
    (record-type-from-entry (get shapes ck) ck type-depth shapes)))
(defn class-on
  "What (instance? C x) answers of an x of type T, C a class node, or nil when T does not
  settle it. No class extends a record's or a deftype's."
  [c t shapes]
  (let [{:keys [row class]} (class-test c)
        ct (class-type class shapes)
        ks (kinds-of t)]
    (cond (or (nil? ct) (zero? ks)) (settled row t)
          (= (get t :type) (get ct :type)) (when-not (nilable? t) true)
          (or (some? (get t :type)) (not (k/overlap? ks (kinds-of ct)))) false
          :else nil)))

;; Side-effect-free node whose evaluation can be dropped when its predicate
;; folds away (a wider purity analysis can broaden this later).
(defn pure-node? [n] (let [op (get n :op)] (or (= op :const) (= op :local))))

;; Flow-sensitive narrowing: a branch of an `if` knows how its test came out, and so
;; what kinds the locals it asked about can be there. A nilable record then
;; bare-indexes its field reads and a double unboxes.

(def ^:private fn-kind (k/mask :fn))
;; A value of type CUR where a test proved it of the kinds in MASK, or nil when no
;; value of CUR is. A local fn is known by its summary, which no test adds to. A type
;; variable stands for what each caller passes, which says more than what a test
;; rules out: it gives way only to a scalar.
(defn- of-kinds [cur mask]
  (cond (:fn-scheme cur) (when (k/overlap? mask fn-kind) cur)
        (and (var-type? cur) (k/overlap? mask k/user)) cur
        :else (restrict cur mask)))
;; ...and where FACT (jolt.passes.outcomes) holds of it. An instance of a record's class
;; is that record.
(defn- narrowed [cur {:keys [kinds class]} shapes]
  (let [t (of-kinds cur kinds) ct (when (and t class) (class-type class shapes))]
    (cond (nil? ct) t
          (= (get t :type) (get ct :type)) t
          (or (:fn-scheme t) (some? (get t :type)) (not (k/overlap? (kinds-of t) (kinds-of ct)))) nil
          :else ct)))

;; TENV where FACTS hold of its locals, or nil when they cannot, so that a branch under
;; them never runs.
(defn- refined [tenv facts shapes]
  (when facts
    (reduce-kv (fn [te nm fact]
                 (let [cur (get te nm :any) t (narrowed cur fact shapes)]
                   (cond (nil? t) (reduced nil)
                         (= t cur) te
                         :else (assoc te nm t))))
               tenv facts)))
(defn if-narrow
  "[then-tenv else-tenv] for an `if` on TEST: TENV with what each outcome says of the
  locals the test asks about, or nil for a branch that never runs."
  [test tenv shapes]
  (let [[t f] (branches tenv test)] [(refined tenv t shapes) (refined tenv f shapes)]))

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

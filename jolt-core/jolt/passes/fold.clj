(ns jolt.passes.fold
  "Constant folding (always-on IR pass) plus the shared const-shape predicate.
  Bottom-up numeric folding + dead-branch removal, total over node :ops (unknown
  ops pass through with folded children). Portable Clojure: kernel-tier fns +
  seed primitives only — it loads with the compiler namespaces, before the later
  core tiers."
  (:require [jolt.ir :refer [map-ir-children]]
            [jolt.op-registry :as op-registry]))

;; Folding computes with THE ACTUAL jolt fns, so a folded result matches what
;; the unfolded code would produce at runtime by construction. Conservative:
;; numbers only, the op table only names pure numeric fns, and any throw
;; during folding (e.g. (mod x 0)) leaves the node alone for runtime.
;; op-name -> the ACTUAL jolt fn used to fold it. SEED fns only: this ns loads
;; with the compiler, BEFORE the later core tiers — a name from 20-coll
;; (min/max/abs) wouldn't resolve yet. The __bit-* seams back bit-and/or/xor
;; because the public bit fns are 20-coll variadic shells that don't exist yet;
;; folding stays 2-arg (a 3+-arg constant call throws arity in the fold and is
;; left for runtime).
(def ^:private foldable-fns
  {"+" + "-" - "*" * "/" /
   "<" < ">" > "<=" <= ">=" >= "=" =
   "inc" inc "dec" dec
   "mod" mod "rem" rem "quot" quot
   "bit-and" __bit-and "bit-or" __bit-or "bit-xor" __bit-xor})
;; the registry's :foldable? set is the authoritative membership; select-keys
;; keeps only the impls it names, so the two can't drift.
(def ^:private foldable (select-keys foldable-fns op-registry/foldable-ops))

(defn- const? [n] (= :const (get n :op)))
(defn- const-num? [n] (and (const? n) (number? (get n :val))))

(defn- fold-fn [fnode]
  (let [op (get fnode :op)]
    (when (or (and (= op :var) (= "clojure.core" (get fnode :ns)))
              (= op :host))
      (get foldable (get fnode :name)))))

;; An expression whose value the JVM holds as Object (no primitive/array static
;; type) — the return of an untyped fn, or an `if` with a non-case throw arm.
;; Marking the tails preserves JVM boxed semantics once the boundary is folded
;; away (inline splice, dead-branch removal).
(defn boxed-answer [node]
  (case (get node :op)
    :let (update node :body boxed-answer)
    :do (update node :ret boxed-answer)
    :if (assoc node :then (boxed-answer (get node :then)) :else (boxed-answer (get node :else)))
    (assoc node :boxed-param true)))

(defn- throw-arm? [node]
  (case (get node :op)
    :throw (not (get node :case-arm))
    :do (throw-arm? (get node :ret))
    :let (throw-arm? (get node :body))
    :if (and (throw-arm? (get node :then)) (throw-arm? (get node :else)))
    false))

(defn const-fold
  "Bottom-up constant folding: a call of a foldable numeric fn whose args are
  all constant numbers becomes a constant; an if with a constant test becomes
  the taken branch."
  [node]
  (let [op (get node :op)]
    (cond
      (= op :invoke)
      ;; fold children first, then this call if the fn is foldable over consts
      (let [n (map-ir-children const-fold node)
            fnode (get n :fn)
            ff (fold-fn fnode)
            args (get n :args)
            folded (when (and ff (pos? (count args)) (every? const-num? args))
                     (try
                       (let [c {:op :const :val (apply ff (mapv (fn [a] (get a :val)) args))}
                             fname (get fnode :name)
                             unboxed-float? (and (or (= fname "+") (= fname "-") (= fname "*") (= fname "/"))
                                                 (some (fn [a] (and (not (get a :boxed-param))
                                                                    (float? (get a :val))))
                                                       args))]
                         (if (and (some #(get % :boxed-param) args) (not unboxed-float?))
                           (assoc c :boxed-param true)
                           c))
                       ;; :default (not Exception) — match the rest of jolt-core and
                       ;; also catch a raw host condition from a folding primitive.
                       (catch :default e nil)))]
        (or folded n))

      (= op :if)
      (let [t (const-fold (get node :test))]
        (if (const? t)
          ;; jolt truthiness = Clojure's: nil/false take else. When the dropped
          ;; arm is a non-case throw, the JVM typed the `if` as Object (boxed),
          ;; so keep that boxedness on the surviving arm.
          (let [falsy? (or (nil? (get t :val)) (= false (get t :val)))
                taken  (const-fold (get node (if falsy? :else :then)))
                dead   (get node (if falsy? :then :else))]
            (if (throw-arm? dead) (boxed-answer taken) taken))
          (assoc node
                 :test t
                 :then (const-fold (get node :then))
                 :else (const-fold (get node :else)))))

      ;; every other op: fold each child (let/loop bindings are [name init]
      ;; pairs, handled by the combinator)
      :else (map-ir-children const-fold node))))

;; A const node whose value is a scalar literal (kw/str/num/bool). Shared by the
;; scalar-replace pass (jolt.passes.inline) and the collection-type inference
;; (jolt.passes.types), which both reason about const-keyed maps.
(defn scalar-const? [n]
  (and (= :const (get n :op))
       (let [v (get n :val)] (or (keyword? v) (string? v) (number? v) (boolean? v)))))

;; The two callee shapes a constant-keyword map lookup takes: a keyword in fn
;; position — (:k m) — or clojure.core/get with a const key — (get m :k). The
;; inliner (scalar replacement) and the type inferencer both recognize these;
;; sharing the head predicates keeps the two from drifting. Each caller still
;; imposes its own arity, subject, and key-type constraints.
(defn kw-callee?
  "True if fnode is a constant keyword used as a function head — the (:k m) form."
  [fnode]
  (and (= :const (get fnode :op)) (keyword? (get fnode :val))))

(defn get-callee?
  "True if fnode is the clojure.core/get (or host get) callee — the (get m k) form."
  [fnode]
  (or (and (= :var (get fnode :op)) (= "clojure.core" (get fnode :ns)) (= "get" (get fnode :name)))
      (and (= :host (get fnode :op)) (= "get" (get fnode :name)))))

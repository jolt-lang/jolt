(ns jolt.passes.fold
  "Constant folding (always-on IR pass) plus the shared const-shape predicate.
  Bottom-up numeric folding + dead-branch removal, total over node :ops (unknown
  ops pass through with folded children). Portable Clojure: kernel-tier fns +
  seed primitives only — it loads with the compiler namespaces, before the later
  core tiers."
  (:require [jolt.ir :refer [map-ir-children]]
            [jolt.op-registry :as op-registry]))

;; Case-based narrowing (Baker, "The Nimble Type Inferencer", §4.1): a type test
;; on a local proves that local's type in the branch the test guards, so a fn
;; that dispatches by hand, (if (double? x) (* x x) ...), gets a specialized arm.
;; Each predicate here answers true for exactly one lattice type: double? is
;; flonum? on the host, string?/keyword?/number? are the scalar tags' own tests.
;; float? is absent (it also accepts a jfloat, which is not a flonum), and so are
;; int?/integer?, which accept bignums a :long op would overflow on.
(def type-test-preds {"double?" :double "string?" :str "keyword?" :kw "number?" :num})

(defn boolean-let
  "An `and`/`or` the macro expanded, as [kind temp a b], or nil: (let* [g a] (if g
  b g)) is (and a b), and (let* [g a] (if g g b)) is (or a b)."
  [node]
  (let [bs (get node :bindings) body (get node :body)]
    (when (and (= :let (get node :op)) (= 1 (count bs)) (= :if (get body :op)))
      (let [g (nth (nth bs 0) 0) a (nth (nth bs 0) 1)
            g? (fn [n] (and (= :local (get n :op)) (= g (get n :name))))]
        (when (g? (get body :test))
          (cond (g? (get body :else)) [:and g a (get body :then)]
                (g? (get body :then)) [:or g a (get body :else)]
                :else nil))))))

(defn- core-pred
  "The name of the one-argument clojure.core fn TEST calls, or nil."
  [test]
  (let [f (get test :fn)]
    (when (and (= :invoke (get test :op)) (= :var (get f :op)) (= "clojure.core" (get f :ns))
               (= 1 (count (get test :args))))
      (get f :name))))

(defn test-facts
  "What TEST coming out TRUTHY? (true or false) says of the locals it type-tests,
  as [[local pred-name held?] ...] in the order the tests ran. `not` flips, and a
  true `and` or a false `or` says what each of its parts does. The second part is
  in the scope of the macro's temp, so a test of that name there is of the temp,
  not of a local of the same name outside."
  [test truthy?]
  (let [pred (core-pred test) arg (when pred (nth (get test :args) 0))]
    (cond
      (and (contains? type-test-preds pred) (= :local (get arg :op)))
      [[(get arg :name) pred truthy?]]

      (= pred "not") (test-facts arg (not truthy?))

      :else
      (let [bl (when-not pred (boolean-let test))]
        (if (and bl (= truthy? (= :and (nth bl 0))))
          (reduce (fn [acc f] (if (= (nth bl 1) (nth f 0)) acc (conj acc f)))
                  (test-facts (nth bl 2) truthy?)
                  (test-facts (nth bl 3) truthy?))
          [])))))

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
            ff (fold-fn (get n :fn))
            args (get n :args)
            folded (when (and ff (pos? (count args)) (every? const-num? args))
                     (try
                       {:op :const :val (apply ff (mapv (fn [a] (get a :val)) args))}
                       ;; :default (not Exception) — match the rest of jolt-core and
                       ;; also catch a raw host condition from a folding primitive.
                       (catch :default e nil)))]
        (or folded n))

      (= op :if)
      (let [t (const-fold (get node :test))]
        (if (const? t)
          ;; jolt truthiness = Clojure's: nil/false take else
          (if (or (nil? (get t :val)) (= false (get t :val)))
            (const-fold (get node :else))
            (const-fold (get node :then)))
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

(ns jolt.passes.types.lattice
  "Structural type lattice for jolt.passes.types: scalar, struct, vector, set and
  kind-mask types, join, depth-cap, shape, and the numeric/vector return-fn name
  sets. Pure (no inference state) — the inference + checker in jolt.passes.types
  build on it."
  (:require [jolt.op-registry :as op-registry]
            [jolt.passes.types.kinds :as k]))

;; ---------------------------------------------------------------------------
;; Collection-type inference, intra-procedural. A forward,
;; soft-typing-style pass (simplified HM: monovariant, never-fails, lattice top
;; = :any) that types expressions from literals/arithmetic and flows the type
;; through let bindings and if-joins. Where a keyword-lookup subject is PROVEN a
;; plain struct map it sets :hint :struct (the same channel a manual hint uses,
;; so the back end drops the guard); where the type is :any it leaves the
;; dynamic guard in place. Sound by construction: a concrete type is assigned
;; only when proven, so a wrong bare get is impossible.
;;
;; Recursive STRUCTURAL types (RFC 0005). A type mirrors the data tree:
;;   compound: {:struct {field -> T}}  (a map or record, field types)
;;             {:vec T}                (vector of T; with :kinds, a seq of T too)
;;             {:set T}                (set of T)
;;   scalar:   :num :str :kw :truthy   (all provably non-nil/non-false)
;;   {:kinds m} a value of one of the kinds in mask m (jolt.passes.types.kinds)
;;   :any (top), nil (nothing known yet, identity for join).
;;   :throws, :never         (no value at all: code that does not answer; below)
;; Compound types are small jolt maps, so they compare by value on both the
;; Clojure and the host (orchestrator) side. struct/vec/set use distinct keys so
;; a type is recognised by which key it carries.
;; (get t :KEY) is nil for a keyword type and the child for a compound, so a
;; compound is detected by some? — no map?/contains? needed.
(defn velem [t] (get t :vec))
(defn selem [t] (get t :set))
(defn sfields [t] (get t :struct))
(defn vec-type? [t] (some? (velem t)))
(defn set-type? [t] (some? (selem t)))
(defn struct-type? [t] (some? (sfields t)))
(defn mk-vec [t] {:vec (if t t :any)})
(defn mk-set [t] {:set (if t t :any)})
(defn mk-struct [fs] {:struct fs})
;; Nilability is orthogonal to the concrete type: a struct marks it with
;; :nilable beside its :struct map, while a scalar/string/vector type is wrapped
;; in {:nilable true :nilable-base T}. The wrapper is opaque to every type
;; predicate (vec-type?/set-type?/struct-type? key on their own field), so an
;; unguarded nilable value cannot take a specialization meant for the non-nil
;; type; flow narrowing strips the wrapper in the branch a nil check proves.
(defn nilable? [t] (and (map? t) (get t :nilable) true))
(defn strip-nilable [t]
  (if (nilable? t)
    (if (contains? t :nilable-base) (get t :nilable-base) (dissoc t :nilable))
    t))
;; Code that answers nothing has a type too, the empty one, and it is the identity
;; of a join: in (if ok 1 (throw e)) the value can only be the 1. There are two,
;; which differ in what may be concluded from the arms beside them:
;;
;;   :throws  the expression always ends in a throw
;;   :never   it does not return, and need not throw either: a recur, which hands
;;            over to the next iteration, or a loop with no exit
;;
;; A call, literal or let that has to evaluate such an expression first does not
;; answer either.
(defn bottom? [t] (or (= t :throws) (= t :never)))
(defn- join-bottom [a b]
  (cond (not (bottom? a)) a
        (not (bottom? b)) b
        :else :never))

;; Declared scalars. A ^String or ^Keyword hint, on a binding or a record field,
;; is a contract for interop, not a proof of the value: Clojure dispatches a
;; hinted .method on it, but string?, nil?, count and str still look at the value
;; at run time, and a hint is wrong whenever a caller passes something else (a
;; Charset where ^String was written, or nil). So a hint types {:decl T}, never T.
;; The interop emit honours it (it stamps :target-type as a proven T does) and
;; nothing else reads it: it is no scalar, so it joins anything else to :any,
;; folds no predicate and isn't truthy. It is erased where a type leaves its
;; function (call arguments, returns, constructor arguments), since an unhinted
;; callee isn't bound by its caller's hint.
(defn decl [t] {:decl t})
(defn decl-of [t] (get t :decl))

;; --- types and kinds -----------------------------------------------------------
;; kinds-of answers the kinds a value of a type can be, for every type: all of them
;; where the type says nothing (:any, a hint, a type variable, a type not known
;; yet). It is what the checker, the predicate folds and the narrowing read.
;; from-kinds is its inverse: the one type each mask is written as, so that two
;; joins that reach the same kinds compare equal. A mask type is opaque to every
;; structural predicate, so specialization treats it as it does :any.
(def ^:private scalar-kinds
  {:any k/all :truthy k/truthy :nil k/nil-kind :throws 0 :never 0
   :double (k/mask :double) :num k/numbers :str (k/mask :string) :kw (k/mask :keyword)})
(def ^:private vector-kind (k/mask :vector))
(def ^:private set-kind (k/mask :set))
(def ^:private map-kind (k/mask :map))
(def ^:private record-kind (k/mask :record))
;; a map of any sort, for a struct type that does not say which
(def ^:private struct-kinds (k/mask :map :record :object))
(defn kinds-of
  "The mask of the kinds a value of type T can be."
  [t]
  (cond
    (nil? t) k/all
    (keyword? t) (get scalar-kinds t k/all)
    (nilable? t) (bit-or k/nil-kind (if (contains? t :nilable-base)
                                      (kinds-of (get t :nilable-base))
                                      (kinds-of (dissoc t :nilable))))
    (some? (get t :kinds)) (get t :kinds)
    (vec-type? t) vector-kind
    (set-type? t) set-kind
    (struct-type? t) (cond (some? (get t :shape)) record-kind
                           (get t :closed) map-kind
                           :else struct-kinds)
    :else k/all))

;; the types a mask is written as, but for {:kinds m} itself
(def ^:private kind-types
  (let [plain {k/all :any k/truthy :truthy k/numbers :num (k/mask :double) :double
               (k/mask :string) :str (k/mask :keyword) :kw
               vector-kind (mk-vec :any) set-kind (mk-set :any)}]
    (into {k/nil-kind :nil 0 :never}
          (concat (for [[m t] plain :when (not= t :any)]
                    [(bit-or m k/nil-kind) {:nilable true :nilable-base t}])
                  plain))))
(defn from-kinds
  "The type of a value that is one of the kinds in mask M."
  [m]
  (let [t (get kind-types m)] (if (some? t) t {:kinds m})))

(defn kinds-only?
  "Is T a choice of kinds that nothing but the checker, the folds and the narrowing
  read?"
  [t]
  (and (map? t) (= 1 (count t)) (some? (get t :kinds))))

(defn mk-items
  "An ordered collection of T whose kinds are those of mask KS: a vector, a seq or
  either."
  [t ks]
  (cond (= ks vector-kind) (mk-vec t)
        (or (nil? t) (= :any t)) (from-kinds ks)
        :else {:vec t :kinds ks}))
(defn mk-seq [t] (mk-items t (k/mask :seq)))

(defn within-kinds?
  "Is every value of type T of a kind in mask M? False when T has no value."
  [t m]
  (k/within? (kinds-of t) m))

(defn number-t? [t] (within-kinds? t k/numbers))

;; the types that say no more than one kind
(def boolean-t (from-kinds k/bools))
(def char-t (from-kinds (k/mask :char)))
(def symbol-t (from-kinds (k/mask :symbol)))
(def map-t (from-kinds map-kind))
(def fn-t (from-kinds (k/mask :fn)))
(def object-t (from-kinds (k/mask :object)))

;; A struct type lists its fields one by one, and each join of two walks them all, so
;; a map of more keys than this (a table of data) is just a map.
(def ^:private max-fields 64)
(defn- bounded [t]
  (if (and (nil? (get t :shape)) (> (count (sfields t)) max-fields))
    (from-kinds (kinds-of t))
    t))
;; A map whose keys are all known: the fields, and no others. Reading any other
;; key answers nil, and so may one whose type includes nil: it need not be there.
(defn mk-map [fs] (bounded {:struct fs :closed true}))
(defn with-field
  "Struct type T with a V under the key F."
  [t f v]
  (bounded (assoc-in t [:struct f] v)))

;; :nil is the type of a literal nil. With a struct it forms a NILABLE struct —
;; field reads still bare-index (jrec-field-at falls back to jolt-get on nil), but
;; some?/nil? won't fold and a guard narrows it back to non-nil. With a vector or a
;; set it forms a nilable wrapper whose base type flows through joins and a guard
;; narrows back to the base, and with a scalar the type of its kinds and nil.
(defn or-nil [t]
  (cond (= t :nil) :nil
        (nilable? t) t
        (struct-type? t) (assoc t :nilable true)
        (or (vec-type? t) (set-type? t)) {:nilable true :nilable-base t}
        :else (from-kinds (bit-or k/nil-kind (kinds-of t)))))

(defn- restrict-value
  "restrict of a type that says more than its kinds, to R, some of them."
  [t r]
  (cond
    (some? (decl-of t)) (if (k/within? r (kinds-of (decl-of t))) (from-kinds r) (assoc t :kinds r))
    (vec-type? t) (mk-items (velem t) r)
    (set-type? t) t
    (struct-type? t) (if (= r (kinds-of (dissoc t :kinds))) (dissoc t :kinds) (assoc t :kinds r))
    :else (from-kinds r)))
(defn restrict
  "T where the value turned out to be of a kind in mask M, or nil when no value of
  T is: code that sees one there never runs."
  [t m]
  (let [ks (kinds-of t) r (bit-and ks m)]
    (cond
      (zero? r) nil
      (= r ks) t
      (= r k/nil-kind) :nil
      (nilable? t) (let [base (restrict-value (strip-nilable t) (k/without r k/nil-kind))]
                     (if (k/overlap? r k/nil-kind) (or-nil base) base))
      :else (restrict-value t r))))
(defn map-parts
  "T with F applied to each type it is made of: a collection's elements, a struct's
  fields, what a nilable wrapper holds."
  [f t]
  (cond
    (not (map? t)) t
    (contains? t :nilable-base) (or-nil (f (get t :nilable-base)))
    (vec-type? t) (mk-items (f (velem t)) (kinds-of t))
    (set-type? t) (mk-set (f (selem t)))
    (struct-type? t) (assoc t :struct (reduce-kv (fn [m k v] (assoc m k (f v))) {} (sfields t)))
    :else t))
(defn erase-decl
  "`t` with a declared type, at the top or as a collection's elements, widened
  to what is proven of it. A record's declared field types are its own and stay."
  [t]
  (cond (some? (decl-of t)) (from-kinds (kinds-of t))
        (struct-type? t) t
        :else (map-parts erase-decl t)))

(declare join-t)
(defn- merge-fields
  "Per-field join of struct types A and B. A key one side does not list is nil there
  when that side lists them all, and may be anything otherwise."
  [a b]
  (let [fa (sfields a) da (if (get a :closed) :nil :any)
        fb (sfields b) db (if (get b :closed) :nil :any)
        join-key (fn [m f] (assoc m f (join-t (get fa f da) (get fb f db))))]
    (reduce (fn [m f] (if (contains? fa f) m (join-key m f)))
            (reduce join-key {} (keys fa)) (keys fb))))
(defn merge-fields-same-record
  "Per-field join of two views of the SAME record type. A key present on only one
  side is a TRUNCATED VIEW, not a widened value — both sides describe the same
  record, so the other side's type carries over unchanged (join-t's identity is nil,
  which is what a missing key reads as). Merging such a key with :any instead is
  what used to collapse a recursive walker's param: the deep view built from the
  record's shape and the shallow view a field read projects would wipe each other's
  fields to :any on every join, and the recursion fed that back into itself."
  [fa fb]
  (reduce (fn [m k] (assoc m k (join-t (get fa k) (get fb k))))
          {} (distinct (concat (keys fa) (keys fb)))))
;; T, joined from A and B, whose kinds are theirs and no more.
(defn- with-joined-kinds [t a b]
  (let [ks (bit-or (kinds-of a) (kinds-of b))]
    (if (= ks (kinds-of t)) t (assoc t :kinds ks))))
(defn- join-structs [a b]
  (let [same-rec? (and (get a :type) (= (get a :type) (get b :type))
                       (= (get a :shape) (get b :shape)))
        merged (mk-struct (if same-rec?
                            (merge-fields-same-record (sfields a) (sfields b))
                            (merge-fields a b)))
        merged (if (and (get a :closed) (get b :closed)) (assoc merged :closed true) merged)
        ;; joining two values of the SAME complete shape / record type preserves
        ;; it — the merged struct has the same key set. Different shapes/types
        ;; (or an incomplete side) drop it, as the layout is no longer proven.
        merged (if (and (get a :shape) (= (get a :shape) (get b :shape)))
                 (assoc merged :shape (get a :shape)) merged)
        merged (if (and (get a :type) (= (get a :type) (get b :type)))
                 (assoc merged :type (get a :type)) merged)
        merged (bounded (with-joined-kinds merged (dissoc a :nilable) (dissoc b :nilable)))]
    ;; nilability is contagious: a nilable side makes the join nilable.
    (if (or (get a :nilable) (get b :nilable)) (or-nil merged) merged)))
;; Two types join structure by structure while they have the same one, and to the
;; type of their kinds otherwise. A :double is a flonum, so a param is :double only
;; when EVERY contributing value is one, which is what makes the hintless fl-op
;; sound: joined with any other number it is :num. A nilable side joins its base
;; with the other side's, which keeps "double-or-nil" across if joins and repeated
;; ctor sites.
(defn join-t [a b]
  (cond
    (= a b) a
    (nil? a) b
    (nil? b) a
    (or (bottom? a) (bottom? b)) (join-bottom a b)
    (or (= a :nil) (= b :nil)) (or-nil (if (= a :nil) b a))
    (or (nilable? a) (nilable? b)) (or-nil (join-t (strip-nilable a) (strip-nilable b)))
    (and (struct-type? a) (struct-type? b)) (join-structs a b)
    (and (vec-type? a) (vec-type? b))
    (mk-items (join-t (velem a) (velem b)) (bit-or (kinds-of a) (kinds-of b)))
    (and (set-type? a) (set-type? b)) (mk-set (join-t (selem a) (selem b)))
    ;; one type variable, known in A and B to be of some kinds (constraint/bounded)
    (and (some? (get a :var)) (= (get a :var) (get b :var)))
    (let [ks (bit-or (kinds-of a) (kinds-of b))]
      (if (= ks k/all) (dissoc a :kinds) (assoc a :kinds ks)))
    :else (from-kinds (bit-or (kinds-of a) (kinds-of b)))))
(defn join [a b] (join-t a b))
(def type-depth 4)
;; depth cap (RFC 0005): truncate a type below depth d to :any, so recursive data
;; can't make an infinite type and the inter-procedural fixpoint stays finite.
;;
;; Capping truncates VALUES below depth d; the key set is unchanged, so what else a
;; struct type says (:shape, the record :type, :closed) stands. A record read from a
;; deep container keeps its identity, so devirtualization, record? folding and the
;; record fast path still fire on it, and a nested shaped value (a vec3 inside a
;; hit-info) keeps its own :shape too. A nilable wrapper is no level of its own.
(defn cap [t d]
  (cond
    (and (map? t) (contains? t :nilable-base)) (map-parts (fn [base] (cap base d)) t)
    (or (struct-type? t) (vec-type? t) (set-type? t))
    (if (<= d 0) :any (map-parts (fn [part] (cap part (dec d))) t))
    :else t))
;; Is a value of type T a map or a record with some fields known, or nil? A struct
;; type may also be a deftype instance's, whose own methods answer a lookup.
(def ^:private lookup-kinds (k/mask :nil :map :record))
(defn struct-safe? [t] (and (struct-type? t) (within-kinds? t lookup-kinds)))
;; A field read off a NILABLE struct may yield nil (the receiver itself might be
;; nil), so the field's own type is joined with :nil. Concrete scalar/container
;; fields keep a nilable wrapper; a RECORD field likewise stays a nilable record,
;; which is what lets a recursive walker over a record-or-nil child (a tree walk)
;; keep proving its layout instead of falling off to :any. A guard narrows the
;; receiver to non-nil first (strip-nilable), after which the real field types flow.
(defn field-type [t f]
  (if (struct-type? t)
    (let [ft (get (sfields t) f (if (get t :closed) :nil :any))]
      (if (get t :nilable) (join-t :nil ft) ft))
    :any))
;; Shape (hidden class). A struct type for a RECORD carries its complete layout
;; — :shape, the declared field vector — so the back end represents it as a
;; tuple and reads a field by bare index. A struct type from a JOIN or from
;; field-access inference has no :shape (incomplete: the full key set isn't
;; proven), so it keeps the dynamic path — never a bare index.
;; tag a node (any expression, not just a :local) so the back end can specialize
;; a lookup whose SUBJECT is that node — this is what makes nested access work:
;; (:direction ray) is tagged struct, so (:r (:direction ray)) drops its guard.
;; tag a lookup subject as a struct, carrying the complete shape when known
;; (so the back end bare-indexes). A nilable struct keeps its :shape (so a guard
;; can narrow it back to a bare read), but is marked :nilable so the back end
;; keeps the nil-safe read path instead of a direct (nil-unsafe) slot accessor.
;; A node that already carries every mark comes back as is (compared mark by
;; mark: the node may be a whole subtree), so an unchanged infer pass rebuilds
;; nothing (jolt.ir assoc-ir).
(defn mark-struct [node t]
  (let [shape (get t :shape)]
    (if (and (= :struct (get node :hint))
             (or (nil? shape) (= shape (get node :shape)))
             (or (not (nilable? t)) (true? (get node :nilable))))
      node
      (let [n (assoc node :hint :struct)
            n (if shape (assoc n :shape shape) n)]
        (if (nilable? t) (assoc n :nilable true) n)))))
;; core fns whose result is a number (so it is non-nil/non-false and, for the
;; success-type checker, provably numeric) — the registry's :num-result? set.
(def num-ret-fns op-registry/num-result-ops)
(def vector-ret-fns op-registry/vector-ret-fns)
;; fns whose result is ALWAYS a string (they throw rather than return a
;; non-string), so a (.m f-expr …) interop target types :str and emits the
;; string native directly. Per-namespace: clojure.core/replace is polymorphic,
;; clojure.string/replace is always a string.
;; subs is not here: it answers nil for a nil string (nil-punning, a
;; :permissive divergence), so its result is not proven a string.
(def str-ret-fns op-registry/str-ret-fns)

;; --- interop return types ----------------------------------------------------
;; The type a `.method` call ANSWERS, keyed by the method name, per proven
;; receiver type. Read only when the receiver's own type is proven (the
;; :target-type stamp), so a same-named protocol method on a record is untouched:
;; (.length some-record) is still :any.
;;
;; Two omissions are deliberate, and both would be bugs:
;;
;;   Predicates are NOT here. The registry's return categories (op-registry
;;   ret-categories) have none for a boolean, and :truthy would be wrong: it means
;;   "provably neither nil nor false", and (.isEmpty s) is exactly the expression
;;   that answers false. They stay :any.
;;
;;   .getNamespace is NOT here. It answers nil for an unqualified keyword (the
;;   keyword arm emits (or (keyword-t-ns t) jolt-nil)), and :str claims non-nil.
;;
;; Methods answering a char, an array or a builder are absent for the plainer
;; reason that there is no return category for them.
(def str-method-ret op-registry/str-method-ret)
(def kw-method-ret op-registry/kw-method-ret)
(def sb-method-ret op-registry/sb-method-ret)
;; the type a `.method` on a receiver of proven type `tt` answers, or nil for
;; "nothing proven" (which the caller reads as :any).
(defn interop-ret-type [tt m]
  (cond
    (= tt :str) (get str-method-ret m)
    (= tt :kw) (get kw-method-ret m)
    (= tt :sb) (get sb-method-ret m)
    :else nil))
;; Only join: every other clojure.string transform answers nil for a nil s
;; (stdlib/clojure/string.clj), so typing it :str would let string? fold to
;; true and the all-string str path and the string interop natives take a nil.
(def string-ns-ret-fns op-registry/string-ns-ret-fns)

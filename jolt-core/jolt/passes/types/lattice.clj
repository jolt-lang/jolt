(ns jolt.passes.types.lattice
  "Structural type lattice for jolt.passes.types: scalar/struct/vec/set/union
  types, join, depth-cap, shape, and the numeric/vector return-fn name sets. Pure
  (no inference state) — the inference + checker in jolt.passes.types build on it."
  (:require [jolt.op-registry :as op-registry]))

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
;;   compound: {:struct {field -> T}}  (raw-get-safe map, field types)
;;             {:vec T}                (vector of T)
;;             {:set T}                (set of T)
;;   scalar:   :num :str :kw :truthy   (all provably non-nil/non-false)
;;             :phm                    (persistent hash map; NOT raw-get-safe)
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
(defn- nilable-wrappable? [t]
  (or (= t :num) (= t :double) (= t :str) (= t :kw) (= t :phm) (= t :truthy)
      (vec-type? t) (set-type? t)))

;; Bounded union types (RFC 0006). A union {:union #{T...}} records
;; that a value is provably one of a small, fixed set of SCALAR types — what
;; differing if-branches used to collapse to :any. It exists so the success
;; checker can reject a use where EVERY member is in the op's error domain
;; ((inc (if c "a" :k))) while still accepting one where any member is valid
;; ((inc (if c 1 "x"))). Scalars only, capped cardinality: the member space is
;; the five scalar tags, so the lattice stays finite and the inter-procedural
;; fixpoint terminates. A union is opaque to every STRUCTURAL predicate
;; (struct-type?/vec-type?/set-type? key on :struct/:vec/:set, which a union
;; lacks), so specialization treats it exactly like :any — codegen is
;; unchanged; only the checker reads inside it.
(def union-cap 4)
(defn scalar-t? [t] (or (= t :num) (= t :str) (= t :kw) (= t :truthy) (= t :phm)))
(defn union-type? [t] (some? (get t :union)))
(defn umembers [t] (get t :union))
(defn union-of
  "Normalize a seq of member types into a lattice value: flatten nested unions,
  keep only scalars (any non-scalar member collapses the whole thing to :any,
  the conservative top), then return the lone member if one, {:union #{...}}
  for 2..cap distinct scalars, or :any past the cap."
  [ts]
  (let [flat (reduce (fn [acc t]
                       (if (union-type? t)
                         (reduce conj acc (umembers t))
                         (conj acc t)))
                     #{} ts)]
    (cond
      (not (every? scalar-t? flat)) :any
      (= 0 (count flat)) :any
      (= 1 (count flat)) (first flat)
      (> (count flat) union-cap) :any
      :else {:union flat})))

(defn subtract-type
  "T where a type predicate whose proven type is EXCLUDED came out false: a
  bounded union loses that member (and :double with :num). A branch that leaves
  nothing is dead, and T is answered unchanged: an empty type would read as a
  proof about code that never runs."
  [t excluded]
  (letfn [(matches? [member]
            (or (= member excluded)
                (and (= excluded :num) (= member :double))))]
    (if (union-type? t)
      (let [remaining (reduce (fn [s member] (if (matches? member) s (conj s member)))
                              #{} (umembers t))]
        (if (empty? remaining) t (union-of remaining)))
      t)))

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
(declare join-with-nil)
(defn- map-nilable-base
  "Apply f to a wrapped nilable base and restore its nil arm; pass other types through."
  [t f]
  (if (and (nilable? t) (contains? t :nilable-base))
    (join-with-nil (f (get t :nilable-base)))
    (f t)))
(defn erase-decl
  "`t` with a declared type, at the top or as a collection's elements, widened
  to :any. A record's declared field types are its own and stay."
  [t]
  (map-nilable-base
    t
    (fn [base]
      (cond (some? (decl-of base)) :any
            (vec-type? base) (mk-vec (erase-decl (velem base)))
            (set-type? base) (mk-set (erase-decl (selem base)))
            :else base))))

(declare join-t)
(defn merge-fields
  "Per-field join of two field maps (a key in only one side joins with :any)."
  [fa fb]
  (let [m1 (reduce (fn [m k] (assoc m k (join-t (get fa k :any) (get fb k :any)))) {} (keys fa))]
    (reduce (fn [m k] (if (get m k) m (assoc m k (join-t (get fa k :any) (get fb k :any))))) m1 (keys fb))))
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
;; :nil is the type of a literal nil. With a struct it forms a NILABLE struct —
;; field reads still bare-index (jrec-field-at falls back to jolt-get on nil), but
;; some?/nil? won't fold and a guard narrows it back to non-nil. With a concrete
;; scalar/string/vector it forms a nilable wrapper whose base type flows through
;; joins and a guard narrows back to the base; anything else still widens to :any.
;; `o` is the other (non-:nil) side of the join.
(defn- join-with-nil [o]
  (cond (= o :nil) :nil
        (nilable? o) o
        (struct-type? o) (assoc o :nilable true)
        (nilable-wrappable? o) {:nilable true :nilable-base o}
        :else :any))
(defn- join-structs [a b]
  (let [same-rec? (and (get a :type) (= (get a :type) (get b :type))
                       (= (get a :shape) (get b :shape)))
        merged (mk-struct (if same-rec?
                            (merge-fields-same-record (sfields a) (sfields b))
                            (merge-fields (sfields a) (sfields b))))
        ;; joining two values of the SAME complete shape / record type preserves
        ;; it — the merged struct has the same key set. Different shapes/types
        ;; (or an incomplete side) drop it, as the layout is no longer proven.
        merged (if (and (get a :shape) (= (get a :shape) (get b :shape)))
                 (assoc merged :shape (get a :shape)) merged)
        merged (if (and (get a :type) (= (get a :type) (get b :type)))
                 (assoc merged :type (get a :type)) merged)
        ;; nilability is contagious: a nilable side makes the join nilable.
        merged (if (or (get a :nilable) (get b :nilable))
                 (assoc merged :nilable true) merged)]
    merged))
;; differing kinds: form a scalar union when both sides reduce to scalars
;; (or scalar unions); anything compound on either side stays :any
(defn- scalar-members [t]
  (cond (union-type? t) (umembers t) (scalar-t? t) #{t} :else nil))
(defn- join-scalars [a b]
  (let [ma (scalar-members a)
        mb (scalar-members b)]
    (if (and ma mb) (union-of (reduce conj ma mb)) :any)))
;; A nilable side joins its base with the other side's base, then keeps the nil arm
;; if the joined base is concrete. Joining through the wrapper preserves
;; "double-or-nil" across if joins and repeated ctor sites.
(defn- join-nilable [a b]
  (let [j (join-t (strip-nilable a) (strip-nilable b))]
    (if (or (= j :any) (= j :nil) (nilable? j)) j (join-with-nil j))))
(defn- join-values [a b]
  (cond
    (and (struct-type? a) (struct-type? b)) (join-structs a b)
    (and (vec-type? a) (vec-type? b)) (mk-vec (join-t (velem a) (velem b)))
    (and (set-type? a) (set-type? b)) (mk-set (join-t (selem a) (selem b)))
    :else (join-scalars a b)))
(defn join-t [a b]
  (cond
    (= a b) a
    (nil? a) b
    (nil? b) a
    (or (bottom? a) (bottom? b)) (join-bottom a b)
    (or (= a :nil) (= b :nil)) (join-with-nil (if (= a :nil) b a))
    (or (nilable? a) (nilable? b)) (join-nilable a b)
    ;; :double is a flonum refinement of :num: two doubles stay :double (caught by
    ;; = above), but a double joined with anything else loses the flonum guarantee
    ;; and widens to :num before joining — so a param is :double only when EVERY
    ;; contributing value is a flonum, which is what makes the hintless fl-op sound.
    (or (= a :double) (= b :double))
      (join-t (if (= a :double) :num a) (if (= b :double) :num b))
    :else (join-values a b)))
(defn join [a b] (join-t a b))
;; depth cap (RFC 0005): truncate a type below depth d to :any, so recursive data
;; can't make an infinite type and the inter-procedural fixpoint stays finite.
(def type-depth 4)
(defn cap [t d]
  (map-nilable-base
    t
    (fn [base]
      (cond
        (<= d 0) (if (or (struct-type? base) (vec-type? base) (set-type? base)) :any base)
        (struct-type? base)
          ;; capping truncates VALUES below depth d, but the KEY SET is unchanged, so
          ;; a complete :shape survives — keep it so nested/container field reads can
          ;; still bare-index. cap recurses into fields, so a nested
          ;; shaped value (a vec3 inside a hit-info) keeps its own :shape too.
          (let [capped (mk-struct (reduce (fn [m k] (assoc m k (cap (get (sfields base) k) (dec d))))
                                          {} (keys (sfields base))))
                ;; the record :type tag (and :shape) are independent of field-value
                ;; depth, so they survive truncation — a record read from a deep
                ;; container keeps its identity, so devirtualization, record? folding,
                ;; and the record fast path still fire on it.
                capped (if (get base :shape) (assoc capped :shape (get base :shape)) capped)
                capped (if (get base :type) (assoc capped :type (get base :type)) capped)
                capped (if (nilable? base) (assoc capped :nilable true) capped)]
            capped)
        (vec-type? base) (mk-vec (cap (velem base) (dec d)))
        (set-type? base) (mk-set (cap (selem base) (dec d)))
        :else base))))
;; raw-get-safe (a struct / record): a struct type. The field type of key
;; k, if known, else :any.
(defn struct-safe? [t] (struct-type? t))
;; A field read off a NILABLE struct may yield nil (the receiver itself might be
;; nil), so the field's own type is joined with :nil. Concrete scalar/container
;; fields keep a nilable wrapper; a RECORD field likewise stays a nilable record,
;; which is what lets a recursive walker over a record-or-nil child (a tree walk)
;; keep proving its layout instead of falling off to :any. A guard narrows the
;; receiver to non-nil first (strip-nilable), after which the real field types flow.
(defn field-type [t k]
  (if (struct-type? t)
    (let [ft (get (sfields t) k :any)]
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
;; a value provably neither nil nor false — the back end only builds a struct
;; (vs a phm) when every value is non-nil/non-false, so a map literal is a struct
;; only when all its values have such a type. Collections are non-nil.
(defn truthy-type? [t]
  (or (= t :num) (= t :double) (= t :str) (= t :kw) (= t :truthy) (= t :phm)
      (and (struct-type? t) (not (get t :nilable)))   ; a nilable struct may be nil
      (vec-type? t) (set-type? t)))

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
;;   Predicates are NOT here. :truthy means "provably neither nil nor false", and
;;   (.isEmpty s) is exactly the expression that returns false — mapping a
;;   boolean-returning method to :truthy would let some?/if-folding treat a false
;;   as a value. They stay :any.
;;
;;   .getNamespace is NOT here. It answers nil for an unqualified keyword (the
;;   keyword arm emits (or (keyword-t-ns t) jolt-nil)), and :str claims non-nil.
;;
;; Methods answering a char, an array or a builder are absent for the plainer
;; reason that the lattice has no type for them.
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

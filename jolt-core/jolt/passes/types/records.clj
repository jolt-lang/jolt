(ns jolt.passes.types.records
  "Record struct types for jolt.passes.types: a record's struct TYPE built from its
  shape-registry entry and declared field hints, the inferred-field-type box an
  untagged field reads, and the ctor-site field-join bookkeeping the
  whole-program fixpoint folds into per-record field types. Pure over the
  lattice — no inference walk — so jolt.passes.types and the narrowing rules
  (jolt.passes.types.narrow) both build on it."
  (:require [jolt.host :refer [type-factory?]]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer
             [struct-type? mk-struct vec-type? mk-items velem set-type? mk-set selem
              join nilable? strip-nilable decl kinds-of]]))

;; inferred record field types: ctor-key "ns/->Name" -> {field-kw -> type}. Each
;; field's type is the CLOSED join of its ctor-argument types across every reachable
;; (->Ctor ...) site, derived by wp-infer! A field every ctor site fills with a
;; flonum -> :double (reads unbox); a record-or-nil field -> nilable record (guarded
;; reads narrow to the direct accessor); a conflicting/escaping/mutable field is
;; absent here (reads :any). Consulted by record-type-from-entry for UNTAGGED fields.
;; The field-types atom the walk reads for an UNTAGGED record field. Bound per
;; read context to the unit's lean :field-types (the default) or its rich
;; :rich-field-types (while contagion-specialize-arity runs). field-type-from-tag
;; reads it; unbound (nil) it reads no inferred types, so a missed binding site
;; only widens a field to :any (a perf, not a correctness, effect).
(def ^:dynamic *field-type-box* nil)
;; When bound to an atom, every inferred field type a read takes from the box is
;; recorded in it, {[ctor-key field-kw] type-or-nil}: the whole-program fixpoint
;; keeps a walk's result across field rounds only while those reads still answer
;; the same (jolt.passes.types.program wp-entry-matches?).
(def ^:dynamic *field-type-reads* nil)

;; "ns/->Name" -> "ns/map->Name", the record's other constructor fn.
(defn map-ctor-key [ctor-key]
  (let [i (.indexOf ^String ctor-key "/->")]
    (str (.substring ^String ctor-key 0 (inc i)) "map" (.substring ^String ctor-key (inc i)))))
(defn factory-entry
  "The entry in SHAPES of the type whose factory the var FNODE names was given, or nil. A
  program can def ->T anew, and what that one makes is its own business."
  [shapes fnode]
  ;; the key is a fresh string, so it is built only for a table that has entries
  (when (pos? (count shapes))
    (let [shape (get shapes (str (get fnode :ns) "/" (get fnode :name)))]
      (when (and shape (type-factory? nil (get fnode :ns) (get fnode :name))) shape))))
(defn factory-shape
  "The entry in SHAPES of the type that a call of FNODE, a :var node, with N arguments is
  sure to make one of, or nil."
  [shapes fnode n]
  (when-not (get fnode :held)
    (let [shape (factory-entry shapes fnode)]
      (when (and shape (= n (count (get shape :fields)))) shape))))
(defn- munged [s] (apply str (map (fn [c] (if (= c \-) \_ c)) s)))
(defn class-ctor-key
  "The ctor-key of the record or deftype in SHAPES whose class is named CLASS, or nil. A
  class name may spell its namespace munged."
  [shapes class]
  (let [dot (if class (.lastIndexOf ^String class ".") -1)
        ck (when (pos? dot) (str (subs class 0 dot) "/->" (subs class (inc dot))))]
    (cond (contains? shapes ck) ck
          (and ck (not (neg? (.indexOf ^String class "_"))))
          (some (fn [e] (when (= class (munged (get (val e) :type))) (key e))) shapes)
          :else nil)))
;; join one ctor site's positional arg types into the per-pass accumulator.
(defn join-ctor-args [joins ctor-key fields argtypes]
  (let [cur (or (get joins ctor-key) (vec (repeat (count fields) nil)))]
    (assoc joins ctor-key
           (vec (for [i (range (count cur))]
                  (let [c (nth cur i) a (nth argtypes i nil)]
                    (cond (nil? c) a (nil? a) c :else (join c a))))))))

;; build a record's struct TYPE from its registry entry, resolving each field's
;; declared type hint against `shapes` ("ns/->Name" -> entry).
(declare record-type-from-entry)
;; the type inference gave a field, or nil
(defn- inferred-field-type [ctor-key field-kw]
  (when-let [box *field-type-box*]
    (let [t (get-in @box [ctor-key field-kw])]
      (when-let [rd *field-type-reads*] (swap! rd assoc [ctor-key field-kw] t))
      t)))
;; the type a field reads back as. A declared primitive hint always wins
;; (the ctor casts the arg). An UNTAGGED field takes the inferred join of every write
;; from the unit lean field types (or :any), and so does one tagged with a record type (its
;; ctor-key): the constructor stores whatever it is given, so the hint proves nothing. Where
;; the join is that record, the hint has what the join leaves out (shallow-struct), the
;; types of the record's own fields, so a Vec3 stored in a Ray field reads back as Vec3 and
;; nested-record code proves its reads. Depth-bounded so a self/cyclic-referencing record
;; type can't loop.
;;
;; The scalar tags arrive already normalized by chez-resolve-field-tag
;; (host/chez/records.ss): "double", the other primitives (a number is :num, the
;; lattice having no long), "num", "str" and "kw". The point of "str"/"kw" is that a field read now carries its declared
;; type to the interop path — (.length (:nm p)) on a ^String field emits the
;; string native with no runtime string? test. Declared, not proven: the
;; constructor doesn't check the value, so nothing else trusts it (lattice decl).
(defn- field-type-from-tag [tag depth shapes ctor-key field-kw]
  (cond
    (<= depth 0) :any
    (= tag "double") :double
    (contains? #{"num" "long" "int" "short" "byte" "float"} tag) :num
    (= tag "str") (decl :str)
    (= tag "kw") (decl :kw)
    (nil? tag) (or (inferred-field-type ctor-key field-kw) :any)
    (get shapes tag) (let [e (get shapes tag)
                           t (or (inferred-field-type ctor-key field-kw) :any)]
                       (if (= (get e :type) (get (strip-nilable t) :type))
                         (cond-> (record-type-from-entry e tag depth shapes)
                           (nilable? t) (assoc :nilable true))
                         t))
    :else :any))
;;
;; A deftype's entry (no :record) types its value by tag alone: :type still
;; drives devirtualization and instance? narrowing, but a deftype has no key
;; lookup of its own (records.ss jrec-ref), so (:field t) is not a read of the
;; field. Its struct type therefore carries no field types and no :shape — the
;; back end bare-indexes a keyword lookup only through a :shape, and field-type
;; answers :any for a key the struct does not list.
(def ^:private deftype-kinds (k/mask :object))
(defn record-type-from-entry [rs ctor-key depth shapes]
  (if-not (get rs :record)
    (assoc (mk-struct {}) :type (get rs :type) :kinds deftype-kinds)
    (let [fields (get rs :fields)
          tags (get rs :tags)
          fmap (reduce (fn [m i]
                         (let [fw (nth fields i)]
                           (assoc m fw (field-type-from-tag (when tags (nth tags i))
                                                             (dec depth) shapes ctor-key fw))))
                       {} (range (count fields)))]
      (assoc (mk-struct fmap) :shape (vec fields) :type (get rs :type)))))

;; a struct type carrying a defrecord/deftype :type tag
(defn record-t? [t] (and (struct-type? t) (some? (get t :type))))

;; fold a pass's positional ctor-arg joins into a {ctor-key {field-kw type}} map,
;; dropping demoted/escaped records and demoted fields (they read :any; see
;; jolt.passes.types.fields) and :any/conflicting fields (the sound default — a conflicting join unboxes nothing). Field types are
;; projected to a SHALLOW form (type + shape + kinds + nilable, no nested :struct) — a deep
;; nilable-Node would embed Node (which re-embeds nilable-Node), deepening each
;; fixpoint round and never value-equaling, so the field-type loop wouldn't converge.
;; The shallow form is stable and all the read/mark machinery needs (it keys off
;; :type/:shape/:nilable, not nested fields — a nilable struct's subfields read :any).
(defn- shallow-struct [t]
  (let [base {:type (get t :type) :struct {} :shape (get t :shape)}
        ks (kinds-of (strip-nilable t))
        base (if (= ks (kinds-of base)) base (assoc base :kinds ks))]
    (if (nilable? t) (assoc base :nilable true) base)))
(defn- shallow-field-type* [t rich?]
  (cond
    ;; Option B: only a genuine all-flonum ctor-arg join unboxes. A :num (integer/
    ;; mixed) join reads :any, so flonum arithmetic over it stays generic — dbl
    ;; contagion is reserved for :double fields (the all-flonum->:double spec).
    (= t :double) t
    (= t :num) (if rich? t :any)
    (struct-type? t) (shallow-struct t)
    ;; a nilable scalar or vector keeps its wrapper, so a guarded read narrows and
    ;; specializes; an unguarded one stays opaque (no fl op or string native on
    ;; nil). Its base follows the rules above, a vector's elements included.
    (nilable? t)
    (let [b (strip-nilable t)]
      (cond (= b :num) (if rich? t :any)
            (vec-type? b) (join :nil (mk-items (shallow-field-type* (velem b) rich?) (kinds-of b)))
            (set-type? b) (join :nil (mk-set (shallow-field-type* (selem b) rich?)))
            :else t))
    :else :any))
(defn shallow-field-type [t] (shallow-field-type* t false))
;; The field types that SHAPES' ^Record hints declare, as derive-field-types would answer
;; them: what the whole-program fixpoint starts from. A field written from another of the
;; same hint, (->Ray (:origin r) d), reads :any in a round that knows neither, and keeps
;; that. A hint stays only while every write bears it out, as any other field type does.
(defn hinted-field-types [shapes]
  (reduce-kv
    (fn [m ctor-key e]
      (reduce (fn [m [field-kw tag]]
                (if-let [te (get shapes tag)]
                  (assoc-in m [ctor-key field-kw] (shallow-field-type (record-type-from-entry te tag 1 shapes)))
                  m))
              m (when (get e :record) (map vector (get e :fields) (get e :tags)))))
    {} shapes))
;; the rich variant keeps :num, so a specialized clone's :num field reads type :num
;; and dbl-arith? contagions them beside a proven :double operand (the invariant).
;; Feeds the rich field types only; never the shared path.
(defn shallow-field-type-rich [t] (shallow-field-type* t true))
(defn derive-field-types [shapes joins demoted escaped shallow]
  (reduce-kv
    (fn [m ctor-key argts]
      (if (or (contains? demoted ctor-key) (contains? escaped ctor-key)
              (contains? escaped (map-ctor-key ctor-key)))
        m
        (let [fields (get-in shapes [ctor-key :fields])]
          (reduce (fn [m2 i]
                    (let [fw (nth fields i nil) t (nth argts i nil)]
                      (if (and fw t (not= t :any) (not (contains? demoted fw)))
                        (assoc-in m2 [ctor-key fw] (shallow t)) m2)))
                  m (range (count argts))))))
    {} joins))

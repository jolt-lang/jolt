(ns jolt.passes.types.fields
  "Every way a program gives a record's field a value, for the closed join behind
  an inferred field type (jolt.passes.types.records derive-field-types). A typed
  field reads with no check, so a value the join missed is an fl op over a
  string, or a slot read off one: each write either joins the type it stores or
  demotes what it might store to.

  A write is a vector. [:join ctor-key fields types] gives the fields those types
  (nil for one it does not touch). [:demote x] drops x from inference: a ctor-key
  is the whole record, a keyword that field of every record.

  A constructor call and an assoc of a literal key onto a proven record say what
  they write. Any other write needs the field's keyword as a value, so a keyword
  the program spells anywhere but as a lookup key demotes the field it names
  (literal-field-keys): (swap! a assoc :x 1), (update r :x f), (merge r {:x 1}),
  (into r [[:x 1]]). A key the program computes is followed only onto a proven
  record (open-write-demotes).

  Pure over IR and types; the inference walk (jolt.passes.types) applies the
  writes."
  (:require [jolt.ir :refer [reduce-ir-children]]
            [jolt.passes.fold :refer [kw-callee? get-callee?]]
            [jolt.passes.types.lattice :refer [union-type? umembers]]
            [jolt.passes.types.records :refer [record-t? join-ctor-args]]))

(defn- const-kw? [n] (and (= :const (get n :op)) (keyword? (get n :val))))
(defn- core-name [fnode]
  (when (and (= :var (get fnode :op)) (= "clojure.core" (get fnode :ns)))
    (get fnode :name)))

;; --- keywords in value position ----------------------------------------------
;; clojure.core calls whose literal keyword argument is only compared or looked
;; up, so it reaches no key of a new map.
(def ^:private key-readers
  #{"contains?" "find" "dissoc" "=" "not=" "identical?" "keyword-identical?" "comp" "juxt"})
;; ...and those that call a keyword in first position as a fn.
(def ^:private key-fn-takers
  #{"map" "mapv" "mapcat" "keep" "filter" "filterv" "remove" "run!" "some" "every?"
    "not-any?" "not-every?" "sort-by" "group-by" "partition-by" "min-key" "max-key"
    "take-while" "drop-while" "map-indexed" "reduce"})

(defn- drop-kw-args [args drop?]
  (keep-indexed (fn [i a] (when-not (and (const-kw? a) (drop? i)) a)) args))

(defn- value-args
  "The args of an :invoke, less the literal keywords that are only lookup keys."
  [node]
  (let [f (get node :fn) args (get node :args) cn (core-name f)]
    (cond
      (get-callee? f) (drop-kw-args args (fn [i] (= i 1)))
      ;; a keyed assoc is a write its own site accounts for (assoc-writes)
      (= cn "assoc") (drop-kw-args args odd?)
      (contains? key-readers cn) (drop-kw-args args (constantly true))
      (contains? key-fn-takers cn) (drop-kw-args args zero?)
      ;; a record's own field list, in the def a defrecord expands to
      (= cn "make-deftype-ctor") []
      :else args)))

(defn- note-key [fields acc k] (if (and (keyword? k) (contains? fields k)) (conj acc k) acc))

(defn- value-keys [fields acc node]
  (let [walk (fn [a n] (value-keys fields a n))]
    (case (get node :op)
      :const (note-key fields acc (get node :val))
      :quote (reduce (fn [a x] (note-key fields a x)) acc
                     (tree-seq coll? seq (get node :form)))
      :invoke (let [f (get node :fn)
                    acc (if (kw-callee? f) acc (walk acc f))]
                (reduce walk acc (value-args node)))
      (reduce-ir-children walk acc node))))

(defn literal-field-keys
  "The field keywords of SHAPES that NODES spell as values rather than lookup keys."
  [nodes shapes]
  (let [fields (reduce-kv (fn [s _ e] (if (get e :record) (into s (get e :fields)) s)) #{} shapes)]
    (if (empty? fields) #{} (reduce (fn [a n] (value-keys fields a n)) #{} nodes))))

;; --- writes at a call site ----------------------------------------------------
(defn- munged [s] (apply str (map (fn [c] (if (= c \-) \_ c)) s)))

(defn- class-ctor-key
  "The ctor-key of the record whose type tag is TAG, which a class name may spell
  with its namespace munged, or nil."
  [shapes tag]
  (when tag
    (some (fn [e] (let [t (get (val e) :type)]
                    (when (and t (or (= t tag) (= (munged t) tag))) (key e))))
          shapes)))

(defn- demote-records [shapes types]
  (keep (fn [t] (when (record-t? t)
                  (when-let [ck (class-ctor-key shapes (get t :type))] [:demote ck])))
        types))

;; Could a key of type T be a keyword?
(defn- maybe-key? [t]
  (if (union-type? t)
    (boolean (some maybe-key? (umembers t)))
    (not (or (= t :num) (= t :double) (= t :str)))))

(defn- ctor-writes [ck entry types]
  (let [fields (get entry :fields)]
    (if (= (count types) (count fields)) [[:join ck fields types]] [[:demote ck]])))

;; (assoc c k v ...): each pair on its own.
(defn- assoc-writes [shapes args types]
  (let [coll-t (nth types 0)
        ck (when (record-t? coll-t) (class-ctor-key shapes (get coll-t :type)))
        fields (when ck (get-in shapes [ck :fields]))]
    (mapcat (fn [i]
              (let [k (nth args i) v (nth types (inc i))]
                (cond
                  (and (const-kw? k) ck)
                  [[:join ck fields (mapv (fn [f] (when (= f (get k :val)) v)) fields)]]
                  (const-kw? k) [[:demote (get k :val)]]
                  (and ck (maybe-key? (nth types i))) [[:demote ck]]
                  :else nil)))
            (range 1 (dec (count args)) 2))))

;; Core fns that store under keys they are handed as data, and the arguments that
;; may be the record they store to. `update` and the -in forms only when the key
;; is computed: a literal one is in literal-field-keys.
(defn- open-write-demotes [cn args shapes types]
  (cond
    (or (= cn "conj") (= cn "into")) (demote-records shapes (take 1 types))
    (or (= cn "merge") (= cn "merge-with") (= cn "reduce-kv")) (demote-records shapes types)
    (and (or (= cn "update") (= cn "update-in") (= cn "assoc-in")) (> (count args) 1)
         (let [k (nth args 1)]
           (not (or (const-kw? k)
                    (and (= :vector (get k :op)) (every? const-kw? (get k :items)))))))
    (demote-records shapes (take 1 types))
    :else nil))

(def ^:private writer-fns
  #{"assoc" "conj" "into" "merge" "merge-with" "update" "update-in" "assoc-in"})

(defn call-writes
  "The field writes of a call of FNODE with ARGS of TYPES."
  [fnode args types shapes]
  (if (= :host-static (get fnode :op))
    ;; (T/create m) builds the record from an untyped map, as map->T does
    (when (= "create" (get fnode :member))
      (when-let [ck (class-ctor-key shapes (get fnode :class))] [[:demote ck]]))
    (let [nm (get fnode :name)
          entry (get shapes (str (get fnode :ns) "/" nm))
          cn (core-name fnode)]
      (cond
        entry (ctor-writes (str (get fnode :ns) "/" nm) entry types)
        (and nm (.startsWith ^String nm "map->"))
        (let [ck (str (get fnode :ns) "/->" (.substring ^String nm 5))]
          (when (contains? shapes ck) [[:demote ck]]))
        (and (= cn "assoc") (> (count args) 2)) (assoc-writes shapes args types)
        ;; (reduce conj r kvs), (apply assoc r kvs): the writer runs on what
        ;; this call hands it
        (some (fn [a] (contains? writer-fns (core-name a))) args) (demote-records shapes types)
        cn (open-write-demotes cn args shapes types)
        :else nil))))

(defn new-writes
  "The field writes of (new CLASS args...)."
  [class types shapes]
  (when-let [ck (class-ctor-key shapes class)]
    (ctor-writes ck (get shapes ck) types)))

;; --- what the writes say together ---------------------------------------------
(defn fold-writes
  "{:joins {ctor-key -> [field type or nil ...]} :demotes #{x ...}} of WRITES."
  [writes]
  (reduce (fn [acc w]
            (case (nth w 0)
              :join (update acc :joins join-ctor-args (nth w 1) (nth w 2) (nth w 3))
              :demote (update acc :demotes conj (nth w 1))))
          {:joins {} :demotes #{}} writes))

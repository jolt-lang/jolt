(ns jolt.passes.types.kinds
  "The kinds of value there are, as bits. Every value is of exactly one kind, so
  what an expression may hold is a mask, the join of two types ors their masks,
  and an argument is certain to be rejected when its mask has no bit in common
  with the kinds the callee takes.

  A value's kind is the first of these it answers to:

    :nil :false :true
    :double    a flonum
    :number    any other number, a Float included
    :char :string :keyword :symbol
    :vector :seq :map :set    jolt's own collections
    :fn        a function (fn?)
    :record    a defrecord instance
    :object    everything else: a deftype instance whatever it implements, an
               array, an atom, a var, a regex, a class, a transient, ...

  So :object says only that a value is none of the others. A deftype may
  implement any interface, which is why a fn that asks for one takes :object and
  :record too, while one that asks for a number does not.")

(def names
  "The kinds, least significant bit first."
  [:nil :false :true :double :number :char :string :keyword :symbol
   :vector :seq :map :set :fn :record :object])

(def ^:private bit-of
  (nth (reduce (fn [[m bit] nm] [(assoc m nm bit) (* 2 bit)]) [{} 1] names) 0))

(defn mask
  "The mask of the kinds named."
  [& ks]
  (reduce (fn [m k] (bit-or m (get bit-of k))) 0 ks))

(defn without
  "Mask M less the kinds in mask GONE."
  [m gone]
  (bit-and m (bit-not gone)))

(def all (apply mask names))
(def nil-kind (mask :nil))
(def falsy (mask :nil :false))
(def truthy (without all falsy))
(def bools (mask :false :true))
(def numbers (mask :double :number))

(defn overlap?
  "Do masks A and B have a kind in common?"
  [a b]
  (not (zero? (bit-and a b))))

(defn within?
  "Is every kind of mask A one of mask B's? Not so of an empty A, the mask of code
  that answers nothing."
  [a b]
  (and (not (zero? a)) (zero? (without a b))))

(defn members
  "The names of the kinds in mask M, in bit order."
  [m]
  (filterv (fn [k] (overlap? m (get bit-of k))) names))

(def ^:private groups
  (into [nil-kind bools numbers] (map bit-of (drop 5 names))))
(defn parts
  "Mask M split into what a person counts as one kind: its booleans, its numbers and
  each of the others."
  [m]
  (filterv pos? (map (fn [g] (bit-and m g)) groups)))

;; --- predicates ------------------------------------------------------------------
;; A core type predicate, as [the kinds it may answer true for, the kinds it may
;; answer false for]. One that asks for an interface may answer either for an object,
;; and for a record too unless it asks for a kind of collection a record never is.
;; One that asks more than the kind (list?, integer?) may answer false for the kind
;; it asks about. `make rettype` checks each against the runtime.
(def predicates
  (let [exactly (fn [& ks] (let [m (apply mask ks)] [m (without all m)]))
        object (mask :object)
        open (mask :record :object)
        collection (fn [& ks] (let [m (apply mask ks)] [(bit-or m object) (without all m)]))
        interface (fn [& ks] (let [m (apply mask ks)] [(bit-or m open) (without all m)]))
        among (fn [& ks] [(apply mask ks) all])]
    (into
      {"nil?" (exactly :nil) "some?" [(without all nil-kind) nil-kind]
       "not" (exactly :nil :false) "boolean" [truthy falsy]
       "true?" (exactly :true) "false?" (exactly :false) "boolean?" (exactly :false :true)
       "number?" (exactly :double :number) "double?" (exactly :double)
       "float?" [numbers (without all (mask :double))]
       "char?" (exactly :char) "string?" (exactly :string)
       "keyword?" (exactly :keyword) "symbol?" (exactly :symbol) "ident?" (exactly :keyword :symbol)
       "record?" (exactly :record)
       "vector?" (collection :vector) "seq?" (collection :seq) "set?" (collection :set)
       "map?" (collection :map :record) "associative?" (collection :vector :map :record)
       "coll?" (collection :vector :seq :map :set :record)
       "list?" (among :seq :object) "sorted?" (among :map :set :object)
       "sequential?" (interface :vector :seq)
       "fn?" (interface :fn) "ifn?" (interface :keyword :symbol :vector :map :set :fn)
       "map-entry?" (among :vector :record :object)
       "simple-keyword?" (among :keyword) "qualified-keyword?" (among :keyword)
       "simple-symbol?" (among :symbol) "qualified-symbol?" (among :symbol)
       "simple-ident?" (among :keyword :symbol) "qualified-ident?" (among :keyword :symbol)}
      (concat
        (for [p ["integer?" "int?" "nat-int?" "pos-int?" "neg-int?" "ratio?" "decimal?" "rational?"]]
          [p (among :number)])
        (for [p ["delay?" "future?" "var?" "volatile?" "uuid?" "bytes?" "class?" "reduced?"]]
          [p (among :object)])))))

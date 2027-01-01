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
(def user
  "The kinds a user's type can be of."
  (mask :record :object))
(def keyed
  "The kinds a keyword can be looked up in and found; in any other it is not there."
  (mask :map :set :record :object))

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

(defn of
  "The kind of a literal's value V, as a mask, or nil when V is of none a literal has."
  [v]
  (cond (nil? v) nil-kind
        (boolean? v) (mask (if v :true :false))
        (double? v) (mask :double)
        (number? v) (mask :number)
        (char? v) (mask :char)
        (string? v) (mask :string)
        (keyword? v) (mask :keyword)
        (symbol? v) (mask :symbol)
        (vector? v) (mask :vector)
        (seq? v) (mask :seq)
        :else nil))

;; --- predicates ------------------------------------------------------------------
;; What a test of a value's type answers, as [the kinds it may answer true for, the
;; kinds it may answer false for]. One that asks for an interface may answer either for
;; an object, and for a record too unless it asks for a kind of collection a record
;; never is. One that asks more than the kind (list?, integer?) may answer false for
;; the kind it asks about. `make rettype` checks each against the runtime.
(defn- exactly [& ks] (let [m (apply mask ks)] [m (without all m)]))
(defn- collection [& ks] (let [m (apply mask ks)] [(bit-or m (mask :object)) (without all m)]))
(defn- interface [& ks] (let [m (apply mask ks)] [(bit-or m user) (without all m)]))
(defn- among [& ks] [(apply mask ks) all])
(defn- rows
  "TABLE, [[row names] ..], as {name row}."
  [table]
  (into {} (for [[row nms] table nm nms] [nm row])))

(def predicates
  "The core type predicates, by name."
  (merge
    {"nil?" (exactly :nil) "some?" [(without all nil-kind) nil-kind]
     "not" (exactly :nil :false) "boolean" [truthy falsy]
     "float?" [numbers (without all (mask :double))]}
    (rows
      [[(exactly :true) ["true?"]] [(exactly :false) ["false?"]] [(exactly :false :true) ["boolean?"]]
       [(exactly :double :number) ["number?"]] [(exactly :double) ["double?"]]
       [(exactly :char) ["char?"]] [(exactly :string) ["string?"]]
       [(exactly :keyword) ["keyword?"]] [(exactly :symbol) ["symbol?"]]
       [(exactly :keyword :symbol) ["ident?"]] [(exactly :record) ["record?"]]
       [(collection :vector) ["vector?" "indexed?"]] [(collection :seq) ["seq?"]] [(collection :set) ["set?"]]
       [(collection :map :record) ["map?"]] [(collection :vector :map :record) ["associative?"]]
       [(collection :vector :seq :map :set :record) ["coll?"]]
       [(collection :nil :string :vector :seq :map :set :record) ["seqable?"]]
       [[(mask :vector :seq :map :set :record :object) (without all (mask :vector :map :set :record))] ["counted?"]]
       [[(mask :vector :map :set :object) (without all (mask :vector))] ["reversible?"]]
       [(interface :vector :seq) ["sequential?"]] [(interface :fn) ["fn?"]]
       [(interface :keyword :symbol :vector :map :set :fn) ["ifn?"]]
       [(among :seq :object) ["list?"]] [(among :seq :record :object) ["chunked-seq?"]]
       [(among :map :set :object) ["sorted?"]]
       [(among :vector :record :object) ["map-entry?"]]
       [(among :keyword) ["simple-keyword?" "qualified-keyword?"]]
       [(among :symbol) ["simple-symbol?" "qualified-symbol?"]]
       [(among :keyword :symbol) ["simple-ident?" "qualified-ident?"]]
       [(among :number) ["integer?" "int?" "nat-int?" "pos-int?" "neg-int?" "ratio?" "decimal?" "rational?"]]
       [(among :record :object) ["future?"]]
       [(among :object) ["delay?" "var?" "volatile?" "uuid?" "uri?" "bytes?" "class?" "reduced?"]]])))

(def classes
  "What instance? answers of the classes a program asks about most, by full name. Of any
  other class it says only that no instance is nil."
  (rows
    [[(exactly :string) ["java.lang.String"]]
     [(exactly :double) ["java.lang.Double"]]
     [(exactly :char) ["java.lang.Character"]]
     [(exactly :false :true) ["java.lang.Boolean"]]
     [(exactly :keyword) ["clojure.lang.Keyword"]]
     [(exactly :symbol) ["clojure.lang.Symbol"]]
     [(among :number) ["java.lang.Long" "java.lang.Integer" "java.lang.Short" "java.lang.Byte"
                       "java.lang.Float" "clojure.lang.BigInt" "clojure.lang.Ratio"]]
     ;; a proxy can be one of these
     [(collection :double :number) ["java.lang.Number"]]
     [(among :number :object) ["java.math.BigInteger" "java.math.BigDecimal"]]
     [(interface :string) ["java.lang.CharSequence"]]
     [(interface :keyword :symbol) ["clojure.lang.Named"]]
     [(interface :fn) ["clojure.lang.Fn"]]
     [(interface :keyword :symbol :vector :map :set :fn)
      ["clojure.lang.IFn" "java.lang.Runnable" "java.util.concurrent.Callable"]]
     [(interface :vector) ["clojure.lang.IPersistentVector"]]
     [(interface :seq) ["clojure.lang.ISeq"]]
     [(interface :set) ["clojure.lang.IPersistentSet" "java.util.Set"]]
     [(interface :vector :seq) ["clojure.lang.Sequential" "java.util.List"]]
     [(interface :vector :seq :set) ["java.util.Collection"]]
     [(collection :map :record) ["clojure.lang.IPersistentMap" "java.util.Map"]]
     [(collection :vector :map :record) ["clojure.lang.Associative" "clojure.lang.ILookup"]]
     [(collection :vector :seq :map :set :record)
      ["clojure.lang.IPersistentCollection" "clojure.lang.Seqable" "java.lang.Iterable"]]
     [(collection :record) ["clojure.lang.IRecord"]]
     [(among :vector :object) ["clojure.lang.PersistentVector" "clojure.lang.APersistentVector"]]
     [(among :seq :object) ["clojure.lang.LazySeq" "clojure.lang.PersistentList" "clojure.lang.Cons"]]
     [(among :vector :record :object) ["clojure.lang.MapEntry" "clojure.lang.IMapEntry" "java.util.Map$Entry"]]
     [(among :record :object) ["clojure.lang.IDeref" "clojure.lang.IAtom" "clojure.lang.Atom" "clojure.lang.Var"
                               "java.lang.Throwable" "java.lang.Exception" "clojure.lang.ExceptionInfo"
                               "java.lang.Class" "java.util.UUID" "java.util.Date" "java.util.regex.Pattern"
                               "java.io.File" "java.net.URI"]]]))
(defn class-named
  "The class of `classes` that NM names, in full or as a program that imports nothing may
  name it, or nil."
  [nm]
  (some (fn [package] (let [full (str package nm)] (when (contains? classes full) full)))
        ["" "java.lang." "java.math." "java.util.concurrent."]))

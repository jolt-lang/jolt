(ns jolt.passes.types.signatures
  "What each core fn takes and what it answers, in kinds of value
  (jolt.passes.types.kinds). The checker (jolt.passes.types.check) rejects a call
  with an argument that can be none of the kinds its position takes, and the
  inference types a call by what its callee answers.

  A domain says what a call needs to return at all, whatever the other arguments
  are. A lazy fn needs nothing, since (map inc 5) throws only where it is read, and
  neither does a fn that can leave the argument alone, as (mapv 5 []) does. What a
  user's type can do by implementing an interface counts, so a fn that asks for one
  takes a :record and an :object. `make rettype` runs every row on values of every
  kind.

  A row is a map of
    :takes  a domain for each leading argument, nil for one that may be anything
    :rest   the domain of every argument after those
    :last   the domain of the last argument, whichever that is
    :from   the fewest arguments the domains hold for, when more than one: (+ x)
            and (conj x) answer x, whatever it is
    :nan?   a NaN among the arguments lets the call answer without looking at the rest
    :gives  the type of the call, or a fn from its arguments' types to that. An op
            whose registry row (jolt.op-registry) says what it answers has none. Never
            :double, which an fl op takes unchecked: with-redefs can put any fn here
    :items  for an op the registry says answers a vector, the same for its items

  A domain is {:kinds mask :need what the message says it requires}, and maybe
    :unless the protocol by which a program can make the call accept some other kind
    :upto   the most arguments it holds for"
  (:require [jolt.host :refer [var-redefined?]]
            [jolt.ir :refer [core-callee]]
            [jolt.op-registry :as op-registry]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer
             [kinds-of from-kinds within-kinds? join or-nil strip-nilable
              boolean-t char-t symbol-t map-t fn-t object-t
              vec-type? velem set-type? selem mk-vec mk-set mk-seq cap type-depth]]))

;; --- domains -------------------------------------------------------------------
(defn- domain [need & ks] {:need need :kinds (apply k/mask ks)})
(def ^:private number (domain "a number" :double :number))
(def ^:private integer (domain "an integer" :number))
(def ^:private numeral (domain "a number or a string" :double :number :string))
(def ^:private castable (domain "a number or a character" :double :number :char))
(def ^:private seqable
  (domain "a seqable" :nil :string :vector :seq :map :set :record :object))
(def ^:private countable (assoc seqable :need "a countable collection"))
(def ^:private reducible (assoc seqable :unless "clojure.core.protocols/CollReduce"))
(def ^:private kv-reducible (assoc seqable :unless "clojure.core.protocols/IKVReduce"))
(def ^:private collection (domain "a collection" :nil :vector :seq :map :set :record :object))
(def ^:private associative (domain "a map or a vector" :nil :vector :map :record :object))
(def ^:private a-map (domain "a map" :nil :map :record :object))
(def ^:private a-set (domain "a set" :nil :false :set :record :object))
(def ^:private mergeable (update collection :kinds bit-or (k/mask :false)))
(def ^:private keyed
  (domain "a map, a set, a vector or a string" :nil :string :vector :map :set :record :object))
(def ^:private indexed
  (domain "a vector, a seq or a string" :nil :string :vector :seq :record :object))
(def ^:private stack (domain "a vector or a list" :nil :vector :seq :record :object))
(def ^:private reversible
  (domain "a vector or a sorted collection" :vector :map :set :record :object))
(def ^:private a-vector (domain "a vector" :vector :record :object))
(def ^:private shufflable (domain "a vector, a seq or a set" :vector :seq :set :record :object))
(def ^:private editable (domain "a vector, a map or a set" :vector :map :set :record :object))
(def ^:private an-object (domain "an object" :record :object))
(defn- object [need] (assoc an-object :need need))
(def ^:private a-transient (object "a transient"))
(def ^:private an-atom (object "an atom"))
(def ^:private a-reference (object "a reference"))
(def ^:private a-regex (object "a regex"))
(def ^:private an-array (domain "an array" :nil :record :object))
(def ^:private an-entry (domain "a map entry" :vector :record :object))
(def callable
  (domain "a function" :keyword :symbol :vector :map :set :fn :record :object))
(def ^:private meta-holder
  (domain "a value that can hold metadata" :symbol :vector :seq :map :set :fn :record :object))
(def ^:private string (domain "a string" :string))
(def ^:private maybe-string (domain "a string" :nil :string))
(def ^:private text (domain "a string" :nil :string :record :object))
(def ^:private named (domain "a string, a keyword or a symbol" :string :keyword :symbol :record :object))
(def ^:private qualified (domain "a keyword or a symbol" :keyword :symbol :record :object))

;; --- answers -------------------------------------------------------------------
(def ^:private a-seq (mk-seq :any))
(def ^:private object-kind (k/mask :object))
(def ^:private chars-kinds (k/mask :nil :string))
(def ^:private entries-kinds (k/mask :nil :map))
(def ^:private user-seq-t (from-kinds (k/mask :seq :record :object)))
;; What a transient op answers, and persistent!: a method of a user's own transient
;; may answer nil, or any collection for persistent.
(def ^:private transient-t (from-kinds (k/mask :nil :record :object)))
(def ^:private persistent-t (from-kinds (k/mask :nil :vector :seq :map :set :record :object)))

(defn items-of
  "The type of the items of a collection of type T, :any when nothing is known of
  them: a string holds characters, and a map entries, which are vectors."
  [t0]
  (let [t (strip-nilable t0)]
    (cond (vec-type? t) (velem t)
          (set-type? t) (selem t)
          (= :nil t) :any
          (within-kinds? t chars-kinds) char-t
          (within-kinds? t entries-kinds) (mk-vec :any)
          :else :any)))
(defn- joined-items [ats] (reduce (fn [t at] (join t (items-of at))) :throws ats))
(defn- joined [ats] (reduce join :throws ats))
(defn- first-arg [ats] (if (seq ats) (nth ats 0) :any))

;; A seq over the items of a collection of type T. A user type answers with whatever
;; its own seq, next and more do.
(defn- walk-of [t]
  (if (k/overlap? (kinds-of t) k/user)
    user-seq-t
    (mk-seq (items-of t))))
(defn- walk [ats] (if (seq ats) (walk-of (nth ats 0)) :any))
(defn- walk-or-nil [ats] (if (seq ats) (or-nil (walk ats)) :any))
(defn- seq-of-last [ats] (if (seq ats) (mk-seq (items-of (peek ats))) :any))
(defn- parts-of-last [ats] (if (seq ats) (mk-seq (mk-seq (items-of (peek ats)))) :any))
;; a lazy fn's answer: a transducer where it is called without a collection
(defn- lazy [at-least gives]
  (fn [ats] (cond (< (count ats) at-least) fn-t (fn? gives) (gives ats) :else gives)))

;; T from a fn that answers nil when its first argument is nil, and only then
(defn- unless-nil [t]
  (fn [ats]
    (if (empty? ats)
      :any
      (if (k/overlap? (kinds-of (nth ats 0)) k/nil-kind) (or-nil t) t))))
(def ^:private string-unless-nil (unless-nil :str))

;; The first argument again, or one of its own type. A user type answers with whatever
;; its own method does.
(defn- same [ats]
  (if (empty? ats)
    :any
    (let [t (nth ats 0)] (if (k/overlap? (kinds-of t) k/user) :any t))))

(def ^:private keyword-names (k/mask :string :keyword :symbol))
(defn- keyword-answer [ats]
  (if (empty? ats)
    :any
    (let [ks (kinds-of (nth ats 0))]
      (cond (= 2 (count ats)) :kw
            (= ks k/nil-kind) :nil
            (k/within? ks keyword-names) :kw
            :else (or-nil :kw)))))

;; An element of the first argument: nil when there is none (OR-NIL?), else a throw
;; or what nth was told to answer.
(defn- element [or-nil?]
  (fn [ats]
    (if (empty? ats)
      :any
      (let [t (nth ats 0) el (items-of t)]
        (cond (and (not or-nil?) (= 3 (count ats))) (join el (nth ats 2))
              (or or-nil? (k/overlap? (kinds-of t) k/nil-kind)) (join :nil el)
              :else el)))))

;; --- the rows ------------------------------------------------------------------
(defn- each [row names] (into {} (map (fn [nm] [nm row])) names))

(def ^:private number-rows
  [(each {:rest number} ["-" "/" "inc" "dec" "abs" "mod" "rem" "quot"
                         "unchecked-add" "unchecked-subtract" "unchecked-multiply"
                         "unchecked-inc" "unchecked-dec" "unchecked-negate"])
   (each {:rest number :gives :num} ["-'" "inc'" "dec'"])
   (each {:rest number :from 2} ["+" "*"])
   (each {:rest number :from 2 :gives (fn [ats] (if (= 1 (count ats)) (nth ats 0) :num))} ["+'" "*'"])
   (each {:rest number :from 2 :nan? true} ["min" "max"])
   ;; (< 2 1 x) is false without looking at x
   (each {:takes [number number] :from 2} ["<" "<=" ">" ">=" "=="])
   (each {:takes [number]} ["pos?" "neg?" "zero?"])
   (each {:takes [number] :gives boolean-t} ["NaN?" "infinite?"])
   (each {:rest integer} ["bit-and" "bit-or" "bit-xor"])
   (each {:rest integer :gives :num} ["bit-and-not" "bit-clear" "bit-flip" "bit-set" "bit-not"
                                      "bit-shift-left" "bit-shift-right" "unsigned-bit-shift-right"])
   (each {:takes [integer]} ["even?" "odd?"])
   (each {:takes [(assoc integer :need "a ratio")] :gives :num} ["numerator" "denominator"])
   (each {:takes [castable] :gives :num} ["int" "long" "float" "double" "byte" "short" "unchecked-int"
                                          "unchecked-long" "unchecked-float" "unchecked-double"
                                          "unchecked-byte" "unchecked-short"])
   (each {:takes [castable] :gives char-t} ["char" "unchecked-char"])
   (each {:takes [numeral] :gives :num} ["bigdec" "bigint" "biginteger"])
   (each {:gives :num} ["hash" "compare" "hash-ordered-coll" "hash-unordered-coll"])
   (each {:takes [number] :gives :num} ["rand" "rand-int"])
   {"bit-test" {:rest integer :gives boolean-t}
    "num" {:takes [(domain "a number" :nil :double :number)] :gives first-arg}
    "range" {:rest number :gives (mk-seq :num)}}])

(def ^:private seq-rows
  [(each {:takes [seqable]} ["first" "second" "last" "fnext" "ffirst" "empty?"])
   (each {:takes [seqable] :gives (or-nil a-seq)} ["keys" "vals"])
   (each {:takes [seqable] :gives (or-nil user-seq-t)} ["nfirst" "nthnext"])
   (each {:takes [seqable] :gives seq-of-last} ["reverse" "cycle"])
   (each {:last seqable :gives seq-of-last} ["sort"])
   (each {:last seqable :from 2 :gives seq-of-last} ["sort-by"])
   (each {:takes [nil seqable] :gives boolean-t} ["every?" "not-any?" "not-every?"])
   (each {:takes [seqable] :gives walk-or-nil} ["seq" "next" "nnext"])
   (each {:gives (lazy 2 a-seq)} ["map" "keep" "mapcat" "keep-indexed" "map-indexed"])
   (each {:gives (lazy 2 seq-of-last)} ["filter" "remove" "take" "drop" "take-while" "drop-while"
                                        "take-nth"])
   (each {:gives (lazy 1 seq-of-last)} ["distinct" "dedupe"])
   (each {:gives (lazy 2 parts-of-last)} ["partition-by" "partition-all"])
   (each {:gives (fn [ats] (mk-seq (joined-items ats)))} ["concat" "interleave"])
   (each {:gives (fn [ats] (if (seq ats) (mk-seq (peek ats)) :any))} ["repeat"])
   (each {:gives a-seq} ["iterate" "repeatedly" "flatten" "reductions" "tree-seq" "make-lazy-seq"])
   (each {:takes [nil reducible]} ["mapv"])
   (each {:gives (fn [ats] (if (seq ats) (mk-vec (mk-seq (items-of (peek ats)))) :any))} ["split-at" "split-with"])
   {"count" {:takes [countable]}
    "rest" {:takes [seqable] :gives walk}
    "butlast" {:takes [seqable] :gives (fn [ats] (if (seq ats) (or-nil (seq-of-last ats)) :any))}
    "take-last" {:takes [nil seqable] :gives (fn [ats] (if (seq ats) (or-nil (seq-of-last ats)) :any))}
    "drop-last" {:gives seq-of-last}
    ;; (partition n step pad coll) fills its last part from pad
    "partition" {:gives (fn [ats]
                          (if (seq ats)
                            (mk-seq (mk-seq (join (items-of (peek ats))
                                                  (if (= 4 (count ats)) (items-of (nth ats 2)) :throws))))
                            :any))}
    "interpose" {:gives (lazy 2 (fn [ats] (mk-seq (join (nth ats 0) (items-of (nth ats 1))))))}
    "not-empty" {:takes [seqable] :gives (fn [ats] (if (seq ats) (join :nil (nth ats 0)) :any))}
    "cons" {:takes [nil seqable] :gives (fn [ats] (if (seq ats) (mk-seq (join (nth ats 0) (items-of (peek ats)))) :any))}
    "list" {:gives (fn [ats] (mk-seq (joined ats)))}
    "list*" {:last seqable :gives (fn [ats] (if (next ats) a-seq (walk-or-nil ats)))}
    "sequence" {:last seqable :gives (fn [ats] (if (= 1 (count ats)) (walk ats) a-seq))}
    "some" {:takes [nil seqable]}
    "apply" {:takes [callable] :last seqable :from 2}
    "doall" {:last seqable :gives (fn [ats] (if (seq ats) (peek ats) :any))}
    "dorun" {:last seqable :gives :nil}
    "to-array" {:takes [seqable] :gives object-t}
    ;; reduce goes through a protocol a program can extend to anything
    "reduce" {:last reducible :from 2}
    "transduce" {:last reducible :from 3}
    "reduce-kv" {:last kv-reducible :from 3}
    "run!" {:takes [nil reducible] :gives :nil}}])

(def ^:private coll-rows
  [(each {:takes [associative] :from 3} ["assoc"])
   ;; (nth x -1 y) is y whatever x is
   (each {:takes [(assoc indexed :upto 2) number] :from 2} ["nth"])
   (each {:gives map-t} ["hash-map" "array-map" "sorted-map" "sorted-map-by"])
   (each {:gives (fn [ats] (mk-set (joined ats)))} ["hash-set" "sorted-set"])
   (each {:takes [a-transient] :gives transient-t} ["pop!" "assoc!" "dissoc!"])
   (each {:takes [kv-reducible]} ["update-vals" "update-keys"])
   {"vector" {:items joined}
    "vec" {:takes [seqable] :items (fn [ats] (if (seq ats) (items-of (nth ats 0)) :any))}
    "subvec" {:takes [a-vector number number] :items (fn [ats] (if (seq ats) (items-of (nth ats 0)) :any))}
    "filterv" {:takes [nil reducible] :items (fn [ats] (if (seq ats) (items-of (peek ats)) :any))}
    "set" {:takes [seqable] :gives (fn [ats] (if (seq ats) (mk-set (items-of (nth ats 0))) :any))}
    "shuffle" {:takes [shufflable] :gives (fn [ats] (if (seq ats) (mk-vec (items-of (nth ats 0))) :any))}
    "conj" {:takes [collection] :from 2}
    "into" {:last reducible :from 2}
    "merge" {:takes [mergeable] :from 2}
    "assoc-in" {:takes [associative seqable] :from 3}
    "update" {:takes [associative nil callable] :from 3}
    "update-in" {:takes [associative seqable callable] :from 3}
    "dissoc" {:takes [a-map] :from 2}
    "disj" {:takes [a-set] :from 2 :gives same}
    "contains?" {:takes [keyed] :from 2}
    "find" {:takes [associative]
            :gives (fn [ats] (cond (empty? ats) :any
                                   (k/overlap? (kinds-of (nth ats 0)) k/user)
                                   (from-kinds (k/mask :nil :vector :record :object))
                                   :else (or-nil (mk-vec :any))))}
    "rand-nth" {:takes [indexed]}
    "peek" {:takes [stack]}
    "pop" {:takes [stack] :gives same}
    "rseq" {:takes [reversible] :gives walk-or-nil}
    "key" {:takes [an-entry]}
    "val" {:takes [an-entry]}
    "zipmap" {:takes [seqable seqable] :gives map-t}
    "select-keys" {:takes [nil seqable] :gives map-t}
    "group-by" {:takes [nil reducible] :gives map-t}
    "frequencies" {:takes [reducible] :gives map-t}
    "sorted-set-by" {:gives (mk-set :any)}
    "transient" {:takes [editable] :gives transient-t}
    "persistent!" {:takes [a-transient] :gives persistent-t}
    "conj!" {:takes [a-transient] :from 2
             :gives (fn [ats] (if (= 1 (count ats)) (nth ats 0) transient-t))}
    "with-meta" {:takes [meta-holder] :gives same}
    "vary-meta" {:takes [meta-holder callable] :gives same}
    "meta" {:gives (from-kinds (k/mask :nil :map :record :object))}
    "alength" {:takes [an-array]}
    "aclone" {:takes [an-array]}
    "aset" {:takes [an-array] :from 3}}])

(def ^:private other-rows
  [(each {:takes [string] :gives (or-nil :num)} ["parse-long" "parse-double"])
   (each {:gives :str} ["prn-str" "print-str" "println-str"])
   (each {:gives :nil} ["print" "println" "pr" "prn" "newline" "flush"])
   (each {:gives boolean-t} ["not=" "any?" "isa?" "distinct?" "counted?" "indexed?" "reversible?"
                             "seqable?" "inst?" "uri?" "special-symbol?"])
   (each {:gives object-t} ["atom" "ref" "agent" "volatile!" "reduced" "ensure-reduced"
                               "random-uuid" "promise"])
   (each {:gives fn-t} ["complement" "constantly" "juxt" "memoize" "fnil" "every-pred" "some-fn"
                        "completing"])
   (each {:gives (fn [ats] (if (= 1 (count ats)) (nth ats 0) fn-t))} ["comp" "partial"])
   (each {:takes [callable] :from 3} ["max-key" "min-key"])
   (each {:takes [a-reference]} ["deref" "alter-meta!" "reset-meta!" "get-validator" "var-get"])
   (each {:takes [a-reference] :gives :nil} ["set-validator!"])
   (each {:takes [a-reference] :gives same} ["add-watch" "remove-watch"])
   (each {:takes [a-regex text] :gives (from-kinds (k/mask :nil :string :vector))}
         ["re-find" "re-matches"])
   {"identity" {:gives first-arg}
    "subs" {:takes [maybe-string] :gives string-unless-nil}
    "format" {:takes [string]}
    "name" {:takes [named]}
    "namespace" {:takes [qualified] :gives (or-nil :str)}
    "symbol" {:takes [(update named :kinds bit-or k/nil-kind)] :gives symbol-t}
    "keyword" {:gives keyword-answer}
    "gensym" {:gives symbol-t}
    "parse-boolean" {:takes [string] :gives (from-kinds (bit-or k/nil-kind k/bools))}
    "parse-uuid" {:takes [string] :gives (from-kinds (k/mask :nil :object))}
    "re-pattern" {:takes [(domain "a string or a regex" :string :record :object)] :gives object-t}
    "re-matcher" {:takes [a-regex] :gives object-t}
    "re-groups" {:takes [(object "a matcher")]}
    "re-seq" {:takes [a-regex text] :gives (or-nil a-seq)}
    "trampoline" {:takes [callable]}
    "swap!" {:takes [an-atom callable]}
    "swap-vals!" {:takes [an-atom callable] :gives (mk-vec :any)}
    "reset!" {:takes [an-atom]}
    "reset-vals!" {:takes [an-atom] :gives (mk-vec :any)}
    "compare-and-set!" {:takes [an-atom] :gives boolean-t}
    "vreset!" {:takes [(object "a volatile")]}
    "realized?" {:takes [(domain "a delay, a promise or a lazy seq" :seq :record :object)]
                 :gives boolean-t}}])

;; What the registry's result facts (jolt.op-registry) make a call of an op answer.
(defn- registry-answer [spec items]
  (cond
    (:num-result? spec) (if (:arg1-identity? spec)
                          (fn [ats] (if (= 1 (count ats)) (nth ats 0) :num))
                          :num)
    (= :str (:ret spec)) :str
    (= :vec (:ret spec)) (if items (fn [ats] (mk-vec (items ats))) (mk-vec :any))
    (:elem spec) (element (= :or-nil (:elem spec)))
    (:bool? spec) boolean-t
    :else nil))
(defn- with-registry-answers [registry rows]
  (reduce (fn [m [op spec]]
            (let [row (get m op) t (registry-answer spec (:items row))]
              (if (some? t) (assoc m op (assoc row :gives t)) m)))
          rows registry))

(def core-rows (reduce into {} (concat number-rows seq-rows coll-rows other-rows)))
(def core
  "The signatures of clojure.core's fns, by name."
  (with-registry-answers op-registry/op-registry
    (into (each {:gives boolean-t} (keys k/predicates)) core-rows)))

(def ^:private pieces (mk-vec :str))
(def string-rows
  (reduce into {}
    [(each {:takes [text] :gives string-unless-nil} ["trim" "triml" "trimr" "reverse"])
     (each {:gives string-unless-nil} ["capitalize" "lower-case" "upper-case" "trim-newline" "escape"
                                       "replace" "replace-first" "re-quote-replacement"])
     (each {:gives boolean-t} ["starts-with?" "ends-with?" "includes?"])
     (each {:gives (or-nil :num)} ["index-of" "last-index-of"])
     {"join" {:last seqable}
      "blank?" {:takes [(update text :kinds bit-or (k/mask :false))] :gives boolean-t}
      "split" {:takes [text (update a-regex :kinds bit-or k/nil-kind)] :gives (unless-nil pieces)}
      "split-lines" {:takes [text] :gives (unless-nil pieces)}}]))
(def string-fns
  "The signatures of clojure.string's fns, by name."
  (with-registry-answers (map (fn [[[_ op] spec]] [op spec]) op-registry/library-ret-registry)
    string-rows))

(def set-fns
  "The signatures of clojure.set's fns, by name."
  (into (each {:rest seqable :from 2} ["union" "intersection" "difference"])
        {"subset?" {:takes [seqable seqable] :gives boolean-t}
         "superset?" {:takes [seqable seqable] :gives boolean-t}
         "map-invert" {:takes [reducible] :gives map-t}
         "rename-keys" {:takes [nil seqable]}
         "select" {:takes [nil reducible]}}))

;; the fn a cast node (jolt.analyzer.interop num-cast) stands for a call of
(def cast-names
  {"jolt-double" "double" "jolt-long-cast" "long" "jolt-int-cast" "int" "jolt-float" "float"
   "jolt-byte-cast" "byte" "jolt-short-cast" "short" "jolt-char" "char"
   "jolt-unchecked-long" "unchecked-long" "jolt-unchecked-int" "unchecked-int"
   "jolt-unchecked-float" "unchecked-float"})

;; --- reading them --------------------------------------------------------------
;; A program can def a library fn anew, or give its var another while it runs (ir :held),
;; and what that one takes and answers is its own business.
(defn core-fn
  "The name of the clojure.core fn that FNODE, a call's callee, is, or nil."
  [fnode]
  (when-let [nm (core-callee fnode)]
    (when-not (var-redefined? nil "clojure.core" nm) nm)))
(defn signature
  "The signature of the fn that FNODE, a call's callee, is, or nil."
  [fnode]
  (when (and (= :var (get fnode :op)) (not (get fnode :held)))
    (let [ns (get fnode :ns) nm (get fnode :name)
          row (case ns
                "clojure.core" (get core nm)
                "clojure.string" (get string-fns nm)
                "clojure.set" (get set-fns nm)
                nil)]
      (when (and row (not (var-redefined? nil ns nm))) row))))

(defn domain-at
  "The domain of argument I of a call of N arguments to the fn SIG describes, or nil
  when it may be anything."
  [sig i n]
  (when (>= n (get sig :from 1))
    (let [d (cond
              (and (= i (dec n)) (get sig :last)) (get sig :last)
              (< i (count (get sig :takes))) (nth (get sig :takes) i)
              :else (get sig :rest))]
      (when (<= n (get d :upto n)) d))))

(defn takes-at
  "The domain that argument I of a call of N arguments to the fn SIG describes has to be in
  for the call to answer, or nil when it may be anything: a domain a program can widen, or
  one a NaN beside the argument suspends, settles nothing."
  [sig i n]
  (when-not (get sig :nan?)
    (let [d (domain-at sig i n)] (when-not (get d :unless) d))))

(defn answer
  "The type of a call of the fn SIG describes, by its arguments' types ATS."
  [sig ats]
  (let [t (get sig :gives)]
    (cond (nil? t) :any
          (fn? t) (cap (t ats) type-depth)
          :else t)))

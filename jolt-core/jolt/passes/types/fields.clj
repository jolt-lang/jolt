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
  (into r [[:x 1]]).

  That leaves a key the program computes: (assoc m k v), (into m kvs). Onto a
  proven record it demotes that record. Onto a value that may be any record it
  demotes them all ([:demote every-record]), and so does code the program reads or
  evaluates as it runs. What a type rules out (a vector, a map literal, a number as
  the key) writes no field. Only inferred types are lost: a ^double field is
  checked as it is stored and stays one.

  Pure over IR and types; the inference walk (jolt.passes.types) applies the
  writes."
  (:require [jolt.ir :refer [reduce-ir-children]]
            [jolt.passes.fold :refer [kw-callee? get-callee?]]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer [kinds-of strip-nilable struct-type?
                                               vec-type? set-type? velem selem]]
            [jolt.passes.types.records :refer [record-t? join-ctor-args]]))

;; In the demoted set beside the ctor-keys and field keywords: every record.
(def every-record ::every-record)

(defn- const-kw? [n] (and (= :const (get n :op)) (keyword? (get n :val))))
(defn- core-name [fnode]
  (when (and (= :var (get fnode :op)) (= "clojure.core" (get fnode :ns)))
    (get fnode :name)))

;; Core fns that store under keys they are handed as data.
(def ^:private writer-fns
  #{"assoc" "conj" "into" "merge" "merge-with" "update" "update-in" "assoc-in"})
;; Fns that build or rewrite any value from data or source read at run time.
(def ^:private open-fns
  {"clojure.core" #{"eval" "load" "load-file" "load-reader" "load-string"
                    "read" "read-string" "read+string"}
   "clojure.walk" #{"walk" "prewalk" "postwalk" "prewalk-replace" "postwalk-replace"
                    "keywordize-keys" "stringify-keys"}
   "clojure.set" #{"rename-keys" "rename" "join"}})

;; Calls that answer the var, or the namespace's vars, a literal symbol names; a
;; computed one turns the whole pass off (host/chez/dce.ss dce-wp-by-name).
(def ^:private by-name-fns
  #{"resolve" "ns-resolve" "requiring-resolve" "find-var" "ns-publics" "ns-interns"})
(defn- by-name-call? [node]
  (let [f (get node :fn)]
    (case (get node :op)
      :invoke (or (contains? by-name-fns (core-name f))
                  (and (= :host-static (get f :op)) (= "find" (get f :member))))
      :host-call (= "findInternedVar" (get node :method))
      false)))
;; Does ARG, a literal symbol, name a writer or an open fn, or a namespace of them?
(defn- names-writer? [arg]
  (let [s (when (= :quote (get arg :op)) (get arg :form)) nm (when (symbol? s) (name s))]
    (and nm (or (contains? writer-fns nm) (contains? open-fns nm)
                (boolean (some (fn [e] (contains? (val e) nm)) open-fns))))))
(defn- writes-by-name? [node]
  (or (and (by-name-call? node) (boolean (some names-writer? (get node :args))))
      ;; a reflective call can be .assoc
      (and (= :host-static (get node :op)) (.endsWith ^String (get node :class) "Reflector"))))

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
      (= cn "make-deftype-class") []
      :else args)))

(defn- note-key [fields acc k] (if (and (keyword? k) (contains? fields k)) (conj acc k) acc))

(defn- value-keys [fields acc node]
  (let [walk (fn [a n] (value-keys fields a n))
        acc (if (writes-by-name? node) (conj acc every-record) acc)]
    (case (get node :op)
      ;; a writer fn as a value runs on arguments no call site shows
      (:var :the-var) (let [nm (get node :name)]
                        (if (or (contains? (get open-fns (get node :ns)) nm)
                                (and (= "clojure.core" (get node :ns)) (contains? writer-fns nm)))
                          (conj acc every-record)
                          acc))
      :const (note-key fields acc (get node :val))
      :quote (reduce (fn [a x] (note-key fields a x)) acc
                     (tree-seq coll? seq (get node :form)))
      :invoke (let [f (get node :fn)
                    ;; a writer called, or passed to a call, is that site's
                    ;; to judge by its arguments' types (call-writes)
                    own? (fn [n] (contains? writer-fns (core-name n)))
                    acc (if (or (kw-callee? f) (own? f)) acc (walk acc f))]
                (reduce walk acc (remove own? (value-args node))))
      (reduce-ir-children walk acc node))))

(defn literal-field-keys
  "The field keywords of SHAPES that NODES spell as values rather than lookup keys,
  and every-record when NODES use a fn that may write any field."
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
(def ^:private keyword-kind (k/mask :keyword))
(defn- maybe-key? [t] (k/overlap? (kinds-of t) keyword-kind))

;; Core fns that answer a map of their own making. {:keys [..]} destructuring merges
;; onto (apply hash-map ..).
(def ^:private map-makers
  #{"hash-map" "array-map" "sorted-map" "zipmap" "select-keys" "frequencies" "group-by"})
(defn- fresh-map? [node]
  (or (= :map (get node :op))
      (and (= :invoke (get node :op))
           (let [nm (core-name (get node :fn))]
             (or (contains? map-makers nm)
                 (and (= "apply" nm) (contains? map-makers (core-name (first (get node :args))))))))))

;; Could a value of type T be a record of some unknown type? A struct type with no
;; record :type may be the join of two records, unless NODE makes a map.
(def ^:private record-kind (k/mask :record))
(defn- maybe-record? [node t]
  (and (not (fresh-map? node)) (nil? (get t :type)) (k/overlap? (kinds-of t) record-kind)))

(defn- computed-key? [k t] (and (not= :const (get k :op)) (maybe-key? t)))

;; Could a value of type T be a map's entry under a keyword, or hold some? A vector
;; is an entry, its first item the key, and any other collection is conj'd entry by
;; entry.
(def ^:private entry-kinds (k/mask :vector :object))
(def ^:private holder-kinds (k/mask :vector :seq :map :set :record :object))
(defn- maybe-entries? [t0]
  (let [t (strip-nilable t0) holds-entry? (fn [el] (k/overlap? (kinds-of el) entry-kinds))]
    (cond
      (vec-type? t) (or (maybe-key? (velem t)) (holds-entry? (velem t)))
      (set-type? t) (holds-entry? (selem t))
      ;; every key of a map whose keys are all known is spelled in the program
      (struct-type? t) (not (get t :closed))
      :else (k/overlap? (kinds-of t) holder-kinds))))
;; Could conj of NODE store under a computed key? It stores an entry or a map's; a
;; literal one spells its keys.
(defn- open-item? [node t]
  (case (get node :op)
    :map (boolean (some (fn [p] (not= :const (get (nth p 0) :op))) (get node :pairs)))
    :vector (and (= 2 (count (get node :items)))
                 (not= :const (get (nth (get node :items) 0) :op)))
    (maybe-entries? t)))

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
                  (not (computed-key? k (nth types i))) nil
                  ck [[:demote ck]]
                  (maybe-record? (nth args 0) coll-t) [[:demote every-record]]
                  :else nil)))
            (range 1 (dec (count args)) 2))))

;; A write under computed keys onto the first of ARGS: that record, or any.
(defn- open-target [shapes args types]
  (let [t (nth types 0 nil)]
    (cond
      (nil? t) nil
      (record-t? t) (demote-records shapes [t])
      (maybe-record? (nth args 0) t) [[:demote every-record]]
      :else nil)))

;; (update-in m [a b] f), (assoc-in m [a b] v): the first key is M's, and each later
;; one belongs to a value inside M, whose type nothing here knows.
(defn- path-writes [shapes args types]
  (let [path (nth args 1) pt (nth types 1)
        open-item (fn [n] (and (not= :const (get n :op))
                               (maybe-key? (if (vec-type? pt) (velem pt) :any))))]
    (if (= :vector (get path :op))
      (let [items (get path :items)]
        (cond (some open-item (rest items)) [[:demote every-record]]
              (some open-item (take 1 items)) (open-target shapes args types)
              :else nil))
      ;; a constant path spells its keys
      (when-not (= :const (get path :op)) [[:demote every-record]]))))

;; The core writers but assoc. `update` only when the key is computed: a literal one
;; is in literal-field-keys.
(defn- open-writes [cn args shapes types]
  (cond
    (< (count args) 2) nil
    (= cn "conj") (when (some true? (map open-item? (rest args) (rest types)))
                    (open-target shapes args types))
    (or (= cn "into") (= cn "merge") (= cn "merge-with"))
    (let [at (if (= cn "merge-with") 1 0)]
      (concat (demote-records shapes types)
              (open-target shapes (drop at args) (drop at types))))
    (= cn "reduce-kv") (demote-records shapes types)
    (= cn "update") (when (computed-key? (nth args 1) (nth types 1))
                      (open-target shapes args types))
    (or (= cn "update-in") (= cn "assoc-in")) (path-writes shapes args types)
    :else nil))

;; Core fns that call the fn they are passed on a value and then the args after it,
;; with that fn's position.
(def ^:private fn-appliers
  {"swap!" 1 "swap-vals!" 1 "alter" 1 "commute" 1 "alter-var-root" 1 "alter-meta!" 1
   "vary-meta" 1 "send" 1 "send-off" 1 "update" 2 "update-in" 2})

(defn- const-path? [path]
  (or (= :const (get path :op))
      (and (= :vector (get path :op))
           (every? (fn [k] (= :const (get k :op))) (get path :items)))))

(declare keyed-tail?)

;; (swap! a update :m assoc k v): update's own fn may be a writer in turn.
(defn- keyed-inner? [args types]
  (let [nm (core-name (nth args 1 nil))]
    (cond
      (contains? writer-fns nm) (keyed-tail? nm (drop 2 args) (drop 2 types))
      ;; one handed on to some other fn runs on what that fn makes of it
      :else (not-any? (fn [a] (contains? writer-fns (core-name a))) (drop 1 args)))))

(defn- keyed-tail?
  "Do ARGS, what follows the writer NM in (swap! a assoc :x 1), spell its keys?"
  [nm args types]
  (case nm
    "assoc" (every? (fn [k] (= :const (get k :op))) (take-nth 2 args))
    "update" (and (= :const (get (first args) :op)) (keyed-inner? args types))
    "assoc-in" (const-path? (first args))
    "update-in" (and (const-path? (first args)) (keyed-inner? args types))
    "conj" (not-any? true? (map (fn [a t] (boolean (open-item? a t))) args types))
    false))

;; A writer handed to a call runs on what the call gives it. reduce with an init and
;; apply with a target say what that is, and a fn-applier what keys; anything else may
;; hand it any record and any key.
(defn- passed-writer [cn args shapes types]
  (let [i (some (fn [i] (when (contains? writer-fns (core-name (nth args i))) i))
                (range (count args)))
        nm (core-name (nth args i))]
    (concat (demote-records shapes types)
            (cond
              ;; the -in forms and update may also write to a value inside the target
              (and (contains? #{"reduce" "apply"} cn) (= 3 (count args)) (= 0 i)
                   (contains? #{"assoc" "conj" "into" "merge"} nm))
              (open-target shapes (rest args) (rest types))
              (and (= i (get fn-appliers cn))
                   (keyed-tail? nm (drop (inc i) args) (drop (inc i) types)))
              nil
              :else [[:demote every-record]]))))

(defn call-writes
  "The field writes of a call of FNODE with ARGS of TYPES."
  [fnode args types shapes]
  (if (= :host-static (get fnode :op))
    (case (get fnode :member)
      ;; (T/create m) builds the record from an untyped map, as map->T does
      "create" (when-let [ck (class-ctor-key shapes (get fnode :class))] [[:demote ck]])
      ;; (RT/assoc m k v)
      ("assoc" "conj") [[:demote every-record]]
      nil)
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
        (some (fn [a] (contains? writer-fns (core-name a))) args)
        (concat (passed-writer cn args shapes types) (open-writes cn args shapes types))
        cn (open-writes cn args shapes types)
        :else nil))))

(defn new-writes
  "The field writes of (new CLASS args...)."
  [class types shapes]
  (when-let [ck (class-ctor-key shapes class)]
    (ctor-writes ck (get shapes ck) types)))

(defn method-writes
  "The field writes of (.METHOD target args...): the map interfaces' own assoc and
  cons. TYPES are the target's and then the arguments'."
  [method target args types shapes]
  (case method
    ("assoc" "assocEx" "cons")
    (when-not (const-kw? (nth args 0 nil)) (open-target shapes [target] types))
    nil))

;; --- what the writes say together ---------------------------------------------
(defn fold-writes
  "{:joins {ctor-key -> [field type or nil ...]} :demotes #{x ...}} of WRITES."
  [writes]
  (reduce (fn [acc w]
            (case (nth w 0)
              :join (update acc :joins join-ctor-args (nth w 1) (nth w 2) (nth w 3))
              :demote (update acc :demotes conj (nth w 1))))
          {:joins {} :demotes #{}} writes))

(ns jolt.passes.types.colls
  "The type of an edited collection: what conj, into, assoc, dissoc, update, merge and
  the -in forms answer, by what they edit and, for a map, the keys the call spells
  out. A map whose keys are all known stays one while its edits spell their keys, a
  defrecord instance keeps its type and so its slot reads, and a vector keeps the
  type of its items. Pure over types and argument nodes."
  (:require [jolt.passes.fold :refer [scalar-const?]]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer
             [kinds-of from-kinds join nilable? strip-nilable erase-decl cap type-depth map-t
              vec-type? velem set-type? selem struct-type? sfields mk-map with-field
              mk-vec mk-set mk-items field-type restrict]]
            [jolt.passes.types.signatures :refer [signature answer items-of]]))

(def ^:private colls (k/mask :nil :vector :seq :map :set :record :object))

;; --- by kind ---------------------------------------------------------------------
;; [the kinds edited, the kinds the edit can answer], one row for each kind an edit
;; takes. It throws on the others, so they add nothing, and an object answers with
;; whatever collection its own method makes.
(def ^:private conj-kinds
  [[(k/mask :nil) (k/mask :seq)] [(k/mask :vector) (k/mask :vector)] [(k/mask :seq) (k/mask :seq)]
   [(k/mask :map) (k/mask :map)] [(k/mask :set) (k/mask :set)] [(k/mask :record) (k/mask :record)]
   [(k/mask :object) colls]])
(def ^:private assoc-kinds
  [[(k/mask :nil :map) (k/mask :map)] [(k/mask :vector) (k/mask :vector)]
   [(k/mask :record) (k/mask :record)] [(k/mask :object) colls]])
(def ^:private dissoc-kinds
  [[(k/mask :nil) (k/mask :nil)] [(k/mask :map) (k/mask :map)]
   [(k/mask :record) (k/mask :record :map)] [(k/mask :object) colls]])
(defn- by-kind
  "The type an edit that answers by TABLE makes of a T."
  [table t]
  (let [ks (kinds-of t)
        m (reduce (fn [m [from to]] (if (k/overlap? ks from) (bit-or m to) m)) 0 table)]
    ;; an edit nothing T is allows always throws, which is the checker's to say
    (if (zero? m) :any (from-kinds m))))

;; --- one key ---------------------------------------------------------------------
(defn- user-type? [t] (k/overlap? (kinds-of t) (k/mask :object)))
(declare put)
(defn- put-present
  "T, which is not nil, with a V under the key KEY, a node."
  [t key v]
  (cond
    (vec-type? t) (mk-vec (join (velem t) v))
    ;; a field's inferred type covers every value the program assocs to it, and a
    ;; declared one is what the record casts the value to
    (some? (get t :shape)) t
    (and (struct-type? t) (scalar-const? key) (not (user-type? t)))
    (with-field t (get key :val) v)
    :else (by-kind assoc-kinds t)))
(defn- put
  "The type of (assoc m KEY v) for an M of type T and a V of type V."
  [t key v]
  (cond
    (= :nil t) (if (scalar-const? key) (mk-map {(get key :val) v}) map-t)
    (nilable? t) (join (put :nil key v) (put-present (strip-nilable t) key v))
    :else (put-present t key v)))

(defn- field
  "What a T holds under the key KEY."
  [t key]
  (cond (= :nil t) :nil
        (keyword? (get key :val)) (field-type t (get key :val))
        :else :any))

;; the keys a path argument spells out, or nil when it computes one
(defn- path-keys [path]
  (when (and (= :vector (get path :op)) (seq (get path :items))
             (every? scalar-const? (get path :items)))
    (get path :items)))
(defn- put-in
  "The type of T with what F makes of the value under the keys KS put back there."
  [t ks f]
  (let [key (first ks) old (field t key)]
    (put t key (if (next ks) (put-in old (next ks) f) (f old)))))

;; what a call of FNODE, the fn an update is handed, answers with arguments of types ATS
(defn- applied [fnode ats]
  (if-let [sig (signature fnode)] (answer sig ats) :any))

;; --- the edits -------------------------------------------------------------------
(defn- conj-type [args ats]
  (let [t (nth ats 0) ts (rest ats)]
    (cond
      (= 1 (count ats)) t
      (vec-type? t) (mk-items (reduce join (velem t) ts) (kinds-of t))
      (set-type? t) (mk-set (reduce join (selem t) ts))
      :else (by-kind conj-kinds t))))

(defn- into-type [args ats]
  (let [t (nth ats 0) item (if (= 2 (count ats)) (items-of (nth ats 1)) :any)]
    (cond
      (= 1 (count ats)) t
      (vec-type? t) (mk-items (join (velem t) item) (kinds-of t))
      (set-type? t) (mk-set (join (selem t) item))
      ;; into of an empty collection answers what it was given
      :else (join (from-kinds (kinds-of t)) (by-kind conj-kinds t)))))

(defn- assoc-type [args ats]
  (loop [t (nth ats 0) i 1]
    (if (< (inc i) (count ats))
      (recur (put t (nth args i) (nth ats (inc i))) (+ i 2))
      t)))

(defn- dissoc-type [args ats]
  (let [t (nth ats 0) ks (rest args)]
    (cond
      (empty? ks) t
      (and (get t :closed) (every? scalar-const? ks))
      (assoc t :struct (reduce (fn [fs key] (dissoc fs (get key :val))) (sfields t) ks))
      :else (by-kind dissoc-kinds t))))

(defn- update-type [args ats]
  (let [t (nth ats 0) key (nth args 1)
        v (applied (nth args 2) (into [(field t key)] (drop 3 ats)))]
    (put t key v)))

(defn- in-type [f args t]
  (if-let [ks (path-keys (nth args 1))] (put-in t ks f) (by-kind assoc-kinds t)))

;; FS, the fields of a map, once one with the fields MORE is merged into it: a key the
;; second may lack leaves what was there
(defn- merged-fields [fs more]
  (reduce-kv (fn [m f v]
               (assoc m f (if (k/overlap? (kinds-of v) k/nil-kind) (join v (get fs f :nil)) v)))
             fs more))
(def ^:private false-kind (k/mask :false))
(def ^:private not-false (k/without k/all false-kind))
(defn- merge-one [base]
  (cond
    (= :nil base) :nil
    (k/overlap? (kinds-of base) false-kind)
    (join :nil (or (restrict base not-false) :nil))
    :else base))
(defn- falsy? [t] (k/overlap? (kinds-of t) k/falsy))
(defn- merge-type [args ats]
  (let [present (remove (fn [t] (= :nil t)) ats) base (nth ats 0)]
    (cond
      (= 1 (count ats)) (merge-one base)
      (empty? present) :nil
      (every? (fn [t] (and (get t :closed) (not (nilable? t)))) present)
      (mk-map (reduce merged-fields (map sfields present)))
      (not (falsy? base)) (by-kind conj-kinds base)
      ;; a map to start with when the first is nil, and nil when they all are
      (not= :nil base) :any
      (every? falsy? present) (join :nil map-t)
      :else map-t)))

(def ^:private edits
  {"conj" conj-type "into" into-type "assoc" assoc-type "dissoc" dissoc-type
   "update" update-type "merge" merge-type
   "assoc-in" (fn [args ats] (in-type (fn [_] (nth ats 2)) args (nth ats 0)))
   "update-in" (fn [args ats]
                 (in-type (fn [old] (applied (nth args 2) (into [old] (drop 3 ats)))) args (nth ats 0)))})
(def ^:private fewest-args {"assoc" 3 "update" 3 "assoc-in" 3 "update-in" 3})

(defn edited
  "The type of a call of the core fn CN with ARGS of types ATS when CN edits a
  collection, or nil."
  [cn args ats]
  (when-let [f (get edits cn)]
    (when (>= (count args) (get fewest-args cn 1))
      (cap (f args (mapv erase-decl ats)) type-depth))))

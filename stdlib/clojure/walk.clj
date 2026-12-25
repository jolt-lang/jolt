;;   Portions of this file are from Clojure's src/clj/clojure/walk.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

; Jolt Standard Library: clojure.walk
; Tree walking for Clojure data structures.

(ns clojure.walk)

;; as Clojure's walk does: a collection with no metadata is not asked to take any,
;; which one that is no IObj (a proxy) would refuse
(defn- re-meta [x form]
  (if-let [m (meta form)] (with-meta x m) x))

(defn walk
  [inner outer form]
  (cond
    ; a map entry is also vector?, so it goes first and is rebuilt as an entry,
    ; as Clojure's IMapEntry branch does: outer sees (map-entry? x) true, and
    ; a walk that tells an entry from a 2-vector (to rewrite the vectors in a
    ; map's values, say) doesn't take the entry for one of them
    (map-entry? form) (outer (jolt.host/map-entry (inner (key form)) (inner (val form))))
    ; vectors/maps first so seq? can't swallow them (a vector is not seq? on
    ; jolt, but keep the concrete branches authoritative). Re-attach the form's
    ; metadata to the rebuilt collection, as Clojure does — a metadata-driven walk
    ; (aero/spec) needs ^:ref and friends to survive the rebuild.
    (vector? form) (outer (with-meta (vec (map inner form)) (meta form)))
    ; a record is also map?, but (empty record) yields a plain map — rebuild by
    ; conj-ing the walked entries back onto the original so the record TYPE
    ; survives. Type-dispatched walks depend on it (e.g. integrant resolves
    ; #ig/ref by detecting its Ref record while postwalking the config).
    (record? form) (outer (reduce (fn [r x] (conj r (inner x))) form form))
    (map? form) (outer (re-meta (into (empty form) (map inner form)) form))
    ; lists rebuild as lists, other seqs (incl. macro/template output: cons/
    ; concat/lazy-seq) walk too — without this, postwalk-replace silently no-op'd
    ; a quoted list, breaking clojure.template/apply-template
    (list? form) (outer (with-meta (apply list (map inner form)) (meta form)))
    ; doall like Clojure: walk must be eager so an `inner` with side effects
    ; (rewrite-clj's #() reader bumps an arg-count atom during the walk, read right
    ; after) runs now, not lazily when the result is later realized.
    (seq? form) (outer (with-meta (doall (map inner form)) (meta form)))
    ; a set, or any other collection, rebuilt from its walked elements as
    ; Clojure's (coll? form) branch does: without it a set was never walked
    ; into, so postwalk-replace left a set's elements alone
    (coll? form) (outer (re-meta (into (empty form) (map inner form)) form))
    :else (outer form)))

(defn postwalk
  [f form]
  (walk (partial postwalk f) f form))

(defn prewalk
  [f form]
  (walk (partial prewalk f) identity (f form)))

(defn postwalk-demo
  "Demonstrates the behavior of postwalk by printing each form as it is walked."
  [form]
  (postwalk (fn [x] (print "Walked: ") (prn x) x) form))

(defn prewalk-demo
  "Demonstrates the behavior of prewalk by printing each form as it is walked."
  [form]
  (prewalk (fn [x] (print "Walked: ") (prn x) x) form))

(defn postwalk-replace
  [smap form]
  (postwalk (fn [x] (if (contains? smap x) (get smap x) x)) form))

(defn prewalk-replace
  [smap form]
  (prewalk (fn [x] (if (contains? smap x) (get smap x) x)) form))

(defn macroexpand-all
  "Recursively performs all possible macroexpansions in form."
  [form]
  (prewalk (fn [x] (if (seq? x) (macroexpand x) x)) form))

(defn keywordize-keys
  [m]
  (let [f (fn [[k v]] (if (string? k) [(keyword k) v] [k v]))]
    (postwalk (fn [x] (if (map? x) (into {} (map f x)) x)) m)))

(defn stringify-keys
  [m]
  (let [f (fn [[k v]] (if (keyword? k) [(name k) v] [k v]))]
    (postwalk (fn [x] (if (map? x) (into {} (map f x)) x)) m)))

(ns jolt.passes.types.constraint
  "Explicit-state type variables and unification for optimistic inference."
  (:require [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer
             [vec-type? set-type? struct-type? bottom? map-parts kinds-of from-kinds restrict
              velem selem sfields mk-items mk-set]]))

(def ^:private default-resolution-budget 1024)
(def ^:dynamic *resolution-remaining* nil)

(defn new-state
  ([] (new-state default-resolution-budget))
  ([budget] {:next (atom 0) :bindings (atom {}) :resolution-budget budget}))

(defn fresh-var [state]
  {:var (swap! (:next state) inc)})

(defn var-type?
  "Whether T is a type variable."
  [t]
  (and (map? t) (some? (:var t))))

;; the kinds whose type is all there is to say of a value of one
(def ^:private plain (k/without k/all (k/mask :vector :seq :map :set :fn :record :object)))
(defn- single? [ks] (zero? (bit-and ks (dec ks))))
(defn bounded
  "T, the type a type variable stands for or the variable itself, where its value is of a
  kind in KS, or nil when it cannot be. A variable keeps what it is known to be of,
  {:var id :kinds mask}, but where that leaves its caller's type nothing to add."
  [t ks]
  (if-not (var-type? t)
    (restrict t ks)
    (let [r (bit-and ks (kinds-of t))]
      (cond (zero? r) nil
            (= r k/all) t
            (and (single? r) (k/within? r plain)) (from-kinds r)
            :else (assoc t :kinds r)))))

(defn erase-vars
  "T with every type variable widened to the kinds it is known to be of. A variable is
  only meaningful in the state that made it, and each walk's state numbers from 1, so a
  type that leaves the walk (a call's collected arg types, a field join) must carry none."
  [t]
  (if (var-type? t) (from-kinds (kinds-of t)) (map-parts erase-vars t)))

(defn- arrow-type? [t]
  (and (map? t) (vector? (:arrow t)) (contains? t :ret)))

(defn- map-type
  "T with F applied to each type it is made of, an arrow's params and result included."
  [f t]
  (if (arrow-type? t)
    (assoc t :arrow (mapv f (:arrow t)) :ret (f (:ret t)))
    (map-parts f t)))

(declare resolve-type*)

(defn- resolution-exhausted? []
  (and *resolution-remaining*
       (<= (swap! *resolution-remaining* dec) 0)))

(defn- resolve-var [state id]
  (let [bindings (:bindings state)
        bound (get @bindings id)]
    (if (nil? bound)
      {:var id}
      (let [resolved (resolve-type* state bound)]
        (swap! bindings assoc id resolved)
        resolved))))

(defn- resolve-type* [state t]
  (if (resolution-exhausted?)
    :any
    (if (var-type? t)
      (let [r (resolve-var state (:var t))] (or (bounded r (kinds-of t)) r))
      (map-type (fn [part] (resolve-type* state part)) t))))

(defn resolve-type [state t]
  (binding [*resolution-remaining* (atom (:resolution-budget state))]
    (resolve-type* state t)))

(declare free-vars)

(defn- free-vars-union [state ts]
  (reduce (fn [acc t] (into acc (free-vars state t))) #{} ts))

(defn- free-vars [state t]
  (let [t (resolve-type state t)]
    (cond
      (var-type? t) #{(:var t)}
      (vec-type? t) (free-vars state (velem t))
      (set-type? t) (free-vars state (selem t))
      (struct-type? t) (free-vars-union state (vals (sfields t)))
      (some? (:nilable-base t)) (free-vars state (:nilable-base t))
      (arrow-type? t) (into (free-vars-union state (:arrow t)) (free-vars state (:ret t)))
      :else #{})))

(defn- bind-var [state variable t]
  (let [id (:var variable)
        t (resolve-type state t)]
    (cond
      (and (var-type? t) (= id (:var t))) t
      (contains? (free-vars state t) id) :none
      :else (do (swap! (:bindings state) assoc id t) t))))

(declare unify)
(defn- unify-arrows [state left right]
  (let [params (mapv #(unify state %1 %2) (:arrow left) (:arrow right))]
    (if (some #(= :none %) params)
      :none
      (let [ret (unify state (:ret left) (:ret right))]
        (if (= :none ret) :none (assoc left :arrow params :ret ret))))))

(defn- unify-vecs [state left right]
  (let [ks (bit-and (kinds-of left) (kinds-of right))]
    (if (zero? ks)
      :none
      (let [el (unify state (velem left) (velem right))]
        (if (= :none el) :none (mk-items el ks))))))

(defn- unify-sets [state left right]
  (let [el (unify state (selem left) (selem right))]
    (if (= :none el) :none (mk-set el))))

(defn unify
  "The type of a value that is of both types LEFT and RIGHT, binding the type
  variables in them, or :none when no value is."
  [state left right]
  (let [left (resolve-type state left)
        right (resolve-type state right)]
    (cond
      (= left right) left
      (or (= :none left) (= :none right)) :none
      (or (= :any left) (= :any right)) :any
      ;; no value is of an empty type, so it fits any other (an empty vector's element)
      (bottom? left) right
      (bottom? right) left
      (var-type? left) (bind-var state left right)
      (var-type? right) (bind-var state right left)
      (and (vec-type? left) (vec-type? right)) (unify-vecs state left right)
      (and (set-type? left) (set-type? right)) (unify-sets state left right)
      (and (arrow-type? left) (arrow-type? right)
           (= (count (:arrow left)) (count (:arrow right))))
      (unify-arrows state left right)
      (k/overlap? (kinds-of left) (kinds-of right)) left
      :else :none)))

(defn ground [state t]
  (let [t (resolve-type state t)]
    (if (var-type? t) (from-kinds (kinds-of t)) (map-type (fn [part] (ground state part)) t))))

(defn generalize [state env t]
  (let [env-vars (free-vars-union state (vals env))
        ids (free-vars state t)
        forall (sort (remove #(contains? env-vars %) ids))]
    {:forall (vec forall) :type (resolve-type state t)}))

(defn instantiate [state scheme]
  (let [replacements (reduce (fn [m id] (assoc m id (fresh-var state)))
                             {} (:forall scheme))]
    (letfn [(walk [t]
              (if (var-type? t)
                (if-let [fresh (get replacements (:var t))] (assoc t :var (:var fresh)) t)
                (map-type walk t)))]
      (walk (:type scheme)))))

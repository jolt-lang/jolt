(ns jolt.passes.types.constraint
  "Explicit-state type variables and unification for optimistic inference."
  (:require [jolt.passes.types.lattice :refer
             [vec-type? set-type? struct-type? union-type? bottom?
              velem selem sfields umembers mk-vec mk-set union-of]]))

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

(defn erase-vars
  "T with every type variable widened to :any. A variable is only meaningful in
  the state that made it, and each walk's state numbers from 1, so a type that
  leaves the walk (a call's collected arg types, a field join) must carry none."
  [t]
  (cond
    (var-type? t) :any
    (not (map? t)) t
    (vec-type? t) (mk-vec (erase-vars (velem t)))
    (set-type? t) (mk-set (erase-vars (selem t)))
    (struct-type? t)
    (assoc t :struct (reduce-kv (fn [m k v] (assoc m k (erase-vars v))) {} (sfields t)))
    :else t))

(defn- arrow-type? [t]
  (and (map? t) (vector? (:arrow t)) (contains? t :ret)))

(defn- map-requirements [f requirements]
  (mapv (fn [[t domain argpos]] [(f t) domain argpos]) requirements))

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
    (cond
      (var-type? t) (resolve-var state (:var t))
      (vec-type? t) (mk-vec (resolve-type* state (velem t)))
      (set-type? t) (mk-set (resolve-type* state (selem t)))
      (struct-type? t)
      (assoc t :struct
             (reduce-kv (fn [m k v] (assoc m k (resolve-type* state v)))
                        {} (sfields t)))
      (union-type? t) (union-of (map #(resolve-type* state %) (umembers t)))
      (arrow-type? t)
      (assoc t :arrow (mapv #(resolve-type* state %) (:arrow t))
               :ret (resolve-type* state (:ret t))
               :requires (map-requirements #(resolve-type* state %) (:requires t)))
      :else t)))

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
      (union-type? t) (free-vars-union state (umembers t))
      (arrow-type? t)
      (into (free-vars-union state (concat (:arrow t) (map first (:requires t))))
            (free-vars state (:ret t)))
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

(defn unify [state left right]
  (let [left (resolve-type state left)
        right (resolve-type state right)]
    (cond
      (= left right) left
      (or (= :any left) (= :any right)) :any
      ;; no value is of an empty type, so it fits any other (an empty vector's element)
      (bottom? left) right
      (bottom? right) left
      (or (= :none left) (= :none right)) :none
      (var-type? left) (bind-var state left right)
      (var-type? right) (bind-var state right left)
      (and (vec-type? left) (vec-type? right))
      (let [el (unify state (velem left) (velem right))]
        (if (= :none el) :none (mk-vec el)))
      (and (set-type? left) (set-type? right))
      (let [el (unify state (selem left) (selem right))]
        (if (= :none el) :none (mk-set el)))
      (and (arrow-type? left) (arrow-type? right)
           (= (count (:arrow left)) (count (:arrow right))))
      (unify-arrows state left right)
      :else :none)))

(defn ground [state t]
  (let [t (resolve-type state t)]
    (cond
      (var-type? t) :any
      (vec-type? t) (mk-vec (ground state (velem t)))
      (set-type? t) (mk-set (ground state (selem t)))
      (struct-type? t)
      (assoc t :struct
             (reduce-kv (fn [m k v] (assoc m k (ground state v))) {} (sfields t)))
      (union-type? t) (union-of (map #(ground state %) (umembers t)))
      (arrow-type? t)
      (assoc t :arrow (mapv #(ground state %) (:arrow t))
               :ret (ground state (:ret t))
               :requires (map-requirements #(ground state %) (:requires t)))
      :else t)))

(defn generalize [state env t]
  (let [env-vars (free-vars-union state (vals env))
        ids (free-vars state t)
        forall (sort (remove #(contains? env-vars %) ids))]
    {:forall (vec forall) :type (resolve-type state t)}))

(defn instantiate [state scheme]
  (let [replacements (reduce (fn [m id] (assoc m id (fresh-var state)))
                             {} (:forall scheme))]
    (letfn [(walk [t]
              (cond
                (var-type? t) (get replacements (:var t) t)
                (vec-type? t) (mk-vec (walk (velem t)))
                (set-type? t) (mk-set (walk (selem t)))
                (struct-type? t)
                (assoc t :struct
                       (reduce-kv (fn [m k v] (assoc m k (walk v))) {} (sfields t)))
                (union-type? t) (union-of (map walk (umembers t)))
                (arrow-type? t)
                (assoc t :arrow (mapv walk (:arrow t)) :ret (walk (:ret t))
                         :requires (map-requirements walk (:requires t)))
                :else t))]
      (walk (:type scheme)))))

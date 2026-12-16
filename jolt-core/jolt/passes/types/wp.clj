(ns jolt.passes.types.wp
  "Pure data helpers for the whole-program parameter and field inference driver."
  (:require [jolt.ir]
            [jolt.passes.types.lattice :refer [join]]))

(defn specializable [nodes]
  (reduce (fn [m d]
            (let [f (get d :init)]
              (if (jolt.ir/single-fixed-arity-fn-def? d)
                (let [a (first (get f :arities))]
                  (assoc m (str (get d :ns) "/" (get d :name))
                         {:name (get d :name) :params (get a :params) :body (get a :body)}))
                m)))
          {} nodes))

(defn empty-ptypes [spec ks]
  (reduce (fn [m k] (assoc m k (vec (repeat (count (:params (get spec k))) nil)))) {} ks))

(defn accum [pt spec calls]
  (reduce (fn [pt2 c]
            (let [callee (nth c 0) args (nth c 1)]
              (if (contains? spec callee)
                (let [cur (get pt2 callee)]
                  (assoc pt2 callee
                         (vec (map-indexed
                                (fn [i t] (if (< i (count args)) (join t (nth args i)) t)) cur))))
                pt2)))
          pt calls))

(defn call-keys [calls]
  (reduce (fn [s c] (conj s (nth c 0))) (sorted-set) calls))

(defn contribute [acc spec rk ret calls counter]
  (-> acc
      (update counter inc)
      (cond-> rk (assoc-in [:rets rk] ret))
      (update :ptypes accum spec calls)))

(defn pick-seeds
  "Select the converged param types satisfying keep? for each specializable def."
  [spec ks seed-ptypes keep?]
  (reduce (fn [m k]
            (let [s (get spec k)
                  pm (reduce (fn [pm pr]
                               (let [nm (nth pr 0) t (nth pr 1)]
                                 (if (and t (keep? t)) (assoc pm nm t) pm)))
                             {} (map vector (:params s) (get seed-ptypes k)))]
              (if (seq pm) (assoc m k pm) m)))
          {} ks))

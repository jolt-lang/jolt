(ns ec.mid
  (:require [ec.hub :as hub]
            [ec.macros :as m]))

(defn use-inline [n] (hub/bump2 (m/step n)))
(defn use-ret [n] (+ 1.5 (hub/scale n)))
(defn use-field [n] (let [p (hub/->Pt n 2.0)] (+ (:x p) (:y p))))
(defn use-proto [n] (hub/area (hub/->Sq n)))
(defn use-label [s] (hub/label s))
(defn use-pair [n] (try (hub/pair n) (catch Exception _ :arity)))
(defn use-knob [n] (hub/knob n))
(defn use-core [m] (update m :k + 1))
(defn use-walk [n] (count (hub/walk n)))
(defn quoted [n] (m/twice (vector n 'a {:k [n]})))
(defn use-sum [n] (hub/field-sum (hub/->Pt 1.5 2.0) n))
(defn use-half [n] (hub/half 3.0 n))

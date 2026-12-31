(ns app.table
  "A specialized region that runs while the program loads, and so in the build."
  (:require [jolt.native :as n :refer [native]]))

(defn steps [k]
  (native ^{:specialize [k]} [^long k]
    (let [a (double-array k)] (dotimes [i k] (aset a i (* 0.5 (double i)))) a)))

(def table (vec (steps 4)))

(defn -main [& _]
  (println table "variants" (count (n/specializations))))

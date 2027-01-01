(ns app.spec
  "A specialized region, whose variants only a JIT can compile."
  (:require [jolt.native :as n :refer [native]]))

(defn head-sum [^doubles xs k]
  (native ^{:specialize [k]} [^doubles xs ^long k]
    (loop [i 0 s 0.0] (if (< i k) (recur (inc i) (+ s (aget xs i))) s))))

(defn -main [& _]
  (println (head-sum (double-array [1 2 3]) 2) "variants" (count (n/specializations))))

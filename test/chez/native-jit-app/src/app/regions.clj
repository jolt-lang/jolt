(ns app.regions
  "Regions known when the program is built, and nothing that makes one later."
  (:require [jolt.native :refer [native linked-regions]]))

(defn scale-sum [^doubles xs]
  (native [^doubles xs]
    (loop [i 0 s 0.0] (if (< i (alength xs)) (recur (inc i) (+ s (* 2.5 (aget xs i)))) s))))

(defn square [n] (native [^long n] (* n n)))

(defn -main [& _]
  (println (scale-sum (double-array [1 2 3])) (square 7)
           (try (square 4294967296) (catch ArithmeticException e (.getMessage e))))
  (println "regions" (sort (distinct (vals (linked-regions))))))

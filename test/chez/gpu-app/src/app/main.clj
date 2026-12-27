(ns app.main
  (:require [jolt.gpu :as gpu]
            [jolt.gpu.linalg :as la]
            [jolt.gpu.matrix :as m]
            [jolt.native :refer [defnative]]))

(defnative sq [x] (* x x))

(defn squares! [xs ys]
  (gpu/kernel [^floats xs ^floats ys] [i (alength xs)] (aset ys i (sq (aget xs i)))))

(defn evens [xs at]
  (gpu/keep-indices! [^bytes xs] [i (alength xs)] (= 0 (bit-and (aget xs i) 1)) at))

(defn -main [& _]
  (if-not (gpu/available?)
    (println "no device")
    (with-open [xs (gpu/buffer :float (range 5)) ys (gpu/buffer :float 5) short (gpu/buffer :float 2)]
      (squares! xs ys)
      (println (vec (gpu/read ys)))
      (println (gpu/fold + [^floats xs] [i (alength xs)] (sq (aget xs i))))
      (println (try (squares! xs short) (catch ArrayIndexOutOfBoundsException _ "out of bounds")))
      (with-open [b (gpu/buffer :byte (range 100)) sums (gpu/buffer :int 100)]
        (gpu/scan! + 0 [^bytes b] [i (alength b)] (sq (aget b i)) ^ints sums)
        (println (last (gpu/read sums)) (evens b sums) (last (take 50 (gpu/read sums)))))
      (with-open [a (gpu/buffer :float [[1 2] [3 4]]) c (m/mm a [[0 1] [1 0]])]
        (println (gpu/->vec c))
        ;; 5 rows, so mm! runs its tiles and what is left around them
        (with-open [d (gpu/buffer :float 5 5)]
          (m/fill! 2 (gpu/diagonal d))
          (with-open [e (m/mm d d) x (la/sv e [4 8 12 16 20])] (println (vec (gpu/read x)))))))))

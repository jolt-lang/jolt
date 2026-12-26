(ns app.main
  (:require [jolt.gpu :as gpu]
            [jolt.gpu.matrix :as m]
            [jolt.native :refer [defnative]]))

(defnative sq [x] (* x x))

(defn squares! [xs ys]
  (gpu/kernel [^floats xs ^floats ys] [i (alength xs)] (aset ys i (sq (aget xs i)))))

(defn -main [& _]
  (if-not (gpu/available?)
    (println "no device")
    (with-open [xs (gpu/buffer :float (range 5)) ys (gpu/buffer :float 5) short (gpu/buffer :float 2)]
      (squares! xs ys)
      (println (vec (gpu/read ys)))
      (println (gpu/fold + [^floats xs] [i (alength xs)] (sq (aget xs i))))
      (println (try (squares! xs short) (catch ArrayIndexOutOfBoundsException _ "out of bounds")))
      (with-open [a (gpu/buffer :float [[1 2] [3 4]]) c (m/mm a [[0 1] [1 0]])]
        (println (gpu/->vec c))))))

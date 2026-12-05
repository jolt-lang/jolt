(ns sample-tail-fixture)

;; every fn here ends in a call, so plain compiled code keeps none of their
;; frames while the callee runs
(defn leaf [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (inc i) (+ acc (bit-and i 7)))
      acc)))

(defn middle [n] (leaf n))

(defn outer [n] (middle n))

(defn folder [n] (reduce (fn [a i] (+ a (bit-and i 7))) 0 (range n)))

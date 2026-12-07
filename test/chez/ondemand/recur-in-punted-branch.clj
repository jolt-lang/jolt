;; A branch that recurs and cannot be compiled on demand takes its whole loop
;; (or fn arity) to the compiler: the compiler cannot recur into a running frame.
(set! *unchecked-math* true)
(defn lp [n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (+ acc i)) acc)))
(defn fr [i acc] (if (pos? i) (recur (dec i) (+ acc i)) acc))
(defn wh [n] (loop [i 0 acc []] (cond (>= i n) acc
                                      (even? i) (recur (inc i) (conj acc (* i 2)))
                                      :else (recur (inc i) acc))))
(set! *unchecked-math* false)
(defn lp2 [n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (+ acc i)) acc)))
(println (lp 10) (fr 10 0) (wh 7) (lp2 10))

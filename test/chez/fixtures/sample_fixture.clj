(ns sample-fixture)

(defn spin [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (inc i) (+ acc (bit-and i 7)))
      acc)))

(defn hot [n] (inc (spin (* 3 n))))

(defn cold [n] (inc (spin n)))

;; hot and cold take turns, in rounds much longer than a 1 ms interval, so a
;; stretch of noise in the CPU clock (a CI runner's) lands on both of them
;; rather than on whichever ran through it
(defn driver [n]
  (let [m (quot n 8)]
    (loop [r 0 acc 0]
      (if (< r 8)
        (recur (inc r) (+ acc (hot m) (cold m)))
        acc))))

;; arithmetic that leaves the fixnum fast path: the ratio sum is the generic +
;; inside the arithmetic's expansion, an out-of-line call, which is where a
;; frame in this loop stops. The sum has a line of its own (30), apart from the
;; jump back (31), where the loop's own interrupt check reads.
(defn ratio-spin [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (let [acc (+ acc 1/3)]
        (recur (inc i) acc))
      acc)))

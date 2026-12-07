;; Regression test for finding 7: a punted arity of a named multi-arity fn
;; must bind its self-name to the outer multi-arity wrapper, not only itself.

(set! *unchecked-math* true)

(defn g
  ([x] (+ (g x 1) 0))
  ([x y] y))

(defn multi-chain
  ([x] (+ (multi-chain x 10) 1))
  ([x y] (+ (multi-chain x y 100) 2))
  ([x y & more] (+ x y (first more))))

(def captured-multi
  (let [g :outer-shadowed
        k 7]
    (fn g
      ([x] (+ (g x k) 0))
      ([x y] (+ x y)))))

(def param-shadows-self
  (fn h
    ([h] (+ h 1))
    ([a b] (+ (h a) b))))

(def single-self-rec
  (fn fact [n]
    (if (<= n 1)
      1
      (* n (fact (dec n))))))

(println (g 5))
(println (multi-chain 3))
(println (captured-multi 5))
(println (param-shadows-self 4) (param-shadows-self 4 5))
(println (single-self-rec 5))

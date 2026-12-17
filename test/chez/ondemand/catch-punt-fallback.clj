;; Regression test for finding 6: a punt inside a lazy catch body must compile
;; through the fallback with the exception symbol and enclosing locals bound.

(set! *unchecked-math* true)

(defn risky [x]
  (try
    (/ 1 x)
    (catch ArithmeticException e
      (+ x 1))))

(defn risky-with-ex-and-locals [x y]
  (let [z 10]
    (try
      (/ 1 x)
      (catch IllegalArgumentException _
        :wrong)
      (catch ArithmeticException e
        (let [a (+ x y)]
          [(instance? ArithmeticException e) (+ a z)])))))

(defn risky-shadow-e []
  (let [e 100]
    (try
      (/ 1 0)
      (catch ArithmeticException e
        [(instance? ArithmeticException e) (+ 1 2)]))))

(println (risky 0) (risky 0))
(println (risky-with-ex-and-locals 0 5))
(println (risky-shadow-e))

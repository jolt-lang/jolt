;; A different recur path can demote the counter. The checked step must
;; not be used after a double, even when compiled before the other path.
(defn mixed [first-step?]
  (loop [i 0 n 0]
    (if (= n 3) i
      (if (= first-step? (zero? n))
        (recur (inc i) (inc n))
        (recur (+ i 0.5) (inc n))))))

;; With the other path compiled first, a literal recur demotes the slot.
;; The next inc must promote past Long/MAX_VALUE rather than overflow.
(defn promoted []
  (loop [i 0 n 0]
    (if (zero? n)
      (recur 9223372036854775807 (inc n))
      (if (= n 1) (recur (inc i) (inc n)) i))))

(defn shadow-counter []
  (loop [i 0]
    (if (zero? i) (let [i 8] (recur (inc i))) i)))
(defn shadow-inc []
  (let [inc (fn [x] (+ x 3))]
    (loop [i 0] (if (< i 2) (recur (inc i)) i))))
(println (mixed true) (mixed false) (promoted) (shadow-counter) (shadow-inc))

;; A typed macro expansion must still choose the primitive overload.
;; Falling back after expanding the operand must not expand it twice.
(def expansions (atom 0))
(defmacro typed [] (swap! expansions inc) 1.0)
(defn divide [] (/ (typed) 0))
(println (divide) @expansions)

(defmacro as-long [x] `(long ~x))
(defn overflow [x]
  (try (* (as-long x) 3)
       (catch ArithmeticException e (ex-message e))))
(println (overflow -4611686018427387904))

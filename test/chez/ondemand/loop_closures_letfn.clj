(ns ondemand.loop-closures-letfn)

;; loop/recur with varying arities and recur from inside lazy if/let branches.
(defn sum-to [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (let [next-i (inc i)
            step (+ acc next-i)]
        (recur next-i step))
      acc)))

(defn five-arg-loop [n]
  (loop [a 0 b 1 c 2 d 3 e 4]
    (if (>= a n)
      [a b c d e]
      (recur (inc a) (+ b 2) (+ c 3) (+ d 4) (+ e 5)))))

(defn fn-head-recur
  ([n] (fn-head-recur n 1))
  ([n acc]
   (if (<= n 1)
     acc
     (recur (dec n) (* acc n)))))

(defn var-recur [acc & xs]
  (if (seq xs)
    (recur (+ acc (first xs)) (rest xs))
    acc))

(println "loops" (sum-to 10) (five-arg-loop 4) (fn-head-recur 6) (var-recur 0 1 2 3 4))

;; Closures: captured locals across single-arity, multi-arity, nested, named fn.
(defn make-adder [base]
  (let [offset (* base 10)]
    (fn
      ([] offset)
      ([x] (+ offset x))
      ([x y] (+ offset x y)))))

(defn make-nested [a]
  (fn [b]
    (let [ab (+ a b)]
      (fn [c] (+ ab c)))))

(def fib-named
  (fn fib [n]
    (if (<= n 1)
      n
      (+ (fib (- n 1)) (fib (- n 2))))))

(let [a1 (make-adder 1)
      a2 (make-adder 5)
      n1 ((make-nested 10) 20)
      n2 ((make-nested 100) 200)]
  (println "closures"
           (a1) (a1 3) (a1 3 4)
           (a2) (a2 3) (a2 3 4)
           (n1 3) (n2 4)
           (fib-named 8)))

;; letfn: mutual recursion + capturing outer locals + returning closures.
(defn parity [offset n]
  (letfn [(my-even? [k] (if (zero? k) true (my-odd? (dec k))))
          (my-odd? [k] (if (zero? k) false (my-even? (dec k))))
          (tag [k] [(+ offset k) (my-even? k) (my-odd? k)])]
    (fn [] (tag n))))

(println "letfn" ((parity 100 6)) ((parity 100 7)))

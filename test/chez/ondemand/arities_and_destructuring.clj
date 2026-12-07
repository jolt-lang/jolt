(ns ondemand.arities-and-destructuring)

;; Multi-arity + variadic (leave 3-arg arity uncalled to exercise per-arity laziness).
(defn multi
  ([] :zero)
  ([a] [:one a])
  ([a b] [:two a b])
  ([a b c] [:three a b c])
  ([a b c d & more] [:many a b c d (vec more)]))

(defn var0 [& xs] (vec xs))
(defn var1 [a & xs] [a (vec xs)])
(defn var2 [a b & xs] [a b (vec xs)])

(println "multi"
         (multi)
         (multi 1)
         (multi 1 2)
         (multi 1 2 3 4)
         (multi 1 2 3 4 5 6)
         (apply multi [10 20 30 40 50]))
(println "var"
         (var0) (var0 :a :b)
         (var1 1) (var1 1 2 3)
         (var2 1 2) (var2 1 2 3 4))

;; Sequential & associative destructuring in defn, fn, let, loop.
(defn seq-destr [[a b & more :as all] [[x y] z]]
  [a b (vec more) (count all) (+ x y z)])

(defn map-destr [{:keys [a b] :or {b 10} :as m}
                 {:strs [s] :syms [q]}]
  [a b (count m) s q])

(defn var-destr [head & {:keys [k default] :or {default :none}}]
  [head k default])

(println "seq-destr" (seq-destr [1 2 3 4] [[10 20] 30]))
(println "map-destr" (map-destr {:a 5} {"s" "hi" 'q 99}))
(println "var-destr" (var-destr :h :k 42) (var-destr :h))

(let [[p & ps] [10 20 30]
      {:keys [x y] :or {y 7}} {:x 3}]
  (println "let-destr" p (vec ps) (+ x y)))

(println "loop-destr"
         (loop [[h & t] [1 2 3 4] acc 0]
           (if h
             (recur t (+ acc h))
             acc)))

;; :pre / :post condition maps on defn.
(defn positive-double [x]
  {:pre [(pos? x)]
   :post [(even? %)]}
  (* 2 x))

(println "prepost-ok" (positive-double 6))
(println "prepost-fail"
         (try
           (positive-double -1)
           :no-throw
           (catch AssertionError _ :assert-failed)))

;; On demand a local lets go of its value at its last use (ondemand.ss od-life), so each
;; shape here reads one again: after a part that compiles apart from the code around it,
;; on another path, in another round, or by a macro that does not name it in its call.
(defmacro reads-x [] 'x)
(defmacro reads-y [& body] `(do ~@body ~'y))

;; branches
(println (let [x 1] [(if (odd? x) (inc x) (dec x)) x]))
(println (let [x 1 y 2] [(if (odd? x) y x) (when (even? x) y) (if-not (odd? x) x y) x]))
(defn branch [c x y] (if c (let [a (inc x) b (+ a x) d (* a b)] [a b d y]) (if (nil? c) x [x y])))
(println (branch true 1 2) (branch nil 1 2) (branch false 1 2))
(println (let [x 1] (println (cond (nil? x) :nil (odd? x) (let [z x] (+ z x)) :else x)) (case x 1 (str x) x)))
(println (let [x [1 2]] (when-let [s (seq x)] (if-let [n (next s)] [(first n) x] x))))
(println (let [x 3] (and (pos? x) (or (neg? x) (and x (inc x))))))

;; loops
(println (let [x 10] (loop [i 0 acc []] (if (< i 3) (recur (inc i) (conj acc (+ i x) (if (odd? i) x (let [y (* x i)] y)))) acc))))
(println (let [x 2] [(vec (for [i (range x) j (range x) :when (or (= i x) (< j x))] [i j x])) x]))
(println (let [x (atom []) y [1 2 3]] (doseq [i y] (when (odd? i) (swap! x conj [i (count y)]))) (dotimes [i 2] (swap! x conj i)) @x))
(defn down [n x] (if (pos? n) (do (println x) (recur (dec n) (conj x n))) x))
(println (down 2 []))

;; fns
(println (let [x 1 f (fn [] x) g (fn [y] (fn [] [x y (f)]))] [(f) x (f) ((g 2)) x]))
(println (let [x 1] (letfn [(a [n] (if (pos? n) (b (dec n)) x)) (b [n] (a n))] [(a 3) x (b 2)])))
(println ((fn self [n x] (if (pos? n) (self (dec n) (inc x)) [x n])) 3 0))
(println (let [x 1] (map (fn [y] (let [z (+ x y)] (if (odd? z) x [z x]))) [1 2 3])))

;; metadata is code too
(println (let [x 1] ((fn [] (meta ^{:a x} [1])))))
(println (let [x 1 y 2] ((fn [] [(meta ^{:a x} {:b y}) (meta ^{:a x} #{y}) (:a (meta ^{:a x} (fn [] y)))]))))
(println (let [x 1 y 2] (if (pos? y) (meta ^{:a x} [y]) y)))
(println (let [x 1 y 2] ((fn [] (def ^{:a x} with-meta-x y) [with-meta-x (:a (meta #'with-meta-x))]))))

;; try
(defn tries [x f] (try (f x) (catch ArithmeticException e [:arith x (ex-message e)]) (catch Exception e (let [m (ex-data e)] [m x])) (finally (println :fin x))))
(println (tries 1 inc) (tries 0 #(quot 1 %)) (tries 2 (fn [x] (throw (ex-info "a" {:x x})))))
(println (let [x 1 y 2] [(try (throw (ex-info "b" {})) (catch Exception _ (+ x y)) (finally (println y))) x]))
(println (let [x 1] (try x (try (throw (Exception. "c")) (finally (println x))) (catch Exception e [(ex-message e) x]))))

;; a macro that reads what its call does not name
(println (let [x 1 y 2] (println y) [(reads-x) ((fn [] (reads-x))) (if (odd? x) (reads-y 3) 4)]))
(println (let [x 5] (println x) (defmacro const-x [] x) (inc x)))
(println (const-x))
(println (.size (proxy [java.util.HashMap] [] (size [] (println (some? this)) ((fn [] (+ 100 (proxy-super size))))))))
(println (.size (proxy [java.util.HashMap] [] (size [] (if (nil? this) 0 @(delay (+ 100 (proxy-super size))))))))

;; a mutable field is read off its instance
(defprotocol Counter (add [c n]) (reader [c]) (total [c]))
(deftype ACounter [^:unsynchronized-mutable n log]
  Counter
  (add [this k] (swap! log conj (identical? this this)) (let [m (+ n k)] (set! n m) (set! n (inc n)) n))
  (reader [this] (println (some? this)) (let [f (fn [] n)] (set! n 100) [(f) n]))
  (total [this] (println (some? this)) (try (set! n (inc n)) (if (pos? n) n this) (finally (set! n (inc n))))))
(let [c (->ACounter 1 (atom []))] (println (add c 2) (reader c) (total c)))

;; code that the compiler takes over
(defn punted [c x y] (if c (let [^long z x] [(+ z 1) y]) (let [^long z y] (+ z x))))
(defn punted-when [x y] [(when (odd? x) (let [^long z x] (+ z y))) x y])
(println (punted true 1 2) (punted false 1 2) (punted-when 1 2))
(defn punted-6 [a b c d e f] (if a (let [^long z b] [(+ z c) d e f]) f))
(println (punted-6 1 2 3 4 5 6) (punted-6 nil 2 3 4 5 6))

;; a ^:once fn lets go of what it captured: a second run finds nil
(defn twice [f] [(f) (try (f) (catch Exception e (.getSimpleName (class e))))])
(println (let [x [1 2] y [3]] (twice (^:once fn* [] [(count x) (if (seq x) y (count y))]))))
(println (let [x [1 2]] (twice (^:once fn* [] ((fn [] (count x)))))))
(println (let [x [1 2]] (twice (^:once fn* [] (loop [i 0 acc []] (if (< i 2) (recur (inc i) (conj acc (count x))) acc))))))
(println (let [x [1 2] f (^:once fn* [n] (if (pos? n) (do (println (count x)) (recur (dec n))) (count x)))] [(f 2) (f 1)]))
(println (let [x [1 2]] (twice (^:once fn* [] (try (count x) (finally (println (count x))))))))
(println (let [x [1 2] f (^:once fn* ([] (count x)) ([y] [(count x) y]) ([y & r] [y r (count x)]))] [(f 1) (f) (f 1 2)]))
(def runs (atom 0))
(println (let [v (list 1 2) s (lazy-seq (let [a (first v)] (when (= 1 (swap! runs inc)) (throw (Exception. "d"))) (list a :rest)))]
           [(try (seq s) (catch Exception e (ex-message e))) (seq s)]))

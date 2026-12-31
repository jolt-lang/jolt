;; A deftype's mutable fields in a method: each reference is a read of the field, set!
;; writes it, and a closure takes the value the field has when it is made, as compiled.
(definterface G (go []) (go1 [a]) (go2 [a b]))
(definterface B (guarded [seen]) (locked []) (printed []))
(defmacro show [& xs] `(println ~@(map (fn [x] `(pr-str ~x)) xs)))
(defmacro m-get [] 'x)
(defmacro m-put [v] (list 'set! 'x v))
(defmacro m-env [] (vec (sort (map name (keys &env)))))

;; reads and writes under each block, and what hides a field
(deftype Blocks [^:unsynchronized-mutable x ^:volatile-mutable y z]
  G
  (go [this]
    (let [seen (atom [])
          note (fn [v] (swap! seen conj v))]
      (loop [i 0]
        (when (< i 3) (set! x (+ x i)) (note x) (recur (inc i))))
      (.guarded this seen)
      (note (case x 21 (do (set! x 30) x) :no))
      (note (if-let [x nil] x [x z]))
      (note (try (throw (Exception. "caught")) (catch Exception x (.getMessage x))))
      (note (loop [x 0 w (inc x)] (if (< x 2) (recur (inc x) w) [x w])))
      (doseq [x [1 2]] (note x))
      (dotimes [i 2] (set! x (+ x i)))
      (note (.locked this))
      (note (.printed this))
      [x y @seen]))
  (go1 [this this] [this x y])
  (go2 [_ x n] (if (pos? n) (recur (conj x y) (dec n)) x))
  B
  (guarded [_ seen]
    (try (set! x 20) (throw (ex-info "e" {:v 1}))
         (catch Exception e (set! x (inc x)) (swap! seen conj [x (:v (ex-data e))]))
         (finally (set! y [x y]))))
  (locked [this] (locking this (set! x (inc x)) x))
  (printed [_] (with-out-str (set! x 5) (print x y))))
(let [b (Blocks. 1 2 3)]
  (show (.go b) (.go1 b :a) (.go2 b [] 2)))

;; closures over a field
(deftype Closures [^:unsynchronized-mutable x]
  G
  (go [this]
    (let [f (fn [] x) s (lazy-seq [x]) d (delay x)
          r (reify G (go [_] x) (go1 [_ a] [a x]) (go2 [_ a b] b))
          m (map (fn [_] x) [1]) c (for [i [1 2]] (+ i x)) p (for [i [1 2] j [x]] [i j])
          g (letfn [(h [w] (if (pos? w) (h (dec w)) x))] h)
          deep (fn [a] (fn [b] [a b x (m-get)]))]
      (set! x 5)
      [(f) (vec s) @d (.go r) (.go1 r 1) (vec m) (vec c) (vec p) (g 2) ((deep 1) 2) x]))
  (go1 [this a] (let [this a f (fn [] x)] (set! x 9) [this (f) x (m-env)]))
  (go2 [this a b] (swap! a conj x) (set! x (inc x)) (if (pos? b) (.go2 this a (dec b)) @a)))
(show (.go (Closures. 10)) (.go1 (Closures. 10) :a) (.go2 (Closures. 1) (atom []) 3))

;; code the evaluator hands to the compiler: a primitive hint, a macro of this file, and
;; more locals than a fn has parameters
(deftype Handed [^:unsynchronized-mutable x ^:unsynchronized-mutable ^long n]
  G
  (go [this]
    (let [a (let [^long k (identity 3)] (set! x (+ k 1)) [k x])
          b (do (m-put 7) [(m-get) x])
          c (let [this 1] (let [^long k (identity 2)] (set! x (+ x k this)) [x this]))]
      [a b c x]))
  (go1 [_ a]
    (let [l1 1 l2 2 l3 3 l4 4 l5 5 l6 6 l7 7 l8 8 l9 9 l10 10 l11 11 l12 12
          l13 13 l14 14 l15 15 l16 16 l17 17 l18 18 l19 19 l20 20 l21 21]
      (let [^long k (identity a)] (set! n (+ n k l1 l21)) [(+ l1 l2 l3 l4 l5 l6 l7 l8 l9 l10 l11 l12 l13 l14 l15 l16 l17 l18 l19 l20 l21) n])))
  (go2 [_ a b] (set! n (+ n (long a))) (when (> n b) (set! x [:over n])) [x n]))
(let [h (Handed. 0 100)]
  (show (.go h) (.go1 h 5) (.go2 h 1 126) (.go2 h 1 126) (.go2 h 1 126)))

;; the same method before and after it is compiled as a whole
(deftype Hot [^:unsynchronized-mutable x ^:unsynchronized-mutable ^double d]
  G
  (go [_] (set! x (inc x)) (set! d (* d 0.5)) x)
  (go1 [_ k] (let [f (fn [w] (+ w x))] (set! x (+ x k)) (f 0)))
  (go2 [this a b] (let [this (+ a b)] (set! x (+ x this)) [x d])))
(let [h (Hot. 0 1024.0)]
  (dotimes [_ 2000] (.go h) (.go1 h 1))
  (show (.go h) (.go1 h 1) (.go2 h 3 4)))

;; set! of a field inside a closure is refused, and so is one a local hides. The
;; evaluator compiles a closure when it is called, so each is.
(doseq [body '[((fn [] (set! x 1))) (.go (reify G (go [_] (set! x 1)))) (let [x 1] (set! x 2)) (let [^long k (identity 1)] ((fn [] (set! x k))))]]
  (println (try (eval (list 'deftype 'Refused [(with-meta 'x {:unsynchronized-mutable true})] 'G (list 'go ['_] body)))
                (.go (eval '(Refused. 1)))
                :compiled
                (catch Throwable e
                  (some (fn [t] (re-find #"Cannot assign to non-mutable: x" (str (.getMessage t))))
                        (take-while some? (iterate (fn [t] (.getCause t)) e)))))))

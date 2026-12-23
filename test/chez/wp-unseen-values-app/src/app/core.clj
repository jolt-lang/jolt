(ns app.core)

;; Values that reach a typed param, call result or field by a way other than the
;; call that typed it: a recur or a self-call, an impl the fixpoint reads no body
;; of, a second def, a hint's own cast. Each check says what Clojure on the JVM
;; answers. Typed wrongly, a built binary answers something else or crashes.
;; Prints ok, or a line per wrong answer.

(def failures (atom 0))
(defmacro check [label want e]
  `(let [got# (try ~e (catch Throwable ex# (symbol (.getSimpleName (class ex#)))))]
     (when-not (= ~want got#)
       (swap! failures inc)
       (println ~label "want" (pr-str ~want) "got" (pr-str got#)))))

(def n (atom 1))

;; --- a closure's param is what recur or its own name passes, too --------------
(defrecord RX [p q])
(defrecord RY [q p])
(defn closures []
  (check :recur [3 4] (mapv (fn [x] (if (string? x) (count x) (recur (str x)))) [1.5 22.5]))
  (check :recur-nil [:nil] (mapv (fn [x k] (if (zero? k) (if (nil? x) :nil x) (recur nil (dec k)))) [1.5] [1]))
  (check :recur-record [2] (mapv (fn [m k] (if (zero? k) (:p m) (recur (->RY 1 2) (dec k)))) [(->RX 10 20)] [1]))
  (check :self [3 4] (mapv (fn g [x] (if (string? x) (count x) (g (str x)))) [1.5 22.5]))
  (check :self-nil [1.5 :nil] (mapv (fn g [x] (if (nil? x) :nil (if (> x 100.0) (g nil) x))) [1.5 220.5]))
  (check :self-arity [3] (mapv (fn g ([x] (if (string? x) (count x) (g x 1))) ([x k] (g (str x)))) [1.5]))
  (check :self-value [3] (mapv (fn g [x] (if (string? x) (count x) (first (map g [(str x)])))) [1.5]))
  (check :self-shadow [3] (let [g (fn [x] 1.5)]
                            [(let [v (mapv (fn g [x] (if (nil? x) 3 (g nil))) [@n])] (nth v 0))]))
  (check :reduce 7 (reduce (fn [a x] (if (string? x) (+ a (count x)) (recur a (str x)))) 0 [1.5 22.5]))
  (check :reduce-self 7 (reduce (fn g [a x] (if (string? x) (+ a (count x)) (g a (str x)))) 0 [1.5 22.5]))
  (check :reduce-acc 3 (reduce (fn [a x] (if (string? a) (count a) (recur (str a) x))) 0.5 [1.5]))
  (check :filterv [22.5] (filterv (fn [x] (if (nil? x) true (if (> x 5.0) (recur nil) false))) [1.5 22.5]))
  (check :keep ["k" "k"] (vec (keep (fn [x] (if (keyword? x) (name x) (recur :k))) ["a" "b"])))
  (check :run! [3 4] (let [a (atom [])]
                       (run! (fn [x] (if (string? x) (swap! a conj (count x)) (recur (str x)))) [1.5 22.5])
                       @a))
  ;; a param the closure hands itself unchanged keeps its type
  (check :passed [4.5] (mapv (fn [x k] (if (zero? k) (* x 3.0) (recur x (dec k)))) [1.5] [2]))
  ;; a hint casts: what the vector holds is not what the param is
  (check :long [3 6] (mapv (fn [^long x] (* x 3)) [1.5 2.5]))
  (check :long-str ["1"] (mapv (fn [^long x] (str x)) [1.5]))
  (check :long-acc 4 (reduce (fn [^long a x] (* a 2)) 1.5 [1 2]))
  (check :double ["1.0" "2.0"] (mapv (fn [^double x] (str x)) [1 2])))

;; --- a protocol call answers what any impl returns ----------------------------
(defprotocol PReify (p-reify [this]))
(defrecord Reify1 [] PReify (p-reify [_] 1.5))
(defprotocol PExtend (p-extend [this]))
(defrecord Extend1 [] PExtend (p-extend [_] 1.5))
(defrecord Extend2 [])
(extend Extend2 PExtend {:p-extend (fn [_] 3)})
(defprotocol PDyn (p-dyn [this]))
(defrecord Dyn1 [] PDyn (p-dyn [_] 1.5))
(defn extend-dyn! [c p v] (extend c p {:p-dyn (fn [_] v)}))
(defprotocol PArity (p-arity [this] [this x]))
(defrecord Arity1 [] PArity (p-arity [_] 1.5) (p-arity [_ x] nil))
(defprotocol PArity2 (p-arity2 [this] [this x]))
(extend-type String PArity2 (p-arity2 ([_] "abc") ([_ x] [1 2])))
(defprotocol PMeta :extend-via-metadata true (p-meta [this]))
(defrecord Meta1 [] PMeta (p-meta [_] 1.5))
(defprotocol PField (p-field [this]))
(defrecord Held [v])
(defrecord Field1 [] PField (p-field [_] (->Held 5)))
(defprotocol PRecur (p-recur [this]) (p-recur-nil [this]))
(defrecord Recur1 [zz])
(extend-type Recur1 PRecur
  (p-recur [this] (let [z (:zz this)] (if (= z 1) :done (recur {:zz 1}))))
  (p-recur-nil [this] (if (nil? this) :nil (recur nil))))
(defprotocol PClosure (p-closure [this x]))
(deftype Closure1 [] PClosure (p-closure [this x] (if (string? x) (count x) (recur (str x)))))

(defn protocols []
  (check :reify [3.0 6] (mapv (fn [p] (* 2 (p-reify p))) [(->Reify1) (reify PReify (p-reify [_] 3))]))
  (check :reify-nil :nil (let [r (p-reify (reify PReify (p-reify [_] nil)))] (if (nil? r) :nil r)))
  (check :extend [3.0 6] (mapv (fn [p] (* 2 (p-extend p))) [(->Extend1) (->Extend2)]))
  (check :extend-dyn :nil (do (extend-dyn! String PDyn nil)
                              (let [r (p-dyn "s")] (if (nil? r) :nil (* 2.0 r)))))
  (check :arity [3.0 :nil] [(* 2.0 (p-arity (->Arity1)))
                            (let [r (p-arity (->Arity1) 1)] (if (nil? r) :nil (* 2.0 r)))])
  (check :arity-extend [3 2] [(count (p-arity2 "a")) (count (p-arity2 "a" 1))])
  (check :metadata [3.0 6] (mapv (fn [p] (* 2 (p-meta p))) [(->Meta1) (with-meta {} {`p-meta (fn [_] 3)})]))
  (check :field [5 7 nil] (mapv (fn [p] (:v (p-field p)))
                                [(->Field1) (reify PField (p-field [_] {:v 7})) (reify PField (p-field [_] nil))]))
  (check :recur-this [:done :nil] [(p-recur (->Recur1 1.5)) (p-recur-nil (->Recur1 1.5))])
  (check :recur-method 3 (p-closure (->Closure1) 1.5)))

;; --- one name, two defs -------------------------------------------------------
(defn let-def [] 1.5)
(defn use-let-def [] (* 2 (let-def)))
(let [c 3] (defn let-def [] c))
(defn when-def [] "abc")
(defn use-when-def [] (count (when-def)))
(when (pos? @n) (defn when-def [] [1 2]))

;; --- a ^long field holds a long ------------------------------------------------
(defrecord Longs [^long a b])
(deftype LongsT [^long a])
(defrecord LongsWide [a b c d e f g h ^long i j])
(defprotocol PLongs (p-longs [this]))
(defrecord Longs1 [^long a] PLongs (p-longs [_] (* a 2)))

(defn fields []
  (check :let-def 6 (use-let-def))
  (check :when-def 2 (use-when-def))
  (check :long-field [1 1 0 2] (let [r (->Longs 1.5 2)]
                                 [(:a r) (:a (Longs. 1.5 2)) (:a (assoc r :a 1/2)) (:a (into r {:a 2.5}))]))
  (check :long-field-computed 1 (:a (->Longs (* 1.5 @n) 2)))
  (check :long-field-type 1 (.-a (LongsT. 1.5)))
  (check :long-field-wide [9 1] (let [r (->LongsWide 1 2 3 4 5 6 7 8 9.5 10)] [(:i r) (:i (assoc r :i 1.5))]))
  (check :long-field-method 2 (p-longs (->Longs1 1.5)))
  (check :long-field-nil 'NullPointerException (->Longs (when (neg? @n) 1) 2))
  (check :long-field-string 'ClassCastException (assoc (->Longs 1 2) :a "s")))

;; --- arithmetic is two operands at a time ---------------------------------------
(defn sub3 [a b c] (- a b c))
(defn arithmetic []
  (check :sub 0.5 (- 9007199254740993 9007199254740992 (* 0.5 @n)))
  (check :sub-params 0.5 (sub3 9007199254740993 9007199254740992 0.5))
  (check :add 9.007199254740994E15 (+ 9007199254740992 1 1 (* 0.5 @n)))
  (check :double-first 9.007199254740992E15 (+ (* 0.5 @n) 9007199254740992 0)))

(defn -main [& _]
  (closures)
  (protocols)
  (fields)
  (arithmetic)
  (println (if (zero? @failures) "ok" (str @failures " wrong"))))

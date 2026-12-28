;; A read of a deftype's primitive field is that primitive to the compiler, so
;; division by zero through one answers as it does there: (.x r), (.-x r),
;; (. r x), a local bound to one, and a method's own mutable field.
(defmacro e [x] `(try ~x (catch Throwable t# (.getMessage t#))))
(defprotocol P (go [_]) (go-long [_]))
(defrecord R [^double x ^long n y])
(deftype M [^:unsynchronized-mutable ^double x ^:unsynchronized-mutable ^long n]
  P (go [_] (/ x 0)) (go-long [_] (quot n 0)))
(defn reads [^R r]
  [(e (/ (.x r) 0)) (e (/ (.-x r) 0)) (e (/ (. r x) 0)) (e (/ (. r -x) 0))
   (e (let [d (.x r)] (/ d 0))) (e (/ (.y r) 0)) (e (/ (:x r) 0))])
(defn long-reads [^R r]
  [(e (quot (.n r) 0)) (e (rem (.-n r) 0)) (e (let [n (.n r)] (quot n 0))) (e (quot (.y r) 0))])
(defn untyped [r] [(e (/ (.x r) 0)) (e (quot (.n r) 0))])
(println (reads (R. 1 2 3.0)) (long-reads (R. 1 2 3)) (untyped (R. 1 2 3))
         (e (go (M. 1 2))) (e (go-long (M. 1 2))))

;; Exercise the same generated slot calls across two layouts. The index is
;; only a hint. A hit must still coerce the value and read the current object.
(deftype Shifted [pad ^:unsynchronized-mutable ^long x])
(defn write-read [obj v]
  [(clojure.core/__deftype-slot-set! obj :x 0 2 v)
   (clojure.core/__deftype-mutable-slot obj :x 0 2)])
(let [a (M. 0 0) b (M. 0 0) c (Shifted. :pad 0)]
  (println (mapv #(write-read %1 %2) [a b c c a] [1 2 3.5 4.5 5]))
  (println (mapv #(.-x %) [a b c])))

;; A computed operand must still run, once and in source order.
(let [seen (atom [])
      arg (fn [k v] (swap! seen conj k) v)
      m (M. 0 0)]
  (clojure.core/__deftype-slot-set! (arg :obj m) :x (arg :index 0) 2 (arg :value 6))
  (println (clojure.core/__deftype-mutable-slot m :x 0 (arg :width 2)) @seen))

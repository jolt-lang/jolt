(require '[clojure.string :as str]
         '[jolt.fibers :as fib]
         '[jolt.continuations :as k]
         '[jolt.scheme :as scheme]
         '[clojure.core.async :as async])

(def MOD 1000000007)
(def capture (scheme/proc "call/cc"))
(def samples? (= "--samples" (first *command-line-args*)))
(def selected (if samples? (set (rest *command-line-args*))
                  (when (seq *command-line-args*) #{(first *command-line-args*)})))

(defn bench [label warmups runs f]
  (when (or (empty? selected) (contains? selected label))
    (dotimes [_ warmups] (f))
    (let [samples (mapv (fn [_]
                          (let [t0 (System/nanoTime)
                                v (f)]
                            [(- (System/nanoTime) t0) v]))
                        (range runs))]
      ;; The gate checks every answer and uses the original nanosecond counts.
      ;; Keep printing outside the batch, including in this mode.
      (if samples?
        (doseq [[dt v] samples] (println (str "SAMPLE|" label "|" dt "|" v)))
        (let [s (sort (map first samples))
              med (nth s (quot (count s) 2))]
          (println (str "BENCH|" label "|" (/ med 1e6) "|" (/ (first s) 1e6)
                        "|" (second (last samples)))))))))

;; 1. Tight loop/recur arithmetic
(defn sum-squares [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (inc i) (mod (+ acc (* i i)) MOD))
      acc)))

;; 2. Recursive fib
(defn fib [n]
  (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

;; 3. Recursive tak
(defn tak [x y z]
  (if (< y x)
    (tak (tak (- x 1) y z)
         (tak (- y 1) z x)
         (tak (- z 1) x y))
    z))

;; 4. Persistent vector build
(defn vec-conj [n]
  (loop [i 0 v []]
    (if (< i n) (recur (inc i) (conj v i)) (count v))))

;; 5. Transient vector build
(defn vec-transient [n]
  (loop [i 0 v (transient [])]
    (if (< i n) (recur (inc i) (conj! v i)) (count (persistent! v)))))

;; 6. Vector nth lookups
(def vec-10k (vec (range 10000)))
(defn vec-nth-loop [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (inc i) (+ acc (nth vec-10k (mod (* i 7919) 10000))))
      acc)))

;; 7. Persistent hash-map build
(defn map-assoc [n]
  (loop [i 0 m {}]
    (if (< i n) (recur (inc i) (assoc m i (* i 3))) (count m))))

;; 8. Hash-map keyword lookups
(def kw-map {:a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8
             :i 9 :j 10 :k 11 :l 12 :m 13 :n 14 :o 15 :p 16})
(defn map-kw-get [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (inc i) (+ acc (:a kw-map) (:h kw-map) (:p kw-map) (:z kw-map 0)))
      acc)))

;; 9. Lazy seq pipeline
(defn lazy-pipe [n]
  (->> (range n)
       (map inc)
       (filter odd?)
       (map (fn [x] (mod (* x 7) MOD)))
       (reduce (fn [a x] (mod (+ a x) MOD)) 0)))

;; 10. Transducer pipeline
(def xf (comp (map inc) (filter odd?) (map (fn [x] (mod (* x 7) MOD)))))
(defn xduce-pipe [n]
  (transduce xf (fn ([a] a) ([a x] (mod (+ a x) MOD))) 0 (range n)))

;; 11. Protocol + defrecord dispatch
(defprotocol Valued (pval [this dx]))
(defrecord Point [x y]
  Valued
  (pval [this dx] (+ (:x this) (:y this) dx)))
(def pt (->Point 13 29))
(defn proto-loop [n]
  (loop [i 0 acc 0]
    (if (< i n) (recur (inc i) (+ acc (pval pt i))) acc)))

;; 12. Record field access
(defn rec-field-loop [n]
  (loop [i 0 acc 0]
    (if (< i n) (recur (inc i) (+ acc (.-x pt) (.-y pt))) acc)))

;; 13. Multimethod dispatch
(defmulti mm-op :tag)
(defmethod mm-op :add [m] (+ (:a m) (:b m)))
(defmethod mm-op :mul [m] (* (:a m) (:b m)))
(def m-add {:tag :add :a 7 :b 11})
(def m-mul {:tag :mul :a 7 :b 11})
(defn multi-loop [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (inc i) (+ acc (mm-op (if (even? i) m-add m-mul))))
      acc)))

;; 14. Sorted-map build + lookup
(defn sorted-map-bench [n]
  (let [m (loop [i 0 m (sorted-map)]
            (if (< i n) (recur (inc i) (assoc m (mod (* i 7919) n) i)) m))]
    (loop [i 0 acc 0]
      (if (< i n) (recur (inc i) (+ acc (get m i 0))) acc))))

;; 15. Regex + str/split
(def big-str (apply str (repeat 20000 "alpha123beta456gamma,")))
(defn regex-str-bench []
  (+ (count (re-seq #"[a-z]+" big-str))
     (count (str/split big-str #","))))

;; 16. Fibers + unbuffered channel rendezvous
(defn fiber-chan-bench [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (let [ch (async/chan)
            f (fib/spawn (fn [] (+ i (async/<!! ch))))]
        (async/>!! ch (* i 2))
        (recur (inc i) (+ acc (fib/join f))))
      acc)))

;; 17. One-shot continuation escape
(defn oneshot-cc-bench [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (let [v (k/call-cc (fn [esc] (esc (+ i 7))))]
        (recur (inc i) (+ acc v)))
      acc)))

;; 18. Multi-shot continuation capture & resume
(defn multishot-cc-bench [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (let [seen (atom 0)
            saved (atom nil)
            r (capture (fn [c] (reset! saved c) 1))]
        (swap! seen + r)
        (when (= @seen 1) (@saved 2))
        (recur (inc i) (+ acc @seen)))
      acc)))

;; 19. Dynamic binding push/read/pop
(def ^:dynamic *dval* 1)
(defn dyn-binding-bench [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (inc i) (+ acc (binding [*dval* i] (+ *dval* 1))))
      acc)))

;; 20. Collection edit-chain: assoc/dissoc on array map
(defn edit-chain-assoc-dissoc [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (let [m (-> {:a i :b 2 :c 3 :d 4}
                  (assoc :e (+ i 1))
                  (assoc :f (+ i 2))
                  (dissoc :b)
                  (assoc :g (+ i 3)))]
        (recur (inc i) (+ acc (:e m) (:f m) (:g m) (count m))))
      acc)))

;; 21. Collection edit-chain: update/cond-> on array map
(defn edit-chain-update-cond [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (let [m (cond-> {:a i :b 1 :c 2}
                true (update :a inc)
                (even? i) (assoc :d 10)
                (odd? i) (update :b + 3)
                true (assoc :e 5))]
        (recur (inc i) (+ acc (:a m) (:b m) (or (:d m) 0) (:e m))))
      acc)))

(bench "loop/recur 500k"              2 5 #(sum-squares 500000))
(bench "fib 32"                       1 5 #(fib 32))
(bench "tak 24 16 8"                  1 5 #(tak 24 16 8))
(bench "vec conj 200k"                2 5 #(vec-conj 200000))
(bench "vec transient 200k"           2 5 #(vec-transient 200000))
(bench "vec nth 500k"                 2 5 #(vec-nth-loop 500000))
(bench "map assoc 50k"                2 5 #(map-assoc 50000))
(bench "map kw-get 500k"              2 5 #(map-kw-get 500000))
(bench "lazy-seq pipe 200k"           2 5 #(lazy-pipe 200000))
(bench "transduce pipe 200k"          2 5 #(xduce-pipe 200000))
(bench "protocol dispatch 500k"       2 5 #(proto-loop 500000))
(bench "record field 500k"            2 5 #(rec-field-loop 500000))
(bench "multimethod 200k"             2 5 #(multi-loop 200000))
(bench "sorted-map 20k"               2 5 #(sorted-map-bench 20000))
(bench "regex+split 20k"              2 5 #(regex-str-bench))
(bench "fiber+chan 2k"                2 5 #(fiber-chan-bench 2000))
(bench "one-shot call-cc 50k"         2 5 #(oneshot-cc-bench 50000))
(bench "multi-shot call/cc 2k"        2 5 #(multishot-cc-bench 2000))
(bench "dynamic binding 50k"          2 5 #(dyn-binding-bench 50000))
(bench "edit-chain assoc/dissoc 100k" 2 5 #(edit-chain-assoc-dissoc 100000))
(bench "edit-chain update/cond-> 100k" 2 5 #(edit-chain-update-cond 100000))

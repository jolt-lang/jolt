;; jolt.gpu gate: random kernels over random views of buffers, against a model
;; that never sees a stride. The model numbers a buffer's cells 0, 1, 2 ... in
;; nested vectors, cuts those with subvec and mapv vector as the views are cut,
;; and runs the kernel's own body over them. So it knows which cells a view has,
;; which index is out of bounds, and what every cell of the whole buffer should
;; hold after, those around the view included.
;; Run: bin/jolt run test/chez/gpu-views-test.clj [seed [kernels]]
(ns gpu-views-test
  (:require [jolt.gpu :as gpu]))

(def seed (parse-long (or (first *command-line-args*) "1")))
(def kernels (parse-long (or (second *command-line-args*) "60")))
(def failures (atom 0))
(def seen (atom {}))
(defn fail! [& msg] (swap! failures inc) (apply println "FAIL" msg))

(def rng (atom seed))
(defn rnd [n] (mod (bit-shift-right (swap! rng #(mod (+ (* % 1103515245) 12345) 2147483648)) 8) n))
(defn pick [xs] (nth xs (rnd (count xs))))

;; --- views: [buffer, its cells' numbers as nested vectors] ----------------------

(def height 7)
(def width 8)
(defn whole [b] [b (mapv vec (partition width (range (* height width))))])
(defn transposed [[b g]] [(gpu/trans b) (apply mapv vector g)])
(defn part [[b g] i j h w] [(gpu/submatrix b i j h w) (mapv #(subvec % j (+ j w)) (subvec g i (+ i h)))])
(defn some-rows [[b g] from to] [(gpu/rows b from to) (subvec g from to)])
(defn extents [[_ g]] [(count g) (count (first g))])
(defn some-view [v]
  (nth (iterate (fn [v]
                  (let [[n m] (extents v) i (rnd n) j (rnd m)]
                    (case (int (rnd 3))
                      0 (transposed v)
                      1 (part v i j (inc (rnd (- n i))) (inc (rnd (- m j))))
                      2 (some-rows v i (+ i 1 (rnd (- n i)))))))
                v)
       (rnd 4)))

;; --- the model ----------------------------------------------------------------------

(def ^:dynamic *cells* nil)
(defn cell [g i j]
  (or (when-not (or (neg? i) (neg? j)) (get-in g [i j])) (throw (ex-info "outside" {:outside true}))))
(defn read-cell [[id g] i j] (get-in @*cells* [id (cell g i j)]))
(defn write-cell! [[id g] i j v] (let [c (cell g i j)] (swap! *cells* assoc-in [id c] (long v)) v))
(defn model
  "The kernel as a function of its arrays, [name grid] each, and its longs."
  [params ranges body]
  (let [swap (fn swap [f] (cond (seq? f) (apply list (map swap f)) (vector? f) (mapv swap f)
                                (= 'aget f) `read-cell (= 'aset f) `write-cell! :else f))]
    (binding [*ns* (the-ns 'gpu-views-test)]
      (eval (list 'fn params (list 'doseq (into [] (mapcat (fn [[i n]] [i (list 'range n)])) (partition 2 ranges)) (swap body)))))))

;; --- random kernels -------------------------------------------------------------------

(defn index [vars d]
  (let [g #(index vars (dec d))]
    (if (or (zero? d) (zero? (rnd 3)))
      (if (zero? (rnd 4)) (rnd 4) (pick vars))
      (case (int (rnd 8))
        0 (list 'inc (g)) 1 (list 'dec (g)) 2 (list '+ (g) (rnd 3)) 3 (list '- (g) (rnd 3))
        4 (list 'max (g) (g)) 5 (list 'min (g) (g)) 6 (list 'quot (g) (inc (rnd 3))) 7 (list '- (g) (g))))))

(defn value [vars d]
  (if (zero? d)
    (list 'mod (index vars 1) 97)
    (let [g #(value vars (dec d)) x (pick vars) v (symbol (str "v" d)) p (symbol (str "p" d))]
      (case (int (rnd 7))
        (0 1) (list 'aget (pick '[a b]) (index vars 2) (index vars 2))
        2 (list 'let [v (index vars 2)] (value (conj vars v) (dec d)))
        3 (list 'if (pick [(list '< x 'n) (list '< -1 x 'k) (list 'and (list '>= x 0) (list '< x 'm)) (list '< (list 'inc x) 'n)]) (g) (g))
        4 (list 'loop [p (pick [0 0 1 x]) v 0]
                (list 'if (list '< p (pick '[n k m q 3]))
                      (list 'recur (list 'inc p) (list 'mod (list '+ v (value (conj vars p) (dec d))) 1009))
                      v))
        5 (list 'nth [(g) (g)] (list 'bit-and x 1))
        6 (list 'mod (list '+ (g) (g)) 1009)))))

(defn random-kernel
  "[kind params ranges body]: c[i j] or c[2i+1 j], or with one of i and j a
  computed index, set to a random value, over ranges that may pass its extents."
  []
  (let [kind (pick [:long :int]) hint #(with-meta %1 {:tag %2})
        ranges (pick '[[i n j m] [j m i n] [i n] [j m] [i q j m] [i (quot n 2) j m] [i (max n 2) j m] [i (inc n) j m]])
        given (set (take-nth 2 ranges)) vars (into (vec (take-nth 2 ranges)) '[n k m q])
        i (if (zero? (rnd 4)) '(+ (* 2 i) 1) 'i)
        at [(if (given 'i) i (index vars 2)) (if (given 'j) 'j (index vars 2))]
        v (value vars 3)]
    [kind [(hint '[a n k] 'longs) (hint '[b k m] 'longs) (hint '[c n m] ({:long 'longs :int 'ints} kind)) (hint 'q 'long)]
     ranges
     (concat '(aset c) at [(if (zero? (rnd 2)) (list 'mod (list '+ (concat '(aget c) at) v) 1009) v)])]))

;; --- running them ----------------------------------------------------------------------

(defn outcome [f]
  (try (f) :ran (catch ArrayIndexOutOfBoundsException _ :outside)
       (catch clojure.lang.ExceptionInfo e (if (:outside (ex-data e)) :outside (throw e)))))

(defn run-kernel! [k f kind shown]
  (let [data (fn [] (vec (repeatedly (* height width) #(rnd 1000))))
        [ca cb cc] [(data) (data) (data)] q (pick [0 1 2 3 5 8 -1])]
    (with-open [ba (gpu/buffer :long height width) bb (gpu/buffer :long height width) bc (gpu/buffer kind height width)]
      (gpu/write! ba ca) (gpu/write! bb cb)
      (let [[va vb vc] (map (comp some-view whole) [ba bb bc])
            [[an ak] [bk bm] [cn cm]] (map extents [va vb vc])
            [n k' m] [(min an cn) (min ak bk) (min bm cm)]
            [va vb vc] [(part va 0 0 n k') (part vb 0 0 k' m) (part vc 0 0 n m)]
            want (binding [*cells* (atom {:a ca :b cb :c cc})]
                   [(outcome #(f [:a (second va)] [:b (second vb)] [:c (second vc)] q n k' m)) (:c @*cells*)])
            inside (set (flatten (second vc)))
            around (fn [cells] (keep-indexed (fn [i x] (when-not (inside i) x)) cells))]
        (swap! seen update (first want) (fnil inc 0))
        ;; the copy with the needless checks left out, and the one with them all
        (doseq [k (cond-> [k] (:checked k) (conj (assoc k :fast (:checked k) :checked nil :id (str (:id k) "c"))))]
          (gpu/write! bc cc)
          (let [got [(outcome #(gpu/__run k [(first va) (first vb) (first vc) q])) (vec (gpu/read bc))]]
            (when-not (= (first want) (first got)) (fail! "want" (first want) "got" (first got) shown))
            (when-not (or (= want got) (= :outside (first want))) (fail! "another answer from" shown))
            (when-not (= (around cc) (around (second got))) (fail! "a write outside the view by" shown))
            (when-not (= [ca cb] [(vec (gpu/read ba)) (vec (gpu/read bb))]) (fail! "a write to an input by" shown))))))))

(if-not (gpu/available?)
  (do (println "gpu-views-test: skipped (no device)")
      (when (= "1" (System/getenv "GPU_REQUIRE")) (System/exit 1)))
  (do
    (dotimes [_ kernels]
      (let [[kind params ranges body] (random-kernel)
            shown (pr-str params ranges body)
            k (gpu/compile-kernel params ranges [body])
            f (model '[a b c q n k m] ranges body)]
        (dotimes [_ 4] (run-kernel! k f kind shown))))
    ;; a generator that stopped reaching one of the two would prove little
    (when-not (every? #(< (quot kernels 4) (get @seen % 0)) [:ran :outside]) (fail! "too few of one outcome" @seen))
    (println "gpu-views-test: seed" seed "," kernels "kernels," @seen)))
(shutdown-agents)
(if (zero? @failures) (println "GPU views OK") (do (println @failures "gpu-views-test failure(s)") (System/exit 1)))

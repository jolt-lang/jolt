;; jolt.gpu gate. Without a device: kernels that must not compile, what the range
;; analysis drops, and (with spirv-val on PATH) that every SPIR-V module is valid.
;; With one: every kernel's answers against an oracle that is not the GPU's code
;; (the body as a native region per index, or plain Clojure), the copy with
;; checks left out against the one with all of them, the exceptions, batches and
;; the buffers' lifetimes, and random long programs against native regions.
;; GPU_REQUIRE=1 makes a machine without a device a failure rather than a skip.
;; Run: bin/jolt run test/chez/gpu-test.clj   (JOLT_GPU=vulkan picks the backend)
(ns gpu-test
  (:require [clojure.string :as str]
            [clojure.java.shell :as sh]
            [jolt.gpu :as gpu]
            [jolt.gpu.spirv :as spirv]
            [jolt.gpu.vulkan :as vulkan]
            [jolt.native :as native :refer [defnative]]))

(def failures (atom 0))
(def checks (atom 0))
(defn fail! [& msg] (swap! failures inc) (println "FAIL" (str/join " " msg)))
(defn check= [what want got]
  (swap! checks inc)
  (when-not (= want got) (fail! what "want" (pr-str want) "got" (pr-str got))))
(defn thrown [f]
  (try (f) :no-throw (catch Throwable t [(symbol (.getSimpleName (class t))) (ex-message t)])))

;; --- what must not compile -----------------------------------------------------------

(defnative sq [x] (* x x))
(defnative poly-at [xs i] (+ (sq (aget xs i)) 1.0))
(defnative put! [ys i v] (aset ys i v))
(defnative fact [n] (if (<= n 1) 1 (* n (fact (dec n)))))

(defn rejects [what re params ranges & body]
  (swap! checks inc)
  (let [m (try (gpu/compile-kernel params ranges body) nil (catch Throwable t (str (ex-message t))))]
    (cond (nil? m) (fail! what "compiled")
          (not (re-find re m)) (fail! what "raised" (pr-str m)))))

(rejects "write elsewhere" #"would race" '[^floats a] '[i (alength a)] '(aset a 0 1.0))
(rejects "write shifted" #"would race" '[^floats a ^long k] '[i (alength a)] '(aset a (+ i k) 1.0))
(rejects "read a neighbour of a written array" #"write to a second buffer" '[^floats a] '[i (alength a)]
         '(aset a i (aget a (dec i))))
(rejects "offset past the stride" #"would race" '[^floats a ^long n] '[i n] '(aset a (+ (* 2 i) 2) 1.0))
(rejects "two strides" #"would race" '[^floats a ^long n] '[i n] '(do (aset a (* 2 i) 1.0) (aset a (* 3 i) 1.0)))
(rejects "negative stride" #"would race" '[^floats a ^long n] '[i n] '(aset a (- n i) 1.0))
(rejects "half a 2d index" #"would race" '[^floats a ^long w ^long h] '[y h x w] '(aset a x 1.0))
(rejects "wrong width" #"would race" '[^floats a ^long w ^long h] '[y h x w] '(aset a (+ x (* y h)) 1.0))
(rejects "two layouts" #"would race" '[^floats a ^long w ^long h] '[y h x w]
         '(do (aset a (+ x (* y w)) 1.0) (aset a (+ y (* x h)) 1.0)))
(rejects "a loop's index" #"would race" '[^floats a] '[i (alength a)] '(dotimes [j 3] (aset a j 1.0)))
(rejects "a write through a helper" #"would race" '[^floats a] '[i (alength a)] '(gpu-test/put! a 0 1.0))
(rejects "doubles" #"32-bit floats" '[^doubles a] '[i 1] '(aget a i))
(rejects "no hint" #"needs a type hint" '[a] '[i 1] 'a)
(rejects "arrays inside" #"cannot create an array" '[^long n] '[i n] '(let [a (double-array 3)] (aset a 0 1.0)))
(rejects "recursion" #"is recursive" '[^long n] '[i n] '(gpu-test/fact i))
(rejects "no body" #"no body" '[^long n] '[i n])
(rejects "ranges" #"index ranges" '[^long n] '[i] 'i)
(rejects "four ranges" #"index ranges" '[^long n] '[a n b n c n d n] 'a)
(rejects "an index twice" #"index ranges" '[^long n] '[i n i n] 'i)
(rejects "extent of an index" #"cannot depend on another index" '[^long n] '[y n x y] 'x)
(rejects "31 buffers" #"at most 30 buffers" (mapv #(with-meta (symbol (str "b" %)) {:tag 'longs}) (range 31)) '[i 1] '(aget b0 i))
(rejects "extent from data" #"long arithmetic over the" '[^longs a] '[i (aget a 0)] 'i)
(rejects "double extent" #"long count" '[^float n] '[i n] 'i)
(rejects "ordinary fn" #"not allowed in a native region" '[^long n] '[i n] '(println i))
(rejects "store a float in ints" #"aset stores" '[^ints a] '[i (alength a)] '(aset a i 1.5))
(rejects "same name twice" #"different names" '[^long n ^long n] '[i n] 'n)

;; --- running kernels held as data ------------------------------------------------------

(def device? (gpu/available?))
(def validator? (try (zero? (:exit (sh/sh "spirv-val" "--version"))) (catch Throwable _ false)))
(println "gpu-test:" (if device? (str "device " (pr-str (gpu/device))) "no device") (if validator? "with spirv-val" "without spirv-val"))
(when (and (not device?) (System/getenv "GPU_REQUIRE")) (fail! "GPU_REQUIRE is set and there is no device"))

(defn validate! [what code]
  (when validator?
    (swap! checks inc)
    (let [f (java.io.File/createTempFile "jolt-gpu" ".spv")]
      (with-open [o (java.io.FileOutputStream. f)]
        (.write o (byte-array (mapcat (fn [w] (map #(unchecked-byte (bit-and 255 (bit-shift-right w %))) [0 8 16 24]))
                                      (spirv/hex->words (:spirv code))))))
      (let [{:keys [exit out err]} (sh/sh "spirv-val" "--target-env" "vulkan1.2" (str f))]
        (when-not (zero? exit) (fail! what "invalid SPIR-V:" out err)))
      (.delete f))))

(defn compile! [what params ranges & body]
  (let [k (gpu/compile-kernel params ranges body)]
    (validate! what (:fast k))
    (when (:checked k) (validate! (str what " (checked)") (:checked k)))
    k))

(defn all-checked [k] (if (:checked k) (assoc k :fast (:checked k) :checked nil :id (str (:id k) "c")) k))

(defn with-buffers
  "Run f on args with every [kind data] made a buffer; answers f's outcome and what
  each buffer held after."
  [args f]
  (let [bs (mapv (fn [a] (if (vector? a) (gpu/buffer (a 0) (a 1)) a)) args)]
    (try
      (let [r (try (f bs) (catch Throwable t [(symbol (.getSimpleName (class t))) (ex-message t)]))]
        [r (mapv (comp vec gpu/read) (filter gpu/buffer? bs))])
      (finally (run! #(.close ^java.io.Closeable %) (filter gpu/buffer? bs))))))

(defn runs
  "Both copies of kernel k on args must answer want: [outcome buffers], or a
  function of that which says whether it will do."
  [what k args want]
  (when device?
    (doseq [[copy k] [["" k] [" (checked)" (all-checked k)]]]
      (let [got (with-buffers args #(gpu/__run k %))]
        (swap! checks inc)
        (when-not (if (fn? want) (want got) (= want got))
          (fail! (str what copy) "got" (pr-str got) (if (fn? want) "" (str "want " (pr-str want)))))))))

(defn near? [xs ys tol]
  (and (= (count xs) (count ys))
       (every? true? (map (fn [x y] (let [x (double x) y (double y)]
                                      (or (= x y) (and (Double/isNaN x) (Double/isNaN y))
                                          (<= (Math/abs (- x y)) (* tol (max 1.0 (Math/abs x)))))))
                          xs ys))))

(defn dropped? [what k yes]
  (check= (str what ": checks dropped") yes (boolean (:checked k))))

(def saxpy (compile! "saxpy" '[^float a ^floats xs ^floats ys] '[i (alength xs)]
                     '(aset ys i (+ (* a (aget xs i)) (aget ys i)))))
(dropped? "saxpy" saxpy true)
(check= "saxpy has no check left" false (str/includes? (:msl (:fast saxpy)) "FAIL(1"))
(runs "saxpy" saxpy [2.0 [:float (range 300)] [:float (repeat 300 1)]]
      [nil [(mapv double (range 300)) (mapv #(+ 1.0 (* 2.0 %)) (range 300))]])
(runs "saxpy onto a short buffer" saxpy [2.0 [:float (range 4)] [:float [1 1]]]
      (fn [[[c m] _]] (and (= c 'ArrayIndexOutOfBoundsException) (re-matches #"Index [23] out of bounds for length 2" m))))
(runs "saxpy of nothing" saxpy [2.0 [:float []] [:float [5]]] [nil [[] [5.0]]])

(def grid (compile! "grid" '[^ints a ^long w ^long h] '[y h x w] '(aset a (+ x (* y w)) (+ (* 100 y) x))))
(check= "grid has no check left on its cell" false (str/includes? (:msl (:fast grid)) "FAIL(1"))
(runs "grid" grid [[:int 77] 11 7] [nil [(vec (for [y (range 7) x (range 11)] (+ (* 100 y) x)))]])
(runs "grid too small" grid [[:int 76] 11 7]
      (fn [[r _]] (= r '[ArrayIndexOutOfBoundsException "Index 76 out of bounds for length 76"])))
(runs "grid of no rows" grid [[:int 3] 11 0] [nil [[0 0 0]]])
(runs "grid of a negative width" grid [[:int 3] -1 7] [nil [[0 0 0]]])

(runs "column-major" (compile! "column-major" '[^ints a ^long w ^long h] '[y h x w] '(aset a (+ y (* x h)) (+ (* 100 y) x)))
      [[:int 77] 11 7] [nil [(vec (for [x (range 11) y (range 7)] (+ (* 100 y) x)))]])
(runs "a cube" (compile! "cube" '[^longs a] '[z 3 y 5 x 9] '(aset a (+ x (* 9 (+ y (* 5 z)))) (+ x (* 10 y) (* 100 z))))
      [[:long 135]] [nil [(vec (for [z (range 3) y (range 5) x (range 9)] (+ x (* 10 y) (* 100 z))))]])
(runs "strided pixels" (compile! "pixels" '[^ints a ^long n] '[i n]
                                 '(let [b (* 3 i)] (aset a b i) (aset a (+ b 1) (* 2 i)) (aset a (+ b 2) (+ (aget a (inc b)) 1))))
      [[:int 30] 10] [nil [(vec (mapcat (fn [i] [i (* 2 i) (inc (* 2 i))]) (range 10)))]])

(def nbody (compile! "nbody" '[^floats x ^floats m ^floats a] '[i (alength x)]
                     '(let [n (alength x) xi (aget x i)]
                        (aset a i (loop [j 0 s 0.0]
                                    (if (< j n)
                                      (let [d (- (aget x j) xi) r (+ (* d d) 0.01)]
                                        (recur (inc j) (+ s (/ (* d (aget m j)) (* r (Math/sqrt r))))))
                                      s))))))
(check= "nbody has no check left" false (boolean (re-find #"FAIL\(\d" (:msl (:fast nbody)))))
(let [xs (mapv #(/ (mod (* 7919 %) 1000) 1000.0) (range 100)) ms (mapv #(/ (inc (mod % 7)) 7.0) (range 100))
      want (for [i (range 100)] (reduce + (for [j (range 100)] (let [d (- (xs j) (xs i)) r (+ (* d d) 0.01)] (/ (* d (ms j)) (* r (Math/sqrt r)))))))]
  (runs "nbody" nbody [[:float xs] [:float ms] [:float 100]] (fn [[r [_ _ a]]] (and (nil? r) (near? want a 1e-3)))))

;; nested loops, a loop's value used, and, or, cond, when, dotimes, helpers
(def collatz '(loop [n (+ i 1) steps 0] (if (= n 1) steps (recur (if (zero? (mod n 2)) (quot n 2) (+ (* 3 n) 1)) (inc steps)))))
(runs "collatz" (compile! "collatz" '[^longs a] '[i (alength a)] (list 'aset 'a 'i collatz))
      [[:long 200]] [nil [(mapv (fn [i] (loop [n (inc i) s 0] (if (= n 1) s (recur (if (even? n) (quot n 2) (inc (* 3 n))) (inc s))))) (range 200))]])
(runs "nested loops" (compile! "nested" '[^longs a ^boolean f] '[i (alength a)]
                               '(let [t (loop [j 0 s 0]
                                          (if (< j i)
                                            (let [u (loop [k 0 u 0] (cond (>= k j) u (= k 5) (+ u 1000) :else (recur (inc k) (+ u k))))]
                                              (recur (inc j) (+ s u)))
                                            s))]
                                  (when (or f (and (> i 3) (not (= i 5)))) (aset a i t))))
      [[:long 12] false]
      (let [u (fn [j] (if (> j 5) 1010 (reduce + (range j))))]
        [nil [(mapv (fn [i] (if (and (> i 3) (not= i 5)) (reduce + (map u (range i))) 0)) (range 12))]]))
(runs "helpers" (compile! "helpers" '[^floats xs ^floats ys] '[i (alength xs)] '(gpu-test/put! ys i (gpu-test/poly-at xs i)))
      [[:float [1 2 3]] [:float 3]] [nil [[1.0 2.0 3.0] [2.0 5.0 10.0]]])
(runs "dotimes inside" (compile! "dotimes" '[^longs a ^long k] '[i (alength a)] '(dotimes [j k] (aset a i (+ (aget a i) j))))
      [[:long [1 2]] 5] [nil [[11 12]]])

;; stores and their limits
(def to-int (compile! "to-int" '[^longs a ^ints b] '[i (alength a)] '(aset b i (aget a i))))
(runs "int store" to-int [[:long [Integer/MAX_VALUE Integer/MIN_VALUE -1]] [:int 3]]
      [nil [[Integer/MAX_VALUE Integer/MIN_VALUE -1] [Integer/MAX_VALUE Integer/MIN_VALUE -1]]])
(runs "int store too big" to-int [[:long [2147483648]] [:int 1]]
      [['IllegalArgumentException "Value out of range for int: 2147483648"] [[2147483648] [0]]])

;; casts and float rules
(def to-long (compile! "to-long" '[^floats a ^longs b] '[i (alength a)] '(aset b i (long (aget a i)))))
(runs "long of float" to-long [[:float [1.9 -1.9 ##NaN 1e18 -0.0 9.223372036854775807e18 -9.223372036854775808e18]] [:long 7]]
      (fn [[r [_ b]]] (and (nil? r) (= b [1 -1 0 999999984306749440 0 Long/MAX_VALUE Long/MIN_VALUE]))))
(runs "long of too much" to-long [[:float [1e19]] [:long 1]]
      (fn [[[c m] _]] (and (= c 'IllegalArgumentException) (str/starts-with? m "Value out of range for long: 9.99999998050644"))))
(runs "float comparisons" (compile! "fcmp" '[^floats a ^floats b ^ints o] '[i (alength a)]
                                    '(let [x (aget a i) y (aget b i)]
                                       (aset o i (+ (if (< x y) 1 0) (if (<= x y) 2 0) (if (> x y) 4 0) (if (>= x y) 8 0)
                                                    (if (= x y) 16 0) (if (not= x y) 32 0) (if (== x y) 64 0)))))
      [[:float [1 2 3 ##NaN 1]] [:float [2 2 2 1 ##NaN]] [:int 5]]
      (fn [[r [_ _ o]]] (and (nil? r) (= o [35 90 44 32 32]))))
(let [xs [-2.0 -1.5 0.0 0.5 1.0 2.0 7.25 3.0 -3.0 ##Inf ##NaN] ys [3.0 2.0 0.0 -1.0 0.5 10.0 -2.0 ##NaN 2.5 1.0 0.0]]
  (doseq [[f jf tol] [['Math/pow #(Math/pow %1 %2) 1e-4] ['Math/atan2 #(Math/atan2 %1 %2) 1e-3]
                      ['Math/max #(Math/max (double %1) (double %2)) 0.0] ['Math/min #(Math/min (double %1) (double %2)) 0.0]]]
    (runs (str f) (compile! (str f) '[^floats a ^floats b ^floats o] '[i (alength a)] (list 'aset 'o 'i (list f '(aget a i) '(aget b i))))
          [[:float xs] [:float ys] [:float (count xs)]]
          (fn [[r [_ _ o]]] (and (nil? r) (near? (map jf xs ys) o tol))))))
;; where the sign of a zero, or an infinity, decides: exact, zeros' signs included
(let [vs [0.0 -0.0 1.0 -1.0 0.5 -3.0 3.0 ##Inf ##-Inf ##NaN]
      ps (for [x vs y vs] [x y])
      signed (fn [v] (if (zero? v) (if (neg? (/ 1.0 (double v))) :-0 :+0) (if (Double/isNaN v) :nan v)))]
  (doseq [[f jf ps] [['Math/max #(Math/max (double %1) (double %2)) ps] ['Math/min #(Math/min (double %1) (double %2)) ps]
                     ['Math/pow #(Math/pow %1 %2) (filter (fn [[x y]] (or (zero? x) (zero? y) (Double/isInfinite x) (Double/isInfinite y)
                                                                         (Double/isNaN x) (Double/isNaN y) (== 1 (abs x)))) ps)]
                     ['Math/atan2 #(double (float (Math/atan2 %1 %2))) (filter (fn [[x y]] (and (zero? x) (zero? y))) ps)]]]
    (runs (str f " at the edges") (compile! (str f) '[^floats a ^floats b ^floats o] '[i (alength a)]
                                            (list 'aset 'o 'i (list f '(aget a i) '(aget b i))))
          [[:float (map first ps)] [:float (map second ps)] [:float (count ps)]]
          (fn [[r [_ _ o]]]
            (and (nil? r)
                 (every? true? (map (fn [[x y] got]
                                      (let [want (signed (jf x y)) got (signed got)]
                                        (or (= want got) (println f x y "want" want "got" got))))
                                    ps o)))))))
(runs "max and min with a constant zero" (compile! "zeros" '[^floats a ^floats o] '[i (alength a)]
                                                   '(aset o i (/ 1.0 (if (< i 2) (Math/max (aget a i) 0.0) (Math/min (aget a i) -0.0)))))
      [[:float [0.0 -0.0 0.0 -0.0]] [:float 4]]
      (fn [[r [_ o]]] (and (nil? r) (= o [##Inf ##Inf ##-Inf ##-Inf]))))
(doseq [[f jf xs] [['Math/sqrt #(Math/sqrt %) [0.0 2.0 1e10 -1.0]] ['Math/sin #(Math/sin %) [0.0 1.0 -2.5 3.0]]
                   ['Math/cos #(Math/cos %) [0.0 1.0 -2.5 3.0]] ['Math/tan #(Math/tan %) [0.0 1.0 -1.2]]
                   ['Math/exp #(Math/exp %) [0.0 1.0 -3.0 5.0]] ['Math/log #(Math/log %) [1.0 2.5 100.0]]
                   ['Math/floor #(Math/floor %) [1.5 -1.5 2.0]] ['Math/ceil #(Math/ceil %) [1.5 -1.5 2.0]]
                   ['abs #(Math/abs (double %)) [-1.5 2.0 -0.0]]]]
  (runs (str f) (compile! (str f) '[^floats a ^floats o] '[i (alength a)] (list 'aset 'o 'i (list f '(aget a i))))
        [[:float xs] [:float (count xs)]] (fn [[r [_ o]]] (and (nil? r) (near? (map jf xs) o 1e-3)))))

;; a comparison of NaN with itself, and the sign of a negated zero
(runs "NaN is not itself" (compile! "nan" '[^floats a ^floats o] '[i (alength a)]
                                    '(let [x (aget a i)] (aset o i (if (= x x) 1.0 0.0))))
      [[:float [##NaN 0.0 ##Inf]] [:float 3]]
      (fn [[r [_ o]]] (and (nil? r) (= o [0.0 1.0 1.0]))))
(runs "a negated zero" (compile! "neg" '[^floats a ^floats o] '[i (alength a)] '(aset o i (/ 1.0 (- (aget a i)))))
      [[:float [0.0 -0.0]] [:float 2]]
      (fn [[r [_ o]]] (and (nil? r) (= o [##-Inf ##Inf]))))

;; --- longs against native regions --------------------------------------------------------

(def edge [0 1 -1 2 -2 7 -7 63 64 255 2147483647 -2147483648 2147483648 4294967296 -4294967297 3037000499 3037000500
           1152921504606846976 4611686018427387904 9223372036854775807 -9223372036854775808 9223372036854775806])
(defn outcome [f] (try (f) (catch Throwable t [(symbol (.getSimpleName (class t))) (ex-message t)])))

(defn like-native
  "expr over longs a and b, on every pair of edge values: the pairs a region
  answers must come out the same together, and one it raises on, alone."
  [what expr pairs]
  (let [k (compile! what '[^longs as ^longs bs ^longs o] '[i (alength as)]
                    (list 'let '[a (aget as i) b (aget bs i)] (list 'aset 'o 'i expr)))]
    (when (and device? (native/jit?))
      (let [f (native/native-fn '[^long a ^long b] [expr])
            rs (mapv (fn [[a b]] [a b (outcome #(f a b))]) pairs)
            good (filterv (comp integer? peek) rs) bad (remove (comp integer? peek) rs)]
        (runs what k [[:long (map first good)] [:long (map second good)] [:long (count good)]]
              (fn [[r [_ _ o]]] (and (nil? r) (= o (mapv peek good)))))
        ;; a few of each kind of failure, each in a dispatch of its own
        (doseq [[_ rs] (group-by (comp first peek) bad) [a b want] (take 4 (shuffle rs))]
          (runs (str what " of " a " " b) k [[:long [a]] [:long [b]] [:long 1]] (fn [[r _]] (= r want))))))))

(def pairs (vec (for [a edge b edge] [a b])))
(doseq [e '[(+ a b) (- a b) (* a b) (quot a b) (rem a b) (mod a b) (- a) (inc a) (dec a) (abs a) (Math/abs a)
            (bit-and a b) (bit-or a b) (bit-xor a b) (bit-not a) (bit-shift-left a b) (bit-shift-right a b)
            (unsigned-bit-shift-right a b) (max a b) (min a b) (* a 3) (* -7 a) (* -1 a) (* a 4294967296)
            (* a -9223372036854775808) (* a 0) (quot a 3) (mod a -10)
            (+ (if (< a b) 1 0) (if (<= a b) 2 0) (if (> a b) 4 0) (if (>= a b) 8 0) (if (= a b) 16 0) (if (zero? a) 32 0)
               (if (pos? b) 64 0) (if (neg? b) 128 0) (if (< a b a) 256 0))]]
  (like-native (pr-str e) e pairs))

;; random programs: the seed is fixed, so a failure can be run again
(def rng (atom 20261224))
(defn rnd [n] (mod (bit-shift-right (swap! rng #(mod (+ (* % 1103515245) 12345) 2147483648)) 8) n))
(defn pick [xs] (nth xs (rnd (count xs))))
(defn gen [d vars]
  (if (or (zero? d) (zero? (rnd 6)))
    (if (zero? (rnd 3)) (pick [0 1 -1 3 10 255 65536 4294967296]) (pick vars))
    (let [g #(gen (dec d) vars) t #(list (pick '[< <= > >= = not=]) (g) (g))]
      (case (int (rnd 12))
        (0 1 2) (list (pick '[+ - *]) (g) (g))
        3 (list (pick '[quot rem mod]) (g) (list 'inc (list 'bit-and (g) 255)))
        4 (list (pick '[bit-and bit-or bit-xor]) (g) (g))
        5 (list (pick '[bit-shift-left bit-shift-right unsigned-bit-shift-right]) (g) (rnd 70))
        6 (list (pick '[max min]) (g) (g))
        (7 8) (list 'if (pick [(t) (list 'and (t) (t)) (list 'or (t) (list 'not (t)))]) (g) (g))
        9 (let [v (symbol (str "v" (count vars)))] (list 'let [v (g)] (gen (dec d) (conj vars v))))
        (let [j (symbol (str "j" (count vars))) s (symbol (str "s" (count vars)))]
          (list 'loop [j 0 s (g)]
                (list 'if (list '< j (rnd 6)) (list 'recur (list 'inc j) (gen (dec d) (conj vars j s))) s)))))))
(def fuzz-n (Long/parseLong (or (System/getenv "GPU_FUZZ_N") "60")))
(dotimes [k fuzz-n]
  (like-native (str "fuzz " k) (gen 4 '[a b]) (vec (repeatedly 40 (fn [] [(pick edge) (pick edge)])))))

;; --- the macros, batches and lifetimes ------------------------------------------------------

(defn add-one! [^long unused xs] (gpu/kernel [^longs xs] [i (alength xs)] (aset xs i (inc (aget xs i)))))
(defn slow! [xs k]
  (gpu/kernel [^longs xs ^long k] [i (alength xs)]
    (aset xs i (loop [j 0 s (aget xs i)] (if (< j k) (recur (inc j) (bit-and 1023 (+ (* s 3) j))) 777)))))
(defn twice! [xs ys] (gpu/kernel [^longs xs ^longs ys] [i (alength ys)] (aset ys i (* 2 (aget xs i)))))

(when device?
  (with-open [a (gpu/buffer :long (range 100)) b (gpu/buffer :long 100)]
    (check= "a kernel answers nil" nil (add-one! 0 a))
    (check= "batch in order" [:v (map #(* 2 (+ % 11)) (range 100))]
            (let [r (gpu/batch (dotimes [_ 10] (add-one! 0 a)) (twice! a b) :v)] [r (vec (gpu/read b))]))
    (check= "read inside a batch" [12 13] (gpu/batch (add-one! 0 a) (let [x (first (gpu/read a))] (add-one! 0 a) [x (first (gpu/read a))])))
    (check= "write! inside a batch" [6 7] (gpu/batch (add-one! 0 a) (gpu/write! a [5 6]) (add-one! 0 a) (vec (take 2 (gpu/read a)))))
    (check= "a batch that throws sends nothing" [:no 6]
            [(try (gpu/batch (add-one! 0 a) (throw (ex-info "x" {}))) (catch Throwable _ :no)) (first (gpu/read a))])
    (check= "a nested batch that throws sends nothing, and the outer one the rest" 8
            (do (gpu/batch (add-one! 0 a)
                           (try (gpu/batch (add-one! 0 a) (gpu/batch (add-one! 0 a)) (throw (ex-info "x" {})))
                                (catch Throwable _ nil))
                           (add-one! 0 a))
                (let [r (first (gpu/read a))] (gpu/write! a [6]) r)))
    ;; one thread is waiting for the device when another reads
    (check= "a read waits for another thread's flush" #{777}
            (with-open [c (gpu/buffer :long 100000)]
              (set (for [_ (range 3)]
                     (do (gpu/write! c (long-array 100000))
                         (gpu/batch
                          (slow! c 5000)
                          (let [f (future (gpu/flush!))
                                g (future (Thread/sleep 5) (aget (gpu/read c) 99999))]
                            @f @g)))))))
    (check= "more than one submission's worth" 3006 (do (gpu/batch (dotimes [_ 3000] (add-one! 0 a))) (first (gpu/read a))))
    (check= "a failure in a batch" 'ArrayIndexOutOfBoundsException
            (with-open [c (gpu/buffer :long 1)] (first (thrown #(gpu/batch (add-one! 0 a) (twice! c b) (add-one! 0 a))))))
    (check= "a kernel in a future that outlives its batch" [:done 1]
            (with-open [c (gpu/buffer :long 1)]
              (let [ended (promise)
                    f (gpu/batch (future @ended (add-one! 0 c) :done))]
                (deliver ended true)
                [@f (first (gpu/read c))])))
    (check= "aliased" '[IllegalArgumentException "jolt.gpu: this kernel writes ys, so it cannot be the same buffer as xs"]
            (thrown #(twice! a a)))
    (check= "wrong kind" 'IllegalArgumentException (with-open [c (gpu/buffer :int 100)] (first (thrown #(twice! c b)))))
    (check= "an array for a buffer" 'IllegalArgumentException (first (thrown #(twice! (long-array 3) b))))
    (check= "too much to write" 'IllegalArgumentException (first (thrown #(gpu/write! b (range 101)))))
    (check= "read-into!" (vec (gpu/read a)) (vec (gpu/read-into! a (long-array 100)))))
  (let [c (gpu/buffer :long 3)]
    (gpu/batch (add-one! 0 c) (.close c))
    (check= "closed twice" nil (.close c))
    (check= "closed" 'IllegalStateException (first (thrown #(add-one! 0 c))))
    (check= "closed read" 'IllegalStateException (first (thrown #(gpu/read c)))))
  (doseq [n [0 1 2 3 1000 1001 65537 200001]]
    (with-open [b (gpu/buffer :int n)] (check= (str "zeroed " n) true (every? zero? (gpu/read b)))))
  ;; memory the CPU reads slowly is read through a copy, in pieces of 4 MB. Any
  ;; Vulkan driver's memory is taken for slow here, so a fast one runs it too
  (when (= :vulkan (:backend (gpu/device)))
    (with-redefs [vulkan/slow-to-read? (constantly true)]
      (doseq [[kind n] [[:int 4095] [:int 4096] [:long 524288] [:long 524289] [:int 2500001] [:float 1048577]]]
        (with-open [b (gpu/buffer kind n)]
          (check= "taken for slow" true (:slow? (.-alloc b)))
          (case kind
            :int (gpu/kernel [^ints b] [i (alength b)] (aset b i (- i 7)))
            :long (gpu/kernel [^longs b] [i (alength b)] (aset b i (* i 4294967297)))
            :float (gpu/kernel [^floats b] [i (alength b)] (aset b i (* 0.5 i))))
          (let [want (case kind :int #(- % 7) :long #(* % 4294967297) :float #(* 0.5 %))
                same? (fn [r] (loop [i 0] (or (= i n) (and (== (want i) (aget r i)) (recur (inc i))))))
                longer (case kind :int (int-array (+ n 2) -1) :long (long-array (+ n 2) -1) :float (float-array (+ n 2) -1))]
            (check= (str "slow memory: read " kind " " n) true (same? (gpu/read b)))
            (check= (str "slow memory: read-into! " kind " " n) [true -1 -1]
                    (do (gpu/read-into! b longer) [(same? longer) (long (aget longer n)) (long (aget longer (inc n)))])))))
      ;; 7693 partial results, 60 KB
      (with-open [b (gpu/buffer :long (range 100000))]
        (check= "slow memory: fold" 4999950000 (gpu/fold + [^longs b] [i (alength b)] (aget b i))))
      (check= "slow memory: reads from several threads" (repeat 6 true)
              (mapv deref (mapv (fn [k] (future (with-open [b (gpu/buffer :long 600000)]
                                                  (gpu/kernel [^longs b ^long k] [i (alength b)] (aset b i (+ i k)))
                                                  (let [r (gpu/read b)]
                                                    (loop [i 0] (or (= i 600000) (and (= (+ i k) (aget r i)) (recur (inc i)))))))))
                                (range 6))))))
  ;; past 32768 workgroups of 64, where a Vulkan dispatch goes to a second row
  (with-open [b (gpu/buffer :int 5000000)]
    (gpu/kernel [^ints b] [i (alength b)] (aset b i i))
    (let [r (gpu/read b)] (check= "five million" true (loop [i 0] (or (= i 5000000) (and (= i (aget r i)) (recur (inc i))))))))
  ;; kernels from several threads at once
  (check= "threads" (repeat 8 200)
          (mapv deref (mapv (fn [_] (future (with-open [b (gpu/buffer :long 50)]
                                              (dotimes [_ 200] (add-one! 0 b))
                                              (if (apply = (gpu/read b)) (first (gpu/read b)) :torn))))
                            (range 8))))
  (with-open [xs (gpu/buffer :float (range 100000)) ls (gpu/buffer :long (range 1 21)) none (gpu/buffer :long 0)]
    (check= "fold + floats" true (near? [4999950000.0] [(gpu/fold + [^floats xs] [i (alength xs)] (aget xs i))] 1e-6))
    (check= "fold + longs" 4999950000 (let [n 100000] (gpu/fold + [^long n] [i n] i)))
    (check= "fold *" 2432902008176640000 (gpu/fold * [^longs ls] [i (alength ls)] (aget ls i)))
    (check= "fold max" 99999.0 (gpu/fold max [^floats xs] [i (alength xs)] (aget xs i)))
    (check= "fold min" -20 (gpu/fold min [^longs ls] [i (alength ls)] (- (aget ls i))))
    (check= "fold of nothing" 0 (gpu/fold + [^longs none] [i (alength none)] (aget none i)))
    (check= "max of nothing" 'IllegalArgumentException (first (thrown #(gpu/fold max [^longs none] [i (alength none)] (aget none i)))))
    (check= "fold overflow" 'ArithmeticException (first (thrown #(gpu/fold * [^longs ls] [i (alength ls)] (* 100 (aget ls i))))))
    (check= "fold in a batch" 230 (gpu/batch (add-one! 0 ls) (gpu/fold + [^longs ls] [i (alength ls)] (aget ls i))))))

;; the futures' threads would hold the exit for a minute
(shutdown-agents)
(println "gpu-test:" @checks "checks," fuzz-n "random programs" (if device? "" "(no device: nothing was run)"))
(if (zero? @failures) (println "GPU OK") (do (println @failures "gpu-test failure(s)") (System/exit 1)))

;; jolt.gpu gate. Without a device: kernels that must not compile, what the range
;; analysis drops, and (with spirv-val on PATH) that every SPIR-V module is valid.
;; With one: every kernel's answers against an oracle that is not the GPU's code
;; (the body as a native region per index, or plain Clojure), the copy with
;; checks left out against the one with all of them, the exceptions, batches and
;; the buffers' lifetimes, and random long programs against native regions. What a
;; killed fiber held is freed, on a device that only allocates too.
;; GPU_REQUIRE=1 makes a machine without a device a failure rather than a skip.
;; Run: bin/jolt run test/chez/gpu-test.clj   (JOLT_GPU=vulkan picks the backend)
(ns gpu-test
  (:require [clojure.string :as str]
            [clojure.java.shell :as sh]
            [jolt.fibers :as fibers]
            [jolt.gpu :as gpu]
            [jolt.gpu.backprop :as bp]
            [jolt.gpu.linalg :as la]
            [jolt.gpu.matrix :as m]
            [jolt.ffi]
            [jolt.gpu.spirv :as spirv]
            [jolt.gpu.vulkan :as vulkan]
            [jolt.native :as native :refer [defnative]]))
(load-file "test/chez/stopped-fiber.clj")
(alias 'stopped 'stopped-fiber)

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
;; buffers with a shape
(rejects "a row for a cell" #"race: this one does not do that for j" '[^floats [a n m]] '[i n j m] '(aset a i 0 1.0))
(rejects "a diagonal" #"does not do that for i and j" '[^floats [a n m]] '[i n j m] '(aset a (+ i j) (+ i j) 1.0))
(rejects "two layouts of a shape" #"would race" '[^floats [a n m]] '[i n j n] '(do (aset a i j 1.0) (aset a j i 1.0)))
(rejects "two strides of a shape" #"would race" '[^floats [a n m] ^long e] '[i e j m] '(do (aset a (* 2 i) j 1.0) (aset a (* 3 i) j 1.0)))
(rejects "a neighbour's row" #"write to a second buffer" '[^floats [a n m]] '[i n j m] '(aset a i j (if (> i 0) (aget a (dec i) j) 0.0)))
(rejects "a row of a loop" #"for i" '[^floats [a n m]] '[i n] '(dotimes [j n] (aset a j 0 1.0)))
(rejects "one index into two dimensions" #"takes 2 index" '[^floats [a n m]] '[i n] '(aget a i))
(rejects "two into a flat buffer" #"takes an array and an index" '[^floats a] '[i 1] '(aget a i i))
(rejects "a shape of a scalar" #"has a shape" '[^long [n k]] '[i 1] 'n)
(rejects "a shape of nothing" #"name or a positive constant" '[^floats [a]] '[i 1] 'i)
(rejects "an extent of 0" #"name or a positive constant" '[^floats [a 0]] '[i 1] 'i)
(rejects "an extent that is a float" #"not a long" '[^floats [a n] ^float n] '[i 1] 'i)
;; vectors in the body
(rejects "nth past the end" #"index 2 is out of bounds for a vector of 2" '[^long n] '[i n] '(nth [1 2] 2))
(rejects "a computed index into two types" #"one type" '[^long n] '[i n] '(nth [1 2.0] i))
(rejects "a number as a vector" #"takes a vector" '[^long n] '[i n] '(first i))
(rejects "a buffer as a vector" #"with aget" '[^floats a] '[i 1] '(first a))
(rejects "a buffer in a vector" #"holds numbers" '[^floats a] '[i 1] '(first [a]))
(rejects "too big a vector" #"at most 256" '[^long n] '[i n] (list 'first (vec (range 257))))
(rejects "an empty vector" #"cannot be empty" '[^long n] '[i n] '(count []))
(rejects "branches of two shapes" #"different types" '[^long n] '[i n] '(first (if (= i 0) [1 2] [1])))
(rejects "a loop that changes a shape" #"recur passes" '[^long n] '[i n] '(loop [v [1 2]] (if (= i 0) (first v) (recur [1]))))
(rejects "mm of shapes that do not fit" #"mm cannot take 1x2 and 1x2" '[^long n] '[i n] '(first (jolt.gpu.matrix/mm [[1 2]] [[1 2]])))
(rejects "mm of a buffer" #"not a buffer" '[^floats [a n k]] '[i n] '(first (jolt.gpu.matrix/mm a a)))
(rejects "mm of three" #"mm cannot take" '[^long n] '[i n] '(first (jolt.gpu.matrix/mm [[1]] [[1]] [[1]])))
;; where a write goes has to follow from the index, not from data, whatever is
;; known of that data
(rejects "a scatter" #"would race" '[^longs at ^longs a] '[i (alength at)] '(aset a (aget at i) i))
(rejects "a scatter into a shape" #"does not do that for i" '[^ints [at n] ^ints [a m]] '[i n] '(aset a (aget at i) i))
(rejects "a scatter from a running count" #"would race" '[^longs starts ^longs a] '[c (alength starts)]
         '(loop [k (aget starts c)] (when (< k 10) (aset a k c) (recur (inc k)))))
(rejects "a scatter with a promise" #"would race" '[^{:tag longs :jolt.gpu/range [0 9]} at ^longs a] '[i (alength at)] '(aset a (aget at i) i))
(rejects "a scatter of bytes" #"would race" '[^bytes at ^bytes a] '[i (alength at)] '(aset a (aget at i) 1))
(rejects "store a float in bytes" #"aset stores" '[^bytes a] '[i (alength a)] '(aset a i 1.5))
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

;; buffers with a shape: each index checked against its own extent
(defn refused? [c re] (fn [[[k m] _]] (and (= c k) (re-find re (str m)))))
(def shaped-mm (compile! "shaped mm" '[^longs [a n k] ^longs [b k m] ^longs [c n m]] '[i n j m]
                         '(aset c i j (loop [p 0 s 0] (if (< p k) (recur (inc p) (+ s (bit-and 65535 (* (aget a i p) (aget b p j))))) s)))))
(check= "a matrix multiply has no bounds check" false (str/includes? (:msl (:fast shaped-mm)) "FAIL(1"))
(let [n 5 k 7 m 3 a (vec (for [i (range n)] (vec (for [p (range k)] (- (* 3 i) p))))) b (vec (for [p (range k)] (vec (for [j (range m)] (+ p (* 2 j))))))]
  (runs "shaped mm" shaped-mm [[:long a] [:long b] [:long (vec (repeat n (vec (repeat m 9))))]]
        [nil [(vec (flatten a)) (vec (flatten b))
              (vec (for [i (range n) j (range m)] (reduce + (for [p (range k)] (bit-and 65535 (* (get-in a [i p]) (get-in b [p j])))))))]])
  (runs "extents that disagree" shaped-mm [[:long a] [:long a] [:long (vec (repeat n (vec (repeat m 9))))]]
        (refused? 'IllegalArgumentException #"k is 7 in a and 5 in b"))
  (runs "a flat buffer for a matrix" shaped-mm [[:long a] [:long [1 2]] [:long [1]]]
        (refused? 'IllegalArgumentException #"b must have 2 dimension")))
(def smooth (compile! "smooth" '[^longs [a h w] ^longs [b h w]] '[y h x w]
                      '(aset b y x (if (and (> y 0) (< y (dec h))) (+ (aget a (dec y) x) (aget a (inc y) x)) -1))))
(check= "a stencil has no bounds check" false (str/includes? (:msl (:fast smooth)) "FAIL(1"))
(runs "smooth" smooth [[:long [[1 2] [3 4] [5 6]]] [:long [[0 0] [0 0] [0 0]]]] [nil [[1 2 3 4 5 6] [-1 -1 6 8 -1 -1]]])
(def past (compile! "past a row" '[^longs [a h w] ^longs [o e]] '[y e] '(aset o y (aget a y 2))))
;; flat, a[0][2] is another row's cell; here it is out of bounds
(runs "past a row" past [[:long [[1 2] [3 4]]] [:long [0]]] (refused? 'ArrayIndexOutOfBoundsException #"Index 2 out of bounds for length 2"))
(runs "past the rows" past [[:long [[1 2 3]]] [:long [0 0]]] (refused? 'ArrayIndexOutOfBoundsException #"Index 1 out of bounds for length 1"))
(runs "a row each" (compile! "a row each" '[^longs [a n m]] '[i n] '(dotimes [j (dec m)] (aset a i (inc j) (+ (aget a i j) i))))
      [[:long [[1 0 0] [1 0 0] [2 0 0]]]] [nil [[1 1 1 1 2 3 2 4 6]]])
(runs "a stride of a dimension" (compile! "pairs" '[^longs [a h w] ^long n] '[i n j w] '(do (aset a (* 2 i) j i) (aset a (inc (* 2 i)) j (- i))))
      [[:long [[9 9] [9 9] [9 9] [9 9]]] 2] [nil [[0 0 0 0 1 1 -1 -1]]])
;; an index the analysis knows nothing of is checked in the fast copy too
(def gather (compile! "gather" '[^longs [p n] ^longs [a n k] ^longs [b n k]] '[i n j k] '(aset b i j (aget a (aget p i) j))))
(check= "gather keeps one bounds check" 1 (count (re-seq #"FAIL\(1" (:msl (:fast gather)))))
(runs "gather" gather [[:long [2 0 1]] [:long [[1 2] [3 4] [5 6]]] [:long (vec (repeat 3 [0 0]))]]
      [nil [[2 0 1] [1 2 3 4 5 6] [5 6 1 2 3 4]]])
(runs "gather from outside" gather [[:long [0 -1]] [:long [[1 2] [3 4]]] [:long [[0 0] [0 0]]]]
      (refused? 'ArrayIndexOutOfBoundsException #"Index -1 out of bounds for length 2"))
(runs "a stride past the extent" (compile! "pairs 2" '[^longs [a h] ^long n] '[i n] '(aset a (* 2 i) i))
      [[:long [9 9 9]] 3] (refused? 'ArrayIndexOutOfBoundsException #"Index 4 out of bounds for length 3"))
(runs "constant extents" (compile! "constant extents" '[^floats [r 2 2] ^longs [o n]] '[i n] '(aset o i (long (+ (aget r 1 0) (alength r) n))))
      [[:float [[1 2] [3 4]]] [:long [0 0]]] [nil [[1.0 2.0 3.0 4.0] [7 7]]])
(runs "the wrong constant extent" (compile! "constant extents 2" '[^floats [r 2 2] ^longs [o n]] '[i n] '(aset o i (long (aget r 1 0))))
      [[:float [[1 2 3] [3 4 5]]] [:long [0 0]]] (refused? 'IllegalArgumentException #"dimension 1 of r must be 2, got 3"))
(runs "three dimensions" (compile! "3d" '[^longs [a d h w]] '[z d y h x w] '(aset a z y x (+ x (* 10 y) (* 100 z))))
      [[:long (vec (repeat 2 (vec (repeat 3 [0 0 0 0]))))]] [nil [(vec (for [z (range 2) y (range 3) x (range 4)] (+ x (* 10 y) (* 100 z))))]])
(runs "a shape and a long of one name" (compile! "tied" '[^longs [a n] ^long n] '[i n] '(aset a i n)) [[:long [0 0 0]] 2]
      (refused? 'IllegalArgumentException #"n is 2 and 3 in a"))

;; a program may have a v12 of its own when that is what gensym makes next, for the
;; names the macros and the analyzer put around its code: it is the kernel that any
;; other names give
(defn upcoming
  "The names gensym makes next with these prefixes."
  [prefixes]
  (let [at (inc (parse-long (subs (name (gensym "x")) 1)))]
    (vec (for [p prefixes k (range 40)] (symbol (str p (+ at k)))))))
(defn any-names
  "f makes a kernel of names and the ^long parameters of those names: its code for
  the names gensym is about to make with prefixes is its code for others."
  [what prefixes f]
  (let [code (fn [names]
               (try (hash (keep :msl (tree-seq coll? seq (binding [*ns* (the-ns 'gpu-test)]
                                                           (f names (mapv #(with-meta % {:tag 'long}) names))))))
                    (catch Throwable t (ex-message t))))
        want (code (mapv #(symbol (str "q" %)) (range (* 40 (count prefixes)))))]
    (check= (str "the names in " what) [true want] [(integer? want) (code (upcoming prefixes))])))
(any-names "a kernel" ["v" "a" "lim" "_"]
           (fn [names longs]
             (gpu/compile-kernel (into '[^longs [o n] ^longs [a _]] longs) '[i n]
                                 [(list 'let '[[x [y z]] [i [1 2]] w (m/mv [[1 2] [3 4]] [5 6])]
                                        (list 'dotimes '[j 2] (list 'aset 'o 'i (list* 'bit-xor 'x 'y 'z 'j '(nth w 0) '(nth w 1) '(aget a j) names))))])))
(any-names "a fold" ["n" "size" "out" "chunk" "acc" "end"]
           (fn [names longs] (macroexpand-1 (list 'gpu/fold '+ longs '[i 3] (list* 'bit-xor 'i names)))))
(doseq [options [[] [:inclusive true]]]
  (any-names (str "a scan " options) '[n w parts from start chunk end j l m acc a b out z init]
             (fn [names longs] (macroexpand-1 (list* 'gpu/scan! '+ 0 longs '[i 3] (list* 'bit-xor 'i names) 'o options)))))
(any-names "keep-indices!" '[n start counts found m w chunk end k]
           (fn [names longs] (macroexpand-1 (list 'gpu/keep-indices! longs '[i 3] (list '= 5 (list* 'bit-xor 'i names)) 'o))))

;; every step of this hash uses the one before it twice
(let [compile-ms (fn [steps]
                   (let [hash (vec (mapcat identity (repeat steps '[h (bit-xor h (unsigned-bit-shift-right h 7))])))
                         body [(list 'aset 'o 'i (list 'loop '[j 0 h 1 before 0]
                                                       (list 'if '(< j 4)
                                                             (list 'let hash '(recur (inc j) (bit-xor h i) h))
                                                             '(bit-xor h before))))]]
                     (reduce min (repeatedly 3 (fn []
                                                 (let [t (System/nanoTime)]
                                                   (gpu/compile-kernel '[^longs o] '[i (alength o)] body)
                                                   (- (System/nanoTime) t)))))))
      short (compile-ms 9) long (compile-ms 18)]
  (check= "a body twice as long takes no more than 10 times as long to compile" true (< long (* 10 short))))

;; of a matrix this large there is no going through the elements to see whether two
;; views meet; nothing is allocated for it here
(let [n 20000 half (quot n 2)
      m (gpu/->Buffer :float [n n] [n 1] true (* n n) {:ptr 0 :address 0} (atom {:uses 0 :closed false}) false)
      diagonal (gpu/diagonal m)]
  (check= "a diagonal meets no column below it, nor a block beside it" [false false true]
          (map #(boolean (gpu/__overlap? diagonal %))
               [(gpu/rows (gpu/col m 0) 1 n) (gpu/submatrix m half 0 half half) (gpu/submatrix m half 1 half half)])))

;; vectors in the body
(defnative rotate [v] (let [x (nth v 0) y (nth v 1)] [(- y) x]))
(runs "vectors" (compile! "vectors" '[^longs [a n 2]] '[i n]
                          '(let [[x y] (loop [k 0 v [(aget a i 0) (aget a i 1)]] (if (< k i) (recur (inc k) (gpu-test/rotate v)) v))]
                             (aset a i 0 x) (aset a i 1 y)))
      [[:long [[1 2] [1 2] [1 2] [1 2]]]] [nil [[1 2 -2 1 -1 -2 2 -1]]])
(runs "a table" (compile! "table" '[^longs o ^long n] '[i n] '(aset o i (+ (nth [10 20 30] (mod i 3)) (* 100 (nth (nth [[1 2] [3 4]] (mod i 2)) 1)) (count [7 7]))))
      [[:long 6] 6] [nil [[212 422 232 412 222 432]]])
;; what was read before a store is what the cell held then
(doseq [[kind tag] [[:long 'longs] [:int 'ints] [:float 'floats]]]
  (let [n (if (= kind :float) double identity)]
    (runs (str "cells exchanged, " tag)
          (compile! "cells exchanged" [(with-meta 'x {:tag tag}) (with-meta 'y {:tag tag})] '[i 2]
                    '(let [a (aget x (* 2 i)) b (aget x (inc (* 2 i))) c (aget y i)]
                       (aset x (* 2 i) b) (aset x (inc (* 2 i)) c) (aset y i a)))
          [[kind [1 2 3 4]] [kind [5 6]]] [nil [(mapv n [2 5 4 6]) (mapv n [1 3])]])))
;; a name for a constant is an index computed in the kernel, whatever it is
(doseq [[at want] [[1 [nil [[20]]]] [3 '[[ArrayIndexOutOfBoundsException "Index 3 out of bounds for length 3"] [[0]]]]
                   [-1 '[[ArrayIndexOutOfBoundsException "Index -1 out of bounds for length 3"] [[0]]]]]]
  (let [what (str "a table at a constant's name, " at)]
    (runs what (compile! what '[^longs o] '[i 1] (list 'let ['at at] '(aset o i (nth [10 20 30] at)))) [[:long 1]] want)))
(runs "past a table" (compile! "table 2" '[^longs o ^long n] '[i n] '(aset o i (nth [10 20 30] i)))
      [[:long 4] 4] (refused? 'ArrayIndexOutOfBoundsException #"Index 3 out of bounds for length 3"))
(runs "an if of vectors" (compile! "if of vectors" '[^floats o] '[i (alength o)]
                                   '(let [v (if (= i 1) (let [t (* 2.0 i)] [[t 1.5] true]) [[0.5 7.5] false])]
                                      (aset o i (if (second v) (get-in v [0 0]) (get (first v) 1)))))
      [[:float 3]] [nil [[7.5 2.0 7.5]]])

;; stores and their limits
(def to-int (compile! "to-int" '[^longs a ^ints b] '[i (alength a)] '(aset b i (aget a i))))
(runs "int store" to-int [[:long [Integer/MAX_VALUE Integer/MIN_VALUE -1]] [:int 3]]
      [nil [[Integer/MAX_VALUE Integer/MIN_VALUE -1] [Integer/MAX_VALUE Integer/MIN_VALUE -1]]])
(runs "int store too big" to-int [[:long [2147483648]] [:int 1]]
      [['IllegalArgumentException "Value out of range for int: 2147483648"] [[2147483648] [0]]])

;; bytes: signed, longs once read, and each a cell of its own
(def bytes+1 (compile! "bytes" '[^bytes a ^bytes b ^longs o] '[i (alength a)]
                       '(let [x (aget a i)] (aset b i (+ x 1)) (aset o i (+ (* 1000 x) (bit-and x 255))))))
(runs "bytes" bytes+1 [[:byte [0 1 -1 126 -128 65]] [:byte 6] [:long 6]]
      [nil [[0 1 -1 126 -128 65] [1 2 0 127 -127 66] [0 1001 -745 126126 -127872 65065]]])
(runs "a byte store too big" bytes+1 [[:byte [127]] [:byte 1] [:long 1]]
      [['IllegalArgumentException "Value out of range for byte: 128"] [[127] [0] [0]]])
(runs "a byte store too small" (compile! "bytes-1" '[^longs a ^bytes b] '[i (alength a)] '(aset b i (aget a i)))
      [[:long [-129]] [:byte 1]] [['IllegalArgumentException "Value out of range for byte: -129"] [[-129] [0]]])
(runs "bytes next to each other" (compile! "bytes 2" '[^bytes a] '[i (alength a)] '(aset a i (- (mod (* 7 i) 256) 128)))
      [[:byte 1003]] [nil [(mapv #(- (mod (* 7 %) 256) 128) (range 1003))]])
(runs "bytes exchanged" (compile! "bytes 3" '[^bytes a] '[i 2] '(let [x (aget a (* 2 i))] (aset a (* 2 i) (aget a (inc (* 2 i)))) (aset a (inc (* 2 i)) x)))
      [[:byte [1 -2 3 -4]]] [nil [[-2 1 -4 3]]])
(runs "ints and bytes copied" (compile! "copied" '[^ints a ^ints b ^bytes c ^bytes d] '[i (alength a)] '(do (aset b i (aget a i)) (aset d i (aget c i))))
      [[:int [0 Integer/MAX_VALUE Integer/MIN_VALUE]] [:int 3] [:byte [0 127 -128]] [:byte 3]]
      [nil [[0 Integer/MAX_VALUE Integer/MIN_VALUE] [0 Integer/MAX_VALUE Integer/MIN_VALUE] [0 127 -128] [0 127 -128]]])
;; only a kernel with bytes asks the device for them (OpCapability StorageBuffer8BitAccess)
(check= "the capability for bytes" [true false]
        (mapv #(boolean (some #{[0x00020011 4448]} (partition 2 1 (spirv/hex->words (:spirv (:fast %)))))) [bytes+1 to-int]))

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

;; a grid's pieces are each within the limits, and together are its workgroups, once each
(doseq [[grid nd limits] [[[640 1 1] 1 [9 9 9]] [[70 33 1] 2 [4 3 1]] [[8 8 1] 2 [1 1 1]] [[17 5 9] 3 [2 2 2]] [[100 1 1] 3 [65535 65535 65535]]]]
  (let [pieces (#'vulkan/pieces grid nd limits)
        whole (#'vulkan/groups grid nd)
        cells (for [[[bx by bz] [x y z]] pieces i (range x) j (range y) k (range z)] [(+ bx i) (+ by j) (+ bz k)])]
    (check= (str "pieces of " grid) [true (set (for [i (range (whole 0)) j (range (whole 1)) k (range (whole 2))] [i j k])) (apply * whole)]
            [(every? (fn [[_ gs]] (every? true? (map <= gs limits))) pieces) (set cells) (count cells)])))

;; a device with no room now for the copy that slow memory is read through may have
;; it at the next read; one with no cached memory is not asked
(let [left (atom [nil {:ptr 64 :handle 2}]) asked (atom 0) got (atom [])]
  (with-redefs [vulkan/alloc (fn [_ types _] (when (seq types) (swap! asked inc) (ffirst (swap-vals! left rest))))
                vulkan/run-commands (fn [_ _])]
    (let [reads (fn [cached] (let [state {:staging (atom nil) :cached cached}]
                               (mapv (fn [_] (#'vulkan/fetch state {:handle 1} 0 10 (fn [p at n] (swap! got conj [p at n])))) (range 3))))]
      (check= "slow memory is read through a copy as soon as there is one" [[false true true] [[64 0 10] [64 0 10]] 2]
              [(reads [{:index 0 :cached? true}]) @got @asked])
      (check= "without cached memory it never is" [[false false false] 2] [(reads nil) @asked]))))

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
  (doseq [n [0 1 7 8 9 65541]]
    (with-open [b (gpu/buffer :byte n)] (check= (str "zeroed bytes " n) [n true] [(count (gpu/read b)) (every? zero? (gpu/read b))])))
  (with-open [b (gpu/buffer :byte (.getBytes "hello, world")) o (gpu/buffer :byte 4)]
    (check= "a string's bytes" "hello, world" (String. (gpu/read b)))
    (check= "a view of bytes starts anywhere" [[108 108 111 44] [101 108 108 111] 1160]
            [(vec (gpu/read (gpu/rows b 2 6)))
             (let [v (gpu/rows b 1 5)] (gpu/kernel [^bytes v ^bytes o] [i 4] (aset o i (aget v i))) (vec (gpu/read o)))
             (gpu/fold + [^bytes b] [i (alength b)] (aget b i))])
    (check= "written as byte-array makes them" -56 (do (gpu/write! b [200]) (first (gpu/read b))))
    (check= "nil is no elements" [[] [7 8]]
            (with-open [none (gpu/buffer :float nil) c (gpu/buffer :int [7 8])]
              (gpu/write! c nil)
              [(vec (gpu/read none)) (vec (gpu/read c))]))
    (let [k (gpu/compile-kernel '[^bytes b ^bytes o] '[i 4] '[(aset o i (aget b i))]) d (gpu/device)]
      (with-redefs [gpu/the-device (delay (assoc d :lacks-bytes "storageBuffer8BitAccess"))]
        (check= "a device without bytes says so" '[UnsupportedOperationException "lacks storageBuffer8BitAccess"]
                (update (thrown #(gpu/__run k [b o])) 1 #(re-find #"lacks .*" %))))))
  ;; memory the CPU reads slowly is read through a copy, in pieces of 4 MB. Any
  ;; Vulkan driver's memory is taken for slow here, so a fast one runs it too
  (when (= :vulkan (:backend (gpu/device)))
    (with-redefs [vulkan/slow-to-read? (constantly true)]
      (doseq [[kind n] [[:int 4095] [:int 4096] [:long 524288] [:long 524289] [:int 2500001] [:float 1048577] [:byte 4194307]]]
        (with-open [b (gpu/buffer kind n)]
          (check= "taken for slow" true (:slow? (.-alloc b)))
          (case kind
            :int (gpu/kernel [^ints b] [i (alength b)] (aset b i (- i 7)))
            :long (gpu/kernel [^longs b] [i (alength b)] (aset b i (* i 4294967297)))
            :float (gpu/kernel [^floats b] [i (alength b)] (aset b i (* 0.5 i)))
            :byte (gpu/kernel [^bytes b] [i (alength b)] (aset b i (- (bit-and i 255) 128))))
          (let [want (case kind :int #(- % 7) :long #(* % 4294967297) :float #(* 0.5 %) :byte #(- (bit-and % 255) 128))
                same? (fn [r] (loop [i 0] (or (= i n) (and (== (want i) (aget r i)) (recur (inc i))))))
                longer (case kind :int (int-array (+ n 2) -1) :long (long-array (+ n 2) -1) :float (float-array (+ n 2) -1) :byte (byte-array (+ n 2) (byte -1)))]
            (check= (str "slow memory: read " kind " " n) true (same? (gpu/read b)))
            (check= (str "slow memory: read-into! " kind " " n) [true -1 -1]
                    (do (gpu/read-into! b longer) [(same? longer) (long (aget longer n)) (long (aget longer (inc n)))])))))
      ;; a view starts inside the memory it shares, and one with gaps is read a run
      ;; of neighbours at a time: 20 KB runs, 80 byte ones, and one of two pieces
      (doseq [[n m] [[4 5000] [2 1100000]]]
        (with-open [b (gpu/buffer :int n m)]
          ;; flat: a device may refuse a grid of two dimensions this wide
          (gpu/kernel [^ints b] [i (alength b)] (aset b i i))
          (let [reads? (fn [v at] (let [[h w] (gpu/shape v) r (gpu/read v)]
                                    (loop [k 0] (or (= k (* h w)) (and (= (aget r k) (at (quot k w) (rem k w))) (recur (inc k)))))))]
            (check= (str "slow memory: views of " n "x" m) [true true true true]
                    [(reads? (gpu/reshape (gpu/row b 1) 1 m) (fn [_ j] (+ j m)))
                     (reads? (gpu/rows b 1 n) (fn [i j] (+ j (* (inc i) m))))
                     (reads? (gpu/submatrix b 0 7 n (- m 9)) (fn [i j] (+ j 7 (* i m))))
                     (reads? (gpu/trans (gpu/submatrix b 0 3 n 20)) (fn [i j] (+ i 3 (* j m))))]))))
      ;; 7693 partial results, 60 KB
      (with-open [b (gpu/buffer :long (range 100000))]
        (check= "slow memory: fold" 4999950000 (gpu/fold + [^longs b] [i (alength b)] (aget b i))))
      (check= "slow memory: reads from several threads" (repeat 6 true)
              (mapv deref (mapv (fn [k] (future (with-open [b (gpu/buffer :long 600000)]
                                                  (gpu/kernel [^longs b ^long k] [i (alength b)] (aset b i (+ i k)))
                                                  (let [r (gpu/read b)]
                                                    (loop [i 0] (or (= i 600000) (and (= (+ i k) (aget r i)) (recur (inc i)))))))))
                                (range 6))))))
  ;; a device may allow 65535 workgroups along an axis, 8 or 4 wide in a grid of two
  ;; or three dimensions; a wider grid goes in pieces
  (with-open [a (gpu/buffer :int 2 1100000) b (gpu/buffer :int 1100000 2) c (gpu/buffer :int 1 1 600000)]
    (gpu/kernel [^ints [a n m]] [i n j m] (aset a i j (+ j (* i m))))
    (gpu/kernel [^ints [a n m] ^ints [b m n]] [j m i n] (aset b j i (aget a i j)))
    (gpu/kernel [^ints [c l n m]] [k l i n j m] (aset c k i j (- j)))
    (check= "a wide grid" true (let [r (gpu/read a)] (loop [i 0] (or (= i 2200000) (and (= i (aget r i)) (recur (inc i)))))))
    (check= "a tall grid" true (let [r (gpu/read b)] (loop [j 0] (or (= j 1100000) (and (= j (aget r (* 2 j))) (= (+ j 1100000) (aget r (inc (* 2 j)))) (recur (inc j)))))))
    (check= "a wide grid of three dimensions" true (let [r (gpu/read c)] (loop [j 0] (or (= j 600000) (and (= (- j) (aget r j)) (recur (inc j))))))))
  (with-open [a (gpu/buffer :float 600000 2) y (gpu/buffer :float 600000)]
    (m/fill! 3 a)
    (check= "a long column" 3600000.0 (m/sum (m/axpy! 2 (gpu/col a 0) y))))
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

;; --- what a stopped fiber held ------------------------------------------------------------------
;; A fiber is stopped in its first call to the device, in its second, and so on: by
;; kill!, which runs no catch clause, and by interrupt!. What is allocated then is
;; what was before, and no buffer is still in use. First with a device that does
;; nothing but allocate, which every machine has.

(def live (atom #{}))
(def stop-at (atom nil))
(defn passing
  "x, once the fiber to be stopped in this call to the device has been told to."
  [x]
  (when-let [{:keys [left reached go]} @stop-at]
    (when (zero? (swap! left dec)) (deliver reached true) @go))
  x)
(defn watched
  "Device d, with its memory in live, whose calls are passing's."
  [{:keys [alloc free pipeline submit] :as d}]
  (assoc d
         :alloc (fn [n] (let [m (alloc n)] (swap! live conj (:ptr m)) (passing m)))
         :free (fn [m] (passing nil) (swap! live disj (:ptr m)) (free m))
         :pipeline (fn [code] (passing (pipeline code)))
         :submit (fn [block items] (passing nil) (submit block items))))
(def idle {:name "idle" :backend :idle :alloc (fn [n] {:ptr (jolt.ffi/alloc n) :address 0}) :free #(jolt.ffi/free (:ptr %))
           :pipeline (fn [_] {}) :submit (fn [_ _] nil)})

(defn close-all! [x]
  (cond (instance? java.io.Closeable x) (.close ^java.io.Closeable x)
        (vector? x) (run! close-all! x)))
(defn stopped
  "Run f on a fiber that stop! stops in its nth call to the device, and close what it
  answers: :stopped, nil when it makes fewer calls, or what it threw then."
  [stop! nth-call f]
  (let [reached (promise) go (promise) ended (promise)]
    (reset! stop-at {:left (atom nth-call) :reached reached :go go})
    (let [fib (fibers/spawn (fn [] (try (f) (finally (deliver reached false) (deliver ended true)))))]
      (when @reached (stopped/stop-in-wait! stop! fib (ex-info "stop" {}) reached go))
      (deliver go true)
      (when (= :hangs (deref ended 20000 :hangs)) (throw (ex-info "a stopped fiber hangs" {:call nth-call})))
      (let [threw (try (close-all! (fibers/join fib)) (catch Throwable t t))]
        (reset! stop-at nil)
        (if @reached :stopped threw)))))

(defn stop-everywhere [device]
  (with-redefs [gpu/the-device (delay (watched device)) gpu/pipelines (atom {}) gpu/blocks (atom [])]
    (let [square (vec (for [i (range 35)] (vec (for [j (range 35)] (if (= i j) 40.0 (/ 1.0 (+ 1 i j)))))))]
      (with-open [a (gpu/buffer :float square) b (gpu/buffer :float (mapv #(subvec % 0 2) square)) y (gpu/buffer :float 35)
                  xs (gpu/buffer :long (range 1000)) out (gpu/buffer :long 1000) gain (gpu/buffer :float (repeat 35 1.0))]
        (let [held (fn [] [(- (count @live) (count @@#'gpu/blocks)) (mapv #(:uses @(.-state ^jolt.gpu.Buffer %)) [a b y xs out gain])])]
          (doseq [[what f]
                  [["a buffer of data" #(gpu/buffer :float [[1 2] [3 4]])]
                   ["a buffer of zeroes" #(gpu/buffer :float 3 4)]
                   ["closing" #(.close ^java.io.Closeable (gpu/buffer :float 3))]
                   ["a kernel given a vector" #(let [v (vec (range 35))] (gpu/kernel [^floats v ^floats y] [i (alength y)] (aset y i (aget v i))))]
                   ["a batch" #(gpu/batch (m/scal! 1 a) (passing nil) (m/scal! 1 a) nil)]
                   ["a batch in another" #(gpu/batch (m/scal! 1 a) (gpu/batch (m/scal! 1 b) (passing nil)) (passing nil))]
                   ["a batch of buffers" #(gpu/batch (with-open [c (m/copy b) _ (m/mm a c)] nil))]
                   ["fold" #(gpu/fold + [^longs xs] [i (alength xs)] (aget xs i))]
                   ["scan!" #(gpu/scan! + 0 [^longs xs] [i (alength xs)] (aget xs i) out)]
                   ["keep-indices!" #(gpu/keep-indices! [^longs xs] [i (alength xs)] (pos? (aget xs i)) out)]
                   ["mm" #(m/mm a b)]
                   ["mm of vectors" #(m/mm square b)]
                   ["mm of four" #(m/mm a square a b)]
                   ["sum of a view" #(m/sum (gpu/col a 1))]
                   ["random numbers in a view" #(m/rand-uniform! 1 (gpu/col b 1))]
                   ["trf" #(la/trf a)] ["ptrf" #(la/ptrf a)] ["det" #(la/det a)] ["tri" #(la/tri a)]
                   ["sv" #(la/sv a b)] ["sv of vectors" #(la/sv square b)] ["psv" #(la/psv a b)] ["trsv" #(la/trsv :lower a b)]
                   ["ls" #(la/ls (gpu/submatrix a 0 0 35 33) b)]
                   ["rmsnorm-forward" #(bp/rmsnorm-forward a gain)] ["rmsnorm-backward" #(bp/rmsnorm-backward a gain a y)]]
                  [how stop!] [["killed" fibers/kill!] ["interrupted" fibers/interrupt!]]]
            (check= (str what " on " (:name device) ", " how " in a call to the device") []
                    (loop [n 1 before (held) wrong []]
                      (let [r (stopped stop! n f) after (held) wrong (cond-> wrong (not= before after) (conj [n before after]))]
                        (cond (= :stopped r) (recur (inc n) after wrong)
                              ;; the idle device leaves its matrices zero, which are singular
                              (or (nil? r) (and (= device idle) (instance? ArithmeticException r))) wrong
                              :else (conj wrong r)))))))))
    (check= (str "all memory of " (:name device) " is freed") (count @@#'gpu/blocks) (count @live))
    (reset! live #{})))

(stop-everywhere idle)
(when device? (stop-everywhere @@#'gpu/the-device))

;; the device opens at its first use, in a delay, which keeps what its body throws
(doseq [[what f] [["device" gpu/device] ["available?" gpu/available?] ["buffer" #(gpu/buffer :float 1)]]]
  (let [opening (promise)]
    (with-redefs [gpu/the-device (delay (deliver opening true) (Thread/sleep 20) idle)]
      (let [fib (fibers/spawn f)]
        @opening
        (fibers/interrupt! fib (ex-info "stop" {}))
        (check= (str "an interrupt while " what " opens the device ends the fiber") "stop" (peek (thrown #(fibers/join fib))))
        (check= (str "an interrupt while " what " opens the device is not the device's") :no-throw (thrown gpu/device))))))

;; --- scans and packing ----------------------------------------------------------------------------

(defn refuses [what re form]
  (swap! checks inc)
  (let [m (try (binding [*ns* (the-ns 'gpu-test)] (macroexpand-1 form)) nil (catch Throwable t (str (ex-message t))))]
    (cond (nil? m) (fail! what "compiled") (not (re-find re m)) (fail! what "raised" (pr-str m)))))
(refuses "fold with a literal fn" #"takes one of \+ \* max min, got \(fn" '(gpu/fold (fn [a b] (+ a b)) [^long n] [i n] i))
(refuses "scan! of a boolean" #"must be a number" '(gpu/scan! + 0 [^longs a] [i 3] (pos? (aget a i)) o))
(refuses "scan! that writes" #"only read" '(gpu/scan! + 0 [^longs a] [i 3] (aset a i 1) o))
(refuses "scan! of two ranges" #"one index range" '(gpu/scan! + 0 [^long n] [i n j n] i o))
(refuses "scan! with a literal fn" #"name of a function" '(gpu/scan! (fn [a b] a) 0 [^long n] [i n] i o))
(refuses "scan! with a comparison" #"makes a long of two longs" '(gpu/scan! < 0 [^long n] [i n] i o))
(refuses "scan! with an ordinary fn" #"not allowed in a native region" '(gpu/scan! gpu-test/rnd 0 [^long n] [i n] i o))
(refuses "scan! of longs to floats" #"cannot store longs" '(gpu/scan! + 0 [^long n] [i n] i ^floats o))
(refuses "scan! with another option" #":inclusive true" '(gpu/scan! + 0 [^long n] [i n] i o :exclusive true))
(refuses "keep-indices! of a number" #"true or false" '(gpu/keep-indices! [^long n] [i n] i o))
(refuses "keep-indices! that writes" #"only read" '(gpu/keep-indices! [^longs a] [i 3] (pos? (aset a i 1)) o))

;; a state machine's step as a table of the state after each state, 2 bits each:
;; outside a JSON string, in one, and after a backslash in one
(defnative after [t s] (bit-and 3 (bit-shift-right t (* 2 s))))
(defnative then [a b]
  (bit-or (after b (after a 0)) (bit-shift-left (after b (after a 1)) 2) (bit-shift-left (after b (after a 2)) 4)))
(defnative char-step [b] (cond (= b 34) 17 (= b 92) 24 :else 20))
(def same-state 36)
(check= "associates?" [true true false] [(gpu/associates? then [17 24 20 36]) (gpu/associates? max [1 2 3]) (gpu/associates? - [1 2 3])])
(check= "then does not commute" false (= (then 17 24) (then 24 17)))

(defn scan-kernels
  "The kernels in a scan! or keep-indices! form, each one's SPIR-V checked."
  [form]
  (let [parts (keep #(when (and (seq? %) (= 'quote (first %))) (second %)) (binding [*ns* (the-ns 'gpu-test)] (macroexpand-1 form)))
        ks (if (:scan-parts (first parts)) (dissoc (first parts) :sig) {:find-kept (second parts)})]
    (doseq [[k {:keys [fast checked]}] ks] (validate! [k form] fast) (when checked (validate! [k form "checked"] checked)))
    ks))
;; the bounds checks left in the copy a call normally runs: one, on where in its
;; row a chunk puts an index it keeps
(doseq [form '[(gpu/scan! + 0 [^bytes xs] [i (alength xs)] (aget xs i) ^bytes o) (gpu/scan! max 0.0 [^floats xs] [i (alength xs)] (aget xs i) o :inclusive true)
               (gpu/scan! gpu-test/then 36 [^bytes xs] [i (alength xs)] (gpu-test/char-step (aget xs i)) ^ints o)
               (gpu/keep-indices! [^bytes xs] [i (alength xs)] (pos? (aget xs i)) o)]]
  (doseq [[k v] (scan-kernels form)]
    (check= (str "bounds checks in " k " of " form) (if (= k :find-kept) 1 0) (count (re-seq #"FAIL\(1," (:msl (:fast v)))))))

(defn same?
  "Whether array r begins with the numbers xs."
  [xs r]
  (loop [i 0 xs (seq xs)] (cond (nil? xs) true (== (first xs) (aget r i)) (recur (inc i) (next xs)) :else false)))

(when device?
  (let [sizes [0 1 2 63 64 65 127 128 129 8191 8192 8193 131071 131072 131073 1000000]
        top (apply max sizes)
        data (long-array (map #(- (mod (* 7919 (inc %)) 1009) 504) (range top)))]
    (with-open [xs (gpu/buffer :long data) o (gpu/buffer :long top) p (gpu/buffer :int top)]
      (doseq [n sizes :let [vs (take n data)]]
        (check= (str "scans of " n) (repeat 6 true)
                (letfn [(ran [xs answer] (and (nil? answer) (same? xs (gpu/read o))))]
                  [(ran (take n (reductions + 7 vs)) (gpu/scan! + 7 [^longs xs ^long n] [i n] (aget xs i) o))
                   (ran (rest (reductions + 7 vs)) (gpu/scan! + 7 [^longs xs ^long n] [i n] (aget xs i) o :inclusive true))
                   (ran (take n (reductions max -510 vs)) (gpu/scan! max -510 [^longs xs ^long n] [i n] (aget xs i) o))
                   (ran (rest (reductions min 510 vs)) (gpu/scan! min 510 [^longs xs ^long n] [i n] (aget xs i) o :inclusive true))
                   ;; 1 and -1, and 50 twos in a million
                   (let [f #(cond (zero? (mod % 20011)) 2 (even? (quot % 3)) 1 :else -1)]
                     (ran (take n (reductions * 1 (map f (range n)))) (gpu/scan! * 1 [^long n] [i n] (cond (zero? (mod i 20011)) 2 (zero? (mod (quot i 3) 2)) 1 :else -1) o)))
                   ;; not commutative
                   (let [step #([17 24 20] (mod % 3))]
                     (ran (take n (reductions then same-state (map step vs)))
                          (gpu/scan! then same-state [^longs xs ^long n] [i n] (nth [17 24 20] (mod (aget xs i) 3)) o)))]))
        (check= (str "indexes kept of " n) (repeat 4 true)
                (let [kept? (fn [f k] (let [want (keep-indexed (fn [i x] (when (f x) i)) vs)]
                                        (and (= (count want) k) (same? want (gpu/read p)))))]
                  [(kept? #(> % 400) (gpu/keep-indices! [^longs xs ^long n] [i n] (> (aget xs i) 400) p))
                   (kept? #{504} (gpu/keep-indices! [^longs xs ^long n] [i n] (= (aget xs i) 504) p))
                   (kept? #(> % 504) (gpu/keep-indices! [^longs xs ^long n] [i n] (> (aget xs i) 504) p))
                   (kept? any? (gpu/keep-indices! [^longs xs ^long n] [i n] (< (aget xs i) 505) p))])))
      ;; the copies with every check in them
      (let [n 8193 vs (take n data)
            scan '(gpu/scan! gpu-test/then 36 [^longs xs ^long n] [i n] (nth [17 24 20] (mod (aget xs i) 3)) o)
            keeps '(gpu/keep-indices! [^longs xs ^long n] [i n] (> (aget xs i) 400) p)
            whole (fn [form] (second (second (binding [*ns* (the-ns 'gpu-test)] (macroexpand-1 form)))))
            checked (fn [form] (update-vals (scan-kernels form) all-checked))]
        (check= "a scan with every check" true
                (do (gpu/__scan! (merge (whole scan) (checked scan)) 36 [xs n] o)
                    (same? (take n (reductions then same-state (map #([17 24 20] (mod % 3)) vs))) (gpu/read o))))
        (check= "indexes kept with every check" true
                (let [k (gpu/__keep-indices! (whole keeps) (:find-kept (checked keeps)) [xs n] p)]
                  (same? (keep-indexed (fn [i x] (when (> x 400) i)) (take n data)) (vec (take k (gpu/read p)))))))))
  ;; which bytes of a JSON text are in a string, whatever a chunk of 64 cuts
  (let [mask (fn [^String s] (reductions (fn [state c] (after (char-step (int c)) state)) 0 s))
        ask (fn [s] (with-open [b (gpu/buffer :byte (.getBytes ^String s)) o (gpu/buffer :int (count s))]
                      (gpu/scan! then same-state [^bytes b] [i (alength b)] (char-step (aget b i)) ^ints o)
                      (mapv #(bit-and 3 %) (gpu/read o))))]
    (doseq [[what s] (concat [["quotes and escapes" "{\"a\\\"b\": \"\\\\\", \"c\": [1, \"\\\\\\\"]\"]}"]]
                             ;; runs of 1 to 6 backslashes that end before, on and after a chunk's end
                             (for [run (range 1 7) at (range 58 67)]
                               [(str run " backslashes at " at) (str "\"" (apply str (repeat (dec at) "x")) (apply str (repeat run "\\")) "\", \"" (apply str (repeat 70 "y")) "\" ")])
                             [["random" (apply str (repeatedly 3000 #(pick ["\"" "\\" "\\" "a" "{"])))]])]
      (check= (str "string mask: " what) (take (count s) (mask s)) (ask s))))
  (with-open [ls (gpu/buffer :long (range 1 201)) m (gpu/buffer :long 200 3) o (gpu/buffer :long 200) short (gpu/buffer :long (repeat 199 9))
              fs (gpu/buffer :float (map #(* 0.5 %) (range 200))) fo (gpu/buffer :float 200) none (gpu/buffer :long 0) b (gpu/buffer :byte 200)]
    (let [sums (vec (take 200 (reductions + 0 (range 1 201)))) scan (fn [o] (gpu/scan! + 0 [^longs ls] [i (alength ls)] (aget ls i) o))]
      (check= "scan into a column" [sums (repeat 400 0)]
              [(do (scan (gpu/col m 1)) (vec (gpu/read (gpu/col m 1)))) (concat (gpu/read (gpu/col m 0)) (gpu/read (gpu/col m 2)))])
      (check= "scan into a matrix, and no further than its elements" (into sums (repeat 400 5))
              (do (gpu/write! m (repeat 200 [5 5 5])) (scan m) (vec (gpu/read m))))
      (check= "scan of floats" true (near? (take 200 (reductions + 1.0 (map #(* 0.5 %) (range 200))))
                                           (do (gpu/scan! + 1.0 [^floats fs] [i (alength fs)] (aget fs i) fo) (gpu/read fo)) 1e-6))
      (check= "scan of a vector" [0 3 7 12] (do (let [v [3 4 5 6]] (gpu/scan! + 0 [^longs v] [i (alength v)] (aget v i) o)) (vec (take 4 (gpu/read o)))))
      (check= "one index past the input is the total" [19900 20100]
              (with-open [t (gpu/buffer :long 201)]
                (gpu/scan! + 0 [^longs ls] [i (inc (alength ls))] (aget ls i) t) (vec (drop 199 (gpu/read t)))))
      (check= "scan of a shape" [0 4 9] (with-open [a (gpu/buffer :long [[1 2 3] [4 5 6]]) t (gpu/buffer :long 3)]
                                         (gpu/scan! + 0 [^longs [a h w]] [j w] (aget a (dec h) j) t) (vec (gpu/read t))))
      (check= "scan in a batch, after what was before it" [sums 19901]
              (with-open [c (gpu/buffer :long (range 200))]
                [(gpu/batch (add-one! 0 c) (gpu/scan! + 0 [^longs c] [i (alength c)] (aget c i) o) (vec (gpu/read o)))
                 (gpu/batch (gpu/scan! + 0 [^longs c] [i (alength c)] (aget c i) o) (add-one! 0 o) (peek (vec (gpu/read o))))]))
      (check= "scan into what it reads" '[IllegalArgumentException "jolt.gpu: this kernel writes out, so it cannot share memory with ls"] (thrown #(scan ls)))
      (check= "and it wrote nothing" (range 1 201) (vec (gpu/read ls)))
      (check= "scan with too little room" ['[IllegalArgumentException "jolt.gpu: scan! has 200 elements to write, and out holds 199"] (repeat 199 9)]
              [(thrown #(scan short)) (vec (gpu/read short))])
      (check= "scan into another kind, an array, nil" (repeat 3 'IllegalArgumentException) (mapv (comp first thrown) [#(scan fo) #(scan (long-array 200)) #(scan nil)]))
      (check= "scan from a fraction" 'IllegalArgumentException (first (thrown #(gpu/scan! + 0.5 [^longs ls] [i (alength ls)] (aget ls i) o))))
      ;; in one chunk and in several
      (check= "scan from what no long holds" (repeat 2 '[IllegalArgumentException "Value out of range for long: 9223372036854775808"])
              (mapv (fn [n] (thrown #(gpu/scan! + 9223372036854775808 [^longs ls ^long n] [i n] (aget ls i) o))) [3 200]))
      (check= "scan into bytes that are too small" '[IllegalArgumentException "Value out of range for byte: 136"]
              (thrown #(gpu/scan! + 0 [] [i 18] i ^bytes b)))
      (check= "scan past its input" 'ArrayIndexOutOfBoundsException (first (thrown #(gpu/scan! + 0 [^longs ls] [i 200] (aget ls (+ i 100)) o))))
      (check= "scan that overflows" 'ArithmeticException (first (thrown #(gpu/scan! + Long/MAX_VALUE [^longs ls] [i 200] (aget ls i) o))))
      (check= "scan of a closed buffer" 'IllegalStateException (first (thrown #(let [c (gpu/buffer :long 200)] (.close c) (scan c)))))
      (check= "scan of nothing" [nil 0] [(gpu/scan! + 0 [^longs none] [i (alength none)] (aget none i) none) (gpu/keep-indices! [^longs none] [i (alength none)] (pos? (aget none i)) none)])
      (check= "indexes kept in a :long column" [100 (range 0 200 2) 5]
              (do (gpu/write! m (repeat 200 [5 5 5]))
                  (let [k (gpu/keep-indices! [^longs ls] [i (alength ls)] (= 1 (mod (aget ls i) 2)) (gpu/col m 2)) r (vec (gpu/read (gpu/col m 2)))]
                    [k (take k r) (r k)])))
      (check= "too little room to keep them all" ['[IllegalArgumentException "jolt.gpu: keep-indices! has 200 elements to write, and out holds 199"] (repeat 199 9)]
              [(thrown #(gpu/keep-indices! [^longs ls] [i (alength ls)] (pos? (aget ls i)) short)) (vec (gpu/read short))])
      (check= "just enough" 199 (gpu/keep-indices! [^longs ls] [i (alength ls)] (> (aget ls i) 1) short))
      (check= "indexes kept in a batch" [[199 0] 199]
              (with-open [c (gpu/buffer :long (repeat 200 -1)) p (gpu/buffer :int 200)]
                (gpu/write! c (concat [-2] (repeat 199 -1)))
                (gpu/batch (add-one! 0 c)
                           (let [k (gpu/keep-indices! [^longs c] [i (alength c)] (zero? (aget c i)) p)]
                             (add-one! 0 c)
                             [[k (first (gpu/read c))] (nth (gpu/read p) 198)]))))
      (check= "a test that fails" 'ArrayIndexOutOfBoundsException (first (thrown #(gpu/keep-indices! [^longs ls] [i 200] (pos? (aget ls (* 2 i))) short)))))))

;; --- shapes and jolt.gpu.matrix -----------------------------------------------------------------

(def pa [[1 2 3] [4 5 6]]) (def pb [[1 0] [0 1] [2 2]])
(check= "mm of vectors" [[7 8] [16 17]] (m/mm pa pb))
(check= "mm of vectors, three" [[15 15] [33 33]] (m/mm pa pb [[1 1] [1 1]]))
(check= "mm that does not fit" '[IllegalArgumentException "jolt.gpu.matrix: mm cannot take 2x3 and 2x3"] (thrown #(m/mm pa pa)))
(check= "copy of a number" '[IllegalArgumentException "jolt.gpu.matrix: copy cannot take a number"] (thrown #(m/copy 5.0)))
(doseq [[x shown] [[nil "nil"] [:k "class clojure.lang.Keyword"] ["12" "class java.lang.String"] [(double-array [1 2]) "class [D"]]
        operand [x [x x]]]
  (check= (str "no operand: " shown (when (vector? operand) " in a vector"))
          (repeat 3 ['IllegalArgumentException (str "an operand is a number, a vector, a vector of vectors, or a buffer, and has no " shown " in it")])
          (for [f [#(m/copy operand) #(m/dot operand [3 4]) #(la/det operand)]]
            (update (thrown f) 1 str/replace #"^jolt\.gpu\.\w+: " ""))))
;; jolt.gpu.linalg on vectors, in doubles
(check= "sv" [0.8 1.4] (mapv #(/ (Math/round (* 1e12 %)) 1e12) (la/sv [[2 1] [1 3]] [3 5])))
(check= "sv that must exchange rows" [[3.0 1.0] [2.0 5.0]] (la/sv [[0 1] [1 0]] [[2 5] [3 1]]))
(check= "det" [-1.0 0.0 24.0] [(la/det [[0 1] [1 0]]) (la/det [[1 2] [2 4]]) (la/det [[2 9 9] [0 3 9] [0 0 4]])])
(check= "tri" [[0.0 1.0] [0.5 0.0]] (la/tri [[0 2] [1 0]]))
(check= "tri of Cholesky factors" [[0.25 0.0] [0.0 1.0]] (la/tri (la/ptrf [[4 0] [0 1]])))
(check= "trsv" [[1.0 1.0] [1.0 1.0]] [(la/trsv :lower [[2 9] [1 3]] [2 4]) (la/trsv :upper [[2 1] [9 3]] [3 3])])
(check= "ls" true (near? [1.0 2.0] (la/ls [[1 0] [1 1] [1 2]] [1 3 5]) 1e-12))
;; no telling whether its columns depend on each other: the arithmetic says nothing
(def unknown (fn [x] (every? #(Double/isNaN %) (flatten x))))
(check= "ls of a NaN or an infinity" [true true true]
        [(unknown (la/ls [[##NaN]] [1])) (unknown (la/ls [[##Inf]] [1])) (unknown (la/ls [[1 0] [1 ##NaN] [1 2]] [1 3 5]))])
(check= "linalg refuses" '[ArithmeticException ArithmeticException ArithmeticException IllegalArgumentException IllegalArgumentException IllegalArgumentException IllegalArgumentException]
        (mapv (comp first thrown) [#(la/sv [[1 2] [2 4]] [1 2]) #(la/ptrf [[1 2] [2 1]]) #(la/ls [[1 2] [2 4] [3 6]] [1 2 3])
                                   #(la/sv [[1 2]] [1]) #(la/sv [[1 2] [3 4]] [1 2 3]) #(la/ls [[1 2 3]] [1]) #(la/trsv :left [[1]] [1])]))
(when device?
  (letfn [(v [x] (if (gpu/buffer? x) (try (gpu/->vec x) (finally (.close ^java.io.Closeable x))) x))
          (dbl [x] (if (coll? x) (mapv dbl x) (double x)))]
    (with-open [a (gpu/buffer :float pa) b (gpu/buffer :float pb)]
      (check= "->vec" (dbl pa) (gpu/->vec a))
      (check= "shape" [2 3] (gpu/shape a))
      (check= "printed" "#<gpu float buffer of 2x3>" (str a))
      (check= "nested zeroes" [[0 0 0] [0 0 0]] (v (gpu/buffer :int 2 3)))
      (check= "no columns" [[] []] (v (gpu/buffer :int 2 0)))
      (check= "ragged" 'IllegalArgumentException (first (thrown #(gpu/buffer :float [[1 2] [3]]))))
      (check= "half nested" (repeat 2 '[IllegalArgumentException "jolt.gpu: the rows of a matrix must have the same length"])
              [(thrown #(gpu/buffer :float [[1 2] 3])) (thrown #(gpu/buffer :long [1 [2]]))])
      (check= "copy of a list" [[1.0 2.0] [[1.0] [2.0]] [[] []]] (mapv #(v (m/copy %)) ['(1 2) '((1) (2)) [[] []]]))
      (check= "ls of a NaN on the GPU" true (unknown (v (la/ls (m/copy [[1 0] [1 ##NaN] [1 2]]) [1 3 5]))))
      (check= "write! the wrong shape" 'IllegalArgumentException (first (thrown #(gpu/write! a pb))))
      (check= "views" [[[1.0 2.0] [3.0 4.0] [5.0 6.0]] [4.0 5.0 6.0] [[4.0 5.0 6.0]] []]
              [(gpu/->vec (gpu/reshape a 3 2)) (gpu/->vec (gpu/row a 1)) (gpu/->vec (gpu/rows a 1 2)) (gpu/->vec (gpu/rows a 2 2))])
      ;; 15/4 is below 4 rows, and 4 times it a whole number: a row past the end
      (check= "a view starts and ends at whole numbers" (repeat 9 'IllegalArgumentException)
              (mapv (comp first thrown) [#(gpu/row a 5/3) #(gpu/row a 1.0) #(gpu/col a 1/2) #(gpu/rows a 1/2 3/2) #(gpu/rows a 0 1.0)
                                         #(gpu/submatrix a 0 1/2 1 1) #(gpu/submatrix a 1/3 0 1 1) #(gpu/submatrix a 0 0 1.0 1) #(gpu/submatrix a 0 0 1 nil)]))
      (check= "views out of bounds" '[IllegalArgumentException IllegalArgumentException IndexOutOfBoundsException IndexOutOfBoundsException IllegalArgumentException]
              (mapv (comp first thrown) [#(gpu/reshape a) #(gpu/reshape a 4 2) #(gpu/row a 2) #(gpu/rows a 1 3) #(gpu/row (gpu/row a 0) 0)]))
      (check= "keep-indices! across full and partial chunk counts"
              (vec (repeat 9 true))
              (vec (for [n [0 1 10 64 65 100 128 129 200]]
                     (with-open [xs (gpu/buffer :long (vec (range n)))
                                 out (gpu/buffer :int n)]
                       (let [k (gpu/keep-indices! [^longs xs] [i (alength xs)] (zero? (rem (aget xs i) 3)) out)
                             got (if (pos? k) (gpu/->vec (gpu/rows out 0 k)) [])
                             want (vec (filter #(zero? (rem % 3)) (range n)))]
                         (= got want))))))
      ;; both ways of computing agree, so each checks the other
      (doseq [[what f args] [["mm" m/mm [pa pb]] ["mm of three" m/mm [pa pb pa]] ["mv" m/mv [pa [1 2 3]]] ["dot" m/dot [pa pa]] ["trans" m/trans [pa]]
                             ["scal" #(m/scal 3 %) [pa]] ["axpy" #(m/axpy 2 %1 %2) [pa pa]] ["xpy" m/xpy [pa pa]] ["sub" m/sub [pa [[1 1 1] [9 9 9]]]]
                             ["mul" m/mul [pa pa]] ["sum" m/sum [pa]] ["asum" m/asum [[[-1 2] [3 -4]]]] ["nrm2" m/nrm2 [[3 4]]]
                             ["amax" m/amax [[[-1 2] [3 -4]]]] ["iamax" m/iamax [[[-1 4] [3 -4]]]]]]
        (check= (str what " on the GPU") (dbl (apply f args))
                (dbl (with-open [x (gpu/buffer :float (first args))] (v (apply f x (rest args)))))))
      (check= "mm with alpha and beta" [[24.0 26.0] [42.0 44.0]] (v (m/mm! 2 a b 10 (gpu/buffer :float [[1 1] [1 1]]))))
      (check= "without beta, what was there is not read" (dbl (m/mm pa pb)) (v (m/mm! a b (gpu/buffer :float [[##NaN ##NaN] [##NaN ##NaN]]))))
      (check= "mv with alpha and beta" [22.0 40.0] (v (m/mv! 2 a [1 1 1] 10 (gpu/buffer :float [1 1]))))
      (check= "rk!" [[2.0 1.0] [3.0 1.0]] (v (m/rk! [1 2] [1 0] (gpu/buffer :float [[1 1] [1 1]]))))
      (check= "axpby!" (dbl [[5 10 15] [20 25 30]]) (v (m/axpby! 2 a 3 (m/copy a))))
      (check= "scal!" (dbl [[3 6 9] [12 15 18]]) (v (m/scal! 3 (m/copy a))))
      (check= "swp! and fill!" [[2.0 2.0] [1.0 1.0]]
              (with-open [x (gpu/buffer :float [1 1]) y (gpu/buffer :float 2)] (m/fill! 2 y) (m/swp! x y) [(gpu/->vec x) (gpu/->vec y)]))
      (check= "elementwise of two shapes" 'IllegalArgumentException (first (thrown #(m/axpy! a (gpu/reshape a 3 2)))))
      (check= "in a batch, with vectors" [[15.0 15.0] [33.0 33.0]]
              (with-open [t (gpu/buffer :float 2 2) o (gpu/buffer :float 2 2)]
                (gpu/batch (m/mm! a pb t) (m/mm! t [[1 1] [1 1]] o))
                (gpu/->vec o)))
      (check= "a vector does not send the batch it is used in" [0.0 15.0]
              (with-open [o (gpu/buffer :float 2)]
                (let [before (gpu/batch (m/fill! 1 o)
                                        (m/mv! a [1 1 1] o)
                                        ;; past flush!, which read would call
                                        (jolt.ffi/read (:ptr (.-alloc ^jolt.gpu.Buffer o)) :float 4))]
                  [before (second (gpu/read o))])))
      (check= "a refusal names the operation's own arguments"
              '["jolt.gpu: this kernel writes c, so it cannot be the same buffer as a"
                "jolt.gpu: this kernel writes y, so it cannot share memory with x"
                "jolt.gpu: x must be a :float buffer, got class clojure.lang.PersistentVector: the kernel writes it"]
              (with-open [q (gpu/buffer :float 2 2)]
                (mapv (comp second thrown) [#(m/mm! q [[1 2] [3 4]] q) #(m/copy! (gpu/row q 0) (gpu/col q 0)) #(m/scal! 2 [1 2])])))
      (check= "an empty buffer whose strides pass 32 bits" 0.0
              (with-open [e (gpu/buffer :float 0 2147483647 2147483647)]
                (gpu/fold + [^floats [e n m k]] [i 3] (if (< i n) (aget e i 0 0) 0.0))))
      (check= "a vector the kernel writes" 'IllegalArgumentException (first (thrown #(m/mm! a b [[0 0] [0 0]]))))
      (with-open [w (gpu/buffer :float pa)]
        (check= "from one row to another" [[1.0 2.0 3.0] [6.0 9.0 12.0]] (do (m/axpy! 2 (gpu/row w 0) (gpu/row w 1)) (gpu/->vec w)))
        (check= "rows that overlap" 'IllegalArgumentException (first (thrown #(m/copy! (gpu/reshape w 6) (gpu/reshape w 6)))))
        (let [r (gpu/row w 0)] (.close ^java.io.Closeable r) (check= "a view's close does nothing" 1.0 (first (gpu/read r)))))
      (let [w (gpu/buffer :float pa) r (gpu/row w 1)]
        (.close ^java.io.Closeable w)
        (check= "a view of a closed buffer" 'IllegalStateException (first (thrown #(gpu/read r)))))
      (check= "fold over a shape" [32.0 15.0] [(gpu/fold + [^floats [a n k]] [j k] (* (aget a 0 j) (aget a 1 j)))
                                              (let [x (gpu/row a 1)] (gpu/fold + [^floats [x n]] [i n] (aget x i)))]))
    ;; in a kernel, each on literals against the same call on vectors
    (doseq [[form want] (for [f ['(m/mm [[1 2 3] [4 5 6]] [[1 0] [0 1] [2 2]]) '(m/mv [[1 2] [3 4]] [5 6]) '(m/trans [[1 2 3] [4 5 6]]) '(m/scal 3 [1 2])
                                 '(m/xpy [[1 2]] [[3 4]]) '(m/axpy 2 [1 2] [3 4]) '(m/axpy [1 2] [3 4]) '(m/sub [1 2] [3 5]) '(m/mul [1 2] [3 4])
                                 '(m/dot [1 2] [3 4]) '(m/sum [[1 2] [3 4]]) '(m/asum [-1 2]) '(m/nrm2 [3 4])]]
                          [f (binding [*ns* (the-ns 'gpu-test)] (eval f))])]
      (let [paths ((fn go [x] (if (coll? x) (mapcat (fn [k] (map #(cons k %) (go (nth x k)))) (range (count x))) [[]])) want)
            k (binding [*ns* (the-ns 'gpu-test)]
                (compile! (pr-str form) '[^floats o] '[i 1]
                          (list 'let ['r form] (cons 'do (map-indexed (fn [n p] (list 'aset 'o (list '+ (list '* (count paths) 'i) n)
                                                                                      (reduce (fn [f i] (list 'nth f i)) 'r p))) paths)))))]
        (runs (pr-str form) k [[:float (count paths)]] [nil [(mapv double (if (coll? want) (flatten want) [want]))]])))
    ;; views with gaps
    (with-open [a (gpu/buffer :float [[1 2 3 4] [5 6 7 8] [9 10 11 12]])]
      (check= "views with gaps" [[2.0 6.0 10.0] [[6.0 7.0] [10.0 11.0]] [1.0 6.0 11.0] [[1.0 5.0 9.0] [2.0 6.0 10.0] [3.0 7.0 11.0] [4.0 8.0 12.0]] [2.0 6.0 10.0] [[7.0 11.0]]]
              (mapv gpu/->vec [(gpu/col a 1) (gpu/submatrix a 1 1 2 2) (gpu/diagonal a) (gpu/trans a) (gpu/row (gpu/trans a) 1)
                               (gpu/rows (gpu/trans (gpu/submatrix a 1 1 2 2)) 1 2)]))
      (check= "which are contiguous" [true true true false false false false true]
              (mapv gpu/contiguous? [a (gpu/rows a 1 3) (gpu/submatrix a 1 0 2 4) (gpu/submatrix a 0 0 2 2) (gpu/col a 0) (gpu/diagonal a) (gpu/trans a)
                                     (gpu/submatrix a 1 1 1 2)]))
      (check= "views outside" (repeat 4 'IndexOutOfBoundsException)
              (mapv (comp first thrown) [#(gpu/col a 4) #(gpu/submatrix a 0 3 1 2) #(gpu/submatrix a 2 0 2 1) #(gpu/submatrix a 0 -1 1 1)]))
      (check= "a column as a flat parameter, and reshaped" (repeat 2 'IllegalArgumentException)
              (mapv (comp first thrown) [#(let [c (gpu/col a 0)] (gpu/fold + [^floats c] [i (alength c)] (aget c i))) #(gpu/reshape (gpu/col a 0) 3 1)]))
      ;; b := a; column 1 += 2 column 0; column 3 := column 3 times column 2; row 2 filled
      (check= "elementwise on views" [[1.0 4.0 3.0 12.0] [5.0 16.0 7.0 56.0] [-1.0 -1.0 -1.0 -1.0]]
              (with-open [b (m/copy a)]
                (m/axpy! 2 (gpu/col a 0) (gpu/col b 1))
                (m/mul! (gpu/col a 3) (gpu/col a 2) (gpu/col b 3))
                (m/fill! -1 (gpu/row b 2))
                (gpu/->vec b)))
      (check= "a vector onto a column" [[11.0 2.0] [25.0 6.0] [39.0 10.0]]
              (with-open [b (m/copy (gpu/submatrix a 0 0 3 2))] (m/axpy! [10 20 30] (gpu/col b 0)) (gpu/->vec b)))
      (check= "to a number on views" [18.0 18.0 107.0 10.0 2]
              [(m/sum (gpu/col a 1)) (m/asum (gpu/col a 1)) (m/dot (gpu/col a 0) (gpu/col a 0)) (m/amax (gpu/col a 1)) (m/iamax (gpu/col a 1))])
      (check= "mv!, rk! and trans! on views" [[[0.0 38.0] [0.0 98.0] [0.0 158.0]] [[2.0 8.0 14.0] [10.0 36.0 62.0] [18.0 64.0 110.0]]]
              (with-open [b (m/copy (gpu/submatrix a 0 0 3 3)) y (gpu/buffer :float 3 2) t (gpu/buffer :float 3 3)]
                (m/mv! b [2 3 10] (gpu/col y 1))
                (m/trans! (gpu/trans b) t)
                (m/rk! 1 (gpu/col b 0) (gpu/diagonal b) t)
                [(gpu/->vec y) (gpu/->vec t)]))
      (check= "random numbers in a column are those of a flat buffer" [true true]
              (with-open [y (gpu/buffer :float 3 2) z (gpu/buffer :float 3)]
                (mapv (fn [f] (f 7 z) (f 7 (gpu/col y 1)) (= (vec (gpu/read z)) (vec (gpu/read (gpu/col y 1))))) [m/rand-uniform! m/rand-normal!])))
      (check= "swp! two columns" [[2.0 1.0 3.0 4.0] [6.0 5.0 7.0 8.0] [10.0 9.0 11.0 12.0]]
              (with-open [b (m/copy a)] (m/swp! (gpu/col b 0) (gpu/col b 1)) (gpu/->vec b)))
      (check= "swp! a row and a column that cross" 'IllegalArgumentException
              (first (thrown #(m/swp! (gpu/submatrix a 0 0 1 3) (gpu/trans (gpu/submatrix a 0 0 3 1))))))
      (check= "mm of transposes" (dbl (m/mm [[1 5 9] [2 6 10]] [[1 2] [5 6] [9 10]]))
              (v (m/mm (gpu/trans (gpu/submatrix a 0 0 3 2)) (gpu/submatrix a 0 0 3 2))))
      (check= "write! to a view" [[0.0 0.0 3.0 4.0] [0.0 0.0 7.0 8.0] [9.0 10.0 11.0 12.0]]
              (with-open [b (m/copy a)] (gpu/write! (gpu/submatrix b 0 0 2 2) [[0 0] [0 0]]) (gpu/->vec b)))
      ;; whether two views meet, against their cells
      (let [cells (fn [^jolt.gpu.Buffer b] (let [at (quot (- (:ptr (.-alloc b)) (:ptr (.-alloc ^jolt.gpu.Buffer a))) 4)]
                                             (set (reduce (fn [os [n s]] (for [o os i (range n)] (+ o (* i s)))) [at] (map vector (gpu/shape b) (.-strides b))))))
            part (fn [b] (let [[n m] (gpu/shape b) i (rnd n) j (rnd m)] (gpu/submatrix b i j (inc (rnd (- n i))) (inc (rnd (- m j))))))
            some-view (fn [] (let [b (part a) b (if (zero? (rnd 2)) (gpu/trans b) b)]
                               (case (int (rnd 5)) 0 (gpu/diagonal b) 1 (gpu/col b (rnd (second (gpu/shape b)))) 2 (gpu/row b (rnd (first (gpu/shape b)))) 3 (part b) b)))
            pairs (repeatedly 400 (fn [] [(some-view) (some-view)]))
            truth (map (fn [[x y]] (boolean (some (cells x) (cells y)))) pairs)]
        (check= "views meet when they share a cell" truth (map (fn [[x y]] (boolean (gpu/__overlap? x y))) pairs))
        (check= "both answers came up" #{true false} (set truth))
        (check= "a view's cells are distinct and its buffer's" true
                (every? (fn [b] (let [cs (cells b)] (and (= (count cs) (gpu/length b)) (every? #(< -1 % 12) cs)))) (map first pairs)))))
    ;; every way the 4 x 4 tiles can fail to cover the product
    (doseq [[n k m] [[1 1 1] [4 1 4] [3 5 9] [4 4 5] [5 4 4] [8 3 8] [9 2 11] [7 0 6]] beta [0 2]]
      (let [grid (fn [n m f] (vec (for [i (range n)] (vec (for [j (range m)] (f i j))))))
            a (grid n k #(- (* 3 %1) %2)) b (grid k m #(+ %1 (* 2 %2) -3)) c (grid n m #(- %1 %2))
            want (grid n m (fn [i j] (+ (* beta (get-in c [i j])) (* 3 (reduce + (for [p (range k)] (* (get-in a [i p]) (get-in b [p j]))))))))]
        (with-open [ga (if (pos? k) (gpu/buffer :float a) (gpu/buffer :float n k)) gb (if (pos? k) (gpu/buffer :float b) (gpu/buffer :float k m))
                    gc (gpu/buffer :float c)]
          (check= (str "mm! of " n "x" k "x" m " beta " beta) (dbl want) (gpu/->vec (m/mm! 3 ga gb beta gc))))))
    ;; jolt.gpu.linalg on the GPU: what is left over is as small as a float's error
    (doseq [n [1 2 31 32 33 65]]
      (with-open [a (m/rand-normal! n (gpu/buffer :float n n)) b (m/rand-uniform! 3 (gpu/buffer :float n 2)) s (m/mm a (m/trans a))
                  tall (m/rand-normal! n (gpu/buffer :float (+ n 7) n)) y (m/rand-uniform! 5 (gpu/buffer :float (+ n 7)))]
        (m/axpy! (vec (repeat n 1)) (gpu/diagonal s))
        (let [small? (fn [a x b] (with-open [r (if (= 1 (count (gpu/shape x))) (m/mv a x) (m/mm a x))]
                                   (m/axpy! -1 b r) (< (m/nrm2 r) (* 2e-6 (+ (m/nrm2 b) (* (m/nrm2 a) (m/nrm2 x)))))))]
          (check= (str "sv, psv and trsv of " n) [true true true]
                  [(with-open [x (la/sv a b)] (small? a x b)) (with-open [x (la/psv s b)] (small? s x b))
                   (with-open [f (la/ptrf s) z (m/copy (gpu/col b 0)) x (la/trsv :lower (:l f) z)] (small? (:l f) x z))])
          (check= (str "l l^T of " n) true
                  (with-open [f (la/ptrf s) p (m/mm (:l f) (gpu/trans (:l f)))] (m/axpy! -1 s p) (< (m/nrm2 p) (* 2e-6 (m/nrm2 s)))))
          ;; what is left of least squares is at right angles to every column
          (check= (str "ls of " n) true
                  (with-open [x (la/ls tall y) r (m/mv tall x)]
                    (m/axpy! -1 y r)
                    (with-open [z (m/mv (gpu/trans tall) r)] (< (m/nrm2 z) (* 1e-5 (m/nrm2 tall) (m/nrm2 y)))))))))
    (with-open [a (gpu/buffer :float [[0 2] [1 0]]) one (gpu/buffer :float [[1 2] [2 4]])]
      (check= "det and tri" [-2.0 [[0.0 1.0] [0.5 0.0]] 0.0] [(la/det a) (v (la/tri a)) (la/det one)])
      (check= "a singular buffer" 'ArithmeticException (first (thrown #(la/sv one [1 2]))))
      (check= "not positive definite" 'ArithmeticException (first (thrown #(la/psv a [1 2]))))
      (check= "a right side that is the only buffer" [3.0 0.5] (with-open [b (gpu/buffer :float [1 3])] (v (la/sv [[0 2] [1 0]] b))))
      (check= "arguments are not changed" [[0.0 2.0] [1.0 0.0]] (gpu/->vec a)))
    ;; what la makes and closes on the way outlives a caller's batch, and kernels
    ;; queued before a solve run before it
    (with-open [a (gpu/buffer :float 40 40) b (gpu/buffer :float 40)]
      (check= "sv in a batch" (vec (repeat 40 2.0))
              (let [x (gpu/batch (m/fill! 4 (gpu/diagonal a)) (m/fill! 8 b) (la/sv a b))] (with-open [x x] (v x)))))
    (with-open [a (gpu/buffer :float [[4 99] [2 5]]) f (la/ptrf a)]
      (check= "ptrf reads the lower half" [[[2.0 0.0] [1.0 2.0]] [[2.0 0.0] [1.0 2.0]]] [(v (:l f)) (:l (la/ptrf [[4 99] [2 5]]))]))
    (with-open [x (gpu/buffer :float 200 500) y (gpu/buffer :float 200 500)]
      (let [mean (fn [x] (/ (m/sum x) 100000)) variance (fn [x] (- (/ (m/dot x x) 100000) (* (mean x) (mean x))))
            close? (fn [a b] (< (Math/abs (- a b)) 0.02))]
        (m/rand-uniform! 7 x)
        (check= "uniform" [true true true] [(close? 0.5 (mean x)) (close? 0.0833 (variance x)) (every? #(and (<= 0.0 %) (< % 1.0)) (gpu/read x))])
        (check= "seeds" [true false] [(= (vec (gpu/read x)) (vec (gpu/read (m/rand-uniform! 7 y)))) (= (vec (gpu/read x)) (vec (gpu/read (m/rand-uniform! 8 y))))])
        (check= "two seeds are unrelated" true (close? 0.25 (/ (m/dot x y) 100000)))
        (check= "neighbours are unrelated" true (close? 0.25 (/ (m/dot (gpu/rows (gpu/reshape x 100000) 0 99999) (gpu/rows (gpu/reshape x 100000) 1 100000)) 100000)))
        (m/rand-normal! -7 1 2 x)
        (check= "normal" [true true] [(close? 1.0 (mean x)) (< (Math/abs (- 4.0 (variance x))) 0.1)])))))

;; the futures' threads would hold the exit for a minute
(shutdown-agents)
(println "gpu-test:" @checks "checks," fuzz-n "random programs" (if device? "" "(no device: nothing was run)"))
(if (zero? @failures) (println "GPU OK") (do (println @failures "gpu-test failure(s)") (System/exit 1)))

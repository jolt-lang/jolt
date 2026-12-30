(ns jolt.gpu.matrix
  "Linear algebra on jolt.gpu's buffers, on plain vectors, and inside a kernel.

      (require '[jolt.gpu :as gpu] '[jolt.gpu.matrix :as m])

      (with-open [a (gpu/buffer :float [[1 2] [3 4]])
                  b (gpu/buffer :float [[0 1] [1 0]])
                  c (m/mm a b)]
        (gpu/->vec c))                            ; [[2.0 1.0] [4.0 3.0]]

      (m/mm [[1 2] [3 4]] [[0 1] [1 0]])          ; [[2 1] [4 3]], no GPU

      (gpu/kernel [^floats [ps n _] ^float t] [i n] ; turn every point by t
        (let [c (Math/cos t) s (Math/sin t)
              [x y] (m/mv [[c (- s)] [s c]] [(aget ps i 0) (aget ps i 1)])]
          (aset ps i 0 x) (aset ps i 1 y)))

  The names and the order of arguments are BLAS's, as Neanderthal has them.
  A function whose name ends in ! writes into its last argument, a :float buffer,
  and answers it; alpha and beta scale what is read, and where there is no beta
  what the last argument held is not read. Inside gpu/batch these collect like
  any kernel. The buffer written cannot be one of the others.

  The rest answer something new. Given only vectors (nested, a row each) they
  compute here and answer vectors or a number; given a buffer they run on the GPU
  and answer a new :float buffer, which is the caller's to close, or a number.
  Buffers and vectors mix: a vector is copied to the device for the call. mm, mv,
  dot, trans, scal, xpy, axpy, sub, mul, sum, asum and nrm2 may also be called in
  a kernel, on its vectors, and are written out in place.

  Shapes that do not fit raise IllegalArgumentException, or do not compile in a
  kernel. The elementwise functions take buffers of any one shape, and views with
  gaps (gpu/col, gpu/trans) of up to three dimensions.

  jolt.gpu.linalg solves systems of equations with these."
  (:require [clojure.walk :as walk]
            [jolt.gpu :as gpu]
            [jolt.native :refer [defnative]]
            [jolt.native.ast :as ast]))

;; --- shapes ----------------------------------------------------------------------

(defn- dims
  "The shape of a buffer or of nested vectors; [] of a number."
  [x]
  (cond (gpu/buffer? x) (gpu/shape x)
        (sequential? x) (let [ds (distinct (map dims x))]
                          (when (next ds)
                            (throw (IllegalArgumentException. "jolt.gpu.matrix: the rows of a matrix must have the same length")))
                          (into [(count x)] (first ds)))
        :else []))

(defn- refuse [what & ds]
  (str what " cannot take " (apply str (interpose " and " (map #(if (= [] %) "a number" (apply str (interpose "x" %))) ds)))))

(defn- fit!
  "Raise unless ok; what is the operation and xs its operands."
  [ok what & xs]
  (when-not ok (throw (IllegalArgumentException. (str "jolt.gpu.matrix: " (apply refuse what (map dims xs)))))))

(defn- on-gpu? [& xs] (some gpu/buffer? xs))

(defn- fresh
  "A new :float buffer of these extents, given to f, which fills it."
  [extents f]
  (let [b (apply gpu/buffer :float extents)]
    (try (f b) b (catch Throwable t (.close ^java.io.Closeable b) (throw t)))))

(defn- each
  "f over the numbers of vectors of one shape."
  [f x & ys]
  (if (sequential? x) (apply mapv (partial each f) x ys) (apply f x ys)))

;; --- in a kernel -------------------------------------------------------------------
;; An expander (jolt.native.ast) takes the operands' types and their names, and
;; answers the form that computes the result, or why there is none.

(defn- tdims
  "The shape of a vector type; nil when its rows differ."
  [t]
  (if (ast/tuple? t)
    (let [ds (map tdims (rest t))]
      (when (and (apply = ds) (first ds)) (into [(count ds)] (first ds))))
    []))

(defn- at [v & path] (reduce (fn [f i] (list 'clojure.core/nth f i)) v path))
(defn- add [xs] (cons 'clojure.core/+ xs))
(defn- times [& xs] (cons 'clojure.core/* xs))
(defn- grid
  "The form of a vector of shape ds whose element at path is (f path)."
  [ds f]
  ((fn go [ds path] (if (seq ds) (mapv #(go (rest ds) (conj path %)) (range (first ds))) (f path))) ds []))
(defn- elements [ds] (reduce (fn [ps n] (for [p ps i (range n)] (conj p i))) [[]] ds))

(defn- expander [what ok? form]
  (fn [types names]
    (let [ds (mapv tdims types)]
      (cond (some nil? ds) "the rows of a matrix must have the same length"
            (not (try (apply ok? ds) (catch ArityException _ false))) (apply refuse what ds)
            :else (form ds names)))))

(defn- elementwise [what f]
  (expander what (fn [x y] (and (seq x) (= x y)))
            (fn [[d] [x y]] (grid d #(list f (apply at x %) (apply at y %))))))
(defn- reducing [what f]
  (expander what (fn [x] (seq x)) (fn [[d] [x]] (add (map #(f (apply at x %)) (elements d))))))

;; --- level 3: matrix by matrix --------------------------------------------------------

(defmacro ^:private tiles
  "The kernel for the cells of c := alpha a b (+ beta c) that fall in whole
  h x w tiles. An iteration computes a tile, whose rows share what they read of b
  and whose columns what they read of a: h + w reads for h * w products."
  [h w beta?]
  (let [cells (for [r (range h) q (range w)] [r q])
        ;; plain names, which a refused argument is reported by
        [a b c n k m alpha beta ti tj i j p s x y] '[a b c n k m alpha beta ti tj i j p s x y]
        floats (fn [v] (with-meta v {:tag 'floats}))
        nth-nth (fn [v [r q]] (list `nth (list `nth v r) q))]
    `(fn [~alpha ~a ~b ~beta ~c]
       (gpu/kernel [~(floats [a n k]) ~(floats [b k m]) ~(floats [c n m])
                    ~(with-meta alpha {:tag 'float}) ~(with-meta beta {:tag 'float})]
                   [~ti (quot ~n ~h) ~tj (quot ~m ~w)]
         (let [~i (* ~h ~ti) ~j (* ~w ~tj)
               ~s (loop [~p 0 ~s ~(vec (repeat h (vec (repeat w 0.0))))]
                    (if (< ~p ~k)
                      (let [~x ~(mapv (fn [r] `(aget ~a (+ ~i ~r) ~p)) (range h))
                            ~y ~(mapv (fn [q] `(aget ~b ~p (+ ~j ~q))) (range w))]
                        (recur (inc ~p)
                               ~(mapv (fn [r] (mapv (fn [q] `(+ ~(nth-nth s [r q]) (* (nth ~x ~r) (nth ~y ~q)))) (range w)))
                                      (range h))))
                      ~s))]
           ~@(for [[r q :as cell] cells]
               `(aset ~c (+ ~i ~r) (+ ~j ~q)
                      ~(if beta?
                         `(+ (* ~beta (aget ~c (+ ~i ~r) (+ ~j ~q))) (* ~alpha ~(nth-nth s cell)))
                         `(* ~alpha ~(nth-nth s cell))))))))))

;; 4 by 4 keeps 16 sums and 8 factors in registers. On an M1 Max matrices of 2048
;; take 22 ms so, 57 a cell at a time and 129 by 8 by 8. bench/gpu_mm.clj times
;; these and other sizes
(def ^:private tile 4)
(def ^:private tiles-over (tiles 4 4 false))
(def ^:private tiles-onto (tiles 4 4 true))
(def ^:private cells-over (tiles 1 1 false))
(def ^:private cells-onto (tiles 1 1 true))

(defn- with-buffers
  "f of xs with the vectors among them made buffers, which are closed after it: a
  batch keeps their memory until its kernels are done."
  [xs f]
  (let [made (volatile! [])]
    (try (apply f (mapv #(if (gpu/buffer? %) % (let [b (gpu/buffer :float %)] (vswap! made conj b) b)) xs))
         (finally (run! (fn [b] (.close ^java.io.Closeable b)) @made)))))

(defn mm!
  "c := alpha a b + beta c, the matrix product; alpha is 1 and beta 0 if left out."
  ([a b c] (mm! 1.0 a b 0.0 c))
  ([alpha a b c] (mm! alpha a b 0.0 c))
  ([alpha a b beta c]
   (let [[n k :as da] (dims a) [k' m :as db] (dims b)]
     (fit! (and (= 2 (count da) (count db)) (= k k') (= [n m] (dims c))) "mm!" a b c)
     (when-not (gpu/buffer? c) (throw (IllegalArgumentException. "jolt.gpu.matrix: mm! writes c, so it must be a buffer")))
     (with-buffers [a b]
       (fn [a b]
         (let [cells (if (zero? beta) cells-over cells-onto)
               n' (* tile (quot n tile)) m' (* tile (quot m tile))
               part (fn [i j h w]
                      (when (and (pos? h) (pos? w))
                        (cells alpha (gpu/rows a i (+ i h)) (gpu/submatrix b 0 j k w) beta (gpu/submatrix c i j h w))))]
           (if (or (zero? n') (zero? m'))
             (cells alpha a b beta c)
             (gpu/batch
              ((if (zero? beta) tiles-over tiles-onto) alpha a b beta c)
              ;; the columns right of the tiles, then the rows below them
              (part 0 m' n' (- m m'))
              (part n' 0 (- n n') m))))))
     c)))

(defn mm
  "The matrix product a b, or of more from the left."
  {:jolt.native/expand
   (expander "mm" (fn [[_ k :as a] [k' _ :as b]] (and (= 2 (count a) (count b)) (= k k')))
             (fn [[[n k] [_ m]] [a b]]
               (grid [n m] (fn [[i j]] (add (for [p (range k)] (times (at a i p) (at b p j))))))))}
  ([a b]
   (let [[n k :as da] (dims a) [k' m :as db] (dims b)]
     (fit! (and (= 2 (count da) (count db)) (= k k')) "mm" a b)
     (if (on-gpu? a b)
       (fresh [n m] #(mm! a b %))
       (let [cols (apply mapv vector b)]
         (mapv (fn [row] (mapv (fn [col] (reduce + (map * row col))) cols)) a)))))
  ([a b c & more]
   ;; the products on the way are closed here
   (first (reduce (fn [[x ours?] y]
                    (let [r (try (mm x y) (finally (when ours? (.close ^java.io.Closeable x))))]
                      [r (gpu/buffer? r)]))
                  [a false] (list* b c more)))))

;; --- level 2: matrix by vector ----------------------------------------------------------

(defn mv!
  "y := alpha a x + beta y, matrix a by vector x; alpha is 1 and beta 0 if left
  out."
  ([a x y] (mv! 1.0 a x 0.0 y))
  ([alpha a x y] (mv! alpha a x 0.0 y))
  ([alpha a x beta y]
   (if (zero? beta)
     (gpu/kernel [^floats [a n k] ^floats [x k] ^floats [y n] ^float alpha] [i n]
       (aset y i (* alpha (loop [p 0 s 0.0] (if (< p k) (recur (inc p) (+ s (* (aget a i p) (aget x p)))) s)))))
     (gpu/kernel [^floats [a n k] ^floats [x k] ^floats [y n] ^float alpha ^float beta] [i n]
       (aset y i (+ (* beta (aget y i))
                    (* alpha (loop [p 0 s 0.0] (if (< p k) (recur (inc p) (+ s (* (aget a i p) (aget x p)))) s)))))))
   y))

(defn mv
  "Matrix a by vector x."
  {:jolt.native/expand
   (expander "mv" (fn [[_ k :as a] x] (and (= 2 (count a)) (= [k] x)))
             (fn [[[n k]] [a x]] (grid [n] (fn [[i]] (add (for [p (range k)] (times (at a i p) (at x p))))))))}
  [a x]
  (let [[n k :as da] (dims a)]
    (fit! (and (= 2 (count da)) (= [k] (dims x))) "mv" a x)
    (if (on-gpu? a x)
      (fresh [n] #(mv! a x %))
      (mapv (fn [row] (reduce + (map * row x))) a))))

(defn rk!
  "a := alpha x y^T + a, x being a's rows' vector and y its columns'."
  ([x y a] (rk! 1.0 x y a))
  ([alpha x y a]
   (gpu/kernel [^float alpha ^floats [x n] ^floats [y m] ^floats [a n m]] [i n j m]
     (aset a i j (+ (aget a i j) (* alpha (aget x i) (aget y j)))))
   a))

;; --- level 1: elementwise -----------------------------------------------------------------

(defn- same-shape!
  "The elementwise kernels run over the elements in order, so shapes that differ
  with the same number of elements are caught here. Scalars (no dimensions)
  are refused too."
  [what & xs]
  (apply fit! (and (every? (comp seq dims) xs) (apply = (map dims xs))) what xs))

(defn- dense? [x] (or (not (gpu/buffer? x)) (gpu/contiguous? x)))
(defn- cube
  "x, of three dimensions at most, with three."
  [x]
  (if (gpu/buffer? x) (gpu/__pad x 3) (nth (iterate vector x) (- 3 (count (dims x))))))

(defmacro ^:private cells!
  "For every cell of bufs, buffers of one shape, set out's to the value of expr,
  in which a buffer's name is its element: [out expr ...]. Runs over the elements
  in order, or, when one is a view with gaps, over three dimensions."
  [scalars bufs sets]
  (let [element (into {} (map (juxt identity #(gensym (name %)))) bufs)
        outs (partition 2 sets)
        read? (set (filter symbol? (tree-seq coll? seq (map second outs))))
        body (fn [idx]
               `(let [~@(mapcat (fn [b] [(element b) `(aget ~b ~@idx)]) (filter read? bufs))]
                  ~@(for [[out expr] outs] `(aset ~out ~@idx ~(walk/postwalk-replace element expr)))))
        [i j k d h w] (map gensym '[i j k d h w])
        floats (fn [v] (with-meta v {:tag 'floats}))]
    `(if (and ~@(map (fn [b] `(dense? ~b)) bufs))
       (gpu/kernel [~@scalars ~@(map floats bufs)] [~i (alength ~(ffirst outs))] ~(body [i]))
       (let [~@(mapcat (fn [b] [b `(cube ~b)]) bufs)]
         (gpu/kernel [~@scalars ~@(map (fn [b] (floats [b d h w])) bufs)] [~i ~d ~j ~h ~k ~w] ~(body [i j k]))))))

(defn copy!
  "y := x."
  [x y]
  (same-shape! "copy!" x y)
  (cells! [] [x y] [y x])
  y)

(defn fill!
  "Every element of x := v."
  [v x]
  (cells! [^float v] [x] [x v])
  x)

(defn swp!
  "Exchange the elements of x and y; answers y."
  [x y]
  (same-shape! "swp!" x y)
  (cells! [] [x y] [x y y x])
  y)

(defn scal!
  "x := alpha x."
  [alpha x]
  (cells! [^float alpha] [x] [x (* alpha x)])
  x)

(defn axpby!
  "y := alpha x + beta y."
  [alpha x beta y]
  (same-shape! "axpby!" x y)
  (cells! [^float alpha ^float beta] [x y] [y (+ (* alpha x) (* beta y))])
  y)

(defn axpy!
  "y := alpha x + y; alpha is 1 if left out."
  ([x y] (axpy! 1.0 x y))
  ([alpha x y]
   (same-shape! "axpy!" x y)
   (cells! [^float alpha] [x y] [y (+ (* alpha x) y)])
   y))

(defn mul!
  "z := x times y, element by element."
  [x y z]
  (same-shape! "mul!" x y z)
  (cells! [] [x y z] [z (* x y)])
  z)

(defn trans!
  "b := the transpose of a."
  [a b]
  (gpu/kernel [^floats [a n m] ^floats [b m n]] [j m i n] (aset b j i (aget a i j)))
  b)

(defn copy
  "A new :float buffer with x's elements and shape."
  [x]
  (fresh (dims x) #(copy! x %)))

(defn scal
  "alpha x."
  {:jolt.native/expand
   (expander "scal" (fn [s x] (and (= [] s) (seq x)))
             (fn [[_ d] [s x]] (grid d #(times s (apply at x %)))))}
  [alpha x]
  (fit! (and (empty? (dims alpha)) (seq (dims x))) "scal" alpha x)
  (if (gpu/buffer? x)
    (fresh (dims x) (fn [y] (cells! [^float alpha] [x y] [y (* alpha x)])))
    (each #(* alpha %) x)))

(defn axpy
  "alpha x + y; alpha is 1 if left out."
  {:jolt.native/expand
   (fn [types names]
     (let [[types names] (if (= 2 (count types)) [(cons :long types) (cons 1 names)] [types names])]
       ((expander "axpy" (fn [s x y] (and (= [] s) (seq x) (= x y)))
                  (fn [[_ d] [s x y]] (grid d #(add [(times s (apply at x %)) (apply at y %)]))))
        types names)))}
  ([x y] (axpy 1 x y))
  ([alpha x y]
   (same-shape! "axpy" x y)
   (if (on-gpu? x y)
     (fresh (dims x) (fn [z] (cells! [^float alpha] [x y z] [z (+ (* alpha x) y)])))
     (each #(+ (* alpha %1) %2) x y))))

(defn xpy
  "x + y."
  {:jolt.native/expand (elementwise "xpy" 'clojure.core/+)}
  [x y]
  (axpy 1 x y))

(defn sub
  "x - y."
  {:jolt.native/expand (elementwise "sub" 'clojure.core/-)}
  [x y]
  (same-shape! "sub" x y)
  (if (on-gpu? x y)
    (axpy -1 y x)
    (each - x y)))

(defn mul
  "x times y, element by element."
  {:jolt.native/expand (elementwise "mul" 'clojure.core/*)}
  [x y]
  (same-shape! "mul" x y)
  (if (on-gpu? x y) (fresh (dims x) #(mul! x y %)) (each * x y)))

(defn trans
  "The transpose of matrix a. Of a buffer it is a view (gpu/trans), which copies
  nothing and need not be closed; trans! writes one out."
  {:jolt.native/expand
   (expander "trans" (fn [a] (= 2 (count a)))
             (fn [[[n m]] [a]] (grid [m n] (fn [[j i]] (at a i j)))))}
  [a]
  (let [[n m :as d] (dims a)]
    (fit! (= 2 (count d)) "trans" a)
    (if (gpu/buffer? a) (gpu/trans a) (mapv (fn [j] (mapv #(nth % j) a)) (range m)))))

;; --- to a number ----------------------------------------------------------------------------
;; float additions happen in another order than on the CPU, as in gpu/fold

(defn- packed
  "f of xs with each view that has gaps copied to a buffer without them, for the
  time of the call."
  [xs f]
  (let [made (volatile! [])]
    (try (apply f (mapv #(if (dense? %) % (let [b (copy %)] (vswap! made conj b) b)) xs))
         (finally (run! (fn [b] (.close ^java.io.Closeable b)) @made)))))

(defn dot
  "The sum of x times y, element by element."
  {:jolt.native/expand
   (expander "dot" (fn [x y] (and (seq x) (= x y)))
             (fn [[d] [x y]] (add (map #(times (apply at x %) (apply at y %)) (elements d)))))}
  [x y]
  (same-shape! "dot" x y)
  (if (on-gpu? x y)
    (packed [x y] (fn [x y] (gpu/fold + [^floats x ^floats y] [i (alength x)] (* (aget x i) (aget y i)))))
    (reduce + (flatten (each * x y)))))

(defn sum
  "The sum of x's elements."
  {:jolt.native/expand (reducing "sum" identity)}
  [x]
  (fit! (seq (dims x)) "sum" x)
  (if (gpu/buffer? x) (packed [x] (fn [x] (gpu/fold + [^floats x] [i (alength x)] (aget x i)))) (reduce + (flatten x))))

(defn asum
  "The sum of the magnitudes of x's elements."
  {:jolt.native/expand (reducing "asum" #(list 'clojure.core/abs %))}
  [x]
  (fit! (seq (dims x)) "asum" x)
  (if (gpu/buffer? x) (packed [x] (fn [x] (gpu/fold + [^floats x] [i (alength x)] (abs (aget x i))))) (reduce + (map abs (flatten x)))))

(defn nrm2
  "The square root of the sum of the squares of x's elements: a vector's length,
  a matrix's Frobenius norm. The squares are 32-bit floats on the GPU, so
  elements past about 1e19 overflow to infinity."
  {:jolt.native/expand
   (let [squares (reducing "nrm2" #(times % %))]
     (fn [types names] (let [f (squares types names)] (if (string? f) f (list 'Math/sqrt f)))))}
  [x]
  (fit! (seq (dims x)) "nrm2" x)
  (Math/sqrt (double (dot x x))))

(defn amax
  "The largest magnitude among x's elements; 0.0 if there are none."
  [x]
  (fit! (seq (dims x)) "amax" x)
  (cond (some zero? (dims x)) 0.0
        (gpu/buffer? x) (packed [x] (fn [x] (gpu/fold max [^floats x] [i (alength x)] (abs (aget x i)))))
        :else (reduce max (map abs (flatten x)))))

(defn iamax
  "The index, counting a matrix row by row, of the first element of x with the
  largest magnitude; nil if there are none, or that is NaN."
  [x]
  (fit! (seq (dims x)) "iamax" x)
  (let [n (reduce * (dims x)) top (amax x)
        k (cond (zero? n) 0
                (gpu/buffer? x) (packed [x] (fn [x] (gpu/fold min [^floats x ^float top] [i (alength x)]
                                                      (if (= (abs (aget x i)) top) i (alength x)))))
                :else (count (take-while #(not (== top (abs %))) (flatten x))))]
    (when (< k n) k)))

;; --- random numbers ---------------------------------------------------------------------------
;; element i of a fill is a function of i and the seed alone, so its iterations
;; share no generator

(defnative ^:private mix
  "Scatter the bits of x, 0 to 2^32 - 1. The multiplier is under 2^31, so the
  product fits a long."
  [x]
  (let [x (bit-and (* (bit-xor x (bit-shift-right x 16)) 0x45d9f3b) 0xffffffff)
        x (bit-and (* (bit-xor x (bit-shift-right x 16)) 0x45d9f3b) 0xffffffff)]
    (bit-xor x (bit-shift-right x 16))))

(defnative ^:private rand24
  "24 random bits for element i of stream k: what a 32-bit float holds exactly."
  [seed k i]
  (let [lo (bit-and seed 0xffffffff) hi (unsigned-bit-shift-right seed 32)
        key (bit-xor (mix (bit-xor lo 0x5bd1e995)) (mix (bit-xor hi (+ k 0x3c6ef372))))]
    (bit-shift-right (mix (bit-xor (mix (bit-xor i key)) (mix (bit-xor key 0x1b873593)))) 8)))

(defn- filled
  "x, once f has filled it, or a buffer to copy to it when x is a view with gaps."
  [x f]
  (if (dense? x)
    (f x)
    (with-open [y (apply gpu/buffer :float (gpu/shape x))] (f y) (copy! y x)))
  x)

(defn rand-uniform!
  "Fill x with random numbers from lower (0 if left out) up to upper (1), which a
  range that does not start at 0 can round up to. The same seed, a long, gives the
  same numbers. For simulations, not for secrets."
  ([seed x] (rand-uniform! seed 0.0 1.0 x))
  ([seed lower upper x]
   (filled x (fn [x]
               (gpu/kernel [^long seed ^float lower ^float upper ^floats x] [i (alength x)]
                 (aset x i (+ lower (* (- upper lower) (/ (double (rand24 seed 0 i)) 16777216.0)))))))))

(defn rand-normal!
  "Fill x with normally distributed random numbers, of mean mu (0 if left out) and
  standard deviation sigma (1). The same seed gives the same numbers."
  ([seed x] (rand-normal! seed 0.0 1.0 x))
  ([seed mu sigma x]
   (filled x (fn [x]
               (gpu/kernel [^long seed ^float mu ^float sigma ^floats x] [i (alength x)]
                 ;; Box and Muller's: the radius from a number above 0, the angle from another
                 (let [r (Math/sqrt (* -2.0 (Math/log (/ (double (inc (rand24 seed 1 i))) 16777216.0))))
                       t (* 6.283185307179586 (/ (double (rand24 seed 2 i)) 16777216.0))]
                   (aset x i (+ mu (* sigma (* r (Math/cos t)))))))))))

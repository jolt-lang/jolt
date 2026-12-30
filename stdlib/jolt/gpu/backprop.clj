(ns jolt.gpu.backprop
  "Backward kernels and matching CPU functions for building gradients by hand on
  jolt.gpu buffers or plain nested vectors.

      (require '[jolt.gpu :as gpu] '[jolt.gpu.backprop :as bp])

      ;; CPU, on nested vectors (a row, or rows):
      (bp/rmsnorm-forward [[1 2] [3 4]] [1 1])        ; => [y rinv]

      ;; GPU, on buffers — the ! variants write into their output buffers:
      (with-open [x (gpu/buffer :float [[1 2] [3 4]])
                  g (gpu/buffer :float [1 1])
                  y (gpu/buffer :float 2 2)
                  rinv (gpu/buffer :float 2)]
        (bp/rmsnorm-forward! x g y rinv)
        (gpu/->vec y))

  Provides RMSNorm forward and backward (rmsnorm-forward, rmsnorm-forward!,
  rmsnorm-backward, rmsnorm-backward!), matrix-multiply gradients
  (matmul-grad, matmul-grad-a!, matmul-grad-b!), mean squared error gradient
  (sq-loss-grad, sq-loss-grad!), and the SGD parameter update (sgd, sgd-step!).
  Forward matmul, transpose, and general elementwise ops live in jolt.gpu.matrix.

  Conventions follow jolt.gpu.matrix:
  - Pure functions (no trailing !) compute on the CPU when given only plain
    vectors, in doubles (matmul-grad keeps whole numbers whole, as m/mm does);
    when any argument is a GPU buffer they run on the GPU in 32-bit floats and
    return fresh :float buffers (or pairs of them) that the caller closes.
    Buffers and vectors mix freely.
  - Functions ending in ! write into their :float output buffer arguments and
    make no persistent allocations, so prefer them inside loops and gpu/batch.
    Read-only inputs may be buffers, views, or plain vectors. rmsnorm-forward!
    answers y, rmsnorm-backward! answers dg, matmul-grad-a!/b! answer dA/dB,
    sq-loss-grad! answers dy, and sgd-step! answers p.
  - Shapes that do not fit raise IllegalArgumentException. Output buffers cannot
    share memory with inputs read by the same kernel."
  (:require [jolt.gpu :as gpu]
            [jolt.gpu.matrix :as m]
            [jolt.gpu.operand :as operand :refer [cells! each fresh on-gpu? with-buffers]]))

;; --- helpers ---------------------------------------------------------------------------

(defn- dims [x] (operand/dims "jolt.gpu.backprop" x))
(defn- fit! [ok what & xs] (apply operand/fit! "jolt.gpu.backprop" ok what xs))
(defn- writable! [what nm x] (operand/writable! "jolt.gpu.backprop" what nm x))

(defn- check-eps!
  "Raise IllegalArgumentException unless eps is a finite non-negative number."
  [what eps]
  (when-not (and (number? eps) (<= 0.0 (double eps) Double/MAX_VALUE))
    (throw (IllegalArgumentException.
             (str "jolt.gpu.backprop: " what " expects a finite non-negative eps, got " (pr-str eps))))))

(defn- check-lr! [what lr]
  (when-not (number? lr)
    (throw (IllegalArgumentException.
             (str "jolt.gpu.backprop: " what " expects a numeric lr, got " (pr-str lr))))))

(defn- fresh-pair
  "Two new :float buffers of shapes e1 and e2, given to f, which fills them."
  [e1 e2 f]
  (let [b2 (volatile! nil)
        b1 (fresh e1 (fn [b1] (vreset! b2 (fresh e2 (fn [b2] (f b1 b2))))))]
    [b1 @b2]))

;; --- CPU row math (doubles) ------------------------------------------------------------

(defn- rmsnorm-row
  "One row: y = x*g/rms(x), answering [y rinv] with rinv = 1/sqrt(mean(x^2)+eps)."
  [x g eps]
  (let [ms (reduce + 0.0 (mapv (fn [xi] (let [d (double xi)] (* d d))) x))
        rinv (/ 1.0 (Math/sqrt (+ (/ ms (double (count x))) (double eps))))]
    [(mapv (fn [xi gi] (* (double xi) (double gi) rinv)) x g) rinv]))

(defn- rmsnorm-row-backward
  "One row: [dx dg] from dy, x, g and cached rinv.
  dg[j] = dy[j]*x[j]*rinv; dx[j] = rinv*g[j]*dy[j] - x[j]*rinv^3*mean(g*dy*x)."
  [x g dy rinv]
  (let [r (double rinv)
        r3 (* r r r)
        dg (mapv (fn [xi dyi] (* (double dyi) (double xi) r)) x dy)
        gdyx (reduce + 0.0 (mapv (fn [xi gi dyi] (* (double gi) (double dyi) (double xi))) x g dy))
        c (* r3 (/ gdyx (double (count x))))
        dx (mapv (fn [xi gi dyi] (- (* r (double gi) (double dyi)) (* (double xi) c))) x g dy)]
    [dx dg]))

;; --- RMSNorm ---------------------------------------------------------------------------

(defn- rmsnorm-forward-2d! [x g y rinv eps]
  (let [inv-m (/ 1.0 (double (second (gpu/shape x))))]
    (gpu/kernel [^floats [x n m] ^floats [g m] ^floats [rinv n] ^floats [y n m]
                 ^float eps ^float inv-m] [i n]
      (let [ss (loop [p 0 s 0.0]
                 (if (< p m)
                   (recur (inc p) (+ s (* (aget x i p) (aget x i p))))
                   s))
            ri (/ 1.0 (Math/sqrt (+ (* ss inv-m) eps)))]
        (aset rinv i ri)
        (loop [p 0]
          (when (< p m)
            (aset y i p (* (aget x i p) (aget g p) ri))
            (recur (inc p))))))))

(defn rmsnorm-forward!
  "y := x*g/rms(x) row by row, caching rinv := 1/rms(x) per row for
  rmsnorm-backward!. Accepts 2D x and y of shape [n m] with g [m] and rinv [n],
  or 1D x and y of shape [m] with g [m] and rinv [1] (m > 0). y and rinv must
  be :float buffers; x and g may be buffers, views, or vectors. The squares are
  32-bit floats, so in a row with elements past about 1e19 they overflow, and its
  y and rinv are 0. Answers y."
  ([x g y rinv] (rmsnorm-forward! x g y rinv 1e-6))
  ([x g y rinv eps]
   (check-eps! "rmsnorm-forward!" eps)
   (let [dx (dims x)
         rank (count dx)
         ok? (case rank
               2 (let [[n m] dx]
                   (and (pos? m) (= [m] (dims g)) (= [n m] (dims y)) (= [n] (dims rinv))))
               1 (let [[m] dx]
                   (and (pos? m) (= [m] (dims g)) (= [m] (dims y)) (= [1] (dims rinv))))
               false)]
     (fit! ok? "rmsnorm-forward!" x g y rinv)
     (writable! "rmsnorm-forward!" "y" y)
     (writable! "rmsnorm-forward!" "rinv" rinv)
     (with-buffers [x g]
       (fn [xb gb]
         (if (= 1 rank)
           (rmsnorm-forward-2d! (gpu/__pad xb 2) gb (gpu/__pad y 2) rinv eps)
           (rmsnorm-forward-2d! xb gb y rinv eps))))
     y)))

(defn- rmsnorm-backward-2d! [x g dy rinv dx dg]
  (let [[n m] (gpu/shape x)
        inv-m (/ 1.0 (double m))]
    (with-open [cbuf (gpu/buffer :float n)]
      (gpu/batch
        ;; cbuf[i] = rinv^3 * mean_j(g * dy * x)
        (gpu/kernel [^floats [x n m] ^floats [g m] ^floats [dy n m] ^floats [rinv n]
                     ^floats [cbuf n] ^float inv-m] [i n]
          (let [ri (aget rinv i)
                sm (loop [p 0 acc 0.0]
                     (if (< p m)
                       (recur (inc p) (+ acc (* (aget g p) (aget dy i p) (aget x i p))))
                       acc))]
            ;; in this order: 1/rms cubed is infinite, as a float, for a row near 1e-13
            (aset cbuf i (* ri sm inv-m ri ri))))
        ;; dx[i][j] = rinv * g * dy - x * cbuf
        (gpu/kernel [^floats [x n m] ^floats [g m] ^floats [dy n m] ^floats [rinv n]
                     ^floats [cbuf n] ^floats [dx n m]] [i n j m]
          (aset dx i j (- (* (aget rinv i) (aget g j) (aget dy i j))
                          (* (aget x i j) (aget cbuf i)))))
        ;; dg[j] = sum_i(rinv * dy * x)
        (gpu/kernel [^floats [x n m] ^floats [dy n m] ^floats [rinv n] ^floats [dg m]] [j m]
          (aset dg j (loop [p 0 s 0.0]
                       (if (< p n)
                         (recur (inc p) (+ s (* (aget rinv p) (aget dy p j) (aget x p j))))
                         s))))))))

(defn rmsnorm-backward!
  "dx := gradient through RMSNorm w.r.t. input x, dg := gradient into gain g,
  from dy and forward's x, g, and cached rinv. Accepts 2D x/dy/dx [n m] with
  g/dg [m] and rinv [n], or 1D x/dy/dx [m] with g/dg [m] and rinv [1] (m > 0).
  The optional eps argument is accepted for symmetry with rmsnorm-forward! and
  ignored because eps is already carried in rinv. dx and dg must be :float
  buffers that share no memory. Answers dg."
  ([x g dy rinv dx dg] (rmsnorm-backward! x g dy rinv dx dg 1e-6))
  ([x g dy rinv dx dg _eps]
   (let [dx-s (dims x)
         rank (count dx-s)
         ok? (case rank
               2 (let [[n m] dx-s]
                   (and (pos? m)
                        (= [m] (dims g) (dims dg))
                        (= [n m] (dims dy) (dims dx))
                        (= [n] (dims rinv))))
               1 (let [[m] dx-s]
                   (and (pos? m)
                        (= [m] (dims g) (dims dg) (dims dy) (dims dx))
                        (= [1] (dims rinv))))
               false)]
     (fit! ok? "rmsnorm-backward!" x g dy rinv dx dg)
     (writable! "rmsnorm-backward!" "dx" dx)
     (writable! "rmsnorm-backward!" "dg" dg)
     ;; no one kernel writes both, so the check of a dispatch does not see this
     (when (gpu/__overlap? dx dg)
       (throw (IllegalArgumentException.
                "jolt.gpu.backprop: rmsnorm-backward! writes dx and dg, so they cannot share memory")))
     (with-buffers [x g dy rinv]
       (fn [xb gb dyb rinvb]
         (if (= 1 rank)
           (rmsnorm-backward-2d! (gpu/__pad xb 2) gb (gpu/__pad dyb 2) rinvb (gpu/__pad dx 2) dg)
           (rmsnorm-backward-2d! xb gb dyb rinvb dx dg))))
     dg)))

(defn rmsnorm-forward
  "y = x*g/rms(x) row by row, answering [y rinv]. Accepts a 1D row [m] or 2D
  matrix [n m] with gain g [m] (m > 0). Plain vectors compute on the CPU
  (returning scalar rinv for 1D, vector rinv for 2D); when either argument is a
  GPU buffer this runs on the GPU and returns fresh :float buffers [y rinv]
  (rinv shaped [1] for 1D, [n] for 2D) that the caller closes."
  ([x g] (rmsnorm-forward x g 1e-6))
  ([x g eps]
   (check-eps! "rmsnorm-forward" eps)
   (let [dx (dims x)
         rank (count dx)
         m (peek dx)]
     (fit! (and (or (= 1 rank) (= 2 rank)) (pos? m) (= [m] (dims g)))
           "rmsnorm-forward" x g)
     (if (on-gpu? x g)
       (let [rshape (if (= 1 rank) [1] [(first dx)])]
         (fresh-pair dx rshape (fn [y rinv] (rmsnorm-forward! x g y rinv eps))))
       (if (= 1 rank)
         (rmsnorm-row x g eps)
         (let [per-row (mapv (fn [row] (rmsnorm-row row g eps)) x)]
           [(mapv first per-row) (mapv second per-row)]))))))

(defn rmsnorm-backward
  "Answers [dx dg], the gradients through RMSNorm w.r.t. input x and gain g,
  from dy and forward's x, g, and cached rinv. Accepts 2D x/dy [n m] with g [m]
  and rinv [n], or 1D x/dy [m] with g [m] and rinv as either a number or a
  1-element vector/buffer. Plain inputs compute on the CPU; when any argument
  is a GPU buffer this runs on the GPU and returns fresh :float buffers [dx dg]
  that the caller closes. Optional eps is accepted for symmetry and ignored."
  ([x g dy rinv] (rmsnorm-backward x g dy rinv 1e-6))
  ([x g dy rinv _eps]
   (let [dx-s (dims x)
         rank (count dx-s)
         dr (dims rinv)
         ok? (case rank
               2 (let [[n m] dx-s]
                   (and (pos? m) (= [m] (dims g)) (= [n m] (dims dy)) (= [n] dr)))
               1 (let [[m] dx-s]
                   (and (pos? m) (= [m] (dims g) (dims dy))
                        (or (number? rinv) (= [1] dr))))
               false)]
     (fit! ok? "rmsnorm-backward" x g dy rinv)
     (if (on-gpu? x g dy rinv)
       (let [m (peek dx-s)
             rinv-arg (if (and (= 1 rank) (number? rinv)) [rinv] rinv)]
         (fresh-pair dx-s [m]
                     (fn [dx dg] (rmsnorm-backward! x g dy rinv-arg dx dg))))
       (if (= 1 rank)
         (rmsnorm-row-backward x g dy (if (number? rinv) rinv (first rinv)))
         (let [per-row (mapv (fn [xi dyi ri] (rmsnorm-row-backward xi g dyi ri)) x dy rinv)
               dg (reduce (fn [acc v] (mapv + acc v))
                          (vec (repeat (count g) 0.0))
                          (mapv second per-row))]
           [(mapv first per-row) dg]))))))

;; --- matmul gradients ------------------------------------------------------------------

(defn matmul-grad-a!
  "dA := dC*B^T in place, the gradient w.r.t. A for C = A*B.
  dC is [n m], b is [k m], and dA is an [n k] :float buffer. Answers dA."
  [dC b dA]
  (let [[n m :as dc-d] (dims dC)
        [k m' :as b-d] (dims b)]
    (fit! (and (= 2 (count dc-d) (count b-d)) (= m m') (= [n k] (dims dA)))
          "matmul-grad-a!" dC b dA)
    (writable! "matmul-grad-a!" "dA" dA)
    ;; a buffer first: nested vectors with no columns have no transpose
    (with-buffers [b] (fn [b] (m/mm! dC (gpu/trans b) dA)))))

(defn matmul-grad-b!
  "dB := A^T*dC in place, the gradient w.r.t. B for C = A*B.
  a is [n k], dC is [n m], and dB is a [k m] :float buffer. Answers dB."
  [a dC dB]
  (let [[n k :as a-d] (dims a)
        [n' m :as dc-d] (dims dC)]
    (fit! (and (= 2 (count a-d) (count dc-d)) (= n n') (= [k m] (dims dB)))
          "matmul-grad-b!" a dC dB)
    (writable! "matmul-grad-b!" "dB" dB)
    (with-buffers [a] (fn [a] (m/mm! (gpu/trans a) dC dB)))))

(defn matmul-grad
  "[dA dB] for C = A*B given dC: dA = dC*B^T, dB = A^T*dC.
  Plain nested vectors compute on the CPU; when any argument is a GPU buffer
  this runs on the GPU in one batch and returns fresh :float buffers [dA dB]
  that the caller closes."
  [a b dC]
  (let [[n k :as a-d] (dims a)
        [k' m :as b-d] (dims b)]
    (fit! (and (= 2 (count a-d) (count b-d)) (= k k') (= [n m] (dims dC)))
          "matmul-grad" a b dC)
    (if (on-gpu? a b dC)
      (fresh-pair [n k] [k m]
                  (fn [dA dB]
                    (gpu/batch
                      (matmul-grad-a! dC b dA)
                      (matmul-grad-b! a dC dB))))
      ;; nested vectors with no columns have no transpose
      [(if (zero? m) (vec (repeat n (vec (repeat k 0.0)))) (m/mm dC (m/trans b)))
       (m/mm (m/trans a) dC)])))

;; --- loss gradient and SGD step --------------------------------------------------------

(defn sq-loss-grad!
  "dy := 2*(y - t)/N in place, the gradient of mean((y - t)^2) w.r.t. y where N
  is the total number of elements. Works for any non-empty shape (and views
  with gaps of up to three dimensions). dy must be a :float buffer. Answers dy."
  [y t dy]
  (let [ds (dims y)]
    (fit! (and (seq ds) (= ds (dims t) (dims dy)) (every? pos? ds))
          "sq-loss-grad!" y t dy)
    (writable! "sq-loss-grad!" "dy" dy)
    (let [scale (/ 2.0 (double (reduce * ds)))]
      (with-buffers [y t]
        (fn [y t] (cells! [^float scale] [y t dy] [dy (* scale (- y t))]))))
    dy))

(defn sq-loss-grad
  "Gradient of mean((y - t)^2) w.r.t. y: 2*(y - t)/N where N is the total
  number of elements. Works on nested vectors or GPU buffers of any non-empty
  shape; when either argument is a buffer this runs on the GPU and returns a
  fresh :float buffer that the caller closes."
  [y t]
  (let [ds (dims y)]
    (fit! (and (seq ds) (= ds (dims t)) (every? pos? ds))
          "sq-loss-grad" y t)
    (if (on-gpu? y t)
      (fresh ds (fn [dy] (sq-loss-grad! y t dy)))
      (let [scale (/ 2.0 (double (reduce * ds)))]
        (each (fn [yi ti] (* scale (- (double yi) (double ti)))) y t)))))

(defn sgd-step!
  "p := p - lr*g in place, one gradient step on the parameters. Works for any
  shape (and views with gaps of up to three dimensions). p must be a :float
  buffer; g may be a buffer, view, or vector. Answers p."
  [p g lr]
  (check-lr! "sgd-step!" lr)
  (let [dp (dims p)]
    (fit! (and (seq dp) (= dp (dims g))) "sgd-step!" p g)
    (writable! "sgd-step!" "p" p)
    (with-buffers [g]
      (fn [gb] (m/axpby! (- (double lr)) gb 1.0 p)))
    p))

(defn sgd
  "p - lr*g for nested vectors or GPU buffers of any shape. Plain vectors
  compute on the CPU; when either p or g is a GPU buffer this runs on the GPU
  and returns a fresh :float buffer that the caller closes."
  [p g lr]
  (check-lr! "sgd" lr)
  (let [dp (dims p)]
    (fit! (and (seq dp) (= dp (dims g))) "sgd" p g)
    (let [step (fn [p g] (m/axpy (- (double lr)) g p))]
      (if (on-gpu? p g) (with-buffers [p g] step) (step p g)))))

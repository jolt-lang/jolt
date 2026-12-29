(ns jolt.gpu.backprop
  "Hand-written backward kernels for jolt-native finetuning. jolt has no
  autograd and jolt.gpu is forward-only, so gradients are written by hand, op
  by op — the pattern holon's GLA backward established, with jolt.gpu.matrix's
  BLAS names and conventions:

      (require '[jolt.gpu :as gpu] '[jolt.gpu.matrix :as m] '[jolt.gpu.backprop :as bp])

      ;; CPU, on nested vectors (a row, or rows):
      (bp/rmsnorm-forward [[1 2] [3 4]] [1 1])        ; => [y rinv]

      ;; GPU, on buffers — the ! variants write into their buffer arguments:
      (with-open [x (gpu/buffer :float [[1 2] [3 4]])
                  g (gpu/buffer :float [1 1])
                  y (gpu/buffer :float 2 2)
                  rinv (gpu/buffer :float 2)]
        (bp/rmsnorm-forward! x g y rinv)
        (gpu/->vec y))                                ; => [[...y...]]

   What a transformer block's backward decomposes into: matmul gradients
   (matmul-grad, matmul-grad-a!, matmul-grad-b!), RMSNorm forward and backward
   (rmsnorm-forward!, rmsnorm-backward!), the squared-error loss gradient
   (sq-loss-grad!), and the SGD parameter step (sgd-step!). Matrix multiply,
   transpose and the elementwise steps are jolt.gpu.matrix's own (mm, trans,
   axpby!); this namespace adds only what backprop needs on top of them. The
   model-specific kernels — GDN linear attention, a MoE router, SwiGLU —
   decompose into these the way holon's GLA backward decomposes into its own;
   jolt.finetune.qwen4-native finetunes a whole tiny model with them, and
   carries the blueprint for qwen4-35b-a3b.

   Conventions are jolt.gpu.matrix's: a name ending in ! writes into its buffer
   arguments and answers the last; the rest answer something new. Pure variants
   take nested vectors (a row, or rows of them) and compute here; where a pure
   variant also takes a buffer it runs on the GPU and answers fresh buffers the
   caller closes, as matrix does. ! variants need buffers of the shapes they
   are given: x and y n by m, g m wide, rinv n long. Shape extents that do not
   fit fail as a kernel's out-of-bounds cells do." 
  (:require [jolt.gpu :as gpu]
            [jolt.gpu.matrix :as m]))

;; --- the row math, on nested vectors (the CPU model the kernels are checked against)

(defn- rmsnorm-row
  "One row: y = x·g/rms(x), answering [y rinv] with rinv = 1/sqrt(mean(x²)+eps)
   the cache rmsnorm-row-backward needs."
  ([x g] (rmsnorm-row x g 1e-6))
  ([x g eps]
   (let [ms (reduce + 0.0 (mapv (fn [xi] (* xi xi)) x))
         rinv (/ 1.0 (Math/sqrt (+ (/ ms (count x)) eps)))]
     [(mapv (fn [xi gi] (* xi gi rinv)) x g) rinv])))

(defn- rmsnorm-row-backward
  "One row: [dx dg] from dy, the row x, the gain g and the cached rinv.
   dg[j] = dy[j]·x[j]·rinv ;  dx[j] = rinv·g[j]·dy[j] - x[j]·rinv³·mean(g·dy·x)."
  [x g dy rinv eps]
  (let [n (count x)
        rinv3 (* rinv rinv rinv)
        dg (mapv (fn [xi dyi] (* dyi xi rinv)) x dy)
        gdyx (reduce + 0.0 (mapv (fn [xi gi dyi] (* gi dyi xi)) x g dy))
        c (* rinv3 (/ gdyx n))
        dx (mapv (fn [xi gi dyi] (- (* rinv gi dyi) (* xi c))) x g dy)]
    [dx dg]))

;; --- RMSNorm ----------------------------------------------------------------------------

(defn rmsnorm-forward!
  "y := x·g/rms(x) row by row, caching rinv := 1/rms(x) per row — the cache
   rmsnorm-backward! needs. x and y are n by m, g is m wide, rinv n long.
   Answers y."
  ([x g y rinv] (rmsnorm-forward! x g y rinv 1e-6))
  ([x g y rinv eps]
   (let [[n m] (gpu/shape x)
         inv-m (/ 1.0 (double m))]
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
             (recur (inc p))))))
     y)))

(defn rmsnorm-backward!
  "dx := the gradient through RMSNorm w.r.t. its input, dg := the gradient into
   its gain, from dy and the forward's x, g and cached rinv. x, dy and dx are
   n by m, g and dg m wide, rinv n long. Answers dg, per the ! convention; dx
   is the caller's buffer either way."
  ([x g dy rinv dx dg] (rmsnorm-backward! x g dy rinv dx dg 1e-6))
  ([x g dy rinv dx dg eps]
   (let [[n m] (gpu/shape x)
         inv-m (/ 1.0 (double m))
         cbuf (gpu/buffer :float n)]
     (try
       ;; cbuf[i] = rinv³·mean_j(g·dy·x), the row scalar dx backs off along
       (gpu/kernel [^floats [x n m] ^floats [g m] ^floats [dy n m] ^floats [rinv n] ^floats [cbuf n]
                    ^float inv-m] [i n]
         (let [ri (aget rinv i)
               sm (loop [p 0 acc 0.0]
                    (if (< p m)
                      (recur (inc p) (+ acc (* (aget g p) (aget dy i p) (aget x i p))))
                      acc))]
           (aset cbuf i (* ri ri ri inv-m sm))))
       ;; dx[i][j] = rinv·g·dy - x·cbuf   (cbuf already carries rinv³·mean(g·dy·x))
       (gpu/kernel [^floats [x n m] ^floats [g m] ^floats [dy n m] ^floats [rinv n] ^floats [cbuf n]
                    ^floats [dx n m]] [i n j m]
         (aset dx i j (- (* (aget rinv i) (aget g j) (aget dy i j))
                         (* (aget x i j) (aget cbuf i)))))
       ;; dg[j] = Σ_i rinv·dy·x, down the columns
       (gpu/kernel [^floats [x n m] ^floats [dy n m] ^floats [rinv n] ^floats [dg m]] [j m]
         (aset dg j (loop [p 0 s 0.0]
                      (if (< p n)
                        (recur (inc p) (+ s (* (aget rinv p) (aget dy p j) (aget x p j))))
                        s))))
       dg
       (finally (.close ^java.io.Closeable cbuf))))))

(defn rmsnorm-forward
  "y = x·g/rms(x) row by row, with the cached rinv: answers [y rinv]. Nested
   vectors (a row, or rows of them) compute here; a buffer x runs on the GPU
   and answers fresh buffers the caller closes."
  ([x g] (rmsnorm-forward x g 1e-6))
  ([x g eps]
   (if (gpu/buffer? x)
     (let [[n m] (gpu/shape x)
           y (gpu/buffer :float n m)
           rinv (gpu/buffer :float n)
           g-buf (if (gpu/buffer? g) g (gpu/buffer :float g))
           own-g? (not (gpu/buffer? g))]
       (try
         (rmsnorm-forward! x g-buf y rinv eps)
         (finally (when own-g? (.close ^java.io.Closeable g-buf))))
       [y rinv])
     (if (number? (first x))
       (rmsnorm-row x g eps)
       (let [per-row (mapv (fn [row] (rmsnorm-row row g eps)) x)]
         [(mapv first per-row) (mapv second per-row)])))))

(defn rmsnorm-backward
  "[dx dg] — the gradient through RMSNorm w.r.t. its input and its gain, from
   dy and the forward's x, g and cached rinv. Nested vectors compute here; a
   buffer x runs on the GPU and answers fresh buffers the caller closes."
  ([x g dy rinv] (rmsnorm-backward x g dy rinv 1e-6))
  ([x g dy rinv eps]
   (if (gpu/buffer? x)
     (let [[n m] (gpu/shape x)
           dx (gpu/buffer :float n m)
           dg (gpu/buffer :float m)
           g-buf (if (gpu/buffer? g) g (gpu/buffer :float g))
           own-g? (not (gpu/buffer? g))]
       (try
         (rmsnorm-backward! x g-buf dy rinv dx dg eps)
         (finally (when own-g? (.close ^java.io.Closeable g-buf))))
       [dx dg])
     (if (number? (first x))
       (rmsnorm-row-backward x g dy rinv eps)
       (let [per-row (mapv (fn [i]
                             (rmsnorm-row-backward (nth x i) g (nth dy i) (nth rinv i) eps))
                           (range (count x)))
             dg (reduce (fn [acc v] (mapv + acc v))
                        (vec (repeat (count g) 0.0))
                        (mapv second per-row))]
         [(mapv first per-row) dg])))))

;; --- matmul gradients ---------------------------------------------------------------------

(defn matmul-grad
  "[dA dB] for C = A·B given dC: dA = dC·Bᵀ, dB = Aᵀ·dC — what a linear
   layer's input and weight see. matrix's duality, composed: nested vectors
   compute here, buffers run on the GPU and answer fresh buffers the caller
   closes."
  [a b dC]
  [(m/mm dC (m/trans b)) (m/mm (m/trans a) dC)])

(defn matmul-grad-a!
  "dA := dC·Bᵀ in place — the gradient a linear layer's input sees. dC is n by
   m, b k by m, dA n by k. Answers dA."
  [dC b dA]
  (let [bt (m/trans b)]
    (try
      (m/mm! dC bt dA)
      (finally (.close ^java.io.Closeable bt)))))

(defn matmul-grad-b!
  "dB := Aᵀ·dC in place — the gradient a linear layer's weight sees. a is n by
   k, dC n by m, dB k by m. Answers dB."
  [a dC dB]
  (let [at (m/trans a)]
    (try
      (m/mm! at dC dB)
      (finally (.close ^java.io.Closeable at)))))

;; --- the loss gradient and the parameter step ----------------------------------------------

(defn sq-loss-grad
  "The gradient of mean((y-t)²) w.r.t. y — 2(y-t)/n — as new nested vectors."
  [y t]
  (let [n (count y)]
    (mapv (fn [yi ti] (* 2.0 (/ (- yi ti) n))) y t)))

(defn sq-loss-grad!
  "dy := 2(y-t)/n in place — the gradient of mean((y-t)²) w.r.t. y. Answers dy."
  [y t dy]
  (let [[n] (gpu/shape y)
        inv-n (/ 1.0 (double n))]
    (gpu/kernel [^floats [y n] ^floats [t n] ^floats [dy n] ^float inv-n] [i n]
      (aset dy i (* 2.0 (- (aget y i) (aget t i)) inv-n)))
    dy))

(defn sgd
  "p - lr·g as new nested vectors, a row at a time — the CPU half of
   sgd-step!. Handles a vector or a matrix of them."
  [p g lr]
  (if (number? (first p))
    (mapv (fn [pi gi] (- pi (* lr gi))) p g)
    (mapv (fn [prow grow] (sgd prow grow lr)) p g)))

(defn sgd-step!
  "p := p - lr·g in place — one gradient step on the parameters. Answers p."
  [p g lr]
  (m/axpby! (- 0.0 lr) g 1.0 p))
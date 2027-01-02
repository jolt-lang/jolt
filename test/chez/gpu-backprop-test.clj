;; jolt.gpu.backprop gate: backward kernels checked against their CPU model,
;; plus finite-difference checks of the gradients themselves, view/batch/error
;; coverage, and an end-to-end training loop on both CPU and GPU. The CPU half
;; always runs; the GPU half skips without a device — GPU_REQUIRE=1 makes the
;; skip fatal. Run: bin/jolt run test/chez/gpu-backprop-test.clj [seed]
(ns gpu-backprop-test
  (:require [jolt.gpu :as gpu]
            [jolt.gpu.matrix :as m]
            [jolt.gpu.operand :as operand]
            [jolt.gpu.backprop :as bp]))

(def seed (parse-long (or (first *command-line-args*) "1")))
(def failures (atom 0))
(defn fail! [& msg] (swap! failures inc) (apply println "FAIL" msg))

(def rng (atom seed))
(defn rnd [n] (mod (bit-shift-right (swap! rng #(mod (+ (* % 1103515245) 12345) 2147483648)) 8) n))
(defn rfloat [] (- (/ (rnd 2000000) 1000000.0) 1.0))
(defn rand-vec [n] (mapv (fn [_] (rfloat)) (range n)))
(defn rand-mat [n w] (mapv (fn [_] (rand-vec w)) (range n)))
(defn rand-cube [d h w] (mapv (fn [_] (rand-mat h w)) (range d)))

(defn approx [a b tol] (< (Math/abs (- (double a) (double b))) tol))
(defn deep-approx? [a b tol]
  (if (number? a)
    (and (number? b) (approx a b tol))
    (let [ca (vec a) cb (vec b)]
      (and (= (count ca) (count cb))
           (loop [i 0 ok true]
             (if (>= i (count ca))
               ok
               (recur (inc i) (and ok (deep-approx? (nth ca i) (nth cb i) tol)))))))))

(defn dot-vec [a b] (reduce + 0.0 (mapv * a b)))
(defn dot-flat [A B] (reduce + 0.0 (mapv (fn [ra rb] (dot-vec ra rb)) A B)))
(defn mse [a b]
  (let [fa (flatten a) fb (flatten b)]
    (/ (reduce + 0.0 (mapv (fn [x y] (let [d (- (double x) (double y))] (* d d))) fa fb))
       (double (count fa)))))

(defn thrown [f]
  (try (f) nil
       (catch Throwable t [(symbol (.getSimpleName (class t))) (.getMessage t)])))

(defn check-throws [label exc f]
  (let [got (thrown f)]
    (when-not (= exc (first got))
      (fail! label "expected" exc "got" got))))

;; central-difference directional derivatives
(defn- dir-vec [L v d eps]
  (/ (- (L (mapv (fn [vi di] (+ vi (* eps di))) v d))
        (L (mapv (fn [vi di] (- vi (* eps di))) v d)))
     (* 2.0 eps)))

(defn- dir-mat [L M D eps]
  (let [pm (mapv (fn [mr dr] (mapv (fn [mm dd] (+ mm (* eps dd))) mr dr)) M D)
        mm (mapv (fn [mr dr] (mapv (fn [mm dd] (- mm (* eps dd))) mr dr)) M D)]
    (/ (- (L pm) (L mm)) (* 2.0 eps))))

;; --- CPU: rmsnorm forward against hand computation -------------------------------------
(let [x [[0.3 -0.7 1.1] [0.5 0.2 -0.4]]
      g [1.0 -0.5 2.0]
      [y rinv] (bp/rmsnorm-forward x g)]
  (doseq [i (range 2)]
    (let [row (nth x i)
          ms (reduce + 0.0 (mapv #(* % %) row))
          ri (/ 1.0 (Math/sqrt (+ (/ ms 3.0) 1e-6)))]
      (when-not (approx ri (nth rinv i) 1e-9)
        (fail! "rmsnorm rinv row" i ri (nth rinv i)))
      (doseq [j (range 3)]
        (when-not (approx (* (nth row j) (nth g j) ri) (get-in y [i j]) 1e-9)
          (fail! "rmsnorm y" i j))))))

(let [[y1 r1] (bp/rmsnorm-forward [1.0 2.0 3.0] [1.0 -0.5 2.0] 1e-2)
      [y2 r2] (bp/rmsnorm-forward [[1.0 2.0 3.0]] [1.0 -0.5 2.0] 1e-2)]
  (when-not (and (deep-approx? y1 (first y2) 1e-12) (approx r1 (first r2) 1e-12))
    (fail! "rmsnorm 1D vs 2D single-row disagree")))

;; --- CPU: rmsnorm backward, finite differences with non-uniform dy ---------------------
(let [x (rand-mat 3 4)
      g (rand-vec 4)
      dy (rand-mat 3 4)
      fd-eps 1e-5
      [_ rinv] (bp/rmsnorm-forward x g 1e-3)
      [dx dg] (bp/rmsnorm-backward x g dy rinv)
      [dx2 dg2] (bp/rmsnorm-backward x g dy rinv 1e-3)
      Lx (fn [xx] (dot-flat dy (first (bp/rmsnorm-forward xx g 1e-3))))
      Lg (fn [gg] (dot-flat dy (first (bp/rmsnorm-forward x gg 1e-3))))
      dX (rand-mat 3 4)
      dG (rand-vec 4)]
  (when-not (and (deep-approx? dx dx2 1e-12) (deep-approx? dg dg2 1e-12))
    (fail! "rmsnorm-backward optional eps arity disagrees"))
  (let [fd (dir-mat Lx x dX fd-eps)
        an (dot-flat dx dX)]
    (when-not (approx fd an 1e-5)
      (fail! "rmsnorm 2D dx finite-difference" fd an)))
  (let [fd (dir-vec Lg g dG fd-eps)
        an (dot-vec dg dG)]
    (when-not (approx fd an 1e-5)
      (fail! "rmsnorm 2D dg finite-difference" fd an))))

;; 1D rmsnorm backward finite differences (with scalar and 1-element rinv)
(let [x (rand-vec 5)
      g (rand-vec 5)
      dy (rand-vec 5)
      fd-eps 1e-5
      [_ rinv] (bp/rmsnorm-forward x g)
      [dx dg] (bp/rmsnorm-backward x g dy rinv)
      [dx-v dg-v] (bp/rmsnorm-backward x g dy [rinv])
      dX (rand-vec 5)
      dG (rand-vec 5)]
  (when-not (and (deep-approx? dx dx-v 1e-12) (deep-approx? dg dg-v 1e-12))
    (fail! "rmsnorm 1D scalar vs 1-vec rinv disagree"))
  (let [fd (dir-vec (fn [xx] (dot-vec dy (first (bp/rmsnorm-forward xx g)))) x dX fd-eps)
        an (dot-vec dx dX)]
    (when-not (approx fd an 1e-5) (fail! "rmsnorm 1D dx finite-difference" fd an)))
  (let [fd (dir-vec (fn [gg] (dot-vec dy (first (bp/rmsnorm-forward x gg)))) g dG fd-eps)
        an (dot-vec dg dG)]
    (when-not (approx fd an 1e-5) (fail! "rmsnorm 1D dg finite-difference" fd an))))

;; --- CPU: matmul-grad, finite differences ----------------------------------------------
(let [A (rand-mat 3 4)
      B (rand-mat 4 2)
      dC (rand-mat 3 2)
      fd-eps 1e-5
      [dA dB] (bp/matmul-grad A B dC)
      dAA (rand-mat 3 4)
      dBB (rand-mat 4 2)]
  (let [fd (dir-mat (fn [aa] (dot-flat dC (m/mm aa B))) A dAA fd-eps)
        an (dot-flat dA dAA)]
    (when-not (approx fd an 1e-5) (fail! "matmul dA finite-difference" fd an)))
  (let [fd (dir-mat (fn [bb] (dot-flat dC (m/mm A bb))) B dBB fd-eps)
        an (dot-flat dB dBB)]
    (when-not (approx fd an 1e-5) (fail! "matmul dB finite-difference" fd an))))

;; a product with no columns has gradients too: nothing flows back into A
(when-not (= [[[0.0 0.0]] [[] []]] (bp/matmul-grad [[1 2]] [[] []] [[]]))
  (fail! "matmul-grad of no columns" (thrown #(bp/matmul-grad [[1 2]] [[] []] [[]]))))

;; --- CPU: sq-loss-grad (1D, 2D, 3D) and sgd --------------------------------------------
(let [y1 (rand-vec 5) t1 (rand-vec 5) d1 (rand-vec 5)
      dy1 (bp/sq-loss-grad y1 t1)
      fd1 (dir-vec (fn [yy] (mse yy t1)) y1 d1 1e-5)]
  (when-not (approx fd1 (dot-vec dy1 d1) 1e-5)
    (fail! "sq-loss-grad 1D finite-difference" fd1 (dot-vec dy1 d1))))

(let [y2 (rand-mat 3 4) t2 (rand-mat 3 4) d2 (rand-mat 3 4)
      dy2 (bp/sq-loss-grad y2 t2)
      fd2 (dir-mat (fn [yy] (mse yy t2)) y2 d2 1e-5)]
  (when-not (approx fd2 (dot-flat dy2 d2) 1e-5)
    (fail! "sq-loss-grad 2D finite-difference" fd2 (dot-flat dy2 d2))))

(let [y3 (rand-cube 2 2 3) t3 (rand-cube 2 2 3)
      dy3 (bp/sq-loss-grad y3 t3)
      expect (mapv (fn [my mt]
                     (mapv (fn [ry rt]
                             (mapv (fn [a b] (* (/ 2.0 12.0) (- a b))) ry rt))
                           my mt))
                   y3 t3)]
  (when-not (deep-approx? dy3 expect 1e-12)
    (fail! "sq-loss-grad 3D")))

(let [p (rand-vec 4) g (rand-vec 4) lr 0.1
      expect (mapv (fn [pi gi] (- pi (* lr gi))) p g)]
  (when-not (deep-approx? (bp/sgd p g lr) expect 1e-12) (fail! "sgd 1D"))
  (when-not (deep-approx? (bp/sgd [[1.0 2.0]] [[0.1 0.1]] 0.5) [[0.95 1.95]] 1e-12) (fail! "sgd 2D"))
  (when-not (deep-approx? (bp/sgd [[[1.0 2.0]]] [[[0.2 0.4]]] 0.5) [[[0.9 1.8]]] 1e-12) (fail! "sgd 3D"))
  (when-not (= [] (bp/sgd [] [] 0.1)) (fail! "sgd empty 1D"))
  (when-not (= [[] []] (bp/sgd [[] []] [[] []] 0.1)) (fail! "sgd empty 2D")))

;; --- CPU: validation and error checks --------------------------------------------------
(check-throws "rmsnorm-forward empty 1D" 'IllegalArgumentException #(bp/rmsnorm-forward [] []))
(check-throws "rmsnorm-forward empty cols" 'IllegalArgumentException #(bp/rmsnorm-forward [[] []] []))
(check-throws "rmsnorm-forward bad g" 'IllegalArgumentException #(bp/rmsnorm-forward [[1 2]] [1]))
(check-throws "rmsnorm-forward 3D" 'IllegalArgumentException #(bp/rmsnorm-forward [[[1 2]]] [1 2]))
(check-throws "rmsnorm-forward ragged" 'IllegalArgumentException #(bp/rmsnorm-forward [[1 2] [3]] [1 2]))
(check-throws "rmsnorm-forward neg eps" 'IllegalArgumentException #(bp/rmsnorm-forward [1 2] [1 1] -1e-6))
(check-throws "rmsnorm-forward NaN eps" 'IllegalArgumentException #(bp/rmsnorm-forward [1 2] [1 1] ##NaN))
(check-throws "rmsnorm-forward Inf eps" 'IllegalArgumentException #(bp/rmsnorm-forward [1 2] [1 1] ##Inf))
(check-throws "rmsnorm-forward nil x" 'IllegalArgumentException #(bp/rmsnorm-forward nil [1]))
(check-throws "rmsnorm-backward bad rinv" 'IllegalArgumentException #(bp/rmsnorm-backward [[1 2] [3 4]] [1 1] [[1 1] [1 1]] [1]))
(check-throws "rmsnorm-backward bad dy" 'IllegalArgumentException #(bp/rmsnorm-backward [1 2] [1 1] [1] 1.0))
(check-throws "matmul-grad bad dims" 'IllegalArgumentException #(bp/matmul-grad [[1 2]] [[1 2]] [[1 2]]))
(check-throws "matmul-grad 1D" 'IllegalArgumentException #(bp/matmul-grad [1 2] [1 2] [1 2]))
(check-throws "matmul-grad bad dC" 'IllegalArgumentException #(bp/matmul-grad [[1 2]] [[1] [2]] [[1 2]]))
(check-throws "sq-loss-grad mismatch" 'IllegalArgumentException #(bp/sq-loss-grad [1 2] [1 2 3]))
(check-throws "sq-loss-grad empty" 'IllegalArgumentException #(bp/sq-loss-grad [] []))
(check-throws "sq-loss-grad empty cols" 'IllegalArgumentException #(bp/sq-loss-grad [[]] [[]]))
(check-throws "sq-loss-grad scalar" 'IllegalArgumentException #(bp/sq-loss-grad 1.0 2.0))
(check-throws "sgd mismatch" 'IllegalArgumentException #(bp/sgd [1 2] [1] 0.1))
(check-throws "sgd bad lr" 'IllegalArgumentException #(bp/sgd [1 2] [1 2] "0.1"))
(check-throws "sgd scalar" 'IllegalArgumentException #(bp/sgd 1.0 2.0 0.1))

;; --- End-to-end tiny training loop (CPU reference, compared against GPU below) ---------
(defn- train-cpu [x target g0 W0 lr steps]
  (loop [step 0 g g0 W W0 losses []]
    (if (= step steps)
      {:g g :W W :losses losses}
      (let [[h rinv] (bp/rmsnorm-forward x g)
            pred (m/mm h W)
            loss (mse pred target)
            dpred (bp/sq-loss-grad pred target)
            [dh dW] (bp/matmul-grad h W dpred)
            [_ dg] (bp/rmsnorm-backward x g dh rinv)]
        (recur (inc step) (bp/sgd g dg lr) (bp/sgd W dW lr) (conj losses loss))))))

(def train-x (rand-mat 5 6))
(def train-t (rand-mat 5 4))
(def train-g0 (rand-vec 6))
(def train-W0 (rand-mat 6 4))
(def cpu-trained (train-cpu train-x train-t train-g0 train-W0 0.2 25))
(when-not (< (peek (:losses cpu-trained)) (* 0.5 (first (:losses cpu-trained))))
  (fail! "CPU training loop did not reduce loss"
         (first (:losses cpu-trained)) "->" (peek (:losses cpu-trained))))

;; --- GPU: kernels, duality, views, batches, errors, and training loop ------------------
(if-not (gpu/available?)
  (do (println "gpu-backprop-test: GPU half skipped (no device)")
      (when (= "1" (System/getenv "GPU_REQUIRE"))
        (println "GPU_REQUIRE=1 and no device")
        (System/exit 1)))
  (let [tol 1e-4
        close! (fn [b] (.close ^java.io.Closeable b))
        x (rand-mat 5 6)
        g (rand-vec 6)
        dy (rand-mat 5 6)
        [yc rc] (bp/rmsnorm-forward x g 1e-3)
        [dx-c dg-c] (bp/rmsnorm-backward x g dy rc)]
    ;; 1. rmsnorm-forward! and rmsnorm-backward! (2D, non-uniform dy, return values, custom eps)
    (with-open [xb (gpu/buffer :float x) gb (gpu/buffer :float g)
                yb (gpu/buffer :float 5 6) rb (gpu/buffer :float 5)
                dxb (gpu/buffer :float 5 6) dgb (gpu/buffer :float 6)
                dyb (gpu/buffer :float dy)]
      (when-not (identical? yb (bp/rmsnorm-forward! xb gb yb rb 1e-3))
        (fail! "rmsnorm-forward! did not return y"))
      (when-not (deep-approx? (gpu/->vec yb) yc tol) (fail! "gpu rmsnorm-forward! y"))
      (when-not (deep-approx? (gpu/read rb) rc tol) (fail! "gpu rmsnorm-forward! rinv"))
      (when-not (identical? dgb (bp/rmsnorm-backward! xb gb dyb rb dxb dgb))
        (fail! "rmsnorm-backward! did not return dg"))
      (when-not (deep-approx? (gpu/->vec dxb) dx-c tol) (fail! "gpu rmsnorm-backward! dx"))
      (when-not (deep-approx? (gpu/read dgb) dg-c tol) (fail! "gpu rmsnorm-backward! dg"))
      ;; mixed vector read-only inputs into ! variants
      (bp/rmsnorm-forward! x g yb rb 1e-3)
      (when-not (deep-approx? (gpu/->vec yb) yc tol) (fail! "gpu rmsnorm-forward! vector inputs"))
      (bp/rmsnorm-backward! x g dy rc dxb dgb 1e-3)
      (when-not (and (deep-approx? (gpu/->vec dxb) dx-c tol)
                     (deep-approx? (gpu/read dgb) dg-c tol))
        (fail! "gpu rmsnorm-backward! vector inputs")))

    ;; 2. 1D rmsnorm-forward!, rmsnorm-backward!, and pure 1D GPU path
    (let [x1 (rand-vec 6) g1 (rand-vec 6) dy1 (rand-vec 6)
          [y1c r1c] (bp/rmsnorm-forward x1 g1)
          [dx1c dg1c] (bp/rmsnorm-backward x1 g1 dy1 r1c)]
      (with-open [xb (gpu/buffer :float x1) gb (gpu/buffer :float g1)
                  yb (gpu/buffer :float 6) rb (gpu/buffer :float 1)
                  dyb (gpu/buffer :float dy1) dxb (gpu/buffer :float 6) dgb (gpu/buffer :float 6)]
        (bp/rmsnorm-forward! xb gb yb rb)
        (when-not (and (deep-approx? (gpu/->vec yb) y1c tol)
                       (approx (first (gpu/read rb)) r1c tol))
          (fail! "gpu 1D rmsnorm-forward!"))
        (bp/rmsnorm-backward! xb gb dyb rb dxb dgb)
        (when-not (and (deep-approx? (gpu/->vec dxb) dx1c tol)
                       (deep-approx? (gpu/->vec dgb) dg1c tol))
          (fail! "gpu 1D rmsnorm-backward!"))
        ;; pure 1D with buffer x -> [y-1d-buf rinv-1-buf], fed into pure rmsnorm-backward
        (let [[y2 r2] (bp/rmsnorm-forward xb g1)]
          (try
            (when-not (and (= [6] (gpu/shape y2)) (= [1] (gpu/shape r2))
                           (deep-approx? (gpu/->vec y2) y1c tol)
                           (approx (first (gpu/read r2)) r1c tol))
              (fail! "gpu 1D pure rmsnorm-forward"))
            (let [[dx2 dg2] (bp/rmsnorm-backward xb g1 dy1 r2)]
              (try
                (when-not (and (= [6] (gpu/shape dx2)) (= [6] (gpu/shape dg2))
                               (deep-approx? (gpu/->vec dx2) dx1c tol)
                               (deep-approx? (gpu/->vec dg2) dg1c tol))
                  (fail! "gpu 1D pure rmsnorm-backward (buffer rinv)"))
                (finally (close! dx2) (close! dg2))))
            ;; also with scalar rinv on GPU path
            (let [[dx3 dg3] (bp/rmsnorm-backward x1 gb dy1 r1c)]
              (try
                (when-not (and (deep-approx? (gpu/->vec dx3) dx1c tol)
                               (deep-approx? (gpu/->vec dg3) dg1c tol))
                  (fail! "gpu 1D pure rmsnorm-backward (scalar rinv, mixed g buffer)"))
                (finally (close! dx3) (close! dg3))))
            (finally (close! y2) (close! r2))))))

    ;; 3. Pure 2D rmsnorm-forward / rmsnorm-backward with mixed buffer/vector args
    (with-open [xb (gpu/buffer :float x) gb (gpu/buffer :float g) dyb (gpu/buffer :float dy)]
      ;; x vector + g buffer (previously crashed by taking CPU path!)
      (let [[y2 r2] (bp/rmsnorm-forward x gb 1e-3)]
        (try
          (when-not (and (gpu/buffer? y2) (gpu/buffer? r2)
                         (deep-approx? (gpu/->vec y2) yc tol)
                         (deep-approx? (gpu/read r2) rc tol))
            (fail! "gpu pure rmsnorm-forward (vector x, buffer g)"))
          (finally (close! y2) (close! r2))))
      ;; only dy is a buffer in rmsnorm-backward
      (let [[dx2 dg2] (bp/rmsnorm-backward x g dyb rc)]
        (try
          (when-not (and (gpu/buffer? dx2) (gpu/buffer? dg2)
                         (deep-approx? (gpu/->vec dx2) dx-c tol)
                         (deep-approx? (gpu/read dg2) dg-c tol))
            (fail! "gpu pure rmsnorm-backward (only dy buffer)"))
          (finally (close! dx2) (close! dg2))))
      ;; x buffer + vector g/dy/rinv
      (let [[dx3 dg3] (bp/rmsnorm-backward xb g dy rc)]
        (try
          (when-not (and (deep-approx? (gpu/->vec dx3) dx-c tol)
                         (deep-approx? (gpu/read dg3) dg-c tol))
            (fail! "gpu pure rmsnorm-backward (only x buffer)"))
          (finally (close! dx3) (close! dg3)))))

    ;; 4. Zero-row 2D rmsnorm on GPU
    (with-open [x0 (gpu/buffer :float 0 4) g0 (gpu/buffer :float [1 2 3 4])
                y0 (gpu/buffer :float 0 4) r0 (gpu/buffer :float 0)
                dy0 (gpu/buffer :float 0 4) dx0 (gpu/buffer :float 0 4)
                dg0 (gpu/buffer :float [9 9 9 9])]
      (bp/rmsnorm-forward! x0 g0 y0 r0)
      (bp/rmsnorm-backward! x0 g0 dy0 r0 dx0 dg0)
      (when-not (deep-approx? (gpu/->vec dg0) [0.0 0.0 0.0 0.0] 1e-6)
        (fail! "gpu zero-row rmsnorm-backward! dg" (gpu/->vec dg0))))

    ;; 5. matmul-grad, matmul-grad-a!, matmul-grad-b! (buffers, vectors, views, tiled sizes)
    (let [A (rand-mat 5 6) B (rand-mat 6 7) dC (rand-mat 5 7)
          [dA-p dB-p] (bp/matmul-grad A B dC)]
      (with-open [Ab (gpu/buffer :float A) Bb (gpu/buffer :float B)
                  dCb (gpu/buffer :float dC)
                  dAb (gpu/buffer :float 5 6) dBb (gpu/buffer :float 6 7)]
        (when-not (identical? dAb (bp/matmul-grad-a! dCb Bb dAb))
          (fail! "matmul-grad-a! did not return dA"))
        (when-not (identical? dBb (bp/matmul-grad-b! Ab dCb dBb))
          (fail! "matmul-grad-b! did not return dB"))
        (when-not (deep-approx? (gpu/->vec dAb) dA-p 1e-3) (fail! "gpu matmul-grad-a!"))
        (when-not (deep-approx? (gpu/->vec dBb) dB-p 1e-3) (fail! "gpu matmul-grad-b!"))
        ;; regression: Clojure vector inputs for b and a (previously crashed calling .close)
        (bp/matmul-grad-a! dCb B dAb)
        (bp/matmul-grad-b! A dCb dBb)
        (when-not (and (deep-approx? (gpu/->vec dAb) dA-p 1e-3)
                       (deep-approx? (gpu/->vec dBb) dB-p 1e-3))
          (fail! "gpu matmul-grad-a!/b! with vector a/b"))
        ;; pure matmul-grad with any single buffer arg returns two GPU buffers
        (doseq [[label args] [["all buffers" [Ab Bb dCb]]
                              ["only A buffer" [Ab B dC]]
                              ["only B buffer" [A Bb dC]]
                              ["only dC buffer" [A B dCb]]]]
          (let [[gA gB] (apply bp/matmul-grad args)]
            (try
              (when-not (and (gpu/buffer? gA) (gpu/buffer? gB)
                             (deep-approx? (gpu/->vec gA) dA-p 1e-3)
                             (deep-approx? (gpu/->vec gB) dB-p 1e-3))
                (fail! "gpu pure matmul-grad" label))
              (finally (when (gpu/buffer? gA) (close! gA))
                       (when (gpu/buffer? gB) (close! gB))))))))

    ;; 5b. empty extents, with the matrix whose transpose has no rows a vector
    (with-open [A (gpu/buffer :float [[1 2]]) dC (gpu/buffer :float 1 0)
                dA (gpu/buffer :float [[9 9]])
                B0 (gpu/buffer :float 0 3) dC3 (gpu/buffer :float 2 3) dB0 (gpu/buffer :float 0 3)]
      (when-not (= [[0.0 0.0]] (gpu/->vec (bp/matmul-grad-a! dC [[] []] dA)))
        (fail! "gpu matmul-grad-a! of no columns"))
      (when-not (= [] (gpu/->vec (bp/matmul-grad-b! [[] []] dC3 dB0)))
        (fail! "gpu matmul-grad-b! of no inner extent"))
      (doseq [[args want] [[[A [[] []] [[]]] [[[0.0 0.0]] [[] []]]]
                           [[[[] []] B0 dC3] [[[] []] []]]]]
        (let [[gA gB] (apply bp/matmul-grad args)]
          (with-open [gA gA gB gB]
            (when-not (= want [(gpu/->vec gA) (gpu/->vec gB)])
              (fail! "gpu matmul-grad with an empty extent" [(gpu/->vec gA) (gpu/->vec gB)]))))))

    ;; 5c. 1/rms cubed is past what a 32-bit float holds, though the gradient is not
    (let [x [1e-13 2e-13 -1e-13] g [1 1 1] dy [1 0.5 2]
          [_ r] (bp/rmsnorm-forward x g 0.0)
          [want-dx want-dg] (bp/rmsnorm-backward x g dy r)]
      (with-open [xb (gpu/buffer :float x)]
        (let [[dx dg] (bp/rmsnorm-backward xb g dy r)]
          (with-open [dx dx dg dg]
            (when-not (and (deep-approx? (mapv #(/ % r) (gpu/->vec dx)) (mapv #(/ % r) want-dx) tol)
                           (deep-approx? (gpu/->vec dg) want-dg tol))
              (fail! "gpu rmsnorm-backward of a tiny row" (gpu/->vec dx) want-dx))))))

    ;; 6. sq-loss-grad! / sq-loss-grad and sgd-step! / sgd across 1D, 2D, 3D + duality
    (let [y1 (rand-vec 5) t1 (rand-vec 5)
          y2 (rand-mat 3 4) t2 (rand-mat 3 4)
          y3 (rand-cube 2 3 2) t3 (rand-cube 2 3 2)
          lr 0.15]
      (doseq [[label yv tv] [["1D" y1 t1] ["2D" y2 t2] ["3D" y3 t3]]]
        (let [want-dy (bp/sq-loss-grad yv tv)
              want-sgd (bp/sgd yv tv lr)]
          (with-open [yb (gpu/buffer :float yv)
                      tb (gpu/buffer :float tv)
                      dyb (apply gpu/buffer :float (gpu/shape yb))
                      pb (m/copy yb)]
            (when-not (identical? dyb (bp/sq-loss-grad! yb tb dyb))
              (fail! "sq-loss-grad! return" label))
            (when-not (deep-approx? (gpu/->vec dyb) want-dy tol)
              (fail! "gpu sq-loss-grad!" label))
            (with-open [dy2 (bp/sq-loss-grad yb tv)
                        dy3 (bp/sq-loss-grad yv tb)]
              (when-not (and (deep-approx? (gpu/->vec dy2) want-dy tol)
                             (deep-approx? (gpu/->vec dy3) want-dy tol))
                (fail! "gpu pure sq-loss-grad mixed" label)))
            (when-not (identical? pb (bp/sgd-step! pb tv lr))
              (fail! "sgd-step! return" label))
            (when-not (deep-approx? (gpu/->vec pb) want-sgd tol)
              (fail! "gpu sgd-step! vector g" label))
            (with-open [s1 (bp/sgd yb tv lr)
                        s2 (bp/sgd yv tb lr)]
              (when-not (and (deep-approx? (gpu/->vec s1) want-sgd tol)
                             (deep-approx? (gpu/->vec s2) want-sgd tol))
                (fail! "gpu pure sgd mixed" label)))))))

    ;; 7. Views with gaps (submatrix, trans, col, row) for inputs and outputs
    (with-open [big-x (gpu/buffer :float (rand-mat 4 5))
                big-dy (gpu/buffer :float (rand-mat 4 5))
                big-y (gpu/buffer :float 4 5)
                big-dx (gpu/buffer :float 4 5)
                big-g (gpu/buffer :float (rand-mat 3 4))
                big-dg (gpu/buffer :float 3 4)
                big-r (gpu/buffer :float 4 2)]
      (m/fill! 7.0 big-y)
      (m/fill! 7.0 big-dx)
      (m/fill! 7.0 big-dg)
      (let [vx (gpu/submatrix big-x 1 1 2 3)
            vdy (gpu/submatrix big-dy 1 1 2 3)
            vy (gpu/submatrix big-y 1 1 2 3)
            vdx (gpu/submatrix big-dx 1 1 2 3)
            vg (gpu/col big-g 2)
            vdg (gpu/col big-dg 1)
            vr (gpu/col (gpu/rows big-r 1 3) 1)
            [yc-v rc-v] (bp/rmsnorm-forward (gpu/->vec vx) (gpu/->vec vg))
            [dxc-v dgc-v] (bp/rmsnorm-backward (gpu/->vec vx) (gpu/->vec vg) (gpu/->vec vdy) rc-v)]
        (bp/rmsnorm-forward! vx vg vy vr)
        (bp/rmsnorm-backward! vx vg vdy vr vdx vdg)
        (when-not (and (deep-approx? (gpu/->vec vy) yc-v tol)
                       (deep-approx? (gpu/->vec vr) rc-v tol)
                       (deep-approx? (gpu/->vec vdx) dxc-v tol)
                       (deep-approx? (gpu/->vec vdg) dgc-v tol))
          (fail! "gpu views rmsnorm"))
        ;; sentinel cells outside views must remain untouched
        (when-not (and (= 7.0 (first (gpu/read (gpu/row big-y 0))))
                       (= 7.0 (first (gpu/read (gpu/row big-dx 0))))
                       (= 7.0 (first (gpu/read (gpu/col big-dg 0)))))
          (fail! "gpu views rmsnorm wrote outside view"))
        ;; sq-loss-grad! and sgd-step! on transposed / submatrix views with gaps
        (let [vt (gpu/trans (gpu/submatrix big-dy 0 0 3 2))
              vy-sub (gpu/submatrix big-x 0 0 2 3)
              vout (gpu/submatrix big-y 0 0 2 3)
              want-loss (bp/sq-loss-grad (gpu/->vec vy-sub) (gpu/->vec vt))]
          (bp/sq-loss-grad! vy-sub vt vout)
          (when-not (deep-approx? (gpu/->vec vout) want-loss tol)
            (fail! "gpu views sq-loss-grad!"))
          (let [before-sgd (gpu/->vec vout)]
            (bp/sgd-step! vout vt 0.25)
            (when-not (deep-approx? (gpu/->vec vout) (bp/sgd before-sgd (gpu/->vec vt) 0.25) tol)
              (fail! "gpu views sgd-step!"))))))

    ;; 8. End-to-end training loop inside gpu/batch matches CPU training loop
    (with-open [xb (gpu/buffer :float train-x)
                tb (gpu/buffer :float train-t)
                gb (gpu/buffer :float train-g0)
                Wb (gpu/buffer :float train-W0)
                hb (gpu/buffer :float 5 6)
                rb (gpu/buffer :float 5)
                predb (gpu/buffer :float 5 4)
                dpredb (gpu/buffer :float 5 4)
                dhb (gpu/buffer :float 5 6)
                dWb (gpu/buffer :float 6 4)
                dxb (gpu/buffer :float 5 6)
                dgb (gpu/buffer :float 6)]
      (dotimes [_ 25]
        (gpu/batch
          (bp/rmsnorm-forward! xb gb hb rb)
          (m/mm! hb Wb predb)
          (bp/sq-loss-grad! predb tb dpredb)
          (bp/matmul-grad-a! dpredb Wb dhb)
          (bp/matmul-grad-b! hb dpredb dWb)
          (bp/rmsnorm-backward! xb gb dhb rb dxb dgb)
          (bp/sgd-step! gb dgb 0.2)
          (bp/sgd-step! Wb dWb 0.2)))
      (when-not (deep-approx? (gpu/->vec gb) (:g cpu-trained) 1e-3)
        (fail! "gpu batched training g diverged from CPU"))
      (when-not (deep-approx? (gpu/->vec Wb) (:W cpu-trained) 1e-3)
        (fail! "gpu batched training W diverged from CPU")))

    ;; 9. GPU error / refusal checks (non-buffer outputs, aliasing, bad shapes, wrong kind)
    (with-open [a (gpu/buffer :float 2 3)
                b (gpu/buffer :float 3 2)
                g3 (gpu/buffer :float 3)
                dg3 (gpu/buffer :float 3)
                r1 (gpu/buffer :float 1)
                r2 (gpu/buffer :float 2)
                o23 (gpu/buffer :float 2 3)
                i23 (gpu/buffer :int 2 3)
                e20 (gpu/buffer :float 2 0)
                e0 (gpu/buffer :float 0)
                v1 (gpu/buffer :float 3)]
      (check-throws "gpu rmsnorm-forward! non-buffer y" 'IllegalArgumentException
                    #(bp/rmsnorm-forward! a g3 [[0 0 0] [0 0 0]] r2))
      (check-throws "gpu rmsnorm-forward! non-buffer rinv" 'IllegalArgumentException
                    #(bp/rmsnorm-forward! a g3 o23 [0 0]))
      (check-throws "gpu rmsnorm-forward! y aliases x" 'IllegalArgumentException
                    #(bp/rmsnorm-forward! a g3 a r2))
      (check-throws "gpu rmsnorm-forward! wrong kind" 'IllegalArgumentException
                    #(bp/rmsnorm-forward! i23 g3 o23 r2))
      (check-throws "gpu rmsnorm-forward! empty cols" 'IllegalArgumentException
                    #(bp/rmsnorm-forward! e20 e0 e20 r2))
      (check-throws "gpu rmsnorm-backward! non-buffer dx" 'IllegalArgumentException
                    #(bp/rmsnorm-backward! a g3 o23 r2 [[0 0 0] [0 0 0]] dg3))
      (check-throws "gpu rmsnorm-backward! dx aliases x" 'IllegalArgumentException
                    #(bp/rmsnorm-backward! a g3 o23 r2 a dg3))
      (check-throws "gpu rmsnorm-backward! dx identical dg" 'IllegalArgumentException
                    #(bp/rmsnorm-backward! v1 v1 v1 r1 g3 g3))
      ;; views of one memory are not identical, and no one kernel writes both
      (check-throws "gpu rmsnorm-backward! dx a view of dg" 'IllegalArgumentException
                    #(bp/rmsnorm-backward! [1 2 3] [1 1 1] [1 2 3] [1] (gpu/rows dg3 0 3) dg3))
      (check-throws "gpu rmsnorm-backward! dg a row of dx" 'IllegalArgumentException
                    #(bp/rmsnorm-backward! [[1 2 3] [4 5 6]] [1 1 1] [[1 0 2] [1 1 1]] [1 1] o23 (gpu/row o23 1)))
      (when-not (every? zero? (concat (gpu/read dg3) (gpu/read o23)))
        (fail! "a refused rmsnorm-backward! wrote to its outputs"))
      ;; columns of one matrix interleave without meeting
      (with-open [both (gpu/buffer :float 3 2)]
        (when-not (= 'none (or (first (thrown #(bp/rmsnorm-backward! v1 g3 [1 2 3] r1 (gpu/col both 0) (gpu/col both 1)))) 'none))
          (fail! "gpu rmsnorm-backward! refused outputs that do not meet")))
      (check-throws "gpu matmul-grad-a! non-buffer dA" 'IllegalArgumentException
                    #(bp/matmul-grad-a! b a [[0 0 0] [0 0 0]]))
      (check-throws "gpu matmul-grad-b! non-buffer dB" 'IllegalArgumentException
                    #(bp/matmul-grad-b! a o23 [[0 0 0] [0 0 0]]))
      (check-throws "gpu sq-loss-grad! non-buffer dy" 'IllegalArgumentException
                    #(bp/sq-loss-grad! a o23 [[0 0 0] [0 0 0]]))
      (check-throws "gpu sq-loss-grad! dy aliases y" 'IllegalArgumentException
                    #(bp/sq-loss-grad! a o23 a))
      (check-throws "gpu sq-loss-grad! empty" 'IllegalArgumentException
                    #(bp/sq-loss-grad! e20 e20 e20))
      (check-throws "gpu sgd-step! non-buffer p" 'IllegalArgumentException
                    #(bp/sgd-step! [[1 2 3] [4 5 6]] a 0.1))
      (check-throws "gpu sgd-step! p aliases g" 'IllegalArgumentException
                    #(bp/sgd-step! a a 0.1)))

    (println "gpu-backprop-test: GPU half ran against the CPU model")))

(check-throws "eps above Float/MAX_VALUE rejected" 'IllegalArgumentException
              #(bp/rmsnorm-forward [1.0 2.0] [1.0 1.0] Double/MAX_VALUE))
(check-throws "infinite lr rejected" 'IllegalArgumentException
              #(bp/sgd [1.0 2.0] [0.1 0.2] ##Inf))
(check-throws "NaN lr rejected" 'IllegalArgumentException
              #(bp/sgd [1.0 2.0] [0.1 0.2] ##NaN))
(check-throws "4D cube rejected" 'IllegalArgumentException
              #(operand/cube [[[[1.0]]]]))

(shutdown-agents)
(if (zero? @failures)
  (println "gpu-backprop OK")
  (do (println @failures "gpu-backprop-test failure(s)")
      (System/exit 1)))

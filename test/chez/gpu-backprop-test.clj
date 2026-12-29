;; jolt.gpu.backprop gate: the backward kernels against the CPU model they were
;; written from, plus finite-difference checks of the gradients themselves
;; (a hand-written backward is only as good as its derivative check). The CPU
;; half always runs; the GPU half skips without a device — GPU_REQUIRE=1 makes
;; the skip fatal. Run: bin/jolt run test/chez/gpu-backprop-test.clj [seed]
(ns gpu-backprop-test
  (:require [jolt.gpu :as gpu]
            [jolt.gpu.matrix :as m]
            [jolt.gpu.backprop :as bp]))

(def seed (parse-long (or (first *command-line-args*) "1")))
(def failures (atom 0))
(defn fail! [& msg] (swap! failures inc) (apply println "FAIL" msg))

(def rng (atom seed))
(defn rnd [n] (mod (bit-shift-right (swap! rng #(mod (+ (* % 1103515245) 12345) 2147483648)) 8) n))
(defn rfloat [] (- (/ (rnd 2000000) 1000000.0) 1.0))
(defn rand-mat [n w] (mapv (fn [_] (mapv (fn [_] (rfloat)) (range w))) (range n)))
(defn rand-vec [n] (mapv (fn [_] (rfloat)) (range n)))
(defn ones-mat [n w] (vec (repeat n (vec (repeat w 1.0)))))

(defn approx [a b tol] (< (Math/abs (- (double a) (double b))) tol))
(defn deep-approx? [a b tol]
  (if (number? a)
    (approx a b tol)
    (let [ca (vec a) cb (vec b)]
      (and (= (count ca) (count cb))
           (loop [i 0 ok true]
             (if (>= i (count ca))
               ok
               (recur (inc i) (and ok (deep-approx? (nth ca i) (nth cb i) tol)))))))))
(defn dot-flat [A B] (reduce + 0.0 (mapv (fn [ra rb] (reduce + 0.0 (mapv * ra rb))) A B)))
(defn dot-vec [a b] (reduce + 0.0 (mapv * a b)))
(defn sum-all [xs] (reduce + 0.0 (mapcat identity xs)))

;; central-difference directional derivatives, zipping the perturbed copy with the base
(defn- dir-vec [L v d eps]
  (/ (- (L (mapv (fn [vi di] (+ vi (* eps di))) v d))
        (L (mapv (fn [vi di] (- vi (* eps di))) v d)))
     (* 2 eps)))

(defn- dir-mat [L M D eps]
  (let [pm (mapv (fn [mr dr] (mapv (fn [mm dd] (+ mm (* eps dd))) mr dr)) M D)
        mm (mapv (fn [mr dr] (mapv (fn [mm dd] (- mm (* eps dd))) mr dr)) M D)]
    (/ (- (L pm) (L mm)) (* 2 eps))))

;; --- CPU: rmsnorm forward against a hand computation -------------------------------
(let [x [[0.3 -0.7 1.1] [0.5 0.2 -0.4]] g [1.0 -0.5 2.0]
      [y rinv] (bp/rmsnorm-forward x g)]
  (doseq [i (range 2)]
    (let [row (nth x i)
          ms (reduce + 0.0 (mapv #(* % %) row))
          ri (/ 1.0 (Math/sqrt (+ (/ ms 3) 1e-6)))]
      (when-not (approx ri (nth rinv i) 1e-9) (fail! "rmsnorm rinv row" i ri (nth rinv i)))
      (doseq [j (range 3)]
        (when-not (approx (* (nth row j) (nth g j) ri) (get-in y [i j]) 1e-9)
          (fail! "rmsnorm y" i j))))))
(when-not (deep-approx? (first (bp/rmsnorm-forward [1.0 2.0 3.0] [1.0 1.0 1.0]))
                        (first (first (bp/rmsnorm-forward [[1.0 2.0 3.0]] [1.0 1.0 1.0]))) 1e-12)
  (fail! "rmsnorm row vs matrix-row disagree"))

;; --- CPU: rmsnorm backward, finite differences through the forward ------------------
(let [x (rand-mat 3 4) g (rand-vec 4) eps 1e-4
      [y rinv] (bp/rmsnorm-forward x g)
      ones (ones-mat 3 4)
      [dx dg] (bp/rmsnorm-backward x g ones rinv)
      Lx (fn [xx] (sum-all (first (bp/rmsnorm-forward xx g))))
      Lg (fn [gg] (sum-all (first (bp/rmsnorm-forward x gg))))
      dA (rand-mat 3 4) dG (rand-vec 4)]
  ;; L = sum of the normalized output; dy is therefore all-ones, matching the check
  (let [fd (dir-mat Lx x dA eps)
        an (dot-flat dx dA)]
    (when-not (approx fd an 1e-5) (fail! "rmsnorm dx finite-difference" fd an)))
  (let [fd (dir-vec Lg g dG eps)
        an (dot-vec (flatten dg) dG)]
    (when-not (approx fd an 1e-5) (fail! "rmsnorm dg finite-difference" fd an))))

;; --- CPU: matmul-grad, finite differences --------------------------------------------
(let [A (rand-mat 3 4) B (rand-mat 4 2) dC (rand-mat 3 2) eps 1e-4
      [dA dB] (bp/matmul-grad A B dC)
      dAA (rand-mat 3 4) dBB (rand-mat 4 2)]
  ;; L(AA) = <dC, AA·B>, so dL/dAA = dC·Bᵀ; check the directional derivative
  (let [fd (dir-mat (fn [aa] (dot-flat dC (m/mm aa B))) A dAA eps)
        an (dot-flat dA dAA)]
    (when-not (approx fd an 1e-5) (fail! "matmul dA finite-difference" fd an)))
  (let [fd (dir-mat (fn [bb] (dot-flat dC (m/mm A bb))) B dBB eps)
        an (dot-flat dB dBB)]
    (when-not (approx fd an 1e-5) (fail! "matmul dB finite-difference" fd an))))

;; --- CPU: sq-loss-grad and sgd ---------------------------------------------------------
(let [y (rand-vec 5) t (rand-vec 5) eps 1e-4
      dy (bp/sq-loss-grad y t)
      d (rand-vec 5)
      L (fn [yy] (/ (reduce + 0.0 (mapv (fn [yi ti] (* (- yi ti) (- yi ti))) yy t)) 5))]
  (let [fd (dir-vec L y d eps)
        an (dot-vec dy d)]
    (when-not (approx fd an 1e-5) (fail! "sq-loss-grad finite-difference" fd an)))
  (let [p (rand-vec 4) g (rand-vec 4) lr 0.1
        expect (mapv (fn [pi gi] (- pi (* lr gi))) p g)]
    (when-not (deep-approx? (bp/sgd p g lr) expect 1e-12) (fail! "sgd"))
    (when-not (deep-approx? (bp/sgd [[1.0 2.0]] [[0.1 0.1]] 0.5) [[0.95 1.95]] 1e-12)
      (fail! "sgd matrix"))))

;; --- GPU: the kernels against the CPU model ----------------------------------------------
(if-not (gpu/available?)
  (do (println "gpu-backprop-test: GPU half skipped (no device)")
      (when (= "1" (System/getenv "GPU_REQUIRE"))
        (println "GPU_REQUIRE=1 and no device") (System/exit 1)))
  (let [tol 1e-4
        x (rand-mat 3 4) g (rand-vec 4)
        [yc rc] (bp/rmsnorm-forward x g)
        ones (ones-mat 3 4)
        [dx-c dg-c] (bp/rmsnorm-backward x g ones rc)]
    ;; rmsnorm forward + backward, buffers through the kernels
    (with-open [x (gpu/buffer :float x) g (gpu/buffer :float g)
                y (gpu/buffer :float 3 4) rinv (gpu/buffer :float 3)
                dx (gpu/buffer :float 3 4) dg (gpu/buffer :float 4)
                dy (gpu/buffer :float ones)]
      (bp/rmsnorm-forward! x g y rinv)
      (when-not (deep-approx? (gpu/->vec y) yc tol) (fail! "gpu rmsnorm-forward! y"))
      (when-not (deep-approx? (gpu/read rinv) rc tol) (fail! "gpu rmsnorm-forward! rinv"))
      (bp/rmsnorm-backward! x g dy rinv dx dg)
      (when-not (deep-approx? (gpu/->vec dx) dx-c tol) (fail! "gpu rmsnorm-backward! dx"))
      (when-not (deep-approx? (gpu/read dg) dg-c tol) (fail! "gpu rmsnorm-backward! dg")))
    ;; pure variants take a buffer x and answer fresh GPU buffers
    (with-open [xb (gpu/buffer :float x)]
      (let [[y2 r2] (bp/rmsnorm-forward xb g)]
        (when-not (deep-approx? (gpu/->vec y2) yc tol) (fail! "gpu rmsnorm-forward (buffer path) y"))
        (when-not (deep-approx? (gpu/read r2) rc tol) (fail! "gpu rmsnorm-forward (buffer path) rinv"))
        (.close ^java.io.Closeable y2) (.close ^java.io.Closeable r2)))
    ;; matmul gradients: kernels in place vs the composed pure path
    (let [A (rand-mat 3 4) B (rand-mat 4 2) dC (rand-mat 3 2)
          [dA-p dB-p] (bp/matmul-grad A B dC)]
      (with-open [A (gpu/buffer :float A) B (gpu/buffer :float B)
                  dC (gpu/buffer :float dC)
                  dA (gpu/buffer :float 3 4) dB (gpu/buffer :float 4 2)]
        (bp/matmul-grad-a! dC B dA)
        (bp/matmul-grad-b! A dC dB)
        (when-not (deep-approx? (gpu/->vec dA) dA-p 1e-3) (fail! "gpu matmul-grad-a!"))
        (when-not (deep-approx? (gpu/->vec dB) dB-p 1e-3) (fail! "gpu matmul-grad-b!"))))
    ;; sq-loss-grad! and sgd-step!
    (let [yv (rand-vec 5) tv (rand-vec 5) dyv (bp/sq-loss-grad yv tv)
          pv (rand-mat 2 3) gv (rand-mat 2 3) lr 0.1]
      (with-open [yb (gpu/buffer :float yv) tb (gpu/buffer :float tv) dyb (gpu/buffer :float 5)
                  pb (gpu/buffer :float pv) gb (gpu/buffer :float gv)]
        (bp/sq-loss-grad! yb tb dyb)
        (when-not (deep-approx? (gpu/read dyb) dyv tol) (fail! "gpu sq-loss-grad!"))
        (bp/sgd-step! pb gb lr)
        (when-not (deep-approx? (gpu/->vec pb) (bp/sgd pv gv lr) tol)
          (fail! "gpu sgd-step!"))))
    (println "gpu-backprop-test: GPU half ran against the CPU model")))

(if (zero? @failures)
  (println "gpu-backprop OK")
  (do (println @failures "gpu-backprop-test failure(s)") (System/exit 1)))
(ns gpu-mm
  "Times jolt.gpu.matrix's product with tiles of several sizes on this machine's
  GPU, which is how the size mm! uses was picked. It needs a GPU and has no JVM
  side, so run.sh leaves it out:

      jolt run bench/gpu_mm.clj          ; matrices of 256 and 512
      jolt run bench/gpu_mm.clj 1024     ; or of the sizes given, multiples of 8"
  (:require [jolt.gpu :as gpu]
            [jolt.gpu.matrix :as m]))

;; tiles is a private macro, so it is called as the function it is
(defmacro tiled [h w] (#'m/tiles &form &env h w false))

(def kernels
  [["1x1" (tiled 1 1)] ["2x2" (tiled 2 2)] ["4x4" (tiled 4 4)] ["4x8" (tiled 4 8)] ["8x4" (tiled 8 4)] ["8x8" (tiled 8 8)]])

(defn ms [f] (let [t (System/nanoTime)] (f) (/ (- (System/nanoTime) t) 1e6)))

(println (:name (gpu/device)))
(doseq [n (or (seq (map parse-long *command-line-args*)) [256 512])]
  (with-open [a (m/rand-uniform! 1 (gpu/buffer :float n n)) b (m/rand-uniform! 2 (gpu/buffer :float n n)) c (gpu/buffer :float n n)]
    (doseq [[size f] (conj kernels ["mm!" (fn [alpha a b _ c] (m/mm! alpha a b c))])]
      ;; the first call compiles, and an idle GPU takes a few to reach its clock
      (f 1.0 a b 0.0 c)
      (println n size (format "%.2f ms" (apply min (repeatedly 20 (fn [] (ms #(f 1.0 a b 0.0 c))))))))))
(shutdown-agents)

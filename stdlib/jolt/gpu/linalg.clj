(ns jolt.gpu.linalg
  "Systems of linear equations, on jolt.gpu's buffers and on plain vectors.

      (require '[jolt.gpu.linalg :as la])

      (la/sv [[2 1] [1 3]] [3 5])                  ; [0.8 1.4], no GPU

      (with-open [x (la/sv a b)] (gpu/read x))     ; a buffer, or b one: on the GPU

  sv solves a x = b for any square a, psv for a symmetric positive definite one,
  in half the work, and ls finds the x that comes nearest when a has more rows
  than columns. To solve with one matrix many times keep its factors, from trf
  (LU, with rows exchanged) or ptrf (Cholesky), and pass them to trs. trsv solves
  with a triangle. det is the determinant and tri the inverse, of a matrix or of
  its factors. The names are LAPACK's, as Neanderthal has them.

  b is a vector, or a matrix with a system in each column, and the answer has its
  shape. None of these changes its arguments. Vectors are computed on here, in
  doubles, and answer vectors. When an argument is a buffer the answer is a new
  :float buffer, the caller's to close, as factors made from a buffer are.

  On the GPU the arithmetic is in 32-bit floats, about seven digits, of which a
  matrix close to singular loses many. The matrix is taken 32 columns at a time:
  the CPU factors those, in doubles, and the GPU brings the rest up to date, so a
  small system gains nothing by it.

  A singular matrix raises ArithmeticException, as does one that ptrf finds not to
  be positive definite. Rounding can hide that a matrix is singular: then the answer
  is large and meaningless, and det is close to 0.0 and not 0.0 itself."
  (:require [jolt.gpu :as gpu]
            [jolt.gpu.matrix :as m]))

;; how many columns the CPU factors at a time
(def ^:private block 32)

(defn- close! [b] (.close ^java.io.Closeable b))

;; perm: row i of l u is row (perm i) of the matrix. sign: 1.0, or -1.0 when that
;; took an odd number of exchanges
(defrecord LU [lu perm sign]
  java.io.Closeable
  (close [_] (when (gpu/buffer? lu) (close! lu)) nil))

(defrecord Cholesky [l]
  java.io.Closeable
  (close [_] (when (gpu/buffer? l) (close! l)) nil))

;; --- arguments ---------------------------------------------------------------------

(defn- shape-of [x]
  (cond (gpu/buffer? x) (gpu/shape x)
        (sequential? x) (let [ds (distinct (map shape-of x))]
                          (when (next ds)
                            (throw (IllegalArgumentException. "jolt.gpu.linalg: the rows of a matrix must have the same length")))
                          (into [(count x)] (first ds)))
        :else []))

(defn- shown [ds] (if (seq ds) (apply str (interpose "x" ds)) "a number"))

(defn- square! [what a]
  (let [[n k & more :as ds] (shape-of a)]
    (when-not (and k (= n k) (nil? more) (pos? n))
      (throw (IllegalArgumentException. (str "jolt.gpu.linalg: " what " takes a square matrix, got " (shown ds)))))
    n))

(defn- right-side!
  "The columns of b, which must have n rows."
  [what n b]
  (let [[rows m & more :as ds] (shape-of b)]
    (when-not (and (= n rows) (nil? more))
      (throw (IllegalArgumentException. (str "jolt.gpu.linalg: " what " needs a right side of " n " rows, got " (shown ds)))))
    (or m 1)))

(defn- singular! [] (throw (ArithmeticException. "jolt.gpu.linalg: the matrix is singular")))

;; --- on the CPU: a matrix is a double-array, row after row -----------------------------

(defn- ->doubles ^doubles [x]
  (double-array (if (gpu/buffer? x) (gpu/read x) (flatten x))))

(defn- ->nested
  "The elements of xs as nested vectors of shape ds."
  [xs [n m]]
  (cond (nil? m) (vec xs)
        (zero? m) (vec (repeat n []))
        :else (mapv vec (partition m xs))))

(defn- lu!
  "Factor the n x w matrix a in place, exchanging rows for the largest pivot.
  Answers [perm sign] for its rows. A column with no pivot is left as it is, and
  its 0 on the diagonal says so."
  [^doubles a n w]
  (let [n (long n) w (long w) perm (long-array (range n))]
    (loop [k 0 sign 1.0]
      (if (= k w)
        [(vec perm) sign]
        (let [p (long (loop [i (inc k) best k top (Math/abs (aget a (+ k (* k w))))]
                        (if (< i n)
                          (let [v (Math/abs (aget a (+ k (* i w))))]
                            (if (> v top) (recur (inc i) i v) (recur (inc i) best top)))
                          best)))]
          (when (not= p k)
            (let [t (aget perm k)] (aset perm k (aget perm p)) (aset perm p t))
            (dotimes [j w]
              (let [x (+ j (* k w)) y (+ j (* p w)) t (aget a x)]
                (aset a x (aget a y)) (aset a y t))))
          (let [d (aget a (+ k (* k w)))]
            (when-not (zero? d)
              (loop [i (inc k)]
                (when (< i n)
                  (let [f (/ (aget a (+ k (* i w))) d)]
                    (aset a (+ k (* i w)) f)
                    (loop [j (inc k)]
                      (when (< j w)
                        (aset a (+ j (* i w)) (- (aget a (+ j (* i w))) (* f (aget a (+ j (* k w))))))
                        (recur (inc j)))))
                  (recur (inc i))))))
          (recur (inc k) (if (= p k) sign (- sign))))))))

(defn- cholesky!
  "The lower triangular l with l l^T = a, for the symmetric n x n matrix a, of
  which only the lower half is read, in place and with zeroes above."
  [^doubles a n]
  (let [n (long n)]
    (dotimes [j n]
      (let [row (* j n)
            d (loop [k 0 s (aget a (+ j row))] (if (< k j) (let [v (aget a (+ k row))] (recur (inc k) (- s (* v v)))) s))]
        (when-not (> d 0.0) (throw (ArithmeticException. "jolt.gpu.linalg: the matrix is not positive definite")))
        (let [d (Math/sqrt d)]
          (aset a (+ j row) d)
          (loop [i (inc j)]
            (when (< i n)
              (let [low (* i n)]
                (aset a (+ j low)
                      (/ (double (loop [k 0 s (aget a (+ j low))] (if (< k j) (recur (inc k) (- s (* (aget a (+ k low)) (aget a (+ k row))))) s)))
                         d)))
              (aset a (+ i row) 0.0)
              (recur (inc i)))))))))

(defn- solve!
  "x := t^-1 x, for the lower or upper half of the n x n matrix t (with ones on
  its diagonal, if unit?) and n x m x."
  [^doubles t n lower? unit? ^doubles x m]
  (let [n (long n) m (long m)]
    (dotimes [step n]
      (let [i (if lower? step (- n 1 step)) d (aget t (+ i (* i n)))
            from (long (if lower? 0 (inc i))) to (long (if lower? i n))]
        (when (and (not unit?) (zero? d)) (singular!))
        (loop [k from]
          (when (< k to)
            (let [f (aget t (+ k (* i n)))]
              (dotimes [j m] (aset x (+ j (* i m)) (- (aget x (+ j (* i m))) (* f (aget x (+ j (* k m))))))))
            (recur (inc k))))
        (when-not unit? (dotimes [j m] (aset x (+ j (* i m)) (/ (aget x (+ j (* i m))) d))))))))

(defn- identity-doubles ^doubles [n]
  (let [n (long n) e (double-array (* n n))] (dotimes [i n] (aset e (+ i (* i n)) 1.0)) e))

(defn- inverse
  "t^-1, for a triangle as solve! takes it, with zeroes in the other half."
  ^doubles [t n lower? unit?]
  (let [e (identity-doubles n)] (solve! t n lower? unit? e n) e))

(defn- transposed ^doubles [^doubles a n m]
  (let [n (long n) m (long m) b (double-array (* n m))]
    (dotimes [i n] (dotimes [j m] (aset b (+ i (* j n)) (aget a (+ j (* i m))))))
    b))

(defn- reflect!
  "Bring the n x w matrix a to upper triangular r by w reflections. Answers [v t]:
  v is n x w and t w x w, and I - v t v^T is their product, whose transpose takes
  a to r. (Householder's, gathered as LAPACK's larft does.)"
  [^doubles a n w]
  (let [n (long n) w (long w) v (double-array (* n w)) t (double-array (* w w))]
    (dotimes [k w]
      (let [norm (Math/sqrt (double (loop [i k s 0.0] (if (< i n) (let [x (aget a (+ k (* i w)))] (recur (inc i) (+ s (* x x)))) s))))
            head (aget a (+ k (* k w)))]
        ;; a column that is 0 from here down needs no reflection: its v and t stay 0
        (when-not (zero? norm)
          (let [r (if (neg? head) norm (- norm)) lead (- head r) tau (/ (- r head) r)]
            (aset v (+ k (* k w)) 1.0)
            (loop [i (inc k)] (when (< i n) (aset v (+ k (* i w)) (/ (aget a (+ k (* i w))) lead)) (recur (inc i))))
            (loop [j k]
              (when (< j w)
                (let [s (* tau (double (loop [i k s 0.0] (if (< i n) (recur (inc i) (+ s (* (aget v (+ k (* i w))) (aget a (+ j (* i w)))))) s))))]
                  (loop [i k] (when (< i n) (aset a (+ j (* i w)) (- (aget a (+ j (* i w))) (* s (aget v (+ k (* i w)))))) (recur (inc i)))))
                (recur (inc j))))
            ;; t's column k: -tau t (v^T v_k), and tau on the diagonal
            (let [z (double-array k)]
              (dotimes [j k]
                (aset z j (double (loop [i k s 0.0] (if (< i n) (recur (inc i) (+ s (* (aget v (+ j (* i w))) (aget v (+ k (* i w)))))) s)))))
              (dotimes [i k]
                (aset t (+ k (* i w)) (- (* tau (double (loop [j i s 0.0] (if (< j k) (recur (inc j) (+ s (* (aget t (+ j (* i w))) (aget z j)))) s))))))))
            (aset t (+ k (* k w)) tau)))))
    [v t]))

;; --- on the GPU --------------------------------------------------------------------------

(defn- matrix-buffer
  "A new buffer of n x m with the elements of a double-array."
  [xs n m]
  (let [b (gpu/buffer :float n m)]
    (try (gpu/write! b xs) (catch Throwable t (close! b) (throw t)))))

(defn- keep-rows!
  "Put row (perm i) of matrix x in row i."
  [perm x]
  (when-not (= perm (range (count perm)))
    (let [[n k] (gpu/shape x)]
      (when (pos? k)
        (with-open [p (gpu/buffer :long perm) was (m/copy x)]
          (gpu/kernel [^longs [p n] ^floats [was n k] ^floats [x n k]] [i n j k] (aset x i j (aget was (aget p i) j))))))))

(defn- times!
  "x := t x, for a small square matrix t."
  [t x]
  (with-open [was (m/copy x)] (m/mm! t was x)))

(defn- blocks [n] (for [k (range 0 n block)] [k (min block (- n k))]))

(defn- solve-buffer!
  "solve! on the GPU: x := t^-1 x for matrix buffers. Each block of the diagonal is
  inverted on the CPU, and the rest is products."
  [t lower? unit? x]
  (let [[n m] (gpu/shape x)
        made (volatile! [])]
    (try
      ;; read before the batch: a read inside it would send what it has so far
      (let [steps (mapv (fn [[k w]]
                          (let [b (matrix-buffer (inverse (->doubles (gpu/submatrix t k k w w)) w lower? unit?) w w)]
                            (vswap! made conj b)
                            [k w b]))
                        (blocks n))]
        (gpu/batch
         (doseq [[k w inv] (if lower? steps (rseq steps))]
           (let [xk (gpu/rows x k (+ k w)) [from to] (if lower? [(+ k w) n] [0 k])]
             (times! inv xk)
             (when (and (< from to) (pos? m))
               (m/mm! -1 (gpu/submatrix t from k (- to from) w) xk 1 (gpu/rows x from to)))))))
      (finally (run! close! @made)))))

(defn- lu-buffer
  "The factors of an n x n buffer, a block of columns at a time."
  [a n]
  (let [lu (m/copy a)]
    (try
      (loop [[[k w] & more] (blocks n) perm (vec (range n)) sign 1.0]
        (if-not k
          (->LU lu perm sign)
          (let [h (- n k) end (+ k w) right (- n end)
                panel (gpu/submatrix lu k k h w) xs (->doubles panel)
                [p s] (lu! xs h w)]
            (gpu/write! panel xs)
            (gpu/batch
             (keep-rows! p (gpu/submatrix lu k 0 h k))
             (when (pos? right)
               (keep-rows! p (gpu/submatrix lu k end h right))
               (with-open [inv (matrix-buffer (inverse (double-array (take (* w w) xs)) w true true) w w)]
                 (times! inv (gpu/submatrix lu k end w right))
                 (m/mm! -1 (gpu/submatrix lu end k right w) (gpu/submatrix lu k end w right)
                        1 (gpu/submatrix lu end end right right)))))
            (recur more (into (subvec perm 0 k) (map #(perm (+ k %))) p) (* sign s)))))
      (catch Throwable t (close! lu) (throw t)))))

(defn- cholesky-buffer [a n]
  (let [l (m/copy a)]
    (try
      (doseq [[k w] (blocks n)]
        (let [end (+ k w) below (- n end) corner (gpu/submatrix l k k w w) xs (->doubles corner)]
          (cholesky! xs w)
          (gpu/write! corner xs)
          (when (pos? below)
            (with-open [inv (matrix-buffer (inverse xs w true false) w w)
                        was (m/copy (gpu/submatrix l end k below w))]
              (let [side (gpu/submatrix l end k below w)]
                (gpu/batch
                 (m/mm! was (gpu/trans inv) side)
                 (m/mm! -1 side (gpu/trans side) 1 (gpu/submatrix l end end below below))
                 (m/fill! 0 (gpu/submatrix l k end w below))))))))
      (->Cholesky l)
      (catch Throwable t (close! l) (throw t)))))

(defn- as-matrix [x n m] (if (gpu/contiguous? x) (gpu/reshape x n m) x))

(defn- on-buffer
  "The matrix buffer x, or a new one with its elements for the time of f."
  [x f]
  (if (gpu/buffer? x) (f x) (with-open [b (gpu/buffer :float x)] (f b))))

(defn- fresh-solution
  "A copy of b, worked on by f as a matrix of n x m."
  [b n m f]
  (let [x (on-buffer b m/copy)]
    (try (f (as-matrix x n m)) x (catch Throwable t (close! x) (throw t)))))

(defn- on-gpu? [& xs] (some gpu/buffer? xs))

;; --- the functions --------------------------------------------------------------------------

(defn trf
  "The LU factors of square matrix a, for trs, det and tri. Close them if a is a
  buffer. A singular matrix has factors too; trs is what raises."
  [a]
  (let [n (square! "trf" a)]
    (if (gpu/buffer? a)
      (lu-buffer a n)
      (let [xs (->doubles a) [perm sign] (lu! xs n n)] (->LU (->nested xs [n n]) perm sign)))))

(defn ptrf
  "The Cholesky factor of symmetric positive definite matrix a, for trs, det and
  tri: only a's lower half is read. Close it if a is a buffer."
  [a]
  (let [n (square! "ptrf" a)]
    (if (gpu/buffer? a)
      (cholesky-buffer a n)
      (let [xs (->doubles a)] (cholesky! xs n) (->Cholesky (->nested xs [n n]))))))

(defn trs
  "The x with a x = b, from a's factors."
  [factors b]
  (let [{:keys [lu l perm]} factors t (or lu l)
        n (square! "trs" t) m (right-side! "trs" n b)]
    (if (on-gpu? t b)
      (on-buffer t (fn [t]
                     (fresh-solution b n m
                                     (fn [x]
                                       (when perm (keep-rows! perm x))
                                       (solve-buffer! t true (boolean lu) x)
                                       (solve-buffer! (if lu t (gpu/trans t)) false false x)))))
      (let [xs (->doubles b) ts (->doubles t)
            xs (if perm (double-array (mapcat (fn [i] (map #(aget xs (+ % (* i m))) (range m))) perm)) xs)]
        (solve! ts n true (boolean lu) xs m)
        (solve! (if lu ts (transposed ts n n)) n false false xs m)
        (->nested xs (shape-of b))))))

(defn trsv
  "The x with t x = b, where t is the :lower or the :upper triangle of square
  matrix a: the rest of a is not read."
  [half a b]
  (when-not (#{:lower :upper} half)
    (throw (IllegalArgumentException. (str "jolt.gpu.linalg: trsv takes :lower or :upper, got " (pr-str half)))))
  (let [n (square! "trsv" a) m (right-side! "trsv" n b) lower? (= half :lower)]
    (if (on-gpu? a b)
      (on-buffer a (fn [a] (fresh-solution b n m #(solve-buffer! a lower? false %))))
      (let [xs (->doubles b)] (solve! (->doubles a) n lower? false xs m) (->nested xs (shape-of b))))))

(defn sv
  "The x with a x = b, for a square matrix a."
  [a b]
  (right-side! "sv" (square! "sv" a) b)
  (if (on-gpu? a b)
    (on-buffer a (fn [a] (with-open [f (trf a)] (trs f b))))
    (trs (trf a) b)))

(defn psv
  "The x with a x = b, for a symmetric positive definite matrix a."
  [a b]
  (right-side! "psv" (square! "psv" a) b)
  (if (on-gpu? a b)
    (on-buffer a (fn [a] (with-open [f (ptrf a)] (trs f b))))
    (trs (ptrf a) b)))

(defn- factored
  "f of the factors of a, which may be factors already."
  [a f]
  (cond (or (:lu a) (:l a)) (f a)
        (gpu/buffer? a) (with-open [lu (trf a)] (f lu))
        :else (f (trf a))))

(defn det
  "The determinant of a square matrix, or of the matrix factors were made from: a
  double. It is a product of as many numbers as there are rows, so for a large
  matrix it can overflow to infinity or round to 0.0."
  [a]
  (factored a (fn [{:keys [lu l sign]}]
                (let [t (or lu l)
                      ds (if (gpu/buffer? t) (gpu/read (gpu/diagonal t)) (map-indexed (fn [i row] (nth row i)) t))
                      p (reduce (fn [p d] (* p (double d))) 1.0 ds)]
                  ;; 0.0 for a singular one, and not -0.0
                  (+ 0.0 (if lu (* sign p) (* p p)))))))

(defn tri
  "The inverse of a square matrix, or of the matrix factors were made from. To
  solve equations sv is faster and more exact."
  [a]
  (factored a (fn [{:keys [lu l] :as f}]
                (let [t (or lu l) n (first (shape-of t)) e (mapv vec (partition n (identity-doubles n)))]
                  (trs f e)))))

(defn- dependent!
  "Raise if r, whose diagonal is ds, has a column that depends on others, to the
  precision eps of what it was computed with."
  [ds rows eps]
  (let [sizes (map #(Math/abs (double %)) ds)]
    (when-not (> (reduce min sizes) (* rows eps (reduce max sizes)))
      (throw (ArithmeticException. "jolt.gpu.linalg: the matrix has columns that depend on each other")))))

(defn- ls-buffer [a n k b m]
  (with-open [r (m/copy a) y (on-buffer b m/copy)]
    (let [ym (as-matrix y n m)
          ;; c := (I - v t v^T)^T c
          turn! (fn [v t c]
                  (let [[_ w] (gpu/shape v) [_ q] (gpu/shape c)]
                    (when (pos? q)
                      (with-open [s (gpu/buffer :float w q) ts (gpu/buffer :float w q)]
                        (m/mm! (gpu/trans v) c s)
                        (m/mm! (gpu/trans t) s ts)
                        (m/mm! -1 v ts 1 c)))))]
      (doseq [[j w] (blocks k)]
        (let [h (- n j) panel (gpu/submatrix r j j h w) xs (->doubles panel) [v t] (reflect! xs h w)]
          (gpu/write! panel xs)
          (with-open [v (matrix-buffer v h w) t (matrix-buffer t w w)]
            (gpu/batch
             (turn! v t (gpu/submatrix r j (+ j w) h (- k j w)))
             (turn! v t (gpu/rows ym j n))))))
      (dependent! (gpu/read (gpu/diagonal r)) n 1.1920929e-7)
      (let [x (m/copy (gpu/rows y 0 k))]
        (try (solve-buffer! (gpu/rows r 0 k) false false (as-matrix x k m)) x
             (catch Throwable t (close! x) (throw t)))))))

(defn ls
  "The x that makes the sum of the squares of a x - b least, for a matrix a with at
  least as many rows as columns, none of which depends on the others. For a
  matrix b, that for each column."
  [a b]
  (let [[n k & more :as ds] (shape-of a)]
    (when-not (and k (nil? more) (<= 1 k n))
      (throw (IllegalArgumentException. (str "jolt.gpu.linalg: ls takes a matrix with at least as many rows as columns, got " (shown ds)))))
    (let [m (right-side! "ls" n b)]
      (if (on-gpu? a b)
        (on-buffer a #(ls-buffer % n k b m))
        (let [r (->doubles a) ys (->doubles b) [v t] (reflect! r n k)
              row (fn [xs w] (mapv vec (partition w xs)))
              v (row v k)
              y (if (zero? m) [] (m/sub (row ys m) (m/mm v (m/trans (row t k)) (m/trans v) (row ys m))))
              x (double-array (flatten (take k y)))]
          (dependent! (map #(aget r (+ % (* % k))) (range k)) n 2.220446049250313e-16)
          (solve! (double-array (take (* k k) r)) k false false x m)
          (->nested x (assoc (shape-of b) 0 k)))))))

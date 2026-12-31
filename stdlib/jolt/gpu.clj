(ns jolt.gpu
  "Numeric code that runs on the GPU: the body of a dotimes, checked when it is
  compiled as a native region (jolt.native) is, run for every index at once.
  Metal on macOS, Vulkan 1.2 on Linux.

      (require '[jolt.gpu :as gpu])

      (defn saxpy! [a xs ys]
        (gpu/kernel [^float a ^floats xs ^floats ys] [i (alength ys)]
          (aset ys i (+ (* a (aget xs i)) (aget ys i)))))

      (with-open [xs (gpu/buffer :float (range 1000000))
                  ys (gpu/buffer :float 1000000)]
        (saxpy! 2.0 xs ys)
        (gpu/read ys))                        ; a float-array

  BUFFERS. A kernel's arrays are buffers, memory the CPU and the GPU both see,
  so passing one to a kernel copies nothing: (buffer :float n) is zeroed,
  (buffer :float coll) filled. The kinds are :float (32 bits), :byte (8), :int (32)
  and :long (64). read, read-into! and write! copy to and from Jolt arrays. A
  buffer is freed by close (it is Closeable); nothing frees one that is dropped.

  MATRICES. A buffer has a shape, kept row by row: (buffer :float [[1 2] [3 4]])
  is 2 by 2, (buffer :float 2 3) two rows of three zeroes, and ->vec answers the
  nested vectors back. reshape, row, rows, col, submatrix, diagonal and trans
  answer views, buffers over the same memory, and copy nothing. A kernel names the
  shape in its parameter and gives aget and aset an index per dimension:

      (gpu/kernel [^floats [a n k] ^floats [b k m] ^floats [c n m]] [i n j m]
        (aset c i j (loop [p 0 s 0.0]
                      (if (< p k) (recur (inc p) (+ s (* (aget a i p) (aget b p j)))) s))))

  n, k and m are longs the body can read, given by the buffers; where a name
  comes twice, or is a ^long parameter too, the two must agree or the call raises.
  A constant asks for that extent and _ for any. (alength a) is the first extent.
  A buffer of any shape may also be passed as a plain ^floats, one row after
  another, unless it is a view whose elements are not next to each other (col, a
  submatrix, diagonal, trans). A buffer the kernel only reads may be given as a
  Clojure vector, which is copied to the device for the call.

  In the body a vector literal is a small vector or matrix whose elements are
  variables of the kernel: [x y], [[c (- s)] [s c]]. It can be bound (let takes
  [[x y] v] apart), carried by a loop, passed to a helper and returned by one, and
  read with nth, get, get-in, first, second and count. jolt.gpu.matrix has the
  operations on them, and on whole buffers.

  KERNELS. (kernel [params] [i n] body...) means (dotimes [i n] body...) with
  the iterations in any order and at the same time, and answers nil when all are
  done. Two and three dimensions are [y h x w] and [z d y h x w]. params names the
  locals the body reads, each hinted ^long, ^float (or ^double), ^boolean, or
  the buffers ^floats, ^bytes, ^ints, ^longs. An extent is long arithmetic over them.
  The body is the region subset, helpers written with jolt.native/defnative
  included, except that it creates no arrays, calls no C and does not recurse. A
  kernel takes at most 30 buffers.

  SAFETY, all of it without the caller's help:

  - Two iterations never touch one cell unless both only read it. In a written
    ^floats [c n m] each index of the kernel must have a dimension to itself, the
    same in every access: c i j over [i n j m], or c i k over [i n] with k
    whatever the body likes. A flat buffer the kernel writes may be indexed only
    by the iteration's own index, i, or (+ x (* y w)) over [y h x w], or that
    times a constant stride plus an offset below the stride. Anything else is a
    compile error, and passing one buffer, or two views that share a cell, both
    as a written parameter and as another raises.
  - An index out of bounds, long overflow, division by zero or a store that does
    not fit an int or a byte raises what a native region raises. Checks the range analysis
    can prove needless are left out; what depends on the arguments is checked
    once before the dispatch, and a call that fails it runs a fully checked
    copy. When several iterations fail, any one of them is reported, and the
    buffers hold whatever the others wrote.
  - A closed buffer raises, and one closed during a dispatch is freed after it.

  FLOATS are 32 bits wide in a kernel, whatever the hint: a double parameter or
  literal is rounded. + - * / and Math/sqrt round as float arithmetic does on the
  CPU, near enough (a device may flush subnormals to zero); sin, cos, exp, log
  and pow are the device's own, less exact than the CPU's. Longs are longs, and so
  is what is read from an int or a byte buffer. Bytes are signed, as Java's are:
  compare (bit-and b 0xff) with a character above 127. A Vulkan device without
  storageBuffer8BitAccess runs every kernel but those with a ^bytes parameter.

  COST. A dispatch that waits takes 0.1 to 0.3 ms before any arithmetic, nearly
  all of it the device waking up. Give each a lot of work, or put many in one
  batch, which sends them together:

      (gpu/batch (dotimes [_ 100] (step! a b) (step! b a)))

  fold reduces an expression over a range to one number:

      (gpu/fold + [^floats xs] [i (alength xs)] (* (aget xs i) (aget xs i)))

  scan! is for work where each element depends on all those before it: running
  totals, or the state of a state machine at each byte of a text. It is reduce
  with every step kept, for a function that is associative, (f (f a b) c) = (f a
  (f b c)), which lets the device begin in many places at once. Nothing can check
  that of a function; associates? tries it on examples.

      (gpu/scan! + 0 [^longs xs] [i (alength xs)] (aget xs i) sums)

  A state machine of up to 16 states fits: turn each element into the function
  from the state before it to the state after, as a table of 4 bits a state in one
  long. Composing two tables is associative (bench/gpu_json.clj does it).

  keep-indices! packs the indexes that pass a test together and answers how many
  there are. A kernel over that many then does what is to be done at each:

      (let [n (gpu/keep-indices! [^longs xs] [i (alength xs)] (pos? (aget xs i)) at)]
        (gpu/kernel [^longs xs ^ints at ^longs out ^long n] [k n]
          (aset out k (aget xs (aget at k)))))

  (device) says what runs the kernels, (available?) whether anything can.
  JOLT_GPU=metal or vulkan picks the backend, JOLT_GPU_DEVICE a Vulkan device by
  part of its name. Vulkan on macOS, through MoltenVK, is for trying a kernel's
  SPIR-V: it can lose the device when buffers are freed while kernels run, and
  fail to compile a long loop. Metal is what to use there."
  (:refer-clojure :exclude [read])
  (:require [clojure.string :as str]
            [jolt.ffi :as ffi]
            [jolt.gpu.check :as check]
            [jolt.gpu.lower :as lower]
            [jolt.gpu.metal :as metal]
            [jolt.gpu.msl :as msl]
            [jolt.gpu.spirv :as spirv]
            [jolt.gpu.vulkan :as vulkan]
            [jolt.native.ast :as ast]
            [jolt.native.rt :as rt]
            [jolt.scope :as scope]))

;; --- the device ---------------------------------------------------------------------
;; A backend is a map:
;;   :name :backend
;;   :alloc    (fn [bytes]) -> {:ptr cpu-address :address gpu-address ...} or nil
;;   :free     (fn [alloc])
;;   :pipeline (fn [{:msl :spirv}]) -> what :submit takes as :pipeline
;;   :submit   (fn [block-alloc [{:pipeline :offset :buffers :grid :ndims}]])
;;             runs them in order, each seeing the last one's writes, and waits
;;   :fetch    (fn [alloc from bytes f]), needed only where :alloc answers :slow?
;;             true, memory the CPU reads slowly: calls (f cpu-address offset n)
;;             with a fast copy of each piece in turn of the bytes starting from
;;             byte from of alloc, or answers false when it cannot. A view's alloc
;;             has where it starts in the whole buffer's memory under :offset
;;   :lacks-bytes what the device would need to run a kernel with a byte buffer, where
;;             it cannot
;; Each of its functions is called masked (jolt.fibers/masked), so a kill of the
;; fiber it runs on does not leave it between two calls to the driver.

;; deref it masked: a delay keeps what its body throws, and an interrupt! that
;; landed while the device opens would be its answer for good
(def ^:private the-device
  (delay
    (let [want (System/getenv "JOLT_GPU")
          d (case (if (str/blank? want) "auto" want)
              "auto" (or (metal/open) (vulkan/open))
              "metal" (metal/open)
              "vulkan" (vulkan/open)
              (throw (ex-info (str "jolt.gpu: JOLT_GPU is metal or vulkan, got " want) {})))]
      (or d (throw (UnsupportedOperationException.
                    "jolt.gpu: no GPU here (it needs Metal, or a Vulkan 1.2 driver and loader)"))))))

(defn device
  "The device kernels run on: {:backend :metal or :vulkan, :name string}."
  []
  (select-keys (scope/masked @the-device) [:backend :name]))

(defn available?
  "Whether this process can run kernels."
  []
  (scope/masked (try (boolean @the-device) (catch Throwable _ false))))

;; --- buffers --------------------------------------------------------------------------

(def ^:private widths {:float 4 :byte 1 :int 4 :long 8})
(def ^:private ctypes {:float :float :byte :int8 :int :int32 :long :int64})
(defn- array-of
  "A Jolt array for elements of this kind: of a length, or holding a collection's."
  [kind n-or-xs]
  (case kind :float (float-array n-or-xs) :byte (byte-array n-or-xs) :int (int-array n-or-xs) :long (long-array n-or-xs)))

(declare flush!)

(defn- release!
  "Take back one use of a buffer's memory, freeing it at the last one after a
  close. state: {:uses n :closed bool}."
  [state alloc closing?]
  (scope/masked
   (let [[old new] (swap-vals! state (fn [s] (if closing?
                                               (assoc s :closed true)
                                               (update s :uses dec))))]
     (when (and (:closed new) (zero? (:uses new)) (not= old new))
       ((:free @the-device) (:root alloc alloc))))))

;; shape: the extents, slowest first, whose product is length. strides: how many
;; elements apart neighbours along each dimension are, and packed? whether that
;; puts the elements one after another. A view (view?) is a Buffer over part or
;; all of another's memory, sharing its state: its alloc is the other's moved
;; along by :offset bytes, with the whole one under :root
(deftype Buffer [kind shape strides packed? length alloc state view?]
  java.io.Closeable
  (close [_] (when (and alloc (not view?)) (release! state alloc true)) nil)
  clojure.lang.Counted
  (count [_] length)
  Object
  (toString [_] (str "#<gpu " (name kind) " buffer of " (str/join "x" shape) (when (:closed @state) ", closed") ">")))

(defmethod print-method Buffer [b w] (.write ^java.io.Writer w (str b)))

(defn buffer? [x] (instance? Buffer x))

(defn- closed! [] (throw (IllegalStateException. "jolt.gpu: this buffer is closed")))
(defn- use!
  "Count one more use of buffer b's memory; false when it is closed."
  [^Buffer b]
  (not (:closed (swap! (.-state b) (fn [s] (if (:closed s) s (update s :uses inc)))))))
(defn- let-go! [^Buffer b] (when (.-alloc b) (release! (.-state b) (.-alloc b) false)))
(defn- acquire! [b] (if (use! b) b (closed!)))
(defn- acquire-all!
  "Acquire every one of bufs, or none when one is closed. Called masked."
  [bufs]
  (let [n (count bufs)
        used (loop [k 0] (if (and (< k n) (use! (nth bufs k))) (recur (inc k)) k))]
    (when (< used n)
      (dotimes [k used] (let-go! (nth bufs k)))
      (closed!))))

(defn- using
  "f's answer, with the memory of buffer b kept while it runs."
  [^Buffer b f]
  ;; what jolt.scope/holding does, for one thing and at a third of its cost, which
  ;; a small read or write! is mostly made of
  (let [held (volatile! false)]
    (try (scope/masked (acquire! b) (vreset! held true))
         (f (:ptr (.-alloc b)))
         (finally (when @held (let-go! b))))))

(defn length
  "How many elements buffer b holds."
  [^Buffer b]
  (.-length b))

(defn shape
  "Buffer b's extents: [n] for a flat one, [rows columns] for a matrix."
  [^Buffer b]
  (.-shape b))

(defn- row-major
  "The strides of a buffer of these extents with its rows one after another."
  [shape]
  (if (= 1 (count shape)) [1] (vec (reverse (reductions * 1 (reverse (rest shape)))))))

(defn contiguous?
  "Whether buffer b's elements lie one after another, as all but some views' do."
  [^Buffer b]
  (.-packed? b))

(defn- one-after-another?
  "Whether length elements of these extents and strides are."
  [length shape strides]
  (or (<= length 1)
      (loop [k (dec (count shape)) want 1]
        (or (neg? k)
            (let [n (nth shape k)]
              (and (or (= 1 n) (= want (nth strides k)))
                   (recur (dec k) (* want n))))))))

(defn- view [^Buffer b shape strides offset]
  (let [a (.-alloc b) length (reduce * shape)
        ;; an empty view at the end would start past the memory
        off (if (zero? length) 0 (* offset (widths (.-kind b))))]
    (Buffer. (.-kind b) shape strides (one-after-another? length shape strides) length
             (assoc a :root (:root a a) :offset (+ off (:offset a 0))
                    :ptr (+ off (:ptr a)) :address (+ off (:address a)))
             (.-state b) true)))

(defn- check-shape [dims]
  (when (empty? dims)
    (throw (IllegalArgumentException. "jolt.gpu: shape needs at least one extent")))
  (doseq [d dims]
    (when-not (and (integer? d) (<= 0 d Integer/MAX_VALUE))
      (throw (IllegalArgumentException. (str "jolt.gpu: an extent is 0 to Integer/MAX_VALUE, got " (pr-str d))))))
  (vec dims))

(defn reshape
  "Buffer b's elements, in order, as a buffer of these extents: a view, which
  copies nothing. Closing a view does nothing, and it is closed when b is."
  [^Buffer b & dims]
  (let [dims (check-shape dims)]
    (when-not (= (.-length b) (reduce *' dims))
      (throw (IllegalArgumentException.
              (str "jolt.gpu: a buffer of " (str/join "x" (shape b)) " cannot be reshaped to " (str/join "x" dims)))))
    (when-not (contiguous? b)
      (throw (IllegalArgumentException. "jolt.gpu: this view's elements are not next to each other, so it cannot be reshaped; copy it first")))
    (view b dims (row-major dims) 0)))

(defn- matrix! [what ^Buffer b]
  (when-not (= 2 (count (shape b)))
    (throw (IllegalArgumentException. (str "jolt.gpu: " what " takes a matrix, got a buffer of " (str/join "x" (shape b)))))))

(defn- outside! [what ^Buffer b]
  (throw (IndexOutOfBoundsException. (str "jolt.gpu: " what " of a buffer of " (str/join "x" (shape b))))))

(defn- whole!
  "Raise unless where a view starts and how far it goes are whole numbers. The
  bounds do not see to that: row 15/4 is below 4 rows, and starts at element 15
  of a 4 by 4 matrix."
  [what & xs]
  (doseq [x xs]
    (when-not (integer? x)
      (throw (IllegalArgumentException. (str "jolt.gpu: " what " takes whole numbers, got " (pr-str x)))))))

(defn rows
  "Rows from up to, not including, to of matrix b (elements of a flat buffer): a
  view, which copies nothing."
  [^Buffer b from to]
  (whole! "rows" from to)
  (let [[n & more] (shape b)]
    (when-not (<= 0 from to n) (outside! (str "rows " from " to " to) b))
    (view b (into [(- to from)] more) (.-strides b) (* (first (.-strides b)) from))))

(defn row
  "Row i of matrix b, a buffer with one dimension less: a view."
  [^Buffer b i]
  (whole! "row" i)
  (let [[n & more] (shape b) [stride & strides] (.-strides b)]
    (when-not more (throw (IllegalArgumentException. "jolt.gpu: row takes a matrix, not a flat buffer")))
    (when-not (and (<= 0 i) (< i n)) (outside! (str "row " i) b))
    (view b (vec more) (vec strides) (* stride i))))

(defn submatrix
  "The h rows and w columns of matrix b from row i and column j: a view."
  [^Buffer b i j h w]
  (matrix! "submatrix" b)
  (whole! "submatrix" i j h w)
  (let [[n m] (shape b) [down across] (.-strides b)]
    (when-not (and (<= 0 i (+ i h) n) (<= 0 j (+ j w) m) (<= 0 h) (<= 0 w))
      (outside! (str h "x" w " at row " i " and column " j) b))
    (view b [h w] [down across] (+ (* down i) (* across j)))))

(defn col
  "Column j of matrix b, as a flat buffer: a view."
  [^Buffer b j]
  (matrix! "col" b)
  (whole! "col" j)
  (let [[n m] (shape b) [down across] (.-strides b)]
    (when-not (and (<= 0 j) (< j m)) (outside! (str "column " j) b))
    (view b [n] [down] (* across j))))

(defn diagonal
  "The diagonal of matrix b, from its first element, as a flat buffer: a view."
  [^Buffer b]
  (matrix! "diagonal" b)
  (view b [(apply min (shape b))] [(reduce + (.-strides b))] 0))

(defn trans
  "The transpose of matrix b: a view, whose element i j is b's j i."
  [^Buffer b]
  (matrix! "trans" b)
  (view b (vec (rseq (shape b))) (vec (rseq (.-strides b))) 0))

(defn __pad
  "Buffer b with dimensions of 1 before its own, to make n of them: a view."
  [^Buffer b n]
  (let [more (- n (count (shape b)))]
    (when (neg? more) (throw (IllegalArgumentException. (str "jolt.gpu: a view with gaps has at most " n " dimensions here, got "
                                                             (str/join "x" (shape b))))))
    (view b (into (vec (repeat more 1)) (shape b)) (into (vec (repeat more 0)) (.-strides b)) 0)))

(defn- span
  "How many elements from buffer b's first to its last, both included."
  [^Buffer b]
  (if (zero? (.-length b)) 0 (inc (reduce + (map #(* (dec %1) %2) (.-shape b) (.-strides b))))))

(defn- div-up [a b] (- (Math/floorDiv (long (- a)) (long b))))

(defn- pair-meets?
  "Whether s x + t y = d for some x in x0..x1 and some y in y0..y1."
  [d [s x0 x1] [t y0 y1]]
  ;; Euclid's algorithm, with u s = g (mod t) for the common divisor g
  (let [[g u] (loop [g t r s u 0 v 1]
                (if (zero? r) [g u] (let [q (quot g r)] (recur r (- g (* q r)) v (- u (* q v))))))]
    (and (zero? (mod d g))
         (let [s (quot s g) t (quot t g) d (quot d g)
               ;; t divides d - s x for x, x + t, x + 2 t and so on, from this one
               x (mod (* (mod d t) (mod u t)) t)
               ;; and y is in its range for x from here to there
               from (max x0 (div-up (- d (* t y1)) s))
               to (min x1 (Math/floorDiv (long (- d (* t y0))) (long s)))]
           (<= (+ from (mod (- x from) t)) to)))))

(defn- meet?
  "Whether some choice of a number in each [stride lo hi] makes the sum of
  stride times number d. The two with the most to choose from are settled
  together for each choice of the others; true, too, after many choices."
  [d terms]
  (let [terms (into (vec (repeat (- 2 (count terms)) [1 0 0])) (sort-by (fn [[_ lo hi]] (- hi lo)) terms))
        pair (- (count terms) 2)
        budget (volatile! 10000)
        ;; what the terms from the k-th on can add up to
        rests (vec (reverse (reductions (fn [[a b] [s lo hi]] [(+ a (* s lo)) (+ b (* s hi))]) [0 0] (rseq terms))))]
    ((fn go [k d]
       (if (= k pair)
         (pair-meets? d (terms k) (terms (inc k)))
         (let [[s lo hi] (terms k) [a b] (rests (inc k))]
           (loop [v (max lo (div-up (- d b) s))]
             (cond (or (> v hi) (< (- d (* s v)) a)) false
                   (neg? (vswap! budget dec)) true
                   (go (inc k) (- d (* s v))) true
                   :else (recur (inc v)))))))
     0 d)))

(defn- share-cells?
  "Whether two buffers over one memory, neither of them empty, have an element in
  common."
  [^Buffer a ^Buffer b]
  (let [at (fn [^Buffer x] (:ptr (.-alloc x)))
        end (fn [^Buffer x] (+ (at x) (* (widths (.-kind x)) (span x))))
        terms (fn [^Buffer x side] (keep (fn [[n s]] (when (< 1 n) (side s (dec n)))) (map vector (.-shape x) (.-strides x))))]
    (and (< (at a) (end b)) (< (at b) (end a))
         (or (and (contiguous? a) (contiguous? b))
             ;; rows and columns of one matrix interleave without meeting: is a
             ;; cell of a's one of b's? dimensions of one stride act as one
             (meet? (quot (- (at b) (at a)) (widths (.-kind a)))
                    (map (fn [[s ts]] [s (reduce + (map second ts)) (reduce + (map peek ts))])
                         (group-by first (concat (terms a (fn [s n] [s 0 n])) (terms b (fn [s n] [s (- n) 0]))))))))))

(defn __overlap?
  "Whether two buffers have an element in common."
  [^Buffer a ^Buffer b]
  (and (identical? (.-state a) (.-state b))
       (pos? (.-length a)) (pos? (.-length b))
       (share-cells? a b)))

(defn- nested? [x] (or (sequential? x) (and (some? x) (.isArray (class x)))))

(defn- uneven! []
  (throw (IllegalArgumentException. "jolt.gpu: the rows of a matrix must have the same length")))

(defn- data-shape
  "The extents of nested collections, which must be a full grid."
  [xs]
  (let [n (count xs)]
    (if-not (and (pos? n) (nested? (first xs)))
      [n]
      (let [shapes (map #(if (nested? %) (data-shape %) :number) xs)]
        (when-not (apply = shapes) (uneven!))
        (into [n] (first shapes))))))

;; the kind of buffer that an array of a class is copied into as it is
(def ^:private array-kind
  {(class (float-array 0)) :float (class (double-array 0)) :float
   (class (byte-array 0)) :byte (class (int-array 0)) :int (class (long-array 0)) :long})

(defn- elements
  "[extents array] of what a buffer of this kind is given to hold: an array or a
  collection, or a nested one, whose extents are nil otherwise."
  [kind xs]
  (cond
    (= kind (array-kind (class xs))) [nil xs]
    (nested? (first xs)) (let [xs (vec xs) dims (data-shape xs)]
                           [dims (array-of kind (nth (iterate #(into [] cat %) xs) (dec (count dims))))])
    :else [nil (try (array-of kind xs)
                    (catch ClassCastException e (if (some nested? xs) (uneven!) (throw e))))]))

(defn- check-kind [kind]
  (when-not (widths kind)
    (throw (IllegalArgumentException. (str "jolt.gpu: a buffer is :float, :byte, :int or :long, got " (pr-str kind))))))

(defn- allocate
  "A buffer holding anything, for a hold function of jolt.scope to call: nothing
  else would free it if the fiber were killed as it is made."
  [kind shape]
  (let [n (reduce *' shape)
        _ (when-not (<= n Integer/MAX_VALUE)
            (throw (IllegalArgumentException. (str "jolt.gpu: a buffer's length is 0 to Integer/MAX_VALUE, got " (str/join "x" shape)))))
        ;; whole longs, which is how buffer zeroes it. A driver may refuse an
        ;; empty buffer; the length says it is one
        bytes (* 8 (quot (+ 7 (* (widths kind) (max 1 n))) 8))
        a (or ((:alloc @the-device) bytes)
              (throw (OutOfMemoryError. (str "jolt.gpu: no memory for a buffer of " bytes " bytes"))))]
    (Buffer. kind shape (row-major shape) true n a (atom {:uses 0 :closed false}) false)))

(defn- each-run
  "Call f with where each stretch of neighbouring elements of buffer b starts, in
  elements from its first, how many came before it, and its length: one stretch
  when b is contiguous."
  [^Buffer b f]
  (cond
    (zero? (.-length b)) nil
    (contiguous? b) (f 0 0 (.-length b))
    :else
    (let [shape (.-shape b) strides (.-strides b)
          run (if (= 1 (peek strides)) (peek shape) 1)
          dims (map vector shape strides) dims (if (= 1 (peek strides)) (butlast dims) dims)]
      (dorun (map-indexed (fn [k at] (f at (* k run) run))
                          (reduce (fn [os [n s]] (for [o os i (range n)] (+ o (* i s)))) [0] dims))))))

(defn- copy-in!
  "Copy array arr, b's length at most, to p, where b's memory is."
  [^Buffer b p arr]
  (let [kind (.-kind b) total (count arr)]
    (each-run b (fn [at k n]
                  (let [n (min n (- total k))]
                    (when (pos? n) (ffi/write-array p (ctypes kind) arr (* (widths kind) at) k n)))))))

(defn write!
  "Copy array (or collection) xs into buffer b from its start; nested collections
  must have b's shape. Inside a batch, the kernels before it run first."
  [^Buffer b xs]
  (flush!)
  (let [[dims arr] (elements (.-kind b) xs)]
    (when (and dims (not= dims (shape b)))
      (throw (IllegalArgumentException. (str "jolt.gpu: a matrix of " (str/join "x" dims) " does not fit a buffer of "
                                             (str/join "x" (shape b))))))
    (when (< (.-length b) (count arr))
      (throw (IllegalArgumentException. (str "jolt.gpu: " (count arr) " elements do not fit a buffer of " (.-length b)))))
    (using b (fn [p] (copy-in! b p arr)))
    b))

;; below this many bytes, reading slow memory costs less than a trip to the device
(def ^:private fetch-min 16384)

(defn- copy-out! [^Buffer b arr]
  (let [type (ctypes (.-kind b)) width (widths (.-kind b)) {:keys [slow?] :as alloc} (.-alloc b)]
    (using b (fn [p]
               (each-run b (fn [at k n]
                             (let [from (* width at) bytes (* width n)]
                               (when-not (and slow? (>= bytes fetch-min)
                                              (scope/masked
                                               ((:fetch @the-device) alloc from bytes
                                                (fn [q offset size] (ffi/read-into! q type arr 0 (+ k (quot offset width)) (quot size width))))))
                                 (ffi/read-into! p type arr from k n))))))))
  arr)

(defn read-into!
  "Copy buffer b into arr, an array of the buffer's length at least. Answers arr."
  [^Buffer b arr]
  (flush!)
  (when (< (count arr) (.-length b))
    (throw (IllegalArgumentException. (str "jolt.gpu: a buffer of " (.-length b) " does not fit an array of " (count arr)))))
  (copy-out! b arr))

(defn read
  "A fresh float-array, byte-array, int-array or long-array with buffer b's elements. Inside a
  batch, the kernels before it run first."
  [^Buffer b]
  (flush!)
  (if (or (:slow? (.-alloc b)) (not (contiguous? b)))
    (copy-out! b (array-of (.-kind b) (.-length b)))
    (using b (fn [p] (ffi/read-array p (ctypes (.-kind b)) (.-length b))))))

(defn ->vec
  "Buffer b's elements as nested vectors of its shape."
  [^Buffer b]
  (let [dims (shape b)
        ;; not partition: a row can be empty
        chunks (fn [xs n k] (mapv #(subvec xs (* k %) (* k (inc %))) (range n)))]
    (loop [xs (vec (read b)) dims dims]
      (if-not (next dims) xs (recur (chunks xs (reduce * (pop dims)) (peek dims)) (pop dims))))))

(defn buffer
  "A buffer of kind :float, :byte, :int or :long: of n zeroes, or of these extents
  (:float 2 3), or holding an array's or collection's elements, whose nesting
  gives it its shape. Close it when done."
  [kind n-or-data & more]
  (check-kind kind)
  (let [n? (integer? n-or-data)
        _ (when (and more (not n?))
            (throw (IllegalArgumentException. "jolt.gpu: a buffer takes its extents, or its elements")))
        [dims arr] (if n? [(check-shape (cons n-or-data more)) nil] (elements kind n-or-data))
        dims (or dims [(count arr)])]
    (scope/keeping
     (fn [hold]
       ;; nobody else has b yet, so nothing can close it meanwhile
       (let [^Buffer b (hold #(allocate kind dims)) p (:ptr (.-alloc b))]
         (if n?
           (let [longs (quot (+ 7 (* (widths kind) (.-length b))) 8) z (long-array (min 8192 longs))]
             (loop [at 0]
               (when (< at longs)
                 (let [k (min (count z) (- longs at))]
                   (ffi/write-array p :int64 z (* 8 at) 0 k)
                   (recur (+ at k))))))
           (copy-in! b p arr))
         b)))))

;; --- running kernels ----------------------------------------------------------------------

;; the enclosing batch, or nil:
;;   :items   an atom: the dispatches collected, or nil once the batch has ended. A
;;            future started in a batch inherits this binding and can outlive the
;;            batch, so a kernel it runs then goes to the device at once
;;   :lock    held from taking items until the device is done with them. Threads
;;            of a batch share it, and one that finds nothing to send must still
;;            wait for what another is running
;;   :scopes  a token for each batch form around the code running, all of which
;;            collect into the outermost one's :items
(def ^:private ^:dynamic *batch* nil)

(def ^:private pipelines (atom {}))
(def ^:private pipeline-lock (Object.))

(defn- pipeline-for
  "The device's compiled copy of a kernel, made at its first dispatch. The id is
  a hash, so an entry counts only when it was made from the same source."
  [kernel variant]
  (let [k [(:id kernel) variant]
        {:keys [msl] :as code} (variant kernel)
        _ (when-let [feature (:lacks-bytes @the-device)]
            (when (some #{:byte} (:kinds kernel))
              (throw (UnsupportedOperationException.
                      (str "jolt.gpu: this kernel has a byte buffer, and " (:name @the-device) " lacks " feature)))))
        cached (fn [] (let [e (@pipelines k)] (when (and e (= msl (:msl e))) (:pipeline e))))]
    (or (cached)
        (locking pipeline-lock
          (or (cached)
              (scope/masked
               (let [p ((:pipeline @the-device) code)]
                 (swap! pipelines assoc k {:msl msl :pipeline p})
                 p)))))))

;; parameter blocks: one allocation holds a submission's, and is kept for the next
(def ^:private blocks (atom []))
(def ^:private block-lock (Object.))
(defn- align [n] (* 64 (quot (+ n 63) 64)))

(defn- take-block [size]
  (or (locking block-lock
        (let [b (peek @blocks)]
          (when (and b (>= (:size b) size)) (swap! blocks pop) b)))
      (let [size (max 16384 (align size))]
        (if-let [a ((:alloc @the-device) size)]
          (assoc a :size size)
          (throw (OutOfMemoryError. "jolt.gpu: no memory for a kernel's parameters"))))))

(defn- give-block [b]
  (when-not (locking block-lock (when (< (count @blocks) 8) (swap! blocks conj b) true))
    ((:free @the-device) b)))

(defn- fill-block! [p {:keys [kernel args extents]}]
  (doseq [{:keys [key type offset]} (:fields (:layout kernel))]
    (let [[what i d] (if (keyword? key) [key] key)
          arg (when (#{:ptr :len :p} what) (nth args i))]
      (case what
        (:flag :code) (ffi/write p :uint32 0 offset)
        (:a :b) (ffi/write p :int64 0 offset)
        ;; an empty buffer's can be past 32 bits, and no access uses them
        :stride (let [^Buffer b (nth args i)]
                  (ffi/write p :uint32 (if (zero? (.-length b)) 0 (nth (.-strides b) d)) offset))
        :ptr (ffi/write p :uint64 (:address (.-alloc ^Buffer arg)) offset)
        :len (ffi/write p :int64 (.-length ^Buffer arg) offset)
        :ext (ffi/write p :int64 (nth extents i) offset)
        :p (case type
             :i64 (ffi/write p :int64 arg offset)
             :f32 (ffi/write p :float arg offset)
             :u32 (ffi/write p :uint32 (if arg 1 0) offset))))))

(defn- raise-failure!
  "Raise the first failure the dispatches recorded, in the order they ran."
  [ptr items]
  (doseq [{:keys [offset]} items]
    (when-not (zero? (ffi/read ptr :uint32 offset))
      (let [code (ffi/read ptr :uint32 (+ offset 4))
            a (ffi/read ptr :int64 (+ offset 8))
            b (ffi/read ptr :int64 (+ offset 16))]
        (case (int code)
          20 (throw (IllegalArgumentException. (str "Value out of range for int: " a)))
          21 (throw (IllegalArgumentException. (str "Value out of range for byte: " a)))
          (rt/raise! code a b (when (= 5 code) (double (Float/intBitsToFloat (unchecked-int a))))))))))

(defn- run-items! [items]
  (let [[items size] (reduce (fn [[out off] it] [(conj out (assoc it :offset off))
                                                 (+ off (align (:size (:layout (:kernel it)))))])
                             [[] 0] items)
        block (take-block size)]
    (try
      (doseq [it items] (fill-block! (+ (:ptr block) (:offset it)) it))
      ((:submit @the-device) block
       (mapv (fn [{:keys [pipeline offset args extents]}]
               {:pipeline pipeline :offset offset :ndims (count extents)
                :buffers (into [] (comp (filter buffer?) (map #(.-alloc ^Buffer %))) args)
                ;; the last range is the grid's x
                :grid (into (vec (rseq extents)) (repeat (- 3 (count extents)) 1))})
             items))
      (raise-failure! (:ptr block) items)
      (finally (give-block block)))
    nil))

(defn- drop-items! [items]
  (doseq [it items a (:args it) :when (buffer? a)] (let-go! a)))

(defn- finish!
  "Run the dispatches that take! answers, and let go of their buffers. It is all
  masked: once they are taken, only this would."
  [take!]
  (scope/masked
   (let [items (take!)]
     (when (seq items)
       (try (run-items! items) (finally (drop-items! items)))))))

(defn- take-items! [items] (first (swap-vals! items #(when % []))))
(defn- end-batch! [items] (first (reset-vals! items nil)))

(defn flush!
  "Run what the enclosing batch has collected so far, and wait for it, and for
  what another thread of the batch is running."
  []
  (when-let [{:keys [items lock]} *batch*]
    (locking lock (finish! #(take-items! items))))
  nil)

(defn- drop-scope!
  "Forget the unsent dispatches collected inside a batch form."
  [items token]
  (let [in? #(contains? (:scopes %) token)
        [old _] (swap-vals! items #(when % (into [] (remove in?) %)))]
    (drop-items! (filter in? old))))

(defn __batch [f]
  (let [token (Object.)]
    (if (some-> *batch* :items deref)
      (let [{:keys [items] :as outer} *batch*]
        (scope/unless-answered
         #(drop-scope! items token)
         #(binding [*batch* (update outer :scopes conj token)] (f))))
      (let [items (atom []) lock (Object.) end! #(end-batch! items)]
        (scope/unless-answered
         #(drop-items! (end!))
         #(let [r (binding [*batch* {:items items :lock lock :scopes #{token}}] (f))]
            (locking lock (finish! end!))
            r))))))

(defmacro batch
  "Run body, collecting its kernels and sending them to the device together, in
  order, when it ends; answers body's value. Each kernel sees what the ones
  before it wrote. read, write! and fold run what was collected before them. A
  failed check is raised once the kernels sent with it are done. If body throws,
  kernels not yet sent do not run. A batch inside another sends its kernels with
  the outer one's."
  [& body]
  `(__batch (fn [] ~@body)))

(def ^:private max-batch 1024)

(defn- param-value
  "Argument x as the kernel takes it. A vector for a buffer the kernel only reads
  becomes one, which temp! makes."
  [kind name written? temp! x]
  (case kind
    :i64 (long x)
    :f32 (double x)
    :bool (if (boolean? x) x (throw (IllegalArgumentException. (str "jolt.gpu: " name " must be a boolean, got " (pr-str x)))))
    (cond
      (and (buffer? x) (= kind (.-kind ^Buffer x))) x
      (and (vector? x) (not written?)) (temp! #(buffer kind x))
      :else
      (throw (IllegalArgumentException.
              (str "jolt.gpu: " name " must be a " kind " buffer, got "
                   (if (or (nil? x) (buffer? x)) (pr-str x) (class x))
                   (when (vector? x) ": the kernel writes it")))))))

(defn- refuse [& msg] (throw (IllegalArgumentException. (apply str "jolt.gpu: " msg))))

(defn- bind-extents
  "The caller's arguments, given, with the extents after them that their buffers'
  shapes give."
  [{:keys [kinds names shapes nargs]} given]
  (first
   (reduce (fn [[args from] [k ext d want]]
             (cond
               (integer? ext) (if (= ext want) [args from]
                                  (refuse "dimension " d " of " (names k) " must be " ext ", got " want))
               (nil? (args (second ext))) [(assoc args (second ext) want) (assoc from ext k)]
               (= want (args (second ext))) [args from]
               :else (let [nm (names (second ext))]
                       (refuse nm " is " (args (second ext)) (when-let [f (from ext)] (str " in " (names f)))
                               " and " want " in " (names k)))))
           [(into given (repeat (- (count kinds) nargs) nil)) {}]
           (for [[k exts] shapes
                 :let [dims (shape (given k))
                       _ (when-not (= (count dims) (count exts))
                           (refuse (names k) " must have " (count exts) " dimension(s), got a buffer of " (str/join "x" dims)))]
                 [d [ext want]] (map-indexed vector (map vector exts dims))]
             [k ext d want]))))

(defn- bind-args
  "The kernel's parameters for these arguments: the caller's, then the extents its
  buffers' shapes give. first-param: the index of args' first."
  [{:keys [kinds names shapes written flat] :as sig} first-param args temp!]
  (let [given (reduce (fn [given x]
                        (let [k (count given)]
                          (conj given (param-value (kinds k) (names k) (written k) temp! x))))
                      (if (zero? first-param) [] (vec (repeat first-param nil)))
                      args)]
    (dotimes [i (count flat)]
      (let [k (flat i) b (given k)]
        (when-not (or (nil? b) (contiguous? b))
          (refuse (names k) " is flat, and this view's elements are not next to each other; name its shape in the kernel, ^floats ["
                  (names k) " ...], or copy it"))))
    (if (seq shapes) (bind-extents sig given) given)))

(defn- eval-extent [code args]
  (if-not (vector? code)
    code
    (let [[op & more] code]
      (case op
        :p (nth args (first more))
        :len (length (nth args (first more)))
        (let [xs (map #(eval-extent % args) more)
              r (case op
                  :+ (apply +' xs) :* (apply *' xs) :- (apply -' xs) :inc (inc' (first xs)) :dec (dec' (first xs))
                  :quot (quot (first xs) (second xs)) :max (apply max xs) :min (apply min xs) :to-long (first xs))]
          (when-not (<= Long/MIN_VALUE r Long/MAX_VALUE) (throw (ArithmeticException. "integer overflow")))
          r)))))

(defn- admitted?
  "Whether the facts the fast copy rests on hold for these arguments."
  [{:keys [needs rels cells ranges axes]} args extents]
  (let [len (fn [i] (length (nth args i)))
        total (reduce *' extents)
        ext (fn [e] (if (integer? e) e (nth args (second e))))]
    (and (every? (fn [[i [lo hi]]] (<= lo (nth args i) hi)) ranges)
         (every? (fn [[i mx]] (> (len i) mx)) needs)
         (every? (fn [[i [what j] k]] (< (+' (if (= what :p) (nth args j) (len j)) k) (len i))) rels)
         (every? (fn [[i s]] (<= (*' s total) (len i))) cells)
         (every? (fn [[what a b e]]
                   (case what
                     :lt (< (+' (if (= :p (first a)) (nth args (second a)) (len (second a))) b) (ext e))
                     :above (< a (ext b))
                     :cell (<= (*' a (nth extents b)) (ext e))))
                 axes))))

(defn- dispatch!
  "Send a kernel with all its parameters, or give it to the enclosing batch."
  [kernel args]
  (let [extents (mapv #(eval-extent % args) (:extents kernel))]
    (doseq [w (:writes kernel)]
      (dotimes [j (count args)]
        (when (and (not= w j) (buffer? (nth args j)) (__overlap? (nth args w) (nth args j)))
          (refuse "this kernel writes " (nth (:names kernel) w) ", so it cannot "
                  (if (some #(.-view? ^Buffer (nth args %)) [w j]) "share memory with " "be the same buffer as ")
                  (nth (:names kernel) j)))))
    (when-not (some #(<= % 0) extents)
      (doseq [e extents]
        (when (> e Integer/MAX_VALUE)
          (throw (IllegalArgumentException. (str "jolt.gpu: an extent is at most Integer/MAX_VALUE, got " e)))))
      (let [variant (if (or (nil? (:checked kernel)) (admitted? (:guard kernel) args extents)) :fast :checked)
            item {:kernel kernel :pipeline (pipeline-for kernel variant) :args args :extents extents}
            {:keys [items lock scopes]} *batch*
            ;; the uses of the buffers go to the batch, or to finish!, in one step
            ;; with their taking
            collected (scope/masked
                       (acquire-all! (filterv buffer? args))
                       (or (when items (swap! items #(when % (conj % (assoc item :scopes scopes)))))
                           ;; the batch has ended, though its last kernels may be running
                           (if lock (locking lock (finish! #(vector item))) (finish! #(vector item)))))]
        (when (>= (count collected) max-batch) (flush!))))
    nil))

(defn __run
  "Dispatch a compiled kernel (what the kernel macro calls)."
  [kernel args]
  (scope/holding
   (fn [temp!] (dispatch! kernel (bind-args kernel 0 args temp!)))))

;; --- the macros -------------------------------------------------------------------------------

(defn- compiled [ck fast?]
  (let [code (lower/lower ck fast?)]
    {:msl (msl/emit code) :spirv (spirv/words->hex (spirv/emit code))}))

(defn- signature
  "What bind-args wants to know of a checked kernel's parameters. By a parameter's
  place: its :names and :kinds, and whether it is :written; :flat has the places
  of the buffers that name no shape."
  [{:keys [params nargs shapes writes]}]
  (let [kinds (mapv (fn [{:keys [type]}]
                      (case type :long :i64 :double :f32 :bool :bool
                            ({:float :float :int8 :byte :int :int :int64 :long} (ast/elem-type type))))
                    params)]
    {:names (mapv (comp str :name) params)
     :kinds kinds
     :nargs nargs
     :shapes shapes
     :writes (vec writes)
     :written (mapv #(contains? writes %) (range (count params)))
     :flat (into [] (comp (remove (set (map first shapes))) (filter #(widths (kinds %)))) (range nargs))}))

(defn compile-kernel
  "Check and compile a kernel given as data: what the kernel macro embeds in the
  program, holding its Metal source and SPIR-V."
  ([params ranges body] (compile-kernel params ranges body nil))
  ([params ranges body form]
   (let [ck (check/check-kernel params ranges body form)
         fast (compiled ck true)
         checked (compiled ck false)]
     (assoc (signature ck)
            :id (str (hash (:msl fast)) "/" (hash (:msl checked)) "/" (count (:msl fast)))
            :extents (mapv :code (:dims ck))
            :guard (:guard ck)
            :layout (lower/block-layout (:params ck) (count (:dims ck)))
            :fast fast
            ;; nil when no check was left out
            :checked (when (not= fast checked) checked)))))

(defn- plain [params] (mapv #(with-meta (if (vector? %) (first %) %) nil) params))

(defmacro kernel
  "Run body on the GPU for every index of ranges: [i n], [y h x w] or
  [z d y h x w]. params names the locals it reads, each hinted ^long ^float
  ^boolean ^floats ^bytes ^ints or ^longs, a buffer with a shape as ^floats [a n k].
  Answers nil when every iteration is done (or
  at once inside a batch). See the namespace's documentation."
  [params ranges & body]
  (binding [ast/*line* (:line (meta &form))]
    `(__run '~(compile-kernel params ranges body &form) ~(plain params))))

(def ^:private folds
  {'+ {:step 'clojure.core/+ :long 0 :double 0.0}
   '* {:step 'clojure.core/* :long 1 :double 1.0}
   'max {:step 'clojure.core/max :long Long/MIN_VALUE :double ##-Inf}
   'min {:step 'clojure.core/min :long Long/MAX_VALUE :double ##Inf}})

;; how many partial results the device leaves for the CPU to combine
(def ^:private max-chunks 8192)

(defn- fold! [op extent kernel args temp!]
  (let [n (eval-extent extent args)
        long? (= :long (nth (:kinds kernel) 2))]
    (cond
      (> n Integer/MAX_VALUE)
      (throw (IllegalArgumentException. (str "jolt.gpu: an extent is at most Integer/MAX_VALUE, got " n)))
      (pos? n)
      (let [chunks (min n max-chunks)
            size (quot (+ n chunks -1) chunks)
            out (temp! #(allocate (if long? :long :float) [(quot (+ n size -1) size)]))]
        ;; what an enclosing batch collected goes first, in read
        (dispatch! kernel (into [n size out] (drop 3) args))
        (let [parts (read out)]
          (reduce (case op
                    + (if long? #(Math/addExact (long %1) (long %2)) +)
                    * (if long? #(Math/multiplyExact (long %1) (long %2)) *)
                    max max min min)
                  (map (if long? long double) parts))))
      (= op '+) (if long? 0 0.0)
      (= op '*) (if long? 1 1.0)
      :else (throw (IllegalArgumentException. (str "jolt.gpu: fold with " op " over no indexes"))))))

(defn __fold
  "Run a fold's kernel (what the fold macro calls): each chunk of the range into
  a partial result, and those combined here."
  [op extent kernel args]
  (scope/holding (fn [temp!] (fold! op extent kernel (bind-args kernel 3 args temp!) temp!))))

(defn- shift-params
  "Extent code whose parameters come k places later."
  [code k]
  (cond (not (vector? code)) code
        (#{:p :len} (first code)) (update code 1 + k)
        :else (into [(first code)] (map #(shift-params % k)) (rest code))))

(defn- hinted [form tag] (with-meta form {:tag tag}))
(defn- bounded
  "A long parameter the caller passes in lo..Integer/MAX_VALUE, so that no chunk's
  bounds can overflow."
  [sym lo]
  (with-meta sym {:tag 'long :jolt.gpu/range [lo Integer/MAX_VALUE]}))

(defn- read-only
  "[type signature] of an expression over ranges, [i n], that may only read its
  buffers, with the extent's code in the signature under :extent."
  [what params ranges expr types must form]
  (when-not (and (vector? ranges) (= 2 (count ranges)))
    (ast/fail form (str "gpu/" what " takes one index range, [i n]")))
  (let [probe (check/check-kernel params ranges [expr] form)
        t (:type (:body probe))]
    (when-not (types t) (ast/fail form (str "gpu/" what "'s " must)))
    (when (seq (:writes probe)) (ast/fail form (str "gpu/" what "'s expression may only read its buffers")))
    [t (assoc (signature probe) :extent (:code (first (:dims probe))))]))

(defmacro fold
  "Reduce expr over every index of [i n] with op, one of + * max min, on the GPU:
  what (reduce op (map (fn [i] expr) (range n))) answers, a long or a double.
  params are a kernel's; expr may only read. Float additions happen in another
  order than that reduce's, so the last digits can differ. + and * over no
  indexes answer their identity; max and min raise. Long + and * raise when a
  partial result overflows, which can be one the ordered reduce does not reach."
  [op params ranges expr]
  (binding [ast/*line* (:line (meta &form))]
    (let [op' (if (and (symbol? op) (= "clojure.core" (namespace op))) (symbol (name op)) op)
          f (or (folds op') (ast/fail &form (str "gpu/fold takes one of + * max min, got " op)))
          [t sig] (read-only "fold" params ranges expr #{:long :double} "expression must be a number" &form)
          extent (shift-params (:extent sig) 3)
          i (first ranges)
          [n size out c acc end] (map ast/hidden '[n size out chunk acc end])
          k (compile-kernel
             (into [(bounded n 1) (bounded size 1) (hinted out (if (= t :long) 'longs 'floats))] params)
             [c (list 'clojure.core/alength out)]
             [(list 'clojure.core/aset out c
                    (list 'clojure.core/let [end (list 'clojure.core/* (list 'clojure.core/inc c) size)]
                          (list 'loop* [i (list 'clojure.core/* c size) acc (t f)]
                                ;; both tests: (< i n) is the one a bounds
                                ;; check can be dropped for
                                (list 'if (list 'clojure.core/and (list 'clojure.core/< i n) (list 'clojure.core/< i end))
                                      (list 'recur (list 'clojure.core/inc i) (list (:step f) acc expr))
                                      acc))))]
             &form)]
      `(__fold '~op' '~extent '~k ~(plain params)))))

;; --- scans and packing --------------------------------------------------------------------------
;; The range is cut into chunks, and what depends on earlier chunks goes through one
;; short array with an element per chunk. No write here is excused from
;; jolt.gpu.check's rules, which two iterations writing to places only the data
;; decides would need: a chunk writes to a row of a matrix, the one its index has to
;; itself, and what is packed is fetched by the cell it goes to.
;; (test/native/proofs/gpu-scan.smt2)

;; the most chunks: one iteration goes through their partial results alone
(def ^:private scan-chunks 2048)

(defn- chunk-width [n]
  (max 64 (quot (+ n scan-chunks -1) scan-chunks)))
(defn- chunk-count [n w] (quot (+ n w -1) w))
(defn- chunk-plan [n] (let [w (chunk-width n)] [w (chunk-count n w)]))

(defn- in-rows
  "The m * w elements of flat buffer b from element `from`, as m rows of w: a view."
  [^Buffer b from m w]
  (let [stride (first (.-strides b))]
    (view b [m w] [(* w stride) stride] (* stride from))))

(defn- output!
  "out as a flat buffer, when it is one of these kinds."
  [what kinds out]
  (when-not (and (buffer? out) (some #{(.-kind ^Buffer out)} kinds))
    (throw (IllegalArgumentException.
            (str "jolt.gpu: " what " writes to a " (str/join " or " kinds) " buffer, got "
                 (if (or (nil? out) (buffer? out)) (pr-str out) (class out))))))
  (if (= 1 (count (shape out))) out (reshape out (length out))))

(defn- room! [what n out]
  (when (< (length out) n)
    (throw (IllegalArgumentException. (str "jolt.gpu: " what " has " n " elements to write, and out holds " (length out))))))

(defn- reading
  "f's answer, given what an expression's kernels take: how many indexes there
  are, its arguments with vectors made buffers, and the hold function for buffers
  of its own."
  [sig args f]
  (scope/holding
    (fn [temp!]
      (let [bound (bind-args sig 0 args temp!)
            n (max 0 (eval-extent (:extent sig) bound))]
        (when (> n Integer/MAX_VALUE)
          (throw (IllegalArgumentException. (str "jolt.gpu: an extent is at most Integer/MAX_VALUE, got " n))))
        (f n (subvec bound 0 (count args)) temp!)))))

(defn __scan!
  "Run a scan's kernels (what the scan! macro calls): each chunk but the last into
  a partial result, those into what each chunk starts from, and every chunk again
  from there."
  [{:keys [sig reduce-chunks scan-parts write-chunks]} init args out]
  (reading sig args
    (fn [n args temp!]
      (let [kind (first (:kinds scan-parts))
            out (output! "scan!" [(nth (:kinds write-chunks) 3)] out)
            _ (when-not (if (= :long kind) (integer? init) (number? init))
                (throw (IllegalArgumentException. (str "jolt.gpu: scan! over " (name kind) "s cannot start from " (pr-str init)))))
            ;; filling a :long buffer would keep a bigint's low 64 bits
            init (if (= :long kind) (long init) init)]
        (room! "scan!" n out)
        (when (pos? n)
          (let [w (chunk-width n) chunks (chunk-count n w) full (quot n w)
                send! (fn [kernel & given] (dispatch! kernel (bind-args kernel 0 (vec given) temp!)))
                ;; what a chunk that failed leaves unwritten is init, which f takes
                filled (fn [k] (temp! #(buffer kind (vec (repeat k init)))))
                from (filled chunks)
                write! (fn [chunk m w at]
                         (apply send! write-chunks n at (rows from chunk (+ chunk m)) (in-rows out at m w) args))]
            (batch
             (when (< 1 chunks)
               (let [parts (filled (dec chunks))]
                 (apply send! reduce-chunks n w parts args)
                 (send! scan-parts parts (in-rows from 0 1 chunks) init)))
             (when (pos? full) (write! 0 full w 0))
             ;; what does not fill a row is a matrix of one shorter row
             (when (< full chunks) (write! full 1 (- n (* full w)) (* full w))))))
        nil))))

(defmacro scan!
  "Set out's element i, for every index of [i n], to what f makes of init and expr
  at the indexes before i, in order: what (reductions f init xs) begins with, xs
  being (map (fn [i] expr) (range n)). With :inclusive true, expr at i is taken in
  too. Answers nil, at once inside a batch.

      (gpu/scan! + 0 [^bytes b] [i (alength b)] (if (= 34 (aget b i)) 1 0) ^ints quotes)

  params are a kernel's; expr may only read, and is a long or a float. f names a
  function a kernel can call, of two longs or two floats: + * max min bit-xor, or
  a helper written with defnative. It must be associative, which is not checked
  (see associates?); it need not be commutative. A float + is only nearly so, and
  the last digits can differ from those of reductions.

  out is a :long or :float buffer, whichever expr is. Hint it ^ints or ^bytes to
  store longs there; one that does not fit raises. It holds n elements or more,
  and may not share memory with a buffer expr reads. Without :inclusive, expr is
  not run for the last index, so [i (inc (alength xs))] puts the total after the
  sums. Long + and * raise when a partial result overflows, which can be one
  reductions does not reach. When a scan raises, out can hold anything."
  [f init params ranges expr out & options]
  (binding [ast/*line* (:line (meta &form))]
    (let [inclusive? (case (vec options) ([] [:inclusive false]) false [:inclusive true] true
                           (ast/fail &form "gpu/scan!'s one option is :inclusive true"))
          [t sig] (read-only "scan!" params ranges expr #{:long :double} "expression must be a number" &form)
          [number array] (if (= t :long) '[long longs] '[float floats])
          tag (or (:tag (meta out)) array)
          _ (when-not (contains? (if (= t :long) '#{longs ints bytes} '#{floats}) tag)
              (ast/fail &form (str "gpu/scan! cannot store " (name number) "s in a buffer hinted ^" tag)))
          [n w parts from start c end j l m acc a b o z begin] (map ast/hidden '[n w parts from start chunk end j l m acc a b out z init])
          i (first ranges)
          f-type (when (symbol? f)
                   (:type (:body (check/check-kernel [(hinted a number) (hinted b number)] [z 1] [(list f a b)] &form))))
          _ (when-not (= t f-type)
              (ast/fail &form (str "gpu/scan! takes the name of a function that makes a " number " of two " number "s, got " (pr-str f))))
          kernels
          {:sig sig
           :reduce-chunks
           (compile-kernel
            (into [(bounded n 1) (bounded w 1) (hinted parts array)] params)
            [c `(alength ~parts)]
            [`(let [~i (* ~c ~w) ~end (* (inc ~c) ~w)]
                ;; always so; it is the test a bounds check can be dropped for,
                ;; as it is in the loops
                (when (< ~i ~n)
                  (aset ~parts ~c (loop [~acc ~expr ~i (inc ~i)]
                                    (if (and (< ~i ~n) (< ~i ~end))
                                      (recur (~f ~acc ~expr) (inc ~i))
                                      ~acc)))))]
            &form)
           :scan-parts
           (compile-kernel
            [(hinted [parts l] array) (hinted [from 1 m] array) (hinted begin number)]
            [z 1]
            [`(loop [~j 0 ~acc ~begin]
                (when (< ~j ~l)
                  (let [~acc (~f ~acc (aget ~parts ~j))]
                    (aset ~from ~z (inc ~j) ~acc)
                    (recur (inc ~j) ~acc))))]
            &form)
           :write-chunks
           (assoc-in
            (compile-kernel
             (into [(bounded n 1) (bounded start 0) (hinted from array) (hinted [o m w] tag)] params)
             [c m]
             [`(loop [~j 0 ~i (+ ~start (* ~c ~w)) ~acc (aget ~from ~c)]
                 (when (and (< ~i ~n) (< ~j ~w))
                   ~(if inclusive?
                      `(let [~acc (~f ~acc ~expr)]
                         (aset ~o ~c ~j ~acc)
                         (recur (inc ~j) (inc ~i) ~acc))
                      `(do (aset ~o ~c ~j ~acc)
                           (when (< (inc ~j) ~w)
                             (recur (inc ~j) (inc ~i) (~f ~acc ~expr)))))))]
             &form)
            ;; what a refusal calls it
            [:names 3] "out")}]
      `(__scan! '~kernels ~init ~(plain params)
                ~(if (instance? clojure.lang.IObj out) (vary-meta out dissoc :tag) out)))))

(defn associates?
  "Whether f answers the same however three of xs are grouped, tried on every three:
  (f (f a b) c) = (f a (f b c)), which scan! needs of its function. A test with
  telling xs, not a proof. A float + fails it over its last digits."
  [f xs]
  (every? true? (for [a xs b xs c xs] (= (f (f a b) c) (f a (f b c))))))

(defmacro ^:private pack!
  "Set each cell of out to what is found there: cell k is number k - starts[c] of
  row c of found, c being the last chunk that starts at or before k. found is
  the 1-D n-cell buffer the chunk rows were written to, row c beginning at c*w
  (only the last row can be short), so the gather computes that offset and
  bounds-checks the flat index. Every index is checked, so starts and found that
  disagree raise."
  [starts width found out tag]
  (let [[s w f o m n total k c lo hi mid at] (map ast/hidden '[starts w found out m n total k chunk lo hi mid at])]
    `(let [~s ~starts ~w ~width ~f ~found ~o ~out]
       (kernel [~(hinted [s m] 'longs) ~(bounded w 1) ~(hinted [f n] 'ints) ~(hinted [o total] tag)]
               [~k ~total]
         (let [~c (loop [~lo 0 ~hi ~m]
                    (if (< (inc ~lo) ~hi)
                      (let [~mid (quot (+ ~lo ~hi) 2)]
                        (if (<= (aget ~s ~mid) ~k) (recur ~mid ~hi) (recur ~lo ~mid)))
                      ~lo))
               ~at (+ (* ~c ~w) (- ~k (aget ~s ~c)))]
           (aset ~o ~k (aget ~f ~at)))))))

(defn __keep-indices!
  "Run keep-indices!'s kernels (what the macro calls): each chunk's indexes into
  the front of a row of its own, and those one after another into out."
  [sig find-kept args out]
  (reading sig args
    (fn [n args temp!]
      (let [out (output! "keep-indices!" [:int :long] out)]
        (if (zero? n)
          0
          (let [[w chunks] (chunk-plan n)
                full (quot n w)
                rem (- n (* full w))
                counts (temp! #(buffer :long chunks))
                ;; found is n cells; the full rows are a [full w] view and the
                ;; last, when short, a [1 rem] view from full*w, so no view
                ;; advertises more cells than the buffer holds.
                found-root (temp! #(allocate :int [n]))]
            (when (pos? full)
              (dispatch! find-kept (bind-args find-kept 0
                                 (into [n 0 (rows counts 0 full) (in-rows found-root 0 full w)] args) temp!)))
            (when (pos? rem)
              (dispatch! find-kept (bind-args find-kept 0
                                 (into [n (* full w) (rows counts full chunks) (in-rows found-root (* full w) 1 rem)] args)
                                 temp!)))
            ;; the read runs what an enclosing batch collected, find-kept included
            (let [starts (vec (reductions + 0 (read counts))) total (peek starts)]
              (room! "keep-indices!" total out)
              (when (pos? total)
                (let [starts (temp! #(buffer :long (pop starts))) out (rows out 0 total)]
                  (if (= :int (.-kind ^Buffer out))
                    (pack! starts w found-root out ints)
                    (pack! starts w found-root out longs))))
              total)))))))

(defmacro keep-indices!
  "Put the indexes of [i n] at which test is true at the start of out, in order,
  and answer how many there are: what (keep-indexed (fn [i x] (when x i)) tests)
  holds. params are a kernel's; test may only read, and runs once for each index.
  out is an :int or a :long buffer. When it is too short to hold them this raises
  and writes nothing. The answer takes a trip to the device, so inside a batch the
  kernels before it run first."
  [params ranges test out]
  (binding [ast/*line* (:line (meta &form))]
    (let [[_ sig] (read-only "keep-indices!" params ranges test #{:bool} "test must be true or false" &form)
          [n start counts found m w c end k] (map ast/hidden '[n start counts found m w chunk end k])
          i (first ranges)
          find-kept (compile-kernel
                     (into [(bounded n 1) (bounded start 0) (hinted [counts m] 'longs) (hinted [found m w] 'ints)] params)
                     [c m]
                     [`(aset ~counts ~c
                             (let [~end (+ ~start (* (inc ~c) ~w))]
                               (loop [~i (+ ~start (* ~c ~w)) ~k 0]
                                 (if (and (< ~i ~n) (< ~i ~end))
                                   (recur (inc ~i) (if ~test (do (aset ~found ~c ~k ~i) (inc ~k)) ~k))
                                   ~k))))]
                     &form)]
      `(__keep-indices! '~sig '~find-kept ~(plain params) ~out))))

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
  (buffer :float coll) filled. The kinds are :float (32 bits), :int (32) and
  :long (64). read, read-into! and write! copy to and from Jolt arrays. A
  buffer is freed by close (it is Closeable); nothing frees one that is dropped.

  KERNELS. (kernel [params] [i n] body...) means (dotimes [i n] body...) with
  the iterations in any order and at the same time, and answers nil when all are
  done. Two and three dimensions are [y h x w] and [z d y h x w]. params names the
  locals the body reads, each hinted ^long, ^float (or ^double), ^boolean, or
  the buffers ^floats, ^ints, ^longs. An extent is long arithmetic over them.
  The body is the region subset, helpers written with jolt.native/defnative
  included, except that it creates no arrays, calls no C and does not recurse. A
  kernel takes at most 30 buffers.

  SAFETY, all of it without the caller's help:

  - Two iterations never touch one cell unless both only read it. A buffer the
    kernel writes may be indexed only by the iteration's own index, i, or
    (+ x (* y w)) over [y h x w], or that times a constant stride plus an offset
    below the stride. Anything else is a compile error, and passing one buffer
    both as a written parameter and as another raises.
  - An index out of bounds, long overflow, division by zero or a store that does
    not fit an int raises what a native region raises. Checks the range analysis
    can prove needless are left out; what depends on the arguments is checked
    once before the dispatch, and a call that fails it runs a fully checked
    copy. When several iterations fail, any one of them is reported, and the
    buffers hold whatever the others wrote.
  - A closed buffer raises, and one closed during a dispatch is freed after it.

  FLOATS are 32 bits wide in a kernel, whatever the hint: a double parameter or
  literal is rounded. + - * / and Math/sqrt round as float arithmetic does on the
  CPU, near enough (a device may flush subnormals to zero); sin, cos, exp, log
  and pow are the device's own, less exact than the CPU's. Longs are longs.

  COST. A dispatch that waits takes 0.1 to 0.3 ms before any arithmetic, nearly
  all of it the device waking up. Give each a lot of work, or put many in one
  batch, which sends them together:

      (gpu/batch (dotimes [_ 100] (step! a b) (step! b a)))

  fold reduces an expression over a range to one number:

      (gpu/fold + [^floats xs] [i (alength xs)] (* (aget xs i) (aget xs i)))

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
            [jolt.native.rt :as rt]))

;; --- the device ---------------------------------------------------------------------
;; A backend is a map:
;;   :name :backend
;;   :alloc    (fn [bytes]) -> {:ptr cpu-address :address gpu-address ...} or nil
;;   :free     (fn [alloc])
;;   :pipeline (fn [{:msl :spirv}]) -> what :submit takes as :pipeline
;;   :submit   (fn [block-alloc [{:pipeline :offset :buffers :grid :ndims}]])
;;             runs them in order, each seeing the last one's writes, and waits
;;   :fetch    (fn [alloc bytes f]), needed only where :alloc answers :slow? true,
;;             memory the CPU reads slowly: calls (f cpu-address offset n) with a
;;             fast copy of each piece in turn, or answers false when it cannot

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
  (select-keys @the-device [:backend :name]))

(defn available?
  "Whether this process can run kernels."
  []
  (try (boolean @the-device) (catch Throwable _ false)))

;; --- buffers --------------------------------------------------------------------------

(def ^:private widths {:float 4 :int 4 :long 8})
(def ^:private ctypes {:float :float :int :int32 :long :int64})

(declare flush!)

(defn- release!
  "Take back one use of a buffer's memory, freeing it at the last one after a
  close. state: {:uses n :closed bool}."
  [state alloc closing?]
  (let [[old new] (swap-vals! state (fn [s] (if closing?
                                              (assoc s :closed true)
                                              (update s :uses dec))))]
    (when (and (:closed new) (zero? (:uses new)) (not= old new))
      ((:free @the-device) alloc))))

(deftype Buffer [kind length alloc state]
  java.io.Closeable
  (close [_] (when alloc (release! state alloc true)) nil)
  clojure.lang.Counted
  (count [_] length)
  Object
  (toString [_] (str "#<gpu " (name kind) " buffer of " length (when (:closed @state) ", closed") ">")))

(defmethod print-method Buffer [b w] (.write ^java.io.Writer w (str b)))

(defn buffer? [x] (instance? Buffer x))

(defn- acquire! [^Buffer b]
  (let [s (swap! (.-state b) (fn [s] (if (:closed s) s (update s :uses inc))))]
    (when (:closed s) (throw (IllegalStateException. "jolt.gpu: this buffer is closed")))
    b))
(defn- let-go! [^Buffer b] (when (.-alloc b) (release! (.-state b) (.-alloc b) false)))

(defn- using
  "f's answer, with the memory of buffer b kept while it runs."
  [^Buffer b f]
  (acquire! b)
  (try (f (:ptr (.-alloc b))) (finally (let-go! b))))

(defn length
  "How many elements buffer b holds."
  [^Buffer b]
  (.-length b))

(defn- allocate [kind n]
  (when-not (widths kind)
    (throw (IllegalArgumentException. (str "jolt.gpu: a buffer is :float, :int or :long, got " (pr-str kind)))))
  (when-not (<= 0 n Integer/MAX_VALUE)
    (throw (IllegalArgumentException. (str "jolt.gpu: a buffer's length is 0 to Integer/MAX_VALUE, got " n))))
  (let [bytes (* (widths kind) (max 1 n))
        ;; a driver may refuse an empty buffer; the length says it is one
        a (or ((:alloc @the-device) bytes)
              (throw (OutOfMemoryError. (str "jolt.gpu: no memory for a buffer of " bytes " bytes"))))]
    (Buffer. kind n a (atom {:uses 0 :closed false}))))

(defn write!
  "Copy array (or collection) xs into buffer b from its start. Inside a batch, the
  kernels before it run first."
  [^Buffer b xs]
  (flush!)
  (let [kind (.-kind b)
        arr (cond (and (= kind :float) (or (instance? (Class/forName "[F") xs) (instance? (Class/forName "[D") xs))) xs
                  (and (= kind :int) (instance? (Class/forName "[I") xs)) xs
                  (and (= kind :long) (instance? (Class/forName "[J") xs)) xs
                  :else (case kind :float (float-array xs) :int (int-array xs) :long (long-array xs)))]
    (when (< (.-length b) (count arr))
      (throw (IllegalArgumentException. (str "jolt.gpu: " (count arr) " elements do not fit a buffer of " (.-length b)))))
    (using b (fn [p] (ffi/write-array p (ctypes kind) arr)))
    b))

;; below this many bytes, reading slow memory costs less than a trip to the device
(def ^:private fetch-min 16384)

(defn- copy-out! [^Buffer b arr]
  (using b
    (fn [p]
      (let [type (ctypes (.-kind b)) width (widths (.-kind b)) n (.-length b) bytes (* width n)]
        (when-not (and (:slow? (.-alloc b)) (>= bytes fetch-min)
                       ((:fetch @the-device) (.-alloc b) bytes
                        (fn [q offset size] (ffi/read-into! q type arr 0 (quot offset width) (quot size width)))))
          (ffi/read-into! p type arr 0 0 n)))))
  arr)

(defn read-into!
  "Copy buffer b into arr, an array of the buffer's length at least. Answers arr."
  [^Buffer b arr]
  (flush!)
  (when (< (count arr) (.-length b))
    (throw (IllegalArgumentException. (str "jolt.gpu: a buffer of " (.-length b) " does not fit an array of " (count arr)))))
  (copy-out! b arr))

(defn read
  "A fresh float-array, int-array or long-array with buffer b's elements. Inside a
  batch, the kernels before it run first."
  [^Buffer b]
  (flush!)
  (copy-out! b (case (.-kind b) :float (float-array (.-length b)) :int (int-array (.-length b)) :long (long-array (.-length b)))))

(defn buffer
  "A buffer of kind :float, :int or :long: of n zeroes, or holding an array's or
  collection's elements. Close it when done."
  [kind n-or-data]
  (let [n? (integer? n-or-data)
        data (if (or n? (.isArray (class n-or-data))) n-or-data (vec n-or-data))
        b (allocate kind (if n? data (count data)))]
    (try
      (if n?
        (using b (fn [p]
                   (let [z (long-array (min 8192 (inc (quot (* (widths kind) data) 8))))
                         bytes (* (widths kind) data)]
                     (loop [off 0]
                       (when (< off bytes)
                         (let [k (min (* 8 (count z)) (- bytes off))]
                           ;; whole longs, then a last 32-bit element
                           (if (= 4 k)
                             (ffi/write p :int32 0 off)
                             (ffi/write-array p :int64 z off 0 (quot k 8)))
                           (recur (+ off (if (= 4 k) 4 (* 8 (quot k 8)))))))))))
        (write! b data))
      b
      (catch Throwable t (.close ^java.io.Closeable b) (throw t)))))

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
        cached (fn [] (let [e (@pipelines k)] (when (and e (= msl (:msl e))) (:pipeline e))))]
    (or (cached)
        (locking pipeline-lock
          (or (cached)
              (let [p ((:pipeline @the-device) code)]
                (swap! pipelines assoc k {:msl msl :pipeline p})
                p))))))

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
    (let [[what i] (if (keyword? key) [key] key)
          arg (when (#{:ptr :len :p} what) (nth args i))]
      (case what
        (:flag :code) (ffi/write p :uint32 0 offset)
        (:a :b) (ffi/write p :int64 0 offset)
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
        (if (= 20 code)
          (throw (IllegalArgumentException. (str "Value out of range for int: " a)))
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

(defn- finish! [items]
  (when (seq items)
    (try (run-items! items) (finally (drop-items! items)))))

(defn- take-items! [items] (first (swap-vals! items #(when % []))))
(defn- end-batch! [items] (first (reset-vals! items nil)))

(defn flush!
  "Run what the enclosing batch has collected so far, and wait for it, and for
  what another thread of the batch is running."
  []
  (when-let [{:keys [items lock]} *batch*]
    (locking lock (finish! (take-items! items))))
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
        (try (binding [*batch* (update outer :scopes conj token)] (f))
             (catch Throwable t (drop-scope! items token) (throw t))))
      (let [items (atom []) lock (Object.)
            r (try (binding [*batch* {:items items :lock lock :scopes #{token}}] (f))
                   (catch Throwable t (drop-items! (end-batch! items)) (throw t)))]
        (locking lock (finish! (end-batch! items)))
        r))))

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

(defn- param-value [kind name x]
  (case kind
    :i64 (long x)
    :f32 (double x)
    :bool (if (boolean? x) x (throw (IllegalArgumentException. (str "jolt.gpu: " name " must be a boolean, got " (pr-str x)))))
    (if (and (buffer? x) (= kind (.-kind ^Buffer x)))
      x
      (throw (IllegalArgumentException.
              (str "jolt.gpu: " name " must be a " kind " buffer, got "
                   (if (or (nil? x) (buffer? x)) (pr-str x) (class x))))))))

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
  [{:keys [needs rels cells ranges]} args extents]
  (let [len (fn [i] (length (nth args i)))
        total (reduce *' extents)]
    (and (every? (fn [[i [lo hi]]] (<= lo (nth args i) hi)) ranges)
         (every? (fn [[i mx]] (> (len i) mx)) needs)
         (every? (fn [[i [what j] k]] (< (+' (if (= what :p) (nth args j) (len j)) k) (len i))) rels)
         (every? (fn [[i s]] (<= (*' s total) (len i))) cells))))

(defn __run
  "Dispatch a compiled kernel (what the kernel macro calls)."
  [kernel args]
  (let [args (mapv param-value (:kinds kernel) (:names kernel) args)
        extents (mapv #(eval-extent % args) (:extents kernel))]
    (doseq [w (:writes kernel) j (range (count args))]
      (when (and (not= w j) (identical? (nth args w) (nth args j)))
        (throw (IllegalArgumentException.
                (str "jolt.gpu: this kernel writes " (nth (:names kernel) w) ", so it cannot be the same buffer as "
                     (nth (:names kernel) j))))))
    (when-not (some #(<= % 0) extents)
      (doseq [e extents]
        (when (> e Integer/MAX_VALUE)
          (throw (IllegalArgumentException. (str "jolt.gpu: an extent is at most Integer/MAX_VALUE, got " e)))))
      (let [variant (if (or (nil? (:checked kernel)) (admitted? (:guard kernel) args extents)) :fast :checked)
            item {:kernel kernel :pipeline (pipeline-for kernel variant) :args args :extents extents}
            held (volatile! [])]
        (try (doseq [a args :when (buffer? a)] (acquire! a) (vswap! held conj a))
             (catch Throwable t (run! let-go! @held) (throw t)))
        (let [{:keys [items lock scopes]} *batch*
              collected (when items (swap! items #(when % (conj % (assoc item :scopes scopes)))))]
          (cond collected (when (>= (count collected) max-batch) (flush!))
                ;; the batch has ended, though its last kernels may be running
                lock (locking lock (finish! [item]))
                :else (finish! [item])))))
    nil))

;; --- the macros -------------------------------------------------------------------------------

(defn- compiled [ck fast?]
  (let [code (lower/lower ck fast?)]
    {:msl (msl/emit code) :spirv (spirv/words->hex (spirv/emit code))}))

(defn compile-kernel
  "Check and compile a kernel given as data: what the kernel macro embeds in the
  program, holding its Metal source and SPIR-V."
  ([params ranges body] (compile-kernel params ranges body nil))
  ([params ranges body form]
   (let [ck (check/check-kernel params ranges body form)
         fast (compiled ck true)
         checked (compiled ck false)]
     {:id (str (hash (:msl fast)) "/" (hash (:msl checked)) "/" (count (:msl fast)))
      :names (mapv (comp str :name) (:params ck))
      :kinds (mapv #(case (:type %) :long :i64 :double :f32 :bool :bool
                          [:ref :float] :float [:ref :int] :int [:ref :int64] :long)
                   (:params ck))
      :extents (mapv :code (:dims ck))
      :writes (vec (:writes ck))
      :guard (:guard ck)
      :layout (lower/block-layout (:params ck) (count (:dims ck)))
      :fast fast
      ;; nil when no check was left out
      :checked (when (not= fast checked) checked)})))

(defn- plain [params] (mapv #(with-meta % nil) params))

(defmacro kernel
  "Run body on the GPU for every index of ranges: [i n], [y h x w] or
  [z d y h x w]. params names the locals it reads, each hinted ^long ^float
  ^boolean ^floats ^ints or ^longs. Answers nil when every iteration is done (or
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

(defn __fold
  "Run a fold's kernel (what the fold macro calls): each chunk of the range into
  a partial result, and those combined here."
  [op extent kernel args]
  (let [args (mapv param-value (drop 3 (:kinds kernel)) (drop 3 (:names kernel)) args)
        n (eval-extent extent args)
        long? (= :long (nth (:kinds kernel) 2))]
    (cond
      (> n Integer/MAX_VALUE)
      (throw (IllegalArgumentException. (str "jolt.gpu: an extent is at most Integer/MAX_VALUE, got " n)))
      (pos? n)
      (let [chunks (min n max-chunks)
            size (quot (+ n chunks -1) chunks)]
        (with-open [out (allocate (if long? :long :float) (quot (+ n size -1) size))]
          ;; what an enclosing batch collected goes first, in read
          (__run kernel (into [n size out] args))
          (let [parts (read out)]
            (reduce (case op
                      + (if long? #(Math/addExact (long %1) (long %2)) +)
                      * (if long? #(Math/multiplyExact (long %1) (long %2)) *)
                      max max min min)
                    (map (if long? long double) parts)))))
      (= op '+) (if long? 0 0.0)
      (= op '*) (if long? 1 1.0)
      :else (throw (IllegalArgumentException. (str "jolt.gpu: fold with " op " over no indexes"))))))

(defmacro fold
  "Reduce expr over every index of [i n] with op, one of + * max min, on the GPU:
  what (reduce op (map (fn [i] expr) (range n))) answers, a long or a double.
  params are a kernel's; expr may only read. Float additions happen in another
  order than that reduce's, so the last digits can differ. + and * over no
  indexes answer their identity; max and min raise. Long + and * raise when a
  partial result overflows, which can be one the ordered reduce does not reach."
  [op params ranges expr]
  (binding [ast/*line* (:line (meta &form))]
    (let [op' (if (= "clojure.core" (namespace op)) (symbol (name op)) op)
          f (or (folds op') (ast/fail &form (str "gpu/fold takes one of + * max min, got " op)))
          _ (when-not (and (vector? ranges) (= 2 (count ranges)))
              (ast/fail &form "gpu/fold takes one index range, [i n]"))
          probe (check/check-kernel params ranges [expr] &form)
          t (:type (:body probe))
          _ (when-not (#{:long :double} t) (ast/fail &form "gpu/fold's expression must be a number"))
          _ (when (seq (:writes probe)) (ast/fail &form "gpu/fold's expression may only read its buffers"))
          i (first ranges)
          [n size out c acc end] (map gensym ["n" "size" "out" "chunk" "acc" "end"])
          hinted (fn [s tag] (with-meta s {:tag tag}))
          ;; __fold passes both in 1..Integer/MAX_VALUE, so no chunk's bounds
          ;; can overflow
          sized (fn [s] (with-meta s {:tag 'long :jolt.gpu/range [1 Integer/MAX_VALUE]}))
          k (compile-kernel
             (into [(sized n) (sized size) (hinted out (if (= t :long) 'longs 'floats))] params)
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
      `(__fold '~op' '~(:code (first (:dims probe))) '~k ~(plain params)))))

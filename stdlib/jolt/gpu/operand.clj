(ns jolt.gpu.operand
  "What jolt.gpu.matrix, jolt.gpu.linalg and jolt.gpu.backprop share: the shapes
  of operands that are buffers or nested vectors, refusals, buffers made for the
  time of a call or for its answer, and elementwise kernels. Not an API: call
  those namespaces.

  who is the name of the namespace that raises."
  (:require [clojure.walk :as walk]
            [jolt.gpu :as gpu]
            [jolt.native.ast :as ast]
            [jolt.scope :as scope]))

(defn- illegal! [who & msg]
  (throw (IllegalArgumentException. (apply str who ": " msg))))

;; --- shapes ----------------------------------------------------------------------

(defn- extents [who x]
  (cond (sequential? x) (let [ds (distinct (map #(extents who %) x))]
                          (when (next ds) (illegal! who "the rows of a matrix must have the same length"))
                          (into [(count x)] (first ds)))
        (number? x) []
        :else (illegal! who "an operand is a number, a vector, a vector of vectors, or a buffer, and has no "
                        (if (nil? x) "nil" (class x)) " in it")))

(defn dims
  "The shape of a buffer or of nested vectors; [] of a number."
  [who x]
  (if (gpu/buffer? x) (gpu/shape x) (extents who x)))

(defn shown
  "Shape ds as an error message has it."
  [ds]
  (if (seq ds) (apply str (interpose "x" ds)) "a number"))

(defn refusal [what & ds] (str what " cannot take " (apply str (interpose " and " (map shown ds)))))

(defn fit!
  "Raise unless ok; what is the operation and xs its operands."
  [who ok what & xs]
  (when-not ok (illegal! who (apply refusal what (map #(dims who %) xs)))))

(defn writable!
  "Raise unless x, which the operation what writes and calls nm, is a buffer."
  [who what nm x]
  (when-not (gpu/buffer? x) (illegal! who what " writes " nm ", so it must be a buffer")))

;; --- buffers ---------------------------------------------------------------------

(defn on-gpu? [& xs] (boolean (some gpu/buffer? xs)))

(defn fresh-all
  "A new :float buffer for each of shapes, all of them given to f, which fills them."
  [shapes f]
  (scope/keeping
   (fn [hold]
     (let [bs (mapv (fn [extents] (hold #(apply gpu/buffer :float extents))) shapes)]
       (apply f bs)
       bs))))

(defn fresh
  "A new :float buffer of these extents, given to f, which fills it."
  [extents f]
  (peek (fresh-all [extents] f)))

(defn with-buffers
  "f of xs with the vectors among them made buffers, which are closed after it: a
  batch keeps their memory until its kernels are done."
  [xs f]
  (scope/holding
   (fn [hold] (apply f (mapv (fn [x] (if (gpu/buffer? x) x (hold #(gpu/buffer :float x)))) xs)))))

;; --- elementwise -----------------------------------------------------------------

(defn each
  "f over the numbers of vectors of one shape."
  [f x & ys]
  (if (sequential? x) (apply mapv (partial each f) x ys) (apply f x ys)))

(defn dense? [x] (or (not (gpu/buffer? x)) (gpu/contiguous? x)))

(defn cube
  "x, of three dimensions at most, with three."
  [x]
  (if (gpu/buffer? x)
    (gpu/__pad x 3)
    (let [rank (count (dims "jolt.gpu" x))]
      (when (> rank 3)
        (throw (IllegalArgumentException.
                 (str "jolt.gpu: expects at most 3 dimensions, got " rank))))
      (nth (iterate vector x) (- 3 rank)))))

(defmacro cells!
  "For every cell of bufs, buffers of one shape, set out's to the value of expr,
  in which a buffer's name is its element: [out expr ...]. Runs over the elements
  in order, or, when one is a view with gaps, over three dimensions."
  [scalars bufs sets]
  (let [element (into {} (map (juxt identity ast/hidden)) bufs)
        outs (partition 2 sets)
        read? (set (filter symbol? (tree-seq coll? seq (map second outs))))
        body (fn [idx]
               `(let [~@(mapcat (fn [b] [(element b) `(aget ~b ~@idx)]) (filter read? bufs))]
                  ~@(for [[out expr] outs] `(aset ~out ~@idx ~(walk/postwalk-replace element expr)))))
        [i j k d h w] (map ast/hidden '[i j k d h w])
        floats (fn [v] (with-meta v {:tag 'floats}))]
    `(if (and ~@(map (fn [b] `(dense? ~b)) bufs))
       (gpu/kernel [~@scalars ~@(map floats bufs)] [~i (alength ~(ffirst outs))] ~(body [i]))
       (let [~@(mapcat (fn [b] [b `(cube ~b)]) bufs)]
         (gpu/kernel [~@scalars ~@(map (fn [b] (floats [b d h w])) bufs)] [~i ~d ~j ~h ~k ~w] ~(body [i j k]))))))

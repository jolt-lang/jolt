(ns jolt.gpu.lower
  "A checked kernel (jolt.gpu.check) to structured three-address code, which
  jolt.gpu.msl and jolt.gpu.spirv print. What a kernel means is decided here,
  once: the bounds and overflow checks, the JVM's long division, casts and
  comparisons. The two printers only spell the operations.

  An atom is [:t n type] (a temporary, defined once) or [:k type value]; a type
  is :i64, :f32, :bool, :i32 or :u32. The statements:

    [:def atom op arg ...]    [:var n type]            [:set n atom]
    [:if atom [then] [else]]  [:loop [body]] (forever) [:break] [:continue]
    [:fail code a b]          (record the first failure, end the iteration)
    [:store array u32 value]  (the array by parameter index)

  :break and :continue end their block and mean the innermost loop, which is all
  loop/recur needs: a recur is in tail position, so it can only name the loop
  it is directly in.

  A vector literal has no statement of its own: its value is a vector of its
  elements' values, each an atom or such a vector again (a tree), and an if or a
  loop that has one keeps every number in a variable of its own."
  (:require [jolt.native.ast :as ast]
            [jolt.native.range :as ranges]))

(defn f32-bits
  "The bits of the 32-bit float nearest v; past its range, an infinity's."
  [v]
  (bit-and 0xffffffff (Float/floatToRawIntBits (.floatValue (double v)))))

(def ^:dynamic *code* nil)       ; statements of the block being built
(def ^:dynamic *vars* nil)      ; every [:var n type], hoisted to the top
(def ^:dynamic *n* nil)         ; name counter
(def ^:dynamic *facts* nil)     ; range facts, nil for the fully checked copy
(def ^:dynamic *arrays* nil)    ; array binding id -> [param-index elem]
(def ^:dynamic *defs* nil)      ; temporary number -> [op arg ...]
(def ^:dynamic *veil* nil)      ; delay: the atom veil xors with, once asked for

(def ^:dynamic *extents* nil)   ; array binding id -> [atom per dimension]
(def ^:dynamic *strides* nil)   ; array binding id -> [u32 atom per dimension]

;; failure codes: jolt.native.rt's where the failure is a region's
(def codes {:oob 1 :overflow 2 :div-zero 3 :long-range 5 :mod-zero 9 :int-range 20 :byte-range 21})

(defn- stmt! [s] (swap! *code* conj s) nil)
(defmacro ^:private block [& body]
  `(binding [*code* (atom [])] ~@body @*code*))
(defn- num! [] (swap! *n* inc))
(defn- def! [t op & args]
  (let [a [:t (num!) t]]
    (swap! *defs* assoc (second a) (into [op] args))
    (stmt! (into [:def a op] args))
    a))
(defn- var! [t] (let [n (num!)] (swap! *vars* conj [:var n t]) n))

(defn- k [t v] [:k t v])
(defn- i64 [v] (k :i64 v))
(def ^:private zero (k :i64 0))
(defn- type-of
  "The type of a value's atom, or the tree of a vector's; nil for no value."
  [t]
  (if (ast/tuple? t) (mapv type-of (rest t)) (case t :long :i64 :double :f32 :bool :bool nil)))
(defn- tree?
  "Whether x is a tree of atoms, variables or types rather than one of them."
  [x]
  (and (vector? x) (not (#{:t :k} (first x)))))
(defn- tmap
  "f over the leaves of trees of one shape."
  [f x & ys]
  (if (tree? x) (apply mapv #(apply tmap f %&) x ys) (apply f x ys)))
(defn- atype [a] (if (= :t (first a)) (nth a 2) (second a)))

(defn- as-f32 [a]
  (cond (= :f32 (atype a)) a
        (= :k (first a)) (k :f32 (double (nth a 2)))
        :else (def! :f32 :i2f a)))

(defn- fail-if!
  "Record failure code with operands a and b when c holds."
  [c code a b]
  (stmt! [:if c [[:fail (codes code) a b]] []]))

(defn- proven? [node what] (get-in *facts* [(:id node) what]))

;; --- longs ---------------------------------------------------------------------

(defn- both [a b] (def! :bool :and a b))
(defn- either [a b] (def! :bool :or a b))
(defn- select [t c a b] (def! t :select c a b))

(defn- within?
  "Whether lo <= a <= hi, by one unsigned comparison: below lo, a - lo wraps to a
  huge one. Mesa's software driver on LLVM 15 answers false to an int read from a
  buffer being at most Integer/MAX_VALUE."
  [a lo hi]
  (def! :bool :not (def! :bool :uge (def! :i64 :isub a (i64 lo)) (i64 (inc (- hi lo))))))
(defn- small?
  "Whether a fits 32 bits, where a product cannot overflow."
  [a]
  (within? a ranges/imin ranges/imax))

(defn- check-product!
  "Raise on overflow of a * b. Never by dividing the product back: LLVM turns
  that into a multiply-with-overflow, which crashes Apple's shader compiler.

  By a constant, a's bounds decide. Otherwise, unless both are small, the
  magnitudes multiply in 32-bit halves: with both high halves set the product is
  past 2^64; else the one cross product plus the low product's carry is the
  high half. (test/native/proofs/gpu-product.smt2)"
  [a b r]
  (let [[a b] (if (= :k (first a)) [b a] [a b])
        c (when (= :k (first b)) (nth b 2))
        op (fn [o x y] (def! :i64 o x y))
        hi (fn [x] (op :ushr x (i64 32)))
        lo (fn [x] (op :iand x (i64 0xffffffff)))
        some? (fn [x] (def! :bool :ine x zero))
        magnitude (fn [x] (select :i64 (def! :bool :ilt x zero) (op :isub zero x) x))
        overflow! (fn [bad] (fail-if! bad :overflow zero zero))]
    (cond
      (#{0 1} c) nil
      (= -1 c) (overflow! (def! :bool :ieq a (i64 ranges/lmin)))
      c (let [x (quot ranges/lmin c) y (quot ranges/lmax c)]
          (overflow! (either (def! :bool :ilt a (i64 (min x y))) (def! :bool :igt a (i64 (max x y))))))
      :else
      (stmt! [:if (def! :bool :not (both (small? a) (small? b)))
              (block
               (let [ma (magnitude a) mb (magnitude b)
                     cross (op :iadd (op :imul (hi ma) (lo mb)) (op :imul (lo ma) (hi mb)))
                     high (op :iadd cross (hi (op :imul (lo ma) (lo mb))))
                     ;; the magnitude is under 2^64 here; 2^63 itself is MIN's
                     over (both (some? (op :ushr high (i64 31)))
                                (def! :bool :not (def! :bool :ieq r (i64 ranges/lmin))))
                     ;; ... and r = MIN is right only for a negative product
                     wrong-min (both (def! :bool :ieq r (i64 ranges/lmin))
                                     (def! :bool :ige (op :ixor a b) zero))]
                 (overflow! (either (both (some? (hi ma)) (some? (hi mb)))
                                    (either (some? (hi cross))
                                            (either (some? (hi high)) (either over wrong-min)))))))
              []]))))

(defn- long-op
  "a op b, raising on overflow unless proven not to."
  [op a b proven]
  (let [r (def! :i64 (case op :+ :iadd :- :isub :* :imul) a b)]
    (when-not proven
      (case op
        ;; the sign of r is wrong exactly when it differs from both operands'
        ;; (for a - b, from a's while a's and b's differ)
        :+ (fail-if! (def! :bool :ilt (def! :i64 :iand (def! :i64 :ixor a r) (def! :i64 :ixor b r)) zero)
                     :overflow zero zero)
        :- (fail-if! (def! :bool :ilt (def! :i64 :iand (def! :i64 :ixor a b) (def! :i64 :ixor a r)) zero)
                     :overflow zero zero)
        :* (check-product! a b r)))
    r))

(defn- divide
  "Java's a / b for b not 0: MIN / -1 wraps to MIN."
  [a b]
  (let [m1 (def! :bool :ieq b (i64 -1))]
    (select :i64 m1 (def! :i64 :isub zero a)
            (def! :i64 :idiv a (select :i64 m1 (i64 1) b)))))

(defn- quot-rem [node a b]
  (let [p (:prim node)]
    (fail-if! (def! :bool :ieq b zero) (if (= p :mod) :mod-zero :div-zero) zero zero)
    (let [q (divide a b)]
      (if (= p :quot)
        q
        ;; from the quotient: Vulkan leaves a remainder of negatives undefined.
        ;; MIN - (MIN * -1) wraps to 0, which is Java's MIN % -1
        (let [m (def! :i64 :isub a (def! :i64 :imul q b))]
          (if (= p :rem)
            m
            ;; mod: m, or m + b when m is not 0 and has not b's sign
            (select :i64 (both (def! :bool :ine m zero) (def! :bool :ilt (def! :i64 :ixor m b) zero))
                    (def! :i64 :iadd m b) m)))))))

(defn- double->long
  "RT.longCast: NaN is 0, 2^63 itself is MAX, past either end raises. Every
  comparison is with a power of two, which a 32-bit float holds exactly."
  [d]
  (let [hi (k :f32 9223372036854775808.0) lo (k :f32 -9223372036854775808.0)
        nan (def! :bool :isnan d)
        in (both (def! :bool :fge d lo) (def! :bool :flt d hi))
        top (def! :bool :feq d hi)
        ok (either nan (either in top))]
    (fail-if! (def! :bool :not ok) :long-range (def! :i64 :fbits d) zero)
    (select :i64 in (def! :i64 :f2i (select :f32 in d (k :f32 0.0)))
            (select :i64 top (i64 ranges/lmax) zero))))

;; --- floats --------------------------------------------------------------------

(defn- sign-bit?
  "Whether float a is negative, -0.0 included. By the bit: Mesa's software driver
  on LLVM 15 answers false for the bits, as a long, being below 0."
  [a]
  (def! :bool :ine (def! :i64 :iand (def! :i64 :fbits a) (i64 0x80000000)) zero))

(defn- fmath
  "A Math call. GLSL leaves pow undefined for a negative base (or 0 to a power
  not above 0) and atan2 undefined at the origin, so those are spelled out, as
  is where Java's pow is NaN and C's is 1."
  [f args]
  (let [m (fn [op & as] (apply def! :f32 op as))
        z (k :f32 0.0) one (k :f32 1.0) inf (k :f32 ##Inf)
        negate-if (fn [c v] (select :f32 c (m :fneg v) v))]
    (case f
      ("sqrt" "sin" "cos" "tan" "exp" "log" "floor" "ceil") (m (keyword f) (first args))
      "atan2" (let [[y x] args
                    origin (both (def! :bool :feq x z) (def! :bool :feq y z))]
                (select :f32 origin
                        (negate-if (sign-bit? y) (select :f32 (sign-bit? x) (k :f32 Math/PI) z))
                        (m :atan2 y (select :f32 origin one x))))
      "pow"
      (let [[x y] args
            neg (def! :bool :flt x z)
            x0 (def! :bool :feq x z)
            y0 (def! :bool :feq y z)
            whole (def! :bool :feq (m :floor y) y)
            half (m :fmul y (k :f32 0.5))
            odd (both whole (def! :bool :fne (m :floor half) half))
            ax (m :abs x)
            r (select :f32 x0
                      (select :f32 (def! :bool :fgt y z) z inf)
                      (m :pow (select :f32 x0 one ax) y))
            nan (either (either (def! :bool :isnan x) (def! :bool :isnan y))
                        ;; a finite negative base to a fraction, and 1 or -1 to
                        ;; an infinite power
                        (either (both (both neg (def! :bool :not whole)) (def! :bool :fne ax inf))
                                (both (def! :bool :feq ax one) (def! :bool :feq (m :abs y) inf))))]
        (select :f32 y0 one
                (select :f32 nan (k :f32 ##NaN) (negate-if (both (sign-bit? x) odd) r)))))))

(defn- fextreme
  "Math.max and min: NaN when either operand is, and 0.0 above -0.0."
  [op a b]
  (let [first? (def! :bool op a b)
        ;; equal operands differ only when they are zeros of two signs
        first? (if (some #(and (= :k (first %)) (not (zero? (nth % 2)))) [a b])
                 first?
                 (let [neg (sign-bit? a)]
                   (either first? (both (def! :bool :feq a b) (if (= op :fgt) (def! :bool :not neg) neg)))))]
    (select :f32 (def! :bool :isnan a) a
            (select :f32 (def! :bool :isnan b) b
                    (select :f32 first? a b)))))

;; --- expressions ----------------------------------------------------------------

(declare value tail)

(defn- compare-op [p t]
  (case p
    :< (if (= t :i64) :ilt :flt) :<= (if (= t :i64) :ile :fle)
    :> (if (= t :i64) :igt :fgt) :>= (if (= t :i64) :ige :fge)
    :num= (if (= t :i64) :ieq :feq)))

(defn- prim [node args]
  (let [p (:prim node) long? (= :long (:type node)) [a b] args
        ok (fn [i] (get (proven? node :no-ov) i))]
    (case p
      (:+ :- :*)
      (if (nil? b)
        a
        (first (reduce (fn [[acc i] x]
                         [(if (and (= :i64 (atype acc)) (= :i64 (atype x)))
                            (long-op p acc x (ok i))
                            (def! :f32 (case p :+ :fadd :- :fsub :* :fmul) (as-f32 acc) (as-f32 x)))
                          (inc i)])
                       [a 0] (rest args))))
      :div (let [fs (map as-f32 args)]
             (reduce #(def! :f32 :fdiv %1 %2) (if (next fs) fs (cons (k :f32 1.0) fs))))
      :neg (if long?
             (do (when-not (ok 0) (fail-if! (def! :bool :ieq a (i64 ranges/lmin)) :overflow zero zero))
                 (def! :i64 :isub zero a))
             (def! :f32 :fneg a))
      (:inc :dec) (if long?
                    (long-op (if (= p :inc) :+ :-) a (i64 1) (ok 0))
                    (def! :f32 (if (= p :inc) :fadd :fsub) a (k :f32 1.0)))
      (:quot :rem :mod) (quot-rem node a b)
      (:< :<= :> :>= :num=)
      (let [cs (map (fn [[x y]]
                      (let [t (if (= :i64 (atype x) (atype y)) :i64 :f32)
                            [x y] (if (= t :i64) [x y] [(as-f32 x) (as-f32 y)])]
                        (def! :bool (compare-op p t) x y)))
                    (partition 2 1 args))]
        (if (empty? cs) (k :bool true) (reduce both cs)))
      (:eq :ne) (def! :bool (case (atype a) :i64 (if (= p :eq) :ieq :ine) :f32 (if (= p :eq) :feq :fne)
                                  :bool (if (= p :eq) :beq :bne))
                      a b)
      (:zero? :pos? :neg?)
      (let [t (atype a)]
        (def! :bool (compare-op (case p :zero? :num= :pos? :> :neg? :<) t) a (k t (if (= t :i64) 0 0.0))))
      :not (def! :bool :not a)
      (:bit-and :bit-or :bit-xor)
      (reduce #(def! :i64 (case p :bit-and :iand :bit-or :ior :bit-xor :ixor) %1 %2) args)
      :bit-not (def! :i64 :ixor a (i64 -1))
      (:bit-shift-left :bit-shift-right :unsigned-bit-shift-right)
      (def! :i64 (case p :bit-shift-left :shl :bit-shift-right :shr :unsigned-bit-shift-right :ushr)
            a (def! :i64 :iand b (i64 63)))
      (:max :min :jmax :jmin)
      (let [gt (#{:max :jmax} p)]
        (reduce (fn [x y] (if long?
                            (select :i64 (def! :bool (if gt :igt :ilt) x y) x y)
                            (fextreme (if gt :fgt :flt) x y)))
                args))
      (:abs :jabs)
      (if long?
        (do (when (and (= p :abs) (not (ok 0)))
              (fail-if! (def! :bool :ieq a (i64 ranges/lmin)) :overflow zero zero))
            (select :i64 (def! :bool :ilt a zero) (def! :i64 :isub zero a) a))
        (def! :f32 :abs a))
      :to-double (as-f32 a)
      :to-long (if (= :i64 (atype a)) a (double->long a)))))

(defn- index-values [node env]
  (if (:args node) (mapv #(value % env) (:args node)) (value (:idx node) env)))

(defn- index!
  "A checked index into array node arr, as a u32. With an index per dimension
  each is checked against its own extent; the cell they name together, the sum of
  each times its stride, is then one of the buffer's, at most Integer/MAX_VALUE
  elements in, so 32 bits find it. (test/native/proofs/gpu-axes.smt2)"
  [node idx]
  (let [id (:binding (:arr node)) [arr _] (*arrays* id)
        ;; one comparison: a negative index is a huge unsigned one
        check! (fn [idx len] (fail-if! (def! :bool :uge idx len) :oob idx len))]
    (if-not (:args node)
      (do (when-not (proven? node :in-bounds) (check! idx (def! :i64 :len arr)))
          [arr (def! :u32 :i2u idx)])
      (let [exts (*extents* id) ok (proven? node :axes) u32 (fn [op a b] (def! :u32 op a b))]
        (dorun (map-indexed (fn [d i] (when-not (nth ok d false) (check! i (exts d)))) idx))
        [arr (reduce #(u32 :uadd %1 %2)
                     (mapv (fn [i stride] (u32 :umul (def! :u32 :i2u i) stride)) idx (*strides* id)))]))))

;; the variables that hold a value: a tree of {:var n :type t}
(defn- var-tree [t] (tmap (fn [t] {:var (var! t) :type t}) t))
(defn- load-vars [v] (tmap (fn [{:keys [var type]}] (def! type :load var)) v))
(defn- set-vars! [v a]
  (tmap (fn [{:keys [var type]} a] (stmt! [:set var (if (= :f32 type) (as-f32 a) a)])) v a)
  nil)

(defn- bind-value
  "env with a let or loop initializer bound: a temporary for a let."
  [env {:keys [id init]}]
  (assoc env id (value init env)))

(defn- pure-atom? [node] (#{:const :local} (:op node)))

(defn- value
  "Emit node for its value: an atom, or nil for one that has none."
  [node env]
  (case (:op node)
    :const (when-let [t (type-of (:type node))] (k t (:val node)))
    :local (let [b (env (:binding node))]
             (tmap (fn [b] (if (:var b) (def! (:type b) :load (:var b)) b)) b))
    :tuple (mapv #(value % env) (:args node))
    :tget (let [[v idx] (mapv #(value % env) (:args node))]
            ;; a let's name for a constant past the end fails when it runs
            (if (and (= :k (first idx)) (< -1 (nth idx 2) (count v)))
              (nth v (nth idx 2))
              (let [n (i64 (count v))]
                (when-not (proven? node :in-bounds)
                  (fail-if! (def! :bool :uge idx n) :oob idx n))
                (reduce (fn [acc [j x]]
                          (let [here (def! :bool :ieq idx (i64 j))]
                            (tmap (fn [x acc] (select (atype x) here x acc)) x acc)))
                        (first v) (rest (map-indexed vector v))))))
    :let (value (:body node) (reduce bind-value env (:bindings node)))
    :do (do (run! #(value % env) (:statements node)) (value (:ret node) env))
    :if (let [t (type-of (:type node)) c (value (:test node) env)]
          (if (and (keyword? t) (pure-atom? (:then node)) (pure-atom? (:else node)))
            (select t c (value (:then node) env) (value (:else node) env))
            (let [v (when t (var-tree t))
                  branch (fn [n] (block (let [a (value n env)] (when v (set-vars! v a)))))]
              (stmt! [:if c (branch (:then node)) (branch (:else node))])
              (when v (load-vars v)))))
    :loop (let [t (type-of (:type node))
                v (when t (var-tree t))
                inits (reduce bind-value env (:bindings node))
                vars (mapv (fn [b] (var-tree (type-of (:type (:init b))))) (:bindings node))
                env (reduce (fn [e [b r]] (assoc e (:id b) r)) env (map vector (:bindings node) vars))]
            (doseq [[b r] (map vector (:bindings node) vars)]
              (set-vars! r (inits (:id b))))
            (stmt! [:loop (block (tail (:body node) env vars v))])
            (when v (load-vars v)))
    :prim (prim node (mapv #(value % env) (:args node)))
    :math (fmath (:fn node) (mapv #(as-f32 (value % env)) (:args node)))
    :alength (def! :i64 :len (first (*arrays* (:binding (:arr node)))))
    :aget (let [[arr i] (index! node (index-values node env))]
            (def! (type-of (:type node)) :aload arr i))
    :aset (let [idx (index-values node env)
                v (value (:val node) env)
                v (if (= :double (:type node)) (as-f32 v) v)
                [arr i] (index! node idx)]
            (case (second (*arrays* (:binding (:arr node))))
              :int (fail-if! (def! :bool :not (small? v)) :int-range v zero)
              :int8 (fail-if! (def! :bool :not (within? v -128 127)) :byte-range v zero)
              nil)
            (stmt! [:store arr i v])
            v)))

(defn- veil
  "What a recur gives long loop variable v, hidden from the shader compiler when
  v accumulates: v plus something that changes as the loop runs. LLVM replaces
  the loop that sums its counter with the sum's formula, whose product takes more
  than 64 bits, and Apple's compiler crashes on that (from Metal's source and from
  MoltenVK's alike). The zero it is xored with is one only the running kernel
  knows. A step that is a constant, or was computed before the loop, has a formula
  that fits and is left as it is: that is the loop's counter."
  [v a]
  (letfn [(temp [x] (when (= :t (first x)) (@*defs* (second x))))
          (v? [x] (= [:load v] (temp x)))
          ;; the variables are numbered just before the loop's body is
          (fixed? [x] (or (= :k (first x)) (and (= :t (first x)) (< (second x) v))))
          (step? [[op x y]] (or (= op :load)
                                (and (= op :iadd) (or (and (v? x) (fixed? y)) (and (v? y) (fixed? x))))
                                (and (= op :isub) (v? x) (fixed? y))))
          ;; each value once: one that is used twice by each step of a long chain
          ;; would be come to 2^steps times
          (reaches? [seen x]
            (and (vector? x) (not (@seen x))
                 (do (vswap! seen conj x)
                     (or (v? x) (and (not (fixed? x)) (boolean (some #(reaches? seen %) (rest (temp x)))))))))]
    (if (or (fixed? a) (step? (temp a)) (not (reaches? (volatile! #{}) a)))
      a
      (def! :i64 :ixor a @*veil*))))

(defn- tail
  "Emit node as the rest of a loop's body: a recur sets the loop's variables and
  goes round, a value sets result (when there is one) and leaves."
  [node env vars result]
  (case (:op node)
    :let (tail (:body node) (reduce bind-value env (:bindings node)) vars result)
    :do (do (run! #(value % env) (:statements node)) (tail (:ret node) env vars result))
    :if (let [c (value (:test node) env)
              branch (fn [n] (block (tail n env vars result)))]
          (stmt! [:if c (branch (:then node)) (branch (:else node))]))
    :recur (let [as (mapv (fn [v n]
                            (tmap (fn [{:keys [var type]} a] (if (= :i64 type) (veil var a) a)) v (value n env)))
                          vars (:args node))]
             ;; every argument is a temporary by now, so the order is free
             (dorun (map set-vars! vars as))
             (stmt! [:continue]))
    (let [a (value node env)]
      (when result (set-vars! result a))
      (stmt! [:break]))))

;; --- the parameter block ----------------------------------------------------------

(defn block-layout
  "The parameter block the caller fills for a dispatch, whose head is the
  dispatch's status: [{:key :type :offset}] and :size. Eight-byte fields first,
  so every field is aligned.

    :flag u32 (set by the first failure)  :code u32  :a i64  :b i64
    [:ptr k] the address of array k (Vulkan)   [:len k] its length
    [:p k] a scalar parameter                  [:ext d] dimension d's extent
    [:stride k d] how far apart array k's elements along its dimension d are"
  [params ndims]
  (let [idx (map-indexed vector params)
        arrays (map first (filter (comp ast/array-type? :type second) idx))
        of (fn [t] (map first (filter #(= t (:type (second %))) idx)))
        fields (concat [[:flag :u32 4] [:code :u32 4] [:a :i64 8] [:b :i64 8]]
                       (map (fn [i] [[:ptr i] :ptr 8]) arrays)
                       (map (fn [i] [[:len i] :i64 8]) arrays)
                       (map (fn [i] [[:p i] :i64 8]) (of :long))
                       (map (fn [d] [[:ext d] :i64 8]) (range ndims))
                       (map (fn [i] [[:p i] :f32 4]) (of :double))
                       (map (fn [i] [[:p i] :u32 4]) (of :bool))
                       (for [[i p] idx d (range (or (ast/rank (:type p)) 0))] [[:stride i d] :u32 4]))
        [out size] (reduce (fn [[out off] [key t n]] [(conj out {:key key :type t :offset off}) (+ off n)])
                           [[] 0] fields)]
    {:fields out :size (* 8 (quot (+ size 7) 8))}))

(defn lower
  "The checked kernel's code: {:vars [[:var n type]] :body [statement]
  :arrays [[param-index elem]] :writes :ndims :layout}. fast? leaves out the
  checks the range facts make needless, for calls the guard admits."
  [{:keys [params dims body facts writes shapes]} fast?]
  (binding [*vars* (atom []) *n* (atom 0) *facts* (when fast? facts) *defs* (atom {})
            *veil* (delay [:t (num!) :i64])
            *arrays* (into {} (keep-indexed (fn [i p] (when (ast/array-type? (:type p))
                                                        [(:id p) [i (ast/elem-type (:type p))]])))
                           params)]
    (let [code (block
                (let [env (as-> {} e
                            (reduce (fn [e [i p]]
                                      (if-let [t (type-of (:type p))] (assoc e (:id p) (def! t :param i)) e))
                                    e (map-indexed vector params))
                            (reduce (fn [e [d dim]] (assoc e (:id dim) (def! :i64 :index d)))
                                    e (map-indexed vector dims))
                            (reduce (fn [e [d dim]] (if (:lim dim) (assoc e (:lim dim) (def! :i64 :extent d)) e))
                                    e (map-indexed vector dims)))]
                  (binding [*extents* (into {} (for [[k exts] shapes]
                                                 [(:id (params k))
                                                  (mapv #(if (integer? %) (i64 %) (env (:id (params (second %))))) exts)]))
                            ;; read once, up here: a loop would read them again
                            *strides* (into {} (for [[k exts] shapes]
                                                 [(:id (params k)) (mapv #(def! :u32 :stride k %) (range (count exts)))]))]
                    (value body env))))]
      {:vars @*vars* :arrays (vec (sort (vals *arrays*))) :writes writes
       :ndims (count dims) :layout (block-layout params (count dims))
       ;; an extent is at most Integer/MAX_VALUE, so its top bits are 0
       :body (if (realized? *veil*)
               (let [ext [:t (num!) :i64]]
                 (into [[:def ext :extent 0] [:def @*veil* :shr ext (i64 62)]] code))
               code)})))

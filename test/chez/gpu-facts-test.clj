;; Whether what is claimed about a kernel holds for what it computes. The fast copy of
;; a kernel leaves out the checks that jolt.gpu.check and jolt.native.range proved
;; idle, so a wrong proof reads past a buffer or wraps a sum, and nothing says so.
;; Here the checked form of a kernel is interpreted with exact integers, for arguments
;; that the fast copy's guard admits:
;;   - a long is in the interval claimed for its expression, and under each of its
;;     symbolic bounds;
;;   - a check that is left out is one that passes.
;; No GPU takes part, and a buffer is only a shape, so one of 2^31 - 1 elements costs
;; nothing.
;;
;; First a kernel for each rule, with arguments at the edge of what it allows, then
;; random kernels.
;;
;; Run: bin/jolt run test/chez/gpu-facts-test.clj [seed [kernels]]
(ns gpu-facts-test
  (:require [jolt.gpu :as gpu]
            [jolt.gpu.check :as check]
            [jolt.native :refer [defnative]]
            [jolt.native.ast :as ast]
            [jolt.native.range :as ranges]))

(def failures (atom 0))
(defn fail! [& msg] (swap! failures inc) (println "FAIL" (apply str (interpose " " msg))))

;; --- interpreting a checked kernel ---------------------------------------------------

(def lmin Long/MIN_VALUE)
(def lmax Long/MAX_VALUE)
(def imax Integer/MAX_VALUE)
(def two64 18446744073709551616N)

(def looked-at "How many claims of each sort were held against a value." (atom {}))
(def steps-left (atom 0))

(defn wrong! [claim node & data]
  (throw (ex-info (str "wrong " claim " at " (pr-str (:form node)) ": " (apply pr-str data)) {:end :wrong})))
(defn end! [why] (throw (ex-info (str why) {:end why})))
(defn hold!
  "The kernel goes on when ok. When not, its check raises, unless it was left out."
  [claim proven? ok node & data]
  (when proven? (swap! looked-at update claim (fnil inc 0)))
  (when-not ok (if proven? (apply wrong! claim node data) (end! :raises))))

(defn wrap [x]
  (let [m (mod x two64)] (long (if (> m lmax) (- m two64) m))))
(defn power [k] (reduce *' (repeat k 2)))
(defn exact
  "x, the exact result of a step of long arithmetic."
  [node proven? x]
  (hold! "overflow" proven? (<= lmin x lmax) node x)
  x)

(defn prim [node facts [a b :as args]]
  (let [proven (:no-ov (facts (:id node)))
        long? (= :long (:type node))
        shift (when (integer? b) (bit-and b 63))]
    (case (:prim node)
      (:+ :- :*) (let [f ({:+ +' :- -' :* *'} (:prim node))]
                   (first (reduce (fn [[x k] y] [(if long? (exact node (get proven k) (f x y)) (f (double x) (double y))) (inc k)])
                                  [a 0] (rest args))))
      :neg (if long? (exact node (first proven) (-' a)) (- a))
      :inc (if long? (exact node (first proven) (inc' a)) (inc a))
      :dec (if long? (exact node (first proven) (dec' a)) (dec a))
      :abs (if long? (exact node (first proven) (if (neg? a) (-' a) a)) (Math/abs (double a)))
      :jabs (if long? (wrap (if (neg? a) (-' a) a)) (Math/abs (double a)))
      :div (reduce #(/ (double %1) (double %2)) (if (next args) args (cons 1.0 args)))
      (:quot :rem :mod) (if (zero? b)
                          (end! :raises)
                          (case (:prim node) :quot (wrap (quot (bigint a) b)) :rem (rem a b) :mod (mod a b)))
      (:< :<= :> :>= :num=) (apply ({:< < :<= <= :> > :>= >= :num= ==} (:prim node)) args)
      :eq (= a b) :ne (not= a b) :not (not a)
      :zero? (zero? a) :pos? (pos? a) :neg? (neg? a)
      :bit-and (reduce bit-and args) :bit-or (reduce bit-or args) :bit-xor (reduce bit-xor args) :bit-not (bit-not a)
      :bit-shift-left (wrap (*' a (power shift)))
      :bit-shift-right (bit-shift-right a shift)
      :unsigned-bit-shift-right (if (zero? shift) a (long (quot (mod (bigint a) two64) (power shift))))
      (:max :jmax) (reduce max args) (:min :jmin) (reduce min args)
      :to-double (double a)
      :to-long (cond (integer? a) a (<= -9e18 a 9e18) (long a) :else (end! :raises)))))

(def edges
  "The elements of a buffer, over and over."
  {:float [0.0 1.5 -2.0 1e30]
   :byte [0 1 2 3 -1 -128 127 7]
   :int [0 1 2 3 4 5 -1 -2 7 imax Integer/MIN_VALUE 100]
   :long [0 1 2 3 4 5 -1 -2 7 lmax lmin 2147483648]})

(defn interpret
  "The value of the kernel's body for env, which has the parameters, the indexes and
  their extents by id. claims: {node-id [[interval bounds] ...]}."
  [{:keys [body facts]} claims env]
  (letfn [(within [env node v]
            (doseq [[interval bounds] (claims (:id node))]
              (when interval
                (hold! "interval" true (<= (interval 0) v (interval 1)) node v interval))
              (doseq [[[kind id] k] bounds
                      :let [base (cond-> (env id) (= kind :len) :length)]
                      :when base]
                (hold! "symbolic bound" true (<= v (+' base k)) node v base k)))
            v)
          (cell [env node]
            (let [{:keys [dims strides length] :as buffer} (env (:binding (:arr node)))
                  fact (facts (:id node))]
              (if-let [args (:args node)]
                (let [index (mapv #(value env %) args)]
                  (dorun (map (fn [i n proven?] (hold! "index of a shape" proven? (< -1 i n) node index dims))
                              index dims (concat (:axes fact) (repeat false))))
                  [buffer (reduce +' (map *' index strides))])
                (let [i (value env (:idx node))]
                  (hold! "index" (:in-bounds fact) (< -1 i length) node i length)
                  [buffer i]))))
          (bind [env bindings] (reduce (fn [env {:keys [id init]}] (assoc env id (value env init))) env bindings))
          (value [env node]
            (when (neg? (swap! steps-left dec)) (end! :long))
            (let [v (compute env node)]
              (if (and (= :long (:type node)) (integer? v)) (within env node v) v)))
          (compute [env node]
            (case (:op node)
              :const (:val node)
              :local (env (:binding node))
              :tuple (mapv #(value env %) (:args node))
              :tget (let [[v i] (mapv #(value env %) (:args node))]
                      (hold! "index of a vector" (:in-bounds (facts (:id node))) (< -1 i (count v)) node i)
                      (nth v i))
              :let (value (bind env (:bindings node)) (:body node))
              :do (do (run! #(value env %) (:statements node)) (value env (:ret node)))
              :if (value env (if (value env (:test node)) (:then node) (:else node)))
              :loop (let [ids (map :id (:bindings node))]
                      (loop [env (bind env (:bindings node))]
                        (let [v (value env (:body node))]
                          (if (::recur v) (recur (into env (map vector ids (::recur v)))) v))))
              :recur {::recur (mapv #(value env %) (:args node))}
              :prim (prim node facts (mapv #(value env %) (:args node)))
              :alength (:length (env (:binding (:arr node))))
              :aget (let [[{:keys [elements]} k] (cell env node)] (nth elements (mod k (count elements))))
              :aset (let [v (value env (:val node))] (cell env node) v)))]
    (value env body)))

;; --- a kernel and its arguments ----------------------------------------------------------

(defn analyze
  "A kernel's checked form, with :claims, what the walk over it answers for its longs
  once each loop around them has settled."
  [params ranges body]
  (let [claims (atom {}) rng ranges/rng]
    (with-redefs [ranges/rng (fn [node env]
                               (let [r (rng node env)]
                                 (when (and ranges/*facts* (= :long (:type node)))
                                   (swap! claims update (:id node) (fnil conj []) [r (#'ranges/ubs env node)]))
                                 r))]
      (let [kernel (check/check-kernel params ranges [body] nil)]
        (assoc kernel :claims @claims)))))

(defn argument
  "What parameter p gets: a buffer of the shape x, or x."
  [p x]
  (if (vector? x)
    (gpu/->Buffer ({:float :float :int8 :byte :int :int :int64 :long} (ast/elem-type (:type p)))
                  x (#'gpu/row-major x) true (reduce *' x) nil (atom {:uses 0 :closed false}) false)
    x))

(defn seen-by-kernel [x turn]
  (if (gpu/buffer? x)
    (let [^jolt.gpu.Buffer b x all (edges (.-kind b)) k (mod turn (count all))]
      {:dims (gpu/shape b) :strides (.-strides b) :length (gpu/length b) :elements (into (subvec all k) (subvec all 0 k))})
    x))

(defn ends
  "How a kernel's iterations end for these arguments, buffers being given by their
  shapes: nil when no kernel would run, :checked when the guard leaves them to the
  copy with every check, else what `picks` of the extents ended with, one of :fast,
  :raises, :long and the message of a wrong claim."
  [kernel args turn picks]
  (let [args (try (#'gpu/bind-args (#'gpu/signature kernel) 0 (map argument (:params kernel) args) nil)
                  (catch IllegalArgumentException _ nil))
        extents (when args
                  (try (mapv #(#'gpu/eval-extent (:code %) args) (:dims kernel)) (catch ArithmeticException _ nil)))]
    (cond
      (not (and extents (every? #(<= 1 % imax) extents))) nil
      (not (#'gpu/admitted? (:guard kernel) args extents)) [:checked]
      :else
      (vec (for [index (picks extents)]
             (let [env (merge (zipmap (map :id (:params kernel)) (map #(seen-by-kernel % turn) args))
                              (zipmap (map :id (:dims kernel)) index)
                              (zipmap (map :lim (:dims kernel)) extents))]
               (reset! steps-left 4000)
               (try (interpret kernel (:claims kernel) env) :fast
                    (catch clojure.lang.ExceptionInfo e
                      (case (:end (ex-data e)) nil (throw e) :wrong (str (ex-message e) ", at " index) (:end (ex-data e)))))))))))

;; --- a kernel for each rule -----------------------------------------------------------------

(defn all-of [extents] (reduce (fn [is n] (for [i is j (range n)] (conj i j))) [[]] extents))
(defn rule
  "outcomes: arguments, and how the kernel's iterations end for them, in turns."
  [what params ranges body & outcomes]
  (let [kernel (analyze params ranges body)]
    (doseq [[args want] (partition 2 outcomes)
            :let [got (distinct (ends kernel args 0 all-of))]]
      (when-not (= want got) (fail! what (pr-str args) "want" (pr-str want) "got" (pr-str got))))))

(rule "abs of the least long" '[^longs o ^long u] '[i 1] '(aset o i (abs u))
      [[1] lmin] [:raises] [[1] (inc lmin)] [:fast])
(rule "- of the least long" '[^longs o ^long u] '[i 1] '(aset o i (- u))
      [[1] lmin] [:raises] [[1] (inc lmin)] [:fast])
(rule "dec of what is below n" '[^longs [o n]] '[i n] '(aset o i (dec i))
      [[4]] [:fast])
(rule "a mask that may be negative" '[^longs o ^long u ^long m] '[i 1] '(aset o i (bit-and u (min 3 m)))
      [[1] 100 -1] [:fast] [[1] 100 7] [:fast])
(rule "mod by what may be negative" '[^longs o ^long u ^long m] '[i 1] '(aset o i (mod u m))
      [[1] 4 -3] [:fast] [[1] -4 3] [:fast] [[1] 4 0] [:raises])
(rule "rem of what may be negative" '[^longs o ^long u] '[i 1] '(aset o i (rem u 5))
      [[1] -4] [:fast] [[1] 4] [:fast])
(rule "an int element" '[^longs [o n] ^ints [a n]] '[i n] '(aset o i (aget a i))
      [[12] [12]] [:fast])
(rule "a comparison that is false" '[^longs [o n] ^long p] '[i n] '(aset o i (if (< n p) 0 p))
      [[4] 4] [:fast])
(rule "<= and not <" '[^longs [o n] ^long p] '[i n] '(aset o i (if (<= p n) p 0))
      [[4] 4] [:fast])
(rule "both branches of an if" '[^longs o ^long u] '[i 1] '(aset o i (if (< u 5) 1 100))
      [[1] 4] [:fast] [[1] 5] [:fast])
(rule "a sum over a loop's trips" '[^longs o] '[i 1] '(aset o i (loop [j 0 s 0] (if (< j 5) (recur (inc j) (+ s 2)) s)))
      [[1]] [:fast])
(rule "what a recur passes" '[^longs o] '[i 1] '(aset o i (loop [j 0 s 0] (if (< j 3) (recur (inc j) (- 5 s)) s)))
      [[1]] [:fast])
(rule "a bound that holds for a loop variable's first value only" '[^longs [o n]] '[i n]
      '(aset o i (loop [j i k 0] (if (< k 3) (recur (+ j 5) (inc k)) j)))
      [[2]] [:fast])
(rule "a loop variable that is an array's length at first" '[^longs [o n] ^longs a] '[i n]
      '(aset o i (loop [m (alength a) k 0] (if (< k 3) (recur (+ m 5) (inc k)) (if (< i m) (aget a i) 0))))
      [[4] [4]] [:fast] [[4] [2]] [:checked])
(rule "nth" '[^longs o ^long u] '[i 1] '(aset o i (nth [1 2 4] (bit-and u 3)))
      [[1] 2] [:fast] [[1] 3] [:raises])
(rule "an index of a buffer that may be empty" '[^longs o ^longs a] '[i 1] '(aset o i (aget a 0))
      [[1] [1]] [:fast] [[1] [0]] [:checked])
(rule "the largest of several indexes" '[^longs o ^longs a] '[i 1] '(aset o i (bit-xor (aget a 4) (aget a 1)))
      [[1] [5]] [:fast] [[1] [4]] [:checked])
(rule "an index and a constant extent" '[^longs o ^longs [a 3] ^long u] '[i 1] '(aset o i (aget a (bit-and u 3)))
      [[1] [3] 2] [:fast] [[1] [3] 3] [:raises])
(rule "an index and an extent" '[^longs o ^longs [a m] ^long u] '[i 1] '(aset o i (aget a (bit-and u 3)))
      [[1] [4] 3] [:fast] [[1] [3] 3] [:checked])
(rule "an index below one extent, and another" '[^longs [o n] ^longs [a m]] '[i n] '(aset o i (aget a (inc i)))
      [[2] [3]] [:fast] [[2] [2]] [:checked])

;; --- random kernels ---------------------------------------------------------------------------

(def seed (parse-long (or (first *command-line-args*) "1")))
(def kernels (parse-long (or (second *command-line-args*) "100")))
(def state (atom (+ 12345 (* 7919 seed))))
(defn rnd [n] (mod (bit-shift-right (swap! state #(mod (+ (* % 1103515245) 12345) 2147483648)) 8) n))
(defn pick [xs] (nth xs (rnd (count xs))))
(defn percent? [n] (< (rnd 100) n))
(defn fresh [prefix] (symbol (str prefix (rnd 1000000))))

(defnative clamped [x y] (if (< x y) (dec x) (max 0 (dec y))))
(defnative aget-or [xs i d] (if (and (<= 0 i) (< i (alength xs))) (aget xs i) d))
(defnative before [i n] (let [j (dec i)] (if (< j 0) (dec n) j)))
(defnative low-bits [xs n] (loop [j 0 s 0] (if (< j n) (recur (inc j) (+ s (bit-and 7 (aget xs j)))) s)))
(defnative in-order [x y] (if (< x y) [x y] [y x]))

(def flat '[a b])
(def shaped '[[m n k] [q k n] [r 3 n]])
(def small [0 1 2 3 4 5 -1 -2 -3])
(def large [7 8 10 63 64 255 256 1000 1048575 1048576 1048577 2147483646 2147483647 2147483648 -2147483648 4294967296
            1152921504606846975 4611686018427387904 lmax (dec lmax) lmin (inc lmin)])

(defn plain [vars] (cond (percent? 70) (pick vars) (percent? 80) (pick small) :else (pick large)))
(defn extent [] (if (percent? 60) (list 'alength (pick flat)) (pick '[n k])))
(defn near
  "What the analysis has symbolic bounds for: a variable or a length, give or take."
  [vars]
  (case (int (rnd 9))
    (0 1 2) (pick vars)
    (3 4) (list (pick '[inc dec]) (pick vars))
    5 (list (pick '[+ -]) (pick vars) (pick small))
    6 (extent)
    7 (list (pick '[inc dec]) (extent))
    8 (plain vars)))

(declare expr)
(defn test-expr [vars depth]
  (case (int (rnd (if (pos? depth) 11 7)))
    (0 1 2 3) (list (pick '[< <= > >=]) (near vars) (near vars))
    4 (list (pick '[< <= > >= = not=]) (pick vars) (pick small))
    5 (list '<= 0 (pick vars))
    6 (list '< (pick vars) (extent))
    (7 8) (list (pick '[and and or]) (test-expr vars (dec depth)) (test-expr vars (dec depth)))
    9 (list 'not (test-expr vars (dec depth)))
    10 (list (pick '[< <=]) (expr vars (dec depth)) (near vars))))

(defn aget-expr [vars depth]
  (let [index #(cond (percent? 15) (pick [0 1 2 3 4 7]) (percent? 60) (near vars) :else (expr vars depth))]
    (if (percent? 50)
      (list 'aget (pick flat) (index))
      (let [[a & extents] (pick shaped)] (list* 'aget a (repeatedly (count extents) index))))))
(defn guarded-aget-expr [vars]
  (let [v (pick vars) w (pick vars)]
    (if (percent? 50)
      (let [a (pick flat)]
        (list 'if (pick [(list 'and (list '<= 0 v) (list '< v (list 'alength a)))
                         (list 'and (list '>= v 0) (list '< (list '+ v 1) (list 'alength a)))
                         (list '< v (extent))])
              (list 'aget a (pick [v v (list 'inc v) (list 'dec v)]))
              (plain vars)))
      (let [[a n m] (pick shaped)]
        (list 'if (list 'and (list '<= 0 v) (list '<= 0 w) (list '< v n) (list '< w m))
              (list 'aget a (pick [v v (list 'dec v) (list 'inc v)]) (pick [w w (list 'inc w)]))
              (plain vars))))))

(defn loop-expr [vars depth]
  (let [j (fresh "j") s (fresh "s") inner (conj vars j s)
        any #(expr inner (dec depth))
        up? (percent? 75)
        [first-j test] (if up?
                         [(pick [0 0 0 1 -1 (pick vars)])
                          (list (pick '[< < < <=]) j (if (percent? 35) (pick [1 2 3 4 5 9]) (near vars)))]
                         [(pick [(pick vars) (list 'dec (extent)) (extent) 5])
                          (list (pick '[> >=]) j (pick [0 0 -1 1 (pick vars)]))])
        next-j #(if up?
                  (pick [(list 'inc j) (list 'inc j) (list '+ j 1) (list '+ j (pick [2 3 1048577 (pick vars)]))])
                  (pick [(list 'dec j) (list '- j 1) (list '- j 2) (list 'quot j 2)]))
        next-s #(pick [s (any) (list '+ s (any)) (list '+ (any) s) (list 'max s (any)) (list '+ s (pick [1 2 -1 j]))
                       (list '- s (pick [1 j (list 'bit-and j 7)]))])
        again #(list 'recur (next-j) (next-s))]
    (list 'loop [j first-j s (pick [0 0 1 (pick vars) (expr vars (dec depth))])]
          (list 'if (if (percent? 25) (list 'and test (test-expr inner 0)) test)
                (if (percent? 25) (list 'if (test-expr inner 1) (again) (again)) (again))
                (pick [s s j (list '+ s j) (near inner)])))))

(defn expr [vars depth]
  (let [e #(expr vars (dec depth))
        bound (fn [init] (let [v (fresh "v")] (list 'let [v init] (expr (conj vars v) (dec depth)))))]
    (cond
      (<= depth 0) (if (percent? 30) (near vars) (plain vars))
      (percent? 12) (near vars)
      :else
      (case (int (rnd 30))
        (0 1) (list (pick '[+ - *]) (e) (e))
        2 (list (pick '[+ - *]) (e) (e) (e))
        3 (list (pick '[inc dec - abs Math/abs]) (e))
        4 (list (pick '[quot rem mod]) (e) (pick [(pick [1 2 3 8 -1 -3]) (list 'inc (list 'bit-and (e) 7)) (e)]))
        5 (list (pick '[bit-and bit-or bit-xor]) (e) (e))
        6 (list 'bit-and (e) (pick [1 3 7 255 -8]))
        7 (list (pick '[bit-shift-left bit-shift-right unsigned-bit-shift-right]) (e) (pick [0 1 2 31 33 62 63 64 65 -1 (plain vars)]))
        8 (list (pick '[max min]) (e) (e))
        (9 10 11) (list 'if (test-expr vars 2) (e) (e))
        (12 13) (bound (e))
        14 (bound (extent))
        (15 16 17) (loop-expr vars depth)
        (18 19 20) (aget-expr vars (dec depth))
        (21 22 23) (guarded-aget-expr vars)
        24 (list 'nth [(e) (e) (e)] (pick [(near vars) (list 'mod (e) (pick [3 4])) (list 'bit-and (pick vars) (pick [1 3]))
                                           (list 'max 0 (list 'min (pick vars) (pick [1 2 3 4])))]))
        25 (list `clamped (e) (e))
        26 (list `aget-or (pick flat) (e) (e))
        27 (list 'aget (pick flat) (list `before (near vars) (extent)))
        28 (list `low-bits (pick flat) (pick [(extent) (near vars) 3 4]))
        29 (let [v (fresh "v") w (fresh "w")] (list 'let [[v w] (list `in-order (e) (e))] (expr (conj vars v w) (dec depth))))))))

(defn random-kernel []
  (let [ranges (pick '[[i (alength a)] [i (alength b)] [i n] [i k] [i p] [i 5] [i (quot n 2)] [i (inc n)] [i (max n p)]
                       [i n j k] [i p j 3] [i n j p]])
        indexes (vec (take-nth 2 ranges))
        hinted (fn [p tag] (with-meta p {:tag tag}))]
    [[(hinted 'a (pick '[longs ints bytes])) (hinted 'b (pick '[longs ints])) (hinted '[m n k] (pick '[longs ints bytes]))
      '^longs [q k n] '^ints [r 3 n] '^long p '^long u (hinted (into ['o] (map #(symbol (str "o" %)) indexes)) 'longs)]
     ranges
     (concat '(aset o) indexes [(expr (into indexes '[p u n k]) (pick [2 3 3 4]))])]))

(defn random-args
  "A long or a shape for each parameter, an extent of one name being the same in each."
  [{:keys [params shapes nargs]}]
  (let [extents (atom {}) shapes (into {} shapes)
        value (fn [nm] (or (@extents nm)
                           (get (swap! extents assoc nm (if (percent? 80) (pick [1 1 2 3 4 5 8]) (pick [0 1 7 1000 46340]))) nm)))]
    (vec (for [k (range nargs) :let [{:keys [type name]} (params k)]]
           (cond (shapes k) (mapv (fn [e] (if (integer? e) e (value (:name (params (second e)))))) (shapes k))
                 (= :long type) (or (@extents name) (pick (if (percent? 60) small large)))
                 (percent? 70) [(pick [0 1 2 3 4 5 8 9])]
                 :else [(pick [0 1 16 64 1000 2147483646 imax])])))))

(defn some-of [extents]
  (repeatedly 6 (fn [] (mapv #(min (dec %) (max 0 (pick [0 1 (dec %) (- % 2) (quot % 2) (rnd (min % 1000000))]))) extents))))

(let [endings (atom {})]
  (dotimes [_ kernels]
    (let [[params ranges body] (random-kernel)]
      ;; one the compiler refuses is no matter here: a constant index past an extent, say
      (when-let [kernel (try (analyze params ranges body) (catch clojure.lang.ExceptionInfo _ nil))]
        (dotimes [turn 12]
          (let [args (random-args kernel)]
            (doseq [end (ends kernel args turn some-of)]
              (swap! endings update (if (string? end) :wrong end) (fnil inc 0))
              (when (and (string? end) (< @failures 10))
                (fail! end "\n  " (pr-str params ranges body) "\n   for" (pr-str args)))))))))
  (println "gpu-facts-test: seed" seed "endings" (pr-str (into (sorted-map) @endings)) "claims" (pr-str (into (sorted-map) @looked-at)))
  ;; that it looked at something: a fact renamed would only turn a check back on here
  (doseq [claim ["overflow" "index" "index of a shape" "index of a vector" "interval" "symbolic bound"]]
    (when (< (@looked-at claim 0) (quot kernels 3)) (fail! "too few claims looked at:" claim)))
  (when (< (:fast @endings 0) kernels) (fail! "too few iterations of the fast copy")))

(println (if (zero? @failures) "GPU facts OK" (str @failures " gpu-facts-test failure(s)")))
(System/exit (if (zero? @failures) 0 1))

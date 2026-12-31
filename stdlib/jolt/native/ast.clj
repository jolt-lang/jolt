(ns ^{:jolt.api/internal true} jolt.native.ast
  "Analyzer for native regions: a Clojure-subset body plus its typed bindings in,
  a typed IR tree out. Every node carries :op, :type and a unique :id, so the
  ownership pass (jolt.native.memory) can name the value each node produces the
  way Carp's varOfXObj names an XObj.

  Types are :long, :double, :bool, :unit, [:array e] (an array the region OWNS:
  created inside it, freed by it) and [:ref e] (an array the region BORROWS: a
  parameter, which stays the caller's). e is :double or :long, or :byte for a
  borrowed ^bytes parameter, which a region reads (each element a signed byte,
  as a long) and never writes, clones or creates.

  Typing is bottom-up with Clojure's numeric rules, not Carp's: a long and a
  double combine to a double, a literal 1 is a long and 1.0 a double, and a
  loop var keeps the type of its init. Where a C answer could differ from the
  JVM's the analyzer refuses the form (long division making a ratio, = across
  number types, a non-boolean test) rather than pick one.")

(def ^:dynamic *ids* nil)
;; native helper instances analyzed for the current region, [helper-sym param-types]
;; -> {:iid :ret :params :body}; Carp's Concretize: one instance per call-site types
(def ^:dynamic *instances* nil)
;; keys of the instances still being analyzed that the one under way called,
;; directly or through finished ones: what its result was typed from
(def ^:dynamic *reads* nil)
;; key -> the result type its last fixpoint settled on, where a redo starts
(def ^:dynamic *guesses* nil)
;; whether vector literals are values: in a GPU kernel (jolt.gpu), which keeps
;; each element in a variable of its own. A native region has none
(def ^:dynamic *tuples* false)
(defn- next-id [] (swap! *ids* inc))

(defn hidden
  "A fresh name for what a macro or the analyzer binds around a program's code. It
  has a space in it, which a name in source text cannot, so the program has no
  name it could take the place of: outside a file being compiled gensym counts
  from 1, and a v12 may be the program's own."
  [what]
  (gensym (str what " ")))

(def error-data
  "The ex-data every native region compile error carries. The kind marks it as
  the program's mistake, so the analyzer reports it under its own name rather
  than as :analyze/internal-failure, a fault in the compiler."
  {:jolt.native/error true :jolt.error/kind :native/invalid-region})

;; the line of the innermost enclosing form that has one: a literal (a keyword,
;; a string) carries no metadata, so its error reports the form it sits in
(def ^:dynamic *line* nil)

(defn fail
  "Raise a region compile error pointing at form."
  [form msg & {:as data}]
  (let [line (or (:line (meta form)) *line*)]
    (throw (ex-info (str "native region: " msg
                         (when line (str " (line " line ")")))
                    (merge error-data {:form form} data)))))

(defn owned? [t] (and (vector? t) (= :array (first t))))
;; [:ref e] is an array borrowed from Jolt (a region parameter: the flvector or
;; fxvector itself); [:loan e] is a region-owned array lent to a native helper
;; (plain C storage). Both are borrowed: never freed or returned by the borrower.
(defn borrowed? [t] (and (vector? t) (contains? #{:ref :loan} (first t))))
(defn array-type? [t] (or (owned? t) (borrowed? t)))
(defn elem-type [t] (second t))
;; [:ref e rank] is a borrowed array with a shape (a GPU kernel's ^floats [a n k]),
;; taking an index per dimension; [:ref e] is flat and takes one
(defn rank [t] (when (borrowed? t) (nth t 2 nil)))
;; [:tuple t ...] is a vector literal's type: a fixed number of elements, each of
;; its own type
(defn tuple? [t] (and (vector? t) (= :tuple (first t))))
(defn scalars
  "How many numbers and booleans a value of type t holds."
  [t]
  (if (tuple? t) (reduce + (map scalars (rest t))) 1))
(defn numeric? [t] (or (= t :long) (= t :double)))
(defn byte-array-type? [t] (and (vector? t) (= :byte (second t))))
(defn value-type
  "The type an element of array type t reads as: a byte is a long, and so are
  the 8-, 32- and 64-bit integers of a GPU buffer (jolt.gpu), whose floats read
  as the kernel's floating type, :double here. A buffer's :int8 is not a region's
  :byte, which may only be read."
  [t]
  (case (elem-type t)
    (:byte :int8 :int :int64) :long
    :float :double
    (elem-type t)))

(defn- node [op type form & {:as kvs}]
  (merge {:op op :type type :id (next-id) :form form} kvs))

;; the keys a node keeps its child nodes under; :bindings holds {:init node}
(def ^:private child-keys
  [:test :then :else :statements :ret :body :args :arr :idx :val :len])

(defn nodes
  "Every node of an IR tree, each once, parents first."
  [node]
  (tree-seq (constantly true)
            (fn [n] (concat (keep :init (:bindings n))
                            (mapcat (fn [k] (let [v (get n k)]
                                              (cond (:op v) [v] (vector? v) v)))
                                    child-keys)))
            node))

;; --- parameters ------------------------------------------------------------

(def ^:private hint-types
  {'long :long 'double :double 'boolean :bool
   'doubles [:ref :double] 'longs [:ref :long] 'bytes [:ref :byte]})

(defn param-type [sym]
  (let [tag (:tag (meta sym))
        tag (if (string? tag) (symbol tag) tag)]
    (or (hint-types tag)
        (fail sym (str "parameter " sym " needs a type hint: one of "
                       "^long ^double ^boolean ^doubles ^longs ^bytes")))))

;; --- expressions -----------------------------------------------------------

(declare analyze require-value!)

(defn- local-sym? [x] (and (symbol? x) (nil? (namespace x))))

(defn- analyze-body
  "An implicit do: statements then a value."
  [env forms tail form]
  (cond
    (empty? forms) (node :const :unit form :val nil)
    (= 1 (count forms)) (analyze env (first forms) tail)
    :else (let [stmts (mapv #(analyze env % false) (butlast forms))
                ret (analyze env (last forms) tail)]
            (node :do (:type ret) form :statements stmts :ret ret))))

;; :never is the type of code that does not produce a value: a recur, a call
;; that never returns, or a recursive helper call whose result type is still
;; being solved (instantiate! iterates from it to a fixpoint). Whatever needs
;; the value of such an operand does not produce one either, so it is not typed
;; or checked at all: guessing its type would refuse (if c 1.5 (+ 1 (self))),
;; whose + is a double one.
(defn- never? [n] (= :never (:type n)))

(defn- stuck
  "nodes are evaluated in order for an op that needs all their values: when one
  is :never, the node that stands for the op, evaluating up to that one; else
  nil."
  [form nodes]
  (let [[before [n]] (split-with (complement never?) nodes)]
    (cond (nil? n) nil
          (empty? before) n
          :else (node :do :never form :statements (vec before) :ret n))))

(defn- check-num [form args what]
  (doseq [a args]
    (when-not (numeric? (:type a))
      (fail form (str what " takes numbers, got " (pr-str (:type a)))))))

(defn- contagion [args]
  (if (some #(= :double (:type %)) args) :double :long))

(defn- bindings-of [form v what]
  (when-not (and (vector? v) (even? (count v)))
    (fail form (str what " needs a vector of name/value pairs")))
  (doseq [n (take-nth 2 v)]
    (when-not (local-sym? n)
      (fail form (str what " binds plain symbols only (no destructuring), got " (pr-str n)))))
  (partition 2 v))

(defn- unpack
  "let's bindings with each vector pattern, [[x y] v], as a name for v and one
  for each element."
  [form bv]
  (if-not (and *tuples* (vector? bv) (even? (count bv)) (some vector? (take-nth 2 bv)))
    bv
    (letfn [(pair [[n init]]
              (if-not (vector? n)
                [n init]
                (let [v (hidden "v")]
                  (when (some #(or (keyword? %) (= '& %)) n)
                    (fail form (str "a pattern in a kernel's let names elements only, got " (pr-str n))))
                  (into [v init]
                        (mapcat (fn [k x] (pair [x (list 'clojure.core/nth v k)])) (range) n)))))]
      (into [] (mapcat pair) (partition 2 bv)))))

(defn- analyze-let [env [_ bv & body :as form] tail]
  (let [bv (unpack form bv)
        [env bs] (reduce (fn [[env bs] [n init]]
                           (let [init (require-value! (analyze env init false))
                                 _ (when (= :unit (:type init))
                                     (fail form (str "let binding " n " has no value")))
                                 id (next-id)]
                             [(assoc env n {:id id :type (:type init) :name n})
                              (conj bs {:name n :id id :init init})]))
                         [env []] (bindings-of form bv "let"))]
    (or (stuck form (map :init bs))
        (let [body (analyze-body env body tail form)]
          (node :let (:type body) form :bindings bs :body body)))))

;; --- a value beside nil ------------------------------------------------------
;; (if c x nil) joins x's type with nil's and is nil-typed: a region has no
;; nullable values, so it answers nil on both branches. That is only safe where
;; the value is discarded (a statement). The if records the value it drops, and
;; every place that uses a value refuses one that dropped it; when, when-not,
;; if-not and a cond without a catch-all all lower to such an if.

(defn- dropped-value
  "Where node's nil type came from an if that dropped a value on its other
  branch: {:form :line} of that if, or nil. Follows the value through a do, let
  or loop's result, both branches of an if, and a helper call's result."
  [n]
  (when (= :unit (:type n))
    (case (:op n)
      :if (or (:drops n) (dropped-value (:then n)) (dropped-value (:else n)))
      :do (dropped-value (:ret n))
      (:let :loop) (dropped-value (:body n))
      :call (:drops n)
      nil)))

(defn- require-value!
  "Refuse node where its value is used and it is an if that answers nil on both
  branches because it has a value on one and nil on the other."
  [n]
  (when-let [{:keys [form line]} (dropped-value n)]
    (binding [*line* line]
      (fail form (str "this if answers nil on both branches: one branch has a value and the other"
                      " is nil (a missing else, or a when, when-not or cond with no catch-all), and a"
                      " region has no nullable values; give it an else, or use it as a statement"))))
  n)

(defn- unify-branches [form t e]
  (let [tt (:type t) et (:type e)]
    (cond
      (= tt et) tt
      (= tt :never) et
      (= et :never) tt
      (or (= tt :unit) (= et :unit)) :unit
      :else (fail form (str "if branches have different types: "
                            (pr-str tt) " and " (pr-str et))))))

(defn- analyze-test [env test-form form]
  (let [t (require-value! (analyze env test-form false))]
    (when-not (or (never? t) (= :bool (:type t)))
      (fail form (str "a test must be a boolean, got " (pr-str (:type t))
                      " (every non-nil, non-false value is truthy in Clojure)")))
    t))

;; A test whose value is known from its form: :then for a literal Clojure counts
;; as true (true, a keyword, number, string or char), :else for false or nil,
;; flipped by (not ...) when not is not a local; nil when only running it can
;; tell. The branch it rules out is never analyzed: its type would otherwise
;; join the if's. cond's catch-all (`true x`, `:else x`) expands to
;; (if true x (cond)), and the unreachable (cond)'s nil made the whole cond
;; nil-typed; (when-not false x) and (if false nil x) answered nil the same way.
(defn- const-test [env c]
  (cond
    (or (true? c) (keyword? c) (number? c) (string? c) (char? c)) :then
    (or (false? c) (nil? c)) :else
    (and (seq? c) (= 2 (count c)) (#{'not 'clojure.core/not} (first c)) (not (contains? env 'not)))
    ({:then :else :else :then} (const-test env (second c)))
    :else nil))

(defn- analyze-if [env [_ c t e :as form] tail]
  (when-not (<= 3 (count form) 4) (fail form "if takes a test, a then and an optional else"))
  (case (const-test env c)
    :then (analyze env t tail)
    :else (if (= 4 (count form)) (analyze env e tail) (node :const :unit form :val nil))
    (let [c (analyze-test env c form)]
      (or (stuck form [c])
          (let [t (analyze env t tail)
                e (if (= 4 (count form)) (analyze env e tail) (node :const :unit form :val nil))
                ty (unify-branches form t e)
                value? (fn [b] (not (#{:unit :never} (:type b))))
                nil-side (cond (and (= :unit (:type e)) (value? t)) e
                               (and (= :unit (:type t)) (value? e)) t)]
            (cond-> (node :if ty form :test c :then t :else e)
              nil-side (assoc :drops (or (dropped-value nil-side) {:form form :line *line*}))))))))

(defn- analyze-loop [env [_ bv & body :as form]]
  (let [loop-id (next-id)
        [env bs] (reduce (fn [[env bs] [n init]]
                           (let [init (require-value! (analyze env init false))
                                 id (next-id)]
                             (when (= :unit (:type init))
                               (fail form (str "loop binding " n " has no value")))
                             [(assoc env n {:id id :type (:type init) :name n})
                              (conj bs {:name n :id id :init init})]))
                         [env []] (bindings-of form bv "loop"))]
    (or (stuck form (map :init bs))
        (let [env (assoc env ::loop {:id loop-id :bindings bs})
              body (analyze-body env body true form)]
          (node :loop (:type body) form :loop-id loop-id :bindings bs :body body)))))

(defn- passes?
  "Whether a recur may pass a value of type t for a loop variable of type want:
  the same, or a long where a double is wanted."
  [want t]
  (cond (= want t) true
        (and (tuple? want) (tuple? t)) (and (= (count want) (count t)) (every? true? (map passes? (rest want) (rest t))))
        :else (and (= want :double) (= :long t))))

(defn- analyze-recur [env [_ & args :as form] tail]
  (let [lp (::loop env)]
    (when-not lp (fail form "recur outside a loop"))
    (when-not tail (fail form "recur must be in tail position"))
    (when-not (= (count args) (count (:bindings lp)))
      (fail form (str "recur takes " (count (:bindings lp)) " values, got " (count args))))
    (let [args (mapv #(require-value! (analyze env % false)) args)]
      (doseq [[b a] (map vector (:bindings lp) args)]
        (let [want (:type (:init b))]
          (when-not (or (never? a) (passes? want (:type a)))
            (fail form (str "recur passes " (pr-str (:type a)) " for loop var " (:name b)
                            ", which its init made " (pr-str want)
                            (when (and (= want :long) (= :double (:type a)))
                              " (initialize it with a double, e.g. 0.0)"))))))
      (or (stuck form args)
          (node :recur :never form :loop-id (:id lp) :args args)))))

(defn- analyze-dotimes [env [_ bv & body :as form] tail]
  (when-not (and (vector? bv) (= 2 (count bv)) (local-sym? (first bv)))
    (fail form "dotimes takes [name count]"))
  (let [[i n] bv
        lim (hidden "lim")
        ;; plain lists, not syntax-quote, so i and lim keep their names; the heads
        ;; are clojure.core's, as the dispatch reads them, so a local named let or
        ;; inc does not shadow them (it would not in clojure.core/dotimes either)
        r (analyze env
                   (with-meta
                     (list 'clojure.core/let [lim n]
                           (list 'clojure.core/loop [i 0]
                                 (list 'if (list 'clojure.core/< i lim)
                                       (concat ['do] body [(list 'recur (list 'clojure.core/inc i))])
                                       nil)))
                     (meta form))
                   tail)]
    ;; clojure.core/dotimes counts to (long n): 2.5 runs twice, where (< i 2.5)
    ;; would run three times. Ask for the cast rather than guess it. (Not a let:
    ;; the count is :never.)
    (when-not (or (not= :let (:op r)) (= :long (-> r :bindings first :init :type)))
      (fail form "dotimes takes a long count; use (long n) for a double"))
    r))

(def ^:private math-fns
  {'Math/sqrt 1 'Math/sin 1 'Math/cos 1 'Math/tan 1 'Math/exp 1 'Math/log 1
   'Math/floor 1 'Math/ceil 1 'Math/pow 2 'Math/atan2 2})

(defn- arr-arg [form a what]
  (when-not (array-type? (:type a))
    (fail form (str what " takes an array, got " (pr-str (:type a)))))
  a)

(defn- long-arg [form a what]
  (when-not (= :long (:type a))
    (fail form (str what " takes a long here, got " (pr-str (:type a)))))
  a)

(declare analyze-body analyze-extern-call)

;; --- native helpers (jolt.native/defnative) ----------------------------------

(defn helper-of
  "The defnative helper a call head names, or nil."
  [env f]
  (when (and (symbol? f) (not (contains? env f)))
    (when-let [v (resolve f)]
      (when-let [h (:jolt.native/helper (meta v))]
        (assoc h :sym (symbol (str (:ns (meta v))) (str (:name (meta v))))
                 :line (:line (meta v)))))))

(defn extern-of
  "The C function (jolt.native/defextern) a call head names, or nil."
  [env f]
  (when (and (symbol? f) (not (contains? env f)))
    (when-let [v (resolve f)]
      (when-let [x (:jolt.native/extern (meta v))]
        (assoc x :sym (symbol (str (:ns (meta v))) (str (:name (meta v)))))))))

(def ^:private ret-hints
  {'long :long 'double :double 'boolean :bool 'doubles [:array :double] 'longs [:array :long]})

(defn- loan-type [t] (if (owned? t) [:loan (elem-type t)] t))
(defn- first-or-nil [t] (when (vector? t) (first t)))

(declare attempt-instance)

(defn- settle-instance!
  "key's result type is final: what read it now rests on whatever inst itself
  still reads."
  [key inst]
  (swap! *instances* update-vals
         (fn [i] (if (contains? (:reads i) key)
                   (update i :reads #(into (disj % key) (:reads inst)))
                   i)))
  inst)

(defn- retry-instances
  "The instances to keep when key's assumed type changed: those before the
  attempt (snap), and those the attempt finished that read nothing unfinished.
  Redoing the latter would double the work at each level of a chain of
  recursive helpers."
  [snap key]
  (into snap (remove (fn [[k i]] (or (= k key) (:pending i) (seq (:reads i))))) @*instances*))

(defn- instantiate!
  "Analyze helper h's body for these parameter types, once per types. A
  recursive helper's result type is solved by iteration: its own calls are
  first typed :never (no type yet), the base case gives the body a type, and
  the body is re-analyzed assuming that type until it stops changing. Instances
  analyzed under an assumption that then changed are dropped and redone
  (retry-instances), each from the type it last settled on: from :never, a
  group of n mutually recursive helpers would take 2^n analyses."
  [h key ptypes form]
  (let [hint (when-let [tag (:ret h)] (or (ret-hints (if (string? tag) (symbol tag) tag))
                                          (fail form (str "bad return hint on " (:sym h)))))]
    (if hint
      (settle-instance! key (attempt-instance h key ptypes form hint true (atom false)))
      (loop [assumed (get @*guesses* key :never) n 0]
        (let [snap @*instances*
              recursed (atom false)
              inst (attempt-instance h key ptypes form assumed false recursed)
              t (:ret inst)]
          (cond
            (not @recursed) (settle-instance! key inst)
            (= t assumed)
            ;; no type while it rests on a helper still being solved is not
            ;; final: that one's type changes, and this is redone
            (if (and (= t :never) (empty? (:reads inst)))
              (fail form (str "native helper " (:sym h) " never returns: every path calls itself"))
              (do (swap! *guesses* assoc key t) (settle-instance! key inst)))
            (> n 4) (fail form (str "native helper " (:sym h) "'s result type does not settle; give it a return type hint"))
            :else (do (reset! *instances* (retry-instances snap key)) (recur t (inc n)))))))))

(defn- variant-type
  "The result type of a helper's bodies, which must agree (a body that never
  returns agrees with any)."
  [h form bodies]
  (let [ts (distinct (remove #{:never} (map :type bodies)))]
    (when (< 1 (count ts))
      (fail form (str "native helper " (:sym h) "'s platform bodies return different types: "
                      (clojure.string/join ", " (map pr-str ts)))))
    (or (first ts) :never)))

(defn- attempt-instance
  "One analysis of a helper instance, its own calls typed `assumed`: the hint
  when hinted? (then binding), else the current guess of instantiate!'s
  fixpoint."
  [h key ptypes form assumed hinted? recursed]
  (let [iid (next-id)
        reads (atom #{})]
    (swap! *instances* assoc key {:iid iid :ret assumed :pending true :recursed recursed})
    ;; an array the region owns arrives typed as owned: whether the helper takes
    ;; it (gives it away on some path) or only borrows it is inferred by the
    ;; ownership pass (jolt.native.memory), which strips the ones it never gives
    ;; away. An array the region borrowed from Jolt ([:ref e]) can only be lent.
    (let [ps (mapv (fn [p t] {:name p :id (next-id)
                              :type (if (= :loan (first-or-nil t)) [:array (elem-type t)] t)
                              :candidate (= :loan (first-or-nil t))})
                   (:params h) ptypes)
          env (into {} (map (fn [p] [(:name p) p]) ps))
          analyze-in (fn [forms] (binding [*ns* (the-ns (:ns h)) *line* (:line h) *reads* reads]
                                         (analyze-body env forms false form)))
          variants (when (:variants h)
                     (mapv (fn [v] (assoc v :body (analyze-in (:body v)))) (:variants h)))
          body (if variants
                 (:body (or (first (filter #(= :default (:guard %)) variants)) (first variants)))
                 (analyze-in (:body h)))
          t (variant-type h form (if variants (map :body variants) [body]))]
      (when (borrowed? t)
        (fail form (str "native helper " (:sym h) " returns an array the region only borrowed from"
                        " its caller (a ^doubles or ^longs parameter); pass (aclone x) so the helper"
                        " gets one it can own")))
      (when (and hinted? (not= assumed t) (not= :never t))
        (fail form (str "native helper " (:sym h) " is hinted " (pr-str assumed) " but returns " (pr-str t))))
      (let [drops (some dropped-value (if variants (map :body variants) [body]))
            inst (cond-> {:iid iid :ret (if hinted? assumed t) :reads (disj @reads key) :params ps :body body :sym (:sym h) :types ptypes}
                   variants (assoc :variants variants)
                   drops (assoc :drops drops))]
        (swap! *instances* assoc key inst)
        inst))))

(defn- analyze-helper-call [h args form]
  (when-not (= (count args) (count (:params h)))
    (fail form (str (:sym h) " takes " (count (:params h)) " argument(s), got " (count args))))
  (doseq [a args]
    (when (= :unit (:type a)) (fail form (str "an argument to " (:sym h) " has no value"))))
  (let [ptypes (mapv (comp loan-type :type) args)
        key [(:sym h) ptypes]
        inst (or (get @*instances* key) (instantiate! h key ptypes form))]
    (when (:pending inst) (reset! (:recursed inst) true))
    (when *reads* (swap! *reads* into (if (:pending inst) [key] (:reads inst))))
    (cond-> (node :call (:ret inst) form :instance (:iid inst) :args args :helper-sym (:sym h))
      (:drops inst) (assoc :drops (:drops inst)))))

(declare builtins)

(declare analyze-op)

;; --- vector literals (GPU kernels) -------------------------------------------

(def max-scalars
  "The most numbers one vector literal may hold: each is a variable of the kernel."
  256)

(defn- analyze-tuple [env form]
  (when (empty? form) (fail form "a kernel's vector cannot be empty"))
  (let [xs (mapv #(require-value! (analyze env % false)) form)]
    (doseq [x xs]
      (when (or (= :unit (:type x)) (array-type? (:type x)))
        (fail form (str "a kernel's vector holds numbers, booleans and vectors, got " (pr-str (:type x))))))
    (or (stuck form xs)
        (let [t (into [:tuple] (map :type) xs)]
          (when (< max-scalars (scalars t))
            (fail form (str "a kernel's vector holds at most " max-scalars " numbers, this one "
                            (scalars t) "; put them in a buffer")))
          (node :tuple t form :args xs)))))

(defn- tuple-arg [form a what]
  (when-not (tuple? (:type a))
    (fail form (str what " takes a vector, got " (pr-str (:type a))
                    (when (array-type? (:type a)) " (read a buffer with aget)"))))
  a)

(defn- element
  "Element idx of vector v: a constant index picks a variable, any other compares
  the index with each, so the elements must have one type."
  [form v idx]
  (let [ts (vec (rest (:type v)))]
    (if (= :const (:op idx))
      (do (when-not (< -1 (:val idx) (count ts))
            (fail form (str "index " (:val idx) " is out of bounds for a vector of " (count ts))))
          (node :tget (ts (:val idx)) form :args [v idx]))
      (do (when-not (apply = ts)
            (fail form "an index computed in the kernel needs a vector whose elements have one type"))
          (node :tget (ts 0) form :args [v idx])))))

(def ^:private tuple-ops '#{nth get get-in first second count})

(defn- analyze-tuple-op [f args form]
  (let [n (count args) arity (if ('#{nth get get-in} f) 2 1)
        lit (fn [k] (node :const :long form :val k))]
    (when-not (= arity n) (fail form (str f " takes " arity " argument(s) in a kernel, got " n)))
    (let [v (tuple-arg form (args 0) (str f))]
      (case f
        nth (element form v (long-arg form (args 1) "nth's index"))
        first (element form v (lit 0))
        second (element form v (lit 1))
        count (lit (dec (count (:type v))))
        get (let [k (long-arg form (args 1) "get's index")]
              (when-not (= :const (:op k)) (fail form "get takes a constant index in a kernel; use nth"))
              (element form v k))
        get-in (let [path (args 1)]
                 (when-not (and (= :tuple (:op path)) (every? #(= :long (:type %)) (:args path)))
                   (fail form "get-in takes a literal path of long indexes in a kernel"))
                 (reduce #(element form (tuple-arg form %1 "get-in") %2) v (:args path)))))))

(defn- expander-of
  "What writes out a call of f, a function over small matrices
  (jolt.gpu.matrix): (expander types names) answers a form over names, or a
  string saying why the types will not do."
  [env f]
  (when (and *tuples* (symbol? f) (not (contains? env f)))
    (when-let [v (resolve f)] (:jolt.native/expand (meta v)))))

(defn- analyze-expanded [env expand f args form]
  (let [names (mapv (fn [_] (hidden "a")) args)
        bs (mapv (fn [n a] {:name n :id (next-id) :init a}) names args)
        out (if (some (comp array-type? :type) args)
              "in a kernel it takes numbers and vectors, not a buffer"
              (expand (mapv :type args) names))]
    (when (string? out) (fail form (str f ": " out)))
    (let [body (analyze (reduce (fn [e {:keys [name id init]}] (assoc e name {:id id :type (:type init) :name name})) env bs)
                        out false)]
      (node :let (:type body) form :bindings bs :body body))))

(defn- analyze-call [env [f & raw :as form]]
  ;; the head first: an unsupported call is the error, not its arguments
  (let [tuple-op (and *tuples* (tuple-ops f))
        expand (expander-of env f)]
    (when-not (or (builtins f) (math-fns f) tuple-op expand (helper-of env f) (extern-of env f))
      (fail form (str "not allowed in a native region: " (pr-str f)
                      (when (and (symbol? f) (not (contains? env f)) (nil? (resolve f)))
                        (str ", which names nothing in " (ns-name *ns*))))))
    (let [args (mapv #(require-value! (analyze env % false)) raw)]
      (cond (stuck form args) (stuck form args)
            tuple-op (analyze-tuple-op f args form)
            expand (analyze-expanded env expand f args form)
            :else (analyze-op env f args form)))))

(defn- indexes
  "The index operands of an aget or aset, one per dimension of the array."
  [form what arr idxs]
  (arr-arg form arr what)
  (let [r (or (rank (:type arr)) 1)]
    (when-not (= r (count idxs))
      (fail form (if (rank (:type arr))
                   (str what " takes " r " index(es) into an array of " r " dimension(s), got " (count idxs))
                   (str what " takes an array" (if (= what "aset") ", an index and a value" " and an index")))))
    (doseq [i idxs] (long-arg form i (str what " index")))
    (if (rank (:type arr)) {:args idxs} {:idx (first idxs)})))

(defn- analyze-op
  "A call of f to analyzed args, each of which has a value."
  [env f args form]
  (let [n (count args)
        prim (fn [t p] (node :prim t form :prim p :args args))]
    (case f
      (+ *) (do (check-num form args (str f))
                (if (zero? n)
                  (node :const :long form :val (if (= f '+) 0 1))
                  (prim (contagion args) (keyword (str f)))))
      - (do (check-num form args "-")
            (when (zero? n) (fail form "- needs at least one argument"))
            (prim (contagion args) (if (= 1 n) :neg :-)))
      / (do (check-num form args "/")
            (when (zero? n) (fail form "/ needs at least one argument"))
            ;; a left fold: only the first step can see two longs, and (/ long long)
            ;; is a ratio in Clojure (so is (/ long) unary)
            (when (every? #(= :long (:type %)) (take 2 args))
              (fail form "(/ long long) is a ratio in Clojure; use quot, or make an operand a double"))
            (prim :double :div))
      (quot rem mod) (do (when-not (= 2 n) (fail form (str f " takes two arguments")))
                         (doseq [a args] (long-arg form a (str f)))
                         (prim :long (keyword (str f))))
      (inc dec) (do (when-not (= 1 n) (fail form (str f " takes one argument")))
                    (check-num form args (str f))
                    (prim (:type (first args)) (keyword (str f))))
      (< <= > >= ==) (do (when (zero? n) (fail form (str f " needs an argument")))
                         (check-num form args (str f))
                         (prim :bool (keyword (str (if (= f '==) "num=" f)))))
      (= not=) (do (when-not (= 2 n) (fail form (str f " takes two arguments here")))
                   (let [[a b] args]
                     (when-not (and (= (:type a) (:type b)) (#{:long :double :bool} (:type a)))
                       (fail form (str f " compares two values of the same scalar type, got "
                                       (pr-str (:type a)) " and " (pr-str (:type b))
                                       " (use == to compare numbers across types)"))))
                   (prim :bool (if (= f '=) :eq :ne)))
      (zero? pos? neg?) (do (when-not (= 1 n) (fail form (str f " takes one argument")))
                            (check-num form args (str f))
                            (prim :bool (keyword (str f))))
      (bit-and bit-or bit-xor)
      (do (when (< n 2) (fail form (str f " takes two or more longs")))
          (doseq [a args] (long-arg form a (str f)))
          (prim :long (keyword (str f))))
      bit-not (do (when-not (= 1 n) (fail form "bit-not takes one long"))
                  (long-arg form (first args) "bit-not")
                  (prim :long :bit-not))
      (bit-shift-left bit-shift-right unsigned-bit-shift-right)
      (do (when-not (= 2 n) (fail form (str f " takes a long and a shift count")))
          (doseq [a args] (long-arg form a (str f)))
          (prim :long (keyword (str f))))
      ;; clojure.core's are variadic, Math's take two; either way over one type,
      ;; since (max 3 2.0) answers whichever operand wins, a long or a double.
      ;; Each answers as the same call outside a region: max and min over doubles
      ;; as Chez's flmax and flmin (jolt's ^double max), Math's as Java's.
      (max min Math/max Math/min)
      (do (if (= "Math" (namespace f))
            (when-not (= 2 n) (fail form (str f " takes two arguments")))
            (when (zero? n) (fail form (str f " needs at least one argument"))))
          (check-num form args (str f))
          (let [ts (distinct (map :type args))]
            (when (< 1 (count ts))
              (fail form (str f " takes all longs or all doubles here, got "
                              (clojure.string/join " and " (map pr-str ts))
                              " (use (double x) to compare across types)"))))
          (prim (contagion args) (case f max :max min :min Math/max :jmax Math/min :jmin)))
      ;; outside a region (abs Long/MIN_VALUE) promotes to a bignum, which a region
      ;; cannot answer, so it overflows as (- Long/MIN_VALUE) does here; Math/abs
      ;; wraps on both
      (abs Math/abs) (do (when-not (= 1 n) (fail form (str f " takes one argument")))
                         (check-num form args (str f))
                         (prim (:type (first args)) (if (= f 'abs) :abs :jabs)))
      not (do (when-not (and (= 1 n) (= :bool (:type (first args))))
                (fail form "not takes one boolean"))
              (prim :bool :not))
      double (do (when-not (= 1 n) (fail form "double takes one argument"))
                 (check-num form args "double")
                 (prim :double :to-double))
      long (do (when-not (= 1 n) (fail form "long takes one argument"))
               (check-num form args "long")
               (prim :long :to-long))
      aget (do (when (< n 2) (fail form "aget takes an array and an index"))
               (merge (node :aget (value-type (:type (arr-arg form (args 0) "aget"))) form :arr (args 0))
                      (indexes form "aget" (args 0) (subvec args 1))))
      aset (do (when (< n 3) (fail form "aset takes an array, an index and a value"))
               (indexes form "aset" (args 0) (subvec args 1 (dec n)))
               (when (byte-array-type? (:type (args 0)))
                 (fail form "a region reads a ^bytes parameter but cannot write it"))
               (let [et (value-type (:type (args 0))) vt (:type (peek args))]
                 (when-not (or (= et vt) (and (= et :double) (= vt :long)))
                   (fail form (str "aset stores " (pr-str et) " into this array, got " (pr-str vt)))))
               (merge (node :aset (value-type (:type (args 0))) form :arr (args 0) :val (peek args))
                      (indexes form "aset" (args 0) (subvec args 1 (dec n)))))
      alength (do (when-not (= 1 n) (fail form "alength takes an array"))
                  (arr-arg form (args 0) "alength")
                  (node :alength :long form :arr (args 0)))
      (double-array long-array)
      (do (when-not (= 1 n) (fail form (str f " takes a size here")))
          (long-arg form (args 0) (str f " size"))
          (node :new-array [:array (if (= f 'double-array) :double :long)] form :len (args 0)))
      aclone (do (when-not (= 1 n) (fail form "aclone takes an array"))
                 (arr-arg form (args 0) "aclone")
                 (when (byte-array-type? (:type (args 0)))
                   (fail form "a region cannot clone a ^bytes parameter: it only reads one"))
                 (node :aclone [:array (elem-type (:type (args 0)))] form :arr (args 0)))
      (if-let [arity (math-fns f)]
        (do (when-not (= arity n) (fail form (str f " takes " arity " argument(s)")))
            (check-num form args (str f))
            (node :math :double form :fn (name f) :args args))
        (if-let [h (helper-of env f)]
          (analyze-helper-call h args form)
          (analyze-extern-call (extern-of env f) args form))))))

(defn- extern-arg-ok? [want t]
  (if (vector? want)
    (and (array-type? t) (= (elem-type want) (elem-type t)))
    (or (= want t) (and (= want :double) (= :long t)))))

(defn- analyze-extern-call
  "A call to a declared C function: scalars and arrays in (an array as its
  storage and length), a scalar (or nothing) out."
  [x args form]
  (when-not (= (count args) (count (:params x)))
    (fail form (str (:sym x) " takes " (count (:params x)) " argument(s), got " (count args))))
  (doseq [[want a] (map vector (:params x) args)]
    (when-not (extern-arg-ok? want (:type a))
      (fail form (str (:sym x) " takes " (pr-str want) " here, got " (pr-str (:type a)))))
    ;; a long-array borrowed from Jolt holds fixnums (value * 8), not int64_t
    (when (= [:ref :long] (:type a))
      (fail form (str (:sym x) " gets a long-array's int64_t elements; a ^longs borrowed from"
                      " Jolt stores fixnums, so pass (aclone it)"))))
  (node :extern (:ret x) form :c (:c x) :header (:header x) :params (:params x)
        :args args))

(def ^:private builtins
  "Heads analyze-call handles itself: never macroexpanded."
  '#{+ * - / quot rem mod inc dec < <= > >= == = not= zero? pos? neg? not
     double long aget aset alength double-array long-array aclone
     max min abs Math/max Math/min Math/abs
     bit-and bit-or bit-xor bit-not bit-shift-left bit-shift-right unsigned-bit-shift-right})

(def ^:private special-heads
  '#{let let* if when when-not do loop loop* recur dotimes and or})

(def ^:private clojure-specials
  "Heads Clojure never lets a local shadow."
  '#{if do recur let* loop*})

(defn- norm-head
  "The head as the region language names it: a clojure.core-qualified one (what a
  syntax-quoting macro emits) unqualified, and a builtin's name the namespace
  gives its own var, (:refer-clojure :exclude [max]), qualified, so that var's
  helper or macro is meant and never the builtin."
  [op]
  (cond
    (not (symbol? op)) op
    (= "clojure.core" (namespace op)) (symbol (name op))
    (and (nil? (namespace op)) (not (clojure-specials op)) (or (builtins op) (tuple-ops op) (special-heads op)))
    (let [v (resolve op) own (when (var? v) (str (:ns (meta v))))]
      (if (or (nil? own) (= "clojure.core" own)) op (symbol own (str (:name (meta v))))))
    :else op))

(defn- user-macro?
  "A head that names a macro, not a region local, builtin or special form: the
  region expands it and analyzes what it expands to."
  [env op]
  (and (symbol? op) (not (contains? env op))
       (not (builtins op)) (not (special-heads op))
       (when-let [v (resolve op)] (:macro (meta v)))))

(defn analyze
  "Analyze one region form in env (symbol -> {:id :type :name})."
  [env form tail]
  (cond
    (instance? Boolean form) (node :const :bool form :val form)
    (integer? form) (do (when-not (<= Long/MIN_VALUE form Long/MAX_VALUE)
                          (fail form "integer literal outside the long range"))
                        (node :const :long form :val form))
    (float? form) (node :const :double form :val (double form))
    (nil? form) (node :const :unit form :val nil)
    (symbol? form)
    (if-let [b (get env form)]
      (node :local (:type b) form :name form :binding (:id b))
      (fail form (str "unknown name " form
                      " (a region sees only its parameters and its own locals)")))
    (and (seq? form) (:line (meta form)) (not= *line* (:line (meta form))))
    (binding [*line* (:line (meta form))] (analyze env form tail))
    ;; a local shadows the builtin, helper or macro of its name, as in Clojure,
    ;; where the call would invoke the local's value; only the special forms
    ;; cannot be shadowed
    (and (seq? form) (contains? env (first form)) (not (clojure-specials (first form))))
    (fail form (str (first form) " is a local here, not a function: a region has no function values"))
    (and (seq? form) (user-macro? env (norm-head (first form))))
    (analyze env (macroexpand-1 form) tail)
    (seq? form)
    (let [op (norm-head (first form))
          more (rest form)
          form (if (= op (first form)) form (with-meta (cons op more) (meta form)))]
      (case op
        let (analyze-let env form tail)
        let* (analyze-let env form tail)
        if (analyze-if env form tail)
        when (analyze-if env (with-meta (list 'if (first more) (cons 'do (rest more))) (meta form)) tail)
        when-not (analyze-if env (with-meta (list 'if (list 'clojure.core/not (first more)) (cons 'do (rest more))) (meta form)) tail)
        do (analyze-body env more tail form)
        (loop loop*) (analyze-loop env form)
        recur (analyze-recur env form tail)
        dotimes (analyze-dotimes env form tail)
        and (analyze env (if (empty? more) true
                             (reduce (fn [acc x] (with-meta (list 'if x acc false) (meta form)))
                                     (reverse more)))
                     tail)
        or (analyze env (if (empty? more) false
                            (reduce (fn [acc x] (with-meta (list 'if x true acc) (meta form)))
                                    (reverse more)))
                    tail)
        (analyze-call env form)))
    (and *tuples* (vector? form)) (analyze-tuple env form)
    :else (fail form (str "not allowed in a native region: " (pr-str form)))))

(defn- called-instances
  "The helper instances body calls, directly or through others. An attempt at a
  recursive helper's type can leave ones only it called."
  [body]
  (let [by-iid (into {} (map (juxt :iid identity)) (vals @*instances*))
        calls (fn [b] (keep :instance (nodes b)))]
    (loop [seen #{} todo (vec (calls body))]
      (if-let [iid (peek todo)]
        (if (seen iid)
          (recur seen (pop todo))
          (let [i (by-iid iid)]
            (recur (conj seen iid)
                   (into (pop todo) (mapcat calls) (cons (:body i) (map :body (:variants i)))))))
        (mapv by-iid (sort seen))))))

(defn analyze-region
  "Analyze (native [params...] body...) given as params + body forms. Answers
  {:params [{:name :id :type}] :body node :type t}."
  [params body]
  (binding [*ids* (atom 0) *instances* (atom {}) *guesses* (atom {})]
    (let [ps (mapv (fn [p]
                     (when-not (local-sym? p) (fail p "region parameters are plain symbols"))
                     {:name p :id (next-id) :type (param-type p)})
                   params)
          env (into {} (map (fn [p] [(:name p) p]) ps))
          body (require-value! (analyze-body env body false (cons 'native body)))
          t (:type body)]
      (when (borrowed? t)
        (fail (:form body) "a region cannot return an array it borrowed; return (aclone it)"))
      {:params ps :body body :type t
       :instances (called-instances body)})))

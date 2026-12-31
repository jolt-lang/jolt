(ns jolt.gpu.check
  "The front end of a GPU kernel (jolt.gpu/kernel): params, index ranges and a
  body in; a checked IR tree out.

  A kernel means what (dotimes [i n] body) means, with the iterations run in
  any order and at the same time. So it is analyzed as that dotimes, by the
  native region analyzer and range analysis (jolt.native.ast, jolt.native.range):
  the types, the subset and the facts about what cannot overflow or go out of
  bounds are a region's. The floating type, :double in the IR, is a 32-bit float
  on the device.

  Three things are the kernel's own:

  - Helpers are inlined, since a GPU has no call stack to recurse on and a
    SPIR-V function cannot take a buffer everywhere.
  - An array a kernel writes may be read and written only at the iteration's own
    cells, so no two iterations meet at one. The index must be the linear form
    s * (x + w*y + w*h*z) + c over the kernel's own ranges (in any order of the
    dimensions), 0 <= c < s; that maps distinct iterations to distinct cells.
    test/native/proofs/gpu-cells.smt2 proves it.
  - Such an access is in bounds when s * (the product of the extents) is at most
    the array's length, which the caller checks once, before the dispatch.

  A parameter with a shape, ^floats [a n k], takes an index per dimension. Its
  extents are long parameters (named here or by the caller) or constants, whose
  values the buffer gives. Written, each of the kernel's indexes must have a
  dimension of the array to itself, i or s * i + c with 0 <= c < s, the same in
  every access; the other dimensions are free, since two iterations already
  differ in that one. Each index is checked against its own extent, so the
  range analysis needs no product to show it in bounds."
  (:require [clojure.string]
            [jolt.native.ast :as ast]
            [jolt.native.range :as ranges]))

(def ^:private hint-types
  {'long :long 'float :double 'double :double 'boolean :bool
   'floats [:ref :float] 'bytes [:ref :int8] 'ints [:ref :int] 'longs [:ref :int64]})

(defn- param-type [sym]
  (let [tag (:tag (meta sym))
        tag (if (string? tag) (symbol tag) tag)]
    (or (hint-types tag)
        (ast/fail sym (if (= 'doubles tag)
                        (str "parameter " sym ": a GPU kernel has 32-bit floats; use a ^floats buffer")
                        (str "parameter " sym " needs a type hint: one of ^long ^float ^boolean"
                             " ^floats ^bytes ^ints ^longs"))))))

(defn- fresh [] (swap! ast/*ids* inc))

;; --- inlining ----------------------------------------------------------------

(declare inline)

(defn- inline-bindings
  "Bindings under fresh ids: [env bindings]. A name for an array stands for the
  array itself and binds nothing."
  [bindings env ctx]
  (reduce (fn [[env bs] {:keys [id init] :as b}]
            (let [init (inline init env ctx)]
              (if (ast/array-type? (:type init))
                (if (and (= :local (:op init)) (not (:loop ctx)))
                  [(assoc env id {:array init}) bs]
                  (ast/fail (:form init) "a kernel's array cannot be a loop variable or an if's value"))
                (let [id' (fresh)]
                  [(assoc env id {:id id'}) (conj bs (assoc b :id id' :init init))]))))
          [env []] bindings))

(defn- indexed
  "An access's index, or its index per dimension, through f."
  [node f]
  (if (:args node) {:args (mapv f (:args node))} {:idx (f (:idx node))}))

(defn- inline
  "node with every helper call replaced by the helper's body and every id made
  fresh, so each inlined copy has facts of its own. env: binding id -> {:id new}
  or {:array local-node}."
  [node env {:keys [instances stack extents] :as ctx}]
  (let [ctx (dissoc ctx :loop)
        go #(inline % env ctx)
        node (assoc node :id (fresh))]
    (case (:op node)
      :const node
      :tuple (assoc node :args (mapv go (:args node)))
      :tget (assoc node :args (mapv go (:args node)))
      :local (let [{:keys [id array]} (env (:binding node))]
               (if array (assoc array :id (fresh)) (assoc node :binding id)))
      :let (let [[env bs] (inline-bindings (:bindings node) env ctx)
                 body (inline (:body node) env ctx)]
             (if (seq bs) (assoc node :bindings bs :body body) body))
      :loop (let [[env bs] (inline-bindings (:bindings node) env (assoc ctx :loop true))]
              (assoc node :bindings bs :body (inline (:body node) env ctx)))
      :do (assoc node :statements (mapv go (:statements node)) :ret (go (:ret node)))
      :if (do (when (ast/array-type? (:type node))
                (ast/fail (:form node) "a kernel's array cannot be a loop variable or an if's value"))
              (assoc node :test (go (:test node)) :then (go (:then node)) :else (go (:else node))))
      (:recur :prim :math) (assoc node :args (mapv go (:args node)))
      ;; as of an array of arrays: the first extent
      :alength (let [arr (go (:arr node))]
                 (if-let [exts (extents (:binding arr))]
                   (assoc (first exts) :id (fresh))
                   (assoc node :arr arr)))
      :aget (merge node {:arr (go (:arr node))} (indexed node go))
      :aset (merge node {:arr (go (:arr node))} (indexed node go) {:val (go (:val node))})
      :call (let [inst (instances (:instance node))
                  ;; an argument is evaluated in the caller's scope, all of them
                  ;; before any parameter is bound
                  bs (mapv (fn [p a] {:name (:name p) :id (:id p) :init a}) (:params inst) (:args node))]
              (when (contains? stack (:iid inst))
                (ast/fail (:form node) (str "native helper " (:sym inst) " is recursive, which a GPU"
                                            " kernel cannot run; write it as a loop")))
              (let [[env' bs] (reduce (fn [[e out] b]
                                        (let [[e1 b1] (inline-bindings [b] env ctx)]
                                          [(assoc e (:id b) (e1 (:id b))) (into out b1)]))
                                      [{} []] bs)
                    body (inline (:body inst) env' (assoc ctx :stack (conj stack (:iid inst))))]
                (if (seq bs) (assoc body :op :let :bindings bs :body body :id (fresh)) body)))
      (:new-array :aclone) (ast/fail (:form node) "a GPU kernel cannot create an array; pass a buffer in")
      :extern (ast/fail (:form node) "a GPU kernel cannot call a C function"))))

;; --- the index ranges --------------------------------------------------------

(defn- nest
  "body in one dotimes per dimension, the first outermost."
  [dims body form]
  (reduce (fn [inner [i n]] (with-meta (list 'clojure.core/dotimes [i n] inner) (meta form)))
          (with-meta (cons 'do body) (meta form))
          (reverse dims)))

(defn- peel
  "Take the dotimes nest apart: [dims body], a dim being the index variable's id
  and its extent's node."
  [node n]
  (loop [node node n n dims []]
    (if (zero? n)
      [dims node]
      (let [[lim lp] (if (= :let (:op node))
                       [(first (:bindings node)) (:body node)]
                       [nil node])
            inner (:then (:body lp))]
        (recur (first (:statements inner)) (dec n)
               (conj dims {:id (:id (first (:bindings lp))) :lim (:id lim) :extent (:init lim)}))))))

;; --- the linear form of an index ----------------------------------------------
;; a polynomial {sorted-atoms coefficient} with exact integer coefficients, an
;; atom being [:i id] (an index variable), [:p id] (a long parameter) or
;; [:len id]; nil for anything else

(defn- p+ [a b] (when (and a b) (into {} (remove (comp zero? val)) (merge-with +' a b))))
(defn- p* [a b]
  (when (and a b)
    (reduce p+ {} (for [[ma ca] a [mb cb] b] {(vec (sort (into ma mb))) (*' ca cb)}))))
(defn- p-const [n] (if (zero? n) {} {[] n}))

(defn- poly [node env]
  (case (:op node)
    :const (when (= :long (:type node)) (p-const (:val node)))
    :local (get env (:binding node))
    :alength {[[:len (:binding (:arr node))]] 1}
    :let (poly (:body node)
               (reduce (fn [e {:keys [id init]}] (assoc e id (poly init e))) env (:bindings node)))
    :prim (when (= :long (:type node))
            (let [as (map #(when (= :long (:type %)) (poly % env)) (:args node))]
              (case (:prim node)
                :+ (reduce p+ as)
                :* (reduce p* as)
                :- (reduce #(p+ %1 (p* (p-const -1) %2)) as)
                :neg (p* (p-const -1) (first as))
                :inc (p+ (first as) (p-const 1))
                :dec (p+ (first as) (p-const -1))
                :to-long (first as)
                nil)))
    nil))

(defn- permutations [xs]
  (if (empty? xs) [[]] (for [x xs p (permutations (remove #{x} xs))] (cons x p))))

(defn- layouts
  "The row-major forms over the dimensions, one per order, first fastest."
  [dims env]
  (for [order (permutations (range (count dims)))]
    (loop [form {} width (p-const 1) order order]
      (if-let [[d & more] (seq order)]
        (let [{:keys [id extent]} (nth dims d)]
          (recur (p+ form (p* width {[[:i id]] 1})) (p* width (poly extent env)) more))
        form))))

(defn- own-cell
  "[layout-number s c] where p is s * layout + c and 0 <= c < s, or nil."
  [p forms]
  (when p
    (first (keep-indexed
            (fn [k form]
              (when form
                ;; the fastest dimension's variable, alone and with coefficient 1
                (let [m (first (keep (fn [[m c]] (when (and (= 1 (count m)) (= 1 c)) m)) form))
                      s (get p m 0)]
                  (when (and m (pos? s))
                    (let [r (p+ p (p* (p-const (-' s)) form))
                          c (get r [] 0)]
                      (when (and r (empty? (dissoc r [])) (<= 0 c) (< c s)) [k s c]))))))
            forms))))

(defn- own-axis
  "[dim s c] where p is s * i + c, i being kernel index number dim and
  0 <= c < s, or nil."
  [p dims]
  (when p
    (let [c (get p [] 0) [[m s] & more] (seq (dissoc p []))
          d (first (keep-indexed (fn [k {:keys [id]}] (when (= m [[:i id]]) k)) dims))]
      (when (and d (nil? more) (<= 0 c) (< c s)) [d s c]))))

(defn- accesses
  "Every aget and aset under node with the linear form of its index, or of each
  of its indexes (:axes)."
  [node env]
  (let [kids (fn [ns env] (mapcat #(accesses % env) ns))
        access (fn [node] (merge {:node node :arr (:binding (:arr node))}
                                 (if (:args node)
                                   {:axes (mapv #(poly % env) (:args node))}
                                   {:poly (poly (:idx node) env)})))
        idxs (fn [node] (or (:args node) [(:idx node)]))]
    (case (:op node)
      :let (let [[env out] (reduce (fn [[e out] {:keys [id init]}]
                                     [(assoc e id (when (= :long (:type init)) (poly init e)))
                                      (into out (accesses init e))])
                                   [env []] (:bindings node))]
             (into out (accesses (:body node) env)))
      :loop (into (vec (kids (map :init (:bindings node)) env))
                  (accesses (:body node) (reduce #(dissoc %1 (:id %2)) env (:bindings node))))
      :do (kids (conj (:statements node) (:ret node)) env)
      :if (kids [(:test node) (:then node) (:else node)] env)
      (:recur :prim :math :tuple :tget) (kids (:args node) env)
      :aget (into [(access node)] (kids (idxs node) env))
      :aset (into [(assoc (access node) :write true)] (kids (conj (vec (idxs node)) (:val node)) env))
      [])))

(defn- check-races!
  "Refuse a kernel in which two iterations could meet at one cell of an array it
  writes. Answers {node-id scale} for the accesses to an iteration's own cells."
  [accs dims env params]
  (let [forms (layouts dims env)
        cells (mapv #(assoc % :cell (own-cell (:poly %) forms)) accs)
        written (set (map :arr (filter :write accs)))
        index (if (= 1 (count dims))
                (str (:name (first dims)))
                (let [[a b] (rseq (mapv (comp str :name) dims))]
                  (str "(+ " a " (* " b " <extent of " a ">))")))]
    (doseq [[arr as] (group-by :arr (filter (comp written :arr) cells))]
      (let [nm (:name (first (filter #(= arr (:id %)) params)))
            [k s] (:cell (first (filter :write as)))]
        (doseq [{:keys [node cell write]} as]
          (when-not (and cell (= [k s] (subvec cell 0 2)))
            (ast/fail (:form node)
                      (str "this kernel writes " nm ", so each iteration may only "
                           (if write "write" "read") " its own cells of it, or iterations running at"
                           " the same time would race: index it by " index
                           ", or by that times a constant stride plus an offset below the stride"
                           " (the same stride everywhere)"
                           (when-not write "; to read other cells, write to a second buffer")))))))
    (into {} (keep (fn [{:keys [node cell]}] (when cell [(:id node) (cell 1)]))) cells)))

(defn- check-axes!
  "check-races! for the arrays with a shape: every access to one the kernel
  writes must give each of the kernel's indexes the same dimension of it, at the
  same stride. Answers {node-id [own-axis per dimension]}."
  [accs dims params]
  (let [accs (mapv (fn [a] (assoc a :own (mapv #(own-axis % dims) (:axes a)))) accs)]
    (doseq [[arr as] (group-by :arr accs) :when (some :write as)]
      (let [nm (:name (first (filter #(= arr (:id %)) params)))
            split (fn [as] (apply mapv (fn [& owns]
                                         (let [ks (distinct (map #(when % (subvec % 0 2)) owns))]
                                           (when-not (next ks) (first ks))))
                                  (map :own as)))
            missing (fn [as] (let [got (set (map first (remove nil? (split as))))]
                               (seq (keep-indexed (fn [k d] (when-not (got k) (:name d))) dims))))]
        (when (missing as)
          ;; blame the first access that breaks the rule with those before it
          (let [n (first (filter #(missing (take % as)) (range 1 (inc (count as)))))
                {:keys [node write]} (nth as (dec n))]
            (ast/fail (:form node)
                      (str "this kernel writes " nm ", so " (clojure.string/join " and " (map :name dims))
                           " must " (when (next dims) "each ") "be an index of it, alone or times a constant"
                           " stride plus an offset below the stride, the same way in every access to it, or"
                           " iterations running at the same time would race: this one does not do that for "
                           (clojure.string/join " and " (missing (take n as)))
                           (when-not write "; to read other cells, write to a second buffer")))))))
    (into {} (map (fn [{:keys [node own]}] [(:id node) own])) accs)))

;; --- extents -------------------------------------------------------------------

(defn- extent-ok? [node]
  (case (:op node)
    (:const :local :alength) true
    :let (and (every? (comp extent-ok? :init) (:bindings node)) (extent-ok? (:body node)))
    :prim (and (#{:+ :- :* :inc :dec :quot :max :min :to-long} (:prim node))
               (every? #(= :long (:type %)) (:args node))
               (every? extent-ok? (:args node)))
    false))

(defn- extent-code
  "The extent as data the caller evaluates before the dispatch: a constant,
  [:p param-index], [:len param-index] or [op arg ...]."
  [node pos env]
  (case (:op node)
    :const (:val node)
    :local (or (env (:binding node)) [:p (pos (:binding node))])
    :alength [:len (pos (:binding (:arr node)))]
    :let (extent-code (:body node) pos
                      (reduce (fn [e {:keys [id init]}] (assoc e id (extent-code init pos e)))
                              env (:bindings node)))
    :prim (into [(:prim node)] (map #(extent-code % pos env)) (:args node))))

;; --- parameters ---------------------------------------------------------------

(defn- param
  "A parameter: ^long n, ^floats xs, or ^floats [a n k], an array with a shape."
  [p]
  (let [[nm & shape :as v] (if (vector? p) p [p])
        t (delay (param-type (if (vector? p) (with-meta nm (meta p)) p)))]
    (when-not (and (symbol? nm) (nil? (namespace nm)))
      (ast/fail p "kernel parameters are plain symbols, or [name extent ...] for a buffer with a shape"))
    (when (vector? p)
      (when-not (and shape (every? #(or (and (symbol? %) (nil? (namespace %)))
                                        (and (integer? %) (<= 1 % ranges/imax)))
                                   shape))
        (ast/fail p (str "the shape of " nm " is a name or a positive constant for each dimension")))
      (when-not (vector? @t) (ast/fail p (str nm " has a shape, so it is ^floats, ^bytes, ^ints or ^longs"))))
    {:name (with-meta nm nil) :id (fresh) :type (if (vector? p) (conj @t (count shape)) @t)
     :shape (when (vector? p) (mapv #(cond (= '_ %) (ast/hidden "_") (symbol? %) (with-meta % nil) :else %) shape))
     ;; bounds the caller expects of a long: the guard checks them
     :range (:jolt.gpu/range (meta p))}))

(defn- dim-params
  "A long parameter for each name in a shape that is not one already."
  [ps]
  (doseq [{:keys [name shape]} ps e shape]
    (when-let [p (first (filter #(= e (:name %)) ps))]
      (when-not (= :long (:type p))
        (ast/fail e (str "the extent " e " of " name " names a parameter that is not a long")))))
  (for [e (distinct (filter symbol? (mapcat :shape ps))) :when (not-any? #(= e (:name %)) ps)]
    {:name e :id (fresh) :type :long}))

(defn- dim-ranges
  "What a buffer's extents are in, whoever passed them."
  [extents]
  (into {} (for [es (vals extents) e es :when (= :local (:op e))] [(:binding e) [0 ranges/imax]])))

;; --- the kernel -----------------------------------------------------------------

(defn- own-facts
  "The range facts, with every access to an iteration's own cell in bounds."
  [facts cells]
  (reduce (fn [fs id] (assoc fs id {:idx-int true :in-bounds true})) facts (keys cells)))

(defn check-kernel
  "Analyze (kernel params ranges body...). Answers
  {:params [{:name :id :type}] :dims [{:id :lim :extent :code}] :body node
   :facts {node-id fact} :writes #{param-index}
   :nargs how many parameters the caller passes
   :shapes [[param-index [extent ...]]]
   :guard {:needs {param-index max-index} :rels [[param-index base k]]
           :cells {param-index scale} :ranges {param-index [lo hi]}
           :axes #{[:lt base k extent] [:above hi extent] [:cell s dim extent]}}},
  the facts holding for a call the guard admits. An extent is a constant or
  [:p param-index]; the names a shape gives that are no parameter of the caller's
  are parameters after them."
  [params ranges body form]
  (when-not (and (vector? ranges) (seq ranges) (even? (count ranges)) (<= (count ranges) 6)
                 (every? #(and (symbol? %) (nil? (namespace %))) (take-nth 2 ranges))
                 (apply distinct? (take-nth 2 ranges)))
    (ast/fail form "kernel takes its index ranges as [i n], [y h x w] or [z d y h x w]"))
  (when (empty? body) (ast/fail form "kernel has no body"))
  (binding [ast/*ids* (atom 0) ast/*instances* (atom {}) ast/*guesses* (atom {}) ast/*tuples* true]
    (let [given (mapv param params)
          ps (into given (dim-params given))
          by-name (into {} (map (juxt :name identity)) ps)
          extents (into {} (keep (fn [{:keys [id shape]}]
                                   (when shape
                                     [id (mapv (fn [e]
                                                 (if (symbol? e)
                                                   {:op :local :type :long :form e :name e :binding (:id (by-name e))}
                                                   {:op :const :type :long :form e :val e}))
                                               shape)])))
                        ps)
          _ (when-not (or (empty? ps) (apply distinct? (map :name ps)))
              (ast/fail form "kernel parameters must have different names"))
          ;; Metal binds 31 buffers, and the parameter block is one
          _ (when (< 30 (count (filter (comp vector? :type) ps)))
              (ast/fail form "a kernel takes at most 30 buffers (a fold 29, and one for its result)"))
          dims (mapv vec (partition 2 ranges))
          _ (doseq [[i n] dims]
              (when (some (set (map first dims)) (filter symbol? (tree-seq coll? seq n)))
                (ast/fail form (str "the extent of " i " cannot depend on another index"))))
          env (into {} (map (fn [p] [(:name p) p])) ps)
          typed (ast/analyze env (nest dims body form) false)
          insts (into {} (map (juxt :iid identity)) (vals @ast/*instances*))
          tree (inline typed (into {} (map (fn [{:keys [id]}] [id {:id id}])) ps)
                       {:instances insts :stack #{} :extents extents})
          [ds inner] (peel tree (count dims))
          ds (mapv (fn [d [i _]] (assoc d :name i)) ds dims)
          pos (into {} (map-indexed (fn [k p] [(:id p) k])) ps)
          _ (doseq [d ds]
              (when-not (extent-ok? (:extent d))
                (ast/fail form (str "the extent of " (:name d) " is long arithmetic over the"
                                    " parameters: constants, ^long parameters, alength and"
                                    " + - * inc dec quot max min"))))
          long-params (filter #(= :long (:type %)) ps)
          base (as-> (into {} (map (fn [p] [(:id p) {[[:p (:id p)]] 1}])) long-params) e
                 (reduce (fn [e d] (assoc e (:lim d) (poly (:extent d) e) (:id d) {[[:i (:id d)]] 1})) e ds))
          accs (accesses inner base)
          cells (check-races! (remove :axes accs) ds base ps)
          owns (check-axes! (filter :axes accs) ds ps)
          ;; a parameter that is an extent is in 1..Integer/MAX_VALUE in any
          ;; dispatch there is
          assume (into (into (dim-ranges extents) (keep (fn [{:keys [extent]}]
                                        (when (= :local (:op extent)) [(:binding extent) [1 ranges/imax]])))
                             ds)
                       (keep (fn [p] (when (:range p) [(:id p) (:range p)])))
                       ps)
          {:keys [facts needs rels]} (binding [ranges/*extents* extents]
                                       (ranges/analyze-fn ps tree assume))
          ext (fn [e] (if (= :const (:op e)) (:val e) [:p (pos (:binding e))]))
          ;; what puts each index of an access below its extent: nothing the
          ;; caller need check, else that the dimension the index has to itself
          ;; is long enough, else what the range analysis asks for
          axes (into {} (keep (fn [{:keys [node arr] as :axes}]
                                (when as
                                  [(:id node)
                                   (mapv (fn [e own fact]
                                           (cond (= :static fact) fact
                                                 own [:cell (own 1) (own 0) (ext e)]
                                                 (= :lt (first fact)) (let [[_ [kind id] k] fact] [:lt [kind (pos id)] k (ext e)])
                                                 fact (conj fact (ext e))))
                                         (extents arr) (owns (:id node)) (:axes (facts (:id node))))])))
                     accs)
          own? (set (keys cells))
          scales (reduce (fn [m {:keys [id arr]}]
                           (if (own? id) (update m (pos (:binding arr)) (fnil max 0) (cells id)) m))
                         {} (filter (comp #{:aget :aset} :op) (ast/nodes inner)))]
      {:params ps
       :nargs (count given)
       :shapes (vec (keep-indexed (fn [k p] (when-let [es (extents (:id p))] [k (mapv ext es)])) ps))
       :dims (mapv #(assoc % :code (extent-code (:extent %) pos {})) ds)
       :body inner
       :facts (reduce (fn [fs [id as]] (assoc fs id {:axes (mapv some? as)})) (own-facts facts cells) axes)
       :writes (into (sorted-set) (map #(pos (:binding (:arr %))) (filter #(= :aset (:op %)) (ast/nodes inner))))
       :guard {:needs (update-keys needs pos)
               :rels (mapv (fn [[a [kind id] k]] [(pos a) [kind (pos id)] k]) (sort-by str rels))
               :cells scales
               :axes (into #{} (comp (mapcat val) (remove #(or (nil? %) (= :static %)))) axes)
               :ranges (into {} (keep-indexed (fn [k p] (when (:range p) [k (:range p)]))) ps)}})))

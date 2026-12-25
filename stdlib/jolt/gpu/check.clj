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
    the array's length, which the caller checks once, before the dispatch."
  (:require [jolt.native.ast :as ast]
            [jolt.native.range :as ranges]))

(def ^:private hint-types
  {'long :long 'float :double 'double :double 'boolean :bool
   'floats [:ref :float] 'ints [:ref :int] 'longs [:ref :int64]})

(defn- param-type [sym]
  (let [tag (:tag (meta sym))
        tag (if (string? tag) (symbol tag) tag)]
    (or (hint-types tag)
        (ast/fail sym (if (= 'doubles tag)
                        (str "parameter " sym ": a GPU kernel has 32-bit floats; use a ^floats buffer")
                        (str "parameter " sym " needs a type hint: one of ^long ^float ^boolean"
                             " ^floats ^ints ^longs"))))))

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

(defn- inline
  "node with every helper call replaced by the helper's body and every id made
  fresh, so each inlined copy has facts of its own. env: binding id -> {:id new}
  or {:array local-node}."
  [node env {:keys [instances stack] :as ctx}]
  (let [ctx (dissoc ctx :loop)
        go #(inline % env ctx)
        node (assoc node :id (fresh))]
    (case (:op node)
      :const node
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
      :alength (assoc node :arr (go (:arr node)))
      :aget (assoc node :arr (go (:arr node)) :idx (go (:idx node)))
      :aset (assoc node :arr (go (:arr node)) :idx (go (:idx node)) :val (go (:val node)))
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

(defn- accesses
  "Every aget and aset under node with the linear form of its index."
  [node env]
  (let [kids (fn [ns env] (mapcat #(accesses % env) ns))]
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
      (:recur :prim :math) (kids (:args node) env)
      :aget (into [{:node node :arr (:binding (:arr node)) :poly (poly (:idx node) env)}]
                  (accesses (:idx node) env))
      :aset (into [{:node node :arr (:binding (:arr node)) :poly (poly (:idx node) env) :write true}]
                  (kids [(:idx node) (:val node)] env))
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

;; --- the kernel -----------------------------------------------------------------

(defn- own-facts
  "The range facts, with every access to an iteration's own cell in bounds."
  [facts cells]
  (reduce (fn [fs id] (assoc fs id {:idx-int true :in-bounds true})) facts (keys cells)))

(defn check-kernel
  "Analyze (kernel params ranges body...). Answers
  {:params [{:name :id :type}] :dims [{:id :lim :extent :code}] :body node
   :facts {node-id fact} :writes #{param-index}
   :guard {:needs {param-index max-index} :rels [[param-index base k]]
           :cells {param-index scale} :ranges {param-index [lo hi]}}},
  the facts holding for a call the guard admits."
  [params ranges body form]
  (when-not (and (vector? ranges) (seq ranges) (even? (count ranges)) (<= (count ranges) 6)
                 (every? #(and (symbol? %) (nil? (namespace %))) (take-nth 2 ranges))
                 (apply distinct? (take-nth 2 ranges)))
    (ast/fail form "kernel takes its index ranges as [i n], [y h x w] or [z d y h x w]"))
  (when (empty? body) (ast/fail form "kernel has no body"))
  (binding [ast/*ids* (atom 0) ast/*instances* (atom {}) ast/*guesses* (atom {})]
    (let [ps (mapv (fn [p]
                     (when-not (and (symbol? p) (nil? (namespace p)))
                       (ast/fail p "kernel parameters are plain symbols"))
                     {:name (with-meta p nil) :id (fresh) :type (param-type p)
                      ;; bounds the caller expects of a long: the guard checks them
                      :range (:jolt.gpu/range (meta p))})
                   params)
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
                       {:instances insts :stack #{}})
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
          cells (check-races! (accesses inner base) ds base ps)
          ;; a parameter that is an extent is in 1..Integer/MAX_VALUE in any
          ;; dispatch there is
          assume (into (into {} (keep (fn [{:keys [extent]}]
                                        (when (= :local (:op extent)) [(:binding extent) [1 ranges/imax]])))
                             ds)
                       (keep (fn [p] (when (:range p) [(:id p) (:range p)])))
                       ps)
          {:keys [facts needs rels]} (ranges/analyze-fn ps tree assume)
          own? (set (keys cells))
          scales (reduce (fn [m {:keys [id arr]}]
                           (if (own? id) (update m (pos (:binding arr)) (fnil max 0) (cells id)) m))
                         {} (filter (comp #{:aget :aset} :op) (ast/nodes inner)))]
      {:params ps
       :dims (mapv #(assoc % :code (extent-code (:extent %) pos {})) ds)
       :body inner
       :facts (own-facts facts cells)
       :writes (into (sorted-set) (map #(pos (:binding (:arr %))) (filter #(= :aset (:op %)) (ast/nodes inner))))
       :guard {:needs (update-keys needs pos)
               :rels (mapv (fn [[a [kind id] k]] [(pos a) [kind (pos id)] k]) (sort-by str rels))
               :cells scales
               :ranges (into {} (keep-indexed (fn [k p] (when (:range p) [k (:range p)]))) ps)}})))

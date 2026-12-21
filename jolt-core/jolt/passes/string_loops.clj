(ns jolt.passes.string-loops
  "Loop-carried string accumulator lowering (Chez).

  A loop binding an empty-string accumulator whose every update is
  (str acc ...) -- and whose value is not observed anywhere else -- is
  rewritten to append into a StringBuilder and call toString at each loop
  exit that returns the accumulator. Recur arguments retain their left-to-right
  evaluation boundaries. At an update, the original str callee and its operands
  are read first, then its remaining operands render together before any later
  recur argument runs. A canonical callee appends that suffix; any other callee
  receives the materialized accumulator and continues in an ordinary loop.

  Any other read of the accumulator -- a test, a mid-loop use, a non-first
  str operand, a nested binding shadowing the name, or a tail form that
  reads it rather than returning it bare -- declines the rewrite."
  (:require [jolt.ir :as ir :refer [map-ir-children reduce-ir-children]]))

(defn- local-named? [node nm]
  (and (= :local (get node :op)) (= nm (get node :name))))

(defn- uses-local? [node nm]
  (let [op (get node :op)]
    (cond
      (= op :local) (= nm (get node :name))
      (= op :quote) false
      :else (reduce-ir-children (fn [hit c] (or hit (uses-local? c nm))) false node))))

(defn- binds-name? [node nm]
  (let [op (get node :op)]
    (cond
      (or (= op :let) (= op :loop))
      (some (fn [b] (= nm (nth b 0))) (get node :bindings))
      (= op :let-values)
      (some (fn [n] (= nm n)) (get node :names))
      (= op :fn)
      (some (fn [a]
              (or (some (fn [p] (= nm p)) (get a :params))
                  (= nm (get a :rest))))
            (get node :arities))
      (= op :try) (= nm (get node :catch-sym))
      :else false)))

(defn- shadowed? [node nm]
  (or (boolean (binds-name? node nm))
      (reduce-ir-children (fn [hit c] (or hit (shadowed? c nm))) false node)))

(defn- collect-locals [node names]
  (let [op (get node :op)
        names (cond
                (= op :local) (conj names (get node :name))
                (or (= op :let) (= op :loop))
                (reduce (fn [s b] (conj s (nth b 0))) names (get node :bindings))
                (= op :let-values)
                (reduce (fn [s n] (conj s n)) names (get node :names))
                (= op :fn)
                (reduce (fn [s a]
                          (let [s (reduce (fn [s p] (conj s p)) s (get a :params))
                                r (get a :rest)]
                            (if r (conj s r) s)))
                        names (get node :arities))
                (= op :try)
                (let [c (get node :catch-sym)] (if c (conj names c) names))
                :else names)]
    (reduce-ir-children (fn [s c] (collect-locals c s)) names node)))

(defn- next-name [used base]
  (loop [i 1]
    (let [nm (if (= i 1) base (str base i))]
      (if (contains? used nm) (recur (inc i)) nm))))

(defn- take-name! [used-atom base]
  (let [nm (next-name @used-atom base)]
    (swap! used-atom conj nm)
    nm))

(defn- core-str-call? [node]
  (let [f (get node :fn)]
    (and (= :invoke (get node :op))
         (or (and (= :var (get f :op)) (= "clojure.core" (get f :ns)) (= "str" (get f :name)))
             (and (= :host (get f :op)) (= "str" (get f :name)))))))

(defn- source-call [node source]
  (cond-> node
    (:pos source) (assoc :pos (:pos source))
    (:inline-chain source) (assoc :inline-chain (:inline-chain source))))

(defn- runtime-call [name args]
  (assoc (ir/invoke (ir/host-ref name) args) :runtime-call name))

(defn- runtime-ref [name]
  (assoc (ir/host-ref name) :runtime-ref true))

(defn- nth-call [x i]
  (runtime-call "jolt-nth" [x (ir/const i)]))

(defn- host-new-builder []
  {:op :host-new :class "StringBuilder" :args []})

(defn- sb-call [sb method args]
  {:op :host-call
   :method method
   :target (assoc (ir/local sb) :hint :sb)
   :args args
   :target-type :sb
   :target-class "java.lang.StringBuilder"
   :arg-casts []})

(defn- accumulator-value [ctx]
  (ir/if-node (ir/local (:flag ctx))
              (sb-call (:sb ctx) "toString" [])
              (:init ctx)))

(defn- canonical-str? [f]
  ;; the runtime's own eq test, not the clojure.core/identical? var: a program
  ;; that redefines str may redefine identical? too
  (runtime-call "jolt-identical?" [f (runtime-ref "jolt-str")]))

(defn- ordinary-result [v]
  (ir/vector-node [(ir/const false) v]))

(defn- fallback-result [args]
  (ir/vector-node [(ir/const true) (ir/vector-node args)]))

(defn- acc-update [arg acc]
  (cond
    (local-named? arg acc) {:kind :identity}
    (and (core-str-call? arg)
         (let [args (get arg :args)]
           (and (pos? (count args)) (local-named? (nth args 0) acc))))
    (let [more (vec (rest (get arg :args)))]
      (when-not (reduce (fn [hit a] (or hit (uses-local? a acc))) false more)
        {:kind :append :args more :node arg}))
    :else nil))

(defn- canonical-update [ctx source rendered]
  (if (empty? rendered)
    (ir/const nil)
    (let [suffix (source-call (runtime-call "jolt-str" (mapv ir/local rendered)) source)
          append (source-call (sb-call (:sb ctx) "append" [suffix]) source)]
      (ir/do-node [append] (ir/const nil)))))

(defn- ordinary-update [ctx f source rendered]
  (source-call
    (ir/invoke (ir/local f)
               (into [(accumulator-value ctx)] (mapv ir/local rendered)))
    source))

(defn- bind-str-update [ctx upd binds rendered]
  (let [f (take-name! (:used ctx) "__sbf")
        canonical (take-name! (:used ctx) "__sbc")
        next-value (take-name! (:used ctx) "__sbn")
        source (:node upd)
        callee (get source :fn)
        callee (if (= :host (:op callee)) (runtime-ref "jolt-str") callee)
        binds (conj binds [f callee])
        step (reduce (fn [[bs rs] a]
                       (let [tmp (take-name! (:used ctx) "__sba")]
                         [(conj bs [tmp a]) (conj rs tmp)]))
                     [binds rendered] (:args upd))
        binds (nth step 0)
        rendered (nth step 1)
        binds (conj binds [canonical (canonical-str? (ir/local f))])
        next-call (ir/if-node (ir/local canonical)
                              (canonical-update ctx source rendered)
                              (ordinary-update ctx f source rendered))]
    {:binds (conj binds [next-value next-call])
     :rendered rendered
     :canonical canonical
     :next-value next-value}))

(defn- bind-recur-arguments [node ctx upd]
  (let [idx (:idx ctx)
        n (:n ctx)
        args (get node :args)]
    (loop [j 0 binds [] recur-args [] fallback-args [] rendered [] step nil]
      (if (= j n)
        {:binds binds
         :recur-args recur-args
         :fallback-args fallback-args
         :step step}
        (if (= j idx)
          (let [s (bind-str-update ctx upd binds rendered)]
            (recur (inc j)
                   (:binds s)
                   (conj recur-args (ir/local (:sb ctx)))
                   (conj fallback-args (ir/local (:next-value s)))
                   (:rendered s)
                   s))
          (let [tmp (take-name! (:used ctx) "__sbr")]
            (recur (inc j)
                   (conj binds [tmp (nth args j)])
                   (conj recur-args (ir/local tmp))
                   (conj fallback-args (ir/local tmp))
                   rendered
                   step)))))))

(defn- rewrite-str-recur [node ctx upd]
  (let [plan (bind-recur-arguments node ctx upd)
        rendered (get-in plan [:step :rendered])
        canonical (get-in plan [:step :canonical])
        next-flag (if (seq rendered) (ir/const true) (ir/local (:flag ctx)))
        recur-node (assoc node :args (conj (:recur-args plan) next-flag))
        body (ir/if-node (ir/local canonical)
                         recur-node
                         (fallback-result (:fallback-args plan)))]
    (when (seq rendered) (reset! (:appended? ctx) true))
    (ir/let-node (:binds plan) body)))

(defn- rewrite-recur [node ctx]
  (let [args (get node :args)
        idx (:idx ctx)
        bad-other? (reduce
                     (fn [bad j]
                       (or bad
                           (and (not= j idx)
                                (uses-local? (nth args j) (:acc ctx)))))
                     false (range (:n ctx)))
        upd (acc-update (nth args idx) (:acc ctx))]
    (cond
      (or (not= (count args) (:n ctx)) bad-other? (nil? upd)) nil
      (= :identity (:kind upd))
      (assoc node :args (conj (assoc args idx (ir/local (:sb ctx)))
                              (ir/local (:flag ctx))))
      :else (rewrite-str-recur node ctx upd))))

(declare rewrite-tail)

(defn- rewrite-if-tail [node ctx]
  (when-not (uses-local? (:test node) (:acc ctx))
    (let [t (rewrite-tail (:then node) ctx)
          e (rewrite-tail (:else node) ctx)]
      (when (and (some? t) (some? e))
        (assoc node :then t :else e)))))

(defn- rewrite-do-tail [node ctx]
  (when-not (reduce (fn [bad s] (or bad (uses-local? s (:acc ctx))))
                    false (:statements node))
    (when-some [r (rewrite-tail (:ret node) ctx)]
      (assoc node :ret r))))

(defn- rewrite-let-tail [node ctx]
  (when-not (or (reduce (fn [bad b] (or bad (uses-local? (nth b 1) (:acc ctx))))
                        false (:bindings node))
                (shadowed? node (:acc ctx)))
    (when-some [r (rewrite-tail (:body node) ctx)]
      (assoc node :body r))))

(defn- rewrite-let-values-tail [node ctx]
  (when-not (uses-local? (:init node) (:acc ctx))
    (when-some [r (rewrite-tail (:body node) ctx)]
      (assoc node :body r))))

(defn- rewrite-tail [node ctx]
  (let [op (get node :op)]
    (cond
      (local-named? node (:acc ctx))
      (ordinary-result (accumulator-value ctx))

      (= op :if) (rewrite-if-tail node ctx)
      (= op :do) (rewrite-do-tail node ctx)
      (= op :let) (rewrite-let-tail node ctx)
      (= op :let-values) (rewrite-let-values-tail node ctx)
      (= op :recur) (rewrite-recur node ctx)

      :else
      (when-not (uses-local? node (:acc ctx))
        (ordinary-result node)))))

(defn- binding-conflict? [binds idx nm]
  (or (some (fn [j] (and (not= j idx) (= nm (nth (nth binds j) 0))))
            (range (count binds)))
      (reduce (fn [hit j]
                (or hit (uses-local? (nth (nth binds j) 1) nm)))
              false (range (inc idx) (count binds)))))

(defn- eligible-binding? [binds body i]
  (let [[nm init] (nth binds i)]
    (when (and (string? nm)
               (= :const (get init :op))
               (= "" (get init :val))
               (not (binding-conflict? binds i nm))
               (not (shadowed? body nm)))
      [nm init])))

(defn- host-str-runtime-calls [node]
  (let [node (map-ir-children host-str-runtime-calls node)
        f (:fn node)]
    (if (and (= :invoke (:op node)) (= :host (:op f)) (= "str" (:name f)))
      (assoc node :runtime-call "jolt-str")
      node)))

(defn- fallback-loop [node body result state]
  (let [body (host-str-runtime-calls body)
        binds (mapv (fn [j b]
                      [(nth b 0) (nth-call (ir/local state) j)])
                    (range (count (:bindings node)))
                    (:bindings node))]
    (ir/let-node [[state (nth-call (ir/local result) 1)]]
                 (assoc node :bindings binds :body body))))

(defn- wrap-ordinary-fallback [node orig-body new-body ctx]
  (let [builder (assoc node
                       :bindings (conj (assoc (:bindings node) (:idx ctx)
                                              [(:sb ctx) (host-new-builder)])
                                       [(:flag ctx) (ir/const false)])
                       :body new-body)
        result (take-name! (:used ctx) "__sbx")
        state (take-name! (:used ctx) "__sbv")]
    (ir/let-node [[result builder]]
                 (ir/if-node (nth-call (ir/local result) 0)
                             (fallback-loop node orig-body result state)
                             (nth-call (ir/local result) 1)))))

(defn- try-string-binding [node orig-body i]
  (let [binds (:bindings node)
        body (:body node)]
    (when-some [[nm init] (eligible-binding? binds body i)]
      (let [used (atom (collect-locals node #{}))
            sb (take-name! used "__strsb")
            flag (take-name! used "__strf")
            appended? (atom false)
            ctx {:acc nm :idx i :sb sb :flag flag :init init
                 :n (count binds) :used used :appended? appended?}
            new-body (rewrite-tail body ctx)]
        (when (and (some? new-body) @appended?)
          (wrap-ordinary-fallback node orig-body new-body ctx))))))

;; ORIG-BODY is the loop's body before its inner loops were lowered. The fallback
;; runs it: it is the original program, and a lowered inner loop already carries
;; a fallback copy of its own, so copying it again would double the code at each
;; level of nested string loops.
(defn- try-loop [node orig-body]
  (let [n (count (:bindings node))]
    (loop [i 0]
      (if (= i n)
        node
        (or (try-string-binding node orig-body i)
            (recur (inc i)))))))

(defn lower-string-loops
  "Rewrite eligible loop-carried string accumulators in NODE (bottom-up).
  Chez only; debug-locals builds keep their source locals visible."
  [node unit]
  (if (and unit
           (= :chez @(:target unit))
           (not @(:debug-locals? unit)))
    (let [lowered (map-ir-children (fn [c] (lower-string-loops c unit)) node)]
      (if (= :loop (get lowered :op)) (try-loop lowered (:body node)) lowered))
    node))

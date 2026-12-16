(ns jolt.passes.string-loops
  "Loop-carried string accumulator lowering (Chez).

  A loop binding an empty-string accumulator whose every update is
  (str acc ...) -- and whose value is not observed anywhere else -- is
  rewritten to append the rendered operands into a StringBuilder and call
  toString at each loop exit that returns the accumulator. This turns the
  O(n^2) copy-per-iteration accumulator (docs/performance-idioms.md) into
  O(n) appends without changing evaluation or rendering order: recur
  arguments are evaluated left to right into temps, then each appended
  operand is rendered in order (matching str's argument/render split).

  Any other read of the accumulator -- a test, a mid-loop use, a non-first
  str operand, a nested binding shadowing the name, or a tail form that
  reads it rather than returning it bare -- declines the rewrite."
  (:require [jolt.ir :refer [map-ir-children reduce-ir-children]]))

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

(defn- str-node [x]
  {:op :invoke
   :fn {:op :var :ns "clojure.core" :name "str"}
   :args [x]})

(defn- host-new-builder []
  {:op :host-new :class "StringBuilder" :args []})

(defn- sb-call [sb method args]
  {:op :host-call
   :method method
   :target {:op :local :name sb :hint :sb}
   :args args
   :target-type :sb
   :target-class "java.lang.StringBuilder"
   :arg-casts []})

(defn- acc-update [arg acc]
  (cond
    (local-named? arg acc) {:kind :identity}
    (and (core-str-call? arg)
         (let [args (get arg :args)]
           (and (pos? (count args)) (local-named? (nth args 0) acc))))
    (let [more (vec (rest (get arg :args)))]
      (if (reduce (fn [hit a] (or hit (uses-local? a acc))) false more)
        nil
        {:kind :append :args more}))
    :else nil))

(defn- rewrite-recur [node ctx]
  (let [acc (:acc ctx)
        sb (:sb ctx)
        flag (:flag ctx)
        idx (:idx ctx)
        n (:n ctx)
        args (get node :args)]
    (if (not= (count args) n)
      nil
      (let [bad-other? (reduce
                         (fn [bad j]
                           (if (and (not= j idx) (uses-local? (nth args j) acc)) true bad))
                         false (range n))
            upd (acc-update (nth args idx) acc)
            flag-local {:op :local :name flag}]
        (cond
          (or bad-other? (nil? upd)) nil
          (or (= (:kind upd) :identity) (empty? (:args upd)))
          (assoc node :args (conj (assoc args idx {:op :local :name sb}) flag-local))
          :else
          (let [used (:used ctx)
                rest-args (:args upd)
                raw-binds (loop [j 0
                                 out []
                                 new-args []
                                 rendered []]
                            (if (= j n)
                              [out new-args rendered]
                              (if (= j idx)
                                (let [step (reduce
                                             (fn [[out new-args rendered] a]
                                               (let [tmp (take-name! used "__sba")]
                                                 [(conj out [tmp a])
                                                  new-args
                                                  (conj rendered tmp)]))
                                             [out new-args rendered] rest-args)]
                                  (recur (inc j) (nth step 0)
                                         (conj (nth step 1) {:op :local :name sb})
                                         (nth step 2)))
                                (let [tmp (take-name! used "__sbr")
                                      out (conj out [tmp (nth args j)])
                                      new-args (conj new-args {:op :local :name tmp})]
                                  (recur (inc j) out new-args rendered)))))
                binds (nth raw-binds 0)
                new-args (conj (nth raw-binds 1) {:op :const :val true})
                rendered (nth raw-binds 2)
                appends (mapv (fn [tmp]
                                (sb-call sb "append"
                                         [(str-node {:op :local :name tmp})]))
                              rendered)
                _ (reset! (:appended? ctx) true)
                recur-node (assoc node :args new-args)
                body (if (empty? appends)
                       recur-node
                       {:op :do :statements appends :ret recur-node})]
            (if (empty? binds)
              body
              {:op :let :bindings binds :body body})))))))

(declare rewrite-tail)

(defn- rewrite-tail [node ctx]
  (let [op (get node :op)
        acc (:acc ctx)]
    (cond
      (local-named? node acc)
      ;; Preserve the initial value's identity when no append ran (loop exits
      ;; on its first test), matching (loop [acc ""] ... acc) returning the
      ;; literal object.
      {:op :if
       :test {:op :local :name (:flag ctx)}
       :then (sb-call (:sb ctx) "toString" [])
       :else (:init ctx)}

      (= op :if)
      (if (uses-local? (get node :test) acc)
        nil
        (let [t (rewrite-tail (get node :then) ctx)
              e (rewrite-tail (get node :else) ctx)]
          (if (or (nil? t) (nil? e))
            nil
            (assoc node :then t :else e))))

      (= op :do)
      (if (reduce (fn [bad s] (or bad (uses-local? s acc))) false (get node :statements))
        nil
        (let [r (rewrite-tail (get node :ret) ctx)]
          (if (nil? r) nil (assoc node :ret r))))

      (= op :let)
      (if (or (reduce (fn [bad b] (or bad (uses-local? (nth b 1) acc)))
                      false (get node :bindings))
              (shadowed? node acc))
        nil
        (let [r (rewrite-tail (get node :body) ctx)]
          (if (nil? r) nil (assoc node :body r))))

      (= op :let-values)
      (if (uses-local? (get node :init) acc)
        nil
        (let [r (rewrite-tail (get node :body) ctx)]
          (if (nil? r) nil (assoc node :body r))))

      (= op :recur) (rewrite-recur node ctx)

      :else
      (if (uses-local? node acc) nil node))))

(defn- try-loop [node unit]
  (let [binds (get node :bindings)
        body (get node :body)
        n (count binds)]
    (loop [i 0]
      (if (>= i n)
        node
        (let [b (nth binds i)
              nm (nth b 0)
              init (nth b 1)]
          (if (and (string? nm)
                   (= :const (get init :op))
                   (string? (get init :val))
                   (= "" (get init :val))
                   (not (shadowed? body nm)))
            (let [used (atom (collect-locals node #{}))
                  sb (take-name! used "__strsb")
                  flag (take-name! used "__strf")
                  appended? (atom false)
                  ctx {:acc nm :idx i :sb sb :flag flag :init init
                       :n n :used used :appended? appended?}
                  new-body (rewrite-tail body ctx)]
              (if (and (some? new-body) @appended?)
                (assoc node
                       :bindings (conj (assoc binds i [sb (host-new-builder)])
                                       [flag {:op :const :val false}])
                       :body new-body)
                (recur (inc i))))
            (recur (inc i))))))))

(defn lower-string-loops
  "Rewrite eligible loop-carried string accumulators in NODE (bottom-up).
  Chez only; debug-locals builds keep their source locals visible."
  [node unit]
  (let [node (map-ir-children (fn [c] (lower-string-loops c unit)) node)]
    (if (and (= :loop (get node :op))
             unit
             (= :chez @(:target unit))
             (not @(:debug-locals? unit)))
      (try-loop node unit)
      node)))

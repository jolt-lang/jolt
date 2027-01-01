(ns jolt.analyzer.locals
  "What the local names of a form stand for (jolt.analyzer): the values a let or a loop
  binds, and in a deftype method the mutable fields, which are places and not values."
  (:require [jolt.ir :refer [const local var-ref let-node invoke coerce-node reduce-ir-children]]
            [jolt.host :refer [form-sym-name form-sym-ns form-sym-meta form-elements]]
            [jolt.analyzer.hints :refer [jvm-boolean-prim? hint-of init-proves-hint add-hint ahint-of
                                         sym-tag-class init-jclass add-jclass binding-jlocal
                                         binding-pcast add-jlocal static-invoke drop-shadowed
                                         binding-unbox-kind prim-init-cast-kind prim-cast-node
                                         jtag-node]]))

;; ---- the mutable fields of a deftype method ------------------------------------
;; The deftype macro binds a mutable field in the let around a method's body, as it
;; does the others: its binder, marked :jolt/mutable-field, and the read of it,
;; (__deftype-mutable-slot this :f i n). The name stands for the field and not for a
;; value, though: the let binds nothing, a reference to it is that read, made where
;; the reference is, and set! writes the slot. The env's :places has each one by name:
;; the instance's name, the operands that say where the field is, and the binder.
;; What hides a local hides one (add-locals).
;;
;; When a local takes the instance's name, the places read an alias of it, which the
;; let that named them then binds (bind-self). :place-self is the instance's name, the
;; alias and whether it is needed.
(defn- hide-self [env names]
  (let [{:keys [self alias used]} (:place-self env)]
    (if (some (fn [n] (= n self)) names)
      (do (reset! used true)
          (-> (dissoc env :place-self)
              (add-jclass alias (get (:jclasses env) self))
              (assoc :places (into {} (map (fn [[nm p]] [nm (assoc p :self alias)]) (:places env))))))
      env)))
(defn bind-self [outer env pairs]
  (let [s (:place-self env)]
    (if (and s (nil? (:place-self outer)) @(:used s))
      (into [[(:alias s) (local (:self s))]] pairs)
      pairs)))
;; A new binding of a name forgets what was known about the one it shadows: its
;; type hint and its JVM primitive type. An outer ^String s used to lend its hint
;; to an inner, unhinted s, since add-hint only ever adds.
(defn add-locals [env names]
  (let [env (if (:place-self env) (hide-self env names) env)]
    (drop-shadowed (assoc env :locals (reduce conj (:locals env) names)) names)))
;; The [name init] pair of a let or loop local BSYM whose init is the node INIT0, and
;; the env of what follows it.
(defn bind-local [ctx env bsym init0]
  (let [nm (form-sym-name bsym)
        ;; a ^doubles/^longs/^objects/... let binding wraps its init in a
        ;; :coerce of the array kind, so jolt.passes.numeric seeds the local
        ;; for the direct aget/aset paths. A node, not a key on the init:
        ;; the inline fixpoint rebuilds inits (flatten hoists a let-valued
        ;; one, a splice replaces an invoke), and a key on the old node was
        ;; lost with it. The back end emits an array-kind coerce as its expr.
        ;; ^long/^double over a primitive init: cast once, here (hints.clj
        ;; prim-init-cast-kind); a recur into a loop local cast this way
        ;; is cast the same (analyze-recur)
        pk (prim-init-cast-kind ctx bsym init0 env)
        init0 (if pk (prim-cast-node pk init0) init0)
        ak (ahint-of ctx bsym)
        init (if ak (coerce-node ak init0) init0)
        ;; a let nested in an argument types its locals from their inits,
        ;; not seeing the tag that types this one (hints.clj jvm-type)
        init (jtag-node ctx init (form-sym-meta bsym))
        uk (binding-unbox-kind ctx bsym init)
        pc (binding-pcast bsym pk)
        ;; an explicit hint wins; init-proves-hint only fills in where the
        ;; programmer wrote nothing.
        e (-> (add-locals env [nm])
              (cond-> uk (assoc-in [:dcasts nm] uk))
              (cond-> (some? pc) (assoc-in [:pcasts nm] pc))
              (add-hint nm (or (hint-of ctx bsym) (init-proves-hint init)))
              (add-jclass nm (or (sym-tag-class ctx bsym) (init-jclass ctx init env)))
              (add-jlocal nm (binding-jlocal ctx bsym init env)))]
    [[nm init]
     (if (jvm-boolean-prim? init env)
       (assoc-in e [:jprims nm] :boolean)
       e)]))
;; BSYM as a place, READ-FORM the read of its field.
(defn add-place [env bsym read-form gen-name]
  (let [[_ inst field index n] (vec (form-elements read-form))
        nm (form-sym-name bsym)
        self (form-sym-name inst)
        env (add-locals env [nm])
        env (if (:place-self env)
              env
              (assoc env :place-self {:self self :alias (gen-name "self") :used (atom false)}))]
    (assoc-in env [:places nm] {:self self :at [(const field) (const index) (const n)] :binder bsym})))
(defn place-of [env sym]
  (when (nil? (form-sym-ns sym)) (get (:places env) (form-sym-name sym))))
;; A read has the type of the field's ^tag; the slot read of a primitive one has its
;; type already (hints.clj core-helper-jtype).
(defn read-place [ctx env place]
  (let [m (form-sym-meta (:binder place))
        node (static-invoke ctx (var-ref "clojure.core" "__deftype-mutable-slot")
                            (into [(local (:self place))] (:at place)) env nil)]
    (if (get m :jolt/prim-field) node (jtag-node ctx node m))))
(defn write-place [place val-node]
  (invoke (var-ref "clojure.core" "__deftype-slot-set!")
          (conj (into [(local (:self place))] (:at place)) val-node)))
(defn captured-node [pairs node]
  (if (seq pairs) (assoc (let-node pairs node) :captures-places true) node))
;; A closure made in the method keeps each field it names at the value the field had
;; then, as the reference's does: inside, the name is an ordinary local, which set!
;; refuses, bound around the literal to a read made there. F analyzes the literal in
;; the env it is given.
(defn capture-places [ctx env f]
  (let [places (:places env)
        [pairs env*] (reduce (fn [[ps e] nm]
                               (let [p (get places nm)
                                     [pair e*] (bind-local ctx e (:binder p) (read-place ctx env p))]
                                 [(conj ps pair) e*]))
                             [[] (dissoc env :places :place-self)]
                             (sort (keys places)))
        node (f env*)
        frees (set (:free-names node))]
    (captured-node (filterv (fn [[nm _]] (contains? frees nm)) pairs) node)))
;; Does NODE run without setting a field?
(defn- sets-nothing? [node]
  (case (:op node)
    (:const :quote :local :var :the-var :fn :load-time-value) true
    (:vector :map :set) (reduce-ir-children (fn [ok c] (and ok (sets-nothing? c))) true node)
    :invoke (and (= "clojure.core" (:ns (:fn node))) (= "__deftype-mutable-slot" (:name (:fn node))))
    false))
;; NODES are what one call evaluates, in order. The fields their closures capture,
;; read in front of the call, so that it still sees the literals themselves (a lazy
;; seq's thunk, a reify's methods, the fn mapv is given), and the nodes without them.
;; A closure behind something that could set a field keeps its own reads.
(defn lift-captured [nodes]
  (loop [i 0 pairs [] out [] movable? true]
    (if (= i (count nodes))
      [pairs out]
      (let [n (nth nodes i)
            lift? (and movable? (:captures-places n))
            n* (if lift? (:body n) n)
            has (set (map first pairs))]
        (recur (inc i)
               (if lift? (into pairs (remove (fn [[nm _]] (contains? has nm)) (:bindings n))) pairs)
               (conj out n*)
               (and movable? (sets-nothing? n*)))))))

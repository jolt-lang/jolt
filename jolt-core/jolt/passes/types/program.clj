(ns jolt.passes.types.program
  "Bookkeeping of the whole-program fixpoint (jolt.passes.types.whole): which
  defs it types, the param slots their callers fill, the memo that skips a node
  whose inputs did not move, and the seeds picked from the result. No inference
  walk here; the driver folds each walk's outputs in."
  (:require [jolt.ir :refer [reduce-ir-children map-ir-children]]
            [jolt.op-registry :as op-registry]
            [jolt.host :refer [dl-mark form-sym? form-sym-name]]
            [jolt.passes.types.lattice :refer [join]]
            [jolt.passes.types.params :refer [bound-in]]))

(defn var-key
  "\"ns/name\" of a :var, :the-var or :def node."
  [node]
  (str (get node :ns) "/" (get node :name)))

;; --- the vars a program holds ----------------------------------------------------
;; A program holds a var when it can give it another root as it runs, as with-redefs and
;; alter-var-root do. A call of f is then a call of whatever its var holds, so nothing may
;; be concluded from the definition of f, nor a copy of its body stand in for the call.
;; mark-held marks each node naming such a var :held, for whatever would to ask. Not seen:
;; a method of Var called by reflection.
(def ^:private var-readers
  "Core fns that only read the var they are handed, or change its metadata."
  #{"deref" "var-get" "bound?" "thread-bound?" "meta" "alter-meta!" "reset-meta!"})
(def ^:private root-setters
  "Core fns that give another root to the var they are handed or name, or to each key of
  the map."
  #{"alter-var-root" "with-redefs-fn" "intern"})
(def ^:private root-methods "Var's methods that do." #{"bindRoot" "alterRoot" "unbindRoot" "setDynamic"})

(defn- core-name [n]
  (when (and (contains? #{:var :the-var} (get n :op)) (= "clojure.core" (get n :ns))) (get n :name)))
(defn- core-call
  "The name of the core fn that N calls, or nil. (Var/intern ..) calls intern."
  [n]
  (let [f (get n :fn)]
    (cond (not= :invoke (get n :op)) nil
          (and (= :host-static (get f :op)) (= "intern" (get f :member))) "intern"
          :else (core-name f))))

(defn- interned
  "What stands for the var of the name NM in the namespace NS, two nodes: one that names it
  where both are quoted."
  [ns nm]
  (let [[ns-sym sym] (map (fn [n] (when (= :quote (get n :op)) (get n :form))) [ns nm])]
    (if (and (form-sym? ns-sym) (form-sym? sym))
      {:op :the-var :ns (form-sym-name ns-sym) :name (form-sym-name sym)}
      nm)))
(defn- rerooted
  "The operands that stand for a var the call N gives another root, nil when it is no call
  that does so."
  [n]
  (let [setter (core-call n) [arg nm & root] (get n :args)]
    (cond (= "alter-var-root" setter) [arg]
          (= "intern" setter) (if root [(interned arg nm)] [])
          (= "with-redefs-fn" setter) (cond (= :map (get arg :op)) (map first (get arg :pairs))
                                            (= "hash-map" (core-call arg)) (take-nth 2 (get arg :args))
                                            :else [arg])
          (and (= :host-call (get n :op)) (contains? root-methods (get n :method))) [(get n :target)])))

(defn redefined
  "The keys that more than one def in NODES gives a value, wherever the def sits: which
  definition a call reaches depends on when it runs, so no one body types them."
  [nodes]
  (letfn [(walk [acc n]
            (let [k (when (and (= :def (get n :op)) (get n :init)) (var-key n))
                  acc (cond (nil? k) acc
                            (contains? (nth acc 0) k) (update acc 1 conj k)
                            :else (update acc 0 conj k))]
              (reduce-ir-children walk acc n)))]
    (nth (reduce walk [#{} #{}] nodes) 1)))

(defn- def-keys-by-name [nodes]
  (letfn [(walk [acc n]
            (let [acc (if (= :def (get n :op))
                        (update acc (get n :name) (fnil conj #{}) (var-key n))
                        acc)]
              (reduce-ir-children walk acc n)))]
    (reduce walk {} nodes)))

(defn- intern-simple-name [n]
  (when (= "intern" (core-call n))
    (let [[_ nm & root] (get n :args)]
      (when (and root (= :quote (get nm :op)) (form-sym? (get nm :form)))
        (form-sym-name (get nm :form))))))

(defn held-vars
  "The keys of the vars that NODES, top-level forms, hold: each one that a call giving it
  another root names, (alter-var-root #'f ..). When they give one to a var they do not name,
  or OPEN? code the build cannot see may, also each of NAMED, the keys of those reached by a
  literal name, and each that NODES take as a value for more than to read it. What a def
  answers is its var, taken unless it is what the form itself answers, which goes nowhere."
  [nodes named open?]
  (letfn [(names? [v] (or (= :the-var (get v :op)) (= :def (get v :op))))
          (taken [acc n]
            (let [op (get n :op) vars (rerooted n)]
              (cond (= :def op) (update (untaken acc n) :taken conj (var-key n))
                    (= :set-var op) (reduce-ir-children taken (update acc :named conj (var-key n)) n)
                    (contains? root-setters (core-name n)) (assoc acc :any? true)
                    (= :the-var op) (update acc :taken conj (var-key n))
                    vars (let [acc (if-let [sn (intern-simple-name n)]
                                     (update acc :simple conj sn)
                                     acc)]
                           (reduce taken (reduce (fn [a v] (if (names? v)
                                                             (update a :named conj (var-key v))
                                                             (assoc a :any? true)))
                                                 acc vars)
                                   (if (= :invoke op) (get n :args) (cons (get n :target) (get n :args)))))
                    (contains? var-readers (core-call n)) (let [[v & more] (get n :args)]
                                                            (reduce taken (untaken acc v) more))
                    :else (reduce-ir-children taken acc n))))
          (untaken [acc n]
            (case (get n :op)
              :the-var acc
              :def (reduce-ir-children taken acc n)
              (:do :if :try) (reduce-ir-children untaken acc n)
              :let (untaken (reduce (fn [a b] (taken a (nth b 1))) acc (get n :bindings)) (get n :body))
              (taken acc n)))]
    (let [found (reduce untaken {:named #{} :taken #{} :simple #{} :any? open?} nodes)
          base (if (:any? found)
                 (into (into (:named found) (:taken found)) named)
                 (:named found))
          by-simple (when (seq (:simple found))
                      (let [by-nm (def-keys-by-name nodes)]
                        (mapcat (fn [sn] (get by-nm sn)) (:simple found))))]
      (into base by-simple))))

(defn mark-held
  "NODE with each :var and :def node in it that names one of the vars HELD, a set of keys,
  marked :held. A native op's direct call at an admitted arity is not: it is compiled in
  place and never reads its var."
  [held node]
  (letfn [(native-call? [n]
            (let [f (get n :fn) nm (get f :name) arity? (get op-registry/op-arity nm)]
              (and (= :var (get f :op))
                   (= "clojure.core" (get f :ns))
                   (contains? op-registry/native-ops nm)
                   (or (nil? arity?) (arity? (count (get n :args)))))))
          (held? [n] (contains? held (var-key n)))
          (walk [n]
            (let [op (get n :op)]
              (cond
                (and (= :invoke op) (native-call? n))
                (assoc n :args (mapv walk (get n :args)))
                (and (or (= :var op) (= :def op)) (held? n))
                (assoc (map-ir-children walk n) :held true)
                :else (map-ir-children walk n))))]
    (walk node)))

(defn- untyped-reason
  "Why NODE, a def of a fn, gets no param types from its callers, or nil when it
  does: a body is typed as one fn under one name. AGAIN is what redefined answers."
  [node again]
  (let [f (get node :init) arities (get f :arities) a (first arities) own (get f :name)]
    (cond
      (next arities) "it has several arities"
      (get a :rest) "it is variadic"
      (contains? again (var-key node)) "it is defined more than once"
      (and own (or (some #{own} (get a :params)) (contains? (bound-in (get a :body)) own)))
      "it binds a local of its own name"
      :else nil)))

(defn fn-defs
  "[[node reason] ...] for each def of a fn in NODES, in order; reason says why its
  params are not typed, nil when they are."
  [nodes]
  (let [again (redefined nodes)]
    (keep (fn [d] (when (and (= :def (get d :op)) (= :fn (get (get d :init) :op)))
                    [d (untyped-reason d again)]))
          nodes)))

;; A call a runtime direct-linked form makes to a fn an earlier direct-linked def
;; stamped (jolt.host/dl-mark): [token type], the token naming that def and the
;; return type its body proved. Not the def being typed: its own var holds the
;; previous definition while it compiles.
(defn dl-call-mark [c env]
  (let [f (:fnode c)]
    (when (and (:var? c) (not= (var-key f) (get env :defining)))
      (dl-mark nil (get f :ns) (get f :name) (:n c)))))

;; what the walk of def K's body knows of the fn itself. :self-* is its own arity,
;; which a nested closure leaves (infer-fn); :own-* is the fn, whose name still
;; means it in there.
(defn self-env [s k]
  {:self-name (:name s) :self-key k :self-params (:self-params s)
   :own-name (:own-name s) :own-key k})

;; var-key -> {:params [names] :body ir} for each fn def typed from its callers.
;; :own-name is the name the fn literal binds to itself, if it has one.
;; :self-params is :params with nil for one the body rebinds, whose name in a
;; self-call may be another value. :rebindable? marks a ^:redef/^:dynamic def and one
;; whose var the program holds: its params are typed by its callers as any fn's are, but
;; a call to it can reach another fn, so its return type says nothing about the call's.
(defn wp-specializable [nodes]
  (reduce (fn [m [d reason]]
            (if reason
              m
              (let [f (get d :init) a (first (get f :arities))
                    bound (bound-in (get a :body))]
                (assoc m (var-key d)
                       {:name (get d :name) :own-name (get f :name)
                        :params (get a :params) :body (get a :body)
                        :self-params (mapv (fn [p] (when-not (contains? bound p) p)) (get a :params))
                        :rebindable? (or (get d :held) (jolt.ir/closed-world-opt-out? (get d :meta)))}))))
          {} (fn-defs nodes)))

(defn wp-empty-ptypes [spec ks]
  (reduce (fn [m k] (assoc m k (vec (repeat (count (:params (get spec k))) nil)))) {} ks))

;; join one call's arg types into its (specializable) callee's param slots.
(defn- wp-accum [pt spec calls]
  (reduce (fn [pt2 c]
            (let [callee (nth c 0) args (nth c 1)]
              (if (contains? spec callee)
                (let [cur (get pt2 callee)]
                  (assoc pt2 callee
                         (vec (map-indexed
                                (fn [i t] (if (< i (count args)) (join t (nth args i)) t)) cur))))
                pt2)))
          pt calls))

;; JOLT_NO_WP_MEMO=1 disables the walk skip; the pass then walks every node
;; every pass. The memoized and unmemoized passes must produce identical
;; seeds/field types, so an A/B of the two over the same program is the
;; equivalence check.
(def ^:private wp-memo-off? (jolt.host/getenv "JOLT_NO_WP_MEMO"))

;; the keys whose current return types a walk can read (its collected call heads),
;; as a stable set.
(defn- wp-call-keys [calls]
  (reduce (fn [s c] (conj s (nth c 0))) (sorted-set) calls))

(defn wp-entry-matches?
  "Whether the walk entry E (wp-memo-entry) stands for a walk of its node under
  the current inputs: the node's param SEEDS, the return types RETS, the lean
  field types FTYPES and whether self-recursive calls are collected (SELF-REC?).
  It does when every one of them that walk read is unchanged: its seeds, the
  return type of each key it calls, each field type it took from the box, and
  the flag, if any self call or recur consulted it."
  [e seeds rets ftypes self-rec?]
  (and (not wp-memo-off?) (= seeds (:seeds e))
       (or (not (:self-sensitive? e)) (= self-rec? (:self-rec? e)))
       (every? (fn [d] (= (get rets d) (get (:vals e) d))) (:deps e))
       (every? (fn [[fk v]] (= v (get-in ftypes fk))) (:fields e))))

(defn wp-find-entry
  "The entry in HIST, a node's walks newest first, that stands for a walk under
  the current inputs (wp-entry-matches?), or nil. A node's walks are kept across
  the fixpoint's phases and field rounds, so a round that replays the last one's
  trajectory re-walks only the nodes the changed field types reach."
  [hist seeds rets ftypes self-rec?]
  (some (fn [e] (when (wp-entry-matches? e seeds rets ftypes self-rec?) e)) hist))

;; fold one node's walk outputs (fresh or recorded) into the pass accumulator:
;; its return type under its key `rk` (nil for a non-specializable node) and its
;; calls' arg types into the callees' param slots. `counter` is :walked/:skipped.
(defn wp-contribute [acc spec rk ret calls counter]
  (-> acc
      (update counter inc)
      (cond-> rk (assoc-in [:rets rk] ret))
      (update :ptypes wp-accum spec calls)))

;; the entry a fresh walk `r` of a node leaves: what it read (seeds, the return
;; types of the keys it calls, field types, the self-rec flag if a self call
;; consulted it) and what it produced. `prev` is the node's latest earlier entry,
;; whose deps it keeps.
(defn wp-memo-entry [prev rets rk seeds r {:keys [writes escapes fields self-sensitive? self-rec?]}]
  (let [calls (nth r 2)
        deps (cond-> (into (or (:deps prev) (sorted-set)) (wp-call-keys calls))
               rk (conj rk))]
    {:deps deps
     :vals (reduce (fn [m d] (assoc m d (get rets d))) {} deps)
     :seeds seeds :fields fields
     :self-sensitive? self-sensitive? :self-rec? self-rec?
     :ret (when rk (nth r 0)) :calls calls
     :writes writes :escapes escapes}))

(defn wp-pick-seeds
  "def-key -> {param-name -> type} for each specializable def's params whose
  converged type satisfies keep?."
  [spec ks seed-ptypes keep?]
  (reduce (fn [m k]
            (let [s (get spec k)
                  by-name (into {} (map vector (:params s) (get seed-ptypes k)))
                  pm (reduce-kv (fn [pm nm t] (if (and t (keep? t)) (assoc pm nm t) pm))
                                {} by-name)]
              (if (seq pm) (assoc m k pm) m)))
          {} ks))

(ns jolt.passes.types.calls
  "What a call returns, for jolt.passes.types: the type a call through a callee
  node answers before any call pattern looks at its arguments — a record
  constructor's struct, a user fn's fixpoint estimate, a protocol method's joined
  impl return, or a library fn's declared return. Reads the inference env; no
  inference walk."
  (:require [jolt.host :refer [protocol-method-var?]]
            [jolt.passes.types.lattice :refer
             [mk-vec type-depth num-ret-fns vector-ret-fns str-ret-fns string-ns-ret-fns]]
            [jolt.passes.types.records :refer [record-type-from-entry]]))

(defn var-key [fnode] (str (get fnode :ns) "/" (get fnode :name)))
;; The protocol-method registry entry for a call through fnode's var, or nil.
;; The registry records what defprotocol declared, but the var can since have
;; been redefined -- a defmulti or defn over the name, or a fresh var after
;; ns-unmap -- and a call through it is then no protocol call at all.
(defn protocol-method-of [env fnode]
  (let [pm (get (get env :protocol-methods) (var-key fnode))]
    (when (and pm (some? (protocol-method-var? nil (get fnode :ns) (get fnode :name))))
      pm)))

;; The declared return type of a library fn, by bare name.
;; Every table here is keyed by BARE NAME, so which
;; namespace the name came from has to gate the lookup
;; rather than being checked inside it — clojure.core
;; and clojure.string share names whose return types
;; differ (core/replace is polymorphic, string/replace
;; is always a string; core/reverse answers a seq,
;; string/reverse a string). One `case` per ns keeps a
;; name from ever being read against another ns's
;; table, which a shared `nm` plus per-arm ns tests
;; only achieves by there happening to be no overlap.
(defn- library-ret-type [fnode]
  (let [nm (get fnode :name)]
    (case (get fnode :ns)
      "clojure.core"
      (cond (nil? nm) :any
            (contains? num-ret-fns nm) :num
            (contains? vector-ret-fns nm) (mk-vec :any)
            (contains? str-ret-fns nm) :str
            :else :any)
      "clojure.string"
      (if (contains? string-ns-ret-fns nm) :str :any)
      :any)))

;; a protocol-method call types as its impls' joined return
;; (monomorphic): so (:ray (scatter m ..)) reads off a Ray. nil when unknown.
(defn- protocol-ret-type [fnode env]
  (let [pm (protocol-method-of env fnode)
        pmr (when pm (get @(:pm-rets (:unit env)) (str (nth pm 0) "/" (nth pm 1))))]
    (when (and pmr (not= pmr :any)) pmr)))

;; a user fn whose return type the fixpoint has estimated
(defn- var-call-ret-type [fnode env]
  (let [shapes (get env :record-shapes)
        rs (get shapes (var-key fnode))
        r (when-not rs (get (get env :rtenv) (var-key fnode)))]
    (cond
      ;; record ctor -> struct of declared shape; :shape
      ;; is the DECLARED field order the back end indexes by, :type
      ;; the record tag (devirt), and field types come from the
      ;; declared hints so nested records stay typed
      rs (record-type-from-entry rs (var-key fnode) type-depth shapes)
      r r
      :else (let [pr (protocol-ret-type fnode env)]
              (if pr pr (library-ret-type fnode))))))

(defn call-ret-type [fnode env]
  (let [op (get fnode :op)]
    (cond
      (= op :var) (var-call-ret-type fnode env)
      (= op :host) (let [nm (get fnode :name)]
                    (cond (contains? num-ret-fns nm) :num
                           (contains? vector-ret-fns nm) (mk-vec :any)
                           :else :any))
      ;; `defn` names its fn, so a self-recursive call resolves through that name as
      ;; a :local, not a :var — but it is the same fn, so it returns whatever the
      ;; fixpoint has estimated for the enclosing def (the same rtenv entry the :var
      ;; path reads, reached through the local binding). Without this every
      ;; self-recursive defn reads :any at its own recursive sites: a recursive
      ;; constructor like (defn make-tree [d] ... (->Node (make-tree ..) ..)) fed
      ;; :any into its own ctor args, so the record's field types never resolved.
      ;; A `def` + anonymous `fn` was unaffected, which is why this stayed hidden.
      (and (= op :local) (get env :self-key) (= (get fnode :name) (get env :self-name)))
      (let [r (get (get env :rtenv) (get env :self-key))] (if r r :any))
      :else :any)))

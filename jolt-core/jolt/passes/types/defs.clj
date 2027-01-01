(ns jolt.passes.types.defs
  "What the definitions of a program say of its calls (RFC 0006). A form checked by itself
  takes each var of the program to hold anything. `jolt build` has every definition, so it
  holds a call of one of them against what it says: how many arguments a fn, a constructor
  or a protocol method takes, which kinds of value, what it answers, and what a var is.

  Only a definition has a say, and never a use: what the other callers of a fn pass it, or
  what the constructor calls put in a field, makes no call a mistake. So a wrong argument is
  reported where it is passed."
  (:require [jolt.host :refer [protocol-method-var?]]
            [jolt.ir :refer [closed-world-opt-out?]]
            [jolt.passes.types :refer [new-unit set-record-shapes! set-protocol-methods! collect-pm-rets!
                                       set-vtypes! infer-body summarize! check-form]]
            [jolt.passes.types.impls :refer [method-impls receivers]]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer [fn-t type-depth]]
            [jolt.passes.types.program :refer [var-key redefined]]
            [jolt.passes.types.records :refer [record-type-from-entry]]
            [jolt.passes.types.summary :refer [hinted]]))

(defn- settled-defs
  "The defs that NODES, top-level forms, make as they load, in order, whose var holds what
  they give it whenever a call reads it: not one the program holds (jolt.passes.types.program
  held-vars), nor a ^:dynamic or ^:redef one, nor one that is defined more than once."
  [nodes]
  (let [again (redefined nodes)
        ;; a macro's several defs come in one `do`
        defs (fn defs [n]
               (case (get n :op)
                 :do (mapcat defs (conj (get n :statements) (get n :ret)))
                 :def [n]
                 nil))]
    (remove (fn [d] (or (nil? (get d :init)) (get d :held) (closed-world-opt-out? (get d :meta))
                        (contains? again (var-key d))))
            (mapcat defs nodes))))

(defn- constructor
  "The summary (jolt.passes.types.summary) of what makes one of the type SHAPE, CK being its
  key in SHAPES."
  [shape ck shapes]
  (let [fields (mapv name (get shape :fields)) tags (get shape :tags)
        ;; a field with another hint holds whatever it is given
        takes (vec (map-indexed (fn [i f]
                                  (let [hint (nth tags i nil)]
                                    (when (contains? #{"double" "long"} hint) (hinted {:op :field :name f :hint hint}))))
                                fields))
        arity (fn [params] {:params params :sig {:takes takes} :forall [] :arrow (mapv (constantly :any) params)
                            :ret (record-type-from-entry shape ck type-depth shapes)})]
    ;; a record's takes its metadata and the entries that are no fields too
    {:arities (cond-> [(arity fields)]
                (get shape :record) (conj (assoc (arity (into fields ["meta" "more"])) :unsaid true)))}))

(def ^:private with-metadata
  "The kinds of value that can have metadata."
  (k/mask :symbol :vector :seq :map :set :fn :record :object))
(defn- receiver
  "The domain of what the method METHOD of the protocol PROTO is called on, given the IMPLS of
  it (jolt.passes.types.impls) and KINDS, {tag mask} of every type there is. IN-META? when a
  value's metadata can hold one, as with :extend-via-metadata."
  [proto method impls kinds in-meta?]
  (let [[mask tags] (receivers impls (set (keys kinds))) mask (if in-meta? (bit-or mask with-metadata) mask)]
    {:kinds (reduce (fn [m tag] (bit-or m (get kinds tag))) mask tags) :types [mask tags]
     :need (str "a value that implements `" method "` of `" proto "`")}))

(defn- map-factory? [init]
  (let [f (get init :fn)]
    (and (= :invoke (get init :op)) (= :var (get f :op))
         (= "clojure.core" (get f :ns)) (= "record-map-factory" (get f :name)))))
(defn- map-factory [shape ck shapes]
  {:arities [{:params ["m"] :sig {:takes [nil]} :forall [] :arrow [:any]
              :ret (record-type-from-entry shape ck type-depth shapes)}]})

(defn- munged [s] (apply str (map (fn [c] (if (= c \-) \_ c)) s)))
(defn- know-type!
  "Register on UNIT what makes one of the type that the def D belongs to: its factory, or the
  class that a constructor call names."
  [unit d shapes]
  (let [key (var-key d) nm (get d :name) class (str (get d :ns) "." nm) ck (str (get d :ns) "/->" nm)
        know! (fn [k ck] (swap! (:fn-summaries unit) assoc k (constructor (get shapes ck) ck shapes)))]
    (when (contains? shapes key) (know! key key))
    (when (and (map-factory? (get d :init)) (.startsWith ^String nm "map->"))
      (let [mck (str (get d :ns) "/->" (.substring ^String nm 5))]
        (when-let [s (get shapes mck)]
          (swap! (:fn-summaries unit) assoc key (map-factory s mck shapes)))))
    (when (= class (get (get shapes ck) :type))
      (know! class ck)
      (let [mc (munged class)]
        (when-not (= mc class) (know! mc ck))))))

(defn- know-fn!
  "Register on UNIT the summary of the fn that D defines. That of a protocol method is its
  dispatch fn, which says how many arguments it takes, and DOMAIN what it is called on."
  [unit d domain]
  (let [key (var-key d)]
    (summarize! unit key (get d :init) {:report-only? true :defining key})
    (when domain
      (swap! (:fn-summaries unit) update key
             update :arities (fn [as] (mapv (fn [a] (assoc-in a [:sig :takes 0] domain)) as))))))

(defn program-unit
  "A unit (jolt.passes.types new-unit) that knows what NODES, every top-level form of a
  program in the order they load, define. SHAPES and PROTO-METHODS are the host's record
  shapes and protocol methods."
  [shapes proto-methods nodes]
  (let [unit (new-unit)
        again (redefined nodes)
        shapes (apply dissoc shapes again)
        proto-methods (apply dissoc proto-methods again)
        kinds (into {} (map (fn [shape] [(get shape :type) (k/mask (if (get shape :record) :record :object))]))
                    (vals shapes))
        impls (method-impls nodes)
        domain-of (fn [d]
                    (let [[proto method] (get proto-methods (var-key d)) own (get impls (str proto "/" method))]
                      (when own
                        (receiver proto method own kinds
                                  (nil? (protocol-method-var? nil (get d :ns) (get d :name)))))))]
    (set-record-shapes! unit shapes)
    (set-protocol-methods! unit proto-methods)
    (collect-pm-rets! unit nodes)
    (reduce (fn [vtypes d]
              (know-type! unit d shapes)
              (let [init (get d :init) fn? (= :fn (get init :op))]
                (when fn? (know-fn! unit d (domain-of d)))
                (let [t (if (or fn? (map-factory? init)) fn-t
                            (nth (infer-body unit init {} {:report-only? true}) 0))
                      vtypes (assoc vtypes (var-key d) t)]
                  (set-vtypes! unit vtypes)
                  vtypes)))
            {} (settled-defs nodes))
    unit))

(defn check-in-program
  "The diagnostics (jolt.passes.types check-form) of NODE, one of the forms that PROGRAM, a
  program-unit, was made of. In a program that is not CLOSED?, one that runs code the build
  cannot see, that code may give a var another value, so what is wrong only by the program's
  own definitions is a warning: UNIT, which knows none of them, tells the two apart."
  [program unit node closed?]
  (let [found (check-form program node)]
    (if (or closed? (empty? found))
      found
      (let [own (check-form unit node)
            at (fn [d] [(get d :pos) (get d :op) (get d :argpos)])
            known (into #{} (map at) own)]
        (into own (comp (remove (fn [d] (contains? known (at d))))
                        (map (fn [d] (if (= :error (get d :level)) (assoc d :level :warn) d))))
              found)))))

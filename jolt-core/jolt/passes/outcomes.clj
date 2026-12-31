(ns jolt.passes.outcomes
  "What an expression coming out true, or false, says of the locals it asks about:
  where (string? x) is true x is a string, and where (nil? x) is false x is not nil.
  An arm of an `if` is typed under what its test says (jolt.passes.types.narrow,
  jolt.passes.numeric).

  FACTS are {local fact}, and nil for an outcome that never comes. A fact is the kinds
  of value (jolt.passes.types.kinds) the local can be of there, {:kinds mask}, with
  :class the full name of the class it is an instance of when k/classes has no row for
  it, as when the program defines it."
  (:require [jolt.ir :refer [letrec?]]
            [jolt.passes.types.kinds :as k]))

(defn- both
  "What holds where A and B both came."
  [a b]
  (when (and a b)
    (reduce-kv (fn [m nm f]
                 (let [g (get m nm) ks (if g (bit-and (get f :kinds) (get g :kinds)) (get f :kinds))]
                   (if (zero? ks) (reduced nil) (assoc m nm (assoc (merge g f) :kinds ks)))))
               a b)))
(defn- either
  "What holds where one of A and B came."
  [a b]
  (cond
    (nil? a) b
    (nil? b) a
    :else (reduce-kv (fn [m nm f]
                       (let [g (get b nm) ks (when g (bit-or (get f :kinds) (get g :kinds)))]
                         (cond (or (nil? g) (= ks k/all)) m
                               (= (get f :class) (get g :class)) (assoc m nm (assoc f :kinds ks))
                               :else (assoc m nm {:kinds ks}))))
                     {} a)))

;; --- what one local says of another ---------------------------------------------------
;; A test often asks about a temp. case, condp, cond-> and when-let bind one to what
;; they look at, and a program names a test: (let [s? (string? x)] (if s? ..)). So a
;; pass's env of its locals keeps, under :known, what they say of each other:
;;
;;   :same   {local root}           it holds the value the local ROOT does
;;   :tests  {local [facts facts]}  its value is a test's, and says this when it is true
;;                                  and this when it is false
;;   :fns    {local name}           it holds the core fn NAME, one condp tests with
;;   :names  the names all of that mentions
;;
;; Facts name roots; `branches` spreads each over the locals that hold the same value.
;; A name bound again is another local, so binding it drops what mentions it.
(defn- root [known nm] (get (get known :same) nm nm))

(defn- forget [known nm]
  (if-not (contains? (get known :names) nm)
    known
    {:same (reduce-kv (fn [m a r] (if (or (= a nm) (= r nm)) m (assoc m a r))) {} (get known :same))
     :tests (reduce-kv (fn [m a [t f]] (if (= a nm) m (assoc m a [(dissoc t nm) (dissoc f nm)])))
                       {} (get known :tests))
     :fns (dissoc (get known :fns) nm)
     :names (disj (get known :names) nm)}))

;; KNOWN with V kept of the local NM under K, which mentions the locals NMS too.
(defn- keep-of [known k nm v nms]
  (assoc known k (assoc (get known k) nm v)
               :names (into (conj (or (get known :names) #{}) nm) nms)))

(defn- core-name
  "The name of the clojure.core fn the node F is, or nil. instance? as a value is a fn of
  the host's."
  [f]
  (when (= :var (get f :op))
    (case (get f :ns)
      "clojure.core" (get f :name)
      "jolt.host" (when (= "instance-of" (get f :name)) "instance-check")
      nil)))
(def ^:private condp-tests #{"=" "identical?" "contains?" "instance-check"})

(declare outcomes)
(defn- learn
  "KNOWN where the local NM is bound to what the node INIT answers, or to a value
  nothing is known of when INIT is nil."
  [known nm init]
  (case (get init :op)
    :local (let [held (root known (get init :name))]
             (if (= held (root known nm))
               known                    ; the value it had
               (keep-of (forget known nm) :same nm held [held])))
    :var (let [f (core-name init)]
           (cond-> (forget known nm)
             (contains? condp-tests f) (keep-of :fns nm f nil)))
    (:invoke :if :let :do)
    (let [[t f] (outcomes init known) t (dissoc t nm) f (dissoc f nm)]
      (cond-> (forget known nm)
        (or (seq t) (seq f)) (keep-of :tests nm [t f] (concat (keys t) (keys f)))))
    (forget known nm)))

(defn bind
  "ENV, a pass's env of its locals, where NM is bound to what the node INIT answers."
  [env nm init]
  (let [known (get env :known) after (learn known nm init)]
    (if (identical? known after) env (assoc env :known after))))
(defn unbind
  "ENV where the names NMS are bound to values nothing is known of."
  [env nms]
  (reduce (fn [e nm] (bind e nm nil)) env nms))

;; --- what a test says -------------------------------------------------------------------
(def ^:private nothing [{} {}])

(defn- about
  "What it says that the value of the node X is of a kind in YES, and that it is of one in
  NO, when X is a local. Where that settles whether it is true, what it was the answer to
  is settled too."
  [known x yes no]
  (if-not (= :local (get x :op))
    nothing
    (let [nm (root known (get x :name))
          [t f] (get (get known :tests) nm nothing)
          says (fn [ks]
                 (both (cond (zero? ks) nil (= ks k/all) {} :else {nm {:kinds ks}})
                       (cond (k/within? ks k/truthy) t (k/within? ks k/falsy) f :else {})))]
      [(says yes) (says no)])))

(defn- literal-kind
  "The kind of the value the literal NODE is, or nil when it is no literal."
  [node]
  (case (get node :op)
    :const (k/of (get node :val))
    :quote (k/of (get node :form))
    :vector (k/mask :vector)
    :map (k/mask :map)
    :set (k/mask :set)
    nil))
(def ^:private flonum (k/mask :double))
(def ^:private sequential (k/mask :vector :seq))
(defn- equal-kinds
  "The kinds of value that can be = to a literal of kind KS: a user's type may say it is."
  [ks]
  (bit-or k/user (cond (= ks flonum) k/numbers       ; a Float is = to a Double
                       (k/overlap? ks sequential) sequential
                       :else ks)))
;; a value that is not = to a literal can still be of its kind, but for these
(def ^:private kinds-of-one (k/mask :nil :false :true))

(defn- comparison [nm x literal known]
  (if-let [ks (literal-kind literal)]
    (about known x (if (= nm "=") (equal-kinds ks) ks) (k/without k/all (bit-and ks kinds-of-one)))
    nothing))

(defn- class-name
  "The full name of the class the node C is, or nil when it is computed. A host class is
  a var of clojure.core, named in full or as a program that imports nothing may name it."
  [c]
  (let [nm (get c :name)]
    (case (get c :op)
      :var (if (= "clojure.core" (get c :ns))
             (some (fn [package] (let [full (str package nm)] (when (contains? k/classes full) full)))
                   ["" "java.lang." "java.math." "java.util.concurrent."])
             (str (get c :ns) "." nm))
      :invoke (when (= "jolt-class-for" (get (get c :fn) :name)) (get (nth (get c :args) 0) :val))
      nil)))
(def ^:private not-nil (k/without k/all k/nil-kind))
(defn class-test
  "What (instance? C x) answers, C a class node: {:row [yes no]}, as k/predicates has it,
  and the :class it asks for when that is no class of k/classes."
  [c]
  (let [full (class-name c) row (get k/classes full)]
    (if row {:row row} {:row [not-nil k/all] :class full})))
(defn- instance [c x known]
  (let [{[yes no] :row class :class} (class-test c)
        [t f] (about known x yes no)]
    [(if (and class (seq t)) (assoc-in t [(root known (get x :name)) :class] class) t) f]))

;; (jolt.host/rec-type? p tag ..), the test of a declared ^Record (narrow
;; guard-declared-records).
(defn- record-guard [args known]
  [(reduce (fn [facts i]
             (let [p (nth args i)]
               (if (= :local (get p :op))
                 (both facts {(root known (get p :name)) {:kinds k/user :class (get (nth args (inc i)) :val)}})
                 facts)))
           {} (range 0 (count args) 2))
   {}])

(defn- membership
  "What a value X being in the set literal NODE says of it."
  [node x known]
  (let [ks (map literal-kind (get node :items))]
    (if (every? some? ks)
      (about known x (reduce (fn [m l] (bit-or m (equal-kinds l))) 0 ks) k/all)
      nothing)))
(defn- lookup [m k known]
  (if (and (= :const (get k :op)) (keyword? (get k :val))) (about known m k/keyed k/all) nothing))

(defn- unary [nm a known]
  (case nm
    "not" (let [[t f] (outcomes a known)] [f t])
    "boolean" (outcomes a known)
    (if-let [[yes no] (get k/predicates nm)] (about known a yes no) nothing)))
(defn- binary [nm a b known]
  (case nm
    ("=" "identical?") (if (= :local (get a :op)) (comparison nm a b known) (comparison nm b a known))
    "instance-check" (instance a b known)
    "contains?" (if (= :set (get a :op)) (membership a b known) nothing)
    "get" (lookup a b known)
    nothing))

(defn- call [node known]
  (let [f (get node :fn) args (get node :args)
        nm (if (= :local (get f :op)) (get (get known :fns) (get f :name)) (core-name f))]
    (cond
      (some? (get node :rec-guard)) (record-guard args known)
      (= 2 (count args)) (binary nm (nth args 0) (nth args 1) known)
      (not= 1 (count args)) nothing
      (= :set (get f :op)) (membership f (nth args 0) known)
      (= :const (get f :op)) (lookup (nth args 0) f known)
      :else (unary nm (nth args 0) known))))

(defn- outcomes
  "[facts facts]: what the node says when it comes out true, and when false, KNOWN being
  what the locals around it say of each other."
  [node known]
  (case (get node :op)
    :local (about known node k/truthy k/falsy)
    :const (if (get node :val) [{} nil] [nil {}])
    :invoke (call node known)
    :if (let [[t f] (outcomes (get node :test) known)
              [then-t then-f] (outcomes (get node :then) known)
              [else-t else-f] (outcomes (get node :else) known)]
          [(either (both t then-t) (both f else-t)) (either (both t then-f) (both f else-f))])
    :do (outcomes (get node :ret) known)
    :let (let [binds (get node :bindings) rec? (letrec? node)
               inside (reduce (fn [kn b] (learn kn (nth b 0) (when-not rec? (nth b 1)))) known binds)]
           (mapv (fn [facts] (reduce (fn [fs b] (dissoc fs (nth b 0))) facts binds))
                 (outcomes (get node :body) inside)))
    (:throw :recur) [nil nil]
    nothing))

(defn branches
  "[facts facts]: what the node TEST says of the locals of ENV when it comes out true, and
  when false."
  [env test]
  (let [known (get env :known) same (get known :same)
        spread (fn [facts]
                 (if (or (empty? same) (empty? facts))
                   facts
                   (reduce-kv (fn [fs a r] (if-let [f (get facts r)] (assoc fs a f) fs)) facts same)))]
    (mapv spread (outcomes test known))))

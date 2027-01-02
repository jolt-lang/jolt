(ns jolt.passes.outcomes
  "What running an expression says of the locals it mentions.

  Coming out true or false, it says what it asked: where (string? x) is true x is a
  string, and where (nil? x) is false x is not nil. An arm of an `if` is typed under
  what its test says (jolt.passes.types.narrow, jolt.passes.numeric). And by answering
  at all, a call of a library fn says that its arguments were of the kinds the fn takes:
  after (inc x) x is a number, and what runs next is typed knowing it (jolt.passes.types).

  FACTS are {local fact}, and nil for an outcome that never comes. A fact is the kinds
  of value (jolt.passes.types.kinds) the local can be of there, {:kinds mask}, and maybe
    :class  the full name of the class it is an instance of, when k/classes has no row for
            it, as when the program defines it
    :by     the call that says so by taking it, [what pos domain]: WHAT names the fn, or
            is nil for a call of the local itself, and DOMAIN is what it takes
            (jolt.passes.types.signatures). [] when that took more than one
    :thrown the kinds of value that went to a throw the program writes instead (let-by)"
  (:require [jolt.host :refer [var-redefined? form-sym? form-sym-name form-sym-ns deftype-var-class]]
            [jolt.ir :refer [letrec? written-at]]
            [jolt.op-registry :as op-registry]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.signatures :refer [core-fn signature takes-at]]))

;; What holds once a fn has answered comes from its tests too, and from the throws it makes
;; of its own accord: after
;;
;;   (defn check! [ok? msg] (when-not ok? (throw (ex-info msg {}))))
;;
;; has answered, ok? was true. That is no reason to call (check! false "no") a mistake: a
;; program may well want the throw. Only a call that does not take a value refuses it, so a
;; fact keeps what went to such a throw apart.
(defn- let-by
  "The kinds of value that no call refuses on the way to where FACT holds."
  [fact]
  (bit-or (get fact :kinds) (get fact :thrown 0)))
(defn- a-fact [kinds thrown class by]
  (cond-> {:kinds kinds}
    (pos? thrown) (assoc :thrown thrown)
    class (assoc :class class)
    by (assoc :by by)))
(defn- either-by [a b] (cond (nil? a) b (or (nil? b) (= a b)) a :else []))

(defn- meet
  "What facts F and, after it, G say together, or nil when no value is of both. The call to
  name for it is the one that refuses the most, the first when they refuse the same."
  [f g]
  (let [fk (get f :kinds) gk (get g :kinds) ks (bit-and fk gk)
        ;; only what F lets on gets to G
        thrown (bit-or (get f :thrown 0) (bit-and fk (get g :thrown 0)))
        all (bit-or ks thrown) fb (get f :by) gb (get g :by)]
    (when-not (zero? ks)
      (a-fact ks thrown
              (if (= ks gk) (or (get g :class) (get f :class)) (or (get f :class) (get g :class)))
              (cond (= all (let-by f)) fb
                    (= all (let-by g)) (or gb fb)
                    :else (either-by fb gb))))))
(defn both
  "What holds where A and B both do, or nil when they cannot."
  [a b]
  (cond
    (or (nil? a) (nil? b)) nil
    (empty? a) b
    :else (reduce-kv (fn [m nm g]
                       (let [f (get m nm) fact (if f (meet f g) g)]
                         (if fact (assoc m nm fact) (reduced nil))))
                     a b)))
(defn either
  "What holds where one of A and B does."
  [a b]
  (cond
    (nil? a) b
    (nil? b) a
    :else (reduce-kv (fn [m nm f]
                       (let [g (get b nm) ks (if g (bit-or (get f :kinds) (get g :kinds)) k/all)]
                         (if (= ks k/all)
                           m
                           (assoc m nm (a-fact ks (bit-or (get f :thrown 0) (get g :thrown 0))
                                               (when (= (get f :class) (get g :class)) (get f :class))
                                               (either-by (get f :by) (get g :by)))))))
                     {} a)))

(defn- beside-throw
  "What the outcome ON of a test and then FACTS say, beside a throw after the outcome OFF.
  What OFF lets by goes to the throw: anything, of a local the test asked about, where OFF
  does not say. When NEVER? is true, the off branch diverges rather than throws, so a local
  OFF does not mention never makes the call always throw."
  [on facts off never?]
  (when-let [said (both on facts)]
    (reduce-kv (fn [m nm f]
                 (let [here (get on nm) there (get off nm)
                       ks (cond there (get there :kinds)
                                never? k/all
                                (and here (nil? (get here :by))) k/all
                                :else 0)]
                   (if (zero? ks) m (assoc m nm (assoc f :thrown (bit-or ks (get f :thrown 0)))))))
               said said)))
(defn chosen
  "What holds once an `if` has answered, or its test did and an arm goes on for ever: what
  the arm that ran says, and the outcome that chose it. ON-TRUE and ON-FALSE are what each
  outcome says, and THN and ELS what the arms do, nil for one that never runs, :throws for
  one that throws, and :never for one that diverges. That one goes no further, so says
  nothing here: after (when-not (string? x) (throw e)) x is a string."
  [on-true on-false thn els]
  (cond (and (map? thn) (map? els)) (either (both on-true thn) (both on-false els))
        (map? thn) (if els (beside-throw on-true thn on-false (= :never els)) (both on-true thn))
        (map? els) (if thn (beside-throw on-false els on-true (= :never thn)) (both on-false els))
        :else nil))

;; --- what one local says of another ---------------------------------------------------
;; A test often asks about a temp. case, condp, cond-> and when-let bind one to what
;; they look at, and a program names a test: (let [s? (string? x)] (if s? ..)). So a
;; pass's env of its locals keeps, under :known, what they say of each other:
;;
;;   :same   {local root}           it holds the value the local ROOT does
;;   :tests  {local [facts facts]}  its value is a test's, and says this when it is true
;;                                  and this when it is false
;;   :fns    {local name}           it holds the core fn NAME, one condp tests with
;;   :by     {local by}             its type comes from the call that took it (a fact's :by)
;;   :names  the names all of that mentions
;;   :native?  only a native op says anything (native-only)
;;
;; Facts name roots; `spread` gives each to the locals that hold the same value.
;; A name bound again is another local, so binding it drops what mentions it.
(def native-only
  "The :known a pass starts with when what it learns is compiled in without a check. A
  native op alone is believed then, one called without a look at its var: with-redefs can
  put any fn under the name of another."
  {:native? true})
(defn- root [known nm] (get (get known :same) nm nm))

(defn- forget [known nm]
  (if-not (contains? (get known :names) nm)
    known
    (assoc known
           :same (reduce-kv (fn [m a r] (if (or (= a nm) (= r nm)) m (assoc m a r))) {} (get known :same))
           :classes (reduce-kv (fn [m a r] (if (or (= a nm) (= r nm)) m (assoc m a r))) {} (get known :classes))
           :tests (reduce-kv (fn [m a [t f]] (if (= a nm) m (assoc m a [(dissoc t nm) (dissoc f nm)])))
                             {} (get known :tests))
           :fns (dissoc (get known :fns) nm)
           :by (dissoc (get known :by) nm)
           :names (disj (get known :names) nm))))

;; KNOWN with V kept of the local NM under K, which mentions the locals NMS too.
(defn- keep-of [known k nm v nms]
  (assoc known k (assoc (get known k) nm v)
               :names (into (conj (or (get known :names) #{}) nm) nms)))

(defn- core-name
  "The name of the clojure.core fn the node F is, or nil. instance? as a value is a fn of
  the host's."
  [f]
  (or (core-fn f)
      (when (and (= :var (get f :op)) (= "jolt.host" (get f :ns)) (= "instance-of" (get f :name))
                 (not (get f :held)) (not (var-redefined? nil "jolt.host" "instance-of")))
        "instance-check")))
;; Is a call of the fn the node F names, with N arguments, sure to call the library's own?
(defn- believed? [known f n]
  (or (not (get known :native?))
      (not= :var (get f :op))
      (let [nm (core-name f) arity? (get op-registry/op-arity nm)]
        (or (= nm "instance-check")
            (and (contains? op-registry/native-ops nm) (or (nil? arity?) (arity? n)))))))
(def ^:private condp-tests #{"=" "identical?" "contains?" "instance-check"})

(defn- class-of-arg [node known]
  (when (= :invoke (get node :op))
    (let [f (get node :fn) args (get node :args)]
      (when (and (= 1 (count args)) (= "class" (core-name f)) (believed? known f 1)
                 (= :local (get (nth args 0) :op)))
        (root known (get (nth args 0) :name))))))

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
             (and (contains? condp-tests f)
                  (or (not (get known :native?))
                      (= f "instance-check")
                      (contains? op-registry/core-value-procs f)))
             (keep-of :fns nm f nil)))
    (:invoke :if :let :do)
    (let [[t f] (outcomes init known) t (dissoc t nm) f (dissoc f nm)
          of (class-of-arg init known)]
      (cond-> (forget known nm)
        of (keep-of :classes nm of [of])
        ;; what holds however it comes out is known without asking it
        (not= t f) (keep-of :tests nm [t f] (concat (keys t) (keys f)))))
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
(defn taken-by
  "The :by of the fact that the type of ENV's local NM comes from, or nil."
  [env nm]
  (get (get (get env :known) :by) nm))
(defn typed-by
  "ENV where the type of the local NM comes from a fact whose :by is BY, nil or not."
  [env nm by]
  (let [known (get env :known)]
    (cond (= by (taken-by env nm)) env
          by (assoc env :known (keep-of known :by nm by nil))
          :else (assoc env :known (assoc known :by (dissoc (get known :by) nm))))))
(defn spread
  "FACTS, which name roots, for each local of ENV that holds one's value too."
  [env facts]
  (let [same (get (get env :known) :same)]
    (if (or (empty? same) (empty? facts))
      facts
      (reduce-kv (fn [fs a r] (if-let [f (get facts r)] (assoc fs a f) fs)) facts same))))

;; --- what a call says by answering --------------------------------------------------------
(defn fact->domain
  "The domain (jolt.passes.types.signatures) of a param of which FACT holds once its fn has
  answered: {:kinds what no call in the fn refuses, nil for anything}, and
    :by      the call in there that refuses the rest, a fact's
    :says    the kinds of value it was of
    :thrown  a fact's"
  [fact]
  (let [by (get fact :by) says (get fact :kinds) ks (if by (let-by fact) k/all)]
    {:kinds (when-not (= ks k/all) ks) :by by :says says
     :thrown (if by (get fact :thrown 0) (k/without k/all says))}))
(defn domain->fact
  "The fact of a value that the fn WHAT names takes, in a call at POS, only when it is in
  DOMAIN."
  [what pos domain]
  (a-fact (get domain :says (get domain :kinds)) (get domain :thrown 0) nil [what pos domain]))
(defn reason
  "The :by of FACT, when what that call takes is all there is to what FACT says."
  [fact]
  (let [by (get fact :by) domain (nth by 2 nil)]
    (when (and domain (= (get fact :kinds) (get domain :says (get domain :kinds)))) by)))
(defn- taken [known sig args what pos]
  (let [n (count args)]
    (loop [i 0 facts {}]
      (if (or (= i n) (nil? facts))
        facts
        (let [x (nth args i) domain (when (= :local (get x :op)) (takes-at sig i n))]
          (recur (inc i) (if domain
                           (both facts {(root known (get x :name)) (domain->fact what pos domain)})
                           facts)))))))
(defn answered
  "What the call C, {:fnode :args :node}, of a fn that SIG says the :takes of
  (jolt.passes.types.signatures), says of its arguments by answering, or nil when it
  cannot answer."
  [env c sig]
  (let [{:keys [fnode args node]} c known (get env :known)]
    (if (or (not (:sig c)) (believed? known fnode (count args)))
      (taken known sig args fnode (written-at node))
      {})))
(defn is-of
  "What the call at POS of what WHAT names says of the node X, when X is a local, by taking
  it only when it is in DOMAIN."
  [env x what pos domain]
  (if (= :local (get x :op)) {(root (get env :known) (get x :name)) (domain->fact what pos domain)} {}))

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
(defn- const-float? [node]
  (and (= :const (get node :op)) (float? (get node :val))))
(defn- equal-kinds
  "The kinds of value that can be = to a literal of kind KS: a user's type may say it is."
  [ks node]
  (bit-or k/user (cond (or (= ks flonum) (const-float? node)) k/numbers ; a Float is = to a Double
                       (k/overlap? ks sequential) sequential
                       :else ks)))
;; a value that is not = to a literal can still be of its kind, but for these
(def ^:private kinds-of-one (k/mask :nil :false :true))

(defn- comparison [nm x literal known]
  (if-let [ks (literal-kind literal)]
    (about known x (if (= nm "=") (equal-kinds ks literal) ks)
           (k/without k/all (bit-and ks kinds-of-one)))
    nothing))

(defn class-name
  "The full name of the class the node C is, or nil when it is computed or k/classes has
  no row for it. A host class is a var of clojure.core, a jolt-class-for invoke, or a
  quoted class-name symbol (as instance? emits for an interface)."
  [c]
  (let [nm (get c :name)]
    (case (get c :op)
      :var (when (and (not (get c :held)) (not (var-redefined? nil (get c :ns) nm)))
             (if (= "clojure.core" (get c :ns))
               (k/class-named nm)
               (deftype-var-class (get c :ns) nm)))
      :quote (let [f (get c :form)]
               (when (and (form-sym? f) (nil? (form-sym-ns f)))
                 (let [s (form-sym-name f)]
                   (or (k/class-named s) (when (pos? (.indexOf ^String s ".")) s)))))
      :invoke (let [f (get c :fn) args (get c :args)]
                (when (and (= :var (get f :op)) (= "jolt.host" (get f :ns))
                           (= "jolt-class-for" (get f :name)) (not (get f :held))
                           (= 1 (count args)) (= :const (get (nth args 0) :op))
                           (string? (get (nth args 0) :val)))
                  (get (nth args 0) :val)))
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
(defn- class-target [node known]
  (or (class-of-arg node known)
      (when (= :local (get node :op)) (get (get known :classes) (root known (get node :name))))))
(defn- class-eq [c x known]
  (when-let [nm (and (class-name c) (class-target x known))]
    (let [{[yes _] :row class :class} (class-test c)
          [t _] (about known {:op :local :name nm} yes k/all)]
      [(if (and class (seq t)) (assoc-in t [nm :class] class) t) {}])))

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
  (let [items (get node :items) ks (map literal-kind items)]
    (if (every? some? ks)
      (about known x (reduce (fn [m [l it]] (bit-or m (equal-kinds l it))) 0 (map vector ks items)) k/all)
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
    ("=" "identical?") (or (class-eq a b known) (class-eq b a known)
                           (if (= :local (get a :op)) (comparison nm a b known) (comparison nm b a known)))
    "instance-check" (instance a b known)
    "contains?" (if (= :set (get a :op)) (membership a b known) nothing)
    "get" (lookup a b known)
    nothing))

(defn- call-says [f args node known]
  (let [nm (if (= :local (get f :op)) (get (get known :fns) (get f :name)) (core-name f))
        says (cond
               (some? (get node :rec-guard)) (record-guard args known)
               (= 2 (count args)) (binary nm (nth args 0) (nth args 1) known)
               (not= 1 (count args)) nothing
               (= :set (get f :op)) (membership f (nth args 0) known)
               (= :const (get f :op)) (lookup (nth args 0) f known)
               :else (unary nm (nth args 0) known))
        sig (signature f)
        by (if sig (taken known sig args f (written-at node)) {})]
    (if (and by (empty? by)) says (mapv (fn [facts] (both facts by)) says))))
(defn- call [node known]
  (let [f (get node :fn) args (get node :args)]
    (if (believed? known f (count args)) (call-says f args node known) nothing)))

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
  (outcomes test (get env :known)))

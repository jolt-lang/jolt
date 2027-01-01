(ns jolt.ir
  "Host-neutral intermediate representation for the Jolt compiler.

  The analyzer (jolt.analyzer) produces IR; a host back end consumes it. IR nodes
  are plain maps tagged with :op — no host values embedded. Globals reference vars
  by name (:ns/:name), never by a host var cell, so the IR is portable and
  AOT-safe. This namespace is pure Clojure (portable jolt-core): it depends on
  nothing host-specific.")

;; Node constructors. Kept as data so any back end can pattern-match on :op.

(defn const [v] {:op :const :val v})

(defn local [name] {:op :local :name name})

;; A global var reference, by name. The back end resolves it to a host var.
(defn var-ref [ns name] {:op :var :ns ns :name name})

;; The var object itself — (var x) / #'x. Unlike var-ref (which derefs), the back
;; end emits the embedded var cell so `binding`'s thread-binding frame can key on it.
(defn the-var [ns name] {:op :the-var :ns ns :name name})

;; A name that resolves only via the host's own environment (e.g. + or int?) —
;; the back end emits a host-appropriate reference.
(defn host-ref [name] {:op :host :name name})

;; A qualified static reference to a host class member, `Class/member` (e.g.
;; Math/sqrt, Long/MAX_VALUE, System/getenv). A leaf node carrying the class and
;; member names. The Chez back end lowers them to host-static-ref / -call, or to
;; a cached site (host-static-ref-site / -proc-site) under a const pool.
(defn host-static [class member] {:op :host-static :class class :member member})

;; A host constructor, `(Class. args*)` / `(new Class args*)`. Carries the class
;; name and the analyzed argument nodes. Chez lowers to host-new (host-static.ss
;; class-ctor registry).
(defn host-new [class args] {:op :host-new :class class :args args})

(defn if-node [test then else] {:op :if :test test :then then :else else})

(defn do-node [statements ret] {:op :do :statements statements :ret ret})

(defn invoke [f args] {:op :invoke :fn f :args args})

;; meta is the var metadata (e.g. {:dynamic true} / {:redef true}) the back end
;; applies to the cell; absent when the def name carried none.
(defn def-node
  ([ns name init] {:op :def :ns ns :name name :init init})
  ([ns name init meta]
   (if meta
     {:op :def :ns ns :name name :init init :meta meta}
     {:op :def :ns ns :name name :init init})))

(defn let-node [bindings body] {:op :let :bindings bindings :body body})

;; A fn is one or more arities. Each arity: {:params [..] :body ir}, plus :rest
;; name when variadic. :name is absent for an anonymous fn.
(defn fn-node [name arities]
  (if name
    {:op :fn :name name :arities arities}
    {:op :fn :arities arities}))

(defn vector-node [items] {:op :vector :items items})
(defn map-node [pairs] {:op :map :pairs pairs})
(defn set-node [items] {:op :set :items items})

(defn distinct-const-keys?
  "Can these literal keys (or set elements) skip the runtime duplicate check?
  Even an all-constant list can have duplicates after constant folding."
  [ks]
  (or (empty? (rest ks))
      (and (every? (fn [k] (= :const (:op k))) ks)
           (apply distinct? (map :val ks)))))

(defn const-coll-node?
  "Is the entire literal constant? For eager construction every nested map
  and set must also be able to skip its duplicate check."
  ([n] (const-coll-node? n false))
  ([n eager?]
   (and (map? n)
        (case (:op n)
          (:const :quote :regex) true
          (:vector :set)
          (and (or (not eager?) (= :vector (:op n)) (distinct-const-keys? (:items n)))
               (every? #(const-coll-node? % eager?) (:items n)))
          :map
          (and (or (not eager?) (distinct-const-keys? (map first (:pairs n))))
               (every? #(and (const-coll-node? (first %) eager?)
                             (const-coll-node? (second %) eager?)) (:pairs n)))
          false))))

(defn eager-const-coll-node?
  "Can the entire literal be built once, ahead of its call site? Unlike
  const-coll-node?, no nested map or set may need a runtime duplicate check."
  [n]
  (const-coll-node? n true))

(defn quote-node [form] {:op :quote :form form})
(defn throw-node [expr] {:op :throw :expr expr})

;; Numeric coercion of a value to a primitive kind (:double / :long), the way a JVM
;; ^double/^long parameter or return coerces. The back end lowers it (jolt->fl
;; / jolt->fx) and jolt.passes.numeric reads its :kind as the value's numeric kind.
;; Carrying coercion as an IR node (rather than a back-end string wrap) lets it
;; travel with inlining and keeps the typed-arithmetic fast path sound.
;;
;; The 3-arg form carries :cast-fn, the checked runtime helper a USER cast lowers to
;; (jolt-double / jolt-long-cast / jolt-int-cast / jolt-float): a (double x) cast must
;; preserve clojure.core/double's full JVM semantics (ClassCastException on non-number,
;; (long ##NaN) => 0, out-of-range throw), so it can NOT use the bare jolt->fl a
;; proven-typed param coercion uses. The 2-arg form (inline.clj typed params) stays bare.
(defn coerce-node
  ([kind expr] {:op :coerce :kind kind :expr expr})
  ([kind expr cast-fn] {:op :coerce :kind kind :expr expr :cast-fn cast-fn}))

;; What a record field's declared tag (the shape registry's :tags) casts a value
;; stored in it with, by the tag: the numeric kind the value then has, and the runtime's
;; cast where the kind's own coercion is not it. records.ss jrec-prim-coerce's
;; compile-time twin.
(def field-casts
  {"double" [:double] "long" [:long]
   "int" [:long "jolt-rec-int"] "short" [:long "jolt-rec-short"] "byte" [:long "jolt-rec-byte"]
   "float" [nil "jolt-rec-float"] "char" [nil "jolt-rec-char"] "boolean" [nil "jolt-rec-boolean"]})

;; A :fn node with exactly one fixed (non-variadic) arity — the shape several
;; passes gate on (inline eligibility, whole-program param specialization, the
;; success-checker's user-fn registry). Single-sourced here so those tests can't
;; drift apart. Callers that also require the def to be non-redefinable add that
;; check themselves.
(defn single-fixed-arity-fn? [f]
  (and (= :fn (get f :op))
       (= 1 (count (get f :arities)))
       (not (get (first (get f :arities)) :rest))))

(defn once-captures
  "The names a ^:once :fn NODE captures as live variables, or nil when nothing
  recorded them (a node a pass built). A spliced copy's are its :live-names; an
  entry there that is no string is a constant, not a capture."
  [node]
  (when-let [names (or (:live-names node) (:free-names node))]
    (vec (distinct (filter string? names)))))

(defn site-names
  "The names a :fn literal NODE's site reads from the scope around it, whether or
  not its body still does: the image's maker is called with them and a ^:once
  literal boxes them (backend_scheme/lambda.clj register-fn-literal, fn-once-box).
  A pass that drops or moves a binding counts them as reads of it (reads-local?),
  or the site is left naming nothing. A spliced copy has no maker and boxes only
  what its body reads, so it adds none."
  [node]
  (when-not (:live-names node) (:free-names node)))

;; A :def whose init is a single-fixed-arity :fn.
(defn single-fixed-arity-fn-def? [node]
  (and (= :def (get node :op))
       (get node :init)
       (single-fixed-arity-fn? (get node :init))))

;; Does this def's metadata opt it out of the closed world? ^:dynamic must stay
;; rebindable by `binding` and ^:redef redefinable by a later def, so neither may
;; be bound to a Scheme name (the back end's direct-link opt-out) NOR have its
;; body copied into a caller (the inline pass's stash gate). Those are the same
;; question -- can this var's value still change under code already compiled --
;; and answering it in two places is how ^:redef came to be direct-link-exempt
;; and inline-eligible at once: a redefinition then landed on a var nothing read
;; any more, and the caller kept running the spliced original.
;;
;; Lives here, in the leaf both the back end and jolt.passes require, so the key
;; set has one home.
(defn closed-world-opt-out? [m] (boolean (or (get m :dynamic) (get m :redef))))

(defn written-at
  "Where the call NODE is written: its own position, or for one a macro made, that of the
  form it is made from. nil when neither has one."
  [node]
  (or (get node :pos) (let [made (get node :by-macro)] (when (map? made) made))))

(defn core-callee
  "The name of the clojure.core fn that F, the callee of a call, names, or nil: nil too
  when the program holds the var (:held), and so may have given it another fn by then."
  [f]
  (when (and (= :var (get f :op)) (= "clojure.core" (get f :ns)) (not (get f :held)))
    (get f :name)))

;; ---------------------------------------------------------------------------
;; IR schema.
;;
;; Every node is a map with an :op tag. Some ops have a constructor above; the
;; analyzer builds the rest as map literals (they carry host-specific leaf data —
;; regex/inst/uuid/bigdec sources, ffi signatures, host-call method names — that a
;; constructor would only wrap). The full op vocabulary and the keys each op
;; carries are listed here so the schema has a single written source, and
;; node-problems / tree-problems below check a node against it.
;;
;; op            required keys (besides :op)      child-node positions*
;; ------------  ------------------------------   ------------------------------
;; :const        :val                             —  (leaf; :val is a literal)
;; :local        :name                            —
;; :var          :ns :name                        —
;; :the-var      :ns :name                        —
;; :host         :name                            —
;; :host-static  :class :member                   —
;; :host-new     :class :args                     :args
;; :if           :test :then :else                :test :then :else
;; :do           :statements :ret                 :statements :ret
;; :invoke       :fn :args                        :fn :args
;; :def          :ns :name                        :init? :meta-expr?   (init absent = declare)
;; :let          :bindings :body                  binding inits, :body
;; :let-values   :names :init :body               multiple-value :init, :body
;; :loop         :bindings :body                  binding inits, :body
;; :recur        :args                            :args
;; :fn           :arities                          each arity :body
;; :vector       :items                           :items
;; :map          :pairs                           each pair key + value
;; :set          :items                           :items
;; :quote        :form                            —  (:form is unanalyzed)
;; :throw        :expr                            :expr
;; :coerce       :kind :expr                       :expr
;; :try          :body                            :body :catch-body? :finally?
;; :host-call    :target :method :args            :target :args
;; :set-var      :the-var :val                    :val   (:the-var is a leaf the-var node)
;; :set-field    :obj :field :val                 :obj :val
;; :defmacro     :ns :name :fn                     :fn
;; :ffi-layout   :layout                           —
;; :ffi-fn       :csym :argtypes :rettype         —   (:pointer-call: csym nil,
;;                                                     the C fn pointer is arg 0)
;; :ffi-callable :fn :argtypes :rettype           :fn
;; :native-region :sym :src :kinds :result :mode  :args :raise
;;                (a jolt.native region call site)
;; :regex        :source                          —
;; :inst         :source                          —
;; :uuid         :source                          —
;; :bigdec       :source                          —
;; :the-ns       :name                            —
;; :load-time-value :expr :site                   :expr  (evaluated once, as the
;;                                                     top-level form around it
;;                                                     loads: outside the fn, loop
;;                                                     and try it is written in,
;;                                                     with none of their locals.
;;                                                     :site names the occurrence,
;;                                                     which every copy a pass
;;                                                     makes of the code shares)
;; :inline-guard :fn :ns :name :token             :fn  (a guarded splice's test:
;;                                                     the fn read off the var is
;;                                                     the root :token stamped)
;; :proto-guard  :fn :recv :ns :name :proto :method :desc :k
;;                                                :fn :recv  (a specialized
;;                                                     protocol site's test, #1861:
;;                                                     the var holds the protocol
;;                                                     fn, :recv's type is :desc and
;;                                                     its impl is :k)
;;
;;  * the positions map-ir-children / reduce-ir-children recurse. A `?` marks an
;;    optional position recursed only when present.
;;
;; :inline-chain — stamped by jolt.passes.inline on every node it copies out of a
;; callee: a vector of [callee-fqn call-line] pairs, innermost first, naming the
;; logical frames between this node and the physical fn it ends up inside. The
;; back end folds it into the trace marker and the tail-site pair (backend_scheme
;; with-site / sited-tail-call) so a backtrace reports a spliced call chain the
;; way it reads without inlining. Carried on the node, not in a side table,
;; because that is what survives the passes that rebuild nodes.
;;
;; Annotation keys — optional, attached to any node by a later pass; a back end or
;; pass reads them but a node is valid without them. WHO attaches / reads each:
;;   :held                   on a :var or a :def, when the program holds the var and so
;;                           can give it another value as it runs: a call reads it
;;                           then, and nothing believes or copies its definition
;;                           (jolt.passes.types.program mark-held, before a build
;;                           types anything).
;;   :hint :shape :nilable   collection-type inference (jolt.passes.types) — the
;;                           inferred type / struct shape / nilable flag on a node.
;;   :num-kind :num-read     numeric pass (jolt.passes.numeric) — an :invoke's
;;                           proven :double/:long arithmetic kind, and a field
;;                           read's numeric kind.
;;   :num-nilable            beside :num-read, when the read may answer nil
;;                           (jolt.passes.types.annotations -> numeric).
;;   :boxed-map-read         scalarized map read with the source lookup's boxed
;;                           arithmetic semantics (inline -> numeric).
;;   :fl-aget :fl-aset       an aget/aset over a ^doubles array, lowered to the
;;   :v-aget :v-aset         unboxed flvector path / to the direct backing path for
;;   :b-aset :v-alength      the other array kinds / to the byte store, which owns
;;   :v-aclone               the signed-8-bit narrowing / a hinted alength / a
;;                           hinted aclone (jolt.passes.numeric).
;;   :prim-op                a clojure.core call lowered to a Chez primitive over
;;                           operands the collection lattice proved
;;                           (jolt.passes.types str-prim-op).
;;   :fl-op :lng-op          a java.lang.Math member lowered to a native Chez
;;                           flonum op / a jolt-l-* fixnum macro, over operands
;;                           the numeric pass proved (jolt.passes.numeric).
;;   :target-type            a :host-call receiver PROVEN :str/:kw/:sb — by a
;;                           hint (analyzer) or by inference (jolt.passes.types).
;;                           Drives the direct interop emit, and is what the
;;                           call's own answer type is read off.
;;   :target-class           a :host-call receiver's class as the JVM compiler
;;                           would know it (analyzer, hints.clj node-jclass): the
;;                           back end casts the arguments of such a resolved call
;;                           the way the JVM's checkcast does.
;;   :arg-casts              the parameter classes of the one method such a call
;;                           resolves to (the runtime's signature table), which
;;                           the back end casts or unboxes each argument to.
;;   :entry                  on a :host-call or a :host-static head, the row of the
;;                           overload it resolves to where that is not the
;;                           member's own ("remove(int)", "abs(int)").
;;   :int-entry              on a :host-call, the row an integer argument takes, any
;;                           other the method by name: the analyzer cannot tell
;;                           which overload the JVM resolves (hints.clj
;;                           host-call-resolution).
;;   :devirt-type :devirt-*  a monomorphic protocol call's resolved impl (backend).
;;   :num-ret                a ^double/^long declared return, on a :var node
;;   :jvm-long-ret           every arglist tagged ^long, on a :var node: the JVM
;;                           types a call primitive (jolt.passes.numeric)
;;                           (:float for a jolt.ffi :float result).
;;   :jvm-prim-ret           :double/:float on a host call, or a read of a
;;                           deftype's field, the JVM types as that primitive
;;                           (analyzer, hints.clj stamp-prim-ret).
;;   :jvm-long-call          the same for a primitive integer; only picks how quot
;;                           and rem by zero raise (jolt.passes.numeric).
;;   :jvm-long-splice        on the node an inlined call of a :jvm-long-ret var
;;                           became: still a primitive long call to the JVM.
;;   :div-prim               per-step flags on a (/ ...) :invoke: a true step has a
;;                           primitive double/float operand (jolt-div2-prim).
;;   :boxed-num :boxed-arith a node of a :double/:float/:long kind whose value the JVM
;;   :div-boxed              holds in a box / arithmetic with no primitive operand
;;                           / a (/ a b) of two such, which raises on a zero
;;                           divisor (jolt.passes.numeric).
;;   :dbl-widened            a literal or :coerce operand a pass made a double
;;                           beside one; the JVM holds no primitive double there.
;;   :num-ret-guard          :double/:float on an :invoke typed from its var's
;;                           :num-ret: the back end checks what the call answered.
;;   :sentinel-result?       a :try or :throw whose value is the result of the
;;                           enclosing sentinel try's guarded body (stamped and
;;                           read by backend_scheme/sentinel.clj while it emits
;;                           that try): a sentinel throw there returns the private
;;                           marker instead of jumping to the try's escape.
;;   :phints :nhints         per-arity ^Record / ^double param hints (analyzer).
;;                           :phints are PROVEN record types (defrecord's `this`).
;;   :uphints                per-arity ^Record hints the program wrote: declared,
;;                           not proven. guard-declared-records (jolt.passes.types)
;;                           replaces them with a type test around the body.
;;   :rec-guard              on that test's :invoke: [[local ctor-key] ...], what
;;                           its then-branch proves (types/narrow refined).
;;   :dead-hints             per-arity params carrying a primitive tag jolt acts
;;                           on nowhere. Read ONLY by the JOLT_CHECK lint
;;                           (jolt.passes.types report-dead-hints!); nothing in
;;                           codegen consumes them, which is what they report.
;;   :rec-hint               a declared ^Record type on a :local, moved off a
;;                           callee arity by the inline pass onto the local that
;;                           replaced the param (a spliced body has no arity).
;;   :src-form :free-names   a :fn literal's source and captured names, the pair
;;                           the state image rebuilds a closure from (analyzer).
;;   :class :method          a :fn literal's class as Compiler names it; with :method,
;;                           the type it is a method of and the method's name, which
;;                           a stack trace names its frame by (analyzer).
;;   :prim-captures          on a ^:once :fn, the captures the JVM holds as a
;;                           primitive long/double. It never nulls those, so a
;;                           rerun still reads them (jolt.passes.numeric an-fn ->
;;                           backend_scheme/lambda fn-once-box).
;;   :live-names :src-ns     what a SPLICED copy of that literal actually
;;                           captures, and the namespace its form was written in
;;                           (jolt.passes.inline).
;;   :ret-nhint              a fn arity's declared numeric return kind.
;;   :no-init                a :def with no initializer (declare).
;;   :meta-expr              a :def's evaluated metadata expression.
;;   :pos                    reader source position {:line :column :file}.
;;   :by-macro               on an :if a macro made, and a call it made of a fn it
;;                           names: the position of the written form they came from,
;;                           or true (analyzer made-from). Read by the checker.
;;   :runtime-ref            internal :host value reference emitted as the named
;;                           runtime procedure (the string-loop canonical str).
;;   :letrec                 a :let that must lower to letrec* (mutual recursion).
;;   :captures-places        a :let the analyzer put around what makes a closure in
;;                           a deftype's method, of the mutable fields the closure
;;                           captures: its inits only read them (analyzer
;;                           capture-places).
;;   :unread                 a :local standing as a statement (analyzer): the
;;                           reference compiles it to nothing.
;;   :case-arm               a :throw standing as an arm of a case (analyzer): the
;;                           reference gives the case the type its other arms share
;;                           (jolt.passes.numeric).
;;   :own-fn                 a :loop or :try the reference compiles as a call of a
;;                           fn of its own (analyzer wraps?), so it takes its
;;                           ^:once captures as it starts (backend_scheme/once.clj).
;;   :dcast                  :double or :long on a :local that reads a
;;                           ^double/^long-hinted let/loop binding (analyzer);
;;                           the numeric pass casts its arithmetic uses.
(def node-ops
  #{:const :local :var :the-var :host :host-static :host-new :if :do :invoke :def
    :let :let-values :loop :recur :fn :vector :map :set :quote :throw :coerce :try :host-call
    :set-var :set-field :defmacro :ffi-layout :ffi-fn :ffi-callable :regex :inst :uuid :bigdec
    :the-ns :load-time-value :inline-guard :proto-guard :native-region})

;; op -> the keys a node of that op must carry. Optional keys (:init, annotations)
;; are not listed. Kept conservative for the leaf/host ops so a shape change
;; upstream is a deliberate edit here, not a silent validator false-positive.
(def required-node-keys
  {:const [:val] :local [:name] :var [:ns :name] :the-var [:ns :name]
   :host [:name] :host-static [:class :member] :host-new [:class :args]
   :if [:test :then :else] :do [:statements :ret] :invoke [:fn :args]
   :def [:ns :name] :let [:bindings :body] :let-values [:names :init :body]
   :loop [:bindings :body] :recur [:args]
   :fn [:arities] :vector [:items] :map [:pairs] :set [:items] :quote [:form]
   :throw [:expr] :coerce [:kind :expr] :try [:body]
   :host-call [:target :method :args] :set-var [:the-var :val]
   :set-field [:obj :field :val] :defmacro [:ns :name :fn]
   :ffi-layout [:layout]
   :ffi-fn [:csym :argtypes :rettype] :ffi-callable [:fn :argtypes :rettype]
   :regex [:source] :inst [:source] :uuid [:source] :bigdec [:source]
   :the-ns [:name] :load-time-value [:expr :site] :inline-guard [:fn :ns :name :token]
   :proto-guard [:fn :recv :ns :name :proto :method :desc :k]
   :native-region [:sym :src :kinds :result :mode :args :raise]})

;; Problems with THIS node's shape (not its children): an unknown or missing :op,
;; or a missing required key. Returns a seq of message strings (empty when valid).
(defn node-problems [node]
  (let [op (get node :op)]
    (cond
      (not (map? node)) (list (str "IR node is not a map: " (pr-str node)))
      (nil? op)         (list (str "IR node has no :op: " (pr-str node)))
      (not (contains? node-ops op)) (list (str "unknown IR :op " op))
      :else (let [missing (remove (fn [k] (contains? node k))
                                  (get required-node-keys op []))]
              (when (seq missing)
                (list (str op " node missing required key(s) " (vec missing))))))))

;; ---------------------------------------------------------------------------
;; Structural recursion over IR child nodes.
;;
;; A tree-rewriting pass recurses into each op's child NODE positions and
;; rebuilds the node; this combinator does that one place, so the per-op child
;; layout is single-sourced and adding an op is a one-site change here (was: an
;; edit to every walk). `(map-ir-children f node)` returns node with f applied to
;; each child IR node — re-applied per element for seq positions (:args/:items/
;; :statements), per value for :map pairs, per init for :let/:loop bindings, and
;; per arity :body for :fn. Non-node positions (binding NAMES, fn :params/:rest,
;; the :op tag, :ns/:name/:val) are left intact. Leaf ops and any op with no
;; child nodes pass through unchanged, so walks built on this are TOTAL over the
;; op set (an unknown op recurses nowhere rather than being silently dropped).
;;
;; A child f hands back unchanged (identical?) is kept, and a node whose every
;; child is kept is returned AS IS instead of freshly assoc'd — so a pass that
;; rewrites one call site leaves the rest of the tree shared with its input. That
;; is what turns the per-form walks (const-fold, inline, flatten-lets,
;; scalar-replace, numeric annotate) from a full-tree copy each into work
;; proportional to the subtree they actually change: on kmet's build they are
;; ~10s of `emit: run-passes`, nearly all of it allocation of rebuilt nodes.
;; Sharing is sound because IR values are immutable and every consumer compares
;; by value; the identity-keyed backend caches (hoisted literals, quote sharing)
;; key on the user's literal OBJECTS, which sharing does not clone or merge.
;;
;; assoc-ir, ann-ir, mapv-ir, keep-mapped, keep-pair and keep-bindings are the
;; whole contract, and public: every pass that rebuilds a node (types.clj's
;; infer arms too) goes through them, so a walk that changes nothing hands back
;; the very tree it was given (host/chez/run-ir-identity.ss, `make iridentity`).
;; assoc-ir sets child slots, compared by identity; ann-ir sets annotations,
;; small values recomputed each run (a :shape map, a devirt target), compared by
;; value. The fixed arities allocate nothing for an unchanged node.
;;
;; Uses cond/=/get only — same constructs as the passes that consume it, so it
;; loads at the same compiler tier with no new macro dependency.
(defn- same-slot? [node k v] (identical? (get node k) v))
(defn assoc-ir
  ([node k v] (if (same-slot? node k v) node (assoc node k v)))
  ([node k1 v1 k2 v2]
   (if (and (same-slot? node k1 v1) (same-slot? node k2 v2)) node (assoc node k1 v1 k2 v2)))
  ([node k1 v1 k2 v2 k3 v3]
   (if (and (same-slot? node k1 v1) (same-slot? node k2 v2) (same-slot? node k3 v3))
     node
     (assoc node k1 v1 k2 v2 k3 v3)))
  ([node kvs]
   (let [n (count kvs)]
     (loop [i 0 out nil]
       (if (>= i n)
         (if (nil? out) node out)
         (let [k (nth kvs i) v (nth kvs (+ i 1))]
           (if (nil? out)
             (if (identical? (get node k) v)
               (recur (+ i 2) nil)
               (recur (+ i 2) (assoc node k v)))
             (recur (+ i 2) (assoc out k v)))))))))

(defn- has-ann? [node k v] (and (contains? node k) (= (get node k) v)))
(defn ann-ir
  ([node k v] (if (has-ann? node k v) node (assoc node k v)))
  ([node k1 v1 k2 v2]
   (if (and (has-ann? node k1 v1) (has-ann? node k2 v2)) node (assoc node k1 v1 k2 v2)))
  ([node k1 v1 k2 v2 k3 v3]
   (if (and (has-ann? node k1 v1) (has-ann? node k2 v2) (has-ann? node k3 v3))
     node
     (assoc node k1 v1 k2 v2 k3 v3))))

;; NEW, a vector rebuilt from ORIG's elements (or (f r) over each R of RS): ORIG
;; itself when every element is identical to ORIG's at the same index.
(defn keep-mapped
  ([orig new] (keep-mapped orig new nil))
  ([orig rs f]
   (let [n (count rs)]
     (if (and (= n (count orig))
              (loop [i 0]
                (cond (= i n) true
                      (identical? (nth orig i) (if f (f (nth rs i)) (nth rs i))) (recur (inc i))
                      :else false)))
       orig
       (if f
         (loop [i 0 out []] (if (= i n) out (recur (inc i) (conj out (f (nth rs i))))))
         rs)))))

(defn mapv-ir [f coll]
  (let [n (count coll)]
    (loop [i 0 out nil]
      (if (>= i n)
        (if (nil? out) coll out)
        (let [c (f (nth coll i))]
          (cond
            (some? out) (recur (inc i) (conj out c))
            (identical? c (nth coll i)) (recur (inc i) nil)
            ;; first changed element: rebuild the resulting vector with the
            ;; prefix already walked (f is still called once per element).
            :else (recur (inc i)
                         (loop [j 0 v []]
                           (if (= j i) (conj v c) (recur (inc j) (conj v (nth coll j))))))))))))

;; Each op's child NODE positions, in traversal order, as [key shape] pairs. The
;; order is the order f sees the children, which a side-effecting walk observes.
;;   :node      one child node
;;   :opt       one child node, visited only when PRESENT: :init and :meta-expr
;;              on a :def, :catch-body and :finally on a :try. Assoc'ing them
;;              nil-when-absent would turn the node into a phm (jolt's
;;              nil-valued-key representation) and force backend densification —
;;              so we preserve the node's shape and never introduce a nil key.
;;   :nodes     a vector of child nodes (:args/:items/:statements)
;;   :pairs     a :map node's [k v] pairs, both halves nodes
;;   :bindings  [name init] pairs; only the init is a node
;;   :arities   a :fn's arities; each arity's :body is the node
;; :const :local :var :host :host-static :the-var :quote — no child nodes, so no
;; entry.
(def ^:private ir-child-layout
  {:if [[:test :node] [:then :node] [:else :node]]
   :do [[:statements :nodes] [:ret :node]]
   :throw [[:expr :node]]
   :coerce [[:expr :node]]
   :load-time-value [[:expr :node]]
   :set-var [[:val :node]]
   :set-field [[:obj :node] [:val :node]]
   :defmacro [[:fn :node]]
   :ffi-callable [[:fn :node]]
   :native-region [[:args :nodes] [:raise :node]]
   :inline-guard [[:fn :node]]
   :proto-guard [[:fn :node] [:recv :node]]
   :invoke [[:fn :node] [:args :nodes]]
   :vector [[:items :nodes]]
   :set [[:items :nodes]]
   :map [[:pairs :pairs]]
   :let [[:bindings :bindings] [:body :node]]
   :let-values [[:init :node] [:body :node]]
   :loop [[:bindings :bindings] [:body :node]]
   :recur [[:args :nodes]]
   :fn [[:arities :arities]]
   :def [[:init :opt] [:meta-expr :opt]]
   :host-call [[:target :node] [:args :nodes]]
   :host-new [[:args :nodes]]
   :try [[:body :node] [:catch-body :opt] [:finally :opt]]})

;; A two-element vector (a map literal's [k v], a let's [name init]) with its
;; slots set to A and B: the vector itself when both are already there.
(defn keep-pair [pr a b]
  (if (and (identical? a (nth pr 0)) (identical? b (nth pr 1))) pr [a b]))

;; NEW, [name init] pairs rebuilt from ORIG's: ORIG itself when every pair is
;; unchanged, and each unchanged pair kept when some other one is not.
(defn keep-bindings [orig new]
  (let [n (count new)]
    (keep-mapped orig
                 (if (= n (count orig))
                   (loop [i 0 out []]
                     (if (= i n)
                       out
                       (let [b (nth new i)]
                         (recur (inc i) (conj out (keep-pair (nth orig i) (nth b 0) (nth b 1)))))))
                   new))))

;; f over one child position of the given shape (see ir-child-layout).
;; Every pass walks the IR through here and reduce-ir-children, billions of
;; steps a build, so the shapes (interned keywords) are told apart by identity.
(defn- map-ir-child [f shape v]
  (cond
    (identical? shape :nodes) (mapv-ir f v)
    (identical? shape :pairs) (mapv-ir (fn [pr] (keep-pair pr (f (nth pr 0)) (f (nth pr 1)))) v)
    (identical? shape :bindings) (mapv-ir (fn [b] (keep-pair b (nth b 0) (f (nth b 1)))) v)
    (identical? shape :arities) (mapv-ir (fn [a] (assoc-ir a :body (f (get a :body)))) v)
    :else (f v)))

;; node with f applied to each child: node itself when no child changed, else
;; the changed slots assoc'd in layout order (assoc-ir's rule, without building
;; the slot list it takes).
(defn map-ir-children [f node]
  (let [layout (get ir-child-layout (get node :op))]
    (if (nil? layout)
      node
      (let [n (count layout)]
        (loop [i 0 out node]
          (if (>= i n)
            out
            (let [slot (nth layout i) k (nth slot 0) shape (nth slot 1) v (get node k)]
              (if (and (identical? shape :opt) (not v))
                (recur (inc i) out)
                (let [v2 (map-ir-child f shape v)]
                  (recur (inc i) (if (identical? v2 v) out (assoc out k v2))))))))))))

;; The read-only companion to map-ir-children: fold f over node's child IR nodes,
;; left to right, threading acc — same single-sourced child layout, so a read-only
;; analysis (size/closedness/purity) built on it is TOTAL over the op set (an
;; unknown op, or a leaf, folds over no children and returns acc unchanged). Skips
;; the same non-node positions map-ir-children does (binding NAMES, fn :params/
;; :rest, :op/:ns/:name/:val). f is (acc child) -> acc.
(defn- reduce-ir-child [f acc shape v]
  (cond
    (identical? shape :nodes) (reduce f acc v)
    (identical? shape :pairs) (reduce (fn [a pr] (f (f a (nth pr 0)) (nth pr 1))) acc v)
    (identical? shape :bindings) (reduce (fn [a b] (f a (nth b 1))) acc v)
    (identical? shape :arities) (reduce (fn [a ar] (f a (get ar :body))) acc v)
    :else (f acc v)))

;; leaves and any op with no child nodes have no layout and fold to acc
(defn reduce-ir-children [f acc node]
  (let [layout (get ir-child-layout (get node :op))]
    (loop [i 0 acc acc]
      (if (>= i (count layout))
        acc
        (let [slot (nth layout i) shape (nth slot 1) v (get node (nth slot 0))]
          (recur (inc i)
                 (if (and (identical? shape :opt) (not v))
                   acc
                   (reduce-ir-child f acc shape v))))))))

(defn reads-local?
  "Does this tree read a local whose name matches? A fn literal's site-names are
  reads. Includes reads under binders, so a scope change may conservatively refuse
  a shadowed read."
  [node matches?]
  (or (and (= :local (get node :op)) (boolean (matches? (get node :name))))
      (and (= :fn (get node :op)) (boolean (some matches? (site-names node))))
      (reduce-ir-children (fn [hit child] (or hit (reads-local? child matches?))) false node)))

(defn reduce-ir-children-with-path
  "Fold f (acc child path) over the same children as reduce-ir-children.
  A path consists of map keys and vector indices relative to the walk root."
  [f acc node path]
  (reduce
    (fn [a [k shape]]
      (let [v (get node k)
            p (conj path k)]
        (case shape
          :opt (if v (f a v p) a)
          :nodes (reduce-kv (fn [a i child] (f a child (conj p i))) a v)
          :pairs (reduce-kv (fn [a i [left right]]
                              (f (f a left (conj p i 0)) right (conj p i 1)))
                            a v)
          :bindings (reduce-kv (fn [a i b] (f a (nth b 1) (conj p i 1))) a v)
          :arities (reduce-kv (fn [a i ar] (f a (:body ar) (conj p i :body))) a v)
          (f a v p))))
    acc (get ir-child-layout (:op node))))

(defn map-ir-children-with-path
  "map-ir-children, with f given (child path) for the same paths
  reduce-ir-children-with-path reports."
  [f node path]
  (let [layout (get ir-child-layout (:op node))]
    (if (nil? layout)
      node
      (reduce
        (fn [n [k shape]]
          (let [v (get node k)
                p (conj path k)]
            (case shape
              :opt (if v (assoc n k (f v p)) n)
              :nodes (assoc n k (into [] (map-indexed (fn [i c] (f c (conj p i)))) v))
              :pairs (assoc n k (into [] (map-indexed (fn [i [l r]] [(f l (conj p i 0)) (f r (conj p i 1))])) v))
              :bindings (assoc n k (into [] (map-indexed (fn [i [nm init]] [nm (f init (conj p i 1))])) v))
              :arities (assoc n k (into [] (map-indexed (fn [i ar] (assoc ar :body (f (:body ar) (conj p i :body))))) v))
              (assoc n k (f v p)))))
        node layout))))

;; The scope rule of a binding form, in one place. let* and loop bind in
;; sequence: an init sees only the binders before it. A :letrec let (letfn) does
;; not: every init sees every binder, so a sibling's name inside an init is the
;; sibling, never an outer binding of the same name. A pass that threads a scope
;; through a let's bindings goes through here, so none of them can read a letfn
;; sibling as what an outer local of its name held (or rename it as that local).
;;
;; rename: (fn [name] name'), the name the binder has from now on.
;; bind:   (fn [scope name name' fact] scope'), brings it into scope; fact is
;;         what visit learned about its value, nil when not known yet.
;; visit:  (fn [scope init] [init' fact]), one init in the scope it sees.
;;
;; A :letrec let binds every name with no fact before the first init, then
;; re-binds each with its fact once visited. Answers [scope' bindings' facts].
(defn letrec? [node] (boolean (get node :letrec)))

(defn thread-bindings [node scope rename bind visit]
  (let [binds (get node :bindings)
        n (count binds)
        names (mapv (fn [b] (rename (nth b 0))) binds)
        scope0 (if (letrec? node)
                 (loop [i 0 s scope]
                   (if (< i n) (recur (inc i) (bind s (nth (nth binds i) 0) (nth names i) nil)) s))
                 scope)]
    (loop [i 0 s scope0 out [] facts []]
      (if (< i n)
        (let [b (nth binds i)
              r (visit s (nth b 1))]
          (recur (inc i)
                 (bind s (nth b 0) (nth names i) (nth r 1))
                 (conj out [(nth names i) (nth r 0)])
                 (conj facts (nth r 1))))
        [s out facts]))))

;; Hoisting a let init's bindings into the enclosing let (flatten-lets) is only
;; sound for a plain let: a :letrec one's fns read each other, and in the
;; enclosing let* the first would read its sibling before it was bound (#1808).
(defn hoistable-let? [init]
  (and (= :let (get init :op)) (not (letrec? init))))

;; All schema problems in the tree rooted at node, via reduce-ir-children (so an
;; unknown op — which recurses over no children — is still reported for itself).
;; Returns a seq of message strings, empty when the whole tree conforms.
(defn tree-problems [node]
  (reduce-ir-children (fn [acc child] (concat acc (tree-problems child)))
                      (node-problems node)
                      node))

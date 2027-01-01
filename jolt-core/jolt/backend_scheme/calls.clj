(ns jolt.backend-scheme.calls
  "Call sites for the Scheme back end: left-to-right operand ordering, the
  trace-site instrumentation a call carries — sited tail calls, site-slot
  restores — the native-op and IFn-literal call heads, proven-numeric
  arithmetic, and the specialized call shapes emit-invoke chooses among:
  record ctors, devirtualized and inline-cached protocol calls, flonum array
  access, fixnum bit ops, static host calls. Each takes its operands already
  emitted, through an order-args fn of the caller's."
  (:require [clojure.string :as str]
            [jolt.host :refer [seed-callable? record-field-kw?]]
            [jolt.ir :as ir]
            [jolt.op-registry :as op-registry]
            [jolt.backend-scheme.names :refer [chez-str-lit munge-name]]
            [jolt.backend-scheme.session :as session
             :refer [*array-vecs* *self-wrap* *site-call* *trace-self* *trace-site* site-entry with-site akind-lit
                     clone-site? ctor-shapes direct-link? fresh-label marker-safe-fqn?
                     note-tail-call! seed-mint? target trace-frames? unsafe-prefix var-cache?]]
            [jolt.backend-scheme.hoist
             :refer [*cache-cells* *const-pool* cached-tag-desc
                     hoist-const hoist-const-per-site hoist-seed-root site-line-text]]))

;; The op-registry tables the call heads read, bound to local names as
;; jolt.backend-scheme binds them (qualified refs, not :refer — see the note
;; there).
(def ^:private native-ops op-registry/native-ops)
(def ^:private op-arity op-registry/op-arity)
(def ^:private fixed-arity-ops op-registry/fixed-arity-ops)
(def ^:private dbl-ops op-registry/dbl-ops)
(def ^:private lng-ops op-registry/lng-ops)
(def ^:private bd-ops op-registry/bd-ops)

;; The Scheme procs of the native ops that cannot run a jolt fn: the numeric ops
;; (every operand a number -- :num-args?, or a :dbl/:lng fast path, except `=`,
;; which can reach a type's own equiv) and the predicates that only look at the
;; value they are handed. Each op's :call and :fixed helpers. emit-call leaves
;; the site-slot restore off a non-tail call to one of these (returning-call?),
;; and a tail call to one leaves only the fn's own site pair behind
;; (*self-wrap*).
(def ^:private no-jolt-call-procs
  (let [preds #{"nil?" "some?" "double?" "identical?" "not" "zero?" "pos?" "neg?" "even?" "odd?"
                "chunked-seq?" "identity"}]
    ;; the array access helpers: each coerces a number or throws, and reads or
    ;; writes the backing -- nothing a jolt fn can run under
    (into #{"jolt-throw" "jolt-flaget" "jolt-flaset"
            "jolt-vaget" "jolt-vaset" "jolt-baset"
            ;; native-op's Chez spellings of zero?/pos?/neg? (rt.ss jolt-zero?/i)
            "jolt-zero?/i" "jolt-pos?/i" "jolt-neg?/i"}
          (for [[op spec] op-registry/op-registry
                :when (and (not= op "=")
                           (or (:num-args? spec) (:dbl spec) (:lng spec) (contains? preds op)))
                proc (cons (:call spec) (vals (:fixed spec)))
                :when proc]
            proc))))
;; The Chez fixnum op that agrees with each jolt-bit-* helper when EVERY operand
;; is a fixnum, and the arity it applies at. Used by the bit-op inline in
;; emit-invoke; see the comment there for why the guard is a runtime test.
;; and/or/xor/not only: on a 61-bit tower their result is always representable as
;; a fixnum, since the bit pattern is bounded by the operands'. That is NOT true
;; of the shifts — bit-shift-left overflows fixnum range and jolt-bit-shift-left
;; wraps to 64 bits — so the shifts are absent here and keep their plain call.
;; Kept in this ns rather than derived from an op-registry fact on purpose: a NEW
;; var in op-registry referenced from here cannot be resolved by the running seed
;; during the first mint pass, so it analyzes as a host-static read, throws at ns
;; load, and takes every def below it with it.
(def bit-fx-ops
  {"jolt-bit-and" ["fxand" 2]
   "jolt-bit-or"  ["fxior" 2]
   "jolt-bit-xor" ["fxxor" 2]
   "jolt-bit-not" ["fxnot" 1]})
;; An operand whose evaluation has no observable effect: constants, locals,
;; var/the-var reads, quoted literals, and a fn literal, which makes a closure.
(defn- side-effect-free? [n]
  (or (contains? #{:const :local :var :the-var :quote :fn} (:op n))
      ;; ...and a CONSTANT collection literal, whose value is fully determined at
      ;; emit time and which is hoisted rather than built here. Without this every
      ;; nested constant map/vector/set read as effectful, so needs-order? wrapped
      ;; its own construction in a let* of temporaries — and it is nested constants
      ;; that a macro-heavy expansion is made of. Measured on 1000 deftest forms:
      ;; 98000 ordering temporaries, one hoisted constant in every form wrapped in
      ;; an ordering let* it cannot need. The reference emits no ordering
      ;; temporaries for constants at all; they are constant-pool loads.
      (ir/eager-const-coll-node? n)))

;; A var VALUE read is effect-free but order-SENSITIVE: a mutating sibling
;; (def/alter-var-root/set!) changes what it yields, so it must not move across
;; an effectful operand in either direction. A :the-var read (the var object)
;; is a stable reference — insensitive.
;; So is a ^:once body's LAST read of a capture (:clear-caps, once.clj): it empties
;; the closure's slot, which a rerun after a sibling threw can see.
(defn- order-sensitive-read? [n]
  (or (= :var (:op n)) (some? (:clear-caps n))))

;; Clojure evaluates a call's operands (and recur's args, and collection-literal
;; elements) left to right; Chez's application order is unspecified
;; (right-to-left in practice). Force source order by binding operands to fresh
;; temps in a let* — but only when an effectful operand coexists with another
;; order-sensitive one (effectful, a var read or a capture's release), so hot
;; calls over locals/consts stay un-wrapped. An operand that is both, such as a
;; fn holding the last use of a capture, is still one operand.
(defn- needs-order? [nodes]
  (and (some (complement side-effect-free?) nodes)
       (some? (next (filter (fn [n] (or (not (side-effect-free? n)) (order-sensitive-read? n))) nodes)))))

;; Does a host call's evaluation order show? Clojure evaluates the target, then
;; each arg, left to right, and a hinted arg is cast as soon as it is evaluated;
;; Chez applies operands in no fixed order (right to left at optimize-level 3),
;; so (.put m (f) (g)) ran (g) first. The caller marks such a node :order? and
;; cast-call binds the target and each (cast) arg in sequence.
(defn host-call-order? [node]
  (let [operands (cons (:target node) (:args node))]
    (or (needs-order? operands)
        (and (some (fn [p] (and p (not= p "java.lang.Object"))) (:arg-casts node))
             (some (fn [n] (not (side-effect-free? n))) operands)))))

;; The enclosing defn's *defn-self*, when FNODE is that defn's var and one of
;; its arities takes N args (a wrong count goes through the var, which raises
;; the ArityException naming the fn), and no local in scope has its name (the
;; analyzer's :shadowed), which the fn's own Scheme name would reach instead.
(defn defn-self-of [fnode n]
  (let [ds session/*defn-self*]
    (when (and ds (= :var (:op fnode)) (not (:shadowed fnode)) (= (:ns fnode) (:ns ds)) (= (:name fnode) (:name ds))
               (some (fn [a] (if (:rest a) (>= n (count (:params a))) (= n (count (:params a)))))
                     (:arities ds)))
      ds)))

;; Build a call from operand strings, forcing left-to-right evaluation when
;; needed. `nodes`/`strs` are the operands (parallel); `build` receives the
;; operand strings to splice (temps when wrapped, raw otherwise) and returns the
;; call. Operands that don't need ordering are passed through inline, so `build`
;; writes each of them once, where it always runs; one that repeats an operand or
;; puts it in a branch takes them through bound-call.
(defn ordered-call [nodes strs build]
  (if (needs-order? nodes)
    (let [tmps (mapv (fn [_] (fresh-label "_a$")) strs)
          binds (str/join " " (map (fn [t a] (str "(" t " " a ")")) tmps strs))]
      (str "(let* (" binds ") " (build tmps) ")"))
    (build strs)))

;; Is S a name or a number: text that computes nothing, so writing it twice, or
;; where it may not run, changes no answer?
(defn- simple-operand? [s]
  (and (pos? (count s))
       (not (some #{\( \) \space \newline \tab \" \' \# \| \;} s))))
;; STRS with each operand that is more than that bound to a label: the texts to
;; splice, and the bindings.
(defn- bind-operands [strs]
  (let [bound (mapv (fn [s] (if (simple-operand? s) [s nil] (let [t (fresh-label "_la$")] [t s]))) strs)]
    [(mapv first bound)
     (apply str (keep (fn [[t s]] (when s (str " (" t " " s ")"))) bound))]))
(defn- bound-call [strs build]
  (let [[names binds] (bind-operands strs)]
    (if (= "" binds) (build names) (str "(let* (" (subs binds 1) ") " (build names) ")"))))

;; The operands of a comparison of three or more, which is a chain: pairs compared
;; until one fails, with each middle operand in two of them. Clojure evaluates every
;; operand, once, before it compares any.
(def ^:private comparison-ops #{"<" ">" "<=" ">=" "=" "=="})
;; The :order-args of a call: a fn of the BUILD that ordered-call describes. NOP is
;; the call's native op, if it is one.
(defn call-orderer [nop fnode arg-nodes args]
  (if (and nop (> (count args) 2) (contains? comparison-ops (:name fnode)))
    (fn [build] (ordered-call arg-nodes args (fn [as] (bound-call as build))))
    (fn [build] (ordered-call arg-nodes args build))))

;; ordered-call a row at a time, for a call too long to bind in one let*
;; (literals.clj large-ordered-call): a fn of a row's start and end index and its
;; build, or nil when the operands' order does not show. NODES and STRS are vectors.
(defn row-orderer [nodes strs]
  (when (needs-order? nodes)
    (fn [from to build]
      (ordered-call (subvec nodes from to) (subvec strs from to) build))))

;; If fnode is a clojure.core (or host) ref to a native-op primitive, return the
;; Scheme op string — only at an arity where the Scheme op and the jolt fn agree.
(defn native-op [fnode nargs]
  (let [nm (case (:op fnode)
             :var (when (= "clojure.core" (:ns fnode)) (:name fnode))
             :host (:name fnode)
             nil)
        fixed (when nm (get (fixed-arity-ops nm) nargs))
        ;; (= a b) open-codes its common answers on Chez (rt.ss jolt=2/i)
        fixed (if (and (= fixed "jolt=2") (not= :gambit (session/target))) "jolt=2/i" fixed)
        op (or fixed (when nm (native-ops nm)))
        ;; zero?/pos?/neg? test a fixnum inline on Chez (rt.ss jolt-zero?/i), and so
        ;; does a case of ints
        op (if (and (#{"jolt-zero?" "jolt-pos?" "jolt-neg?" "jolt-nth" "jolt-case-int"} op)
                    (not= :gambit (session/target)))
             (str op "/i")
             op)
        arity-ok (when nm (op-arity nm))]
    (cond
      (nil? op) nil
      (and arity-ok (not (arity-ok nargs))) nil
      :else op)))

;; NODE, a call of more than two arguments to an op clojure.core inlines as
;; left-nested pairs (op-registry :paired?), as those pairs: in (op a b c), c is
;; evaluated once (op a b) has answered, and not at all if that raises. nil when one
;; call answers the same: it has a native form, which folds its operands in pairs, and
;; no operand from the third on has an effect. Nor does the order show over flonums,
;; whose ops raise nothing. A division's :div-prim has a flag for each pair.
;; The registry map itself is read, and not a table derived from it, since the stage0
;; seed's op-registry has no such table to resolve.
(defn paired-call [node]
  (let [f (:fn node) args (:args node) n (count args)]
    (when (and (> n 2) (= :var (:op f)) (= "clojure.core" (:ns f)) (not= :double (:num-kind node))
               (:paired? (get op-registry/op-registry (:name f)))
               (not (and (native-op f n) (every? side-effect-free? (drop 2 args)))))
      (reduce (fn [acc i]
                (cond-> (assoc node :args [acc (nth args i)])
                  (:div-prim node) (assoc :div-prim [(nth (:div-prim node) (dec i))])))
              (first args) (range 1 n)))))

;; IFn dispatch for a LITERAL callee (Clojure's "value as fn"): a keyword looks
;; itself up in its arg; a map/set/vector literal looks up its arg. Only at an
;; arity the callee's invoke has — Keyword and APersistentMap take one or two
;; args, APersistentSet and APersistentVector one. Any other count is nil, so
;; the call goes through jolt-invoke and throws the callee's ArityException
;; rather than a lookup quietly dropping the extra args (#1162).
(defn ifn-kind [fnode nargs]
  (case (:op fnode)
    :const (when (and (keyword? (:val fnode)) (<= 1 nargs 2)) :keyword)
    :map (when (<= 1 nargs 2) :coll)
    (:set :vector) (when (= 1 nargs) :coll)
    nil))

;; Polymorphic inline-cache width. MUST match jolt-pic-n in host/chez/protocols.ss:
;; the emitted scan reads slots [0..2N) and the epoch slot at 2N of the cache
;; vectors jolt-pic-empty and jolt-pic-add make, so the two must agree.
(def ^:private pic-n 4)
(def ^:private pic-epoch-idx (* 2 pic-n))
;; the eq? scan over a PIC cache's N (desc . impl) pairs: each clause returns the
;; impl when its cached desc is eq? to d. Strung together with `or` so a hit short-
;; circuits; a full miss falls through to the add helper (the caller appends it).
;; v is always a length-(2N+1) cache vector (the cell starts #f, read as
;; jolt-pic-empty, and is only ever set to one), and the indices are constants
;; below its length, so the vector type/bounds checks are redundant -- emit the
;; per-site unsafe variant.
(defn- pic-scan-clauses [v d]
  (str/join " "
            (for [i (range pic-n)]
              (str "(and (eq? (" (unsafe-prefix) "vector-ref " v " " (* 2 i) ") " d ")"
                   " (" (unsafe-prefix) "vector-ref " v " " (+ (* 2 i) 1) "))"))))

;; A reference into the Clojure stdlib (clojure.*) with no impl on Chez yet.
(defn stdlib-var? [n]
  (and (= :var (:op n)) (str/starts-with? (or (:ns n) "") "clojure.")))

;; Emit a :num-kind-tagged arithmetic call as a Chez flonum/fixnum op. inc/dec are
;; unary (fl +/- 1.0, fx1+/fx1-); the rest map through dbl-ops/lng-ops. Integer
;; literal operands and a :long var operand of a :double op were coerced to flonums
;; by jolt.passes.numeric (the literal as a compile-time flonum const, the :long var
;; via a :fl-coerce tag the emitter wraps in (fixnum->flonum ...)). A :double op is
;; only emitted once the numeric pass has PROVEN every operand is a flonum (that
;; proof gates the fl* specialization itself), so the flonum type check the safe fl
;; ops run is redundant there — emit the per-site unsafe #3% variant. There is no
;; matching unsafe variant for ^long +/-/*: a ^long is 64-bit and a Chez fixnum is
;; 61, so those map to the widening jolt-l+/-/* rather than any fx op.
;; The one-operand ops with a form of their own, by [kind name]: each a fn of
;; the emitted operand.
;; inc/dec tolerate a 64-bit operand (jolt-l-inc/dec fall back past fixnum range);
;; unchecked-inc/dec wrap (Java long). Neither can use the raising fx1+/fx1-.
;; On a proven flonum the unchecked forms are the plain flonum ops: they
;; wrap only longs (jolt-uncinc on 1.5 is 2.5, exactly what fl+ says).
(def ^:private numeric-unary-forms
  {[:double "inc"] (fn [a] (str "(" (unsafe-prefix) "fl+ " a " 1.0)"))
   [:double "dec"] (fn [a] (str "(" (unsafe-prefix) "fl- " a " 1.0)"))
   [:long "inc"] (fn [a] (str "(jolt-l-inc " a ")"))
   [:long "dec"] (fn [a] (str "(jolt-l-dec " a ")"))
   [:long "unchecked-inc"] (fn [a] (str "(jolt-uncinc " a ")"))
   [:long "unchecked-dec"] (fn [a] (str "(jolt-uncdec " a ")"))
   [:long "unchecked-negate"] (fn [a] (str "(jolt-uncneg " a ")"))
   [:long "unchecked-inc-int"] (fn [a] (str "(jolt-uncinci " a ")"))
   [:long "unchecked-dec-int"] (fn [a] (str "(jolt-uncdeci " a ")"))
   [:long "unchecked-negate-int"] (fn [a] (str "(jolt-uncnegi " a ")"))
   [:long "__unchecked-inc-int"] (fn [a] (str "(jolt-uncinciw " a ")"))
   [:long "__unchecked-dec-int"] (fn [a] (str "(jolt-uncdeciw " a ")"))
   [:long "__unchecked-negate-int"] (fn [a] (str "(jolt-uncnegiw " a ")"))
   [:double "unchecked-inc"] (fn [a] (str "(" (unsafe-prefix) "fl+ " a " 1.0)"))
   [:double "unchecked-dec"] (fn [a] (str "(" (unsafe-prefix) "fl- " a " 1.0)"))
   [:double "unchecked-negate"] (fn [a] (str "(" (unsafe-prefix) "fl- " a ")"))})

;; Every other op, through dbl-ops / lng-ops / bd-ops at any operand count.
(defn- emit-numeric-op [kind nm args order-args]
  (let [op (case kind :double (dbl-ops nm) :long (lng-ops nm) :bigdec (bd-ops nm))
        op (if (= kind :double) (str (unsafe-prefix) op) op)]
    (cond
      (and (contains? #{"<" "<=" ">" ">=" "==" "="} nm) (> (count args) 2))
      ;; a chained comparison (<= a b c) means (and (<= a b) (<= b c)); the fast
      ;; binary op is 2-ary, so expand rather than pass 3+ args to it. A chain's
      ;; order-args (call-orderer) hands over names, safe in two pairs or in none.
      (order-args (fn [as]
        (str "(and " (str/join " " (map (fn [pair] (str "(" op " " (first pair) " " (second pair) ")"))
                                        (partition 2 1 as))) ")")))
      ;; Every fast-path op is BINARY — jolt-l+ and friends are 2-arg macros (3
      ;; operands is a syntax error at expansion, not a runtime one) and the
      ;; unchecked ops are 2-arg procs — while +/-/*/min/max are variadic. Lower N
      ;; operands as a left fold of the binary op, which is also the reference
      ;; semantics: (+ a b c) is (+ (+ a b) c), so each step overflow-checks
      ;; separately rather than one check over the whole sum. Each operand still
      ;; appears exactly once and in source order, so this is safe whether or not
      ;; order-args bound them to temps.
      (> (count args) 2)
      (order-args (fn [as]
        (reduce (fn [acc a] (str "(" op " " acc " " a ")")) (first as) (rest as))))
      ;; The other end: ONE operand. (+ x)/(* x)/(min x)/(max x) ARE x, and a
      ;; binary op has no 1-operand form to splice it into. A specialized operand
      ;; is already coerced (^long -> fixnum, ^double -> flonum), so unlike the
      ;; generic jolt-add there is nothing left to type-check either. `-` and `/`
      ;; are NOT identities here — they negate and reciprocate — and every
      ;; fast-path op spells those out, so they keep their call.
      ;; unchecked-add/-multiply are identities the same way: jolt's overlay folds
      ;; them over any arity ((apply unchecked-add [x]) => x), so the inline path
      ;; has to agree with it — a 2-arg proc handed one operand is an arity error.
      (and (= 1 (count args))
           (contains? #{"+" "*" "min" "max" "unchecked-add" "unchecked-multiply"} nm))
      (first args)
      ;; unchecked-subtract at one operand negates, matching both `-` and jolt's
      ;; own overlay ((apply unchecked-subtract [x]) => -x). jolt-uncsub2 has no
      ;; unary form, so subtract from zero — which wraps identically. On a
      ;; proven flonum it is fl-'s own unary negation (a fixnum 0 is not a
      ;; flonum, and negating keeps -0.0 where 0.0 - x would not).
      (and (= 1 (count args)) (= "unchecked-subtract" nm))
      (order-args (fn [as] (if (= kind :double)
                             (str "(" op " " (first as) ")")
                             (str "(" op " 0 " (first as) ")"))))
      :else
      (order-args (fn [as] (str "(" op " " (str/join " " as) ")"))))))

(defn emit-numeric [kind nm args order-args]
  (if-let [unary (get numeric-unary-forms [kind nm])]
    (unary (first args))
    (emit-numeric-op kind nm args order-args)))

;; The keyword-site head for key KW (#1713). Chez open-codes the record-cache hit
;; (rt.ss jolt-kw-get-site/i), which saves a defrecord field read ~12 ns but costs
;; every other receiver -- a map, nil, a vector -- ~2 ns for the test, so it is
;; emitted only for a key some defrecord has ever declared as a field. The host
;; keeps an append-only set of defrecord field keywords (records.ss
;; chez-record-field-kw-tbl) so each site checks membership in O(1) without
;; rebuilding the shapes map. A record defined after this site was compiled leaves
;; the site on the procedure, whose own record cache still serves it.
(defn kw-site-head [kw]
  (if (and (not= :gambit (session/target)) (record-field-kw? kw))
    "(jolt-kw-get-site/i "
    "(jolt-kw-get-site "))

;; slot of a declared field key in a record's field-order shape, or nil.
(defn struct-field-index [shape kw]
  (when shape
    (loop [i 0]
      (cond (>= i (count shape)) nil
            (= (nth shape i) kw) i
            :else (recur (inc i))))))
;; the direct per-arity slot accessor (jrecN-fI) for a field at idx in `shape`, or
;; nil when there is no per-arity accessor (a type wider than 8 has none: its fields
;; are slots of a record type made at run time, read through jrec-field-at; on
;; Gambit, a value vector). Sound only for a proven-non-nil receiver.
(defn direct-field-accessor [shape idx]
  (let [n (count shape)]
    (when (<= n 8)
      (str "jrec" n "-f" idx))))

;; A call through a linked var's jv$ binding (rt.ss def-var-linked!) applies the
;; value read into a local, never the top-level variable itself. Chez compiles
;; (jv$f a) as "load the symbol's value into cp, jump through the code pointer
;; cached in the symbol", and a redefinition writes the value and then clears
;; that cache. A thread calling while another redefines can pair one closure
;; with the other's code -- the old fn's code run over the new closure's free
;; variables -- and the first call after an assignment refills the cache from a
;; value it read before the write, which can leave every later call running the
;; old code for good. A call through a local takes the code from the closure it
;; loaded, one value. The procedure? test is the check Chez makes before
;; applying a local anyway, and it keeps cp0 from folding the let back into a
;; call of the symbol (it does so when the operands are simple). A root that has
;; since become a map, keyword or multimethod goes through jolt-invoke; the
;; operands are bound first so neither arm copies their text.
(defn- linked-call [callee operand-strs]
  (let [p (fresh-label "_lp$")
        [names bound] (bind-operands operand-strs)
        binds (str "(" p " " callee ")" bound)
        args (if (seq names) (str " " (str/join " " names)) "")]
    (str "(let (" binds ") (if (" (unsafe-prefix) "procedure? " p ") (" p args
         ") (jolt-invoke " p args ")))")))
(defn- linked-binding? [callee]
  (and (string? callee) (str/starts-with? callee "jv$")))

;; A plain Scheme application: (callee op ...).
(defn plain-call [callee operand-strs]
  (if (linked-binding? callee)
    (linked-call callee operand-strs)
    (str "(" callee (if (seq operand-strs) (str " " (str/join " " operand-strs)) "") ")")))
;; A tail call in trace mode (R4, bead jolt-hm1p): ONE virtual-register store
;; of the static ('ns/fn' . line) site pair, after the operands are temp-bound
;; — an operand's own tail site would otherwise stomp the slot before the call
;; runs. The call stays the last form, so TCO is preserved. This is the WHOLE
;; runtime instrumentation; erased chains are reconstructed at report time
;; from the callsite tables. (The R1-R3 continuation-marks design recorded
;; chains at runtime and ballooned the heap on delegation-heavy code — every
;; mark op allocated; see rt.ss.) Self-tail calls never reach here (emit-call
;; elides them), so a tight self-loop stores once, not per iteration.
;; The static site pair literal: the cdr is the line, or #(line callee-fqn
;; call-site-line) when this site is code the inline pass copied out of another
;; fn — the same shape a trace marker carries, read back by the same accessors
;; (source-registry jolt-marker-entry-*). Without it a tail site inside a
;; spliced body reports the fn it was spliced INTO, at a line that fn does not
;; contain: this is the path the continuation walk cannot cover, because the
;; tail call erased the frame.
;; On Chez the pair is boxed, #&(fn . line): a box in the slot is the innermost
;; erased frame, and a fn clause unboxes it at entry (session.clj site-entry). The
;; constant is built once, when the code loads, so a tail site still stores
;; without allocating.
;; The line is relative where the site's registrations are (calls.clj
;; site-line-text); the snapshot a throw takes adds the base back.
(defn site-literal [site-qname line inl-chain]
  (let [lt (site-line-text site-qname line)]
    (str (if (= :chez (target)) "'#&(" "'(") (chez-str-lit site-qname) " . "
         (if (seq inl-chain)
           (str "#(" lt " ("
                (str/join " " (map (fn [e] (str "(" (chez-str-lit (nth e 0))
                                                " . " (nth e 1) ")")) inl-chain))
                "))")
           lt)
         ")")))
;; The inline chain a node carries, when every fn in it can be named by a marker.
(defn node-inline-chain [node]
  (let [c (get node :inline-chain)]
    (when (and (seq c) (every? (fn [e] (marker-safe-fqn? (nth e 0))) c)) c)))
(defn sited-tail-call
  ([site-qname line callee operand-strs] (sited-tail-call site-qname line callee operand-strs nil))
  ([site-qname line callee operand-strs inl-chain]
  (let [tts (mapv (fn [_] (fresh-label "_tt$")) operand-strs)
        binds (str/join " " (map (fn [t a] (str "(" t " " a ")")) tts operand-strs))
        site (site-literal site-qname line inl-chain)]
    (if (seq binds)
      (str "(let* (" binds ") (jolt-site! " site ") " (plain-call callee tts) ")")
      (str "(begin (jolt-site! " site ") " (plain-call callee operand-strs) ")")))))
;; A NON-tail call with tracing on is wrapped in site-restore, which puts the
;; site slot (vreg 2, rt.ss jolt-vreg-site) back as it was when the call returns. The tail sites
;; that ran inside the call stored pairs, and once it has returned none of them is
;; a live frame: left in the slot, the next throw from host code -- whose
;; innermost frame is a host one, with nothing to check the pair against --
;; reported the returned fn as its innermost frame. Put back rather than cleared,
;; because the slot can hold a genuine pair from below the call: a fn that was
;; itself tail-called keeps its erased caller across the calls it makes. A call
;; that cannot run a jolt fn (no-jolt-call-procs) is left bare.
(defn- returning-call? [callee]
  (not (contains? no-jolt-call-procs callee)))
;; Spelled out in Chez primitives rather than a runtime macro: a cached fasl is
;; then compiled from text that needs nothing of the runtime to expand (the AOT
;; cache gate recompiles one with a bare Chez), and the literal slot compiles to a
;; load and a store.
;;
;; On Chez, inside a fn clause, a site is ONE store after the call: of the value
;; the clause read at entry (session.clj site-entry), bound to _sw$. The clause
;; unboxed the slot there, so a call it makes never runs with an innermost pair
;; in the slot: nothing the call runs is the tail call that pair describes, and
;; a pair a callback left behind when it returned to untraced code (a core HOF)
;; was reported as the innermost frame of the next callback's throw. The bare
;; pair is still the nearest erased caller from further out, which the reporter
;; uses as a gap bridge. Outside any fn the slot is 0 when a form starts
;; (compile-eval.ss jolt-site-reset!), and nothing there stores a tail site, so
;; the store is of 0.
;;
;; A self-call passes the per-fn placeholders emit-fn fills in later
;; (*self-wrap*): rd / wr are the read form and the write head on a host that
;; keeps the two-slot form (Gambit, rt-core.ss), and wr is the head of the one
;; store on Chez.
(defn site-restore
  ([call]
   (cond
     *site-call*
     (do (reset! *site-call* :site)
         (str "(let ((_sr$ " call ")) (set-virtual-register! 2 _sw$) _sr$)"))
     (= :chez (target))
     (str "(let ((_sr$ " call ")) (set-virtual-register! 2 0) _sr$)")
     :else
     (let [sv (fresh-label "_ss$") so (fresh-label "_so$") rv (fresh-label "_sr$")]
       (str "(let ((" sv " (virtual-register 2)) (" so " (virtual-register 12)))"
            " (if (pair? " sv ") (set-virtual-register! 12 " sv "))"
            " (set-virtual-register! 2 0)"
            " (let ((" rv " " call ")) (set-virtual-register! 2 " sv ")"
            " (set-virtual-register! 12 " so ") " rv "))"))))
  ([call rd wr]
   (if *site-call*
     (do (when-not (= :site @*site-call*) (reset! *site-call* :self))
         (str "(let ((_sr$ " call ")) (" wr " _sw$) _sr$)"))
     (let [sv (fresh-label "_ss$") rv (fresh-label "_sr$")]
       (str "(let ((" sv " " rd ")) (let ((" rv " " call ")) (" wr " " sv ") " rv "))")))))
;; A lookup the back end open-codes (jolt-get, a keyword or a collection in call
;; position) can still run jolt code: a deftype's valAt, a sorted map's
;; comparator, a key's equals. Not in tail position with tracing on, it restores
;; the site slot the way emit-call's non-tail calls do, or the callee that ran
;; inside it and returned was reported as the innermost frame of a later throw.
(defn lookup-restore [tail? call]
  (if (and (trace-frames?) (not tail?)) (site-restore call) call))
;; Emit a call. In tail position with tracing on, a call to a DIFFERENT fn than
;; the enclosing one stores its site pair (sited-tail-call), and a non-tail call
;; restores the slot when it returns (returning-call?). Everything else —
;; JOLT_TRACE=0, direct self-tail-calls, a tail call outside a named fn — is a
;; plain application, byte-identical to untraced code.
(defn emit-call
  ([tail? callee operand-strs line] (emit-call tail? callee operand-strs line nil))
  ([tail? callee operand-strs line inl-chain]
   (let [self? (contains? *trace-self* callee)]
     (when-not (or self? (contains? no-jolt-call-procs callee)) (note-tail-call! tail?))
     (cond
       (and (trace-frames?) tail? *trace-site* (not self?))
       (sited-tail-call *trace-site* line callee operand-strs inl-chain)
       (and (trace-frames?) (not tail?) self? *self-wrap*)
       (site-restore (plain-call callee operand-strs)
                     (str "(" (:tok *self-wrap*) "r)") (str (:tok *self-wrap*) "w"))
       (and (trace-frames?) (not tail?) (returning-call? callee))
       (site-restore (plain-call callee operand-strs))
       :else (plain-call callee operand-strs)))))

;; A call through a var, open-coded (#1713; why: backend_scheme, above
;; var-cell-deref-re).
(defn emit-open-call [c fn-expr operands invoker]
  (let [tail? (:tail? c)
        vf (fresh-label "_vf$")
        ts (mapv (fn [_] (fresh-label "_va$")) (rest operands))
        binds (apply str (map (fn [t a] (str " (" t " " a ")")) ts (rest operands)))
        direct (emit-call tail? vf ts (:tl c) (:ich c))
        direct (if (or tail? (trace-frames?)) direct (str "(jolt-site-kept " direct ")"))]
    (str "(let* ((" vf " " fn-expr ")" binds ")"
         " (if (procedure? " vf ") " (with-site (:node c) direct)
         " " (emit-call tail? invoker (cons vf ts) (:tl c) (:ich c)) "))")))

;; A defn's call to itself whose fn position is its var's cell PCELL (backend
;; emit-jolt-invoke), or nil. The root is read first, as the JVM reads the var,
;; then the arguments; while it is this fn the call is the direct self-call a
;; named fn makes. Neither a spec fallback site nor a protocol site
;; is one. The var's root is read raw, as the JVM's getRawRoot for a var that
;; is not dynamic; while it is the fn's :me the call is the direct self-call a
;; named fn makes, and otherwise it goes through the root, after learning :me
;; when the root is this fn or the stand-in around it
;; (rt.ss jolt-self-root?). An eq? test on a variable: ~5% on fib, where
;; comparing the root with the procedure and then looking inside a wrapper on
;; every call cost 3.5x.
(defn defn-self-call [c pcell via pk _fsrc args callee]
  (when-let [ds (and pcell (not via) (not pk) (defn-self-of (:fnode c) (count args)))]
    (reset! (:used ds) true) ; binds its :me
    (let [tail? (:tail? c)
          {:keys [proc me]} ds
          vr (fresh-label "_vr$")
          ts (mapv (fn [_] (fresh-label "_va$")) args)
          binds (apply str (map (fn [t a] (str " (" t " " a ")")) ts args))
          direct (emit-call tail? vr ts (:tl c) (:ich c))
          direct (if (or tail? (trace-frames?)) direct (str "(jolt-site-kept " direct ")"))]
      (str "(let* ((" vr " (jolt-var-root " pcell "))" binds ")"
           " (if (eq? " vr " " me ") " (emit-call tail? proc ts (:tl c) (:ich c))
           " (begin (if (jolt-self-root? " vr " " proc ") (set! " me " " vr "))"
           " (if (procedure? " vr ") " (with-site (:node c) direct)
           " " (emit-call tail? callee (cons vr ts) (:tl c) (:ich c)) "))))"))))

;; The call in a direct-linked unit, through the var's jv$ BINDING, or nil. The
;; def stores the fn itself there, so the fn is its own :me; a root write
;; (alter-var-root, with-redefs) reaches the binding, and so the recursion.
;; The other arm runs only once the root was written, so it keeps the trace slot
;; for itself: as ordinary sites, its calls cost the fn the elided restore of its
;; own self-calls (*self-wrap*) on every call. In a vfasl image the test needs
;; chez-patches/0018: without it the fn is not eq? to its binding and every call
;; takes the other arm.
(defn defn-linked-self-call [c binding args]
  (when-let [ds (defn-self-of (:fnode c) (count args))]
    (let [{:keys [tail? tl ich]} c
          ts (mapv (fn [_] (fresh-label "_va$")) args)
          binds (str/join " " (map (fn [t a] (str "(" t " " a ")")) ts args))
          other (cond
                  (not (and (trace-frames?) (= :chez (target)))) (emit-call tail? binding ts tl ich)
                  (not tail?) (str "(let* ((_sk$ " site-entry ") (_sr$ " (plain-call binding ts)
                                   ")) (set-virtual-register! 2 _sk$) _sr$)")
                  *trace-site* (sited-tail-call *trace-site* tl binding ts ich)
                  :else (plain-call binding ts))]
      (str "(let* (" binds ") (if (eq? " binding " " (:proc ds) ") "
           (emit-call tail? (:proc ds) ts tl ich) " " other "))"))))

;; Does node emit an expression that can only answer a flonum? A literal one
;; (double? is exact here — a bigdec and a ratio both answer false), or an fl op
;; the numeric pass chose. Not a comparison: it takes fl operands and carries the
;; same :num-kind, and answers a boolean. A :long is no flonum either, and may be
;; a bignum.
(defn flonum-node? [node]
  (and (map? node)
       (or (and (= :const (:op node)) (double? (:val node)))
           (and (= :double (:num-kind node))
                (not (contains? comparison-ops (:name (:fn node))))))))

;; ...and one that can only answer a long?
(defn- long-node? [node]
  (or (and (= :const (:op node)) (int? (:val node)))
      (and (= :long (:num-kind node))
           (not (contains? comparison-ops (:name (:fn node)))))))

;; A record's positional constructor, inlined: the native per-arity ctor
;; (make-jrecN) applied to the descriptor (a per-site cell after warmup), no
;; extension map, and one inline slot per field — no var deref, no rest list, no
;; field vector, no class lookup. S is the record's shape from the unit's
;; record-shapes ({:fields :tags :type}); ARG-NODES / ARGS the field arguments,
;; nodes and emitted strings. Shared by (->R …) and (R. …), which construct the
;; same record.
(defn emit-record-ctor [s arg-nodes args]
  (let [tag (:type s)
        ;; A field with a primitive hint is cast on the way in, exactly as the
        ;; dispatched ctor does it (records.ss jrec-prim-coerce).
        ;; This used to disqualify the whole inline path — which meant a
        ;; coordinate record, the shape the ^double machinery exists for, always
        ;; paid the slow ctor: jolt-invoke, var-deref, rest-list, ctor call,
        ;; hashtable lookup and a field vector.
        tags (vec (get s :tags))
        ;; ...but only over an argument that is not ALREADY a flonum.
        ;; jolt-rec-dbl is a runtime guard — (number? a) and (not (flonum? a))
        ;; before exact->inexact — so wrapping it around a proven double makes
        ;; the ^double DECLARATION cost two type tests per field per
        ;; construction that the same record without the tag does not pay.
        ;; Measured: (->Vec3 i (+ i 1) 2.5) in a loop ran 2.3x SLOWER declared
        ;; ^double than undeclared, all of it here. Extra static type
        ;; information must never make the emitted code slower than its
        ;; absence; where it cannot help it has to cost nothing.
        ;; One tag per ARGUMENT (a record may declare fewer tags than the
        ;; ctor takes), so the three vectors below are the same length and
        ;; map together. Mapping rather than indexing three vectors apart is
        ;; the point: it is what makes pairing a field's tag with another
        ;; field's argument impossible to write.
        arg-tags (mapv (fn [i] (nth tags i nil)) (range (count arg-nodes)))
        ;; field-tag: what the FIELD declares. nd: the IR node being passed
        ;; into it. a: that node already emitted. Only nd can answer a
        ;; question about the value. Named field-tag, not tag, because `tag`
        ;; in this scope is the record's TYPE tag, bound above.
        coerce-arg (fn [field-tag nd a]
                     (let [[kind cast-fn] (ir/field-casts field-tag)]
                       (cond
                         cast-fn (str "(" cast-fn " " a ")")
                         (= :double kind) (if (flonum-node? nd) a (str "(jolt-rec-dbl " a ")"))
                         (= :long kind) (if (long-node? nd)
                                          a
                                          (let [t (fresh-label "_rl$")]
                                            (str "(let ((" t " " a ")) (if (fixnum? " t ") " t " (jolt->fx " t ")))")))
                         :else a)))
        cached-desc (cached-tag-desc tag)]
    (ordered-call arg-nodes args (fn [as]
                  (let [n (count as)
                        as (vec (map coerce-arg arg-tags arg-nodes as))]
                    (cond
                      (<= n 8)
                      (str "(make-jrec" n " " cached-desc " jolt-nil 0 jolt-nil"
                           (when (pos? n) (str " " (str/join " " as))) ")")
                      ;; wider: Chez allocates the width's record type inline
                      ;; (rt.ss jrec-wide/i); Gambit's wide layout is a value
                      ;; vector, which make-jrec builds from one
                      (not= :gambit (session/target))
                      (str "(jrec-wide/i " n " " cached-desc " " (str/join " " as) ")")
                      :else
                      (str "(let ((v (vector " (str/join " " as) "))) (make-jrec " cached-desc " v jolt-nil))")))))))

;; A protocol call devirtualized to one record type.
(defn emit-devirt-call [node tail? order-args]
  (note-tail-call! tail?)
  (order-args (fn [as]
                (let [r (fresh-label "_r$")
                     ;; a site whose impl has a contagion clone resolves the clone
                     ;; (fl* + exact->inexact on the :num operand) instead of the
                     ;; shared impl; otherwise the ordinary devirt-resolve. The
                     ;; non-specialized path is byte-identical (clone-sites empty
                     ;; outside a whole-program build).
                     resolver-name (if (clone-site? (:devirt-type node) (:devirt-proto node) (:devirt-method node))
                                      "devirt-resolve-fl" "devirt-resolve")
                     dv (str resolver-name " " (chez-str-lit (:devirt-type node)) " "
                             (chez-str-lit (:devirt-proto node)) " " (chez-str-lit (:devirt-method node))
                             " " r)
                     cells *cache-cells*
                     ;; cache the resolved impl in a per-site cell when inside a
                     ;; def; else resolve per call. The cell carries (epoch . fn)
                     ;; (protocols.ss devirt-cell): each call compares its epoch
                     ;; against jolt-proto-epoch and re-resolves on mismatch, so an
                     ;; extend-type after warmup invalidates this site like every
                     ;; other dispatch path, mirroring the PIC.
                     resolver (if cells
                                 (let [c (fresh-label "_dvc$")]
                                   (swap! cells conj c)
                                   (str "(if (and (pair? " c ") (fx= (car " c ") jolt-proto-epoch))"
                                        " (cdr " c ")"
                                        " (begin (set! " c " (devirt-cell " dv ")) (cdr " c ")))"))
                                 (str "(" dv ")"))]
                 (str "(let* ((" r " " (first as) ")) ("
                      resolver " " (str/join " " (cons r (rest as))) "))")))))

;; The body of a defprotocol method fn (30-macros.clj protocol-dispatch-clause):
;; (protocol-dispatchN "proto" "method" obj arg ...) with the two names as
;; literal strings. Each method fn is one such site, so giving the site the
;; per-site inline cache gives the protocol FN a cache of its own, keyed on the
;; receiver's type -- what the reference's protocol fns carry as
;; __methodImplCache. Without it every call re-interned the (proto, method) pair
;; and looked the impl up in the type's table, for every caller that was not
;; whole-program inferred (the only other place a call gets a PIC). Gated like
;; the other site caches so the seed mint stays a byte-fixpoint.
(def ^:private protocol-dispatch-arity
  {"protocol-dispatch1" 3 "protocol-dispatch2" 4 "protocol-dispatch3" 5
   "protocol-dispatch4" 6 "protocol-dispatch5" 7})

(defn protocol-shim-call? [fnode arg-nodes]
  (and *const-pool* (var-cache?)
       (= :var (:op fnode)) (= "clojure.core" (:ns fnode))
       (= (protocol-dispatch-arity (:name fnode)) (count arg-nodes))
       (let [[p m] arg-nodes]
         (and (= :const (:op p)) (string? (:val p))
              (= :const (:op m)) (string? (:val m))))))

;; A protocol call through a per-site polymorphic inline cache.
(defn emit-pic-call [node tail? order-args]
  (note-tail-call! tail?)
  (order-args (fn [as]
               (let [r (fresh-label "_r$")
                     d (fresh-label "_d$")
                     v (fresh-label "_v$")
                     cells *cache-cells*
                     proto (chez-str-lit (:proto node))
                     method (chez-str-lit (:method node))
                     apply-args (str/join " " (cons r (rest as)))]
                 ;; On-demand compilation promotes a hot protocol fn as a bare
                 ;; fn*, outside its def. It has a constant pool but no cache
                 ;; cells. Give the PIC a private binding in that pool too.
                 (if (or cells *const-pool*)
                   (let [c (if cells (fresh-label "_picv$") (hoist-const-per-site "#f"))
                         scan (pic-scan-clauses v d)]
                     (when cells (swap! cells conj c))
                     ;; hot path inlined: bind the receiver, the site's cache
                     ;; vector and the receiver's desc; then, if the epoch still
                     ;; matches, eq?-scan the cached descs and apply the hit impl
                     ;; directly — no helper call after warmup. A miss (no cached
                     ;; desc / stale epoch) has jolt-pic-add build the next cache
                     ;; and the cell is set! to it: a cache vector is shared by
                     ;; every thread calling here, so none is written in place.
                     ;; A full cache gets the impl back instead (megamorphic).
                     ;; A receiver with no desc resolves without caching.
                     (let [miss (str "(let ((_nv (jolt-pic-add " v " " d " " proto " " method " " r ")))"
                                     " (if (procedure? _nv) _nv"
                                     " (begin (set! " c " _nv) (" (unsafe-prefix) "vector-ref _nv 1))))")]
                       (if (= :gambit (session/target))
                         (str "(let* ((" r " " (first as) ")"
                              " (" v " (or " c " jolt-pic-empty))"
                              " (" d " (jrec-pic-desc " r ")))"
                              " ((if (and " d " (" (unsafe-prefix) "fx= (" (unsafe-prefix) "vector-ref " v " " pic-epoch-idx ") jolt-proto-epoch))"
                              " (or " scan " " miss ")"
                              " (if " d " " miss " (protocol-resolve " proto " " method " " r ")))"
                              " " apply-args "))")
                         ;; Chez: a record receiver reads its type's own impl
                         ;; from the descriptor's dispatch vector, at the
                         ;; method's interned id (protocols.ss
                         ;; jrdesc-vtable-ref, #1713); anything else -- an impl
                         ;; inherited through an interface or Object, a host
                         ;; value -- takes the per-site cache as before.
                         ;; A host value whose type alone decides its impl (a
                         ;; string, a number, a char, nil, a boolean, a keyword:
                         ;; none carries metadata) keys the same cache by a
                         ;; per-type symbol (rt.ss jolt-pic-host-key/i), where it
                         ;; resolved on every call -- tools.reader coerces each
                         ;; string it reads to a reader through a protocol.
                         (let [id (hoist-const (str "(intern-pm-key " proto " " method ")"))
                               f (fresh-label "_pf$")
                               k (fresh-label "_k$")
                               kscan (pic-scan-clauses v k)
                               kmiss (str "(let ((_nv (jolt-pic-add " v " " k " " proto " " method " " r ")))"
                                          " (if (procedure? _nv) _nv"
                                          " (begin (set! " c " _nv) (" (unsafe-prefix) "vector-ref _nv 1))))")]
                           (str "(let* ((" r " " (first as) ")"
                                " (" d " (jrec-pic-desc/i " r "))"
                                " (" f " (if " d " (jrdesc-vtable-ref " d " " id ") (jreify-vtable-ref/i " r " " id "))))"
                                " (if " f " (" f " " apply-args ")"
                                " (let* ((" v " (or " c " jolt-pic-empty))"
                                " (" k " (or " d " (jolt-pic-host-key/i " r "))))"
                                " ((if (and " k " (" (unsafe-prefix) "fx= (" (unsafe-prefix) "vector-ref " v " " pic-epoch-idx ") jolt-proto-epoch))"
                                " (or " kscan " " kmiss ")"
                                " (if " k " " kmiss " (protocol-resolve " proto " " method " " r ")))"
                                " " apply-args "))))")))))
                   (str "(let* ((" r " " (first as) "))"
                        " ((protocol-resolve " proto " " method " " r ") " apply-args "))"))))))

;; The backing flvector of the array A names, cast to its hint for OP ('load
;; or 'store) where it is used (array-hints.ss jolt-fl-backing).
(defn- fl-backing [a akind op]
  (str "(jolt-fl-backing " a " " (akind-lit akind) " '" op ")"))

;; (aget ^doubles a i), read inline when the index is a proven long.
(defn emit-fl-aget [node tail? arg-nodes tl ich order-args]
  (let [an (first arg-nodes)
        hv (when (= :local (:op an)) (get *array-vecs* (munge-name (:name an))))]
    (order-args
     (fn [as]
       (let [wrap? (and (:fl-float node) (not (:fl-unbox node)))
             r (if (:fl-idx-long node)
                 (str "(flvector-ref " (or hv (fl-backing (first as) (:akind node) "load")) " " (second as) ")")
                 ;; a call, sited like any other: in tail position its frame
                 ;; is gone, and a bad index faults inside the helper
                 (emit-call (and tail? (not wrap?)) "jolt-flaget" (conj (vec as) (akind-lit (:akind node))) tl ich))]
         (if wrap? (str "(make-jfloat " r ")") r))))))

;; (aset ^doubles a i v), written inline when the index is a proven long.
(defn emit-fl-aset [node tail? arg-nodes tl ich order-args]
  (let [an (first arg-nodes)
        hv (when (= :local (:op an)) (get *array-vecs* (munge-name (:name an))))
        fl? (:fl-float node)]
    (order-args
     (fn [as]
       (let [wrap? (and fl? (not (:fl-unbox node)))
             r (if (and (:fl-idx-long node) (:fl-val-double node))
                 (let [v (fresh-label "_v$")]
                   (str "(let ((" v " " (if fl? (str "(flsingle " (nth as 2) ")") (nth as 2)) ")) (flvector-set! "
                        (or hv (fl-backing (first as) (:akind node) "store"))
                        " " (second as) " " v ") " v ")"))
                 (emit-call (and tail? (not wrap?)) "jolt-flaset" (conj (vec as) (akind-lit (:akind node))) tl ich))]
         (if wrap? (str "(make-jfloat " r ")") r))))))

;; A bit op on two fixnums, with the generic op as the fallback.
(defn emit-bit-fx-call [tail? args tl ich nop]
  (let [[fxop _] (bit-fx-ops nop)
        tmps (mapv (fn [_] (fresh-label "_bx$")) args)
        binds (str/join " " (map (fn [t a] (str "(" t " " a ")")) tmps args))
        tests (str/join " " (map (fn [t] (str "(fixnum? " t ")")) tmps))
        test (if (= 1 (count tmps)) tests (str "(and " tests ")"))]
    (str "(let* (" binds ") (if " test
         " (" fxop " " (str/join " " tmps) ")"
         " " (emit-call tail? nop tmps tl ich) "))")))

;; java.lang.Character's predicates that open-code for an ASCII char on Chez
;; (rt.ss jolt-char-pred/i), by member name.
(def ^:private char-pred-intrinsics
  {"isWhitespace" "whitespace" "isDigit" "digit" "isUpperCase" "upper"
   "isLowerCase" "lower" "isLetter" "letter" "isLetterOrDigit" "letter-or-digit"})

;; A host static method call, through a per-site cache inside a pool.
;; A host static method call, through a per-site cache inside a pool. A call the
;; analyzer resolved to one overload casts its arguments first (:arg-casts,
;; interop.clj cast-call, handed in: this namespace loads before that one) and calls the overload's own member when it has one
;; (:entry on the head).
(defn emit-host-static-call [tail? fnode order-args node cast-call]
  (let [member (or (:entry fnode) (:member fnode))
        order-args (fn [f] (order-args (fn [as] (cast-call node nil as (fn [_ as] (f as))))))]
    (if (do (note-tail-call! tail?) (and *const-pool* (var-cache?)))
      (let [site (hoist-const-per-site "(host-static-site-make)")
            proc (fn [n] (str "(" (if (= :gambit (session/target)) "host-static-proc-site" "host-static-proc-site/i")
                              " " site " " (chez-str-lit (:class fnode)) " "
                              (chez-str-lit member) " " n ")"))
            intrinsic (and (not= :gambit (session/target))
                           (#{"Character" "java.lang.Character"} (:class fnode))
                           (char-pred-intrinsics member))]
        (order-args (fn [as]
                      (if (and intrinsic (= 1 (count as)))
                        (str "(jolt-char-pred/i " intrinsic " " (first as) " " (proc 1) ")")
                        (str "(" (proc (count as))
                             (if (empty? as) "" (str " " (str/join " " as))) ")")))))
      (order-args (fn [as]
                    (str "(host-static-call " (chez-str-lit (:class fnode)) " " (chez-str-lit member)
                         (if (empty? as) "" (str " " (str/join " " as))) ")"))))))

;; jolt.host/rec-type?, answered from the record type the inference proved.
(defn emit-rec-type-check [node arg-nodes order-args]
  (order-args (fn [as]
                (str "(and"
                     (str/join "" (map (fn [i]
                                         (let [shape (get (ctor-shapes) (nth (:rec-guard node) i))
                                               nf (count (:fields shape))
                                               ;; the per-arity layout's own predicate: the
                                               ;; proven branch reads with that layout's
                                               ;; accessors, and cp0 folds their type tests
                                               ;; into this one
                                               pred (if (<= 1 nf 8) (str "jrec" nf "?") "jrec?")
                                               ;; fresh binders: a fixed name would shadow
                                               ;; a user local the value expression reads
                                               d (fresh-label "_rgd$") x (fresh-label "_rgx$")]
                                           (str " (let ((" d " " (cached-tag-desc (:val (nth arg-nodes (inc (* 2 i))))) ")"
                                                " (" x " " (nth as (* 2 i)) "))"
                                                " (and " d " (" pred " " x ") (eq? (jrec-desc " x ") " d ")))")))
                                       (range (quot (count as) 2))))
                     ")"))))

;; Closed-world direct call to a SEED var — clojure.core and the other
;; namespaces the runtime image boots with. Such a var is preloaded ahead of
;; every app def and never emitted by this build, so the def binds its root
;; procedure once at load and the site applies it directly: no var-cell-deref
;; (7 ns), no jolt-invokeN (5 ns) — true? went 16 -> 4 ns.
;; jolt.host/seed-callable? applies the same closed-world rule an app def gets
;; (not ^:dynamic/^:redef, not redefined by the app) plus "root is a procedure
;; whose arity mask admits this arity", so a keyword/map/multimethod-valued var
;; and a wrong-arity call keep jolt-invoke. seed-callable? answers the callee's
;; jv$ binding name for a var the seed minted direct-linked (def-var-linked!),
;; and the site applies that top-level variable: the same one load, and a later
;; def / alter-var-root / with-redefs of the var writes through to it (rt.ss
;; var-root-set!), so the site follows a redefinition. A seed var the runtime
;; defined itself (a Scheme def-var!) has no binding to name; its root is
;; hoisted once at load, and a redefinition is invisible to that site, as under
;; the JVM's direct linking. `jolt run` never direct-links. Off while MINTING
;; the seed: the vars this arm would bind are the ones being emitted.
(defn emit-seed-callable-invoke [fnode args tail? tl ich order-args]
  (when (and (direct-link?) (not (seed-mint?)))
    (when-let [sc (seed-callable? nil (:ns fnode) (:name fnode) (count args))]
      (let [head (if (string? sc) sc (hoist-seed-root (:ns fnode) (:name fnode)))]
        (order-args (fn [as] (emit-call tail? head as tl ich)))))))

(defn record-ctor-shape [fnode n]
  (when-let [shape (get (ctor-shapes) (str (:ns fnode) "/" (:name fnode)))]
    (when (and (= (count (get shape :fields)) n) (<= n 6))
      shape)))


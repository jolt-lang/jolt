(ns jolt.passes.inline
  "Inlining + flatten-lets + scalar-replace (AOT escape analysis). These run only
  when host/inline-enabled? (user code opted into direct-linking); they
  share the alpha-rename invariant (every spliced binder is made globally fresh)
  and the `dirty` fixpoint flag. Portable Clojure (compiler-tier)."
  (:require [jolt.host :refer [inline-ir mark-spliced! guarded-inline? protocol-call-key]]
            [jolt.ir :as ir :refer [map-ir-children reduce-ir-children coerce-node distinct-const-keys?
                                    thread-bindings hoistable-let?]]
            [jolt.op-registry :as op-registry]
            [jolt.passes.facts :as facts]
            [jolt.passes.fold :refer [scalar-const? kw-callee? get-callee?]]
            [jolt.passes.transducers :as transducers]))

;; ---------------------------------------------------------------------------
;; Shared state on the current compilation unit: the fixpoint `dirty` flag the
;; run-passes loop reads/resets, an alpha-rename counter for inlined bodies, and
;; the record-ctor shapes (the SAME shapes the inference installed on the unit).
;; The unit pointer lives in jolt.op-registry (the leaf) — this namespace can't
;; require the back end (a cycle), and the state must be shared with it.
;; ---------------------------------------------------------------------------
(defn- unit [] @jolt.op-registry/current-unit-box)
(defn- mark! [] (reset! (:dirty (unit)) true))

;; Record-ctor shapes ("ns/->Name" -> {:fields (:k ..) :type tag}) from the unit's
;; installed record-shapes, so scalar-replace recognizes a (->Rec ..) call and maps
;; its positional args to declared fields — the record analogue of the inline keys a
;; map literal already carries in the IR.
(defn- rec-shapes [] (get @(:config (unit)) :record-shapes))

(defn fresh [base]
  (str base "__il" (or (jolt.host/name-frame-next! 7) (swap! (:fresh-counter (unit)) inc))))

;; ---------------------------------------------------------------------------
;; Inlining. The back end stashes {:params [..] :body ir} on the var
;; cell of each single-fixed-arity defn compiled under :inline?; here we splice
;; that body at a call site. To stay capture-safe we ALPHA-RENAME the body —
;; every param and every inner let-bound name becomes a globally fresh name —
;; then bind the fresh params to the call's args in a wrapping let (args eval
;; once, in source order). After full renaming no name in the spliced body can
;; collide with a caller local.
;; ---------------------------------------------------------------------------

;; ops an inline-eligible body may contain. The criterion is what the SPLICER
;; can handle, not purity: subst walks children through map-ir-children and
;; special-cases only :local (substitution) and :let (alpha-renames its
;; binders), so any op that binds no names is safe however it is spelled and
;; whether or not it can throw (:invoke and :throw are here already).
;;
;; :try and :def stay out — a winder and a definition, neither of which the
;; splicer has a case for, so a body containing one is rejected by body-size
;; below and never inlined or alpha-renamed.
;;
;; :fn, :loop and :recur BIND names, and subst/body-closed? below have explicit
;; cases for them (see subst's :fn and :loop arms). :recur additionally needs
;; recur-bound? — a recur that targets the inlined fn's OWN arity has no target
;; once spliced, so safe-op? alone cannot admit it.
;;
;; The literal leaves and the interop arg-only forms were missing rather than
;; refused. Measured while building a real project (grenadine) under --opt, a
;; :regex literal alone blocked 538 splice attempts and :host-new another 56 —
;; a fn was disqualified for containing #"..." Everything added here is either
;; a leaf (no child nodes at all) or carries only :args/:target, both of which
;; map-ir-children and reduce-ir-children already recurse.
(def ^:private safe-ops
  #{:const :local :var :host :the-var
    :quote :if :do :let :invoke
    :map :vector :set :throw :coerce
    ;; literal leaves, like :const
    :regex :inst :uuid :bigdec
    ;; interop: a leaf, and two arg-only call forms (:host is already above)
    :host-static :host-new :host-call
    ;; binders — see subst/body-closed?/recur-bound? below
    :fn :loop :recur})

(defn- safe-op? [op] (contains? safe-ops op))

(defn- recur-bound?
  "True if every :recur in node is enclosed by a :loop or :fn WITHIN node, so its
  target travels with it when the body is spliced.

  A :recur that is not — one sitting under :if/:do/:let straight off the body —
  targets the arity of the fn being inlined, and that arity does not exist at the
  call site. Splicing it would emit a recur with nothing to recur to. `bound?`
  starts false at the body root and turns true under a binder that provides a
  target.

  Separate from body-size because that is a context-free fold and this is not."
  [node bound?]
  (let [op (get node :op)]
    (cond
      (= op :recur) bound?
      (= op :loop) (and (reduce (fn [ok b] (and ok (recur-bound? (nth b 1) bound?)))
                                true (get node :bindings))
                        (recur-bound? (get node :body) true))
      (= op :fn) (reduce (fn [ok a] (and ok (recur-bound? (get a :body) true)))
                         true (get node :arities))
      :else (reduce-ir-children (fn [ok c] (and ok (recur-bound? c bound?))) true node))))

(def ^:private inline-budget 120)

(defn- size-up-to
  "Node count of a body whose every op passes ok?, when that is at most limit;
  limit + 1 otherwise, which fails the caller's (<= size limit) test so we never
  try to inline (or alpha-rename) such a body. A disallowed op counts as over the
  limit. The walk stops once the count passes the limit: a callee is weighed at
  every candidate call site in every inline round, and a big one used to be
  walked whole each time to learn it was more than 120 nodes."
  [node ok? limit]
  (let [n (volatile! 0)
        over (inc limit)
        walk (fn walk [_ c]
               (when (<= @n limit)
                 (if (ok? (get c :op))
                   (do (vswap! n inc) (reduce-ir-children walk nil c))
                   (vreset! n over)))
               nil)]
    (walk nil node)
    (min @n over)))

(defn- body-size
  "Node count of an inline-eligible body over safe-ops, or more than
  inline-budget when it is not one or is bigger (size-up-to)."
  [node]
  (size-up-to node safe-op? inline-budget))

;; Growth budget per top-level form. The per-site check above bounds one splice;
;; nothing bounded how many a form takes, so a mid-size callee at many sites grew
;; the form by its size at every one of them — clojure.test's `is` spliced
;; do-report twice per assertion, a 41-line deftest emitted 69KB of Scheme, and on
;; a test-heavy app inlining was half the build (#1059). run-passes opens a budget
;; for each form; a splice is charged its NET growth (the body minus the call it
;; replaces), so a callee no bigger than its call is free at any number of sites,
;; and once a form has grown by the budget its remaining calls stay calls. The
;; budget is a flat node count, not a multiple of the form: a big form is the one
;; least likely to be hot and the one where a multiple buys the most bytes (the
;; deftest above is ~1500 nodes before inlining and ~20 bytes of Scheme per node).
;; JOLT_INLINE_GROWTH=<nodes> at build time overrides it.
;;
;; An atom rather than a binding: inlining only runs in a closed-world build,
;; which compiles one form at a time on one thread. nil = no budget open (a
;; caller outside run-passes), which splices as before.
(defn- digits->long [s]
  (when (and (string? s) (pos? (count s)))
    (loop [i 0 n 0]
      (if (< i (count s))
        (let [d (- (int (nth s i)) 48)]
          (when (and (>= d 0) (<= d 9)) (recur (inc i) (+ (* n 10) d))))
        n))))
(def ^:private growth-default 400)
(def ^:private growth-left (atom nil))

(defn begin-growth-budget!
  "Open the code-growth budget for one top-level form."
  [_node]
  (reset! growth-left (or (digits->long (jolt.host/getenv "JOLT_INLINE_GROWTH"))
                          growth-default)))

(defn end-growth-budget! [] (reset! growth-left nil))

(defn- growth-from [size args]
  ;; a call is the invoke node, its fn node and one node per arg
  (max 0 (- size (+ 2 (count args)))))

(defn- growth-of [body args] (growth-from (body-size body) args))

(defn- growth-fits? [g]
  (let [left @growth-left] (or (nil? left) (<= g left))))

(defn- charge-growth! [g]
  (when @growth-left (swap! growth-left - g)))

(defn- spliced-captures
  "What a fn literal's captures become in a SPLICED copy, one entry per name in
  its registered :free-names and in that order — a vector the back end emits
  alongside the (unchanged) source form.

  A capture is either still a live variable, under whatever name the splice
  renamed it to, or gone: a constant argument copy-propagated into the body
  leaves the closure with nothing to capture, and the value has to travel as
  data instead. So an entry is a NAME STRING (recover this one from the live
  closure through the inspector) or a one-element vector holding the VALUE.

  nil when some capture is neither — the caller then drops the registration, the
  copy is unregistered, and the image refuses it rather than rebuilding from
  names that no longer mean anything. env only ever maps to a :local or a
  :const, so that is a guard against a future substitution shape, not a case
  reached today."
  [frees env]
  (reduce (fn [acc nm]
            (if (nil? acc)
              nil
              (let [r (get env nm)]
                (cond
                  ;; not substituted at all: same name, same capture
                  (nil? r) (conj acc nm)
                  (= :local (get r :op)) (conj acc (get r :name))
                  (= :const (get r :op)) (conj acc [(get r :val)])
                  :else nil))))
          []
          frees))

(declare subst)

(defn- subst-local [node env]
  (let [r (get env (get node :name))]
    ;; carry the param's ^:struct hint onto a let-bound fresh
    ;; local, so lookups inside the inlined body keep the bare
    ;; (no-guard) path. The param hint asserts the
    ;; arg is a struct; inlining doesn't change that contract.
    (if r
      (let [r (if (and (= :local (get r :op)) (get node :hint) (not (get r :hint)))
                (assoc r :hint (get node :hint))
                r)
            ;; a renamed read of a ^double/^long let/loop local is still
            ;; one (jolt.passes.numeric dcast-use?)
            r (if (and (get node :dcast) (= :local (get r :op))) (assoc r :dcast (get node :dcast)) r)]
        ;; a second splice keeps what the first one marked
        (if (and (get node :boxed-param) (or (= :local (get r :op)) (= :const (get r :op))))
          (assoc r :boxed-param true)
          r))
      node)))

;; :let alpha-renames each binder to a fresh name, threading the extended
;; env left-to-right — sequential scope the uniform combinator can't model,
;; so it stays explicit. :loop binds exactly like :let and its :recur travels
;; with it, so it gets the same sequential alpha-rename. A letfn renames every
;; binder before its first init (jolt.ir/thread-bindings): a sibling that shared
;; a param's name was otherwise substituted with that param's argument.
(defn- subst-bindings [node env cns]
  (let [res (thread-bindings node env fresh
                             (fn [e nm f _] (assoc e nm {:op :local :name f}))
                             (fn [e init] [(subst init e cns) nil]))]
    (assoc node :bindings (nth res 1) :body (subst (get node :body) (nth res 0) cns))))

(defn- renamed [e nm] (get (get e nm) :name))

(defn- subst-arity
  "One arity of a spliced fn literal: its params (and :rest) alpha-renamed in
  order, its body substituted under them."
  [a env cns]
  (let [names (if (get a :rest)
                (conj (vec (get a :params)) (get a :rest))
                (vec (get a :params)))
        e (reduce (fn [e nm] (assoc e nm {:op :local :name (fresh nm)}))
                  env names)
        ;; :phints/:nhints/:ahints are vectors of [param value]
        ;; keyed BY PARAM NAME; rekey them or the numeric and
        ;; record-type passes look up names that no longer exist.
        rekey (fn [k]
                (when-let [hs (get a k)]
                  (mapv (fn [pr] [(renamed e (nth pr 0)) (nth pr 1)]) hs)))
        a (assoc a
                 :params (mapv (fn [nm] (renamed e nm)) (get a :params))
                 :body (subst (get a :body) e cns))
        a (if (get a :rest) (assoc a :rest (renamed e (get a :rest))) a)
        a (reduce (fn [a k] (if-let [v (rekey k)] (assoc a k v) a))
                  a [:phints :nhints :ahints])]
    a))

;; :src-form and :free-names are what the image rebuilds a travelling
;; closure from (analyzer analyze-fn, backend emit-fn/fnsrc-flush,
;; state-image image-eval-fnsrc): compile (fn* [free-names…] src-form)
;; in the defining ns and apply it to the values recovered from the
;; live closure by those same names.
;;
;; The SOURCE survives a splice untouched — a copy computes what the
;; callee's text says, that is the whole point. What does not survive
;; is the assumption that a free name is also the live variable's
;; name: the splice renamed the callee's binders and may have
;; substituted a caller local or a constant. So the registration
;; carries the source names AND, separately, what each one became
;; (spliced-captures) — the wrapper is still built from the source
;; names, and only the value lookup follows the copy.
;;
;; :src-ns for the same reason: the form is the callee's text and
;; resolves in the callee's namespace, which is not the one this copy
;; is being emitted into.
;;
;; Composes: a copy already spliced once carries :live-names, and
;; those — not the source names — are what this substitution renames
;; again. A constant entry has no name to look up and passes through.
(defn- respliced-registration
  "node's image registration after a splice; outer is the env outside the fn
  literal, which its free names resolve through."
  [node outer cns]
  (let [caps (when (get node :src-form)
               (spliced-captures (or (get node :live-names) (get node :free-names))
                                 outer))]
    (cond
      (nil? (get node :src-form)) node
      ;; a capture the splice turned into something neither recoverable nor
      ;; constant: drop the registration rather than rebuild from a name that
      ;; no longer means anything. A name the inspector cannot report binds
      ;; jolt-nil, so that would surface as a wrong value long after the
      ;; restore; unregistered refuses at dump instead.
      (nil? caps) (dissoc node :src-form :free-names :live-names :src-ns)
      :else (assoc node :live-names caps :src-ns (or (get node :src-ns) cns)))))

;; :fn — each arity's params (and :rest) bind within that arity, and a
;; named fn binds its own name across all of them. All are alpha-renamed,
;; for the reason the :let arm is: a param that merely SHADOWED the name in
;; env would still let the substituted argument be captured. (defn callee
;; [a] (map (fn [y] (+ a y)) xs)) inlined at (let [y 10] (callee y)) puts
;; the caller's `y` inside a fn that binds `y`, and shadowing alone turns
;; (+ a y) into (+ y y).
;;
;; A named inner fn is renamed too, and its emitted procedure — hence its
;; backtrace frame — is then `foo__ilN` rather than `foo`. That is the
;; cosmetic price of the same hygiene; an anonymous fn (the common case)
;; has no name to change.
(defn- subst-fn [node env cns]
  (let [;; the env OUTSIDE this literal — what its free names resolve
        ;; through. Captured before the self-name shadows anything.
        outer env
        self (get node :name)
        env (if self (assoc env self {:op :local :name (fresh self)}) env)
        arities (mapv (fn [a] (subst-arity a env cns)) (get node :arities))
        node (assoc node :arities arities)
        node (if self (assoc node :name (renamed env self)) node)]
    (respliced-registration node outer cns)))

(defn- subst
  "Substitute locals in node per env (a map name -> replacement IR node), and
  alpha-rename every inner :let binder to a globally fresh name (so the spliced
  body shares no name with the caller). env seeds the params: a trivial arg
  (local/const) maps a param straight to the arg node (copy propagation — this
  is what lets scalar-replace see a map-literal arg through the call boundary);
  a non-trivial arg maps the param to a fresh :local that a wrapping let binds.

  cns is the namespace the body was WRITTEN in — the callee's, not the call
  site's. Threaded rather than read off the node because only a fn literal needs
  it, and it needs it for the image registration (see subst-fn)."
  [node env cns]
  (let [op (get node :op)]
    (cond
      (= op :local) (subst-local node env)
      (= op :let) (subst-bindings node env cns)
      (= op :loop) (subst-bindings node env cns)
      (= op :fn) (subst-fn node env cns)
      ;; every other op substitutes env uniformly into its children.
      :else (map-ir-children (fn [c] (subst c env cns)) node))))

(defn- stamp-inline
  "Record, on every node of a callee body, the logical frames a backtrace should
  report for it — the inline equivalent of a DWARF inline record.

  :inline-chain is a vector of [callee-fqn call-line] pairs, INNERMOST FIRST.
  Each entry says \"the code here belongs to callee-fqn, which was called at
  call-line of the next frame out\"; the last entry's call-line is a line in the
  physical fn the whole thing ended up inside. Reading it back: the node's own
  line locates the first entry's fn, entry i's call-line locates entry i+1's, and
  the final call-line locates the physical fn (source-registry jolt-site-frame*).

  APPENDS rather than overwrites, which is what makes nesting work. inline-node
  runs bottom-up, so when C is spliced into P the body already carries whatever
  chain an earlier splice into C left; appending [C at] puts P's view outside it.
  deep-boom spliced into mid-boom spliced into -main ends up
  [[deep-boom 70] [mid-boom 31]], and reports three frames.

  `outer` is the chain the CALL SITE already carried, and it goes on the end of
  every stamped node. Without it a splice into an already-spliced region loses
  everything above the region: mid-boom is spliced into -main, the fixpoint then
  splices deep-boom into that copy, and deep-boom's nodes would claim
  [[deep-boom 70]] alone — naming -main at a line in another file.

  Applied to the callee body BEFORE subst, never after: subst replaces params
  with CALLER expressions, and those did not come from the callee — stamping the
  result would attribute the caller's own code to it."
  [node fqn at outer]
  (let [n (if at
            (assoc node :inline-chain
                   (into (conj (or (get node :inline-chain) []) [fqn at]) outer))
            node)]
    ;; STOP at a nested :fn. The chain describes the frames between a node and the
    ;; physical fn it ends up inside, and a nested fn is emitted as its own lambda
    ;; — it HAS a physical frame, so nothing separates its body from it. Stamping
    ;; through the boundary made the reporter expand that frame as though it were
    ;; spliced code and print the callee twice:
    ;;
    ;;   app.core/helper (core.clj:6)   <- spurious, from the inner fn's own frame
    ;;   named-step__il1
    ;;   app.core/helper (core.clj:7)
    ;;   app.core/-main  (core.clj:10)
    ;;
    ;; The :fn NODE itself still takes the stamp — building the closure is the
    ;; callee's code, and that expression really does sit in the caller's frame.
    ;; Only its arity bodies are excluded, which is exactly what map-ir-children
    ;; recurses into for a :fn (jolt-pzos).
    (if (= :fn (get node :op))
      n
      (map-ir-children (fn [c] (stamp-inline c fqn at outer)) n))))

(defn- trivial-arg? [n]
  ;; safe to substitute directly (immutable, free to duplicate): a local read or
  ;; a constant. Everything else is let-bound so it evaluates exactly once.
  (let [op (get n :op)] (or (= op :local) (= op :const))))

(defn- body-closed?
  "True if every :local in node is bound — by a param (in the initial scope set)
  or by an enclosing :let within the body. A self-recursive fn fails this: the
  analyzer binds the fn's own name as a local, so its body has a FREE local (the
  self-reference) that would dangle once the body is spliced elsewhere."
  [node scope]
  (let [op (get node :op)]
    (cond
      (= op :local) (contains? scope (get node :name))
      ;; :let and :loop thread scope through their bindings (in sequence, or all
      ;; at once for a letfn), so they can't go through the uniform fold.
      (or (= op :let) (= op :loop))
      (let [res (thread-bindings node scope identity
                                 (fn [sc nm _ _] (conj sc nm))
                                 (fn [sc init] [init (body-closed? init sc)]))]
        (and (every? true? (nth res 2)) (body-closed? (get node :body) (nth res 0))))
      ;; :fn — each arity's params and :rest bind only within that arity; a named
      ;; fn's own name binds across all of them (the analyzer makes the
      ;; self-reference a :local). Anything else its body reads has to be in the
      ;; enclosing scope, or the copy would dangle at the call site.
      (= op :fn)
      (let [sc (if (get node :name) (conj scope (get node :name)) scope)]
        (reduce (fn [ok a]
                  (and ok
                       (body-closed? (get a :body)
                                     (let [s (reduce conj sc (get a :params))]
                                       (if (get a :rest) (conj s (get a :rest)) s)))))
                true
                (get node :arities)))
      ;; leaves (:const/:var/:host/:the-var/:quote) fold to true; the rest AND
      ;; their children. Unsafe ops never reach here (body-size rejects them).
      (safe-op? op) (reduce-ir-children (fn [ok c] (and ok (body-closed? c scope))) true node)
      :else false)))

(defn direct-call-edges
  "The [ns name] of every direct callee in body — each :invoke whose :fn is a
  :var. These are the only edges the splicer can follow (a var passed as a VALUE
  is referenced, never spliced), so they are exactly the graph
  splice-cycle-member? walks. Computed once at stash time (jolt.passes/stash-of)
  and stored on the stash as :calls."
  [node]
  (let [f (get node :fn)
        acc (if (and (= :invoke (get node :op)) (= :var (get f :op)))
              [[(get f :ns) (get f :name)]]
              [])]
    (reduce-ir-children (fn [a c] (into a (direct-call-edges c))) acc node)))

(defn- stash-calls [ctx nsn nm]
  (let [s (inline-ir ctx nsn nm)]
    (if s (get s :calls) [])))

(defn- splice-cycle-member?
  "True when the callee can reach itself through the stash graph — a self- or
  mutually-recursive cluster every edge of which is spliceable. Inlining such a
  fn cannot converge: the spliced body re-exposes a call into the cycle, so each
  inline-fixpoint round pastes one more layer and the body grows by the cycle's
  branching factor per round until the round cap. Ruuter's 4-way matcher cycle
  unrolled to 4^5 residual calls — a 3.4MB match-trie and +73MiB idle RSS
  (jolt-682). A cycle member is never an inline candidate; its calls stay real,
  exactly as they compile without --opt. Only MEMBERSHIP disqualifies: a fn that
  merely calls INTO a cycle splices one bounded copy, because the cycle members
  inside that copy are refused here.

  Recomputed per splice attempt, no memo: stashes stream in as forms compile —
  from parallel namespace loads too — and a cached 'acyclic' goes stale the
  moment a later stash closes the loop."
  [ctx nsn nm]
  (let [start [nsn nm]]
    (loop [work (seq (stash-calls ctx nsn nm)) seen #{}]
      (if work
        (let [e (first work)]
          (cond
            (= e start) true
            (contains? seen e) (recur (next work) seen)
            :else (recur (seq (concat (stash-calls ctx (nth e 0) (nth e 1))
                                      (next work)))
                         (conj seen e))))
        false))))

(defn- splice-size
  "The node count of a stashed body some call site could take, else nil: it is in
  budget, closed over its params, and holds no recur targeting the callee's own
  arity, which has no target once the body leaves it."
  [stash]
  (let [body (get stash :body)
        size (body-size body)]
    (when (and (<= size inline-budget)
               (body-closed? body (reduce conj #{} (get stash :params)))
               (recur-bound? body false))
      size)))

(defn- spliceable?
  "Can the stashed body of callee f splice at a call with these args?"
  [stash f args ctx]
  (and (= (count (get stash :params)) (count args))
       (let [size (splice-size stash)]
         (and size (growth-fits? (growth-from size args))))
       ;; cheapest checks first; the graph walk only runs on a
       ;; stash that would otherwise splice.
       (not (splice-cycle-member? ctx (get f :ns) (get f :name)))))

(defn splice-view
  "All a call to NSN/NM can learn from the callee's stash: the stash, or nil when
  there is none or no call can splice it. `jolt build` keys a cached emission on
  this (host/chez/emit-cache.ss)."
  [ctx nsn nm]
  (let [stash (inline-ir ctx nsn nm)]
    (when (and stash (splice-size stash) (not (splice-cycle-member? ctx nsn nm)))
      stash)))

(defn- builds-closure? [node]
  (or (= :fn (get node :op))
      (reduce-ir-children (fn [acc c] (or acc (builds-closure? c))) false node)))

(defn guarded-candidate?
  "Is this top-level single-arity defn one a guarded splice could take? The
  open-world spine stashes only these (jolt.passes prepare-node): small, and
  building no closure. A closure's captures are what lets a macro embed it as
  a value and the compiler rebuild it as code; spliced, a capture of a param
  can fold to the argument's constant and leave nothing to read back."
  [node]
  (let [a (first (get (get node :init) :arities))]
    (and a
         (<= (body-size (get a :body)) inline-budget)
         (not (builds-closure? (get a :body))))))

(defn- param-hint-map
  "[param value] hint pairs as a param name -> value map."
  [pairs]
  (reduce (fn [m pr] (assoc m (nth pr 0) (nth pr 1))) {} pairs))

;; trivial args (local/const) substitute straight in (copy
;; propagation); the rest get a fresh local bound once in a
;; wrapping let, so they evaluate exactly once in source order.
;; A ^double/^long param always binds (no copy-prop) so its
;; entry coercion runs — preserving the called fn's semantics.
;; An array-hinted one binds the same way: its coerce emits
;; nothing, but it is what types the local for aget/aset.
;; A ^Record param is a DECLARATION, not an inferred fact: it
;; types the param whether or not the caller's argument type
;; could be inferred (types.clj seeds an arity from :phints for
;; exactly the open-world case). A spliced body has no arity to
;; carry it, so the declared type rides on the substituted
;; :local instead — every reference to the param is one of these
;; nodes, so it reaches nested fns and let bodies alike, and it
;; survives flatten-lets and scalar-replace rearranging the
;; bindings around it. Dropping it made a spliced (:x p) fall
;; back to jolt-get where the callee's own body bare-indexed.
(defn- bind-args
  "Map each param to what the spliced body reads for it. Returns [env binds]:
  env for subst, binds for the wrapping let (in source order)."
  [stash args]
  (let [params (get stash :params)
        n (count params)
        ;; param name -> declared ^double/^long or array kind; both
        ;; bind under a :coerce of that kind
        nh (param-hint-map (concat (get stash :nhints) (get stash :ahints)))
        ;; declared ^Record param hints, param name -> ctor-key
        ph (param-hint-map (get stash :phints))
        rec-hint (fn [nd p]
                   (let [ck (get ph p)]
                     ;; only a :local carries it — a constant argument
                     ;; is not a record whatever the callee declared
                     (if (and ck (= :local (get nd :op)))
                       (assoc nd :rec-hint ck)
                       nd)))
        ;; An untyped param is boxed at the JVM's call, whatever the
        ;; caller proves about its argument; the mark rides on the
        ;; substituted node, as rec-hint's does, for a cast on it
        ;; (jolt.passes.numeric boxed-operand?). A param the
        ;; whole-program seeds typed is untyped in the source.
        seeded (or (get stash :wp-seeded) #{})
        boxed (fn [nd] (assoc nd :boxed-param true))]
    (loop [i 0 env {} binds []]
      (if (< i n)
        (let [p (nth params i) a (nth args i) k (get nh p)]
          (cond
            k (let [f (fresh p) l {:op :local :name f}]
                (recur (inc i) (assoc env p (if (contains? seeded p) (boxed l) l))
                       (conj binds [f (coerce-node k a)])))
            ;; the param is a plain local in the callee: a ^double
            ;; local passed in is not cast at the callee's arithmetic
            (trivial-arg? a) (recur (inc i) (assoc env p (boxed (rec-hint (dissoc a :dcast) p))) binds)
            :else (let [f (fresh p)]
                    (recur (inc i)
                           (assoc env p (boxed (rec-hint {:op :local :name f} p)))
                           (conj binds [f a])))))
        [env binds]))))

;; A fn that declares no primitive return answers an Object on the JVM, whatever its
;; body computes, so (/ (f 1) 0) raises where f answers 1.0. The mark is an untyped
;; param's (bind-args), and goes on the nodes the body can answer with: a fold may
;; take the let or the branch around one away.
(defn- boxed-answer [node]
  (case (get node :op)
    :let (update node :body boxed-answer)
    :do (update node :ret boxed-answer)
    :if (assoc node :then (boxed-answer (get node :then)) :else (boxed-answer (get node :else)))
    (assoc node :boxed-param true)))

(defn- splice-parts
  "Splice callee f's stashed body at the :invoke node: [body binds env], the
  alpha-renamed body, the let bindings of the args that cannot be
  copy-propagated (in source order), and the param -> substituted node env."
  [node ctx f stash]
  (let [body (get stash :body)
        ret (get stash :ret)
        args (get node :args)
        res (bind-args stash args)
        env (nth res 0)
        binds (nth res 1)
        ;; stamp before substituting — see stamp-inline
        rbody0 (subst (stamp-inline body
                                    (str (get f :ns) "/" (get f :name))
                                    (let [p (get node :pos)]
                                      (when (map? p) (get p :line)))
                                    (get node :inline-chain))
                      env
                      (get f :ns))
        ;; preserve the fn's ^double/^long return coercion -- as a
        ;; RETURN coercion, which for ^long truncates a bignum to its
        ;; low 64 bits and saturates a flonum where a param's raises
        ;; (emit-arity-clause, jolt->fx-ret).
        rbody (if ret (assoc (coerce-node ret rbody0) :return? true) (boxed-answer rbody0))]
    (mark!)
    (charge-growth! (growth-of body args))
    ;; Tell the host this callee's body was actually copied somewhere.
    ;; The tree-shake graph roots the set: with every call site spliced
    ;; there is no reference left to the callee's def, so the shake
    ;; would drop it — along with the (jolt-register-source! …) its
    ;; record carries, which is what names an inlined frame in a
    ;; backtrace (jolt-o13s). Recorded at the SPLICE, so a stashed fn
    ;; nobody spliced still shakes away.
    (mark-spliced! ctx (get f :ns) (get f :name))
    [rbody binds env]))

(defn- splice-call
  "The spliced body under a let binding the args that cannot be copy-propagated."
  [node ctx f stash]
  (let [parts (splice-parts node ctx f stash)
        rbody (nth parts 0)
        binds (nth parts 1)]
    (if (= 0 (count binds))
      rbody
      {:op :let :bindings binds :body rbody})))

;; The open-world splice (jolt.host/guarded-inline?): the arguments bind once,
;; as splice-call binds them, then
;;
;;   (if <the var still holds the fn this body was compiled into>
;;       <spliced body>
;;       (f args...))
;;
;; The test is an :inline-guard leaf the back end emits as an eq? of the var's
;; current fn against the root its def stamped with the stash's token, read as
;; the caller loads (backend_scheme/hoist.clj hoist-inline-guard). A redefined,
;; rebound or with-redefs'd var fails it and takes the call. The fallback call
;; is marked :no-inline so the fixpoint never splices it again.
(defn- guarded-splice [node ctx f stash]
  (let [;; a ^double/^long or array-hinted param binds its argument already
        ;; coerced, which the fallback call must not see: a redefinition gets
        ;; the argument as passed. With such a param every non-trivial argument
        ;; is bound raw first, in source order, so both arms read the same
        ;; once-evaluated values and only the body sees the coercion.
        hinted? (seq (concat (get stash :nhints) (get stash :ahints)))
        raw (when hinted?
              (mapv (fn [a] (if (trivial-arg? a) [nil a] (let [r (fresh "arg")] [r a])))
                    (get node :args)))
        node (if raw
               (assoc node :args (mapv (fn [[r a]] (if r {:op :local :name r} a)) raw))
               node)
        parts (splice-parts node ctx f stash)
        body (nth parts 0)
        env (nth parts 2)
        ;; the var's fn is read FIRST, before any argument, as a call reads it
        ;; (an argument may redefine the var); the test and the fallback both
        ;; use that read. The argument bindings follow, so the fallback call
        ;; gets the same once-evaluated values the body does.
        fv (fresh "fn")
        fl {:op :local :name fv}
        binds (into (into [[fv (assoc f :fn-read true)]] (filter first) raw) (nth parts 1))
        bound (reduce (fn [m b] (assoc m (nth b 0) true)) {} binds)
        ;; the fallback calls through the local, not the var, so it carries
        ;; the var's declared ^double/^long return (:num-ret) itself: without
        ;; it the call typed :any, the :if joined the spliced body's :double
        ;; with :any, and (/ (f 1) 0) took the throwing generic division where
        ;; the unspliced call answered ##Inf (jolt-77). The numeric pass
        ;; guards it exactly as it guards the var call (:num-ret-guard).
        call (assoc node
                    :no-inline true
                    :fn (cond-> fl
                          (get f :num-ret) (assoc :num-ret (get f :num-ret))
                          (get f :jvm-long-ret) (assoc :jvm-long-ret true))
                    :args (if raw
                            (get node :args)
                            (mapv (fn [p a]
                                    (let [e (get env p)]
                                      (if (and (= :local (get e :op)) (get bound (get e :name)))
                                        {:op :local :name (get e :name)}
                                        a)))
                                  (get stash :params) (get node :args))))
        test {:op :inline-guard :fn fl :ns (get f :ns) :name (get f :name) :token (get stash :token)}]
    {:op :let :bindings binds :body {:op :if :test test :then body :else call}}))

;; A var whose every arglist is tagged ^long (:jvm-long-ret) is a primitive long
;; call on the JVM whatever its body looks like, and that picks quot/rem's "/ by
;; zero" message (numeric.clj jvm-long-expr?). The splice that replaces the call
;; keeps the claim, or the message changed with whether the callee was inlined.
(defn- long-splice [f spliced]
  (if (get f :jvm-long-ret) (assoc spliced :jvm-long-splice true) spliced))

(defn- try-inline
  "node is an :invoke whose children are already inlined. If its :fn is a var
  with a stashed, in-budget, arity-matching inline body, return the spliced
  let; else node. In the open world (jolt.host/guarded-inline?) the splice is
  guarded, and only a stash that carries a token can take one."
  [node ctx]
  (let [f (get node :fn)
        ;; the stash first: most call sites have none, and it is one table
        ;; read where the protocol question takes a lock
        stash (when (and (= :var (get f :op)) (not (get node :no-inline)))
                (let [st (inline-ir ctx (get f :ns) (get f :name))]
                  ;; a protocol method's var holds defprotocol's generic
                  ;; dispatcher, a plain one-arity fn; the back end calls it
                  ;; through the receiver's dispatch vector, which its spliced
                  ;; body (a by-name lookup) would replace
                  (when (and st (not (protocol-call-key ctx (get f :ns) (get f :name) (count (get node :args)))))
                    st)))]
    (cond
      (not (and stash (spliceable? stash f (get node :args) ctx))) node
      (guarded-inline? ctx) (if (get stash :token)
                              (long-splice f (guarded-splice node ctx f stash))
                              node)
      :else (long-splice f (splice-call node ctx f stash)))))

(defn inline-node
  "Bottom-up: inline children first, then attempt to inline this node."
  [node ctx]
  (if (= :invoke (get node :op))
    (let [node (if (transducers/filter-map-operands node)
                 (assoc node :vector-filter-map true)
                 node)]
      (try-inline (map-ir-children (fn [c] (inline-node c ctx)) node) ctx))
    (map-ir-children (fn [c] (inline-node c ctx)) node)))

;; ---------------------------------------------------------------------------
;; flatten-lets: (let [a (let [b X] Y) ..] body) -> (let [b X a Y ..] body).
;; Exposes map-returning inits wrapped by inlining. An initializer can also
;; come from source or from a substituted field, so its binders may shadow
;; names in the suffix: a binder read later in the suffix blocks the hoist.
;; A :letrec init (a letfn) stays put: its fns close over each other, and
;; hoisted into the enclosing let* the first one's closure read its sibling
;; before it was bound (#1808).
;; ---------------------------------------------------------------------------

(defn- first-nested-let-index [binds]
  (let [n (count binds)]
    (loop [i 0]
      (when (< i n)
        (if (hoistable-let? (nth (nth binds i) 1))
          i
          (recur (inc i)))))))

(defn- record-local-reads [reads node pos]
  (let [note (fn [m nm] (if (contains? m nm) m (assoc m nm pos)))]
    (if (= :local (:op node))
      (note reads (:name node))
      (reduce-ir-children (fn [m child] (record-local-reads m child pos))
                          (if (= :fn (:op node)) (reduce note reads (ir/site-names node)) reads)
                          node))))

(defn- last-local-reads [binds body first-nested]
  (let [n (count binds)]
    (loop [j (dec n) reads (record-local-reads {} body n)]
      (if (> j first-nested)
        (recur (dec j) (record-local-reads reads (nth (nth binds j) 1) j))
        reads))))

(defn- flatten-let-bindings [binds body]
  (if-let [first-nested (first-nested-let-index binds)]
    (let [last-read (last-local-reads binds body first-nested)
          n (count binds)]
      ;; binds itself when nothing hoists, so an unchanged let stays the same node
      (loop [i 0 out [] hoisted? false]
        (if (< i n)
          (let [b (nth binds i)
                init (nth b 1)]
            (if (and (hoistable-let? init)
                     (not-any? (fn [[nm _]] (> (get last-read nm -1) i)) (:bindings init)))
              (do (mark!)
                  (recur (inc i) (conj (into out (:bindings init)) [(nth b 0) (:body init)]) true))
              (recur (inc i) (conj out b) hoisted?)))
          (if hoisted? out binds))))
    binds))

(defn flatten-lets [node]
  (let [n (map-ir-children flatten-lets node)]
    (if (and (= :let (:op n)) (not (:letrec n)))
      (assoc n :bindings (flatten-let-bindings (:bindings n) (:body n)))
      n)))

;; ---------------------------------------------------------------------------
;; scalar-replace (AOT escape analysis). A map allocation whose ONLY use is
;; constant-keyword lookup is dead weight: replace each (:k m) with the literal
;; value at :k and drop the allocation. Two forms:
;;   (a) direct:    (:k {:k a ..})            -> a
;;   (b) let-bound: (let [m {:k a ..}] .. (:k m) ..) -> .. a ..   (m non-escaping)
;; Both require the values to be pure, since we move them; one that may throw is
;; bound first, never dropped.
;; ---------------------------------------------------------------------------

;; Pure = no side effects AND total (never throws), so a fold may duplicate or
;; discard the call. / quot rem mod throw on a zero divisor; even?/odd? throw on
;; a non-integer — admitting them let scalar-replace drop (:b (/ 1 0)) and swallow
;; the ArithmeticException. Add nothing here that can throw on a legal input.
(def ^:private pure-fns op-registry/pure-ops)

;; A call at an arity its callee lacks throws ArityException, so it is neither
;; pure nor total however pure the callee: dropping (:k m x y) would swallow the
;; throw (#1162). A keyword invokes at one or two args; a registry op at what its
;; :arity admits (stricter than Clojure for some, e.g. (= x) — which only costs a
;; fold). A callee with no recorded arity keeps the old answer.
(defn- invoke-arity-ok? [node]
  (let [f (get node :fn)
        n (count (get node :args))]
    (cond
      (kw-callee? f) (<= 1 n 2)
      (contains? #{:var :host} (get f :op))
      (let [ok (op-registry/op-arity (get f :name))]
        (or (nil? ok) (boolean (ok n))))
      :else true)))

(defn- pure-fn? [f]
  (let [op (get f :op)]
    (cond
      (kw-callee? f) true
      (= op :var) (and (= "clojure.core" (get f :ns)) (contains? pure-fns (get f :name)))
      (= op :host) (contains? pure-fns (get f :name))
      :else false)))

;; forward ref: a record ctor (allocating an immutable struct from its args) is
;; side-effect-free, so pure? treats (->Rec pure-args..) as pure — which lets a
;; nested record (a Ray holding a Vec3) fold bottom-up.
(declare ctor-shape ctor-casts-held?)

(defn- pure?
  "Conservative: true only for expressions with no side effects that are safe to
  duplicate or discard. A var/host ref is a pure read; an invoke is pure for a
  known-pure fn (arithmetic, comparison, keyword lookup, get) or a record
  constructor (an immutable struct alloc) whose args are themselves pure."
  [node]
  (let [op (get node :op)]
    (cond
      ;; :invoke is pure only for a known-pure fn / record ctor, and only its ARGS
      ;; are folded (not the :fn position) — so it can't go through the uniform fold.
      (= op :invoke) (and (or (pure-fn? (get node :fn)) (ctor-shape node))
                          (invoke-arity-ok? node)
                          (every? pure? (get node :args)))
      ;; leaves (:const/:local/:var/:host/:the-var/:quote) fold to true; :if/:do/
      ;; :let/:vector/:set/:map AND their children's purity. :throw is safe-op? (an
      ;; inline body may contain one — splicing preserves it) but is NOT pure: it
      ;; must not be duplicated, relocated across effects, or reach total?.
      (= op :throw) false
      (safe-op? op) (reduce-ir-children (fn [ok c] (and ok (pure? c))) true node)
      :else false)))

;; A pure fn is safe to DUPLICATE / RELOCATE (it throws at the new site, same as the
;; old), but DISCARDING one that throws would swallow the exception. total-fns is the
;; subset of pure-fns that never throws on any input, so it is also safe to discard.
;; The numeric ops in pure-fns throw on non-numeric args; scalar-replace runs before
;; type inference, so their operand types aren't known here — they stay pure (for
;; relocation) but are not total (for a drop).
(def ^:private total-fns
  #{"=" "not=" "nil?" "some?" "not" "get"})

(defn- total-fn? [f]
  (let [op (get f :op)]
    (cond
      (kw-callee? f) true
      (= op :var) (and (= "clojure.core" (get f :ns)) (contains? total-fns (get f :name)))
      (= op :host) (contains? total-fns (get f :name))
      :else false)))

(defn- distinct-scalar-keys? [ks]
  (and (every? scalar-const? ks) (distinct-const-keys? ks)))

(defn- total?
  "Stronger than pure?: no side effects AND never throws, so the expression is safe
  to DISCARD entirely (a merely-pure expression that throws would swallow the
  exception if dropped). A record ctor is total when its args are and no field
  casts what it is given; a cast throws on a value it can't take."
  [node]
  (let [op (get node :op)]
    (cond
      ;; :throw always throws — discarding it swallows the exception.
      (contains? #{:throw :coerce} op) false
      (= op :invoke) (and (or (total-fn? (get node :fn)) (ctor-casts-held? node))
                          (invoke-arity-ok? node)
                          (every? total? (get node :args)))
      (safe-op? op) (and (case op
                          :map (distinct-scalar-keys? (map first (:pairs node)))
                          :set (distinct-scalar-keys? (:items node))
                          true)
                        (reduce-ir-children (fn [ok c] (and ok (total? c))) true node))
      :else false)))

(defn- const-key-map? [node]
  (let [prs (get node :pairs)]
    (and (> (count prs) 0)
         (distinct-scalar-keys? (map first prs)))))

(defn- all-vals-pure? [node]
  (every? (fn [pr] (pure? (nth pr 1))) (get node :pairs)))

;; The field value V standing where a lookup read it. The lookup answered an
;; Object on the JVM, so a flonum there is a boxed one: (/ (:x (->P 1.5)) 0)
;; raises (jolt.passes.numeric boxed-result?).
(defn- read-val [v] (assoc v :boxed-param true))

(defn- map-val
  "The value IR at scalar key k in a const-key map node, or a nil constant when k
  is absent (struct-eligible literal: a missing key reads nil, like the back end)."
  [mapnode k]
  (let [prs (get mapnode :pairs) n (count prs)]
    (loop [i 0]
      (if (< i n)
        (let [pr (nth prs i)]
          (if (= (get (nth pr 0) :val) k) (read-val (nth pr 1)) (recur (inc i))))
        {:op :const :val nil}))))

(defn lookup-key
  "If node is a constant-keyword lookup of (:local nm) — either (:k nm) or
  (get nm :k) — return the keyword k; else nil."
  [node nm]
  (if (= :invoke (get node :op))
    (let [f (get node :fn) args (get node :args)]
      (cond
        (and (kw-callee? f)
             (= 1 (count args))
             (= :local (get (nth args 0) :op)) (= nm (get (nth args 0) :name)))
        (get f :val)

        (and (get-callee? f)
             (= 2 (count args))
             (= :local (get (nth args 0) :op)) (= nm (get (nth args 0) :name))
             (scalar-const? (nth args 1)))
        (get (nth args 1) :val)

        :else nil))
    nil))

(defn any-binding-named? [binds nm]
  (loop [i 0]
    (if (< i (count binds))
      (if (= nm (nth (nth binds i) 0)) true (recur (inc i)))
      false)))

(defn- any-name? [names nm]
  (loop [i 0]
    (if (< i (count names))
      (if (= nm (nth names i)) true (recur (inc i)))
      false)))

(declare local-escapes?)

(defn- any-escapes-from?
  "Does nm escape in any of nodes from index start on?"
  [nodes start nm]
  (loop [i start]
    (if (< i (count nodes))
      (if (local-escapes? (nth nodes i) nm) true (recur (inc i)))
      false)))

(defn- any-escapes? [nodes nm]
  (any-escapes-from? nodes 0 nm))

(defn- inits-escape? [binds nm]
  (loop [i 0]
    (if (< i (count binds))
      (if (local-escapes? (nth (nth binds i) 1) nm) true (recur (inc i)))
      false)))

;; let and loop: a rebinding of nm bails (safe; inlined names are unique),
;; otherwise every init and the body are scanned.
(defn- bindings-escape? [node nm]
  (let [binds (get node :bindings)]
    (or (any-binding-named? binds nm)
        (inits-escape? binds nm)
        (local-escapes? (get node :body) nm))))

(defn- map-pairs-escape? [pairs nm]
  (loop [i 0]
    (if (< i (count pairs))
      (if (or (local-escapes? (nth (nth pairs i) 0) nm)
              (local-escapes? (nth (nth pairs i) 1) nm))
        true
        (recur (inc i)))
      false)))

;; a param (or rest) shadowing nm hides ours in that arity
(defn- arity-escapes? [ar nm]
  (or (any-name? (get ar :params) nm)
      (= nm (get ar :rest))
      (local-escapes? (get ar :body) nm)))

(defn- some-arity-escapes? [arities nm]
  (loop [i 0]
    (if (< i (count arities))
      (if (arity-escapes? (nth arities i) nm) true (recur (inc i)))
      false)))

(defn- try-escapes? [node nm]
  (or (local-escapes? (get node :body) nm)
      (let [cb (get node :catch-body)]
        (and cb (not (= nm (get node :catch-sym))) (local-escapes? cb nm)))
      (let [f (get node :finally)] (and f (local-escapes? f nm)))))

(defn- local-escapes?
  "Does local nm escape in node — i.e. is it used anywhere other than as the
  subject of a constant-keyword lookup? Precise over straight-line expression
  ops; conservatively true for loop/fn/try/recur/def (and any rebinding of nm),
  so scalar replacement only fires where the whole use region is simple.

  Stays an explicit per-op walk (not the shared reduce-ir-children fold): its
  default is conservatively TRUE, and the lookup-subject and rebinding cases
  inspect node shape beyond child purity — folding an unhandled op over its
  children would under-report escape and is unsound for scalar replacement."
  [node nm]
  (if (lookup-key node nm)
    ;; an ok lookup of nm: nm itself is consumed; still scan any extra args
    ;; (a get default could reference nm), never the subject local at arg 0.
    (any-escapes-from? (get node :args) 1 nm)
    (case (get node :op)
      :local (= nm (get node :name))
      (:const :var :host :the-var :quote) false
      :if (or (local-escapes? (get node :test) nm)
              (local-escapes? (get node :then) nm)
              (local-escapes? (get node :else) nm))
      :do (or (any-escapes? (get node :statements) nm)
              (local-escapes? (get node :ret) nm))
      (:throw :coerce) (local-escapes? (get node :expr) nm)
      :invoke (or (local-escapes? (get node :fn) nm)
                  (any-escapes? (get node :args) nm))
      (:vector :set) (any-escapes? (get node :items) nm)
      :map (map-pairs-escape? (get node :pairs) nm)
      (:let :loop) (bindings-escape? node nm)
      ;; recur binds nothing — its args are ordinary expressions (this is the
      ;; common loop-body tail; treating it as a blanket escape would block
      ;; scalar replacement in every loop).
      :recur (any-escapes? (get node :args) nm)
      :fn (or (any-name? (ir/site-names node) nm)
              (some-arity-escapes? (get node :arities) nm))
      :try (try-escapes? node nm)
      :def (local-escapes? (get node :init) nm)
      true)))

;; --- record constructors as foldable struct sources -------------------------
;; A record ctor (->Rec a b ..) is a positional struct: the registry maps its
;; ctor key ("ns/->Name", exactly how the IR names the call head) to the DECLARED
;; field order. A field read on a non-escaping ctor folds to the matching arg,
;; just as (:k {:k a ..}) folds to a. Two soundness differences from maps:
;;   - the ctor's args are duplicated/discarded, so they must be pure (like map
;;     vals), and the arg count must equal the field count (a positional call);
;;   - a record answers the virtual :jolt/deftype key with its type tag and any
;;     other non-field key with nil — neither is a positional arg, so we only
;;     fold DECLARED-field reads and keep the allocation otherwise;
;;   - only a defrecord: a bare deftype has no key lookup of its own, so
;;     (:k (->T a)) is not a read of a (rec-ctor-shape). Its ctor is still a
;;     pure, allocating call (ctor-shape).

(defn- ctor-shape
  "If node is a record-constructor :invoke (its :fn a :var whose ns/name is a
  registered ctor key, with arg count matching the declared field count), return
  that record's shape entry; else nil."
  [node]
  (if (= :invoke (get node :op))
    (let [f (get node :fn)]
      (if (= :var (get f :op))
        (let [rs (get (rec-shapes) (str (get f :ns) "/" (get f :name)))]
          (if (and rs (= (count (get rs :fields)) (count (get node :args))))
            rs
            nil))
        nil))
    nil))

(defn- rec-ctor-shape
  "ctor-shape, for a defrecord's ctor only: what a keyword lookup on the value
  may fold through."
  [node]
  (let [rs (ctor-shape node)]
    (if (get rs :record) rs nil)))

(defn- ctor-all-args-pure? [node] (every? pure? (get node :args)))

(defn- field-casts
  "The [cast arg] of each arg of a ctor of shape rs, cast what its field makes
  of it (ir/field-casts). nil for no cast, or for a literal that is already
  that kind."
  [rs args]
  (let [tags (vec (get rs :tags))]
    (mapv (fn [i]
            (let [v (nth args i) [kind cast-fn :as cast] (ir/field-casts (nth tags i nil))]
              [(when-not (and (= :const (get v :op)) (nil? cast-fn)
                              ((if (= :double kind) float? int?) (get v :val)))
                 cast)
               v]))
          (range (count args)))))

(defn- ctor-casts-held?
  "Is node a record ctor call none of whose fields casts its arg?"
  [node]
  (when-let [rs (ctor-shape node)]
    (not-any? first (field-casts rs (get node :args)))))

(defn- field-vals
  "The args of a ctor of shape rs as its fields hold them."
  [rs args]
  (mapv (fn [[[kind cast-fn :as cast] v]]
          (cond (nil? cast) v
                cast-fn (coerce-node kind v cast-fn)
                :else (coerce-node kind v)))
        (field-casts rs args)))

(defn- field-index
  "Index of scalar key k in the declared field tuple fields, or nil."
  [fields k]
  (let [n (count fields)]
    (loop [i 0]
      (if (< i n)
        (if (= (nth fields i) k) i (recur (inc i)))
        nil))))

(defn- ctor-val
  "The value at declared field k of record ctor node (shape rs). Only called for
  a key known to be a field, so the index is always present."
  [ctor rs k]
  (read-val (nth (field-vals rs (get ctor :args)) (field-index (get rs :fields) k))))

(defn- collect-keys!
  "Accumulate (into atom acc) every constant-keyword lookup key applied to local
  nm in node. The caller has proven (via local-escapes?) that nm appears only as
  a lookup subject and is never rebound, so a uniform recursion suffices: at a
  lookup of nm we record the key and stop (its subject is nm itself); elsewhere
  we recurse into children."
  [node nm acc]
  (let [k (lookup-key node nm)]
    (if k
      (swap! acc conj k)
      (map-ir-children (fn [c] (collect-keys! c nm acc) c) node))))

(defn- lookups-all-fields?
  "True if every lookup of nm across nodes uses a declared field in fields — the
  record-only guard that keeps a :jolt/deftype/unknown-key read (not a positional
  arg) from being folded to the wrong value."
  [nodes nm fields]
  (every? (fn [node]
            (let [acc (atom #{})]
              (collect-keys! node nm acc)
              (every? (fn [k] (field-index fields k)) @acc)))
          nodes))

(defn- src-val
  "Field value at k from a foldable struct source — a const-key map (absent key
  -> nil, struct-map semantics) or a record ctor (k is always a declared field
  here, guaranteed by lookups-all-fields?)."
  [src k]
  (if (= :map (get src :op))
    (map-val src k)
    (ctor-val src (ctor-shape src) k)))

(defn- subst-lookup
  "Replace every (:k nm)/(get nm :k) in node with the source value at k, or with
  the local hoisted maps k to. The caller guarantees (via local-escapes?) that nm
  is never rebound here and appears only as a lookup subject, so no shadowing
  logic is needed."
  [node nm src hoisted]
  (let [k (lookup-key node nm)]
    (if k
      (let [h (get hoisted k)] (if h (read-val h) (src-val src k)))
      ;; the caller's escape check guarantees nm is never rebound below, so we
      ;; recurse uniformly into every child — leaving any lookup of nm
      ;; un-substituted would dangle.
      (map-ir-children (fn [c] (subst-lookup c nm src hoisted)) node))))

;; --- field values that make an object ----------------------------------------
;; Moving a field value to its reads evaluates it once per read. For a number
;; that is the same value; for a value that ALLOCATES it is a new object each
;; time, where the struct held one: (let [m {:x [a]}] (identical? (:x m) (:x m)))
;; was false, and a read in a loop body made one per iteration. Such a value is
;; bound once to a fresh local where the struct was, and its reads read that.
;; The local is a struct source in its own right when the value is a map or a
;; record, so the fixpoint still scalar-replaces a nested Vec3 inside a Ray.

(defn- allocates?
  "Can evaluating node make an object that a second evaluation would not share?
  Quoted data also constructs objects when emitted outside a constant pool."
  [node]
  (let [op (get node :op)]
    (cond
      (contains? #{:vector :map :set :quote :fn :host-new} op) true
      (ctor-shape node) true
      :else (reduce-ir-children (fn [acc c] (or acc (allocates? c))) false node))))

(defn- src-entries
  "The [k value] fields of a struct source in evaluation order."
  [src]
  (if (= :map (get src :op))
    (mapv (fn [pr] [(get (nth pr 0) :val) (nth pr 1)]) (get src :pairs))
    (let [rs (ctor-shape src)]
      (mapv vector (get rs :fields) (field-vals rs (get src :args))))))

(defn- hoist-field-vals
  "[bindings hoisted]: a fresh binding, in source order, for each field of src
  whose value can't move to its reads, and the map from its key to the :local
  that reads it. Those are a value that may throw, since the struct threw whether
  or not the field was read, and one that allocates and is read (in nodes)."
  [src nm nodes]
  (let [acc (atom #{})]
    (reduce (fn [_ n] (collect-keys! n nm acc) nil) nil nodes)
    (reduce (fn [r e]
              (let [k (nth e 0) v (nth e 1)]
                (if (and (not (get (nth r 1) k))
                         (or (not (total? v)) (and (contains? @acc k) (allocates? v))))
                  (let [f (fresh nm)]
                    [(conj (nth r 0) [f v]) (assoc (nth r 1) k {:op :local :name f})])
                  r)))
            [[] {}]
            (src-entries src))))

;; --- where a struct's field args may move to ---------------------------------
;; elim-let-structs MOVES each field arg from the let binding to every read of
;; that field. local-escapes? proves the reads are the only uses; it does not
;; prove the arg still means the same thing at the read. Two places it does not:
;;   - under a binder that rebinds a local the arg reads. (let [p (->P a 2)]
;;     (let [a 10] (:x p))) is 1, and moved it reads the inner a: 10. Inlined
;;     bodies are alpha-renamed, user code is not.
;;   - inside a fn literal. The closure captured p; moved, it captures whatever
;;     the args read instead, while the literal's :free-names (what the back end
;;     passes to the site's image maker, and what an image rebuilds the closure
;;     from) still names p, which no longer exists: "variable p is not bound" at
;;     the site. The args would also re-run on every call instead of once.
;; Both are refused here, so the allocation stays.

(defn- local-names
  "Every local name node reads, free or not — an over-approximation of its free
  locals, which only makes relocation-blocked? refuse more."
  [node]
  (let [acc (atom #{})]
    (letfn [(walk [n]
              (when (= :local (get n :op)) (swap! acc conj (get n :name)))
              (when (= :fn (get n :op)) (swap! acc into (ir/site-names n)))
              (reduce-ir-children (fn [_ c] (walk c) nil) nil n))]
      (walk node))
    @acc))

(defn- relocation-blocked?
  "Would moving an expression reading the locals in fv to the reads of nm in node
  change what it computes? True when a read of nm sits inside a fn literal, or
  under a let/loop/catch binder whose name is in fv."
  [node nm fv]
  (let [op (get node :op)]
    (cond
      (= op :fn) (ir/reads-local? node #(= nm %))
      (and (or (= op :let) (= op :loop))
           (some (fn [b] (contains? fv (nth b 0))) (get node :bindings)))
      (ir/reads-local? node #(= nm %))
      (and (= op :try) (get node :catch-body) (contains? fv (get node :catch-sym))
           (ir/reads-local? (get node :catch-body) #(= nm %)))
      true
      :else (reduce-ir-children (fn [acc c] (or acc (relocation-blocked? c nm fv))) false node))))

(defn- foldable-source?
  "Is node a const-key map or defrecord ctor whose values are all pure? What may
  throw among them is kept (hoist-field-vals)."
  [node]
  (if (= :map (get node :op))
    (and (const-key-map? node) (all-vals-pure? node))
    (boolean (and (rec-ctor-shape node) (ctor-all-args-pure? node)))))

(defn- fold-kw-literal
  "(a) (:k <source>) -> the value at k. <source> is a const-key pure map
  ((:k {:k a ..}) -> a) or a pure record ctor ((:k (->Rec a ..)) -> what field k
  holds). A source that is not total is bound first, for elim-let-structs to take
  apart with what may throw kept. A record lookup folds only for a declared field."
  [node]
  (let [f (get node :fn) args (get node :args)]
    (if (and (kw-callee? f) (= 1 (count args)))
      (let [m (nth args 0) k (get f :val)]
        (cond
          (not (foldable-source? m)) node
          (not (or (= :map (get m :op)) (field-index (get (ctor-shape m) :fields) k))) node
          (total? m) (do (mark!) (src-val m k))
          :else (let [nm (fresh "src")]
                  (mark!)
                  {:op :let :bindings [[nm m]]
                   :body (assoc node :args [{:op :local :name nm}])})))
      node)))

(defn- relocatable?
  "Can init move to the reads of nm in the tail bindings and body? Not when a
  later binding rebinds a local init reads, or a read sits where moving init
  would change what it computes (relocation-blocked?)."
  [init nm tail body]
  (let [fv (local-names init)]
    (and (not (some (fn [bb] (contains? fv (nth bb 0))) tail))
         (not (some (fn [bb] (relocation-blocked? (nth bb 1) nm fv)) tail))
         (not (relocation-blocked? body nm fv)))))

(defn- foldable-struct-binding?
  "Is binding b — followed by the bindings in tail, then body — a non-escaping
  foldable struct source that elim-let-structs can drop?"
  [b tail body]
  (let [nm (nth b 0) init (nth b 1)]
    (and (foldable-source? init)
         (not (any-binding-named? tail nm))
         (not (inits-escape? tail nm))
         (not (local-escapes? body nm))
         (relocatable? init nm tail body)
         (or (= :map (get init :op))
             (lookups-all-fields?
               (conj (mapv (fn [bb] (nth bb 1)) tail) body)
               nm (get (ctor-shape init) :fields))))))

(defn- elim-struct-binding
  "Drop binding i of node's let, substituting its field reads into the later
  bindings and the body."
  [node i]
  (let [binds (get node :bindings) n (count binds) body (get node :body)
        b (nth binds i) nm (nth b 0) init (nth b 1)
        tail0 (subvec binds (inc i) n)
        hz (hoist-field-vals init nm (conj (mapv (fn [bb] (nth bb 1)) tail0) body))
        hoisted (nth hz 1)
        head (reduce conj (subvec binds 0 i) (nth hz 0))
        tail (mapv (fn [bb] [(nth bb 0) (subst-lookup (nth bb 1) nm init hoisted)])
                   tail0)
        newbinds (reduce conj head tail)
        newbody (subst-lookup body nm init hoisted)]
    (mark!)
    (if (= 0 (count newbinds))
      newbody
      (assoc node :bindings newbinds :body newbody))))

(defn- adjacent-aliases
  "Collect an unshadowed chain of leading aliases in these bindings and in
  immediately nested tail lets. Return the names and the remaining region."
  [nm tail body]
  (loop [tail tail i 0 body body names #{nm}]
    (let [[alias init] (get tail i)]
      (cond
        (and (= :local (:op init)) (contains? names (:name init)))
        (when-not (contains? names alias)
          (recur tail (inc i) body (conj names alias)))

        (and (= i (count tail)) (= :let (:op body)) (not (:letrec body)))
        (recur (:bindings body) 0 (:body body) names)

        (> (count names) 1) [names (subvec tail i) body]))))

(defn- alias-region-safe?
  "Only allow native, non-throwing operations while a removed binding would
  have been live. A callback or retained exception could inspect even raw
  frame slots. Bare uses and shadowing of any of the map's names are refused."
  [node names]
  (let [op (:op node)]
    (case op
      (:const :quote) true
      :local (not (contains? names (:name node)))
      :invoke
      (let [f (:fn node) args (:args node) subject (:name (first args))]
        (and (not (or (:proto node) (:devirt-type node)))
             (or (and (contains? names subject) (keyword? (lookup-key node subject)))
                 ;; This intrinsic compares identity without invoking either operand.
                 (and (= :var (:op f)) (= "clojure.core" (:ns f))
                      (= "identical?" (:name f)) (= 2 (count args))
                      (every? #(alias-region-safe? % names) args)))))
      (:let :if :do :vector)
      (and (not (:letrec node))
           (not-any? #(contains? names (nth % 0)) (:bindings node))
           (reduce-ir-children (fn [ok child] (and ok (alias-region-safe? child names))) true node))
      false)))

(defn- coalesce-alias-reads [node names nm]
  (if (= :local (:op node))
    (if (contains? names (:name node)) (assoc node :name nm) node)
    (map-ir-children #(coalesce-alias-reads % names nm) node)))

(defn- elim-aliased-map [node i b tail body]
  (let [[nm init] b]
    (when-not (or (:letrec node) @(:debug-locals? (unit)))
      (when-let [[names remaining ret] (adjacent-aliases nm tail body)]
        (when (and (every? (fn [[k v]] (and (kw-callee? k) (alias-region-safe? v #{}))) (:pairs init))
                   (not-any? #(contains? names (nth % 0)) remaining)
                   (every? #(alias-region-safe? (nth % 1) names) remaining)
                   (alias-region-safe? ret names))
          ;; Ask about this exact suffix, before coalescing any uses. Confinement
          ;; alone permits e.g. local identity observations and unmodeled reads.
          (let [binds (:bindings node)
                site [:bindings 0 1]
                f (facts/body-facts (unit) (assoc node :bindings (subvec binds i)))]
            ;; This site can also be a pooled literal, which has no fresh
            ;; allocation origin. Its uses still have to stay private.
            (when (and (not (facts/may-publish? f site)) (empty? (facts/observations-at f site)))
              (let [rename #(coalesce-alias-reads % names nm)
                    tail (mapv (fn [[n v]] [n (rename v)]) remaining)
                    body (rename ret)]
                ;; Reuse purity, relocation and field-identity handling from
                ;; the direct case. No alias is removed if the allocation stays.
                (when (foldable-struct-binding? b tail body)
                  (elim-struct-binding
                    (assoc node :bindings (into (subvec binds 0 (inc i)) tail) :body body) i))))))))))

(defn- elim-let-structs
  "(b) Drop the first non-escaping let binding whose init is a foldable struct
  source — a pure const-key map literal or a pure record ctor — substituting its
  field reads into the remaining bindings and body. Fixpoint re-runs us for the
  rest, so one elimination per call keeps it simple. For a record every lookup
  must hit a declared field. For a map, also try adjacent aliases when the
  direct-use proof fails."
  [node]
  (let [binds (get node :bindings) n (count binds) body (get node :body)]
    (loop [i 0]
      (if (< i n)
        (let [b (nth binds i) tail (subvec binds (inc i) n)]
          (if (foldable-struct-binding? b tail body)
            (elim-struct-binding node i)
            (if-let [replacement (when (= :map (:op (nth b 1)))
                                   (elim-aliased-map node i b tail body))]
              replacement
              (recur (inc i)))))
        node))))

(defn scalar-replace
  "Bottom-up: scalar-replace children, then apply (a) at invokes / (b) at lets."
  [node]
  (let [op (get node :op)]
    (cond
      ;; (a) fold (:k <map|ctor>) at invokes, after scalar-replacing children
      (= op :invoke) (fold-kw-literal (map-ir-children scalar-replace node))
      ;; (b) drop a non-escaping foldable-struct let binding, after children
      (= op :let) (elim-let-structs (map-ir-children scalar-replace node))
      :else (map-ir-children scalar-replace node))))

;; ---------------------------------------------------------------------------
;; Runtime specialization of hot protocol call sites (#1861). `jolt run`
;; numbers each protocol call site in a top-level fn literal (number-psites);
;; the back end makes such a site count its record-receiver calls and sample the
;; impl they reach (backend_scheme psite-ticked, specialize.ss). Once a site is
;; hot and has seen one impl, the specializer recompiles the literal from its
;; registered source, and specialize-sites puts a copy of that impl's body at the
;; site behind a :proto-guard -- the var still holds the protocol fn, the
;; receiver is of the type the site saw, its dispatch vector still holds that
;; impl -- with the call the site made as the fallback. Every test is the one
;; the site's own dispatch makes, so a redefinition of the type, the method or
;; the var takes the call. The impl's own sites, copied in, are numbered under
;; the site's path ("2/0"), so a later recompile can inline through them too.
;; ---------------------------------------------------------------------------

(defn- psite-key
  "[proto method] for a call a protocol site dispatches through its receiver's
  dispatch vector, else nil. Not under :extend-via-metadata, whose site always
  calls the protocol fn."
  [node ctx]
  (when (and (= :invoke (get node :op)) (= :var (get (get node :fn) :op)) (seq (get node :args)))
    (let [f (get node :fn)
          pk (protocol-call-key ctx (get f :ns) (get f :name) (count (get node :args)))]
      (when (and (some? pk) (not (nth pk 2 nil))) pk))))

(defn- holds-load-time-value? [node]
  (or (= :load-time-value (get node :op))
      (reduce-ir-children (fn [found c] (or found (holds-load-time-value? c))) false node)))

(defn number-psites
  "Number the protocol call sites of each top-level fn literal in node, in walk
  order, as :psite \"0\", \"1\", .... A def's own fn init is skipped: nothing
  can replace the procedure its define names. So is a literal with a load-time
  value in it, which the specializer's recompile, having only the source, would
  evaluate a second time; and what the value's own expression calls runs once.
  The numbering is a function of the IR alone, so the specializer's recompile of
  the same source numbers the same sites the same way."
  [node ctx]
  (letfn [(inner [n c]
            (let [n (map-ir-children (fn [x] (inner x c)) n)]
              (if (psite-key n ctx)
                (let [i @c] (swap! c inc) (assoc n :psite (str i)))
                n)))
          (literal [n]
            (let [c (atom 0) numbered (inner n c)]
              (if (and (pos? @c) (holds-load-time-value? n)) n numbered)))
          (top [n]
            (cond
              (= :fn (get n :op)) (literal n)
              (= :load-time-value (get n :op)) n
              (and (= :def (get n :op)) (= :fn (get (get n :init) :op))) n
              :else (map-ir-children top n)))]
    (top node)))

(defn- prefix-psites [node prefix]
  (let [n (map-ir-children (fn [c] (prefix-psites c prefix)) node)]
    (if (get n :psite) (assoc n :psite (str prefix "/" (get n :psite))) n)))

;; How big an impl body a hot site takes. A hot site has earned more than the
;; guarded splice's budget, and the copy replaces a whole dispatch.
(def ^:private spec-budget 400)

;; What the specializer copies, beyond safe-ops: an impl body the open-world
;; inliner already put a guarded splice in. Its :inline-guard test reads only the
;; local its own let binds, which subst renames with that let, and the back end
;; hoists the guard's token read into whatever form it ends up in. Without it a
;; body was copyable only when its callee had no inline stash: loaded from the
;; AOT cache it had none, compiled in this process it had one, so a first run
;; inlined a level less than every later run (jolt-3q52l).
(defn- spec-copy-op? [op] (or (safe-op? op) (= op :inline-guard)))
(def ^:private spec-depth 4)

(declare spec-walk)

(defn- spec-splice
  "The site node under a guard, with HIT's impl body in the taken arm. HIT is
  {:fn <the impl's analyzed fn literal> :ns :desc :k}. node when no arity of
  the impl takes the call's arguments or its body cannot be copied."
  [node hit depth lookup]
  (let [args (get node :args)
        pk (psite-key node nil)
        a (first (filter (fn [a] (and (nil? (get a :rest)) (= (count args) (count (get a :params)))))
                         (get (get hit :fn) :arities)))
        body (get a :body)]
    (if (not (and pk a (<= (size-up-to body spec-copy-op? spec-budget) spec-budget) (recur-bound? body false)))
      node
      (let [locals (mapv (fn [_] (fresh "sa")) args)
            fv (fresh "pf")
            f (get node :fn)
            ;; a ^double/^long or array-hinted param coerces on entry to the
            ;; impl (lambda.clj nhint-init), and the copied body was compiled
            ;; assuming it did: bind it under that coercion, as bind-args does.
            ;; Never the receiver, which the guard proves as it is.
            nh (param-hint-map (concat (get a :nhints) (get a :ahints)))
            coerced (into [] (keep-indexed
                              (fn [i p] (when (and (pos? i) (get nh p))
                                          [p (fresh p) (coerce-node (get nh p) {:op :local :name (nth locals i)})]))
                              (get a :params)))
            env (reduce (fn [e pl] (assoc e (nth pl 0) {:op :local :name (nth pl 1)}))
                        {} (map vector (get a :params) locals))
            env (reduce (fn [e c] (assoc e (nth c 0) {:op :local :name (nth c 1)})) env coerced)
            ;; the copy names the method it came from, called at the site's
            ;; line, as a guarded splice names its fn (stamp-inline)
            fqn (get hit :fqn)
            at (let [p (get node :pos)] (when (map? p) (get p :line)))
            body (if (and fqn at) (stamp-inline body fqn at (get node :inline-chain)) body)
            rbody (spec-walk (prefix-psites (subst body env (get hit :ns)) (get node :psite))
                             (inc depth) lookup)
            ;; ...and a ^double/^long return hint coerces what it returns, as a
            ;; return coercion (splice-parts)
            ret (get a :ret-nhint)
            rbody (if (or (= ret :double) (= ret :long))
                    (assoc (coerce-node ret rbody) :return? true)
                    rbody)
            rbody (if (seq coerced)
                    {:op :let :bindings (mapv (fn [c] [(nth c 1) (nth c 2)]) coerced) :body rbody}
                    rbody)
            test {:op :proto-guard :fn {:op :local :name fv} :recv {:op :local :name (first locals)}
                  :ns (get f :ns) :name (get f :name) :proto (nth pk 0) :method (nth pk 1)
                  :desc (get hit :desc) :k (get hit :k)
                  ;; the sampled type's layout, for the receiver's field
                  ;; reads and writes in the copied body
                  :fields (get hit :fields) :dbl (get hit :dbl)}
            fallback (assoc node
                            :fn {:op :local :name fv}
                            :proto-via {:ns (get f :ns) :name (get f :name)}
                            :args (mapv (fn [l] {:op :local :name l}) locals))]
        ;; the var's fn is read first, then the arguments, as the call reads them
        {:op :let
         :bindings (into [[fv (assoc f :fn-read true)]] (map vector locals args))
         :body {:op :if :test test :then rbody :else fallback}}))))

(defn- spec-walk [node depth lookup]
  (let [n (map-ir-children (fn [c] (spec-walk c depth lookup)) node)
        p (get n :psite)]
    (if (and p (< depth spec-depth) (= :invoke (get n :op)) (= :var (get (get n :fn) :op)))
      (let [hit (lookup p (count (get n :args)))]
        (if hit (spec-splice n hit depth lookup) n))
      n)))

(defn specialize-sites
  "node (a top-level fn literal, numbered) with each site LOOKUP answers for
  inlined behind its guard. (lookup path nargs) is nil or the impl to inline
  (see spec-splice). OWNER is the registry name the recompiled literal's sites
  keep reporting to (backend lambda.clj psite-owner-for)."
  [node owner lookup]
  (assoc (spec-walk node 0 lookup) :psite-owner owner))

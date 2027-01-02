(ns jolt.backend-scheme.lambda
  "fn literals for the Scheme back end: each arity as a named-let clause with
  its numeric-hint coercions, ^doubles vector hoists, debug-local scope and recur
  target, and the whole literal as a lambda or case-lambda with the identity,
  ^:once, trace-site, variadic and source-registration machinery around it.
  Arity bodies are lowered through the `emit` the back end passes in."
  (:require [clojure.string :as str]
            [jolt.backend-scheme.names :refer [chez-str-lit munge-chars munge-name]]
            [jolt.analyzer.tree :as tree]
            [jolt.ir :as ir :refer [reduce-ir-children]]
            [jolt.backend-scheme.session
             :refer [*array-vecs* *self-recs* *proven-recs* *dbg-scope* *known-procs* *letrec-binders* *defn-self*
                     *psite-owner* *qualifying-ns* *recur-target* *self-wrap* *sentinel-catches* *site-call* *tail?* site-entry
                     *trace-frame* *trace-self* *trace-site* *variadic-reg-suppressed?* akind-lit dbg-record
                     debug-locals? *in-fn?* fresh-label seed-mint? target trace-frames? unsafe-prefix var-cache? with-shadowed]]
            [jolt.backend-scheme.calls :refer [flonum-node?]]
            [jolt.backend-scheme.hoist :refer [*cache-cells* *const-pool* *fn-pool* emit-in-fn-pool hoist-const
                                               hoist-const-per-site]]
            [jolt.backend-scheme.once :refer [*once-clears* once-last-uses captures-read]]
            [jolt.backend-scheme.fnsrc
             :refer [*fnsrc-def* *fnsrc-def-init?* *fnsrc-ns* *fnsrc-regs* fnsrc-maker-site
                     fnsrc-pos-table fnsrc-pos-file
                     fnsrc-name fnsrc-system-ns?]]))

;; One arity -> a Scheme lambda param-list + a named-let-wrapped body. The named
;; let lets fn-level `recur` rebind this arity's params. A variadic arity takes a
;; Scheme rest arg coerced to a jolt seq (nil when empty); recur carries the rest
;; seq directly, and the named let's init only runs on first entry.
;; Coerce a numeric-hinted param at fn entry, the way the JVM coerces a primitive
;; parameter: ^double -> jolt->fl, ^long -> jolt->fx. Only the named-let init
;; (first entry) coerces — recur carries already-typed values, like a JVM goto. This
;; is what makes the hint a contract the body's fl*/fx* ops can rely on. `orig` is
;; the param's source name (the :nhints key); `munged` the emitted identifier.
;; A ^double/^long hint coercion with its NO-OP case open-coded. jolt->fl returns
;; its argument unchanged when it is already a flonum, and jolt->fx likewise for a
;; fixnum — the helpers already test that first — so hoisting the test to the call
;; site is value-identical and skips a call cp0 cannot inline across compilation
;; units. Everything that needs real conversion, or that must raise, still reaches
;; the helper; only the case that provably does nothing is short-circuited.
;;
;; This is the float-side twin of the bit-op inline in emit-invoke, and the same
;; regression: these sites emitted a bare exact->inexact until v0.5.13, which Chez
;; inlines, and moving to jolt->fl for JVM cast semantics turned every ^double
;; parameter entry, return and contagion site into a procedure call. On mandelbrot
;; that was 23.0 -> 31.7ms with nothing else changed.
;; `return?` picks the ^long RETURN coercion, which is a different operation from
;; the parameter one: a parameter range-checks and raises, a return truncates to
;; the low 64 bits (jolt->fx-ret; see rt.ss). ^double is the same either way.
(defn emit-nhint-coerce
  ([kind e] (emit-nhint-coerce kind e false))
  ([kind e return?]
   (let [t (fresh-label "_nc$")]
     (if (= kind :double)
       (str "(let ((" t " " e ")) (if (flonum? " t ") " t " (if (fixnum? " t ") (fixnum->flonum " t ") (jolt->fl " t "))))")
       (let [helper (if return? "jolt->fx-ret" "jolt->fx")]
         (str "(let ((" t " " e ")) (if (fixnum? " t ") " t " (" helper " " t ")))"))))))

(defn- nhint-init [nh orig munged]
  (let [k (get nh orig)]
    (cond (= k :double) (emit-nhint-coerce :double munged)
          (= k :long)   (emit-nhint-coerce :long munged)
          :else munged)))

;; One receiver check per deftype method (#1713). The deftype macro writes each
;; read of a field as (__deftype-slot this :f I N) (30-macros.clj), and each
;; such site tested the receiver's type and descriptor again -- five times in a
;; three-field reader method. When an arity's body reads fields off its first
;; param at two or more sites, and no binder in it shadows that param, the arity
;; tests it once on entry: the receiver is a record of the descriptor the arity
;; cached, or one whose layout puts every field the body reads where the body
;; reads it (records-dispatch.ss jrec-self-site-fill!). The reads branch on that.
;; slot-reads answers [[k i n] ...], or nil when the param is shadowed.
(defn- slot-read? [node p]
  (let [f (:fn node) args (:args node)]
    (and (= :invoke (:op node)) (= :var (:op f)) (= "clojure.core" (:ns f))
         (or (= "__deftype-slot" (:name f)) (= "__deftype-mutable-slot" (:name f)))
         (= 4 (count args))
         (let [[o k i n] args]
           (and (= :local (:op o)) (= p (:name o))
                (= :const (:op k)) (keyword? (:val k))
                (= :const (:op i)) (int? (:val i))
                (= :const (:op n)) (int? (:val n))
                (< -1 (:val i) (:val n)))))))

(defn- binds-name? [node p]
  (let [op (:op node)]
    (cond
      (or (= op :let) (= op :loop)) (some (fn [b] (= p (nth b 0))) (:bindings node))
      (= op :let-values) (some (fn [q] (= p q)) (:names node))
      (= op :fn) (or (= p (:name node))
                     (some (fn [a] (or (some (fn [q] (= p q)) (:params a)) (= p (:rest a))))
                           (:arities node)))
      (= op :try) (= p (:catch-sym node))
      :else false)))

(defn- slot-reads [node p]
  (loop [work [node] acc []]
    (if (empty? work)
      acc
      (let [n (peek work) work (pop work)]
        (cond
          (not (map? n)) (recur work acc)
          (binds-name? n p) nil
          (slot-read? n p) (let [[_ k i c] (:args n)]
                             (recur (into work (:args n)) (conj acc [(:val k) (:val i) (:val c)])))
          :else (recur (reduce-ir-children conj work n) acc))))))

(defn self-receiver
  "[param-munged flag binding-string] for an arity that reads its first param's
  fields at two or more sites, else nil."
  [a]
  (let [p (first (:params a))]
    (when (and p *const-pool* (not= :gambit (target)))
      (let [rs (slot-reads (:body a) p)]
        (when (and rs (>= (count rs) 2))
          (let [pm (munge-name p)
                flag (fresh-label "_self$")
                site (hoist-const-per-site "(jrec-field-site-make)")
                layout (hoist-const
                        (str "(vector "
                             (str/join " " (map (fn [[k i n]]
                                                  (str (hoist-const (str "(keyword #f " (pr-str (name k)) ")"))
                                                       " " i " " n))
                                                (distinct rs)))
                             ")"))
                d (fresh-label "_d$")]
            [pm flag
             (str "(" flag " (let ((" d " (jrec-pic-desc/i " pm ")))"
                  " (if (and " d " (eq? " d " (unbox " site "))) #t"
                  " (jrec-self-site-fill! " site " " pm " " layout "))))")]))))))

(defn- lambda-params [params restp]
  (cond
    (and restp (empty? params)) restp
    restp (str "(" (str/join " " params) " . " restp ")")
    :else (str "(" (str/join " " params) ")")))

(defn- emit-arity-clause [emit a]
  (let [orig (:params a)
        nh (into {} (:nhints a))
        params (map munge-name orig)
        restp (when-let [r (:rest a)] (munge-name r))
        label (fresh-label "fnrec")
        ret (:ret-nhint a)
        ;; a ^doubles param's backing flvector, bound once per entry — inside the
        ;; named let, so a fn-level recur that passes a DIFFERENT array rebinds
        ;; it — and every proven aget/aset on that param indexes it directly
        ;; (*array-vecs*). The params themselves shadow any outer hoist.
        ;; Each hoist names the kind its hint casts to, so a float[] under
        ;; ^doubles (or the reverse) is refused where the body reads it.
        ah (into {} (:ahints a))
        ahoists (keep (fn [o] (let [k (get ah o)]
                                (when (contains? #{:doubles :floats} k)
                                  [(munge-name o) (fresh-label "_av$") k])))
                      orig)
        avecs (into {} (map (fn [[p v _]] [p v])) ahoists)
        av (merge (apply dissoc *array-vecs* (concat params (when restp [restp]))) avecs)
        ;; the body is the fn's tail position — UNLESS a ^double/^long return hint
        ;; wraps it in a coercion below, which puts the body back in non-tail.
        body-tail? (not (or (= ret :double) (= ret :long)))
        ;; debug locals: the arity's params are the root of its frame's scope
        ;; chain, bound inside the named let so a fn-level recur rebinds them; the
        ;; body is a tail region whatever the return hint (emit's leaf rule)
        dv (when (debug-locals?) (fresh-label "_dl$"))
        self (self-receiver a)
        sr (if self (assoc *self-recs* (nth self 0) (nth self 1))
               (apply dissoc *self-recs* (concat params (when restp [restp]))))
        body (binding [*recur-target* label *sentinel-catches* {} *tail?* (or (some? dv) body-tail?) *array-vecs* av
                       *dbg-scope* dv *self-recs* sr]
               (emit (:body a)))
        ;; the receiver test, inside the named let so a fn-level recur with
        ;; another receiver tests that one
        body (if self (str "(let (" (nth self 2) ") " body ")") body)
        body (if dv
               (str "(let ((" dv " " (dbg-record nil (concat orig (when-let [r (:rest a)] [r]))
                                                 (concat params (when restp [restp]))) ")) "
                    body ")")
               body)
        body (if (seq avecs)
               (str "(let (" (str/join " " (map (fn [[p v k]] (str "(" v " (jolt-array-vec-of " p " " (akind-lit k) "))")) ahoists))
                    ") " body ")")
               body)
        paramlist (lambda-params params restp)
        pbind (map (fn [o p] (str "(" p " " (nhint-init nh o p) ")")) orig params)
        ;; jolt-rest-seq, not list->cseq: it also unwraps the lazy-rest box that
        ;; jolt-apply hands a registered variadic fn, so (apply f infinite-seq)
        ;; binds the rest to the seq instead of realizing it (seq.ss).
        binds (if restp
                (concat pbind [(str "(" restp " (jolt-rest-seq " restp "))")])
                pbind)
        lett (str "(let " label " (" (str/join " " binds) ") " body ")")
        ;; Bind the captures outside the recur loop, once per method call.
        lett (if-let [bs (:reify-bindings a)] (str "(let* (" bs ") " lett ")") lett)
        ;; a ^double/^long return hint coerces the arity's value on the way out
        ;; (jolt->fl / jolt->fx), like a JVM primitive return — so a caller's
        ;; arithmetic over the result is sound.
        ret (:ret-nhint a)]
    [paramlist (cond (= ret :double) (emit-nhint-coerce :double lett)
                     (= ret :long)   (emit-nhint-coerce :long lett true)
                     :else lett)]))

;; The unique registry name of a literal that registers its source form, or nil.
;; The namespace the literal's SOURCE was written in (SRC-NS) is this one, or the
;; callee's when the inline pass copied it here. Both are checked against
;; the system split, so a core literal spliced into user code stays
;; unregistered exactly as it is when core runs un-spliced — the language
;; owns those namespaces, and a copy of one is still one of theirs.
;;
;; A literal registers whether or not it has a NAME. It used to have to be
;; anonymous, because the registry is keyed on the name Chez reports and a
;; named fn is bound under its own munged name, which is not unique -- two
;; `mapi`s in two fns would collide. So a named one is bound under the
;; anon label plus its name, jfn$<ns>/<def>$<n>/<name>, and its short
;; name aliases that: unique for the registry, and a backtrace shows it
;; as <ns>/<def>/<name> (source-registry srcreg-display-name), the way
;; clojure.stacktrace demunges user$f$mapi__12. It was <name>$jf<n> with
;; the counter per def, so `mapi` in two defs — or in two namespaces —
;; was mapi$jf0 in both, and an image restore of the first closure came
;; back with the second's source.
;;
;; This is what map-indexed, distinct, dedupe, partition-by and tree-seq
;; needed: each closes a lazy-seq thunk over a letfn-bound fn, and that
;; captured fn had no source to rebuild from however well the thunk itself
;; travelled.
;;
;; A literal with no source of its own to rebuild it from (one that reads a deftype's
;; mutable fields) registers its class alone, for its frame in a stack trace.
(defn- fn-registry-name [node def-init? src-ns]
  (when (and (not def-init?)
             (not (fnsrc-system-ns? *fnsrc-ns*))
             (not (fnsrc-system-ns? src-ns))
             (or (:src-form node) (:class node)))
    (if (:name node)
      (str (fnsrc-name) "/" (munge-chars (:name node)))
      (fnsrc-name))))

;; Is a registered literal made through a MAKER (register-fn-literal)? Not a spliced
;; copy, whose captures are other than its source's free names; not a literal emitted
;; outside any cache-cell scope, where there is nowhere to bind one, and a site calling
;; an unbound maker is worse than a closure that refuses; and not one that captures
;; nothing, whose restore wrapper binds no names, so its layout is never asked for.
(defn- maker-site? [node]
  (not (or (:live-names node) (nil? *cache-cells*) (empty? (:free-names node))
           (some *letrec-binders* (:free-names node)))))

;; A ^:once fn's capture box: {:env :ps :marked :clears}, or nil when the fn is
;; not ^:once or captures nothing. A spliced copy boxes the captures its body still
;; reads, under the names the splice gave them. Where no maker tells an image which
;; slot holds which capture, the box's tag lists them (state-image.ss image-once-box?).
;; A single-arity body releases each capture at its last use
;; (once-last-uses), as the reference's compiler nulls a once fn's field, except
;; a primitive one (:prim-captures), which it keeps.
;; On Chez the emptied slot holds the literal #!bwp, an immediate, so the
;; store needs no write barrier (1.4 ns against 2.6 for jolt-nil); the box
;; is read back through jolt-once-ref, which answers nil for it -- what a
;; rerun after a failure sees, as the reference's cleared fields are null.
(defn- fn-once-box [node arities]
  (when-let [caps (when (:once node)
                    (seq (or (ir/site-names node)
                             (captures-read node (ir/once-captures node)))))]
    (let [env (fresh-label "_once$")
          marked (when (= 1 (count arities))
                   (let [a (first arities)
                         hidden (cond-> (into (set (:params a)) (:prim-captures node))
                                  (:rest a) (conj (:rest a)))]
                     [(assoc a :body (once-last-uses (:body a) (remove hidden caps)))]))
          cleared (if (= :chez (target)) "#!bwp" "jolt-nil")]
      {:env env
       :tag (if (or (= :gambit (target)) (maker-site? node))
              "jolt-once-tag"
              (str "'(jolt-once " (str/join " " (map (fn [c] (chez-str-lit (munge-name c))) caps)) ")"))
       :ps (map munge-name caps)
       :marked marked
       :clears (when marked
                 (into {} (map-indexed
                            (fn [i nm] [nm (str "(vector-set! " env " " (inc i) " " cleared ")")])
                            caps)))})))

;; One arity clause [params body]. Each clause that has a site reads the site
;; slot once at entry into _sw$, the value its sites restore (site-restore,
;; session.clj site-entry); a nested fn's clauses read their own. A clause whose
;; only sites are self-calls reads it under the per-fn placeholder (TOKe), which
;; fill-self-wrap turns into the read or, when the self-calls need no restore,
;; into 0, which cp0 folds away with the stores.
(defn- emit-site-clause [emit a]
  (if (and (trace-frames?) (= :chez (target)))
    (let [used (atom nil)
          c (binding [*site-call* used] (emit-arity-clause emit a))
          entry (case @used
                  :site site-entry
                  :self (str "(" (:tok *self-wrap*) "e)")
                  nil)]
      (if entry
        [(nth c 0) (str "(let ((_sw$ " entry ")) " (nth c 1) ")")]
        c))
    (emit-arity-clause emit a)))

(defn- emit-fn-clauses [emit arities self site frame once-clears self-wrap]
  (binding [*known-procs* (if self (assoc *known-procs* self site) *known-procs*)
            *array-vecs* (if self (dissoc *array-vecs* self) *array-vecs*)
            *self-recs* (if self (dissoc *self-recs* self) *self-recs*)
            *proven-recs* (if self (dissoc *proven-recs* self) *proven-recs*)
            *once-clears* once-clears
            *trace-site* site
            *trace-frame* frame
            *trace-self* (cond-> #{} self (conj self) site (conj site))
            *self-wrap* self-wrap
            ;; An enclosing letrec's bindings are initialised by the
            ;; time anything in THIS body runs, so a literal nested
            ;; here may name one — map-indexed's lazy-seq thunk
            ;; referencing the letfn-bound mapi is the ordinary case.
            ;; The constraint applies only to a literal created
            ;; DURING the initialisation, which is this fn itself.
            *letrec-binders* #{}
            *fnsrc-def-init?* false
            *in-fn?* true]
    (mapv (fn [a]
            (with-shadowed (cond-> (:params a) (:rest a) (conj (:rest a)))
              #(emit-site-clause emit a)))
          arities)))

;; the self-calls' placeholder head, now that the body is known (*self-wrap*)
(defn- fill-self-wrap [clauses self-wrap]
  (if self-wrap
    (let [tok (:tok self-wrap)
          unsafe? @(:unsafe self-wrap)
          rd-from (str "(" tok "r)")
          rd-to (if unsafe? "(virtual-register 2)" "0")
          entry-from (str "(" tok "e)")
          entry-to (if unsafe? site-entry "0")
          wr-from (str "(" tok "w ")
          wr-to (if unsafe? "(set-virtual-register! 2 " "(begin ")
          fix (fn [x] (if (string? x)
                        (-> x (str/replace rd-from rd-to) (str/replace wr-from wr-to)
                            (str/replace entry-from entry-to))
                        x))]
      (mapv (fn [c] (mapv fix c)) clauses))
    clauses))

;; Clojure's exact fixed arity wins over a variadic arity that also accepts
;; the count; Chez's case-lambda takes the FIRST clause that accepts, so a
;; variadic clause declared before a colliding fixed one shadows it, and a
;; call that the JVM routes to the fixed arity lands in the variadic one.
;;
;; A fixed arity can never exceed the variadic threshold (the JVM rejects
;; that outright: "Can't have fixed arity function with more params than
;; variadic function") nor equal another fixed arity, so the only legal
;; overlap is equality -- exactly the case the JVM resolves toward the fixed
;; clause. Fixed clauses first and the single variadic clause last therefore
;; reproduces JVM selection on every legal input.
;;
;; Reordered on the EMITTED clauses only: `arities` keeps declared order for
;; :arglists and the variadic registration below, and emitting in the
;; original order leaves label allocation (the jfn$/fnvar names) untouched.
;; From here on a variadic clause, if there is one, is LAST in `clauses`.
(defn- fixed-clauses-first [clauses arities]
  (let [variadic? (mapv (fn [a] (boolean (:rest a))) arities)
        fixed     (keep-indexed (fn [i c] (when-not (nth variadic? i) c))
                                clauses)]
    (into (vec fixed)
          (keep-indexed (fn [i c] (when (nth variadic? i) c)) clauses))))

;; Gambit's case-lambda expander (lib/_nonstd.scm ##case-lambda, 4.9.7
;; and 4.9.8) appends the rest parameter to the generated lambda's formals
;; only when some clause has OPTIONAL parameters — and the two-clause fn
;; (fn ([x y] …) ([x y & more] …)) has none: both clauses require exactly
;; two. Its dispatch still reads the rest variable, so every call fails
;; with "Unbound variable: #:gN" (bit-and, bit-or and four more seed fns
;; were dead that way; gambitunbound reports the uninterned names). On
;; that target the two clauses are emitted as the one rest lambda the
;; macro should have produced: an empty rest is the fixed arity. Same
;; behaviour under jolt-apply's boxed lazy rest (a one-element list, so
;; the variadic body's jolt-rest-seq unwraps it). Nothing else changes —
;; a third clause, or a variadic with more required params, expands fine.
;; The reorder above put the fixed clause first and the variadic one
;; last, whichever order they were declared in, so the clauses are read
;; by that position.
(defn- gambit-merged-lambda [clauses arities]
  (when (and (= :gambit (target)) (= 2 (count arities)))
    (let [[a b] arities
          fixed (cond (and (:rest a) (not (:rest b))) b
                      (and (:rest b) (not (:rest a))) a)
          variadic (if (= fixed a) b a)]
      (when (and fixed (= (count (:params fixed)) (count (:params variadic))))
        (let [fbody (nth (nth clauses 0) 1)
              [vformals vbody] (nth clauses 1)
              fps (map munge-name (:params fixed))
              vps (map munge-name (:params variadic))
              fbody (if (= fps vps)
                      fbody
                      (str "(let (" (str/join " " (map (fn [f v] (str "(" f " " v ")")) fps vps))
                           ") " fbody ")"))]
          (str "(lambda " vformals
               " (if (null? " (munge-name (:rest variadic)) ") " fbody " " vbody "))"))))))

;; A ^:once fn (the reference's lazy-seq thunk) lets go of what it captured
;; as it runs: the reference's compiler nulls a once-fn's closed-over
;; fields at their last use. Here the captures ride in one box the closure
;; holds; the body copies them into locals and empties the box first
;; thing, and Chez frames keep only live values, so each is released at
;; its last use (the box empties to nil, which is what a rerun after a failure
;; then sees, as the reference's cleared locals are). A plain rebinding would not do -- the optimizer
;; propagates (let ((x x)) ...) straight back to the closure's slot.
;; Without it a thunk that walks a source -- for's :when loop, which keeps
;; the closure alive for its step fn -- pinned the head of the source for
;; the whole walk (3M skipped elements out of a 256MB heap the JVM does
;; in 96MB). The tag lets the image read a boxed closure's captures
;; (state-image.ss image-flat-free-values, image-once-box-names).
(defn- with-once-locals [clauses once]
  (if once
    (let [once-env (:env once)
          once-ps (:ps once)
          once-marked (:marked once)
          ref (if (and once-marked (= :chez (target))) "jolt-once-ref" "vector-ref")
          binds (apply str (map-indexed (fn [i p] (str "(" p " (" ref " " once-env " " (inc i) "))")) once-ps))
          ;; a few slots cleared inline; a bigger box by the runtime loop
          ;; a marked body releases each at its last use; an
          ;; unmarked (multi-arity) one all on entry
          clear (cond
                  once-marked ""
                  (<= (count once-ps) 4)
                  (apply str (map (fn [i] (str "(vector-set! " once-env " " (inc i) " jolt-nil) ")) (range (count once-ps))))
                  :else (str "(jolt-once-clear! " once-env ") "))]
      (mapv (fn [c] [(nth c 0) (str "(let (" binds ") " clear (nth c 1) ")")])
            clauses))
    clauses))

(defn- clauses-lambda [clauses gambit-merge]
  (cond
    (= 1 (count clauses))
    (let [c (first clauses)] (str "(lambda " (nth c 0) " " (nth c 1) ")"))
    gambit-merge gambit-merge
    :else
    (str "(case-lambda "
         (str/join " " (map (fn [c] (str "(" (nth c 0) " " (nth c 1) ")")) clauses))
         ")")))

;; The lambda for the emitted clauses, with the identity capture and the ^:once
;; box around it.
;; The capture must stay LIVE. Chez removes a dead one and the sharing
;; comes back — measured for a dead reference, a captured value used
;; through begin, an assigned variable and a captured fresh pair, all of
;; which went back to eq?. A branch on an assigned top-level cannot be
;; folded, so the reference survives; jolt-fn-identity-probe is never
;; true, so no arity's behaviour changes. Body stays in tail position.
;; Wrapping in a let keeps Chez's procedure naming — it looks through the
;; let, so `#<procedure inner>` still reports, which the source registry
;; and native backtrace frames depend on. Verified before relying on it.
(defn- fn-lambda [clauses arities id-nm once]
  (let [clauses (if id-nm
                  (mapv (fn [c]
                          [(nth c 0)
                           (str "(if jolt-fn-identity-probe " id-nm " " (nth c 1) ")")])
                        clauses)
                  clauses)
        clauses (fixed-clauses-first clauses arities)
        gambit-merge (gambit-merged-lambda clauses arities)
        clauses (with-once-locals clauses once)
        lambda (clauses-lambda clauses gambit-merge)
        lambda (if id-nm
                 (str "(let ((" id-nm " jolt-fn-identity-seed)) " lambda ")")
                 lambda)]
    (if once
      (str "(let ((" (:env once) " (vector " (:tag once) " " (str/join " " (:ps once)) "))) " lambda ")")
      lambda)))

;; Record a registered literal's source row, and give it a MAKER when it can
;; have one: one (lambda (free…) <the literal>) that this site then calls, so
;; the closure comes from a code object the image can reach.
;;
;; Why: writing a closure to an image needs its captured values, and
;; those are read out of the live closure. Chez hands them back by
;; POSITION; the NAMES that say which is which live in inspector
;; information, which a release build does not generate — it costs
;; +117% on the compiled prelude, for a debugging model of every
;; procedure, to name the captures of a few hundred. So `jolt run`
;; refused every closure clojure.core makes (cycle, repeat, partial,
;; comp) while a default app build, which does generate it, wrote them
;; fine. The position order is not the source order and is not ours to
;; predict.
;;
;; A maker settles it without inspector information: every instance of
;; a site shares one code object, so the layout is a property of the
;; code and identical across instances. The image calls the maker once
;; with distinct sentinels, sees which position each landed in, and
;; reads every later instance through that permutation. The cost is one
;; closure per site at first dump and one call per closure creation.
;;
;; A SPLICED copy keeps the old emission: its captures no longer stand
;; in one-to-one correspondence with the source's free names (a binder
;; was renamed, an argument was folded to a constant), which is what
;; :live-names records, so there is no honest parameter list to give a
;; maker. Those still need inspector information, which the builds that
;; splice (an app build, not the seed) generate by default.
;;
;; A named literal gets the same treatment as an anonymous one, for the same
;; reason — a letfn-bound fn that a lazy-seq thunk closes over is exactly what
;; map-indexed, distinct and tree-seq capture.
(defn- register-fn-literal [node nm src-ns inner]
  (let [frees (:free-names node)
        lives (:live-names node)
        cls (if (:method node) [(:class node) (:method node)] (:class node))
        ;; a top-level literal that closes over nothing is what the runtime
        ;; specializer recompiles and inlines (#1861), from text that reads
        ;; back with no positions: its positions ride alongside
        pos (when (and (nil? *psite-owner*) (empty? frees) (nil? lives)
                       (not= :gambit (target)) (not (seed-mint?)))
              (when-let [t (fnsrc-pos-table (:src-form node))]
                [(or (fnsrc-pos-file (:src-form node))
                     (let [p (:pos node)] (when (map? p) (:file p))))
                 t]))]
    (swap! *fnsrc-regs* conj [nm (:src-form node) src-ns frees lives cls pos])
    (if (maker-site? node) (fnsrc-maker-site nm (ir/site-names node) inner) inner)))

;; A named fn references itself by name — the analyzer binds that name as a
;; :local in the body. letrec makes the name visible to the lambda.
;; The qualified binding is what Chez reports for the frame; the short alias
;; is what the body's self-calls emit (*known-procs* is keyed on it). Both
;; are letrec* bindings so the alias is in scope INSIDE the lambda — an
;; alias bound by an enclosing `let` is not, and a self-recursive body then
;; references an unbound name. letrec* also fixes the order: the alias is
;; initialised right after the lambda exists and long before any call.
;; the letrec BODY is where a variadic fn registers (REG, its fixed count), so
;; the binding still holds the bare lambda and Chez keeps the frame name.
;; ME, a defn's self-call guard variable (session *defn-self*), is bound last,
;; in the same letrec*, so each fn the form makes has its own.
(defn- bind-named-fn [node lambda qname fnsrc-nm src-ns reg me]
  (let [m (munge-name (:name node))
        ret (if reg (str "(jolt-register-variadic-literal! " reg " " m ")") m)
        mb (if me (str " (" me " #f)") "")]
    (cond
      qname
      (str "(letrec* ((" qname " " lambda ") (" m " " qname ")" mb ") " ret ")")
      ;; a registered inner literal: the lambda sits in the UNIQUE binding
      ;; (that is what names the procedure), the short name aliases it
      fnsrc-nm
      (register-fn-literal node fnsrc-nm src-ns
                           (str "(letrec* ((" fnsrc-nm " " lambda ") (" m " " fnsrc-nm ")" mb ") "
                                ret ")"))
      me
      (str "(letrec* ((" m " " lambda ")" mb ") " ret ")")
      :else
      (str "(letrec ((" m " " lambda ")) " ret ")"))))

;; An anonymous literal. System namespaces, a def's direct init, and ad-hoc fns
;; (contagion clones) have no FNSRC-NM and keep the old emission byte-identical:
;; a bare lambda named by the enclosing define, or the fnvar ANON-LABEL for an
;; anon variadic (see emit-fn on why the lambda must sit in the binding
;; position).
;; A non-system anon literal is bound letrec under its globally unique name so
;; Chez reports that name through the inspector ((io 'code) 'name), and its
;; source form + defining ns + free locals are registered for the image. The
;; variadic registration stays in the letrec BODY so the binding holds the
;; bare lambda and the name survives (same constraint as the named path).
;; The ns is the one the FORM was written in. For a literal the analyzer
;; produced that is the namespace being compiled; for one the inline pass
;; copied here it is the callee's (:src-ns), and compiling the callee's
;; text in this namespace would resolve its private and aliased names
;; against the wrong map. :live-names says what each source free name
;; became in this copy (a renamed local, or a constant with no capture
;; left) — absent for a literal that was not spliced.
;; QNAME, a def's direct init at run time, is the frame name of the var, as a
;; defn's is: nothing else names the procedure there.
(defn- bind-anon-fn [node lambda qname fnsrc-nm src-ns variadic-fixed anon-label]
  (cond
    qname
    (str "(letrec ((" qname " " lambda ")) "
         (if variadic-fixed
           (str "(jolt-register-variadic-literal! " variadic-fixed " " qname ")")
           qname)
         ")")
    (and (not fnsrc-nm) anon-label)
    (str "(let ((" anon-label " " lambda ")) "
         "(jolt-register-variadic-literal! " variadic-fixed " " anon-label "))")
    (not fnsrc-nm) lambda
    :else
    (register-fn-literal node fnsrc-nm src-ns
                         (if variadic-fixed
                           (str "(letrec ((" fnsrc-nm " " lambda ")) "
                                "(jolt-register-variadic-literal! " variadic-fixed " " fnsrc-nm "))")
                           (str "(letrec ((" fnsrc-nm " " lambda ")) " fnsrc-nm ")")))))

;; A lowering that must run one step of a literal's body in a procedure of its
;; own binds this to an atom holding {:rewrite f}. The first fn literal emitted
;; takes it, and when the literal has a single fixed arity and no ^:once box it
;; also emits (f arity) as a step through this same clause emission: the site
;; entry and each call's restore and marker are the literal's, and the step is
;; bound under the literal's frame name. The atom then holds {:step lambda}, so
;; a throw from the step reports what the same throw from the literal would.
(def ^:dynamic *step-variant* nil)

(defn- claim-step-variant []
  (when-let [sink *step-variant*]
    (when-let [rewrite (:rewrite @sink)]
      (reset! sink {})
      [sink rewrite])))

(defn- emit-step-variant [[sink rewrite] emit arities self {:keys [site frame self-wrap]}]
  (let [variant [(rewrite (first arities))]
        clauses (fill-self-wrap (emit-fn-clauses emit variant self site frame nil self-wrap)
                                self-wrap)
        lambda (fn-lambda clauses variant nil nil)]
    (reset! sink {:step (if frame (str "(letrec ((" frame " " lambda ")) " frame ")") lambda)})))

(defn- maybe-emit-step-variant [variant once emit arities self info]
  (when (and variant (not once)
             (= 1 (count arities)) (not (:rest (first arities))))
    (emit-step-variant variant emit arities self info)))

(defn- fn-variadic-fixed [arities]
  (some (fn [a] (when (:rest a) (count (:params a)))) arities))

(defn- fn-frame-info [node def-init? once? self]
  (let [qname (when-let [nm (and *qualifying-ns* def-init?
                                 (or self (some-> *fnsrc-def* munge-name)))]
                (str (munge-name *qualifying-ns*) "/" nm))
        src-ns (or (:src-ns node) *fnsrc-ns*)
        fnsrc-nm (fn-registry-name node def-init? src-ns)
        site (or qname (when self (or fnsrc-nm self)))
        id-nm (when (and (not once?) (empty? (:free-names node))) (fresh-label "_fnid$"))
        self-wrap (when (and self (trace-frames?))
                    {:tok (fresh-label "_srself$") :unsafe (atom false)})]
    {:qname qname :src-ns src-ns :fnsrc-nm fnsrc-nm :site site
     :frame (or site fnsrc-nm) :id-nm id-nm :self-wrap self-wrap}))

;; A fn with a variadic arity records that arity's FIXED param count, so
;; jolt-apply can hand it a lazy rest instead of realizing the tail. The count is
;; recorded rather than read back from procedure-arity-mask, which cannot recover
;; it: (fn ([a] …) ([a b & r] …)) accepts {1,2,3,…}, so the mask says 1 where the
;; variadic arity's fixed count is 2.
;;
;; The registration must NOT wrap the lambda expression: Chez names a procedure
;; after the variable it is bound to, and only when the lambda sits directly in
;; the binding position. Moving it into argument position leaves the procedure
;; unnamed, which silently unmaps its native backtrace frame from the source
;; registry (build-smoke's app.core/-main frame). So register AFTER the binding,
;; in the letrec body, where the name survives:
;;   (letrec ((m (lambda …))) (jolt-register-variadic-literal! N m))   name = m
;;   (letrec ((m (jolt-register-variadic-literal! N (lambda …)))) m)   name = #f
;; An ANONYMOUS fn has no binding of its own — it is emitted bare so the
;; enclosing (define jv$ns/name …) names it — so its def registers the sibling
;; call instead (emit-def-cached), and *variadic-reg-suppressed?* tells this fn
;; to leave it alone.
(defn- bind-fn-lambda [node lambda qname fnsrc-nm src-ns arities me]
  (let [variadic-fixed (fn-variadic-fixed arities)
        reg-here? (and variadic-fixed (not *variadic-reg-suppressed?*))]
    (if (:name node)
      (bind-named-fn node lambda qname fnsrc-nm src-ns (when reg-here? variadic-fixed) me)
      ;; a bare anonymous variadic fn still needs a binding to register through;
      ;; nothing maps its frame, so a fresh label costs no backtrace fidelity.
      (bind-anon-fn node lambda qname fnsrc-nm src-ns (when reg-here? variadic-fixed)
                    (when reg-here? (fresh-label "fnvar"))))))

;; The specializer owner a literal's body emits under (session *psite-owner*).
;; Only the OUTERMOST literal of a top-level form can own: its procedure is made
;; once, when the form loads, so a recompiled one can take its place where it
;; was installed. It must close over nothing -- the recompile has the source
;; alone -- and not be a def's direct init, which the define names. A
;; specializer recompile names the owner it is recompiling (:psite-owner), so
;; the new code's sites keep reporting to it.
(defn- psite-owner-for [node def-init? fnsrc-nm]
  (cond
    (some? *psite-owner*) *psite-owner*
    (:psite-owner node) (:psite-owner node)
    (and fnsrc-nm (not def-init?) (some? (:free-names node)) (empty? (:free-names node))) fnsrc-nm
    :else :none))

(defn- emit-fn-form [emit node outside-fns?]
  (let [;; a def's DIRECT anonymous init is named by its define, so it keeps the
        ;; bare lambda; *fnsrc-def-init?* is set only around that init's emission
        ;; and cleared for the body below, so a nested literal isn't mistaken for it.
        def-init? *fnsrc-def-init?*
        arities (:arities node)
        ;; a named fn binds its own name as a known-procedure local across ALL
        ;; arities, so self-calls emit directly rather than via jolt-invoke.
        self (when-let [nm (:name node)] (munge-name nm))
        ;; When *qualifying-ns* is set (the :def runtime-eval path), a def's
        ;; DIRECT named init binds its letrec under a qualified name (ns/name) so
        ;; Chez reports a unique per-var frame name — the source registry's key
        ;; for the def. A nested named literal is not the var's root: it binds
        ;; under its registry label below, on this path as on every other. Bound
        ;; under ns/name too, it was never registered (the qualified branch
        ;; skipped registration), so a closure over a letfn-bound fn dumped from
        ;; a build and refused from a `jolt run` session; and two defs' inner
        ;; `mapi`s shared one frame name that read as a var named mapi.
        ;;
        ;; the unique name is allocated BEFORE the arity bodies emit, so an
        ;; enclosing literal numbers ahead of the literals nested inside it
        ;; (document order — jfn$ns/def$0 is the outermost)
        ;;
        ;; Chez shares ONE closure object across every evaluation of a lambda
        ;; with no free variables, where Clojure allocates a fresh fn each time.
        ;; Observable, and real code depends on the Clojure answer: malli keys a
        ;; cache on validator closures (two :? branches collided, backtracking
        ;; died, m/validate returned false), and jolt's own fn meta is keyed on
        ;; the procedure, so with-meta leaked between unrelated fns.
        ;;
        ;; So such a lambda is given something to capture (id-nm). Only a literal
        ;; that is EVALUATED REPEATEDLY needs it: a def's direct init runs once,
        ;; as does the outermost fn of a form with no loop, a registered method
        ;; say, so its single shared instance is already the only one there will
        ;; ever be, and two distinct fn forms never share with each other.
        ;;
        ;; :free-names absent means the analyzer did not compute it (a node a pass
        ;; built), not that there are none — so absent is treated as "might be
        ;; shared" and gets the capture. Wrong only in costing a fn that already
        ;; allocated.
        {:keys [qname src-ns fnsrc-nm site frame id-nm self-wrap] :as info}
        (fn-frame-info node def-init? (or def-init? outside-fns?) self)
        ;; claimed before the bodies emit, so no nested literal takes it
        variant (claim-step-variant)
        once (fn-once-box node arities)
        owner (psite-owner-for node def-init? fnsrc-nm)
        dv (and self (:defn-var node))
        ;; a ^:dynamic defn's self-call reads the var like any call (nil)
        ds (cond (nil? dv) *defn-self*
                 (nth dv 2) nil
                 :else {:ns (nth dv 0) :name (nth dv 1) :proc self :arities arities
                        :me (fresh-label "_me$") :used (atom false)})
        clauses (binding [*psite-owner* owner *defn-self* ds]
                  (emit-fn-clauses emit (or (:marked once) arities) self site frame (:clears once) self-wrap))
        clauses (fill-self-wrap clauses self-wrap)
        ;; a step variant is bound away from the fn's letrec, where :me is not
        _ (binding [*psite-owner* owner *defn-self* nil]
            (maybe-emit-step-variant variant once emit arities self info))
        lambda (fn-lambda clauses arities id-nm once)
        me (when (and dv ds @(:used ds)) (:me ds))]
    (bind-fn-lambda node lambda qname fnsrc-nm src-ns arities me)))
(defn emit-fn [emit node]
  (emit-in-fn-pool (fn [outside-fns?] (emit-fn-form emit node outside-fns?))))

;; The method is hoisted out of the scope around the reify, so it captures every
;; name its code reads there, those only a nested literal's site reads among them.
(defn- reify-arity [a]
  (assoc a :captures (tree/emitted-free-names {:op :fn :arities [a]})))

(defn- bind-reify-env [index a]
  (if (empty? (:captures a))
    a
    (let [receiver (munge-name (first (:params a)))
          env (str "(jreify-env " receiver ")")
          tmp (fresh-label "_re$")
          binds (if (= 1 (count index))
                  (str "(" (munge-name (first (:captures a))) " " env ")")
                  (str "(" tmp " " env ")"
                       (apply str (map (fn [nm]
                                         (str " (" (munge-name nm) " (vector-ref " tmp " " (get index nm) "))"))
                                       (:captures a)))))]
      (assoc a :reify-bindings binds))))

;; A reify method always receives its instance as the first parameter. Compile
;; it once with captures read from there. A new instance then needs only the
;; values, not a vector of freshly allocated method closures.
(defn- emit-reify-site [emit shape methods]
  (let [methods (mapv #(update % :arities (fn [as] (mapv reify-arity as))) methods)
        names (vec (sort (into #{} (mapcat :captures) (mapcat :arities methods))))
        index (zipmap names (range))
        procs (binding [*array-vecs* {} *self-recs* {} *proven-recs* {} *known-procs* {} *defn-self* nil
                        *letrec-binders* #{} *psite-owner* :none *fnsrc-def-init?* false
                        *sentinel-catches* {} *step-variant* nil]
                (mapv (fn [m]
                        (emit-fn emit (assoc m :free-names []
                                             :arities (mapv #(bind-reify-env index %) (:arities m)))))
                      methods))
        layout (hoist-const-per-site
                 (str "(reify-site-layout-closed " shape " (vector " (str/join " " procs) "))"))
        env (case (count names)
              0 "#f"
              1 (munge-name (first names))
              (str "(vector " (str/join " " (map munge-name names)) ")"))]
    (str "(make-reified-closed " layout " " env ")")))

;; Only the macro's load-time reify shape has a stable method layout. Leave
;; with-meta around the result as an ordinary call, including under with-redefs.
;; One outside every fn runs once, so its layout is made where it stands.
(defn emit-closed-reify [emit node]
  (let [f (:fn node)]
    (when (and (= "make-reified-at" (:name f)) (= :var (:op f))
               (= "clojure.core" (:ns f)) (= :chez (target))
               (or *const-pool* *fn-pool*) (var-cache?) (not *dbg-scope*)
               (not *once-clears*))
      (let [[shape & methods] (:args node)
            site (:fn (:expr shape))]
        (when (and (= :load-time-value (:op shape))
                   (= "reify-site-shape" (:name site))
                   (or (= :host (:op site)) (= "jolt.host" (:ns site)))
                   (every? (fn [m] (and (= :fn (:op m)) (not (:once m)) (not (:name m))
                                        (every? #(seq (:params %)) (:arities m))))
                           methods))
          (emit-reify-site emit (emit shape) methods))))))

;; The casts the :coerce arm lowers on a proven double, each with the suffix
;; of its window constants (converters.ss: jolt-cast-lo-<s> / jolt-cast-hi-<s>).
;; The unchecked casts share the checked ones' windows: inside the window the
;; two agree, and outside it the helper does the saturating. The same seven
;; strings as jolt.passes.numeric's lowered-cast-fns.
(def ^:private cast-window-suffix
  {"jolt-long-cast" "long" "jolt-unchecked-long" "long"
   "jolt-int-cast" "int" "jolt-unchecked-int" "int"
   "jolt-short-cast" "short" "jolt-byte-cast" "byte" "jolt-char" "char"})

;; What a cast of a value the JVM holds primitive (:prim-arg) calls, where RT's
;; primitive overload differs from its Object one (converters.ss): the double's and
;; the float's for the checked integer casts and char, the long's for float. The
;; unchecked casts have no check to differ on.
(def ^:private cast-prim-entry
  {"jolt-byte-cast" "jolt-byte-cast-prim" "jolt-short-cast" "jolt-short-cast-prim"
   "jolt-int-cast" "jolt-int-cast-prim" "jolt-long-cast" "jolt-long-cast-prim"
   "jolt-char" "jolt-char-prim" "jolt-float" "jolt-float-prim"})
(defn- cast-entry [node]
  (if (:prim-arg node)
    (get cast-prim-entry (:cast-fn node) (:cast-fn node))
    (:cast-fn node)))

;; A coercion the inference placed at a typed boundary.
(defn emit-coerce-node [emit node]
  (let [e (emit (:expr node))]
    (cond
      (and (:fl-arg node) (contains? cast-window-suffix (:cast-fn node)))
      (let [t (fresh-label "_fa$")
            s (get cast-window-suffix (:cast-fn node))
            lane (str "(flonum->fixnum " t ")")]
        (str "(let ((" t " " e "))"
             " (if (and (" (unsafe-prefix) "fl>=? " t " jolt-cast-lo-" s ")"
             " (" (unsafe-prefix) "fl<=? " t " jolt-cast-hi-" s "))"
             " " (if (= "jolt-char" (:cast-fn node)) (str "(integer->char " lane ")") lane)
             " (" (cast-entry node) " " t ")))"))
      ;; (long x) and (unchecked-long x) both hand a fixnum back
      ;; unchanged, and a fixnum is what a loop counter or a char code
      ;; point is: test it here so the common case is a type check,
      ;; not a call. The helper still owns every other operand.
      (contains? #{"jolt-long-cast" "jolt-unchecked-long"} (:cast-fn node))
      (let [t (fresh-label "_lc$")]
        (str "(let ((" t " " e ")) (if (fixnum? " t ") " t " (" (cast-entry node) " " t ")))"))
      ;; (double x) hands a flonum back unchanged: the same type check first.
      ;; It is also the cast on each arithmetic use of a ^double let/loop local
      ;; (jolt.passes.numeric dcast-args), where the value usually is one.
      (= "jolt-double" (:cast-fn node))
      (let [t (fresh-label "_dc$")]
        (str "(let ((" t " " e ")) (if (flonum? " t ") " t " (jolt-double " t ")))"))
      ;; a float cast whose value an fl op takes (:fl-unbox, numeric
      ;; pass) hands it the double it widens to, never building the jfloat
      (and (:fl-unbox node) (contains? #{"jolt-float" "jolt-unchecked-float"} (:cast-fn node)))
      (str "(" (cast-entry node) "->flonum " e ")")
      (:cast-fn node) (str "(" (cast-entry node) " " e ")")
      (= :double (:kind node)) (if (flonum-node? (:expr node)) e (emit-nhint-coerce :double e))
      (= :long (:kind node)) (emit-nhint-coerce :long e (boolean (:return? node)))
      :else e)))

(ns jolt.backend-scheme.session
  "The emit session the Scheme back end reads as it lowers a form: the
  compilation unit's mode flags — prelude, direct-link, seed mint, var cache,
  target, tracing, source registration, debug locals — the record shapes and
  clone sites published on it, the gensym counter, the direct-link registries,
  and the thread-bound dynamic context an emit establishes for its children:
  tail position, recur target, known procedures, trace sites, callsite
  tables, debug-local scopes. The setters the drivers call by name stay in
  jolt.backend-scheme."
  (:require [clojure.string :as str]
            [jolt.host
             :refer [inline-enabled? var-dynamic? var-root-callable? var-linked?]]
            [jolt.passes.types :as types]
            [jolt.backend-scheme.names :refer [chez-str-lit dl-fqn munge-name target-prims]]))

;; The current compilation-unit context (jolt.passes.types unit). ALL emit-session
;; state — the mode flags, the direct-link name registries, the record-ctor shape
;; registry, the gensym counter and the per-site cache cells — lives on it, read
;; here because the emitter threads no unit. The pointer lives in jolt.op-registry
;; (the leaf) so the passes reach the same unit — jolt.passes.inline can't require
;; the back end (a cycle). A driver publishes the unit (set-emit-unit!); `cur` lazily
;; installs a fresh one so a bare emit never reads nil. `current-unit` is the public
;; entry run-passes uses to share this one unit as its inference context too.
(defn cur [] (or @jolt.op-registry/current-unit-box
                  (let [u (types/new-unit)] (reset! jolt.op-registry/current-unit-box u) u)))

;; PRELUDE MODE. The default (subset) mode rejects any clojure.core ref
;; that isn't a native-op — a clean "out of subset" signal for user-facing `-e`.
;; When emitting clojure.core ITSELF as a prelude, core fns reference each other
;; constantly; those lower to var-deref (resolved at runtime).
(defn prelude-mode? [] @(:prelude-mode? (cur)))

;; DIRECT-LINK MODE. Off for ordinary runs, the seed mint, and `-e`/repl/load-string
;; (open world — vars are redefinable). `jolt build` (release/optimized) flips it on
;; during app emission: a closed-world program whose set of defs is final, so an
;; app->app call binds to the def's Scheme binding directly, skipping the var-table
;; lookup and the generic jolt-invoke dispatch. Final in SHAPE, not in value — the
;; def is emitted linked, so a root write still reaches the binding (see
;; emit-def-cached); what the closed world freezes is an inlined body.
;; ...or the runtime compile spine is compiling one form under
;; *compiler-options* {:direct-linking true} (compile-eval.ss
;; jolt-direct-link-emit). That is a per-thread host flag, and the host's
;; inline-enabled? answers it: inlining follows linkage, so the two are the same
;; question there, and the unit flag stays what a build or the seed mint set.
(defn direct-link? [] (or @(:direct-link? (cur)) (inline-enabled? nil)))
;; When true under direct-link mode (lazy app units in `jolt build`), calls
;; inside this namespace still direct-link to already-defined eager/core vars
;; and inline passes still run, while this namespace's own top-level defs emit
;; unlinked (`def-var-plain!`/`def-var-with-meta!`) and do not register in
;; `:direct-link-defined`/`:direct-link-fns`, so external callers route through
;; the var cell and transparently trigger lazy unit loading.
(defn emit-unlinked-defs? [] @(:emit-unlinked-defs? (cur)))

;; SEED-MINT MODE. bootstrap.ss mints clojure.core and the compiler with
;; direct-link ON — a core->core call applies the callee's jv$ binding, one
;; top-level load in place of var-cell-deref + jolt-invokeN — and this flag says
;; the emission is the SEED, which differs from a `jolt build` in that the
;; seed-callable arm of emit-invoke is off, because the seed vars that arm would
;; hoist are the ones being emitted. (Both bind a top-level def with
;; def-var-linked! (rt.ss), which keeps the var's root and the jv$ binding one
;; value under redefinition.) Nothing is spliced: the inline pass reads the host
;; contract's direct-link flag, which the mint leaves off, so a minted core is
;; direct-called and still redefinable, as JVM Clojure's direct-linked core is
;; not.
(defn seed-mint? [] @(:seed-mint? (cur)))

;; Cache a resolved var cell in a per-site cell so a non-direct-linked var
;; reference skips the name lookup (string-append + hash) after the first use.
;; OFF during the seed mint (the seed must stay a byte-fixpoint, and caching the
;; compiler's own refs shifts the gensym-numbered cell names every pass); the
;; runtime eval path turns it on for user code, where it's the big win.
(defn var-cache? [] @(:var-cache? (cur)))

;; The emission target, and its unsafe-op prefix from the per-target table
;; (names.clj target-prims, where a port adds its entry): all seven emission
;; sites that write a #3% unsafe variant derive it from here + the safe op name.
(defn target [] @(:target (cur)))
(defn unsafe-prefix [] (get-in target-prims [(target) :unsafe-prefix]))

;; contagion clone sites (jolt devirt-gated fl* contagion for :num fields): a set of
;; "tag|proto|method" keys for impls whose body has a :num field beside a proven
;; :double operand — worth a contagion-specialized clone at the devirt site. It lives
;; on the compilation unit (:clone-sites), populated by a whole-program pre-pass
;; (contagion-prepass!) so the devirt-site resolution can consult it regardless of emit
;; order; nil in non-WP builds. The emit-time reader reaches it through the emit-unit
;; pointer (emit threads no unit) — nil off the optimize path, so clone-site? is false
;; and the non-specialized path stays byte-identical.
(defn clone-site-key [tag proto method] (str tag "|" proto "|" method))
(defn clone-site? [tag proto method]
  (when-some [u @jolt.op-registry/current-unit-box]
    (let [cs @(:clone-sites u)] (and cs (contains? cs (clone-site-key tag proto method))))))

;; Record-ctor shapes ("ns/->Name" -> {:fields (:k ..) :type tag}): the direct
;; fixed-arity ctor call emit-invoke recognizes reads the SAME record shapes the
;; inference installed on the unit (set-record-shapes!) — one registry, not a
;; separate backend copy. run-passes shares one unit for inference and emit, so it
;; is populated before each form's emit.
(defn ctor-shapes [] (get @(:config (cur)) :record-shapes))
;; the shape of the record whose class tag is CLASS ("ns.Name"), or nil — what a
;; (Name. …) constructor call names, where (->Name …) names the shape's key
(defn record-shape-for-class [class]
  (when (string? class)
    (some (fn [e] (let [s (val e)] (when (and (= class (get s :type)) (not (get s :lazy))) s))) (ctor-shapes))))

;; Tail-frame tracing (JOLT_TRACE): a TAIL CALL SITE stores its static
;; ('ns/fn' . line) pair in the site vreg — one store, no allocation, nothing
;; in a fn prologue (R4, bead jolt-hm1p) — and every call site registers its
;; static callee in the callsite tables at def load, from which the reporter
;; reconstructs TCO-erased chains. OFF during the seed mint (byte-determinism);
;; compile-eval.ss turns it on for runtime-eval'd user code and build.ss for
;; `jolt build` output, both honoring JOLT_TRACE=0.
(defn trace-frames? [] @(:trace-frames? (cur)))

;; The line an :invoke node sits on, or nil. The analyzer stamps :pos on every call
;; form the reader gave a position to; a macro-built form carries none.
(defn node-line [node]
  (let [p (:pos node)] (when (map? p) (:line p))))

;; Under tracing, emit an inline Chez block comment #|L<line>|# right before every
;; call: a frame's source object gives a byte offset into the generated .scm, and
;; scanning back for the nearest marker recovers the ORIGINAL clj line
;; (source-registry.ss jolt-marker-line-at-offset). Must be a block comment — a
;; `;;` comment would comment out the rest of the one-line top-level form. R2
;; (bead jolt-knn8): the per-call (jolt-site! LINE) fixnum store is GONE — non-tail
;; code now compiles with no per-call instrumentation at all, so a continuation
;; names a non-tail frame with its exact line for free (a non-tail call now only
;; puts the site slot back when it returns, emit-call). The ('ns/fn' . line) PAIR
;; the innermost-frame splice needs is stored only by TAIL call emissions
;; (sited-tail-call / the :throw case), there AFTER the operands are temp-bound.
;; A pair now survives its chain's return, so the reporter validates the splice
;; against the compile-time callsite table (*callsites* / jolt-register-callsite!)
;; before accepting it (source-registry.ss jolt-site-splice?).
;; A node the inline pass copied out of another fn carries :inline-chain — the
;; logical frames between it and the physical fn it ended up in, innermost first
;; (jolt.passes.inline stamp-inline). The marker carries the whole chain, so the
;; reporter can name a spliced site after the fn it came from and still show every
;; call site above it: a spliced callee has no procedure at runtime, so without
;; this its frame is named after whatever it was spliced into and located at a
;; line that fn does not contain.
(defn marker-safe-fqn? [q]
  (and (string? q)
       (not (or (str/includes? q "|") (str/includes? q "#") (str/includes? q "@")))))

;; "@<fqn>@<line>" per chain entry, innermost first — or nil when the chain is
;; absent or holds an fqn with one of the marker's own delimiters in it. A var
;; name may contain almost anything, and a `|`, `#` or `@` would either close the
;; block comment early (breaking the emitted Scheme) or split a field, so such a
;; site emits the plain marker: unattributed, exactly as before, never malformed.
(defn- inline-chain-suffix [node]
  (let [ch (get node :inline-chain)]
    (when (and (seq ch) (every? (fn [e] (marker-safe-fqn? (nth e 0))) ch))
      (apply str (map (fn [e] (str "@" (nth e 0) "@" (nth e 1))) ch)))))

;; Relative lines. A form compiled on the runtime load path emits its own
;; lines relative to the line it starts on, *unit-line-base* (compile-eval.ss
;; supplies it with the form; nil everywhere else: builds, the seed, Gambit), so
;; the same form emits the same text wherever it sits and the per-form compile
;; cache (loader.ss) still serves it after an edit above it moved it. A line
;; value stays an integer literal, the offset plus line-rel-flag, and whatever
;; reads it adds back the base the load binds as the unit runs
;; (values.ss jolt-unit-line); so it is relative only where its reader runs
;; during that load (hoist.clj line-text). A trace's line is a lowercase
;; #|l<k>|# marker, which the marker table resolves against the base the unit
;; registered with (source-registry.ss).
(def ^:dynamic *unit-line-base* nil)
;; true while emit-top-form is on the stack: a compile that starts then is
;; nested in another form's emit, and takes fresh emit state
;; (jolt.backend-scheme with-fresh-emit-state).
(def ^:dynamic *in-emit?* false)
(def line-rel-flag 1099511627776)
;; true inside a fn body: code there runs when the fn is called, after the load
;; that supplied the base
(def ^:dynamic *in-fn?* false)
;; true while the def whose call sites *callsites* collects registers them as it
;; loads: its site constants' lines may then be relative. *site-bases* collects
;; the site names that have one, and the def registers each name's base as it
;; loads (trace-callsite-reg), which a throw's snapshot resolves them against
;; (rt.ss jolt-site-snapshot).
(def ^:dynamic *callsites-at-load?* false)
(def ^:dynamic *site-bases* nil)
(defn marker-head [l]
  (if-let [b *unit-line-base*] (str "l" (- l b)) (str "L" l)))

(defn with-site [node s]
  (if-let [l (and (trace-frames?) (node-line node))]
    (str "#|" (marker-head l) (or (inline-chain-suffix node) "") "|# " s)
    s))
;; Is S, emitted code, an expression that runs, and not a name or a constant? One starts
;; with a parenthesis, or with the marker with-site writes before it.
(defn expression-text? [s] (or (str/starts-with? s "(") (str/starts-with? s "#|")))
;; NODE's call, whose operands BINDS, the text of a let*'s bindings, evaluates ahead of
;; it. The calls among them carry markers of their own, so the call takes its line again:
;; the nearest marker behind it would be the last operand's.
(defn with-operands [node binds call]
  (str "(let* (" binds ") " (with-site node call) ")"))

;; Source-map registration for a fn def: one hashtable insert at definition time,
;; no per-call cost, so a backtrace can name a frame ns/name (file:line) instead of
;; falling back to its bare Chez procedure name. On for runtime eval
;; (compile-eval.ss) — a `jolt run` trace reads the same as an AOT build's. OFF for
;; the seed mint (emit-image.ss): the record carries the def's absolute path, and
;; baking this machine's paths into prelude.ss would break the byte-fixpoint
;; everywhere else.
(defn source-reg? [] @(:source-reg? (cur)))
;; Debug locals (jolt.profile/instrument! :debug, #1464). Code compiled while it
;; is on keeps every fn's params and let-locals visible to its frame, so
;; jolt.debug/frames can read them off a throwable's captured continuation. Chez
;; 10.4 has no continuation attachments, so the locals travel the way the
;; _ss$/_so$ site slots do: in a variable the frame keeps live across its calls.
;;
;; Each scope binds a jolt-dbg chain record (rt.ss) in a fresh _dl$ variable — an
;; arity's params, each let binding (a catch's local is one), a loop iteration's
;; bindings — and *dbg-scope* names the innermost one while its body emits. Every tail leaf
;; is emitted NON-tail and followed by (keep-live _dl$N): the fn's frame then
;; exists while the leaf runs, so a tail throw keeps the frame it was thrown
;; from, and _dl$N is live across every call in the scope. recur stays a tail
;; jump (emit-recur). So debug-compiled code loses tail calls except recur, as on
;; the JVM. Off, nothing here emits a byte, so the seed mint is unchanged.
(defn debug-locals? [] (boolean (some-> (:debug-locals? (cur)) deref)))
;; Kept frames (jolt.profile/instrument! :frames, #2122): the tail-leaf half of
;; debug locals and nothing else. Every tail leaf in a fn body is emitted
;; non-tail and followed by (keep-live #f), which cp0 leaves in place, so the
;; fn's frame is on the stack while its last call runs and a stack sampler sees
;; the caller. No scope records, and recur stays a jump, so a loop runs at its
;; usual speed. Off, nothing emits a byte.
(defn keep-frames? [] (boolean (some-> (:keep-frames? (cur)) deref)))
(def ^:dynamic *dbg-scope* nil)
;; The analyzer's own locals (gen-name: _r$<prefix><n>, a raw catch value, a
;; destructured arg) are not the program's, so no scope record names them, and
;; neither does a bare (gensym), G__<n>, which is how destructure names the
;; whole of a destructured arg.
(defn dbg-hidden? [nm]
  (or (str/starts-with? nm "_r$")
      (and (str/starts-with? nm "G__") (> (count nm) 3)
           (every? (fn [c] (<= (int \0) (int c) (int \9))) (subs nm 3)))))
;; A scope record's constructor call: one name and value, or a vector of each.
(defn dbg-record1 [parent nm munged]
  (str "(jolt-dbg-new1 " (or parent "#f") " " (chez-str-lit nm) " " munged ")"))
(defn dbg-record [parent nms munged]
  (let [ps (remove (fn [p] (dbg-hidden? (nth p 0))) (map vector nms munged))]
    (str "(jolt-dbg-new " (or parent "#f") " (quote #(" (str/join " " (map (fn [p] (chez-str-lit (nth p 0))) ps)) "))"
         " (vector " (str/join " " (map (fn [p] (nth p 1)) ps)) "))")))
;; The def whose init is being emitted, as [fqn fn-node]. Its own root is not
;; this fn yet while it compiles (unbound, or the previous definition), so a
;; call to it from its body is checked against the arities it declares.
(def ^:dynamic *dl-self* nil)
;; While a defn's fn emits: {:ns :name :proc :me :used :arities}, the var it is
;; the root of, the Scheme name its letrec binds it under, and :me, a variable
;; bound beside it holding what the var's root is while it still holds this fn
;; (the fn, or the stand-in or arity wrapper around it), learned on the first
;; call. A call through that var compares the root with :me and calls :proc
;; directly when they agree, so self-recursion keeps a direct call and still
;; sees with-redefs, alter-var-root and a re-def. :used says a call did.
;; Nil for a ^:dynamic defn, whose self-call reads the var as any call does.
(def ^:dynamic *defn-self* nil)
(defn direct-linkable? [ns nm]
  (and (direct-link?) (contains? @(:direct-link-defined (cur)) (dl-fqn ns nm))
       ;; A form the runtime spine compiles direct-linked (the unit flag is off)
       ;; sees vars that live on after it: remove-ns / ns-unmap can drop the
       ;; cell the binding was linked to, so the live cell has to be linked now
       ;; -- or be the def being compiled, which links when it runs.
       (or @(:direct-link? (cur))
           (= (dl-fqn ns nm) (first *dl-self*))
           (some? (var-linked? nil ns nm)))
       ;; .setDynamic after the def: a binding has to reach this reference
       (not (var-dynamic? nil ns nm))))
;; A direct-linked var whose value is a fn literal — its binding is a Scheme
;; procedure, so a call site can apply it directly.
(defn direct-link-fn? [ns nm]
  (contains? @(:direct-link-fns (cur)) (dl-fqn ns nm)))
(defn- arities-admit? [f n]
  (some (fn [a] (if (:rest a) (>= n (count (:params a))) (= n (count (:params a)))))
        (:arities f)))
;; May a call with n args apply the var's jv$ binding as a procedure? Being a fn
;; when it was defined is not enough: the root can since have become a
;; multimethod or a map (a later def), and a call of the wrong arity has to go
;; through jolt-invoke, which raises the ArityException naming the fn.
(defn direct-link-callable? [ns nm n]
  (let [self *dl-self*]
    (if (and self (= (nth self 0) (dl-fqn ns nm)))
      (boolean (arities-admit? (nth self 1) n))
      (some? (var-root-callable? nil ns nm n)))))

;; recur-target and the munged local names known to hold a procedure (a named
;; fn's self-recursion name) are lexically scoped — dynamic vars so the
;; recursion auto-restores them (no manual save/restore, no throw-leak).
;; *known-procs* maps each such name to the fn's trace site (the name its frame
;; carries: ns/name for a def's direct init, the registry label for a nested
;; literal), so a call site inside it records the same name the frame reports.
(def ^:dynamic *recur-target* nil)
;; Lexical sentinel-catch targets (jolt.backend-scheme.sentinel): maps
;; [:var ns name] or [:local name] -> {:k scheme-cont :catch-class class-or-nil}.
;; Cleared on entering a fn boundary (lambda.clj) or an opaque catch block.
(def ^:dynamic *sentinel-catches* {})
(def ^:dynamic *known-procs* {})
;; munged local name -> the Scheme name holding its backing flvector, for the
;; ^doubles PARAMS of the arities being emitted. emit-arity-clause binds one per
;; such param at entry ((_av$N (jolt-array-vec-of a))), and a proven aget/aset
;; on that local indexes it directly instead of re-reading the checked record
;; accessor per access — bench/arrays 225 -> 145 ms in a Chez probe of the
;; emitted loop. Every binding form that can SHADOW the param (let, loop, a
;; nested arity's params, a catch binding) drops the name for its scope, so an
;; inner `a` bound to some other array never reads the outer one's vector.
(def ^:dynamic *array-vecs* {})
;; An array hint as the runtime takes it: the element kind it fits, spelled as
;; an array's kind is, quoted: :doubles -> 'double, :objects -> 'object. Every
;; hinted array access hands its hint to the runtime this way
;; (host/chez/java/array-hints.ss), which casts to it where the body uses the
;; array: the helpers' last argument, an inline read's jolt-fl-backing, and a
;; hoisted backing's jolt-array-vec-of.
(def ^:private akind-elems
  {:doubles "double" :floats "float" :longs "long" :ints "int" :shorts "short"
   :bytes "byte" :chars "char" :booleans "boolean" :objects "object"})
(defn akind-lit [akind] (str "'" (akind-elems akind)))
;; A deftype method's receiver, checked once (lambda.clj self-receiver): the
;; munged param name -> the Scheme local holding whether it is a record of the
;; type the method's field reads were written for. Each read of a field off it is
;; then a branch on that local and the slot load (backend_scheme.clj
;; emit-deftype-slot-read). Only set for an arity no binder in which shadows the
;; param, so the name means the receiver everywhere the body reaches.
(def ^:dynamic *self-recs* {})
;; The hot-site specializer's OWNER (#1861): the registry name of the
;; top-level fn literal whose protocol call sites are being emitted. A site
;; carrying a :psite path (jolt.passes.specialize) under an owner counts its
;; record-receiver calls and samples what they call (specialize.ss), keyed by
;; [owner path], and the specializer recompiles the owner from its registered
;; source. nil outside any fn; :none inside one no specialization can replace
;; (a def's own init, a closure, a literal nested in either).
(def ^:dynamic *psite-owner* nil)
;; Locals a specialized site's guard proved to be a record of one exact type
;; (jolt.passes.specialize, backend emit-specialized-then): munged name ->
;; {:fields [field keys in slot order] :casts [a hint casts it?] or nil}. A field read
;; or write the layout puts where the deftype macro put it is a bare slot access.
(def ^:dynamic *proven-recs* {})
(defn- dissoc-present [m ms]
  (if (empty? m) m (apply dissoc m ms)))
(defn with-shadowed
  "Calls emit-form with the locals in names taken out of *known-procs*,
  *self-recs*, and *proven-recs*: a form that binds one may hold any value in
  it. Its inits are covered too, where the name can still be the outer binding.
  A use there only loses its direct form."
  [names emit-form]
  (if (and (empty? *known-procs*) (empty? *self-recs*) (empty? *proven-recs*))
    (emit-form)
    (let [ms (mapv munge-name names)
          kp (dissoc-present *known-procs* ms)
          sr (dissoc-present *self-recs* ms)
          pr (dissoc-present *proven-recs* ms)]
      (if (and (= (count kp) (count *known-procs*))
               (= (count sr) (count *self-recs*))
               (= (count pr) (count *proven-recs*)))
        (emit-form)
        (binding [*known-procs* kp *self-recs* sr *proven-recs* pr]
          (emit-form))))))
;; When set (in the :def emit path), the def's direct named init is emitted with
;; a qualified letrec binding (ns/name) so Chez reports a unique per-var frame
;; name — no collisions across namespaces — and that name is what the source
;; registry keys the def's record on. A nested named literal is bound under its
;; registry label instead (emit-fn), never under ns/name: that name is not
;; unique per literal, and it reads as a var the namespace does not have.
(def ^:dynamic *qualifying-ns* nil)
;; Set while emitting the init of a def whose value is an ANONYMOUS fn. Such a fn
;; is emitted bare so the enclosing (define jv$ns/name …) names the procedure and
;; its backtrace frame resolves; wrapping or re-binding it would drop that name.
;; emit-fn therefore skips its own variadic registration and emit-def-cached emits
;; the sibling (jolt-register-variadic! …) against the define's own binding.
(def ^:dynamic *variadic-reg-suppressed?* false)
;; True while emitting a node in TAIL position. Only used, in trace mode, to mark a
;; tail call so the runtime routes its callee into the current history rib instead
;; of a new one (rt.ss). It never affects semantics — a wrong value only mislabels
;; a debug trace line — so partial propagation is safe. `emit` (the wrapper below)
;; clears it by default; the tail-transparent forms (fn body, if/do/let/loop) pass
;; it to their tail child. Default false so a top-level form is treated non-tail.
(def ^:dynamic *tail?* false)
;; R1 (bead jolt-pfhc): the tail-site instrumentation's static site literal. While
;; emitting a named fn's body, *trace-site* is the enclosing fn's qualified name
;; (the same (or qname self) the old prologue push used) and *trace-self* is the
;; set of that fn's own binding names, so a tail call can stamp its rib entry
;; with the fn it lives in and elide direct self-tail-calls (the erased frame is
;; the enclosing fn, already named by the chain or the continuation). nil / empty
;; in code outside any named fn (top-level, anonymous fns): those tail sites skip.
(def ^:dynamic *trace-site* nil)
(def ^:dynamic *trace-self* #{})
;; The procedure name of the enclosing fn, including anonymous literals. A
;; finally thunk runs that fn's code after a tail call erased its frame, so it
;; keeps the same name for source lookup. Separate from *trace-site*: anonymous
;; literals need a frame name without changing their tail-site instrumentation.
(def ^:dynamic *trace-frame* nil)
;; A named fn's direct calls to ITSELF skip the restore when nothing the fn
;; tail-calls can run a jolt fn: every tail site it has then stores the fn's own
;; pair, and the reporter drops a pair whose fn is a live frame -- the caller is
;; that fn. fib and tak recurse that way and nothing else, and the restore was
;; ~9% and ~20% of them. Whether the fn qualifies is known only once its body is
;; emitted, so a self-call is emitted under a per-fn placeholder head that emit-fn
;; rewrites to the restore or to nothing (*self-wrap*: {:tok base :unsafe atom},
;; site-restore).
(def ^:dynamic *self-wrap* nil)
;; Inside a fn on Chez, a non-tail call's restore puts back the value the fn
;; clause read at entry (site-restore, emit-fn). Bound to an atom per clause
;; while that clause emits: :site once an ordinary site uses the entry value,
;; :self while only self-calls have (their restore is decided per fn, after the
;; body, see *self-wrap*).
(def ^:dynamic *site-call* nil)
;; The site slot (vreg 2, rt.ss jolt-vreg-site) holds a tail site's BOXED pair,
;; #&(fn . line), while the call that site made is the innermost erased frame,
;; and the bare pair once that pair is only the nearest erased caller further
;; out (rt.ss jolt-site-snapshot). A fn clause with sites reads the slot ONCE,
;; at entry, and unboxes it there: from then on nothing the clause runs is the
;; tail call the pair describes. Each non-tail site then costs one store after
;; it returns, of that entry value, and a nested call in another call's
;; arguments restores to the same value, so the order the operands run in does
;; not matter.
;;
;; This replaced a save and restore of two slots at every site (#1645): with
;; 20k sites in honeysql's suite Chez spent 40% longer compiling traced code
;; than untraced, most of it there. Spelled in Chez primitives so a cached fasl
;; compiles from text that needs nothing of the runtime (the AOT cache gate
;; recompiles one with a bare Chez); small, since with inspector information
;; on (jolt build's release mode) Chez keeps every lambda's expanded body as
;; data, and a large inline restore made a 4,000-fn app's binary 32% bigger
;; (#1423).
(def site-entry
  (str "(let ((_s$ (virtual-register 2)))"
       " (if (box? _s$) (let ((_p$ (unbox _s$))) (set-virtual-register! 2 _p$) _p$) _s$))"))
;; A tail call that may run a jolt fn disqualifies the enclosing fn.
(defn note-tail-call! [tail?]
  (when (and tail? *self-wrap*) (reset! (:unsafe *self-wrap*) true)))

;; R2 (bead jolt-knn8): compile-time callsite table, the staleness fix for the
;; site vreg once only tail sites write it. While emitting a def's init under
;; tracing, *callsites* holds an atom of {fn-qname {line static-callee}}; each
;; call site the emitter compiles records its static callee. The def emit renders
;; one (jolt-register-callsite! "ns/f" LINE "callee") sibling per entry, so the
;; reporter can verify the throw-stashed pair names the callee the innermost site
;; actually entered (source-registry.ss jolt-site-splice?). nil outside a def.
(def ^:dynamic *callsites* nil)
;; A line can carry SEVERAL calls ((println (kaboom 10)) — operand and outer
;; call share it), so each line maps to a VECTOR of distinct callees and the
;; validator accepts membership; a single-winner entry false-rejected genuine
;; pairs whenever calls nest on one line.
;; Entries are [callee tail?]: the reporter's chain reconstruction follows
;; TAIL edges only (a chain hop is by definition a tail call); the validator
;; consults every entry. A site seen both ways keeps tail? = true.
(defn register-callsite! [line callee tail?]
  (when (and (trace-frames?) *callsites* *trace-site* line callee)
    (let [m @*callsites*
          sites (get m *trace-site*)
          cur (get sites line)
          seen (some (fn [e] (when (= (nth e 0) callee) e)) cur)]
      (cond
        (nil? seen)
        (swap! *callsites* assoc *trace-site*
               (assoc sites line (conj (or cur []) [callee (boolean tail?)])))
        (and tail? (not (nth seen 1)))
        (swap! *callsites* assoc *trace-site*
               (assoc sites line (mapv (fn [e] (if (= (nth e 0) callee) [callee true] e))
                                       cur)))))))
;; The static callee fqn of a call site's fn head, or nil for a genuinely dynamic
;; callee (an arbitrary IFn through jolt-invoke — register nothing for that line).
;; :var — the var's fqn, matching the qualified name a source-registered frame
;; reports; :local — a known procedure (self / an enclosing named fn): the site
;; its frame carries (*known-procs*), or the enclosing fn's *trace-site* for a
;; self-call; :keyword / :coll / computed callees — nil.
(defn static-callee [fnode]
  (case (:op fnode)
    ;; The registered name must be the SAME form the callee's own *trace-site*
    ;; uses, or the validator false-rejects every genuine pair: qualified
    ;; "(munged ns)/(munged name)" when source registration is on (dev, the
    ;; open-world build), the bare munged short name in a direct-link build
    ;; (qualifying is off there and sites record short names).
    :var (if (source-reg?)
           (str (munge-name (:ns fnode)) "/" (munge-name (:name fnode)))
           (munge-name (:name fnode)))
    :local (let [nm (munge-name (:name fnode))]
             (when-let [site (get *known-procs* nm)]
               (if (contains? *trace-self* nm) *trace-site* site)))
    nil))
;; The def-emit sibling: one (jolt-register-callsite! …) per collected (line,
;; callee) entry, or "" when tracing is off / nothing collected — the seed mint
;; and `jolt build` emit with tracing off, so they stay byte-identical. Entries
;; sorted for deterministic output; "last call emitted on a line wins" (a tail
;; call is emitted after its operands, so its callee wins a shared line).
;; RENDER-LINE renders a line as emitted text (hoist.clj line-text).
(defn trace-callsite-reg [render-line]
  (str
   (if (and (trace-frames?) *callsites* (seq @*callsites*))
     (str/join ""
       (for [[site sites] (sort-by key @*callsites*)
             [line callees] (sort-by key sites)
             [callee tail?] (sort-by (fn [e] (nth e 0)) callees)]
         (str " (jolt-register-callsite! " (chez-str-lit site) " " (render-line line) " "
              (chez-str-lit callee) " " (if tail? "#t" "#f") ")")))
     "")
   (if (and (trace-frames?) *site-bases* (seq @*site-bases*))
     (str/join "" (map (fn [q] (str " (jolt-register-site-base! " (chez-str-lit q) ")"))
                       (sort @*site-bases*)))
     "")))

(defn fresh-label [prefix]
  (str prefix (or (jolt.host/name-frame-next! 6) (swap! (:gensym-counter (cur)) inc))))
;; The source names a letrec* group is CURRENTLY initialising (letfn, and the
;; state-machine loops core.async's CPS transform builds out of it). A literal in
;; one of those inits may reference a sibling — or itself — and letrec* makes
;; that legal because the reference is not read until the closure RUNS. Passing
;; such a name to a maker as an ARGUMENT reads it immediately, while the binding
;; is still uninitialised, which Chez reports as "variable lp__2 is not bound".
;; So a literal whose free names meet this set gets no maker. See fnsrc-maker-site.
(def ^:dynamic *letrec-binders* #{})

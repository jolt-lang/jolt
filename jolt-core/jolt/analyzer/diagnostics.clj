(ns jolt.analyzer.diagnostics
  "The analyzer's compile-time diagnostics: the per-compilation boxes that say
  WHERE analysis is (innermost positioned form, macro expansion, running macro),
  the kinded ex-info every analyzer error is raised as, the \"did you mean?\"
  unresolved-symbol report, and the wrapper that turns any throw out of analysis
  into a positioned diagnostic. No analysis of its own — jolt.analyzer and its
  helper namespaces raise through it."
  (:require [jolt.host :refer [form-position form-line form-sym? form-sym-name form-sym-ns form-elements
                               form-vec? form-vec-items form-macro?
                               compile-ns namespace-for resolvable-names resolve-global]]))

;; The innermost list form currently being analyzed that carries reader position
;; metadata — what a diagnostic raised anywhere below it should name. Without it
;; the only position available to the reporter is the one the LOADER records per
;; TOP-LEVEL form, so an unresolved symbol 280 lines inside a defn reported the
;; defn's own first line.
;;
;; The form is stored, not its position map: hc-form-position allocates, and this
;; is written for every positioned list form the analyzer walks, whereas the map is
;; wanted only if something actually throws. analyze-list saves and restores it
;; around its children so a completed sibling subtree cannot leave a deeper
;; position behind; the reference compiler does the same thing by pushing thread
;; bindings of LINE/COLUMN in analyzeSeq, which is strictly more expensive.
;;
;; Only forms that HAVE a line are recorded, so descending through a macro-built
;; form (which carries none) keeps the nearest enclosing real position rather than
;; erasing it.
;;
;; The box is per COMPILATION, bound by jolt.analyzer/analyze, not one atom for the
;; process. Shared, two threads compiling at once overwrote each other between the
;; save and the restore, and a diagnostic from one namespace reported a line from
;; whatever the other thread happened to be analyzing. The var holds the box rather
;; than the form so the hot path stays what it was — one atom write per positioned
;; form, not a thread-binding push per form, which is the cost the reference
;; compiler pays to bind LINE/COLUMN in analyzeSeq.
(def ^:dynamic *positioned-form-box* nil)

;; The innermost macro expansion currently being analyzed, as [macro-name form],
;; or nil. A diagnostic raised inside expanded code names the MACRO CALL — the
;; expansion has no position of its own — which leaves the reader looking at a
;; form that is correct as written, with no hint that the error came from code
;; the macro generated. Recording which macro was expanding turns that into a
;; note: "expanded from (my-def ...)".
;;
;; Stored like the position box, and for the same reason: written per expansion,
;; read only when something throws.
(def ^:dynamic *expansion-box* nil)

;; The macro whose expander is RUNNING, as [qualified-symbol head-as-written
;; form], or nil between runs. Distinct from the expansion box, which covers analysis of what
;; a macro returned: this one covers the macro function's own execution, which
;; is the one window the reference compiler files under a different PHASE
;; (:macro-syntax-check / :macroexpansion, naming the macro) from everything
;; the analyzer itself raises (:compile-syntax-check). Set before the expander
;; is applied and cleared after, so a throw out of the expander leaves the
;; macro's name in the box for the diagnostic to read.
(def ^:dynamic *macro-run-box* nil)

;; The position a diagnostic should carry: the innermost positioned form's, or nil
;; when nothing under analysis had reader metadata (a macro-built form, or a form
;; handed straight to eval). nil box means nothing is under analysis on this thread.
(defn current-form-position []
  (let [f (when *positioned-form-box* @*positioned-form-box*)]
    (when (some? f) (form-position f))))

;; What a macro made has no position of its own, but for the expansion itself, which has
;; the call's (:made in the analyzer's env, analyze-macro-call).
(defn made-from
  "NODE, analyzed from FORM, saying which written form it is made from (:by-macro) when a
  macro made FORM. The checker holds a program to the calls it wrote, and which of a
  macro's own a run gets to is the macro's to say (jolt.passes.types.check level-at)."
  [env form node]
  (if (and (form-line form) (not (identical? form (:made env))))
    node
    (assoc node :by-macro (or (get node :pos) (current-form-position) true))))
(defn made-call
  "The same for NODE, a call of what HEAD names, when the macro names it, as in
  (clojure.core/format x). In the (inc x) that -> makes of inc the program does, and the
  call is as good as written."
  [env head form node]
  (if (and (form-sym? head) (form-sym-ns head)) (made-from env form node) node))

;; Raise a compile-time diagnostic. Two things this fixes over the bare string it
;; replaces — (throw (str "jolt/uncompilable: " why)):
;;
;; It is a real THROWABLE. A program that caught a compile error got a Scheme
;; string: (class e) answered String, (ex-message e) nil, (instance? Exception e)
;; false. The message survived only because the uncaught reporter pr-str'd the raw
;; value, so the report looked right while nothing could read it.
;;
;; It carries a KIND — a namespaced keyword registered in
;; test/conformance/error-kinds.edn, gated by `make errorkinds` — so tooling and
;; the reporter can key on the error rather than parse its prose, and so the
;; wording can be improved without breaking either.
;;
;; :type stays :analysis-error for the reporter, which already keys on it to drop
;; the analyzer's own recursion from the trace.
;; The diagnostic keys are namespaced and FLAT — :jolt.error/kind beside
;; :jolt.error/line, not a nested map under one key. Namespacing is what keeps
;; jolt's metadata from colliding with the thrower's own ex-data, which this
;; preserves; nesting would have been solving a problem the namespace already
;; solves. The reference spells its own the same way (:clojure.error/line).
(defn- current-expansion []
  (when *expansion-box* @*expansion-box*))

(defn- current-macro-run []
  (when *macro-run-box* @*macro-run-box*))

;; How the reference spells :clojure.error/symbol for a throw out of a macro's
;; run depends on WHOSE complaint it is. Its own check on the macro's arguments
;; (the spec check, checkSpecs) names the VAR — clojure.core/let for a bare
;; `let`; anything the expander itself threw names the head AS WRITTEN — mm,
;; u/mm, user/mm — the op of the form being expanded. jolt's kinded
;; diagnostics out of let/defn/fn's own argument checks are the counterpart of
;; the first; the :analyze/internal-failure kind is exactly "the expander
;; threw something else" (as-analysis-diagnostic), and gets the second.
(defn- macro-run-symbol [run kind]
  (if (= kind :analyze/internal-failure) (second run) (first run)))

;; The reference compiler's phase for what E raised. Everything the analyzer
;; says about a form is :compile-syntax-check. What a macro's own run raised is
;; :macro-syntax-check when it is the kind of complaint a macro makes about its
;; arguments — the classes Compiler.macroexpand1 files there: IllegalArgument,
;; IllegalState, ExceptionInfo and a bare Exception — and :macroexpansion for
;; anything else escaping the expander. The analyzer's own diagnostics
;; (analysis-error, E nil) never come out of a running expander: a macro that
;; re-enters the analyzer gets a fresh macro-run box (see analyze).
(defn- error-phase [e]
  (if (current-macro-run)
    (if (or (nil? e)
            (instance? IllegalArgumentException e)
            (instance? IllegalStateException e)
            (instance? clojure.lang.ExceptionInfo e)
            (= (class e) Exception))
      :macro-syntax-check
      :macroexpansion)
    :compile-syntax-check))

;; The reference's own keys ride beside jolt's, so a JVM-portable reader of a
;; compile error — clojure.main/ex-triage and everything built on it (REPL
;; :caught hooks, test runners, editor middleware) — finds the phase and
;; position under the names it already knows. The two spellings differ in
;; one respect: the reference WRAPS the cause in a CompilerException carrying
;; these keys, where jolt raises the one positioned throwable, with the cause
;; as ITS cause (as-analysis-diagnostic); so ex-triage reads the phase off the
;; top of the chain and the class/message off its end, on both.
;; :clojure.error/source is the file when the position has one and absent
;; otherwise, the reference's shape for a form read with no path.
(defn- reference-error-keys [m pos e kind]
  (let [run (current-macro-run)]
    (cond-> (assoc m :clojure.error/phase (error-phase e))
      (:file pos) (assoc :clojure.error/source (:file pos))
      (:line pos) (assoc :clojure.error/line (:line pos))
      (:column pos) (assoc :clojure.error/column (:column pos))
      run (assoc :clojure.error/symbol (macro-run-symbol run kind)))))

(defn diagnostic-data
  ([kind pos extra] (diagnostic-data kind pos extra nil))
  ([kind pos extra e]
  (let [exp (current-expansion)]
    (cond-> (reference-error-keys (or extra {}) pos e kind)
      true (assoc :jolt.error/kind kind :jolt.error/type :analysis-error)
      ;; Name the macro ONLY when the position being reported is the macro call
      ;; itself. That is exactly the case where the failing form was GENERATED —
      ;; it has no position of its own, so the innermost positioned form is the
      ;; call — and exactly the case where the reader is otherwise left staring
      ;; at a line that is correct as written.
      ;;
      ;; When the user's own form is what failed, it has its own position and is
      ;; not the call, so no note: (if) inside a defn body is the user's `if`,
      ;; not something defn generated, even though it is analyzed inside defn's
      ;; expansion. Without this test every diagnostic in ordinary code was
      ;; labelled "expanding the `defn` macro", which is noise.
      ;; Compared by POSITION, not object identity: a macro that builds its
      ;; expansion with syntax-quote propagates the call site's line onto the
      ;; generated form, so the form being reported is a different object that
      ;; nonetheless sits exactly where the call does. Identity said "not the
      ;; call" and dropped the note on the very case it exists for.
      (and exp (= pos (form-position (second exp))))
      (assoc :jolt.error/macro (first exp))
      (:line pos) (assoc :jolt.error/line (:line pos))
      (:column pos) (assoc :jolt.error/column (:column pos))
      (:file pos) (assoc :jolt.error/file (:file pos))))))

(defn analysis-error
  ([kind msg] (analysis-error kind msg nil))
  ([kind msg extra]
   (throw (ex-info msg (diagnostic-data kind (current-form-position) extra)))))
;; ...whose complaint the reference compiler raises as a host exception of its
;; own: the CompilerException there wraps it, so a reader of the chain
;; (clojure.main/ex-triage, (ex-cause e)) finds that class and message at its
;; end. Here the positioned diagnostic carries it as its cause, the way a
;; macro's own throw rides (as-analysis-diagnostic).
;; SYM is the form's head as the reference's CompilerException names it (its
;; :clojure.error/symbol, "compiling String/join at ..."), or nil.
(defn analysis-error-iae [kind msg sym]
  (throw (ex-info msg (diagnostic-data kind (current-form-position)
                                       (when sym {:clojure.error/symbol sym}))
                  (IllegalArgumentException. ^String msg))))

;; --- unresolved-symbol diagnostics ("did you mean?") ------------------------
;; A Carp-inspired touch: when a bare symbol doesn't resolve, offer the closest
;; in-scope names by Levenshtein distance instead of a bare "unable to resolve".

;; Levenshtein edit distance over two strings, computed on char vectors (jolt's
;; strings are codepoint-modeled, so index via vec, not nth-on-string). Only ever
;; called on the error path, so the O(la*lb) DP is fine.
(defn- edit-distance [sa sb]
  (let [a (vec sa) b (vec sb) la (count a) lb (count b)]
    (cond
      (zero? la) lb
      (zero? lb) la
      :else
      (loop [i 1 prev (vec (range (inc lb)))]
        (if (> i la)
          (peek prev)
          (let [ca (nth a (dec i))
                row (reduce
                      (fn [cur j]
                        (let [cost (if (= ca (nth b (dec j))) 0 1)]
                          (conj cur (min (inc (peek cur))          ; insertion
                                         (inc (nth prev j))        ; deletion
                                         (+ cost (nth prev (dec j))))))) ; substitution
                      [i]
                      (range 1 (inc lb)))]
            (recur (inc i) row)))))))

;; Distance a candidate may be from the typed name to count as a "did you mean":
;; scales with length so a 2-char name can't match everything, and a longer name
;; tolerates a couple of typos.
(defn- suggest-threshold [n]
  (cond (<= n 3) 1 (<= n 6) 2 :else 3))

;; Up to 3 candidate names closest to nm within the threshold, nearest first,
;; ties broken alphabetically for a stable message.
(defn- suggestions-for [nm candidates]
  (let [thr (suggest-threshold (count nm))
        scored (filter (fn [p] (<= (second p) thr))
                       (map (fn [c] [c (edit-distance nm c)])
                            (remove #(= % nm) (distinct candidates))))
        ordered (sort (fn [a b]
                        (if (= (second a) (second b))
                          (compare (first a) (first b))
                          (compare (second a) (second b))))
                      scored)]
    (mapv first (take 3 ordered))))

;; The names an unresolved symbol is matched against: everything resolvable from
;; the compile ns (its own interns + clojure.core's publics, via the host) plus
;; the lexical locals in scope.
(defn- candidate-pool [ctx env]
  (concat (seq (resolvable-names ctx)) (seq (:locals env))))

;; Throw the structured "unable to resolve symbol" diagnostic. The human message
;; keeps the JVM wording (with any suggestions appended); the ex-data carries a
;; machine-readable :jolt.error/* keys the CLI reporter emits as EDN under
;; JOLT_DIAG=edn, so editors/tools get the symbol, suggestions, and ns as data.
;; :line/:column/:file come from the innermost enclosing positioned form, so the
;; report names where the unknown name is WRITTEN. The reporter otherwise falls
;; back to the loader's per-top-level-form position, which in a long defn is its
;; opening line and says nothing about the offending expression.
(defn resolve-error [ctx nm env]
  (let [sugg (suggestions-for nm (candidate-pool ctx env))
        base (str "Unable to resolve symbol: " nm " in this context")
        msg (if (seq sugg)
              (str base " (did you mean " (apply str (interpose ", " sugg)) "?)")
              base)
        extra {:jolt.error/symbol nm
               :jolt.error/suggestions (vec sugg)
               :jolt.error/ns (compile-ns ctx)}]
    (throw (ex-info msg (diagnostic-data :analyze/unresolved-symbol
                                         (current-form-position) extra)))))

;; Anything raised while analyzing a form is a COMPILE-time failure, and the
;; reporter can only tell — and only knows where to point — when the throw carries
;; a :jolt.error/kind. With one it names the innermost positioned form and drops the
;; analyzer's own recursion from the trace; without one it falls back to the
;; LOADER's per-top-level-form position and prints thirty lines of jolt internals.
;; resolve-error was the only thing that built one, so every other compile failure
;; — an uncompilable form, a destructuring pattern the desugarer rejects, a macro
;; that threw while expanding — reported the top-level form's opening line over a
;; trace naming nothing the reader can act on.
;;
;; Attaching it here, at the one entry every top-level analysis goes through, costs
;; a single try per top-level form and covers all of them. A throw that already
;; carries a POSITIONED kind passes through untouched: it knows where it failed.
(defn- throw-message [e]
  (cond (string? e) e
        ;; an ex-info reports as its message alone; anything else keeps the
        ;; "java.lang.Foo: msg" text the reporter would have printed for it
        (some? (ex-data e)) (ex-message e)
        :else (str e)))

;; No position to add (a macro-built form, or a form handed straight to eval) means
;; nothing to improve on for a throw that is not yet a diagnostic, so leave it
;; exactly as it was rather than trading its trace for a diagnostic that says no
;; more than the fallback already does.
;; The rebuilt ex-info keeps the ORIGINAL ex-data and adds the :jolt.error/* keys.
;; Replacing it outright discarded whatever the thrower attached: a macro that
;; raised (ex-info "m" {:orig true}) reported no :orig at all, and any library
;; that hangs explain-data or a error code off its compile-time throw lost it the
;; moment the form was analyzed. The position and kind are jolt's to add, not the
;; thrower's data to overwrite.
;; It also keeps the ORIGINAL THROWABLE, as its cause. The reference's
;; CompilerException wraps what the macro threw, so the class survives: a
;; ClassCastException out of an expander is still one at the end of the cause
;; chain, and clojure.main/ex-triage names it (and its bare message) from
;; there. Folded into the message alone, as this used to do, it read back as an
;; ExceptionInfo whose cause line was "java.lang.ClassCastException: msg". A
;; kinded diagnostic rebuilt only to gain its position keeps its own cause
;; rather than becoming one: it IS the throwable, not a wrapper around it.
(defn as-analysis-diagnostic [e]
  (let [pos (current-form-position)
        orig (ex-data e)
        kind (when (map? orig) (:jolt.error/kind orig))]
    (cond
      ;; Already positioned: it knows where it happened better than the box does.
      (and kind (:jolt.error/line orig)) e
      ;; A diagnostic with a KIND but no position. Raised from a macro — the
      ;; `let`/`loop` destructurer and `defn`'s clause check are clojure.core code
      ;; and cannot reach the analyzer's position box — so it names the error but
      ;; not the place. Filling the position in here is what the box is for; the
      ;; earlier "already a diagnostic, leave it alone" test skipped these
      ;; entirely, and (defn f [] (let [a 1 b] a)) reported the DEFN's line 3
      ;; where the reference names the let on line 4. Its own kind is kept.
      ;; Rebuilt even with no position to add: it is a diagnostic already (the
      ;; reporter shows no trace for one either way), and the phase and the
      ;; macro it came out of are worth carrying on their own.
      kind (ex-info (throw-message e) (diagnostic-data kind pos orig e) (ex-cause e))
      (nil? pos) e
      ;; A macro called with the wrong number of arguments. The reference's
      ;; macroexpand1 catches the ArityException its expander raised and
      ;; rethrows it bare, so it is never a macro-phase diagnostic there: a
      ;; caller catches the ArityException itself, and a load files it under
      ;; :execution like any runtime throw. jolt's expander raises it with the
      ;; declared count already (host-contract hc-expand-1-raw).
      (and (current-macro-run) (instance? clojure.lang.ArityException e)) e
      ;; No diagnostic at all: anything else raised while analyzing. Keep the
      ;; thrower's ex-data and add the position beside it.
      :else (ex-info (throw-message e)
                     (diagnostic-data :analyze/internal-failure pos
                                      (when (map? orig) orig) e)
                     (when (instance? Throwable e) e)))))

;; A ^:private var of another namespace cannot be referenced at all, as on the
;; JVM (jolt#1095): resolve-global tags one :private, and this throws the
;; reference's IllegalStateException wording. A call head or macro gets
;; Compiler.isInline / isMacro's "var: #'a/hidden is not public"; a value gets
;; resolveIn's, which prints the symbol as written. (var a/hidden) is exempt —
;; analyze-special's "var" arm never calls this — so @#'a/hidden still works.
(defn deny-private
  "Throw the JVM's privacy error when resolved var R is private to another
  namespace; FORM and HEAD? pick the spelling the message names."
  [form r head?]
  (when (:private r)
    (analysis-error :analyze/private-var
                    (str "var: "
                         (if head?
                           (str "#'" (:ns r) "/" (:name r))
                           (str (if-let [ns (form-sym-ns form)] (str ns "/") "") (form-sym-name form)))
                         " is not public")
                    {:jolt.error/symbol (str (:ns r) "/" (:name r))})))

;; A macro referenced in VALUE position — a bare reference or an argument, never
;; the head of a call (a macro head macroexpands in analyze-list before this is
;; reached) — is a real compile error on the JVM: "Can't take value of a macro:
;; #'ns/name". A plain throw, so it surfaces as the program's own error.
;; #'foo and (var foo) of a macro are handled in
;; the analyzer (form-var-value? and the var special form) and never reach here.
(defn deny-macro-value [ctx form r]
  (when (form-macro? ctx form)
    (analysis-error :analyze/invalid-macro-value
           (str "Can't take value of a macro: #'" (:ns r) "/" (:name r)))))

;; The binding vector of a (let*|loop*|letfn* [...] body*) form, as a Clojure vector,
;; checked before a walk reads it in pairs (Compiler.LetExpr, LetFnExpr).
(defn binding-vector [items]
  (let [bvec (nth items 1 nil)]
    (when-not (form-vec? bvec)
      (analysis-error :analyze/invalid-binding "Bad binding form, expected vector"))
    (let [v (vec (form-vec-items bvec))]
      (when (odd? (count v))
        (analysis-error :analyze/invalid-binding
                        "Bad binding form, expected matched symbol expression pairs"))
      v)))

;; The name one of them gives a local.
(defn binding-name [bsym]
  (when-not (form-sym? bsym)
    (analysis-error :analyze/invalid-binding
                    (str "Bad binding form, expected symbol, got: " (pr-str bsym))))
  (when (form-sym-ns bsym)
    (analysis-error :analyze/invalid-binding
                    (str "Can't let qualified name: " (form-sym-ns bsym) "/" (form-sym-name bsym))))
  (form-sym-name bsym))

;; The class, binding and body of a (catch class binding body*) clause, checked.
(defn check-catch-clause [clause]
  (let [cl (vec (form-elements clause))]
    (when (or (< (count cl) 3) (not (form-sym? (nth cl 2))))
      (analysis-error :analyze/invalid-try
                      "Unable to parse catch clause; expected (catch class binding body*)"))
    (when (form-sym-ns (nth cl 2))
      (analysis-error :analyze/invalid-try
                      (str "Can't bind qualified name:" (form-sym-ns (nth cl 2)) "/" (form-sym-name (nth cl 2)))))
    cl))

;; A def makes a var of the namespace being compiled, so that is the namespace a
;; qualified name has to name (Compiler.lookupVar, DefExpr).
(defn- check-def-name [ctx name-sym]
  (when-let [qualifier (form-sym-ns name-sym)]
    (let [target (namespace-for ctx qualifier)]
      (when-not (= target (compile-ns ctx))
        (analysis-error :analyze/invalid-def
                        (if (and target (= :var (:kind (resolve-global ctx name-sym))))
                          "Can't create defs outside of current ns"
                          "Can't refer to qualified var that doesn't exist"))))))

;; A defmacro is a defn there, so its name is checked with defn's words.
(defn check-macro-name [ctx items]
  (when (< (count items) 2)
    (analysis-error :analyze/invalid-arity "Wrong number of args (0) passed to: clojure.core/defmacro"))
  (when-not (form-sym? (nth items 1))
    (analysis-error :analyze/invalid-def "First argument to defn must be a symbol"))
  (check-def-name ctx (nth items 1)))

;; A (def name docstring? value?) form's shape and name, checked.
(defn check-def-form [ctx items]
  ;; The reference's arity rule: a docstring may sit between name and value, so
  ;; four elements are allowed only when the third is a string.
  (let [n (count items)]
    (when (< n 2)
      (analysis-error :analyze/invalid-def "Too few arguments to def"))
    (when (or (> n 4) (and (= n 4) (not (string? (nth items 2)))))
      (analysis-error :analyze/invalid-def "Too many arguments to def")))
  ;; ^{:map} metadata reads as (def (with-meta name m) v): the metadata is a
  ;; runtime expression, which a def's name can't be.
  (when-not (form-sym? (nth items 1))
    ;; :arg 1 — the name is the second element of the def form. A keyword or a
    ;; number carries no reader metadata, so its position cannot come from the
    ;; form itself; the reporter recovers it by scanning the source, and this
    ;; says which element to scan to.
    (analysis-error :analyze/invalid-def
                    "First argument to def must be a Symbol"
                    {:jolt.error/arg 1
                     :jolt.error/note "the name must be a symbol"}))
  (check-def-name ctx (nth items 1)))

;; compile-eval.ss — the compile spine.
;;
;; Ties together the cross-compiled compiler image (jolt.ir + jolt.analyzer +
;; jolt.backend-scheme, loaded as def-var! forms) and the host contract
;; (host-contract.ss) into a runtime entry: a Clojure source string is read by the
;; Chez data reader, analyzed by the analyzer to IR, emitted to Scheme by the
;; emitter, and eval'd. This is the spine the stage2==stage3 bootstrap fixpoint
;; closes over.
;;
;; Loaded after host-contract.ss + the compiler image.

(define jolt-ce-analyze (var-deref "jolt.analyzer" "analyze"))
(define jolt-ce-emit (var-deref "jolt.backend-scheme" "emit-top-form"))
;; jolt.passes/run-passes: const-fold every analyzed form, plus inline + type
;; inference when the unit opted into direct-linking (jolt build --opt). Off that
;; path it is a pure const-fold. Loaded from the compiler image (jolt.passes).
;; 2-arg run-passes makes its own fresh per-form inference context (this spine never
;; optimizes, so it's unused anyway); build/emit-image use the 3-arg form to share the
;; whole-program-seeded context across forms.
(define jolt-ce-run-passes (var-deref "jolt.passes" "run-passes"))
;; The compiler reads source as FORMS (set literals stay {:jolt/type :jolt/set},
;; which the analyzer lowers) — the raw reader, not clojure.core/read-string,
;; whose data conversion would turn those into real sets.
;; Source text read for compiling, so its lists carry the positions a
;; Compiler.load of the text would give (reader.ss rdr-data-pos); read-string's
;; own read carries none, as the reference's does.
(define (jolt-ce-read s) (parameterize ((rdr-data-pos #t)) (jolt-read-form-raw s)))

;; --- current source location ------------------------------------------------
;; The position of the top-level form currently compiling/evaluating, so an
;; uncaught error can report where it came from (cli.ss jolt-report-uncaught).
;; Thread-local: a future/agent worker tracks its own form. Holds #f or a
;; {:line :column :file?} position map (jolt.host/form-position's shape).
;; Top-level granularity — one set per top-level form, nothing per call.
(define jolt-current-source (make-thread-parameter #f))
;; AOT compile-cache capture port (#f or an open output string port), set by
;; loader.ss aot-capture-load. When set, jolt-compile-eval-form* tees each form's
;; emitted Scheme here so a cache miss records exactly what was eval'd (preserving
;; the interleaved analyze→eval semantics the cache later replays via `load`).
(define jolt-aot-capture (make-thread-parameter #f))
;; Optional IR capture state paired with jolt-aot-capture (vector cap chunks-rev
;; proto-tbl rfkw-tbl), bound by loader.ss for async --aot-worker IR compilation.
(define jolt-aot-ir-capture (make-thread-parameter #f))
;; The file that capture port was opened FOR. load-jolt-file* tees only while
;; loading that file: a nested load must not append its forms to the requiring
;; namespace's artifact, because the artifact already re-runs the require that
;; pulls it in. See load-jolt-file* for what leaked before this existed.
(define jolt-aot-capture-file (make-thread-parameter #f))
;; A def that replaces a refer warns at analysis (host-contract.ss hc-intern!);
;; the captured Scheme carries the same line so a cached load prints it too.
(set-hc-replacement-recorder!
  (lambda (msg)
    (let ((cap (jolt-aot-capture)))
      (when cap
        (put-string cap "(ns-err-println ")
        (write msg cap)
        (put-string cap ")\n")))))

;; clojure.lang.Compiler/LINE and /COLUMN — derefable cells (Vars on the JVM)
;; holding the line/column of the form being compiled. Macros read @Compiler/LINE
;; as a fallback when &form carries no position (jolt's reader stamps :line on list
;; forms, so this is rarely hit). Updated per top-level form, like *current-source*.
(define compiler-line-cell (jolt-atom-new 0))
(define compiler-column-cell (jolt-atom-new 0))
;; clojure.lang.Compiler/specials — the JVM's special-form table (sym -> parser).
;; tools.macro reads (keys Compiler/specials) to know which heads NOT to expand.
;; Only the keys matter here; values are #t. The set matches Clojure 1.2/1.3.
(define compiler-specials
  (let ((unq '("def" "loop*" "recur" "if" "case*" "let*" "letfn*" "do" "fn*"
               "quote" "var" "." "set!" "try" "monitor-enter" "monitor-exit"
               "throw" "new" "&" "catch" "finally" "reify*" "deftype*")))
    (fold-left (lambda (m s) (jolt-assoc1 m (jolt-symbol #f s) #t))
               (jolt-assoc1 (jolt-hash-map) (jolt-symbol "clojure.core" "import*") #t)
               unq)))
;; Compiler/demunge (compiler-demunge) lives in java/host-class.ss beside
;; class-munge-map: the runtime names a fn in an ArityException with it, and a
;; built program carries no compiler.
;; clojure.lang.Compiler/CHAR_MAP — the forward munge map (special char -> escape
;; token) as a jolt map, which is what a Clojure caller reading the field expects.
;; class-munge-map is already exactly that table; this only changes its shape.
(define compiler-char-map
  (fold-left (lambda (m pair) (jolt-assoc1 m (car pair) (cdr pair)))
             (jolt-hash-map)
             class-munge-map))

;; clojure.lang.Compiler/munge — the forward direction, the same walk that names a
;; fn's class (class-munge-name, java/host-class.ss) and over the same table.
;; clojure.core/munge is this, and typedclojure asks it whether two var names
;; compile to one class name — a question a dash-only munge answered wrong for
;; every pair that meets only after escaping (a? and a_QMARK_).
(define (compiler-munge s)
  (class-munge-name (if (string? s) s (jolt-str-render-one s))))
;; clojure.lang.Compiler/subsumes — does the parameter-type array c1 make a
;; strictly better match than c2 (same length)? Every position must be equal, a
;; reference type where c2 has a primitive, or assignable to c2's; at least one
;; must differ. Compiler.java's rule, which SCI's reflector uses to choose among
;; members of one arity.
(define (compiler-subsumes c1 c2)
  (let loop ((a (seq->list (jolt-seq c1))) (b (seq->list (jolt-seq c2))) (better #f))
    (cond ((or (null? a) (null? b)) better)
          ((equal? (class-key (car a)) (class-key (car b))) (loop (cdr a) (cdr b) better))
          ((or (and (not (jclass-primitive? (car a))) (jclass-primitive? (car b)))
               (jclass-name-assignable? (class-key (car b)) (class-key (car a))))
           (loop (cdr a) (cdr b) #t))
          (else #f))))
;; clojure.lang.Compiler/eval — evaluate a form in the current namespace, which is
;; clojure.core/eval below. typedclojure's analyzer calls the static directly
;; ((. clojure.lang.Compiler (eval frm))) so a user rebinding of eval cannot
;; recurse into it. The JVM's second arity takes a fresh-loader flag that has no
;; counterpart here.
(define (compiler-eval form . _)
  (ce-eval-sited form (chez-current-ns)))
(let ((members (list (cons "LINE" compiler-line-cell) (cons "COLUMN" compiler-column-cell)
                     (cons "specials" compiler-specials)
                     (cons "CHAR_MAP" compiler-char-map)
                     (cons "munge" compiler-munge)
                     (cons "demunge" compiler-demunge)
                     (cons "eval" compiler-eval)
                     (cons "subsumes" compiler-subsumes))))
  (register-class-statics! "Compiler" members)
  (register-class-statics! "clojure.lang.Compiler" members))

(define (jolt-enter-form! form)
  (jolt-site-reset!)   ; a top-level form is a root (rt.ss)
  (let ((p (hc-form-position form)))
    (when (pmap? p)
      (jolt-current-source p)
      (let ((line (jolt-get p hc-kw-line jolt-nil)) (col (jolt-get p hc-kw-column jolt-nil)))
        (jolt-atom-val-set! compiler-line-cell (if (jolt-nil? line) 0 line))
        (jolt-atom-val-set! compiler-column-cell (if (jolt-nil? col) 0 col))))))

;; Record that we are working on `path`, for a phase that walks a file WITHOUT
;; evaluating its forms — `jolt build`'s require scan, its whole-program inference
;; walk, its emit walk. Those never reach jolt-enter-form!, so an error in one used
;; to be reported with no location at all: just "Unhandled exception" over a trace
;; of runtime procedure names, with nothing saying which file was being read.
;;
;; A bare set, not a parameterize, because the reporter runs from the CLI's guard —
;; OUTSIDE every dynamic binding the failing phase had established. A parameterized
;; value is long gone by then; only a sticky one survives the unwind, which is the
;; same reason jolt-enter-form! sets rather than binds (a file LOAD is different:
;; its failing form's position travels with the throw — jolt-note-throw-source!
;; below). Clears any leftover line/column: they belong to whatever was last
;; evaluated, in some other file entirely.
(define (jolt-enter-file! path)
  (when (string? path)
    (jolt-current-source (jolt-hash-map hc-kw-file path))))

;; "file:line:col" for a form position, bare "file" for a file-only one (above), or
;; #f for anything else.
(define (jolt-source-position-string p)
  (and (pmap? p)
       (let ((line (jolt-get p hc-kw-line jolt-nil))
             (col  (jolt-get p hc-kw-column jolt-nil))
             (file (jolt-get p hc-kw-file jolt-nil)))
         (if (jolt-nil? line)
             (and (string? file) (jolt-display-path file))
             (string-append
               (if (jolt-nil? file) "" (string-append (jolt-display-path file) ":"))
               (number->string line) ":"
               (if (jolt-nil? col) "?" (number->string col)))))))
(define (jolt-current-source-string)
  (jolt-source-position-string (jolt-current-source)))
;; The position of the top-level form this thread entered last, as a {:line
;; :column [:file]} map, or nil. An nREPL eval reads it where it catches a
;; failure, to say which form of the eval'd text failed (the "(REPL:3)" of
;; clojure.main's err->msg) when no frame of the user's own names a line.
(def-var! "jolt.host" "current-source-position"
  (lambda () (or (jolt-current-source) jolt-nil)))

;; --- where a throwable happened -----------------------------------------
;; jolt-current-source answers what is evaluating NOW. A throw that crosses a
;; file load unwinds to the requiring form, and load-jolt-file* (loader.ss) binds
;; the position around the file, so it unwinds too; the report still wants the
;; form that FAILED, so that position travels with the throw instead. The
;; innermost load a raise passes through records (raised-object . position)
;; here — from its exception handler, before the stack unwinds — and the report
;; asks for it back by the object's identity. A throw caught on the way leaves a
;; record nobody asks for, and blames nothing on that file afterwards: while the
;; position simply stayed put on a throw, a data_readers namespace that failed
;; on a Joda class put "at .../clj_time/core.clj:254:1" under every later,
;; unrelated error in the process, the CLI's own argument errors included.
(define jolt-throw-source (make-thread-parameter #f))
(define (jolt-note-throw-source! raw)
  (let ((cur (jolt-throw-source)))
    ;; a load's CompilerException wrapper keeps the position of the throw it
    ;; wraps: the report asks for that throw's (jolt-load-wrap-origin)
    (unless (or (and cur (eq? (car cur) raw))
                (not (eq? (jolt-load-wrap-origin raw) raw)))
      (jolt-throw-source (cons raw (jolt-current-source))))))
;; The position `raw` was thrown at, as a pmap, or #f.
(define (jolt-throw-source-position raw)
  (let ((cur (jolt-throw-source)))
    (and cur (eq? (car cur) raw) (cdr cur))))

;; The diagnostic keys an analyzer error carries, or #f. Their presence marks
;; a COMPILE-time diagnostic: raised while analyzing a form, so the live Chez stack
;; is the analyzer recursing into it, never the user's program.
(define diag-kw-err-kind (keyword "jolt.error" "kind"))
(define diag-kw-err-line (keyword "jolt.error" "line"))
(define diag-kw-err-column (keyword "jolt.error" "column"))
(define diag-kw-err-file (keyword "jolt.error" "file"))
;; A diagnostic is identified by CARRYING A KIND, not by having a wrapper map:
;; the keys are flat and namespaced, so the test asks about the thing itself.
(define (jolt-analyzer-diagnostic v)
  (let ((data (and (jolt-ex-info-record? v) (jolt-ex-info-record-data v))))
    (and (pmap? data)
         (not (jolt-nil? (jolt-get data diag-kw-err-kind jolt-nil)))
         data)))

;; The location a report prints for FILE: where a classpath name was loaded from
;; (rt.ss jolt-source-location), anything else as it is.
(define (jolt-source-location-of file)
  (if (string? file) (jolt-source-location file) file))

;; "file:line:col" for a diagnostic that carries its own position, else #f — so a
;; report can name the offending expression rather than the enclosing top-level
;; form. Same shape jolt-source-position-string renders, so the two are
;; indistinguishable in the report.
(define (jolt-diagnostic-location-string err)
  (let ((line (jolt-get err diag-kw-err-line jolt-nil))
        (col (jolt-get err diag-kw-err-column jolt-nil))
        (file (jolt-get err diag-kw-err-file jolt-nil)))
    (and (not (jolt-nil? line))
         (string-append
           (if (jolt-nil? file) "" (string-append (jolt-str-render-one (jolt-source-location-of file)) ":"))
           (number->string (jnum->exact line)) ":"
           (if (jolt-nil? col) "?" (number->string (jnum->exact col)))))))

;; Does this position map name a file?
(define (jolt-position-names-file? p k)
  (and (pmap? p) (not (jolt-nil? (jolt-get p k jolt-nil)))))

;; "file:line:col" where the throwable `raw` happened, in the order a report
;; should trust: the diagnostic's own position (the innermost form it failed in),
;; the position the throw crossed a file load at, then whatever is evaluating now
;; (a -e form, a build phase's file) — or #f. One answer for the uncaught reporter
;; (cli-core.ss) and for a load the loader catches and warns about (a
;; data_readers namespace).
;;
;; The diagnostic wins only when the two describe the SAME source. A diagnostic
;; that names no file holds a position into some text; for a -e form or a REPL
;; line that text is what the enclosing position describes as well, and line 3 of
;; it beats the enclosing 1:1. But a (read-string "…") a running program makes is
;; an unrelated string, and answering "1:5" for it in place of the file and line
;; that called read-string names a position in nothing the reader can open.
;; Enclosing-names-a-file while the diagnostic does not is exactly that case.
(define (jolt-throwable-source-string raw)
  (let* ((diag (jolt-analyzer-diagnostic (jolt-unwrap-throw raw)))
         (encl (or (jolt-throw-source-position raw) (jolt-current-source))))
    (or (and diag
             (or (jolt-position-names-file? diag diag-kw-err-file)
                 (not (jolt-position-names-file? encl hc-kw-file)))
             (jolt-diagnostic-location-string diag))
        (jolt-source-position-string (jolt-throw-source-position raw))
        (jolt-current-source-string))))

;; The spine ALWAYS runs with the full clojure.core prelude loaded, so a clojure.*
;; ref must lower to var-deref (resolved from the prelude), not trip the emitter's
;; "unsupported stdlib fn (no core on Chez yet)" out-of-subset guard — that guard
;; is only for the bare -e subset with no prelude. Turn prelude mode on once, here,
;; so every analyze->emit on this spine sees the full core.
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
;; Cache resolved var cells per reference site in runtime-compiled code (the big
;; win for libraries / REPL code). emit-image.ss turns this back off so the seed
;; mint and AOT build stay byte-deterministic. Guarded: the flag is absent in an
;; older seed during the first re-mint pass.
(let ((scv (var-deref "jolt.backend-scheme" "set-var-cache!")))
  (when (procedure? scv) (scv #t)))
;; Register each fn def's source, so an uncaught error's backtrace names frames
;; "ns/name (file:line)" the way an AOT build's does instead of falling back to
;; bare Chez procedure names. One hashtable insert per def at definition time, no
;; per-call cost — unlike the tail-frame history (JOLT_TRACE), which pays a push
;; per call and stays opt-in. emit-image.ss turns this back off for the seed mint,
;; whose emitted prelude must not carry this machine's absolute paths.
(let ((ssr (var-deref "jolt.backend-scheme" "set-source-reg!")))
  (when (procedure? ssr) (ssr #t)))
;; Compile a top-level fn def on its first call rather than as it loads (rt.ss
;; jolt-make-deferred-fn): the runtime pays only for the fns a run calls. The
;; emitter marks such a def only for a :chez target, so on Gambit, which shares
;; this file, nothing is marked and jolt-eval-top-form has nothing to rewrite.
;; emit-image.ss turns it back off for the seed mint.
(let ((sdf (var-deref "jolt.backend-scheme" "set-defer-fns!")))
  (when (procedure? sdf) (sdf #t)))
;; JOLT_TRACE is a falsey value (case-insensitive) — the single predicate both the
;; dev-mode enable and the whole-run enable consult, so "off" never accidentally
;; means "on". An empty / unset value is NOT falsey here — it carries no signal, so
;; dev mode still traces and a whole run still doesn't.
(define (jolt-trace-env-off? e)
  (and (string? e)
       (let ((s (string-downcase e)))
         (or (string=? s "0") (string=? s "false") (string=? s "no")
             (string=? s "off") (string=? s "n")))))
;; Tail-frame history. Turning it on makes the emitter add a per-fn history push to
;; every fn compiled AFTERWARD, and allocates this thread's ring. Suppressed when
;; JOLT_TRACE is a falsey value, so JOLT_TRACE=0 / off / no disables it in dev mode.
;; Off when JOLT_TRACE is a falsey value or --no-trace was given: the one test
;; every enable and the build's emission switch (build.ss) go through, so the
;; environment variable and the option cannot answer differently.
(define jolt-trace-off-flag? #f)
(define (jolt-trace-off?)
  (or jolt-trace-off-flag? (jolt-trace-env-off? (getenv "JOLT_TRACE"))))
;; --no-trace, set before the enable it suppresses: the launcher takes it ahead
;; of jolt-trace-init!, and `jolt build` reads its own before it emits.
(define (jolt-trace-set-off!) (set! jolt-trace-off-flag? #t))
(def-var! "jolt.host" "set-trace-off!" (lambda () (jolt-trace-set-off!) jolt-nil))
(define (jolt-enable-trace!)
  (unless (jolt-trace-off?)
    (let ((stf (var-deref "jolt.backend-scheme" "set-trace-frames!")))
      (when (procedure? stf) (stf #t)))
    (jolt-trace-enable!)))
;; Exposed so the REPL / nREPL entrypoints (jolt.main, jolt.nrepl) can turn tracing
;; on for REPL-driven development without the user setting JOLT_TRACE. Because the
;; push is baked in at compile time, only code compiled after this call is traced —
;; which is exactly the code you eval / reload in a live session.
(def-var! "jolt.host" "enable-trace!" jolt-enable-trace!)
;; Turn tracing on for a whole run, BEFORE any app namespace is compiled, so the
;; app's own code carries the entry prologue. Called from the runtime entrypoints
;; (cli.ss, and the built jolt launcher) — NOT at load time: a built jolt runs
;; top-level forms at heap-build time, where JOLT_TRACE is always unset, so a
;; load-time check would never see the user's runtime env.
;;
;; ON BY DEFAULT on this path — running from source is the develop-and-debug path,
;; and without the history a tail call chain reports no location at all: TCO erases
;; the frames, so the common shape (-main tail-calls a fn that throws) left the
;; reporter with an empty continuation and nothing to name. Set JOLT_TRACE=0 to opt
;; out. The cost is a per-entry ring push in code compiled at runtime; core is not
;; affected (the seed prelude is already compiled), which is why a seq/string/map
;; workload measures the same either way. It is only visible in code that is almost
;; entirely user-level calls — a fib microbenchmark pays ~7x, which is the case to
;; set JOLT_TRACE=0 for, or pass --no-trace as the first argument (`jolt
;; --no-trace run …`), which this takes off ARGS before it decides. A `jolt build`
;; binary is unaffected: its prologues are baked at build time, so this runtime
;; switch cannot add them. Returns the arguments left to dispatch.
(define (jolt-lazy-meta-init-from-env!)
  (let ((c (var-cell-lookup "jolt.backend-scheme.session" "set-lazy-meta!")))
    (when (and c (var-cell-defined? c))
      (let ((sl (var-cell-deref c)))
        (when (procedure? sl) (sl (not (jolt-lazy-meta-off?))))))))
(jolt-lazy-meta-init-from-env!)
(define (jolt-trace-init! args)
  (jolt-lazy-meta-init-from-env!)
  (let ((args (if (and (pair? args) (equal? (car args) "--no-trace"))
                  (begin (jolt-trace-set-off!) (cdr args))
                  args)))
    (jolt-enable-trace!)
    args))
;; Host-side mirror of the emitter's trace-frames? flag: whether the emitted
;; text carries #|L<line>|# markers (backend_scheme.clj with-site). When it is
;; off, no markers exist, so the annotated read below would attach source
;; objects with nothing to resolve them against — the eval path then takes
;; exactly today's plain-read route. The SAME flag the emitter consults, so the
;; two can never disagree about whether a form's text has markers. Resolved at
;; load time (the image is resident), read at eval time (the flag flips at
;; runtime via jolt-enable-trace! / emit-image).
(define jolt-ce-trace-frames?-fn (var-deref "jolt.backend-scheme" "trace-frames?"))
(define (jolt-ce-trace-frames?)
  (and (procedure? jolt-ce-trace-frames?-fn) (jolt-ce-trace-frames?-fn)))

;; Eval one emitted Scheme form WITH Chez source annotations, so a frame from
;; this code carries a source object whose name is a registry key and whose
;; offset is a byte position in `scm` — the pair a backtrace resolves to a clj
;; line via jolt-eval-source-line. get-datum/annotations is what attaches the
;; source object; make-source-file-descriptor needs a BINARY port, and
;; get-datum/annotations a TEXTUAL one, so the text is opened twice over the
;; same bytes. The registered marker table is all that survives this call — the
;; text itself is transient. Tracing must be on (markers present) when called.
;; The eval is the compile jolt.profile instruments (sa-profile-compile). FORM's
;; own position goes with the table so a counter can name its file — never the
;; sticky jolt-current-source, which for a form built at run time is whatever
;; top-level form ran last — and WRITTEN, the form the user wrote (FORM, or the
;; macro call it was unrolled from), to name its fn by.
(define jolt-empty-bv (make-bytevector 0))
(define (jolt-eval-with-source scm form written ns)
  (let* ((name (jolt-register-eval-marker-table! scm (hc-form-position form) written ns))
         (sfd (make-source-file-descriptor name (open-bytevector-input-port jolt-empty-bv)))
         (ann (call-with-values
               (lambda ()
                 (get-datum/annotations (open-string-input-port scm) sfd 0))
               (lambda (a p) a))))
    (sa-profile-compile
     (lambda () (jolt-eval-top-form ann)))))

;; (with-meta sym m) -> sym, else x — an (ns ^:no-doc name …) yields the name with
;; reader metadata as a with-meta form; strip it to read the bare ns symbol.
(define (ce-unwrap-meta x)
  (if (cseq? x)
      (let ((items (seq->list x)))
        (if (and (pair? items) (symbol-t? (car items))
                 (string=? (symbol-t-name (car items)) "with-meta") (pair? (cdr items)))
            (cadr items) x))
      x))

;; (quote X) -> X, else x — unwraps a quoted require spec.
(define (ce-unquote x)
  (if (cseq? x)
      (let ((items (seq->list x)))
        (if (and (pair? items) (symbol-t? (car items))
                 (string=? (symbol-t-name (car items)) "quote") (pair? (cdr items)))
            (cadr items) x))
      x))

;; A bare top-level (do ...) form — head is the unqualified `do` symbol.
(define (ce-top-do? form)
  (and (cseq? form)
       (let ((h (seq-first form)))
         (and (symbol-t? h) (jolt-nil? (hc-sym-ns h))
              (string=? (symbol-t-name h) "do")))))

;; Pre-register the :as/:refer a top-level (require ...)/(use ...)/(ns ...) form
;; establishes under `ns`, for the walks that ANALYZE a namespace's forms without
;; running them — the build's emit + inference walks and the seed mint — so a
;; later form's s/foo resolves the way it does under the loader, where the
;; require ran first. The runtime compile path has no use for it: there the form
;; runs right after it compiles, and its require registers what it registers.
;;
;; Scoped to the compilation unit as Compiler.load delimits it: the top-level form
;; itself and, through a top-level (do ...), its children — which the reference
;; compiler evaluates one by one, so a do's require IS in force for the sibling
;; after it. Nothing else is descended into. A require inside a fn or let body
;; registers nothing until it runs, and then in whatever *ns* is current at the
;; call; walking the whole form pre-registered it here in the DEFINING ns at
;; compile time, so (defn r [] (require '[s :as z]) (z/f)) compiled where the
;; JVM says "No such namespace: z", and — registered unchecked — a second
;; (require '[other :as z]) overwrote the alias under the "Alias z already exists"
;; check the runtime require then found satisfied.
(define (ce-clause-require? cl)          ; (:require ...) / (:use ...) ns clause
  (and (pair? cl) (keyword? (car cl))
       (let ((kn (keyword-t-name (car cl)))) (or (string=? kn "require") (string=? kn "use")))))
(define (ce-scan-requires! form ns)
  (when (cseq? form)
    (let ((items (seq->list form)))
      (when (pair? items)
        (let* ((h (car items)) (hn (and (symbol-t? h) (symbol-t-name h))))
          (cond
            ;; (require spec...) / (use spec...) — specs are quoted
            ((and hn (or (string=? hn "require") (string=? hn "use")))
             (for-each (lambda (a)
                         (for-each (lambda (x) (chez-register-spec! ns x #f))
                                   (expand-libspec (ce-unquote a))))
                       (cdr items)))
            ;; (ns name (:require [a :as x]) ...) — clause specs are literal. Register
            ;; the aliases under NAME (the ns being defined), not the passed `ns`:
            ;; when a file is loaded its ns form compiles while (chez-current-ns) is
            ;; still the requiring ns, so using `ns` would leak the loaded ns's
            ;; aliases into its requirer and clobber a same-named alias there
            ;; (rewrite-clj.zip.base's [node.protocols :as node] over the caller's node).
            ((and hn (string=? hn "ns"))
             (let ((ns-name (if (and (pair? (cdr items)) (symbol-t? (ce-unwrap-meta (cadr items))))
                                (symbol-t-name (ce-unwrap-meta (cadr items)))
                                ns)))
               (for-each (lambda (clause)
                           (when (cseq? clause)
                             (let ((cl (seq->list clause)))
                               (when (ce-clause-require? cl)
                                 (for-each (lambda (spec)
                                             (for-each (lambda (x) (chez-register-spec! ns-name x #f))
                                                       (expand-libspec spec)))
                                           (cdr cl))))))
                         (if (pair? (cdr items)) (cddr items) '()))))
            ;; the compilation-unit rule: a top-level (do ...) is its children,
            ;; each its own unit. Nothing else is descended into.
            ((ce-top-do? form)
             (for-each (lambda (x) (ce-scan-requires! x ns)) (cdr items)))))))))

;; --- success-type check (RFC 0006) ------------------------------------------
;; Every runtime-compiled top-level form (load, require, eval, -e, the REPLs, and
;; the app load a `jolt build` starts with) is run through
;; jolt.passes.types/check-form, and what it finds is acted on by level
;; (jolt.passes.types.check):
;;
;;   :error  a call that can never succeed — the form does not compile; it
;;           raises :analyze/type-error at the call (raise-check-errors!)
;;   :warn   a likely mistake that could still be meant — the form compiles.
;;           `jolt build` prints these (file:line:col: warning: …) from its emit
;;           walk, which sees every app form on every build; at the REPL, in
;;           jolt run and in -e they would only be noise, so there they print
;;           only when JOLT_CHECK is set
;;   :lint   advice (a dead type hint) — printed only when JOLT_CHECK is set
;;
;; JOLT_CHECK=0 (or off/false/no) skips the check entirely: an escape hatch, not
;; a mode anyone needs. A failure INSIDE the checker is swallowed — a checker
;; bug must never break a compile; only its verdict may. clojure.core and the
;; prelude are baked into the seed at mint time, so they are never checked here.
(define jolt-check-env (getenv "JOLT_CHECK"))
(define jolt-check-off? (and jolt-check-env (jolt-trace-env-off? jolt-check-env)))
(define jolt-check-lint?
  (and jolt-check-env (fx>? (string-length jolt-check-env) 0) (not jolt-check-off?)))
(define jolt-check-form-fn #f)
(define jolt-check-raise-fn #f)
(define jolt-check-unit #f)
(define (jolt-check-form node)
  (unless jolt-check-form-fn
    (set! jolt-check-form-fn (var-deref "jolt.passes.types" "check-form"))
    (set! jolt-check-raise-fn (var-deref "jolt.passes.types" "raise-check-errors!"))
    (set! jolt-check-unit ((var-deref "jolt.passes.types" "new-unit"))))
  ;; non-strict, on a unit of its own: only the core error domains, over what
  ;; the form itself proves — no var value, return type or caller from anywhere
  ;; else, which a redefinition could make wrong.
  (jolt-check-form-fn jolt-check-unit node #f))

;; "file:line:col" / "line:col" for a diagnostic's :pos map, the top-level form's
;; position as a fallback, or #f when neither is known.
(define (jolt-diag-loc-string pos)
  (let ((p (if (pmap? pos) pos (jolt-current-source))))
    (and (pmap? p)
         (let ((line (jolt-get p hc-kw-line jolt-nil))
               (col  (jolt-get p hc-kw-column jolt-nil))
               (file (jolt-get p hc-kw-file jolt-nil)))
           (string-append
             (if (jolt-nil? file) "" (string-append (jolt-str-render-one (jolt-source-location-of file)) ":"))
             (if (jolt-nil? line) "?" (number->string line)) ":"
             (if (jolt-nil? col) "?" (number->string col)))))))

(define diag-kw-pos (keyword #f "pos"))
(define diag-kw-msg (keyword #f "msg"))
(define diag-kw-level (keyword #f "level"))
(define diag-kw-error (keyword #f "error"))
(define diag-kw-lint (keyword #f "lint"))
;; #t for the whole of a `jolt build` (build-binary). Its load phase compiles
;; through jolt-check-node! but prints nothing (a namespace the AOT cache
;; supplies is not compiled at all, so warnings there would come and go); the
;; emit walk (ei-emit-ns-records) checks every app form and prints them, once each.
(define jolt-check-in-build (make-parameter #f))
(define jolt-check-printed (make-hashtable string-hash string=?))
(define jolt-check-printed-mu (make-mutex))

(define (jolt-print-diags! diags warn?)
  (let ((port (current-error-port)))
    (let loop ((s (jolt-seq diags)))
      (unless (jolt-nil? s)
        (let* ((d (seq-first s))
               (level (jolt-get d diag-kw-level jolt-nil)))
          (when (if (eq? level diag-kw-lint) jolt-check-lint?
                    (and warn? (not (eq? level diag-kw-error))))
            (let* ((loc (jolt-diag-loc-string (jolt-get d diag-kw-pos jolt-nil)))
                   (msg (jolt-get d diag-kw-msg jolt-nil))
                   (line (string-append (if loc (string-append loc ": ") "") "warning: "
                                        (if (jolt-nil? msg) "" (jolt-str-render-one msg)))))
              (let ((should-print?
                     (jolt-with-mutex jolt-check-printed-mu
                       (and (not (hashtable-contains? jolt-check-printed line))
                            (begin
                              (when (jolt-check-in-build) (hashtable-set! jolt-check-printed line #t))
                              #t)))))
                (when should-print?
                  (display line port)
                  (newline port))))))
        (loop (jolt-seq (seq-more s)))))))
(define (jolt-check-run! node warn?)
  (unless jolt-check-off?
    (let ((diags (guard (_ (#t #f)) (jolt-check-form node))))
      (when (and diags (not (jolt-nil? (jolt-seq diags))))
        (jolt-print-diags! diags warn?)
        ;; outside the guard: the verdict is the one thing allowed to fail a compile
        (jolt-check-raise-fn diags)))))
;; the runtime compile path: warnings only under JOLT_CHECK, and never in a
;; build's load phase (the emit walk reports those)
(define (jolt-check-node! node)
  (jolt-check-run! node (and jolt-check-lint? (not (jolt-check-in-build)))))
;; a build's emit walk: every app form, warnings always
(define (jolt-check-build-node! node)
  (when (jolt-check-in-build) (jolt-check-run! node #t)))

;; Already-read FORM -> Scheme source string (analyze -> emit on Chez).
;; `ns` is the compile namespace unqualified symbols resolve against. No require
;; pre-scan here (ce-scan-requires! is for the walks that never run the form):
;; the aliases in force are the ones earlier forms registered by RUNNING.
;; A form a load runs (jolt-eval-site-armed) emits with its def value's call
;; sites recorded: the back end's *eval-sites?* is bound true around its emit.
;; The var is looked up on first use, and a seed that predates it (a remint's
;; first pass) emits unsited.
(define jolt-ce-eval-sites-cell #f)
(define (jolt-ce-emit-sited node)
  (unless jolt-ce-eval-sites-cell
    (set! jolt-ce-eval-sites-cell
      (or (var-cell-lookup "jolt.backend-scheme" "*eval-sites?*") 'none)))
  (if (eq? jolt-ce-eval-sites-cell 'none)
      (jolt-ce-emit node)
      (dyn-with-frame (list (cons jolt-ce-eval-sites-cell #t))
                      (lambda () (jolt-ce-emit node)))))
;; A top-level def's own site (its DefExpr wrap), which its run's box starts at
;; instead of the back end recording it: negated, as a def's site is (backend
;; emit). 0 for anything else. Set as a sited form compiles, read as it runs.
(define ce-form-site (make-thread-parameter 0))
(define ce-kw-op (keyword #f "op"))
(define ce-kw-def (keyword #f "def"))
(define ce-kw-eval-site (keyword #f "eval-site"))
(define ce-kw-line (keyword #f "line"))
(define ce-kw-column (keyword #f "column"))
(define (ce-def-site node)
  (let ((p (and (eq? (jolt-get node ce-kw-op jolt-nil) ce-kw-def)
                (jolt-get node ce-kw-eval-site jolt-nil))))
    (if (pmap? p)
        (let ((l (jolt-get p ce-kw-line jolt-nil)) (c (jolt-get p ce-kw-column jolt-nil)))
          (if (and (fixnum? l) (fixnum? c)) (fx- 0 (fx+ (fx* l 65536) (fxmin c 65535))) 0))
        0)))
(define (jolt-emit-analyzed-node node ctx armed)
  (let ((emit (if armed jolt-ce-emit-sited jolt-ce-emit)))
    (parameterize ((jolt-eval-site-armed #f))
      (when armed (ce-form-site (ce-def-site node)))
      (cond
        ((hc-compiler-direct-linking?) (jolt-direct-link-emit node ctx emit))
        ;; guarded inlining stashes and splices on the back end's unit, the one
        ;; the inline pass reads (run-passes' invariant), as direct-linking does.
        ;; Only untraced: a traced report names each fn from its own frame.
        ((and hc-guarded-inline-on (not (jolt-ce-trace-frames?)))
         (parameterize ((hc-form-guarded #t))
           (emit (jolt-ce-run-passes node ctx (jolt-ce-current-unit)))))
        (else (emit (jolt-ce-run-passes node ctx)))))))
(define (jolt-analyze-emit-form form ns)
  (let ((armed (jolt-eval-site-armed)))
    (parameterize ((jolt-eval-site-armed #f))
      (let* ((ctx (make-analyze-ctx ns))
             ;; the form runs as soon as it compiles (hc-late-bound-namespace?)
             (node (parameterize ((hc-compiling-to-run #t)) (jolt-ce-analyze ctx form))))
        (jolt-check-node! node)
        (jolt-emit-analyzed-node node ctx armed)))))

;; --- deferred IR-to-Scheme lowering for top-level fns -----------------------
;; When open-world Chez evaluates a top-level fn def or protocol/multimethod
;; registration with deferrable :fn arg(s), skip run-passes + emit + read +
;; eval at load time: install a deferred-fn whose force thunk lowers the IR on
;; first invocation. Preserves all compile/type errors (analyze + check-form
;; already ran), arity masks, variadic registration, protocol-redef snapshots,
;; lazy def metadata, source-registry rows, and trace annotations.
(define jolt-defer-ir-off-val 'unset)
(define (jolt-defer-ir-off?)
  (when (eq? jolt-defer-ir-off-val 'unset)
    (set! jolt-defer-ir-off-val (jolt-trace-env-off? (getenv "JOLT_DEFER_IR"))))
  jolt-defer-ir-off-val)

(define ce-defer-refs-ready? #f)
(define jolt-ce-emit-deferred-def-fn #f)
(define jolt-ce-emit-deferred-arg-fn #f)
(define jolt-ce-reserve-fnsrc-names #f)
(define jolt-ce-munge-name-fn #f)
(define jolt-ce-defer-fns?-fn #f)
(define jolt-ce-direct-link?-fn #f)
(define jolt-ce-seed-mint?-fn #f)
(define jolt-ce-source-reg?-fn #f)
(define jolt-ce-debug-locals?-fn #f)
(define jolt-ce-target-fn #f)
(define (ce-lookup-proc ns nm)
  (let ((c (var-cell-lookup ns nm)))
    (and c (var-cell-defined? c)
         (let ((v (var-cell-deref c)))
           (and (procedure? v) v)))))
(define (ce-init-defer-refs!)
  (unless ce-defer-refs-ready?
    (set! jolt-ce-emit-deferred-def-fn (ce-lookup-proc "jolt.backend-scheme" "emit-deferred-def-fn"))
    (set! jolt-ce-emit-deferred-arg-fn (ce-lookup-proc "jolt.backend-scheme" "emit-deferred-arg-fn"))
    (set! jolt-ce-reserve-fnsrc-names (ce-lookup-proc "jolt.backend-scheme.fnsrc" "reserve-fnsrc-names!"))
    (set! jolt-ce-munge-name-fn (ce-lookup-proc "jolt.backend-scheme.names" "munge-name"))
    (set! jolt-ce-defer-fns?-fn (ce-lookup-proc "jolt.backend-scheme.session" "defer-fns?"))
    (set! jolt-ce-direct-link?-fn (ce-lookup-proc "jolt.backend-scheme.session" "direct-link?"))
    (set! jolt-ce-seed-mint?-fn (ce-lookup-proc "jolt.backend-scheme.session" "seed-mint?"))
    (set! jolt-ce-source-reg?-fn (ce-lookup-proc "jolt.backend-scheme.session" "source-reg?"))
    (set! jolt-ce-debug-locals?-fn (ce-lookup-proc "jolt.backend-scheme.session" "debug-locals?"))
    (set! jolt-ce-target-fn (ce-lookup-proc "jolt.backend-scheme.session" "target"))
    (set! ce-defer-refs-ready? #t)))

(define ce-kw-fn (keyword #f "fn"))
(define ce-kw-invoke (keyword #f "invoke"))
(define ce-kw-var (keyword #f "var"))
(define ce-kw-the-var (keyword #f "the-var"))
(define ce-kw-const (keyword #f "const"))
(define ce-kw-local (keyword #f "local"))
(define ce-kw-quote (keyword #f "quote"))
(define ce-kw-vector (keyword #f "vector"))
(define ce-kw-map (keyword #f "map"))
(define ce-kw-set (keyword #f "set"))
(define ce-kw-if (keyword #f "if"))
(define ce-kw-do (keyword #f "do"))
(define ce-kw-let (keyword #f "let"))
(define ce-kw-let-values (keyword #f "let-values"))
(define ce-kw-loop (keyword #f "loop"))
(define ce-kw-recur (keyword #f "recur"))
(define ce-kw-throw (keyword #f "throw"))
(define ce-kw-coerce (keyword #f "coerce"))
(define ce-kw-try (keyword #f "try"))
(define ce-kw-host-call (keyword #f "host-call"))
(define ce-kw-host-new (keyword #f "host-new"))
(define ce-kw-set-var (keyword #f "set-var"))
(define ce-kw-set-field (keyword #f "set-field"))
(define ce-kw-defmacro (keyword #f "defmacro"))
(define ce-kw-host (keyword #f "host"))
(define ce-kw-host-static (keyword #f "host-static"))
(define ce-kw-bigdec (keyword #f "bigdec"))
(define ce-kw-the-ns (keyword #f "the-ns"))

(define ce-kw-ns (keyword #f "ns"))
(define ce-kw-name (keyword #f "name"))
(define ce-kw-init (keyword #f "init"))
(define ce-kw-no-init (keyword #f "no-init"))
(define ce-kw-meta (keyword #f "meta"))
(define ce-kw-meta-expr (keyword #f "meta-expr"))
(define ce-kw-inline-token (keyword #f "inline-token"))
(define ce-kw-pos (keyword #f "pos"))
(define ce-kw-file (keyword #f "file"))
(define ce-kw-arities (keyword #f "arities"))
(define ce-kw-params (keyword #f "params"))
(define ce-kw-rest (keyword #f "rest"))
(define ce-kw-body (keyword #f "body"))
(define ce-kw-free-names (keyword #f "free-names"))
(define ce-kw-val (keyword #f "val"))
(define ce-kw-form (keyword #f "form"))
(define ce-kw-args (keyword #f "args"))
(define ce-kw-items (keyword #f "items"))
(define ce-kw-pairs (keyword #f "pairs"))
(define ce-kw-bindings (keyword #f "bindings"))
(define ce-kw-test (keyword #f "test"))
(define ce-kw-then (keyword #f "then"))
(define ce-kw-else (keyword #f "else"))
(define ce-kw-statements (keyword #f "statements"))
(define ce-kw-ret (keyword #f "ret"))
(define ce-kw-expr (keyword #f "expr"))
(define ce-kw-src-form (keyword #f "src-form"))
(define ce-kw-target (keyword #f "target"))
(define ce-kw-obj (keyword #f "obj"))
(define ce-kw-catch-body (keyword #f "catch-body"))
(define ce-kw-finally (keyword #f "finally"))
(define ce-kw-site-id (keyword #f "site-id"))
(define ce-kw-macro (keyword #f "macro"))
(define ce-kw-chez (keyword #f "chez"))

(define (ce-defer-ir-active? cap)
  (and jolt-defer-ir-supported?
       (not (jolt-defer-ir-off?))
       (not (jolt-seed-override-active?))
       (begin (unless ce-defer-refs-ready? (ce-init-defer-refs!)) #t)
       jolt-ce-emit-deferred-def-fn
       jolt-ce-emit-deferred-arg-fn
       jolt-ce-reserve-fnsrc-names
       (or (not cap)
           (let ((irc (jolt-aot-ir-capture)))
             (and irc (eq? (vector-ref irc 0) cap))))
       (not (sa-profile-instrumenting?))
       (not (jolt-debug-locals-instrumenting?))
       (not (jolt-check-in-build))
       (not (hc-compiler-direct-linking?))
       (or (jolt-ce-trace-frames?) (not hc-guarded-inline-on))
       (and jolt-ce-defer-fns?-fn (jolt-ce-defer-fns?-fn))
       (not (and jolt-ce-direct-link?-fn (jolt-ce-direct-link?-fn)))
       (not (and jolt-ce-seed-mint?-fn (jolt-ce-seed-mint?-fn)))
       (not (and jolt-ce-debug-locals?-fn (jolt-ce-debug-locals?-fn)))
       (and jolt-ce-target-fn (eq? (jolt-ce-target-fn) ce-kw-chez))))

(define (ce-fn-arity-shape arities)
  (let ((n (jolt-count arities)))
    (let loop ((i 0) (mask 0) (vfixed #f))
      (if (fx>=? i n)
          (values mask vfixed)
          (let* ((a (jolt-nth arities i))
                 (pc (jolt-count (jolt-get a ce-kw-params empty-pvec)))
                 (variadic? (not (jolt-nil? (jolt-get a ce-kw-rest jolt-nil))))
                 (bit (bitwise-arithmetic-shift-left 1 pc))
                 (m (bitwise-ior mask (if variadic? (- bit) bit))))
            (loop (fx+ i 1) m (if (and variadic? (not vfixed)) pc vfixed)))))))

;; Verify fn-node can be deferred at IR level (empty :free-names, no
;; :load-time-value / FFI / regex / inst / uuid, and no escaping self-ref),
;; while snapshotting any protocol methods called in its body so a later
;; defprotocol redefinition still dispatches against the load-time generation.
;; Returns (values ok? proto-snap names): NAMES counts the fn literals in it,
;; itself included, that the emitter binds under a registry name (a literal
;; with a :src-form, lambda.clj fn-registry-name) -- how many of its
;; namespace's anon-literal numbers a top-level fn argument takes.
(define (ce-fn-ir-deferrable? fn-node)
  (if (not (and (pmap? fn-node)
                (eq? (jolt-get fn-node ce-kw-op jolt-nil) ce-kw-fn)
                (let ((fnm (jolt-get fn-node ce-kw-free-names jolt-nil)))
                  (or (jolt-nil? fnm) (fx=? (jolt-count fnm) 0)))))
      (values #f '() 0)
      (let* ((self-v (jolt-get fn-node ce-kw-name jolt-nil))
             (self (and (string? self-v) self-v))
             (proto-snap '())
             (names (if (jolt-nil? (jolt-get fn-node ce-kw-src-form jolt-nil)) 0 1)))
        (define (record-proto! fnode args)
          (when (and (pmap? fnode)
                     (eq? (jolt-get fnode ce-kw-op jolt-nil) ce-kw-var)
                     (fx>=? (jolt-count args) 1))
            (let ((pns (jolt-get fnode ce-kw-ns jolt-nil))
                  (pnm (jolt-get fnode ce-kw-name jolt-nil)))
              (when (and (string? pns) (string? pnm))
                (let ((shim (protocol-fn-fast-lookup pns pnm)))
                  (when shim
                    (unless (let seen? ((xs proto-snap))
                              (and (pair? xs)
                                   (or (and (string=? (caaar xs) pns)
                                            (string=? (cdaar xs) pnm))
                                       (seen? (cdr xs)))))
                      (let ((pk (hc-protocol-call-key #f pns pnm 1)))
                        (unless (jolt-nil? pk)
                          (set! proto-snap
                            (cons (cons (cons pns pnm) (cons pk shim)) proto-snap)))))))))))
        (define (walk-vec v nested?)
          (let ((n (jolt-count v)))
            (let loop ((i 0))
              (or (fx>=? i n)
                  (and (walk (jolt-nth v i) nested?) (loop (fx+ i 1)))))))
        (define (walk-pairs v nested?)
          (let ((n (jolt-count v)))
            (let loop ((i 0))
              (if (fx>=? i n)
                  #t
                  (let ((pr (jolt-nth v i)))
                    (and (walk (jolt-nth pr 0) nested?)
                         (walk (jolt-nth pr 1) nested?)
                         (loop (fx+ i 1))))))))
        (define (walk-bindings v nested?)
          (let ((n (jolt-count v)))
            (let loop ((i 0))
              (or (fx>=? i n)
                  (and (walk (jolt-nth (jolt-nth v i) 1) nested?)
                       (loop (fx+ i 1)))))))
        (define (walk-arities v nested?)
          (let ((n (jolt-count v)))
            (let loop ((i 0))
              (or (fx>=? i n)
                  (and (walk (jolt-get (jolt-nth v i) ce-kw-body jolt-nil) nested?)
                       (loop (fx+ i 1)))))))
        (define (walk-opt n k nested?)
          (let ((c (jolt-get n k jolt-nil)))
            (or (jolt-nil? c) (walk c nested?))))
        (define (walk n nested?)
          (and (pmap? n)
               (let ((op (jolt-get n ce-kw-op jolt-nil)))
                 (cond
                   ((eq? op ce-kw-local)
                    (not (and self (equal? self (jolt-get n ce-kw-name jolt-nil)))))
                   ((or (eq? op ce-kw-const) (eq? op ce-kw-var) (eq? op ce-kw-the-var)
                        (eq? op ce-kw-host) (eq? op ce-kw-host-static) (eq? op ce-kw-quote)
                        (eq? op ce-kw-bigdec) (eq? op ce-kw-the-ns))
                    #t)
                   ((eq? op ce-kw-invoke)
                    (let ((f (jolt-get n ce-kw-fn jolt-nil))
                          (args (jolt-get n ce-kw-args empty-pvec)))
                      (record-proto! f args)
                      (if (and self (not nested?) (pmap? f)
                               (eq? (jolt-get f ce-kw-op jolt-nil) ce-kw-local)
                               (equal? self (jolt-get f ce-kw-name jolt-nil)))
                          (walk-vec args nested?)
                          (and (walk f nested?) (walk-vec args nested?)))))
                   ((eq? op ce-kw-if)
                    (and (walk (jolt-get n ce-kw-test jolt-nil) nested?)
                         (walk (jolt-get n ce-kw-then jolt-nil) nested?)
                         (walk (jolt-get n ce-kw-else jolt-nil) nested?)))
                   ((eq? op ce-kw-do)
                    (and (walk-vec (jolt-get n ce-kw-statements empty-pvec) nested?)
                         (walk (jolt-get n ce-kw-ret jolt-nil) nested?)))
                   ((or (eq? op ce-kw-let) (eq? op ce-kw-loop))
                    (and (walk-bindings (jolt-get n ce-kw-bindings empty-pvec) nested?)
                         (walk (jolt-get n ce-kw-body jolt-nil) nested?)))
                   ((eq? op ce-kw-let-values)
                    (and (walk (jolt-get n ce-kw-init jolt-nil) nested?)
                         (walk (jolt-get n ce-kw-body jolt-nil) nested?)))
                   ((eq? op ce-kw-recur)
                    (walk-vec (jolt-get n ce-kw-args empty-pvec) nested?))
                   ((eq? op ce-kw-fn)
                    (unless (jolt-nil? (jolt-get n ce-kw-src-form jolt-nil))
                      (set! names (fx+ names 1)))
                    (walk-arities (jolt-get n ce-kw-arities empty-pvec) #t))
                   ((or (eq? op ce-kw-vector) (eq? op ce-kw-set))
                    (walk-vec (jolt-get n ce-kw-items empty-pvec) nested?))
                   ((eq? op ce-kw-map)
                    (walk-pairs (jolt-get n ce-kw-pairs empty-pvec) nested?))
                   ((or (eq? op ce-kw-throw) (eq? op ce-kw-coerce))
                    (walk (jolt-get n ce-kw-expr jolt-nil) nested?))
                   ((eq? op ce-kw-try)
                    (and (walk (jolt-get n ce-kw-body jolt-nil) nested?)
                         (walk-opt n ce-kw-catch-body nested?)
                         (walk-opt n ce-kw-finally nested?)))
                   ((eq? op ce-kw-host-call)
                    (and (walk (jolt-get n ce-kw-target jolt-nil) nested?)
                         (walk-vec (jolt-get n ce-kw-args empty-pvec) nested?)))
                   ((eq? op ce-kw-host-new)
                    (walk-vec (jolt-get n ce-kw-args empty-pvec) nested?))
                   ((eq? op ce-kw-set-var)
                    (walk (jolt-get n ce-kw-val jolt-nil) nested?))
                   ((eq? op ce-kw-set-field)
                    (and (walk (jolt-get n ce-kw-obj jolt-nil) nested?)
                         (walk (jolt-get n ce-kw-val jolt-nil) nested?)))
                   ((eq? op ce-kw-def)
                    (and (walk-opt n ce-kw-init nested?)
                         (walk-opt n ce-kw-meta-expr nested?)))
                   ((eq? op ce-kw-defmacro)
                    (walk (jolt-get n ce-kw-fn jolt-nil) nested?))
                   ;; Decline :load-time-value, :ffi-*, :native-region, :regex,
                   ;; :inst, :uuid, :inline-guard, :proto-guard, or unknown ops.
                   (else #f)))))
        (let ((ok? (walk-arities (jolt-get fn-node ce-kw-arities empty-pvec) #f)))
          (values ok? (if ok? proto-snap '()) names)))))

;; Build a lazy-meta Scheme descriptor (rt.ss lazy-meta-decode) directly in
;; memory from a :def node's :meta-expr / :meta, returning ce-desc-fail if the
;; metadata is non-constant, dynamic, or marks :macro.
(define ce-desc-fail (list 'ce-desc-fail))
(define (ce-const->desc v)
  (cond
    ((jolt-nil? v) '())
    ((keyword-t? v)
     (let ((kns (keyword-t-ns v)) (knm (keyword-t-name v)))
       (if (string? kns) (list 'k kns knm) (string->symbol knm))))
    ((or (char? v) (boolean? v) (string? v)) v)
    ((and (number? v) (not (hc-float-value? v)) (not (hc-bigdec-value? v))) v)
    (else ce-desc-fail)))
(define (ce-form-coll-meta-desc form quote-meta? d)
  (if (or (eq? d ce-desc-fail) (not quote-meta?))
      d
      (let ((m (hc-coll-meta form)))
        (if (pmap? m)
            (let ((m2 (if (hc-list? form) (jolt-dissoc m hc-kw-file) m)))
              (if (fx>? (jolt-count m2) 0)
                  (let ((md (ce-form->desc m2 #f)))
                    (if (eq? md ce-desc-fail) ce-desc-fail (list 'wm d md)))
                  d))
            d))))
(define (ce-pvec-map->desc v f)
  (let ((n (jolt-count v)))
    (let loop ((i 0) (acc '()))
      (if (fx>=? i n)
          (reverse acc)
          (let ((e (f (jolt-nth v i))))
            (if (eq? e ce-desc-fail) ce-desc-fail (loop (fx+ i 1) (cons e acc))))))))
(define (ce-form->desc form quote-meta?)
  (cond
    ((hc-literal? form) (ce-const->desc form))
    ((symbol-t? form)
     (let ((m (hc-sym-meta form))
           (sns (let ((s (hc-sym-ns form))) (if (jolt-nil? s) #f s)))
           (nm (symbol-t-name form)))
       (if (and (pmap? m) (fx>? (jolt-count m) 0))
           (let ((md (ce-form->desc m #f)))
             (if (eq? md ce-desc-fail) ce-desc-fail (list 'ym sns nm md)))
           (if sns (vector sns nm) (vector nm)))))
    ((hc-set? form)
     (let ((es (ce-pvec-map->desc (hc-set-items form) (lambda (x) (ce-form->desc x quote-meta?)))))
       (if (eq? es ce-desc-fail) ce-desc-fail
           (ce-form-coll-meta-desc form quote-meta? (cons 's es)))))
    ((hc-list? form)
     (let ((es (ce-pvec-map->desc (hc-elements form) (lambda (x) (ce-form->desc x quote-meta?)))))
       (if (eq? es ce-desc-fail) ce-desc-fail
           (ce-form-coll-meta-desc form quote-meta? (cons 'l es)))))
    ((pvec? form)
     (let ((es (ce-pvec-map->desc form (lambda (x) (ce-form->desc x quote-meta?)))))
       (if (eq? es ce-desc-fail) ce-desc-fail
           (ce-form-coll-meta-desc form quote-meta? (cons 'v es)))))
    ((and (pmap? form) (not (hc-tagged? form)) (not (jrec? form)) (not (hc-set? form)))
     (let ((ps (hc-map-pairs form)))
       (let ((n (jolt-count ps)))
         (let loop ((i 0) (acc '()))
           (if (fx>=? i n)
               (ce-form-coll-meta-desc form quote-meta? (cons 'm (reverse acc)))
               (let* ((pr (jolt-nth ps i))
                      (kd (ce-form->desc (jolt-nth pr 0) quote-meta?)))
                 (if (eq? kd ce-desc-fail) ce-desc-fail
                     (let ((vd (ce-form->desc (jolt-nth pr 1) quote-meta?)))
                       (if (eq? vd ce-desc-fail) ce-desc-fail
                           (loop (fx+ i 1) (cons vd (cons kd acc))))))))))))
    (else ce-desc-fail)))
(define (ce-const-key-nodes-distinct? ks)
  (let ((n (jolt-count ks)))
    (let loop ((i 0) (vals '()))
      (if (fx>=? i n)
          #t
          (let ((k (jolt-nth ks i)))
            (if (not (and (pmap? k) (eq? (jolt-get k ce-kw-op jolt-nil) ce-kw-const)))
                #f
                (let ((v (jolt-get k ce-kw-val jolt-nil)))
                  (if (exists (lambda (u) (jolt= u v)) vals)
                      #f
                      (loop (fx+ i 1) (cons v vals))))))))))
(define (ce-pairs-key-tag pairs)
  (let ((n (jolt-count pairs)))
    (let loop ((i 0) (vals '()) (all-kw? (fx<=? n 8)))
      (if (fx>=? i n)
          (if all-kw? 'am 'm)
          (let ((k (jolt-nth (jolt-nth pairs i) 0)))
            (if (not (and (pmap? k) (eq? (jolt-get k ce-kw-op jolt-nil) ce-kw-const)))
                #f
                (let ((v (jolt-get k ce-kw-val jolt-nil)))
                  (if (exists (lambda (u) (jolt= u v)) vals)
                      #f
                      (loop (fx+ i 1) (cons v vals) (and all-kw? (keyword-t? v)))))))))))
(define (ce-node->desc n ns)
  (if (not (and (pmap? n) (jolt-nil? (jolt-get n ce-kw-site-id jolt-nil))))
      ce-desc-fail
      (let ((op (jolt-get n ce-kw-op jolt-nil)))
        (cond
          ((eq? op ce-kw-const) (ce-const->desc (jolt-get n ce-kw-val jolt-nil)))
          ((eq? op ce-kw-quote) (ce-form->desc (jolt-get n ce-kw-form jolt-nil) #t))
          ((eq? op ce-kw-the-var)
           (let ((vns (jolt-get n ce-kw-ns jolt-nil)) (vnm (jolt-get n ce-kw-name jolt-nil)))
             (if (and (string? vns) (string? vnm))
                 (list 'var (if (string=? vns ns) #t vns) vnm)
                 ce-desc-fail)))
          ((eq? op ce-kw-vector)
           (let ((es (ce-pvec-map->desc (jolt-get n ce-kw-items empty-pvec)
                                        (lambda (x) (ce-node->desc x ns)))))
             (if (eq? es ce-desc-fail) ce-desc-fail (cons 'v es))))
          ((eq? op ce-kw-set)
           (let ((items (jolt-get n ce-kw-items empty-pvec)))
             (if (not (ce-const-key-nodes-distinct? items))
                 ce-desc-fail
                 (let ((es (ce-pvec-map->desc items (lambda (x) (ce-node->desc x ns)))))
                   (if (eq? es ce-desc-fail) ce-desc-fail (cons 's es))))))
          ((eq? op ce-kw-map)
           (let* ((pairs (jolt-get n ce-kw-pairs empty-pvec))
                  (tag (ce-pairs-key-tag pairs)))
             (if (not tag)
                 ce-desc-fail
                 (let ((n (jolt-count pairs)))
                   (let loop ((i 0) (acc '()))
                     (if (fx>=? i n)
                         (cons tag (reverse acc))
                         (let* ((pr (jolt-nth pairs i))
                                (kd (ce-node->desc (jolt-nth pr 0) ns)))
                           (if (eq? kd ce-desc-fail) ce-desc-fail
                               (let ((vd (ce-node->desc (jolt-nth pr 1) ns)))
                                 (if (eq? vd ce-desc-fail) ce-desc-fail
                                     (loop (fx+ i 1) (cons vd (cons kd acc)))))))))))))
          (else ce-desc-fail)))))
(define (ce-meta-desc ns meta-expr meta)
  (if (pmap? meta-expr)
      (if (and (eq? (jolt-get meta-expr ce-kw-op jolt-nil) ce-kw-map)
               (jolt-nil? (jolt-get meta-expr ce-kw-site-id jolt-nil)))
          (let* ((pairs (jolt-get meta-expr ce-kw-pairs empty-pvec))
                 (tag (ce-pairs-key-tag pairs)))
            (if (not tag)
                ce-desc-fail
                (let ((n (jolt-count pairs)))
                  (let loop ((i 0) (acc '()))
                    (if (fx>=? i n)
                        (cons tag (reverse acc))
                        (let* ((pr (jolt-nth pairs i))
                               (kn (jolt-nth pr 0)) (vn (jolt-nth pr 1))
                               (kd (ce-node->desc kn ns)))
                          (if (eq? kd ce-desc-fail)
                              ce-desc-fail
                              (let ((vd (ce-node->desc vn ns)))
                                (if (or (eq? vd ce-desc-fail)
                                        (and (eq? kd 'macro) (not (null? vd)) (not (eq? vd #f))))
                                    ce-desc-fail
                                    (loop (fx+ i 1) (cons vd (cons kd acc))))))))))))
          ce-desc-fail)
      (ce-form->desc meta #f)))

;; Evaluate a pure non-fn IR argument node for Shape 2 registrations.
(define ce-eval-fail (list 'ce-eval-fail))
(define (ce-eval-quoted-form form quote-meta?)
  (cond
    ((hc-literal? form)
     (if (or (hc-float-value? form) (hc-bigdec-value? form)) ce-eval-fail form))
    ((symbol-t? form) form)
    ((hc-list? form)
     (let* ((els (hc-elements form)) (n (jolt-count els)))
       (let loop ((i 0) (acc '()))
         (if (fx>=? i n)
             (let ((lst (apply jolt-list (reverse acc))))
               (if quote-meta?
                   (let ((m (hc-coll-meta form)))
                     (if (pmap? m)
                         (let ((m2 (jolt-dissoc m hc-kw-file)))
                           (if (fx>? (jolt-count m2) 0) (jolt-with-meta lst m2) lst))
                         lst))
                   lst))
             (let ((v (ce-eval-quoted-form (jolt-nth els i) quote-meta?)))
               (if (eq? v ce-eval-fail) ce-eval-fail (loop (fx+ i 1) (cons v acc))))))))
    ((pvec? form)
     (let ((n (jolt-count form)))
       (let loop ((i 0) (acc '()))
         (if (fx>=? i n)
             (let ((vec (apply jolt-vector (reverse acc))))
               (if quote-meta?
                   (let ((m (hc-coll-meta form)))
                     (if (and (pmap? m) (fx>? (jolt-count m) 0)) (jolt-with-meta vec m) vec))
                   vec))
             (let ((v (ce-eval-quoted-form (jolt-nth form i) quote-meta?)))
               (if (eq? v ce-eval-fail) ce-eval-fail (loop (fx+ i 1) (cons v acc))))))))
    ((hc-set? form)
     (let* ((els (hc-set-items form)) (n (jolt-count els)))
       (let loop ((i 0) (acc '()))
         (if (fx>=? i n)
             (let ((st (apply jolt-hash-set (reverse acc))))
               (if quote-meta?
                   (let ((m (hc-coll-meta form)))
                     (if (and (pmap? m) (fx>? (jolt-count m) 0)) (jolt-with-meta st m) st))
                   st))
             (let ((v (ce-eval-quoted-form (jolt-nth els i) quote-meta?)))
               (if (eq? v ce-eval-fail) ce-eval-fail (loop (fx+ i 1) (cons v acc))))))))
    ((and (pmap? form) (not (hc-tagged? form)) (not (jrec? form)))
     (let* ((ps (hc-map-pairs form)) (n (jolt-count ps)))
       (let loop ((i 0) (acc '()))
         (if (fx>=? i n)
             (let ((mp (apply jolt-hash-map (reverse acc))))
               (if quote-meta?
                   (let ((m (hc-coll-meta form)))
                     (if (and (pmap? m) (fx>? (jolt-count m) 0)) (jolt-with-meta mp m) mp))
                   mp))
             (let* ((pr (jolt-nth ps i))
                    (kv (ce-eval-quoted-form (jolt-nth pr 0) quote-meta?)))
               (if (eq? kv ce-eval-fail) ce-eval-fail
                   (let ((vv (ce-eval-quoted-form (jolt-nth pr 1) quote-meta?)))
                     (if (eq? vv ce-eval-fail) ce-eval-fail
                         (loop (fx+ i 1) (cons vv (cons kv acc)))))))))))
    (else ce-eval-fail)))
(define (ce-eval-const-ir n)
  (if (not (pmap? n))
      ce-eval-fail
      (let ((op (jolt-get n ce-kw-op jolt-nil)))
        (cond
          ((eq? op ce-kw-const) (jolt-get n ce-kw-val jolt-nil))
          ((eq? op ce-kw-quote) (ce-eval-quoted-form (jolt-get n ce-kw-form jolt-nil) #t))
          ((eq? op ce-kw-the-var)
           (let ((vns (jolt-get n ce-kw-ns jolt-nil)) (vnm (jolt-get n ce-kw-name jolt-nil)))
             (if (and (string? vns) (string? vnm)) (jolt-var vns vnm) ce-eval-fail)))
          ((eq? op ce-kw-var)
           (let ((vns (jolt-get n ce-kw-ns jolt-nil)) (vnm (jolt-get n ce-kw-name jolt-nil)))
             (let ((c (and (string? vns) (string? vnm) (var-cell-lookup vns vnm))))
               (if (and c (var-cell-defined? c)) (var-cell-deref c) ce-eval-fail))))
          ((eq? op ce-kw-vector)
           (let* ((items (jolt-get n ce-kw-items empty-pvec)) (len (jolt-count items)))
             (let loop ((i 0) (acc '()))
               (if (fx>=? i len)
                   (apply jolt-vector (reverse acc))
                   (let ((v (ce-eval-const-ir (jolt-nth items i))))
                     (if (eq? v ce-eval-fail) ce-eval-fail (loop (fx+ i 1) (cons v acc))))))))
          ((eq? op ce-kw-map)
           (let ((pairs (jolt-get n ce-kw-pairs empty-pvec)))
             (if (not (ce-pairs-key-tag pairs))
                 ce-eval-fail
                 (let ((len (jolt-count pairs)))
                   (let loop ((i 0) (acc '()))
                     (if (fx>=? i len)
                         (apply jolt-hash-map (reverse acc))
                         (let* ((pr (jolt-nth pairs i))
                                (kv (ce-eval-const-ir (jolt-nth pr 0))))
                           (if (eq? kv ce-eval-fail) ce-eval-fail
                               (let ((vv (ce-eval-const-ir (jolt-nth pr 1))))
                                 (if (eq? vv ce-eval-fail) ce-eval-fail
                                     (loop (fx+ i 1) (cons vv (cons kv acc)))))))))))))
          ((eq? op ce-kw-set)
           (let ((items (jolt-get n ce-kw-items empty-pvec)))
             (if (not (ce-const-key-nodes-distinct? items))
                 ce-eval-fail
                 (let ((len (jolt-count items)))
                   (let loop ((i 0) (acc '()))
                     (if (fx>=? i len)
                         (apply jolt-hash-set (reverse acc))
                         (let ((v (ce-eval-const-ir (jolt-nth items i))))
                           (if (eq? v ce-eval-fail) ce-eval-fail (loop (fx+ i 1) (cons v acc))))))))))
          (else ce-eval-fail)))))

(define (jolt-eval-deferred-proc scm trace?)
  (if trace?
      (let* ((name (jolt-register-eval-marker-table! scm))
             (sfd (make-source-file-descriptor name (open-bytevector-input-port jolt-empty-bv)))
             (ann (call-with-values
                    (lambda ()
                      (get-datum/annotations (open-string-input-port scm) sfd 0))
                    (lambda (a p) a))))
        (eval ann (interaction-environment)))
      (eval (read (open-input-string scm)) (interaction-environment))))

;; The stand-in for a fn whose IR is kept. Its code is a thunk in two halves:
;; LOWER runs the passes and the emitter (jolt's compiler, Clojure code) and
;; answers (scm . trace?); FINISH hands that text to Chez. They are separate
;; because a root write that begins an override of a compiler-used var lowers
;; every waiting fn first (rt.ss jolt-seed-track-override!): it calls PRELOWER,
;; which swaps the stand-in's code for one holding the text, so the Chez compile
;; still waits for the first call. A first call whose own lowering was overtaken
;; by that -- the code is no longer the one it started from -- drops what it made
;; (it may have run against the new root, or raised under it) and forces the
;; stand-in again, which now finds the text or the installed procedure.
;;
;; NAMES is (start . count) for a fn that is a top-level form's argument, #f for
;; a def's init: the anon-literal numbers of its namespace it took when the form
;; loaded (ce-reserve-fn-names), so jfn$ns/$N names the same literal whichever
;; fn is called first, as it does when the form is compiled as it loads.
(define (ce-reserve-fn-names ns n)
  (cons (jolt-ce-reserve-fnsrc-names ns n) n))
(define (ce-make-deferred-ir-fn fn-node def-ns def-nm proto-snap names)
  (let-values (((mask vfixed) (ce-fn-arity-shape (jolt-get fn-node ce-kw-arities empty-pvec))))
    (letrec* ((with-proto
               (lambda (thunk)
                 (if (pair? proto-snap)
                     (dyn-with-frame (list (cons jolt-proto-override-cell proto-snap)) thunk)
                     (thunk))))
              (lower
               (lambda ()
                 (parameterize ((dyn-binding-stack '()))
                   (with-proto
                    (lambda ()
                      (let* ((ctx (make-analyze-ctx def-ns))
                             (pfn (jolt-ce-run-passes fn-node ctx))
                             (tr (jolt-ce-trace-frames?))
                             (scm (if def-nm
                                      (jolt-ce-emit-deferred-def-fn def-ns def-nm pfn)
                                      (jolt-ce-emit-deferred-arg-fn
                                       pfn def-ns (car names) (cdr names)))))
                        (cons scm tr)))))))
              (finish
               (lambda (pair)
                 (parameterize ((dyn-binding-stack '()))
                   (with-proto
                    (lambda () (jolt-eval-deferred-proc (car pair) (cdr pair)))))))
              (current? (lambda () (eq? (jolt-deferred-fn-pending-code w) code)))
              (code
               (make-deferred-code
                mask vfixed
                (lambda ()
                  (let ((p (guard (e ((not (current?)) #f))
                             (let ((pair (lower)))
                               (and (current?) (finish pair))))))
                    (jolt-seed-pending-remove! w)
                    (or p (deferred-fn-force! w))))))
              (prelower
               (lambda ()
                 (when (current?)
                   (let ((pair (lower)))
                     (jolt-deferred-fn-swap-code!
                      w code
                      (make-deferred-code mask vfixed (lambda () (finish pair))))))
                 (jolt-seed-pending-remove! w)))
              (w (jolt-make-deferred-fn code '())))
      ;; an override that began after ce-defer-ir-active? looked: lower it now
      (unless (jolt-seed-pending-add! w prelower)
        (deferred-fn-force! w))
      w)))

(define (ce-node-eval-site node)
  (let ((p (jolt-get node ce-kw-eval-site jolt-nil)))
    (if (pmap? p)
        (let ((l (jolt-get p ce-kw-line jolt-nil)) (c (jolt-get p ce-kw-column jolt-nil)))
          (if (and (fixnum? l) (fixnum? c)) (fx+ (fx* l 65536) (fxmin c 65535)) 0))
        0)))

(define (ce-aot-ir-record! cap ns armed node proto-snap)
  (let ((irc (jolt-aot-ir-capture)))
    (and irc (eq? (vector-ref irc 0) cap)
         (let ((chunk ((vector-ref irc 4) ns armed node (vector-ref irc 3))))
           (and chunk
                (begin
                  (let ((s (get-output-string cap)))
                    (when (fx>? (string-length s) 0)
                      (vector-set! irc 1 (cons (cons 's s) (vector-ref irc 1)))))
                  (vector-set! irc 1 (cons (cons 'i chunk) (vector-ref irc 1)))
                  (let ((pt (vector-ref irc 2)))
                    (for-each (lambda (e)
                                (let ((pns (caar e)) (pnm (cdar e)) (pk (cadr e)))
                                  (hashtable-set! pt (string-append pns "/" pnm)
                                                  (list pns pnm (jolt-nth pk 0) (jolt-nth pk 1)
                                                        (and (jolt-truthy? (jolt-nth pk 2)) #t)))))
                              proto-snap))
                  #t))))))

(define (ce-try-defer-ir-eval node ns armed cap)
  (let ((op (jolt-get node ce-kw-op jolt-nil)))
    (cond
      ;; Shape 1: top-level (def name (fn ...)) with constant or empty metadata.
      ((eq? op ce-kw-def)
       (let ((def-ns (jolt-get node ce-kw-ns jolt-nil))
             (def-nm (jolt-get node ce-kw-name jolt-nil))
             (init (jolt-get node ce-kw-init jolt-nil)))
         (if (not (and (string? def-ns) (string? def-nm)
                       (jolt-nil? (jolt-get node ce-kw-no-init jolt-nil))
                       (jolt-nil? (jolt-get node ce-kw-inline-token jolt-nil))
                       (pmap? init)
                       (eq? (jolt-get init ce-kw-op jolt-nil) ce-kw-fn)))
             (values #f #f)
             (let* ((meta (jolt-get node ce-kw-meta jolt-nil))
                    (has-meta? (and (pmap? meta) (fx>? (jolt-count meta) 0)))
                    (desc (cond
                            ((not has-meta?) #f)
                            ((jolt-truthy? (jolt-get meta ce-kw-macro jolt-nil)) ce-desc-fail)
                            (else (ce-meta-desc def-ns (jolt-get node ce-kw-meta-expr jolt-nil) meta)))))
               (if (eq? desc ce-desc-fail)
                   (values #f #f)
                   (let-values (((ok? proto-snap names) (ce-fn-ir-deferrable? init)))
                     (if (or (not ok?)
                             (and cap (not (ce-aot-ir-record! cap ns armed node proto-snap))))
                         (values #f #f)
                         (begin
                           (jolt-site-reset!)
                           (when armed
                             (let ((c (jolt-eval-site-cell)))
                               (when c (set-box! c (ce-def-site node)))))
                           (let* ((fn-val (ce-make-deferred-ir-fn init def-ns def-nm proto-snap #f))
                                  (cell (cond
                                          ((not has-meta?)
                                           (def-var-plain! def-ns def-nm fn-val))
                                          ((jolt-lazy-meta-off?)
                                           (def-var-with-meta! def-ns def-nm fn-val (lazy-meta-decode desc def-ns)))
                                          (else
                                           (def-var-lazy-meta! def-ns def-nm fn-val desc))))
                                  (fn-name (jolt-get init ce-kw-name jolt-nil))
                                  (pos (jolt-get node ce-kw-pos jolt-nil))
                                  (sreg? (and jolt-ce-source-reg?-fn (jolt-ce-source-reg?-fn))))
                             (when (and (or (jolt-ce-trace-frames?) sreg?)
                                        (string? fn-name) (pmap? pos))
                               (let* ((mnm (jolt-ce-munge-name-fn fn-name))
                                      (key (if sreg?
                                               (string-append (jolt-ce-munge-name-fn def-ns) "/" mnm)
                                               mnm))
                                      (file (jolt-get pos ce-kw-file jolt-nil))
                                      (line (let ((l (jolt-get pos ce-kw-line jolt-nil)))
                                              (if (fixnum? l) l 0)))
                                      (f-enc (cond
                                               ((jolt-nil? file) #f)
                                               ((string=? file (lazy-meta-ns-file def-ns ".clj")) #t)
                                               ((string=? file (lazy-meta-ns-file def-ns ".cljc")) 'c)
                                               (else file)))
                                      (k-enc (if (string=? key (string-append def-ns "/" def-nm)) #t key)))
                                 (srcreg-pend! def-ns def-nm (vector k-enc f-enc line))))
                             (values #t cell))))))))))
      ;; Shape 2: top-level protocol/multimethod registration with deferrable :fn arg(s).
      ((eq? op ce-kw-invoke)
       (let ((fnode (jolt-get node ce-kw-fn jolt-nil)))
         (if (not (and (pmap? fnode)
                       (eq? (jolt-get fnode ce-kw-op jolt-nil) ce-kw-var)))
             (values #f #f)
             (let ((fns (jolt-get fnode ce-kw-ns jolt-nil))
                   (fnm (jolt-get fnode ce-kw-name jolt-nil)))
               (if (not (and (string? fns) (string=? fns "clojure.core") (string? fnm)
                             (or (string=? fnm "register-inline-method")
                                 (string=? fnm "register-method")
                                 (string=? fnm "defmethod-setup")
                                 (string=? fnm "defmulti-setup"))))
                   (values #f #f)
                   (let ((fcell (var-cell-lookup fns fnm)))
                     (if (not (and fcell (var-cell-defined? fcell)))
                         (values #f #f)
                         (let* ((args-ir (jolt-get node ce-kw-args empty-pvec))
                                (n (jolt-count args-ir)))
                           ;; Phase 1: validate all args before any side effects.
                           (let loop ((i 0) (has-fn? #f) (plan '()) (all-psnaps '()))
                             (if (fx>=? i n)
                                 (if (or (not has-fn?)
                                         (and cap (not (ce-aot-ir-record! cap ns armed node all-psnaps))))
                                     (values #f #f)
                                     ;; in argument order: each fn takes its
                                     ;; anon-literal numbers as the form loads
                                     (let ((vals (let mk ((steps (reverse plan)))
                                                   (if (null? steps)
                                                       '()
                                                       (let* ((step (car steps))
                                                              (v (if (eq? (car step) 'fn)
                                                                     (ce-make-deferred-ir-fn
                                                                      (cadr step) ns #f (caddr step)
                                                                      (ce-reserve-fn-names ns (cadddr step)))
                                                                     (cdr step))))
                                                         (cons v (mk (cdr steps))))))))
                                       (jolt-site-reset!)
                                       (let ((res (parameterize ((jolt-eval-site-armed #f) (jolt-aot-capture #f))
                                                    (when armed
                                                      (let ((c (jolt-eval-site-cell)))
                                                        (when c (set-box! c (ce-node-eval-site node)))))
                                                    (apply jolt-invoke (var-cell-deref fcell) vals))))
                                         (values #t res))))
                                 (let ((a (jolt-nth args-ir i)))
                                   (if (and (pmap? a) (eq? (jolt-get a ce-kw-op jolt-nil) ce-kw-fn))
                                       (let-values (((ok? psnap names) (ce-fn-ir-deferrable? a)))
                                         (if (not ok?)
                                             (values #f #f)
                                             (loop (fx+ i 1) #t
                                                   (cons (list 'fn a psnap names) plan)
                                                   (if (null? psnap) all-psnaps (append psnap all-psnaps)))))
                                       (let ((v (ce-eval-const-ir a)))
                                         (if (eq? v ce-eval-fail)
                                             (values #f #f)
                                             (loop (fx+ i 1) has-fn? (cons (cons 'val v) plan) all-psnaps)))))))))))))))
      (else (values #f #f)))))

;; A form compiled under (binding [*compiler-options* {:direct-linking true}] ...)
;; gets what `jolt build` gives every app form: calls to the vars defined this
;; way bind their jv$ binding, small fns splice into their callers, and record
;; and protocol types are inferred (#1377). It is the JVM's direct-linking
;; contract: a caller compiled now keeps the body it saw when the callee is
;; redefined later, and ^:dynamic / ^:redef opt a var out. Off that binding the
;; spine stays open-world, exactly as before.
;;
;; The 3-arg run-passes takes the unit the back end emits with, which is the
;; unit the passes' inline/record-shape state must land on (run-passes'
;; invariant). The runtime spine's unit lives for the process, so the set of
;; direct-linked defs accumulates across forms the way a build's does across
;; namespaces.
(define jolt-ce-current-unit (var-deref "jolt.backend-scheme" "current-unit"))
(define (jolt-direct-link-emit node ctx emit)
  (parameterize ((hc-form-direct-link #t))
    (emit (jolt-ce-run-passes node ctx (jolt-ce-current-unit)))))

;; --- runtime defmacro -------------------------------------------------------
;; Shared with emit-image.ss (loaded after this). A defmacro lowers to a def of
;; its expander fn + a macro flag, exactly as the prelude emits build-time macros.

;; Is `f` a (defmacro ...) / (definline ...) form?
(define (ce-macro-form? f)
  (and (cseq? f)
       (let ((items (seq->list f)))
         (and (pair? items) (symbol-t? (car items))
              (let ((h (symbol-t-name (car items))))
                (or (string=? h "defmacro") (string=? h "definline")))))))

;; --- derived defmacro var metadata ------------------------------------------
;; The runtime spine gets a defmacro's :doc/:arglists for free (the analyzer's
;; defmacro arm derives them); this static mirror is for the image/build path,
;; which lowers the form via ce-defmacro->fn instead and used to drop the meta
;; entirely — every image-baked macro's (meta #'when) came back {:ns :name}.
;; Merge order matches the analyzer arm (and the JVM, where a defmacro IS a defn):
;; name ^meta < derived :arglists < docstring < leading attr-map < trailing one.
(define ce-kw-arglists (keyword #f "arglists"))
(define ce-kw-doc (keyword #f "doc"))

;; (quote x) -> x, else #f. The runtime path EVALUATES attr values, so a quoted
;; value must land as its datum, not as the (quote …) form.
(define (ce-quoted-datum v)
  (and (cseq? v)
       (let ((h (seq-first v)))
         (and (symbol-t? h) (jolt-nil? (hc-sym-ns h))
              (string=? (symbol-t-name h) "quote")))
       (let ((r (seq->list v)))
         (and (pair? r) (pair? (cdr r)) (cadr r)))))

;; A value the image can carry as quoted data with the same meaning the runtime
;; path's evaluation gives it: self-evaluating literals and vectors thereof. A
;; symbol or a call would evaluate to something else, so those entries are
;; skipped — they were dropped wholesale before, a skip is never a regression.
(define (ce-static-datum? v)
  (cond ((or (string? v) (number? v) (boolean? v) (char? v) (keyword-t? v)) #t)
        ((jolt-nil? v) #t)
        ((pvec? v)
         (let ((n (jolt-count v)))
           (let loop ((i 0))
             (or (= i n)
                 (and (ce-static-datum? (jolt-nth v i)) (loop (+ i 1)))))))
        (else #f)))

;; Fold an attr/name-meta pmap onto base, keeping only statically-safe values.
(define (ce-attr-onto base m)
  (pmap-fold m
    (lambda (k v acc)
      (let ((q (ce-quoted-datum v)))
        (cond (q (jolt-assoc acc k q))
              ((ce-static-datum? v) (jolt-assoc acc k v))
              (else acc))))
    base))

;; params-or-clauses -> jolt list of the param vectors as written, or #f.
(define (ce-derive-arglists after-meta)
  (cond ((null? after-meta) #f)
        ((cseq? (car after-meta))          ; multi-arity ([p] body…) clauses
         (apply jolt-list (map seq-first after-meta)))
        ((pvec? (car after-meta)) (jolt-list (car after-meta)))
        (else #f)))

;; The var meta pmap for a defmacro form's pieces, or #f when there is nothing.
(define (ce-defmacro-meta name-sym after-meta attr doc trail)
  (let* ((arglists (ce-derive-arglists after-meta))
         (nm-meta (hc-sym-meta name-sym))
         (m (jolt-hash-map))
         (m (if (pmap? nm-meta) (ce-attr-onto m nm-meta) m))
         (m (if arglists (jolt-assoc m ce-kw-arglists arglists) m))
         (m (if doc (jolt-assoc m ce-kw-doc doc) m))
         (m (if (pmap? attr) (ce-attr-onto m attr) m))
         (m (if (pmap? trail) (ce-attr-onto m trail) m)))
    (and (> (jolt-count m) 0) m)))

;; (defmacro NAME [docstring] [attr-map] params body...)
;; -> (values "NAME" (fn ...) meta-pmap-or-#f).
;; Strips a leading docstring (native string) + attr-map (a non-symbol pmap), then
;; re-heads the rest with `fn` so a destructured macro arglist desugars. Emits the
;; BARE fn (the caller wraps it in def-var! + mark-macro!), never a (def NAME ...) —
;; interning NAME would make require skip the real macro. The head is the QUALIFIED
;; clojure.core/fn, not a bare `fn`, so it resolves to the real fn macro even when
;; the macro being defined IS `fn` (schema's s/fn) or the ns excluded it.
;; The same [&form &env & declared] prefix the analyzer's defmacro arm applies
;; (analyzer/hints.clj macro-fn-arities) — this is the build/image path's lowering of
;; the same form, so the two must agree or an image-baked macro would answer a
;; different calling convention than a runtime-defined one.
(define ce-amp-form-sym (jolt-symbol #f "&form"))
(define ce-amp-env-sym (jolt-symbol #f "&env"))
(define (ce-macro-params pvec)
  (let* ((m (jolt-meta pvec))
         (items (let ((s (jolt-seq pvec))) (if (jolt-nil? s) '() (seq->list s))))
         (v (apply jolt-vector (cons ce-amp-form-sym (cons ce-amp-env-sym items)))))
    (if (jolt-nil? m) v (jolt-with-meta v m))))
(define (ce-macro-arities after)
  (cond ((null? after) after)                               ; (defmacro m) declares none
        ((pvec? (car after))                                 ; a lone (params body …)
         ;; normalized into ONE clause, as the reference does before it prepends
         ;; anything, so the shape matches analyzer/hints.clj macro-fn-arities exactly.
         (list (apply jolt-list (cons (ce-macro-params (car after)) (cdr after)))))
        (else
         (map (lambda (clause)                               ; ((params body …) …)
                (let ((es (seq->list clause)))
                  (apply jolt-list (cons (ce-macro-params (car es)) (cdr es)))))
              after))))
;; The forms after the docstring and leading attr-map, split into
;; [arity-forms . trailing-attr-map]. defmacro takes a trailing attr-map exactly
;; as defn does; running it through the arity lowering made it a bogus
;; ([&form &env]) clause. Only a MULTI-arity body can carry one — a single
;; `[params] body` is one clause already, so its last form is a map-returning
;; body. Matches analyzer/hints.clj macro-trail-attr, which is the runtime path's
;; spelling of this same split.
(define (ce-macro-trail-attr after)
  (if (and (pair? after) (not (pvec? (car after))) (pair? (cdr after)))
      (let loop ((xs after) (acc '()))
        (if (null? (cdr xs))
            (if (pmap? (car xs)) (cons (reverse acc) (car xs)) (cons after #f))
            (loop (cdr xs) (cons (car xs) acc))))
      (cons after #f)))

(define (ce-defmacro->fn f)
  (let* ((items (seq->list f))
         (name-sym (cadr items))
         (after-name (cddr items))
         (doc (and (pair? after-name) (string? (car after-name)) (car after-name)))
         (a1 (if doc (cdr after-name) after-name))
         (attr (and (pair? a1) (pmap? (car a1)) (car a1)))
         (a2 (if attr (cdr a1) a1))
         (split (ce-macro-trail-attr a2))
         (after-meta (car split))
         (trail (cdr split))
         (fn-sym (jolt-symbol "clojure.core" "fn")))
    (values (symbol-t-name name-sym)
            (apply jolt-list (cons fn-sym (ce-macro-arities after-meta)))
            (ce-with-form-position (ce-defmacro-meta name-sym after-meta attr doc trail) f))))

;; The form's reader position (:line/:column, and :file when compiling a file)
;; merged last, as the analyzer's stamp-def-pos does for a runtime defmacro and
;; the JVM Compiler does for every def: position beats an attr-map's :line.
(define (ce-with-form-position m f)
  (let ((p (hc-form-position f)))
    (if (jolt-nil? p)
        m
        (pmap-fold p (lambda (k v acc) (jolt-assoc acc k v)) (or m (jolt-hash-map))))))

;; Clojure's compilation-unit rule applies to a top-level MACRO CALL too: the
;; form is macroexpanded first, and when the expansion lands on (do ...) its
;; children are compiled+evaluated as their own top-level forms — that is how a
;; macro can emit (do (require …) (deftest …)) with the require in force before
;; the deftest compiles. The expansion here is a PROBE: a non-do expansion is
;; discarded and the ORIGINAL form goes to the analyzer unchanged (its macro
;; arm re-expands, keeping def position stamping and the rest of that path), so
;; only forms that really unroll take this route. Special-form heads never
;; expand, mirroring analyze-list's precedence; an expander that throws is the
;; analyzer's to report, with its source position.
(define ce-objx-cell #f)
(define ce-kw-top (keyword #f "top"))
(define (ce-expand-1-top ctx form)
  (unless ce-objx-cell
    (let ((c (var-cell-lookup "jolt.analyzer" "*objx*")))
      (when c (set! ce-objx-cell c))))
  (if ce-objx-cell
      (dyn-with-frame (list (cons ce-objx-cell ce-kw-top))
                      (lambda () (hc-expand-1 ctx form)))
      (hc-expand-1 ctx form)))

(define (ce-expand-to-top-do form ns)
  (hc-cached-expand-1 #f)
  (and (cseq? form)
       (let ((h0 (seq-first form)))
         (and (symbol-t? h0)
              (not (hc-special? (symbol-t-name h0)))
              (let ((ctx (make-analyze-ctx ns)))
                (and (hc-macro? ctx h0)
                     (let ((f1 (guard (e (#t #f)) (ce-expand-1-top ctx form))))
                       (and f1
                            (let loop ((f f1) (n 1))
                              (cond
                                ((not f) (hc-cached-expand-1 (vector form ns f1)) #f)
                                ((> n 100) #f)                    ; runaway expansion; leave it to the analyzer
                                ((ce-top-do? f) f)
                                ((and (cseq? f)
                                      (let ((h (seq-first f)))
                                        (and (symbol-t? h)
                                             (not (hc-special? (symbol-t-name h)))
                                             (hc-macro? ctx h))))
                                 (loop (guard (e (#t #f)) (hc-expand-1 ctx f)) (+ n 1)))
                                (else
                                 (hc-cached-expand-1 (vector form ns f1))
                                 #f)))))))))))

;; Compile + eval ONE already-read form in ns `ns`; returns the value.
;;
;; `ns` is the form's namespace for BOTH halves of the job: unqualified symbols
;; are analyzed against it, and the runtime current ns is pointed at it too, so
;; *ns*, resolve, macroexpand, and anything a macro reads through them agree with
;; the ns the form compiled in. They used to be able to disagree — the analyzer
;; took `ns` and the runtime kept whatever the last load left behind — which made
;; a runtime (defmacro …) intern into `ns` and then be invisible to the very
;; resolve/macroexpand that would have to find it.
;;
;; The switch is NOT restored on the way out. That is deliberate and it is what
;; makes an (ns …) work: a form is allowed to move the current ns and have the
;; move outlive it, which is how the loader threads one file's ns through the
;; rest of that file, and how (eval '(in-ns 'foo)) lands you in foo. A caller
;; that wants the ambient ns back saves and restores around the call, the way
;; Clojure's load binds *ns* to itself — ldr-require-ns does, per file. The build
;; walks (build.ss, emit-image.ss ei-for-each-form) set the ns themselves before
;; walking a namespace's forms and want it to stay set, so for them this is a
;; write of the value that is already there.
;;
;; A top-level (do ...) is UNROLLED — each subform compiled+eval'd in turn, like
;; Clojure's top-level do — so a runtime defmacro/def in an earlier subform is
;; visible (macro flag set, var interned) before a later subform is analyzed.
;; Only lists, symbols, and the persistent collections may carry code the
;; analyzer must compile; every other value — numbers, strings, keywords, and
;; opaque host objects (a #inst Date, a #uuid, a regex, a record, a function) —
;; evaluates to itself, as eval does on the JVM. (read-string builds those host
;; values eagerly, so eval must accept them without trying to analyze them.)
;; OUTER is the form the user wrote that FORM was unrolled from, a macro call
;; whose (do ...) expansion it is a child of, or #f. jolt.profile names a form's
;; code after it: a defrecord's methods are in its children.
(define (jolt-compile-eval-form form ns) (jolt-compile-eval-form/outer form ns #f))
(define (jolt-compile-eval-form/outer form ns outer)
  (if (or (cseq? form) (jolt-lazyseq? form) (empty-list-t? form) (symbol-t? form)
          (pvec? form) (pmap? form) (pset? form))
      (jolt-compile-eval-form* form ns outer)
      form))
(define (jolt-compile-eval-form* form ns outer)
  ;; Written with set-chez-ns! and guarded by a difference test, so this is
  ;; exactly what an (in-ns …) in the form itself would do — including the one
  ;; case where it does nothing: under a (binding [*ns* …]) the current ns
  ;; DERIVES from that binding (multimethods.ss chez-current-ns), the caller
  ;; passed it as `ns` in the first place, and the test is already false.
  (unless (string=? ns (chez-current-ns)) (set-chez-ns! ns))
  (cond
    ;; thread the current ns: an earlier subform may switch it (ns/in-ns call
    ;; set-chez-ns!), and the next subform must be ANALYZED in that ns so its defs
    ;; land there and its refs resolve (cross-ns def/require in one program).
    ((ce-top-do? form)
     (let loop ((fs (cdr (seq->list form))) (result jolt-nil) (cur ns))
       (if (null? fs)
           result
           (let ((r (jolt-compile-eval-form/outer (hc-propagate-pos form (car fs)) cur outer)))
             (loop (cdr fs) r (chez-current-ns))))))
    ;; a macro call whose expansion is a (do ...): unroll the expansion the same
    ;; way (each child re-enters, so nested macro-to-do chains unroll too). The
    ;; children are macro-built and carry no reader position, so each list child
    ;; without one inherits the call form's — an error in a child (an ns form's
    ;; failing :require, say) must still point at the form in the source file.
    ((ce-expand-to-top-do form ns)
     => (lambda (expansion)
          (jolt-compile-eval-form/outer
            (apply jolt-list
                   (cons (seq-first expansion)
                         (map (lambda (c) (hc-propagate-pos form c))
                              (cdr (seq->list expansion)))))
            ns (or outer form))))
    ;; defmacro is compiled like any other form — the analyzer lowers it to a def
    ;; of the expander fn + (mark-macro! …) so subsequent forms expand it. One
    ;; macro-expansion path (no separate spine interception).
    (else
     ;; record this form's source location first, so a compile- or run-time error
     ;; in it reports the right place.
     (jolt-enter-form! form)
     (let* ((armed (jolt-eval-site-armed))
            (ctx (make-analyze-ctx ns))
            (node (parameterize ((jolt-eval-site-armed #f))
                    (let ((n (parameterize ((hc-compiling-to-run #t))
                               (jolt-ce-analyze ctx form))))
                      (jolt-check-node! n)
                      n)))
            (cap (jolt-aot-capture)))
       (let-values (((deferred? val)
                     (if (ce-defer-ir-active? cap)
                         (ce-try-defer-ir-eval node ns armed cap)
                         (values #f #f))))
         (if deferred?
             val
             (let ((scm (jolt-emit-analyzed-node node ctx armed)))
               (when cap (put-string cap scm) (newline cap))
               ;; the run is a root as much as the compile was: expanding the form ran
               ;; macros, whose tail sites would otherwise be what a throw here reports.
               (jolt-site-reset!)
               ;; The run is replayed as itself: a cached load runs SCM, so whatever SCM
               ;; does when it runs — an (eval '(def keys 1)) in the ns body, a
               ;; load-string — happens again there on its own. Capture is off for the
               ;; run, so that work is not ALSO teed in after this form (twice on a warm
               ;; load: the def ran twice and a refer-replacement warning printed
               ;; twice). An eval a macro does while this form is ANALYZED stays
               ;; captured: SCM does not repeat it.
               ;; Only the form a load compiles is sited, not what its run compiles (an
               ;; eval in a def's value): jolt-eval-site-armed is off for the run.
               (let* ((run0 (lambda ()
                              (if (jolt-ce-trace-frames?)
                                  (jolt-eval-with-source scm form (or outer form) ns)
                                  (jolt-eval-top-form (read (open-input-string scm))))))
                      (run (if armed
                               ;; each sited form's run starts at its def's site (none for
                               ;; another form), which the back end does not record
                               (lambda () (parameterize ((jolt-eval-site-armed #f))
                                            (let ((c (jolt-eval-site-cell))) (when c (set-box! c (ce-form-site))))
                                            (run0)))
                               run0)))
                 (if cap
                     (parameterize ((jolt-aot-capture #f)) (run))
                     (run))))))))))

;; Source string -> value (read one form, compile + eval on Chez, in the
;; top-level environment where rt.ss's runtime procedures live).
(define (jolt-compile-eval src ns)
  (jolt-compile-eval-form (jolt-ce-read src) ns))

;; clojure.core/load-string: read every form from the source string and compile+
;; eval each in the current ns, returning the last value (nil for blank input).
;; Reads RAW forms (like loading a file) so reader literals — #inst/#uuid/#"regex"
;; and user #tag readers — stay as forms the analyzer compiles, rather than being
;; built into opaque values the way read-string does. `data-readers-active` and
;; `ldr-apply-readers` come from the loader, present in the CLI runtime; guard the
;; read so load-string still works in a bootstrap/build context without it.
;; Establishes default thread bindings for JVM-compiler vars so vendored code
;; that (set! *warn-on-reflection* …) at the file level finds a thread-local slot.
;;
;; The string is not the file that called load-string. The loader binds the
;; reader's file around a whole file load, and reading under it tagged the
;; string's forms with the CALLER's path: a diagnostic at the string's line 2
;; rendered against line 2 of the calling script, with a snippet of it, and
;; *file* inside the string answered the script. So the reader's file is off
;; here, as read-string's is (reader.ss jolt-read-form-raw), and *file* /
;; *source-path* are what the reference's Compiler.load binds for a reader with
;; no path: nil and "NO_SOURCE_FILE". Only the FILE goes: load-string is source,
;; and a read error in it keeps the :read-source phase a read-string's lacks.
;;
;; A tool that evaluates text it knows the file of (an editor's buffer, an nREPL
;; load-file with its file-path) passes that path as the second argument, as
;; Compiler.load takes a source path: the forms then carry it as :file, as a
;; file load's do (the position a def records, the trace, jolt.profile's
;; counts), and *file* / *source-path* are the path and its name. A third
;; argument is that name, as Compiler.load's sourceName (nREPL's load-file sends
;; it as file-name): *source-path* is exactly it, nil included. Without one the
;; name is the path's last segment, as a file load's is.
;; --- Compiler.load's CompilerException (rt.ss jolt-load-wrap) ---------------
;; What a top-level form's run throws leaves the load as a CompilerException:
;; "Syntax error macroexpanding at ([source:]line:col).", ex-data
;; {:clojure.error/phase :execution, :line, :column[, :source]}, the throw as
;; its cause. The position is the reader's before the form, past whitespace and
;; commas but not comments (Compiler.load's consumeWhitespaces then
;; LINE_BEFORE). A compile diagnostic (it carries :clojure.error/phase) and a
;; CompilerException a nested load raised go through as they are.
(define ce-kw-ref-phase (keyword "clojure.error" "phase"))
(define ce-kw-ref-line (keyword "clojure.error" "line"))
(define ce-kw-ref-column (keyword "clojure.error" "column"))
(define ce-kw-ref-source (keyword "clojure.error" "source"))
(define ce-kw-ref-symbol (keyword "clojure.error" "symbol"))
(define ce-kw-execution (keyword #f "execution"))
(define ce-compiler-exception "clojure.lang.Compiler$CompilerException")
;; Reader position bookkeeping, incremental so a load stays linear: the
;; (line . col) at offset TO, given LINE/COL at FROM. \r\n and a lone \r end a
;; line, as LineNumberingPushbackReader counts them.
(define (ce-skip-ws s i end)
  (if (and (fx<? i end)
           (let ((c (string-ref s i))) (or (char-whitespace? c) (char=? c #\,))))
      (ce-skip-ws s (fx+ i 1) end)
      i))
(define (ce-advance s from to line col)
  (let loop ((i from) (line line) (col col))
    (if (fx>=? i to)
        (cons line col)
        (let ((c (string-ref s i)))
          (cond ((char=? c #\newline) (loop (fx+ i 1) (fx+ line 1) 1))
                ((char=? c #\return)
                 (if (and (fx<? (fx+ i 1) to) (char=? (string-ref s (fx+ i 1)) #\newline))
                     (loop (fx+ i 2) (fx+ line 1) 1)
                     (loop (fx+ i 1) (fx+ line 1) 1)))
                (else (loop (fx+ i 1) line (fx+ col 1))))))))
;; A top-level form with no position of its own -- a bare symbol, keyword or
;; number, which carry no metadata -- left the current source at the form before
;; it, so `zzz` alone on line 5 was reported at line 3's def. The load loops call
;; this with a locator over their source text, and it records where the form
;; starts: past whitespace, commas and ; comments, as the reader skips them.
(define (ce-skip-ws+comments s i end)
  (let ((k (ce-skip-ws s i end)))
    (if (and (fx<? k end) (char=? (string-ref s k) #\;))
        (let eol ((k k))
          (cond ((fx>=? k end) k)
                ((memv (string-ref s k) '(#\newline #\return)) (ce-skip-ws+comments s k end))
                (else (eol (fx+ k 1)))))
        k)))
;; (line . col) at an index of S, advancing from the last index asked for, so a
;; load that asks once per unpositioned form scans its text at most once.
(define (make-ce-locator s)
  (let ((at 0) (pos '(1 . 1)))
    (lambda (k)
      (when (fx<? k at) (set! at 0) (set! pos '(1 . 1)))
      (set! pos (ce-advance s at k (car pos) (cdr pos)))
      (set! at k)
      pos)))
(define (ce-enter-unpositioned! form locate s i end path)
  (unless (pmap? (hc-form-position form))
    (let ((p (locate (ce-skip-ws+comments s i end))))
      (jolt-current-source
        (if (string? path)
            (jolt-hash-map hc-kw-line (car p) hc-kw-column (cdr p) hc-kw-file path)
            (jolt-hash-map hc-kw-line (car p) hc-kw-column (cdr p)))))))
(define (ce-wraps? raw)
  (and (or (jolt-throw-condition? raw) (serious-condition? raw))
       (let ((v (jolt-unwrap-throw raw)))
         (not (and (jolt-ex-info-record? v)
                   (or (equal? (jolt-ex-info-record-class-name v) ce-compiler-exception)
                       (let ((d (jolt-ex-info-record-data v)))
                         (and (pmap? d)
                              (not (jolt-nil? (jolt-get d ce-kw-ref-phase jolt-nil)))))))))))
(define (ce-load-exception raw source line col . sym)
  (let* ((v (jolt-unwrap-throw raw))
         (sym (and (pair? sym) (car sym)))
         (msg (string-append "Syntax error macroexpanding " (if sym (string-append sym " ") "") "at ("
                             (if source (string-append source ":") "")
                             (number->string line) ":" (number->string col) ")."))
         (data (let ((m (jolt-hash-map ce-kw-ref-phase ce-kw-execution
                                       ce-kw-ref-line line ce-kw-ref-column col)))
                 (let ((m (if source (jolt-assoc m ce-kw-ref-source source) m)))
                   (if sym (jolt-assoc m ce-kw-ref-symbol (jolt-symbol #f sym)) m))))
         (t (jolt-capture-throwable! (make-jolt-ex-info-record ce-compiler-exception msg v data 0))))
    (jolt-with-mutex jolt-load-wrap-mutex
      (hashtable-set! jolt-load-wrap-origins t raw))
    t))
;; --- where in a top-level def's value the throw happened (#1937) -----------
;; Compiler.eval evaluates a top-level def's value, and each call in it that
;; throws wraps the throw at its own line:col, so the innermost names the
;; failing call. The analyzer stamps those calls (:eval-site) and, for a form a
;; load runs, the back end brackets each with a push and a pop of the current
;; site (backend_scheme.clj emit, under *eval-sites?*). The site lives in a box
;; the form's jolt-load-run-form owns: a throw leaves the innermost unfinished
;; call there, a call that returns puts its caller's back. With no box (the same
;; text run from the AOT cache, which binds none: loader.ss
;; ldr-with-compiled-ns-vars) the pair does nothing.
;;
;; armed: the next form compiled under this load-run is sited. It is the FORM's
;; and not what that form runs: analysis and the run see it off, so a macro's
;; eval compiles as it would anywhere. An eval the run makes is sited on its own
;; (ce-eval-sited), with a box of its own, as Compiler.eval is re-entered.
(define jolt-eval-site-armed (make-thread-parameter #f))
(define jolt-eval-site-cell (make-thread-parameter #f))
(define (jolt-eval-site-in k)
  (let ((c (jolt-eval-site-cell))) (when c (set-box! c k))))
(define (jolt-eval-site-out k v)
  (let ((c (jolt-eval-site-cell))) (when c (set-box! c k)) v))
;; The source a sited throw names: Compiler.SOURCE (*source-path*, the file's
;; name, "NO_SOURCE_FILE" for a load-string), which the CompilerException an
;; InvokeExpr raises carries. Read at the raise, where it is still the form's. Compiler.load's own wrap of a
;; form names the load's path instead.
(define jolt-eval-site-spath #f)
(define (jolt-eval-site-source)
  (unless jolt-eval-site-spath
    (set! jolt-eval-site-spath (or (var-cell-lookup "clojure.core" "*source-path*") 'none)))
  (let ((v (if (eq? jolt-eval-site-spath 'none) #f (var-cell-deref jolt-eval-site-spath))))
    (if (string? v) v "NO_SOURCE_FILE")))
;; Run THUNK with a site box of its own, armed. A throw a stamped call left in
;; the box is raised as the CompilerException that call raises; anything else is
;; handed to FALLBACK (raw), whose result is raised.
(define (ce-run-sited thunk fallback)
  (let ((site (box 0)))
    ;; A handler, not a guard: it decides at the raise, before anything
    ;; unwinds. A guard whose clause declines re-raises by re-entering the
    ;; body's continuation, and a namespace load refuses to be re-entered (a
    ;; nested require's CompilerException came back as "Re-entered the load").
    ;; The wrapper is raised from the handler, so the stack unwinds once, past
    ;; the whole load, to whoever catches it. This handler is nearer than the
    ;; loader's, which records where a throw happened, so it records the
    ;; original here, where jolt-current-source is still this form's; the
    ;; loader's skips the wrapper.
    (with-exception-handler
      (lambda (raw)
        (let ((at (unbox site)))
          (cond ((not (ce-wraps? raw)) (raise-continuable raw))
                ((and (fixnum? at) (not (fx=? at 0)))
                 ;; a negative site is a def's own: DefExpr's wrap, which names def
                 (let ((k (fxabs at)))
                   (jolt-note-throw-source! raw)
                   (jolt-raise-thrown
                     (apply ce-load-exception raw (jolt-eval-site-source) (fxsrl k 16) (fxand k 65535)
                            (if (fx<? at 0) '("def") '())))))
                (else (fallback raw)))))
      (lambda ()
        (parameterize ((jolt-eval-site-armed #t) (jolt-eval-site-cell site))
          (thunk))))))

;; Run one top-level form of a load W (#f, or the #(source) jolt-load-wrap held
;; when the load started) read at POS (line . col). A throw from a top-level
;; def's value is reported at the call that raised it (jolt-eval-site-in),
;; anything else at POS.
(define (jolt-load-run-form w pos thunk)
  (if (not w)
      (thunk)
      (ce-run-sited thunk
        (lambda (raw)
          (jolt-note-throw-source! raw)
          (jolt-raise-thrown
            (ce-load-exception raw (let ((s (vector-ref w 0))) (and (string? s) s))
                               (car pos) (cdr pos)))))))

;; Compiler.eval: a call in an evaluated def's value that throws raises a
;; CompilerException at its own position, whether the eval is a REPL's, -e's,
;; or one inside a def's value while a load runs (where it names itself ahead of
;; the enclosing form's call). A throw that is not from one (a non-def form,
;; which Compiler.eval runs as a fn) goes on as it is.
(define (ce-run-eval-sited thunk) (ce-run-sited thunk raise-continuable))
(define (ce-eval-sited form ns)
  (ce-run-eval-sited (lambda () (jolt-compile-eval-form form ns))))

(define ls-file-cells #f)
(define (ls-file-name path)
  (let loop ((i (- (string-length path) 1)))
    (cond ((< i 0) path)
          ((char=? (string-ref path i) #\/) (substring path (+ i 1) (string-length path)))
          (else (loop (- i 1))))))
(define (jolt-eval-string s . source)
  (let ((end (string-length s))
        (path (and (pair? source) (string? (car source)) (car source)))
        (named? (and (pair? source) (pair? (cdr source))))
        ;; a load-string's Compiler.load wrap, for this load's own forms only
        (w (jolt-load-wrap))
        ;; a diagnostic's snippet in it reads this text, not the file on disk
        (noted (when (and (pair? source) (string? (car source)))
             (jolt-eval-source-text-set! (car source) s)))
        (drl (guard (_ (#t #f)) data-readers-active)))
    ;; Resolved once the vars exist (a bootstrap context may run this first),
    ;; the way ldr-with-file-vars resolves the loader's; until then no frame.
    (unless ls-file-cells
      (let ((f (var-cell-lookup "clojure.core" "*file*"))
            (sp (var-cell-lookup "clojure.core" "*source-path*")))
        (when (and f sp)
          (set! ls-file-cells (list (cons f jolt-nil) (cons sp "NO_SOURCE_FILE"))))))
    ;; The same frame ldr-with-file-vars gives a file and the loader gives a
    ;; compiled namespace, from the one definition of which vars that is — this
    ;; site listed two of the three by hand, so a (set! *unchecked-math* true)
    ;; inside a load-string escaped into the caller and changed what its later
    ;; arithmetic compiled to. It scopes through jolt-with-ns-load-vars rather
    ;; than a hand-rolled (dynamic-wind push! body pop!): a throw mid-load must
    ;; still unwind the frame, and so must a PARK — dyn-binding.ss documents why
    ;; the winder shape pushes a second frame when a fiber resumes inside it.
    (jolt-with-ns-load-vars
      (lambda ()
        (dyn-with-frame (cond ((not ls-file-cells) '())
                              (path (list (cons (car (car ls-file-cells)) path)
                                          (cons (car (cadr ls-file-cells))
                                                (if named? (cadr source) (ls-file-name path)))))
                              (else ls-file-cells))
          (lambda ()
            (parameterize ((rdr-source-file path) (jolt-load-wrap #f))
             (let ((locate (make-ce-locator s)))
              ;; rdr-read-top, not rdr-read-form: a stray close delimiter is
              ;; "Unmatched delimiter", raised when the read reaches it, after the
              ;; forms before it have run (Compiler.load). rdr-read-form hands it
              ;; back unconsumed, and the loop took that for the end of input.
              ;; pos is the reader's (line . col) at i, kept only for a wrap.
              (let loop ((i 0) (result jolt-nil) (pos '(1 . 1)))
                (if (>= i end)
                    result
                    (let* ((k (if w (ce-skip-ws s i end) i))
                           (pos (if w (ce-advance s i k (car pos) (cdr pos)) pos)))
                      (let-values (((form j) (rdr-read-top s k end)))
                        (if (> j k)
                            (loop j
                                  (if (rdr-eof? form)
                                      result
                                      ;; data readers run at the read, outside the wrap
                                      (let ((form (if drl (ldr-apply-readers form) form)))
                                        (let ((run (lambda ()
                                                     (ce-enter-unpositioned! form locate s k end path)
                                                     (jolt-compile-eval-form form (chez-current-ns)))))
                                          ;; no wrap: eval-string (a REPL entry) evaluates
                                          (if w (jolt-load-run-form w pos run) (ce-run-eval-sited run)))))
                                  (if w (ce-advance s k j (car pos) (cdr pos)) pos))
                            result)))))))))))))

;; eval / load-string are FUNCTIONS on the spine (the compiler image is resident
;; at runtime). eval takes an already-read FORM (e.g. from quote / list); it and
;; load-string compile+eval in the current ns. eval is removed from the analyzer's
;; special-symbol lists (host-contract.ss) so it resolves as an ordinary core var.
;;
;; A form with no position of its own (built by code, or read by read-string,
;; which stamps none) compiles at the position of the form being evaluated
;; around it, as the reference's Compiler takes LINE/COLUMN from the enclosing
;; load for any expression without :line metadata: its fns' frames, an `is` in
;; it and a def it makes name that line. A form that has one compiles at its
;; own, and the enclosing position is back once the eval returns, as the
;; reference's binding of LINE is popped.
(define (ce-eval-at-enclosing form)
  (let ((line (jolt-atom-val compiler-line-cell))
        (col (jolt-atom-val compiler-column-cell)))
    (if (and (cseq? form) (fixnum? line) (fx>? line 0)
             (jolt-nil? (hc-form-line form)))
        (let ((m (jolt-meta form)))
          (jolt-with-meta form
            (let ((m (if (pmap? m) m (jolt-hash-map))))
              (jolt-assoc (jolt-assoc m hc-kw-line line) hc-kw-column col))))
        form)))
(def-var! "clojure.core" "eval"
  (lambda (form)
    (let ((line (jolt-atom-val compiler-line-cell))
          (col (jolt-atom-val compiler-column-cell)))
      (dynamic-wind
        void
        (lambda () (ce-eval-sited (ce-eval-at-enclosing form) (chez-current-ns)))
        (lambda ()
          (jolt-atom-val-set! compiler-line-cell line)
          (jolt-atom-val-set! compiler-column-cell col))))))
;; load-string is Compiler.load over a string: *ns* is bound for the load, so
;; an (ns …) in the string does not leave the caller in that namespace. A REPL
;; is the one place that wants the switch to stick, and it gets it the way
;; clojure.main and nREPL do: it binds *ns* once for the session and evaluates
;; each entry with jolt.host/eval-string, the same loop without the binding,
;; reading *ns* afterwards.
(define (jolt-load-string s . source)
  (jolt-with-ns-bound
    (lambda ()
      (parameterize ((jolt-load-wrap (vector (and (pair? source) (string? (car source)) (car source)))))
        (apply jolt-eval-string s source)))))
;; clojure.core's takes the string alone, as the reference's does; jolt.host's
;; two take an optional source path (jolt-eval-string above)
(def-var! "clojure.core" "load-string" (lambda (s) (jolt-load-string s)))
(def-var! "jolt.host" "load-string" jolt-load-string)
(def-var! "jolt.host" "eval-string" jolt-eval-string)
;; load-reader: read the reader to its end and load that, as load-string does.
(def-var! "clojure.core" "load-reader"
  (lambda (rdr) (jolt-load-string ((var-deref "clojure.core" "slurp") rdr))))

;; --- jolt.scheme: the Scheme escape hatch (epic jolt-of08.6) ------------------
;; stdlib/jolt/scheme.clj is a thin veneer over these two. The contract is RAW:
;; nothing is marshaled in either direction — numbers, strings, booleans and
;; chars are shared representations anyway; everything else crosses as whatever
;; it is on the other side, and the docs say so. Host-specific by design.
;;
;; scheme-proc, the other half of jolt.scheme, is a top-level lookup that needs
;; no compiler and lives in host-contract.ss, so a compiler-dropped binary
;; still answers it; this file is left out of such a binary (build.ss
;; bld-emit-runtime), and scheme-eval-string is a dce-compile-ref for it.
;; scheme-eval-string reads SCHEME text with the Scheme reader (not jolt's) and
;; evaluates every form, returning the last value; definitions persist in the
;; interaction environment, where the runtime itself lives.
(def-var! "jolt.host" "scheme-eval-string"
  (lambda (s)
    (let ((p (open-input-string (jolt-need-string s))))
      (let loop ((last jolt-nil))
        (let ((form (read p)))
          (if (eof-object? form)
              last
              (loop (eval form))))))))

;; Initialize one-time lazy compiler globals before spawning parallel require
;; workers, and clear inherited per-form thread parameters inside each worker.
(define (jolt-ce-prepare-parallel!)
  (unless jolt-check-off?
    (unless jolt-check-form-fn
      (set! jolt-check-form-fn (var-deref "jolt.passes.types" "check-form"))
      (set! jolt-check-raise-fn (var-deref "jolt.passes.types" "raise-check-errors!"))
      (set! jolt-check-unit ((var-deref "jolt.passes.types" "new-unit")))))
  (unless jolt-ce-eval-sites-cell
    (set! jolt-ce-eval-sites-cell
      (or (var-cell-lookup "jolt.backend-scheme" "*eval-sites?*") 'none)))
  (unless ce-objx-cell
    (let ((c (var-cell-lookup "jolt.analyzer" "*objx*")))
      (when c (set! ce-objx-cell c))))
  (unless jolt-eval-site-spath
    (set! jolt-eval-site-spath
      (or (var-cell-lookup "clojure.core" "*source-path*") 'none)))
  (ce-init-defer-refs!))

(define (jolt-ce-with-parallel-worker thunk)
  (parameterize ((jolt-aot-capture #f)
                 (jolt-aot-capture-file #f)
                 (jolt-aot-ir-capture #f)
                 (jolt-eval-site-armed #f)
                 (jolt-eval-site-cell #f)
                 (jolt-current-source #f)
                 (jolt-throw-source #f)
                 (hc-cached-expand-1 #f))
    (thunk)))

(set! jolt-seed-booted? #t)

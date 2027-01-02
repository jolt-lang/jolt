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

;; The compiler is part of the boot image. A seed being reminted may predate
;; an emitter setting, so only call setters it provides. Keep namespace and
;; name together at each call so Gambit's browser profile retains the setter.
(define (jolt-ce-configure! ns name val)
  (let ((f (var-deref ns name)))
    (when (procedure? f) (f val))))
(define (jolt-ce-set-source-reg! on)
  (jolt-ce-configure! "jolt.backend-scheme" "set-source-reg!" on))
(define (jolt-ce-set-trace-frames! on)
  (jolt-ce-configure! "jolt.backend-scheme" "set-trace-frames!" on))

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
(define jolt-current-source (sa-make-fresh-parameter #f))
;; A namespace load can capture emitted text for a build (an output port),
;; or compile each form once for both execution and caching (a procedure).
(define jolt-aot-capture (sa-make-fresh-parameter #f))
;; The file that capture port was opened FOR. load-jolt-file* tees only while
;; loading that file: a nested load must not append its forms to the requiring
;; namespace's artifact, because the artifact already re-runs the require that
;; pulls it in. See load-jolt-file* for what leaked before this existed.
(define jolt-aot-capture-file (sa-make-fresh-parameter #f))
;; A def that replaces a refer warns at analysis (host-contract.ss hc-intern!);
;; the captured Scheme carries the same line so a cached load prints it too.
(set-hc-replacement-recorder!
  (lambda (msg)
    (let ((cap (jolt-aot-capture)))
      (when cap
        (if (procedure? cap)
            (cap msg)
            (begin (put-string cap "(ns-err-println ") (write msg cap) (put-string cap ")\n")))))))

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
;; Normalize a source position — either a pmap or the lightweight
;; #(file line col) vector aot-enter-unit! stores to avoid allocating a Clojure
;; persistent map per top-level form during AOT replay — into a pmap.
(define (jolt-source-position->pmap p)
  (cond ((pmap? p) p)
        ((and (vector? p) (fx=? (vector-length p) 3))
         (jolt-hash-map hc-kw-file (vector-ref p 0)
                        hc-kw-line (vector-ref p 1)
                        hc-kw-column (vector-ref p 2)))
        (else #f)))
(define (jolt-source-position-string p)
  (let ((p (jolt-source-position->pmap p)))
    (and (pmap? p)
         (let ((line (jolt-get p hc-kw-line jolt-nil))
               (col  (jolt-get p hc-kw-column jolt-nil))
               (file (jolt-get p hc-kw-file jolt-nil)))
           (if (jolt-nil? line)
               (and (string? file) (jolt-display-path file))
               (string-append
                 (if (jolt-nil? file) "" (string-append (jolt-display-path file) ":"))
                 (number->string line) ":"
                 (if (jolt-nil? col) "?" (number->string col))))))))
(define (jolt-current-source-string)
  (jolt-source-position-string (jolt-current-source)))
;; The position of the top-level form this thread entered last, as a {:line
;; :column [:file]} map, or nil. An nREPL eval reads it where it catches a
;; failure, to say which form of the eval'd text failed (the "(REPL:3)" of
;; clojure.main's err->msg) when no frame of the user's own names a line.
(def-var! "jolt.host" "current-source-position"
  (lambda () (or (jolt-source-position->pmap (jolt-current-source)) jolt-nil)))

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
(define jolt-throw-source (sa-make-fresh-parameter #f))
(define (jolt-note-throw-source! raw)
  (let ((cur (jolt-throw-source)))
    ;; a load's CompilerException wrapper keeps the position of the throw it
    ;; wraps: the report asks for that throw's (jolt-load-wrap-origin)
    (unless (or (and cur (eq? (car cur) raw))
                (not (eq? (jolt-load-wrap-origin raw) raw)))
      (jolt-throw-source (cons raw (jolt-source-position->pmap (jolt-current-source)))))))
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
(jolt-ce-configure! "jolt.backend-scheme" "set-prelude-mode!" #t)
;; How code is compiled as the program runs. emit-image.ss sets the compiler up for the
;; mint, tracing and the source registration off, so what loads it and then compiles for
;; the running program calls this again: a build before it loads the app (build.ss), whose
;; code goes to the cache `jolt run` reads, and the dev image (make-devboot.ss).
;; - Resolved var cells are cached per reference site (the big win for libraries / REPL
;;   code).
;; - Each fn def registers its source, so an uncaught error's backtrace names frames
;;   "ns/name (file:line)" the way an AOT build's does instead of falling back to bare
;;   Chez procedure names. One hashtable insert per def at definition time.
(define (jolt-ce-runtime-settings!)
  (jolt-ce-configure! "jolt.backend-scheme" "set-var-cache!" #t)
  (jolt-ce-set-source-reg! #t)
  (jolt-ce-set-trace-frames! jolt-trace-on?))
(jolt-ce-runtime-settings!)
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
    (jolt-ce-set-trace-frames! #t)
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
(define (jolt-trace-init! args)
  (let loop ((args args))
    (cond
      ((and (pair? args) (equal? (car args) "--no-trace"))
       (jolt-trace-set-off!)
       (loop (cdr args)))
      ((and (pair? args) (equal? (car args) "--lazy-ns"))
       (jolt-lazy-ns-set-on!)
       (loop (cdr args)))
      ((and (pair? args) (or (equal? (car args) "--no-lazy-ns")
                             (equal? (car args) "--eager-ns")))
       (jolt-lazy-ns-set-off!)
       (loop (cdr args)))
      (else
       (jolt-enable-trace!)
       args))))
;; Read the emitter's flag at eval time. It can change between forms.
(define jolt-ce-trace-frames?-fn (var-deref "jolt.backend-scheme" "trace-frames?"))
(define (jolt-ce-trace-frames?)
  (and (procedure? jolt-ce-trace-frames?-fn) (jolt-ce-trace-frames?-fn) #t))

;; One form's emitted text SCM as a datum: read from SCM, and when TRACED?
;; annotated with source objects under the marker table NAME.
(define (jolt-ce-scm-datum scm traced? name)
  (if traced?
      ;; The descriptor takes its checksum from bytes, so it gets the UTF-8 of
      ;; the text; the read takes the string itself. Annotation positions on a
      ;; textual port count characters either way, so they match what the
      ;; marker table counts in scm whatever the text holds (a name may be any
      ;; character); reading the string skips decoding the bytes back into the
      ;; characters we started with.
      (let ((sfd (make-source-file-descriptor name (open-bytevector-input-port (string->utf8 scm)))))
        (call-with-values
         (lambda () (get-datum/annotations (open-string-input-port scm) sfd 0))
         (lambda (a p) a)))
      (read (open-input-string scm))))
;; Compiled with one inline pass, as every form is that is compiled where it
;; loads (loader.ss aot-compile-namespace does the same).
(define ce-load-compile-settings '((inline-passes . 1)))
(define (jolt-ce-run-datum scm traced? name)
  (let ((form (jolt-ce-scm-datum scm traced? name)))
    (sa-call-with-compile-settings ce-load-compile-settings
      (lambda () (jolt-eval-top-form form)))))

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
(define (jolt-eval-with-source scm form written ns)
  (jolt-eval-with-source-at scm (hc-form-position form) written ns))
;; ...at position POS: its line is the base the text's relative markers count
;; from, which is FORM's own line only when FORM starts its unit
(define (jolt-eval-with-source-at scm pos written ns)
  (let ((name (jolt-register-eval-marker-table! scm pos written ns)))
    (sa-profile-compile
     (lambda () (jolt-ce-run-datum scm #t name)))))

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
;;   :lint   advice (a dead type hint, a doubtful call a macro made) — printed
;;           only when JOLT_CHECK is set
;;
;; A form checked by itself is held to what it alone proves. `jolt build` has the
;; whole program, so its emit walk also holds each call of one of the program's
;; own fns against the definition (jolt-check-program).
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
(define (jolt-check-init!)
  (unless jolt-check-form-fn
    (let ((f (var-deref "jolt.passes.types" "check-form"))
          (r (var-deref "jolt.passes.types.check" "raise-check-errors!"))
          (u ((var-deref "jolt.passes.types" "new-unit"))))
      (set! jolt-check-raise-fn r)
      (set! jolt-check-unit u)
      (memory-order-release)
      (set! jolt-check-form-fn f))))
(define (jolt-check-form node)
  (jolt-check-init!)
  ;; on a unit of its own: only what the form itself proves of its calls of core
  ;; fns — no var value, return type or caller from anywhere else, which a
  ;; redefinition could make wrong.
  (jolt-check-form-fn jolt-check-unit node))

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
(define jolt-check-in-build
  (sa-make-process-parameter #f "a build takes over the process, and its compile workers read it"))
;; What a build checks its forms by once it has them all (bld-program-check): a
;; procedure from a form's node to its diagnostics. #f where there is no more to go
;; by than the form.
(define jolt-check-program
  (sa-make-process-parameter #f "a build takes over the process, and its compile workers read it"))
(define jolt-check-printed (make-hashtable string-hash string=?))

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
              (unless (hashtable-contains? jolt-check-printed line)
                (when (jolt-check-in-build) (hashtable-set! jolt-check-printed line #t))
                (display line port)
                (newline port)))))
        (loop (seq-step s))))))
(define (jolt-check-run! check node warn?)
  (unless jolt-check-off?
    (let ((diags (guard (_ (#t #f)) (check node))))
      (when (and diags (not (jolt-nil? (jolt-seq diags))))
        (jolt-print-diags! diags warn?)
        (jolt-check-init!)
        ;; outside the guard: the verdict is the one thing allowed to fail a compile
        (jolt-check-raise-fn diags)))))
;; the runtime compile path: warnings only under JOLT_CHECK, and never in a
;; build's load phase (the emit walk reports those)
(define (jolt-check-node! node)
  (jolt-check-run! jolt-check-form node (and jolt-check-lint? (not (jolt-check-in-build)))))
;; a build's emit walk: every app form, warnings always
(define (jolt-check-build-node! node)
  (when (jolt-check-in-build)
    (jolt-check-run! (or (jolt-check-program) jolt-check-form) node #t)))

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
(define ce-form-site (sa-make-fresh-parameter 0))
(define ce-kw-op (keyword #f "op"))
(define ce-kw-def (keyword #f "def"))
(define ce-kw-eval-site (keyword #f "eval-site"))
(define ce-kw-line (keyword #f "line"))
(define ce-kw-column (keyword #f "column"))
;; A site key is line*65536+col; one counting from its unit's base also has
;; ce-site-rel-flag set, and the base is added back as the raise reads it
;; (values.ss jolt-unit-line-base, still the unit's there).
(define ce-site-rel-flag jolt-line-rel-flag)
(define (ce-site-line k)
  (if (fx>=? k ce-site-rel-flag)
      (fx+ (or (jolt-unit-line-base) 0) (fxsrl (fx- k ce-site-rel-flag) 16))
      (fxsrl k 16)))
(define (ce-def-site node)
  (let ((p (and (eq? (jolt-get node ce-kw-op jolt-nil) ce-kw-def)
                (jolt-get node ce-kw-eval-site jolt-nil))))
    (if (pmap? p)
        (let ((l (jolt-get p ce-kw-line jolt-nil)) (c (jolt-get p ce-kw-column jolt-nil)))
          ;; relative to the unit's base, as the back end's keys are (ce-site-line)
          (if (and (fixnum? l) (fixnum? c))
              (let* ((b (jolt-emit-line-base))
                     (k (if (and (fixnum? b) (fx>=? l b))
                            (fx+ ce-site-rel-flag (fx* (fx- l b) 65536))
                            (fx* l 65536))))
                (fx- 0 (fx+ k (fxmin c 65535))))
              0))
        0)))
;; --- per-form names -------------------------------------------------------------
;; A form compiles inside a name frame (converters.ss) seeded from the form
;; itself, so its emitted text does not depend on what compiled before it. The
;; base mixes the form's hash, its namespace and how many equal forms this load
;; has compiled before it: two (defanon) calls in one file still mint two
;; gensyms, while a reload, which binds a fresh count, mints the names it minted
;; last time. Bases start at 2^42, above the build's per-namespace ranges
;; (build.ss bld-name-base), and each form owns 2^20 numbers.
;; A runtime (eval form) outside any load binds the count to 'process instead
;; (clojure.core/eval below) and takes the next number of a process-wide count:
;; (dotimes [_ 2] (eval '(defanon))) is two compiles of one form in one run and
;; has to mint two names, as the JVM does, where with no table both counted 0
;; and defined one var. A count, not a table per form, so a program that evals
;; many distinct forms holds nothing per form; the same program run again still
;; draws the same numbers in the same order. A compile with nothing bound (the
;; compiler's own callers) counts 0.
(define jolt-form-occurrences (sa-make-fresh-parameter #f))
(define jolt-form-eval-count 0)
(define jolt-form-eval-count-mutex (make-mutex))
(define (jolt-form-name-base h ns tag)
  (let* ((t (jolt-form-occurrences))
         (occ (cond
                ((not t) 0)
                ((eq? t 'process)
                 ;; below 0, which is the first count a load gives a form, so
                 ;; an eval never repeats a load's names for the same form
                 (- 0 (jolt-form-eval-count-next!)))
                (else
                 (form-count-next! t (string-append tag ns ":" (number->string h)))))))
    (jolt-form-number h ns occ)))
(define (jolt-form-number h ns occ)
  (let ((m (modulo (+ (* h 2654435761) (* (jolt-hash ns) 40503) (* occ 2246822519))
                    (expt 2 39))))
    (+ (expt 2 42) (* m (expt 2 20)))))
;; What tells apart the generated classes of top-level forms (values.ss
;; jolt-emit-form). Counted like the names, so a file's classes keep their names
;; from one load to the next, as its cached code needs. A REPL entry and an eval are
;; not a file's: evaluating one again makes a new class, so those draw on the
;; process count, which the table of a load of no file holds (jolt-form-entry-key).
;; That count wraps here: the class graph keeps a class for good, so a program that
;; evaluates one reify forever holds this many classes for it and no more.
(define (form-count-table? t) (and t (not (eq? t 'process))))
(define jolt-form-entry-key "entry")
(define jolt-form-class-wrap 1024)
(set-jolt-emit-form-number!
  (lambda (form t)
    (let* ((h (jolt-hash form))
           (n (cond ((form-count-table? t)
                     (+ (hashtable-ref t jolt-form-entry-key 0)
                        (form-count-next! t (string-append "class:" (number->string h)))))
                    ((eq? t 'process) (jolt-form-eval-count-next!))
                    (else 0))))
      (jolt-form-number h "" (modulo n jolt-form-class-wrap)))))
(define (form-count-next! t key)
  (let ((n (hashtable-ref t key 0)))
    (hashtable-set! t key (+ n 1))
    n))
;; A def's literals (converters.ss). The numbers an entry or an eval gives start
;; past any a file's defs reach.
(define (jolt-form-eval-count-next!)
  (jolt-with-mutex jolt-form-eval-count-mutex
    (set! jolt-form-eval-count (+ jolt-form-eval-count 1))
    jolt-form-eval-count))
(define jolt-form-eval-stride (expt 2 20))
(set-jolt-def-literal-next!
  (lambda (key)
    (let ((t (jolt-form-occurrences)))
      (cond ((form-count-table? t)
             (+ (* jolt-form-eval-stride (hashtable-ref t jolt-form-entry-key 0))
                (form-count-next! t (string-append "literal:" key))))
            ((eq? t 'process) (* jolt-form-eval-stride (jolt-form-eval-count-next!)))
            (else #f)))))
(define (jolt-form-entry-occurrences)
  (let ((t (make-hashtable string-hash string=?)))
    (hashtable-set! t jolt-form-entry-key (jolt-form-eval-count-next!))
    t))
;; Run THUNK with the reader's counters in a frame of their own when the first
;; read of a form minted names (a #() literal, a `x# in a syntax-quote): the
;; form is read again from its text, src[i,j), with numbers seeded from that
;; text. READ is (lambda () (values form j)) over the reader at i.
(define (jolt-read-stable src i ns read)
  (let ((a0 rdr-anon-counter) (s0 rdr-sq-gensym-counter))
    (let-values (((form j) (read)))
      (if (and (eqv? a0 rdr-anon-counter) (eqv? s0 rdr-sq-gensym-counter))
          (values form j)
          (parameterize ((jolt-name-frame
                          (make-jolt-name-frame
                           (jolt-form-name-base (jolt-hash (substring src i j)) ns "r:"))))
            (read))))))
;; Bind a fresh occurrence count for one load (a file, an eval-string).
;; A load registers its literals strongly, eval'd or not (fn-form-registry.ss).
(define (jolt-with-form-occurrences thunk)
  (parameterize ((jolt-form-occurrences (make-hashtable string-hash string=?)))
    (jolt-with-fn-forms-transient #f thunk)))

(define (ce-emit-node node ctx armed)
  (ce-emit-node-with node ctx (if armed jolt-ce-emit-sited jolt-ce-emit)))
(define (ce-emit-node-with node ctx emit)
  (ce-marking-compile (lambda () (ce-emit-node-with* node ctx emit))))
(define (ce-emit-node-with* node ctx emit)
  (cond
    ((hc-compiler-direct-linking?) (jolt-direct-link-emit node ctx emit))
    ;; guarded inlining stashes and splices on the back end's unit, the one
    ;; the inline pass reads (run-passes' invariant), as direct-linking does.
    ;; Only untraced: a traced report names each fn from its own frame.
    ((and hc-guarded-inline-on (not (jolt-ce-trace-frames?)))
     (parameterize ((hc-form-guarded #t))
       (emit (jolt-ce-run-passes node ctx (jolt-ce-current-unit)))))
    (else (emit (jolt-ce-run-passes node ctx (jolt-ce-current-unit))))))

(define (ce-analyze-form form ns armed)
  (let* ((ctx (make-analyze-ctx ns))
         ;; the form runs as soon as it compiles (hc-late-bound-namespace?)
         (node (parameterize ((hc-compiling-to-run #t)) (jolt-ce-analyze ctx form))))
    (jolt-check-node! node)
    (when armed (ce-form-site (ce-def-site node)))
    (values node ctx)))

;; A compile that starts inside another form's compile runs with the compiler's
;; state fresh (#2193): the back end's dynamic vars (backend
;; with-fresh-emit-state) and the per-form parameters set here, which would
;; otherwise give a nested open-world eval a direct-linked form's inlining.
;; session/*in-emit?* marks a compile in progress, from its passes through its
;; emit (ce-emit-node-with, emit-top-form). Both are looked up on first use and
;; cached only once found: a seed that predates them (a remint's first pass)
;; compiles as before.
(define ce-in-emit-cell #f)
(define (ce-in-emit-cell*)
  (or ce-in-emit-cell
      (let ((c (var-cell-lookup "jolt.backend-scheme.session" "*in-emit?*")))
        (and c (begin (set! ce-in-emit-cell c) c)))))
(define ce-fresh-emit-fn #f)
(define (ce-fresh-emit-fn*)
  (or ce-fresh-emit-fn
      (let* ((c (var-cell-lookup "jolt.backend-scheme" "with-fresh-emit-state"))
             (f (and c (var-cell-root c))))
        (and (procedure? f) (begin (set! ce-fresh-emit-fn f) f)))))
(define (ce-with-fresh-emit-state thunk)
  (let ((c (ce-in-emit-cell*)))
    (if (and c (jolt-truthy? (jolt-var-get c)))
        (parameterize ((hc-form-direct-link #f)
                       (hc-form-guarded #f))
          (let ((f (ce-fresh-emit-fn*)))
            (if f (f thunk) (thunk))))
        (thunk))))
;; THUNK with a compile marked in progress. The binding primitive is looked up,
;; since Gambit relies on emit-top-form's own mark.
(define (ce-marking-compile thunk)
  (let ((c (ce-in-emit-cell*))
        (with-bindings (sa-baked-global 'jolt-with-thread-bindings)))
    (if (and c (procedure? with-bindings))
        (with-bindings (jolt-hash-map c #t) thunk)
        (thunk))))
(define (jolt-analyze-emit-form form ns)
  (ce-with-fresh-emit-state (lambda () (jolt-analyze-emit-form/fresh form ns))))
(define (jolt-analyze-emit-form/fresh form ns)
  (parameterize ((jolt-name-frame (make-jolt-name-frame (jolt-form-name-base (jolt-hash form) ns ""))))
    (jolt-analyze-emit-form* form ns)))
;; Snapshot of the default jolt-analyze-emit-form so ondemand.ss can detect a
;; monkey-patched emit hook (e.g. run-emit-stable.ss) and punt cleanly to it.
(define ce-default-analyze-emit-form jolt-analyze-emit-form)
(define (jolt-analyze-emit-form* form ns)
  (let ((armed (jolt-eval-site-armed)))
    (parameterize ((jolt-eval-site-armed #f))
      (let-values (((node ctx) (ce-analyze-form form ns armed)))
        (ce-emit-node node ctx armed)))))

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
;; (analyzer/tree.clj macro-fn-arities) — this is the build/image path's lowering of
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
         ;; anything, so the shape matches analyzer/tree.clj macro-fn-arities exactly.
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
;; body. Matches analyzer.clj macro-trail-attr, which is the runtime path's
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
         ;; the head carries the macro's name, which the analyzer gives the fn's
         ;; class (analyzer.clj baked-def-name), as a runtime defmacro's fn has it
         (fn-sym (jolt-with-meta (jolt-symbol "clojure.core" "fn")
                                 (jolt-hash-map (keyword "jolt" "def-name") (symbol-t-name name-sym)))))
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
;; the deftest compiles. Special-form heads never expand, mirroring
;; analyze-list's precedence.
;;
;; Returns (do . expansion) when the chain lands on a do, else the chain's
;; expansions as an eq?-keyed alist (form . expansion) for the analyzer
;; (hc-probe-expansions): a non-do form still goes to the analyzer unchanged,
;; keeping def position stamping and the rest of its macro arm, but each
;; expander runs once, as in Compiler.eval. They run through the analyzer's own
;; jolt.analyzer.objx/expand-1-top (looked up once the analyzer is loaded), so in the
;; context it would run them in. An expander that throws ends the chain, with what
;; it raised for its expansion (hc-raised): the analyzer raises that in turn, to
;; report the error with its source position.
;; The expansion runs in a name frame of its own, seeded from the form: what it
;; mints (defrecord's gensyms) ends up in the children's text, which must not
;; depend on what ran before. Only the expansion: the children compile in frames
;; of their own and run outside any.
(define ce-expand-1-top-cell #f)
(define (ce-expand-1-top ctx f)
  (unless ce-expand-1-top-cell
    (set! ce-expand-1-top-cell (var-cell-lookup "jolt.analyzer.objx" "expand-1-top")))
  (guard (e (#t (make-hc-raised e)))
    (if ce-expand-1-top-cell
        (jolt-invoke (var-cell-root ce-expand-1-top-cell) ctx f)
        (hc-expand-1 ctx f))))
(define (ce-expand-to-top-do form ns)
  (if (cseq? form)
      (parameterize ((jolt-name-frame (make-jolt-name-frame (jolt-form-name-base (jolt-hash form) ns "x:"))))
        (ce-expand-to-top-do* form ns))
      #f))
(define (ce-expand-to-top-do* form ns)
  (let ((ctx (make-analyze-ctx ns)))
    (let loop ((f form) (n 0) (chain '()))
      (cond
        ((> n 100) chain)                 ; runaway expansion; leave it to the analyzer
        ((ce-top-do? f) (cons 'do f))
        ((and (cseq? f)
              (let ((h (seq-first f)))
                (and (symbol-t? h)
                     (not (hc-special? (symbol-t-name h)))
                     (hc-macro? ctx h))))
         (let* ((x (ce-expand-1-top ctx f)) (chain (cons (cons f x) chain)))
           (if (hc-raised? x) chain (loop x (+ n 1) chain))))
        (else chain)))))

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
  (if (and (procedure? ce-ondemand-try-eval)
           (procedure? ce-ondemand-enabled?)
           (ce-ondemand-enabled?))
      (let ((r (ce-ondemand-try-eval form ns outer)))
        (if (eq? r ce-ondemand-punt)
            (jolt-compile-eval-form-fallback form ns outer)
            r))
      (jolt-compile-eval-form-fallback form ns outer)))
(define (jolt-compile-eval-form-fallback form ns outer)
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
    (else
     ;; record this form's source location first, so a compile- or run-time error
     ;; in it reports the right place, and so a macro the probe below expands
     ;; reads this form's *line*, not the last one's.
     (jolt-enter-form! form)
     (let* ((unit (or (let ((u (ce-punted-unit))) (and u (eq? (car u) form) u))
                      (ce-new-form-unit form)))
            (probe (ce-with-form-unit unit (lambda () (ce-expand-to-top-do form ns)))))
       (if (and (pair? probe) (eq? (car probe) 'do))
           (let ((expansion (cdr probe)))
             (jolt-compile-eval-form/outer
               (apply jolt-list
                      (cons (seq-first expansion)
                            (map (lambda (c) (hc-propagate-pos form c))
                                 (cdr (seq->list expansion)))))
               ns (or outer form)))
           (ce-compile-eval-one form ns outer probe unit))))))

;; The on-demand analyzer handles scripts and JOLT_ON_DEMAND=1.
(define ce-ondemand-try-eval (sa-baked-global 'jolt-ondemand-try-eval))
(define ce-ondemand-enabled? (sa-baked-global 'od-enabled?))
(define ce-ondemand-punt     (sa-baked-global 'od-punt))

;; BASE is the line the unit's lines are relative to (ce-unit-line-base), bound
;; as it runs, or #f when the form has no position.
(define (ce-run-thunk cap run0 base)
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
  (let ((run (if (jolt-eval-site-armed)
                 ;; each sited form's run starts at its def's site (none for
                 ;; another form), which the back end does not record
                 (lambda () (parameterize ((jolt-eval-site-armed #f))
                              (let ((c (jolt-eval-site-cell))) (when c (set-box! c (ce-form-site))))
                              (run0)))
                 run0)))
    (parameterize ((jolt-unit-line-base base)
                   (hc-replay-expansions #f))
      (if cap
          (parameterize ((jolt-aot-capture #f)) (run))
          (run)))))

;; a cache file replays the units in order, each after its base
(define (ce-capture-unit! cap scm base)
  (when base (put-string cap (format "(jolt-unit-line-base-set! ~a)\n" base)))
  (put-string cap scm) (newline cap))

(define (ce-run-emitted scm form ns outer base)
  (let ((cap (jolt-aot-capture)))
    (if (procedure? cap)
        (ce-run-thunk cap (cap scm base (ce-form-site)) base)
        (begin
          (when cap (ce-capture-unit! cap scm base))
          (ce-run-thunk cap
            (lambda ()
              (if (jolt-ce-trace-frames?)
                  (jolt-eval-with-source scm form (or outer form) ns)
                  (jolt-ce-run-datum scm #f #f))) base)))))

;; defmacro is compiled like any other form — the analyzer lowers it to a def
;; of the expander fn + (mark-macro! …) so subsequent forms expand it. One
;; macro-expansion path (no separate spine interception).
;; The line FORM starts on, the base its text's lines are relative to
;; (values.ss jolt-emit-line-base), or #f for a form with no position.
(define (ce-unit-line-base form)
  (let ((p (hc-form-position form)))
    (and (pmap? p)
         (let ((l (jolt-get p hc-kw-line)))
           (and (fixnum? l) (fx>? l 0) l)))))
;; A top-level form's unit, as jolt-emit-form holds it, and THUNK run in it: the
;; form's own macros expand there as well as the analyzer, so a class one of them
;; names (reify) is told apart like the rest. ce-punted-unit is the unit of a form
;; the on-demand compiler started and handed over (ondemand.ss od-fallback-eval).
(define (ce-new-form-unit form) (cons form (jolt-form-occurrences)))
(define ce-punted-unit (sa-make-fresh-parameter #f))
(define (ce-with-form-unit unit thunk)
  (parameterize ((jolt-emit-line-base (ce-unit-line-base (car unit))) (jolt-emit-form unit))
    (thunk)))
(define (ce-compile-eval-one form ns outer probe unit)
  (let ((base (ce-unit-line-base form)))
    (let ((scm (ce-with-form-unit unit
                 (lambda ()
                   (parameterize ((hc-probe-expansions probe))
                     (jolt-analyze-emit-form form ns))))))
      (ce-run-emitted scm form ns outer base))))

;; Source string -> value (read one form, compile + eval on Chez, in the
;; top-level environment where rt.ss's runtime procedures live).
(define (jolt-compile-eval src ns)
  (jolt-with-form-occurrences
   (lambda ()
     (let-values (((form j) (jolt-read-stable src 0 ns
                                            (lambda () (values (jolt-ce-read src) (string-length src))))))
       (jolt-compile-eval-form form ns)))))

;; clojure.core/load-string: read every form from the source string and compile+
;; eval each in the current ns, returning the last value (nil for blank input).
;; Reads RAW forms (like loading a file) so reader literals — #inst/#uuid/#"regex"
;; and user #tag readers — stay as forms the analyzer compiles, rather than being
;; built into opaque values the way read-string does. `ldr-data-readers?` and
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
(define ce-kw-execution (keyword #f "execution"))
;; Reader position bookkeeping, incremental so a load stays linear: the
;; (line . col) at offset TO, given LINE/COL at FROM. \r\n and a lone \r end a
;; line, as LineNumberingPushbackReader counts them.
(define (ce-skip-ws s i end)
  (if (and (fx<? i end)
           (let ((c (string-ref s i))) (or (java-whitespace? c) (char=? c #\,))))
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
  (let* ((from (rdr-text-start s))
         (start (cons (vector-ref from 2) (vector-ref from 3)))
         (at 0) (pos start))
    (lambda (k)
      (when (fx<? k at) (set! at 0) (set! pos start))
      (set! pos (ce-advance s at k (car pos) (cdr pos)))
      (set! at k)
      pos)))
;; PROC of the text of SOURCE, an answer of -read-source, the positions in it counted on
;; from where the text began in its stream. One that does not read raises its error.
(define (ce-with-source source proc)
  (let ((text (jolt-nth source 0)) (error (jolt-nth source 3)))
    (unless (jolt-nil? error) (jolt-throw error))
    (parameterize ((rdr-piece (vector text 0 (jolt-nth source 1) (jolt-nth source 2))))
      (proc text))))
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
                   (or (equal? (jolt-ex-info-record-class-name v) compiler-exception-class)
                       (let ((d (jolt-ex-info-record-data v)))
                         (and (pmap? d)
                              (not (jolt-nil? (jolt-get d exc-kw-phase jolt-nil)))))))))))
(define (ce-load-exception raw source line col . sym)
  (let ((t (compiler-exception (or source jolt-nil) line col
                               (if (and (pair? sym) (car sym)) (jolt-symbol #f (car sym)) jolt-nil)
                               ce-kw-execution (jolt-unwrap-throw raw))))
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
(define jolt-eval-site-armed (sa-make-fresh-parameter #f))
(define jolt-eval-site-cell (sa-make-fresh-parameter #f))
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
  (ce-run-sited/when ce-wraps? thunk fallback))
(define (ce-run-sited/when wrap? thunk fallback)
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
          (cond ((not (wrap? raw)) (raise-continuable raw))
                ((and (fixnum? at) (not (fx=? at 0)))
                 ;; a negative site is a def's own: DefExpr's wrap, which names def
                 (let ((k (fxabs at)))
                   (jolt-note-throw-source! raw)
                   (jolt-raise-thrown
                     (apply ce-load-exception raw (jolt-eval-site-source) (ce-site-line k) (fxand k 65535)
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

;; The frame of a load that is of no file: *file* nil and *source-path* NO_SOURCE_FILE.
;; Resolved once the vars exist (a bootstrap context may run this first), the way
;; ldr-with-file-vars resolves the loader's; until then no frame.
(define ls-file-cells '())
(define (ls-file-frame)
  (when (null? ls-file-cells)
    (let ((f (var-cell-lookup "clojure.core" "*file*"))
          (sp (var-cell-lookup "clojure.core" "*source-path*")))
      (when (and f sp)
        (set! ls-file-cells (list (cons f jolt-nil) (cons sp "NO_SOURCE_FILE"))))))
  ls-file-cells)
(define (ls-file-name path)
  (let loop ((i (- (string-length path) 1)))
    (cond ((< i 0) path)
          ((char=? (string-ref path i) #\/) (substring path (+ i 1) (string-length path)))
          (else (loop (- i 1))))))
;; ...of a text evaluated under PATH, with NAME for *source-path*. A REPL's entry that has
;; no path leaves both as the session has them.
(define (ls-text-frame load? path name)
  (let ((cells (ls-file-frame)))
    (cond ((and path (pair? cells))
           (list (cons (car (car cells)) path) (cons (car (cadr cells)) name)))
          (load? cells)
          (else '()))))
;; The same frame ldr-with-file-vars gives a file and the loader gives a
;; compiled namespace, from the one definition of which vars that is — this
;; site listed two of the three by hand, so a (set! *unchecked-math* true)
;; inside a load-string escaped into the caller and changed what its later
;; arithmetic compiled to. It scopes through jolt-with-ns-load-vars rather
;; than a hand-rolled (dynamic-wind push! body pop!): a throw mid-load must
;; still unwind the frame, and so must a PARK — dyn-binding.ss documents why
;; the winder shape pushes a second frame when a fiber resumes inside it.
;; A REPL's entry is no load, and what it set!s stays for the next one.
(define (jolt-with-text-frames load? path name thunk)
  ((if load? jolt-with-ns-load-vars jolt-with-repl-vars)
    (lambda ()
      (dyn-with-frame (ls-text-frame load? path name)
        (lambda ()
          (parameterize ((rdr-source-file path) (jolt-load-wrap #f)
                         ;; a text of no file compiles in memory, as an eval
                         ;; does, and its literals last as long as they are used
                         (fn-forms-transient? (or (not path) (fn-forms-transient?)))
                         (jolt-form-occurrences (if path (make-hashtable string-hash string=?)
                                                     (jolt-form-entry-occurrences))))
            (thunk)))))))
;; Evaluate the forms of S in turn, answering the last one's value. SOURCE is its path and
;; its *source-path*, either left out. EACH is #f, or a function called for each form with
;; one of no arguments that evaluates it, whose answer is the form's value: it may catch
;; what that throws, and the forms after it are evaluated all the same, except past a text
;; that does not read, where what it is given raises the read error. The names keep the
;; frames out of a program's trace (source-registry.ss srcreg-plumbing-name?).
(define (jolt-eval-text s each source)
  (let ((end (string-length s))
        (path (and (pair? source) (string? (car source)) (car source)))
        ;; a load-string's Compiler.load wrap, for this load's own forms only
        (w (jolt-load-wrap))
        (locate (make-ce-locator s))
        ;; asked before each form: one may set! *data-readers* for the next
        (drl? (guard (_ (#t (lambda () #f))) ldr-data-readers?)))
    ;; rdr-read-top, not rdr-read-form: a stray close delimiter is
    ;; "Unmatched delimiter", raised when the read reaches it, after the
    ;; forms before it have run (Compiler.load). rdr-read-form hands it
    ;; back unconsumed, and the loop took that for the end of input.
    (define (jolt-read-at k)
      (let-values (((form j) (jolt-read-stable s k (chez-current-ns) (lambda () (rdr-read-top s k end)))))
        ;; data readers run at the read, outside the wrap
        (values (if (and (not (rdr-eof? form)) (drl?)) (ldr-apply-readers form) form) j)))
    (define (jolt-read-for-each k)
      (guard (e (#t (jolt-invoke each (lambda () (raise e))) (values rdr-eof end)))
        (jolt-read-at k)))
    ;; no wrap: eval-string (a REPL entry) evaluates
    (define (jolt-run-read form k pos)
      (define (jolt-eval-read)
        (ce-enter-unpositioned! form locate s k end path)
        (jolt-compile-eval-form form (chez-current-ns)))
      (cond (w (jolt-load-run-form w pos jolt-eval-read))
            (each (jolt-invoke each (lambda () (ce-run-eval-sited jolt-eval-read))))
            (else (ce-run-eval-sited jolt-eval-read))))
    ;; pos is the reader's (line . col) at i, kept only for a wrap.
    (define (jolt-run-from i result pos)
      (if (>= i end)
          result
          (let* ((k (if w (ce-skip-ws s i end) i))
                 (pos (if w (ce-advance s i k (car pos) (cdr pos)) pos)))
            (let-values (((form j) ((if each jolt-read-for-each jolt-read-at) k)))
              (if (> j k)
                  (jolt-run-from j
                                 (if (rdr-eof? form) result (jolt-run-read form k pos))
                                 (if w (ce-advance s k j (car pos) (cdr pos)) pos))
                  result)))))
    ;; a diagnostic's snippet in it reads this text, not the file on disk
    (when path (jolt-eval-source-text-set! path s))
    (jolt-with-text-frames w path
      (and path (if (pair? (cdr source)) (cadr source) (ls-file-name path)))
      (lambda () (jolt-run-from 0 jolt-nil '(1 . 1))))))
(define (jolt-eval-string s . source) (jolt-eval-text s #f source))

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
        (lambda ()
          ;; the literals it compiles register as transient (fn-form-registry.ss)
          (jolt-with-fn-forms-transient #t
            (lambda ()
              (if (jolt-form-occurrences)
                  (ce-eval-sited (ce-eval-at-enclosing form) (chez-current-ns))
                  (parameterize ((jolt-form-occurrences 'process))
                    (ce-eval-sited (ce-eval-at-enclosing form) (chez-current-ns)))))))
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
  (unless (string? s)
    (jolt-cast-throw s "java.lang.String" (jolt-null-invoke "String.length()" "s")))
  (jolt-with-ns-bound
    (lambda ()
      (parameterize ((jolt-load-wrap (vector (and (pair? source) (string? (car source)) (car source)))))
        (apply jolt-eval-string s source)))))
;; clojure.core's takes the string alone, as the reference's does; jolt.host's
;; two take an optional source path (jolt-eval-string above)
(def-var! "clojure.core" "load-string" (lambda (s) (jolt-load-string s)))
(def-var! "jolt.host" "load-string" jolt-load-string)
(def-var! "jolt.host" "eval-string" jolt-eval-string)
(def-var! "jolt.host" "eval-forms" (lambda (s each . source) (jolt-eval-text s each source)))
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

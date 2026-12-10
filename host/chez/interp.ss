;; interp.ss — Tier-0 Chez Scheme IR closure evaluator and flat frame model.
;;
;; Loaded on Chez right after host/chez/seed/image.ss and immediately before
;; host/chez/compile-eval.ss (so gate-boot.ss and make-gateboot.ss include it,
;; while build.ss drop-compiler? drops it alongside 'image and 'compile-eval,
;; and Gambit never loads it).
;;
;; Naming rule (record-shadow-check.ss): every top-level definition and record
;; type in this file is prefixed with `t0-`, except the single probed entry
;; `jolt-tier0-try-eval` and the stats accessor `jolt-tier0-stats`.
;;
;; Seam contract with host/chez/compile-eval.ss:
;;   - Load order note: interp.ss loads immediately before compile-eval.ss, so
;;     references to compile-eval.ss globals (`jolt-check-in-build`,
;;     `jolt-aot-capture`, `jolt-ce-trace-frames?`, etc.) must appear ONLY
;;     inside lambdas, never evaluated at top-level load time.
;;   - compile-eval.ss probes `jolt-tier0-try-eval`, `t0-enabled?`, and `t0-punt`
;;     via `sa-baked-global` (never `(load "host/chez/interp.ss")`, since Gambit
;;     ##includes compile-eval.ss).
;;   - `jolt-tier0-try-eval` compiles the IR tree in one pass to `(lambda (frame) ...)`
;;     thunks over flat vector frames with by-value closure capture. If any
;;     unsupported or unknown op appears anywhere in the tree, compilation aborts
;;     via a one-shot escape continuation and returns `t0-punt` with zero side
;;     effects.
;;   - On a non-punt return, compile-eval.ss runs the returned zero-arg thunk
;;     through `ce-run-thunk` (site reset, eval-site cell, aot-capture off).

;; Unique punt sentinel (eq?-tested by compile-eval.ss; never a Clojure value).
(define t0-punt (list 't0-punt))

;; --- compiled-only switch ---------------------------------------------------
;; Tier-0 is the eval path; there is no user-facing switch. A test harness that
;; must run the compiled back end on the same forms (the parity census in
;; test/chez/tier0-test.ss, `run-unit.ss --compiled`) binds this to #t. A thread
;; parameter: a thread the harness forks inherits it.
(define t0-compiled-only (make-thread-parameter #f))
(define (t0-enabled?) (not (t0-compiled-only)))

;; --- stats & punt counters --------------------------------------------------
;; Thread-safe counters for verification and punt-census reporting.
(define t0-stats-mu (make-mutex))
(define t0-stat-attempts 0)
(define t0-stat-executed 0)
(define t0-stat-punted 0)
(define t0-stat-lazy-created 0)
(define t0-stat-lazy-materialized 0)
(define t0-stat-by-reason (make-eq-hashtable))
(define t0-stat-by-op (make-eq-hashtable))

(define (t0-hashtable->alist ht)
  (let-values (((ks vs) (hashtable-entries ht)))
    (let loop ((i 0) (acc '()))
      (if (>= i (vector-length ks))
          acc
          (loop (+ i 1) (cons (cons (vector-ref ks i) (vector-ref vs i)) acc))))))

(define (t0-record-punt! reason op)
  (jolt-with-mutex t0-stats-mu
    (set! t0-stat-attempts (+ t0-stat-attempts 1))
    (set! t0-stat-punted (+ t0-stat-punted 1))
    (hashtable-update! t0-stat-by-reason reason (lambda (n) (+ n 1)) 0)
    (when op
      (hashtable-update! t0-stat-by-op op (lambda (n) (+ n 1)) 0)))
  t0-punt)

(define (t0-record-executed!)
  (jolt-with-mutex t0-stats-mu
    (set! t0-stat-attempts (+ t0-stat-attempts 1))
    (set! t0-stat-executed (+ t0-stat-executed 1))))

;; Reset all Tier-0 counters (used by tests and punt-census harnesses).
(define (t0-stats-reset!)
  (jolt-with-mutex t0-stats-mu
    (set! t0-stat-attempts 0)
    (set! t0-stat-executed 0)
    (set! t0-stat-punted 0)
    (set! t0-stat-lazy-created 0)
    (set! t0-stat-lazy-materialized 0)
    (hashtable-clear! t0-stat-by-reason)
    (hashtable-clear! t0-stat-by-op)
    (set! t0-stat-tiered 0)
    (set! t0-stat-tier-failed 0)))

;; Return a snapshot alist:
;;   ((attempts . N) (executed . N) (punted . N)
;;    (lazy-created . N) (lazy-materialized . N)
;;    (by-reason . ((reason . N) ...))
;;    (by-op . ((op . N) ...)))
(define (jolt-tier0-stats)
  (jolt-with-mutex t0-stats-mu
    (list (cons 'attempts  t0-stat-attempts)
          (cons 'executed  t0-stat-executed)
          (cons 'punted    t0-stat-punted)
          (cons 'lazy-created t0-stat-lazy-created)
          (cons 'lazy-materialized t0-stat-lazy-materialized)
          (cons 'by-reason (t0-hashtable->alist t0-stat-by-reason))
          (cons 'by-op     (t0-hashtable->alist t0-stat-by-op))
          (cons 'tiered-up t0-stat-tiered)
          (cons 'tier-failed t0-stat-tier-failed)
          (cons 'tier-retained t0-retained))))

;; --- shared punt-census helpers ---------------------------------------------
(define t0-allowed-punt-ops
  '(ffi-layout ffi-fn ffi-callable native-region host
    let-values inline-guard proto-guard letrec-shape))

(define (t0-check-punt-census min-forms caps verbose? . opt-pct)
  (let ((min-pct (if (pair? opt-pct) (car opt-pct) 95)))
    (if (not (t0-enabled?))
        #t
            (let* ((s (jolt-tier0-stats))
                   (att (cdr (assq 'attempts s)))
                   (exe (cdr (assq 'executed s)))
                   (pun (cdr (assq 'punted s)))
                   (pct (if (> att 0) (inexact->exact (round (* 100.0 (/ exe att)))) 0))
                   (by-reason (list-sort (lambda (a b) (> (cdr a) (cdr b))) (cdr (assq 'by-reason s))))
                   (by-op (list-sort (lambda (a b) (> (cdr a) (cdr b))) (cdr (assq 'by-op s))))
                   (bad-r (filter (lambda (p) (not (assq (car p) caps))) by-reason))
                   (over-r (filter (lambda (p)
                                     (let ((c (assq (car p) caps)))
                                       (and c (> (cdr p) (cdr c)))))
                                   by-reason))
                   (bad-o (filter (lambda (p) (not (memq (car p) t0-allowed-punt-ops))) by-op))
                   (vacuous? (or (< att min-forms) (< (* exe 100) (* att min-pct))))
                   (ok? #t))
              (printf "~atier0-punt-census: forms=~a executed=~a (~a%) punted=~a\n"
                      (if verbose? "\n" "") att exe pct pun)
              (when verbose?
                (printf "  by-reason:")
                (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) by-reason)
                (newline)
                (printf "  by-op:")
                (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) by-op)
                (newline))
              (when vacuous?
                (set! ok? #f)
                (printf "TIER0-CENSUS FAIL: vacuous execution (~a/~a forms on Tier-0, need >=~a and >=~a%)\n"
                        exe att min-forms min-pct))
              (when (pair? bad-r)
                (set! ok? #f)
                (printf "TIER0-CENSUS FAIL: unexpected punt reason(s): ~s\n" bad-r))
              (when (pair? over-r)
                (set! ok? #f)
                (printf "TIER0-CENSUS FAIL: punt reason cap exceeded: ~s\n" over-r))
              (when (pair? bad-o)
                (set! ok? #f)
                (printf "TIER0-CENSUS FAIL: unexpected punted op(s): ~s\n" bad-o))
              ok?))))

(define t0-exit-census-done? #f)
(define t0-exit-census-spec #f)

(define (t0-census-spec-active? s)
  (and (string? s)
       (not (member (string-downcase s) '("" "0" "false" "no" "off")))))

;; Run once at exit when JOLT_TIER0_EXIT_CENSUS is set ("<min-forms>",
;; "<min-forms>:<unsupported-op-cap>", or "<min-forms>:<ucap>:<min-pct>").
;; Returns #t if disabled or passed, #f on census failure.
(define (t0-run-exit-census!)
  (if t0-exit-census-done?
      #t
      (let ((spec (or t0-exit-census-spec (getenv "JOLT_TIER0_EXIT_CENSUS"))))
        (if (not (t0-census-spec-active? spec))
            #t
            (begin
              (set! t0-exit-census-done? #t)
              (let* ((c1 (t0-string-index-char spec #\:))
                     (min-str (if c1 (substring spec 0 c1) spec))
                     (rest1 (and c1 (substring spec (+ c1 1) (string-length spec))))
                     (c2 (and rest1 (t0-string-index-char rest1 #\:)))
                     (cap-str (if c2 (substring rest1 0 c2) rest1))
                     (pct-str (and c2 (substring rest1 (+ c2 1) (string-length rest1))))
                     (min-n (and (string? min-str) (string->number min-str)))
                     (ucap  (and (string? cap-str) (string->number cap-str)))
                     (pct-n (and (string? pct-str) (string->number pct-str))))
                (t0-check-punt-census
                  (if (and (number? min-n) (exact? min-n) (integer? min-n) (> min-n 0)) min-n 1)
                  `((unsupported-op . ,(if (and (number? ucap) (exact? ucap) (integer? ucap) (>= ucap 0)) ucap 25))
                    (direct-linking . 10)
                    (compile-files . 10))
                  #f
                  (if (and (number? pct-n) (exact? pct-n) (integer? pct-n) (> pct-n 0)) pct-n 95))))))))

(define (t0-install-exit-census!)
  (let ((spec (getenv "JOLT_TIER0_EXIT_CENSUS")))
    (when (t0-census-spec-active? spec)
      (set! t0-exit-census-spec spec)
      ;; Clear from child env so subprocesses spawned by a test script do not
      ;; inherit the parent script's census thresholds.
      (sa-setenv! "JOLT_TIER0_EXIT_CENSUS" "")
      (let ((base (exit-handler)))
        (exit-handler
          (lambda args
            (let ((code (if (pair? args) (car args) 0)))
              (if (and (or (eqv? code 0) (eq? code #t))
                       (not (t0-run-exit-census!)))
                  (base 1)
                  (apply base args)))))))))

;; --- mandatory punt predicates ----------------------------------------------
;; Tier-0 always punts when any instrumentation, compilation, build, capture,
;; trace, or non-Chez target mode is active.
(define t0-compile-files-cell (var-cell-lookup "clojure.core" "*compile-files*"))
(define (t0-compile-files?)
  (unless t0-compile-files-cell
    (set! t0-compile-files-cell (var-cell-lookup "clojure.core" "*compile-files*")))
  (and t0-compile-files-cell
       (jolt-truthy? (var-cell-deref t0-compile-files-cell))))

;; loader.ss defines ldr-build-aot-cache?, which is absent in gate-boot.ss;
;; probe lazily via sa-baked-global and cache once present.
(define t0-ldr-build-aot-cache-param #f)
(define (t0-build-aot-cache?)
  (unless t0-ldr-build-aot-cache-param
    (let ((p (sa-baked-global 'ldr-build-aot-cache?)))
      (when (procedure? p) (set! t0-ldr-build-aot-cache-param p))))
  (and t0-ldr-build-aot-cache-param (t0-ldr-build-aot-cache-param) #t))

(define t0-kw-gambit (keyword #f "gambit"))
(define t0-backend-target-fn (var-deref "jolt.backend-scheme.session" "target"))
(define (t0-gambit-target?)
  (and (procedure? t0-backend-target-fn)
       (eq? (t0-backend-target-fn) t0-kw-gambit)))

(define t0-const-fold-fn (var-deref "jolt.passes.fold" "const-fold"))
(define t0-numeric-annotate-fn (var-deref "jolt.passes.numeric" "annotate"))
(define t0-map-src-forms-fn (var-deref "jolt.ir" "map-src-forms"))
(define t0-reduce-lit-forms-fn (var-deref "jolt.ir" "reduce-lit-forms"))
(define t0-source-reg?-fn (var-deref "jolt.backend-scheme.session" "source-reg?"))
(define t0-munge-name-fn (var-deref "jolt.backend-scheme.names" "munge-name"))
(define t0-munge-chars-fn (var-deref "jolt.backend-scheme.names" "munge-chars"))
(define t0-fnsrc-system-ns?-fn (var-deref "jolt.backend-scheme.fnsrc" "fnsrc-system-ns?"))

(define (t0-source-reg?)
  (and (procedure? t0-source-reg?-fn) (jolt-truthy? (t0-source-reg?-fn))))

(define t0-munge-name-mu (make-mutex))
(define t0-munge-name-cache (make-hashtable string-hash string=?))
(define (t0-munge-name s)
  (jolt-with-mutex t0-munge-name-mu
    (or (hashtable-ref t0-munge-name-cache s #f)
        (let ((r (if (procedure? t0-munge-name-fn) (t0-munge-name-fn s) s)))
          (hashtable-set! t0-munge-name-cache s r)
          r))))

;; Fast-path munge-chars for safe printable ASCII identifiers (matches
;; jolt.backend-scheme.names/munge-unsafe-ascii); falls back to munge-chars-fn
;; whenever any character may require escaping.
(define (t0-munge-chars-safe? s)
  (let ((n (string-length s)))
    (let loop ((i 0))
      (if (sa-ufx>=? i n)
          #t
          (let ((cp (char->integer (string-ref s i))))
            (if (or (fx<? cp 33) (fx>? cp 126)
                    (fx=? cp 34) (fx=? cp 35) (fx=? cp 36) (fx=? cp 39)
                    (fx=? cp 40) (fx=? cp 41) (fx=? cp 44) (fx=? cp 59)
                    (fx=? cp 91) (fx=? cp 92) (fx=? cp 93) (fx=? cp 96)
                    (fx=? cp 123) (fx=? cp 124) (fx=? cp 125))
                #f
                (loop (sa-ufx+ i 1))))))))

(define (t0-munge-chars s)
  (if (and (string? s) (t0-munge-chars-safe? s))
      s
      (if (procedure? t0-munge-chars-fn) (t0-munge-chars-fn s) s)))

(define (t0-fnsrc-system-ns? ns)
  (and (procedure? t0-fnsrc-system-ns?-fn)
       (jolt-truthy? (t0-fnsrc-system-ns?-fn ns))))

;; Fast keyword lookup on IR pmap nodes (always pmap? + keyword-t?, default jolt-nil).
;; Bypasses jolt-get's case-lambda, pmap?, and keyword-t? checks on array-mode IR maps.
(define (t0-ir-get m k)
  (let ((root (pmap-root m)))
    (if (not (hnode? root))
        (let ((n (vector-length root)))
          (let lp ((i 0))
            (cond ((sa-ufx>=? i n) jolt-nil)
                  ((eq? (sa-uvector-ref root i) k) (sa-uvector-ref root (sa-ufx+ i 1)))
                  (else (lp (sa-ufx+ i 2))))))
        (pmap-fast-get m k jolt-nil))))

;; References to compile-eval.ss globals (`jolt-check-in-build`,
;; `jolt-aot-capture`, `jolt-ce-trace-frames?`) live strictly inside this
;; lambda because interp.ss loads before compile-eval.ss.
(define (t0-mode-punt-reason)
  (cond
    ((sa-profile-instrumenting?) 'profile)
    ((jolt-debug-locals-instrumenting?) 'debug-locals)
    ;; jolt.profile's :frames (and sample! :keep-frames): code loaded now keeps
    ;; every caller's frame, a compile mode Tier-0 has no frames for
    ((jolt-keep-frames-instrumenting?) 'keep-frames)
    ((hc-compiler-direct-linking?) 'direct-linking)
    ((t0-compile-files?) 'compile-files)
    ((jolt-check-in-build) 'in-build)
    ((t0-build-aot-cache?) 'build-aot-cache)
    ;; An AOT namespace cache miss
    ;; runs Tier-0 with emit-only tee (`jolt-aot-tier0-tee` = #t). Other
    ;; capture paths (clojure.core/compile, jolt.loader call-with-capture,
    ;; build-jolt, explicit capture tests) keep `jolt-aot-tier0-tee` = #f
    ;; and punt cleanly to the compiler.
    ((and (jolt-aot-capture) (not (jolt-aot-tier0-tee))) 'aot-capture)
    ((not (eq? jolt-analyze-emit-form ce-default-analyze-emit-form)) 'emit-hook)
    ((t0-gambit-target?) 'gambit-target)
    ((or (not (procedure? t0-const-fold-fn))
         (not (procedure? t0-numeric-annotate-fn))) 'missing-passes)
    (else #f)))

;; --- interned IR keywords ---------------------------------------------------
(define t0-kw-op           (keyword #f "op"))
(define t0-kw-const        (keyword #f "const"))
(define t0-kw-local        (keyword #f "local"))
(define t0-kw-var          (keyword #f "var"))
(define t0-kw-the-var      (keyword #f "the-var"))
(define t0-kw-the-ns       (keyword #f "the-ns"))
(define t0-kw-if           (keyword #f "if"))
(define t0-kw-do           (keyword #f "do"))
(define t0-kw-let          (keyword #f "let"))
(define t0-kw-loop         (keyword #f "loop"))
(define t0-kw-recur        (keyword #f "recur"))
(define t0-kw-invoke       (keyword #f "invoke"))
(define t0-kw-fn           (keyword #f "fn"))
(define t0-kw-lazy-fn      (keyword #f "lazy-fn"))
(define t0-kw-def          (keyword #f "def"))
(define t0-kw-quote        (keyword #f "quote"))
(define t0-kw-vector       (keyword #f "vector"))
(define t0-kw-map          (keyword #f "map"))
(define t0-kw-set          (keyword #f "set"))
(define t0-kw-regex        (keyword #f "regex"))
(define t0-kw-inst         (keyword #f "inst"))
(define t0-kw-uuid         (keyword #f "uuid"))
(define t0-kw-bigdec       (keyword #f "bigdec"))
(define t0-kw-throw        (keyword #f "throw"))
(define t0-kw-try          (keyword #f "try"))
(define t0-kw-host-call    (keyword #f "host-call"))
(define t0-kw-host-static  (keyword #f "host-static"))
(define t0-kw-host-new     (keyword #f "host-new"))
(define t0-kw-set-field    (keyword #f "set-field"))
(define t0-kw-set-var      (keyword #f "set-var"))
(define t0-kw-defmacro     (keyword #f "defmacro"))
(define t0-kw-load-time-value (keyword #f "load-time-value"))
(define t0-kw-coerce       (keyword #f "coerce"))

(define t0-kw-val          (keyword #f "val"))
(define t0-kw-name         (keyword #f "name"))
(define t0-kw-ns           (keyword #f "ns"))
(define t0-kw-test         (keyword #f "test"))
(define t0-kw-then         (keyword #f "then"))
(define t0-kw-else         (keyword #f "else"))
(define t0-kw-statements   (keyword #f "statements"))
(define t0-kw-ret          (keyword #f "ret"))
(define t0-kw-bindings     (keyword #f "bindings"))
(define t0-kw-body         (keyword #f "body"))
(define t0-kw-letrec       (keyword #f "letrec"))
(define t0-kw-args         (keyword #f "args"))
(define t0-kw-arities      (keyword #f "arities"))
(define t0-kw-params       (keyword #f "params"))
(define t0-kw-rest         (keyword #f "rest"))
(define t0-kw-free-names   (keyword #f "free-names"))
(define t0-kw-reenv        (keyword #f "reenv"))
(define t0-kw-live-names   (keyword #f "live-names"))
(define t0-kw-nhints       (keyword #f "nhints"))
(define t0-kw-ahints       (keyword #f "ahints"))
(define t0-kw-ret-nhint    (keyword #f "ret-nhint"))
(define t0-kw-init         (keyword #f "init"))
(define t0-kw-no-init      (keyword #f "no-init"))
(define t0-kw-meta         (keyword #f "meta"))
(define t0-kw-meta-expr    (keyword #f "meta-expr"))
(define t0-kw-inline-token (keyword #f "inline-token"))
(define t0-kw-form         (keyword #f "form"))
(define t0-kw-items        (keyword #f "items"))
(define t0-kw-pairs        (keyword #f "pairs"))
(define t0-kw-source       (keyword #f "source"))
(define t0-kw-lit-form     (keyword #f "lit-form"))

;; The constants Tier-0 builds once per site -- a quoted form's value, a regex
;; literal, a constant collection literal -- by the form they were built from
;; (the quote's datum, the literal's :lit-form). A site packs such a form as it
;; is (t0-pack), so its tier-up analyzes that very form, and the compiled code
;; is handed this object for it (compile-eval.ss ce-live-const) instead of
;; building its own: the literal stays identical? across the tier-up, as it is
;; across calls on either tier. An entry lives as long as its form, which
;; the site's packed source keeps.
;; Ephemeron, not weak: a value built from its form may hold on to it.
(define t0-live-consts (make-ephemeron-eq-hashtable))
(define t0-live-mu (make-mutex))
(define (t0-live-const! form val)
  (when (and form (not (jolt-nil? form)))
    (jolt-with-mutex t0-live-mu (hashtable-set! t0-live-consts form val))))
(define (t0-live-const-ref form)
  (jolt-with-mutex t0-live-mu (hashtable-ref t0-live-consts form #f)))
(define (t0-live-const? form)
  (jolt-with-mutex t0-live-mu (hashtable-contains? t0-live-consts form)))
(define t0-kw-eval-site    (keyword #f "eval-site"))
(define t0-kw-line         (keyword #f "line"))
(define t0-kw-column       (keyword #f "column"))
(define t0-kw-expr         (keyword #f "expr"))
(define t0-kw-catch-sym    (keyword #f "catch-sym"))
(define t0-kw-catch-raw-sym (keyword #f "catch-raw-sym"))
(define t0-kw-catch-body   (keyword #f "catch-body"))
(define t0-kw-finally      (keyword #f "finally"))
(define t0-kw-target       (keyword #f "target"))
(define t0-kw-method       (keyword #f "method"))
(define t0-kw-class        (keyword #f "class"))
(define t0-kw-member       (keyword #f "member"))
(define t0-kw-entry        (keyword #f "entry"))
(define t0-kw-obj          (keyword #f "obj"))
(define t0-kw-field        (keyword #f "field"))
(define t0-kw-arg-casts    (keyword #f "arg-casts"))
(define t0-kw-kind         (keyword #f "kind"))
(define t0-kw-cast-fn      (keyword #f "cast-fn"))
(define t0-kw-return?      (keyword #f "return?"))
(define t0-kw-double       (keyword #f "double"))
(define t0-kw-long         (keyword #f "long"))
(define t0-kw-float        (keyword #f "float"))
(define t0-kw-doubles      (keyword #f "doubles"))
(define t0-kw-floats       (keyword #f "floats"))
(define t0-kw-num-kind     (keyword #f "num-kind"))
(define t0-kw-div-prim     (keyword #f "div-prim"))
(define t0-kw-fl-op        (keyword #f "fl-op"))
(define t0-kw-lng-op       (keyword #f "lng-op"))
(define t0-kw-fl-coerce    (keyword #f "fl-coerce"))
(define t0-kw-fl-unbox     (keyword #f "fl-unbox"))
(define t0-kw-fl-prim      (keyword #f "fl-prim"))
(define t0-kw-fl-aget      (keyword #f "fl-aget"))
(define t0-kw-fl-aset      (keyword #f "fl-aset"))
(define t0-kw-fl-float     (keyword #f "fl-float"))
(define t0-kw-v-aget       (keyword #f "v-aget"))
(define t0-kw-v-aset       (keyword #f "v-aset"))
(define t0-kw-v-alength    (keyword #f "v-alength"))
(define t0-kw-v-aclone     (keyword #f "v-aclone"))
(define t0-kw-b-aset       (keyword #f "b-aset"))
(define t0-kw-num-ret-guard (keyword #f "num-ret-guard"))
(define t0-kw-target-type  (keyword #f "target-type"))
(define t0-kw-str          (keyword #f "str"))
(define t0-kw-kw           (keyword #f "kw"))
(define t0-kw-sb           (keyword #f "sb"))
(define t0-kw-sbuf         (keyword #f "sbuf"))
(define t0-kw-dcast        (keyword #f "dcast"))
(define t0-kw-jvm-prim-ret (keyword #f "jvm-prim-ret"))
(define t0-kw-num-ret      (keyword #f "num-ret"))
(define t0-kw-num-read     (keyword #f "num-read"))
(define t0-kw-once         (keyword #f "once"))
(define t0-kw-pos          (keyword #f "pos"))
(define t0-kw-fnsrc-ns     (keyword #f "fnsrc-ns"))
(define t0-kw-src-ns       (keyword #f "src-ns"))
(define t0-kw-src-form     (keyword #f "src-form"))

(define (t0-op->symbol op)
  (if (keyword-t? op)
      (string->symbol (keyword-t-name op))
      'unknown))

;; --- compile-time and runtime records ---------------------------------------
;; All record types carry the `t0-` prefix and nongenerative uids.
(define-record-type t0-linfo
  (fields (mutable tbl) once-mask once-slot)
  (nongenerative jolt-t0-linfo-v1))

(define-record-type t0-cctx
  (fields punt-k (mutable armed) ns trace? source-reg? num?
          (mutable ltvs) (mutable pinned-ltvs)
          (mutable site-at) (mutable site-used) (mutable site-init)
          (mutable linfo) (mutable def-info)
          (mutable fnsrc-ns) (mutable fnsrc-def) (mutable fnsrc-cnt)
          (mutable fn-site) (mutable fn-frame) (mutable fn-rec)
          (mutable fn-self) (mutable fn-def-fqn) (mutable self-safe?)
          (mutable sw-slot) (mutable sw-used)
          (mutable callsites) (mutable fn-classes)
          (mutable known-procs) (mutable cur-line) (mutable node-line)
          (mutable fn-def-site) (mutable fn-ln-site-ln) (mutable fn-ln-site)
          ;; inside some fn's body: a literal there is not its form's outermost
          (mutable in-fn?))
  ;; A compile starts from the top-level inputs below; every other field is
  ;; per-scope state the compile fills in as it descends, so it starts empty.
  (protocol
    (lambda (new)
      (lambda (punt-k armed ns trace? source-reg? num? linfo fnsrc-ns)
        (new punt-k armed ns trace? source-reg? num?
             '() '() 0 #f #f            ; ltvs pinned-ltvs site-at site-used site-init
             linfo #f                   ; linfo def-info
             fnsrc-ns #f #f             ; fnsrc-ns fnsrc-def fnsrc-cnt
             #f #f #f                   ; fn-site fn-frame fn-rec
             #f #f #f                   ; fn-self fn-def-fqn self-safe?
             #f #f                      ; sw-slot sw-used
             #f '()                     ; callsites fn-classes
             '() #f #f                  ; known-procs cur-line node-line
             #f #f #f                   ; fn-def-site fn-ln-site-ln fn-ln-site
             #f))))                     ; in-fn?
  (nongenerative jolt-t0-cctx-v9))

(define-record-type t0-recur-target
  ;; unused: a mask of the target's own slots its body never reads (a loop
  ;; binding the liveness pass found dead), whose recur value is computed and
  ;; not stored; 0 for a fn's params
  (fields base arity body-cell clear-from unused)
  (nongenerative jolt-t0-recur-target-v3))

(define-record-type t0-arity-spec
  (fields n-fixed variadic? pbase frame-size body)
  (nongenerative jolt-t0-arity-spec-v1))

(define-record-type t0-fn-spec
  (fields mask vfixed self-slot once-mode single? single-arity fixed-vec var-spec
          class-name (mutable class-token)
          ;; #(name form ns free-names boxed) for a literal the compiled path would
          ;; register with fn-form-registry (fnsrc), else #f. free-names is the
          ;; :free-names pvec, in the same order as the closure's caps vector;
          ;; boxed is a vector of booleans marking the :letrec captures held
          ;; as boxes. Read by the embed-plan and image hooks below.
          src
          ;; a t0-tier when this site may be compiled once it is hot, else #f
          tier)
  (nongenerative jolt-t0-fn-spec-v5))

(define-record-type t0-fn-data
  (fields spec caps)
  (nongenerative jolt-t0-fn-data-v1))

;; A deferred fn body (t0-compile-lazy-fn): its analyzed IR, whose :src-forms
;; are t0-packed, and what the definition's compile was made under.
(define-record-type t0-lazy-site
  (fields (mutable state) (mutable wrapper) node pass-mode cells ns dyn epoch def-info
          trace? source-reg? fnsrc-ns fnsrc-def)
  (nongenerative jolt-t0-lazy-site-v5))

(define-record-type t0-frame-site
  (fields name rec line tail aux)
  (nongenerative jolt-t0-frame-site-v2))

(define t0-empty-frame (vector))

;; --- fn class hooks & live frame recovery -----------------------------------
;; Hook procedure-class-name-hook and procedure-class-token-hook so Tier-0
;; arity-wrapper procedures report their analyzer-assigned JVM class name
;; (fixing (class f), (str f), (pr-str f), seq on fn, protocol dispatch,
;; instance?, and ArityException messages) with zero per-call cost.
(define t0-prev-class-name-hook procedure-class-name-hook)
(set! procedure-class-name-hook
  (lambda (p)
    (if (and (wrapper-procedure? p) (t0-fn-data? (wrapper-procedure-data p)))
        (t0-fn-spec-class-name (t0-fn-data-spec (wrapper-procedure-data p)))
        (t0-prev-class-name-hook p))))

(define t0-prev-class-token-hook procedure-class-token-hook)
(set! procedure-class-token-hook
  (lambda (p)
    (if (and (wrapper-procedure? p) (t0-fn-data? (wrapper-procedure-data p)))
        (let* ((spec (t0-fn-data-spec (wrapper-procedure-data p)))
               (tok (t0-fn-spec-class-token spec)))
          (or tok
              (let ((cls (t0-fn-spec-class-name spec)))
                (and cls
                     (let ((t (jolt-class-for cls)))
                       (t0-fn-spec-class-token-set! spec t)
                       t)))))
        (t0-prev-class-token-hook p))))

;; A macro that returns a live Tier-0 closure: the compiled path rebuilds such a
;; value from its fn-form-registry row (state-image.ss image-embed-plan), keyed
;; by the closure's code name. A Tier-0 closure has no code name of its own --
;; every one shares interp.ss's lambdas -- so its spec carries the same row
;; (form, ns, free names) and its caps vector holds the captured values in
;; free-name order. Same plan shape as the registry arm.
(set! image-embed-plan-hook
  (lambda (p)
    (and (wrapper-procedure? p)
         (let ((d (wrapper-procedure-data p)))
           (and (t0-fn-data? d)
                (let ((src (t0-fn-spec-src (t0-fn-data-spec d))))
                  (and src
                       (not (t0-fn-spec-once-mode (t0-fn-data-spec d)))
                       (let* ((frees (vector-ref src 3))
                              (boxed (vector-ref src 4))
                              (caps (t0-fn-data-caps d))
                              (n (pvec-count frees)))
                         ;; A :letrec capture (letfn) is refused: its value is a
                         ;; closure that can capture this one back, and rebuilding
                         ;; each capture as code would recurse round the cycle.
                         (and (fx=? n (vector-length caps))
                              (not (let any ((i 0))
                                     (and (fx<? i n)
                                          (or (vector-ref boxed i) (any (fx+ i 1))))))
                              (jolt-hash-map
                                (keyword #f "kind") (keyword #f "fnsrc")
                                (keyword #f "form") (vector-ref src 1)
                                (keyword #f "ns") (vector-ref src 2)
                                (keyword #f "frees") frees
                                (keyword #f "vals")
                                (let loop ((i (fx- n 1)) (acc '()))
                                  (if (fx<? i 0)
                                      (apply jolt-vector acc)
                                      (loop (fx- i 1) (cons (vector-ref caps i) acc))))))))))))))

;; ...and a state image that holds one: the registration the compiled path's
;; literal would have (fn-form-registry.ss), its captured values given as
;; constant lives (state-image.ss image-recover-free-values). Not a :letrec
;; capture (a letfn sibling captures this one back, and a restore rebuilds each
;; capture from source first, round the cycle), nor a ^:once instance made
;; compiled, whose data lets its captures go (t0-instantiate-fn).
(set! image-fnsrc-hook
  (lambda (p)
    (and (wrapper-procedure? p)
         (let ((d (wrapper-procedure-data p)))
           (and (t0-fn-data? d)
                (let ((src (t0-fn-spec-src (t0-fn-data-spec d)))
                      (caps (t0-fn-data-caps d)))
                  (and src
                       (fx=? (pvec-count (vector-ref src 3)) (vector-length caps))
                       (not (exists (lambda (b) b) (vector->list (vector-ref src 4))))
                       (begin
                         (cons (vector-ref src 0)
                               (vector (vector-ref src 1) (vector-ref src 2) (vector-ref src 3)
                                       (let loop ((i (fx- (vector-length caps) 1)) (acc '()))
                                         (if (fx<? i 0)
                                             (apply jolt-vector acc)
                                             (loop (fx- i 1)
                                                   (cons (jolt-vector (vector-ref caps i)) acc))))
                                       #f #f #f))))))))))

;; ...and the name its frames carry, for the trace's protocol-impl table
;; (source-registry.ss jolt-note-proto-impl!): a tail call into a protocol method
;; lands below the impl's live frame, which the table names by this.
(set! jolt-proc-frame-name-hook
  (lambda (p)
    (and (wrapper-procedure? p)
         (let ((d (wrapper-procedure-data p)))
           (and (t0-fn-data? d)
                (let ((src (t0-fn-spec-src (t0-fn-data-spec d))))
                  (and src (string? (vector-ref src 0)) (vector-ref src 0))))))))

;; Mutable always-#f sentinel: keeps `site` live in t0-sf* continuation frames
;; across non-tail calls so Chez's continuation inspector recovers exact Tier-0
;; frames on exceptions, Thread/getStackTrace, and StackOverflowError without
;; any mutable shadow stack (100% safe across call/cc, fibers, and threads).
(define t0-frame-keep #f)

(set! srcreg-t0-site-of
  (lambda (io)
    (guard (e (#t #f))
      (let ((n (io 'length)))
        (let loop ((i 0))
          (if (fx>=? i n)
              #f
              (let ((v (((io 'ref i) 'ref) 'value)))
                (if (t0-frame-site? v) v (loop (fx+ i 1))))))))))
(set! srcreg-t0-site-frames
  (lambda (v)
    (let* ((nm (t0-frame-site-name v))
           (rec (or (t0-frame-site-rec v) (hashtable-ref source-registry nm #f))))
      (list (srcreg-frame nm rec (t0-frame-site-line v))))))
(set! srcreg-t0-frame-hook
  (lambda (io)
    (let ((v (srcreg-t0-site-of io)))
      (and v (srcreg-t0-site-frames v)))))

;; Dedicated non-tail call-site frame helpers. Every procedure name starts with
;; "t0-sf" so source-registry.ss inspects ONLY these frames for t0-frame-site.
;; Plain (no vreg-2 restore): used when tracing is off or callee cannot run jolt code.
(define (t0-sf-call0 site proc)
  (let ((r (proc))) (if t0-frame-keep site r)))
(define (t0-sf-call1 site proc v0)
  (let ((r (proc v0))) (if t0-frame-keep site r)))
(define (t0-sf-call2 site proc v0 v1)
  (let ((r (proc v0 v1))) (if t0-frame-keep site r)))
(define (t0-sf-call3 site proc v0 v1 v2)
  (let ((r (proc v0 v1 v2))) (if t0-frame-keep site r)))
(define (t0-sf-call4 site proc v0 v1 v2 v3)
  (let ((r (proc v0 v1 v2 v3))) (if t0-frame-keep site r)))
(define (t0-sf-apply site proc args)
  (let ((r (apply proc args))) (if t0-frame-keep site r)))

(define (t0-sf-inv0 site f)
  (let ((r (if (procedure? f) (f) (jolt-invoke-t0 f)))) (if t0-frame-keep site r)))
(define (t0-sf-inv1 site f v0)
  (let ((r (if (procedure? f) (f v0) (jolt-invoke-t1 f v0)))) (if t0-frame-keep site r)))
(define (t0-sf-inv2 site f v0 v1)
  (let ((r (if (procedure? f) (f v0 v1) (jolt-invoke-t2 f v0 v1)))) (if t0-frame-keep site r)))
(define (t0-sf-inv3 site f v0 v1 v2)
  (let ((r (if (procedure? f) (f v0 v1 v2) (jolt-invoke-t3 f v0 v1 v2)))) (if t0-frame-keep site r)))
(define (t0-sf-inv4 site f v0 v1 v2 v3)
  (let ((r (if (procedure? f) (f v0 v1 v2 v3) (jolt-invoke-t4 f v0 v1 v2 v3)))) (if t0-frame-keep site r)))
(define (t0-sf-inv-n site f vs)
  (let ((r (apply jolt-invoke f vs))) (if t0-frame-keep site r)))

;; Fused single-frame continuation call helpers: combine a non-tail call with
;; its enclosing tail continuation (unary op, binary op with constant operand,
;; or single-binding scalar-body `let`) into ONE 16-byte Chez frame carrying
;; only `site` (ret + site = 2 words, matching compiled's 1 frame per call and
;; keeping 100% deterministic traces with zero sampling).
(define (t0-sf-k-inv0 site f)
  (let ((r (if (procedure? f) (f) (jolt-invoke-t0 f))))
    ((t0-frame-site-aux site) r)))
(define (t0-sf-k-inv1 site f v0)
  (let ((r (if (procedure? f) (f v0) (jolt-invoke-t1 f v0))))
    ((t0-frame-site-aux site) r)))
(define (t0-sf-k-inv2 site f v0 v1)
  (let ((r (if (procedure? f) (f v0 v1) (jolt-invoke-t2 f v0 v1))))
    ((t0-frame-site-aux site) r)))
(define (t0-sf-k-inv3 site f v0 v1 v2)
  (let ((r (if (procedure? f) (f v0 v1 v2) (jolt-invoke-t3 f v0 v1 v2))))
    ((t0-frame-site-aux site) r)))

(define (t0-sf-k-inv0-t site f)
  (let ((r (if (procedure? f) (f) (jolt-invoke-t0 f))))
    (set-virtual-register! 2 (t0-frame-site-tail site))
    ((t0-frame-site-aux site) r)))
(define (t0-sf-k-inv1-t site f v0)
  (let ((r (if (procedure? f) (f v0) (jolt-invoke-t1 f v0))))
    (set-virtual-register! 2 (t0-frame-site-tail site))
    ((t0-frame-site-aux site) r)))
(define (t0-sf-k-inv2-t site f v0 v1)
  (let ((r (if (procedure? f) (f v0 v1) (jolt-invoke-t2 f v0 v1))))
    (set-virtual-register! 2 (t0-frame-site-tail site))
    ((t0-frame-site-aux site) r)))
(define (t0-sf-k-inv3-t site f v0 v1 v2)
  (let ((r (if (procedure? f) (f v0 v1 v2) (jolt-invoke-t3 f v0 v1 v2))))
    (set-virtual-register! 2 (t0-frame-site-tail site))
    ((t0-frame-site-aux site) r)))

;; Fused single-frame helper for general 1-binding `let` whose body reads outer
;; frame slots (1 Chez frame, 24 bytes: ret + site + frame).
;; Bind `p` in a nested `let` AFTER the call so Chez cannot hoist
;; `(t0-frame-site-aux site)` before the call and kill `site` across it.
(define (t0-sf-let1-inv0 site frame f)
  (let ((r (if (procedure? f) (f) (jolt-invoke-t0 f))))
    (let ((p (t0-frame-site-aux site)))
      (vector-set! frame (car p) r)
      ((cdr p) frame))))
(define (t0-sf-let1-inv1 site frame f v0)
  (let ((r (if (procedure? f) (f v0) (jolt-invoke-t1 f v0))))
    (let ((p (t0-frame-site-aux site)))
      (vector-set! frame (car p) r)
      ((cdr p) frame))))
(define (t0-sf-let1-inv2 site frame f v0 v1)
  (let ((r (if (procedure? f) (f v0 v1) (jolt-invoke-t2 f v0 v1))))
    (let ((p (t0-frame-site-aux site)))
      (vector-set! frame (car p) r)
      ((cdr p) frame))))
(define (t0-sf-let1-inv3 site frame f v0 v1 v2)
  (let ((r (if (procedure? f) (f v0 v1 v2) (jolt-invoke-t3 f v0 v1 v2))))
    (let ((p (t0-frame-site-aux site)))
      (vector-set! frame (car p) r)
      ((cdr p) frame))))

;; Traced non-tail call helpers with vreg-2 restore (site may be #f at top level).
(define (t0-sfr-call0 site sw proc)
  (let ((r (proc))) (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-call1 site sw proc v0)
  (let ((r (proc v0))) (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-call2 site sw proc v0 v1)
  (let ((r (proc v0 v1))) (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-call3 site sw proc v0 v1 v2)
  (let ((r (proc v0 v1 v2))) (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-call4 site sw proc v0 v1 v2 v3)
  (let ((r (proc v0 v1 v2 v3))) (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-apply site sw proc args)
  (let ((r (apply proc args))) (set-virtual-register! 2 sw) (if t0-frame-keep site r)))

(define (t0-sfr-inv0 site sw f)
  (let ((r (if (procedure? f) (f) (jolt-invoke-t0 f))))
    (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-inv1 site sw f v0)
  (let ((r (if (procedure? f) (f v0) (jolt-invoke-t1 f v0))))
    (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-inv2 site sw f v0 v1)
  (let ((r (if (procedure? f) (f v0 v1) (jolt-invoke-t2 f v0 v1))))
    (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-inv3 site sw f v0 v1 v2)
  (let ((r (if (procedure? f) (f v0 v1 v2) (jolt-invoke-t3 f v0 v1 v2))))
    (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-inv4 site sw f v0 v1 v2 v3)
  (let ((r (if (procedure? f) (f v0 v1 v2 v3) (jolt-invoke-t4 f v0 v1 v2 v3))))
    (set-virtual-register! 2 sw) (if t0-frame-keep site r)))
(define (t0-sfr-inv-n site sw f vs)
  (let ((r (apply jolt-invoke f vs)))
    (set-virtual-register! 2 sw) (if t0-frame-keep site r)))

;; --- lazy callsite registration & trace-site helpers ------------------------
;; Tier-0 def forms enqueue their raw callsites in a compact list rather than
;; populating rt.ss's 4+4 callsite hashtables eagerly at load time. Any stack
;; trace / backtrace read flushes all pending batches into jolt-register-callsite!
;; before querying, preserving identical trace output at zero cold-load cost.
(define t0-callsites-mu (make-mutex))
(define t0-callsites-flush-mu (make-mutex))
(define t0-pending-callsites '())
(define t0-pending-callsites-batches 0)
(define t0-pending-callsites-entries 0)
(define t0-pending-callsites-dirty? #f)
(define t0-pending-callsites-batch-limit 16384)
(define t0-pending-callsites-entry-limit 131072)

(define (t0-enqueue-callsites! cs)
  (let ((need-flush?
         (jolt-with-mutex t0-callsites-mu
           (set! t0-pending-callsites (cons cs t0-pending-callsites))
           (set! t0-pending-callsites-batches (fx+ t0-pending-callsites-batches 1))
           (set! t0-pending-callsites-entries (fx+ t0-pending-callsites-entries (length cs)))
           (set! t0-pending-callsites-dirty? #t)
           (or (fx>=? t0-pending-callsites-batches t0-pending-callsites-batch-limit)
               (fx>=? t0-pending-callsites-entries t0-pending-callsites-entry-limit)))))
    (when need-flush?
      (t0-flush-callsites!))))

(define (t0-flush-callsites!)
  (when (jolt-with-mutex t0-callsites-mu t0-pending-callsites-dirty?)
    (jolt-with-mutex t0-callsites-flush-mu
      (let loop ()
        (let ((batches (jolt-with-mutex t0-callsites-mu
                         (let ((b t0-pending-callsites))
                           (if (null? b)
                               (begin (set! t0-pending-callsites-dirty? #f) '())
                               (begin
                                 (set! t0-pending-callsites '())
                                 (set! t0-pending-callsites-batches 0)
                                 (set! t0-pending-callsites-entries 0)
                                 b))))))
          (when (pair? batches)
            (for-each
              (lambda (cs)
                (for-each
                  (lambda (e)
                    (let* ((fs (vector-ref e 0))
                           (lt (vector-ref e 1))
                           (ln (fxsrl lt 1))
                           (tl (fx=? (fxand lt 1) 1))
                           (a  (vector-ref e 2))
                           (b  (vector-ref e 3))
                           (callee (cond
                                     ((and a b) (string-append (t0-munge-name a) "/" (t0-munge-name b)))
                                     (b (t0-munge-name b))
                                     (else a))))
                      (jolt-register-callsite! fs ln callee tl)))
                  (reverse cs)))
              (reverse batches))
            (loop)))))))

(let ((orig-callees jolt-callsite-callees)
      (orig-exits   jolt-callsite-tail-exits)
      (orig-entries jolt-callsite-tail-entries)
      (orig-fncs    jolt-callsite-fn-callees)
      (orig-dyn     jolt-callsite-dynamic-tail-lines))
  (set! jolt-callsite-callees
    (lambda (fqn line)
      (t0-flush-callsites!)
      (orig-callees fqn line)))
  (set! jolt-callsite-tail-exits
    (lambda (fqn)
      (t0-flush-callsites!)
      (orig-exits fqn)))
  (set! jolt-callsite-tail-entries
    (lambda (fqn)
      (t0-flush-callsites!)
      (orig-entries fqn)))
  (set! jolt-callsite-fn-callees
    (lambda (fqn)
      (t0-flush-callsites!)
      (orig-fncs fqn)))
  (set! jolt-callsite-dynamic-tail-lines
    (lambda (fqn)
      (t0-flush-callsites!)
      (orig-dyn fqn))))

(define (t0-node-line node)
  (and (pmap? node)
       (let ((p (t0-ir-get node t0-kw-pos)))
         (and (pmap? p)
              (let ((l (t0-ir-get p t0-kw-line)))
                (and (fixnum? l) l))))))

(define (t0-make-site-ext cctx line tail aux)
  (let ((fnm (t0-cctx-fn-frame cctx)))
    (and fnm
         (make-t0-frame-site fnm
                             (t0-cctx-fn-rec cctx)
                             (and (t0-cctx-trace? cctx) line)
                             tail
                             aux))))

;; Cached plain t0-frame-site (tail=#f, aux=#f): shares one record per fn in
;; untraced mode and per consecutive line in traced mode.
(define (t0-make-site-at cctx line)
  (let ((fnm (t0-cctx-fn-frame cctx)))
    (and fnm
         (if (and (t0-cctx-trace? cctx) line)
             (if (eqv? line (t0-cctx-fn-ln-site-ln cctx))
                 (t0-cctx-fn-ln-site cctx)
                 (let ((s (make-t0-frame-site fnm (t0-cctx-fn-rec cctx) line #f #f)))
                   (t0-cctx-fn-ln-site-ln-set! cctx line)
                   (t0-cctx-fn-ln-site-set! cctx s)
                   s))
             (or (t0-cctx-fn-def-site cctx)
                 (let ((s (make-t0-frame-site fnm (t0-cctx-fn-rec cctx) #f #f #f)))
                   (t0-cctx-fn-def-site-set! cctx s)
                   s))))))

;; For nodes already entered via t0-compile-node (cur-line is up to date).
(define (t0-make-site-cur cctx)
  (t0-make-site-at cctx (t0-cctx-cur-line cctx)))

;; For nodes NOT entered via t0-compile-node (e.g. arity maps).
(define (t0-make-site cctx node)
  (t0-make-site-at cctx (and (t0-cctx-trace? cctx)
                             (or (t0-node-line node) (t0-cctx-cur-line cctx)))))

(define (t0-make-tail-site-cur cctx)
  (and (t0-cctx-trace? cctx)
       (let ((fs (t0-cctx-fn-site cctx)))
         (and fs (box (cons fs (or (t0-cctx-cur-line cctx) 0)))))))

(define (t0-note-sw! cctx)
  (let ((u (t0-cctx-sw-used cctx)))
    (when u (set-box! u #t)))
  (t0-cctx-sw-slot cctx))

(define (t0-record-invoke-callsite! cctx line fnode fop tail?)
  (when (and (t0-cctx-trace? cctx) line)
    (let ((fs (t0-cctx-fn-site cctx))
          (cs (t0-cctx-callsites cctx)))
      (when (and fs cs)
        (let ((lt (fx+ (fx* line 2) (if tail? 1 0))))
          (cond
            ((eq? fop t0-kw-var)
             (let ((ns (t0-ir-get fnode t0-kw-ns))
                   (nm (t0-ir-get fnode t0-kw-name)))
               (cond
                 ((and (string? ns) (string? nm))
                  (t0-cctx-callsites-set!
                    cctx
                    (cons (vector fs lt (and (t0-cctx-source-reg? cctx) ns) nm) cs)))
                 (tail?
                  (t0-cctx-callsites-set! cctx (cons (vector fs lt "?" #f) cs))))))
            ((eq? fop t0-kw-local)
             (let* ((nm (t0-ir-get fnode t0-kw-name))
                    (self (t0-cctx-fn-self cctx))
                    (c (cond
                         ((and (string? nm) self (string=? nm self)) fs)
                         ((and (string? nm) (assoc nm (t0-cctx-known-procs cctx))) => cdr)
                         (else #f))))
               (cond
                 (c (t0-cctx-callsites-set! cctx (cons (vector fs lt c #f) cs)))
                 (tail? (t0-cctx-callsites-set! cctx (cons (vector fs lt "?" #f) cs))))))
            (tail?
             (t0-cctx-callsites-set! cctx (cons (vector fs lt "?" #f) cs)))))))))

(define (t0-direct-self-call-for? fnode fn-self fn-def-fqn)
  (and (pmap? fnode)
       (let ((fop (t0-ir-get fnode t0-kw-op)))
         (cond
           ((eq? fop t0-kw-local)
            (and fn-self
                 (let ((nm (t0-ir-get fnode t0-kw-name)))
                   (and (string? nm) (string=? nm fn-self)))))
           ((eq? fop t0-kw-var)
            (and fn-def-fqn
                 (equal? (t0-ir-get fnode t0-kw-ns) (car fn-def-fqn))
                 (equal? (t0-ir-get fnode t0-kw-name) (cdr fn-def-fqn))))
           (else #f)))))

(define (t0-direct-self-call? fnode cctx)
  (t0-direct-self-call-for? fnode (t0-cctx-fn-self cctx) (t0-cctx-fn-def-fqn cctx)))

;; Mirror jolt.backend-scheme.fnsrc/fnsrc-name: per-def counter inside a def,
;; else thread name-frame slot 5 (deterministic hash-seeded counter), falling
;; back to a per-namespace counter outside a name frame.
(define t0-fnsrc-ns-mu (make-mutex))
(define t0-fnsrc-ns-counters (make-hashtable string-hash string=?))
(define (t0-next-fnsrc-name cctx fn-name)
  (let* ((fns (t0-cctx-fnsrc-ns cctx))
         (fdef (t0-cctx-fnsrc-def cctx))
         (cnt (t0-cctx-fnsrc-cnt cctx))
         (idx (if (and fdef cnt)
                  (let ((n (unbox cnt)))
                    (set-box! cnt (fx+ n 1))
                    n)
                  (or (jolt-name-frame-next! 5)
                      (jolt-with-mutex t0-fnsrc-ns-mu
                        (let ((n (hashtable-ref t0-fnsrc-ns-counters fns 0)))
                          (hashtable-set! t0-fnsrc-ns-counters fns (fx+ n 1))
                          n)))))
         (base (string-append "jfn$" (t0-munge-chars fns) "/"
                              (if fdef (t0-munge-chars fdef) "")
                              "$" (number->string idx))))
    (if (string? fn-name)
        (string-append base "/" (t0-munge-chars fn-name))
        base)))

(define (t0-punt! cctx reason op)
  ((t0-cctx-punt-k cctx) (cons reason op)))

;; --- lexical environment helpers --------------------------------------------
;; env is an alist of (name-string . binding), searched from the front so
;; inner bindings and later sequential let/loop bindings shadow earlier ones.
;; Plain locals store a fixnum slot index; `:letrec` (`letfn*`) locals store a
;; `(slot . #t)` pair whose frame slot holds a mutable box shared by mutually
;; recursive closures.
(define (t0-env-lookup env nm)
  (let ((p (assoc nm env)))
    (and p (cdr p))))

(define (t0-bump-max! max-box needed)
  (when (fx>? needed (unbox max-box))
    (set-box! max-box needed)))

;; --- quoted-data & literal materialization ----------------------------------
(define (t0-string-index-char s ch)
  (let ((n (string-length s)))
    (let loop ((i 0))
      (cond ((fx>=? i n) #f)
            ((char=? (string-ref s i) ch) i)
            (else (loop (fx+ i 1)))))))

(define (t0-with-quoted-meta form val is-list? keep-meta? cctx)
  (if (not keep-meta?)
      val
      (let ((m (jolt-meta form)))
        (if (and (pmap? m) (fx>? (pmap-cnt m) 0))
            (let ((m2 (if is-list? (pmap-dissoc m hc-kw-file) m)))
              (if (fx>? (pmap-cnt m2) 0)
                  (jolt-with-meta val (t0-materialize-quoted m2 #t cctx))
                  val))
            val))))

;; Reconstruct a quoted reader form or static metadata map as a live runtime
;; value, matching jolt.backend-scheme.literals/emit-quoted[-positioned].
;; When `keep-meta?` is #t (for `:quote`), collections keep their reader
;; metadata (with `:file` stripped from lists). When `#f` (static def meta),
;; collection reader metadata is not attached, while symbols always keep theirs.
(define (t0-materialize-quoted form keep-meta? cctx)
  (cond
    ((hc-literal? form) form)
    ((symbol-t? form)
     (let ((m (hc-sym-meta form))
           (sns (hc-sym-ns form))
           (nm (symbol-t-name form)))
       (let ((ns-arg (if (jolt-nil? sns) #f sns)))
         (if (and (pmap? m) (fx>? (pmap-cnt m) 0))
             (jolt-symbol/meta ns-arg nm (t0-materialize-quoted m keep-meta? cctx))
             (jolt-symbol ns-arg nm)))))
    ((hc-set? form)
     (let* ((items (hc-set-items form))
            (n (pvec-count items)))
       (let loop ((i 0) (acc '()))
         (if (fx<? i n)
             (loop (fx+ i 1)
                   (cons (t0-materialize-quoted (pvec-nth-d items i jolt-nil) keep-meta? cctx) acc))
             (t0-with-quoted-meta form (apply jolt-hash-set (reverse acc)) #f keep-meta? cctx)))))
    ((hc-list? form)
     (let* ((elems (hc-elements form))
            (n (pvec-count elems)))
       (let loop ((i 0) (acc '()))
         (if (fx<? i n)
             (loop (fx+ i 1)
                   (cons (t0-materialize-quoted (pvec-nth-d elems i jolt-nil) keep-meta? cctx) acc))
             (t0-with-quoted-meta form (apply jolt-list (reverse acc)) #t keep-meta? cctx)))))
    ((pvec? form)
     (let ((n (pvec-count form)))
       (if (fxzero? n)
           (t0-with-quoted-meta form empty-pvec #f keep-meta? cctx)
           (let ((v (make-vector n)))
             (let loop ((i 0))
               (if (fx<? i n)
                   (begin
                     (vector-set! v i (t0-materialize-quoted (pvec-nth-d form i jolt-nil) keep-meta? cctx))
                     (loop (fx+ i 1)))
                   (t0-with-quoted-meta form (make-pvec v) #f keep-meta? cctx)))))))
    ((hc-map? form)
     (let* ((pairs (hc-map-pairs form))
            (n (pvec-count pairs)))
       (if (fxzero? n)
           (t0-with-quoted-meta form empty-pmap #f keep-meta? cctx)
           (let loop ((i 0) (acc '()))
             (if (fx<? i n)
                 (let* ((pr (pvec-nth-d pairs i jolt-nil))
                        (k (t0-materialize-quoted (pvec-nth-d pr 0 jolt-nil) keep-meta? cctx))
                        (v (t0-materialize-quoted (pvec-nth-d pr 1 jolt-nil) keep-meta? cctx)))
                   (loop (fx+ i 1) (cons v (cons k acc))))
                 (t0-with-quoted-meta form (apply jolt-hash-map (reverse acc)) #f keep-meta? cctx))))))
    ((regex-t? form) (jolt-regex (regex-t-source form)))
    ((hc-inst? form) (jolt-inst-from-string (hc-inst-source form)))
    ((jclass? form) (jolt-class-for (jclass-name form)))
    ((hc-uuid? form) (jolt-uuid-from-string (hc-uuid-source form)))
    ((hc-bigdec? form) (jolt-bigdec-from-string (hc-bigdec-source form)))
    ((jbigdec? form) (jolt-bigdec-from-string (jbigdec->string form)))
    ((jinst? form) (jolt-inst-from-string (inst-rfc3339 form)))
    ((juuid? form) (jolt-uuid-from-string (juuid-s form)))
    ((jfloat? form) (jolt-float (jfloat-fl form)))
    ((hc-tagged? form)
     (let* ((tag (hc-tag-name form))
            (slash (t0-string-index-char tag #\/))
            (tns (and slash (substring tag 0 slash)))
            (tn (if slash (substring tag (fx+ slash 1) (string-length tag)) tag))
            (inner (t0-materialize-quoted (jolt-get form hc-kw-form jolt-nil) keep-meta? cctx)))
       (jolt-tagged-literal (jolt-symbol tns tn) inner)))
    ((jrec-record? form) form)
    ((not (jolt-nil? (hc-deftype-value-tag form))) form)
    (else (if cctx
              (t0-punt! cctx 'unsupported-op 'quote)
              (error 't0-materialize-quoted "unsupported quoted form" form)))))

;; Check whether a Scheme list of IR key/element nodes are all `:const` nodes
;; with pairwise distinct values under `jolt=2` (mirrors ir/distinct-const-keys?).
(define (t0-distinct-const-keys? key-nodes)
  (or (null? key-nodes)
      (null? (cdr key-nodes))
      (let check-const ((ks key-nodes) (vals '()))
        (if (null? ks)
            ;; Verify pairwise distinctness under jolt=2.
            (let outer ((vs vals))
              (if (null? vs)
                  #t
                  (let ((v (car vs)))
                    (let inner ((rest (cdr vs)))
                      (cond ((null? rest) (outer (cdr vs)))
                            ((jolt=2 v (car rest)) #f)
                            (else (inner (cdr rest))))))))
            (let ((k (car ks)))
              (if (and (pmap? k) (eq? (t0-ir-get k t0-kw-op) t0-kw-const))
                  (check-const (cdr ks) (cons (t0-ir-get k t0-kw-val) vals))
                  #f))))))

(define (t0-eager-const-coll? node)
  (and (pmap? node)
       (let ((op (t0-ir-get node t0-kw-op)))
         (cond
           ((or (eq? op t0-kw-const) (eq? op t0-kw-quote) (eq? op t0-kw-regex)) #t)
           ((eq? op t0-kw-vector)
            (let* ((items (t0-ir-get node t0-kw-items))
                   (n (if (pvec? items) (pvec-count items) 0)))
              (let loop ((i 0))
                (or (fx>=? i n)
                    (and (t0-eager-const-coll? (pvec-nth-d items i jolt-nil))
                         (loop (fx+ i 1)))))))
           ((eq? op t0-kw-set)
            (let* ((items (t0-ir-get node t0-kw-items))
                   (n (if (pvec? items) (pvec-count items) 0)))
              (let loop ((i 0))
                (or (fx>=? i n)
                    (and (t0-eager-const-coll? (pvec-nth-d items i jolt-nil))
                         (loop (fx+ i 1)))))))
           ((eq? op t0-kw-map)
            (let* ((pairs (t0-ir-get node t0-kw-pairs))
                   (n (if (pvec? pairs) (pvec-count pairs) 0)))
              (let loop ((i 0))
                (or (fx>=? i n)
                    (let ((pr (pvec-nth-d pairs i jolt-nil)))
                      (and (t0-eager-const-coll? (pvec-nth-d pr 0 jolt-nil))
                           (t0-eager-const-coll? (pvec-nth-d pr 1 jolt-nil))
                           (loop (fx+ i 1))))))))
           (else #f)))))

(define (t0-maybe-hoist-coll node build-fn)
  (if (t0-eager-const-coll? node)
      (let ((val (guard (e (#t t0-punt)) (build-fn t0-empty-frame))))
        (if (eq? val t0-punt)
            build-fn
            (begin
              (t0-live-const! (t0-ir-get node t0-kw-lit-form) val)
              (lambda (frame) val))))
      build-fn))

;; --- flat frame & closure runtime helpers -----------------------------------
(define (t0-make-frame frame-size caps self-slot self-box)
  (if (fxzero? frame-size)
      t0-empty-frame
      (let ((f (make-vector frame-size #!bwp))
            (nc (vector-length caps)))
        (case nc
          ((0) #f)
          ((1) (vector-set! f 0 (vector-ref caps 0)))
          ((2) (vector-set! f 0 (vector-ref caps 0))
               (vector-set! f 1 (vector-ref caps 1)))
          ((3) (vector-set! f 0 (vector-ref caps 0))
               (vector-set! f 1 (vector-ref caps 1))
               (vector-set! f 2 (vector-ref caps 2)))
          ((4) (vector-set! f 0 (vector-ref caps 0))
               (vector-set! f 1 (vector-ref caps 1))
               (vector-set! f 2 (vector-ref caps 2))
               (vector-set! f 3 (vector-ref caps 3)))
          (else
           (let loop ((i 0))
             (when (fx<? i nc)
               (vector-set! f i (vector-ref caps i))
               (loop (fx+ i 1))))))
        (when self-slot
          (vector-set! f self-slot (unbox self-box)))
        f)))

;; Frame construction for ^:once fns with captures: copies caps[0..nc-1] via
;; jolt-once-ref (mapping emptied #!bwp slots to jolt-nil for rerun-after-throw
;; parity), stores the caps vector itself at once-slot for last-use clearing
;; (single-arity), or clears all caps immediately on entry (multi-arity).
(define (t0-make-once-frame frame-size caps self-slot self-box once-slot clear-entry?)
  (let ((f (make-vector frame-size #!bwp))
        (nc (vector-length caps)))
    (let loop ((i 0))
      (when (fx<? i nc)
        (vector-set! f i (jolt-once-ref caps i))
        (when clear-entry?
          (vector-set! caps i #!bwp))
        (loop (fx+ i 1))))
    (when self-slot
      (vector-set! f self-slot (unbox self-box)))
    (when once-slot
      (vector-set! f once-slot caps))
    f))

(define (t0-fill-args! f pbase args)
  (let loop ((i pbase) (xs args))
    (when (pair? xs)
      (vector-set! f i (car xs))
      (loop (fx+ i 1) (cdr xs)))))

(define (t0-fill-variadic-args! f pbase n-fixed args)
  (let loop ((i 0) (xs args))
    (if (fx<? i n-fixed)
        (begin
          (vector-set! f (fx+ pbase i) (car xs))
          (loop (fx+ i 1) (cdr xs)))
        (vector-set! f (fx+ pbase n-fixed) (jolt-rest-seq xs)))))

(define (t0-enter-fixed0 spec caps self-slot self-box once?)
  (let* ((fs (t0-arity-spec-frame-size spec))
         (f (if once?
                (t0-make-once-frame fs caps self-slot self-box #f #t)
                (t0-make-frame fs caps self-slot self-box))))
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed1 spec caps self-slot self-box once? a0)
  (let* ((fs (t0-arity-spec-frame-size spec))
         (f (if once?
                (t0-make-once-frame fs caps self-slot self-box #f #t)
                (t0-make-frame fs caps self-slot self-box))))
    (vector-set! f (t0-arity-spec-pbase spec) a0)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed2 spec caps self-slot self-box once? a0 a1)
  (let* ((fs (t0-arity-spec-frame-size spec))
         (f (if once?
                (t0-make-once-frame fs caps self-slot self-box #f #t)
                (t0-make-frame fs caps self-slot self-box)))
         (pb (t0-arity-spec-pbase spec)))
    (vector-set! f pb a0)
    (vector-set! f (fx+ pb 1) a1)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed3 spec caps self-slot self-box once? a0 a1 a2)
  (let* ((fs (t0-arity-spec-frame-size spec))
         (f (if once?
                (t0-make-once-frame fs caps self-slot self-box #f #t)
                (t0-make-frame fs caps self-slot self-box)))
         (pb (t0-arity-spec-pbase spec)))
    (vector-set! f pb a0)
    (vector-set! f (fx+ pb 1) a1)
    (vector-set! f (fx+ pb 2) a2)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed4 spec caps self-slot self-box once? a0 a1 a2 a3)
  (let* ((fs (t0-arity-spec-frame-size spec))
         (f (if once?
                (t0-make-once-frame fs caps self-slot self-box #f #t)
                (t0-make-frame fs caps self-slot self-box)))
         (pb (t0-arity-spec-pbase spec)))
    (vector-set! f pb a0)
    (vector-set! f (fx+ pb 1) a1)
    (vector-set! f (fx+ pb 2) a2)
    (vector-set! f (fx+ pb 3) a3)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed-list spec caps self-slot self-box once? args)
  (let* ((fs (t0-arity-spec-frame-size spec))
         (f (if once?
                (t0-make-once-frame fs caps self-slot self-box #f #t)
                (t0-make-frame fs caps self-slot self-box))))
    (t0-fill-args! f (t0-arity-spec-pbase spec) args)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-var-list spec caps self-slot self-box once? args)
  (let* ((fs (t0-arity-spec-frame-size spec))
         (f (if once?
                (t0-make-once-frame fs caps self-slot self-box #f #t)
                (t0-make-frame fs caps self-slot self-box))))
    (t0-fill-variadic-args! f (t0-arity-spec-pbase spec) (t0-arity-spec-n-fixed spec) args)
    ((t0-arity-spec-body spec) f)))

(define (t0-lookup-fixed fixed-vec n)
  (and (fx<? n (vector-length fixed-vec))
       (vector-ref fixed-vec n)))

;; Construct the inner Chez procedure for one Tier-0 `:fn` instance.
;; Always wrapped in `make-arity-wrapper-procedure` by `t0-instantiate-fn`, so
;; Chez enforces the exact arity mask before entering here.
(define (t0-make-fn-proc fspec caps self-box)
  (let ((self-slot (t0-fn-spec-self-slot fspec))
        (once-mode (t0-fn-spec-once-mode fspec)))
    (if (t0-fn-spec-single? fspec)
        (let* ((a (t0-fn-spec-single-arity fspec))
               (nf (t0-arity-spec-n-fixed a))
               (pb (t0-arity-spec-pbase a))
               (fs (t0-arity-spec-frame-size a))
               (body (t0-arity-spec-body a)))
          (if once-mode
              (let ((clear-entry? (eq? once-mode 'entry))
                    (oslot (and (fixnum? once-mode) once-mode)))
                (if (t0-arity-spec-variadic? a)
                    (case nf
                      ((0) (lambda r
                             (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                               (vector-set! f pb (jolt-rest-seq r))
                               (body f))))
                      ((1) (lambda (a0 . r)
                             (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                               (vector-set! f pb a0)
                               (vector-set! f (fx+ pb 1) (jolt-rest-seq r))
                               (body f))))
                      ((2) (lambda (a0 a1 . r)
                             (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                               (vector-set! f pb a0)
                               (vector-set! f (fx+ pb 1) a1)
                               (vector-set! f (fx+ pb 2) (jolt-rest-seq r))
                               (body f))))
                      (else (lambda args
                              (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                                (t0-fill-variadic-args! f pb nf args)
                                (body f)))))
                    (case nf
                      ((0) (lambda ()
                             (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                               (body f))))
                      ((1) (lambda (a0)
                             (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                               (vector-set! f pb a0)
                               (body f))))
                      ((2) (lambda (a0 a1)
                             (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                               (vector-set! f pb a0)
                               (vector-set! f (fx+ pb 1) a1)
                               (body f))))
                      ((3) (lambda (a0 a1 a2)
                             (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                               (vector-set! f pb a0)
                               (vector-set! f (fx+ pb 1) a1)
                               (vector-set! f (fx+ pb 2) a2)
                               (body f))))
                      ((4) (lambda (a0 a1 a2 a3)
                             (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                               (vector-set! f pb a0)
                               (vector-set! f (fx+ pb 1) a1)
                               (vector-set! f (fx+ pb 2) a2)
                               (vector-set! f (fx+ pb 3) a3)
                               (body f))))
                      (else (lambda args
                              (let ((f (t0-make-once-frame fs caps self-slot self-box oslot clear-entry?)))
                                (t0-fill-args! f pb args)
                                (body f)))))))
              (if (t0-arity-spec-variadic? a)
                  (case nf
                    ((0) (lambda r
                           (let ((f (t0-make-frame fs caps self-slot self-box)))
                             (vector-set! f pb (jolt-rest-seq r))
                             (body f))))
                    ((1) (lambda (a0 . r)
                           (let ((f (t0-make-frame fs caps self-slot self-box)))
                             (vector-set! f pb a0)
                             (vector-set! f (fx+ pb 1) (jolt-rest-seq r))
                             (body f))))
                    ((2) (lambda (a0 a1 . r)
                           (let ((f (t0-make-frame fs caps self-slot self-box)))
                             (vector-set! f pb a0)
                             (vector-set! f (fx+ pb 1) a1)
                             (vector-set! f (fx+ pb 2) (jolt-rest-seq r))
                             (body f))))
                    (else (lambda args
                            (let ((f (t0-make-frame fs caps self-slot self-box)))
                              (t0-fill-variadic-args! f pb nf args)
                              (body f)))))
                  (let ((plain0? (and (fxzero? (vector-length caps)) (not self-slot) (fxzero? pb))))
                    (case nf
                      ((0) (cond
                             ((fxzero? fs) (lambda () (body t0-empty-frame)))
                             (plain0? (lambda () (body (make-vector fs #!bwp))))
                             (else (lambda () (body (t0-make-frame fs caps self-slot self-box))))))
                      ((1) (cond
                             ((fx=? fs -1) body)
                             ((and plain0? (fx=? fs 1)) (lambda (a0) (body (vector a0))))
                             (plain0?
                              (lambda (a0)
                                (let ((f (make-vector fs #!bwp)))
                                  (vector-set! f 0 a0)
                                  (body f))))
                             (else
                              (lambda (a0)
                                (let ((f (t0-make-frame fs caps self-slot self-box)))
                                  (vector-set! f pb a0)
                                  (body f))))))
                      ((2) (cond
                             ((and plain0? (fx=? fs 2)) (lambda (a0 a1) (body (vector a0 a1))))
                             (plain0?
                              (lambda (a0 a1)
                                (let ((f (make-vector fs #!bwp)))
                                  (vector-set! f 0 a0)
                                  (vector-set! f 1 a1)
                                  (body f))))
                             (else
                              (lambda (a0 a1)
                                (let ((f (t0-make-frame fs caps self-slot self-box)))
                                  (vector-set! f pb a0)
                                  (vector-set! f (fx+ pb 1) a1)
                                  (body f))))))
                      ((3) (cond
                             ((and plain0? (fx=? fs 3)) (lambda (a0 a1 a2) (body (vector a0 a1 a2))))
                             (plain0?
                              (lambda (a0 a1 a2)
                                (let ((f (make-vector fs #!bwp)))
                                  (vector-set! f 0 a0)
                                  (vector-set! f 1 a1)
                                  (vector-set! f 2 a2)
                                  (body f))))
                             (else
                              (lambda (a0 a1 a2)
                                (let ((f (t0-make-frame fs caps self-slot self-box)))
                                  (vector-set! f pb a0)
                                  (vector-set! f (fx+ pb 1) a1)
                                  (vector-set! f (fx+ pb 2) a2)
                                  (body f))))))
                      ((4) (cond
                             ((and plain0? (fx=? fs 4)) (lambda (a0 a1 a2 a3) (body (vector a0 a1 a2 a3))))
                             (plain0?
                              (lambda (a0 a1 a2 a3)
                                (let ((f (make-vector fs #!bwp)))
                                  (vector-set! f 0 a0)
                                  (vector-set! f 1 a1)
                                  (vector-set! f 2 a2)
                                  (vector-set! f 3 a3)
                                  (body f))))
                             (else
                              (lambda (a0 a1 a2 a3)
                                (let ((f (t0-make-frame fs caps self-slot self-box)))
                                  (vector-set! f pb a0)
                                  (vector-set! f (fx+ pb 1) a1)
                                  (vector-set! f (fx+ pb 2) a2)
                                  (vector-set! f (fx+ pb 3) a3)
                                  (body f))))))
                      (else (lambda args
                              (let ((f (t0-make-frame fs caps self-slot self-box)))
                                (t0-fill-args! f pb args)
                                (body f)))))))))
        ;; Multi-arity: fixed arity always beats variadic arity on overlap.
        (let ((fixed-vec (t0-fn-spec-fixed-vec fspec))
              (var-spec (t0-fn-spec-var-spec fspec))
              (once? (and once-mode #t)))
          (case-lambda
            (()
             (let ((a (t0-lookup-fixed fixed-vec 0)))
               (if a
                   (t0-enter-fixed0 a caps self-slot self-box once?)
                   (t0-enter-var-list var-spec caps self-slot self-box once? '()))))
            ((a0)
             (let ((a (t0-lookup-fixed fixed-vec 1)))
               (if a
                   (t0-enter-fixed1 a caps self-slot self-box once? a0)
                   (t0-enter-var-list var-spec caps self-slot self-box once? (list a0)))))
            ((a0 a1)
             (let ((a (t0-lookup-fixed fixed-vec 2)))
               (if a
                   (t0-enter-fixed2 a caps self-slot self-box once? a0 a1)
                   (t0-enter-var-list var-spec caps self-slot self-box once? (list a0 a1)))))
            ((a0 a1 a2)
             (let ((a (t0-lookup-fixed fixed-vec 3)))
               (if a
                   (t0-enter-fixed3 a caps self-slot self-box once? a0 a1 a2)
                   (t0-enter-var-list var-spec caps self-slot self-box once? (list a0 a1 a2)))))
            ((a0 a1 a2 a3)
             (let ((a (t0-lookup-fixed fixed-vec 4)))
               (if a
                   (t0-enter-fixed4 a caps self-slot self-box once? a0 a1 a2 a3)
                   (t0-enter-var-list var-spec caps self-slot self-box once? (list a0 a1 a2 a3)))))
            (args
             (let* ((n (length args))
                    (a (t0-lookup-fixed fixed-vec n)))
               (if a
                   (t0-enter-fixed-list a caps self-slot self-box once? args)
                   (t0-enter-var-list var-spec caps self-slot self-box once? args)))))))))

;; --- tier-up -----------------------------------------------------------------
;; A fn Tier-0 interprets stays interpreted for the life of the process, so a
;; namespace loaded on a cache miss (or with the cache off) runs its hot code
;; several times slower than the next run's compiled hit. Each fn site counts the
;; calls into its arities; at t0-tierup-threshold its source -- the (fn* …) form,
;; analyzed again in the env it was analyzed in (analyzer analyze-in: the same
;; class names, what was known about its captured locals) -- goes through the
;; compiled path once (compile-eval.ss ce-compile-fn-form), as a MAKER: a Scheme
;; procedure over the site's captured locals that returns the compiled fn. Each
;; instance's wrapper then calls what the maker makes from that instance's
;; captures. A wrapper keeps its identity, its data (class name, fn-form row) and
;; its variadic registration; only what it calls changes, so a var, a map or a
;; closure holding the fn sees the compiled one on its next call. Instances made
;; after that start compiled.
;;
;; A fn's own name means that wrapper in Tier-0. Compiled, it would mean the
;; compiled procedure inside it, so when the name escapes as a value -- returned,
;; stored, passed, captured -- the source binds it to the wrapper (passed to the
;; maker) in each arity; a name that is only called stays a direct call.
;;
;; Not tiered: a site the inline pass spliced (its locals were renamed), one
;; holding a load-time-value (Tier-0 ran it already), and one made before
;; something its source names was redefined (t0-tier-faithful?). A long loop
;; inside ONE call never re-enters an arity; its back-edges count instead
;; (t0-fn-osr-wrap and t0-osr, below).
;;
;; JOLT_TIERUP_THRESHOLD sets the count; 0 turns tier-up off.
(define-record-type t0-tier
  (fields (mutable heat) (mutable state) (mutable proc) (mutable insts) (mutable ninsts)
          (mutable packed) (mutable size)
          file ns def-name renv rdef lbase free-names boxed once? self shared?
          epoch                         ; jolt-resolve-epoch when the site was made
          dyn                           ; t0-site-dyn when the site was made
          owner)                        ; its fn registry name when it can own
                                        ; protocol sites the specializer counts, else #f
  (nongenerative jolt-t0-tier-v6))

;; The dynamic bindings the compiler reads, as they were when a site was made:
;; its source was analyzed under them, and a tier-up analyzes it again under the
;; same (ce-compile-fn-form), not under whatever the thread that makes it hot
;; has bound. #(*ns* *unchecked-math* *assert* *compiler-options*); a site made
;; under the same values as the one before shares that one's vector.
(define t0-dyn-last #f)
(define t0-site-epoch-override (make-thread-parameter #f))
(define (t0-current-site-epoch)
  (or (t0-site-epoch-override) jolt-resolve-epoch))
(define (t0-site-dyn)
  (let* ((rd (lambda (nm) (guard (e (#t jolt-nil)) (var-deref "clojure.core" nm))))
         (v (vector (rd "*ns*") (rd "*unchecked-math*") (rd "*assert*") (rd "*compiler-options*")))
         (last t0-dyn-last))
    (if (and last
             (eq? (vector-ref last 0) (vector-ref v 0)) (eq? (vector-ref last 1) (vector-ref v 1))
             (eq? (vector-ref last 2) (vector-ref v 2)) (eq? (vector-ref last 3) (vector-ref v 3)))
        last
        (begin (set! t0-dyn-last v) v))))

(define t0-tierup-threshold
  (let* ((s (getenv "JOLT_TIERUP_THRESHOLD"))
         (n (and s (string->number s))))
    (cond ((not n) 1000)
          ((and (fixnum? n) (fx>? n 0)) n)
          (else #f))))
;; instances tracked per site for the swap; past this, older instances stay
;; interpreted (new ones still start compiled)
(define t0-tierup-max-insts 64)
(define t0-tierup-mu (make-mutex))
(define t0-stat-tiered 0)
(define t0-stat-tier-failed 0)
(define t0-ce-compile-fn #f)
;; the name the source binds a fn's escaping own name to (a maker parameter)
(define t0-self-local "t0__self")

;; --- the retained source, packed ---------------------------------------------
;; A site keeps its source until it is hot, and most never are, so what it keeps
;; is sized for the many cold ones: the reader's forms cost a list node and a
;; {:line :column :file} map per list (~3 KB for a one-line defn), packed they
;; are one Scheme vector per collection,
;;   #(tag meta x …)
;; tag   0 list (any seq: a seq form is code either way), 1 vector, 2 map (k v …
;;       in iteration order), 3 set; +4 a reader ctor-call form, +8 a #= result,
;;       +16 a map whose source key order the reader recorded (its k v … are
;;       that order), +32 a macro call packed with its expansion, as item 0
;;       ahead of its own items (hc-expansion-log: a tier-up replays it rather
;;       than running the macro again). The marks are the reader's identity-keyed side tables
;;       (reader.ss rdr-map-order, rdr-ctor-forms, rdr-eval-results), which a
;;       rebuilt form would otherwise lose.
;; meta  #f, a fixnum for the position map the reader stamps on a list
;;       ((line*4096+column)*2, +1 when it has no :file; the file is the site's,
;;       t0-tier-file), or the meta map itself.
;; Anything else is kept as it is (shared); a leaf that is itself a Scheme
;; vector is boxed in a t0-pk-leaf. The reader makes a symbol record per
;; occurrence, a third of a packed form, so a symbol without metadata is kept as
;; one shared record per name (t0-pk-sym). A nested literal's :src-form is the very
;; object inside its parent's, and a site is packed after the sites inside it, so a
;; subtree is packed once per top-level form (t0-pack-memo) and shared.
;;
;; t0-tierup-budget bounds what all sites keep together (JOLT_TIERUP_BUDGET_MB,
;; default 64): past it a new site is not tiered (it runs on Tier-0 as before).
;; A site's share is returned when it tiers up or fails to, and when the fn is
;; collected (t0-tier-guardian).
(define-record-type t0-pk-leaf (fields v) (nongenerative jolt-t0-pk-leaf-v1))
(define t0-pack-memo (make-thread-parameter #f))
;; A :src-form packed ahead of the site Tier-0 makes from it: a deferred fn
;; body is packed as it loads, so it keeps neither the reader's forms nor the
;; form's expansion log (t0-compile-lazy-fn). SIZE and FILE are t0-pack's.
(define-record-type t0-packed (fields vec size file) (nongenerative jolt-t0-packed-v1))
;; forms kept whole however they pack: the literals a deferred body may yet
;; build a constant from (t0-live-consts), which are not live when it is packed
(define t0-pack-keep (make-thread-parameter #f))
(define (t0-pack-src form)
  (let* ((fbox (box #f))
         (size (box 0))
         (v (t0-pack form fbox size)))
    (make-t0-packed v (unbox size) (unbox fbox))))
;; the source form a :src-form stands for, unpacked when it was packed ahead
(define (t0-src-form x)
  (if (t0-packed? x) (t0-unpack (t0-packed-vec x) (t0-packed-file x)) x))
(define t0-kw-line (keyword #f "line"))
(define t0-kw-column (keyword #f "column"))
(define t0-kw-file (keyword #f "file"))

;; name cell (intern-symbol-cell) -> ((ns . symbol) …), under t0-tierup-mu
(define t0-pk-syms (make-weak-eq-hashtable))
(define (t0-pk-sym x)
  (let ((nc (symbol-t-ncell x)))
    (if (or (not nc) (not (jolt-nil? (symbol-t-meta x))))
        x
        (jolt-with-mutex t0-tierup-mu
          (let* ((ns (symbol-t-ns x))
                 (l (hashtable-ref t0-pk-syms nc '()))
                 (e (find (lambda (p) (equal? (car p) ns)) l)))
            (if e
                (cdr e)
                (begin (hashtable-set! t0-pk-syms nc (cons (cons ns x) l)) x)))))))

;; The env the source is analyzed in again (analyzer fn-reenv) differs between
;; sites mostly in the def it names and the line its top-level form starts on;
;; those are kept on the tier, and the rest shared between equal sites.
(define t0-renvs (make-weak-hashtable jolt-hash jolt=))  ; under t0-tierup-mu
(define t0-kw-def-name* (keyword #f "def-name"))
(define t0-kw-line-base (keyword "jolt.analyzer" "line-base"))
(define (t0-intern-renv reenv)
  (let ((r (jolt-dissoc reenv t0-kw-def-name* t0-kw-line-base)))
    (jolt-with-mutex t0-tierup-mu
      (car (hashtable-cell t0-renvs r #t)))))
(define (t0-tier-reenv tier)
  (let* ((r (t0-tier-renv tier))
         (r (if (jolt-nil? (t0-tier-rdef tier)) r (jolt-assoc r t0-kw-def-name* (t0-tier-rdef tier)))))
    (if (jolt-nil? (t0-tier-lbase tier)) r (jolt-assoc r t0-kw-line-base (t0-tier-lbase tier)))))

(define (t0-pack-meta m fbox)
  (cond
    ((jolt-nil? m) #f)
    ((not (pmap? m)) m)
    (else
     (let ((n (pmap-cnt m))
           (l (jolt-get m t0-kw-line #f))
           (c (jolt-get m t0-kw-column #f))
           (f (jolt-get m t0-kw-file #f)))
       (cond
         ((not (and (fixnum? l) (fixnum? c) (fx<=? 0 c 4095) (fx<=? 0 l #xFFFFFFFFFF))) m)
         ((and (fx=? n 2) (not f)) (fx+ (fx* (fx+ (fx* l 4096) c) 2) 1))
         ((and (fx=? n 3) (string? f)
               (or (eq? f (unbox fbox)) (and (not (unbox fbox)) (begin (set-box! fbox f) #t))))
          (fx* (fx+ (fx* l 4096) c) 2))
         (else m))))))

(define (t0-unpack-meta m file)
  (cond
    ((not m) #f)
    ((fixnum? m)
     (let* ((lc (fxsra m 1)) (l (fxquotient lc 4096)) (c (fxremainder lc 4096)))
       (if (fxodd? m)
           (jolt-hash-map-build (list t0-kw-line l t0-kw-column c))
           (jolt-hash-map-build (list t0-kw-line l t0-kw-column c t0-kw-file file)))))
    (else m)))

;; about what a reader form keeps, for the budget: a node and a position map per
;; collection, a symbol record per symbol
(define (t0-form-size x)
  (let walk ((x x) (n 0))
    (cond ((fx>? n 1048576) n)
          ((cseq? x) (fold-left (lambda (n e) (walk e n)) (fx+ n 160) (seq->list x)))
          ((pvec? x) (let loop ((i 0) (n (fx+ n 160)))
                       (if (fx<? i (pvec-count x)) (loop (fx+ i 1) (walk (pvec-nth-d x i jolt-nil) n)) n)))
          ((pmap? x) (pmap-fold-fwd x (lambda (k v n) (walk v (walk k n))) (fx+ n 160)))
          ((pset? x) (fold-left (lambda (n e) (walk e n)) (fx+ n 160) (seq->list x)))
          ((symbol-t? x) (fx+ n 48))
          (else (fx+ n 16)))))

(define (t0-pack x fbox size)
  (let ((memo (let ((b (t0-pack-memo)))
                (and b (or (unbox b) (let ((h (make-eq-hashtable))) (set-box! b h) h))))))
    (define (node tag meta items)
      (let ((v (list->vector (cons* tag (t0-pack-meta meta fbox) items))))
        (set-box! size (fx+ (unbox size) (fx* 8 (fx+ 1 (vector-length v)))))
        (when memo (hashtable-set! memo x v))
        v))
    (define (marks x) (fx+ (if (rdr-ctor-call? x) 4 0) (if (rdr-eval-result? x) 8 0)))
    (cond
      ((and memo (hashtable-ref memo x #f)) => (lambda (v) v))
      ;; a literal Tier-0 built a constant from is kept as the very form, for
      ;; the tier-up to be handed that constant by it (t0-live-consts)
      ((and (or (cseq? x) (pvec? x) (pmap? x) (pset? x) (symbol-t? x))
            (or (let ((k (t0-pack-keep))) (and k (hashtable-contains? k x)))
                (t0-live-const? x)))
       (set-box! size (fx+ (unbox size) (t0-form-size x)))
       (make-t0-pk-leaf x))
      ((cseq? x)
       ;; a macro call keeps its expansion (hc-expansion-log), packed ahead of
       ;; its items, for the tier-up to replay instead of running the macro
       (let* ((log (hc-expansion-log))
              (ex (and log (hashtable-ref log x #f)))
              (items (map (lambda (e) (t0-pack e fbox size)) (seq->list x))))
         (if ex
             (node (fx+ 32 (marks x)) (jolt-meta x) (cons (t0-pack (car ex) fbox size) items))
             (node (marks x) (jolt-meta x) items))))
      ((pvec? x)
       (node (fx+ 1 (marks x)) (jolt-meta x)
             (let loop ((i (fx- (pvec-count x) 1)) (acc '()))
               (if (fx<? i 0) acc (loop (fx- i 1) (cons (t0-pack (pvec-nth-d x i jolt-nil) fbox size) acc))))))
      ((pmap? x)
       (let ((order (rdr-map-order-ref x)))
         (node (fx+ (if order 18 2) (marks x)) (jolt-meta x)
               (map (lambda (e) (t0-pack e fbox size))
                    (or order (reverse (pmap-fold-fwd x (lambda (k v acc) (cons* v k acc)) '())))))))
      ((pset? x) (node 3 (jolt-meta x) (map (lambda (e) (t0-pack e fbox size)) (seq->list x))))
      ((symbol-t? x) (t0-pk-sym x))
      ((or (vector? x) (t0-pk-leaf? x)) (make-t0-pk-leaf x))
      (else x))))

;; A packed node shared by t0-pack-memo is unpacked once and shared again, as
;; Tier-0 saw it. Unpacked as a tree instead, a macro call nested in macro calls
;; comes back once per enclosing call's items AND once per its expansion: a
;; doseq body under a few macro layers per doseq level grows exponentially in
;; the nesting, where the shared form is linear.
(define (t0-unpack v file)
  (t0-unpack* v file (make-eq-hashtable)))

(define (t0-unpack* v file memo)
  (cond
    ((and (vector? v) (hashtable-ref memo v #f)) => (lambda (x) x))
    ((vector? v)
     (let* ((tag (vector-ref v 0))
            (meta (t0-unpack-meta (vector-ref v 1) file))
            (ex? (fxlogtest tag 32))
            (start (if ex? 3 2))
            (items (let loop ((i (fx- (vector-length v) 1)) (acc '()))
                     (if (fx<? i start) acc (loop (fx- i 1) (cons (t0-unpack* (vector-ref v i) file memo) acc)))))
            (kind (fxlogand tag 3))
            (x (case kind
                 ((0) (apply jolt-list items))
                 ((1) (apply jolt-vector items))
                 ((2) (jolt-hash-map-build items))
                 (else (apply jolt-hash-set items))))
            (x (if meta (jolt-with-meta x meta) x)))
       (when (fxlogtest tag 16) (rdr-map-order-set! x items))
       (when (fxlogtest tag 4) (rdr-mark-ctor-form x))
       (when (fxlogtest tag 8) (rdr-mark-eval-result x))
       (when ex?
         (let ((replay (hc-expansion-replay)))
           (when replay (hashtable-set! replay x (list (t0-unpack* (vector-ref v 2) file memo))))))
       (hashtable-set! memo v x)
       x))
    ((t0-pk-leaf? v) (t0-pk-leaf-v v))
    (else v)))

(define t0-tierup-budget
  (let* ((s (getenv "JOLT_TIERUP_BUDGET_MB"))
         (n (and s (string->number s))))
    (* 1048576 (if (and (real? n) (>= n 0)) n 64))))
;; what a site keeps besides its packed source: the tier record, the counting
;; arity entries, the guardian's entry, its env's share (measured: 10k fn and
;; 2k loop sites)
(define t0-site-overhead 560)
(define t0-retained 0)                  ; bytes the live sites keep, under t0-tierup-mu
(define t0-tier-guardian (make-guardian))
;; under t0-tierup-mu
(define (t0-release! tier)
  (set! t0-retained (- t0-retained (t0-tier-size tier)))
  (t0-tier-size-set! tier 0)
  (t0-tier-packed-set! tier #f))
(define (t0-reclaim!)
  (let loop ()
    (let ((t (t0-tier-guardian)))
      (when t (t0-release! t) (loop)))))

;; A tier for a :fn node Tier-0 is compiling, or #f: tier-up off, no source, a
;; spliced site with captures, or the budget spent. NS and DEF-NAME: the def's,
;; when the fn is its direct init (emitted as that def emits it), else the
;; source's namespace and #f. BOXED: the :letrec captures, by caps index, or #f.
;; SELF: the fn's own name when it escapes as a value (t0-fn-uses-self?).
(define (t0-make-tier node ns def-name free-names boxed once? self owner)
  (let ((form (t0-ir-get node t0-kw-src-form))
        (reenv (t0-ir-get node t0-kw-reenv))
        (nc (pvec-count free-names)))
    (and t0-tierup-threshold
         (not (jolt-nil? form))
         (pmap? reenv)
         (or (fxzero? nc) (jolt-nil? (t0-ir-get node t0-kw-live-names)))
         (jolt-with-mutex t0-tierup-mu
           ;; dead sites are returned as sites are made, not only once the
           ;; budget is spent: one that tiered up keeps nothing in the count,
           ;; but its record stays queued until the guardian is asked
           (begin (t0-reclaim!) (< t0-retained t0-tierup-budget)))
         (let* ((pk (if (t0-packed? form) form (t0-pack-src form)))
                (packed (t0-packed-vec pk))
                (size (+ (t0-packed-size pk) t0-site-overhead))
                (tier (make-t0-tier t0-tierup-threshold 'cold #f '() 0 packed size
                                    (t0-packed-file pk) ns def-name (t0-intern-renv reenv)
                                    (t0-ir-get reenv t0-kw-def-name*) (t0-ir-get reenv t0-kw-line-base)
                                    free-names boxed once? self (and (fxzero? nc) (not self))
                                    (t0-current-site-epoch) (t0-site-dyn)
                                    (and (not self) owner))))
           (jolt-with-mutex t0-tierup-mu
             (set! t0-retained (+ t0-retained size)))
           (t0-tier-guardian tier)
           tier))))

;; Analyzing the source again is the compile the site had only while nothing it
;; names has been redefined since (rt.ss jolt-resolve-epoch): a macro, a refer,
;; a protocol or a type. Past that it stays on Tier-0.
(define (t0-tier-faithful? tier)
  (fx=? (t0-tier-epoch tier) jolt-resolve-epoch))

;; The source to compile: unpacked, with an escaping own name bound to the
;; wrapper in each arity whose params do not shadow it.
(define (t0-tier-source tier)
  (let ((form (t0-unpack (t0-tier-packed tier) (t0-tier-file tier)))
        (self (t0-tier-self tier)))
    (if self (t0-bind-self form self) form)))

(define (t0-bind-self form self)
  (let* ((items (seq->list form))
         (name (cadr items))
         (self-sym (jolt-symbol #f t0-self-local))
         (bind (lambda (params body)
                 (if (exists (lambda (p) (and (symbol-t? p) (equal? (symbol-t-name p) self)))
                             (if (pvec? params)
                                 (let loop ((i (fx- (pvec-count params) 1)) (acc '()))
                                   (if (fx<? i 0) acc (loop (fx- i 1) (cons (pvec-nth-d params i jolt-nil) acc))))
                                 '()))
                     body
                     (list (apply jolt-list (jolt-symbol #f "let*")
                                  (jolt-vector (jolt-symbol #f self) self-sym)
                                  body)))))
         (arities (cddr items))
         (new (if (and (pair? arities) (pvec? (car arities)))
                  (cons (car arities) (bind (car arities) (cdr arities)))
                  (map (lambda (cl)
                         (let ((cl-items (seq->list cl)))
                           (let ((x (apply jolt-list (cons (car cl-items) (bind (car cl-items) (cdr cl-items)))))
                                 (m (jolt-meta cl)))
                             (if (jolt-nil? m) x (jolt-with-meta x m)))))
                       arities)))
         (x (apply jolt-list (car items) name new))
         (m (jolt-meta form)))
    (if (jolt-nil? m) x (jolt-with-meta x m))))

;; The maker's parameters, as names: the wrapper (an escaping own name), then
;; the captures in caps order.
(define (t0-tier-locals tier)
  (let ((fns (t0-tier-free-names tier)))
    (append (if (t0-tier-self tier) (list t0-self-local) '())
            (let loop ((i (fx- (pvec-count fns) 1)) (acc '()))
              (if (fx<? i 0) acc (loop (fx- i 1) (cons (pvec-nth-d fns i jolt-nil) acc)))))))

(define (t0-maker-args tier w caps)
  (let ((boxed (t0-tier-boxed tier)))
    (append (if (t0-tier-self tier) (list w) '())
            (let loop ((i (fx- (vector-length caps) 1)) (acc '()))
              (if (fx<? i 0)
                  acc
                  (loop (fx- i 1)
                        (cons (let ((c (vector-ref caps i)))
                                (if (and boxed (vector-ref boxed i)) (unbox c) c))
                              acc)))))))

;; What instance W (captures CAPS) calls once its site is compiled. A :letrec
;; capture is filled after the fns that hold it are made, so a site with one
;; makes its procedure on the first call.
(define (t0-tier-proc-for tier w caps)
  (let ((p (t0-tier-proc tier)))
    (cond
      ((t0-tier-shared? tier) p)
      ((t0-tier-boxed tier)
       (lambda args
         (let ((q (apply p (t0-maker-args tier w caps))))
           (set-wrapper-procedure-procedure! w q)
           (apply q args))))
      (else (apply p (t0-maker-args tier w caps))))))

;; A fn literal's compiled code is named by the compile (a fresh, unique name),
;; and a trace or the sampler would read it as an unknown fn--<n>. Its Tier-0
;; name (jfn$ns/def$n, the compiled path's own name for the literal) resolves
;; to ns/def/fn--n at the def's file and line, so the compiled name answers as
;; that (source-registry.ss srcreg-code-aliases). One instance per tier-up is
;; enough: every instance shares the code. A def's own fn is named by its def
;; already, and has no Tier-0 literal name.
(define (t0-alias-compiled-name! w q)
  (let ((src (t0-fn-spec-src (t0-fn-data-spec (wrapper-procedure-data w)))))
    (when (and src (string? (vector-ref src 0)) (procedure? q))
      (let ((raw (guard (e (#t #f)) (sa-procedure-code-name q))))
        (when (and (string? raw) (not (string=? raw (vector-ref src 0))))
          (srcreg-alias-code-name! raw (vector-ref src 0)))))))

;; A tier-up's compile, guarded: any failure leaves the site on Tier-0, but an
;; interrupt that lands in it is the caller's, so it is raised again once the
;; site is settled (t0-compile-rethrow), not swallowed with the failure.
(define t0-compile-pending (make-thread-parameter #f))
(define (t0-compile-interrupt? e)
  (and (jolt-ex-info-record? e)
       (member (jolt-ex-info-record-class-name e)
               '("java.lang.InterruptedException" "java.lang.ThreadDeath"))
       #t))
(define (t0-guard-compile thunk)
  (guard (e ((t0-compile-interrupt? e) (let ((b (t0-compile-pending))) (when b (set-box! b e))) #f)
            (#t #f))
    (thunk)))
(define (t0-compile-rethrow b)
  (let ((e (unbox b))) (when e (raise e))))

(define (t0-tierup! tier)
  (when (jolt-with-mutex t0-tierup-mu
          (and (eq? (t0-tier-state tier) 'cold)
               (t0-tier-packed tier)
               (begin (t0-tier-state-set! tier 'compiling) #t)))
    (let* ((pending (box #f))
           (cmp (or t0-ce-compile-fn
                    (let ((f (sa-baked-global 'ce-compile-fn-form)))
                      (set! t0-ce-compile-fn f)
                      f)))
           (maker (and (procedure? cmp)
                       (t0-tier-faithful? tier)
                       (parameterize ((t0-compile-pending pending))
                        (t0-guard-compile
                         (lambda ()
                           ;; the expansions unpacked with the source, replayed
                           (parameterize ((hc-expansion-replay (make-eq-hashtable)))
                             (let ((v (cmp (t0-tier-source tier) (t0-tier-ns tier) (t0-tier-def-name tier)
                                           (t0-tier-reenv tier) (t0-tier-locals tier) #f
                                           (t0-tier-dyn tier) (t0-tier-owner tier))))
                               (and (procedure? v) v))))))))
           (p (and maker
                   (if (t0-tier-shared? tier)
                       (guard (e (#t #f)) (let ((v (maker))) (and (procedure? v) v)))
                       maker))))
      (jolt-with-mutex t0-tierup-mu
        (t0-release! tier)
        (cond
          (p
           (t0-tier-proc-set! tier p)
           (t0-tier-state-set! tier 'done)
           (let loop ((l (t0-tier-insts tier)) (named? #f))
             (when (pair? l)
               (let ((w (car l)))
                 (if (bwp-object? w)
                     (loop (cdr l) named?)
                     (let ((q (t0-tier-proc-for tier w (t0-fn-data-caps (wrapper-procedure-data w)))))
                       (set-wrapper-procedure-procedure! w q)
                       (unless named? (t0-alias-compiled-name! w q))
                       (loop (cdr l) #t))))))
           (t0-tier-insts-set! tier '())
           (jolt-with-mutex t0-stats-mu (set! t0-stat-tiered (+ t0-stat-tiered 1))))
          (else
           (t0-tier-state-set! tier 'failed)
           (jolt-with-mutex t0-stats-mu (set! t0-stat-tier-failed (+ t0-stat-tier-failed 1))))))
      (t0-compile-rethrow pending))))

;; An arity entry that counts. Unsynchronized: a lost decrement only delays the
;; tier-up, and t0-tierup! runs once whoever reaches zero.
(define (t0-heat-wrap tier body)
  (lambda (frame)
    (let ((h (fx- (t0-tier-heat tier) 1)))
      (t0-tier-heat-set! tier h)
      (when (fx=? h 0) (t0-tierup! tier)))
    (body frame)))

(define (t0-heat-arity tier a)
  (make-t0-arity-spec (t0-arity-spec-n-fixed a) (t0-arity-spec-variadic? a)
                      (t0-arity-spec-pbase a) (t0-arity-spec-frame-size a)
                      (t0-heat-wrap tier (t0-arity-spec-body a))))

;; Track W for the swap (racy: an instance lost here is one that stays
;; interpreted, nothing worse). A full list first drops the collected ones; one
;; still half full of live instances stops tracking. A ^:once instance is
;; called once, so it is never swapped.
(define (t0-track! tier w)
  (let ((n (t0-tier-ninsts tier)))
    (cond
      ((t0-tier-once? tier) #f)
      ((fx<? n t0-tierup-max-insts)
       (t0-tier-ninsts-set! tier (fx+ n 1))
       (t0-tier-insts-set! tier (weak-cons w (t0-tier-insts tier))))
      ((fx=? n t0-tierup-max-insts)
       (let loop ((l (t0-tier-insts tier)) (acc '()) (k 0))
         (cond
           ((pair? l) (if (bwp-object? (car l))
                          (loop (cdr l) acc k)
                          (loop (cdr l) (weak-cons (car l) acc) (fx+ k 1))))
           ((fx<? k (fxquotient t0-tierup-max-insts 2))
            (t0-tier-insts-set! tier (weak-cons w acc))
            (t0-tier-ninsts-set! tier (fx+ k 1)))
           (else (t0-tier-insts-set! tier acc)
                 (t0-tier-ninsts-set! tier (fx+ n 1))))))
      (else #f))))

;; Mint one fresh arity-wrapped procedure instance for a `:fn` site.
;; Never registers any internal interp.ss code-name in variadic tables; instead
;; registers variadic arity per wrapper via `jolt-register-variadic!`.
(define (t0-instantiate-fn fspec caps)
  (let* ((tier (t0-fn-spec-tier fspec))
         (done? (and tier (t0-tier-proc tier) #t))
         (self-box (and (not done?) (t0-fn-spec-self-slot fspec) (box #f)))
         (w (make-arity-wrapper-procedure
             (if done? values
                 (t0-make-fn-proc fspec caps self-box))
             (t0-fn-spec-mask fspec)
             ;; a compiled ^:once instance holds its captures in the compiled
             ;; closure, which lets them go as it runs; the data must not keep them
             (make-t0-fn-data fspec (if (and done? (t0-tier-once? tier)) t0-empty-frame caps))))
         (vfixed (t0-fn-spec-vfixed fspec)))
    (cond
      (done? (set-wrapper-procedure-procedure! w (t0-tier-proc-for tier w caps)))
      (self-box (set-box! self-box w)))
    (when (and tier (not done?)) (t0-track! tier w))
    (when vfixed (jolt-register-variadic! vfixed w))
    w))

;; Install a freshly compiled non-capturing fn into its existing lazy wrapper.
;; Building the procedure here, rather than moving another wrapper's procedure,
;; binds an escaping self name to W and lets the ordinary tier track W directly.
(define (t0-instantiate-lazy-fn! fspec w)
  (let* ((data (wrapper-procedure-data w))
         (caps (t0-fn-data-caps data))
         (tier (t0-fn-spec-tier fspec))
         (done? (and tier (t0-tier-proc tier) #t))
         (self-box (and (not done?) (t0-fn-spec-self-slot fspec) (box #f))))
    (unless (and (= (procedure-arity-mask w) (t0-fn-spec-mask fspec))
                 (eqv? (variadic-fixed-arity-of w) (t0-fn-spec-vfixed fspec)))
      (error 't0-lazy-fn "materialized fn disagrees with its parsed arity"))
    (set-wrapper-procedure-data! w (make-t0-fn-data fspec caps))
    (if done?
        (set-wrapper-procedure-procedure! w (t0-tier-proc-for tier w caps))
        (begin
          (set-wrapper-procedure-procedure!
            w (t0-make-fn-proc fspec caps self-box))
          (when self-box (set-box! self-box w))
          (when tier (t0-track! tier w))))
    w))

;; --- fn-level recur -----------------------------------------------------------
;; A fixed arity that recurs onto its own params is a loop too: its back-edges
;; count as calls, and once the fn is compiled the recur calls the compiled fn
;; with the params' current values (a recur is in tail position, so that call's
;; value is this one's). The compiled fn is made from the frame's captures
;; (slots 0..nc-1) and wrapper (self-slot), as an instance's would be. Not for a
;; variadic arity: its rest seq would have to be spread through apply.
(define t0-recur-cells (make-thread-parameter #f))
(define (t0-fn-osr-run tier frame pbase n self-slot nc)
  (let ((p (if (t0-tier-shared? tier)
               (t0-tier-proc tier)
               (let ((caps (make-vector nc)))
                 (let loop ((i 0))
                   (when (fx<? i nc) (vector-set! caps i (vector-ref frame i)) (loop (fx+ i 1))))
                 (apply (t0-tier-proc tier)
                        (t0-maker-args tier (and self-slot (vector-ref frame self-slot)) caps))))))
    (apply p (let loop ((i (fx- n 1)) (acc '()))
               (if (fx<? i 0) acc (loop (fx- i 1) (cons (vector-ref frame (fx+ pbase i)) acc)))))))
(define (t0-fn-osr-wrap tier body pbase n self-slot nc)
  (lambda (frame)
    (if (t0-tier-proc tier)
        (t0-fn-osr-run tier frame pbase n self-slot nc)
        (let ((h (fx- (t0-tier-heat tier) 1)))
          (t0-tier-heat-set! tier h)
          (when (fx=? h 0) (t0-tierup! tier))
          (if (t0-tier-proc tier)
              (t0-fn-osr-run tier frame pbase n self-slot nc)
              (body frame))))))

;; --- loop OSR ----------------------------------------------------------------
;; A loop that runs long inside one call. Each loop site counts its back-edges
;; (a recur calls the loop body through its target's cell); at
;; t0-osr-factor x t0-tierup-threshold its source, rebuilt as
;; (loop* [b b …] body…), goes through the compiled path the way a fn's does
;; (analyzed again in the loop's env, analyzer :reenv), as a maker over the
;; locals in scope at the loop and then its own bindings. The recur that finds
;; it compiled returns what the maker runs from the frame's current values: a
;; recur is in tail position of its loop, so that is the loop's value. Every
;; activation of the site, running or new, moves over at its next back-edge.
;; Not for a loop the inline pass spliced (renamed) or a binding vector the
;; loop* form does not spell plainly (no ns, no repeats). A fn arity's own recur
;; is the fn's (t0-fn-osr-wrap).
(define-record-type t0-osr
  (parent t0-tier)
  ;; slots: the frame entry per outer name (slot, or (slot . #t) a letrec box);
  ;; base, k: the loop's own bindings' slots
  (fields slots base k
          ;; the frame name of the fn the loop sits in, and its source record
          ;; (#f when none): the compiled loop's code is named by it, so its
          ;; frames read as that fn's in a trace and in the sampler
          frame-name frame-rec)
  (nongenerative jolt-t0-osr-v3))
(define t0-osr-factor 10)

;; A loop's env keeps what the analyzer knew about every local in scope
;; (analyzer :reenv); the compiled loop binds only NAMES, so that is all it keeps.
(define t0-local-info-kws
  (map (lambda (k) (keyword #f k)) '("hints" "dcasts" "pcasts" "jclasses" "jlocals" "jprims" "nkinds" "akinds")))
(define (t0-trim-renv reenv names)
  (fold-left
   (lambda (r k)
     (let ((m (jolt-get r k jolt-nil)))
       (if (pmap? m)
           (pmap-assoc r k (fold-left (lambda (acc nm)
                                        (let ((v (jolt-get m nm pmap-absent)))
                                          (if (eq? v pmap-absent) acc (pmap-assoc acc nm v))))
                                      (jolt-hash-map-build '()) names))
           r)))
   reenv t0-local-info-kws))

;; the loop's binding names, if its loop* form binds exactly those, plainly
(define (t0-osr-names form binds)
  (let* ((bv (t0-loop-binding-form form))
         (k (pvec-count binds)))
    (and (pvec? bv)
         (fx=? (pvec-count bv) (fx* 2 k))
         (let loop ((i 0) (acc '()))
           (if (fx=? i k)
               (reverse acc)
               (let ((s (pvec-nth-d bv (fx* 2 i) jolt-nil))
                     (nm (pvec-nth-d (pvec-nth-d binds i jolt-nil) 0 jolt-nil)))
                 (and (symbol-t? s) (let ((ns (symbol-t-ns s))) (or (not ns) (jolt-nil? ns)))
                      (string? nm) (string=? (symbol-t-name s) nm)
                      (not (member nm acc))
                      (loop (fx+ i 1) (cons nm acc)))))))))

;; the names in scope at the loop (innermost first, each once, not the loop's
;; own) and their frame entries, or #f for an entry that is not a frame slot
(define (t0-osr-outer env own)
  (let loop ((e env) (names '()) (slots '()))
    (cond
      ((null? e) (cons (reverse names) (reverse slots)))
      ((or (member (caar e) names) (member (caar e) own)) (loop (cdr e) names slots))
      ((let ((x (cdar e))) (or (fixnum? x) (and (pair? x) (fixnum? (car x)))))
       (loop (cdr e) (cons (caar e) names) (cons (cdar e) slots)))
      (else #f))))

;; a loop form's binding vector, as the reader made it: from a packed loop
;; only that vector is unpacked (t0-pack's layout: #(tag meta [expansion] items…))
(define (t0-loop-binding-form form)
  (if (t0-packed? form)
      (let* ((v (t0-packed-vec form))
             (start (and (vector? v) (fxzero? (fxlogand (vector-ref v 0) 3))
                         (if (fxlogtest (vector-ref v 0) 32) 3 2))))
        (and start (fx>? (vector-length v) (fx+ start 1))
             (t0-unpack (vector-ref v (fx+ start 1)) (t0-packed-file form))))
      (let ((items (and (cseq? form) (seq->list form))))
        (and (pair? items) (pair? (cdr items)) (cadr items)))))

(define (t0-make-osr node env base cctx)
  (let ((form (t0-ir-get node t0-kw-src-form))
        (reenv (t0-ir-get node t0-kw-reenv))
        (binds (t0-ir-get node t0-kw-bindings)))
    (and t0-tierup-threshold
         (not (jolt-nil? form))
         (pmap? reenv)
         (pvec? binds)
         (fx>? (pvec-count binds) 0)
         (let* ((own (t0-osr-names form binds))
                (outer (and own (t0-osr-outer env own))))
           (and outer
                (jolt-with-mutex t0-tierup-mu
                  (begin (t0-reclaim!) (< t0-retained t0-tierup-budget)))
                (let* ((pk (if (t0-packed? form) form (t0-pack-src form)))
                       (size (+ (t0-packed-size pk) t0-site-overhead))
                       (tier (make-t0-osr (fx* t0-osr-factor t0-tierup-threshold) 'cold #f '() 0
                                          (t0-packed-vec pk) size (t0-packed-file pk) (t0-cctx-ns cctx) #f
                                          (t0-intern-renv (t0-trim-renv reenv (append (car outer) own)))
                                          (t0-ir-get reenv t0-kw-def-name*)
                                          (t0-ir-get reenv t0-kw-line-base)
                                          (apply jolt-vector (append (car outer) own))
                                          #f #f #f #f (t0-current-site-epoch) (t0-site-dyn)
                                          #f    ; owner: a loop's code replaces no impl
                                          (list->vector (cdr outer)) base (length own)
                                          (t0-cctx-fn-frame cctx) (t0-cctx-fn-rec cctx))))
                  (jolt-with-mutex t0-tierup-mu
                    (set! t0-retained (+ t0-retained size)))
                  (t0-tier-guardian tier)
                  tier))))))

;; (loop* [b b …] body…): the loop entered again from its locals' values, FORM
;; being the loop's own source. KINDS (ce-osr-loop-kinds) casts each value to
;; the kind its binding settled as, (long b) or (double b): the value already is
;; one, and the cast is what types the binding as its literal init did, so the
;; compiled loop's arithmetic is the one the compiled path gives it.
(define t0-sym-long (jolt-symbol "clojure.core" "long"))
(define t0-sym-double (jolt-symbol "clojure.core" "double"))
(define t0-kw-long* (keyword #f "long"))
(define t0-kw-double* (keyword #f "double"))
;; OUTER are the locals in scope at the loop: one with a numeric or array kind
;; in REENV (a ^long/^double param, a ^doubles/… param or let local, analyzer
;; :nkinds / :akinds) is bound again around the loop as that kind, (long x) or
;; ^doubles x, since the maker passes it in as a plain local.
(define t0-kw-nkinds (keyword #f "nkinds"))
(define t0-kw-akinds (keyword #f "akinds"))
(define t0-kw-tag (keyword #f "tag"))
(define (t0-osr-outer-binds reenv outer)
  (let ((nk (t0-ir-get reenv t0-kw-nkinds))
        (ak (t0-ir-get reenv t0-kw-akinds)))
    (fold-right
     (lambda (nm acc)
       (let ((n (and (pmap? nk) (jolt-get nk nm #f)))
             (a (and (pmap? ak) (jolt-get ak nm #f)))
             (v (jolt-symbol #f nm)))
         (cond
           ((keyword-t? a)
            (cons* (jolt-with-meta (jolt-symbol #f nm)
                                   (jolt-hash-map t0-kw-tag (jolt-symbol #f (keyword-t-name a))))
                   v acc))
           ((eq? n t0-kw-long*) (cons* v (jolt-list t0-sym-long v) acc))
           ((eq? n t0-kw-double*) (cons* v (jolt-list t0-sym-double v) acc))
           (else acc))))
     '() outer)))
(define t0-sym-let* (jolt-symbol #f "let*"))
(define (t0-osr-wrap-outer form reenv outer)
  (let ((bs (t0-osr-outer-binds reenv outer)))
    (if (null? bs) form (jolt-list t0-sym-let* (apply jolt-vector bs) form))))
(define (t0-osr-source form kinds)
  (let* ((items (seq->list form))
         (bv (cadr items))
         (nbv (let loop ((i (fx- (pvec-count bv) 2)) (acc '()))
                (if (fx<? i 0)
                    (apply jolt-vector acc)
                    (let* ((s (pvec-nth-d bv i jolt-nil))
                           (v (jolt-symbol #f (symbol-t-name s)))
                           (k (and kinds (pvec-nth-d kinds (fxquotient i 2) jolt-nil)))
                           (init (cond ((eq? k t0-kw-long*) (jolt-list t0-sym-long v))
                                       ((eq? k t0-kw-double*) (jolt-list t0-sym-double v))
                                       (else v))))
                      (loop (fx- i 2) (cons* s init acc))))))
         (bm (jolt-meta bv))
         (x (apply jolt-list (car items) (if (jolt-nil? bm) nbv (jolt-with-meta nbv bm)) (cddr items)))
         (m (jolt-meta form)))
    (if (jolt-nil? m) x (jolt-with-meta x m))))

;; the loop's binding kinds, from its source analyzed in the outer locals alone
(define t0-ce-loop-kinds-fn #f)
(define (t0-osr-kinds tier form locals)
  (let ((f (or t0-ce-loop-kinds-fn
               (let ((f (sa-baked-global 'ce-osr-loop-kinds)))
                 (set! t0-ce-loop-kinds-fn f)
                 f)))
        (outer (list-head locals (fx- (length locals) (t0-osr-k tier)))))
    ;; analyzed with the outer locals' kinds bound, as the loop source will be
    (and (procedure? f)
         (f (t0-osr-wrap-outer form (t0-tier-reenv tier) outer)
            (t0-tier-ns tier) (t0-tier-reenv tier) outer (t0-tier-dyn tier)))))

(define (t0-osr-compile! tier)
  (when (jolt-with-mutex t0-tierup-mu
          (and (eq? (t0-tier-state tier) 'cold)
               (t0-tier-packed tier)
               (begin (t0-tier-state-set! tier 'compiling) #t)))
    (let* ((pending (box #f))
           (cmp (or t0-ce-compile-fn
                    (let ((f (sa-baked-global 'ce-compile-fn-form)))
                      (set! t0-ce-compile-fn f)
                      f)))
           (maker (and (procedure? cmp)
                       (t0-tier-faithful? tier)
                       (parameterize ((t0-compile-pending pending))
                        (t0-guard-compile
                         (lambda ()
                         (let* ((nm (t0-osr-frame-name tier))
                                (rec (t0-osr-frame-rec tier))
                                (nm (and (string? nm) nm)))
                           ;; a Tier-0 fn's record need not be registered under
                           ;; its frame name; the compiled loop's frames look it
                           ;; up there
                           (when (and nm (vector? rec)) (srcreg-note-record! nm rec))
                           (parameterize ((hc-expansion-replay (make-eq-hashtable)))
                             (let* ((form (t0-unpack (t0-tier-packed tier) (t0-tier-file tier)))
                                    (locals (t0-tier-locals tier))
                                    (kinds (t0-osr-kinds tier form locals))
                                    (v (cmp (t0-osr-wrap-outer (t0-osr-source form kinds)
                                                               (t0-tier-reenv tier)
                                                               (list-head locals (fx- (length locals) (t0-osr-k tier))))
                                            (t0-tier-ns tier) #f
                                            (t0-tier-reenv tier) locals nm
                                            (t0-tier-dyn tier))))
                               (and (procedure? v) v))))))))))
      (jolt-with-mutex t0-tierup-mu
        (t0-release! tier)
        (t0-tier-proc-set! tier maker)
        (t0-tier-state-set! tier (if maker 'done 'failed)))
      (jolt-with-mutex t0-stats-mu
        (if maker
            (set! t0-stat-tiered (+ t0-stat-tiered 1))
            (set! t0-stat-tier-failed (+ t0-stat-tier-failed 1))))
      (t0-compile-rethrow pending))))

;; run the compiled loop from FRAME's values
(define (t0-osr-run tier maker frame)
  (let ((slots (t0-osr-slots tier))
        (base (t0-osr-base tier)))
    (apply maker
           (let loop ((i (fx- (vector-length slots) 1))
                      (acc (let own ((j (fx- (t0-osr-k tier) 1)) (acc '()))
                             (if (fx<? j 0) acc
                                 (own (fx- j 1) (cons (vector-ref frame (fx+ base j)) acc))))))
             (if (fx<? i 0)
                 acc
                 (loop (fx- i 1)
                       (cons (let ((x (vector-ref slots i)))
                               ;; a letrec slot past its last use is cleared, not a
                               ;; box: the loop does not read it, so pass it as is
                               (if (pair? x)
                                   (let ((b (vector-ref frame (car x)))) (if (box? b) (unbox b) b))
                                   (vector-ref frame x)))
                             acc)))))))

;; the loop body a recur calls: counts, then runs the compiled loop once it is
(define (t0-osr-wrap tier body)
  (lambda (frame)
    (let ((p (t0-tier-proc tier)))
      (if p
          (t0-osr-run tier p frame)
          (let ((h (fx- (t0-tier-heat tier) 1)))
            (t0-tier-heat-set! tier h)
            (cond
              ((fx>? h 0) (body frame))
              ((fx=? h 0)
               (t0-osr-compile! tier)
               (let ((p (t0-tier-proc tier)))
                 (if p (t0-osr-run tier p frame) (body frame))))
              (else
               ;; failed (or compiling on another thread): stop counting
               (t0-tier-heat-set! tier -1)
               (body frame))))))))

;; --- jolt.op-registry core-op tables ----------------------------------------
;; Derived dynamically from jolt.op-registry (loaded in seed/image.ss just
;; before interp.ss) so Tier-0 and compiled code share the exact same single
;; source of truth for core-op lowering and with-redefs semantics.
(define t0-core-value-tbl (make-hashtable string-hash string=?))
(define t0-native-op-tbl  (make-hashtable string-hash string=?))
(define t0-no-jolt-call-ops (make-hashtable string-hash string=?))
(define t0-infallible-ops
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (s) (hashtable-set! h s #t))
              '("nil?" "some?" "double?" "identical?" "not" "chunked-seq?" "identity"))
    h))

(define (t0-init-op-tables!)
  (let ((cvp   (var-deref "jolt.op-registry" "core-value-procs"))
        (nops  (var-deref "jolt.op-registry" "native-ops"))
        (oreg  (var-deref "jolt.op-registry" "op-registry"))
        (oari  (var-deref "jolt.op-registry" "op-arity"))
        (fops  (var-deref "jolt.op-registry" "fixed-arity-ops"))
        (cmp1s (var-deref "jolt.op-registry" "cmp1-ops"))
        (kw-num-args (keyword #f "num-args?"))
        (kw-dbl (keyword #f "dbl"))
        (kw-lng (keyword #f "lng"))
        (preds '("nil?" "some?" "double?" "identical?" "not" "zero?" "pos?" "neg?"
                 "even?" "odd?" "chunked-seq?" "identity"))
        (bin2  (list (cons "+" jolt-add2)
                     (cons "-" jolt-sub2)
                     (cons "*" jolt-mul2)
                     (cons "/" jolt-div2)
                     (cons "<" jolt-lt2)
                     (cons ">" jolt-gt2)
                     (cons "<=" jolt-le2)
                     (cons ">=" jolt-ge2)
                     (cons "min" jolt-min2)
                     (cons "max" jolt-max2))))
    (for-each (lambda (s) (hashtable-set! t0-no-jolt-call-ops s #t)) preds)
    (when (pmap? oreg)
      (pmap-fold oreg
        (lambda (nm spec acc)
          (when (and (string? nm) (not (string=? nm "=")) (pmap? spec)
                     (or (jolt-truthy? (jolt-get spec kw-num-args jolt-nil))
                         (jolt-truthy? (jolt-get spec kw-dbl jolt-nil))
                         (jolt-truthy? (jolt-get spec kw-lng jolt-nil))))
            (hashtable-set! t0-no-jolt-call-ops nm #t))
          acc)
        #f))
    (when (pmap? cvp)
      (pmap-fold cvp
        (lambda (nm proc-name acc)
          (when (and (string? nm) (string? proc-name))
            (let ((p (sa-baked-global (string->symbol proc-name))))
              (when (procedure? p)
                (hashtable-set! t0-core-value-tbl nm p))))
          acc)
        #f))
    (when (pmap? nops)
      (pmap-fold nops
        (lambda (nm call-name acc)
          (when (and (string? nm) (string? call-name))
            (let* ((p0 (sa-baked-global (string->symbol call-name)))
                   (p  (if (procedure? p0) p0 (hashtable-ref t0-core-value-tbl nm #f)))
                   (ap (if (pmap? oari) (jolt-get oari nm jolt-nil) jolt-nil))
                   (ap-fn (and (procedure? ap) ap))
                   (fm (if (pmap? fops) (jolt-get fops nm jolt-nil) jolt-nil))
                   (fixed0
                    (if (pmap? fm)
                        (pmap-fold fm
                          (lambda (ar pname al)
                            (let ((fp (and (fixnum? ar) (string? pname)
                                           (sa-baked-global (string->symbol pname)))))
                              (if (procedure? fp) (cons (cons ar fp) al) al)))
                          '())
                        '()))
                   (b2 (assoc nm bin2))
                   (fixed (if (and b2 (not (assv 2 fixed0)))
                              (cons (cons 2 (cdr b2)) fixed0)
                              fixed0))
                   (is-cmp1? (and (pset? cmp1s) (jolt-contains? cmp1s call-name))))
              (when (procedure? p)
                (hashtable-set! t0-native-op-tbl nm (vector p ap-fn fixed is-cmp1?)))))
          acc)
        #f))))

(t0-init-op-tables!)

;; Resolve call-position clojure.core native op NM at arity N.
;; Returns 'cmp1 for 1-arg vacuous comparisons, a Scheme procedure when NM
;; lowers natively at arity N, or #f to fall back to generic invoke.
(define (t0-native-op-resolve nm n)
  (let ((e (hashtable-ref t0-native-op-tbl nm #f)))
    (and e
         (let ((ap (vector-ref e 1)))
           (and (or (not ap) (jolt-truthy? (ap n)))
                (if (and (fx=? n 1) (vector-ref e 3))
                    'cmp1
                    (let ((fp (assv n (vector-ref e 2))))
                      (if fp (cdr fp) (vector-ref e 0)))))))))

;; Evaluate compiled arg vector AVEC left-to-right and apply Scheme PROC,
;; with optional traced tail-site store (`tail-site`), live non-tail frame
;; (`site`), and traced non-tail vreg-2 restore (`restore?` / `sw-slot`).
;; Direct specializations for hot 1-arg and 2-arg core ops avoid capturing
;; `proc` across recursive arg evaluation, matching compiled Chez's 8-byte
;; stack frame on unary recursion (e.g. `(inc (f (dec n)))`).
(define (t0-apply-proc proc avec tail-site site sw-slot restore?)
  (let ((n (vector-length avec)))
    (cond
      (tail-site
       (case n
         ((0) (lambda (frame) (set-virtual-register! 2 tail-site) (proc)))
         ((1) (let ((a0 (vector-ref avec 0)))
                (lambda (frame)
                  (let ((v0 (a0 frame)))
                    (set-virtual-register! 2 tail-site)
                    (proc v0)))))
         ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                (lambda (frame)
                  (let* ((v0 (a0 frame)) (v1 (a1 frame)))
                    (set-virtual-register! 2 tail-site)
                    (proc v0 v1)))))
         ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                (lambda (frame)
                  (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                    (set-virtual-register! 2 tail-site)
                    (proc v0 v1 v2)))))
         ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                    (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                (lambda (frame)
                  (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                    (set-virtual-register! 2 tail-site)
                    (proc v0 v1 v2 v3)))))
         (else
          (lambda (frame)
            (let loop ((i 0) (acc '()))
              (if (fx<? i n)
                  (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                  (let ((vs (reverse acc)))
                    (set-virtual-register! 2 tail-site)
                    (apply proc vs))))))))
      (restore?
       (if sw-slot
           (case n
             ((0) (lambda (frame) (t0-sfr-call0 site (vector-ref frame sw-slot) proc)))
             ((1) (let ((a0 (vector-ref avec 0)))
                    (lambda (frame)
                      (let ((v0 (a0 frame)))
                        (t0-sfr-call1 site (vector-ref frame sw-slot) proc v0)))))
             ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                    (lambda (frame)
                      (let* ((v0 (a0 frame)) (v1 (a1 frame)))
                        (t0-sfr-call2 site (vector-ref frame sw-slot) proc v0 v1)))))
             ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                    (lambda (frame)
                      (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                        (t0-sfr-call3 site (vector-ref frame sw-slot) proc v0 v1 v2)))))
             ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                        (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                    (lambda (frame)
                      (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                        (t0-sfr-call4 site (vector-ref frame sw-slot) proc v0 v1 v2 v3)))))
             (else
              (lambda (frame)
                (let loop ((i 0) (acc '()))
                  (if (fx<? i n)
                      (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                      (t0-sfr-apply site (vector-ref frame sw-slot) proc (reverse acc)))))))
           (case n
             ((0) (lambda (frame) (t0-sfr-call0 site 0 proc)))
             ((1) (let ((a0 (vector-ref avec 0)))
                    (lambda (frame) (t0-sfr-call1 site 0 proc (a0 frame)))))
             ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                    (lambda (frame)
                      (let* ((v0 (a0 frame)) (v1 (a1 frame)))
                        (t0-sfr-call2 site 0 proc v0 v1)))))
             ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                    (lambda (frame)
                      (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                        (t0-sfr-call3 site 0 proc v0 v1 v2)))))
             ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                        (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                    (lambda (frame)
                      (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                        (t0-sfr-call4 site 0 proc v0 v1 v2 v3)))))
             (else
              (lambda (frame)
                (let loop ((i 0) (acc '()))
                  (if (fx<? i n)
                      (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                      (t0-sfr-apply site 0 proc (reverse acc)))))))))
      (site
       (case n
         ((0) (lambda (frame) (t0-sf-call0 site proc)))
         ((1) (let ((a0 (vector-ref avec 0)))
                (lambda (frame) (t0-sf-call1 site proc (a0 frame)))))
         ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                (lambda (frame)
                  (let* ((v0 (a0 frame)) (v1 (a1 frame)))
                    (t0-sf-call2 site proc v0 v1)))))
         ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                (lambda (frame)
                  (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                    (t0-sf-call3 site proc v0 v1 v2)))))
         ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                    (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                (lambda (frame)
                  (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                    (t0-sf-call4 site proc v0 v1 v2 v3)))))
         (else
          (lambda (frame)
            (let loop ((i 0) (acc '()))
              (if (fx<? i n)
                  (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                  (t0-sf-apply site proc (reverse acc))))))))
      (else
       (case n
         ((0) (lambda (frame) (proc)))
         ((1) (let ((a0 (vector-ref avec 0)))
                (cond
                  ((eq? proc jolt-inc)         (lambda (frame) (jolt-inc (a0 frame))))
                  ((eq? proc jolt-dec)         (lambda (frame) (jolt-dec (a0 frame))))
                  ((eq? proc jolt-not-fn)      (lambda (frame) (jolt-not-fn (a0 frame))))
                  ((eq? proc jolt-first)       (lambda (frame) (jolt-first (a0 frame))))
                  ((eq? proc jolt-rest)        (lambda (frame) (jolt-rest (a0 frame))))
                  ((eq? proc jolt-next)        (lambda (frame) (jolt-next (a0 frame))))
                  ((eq? proc jolt-seq)         (lambda (frame) (jolt-seq (a0 frame))))
                  ((eq? proc jolt-count)       (lambda (frame) (jolt-count (a0 frame))))
                  ((eq? proc jolt-zero?)       (lambda (frame) (jolt-zero? (a0 frame))))
                  ((eq? proc jolt-pos?)        (lambda (frame) (jolt-pos? (a0 frame))))
                  ((eq? proc jolt-neg?)        (lambda (frame) (jolt-neg? (a0 frame))))
                  ((eq? proc jolt-nil?-fn)     (lambda (frame) (jolt-nil?-fn (a0 frame))))
                  ((eq? proc jolt-coll->cells) (lambda (frame) (jolt-coll->cells (a0 frame))))
                  (else                        (lambda (frame) (proc (a0 frame)))))))
         ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                (cond
                  ((eq? proc jolt-add2)  (lambda (frame) (let ((v0 (a0 frame))) (jolt-add2 v0 (a1 frame)))))
                  ((eq? proc jolt-sub2)  (lambda (frame) (let ((v0 (a0 frame))) (jolt-sub2 v0 (a1 frame)))))
                  ((eq? proc jolt-mul2)  (lambda (frame) (let ((v0 (a0 frame))) (jolt-mul2 v0 (a1 frame)))))
                  ((eq? proc jolt-cons)  (lambda (frame) (let ((v0 (a0 frame))) (jolt-cons v0 (a1 frame)))))
                  ((eq? proc jolt-conj2) (lambda (frame) (let ((v0 (a0 frame))) (jolt-conj2 v0 (a1 frame)))))
                  ((eq? proc jolt=2)     (lambda (frame) (let ((v0 (a0 frame))) (jolt=2 v0 (a1 frame)))))
                  ((eq? proc jolt-lt2)   (lambda (frame) (let ((v0 (a0 frame))) (jolt-lt2 v0 (a1 frame)))))
                  ((eq? proc jolt-gt2)   (lambda (frame) (let ((v0 (a0 frame))) (jolt-gt2 v0 (a1 frame)))))
                  ((eq? proc jolt-le2)   (lambda (frame) (let ((v0 (a0 frame))) (jolt-le2 v0 (a1 frame)))))
                  ((eq? proc jolt-ge2)   (lambda (frame) (let ((v0 (a0 frame))) (jolt-ge2 v0 (a1 frame)))))
                  ((eq? proc jolt-get)   (lambda (frame) (let ((v0 (a0 frame))) (jolt-get v0 (a1 frame)))))
                  ((eq? proc jolt-nth)   (lambda (frame) (let ((v0 (a0 frame))) (jolt-nth v0 (a1 frame)))))
                  (else
                   (lambda (frame)
                     (let* ((v0 (a0 frame)) (v1 (a1 frame)))
                       (proc v0 v1)))))))
         ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                (lambda (frame)
                  (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                    (proc v0 v1 v2)))))
         ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                    (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                (lambda (frame)
                  (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                    (proc v0 v1 v2 v3)))))
         (else
          (lambda (frame)
            (let loop ((i 0) (acc '()))
              (if (fx<? i n)
                  (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                  (apply proc (reverse acc)))))))))))

;; --- :arg-casts & host interop helpers --------------------------------------
;; Mirrors jolt.backend-scheme.interop/arg-cast-emit (lines 223-250).
(define t0-arg-caster
  (case-lambda
    ((p) (t0-arg-caster p #f))
    ((p site)
  (cond
    ((or (not (string? p)) (string=? p "java.lang.Object")) #f)
    ((string=? p "[B")
     (if site
         (lambda (v) (t0-sf-call3 site jolt-checkcast-kind 'byte "[B" v))
         (lambda (v) (jolt-checkcast-kind 'byte "[B" v))))
    ((string=? p "[I")
     (if site
         (lambda (v) (t0-sf-call3 site jolt-checkcast-kind 'int "[I" v))
         (lambda (v) (jolt-checkcast-kind 'int "[I" v))))
    ((string=? p "[J")
     (if site
         (lambda (v) (t0-sf-call3 site jolt-checkcast-kind 'long "[J" v))
         (lambda (v) (jolt-checkcast-kind 'long "[J" v))))
    ((string=? p "[D")
     (if site
         (lambda (v) (t0-sf-call3 site jolt-checkcast-kind 'double "[D" v))
         (lambda (v) (jolt-checkcast-kind 'double "[D" v))))
    ((string=? p "[F")
     (if site
         (lambda (v) (t0-sf-call3 site jolt-checkcast-kind 'float "[F" v))
         (lambda (v) (jolt-checkcast-kind 'float "[F" v))))
    ((string=? p "[C")
     (if site
         (lambda (v) (t0-sf-call3 site jolt-checkcast-kind 'char "[C" v))
         (lambda (v) (jolt-checkcast-kind 'char "[C" v))))
    ((string=? p "[S")
     (if site
         (lambda (v) (t0-sf-call3 site jolt-checkcast-kind 'short "[S" v))
         (lambda (v) (jolt-checkcast-kind 'short "[S" v))))
    ((string=? p "[Z")
     (if site
         (lambda (v) (t0-sf-call3 site jolt-checkcast-kind 'boolean "[Z" v))
         (lambda (v) (jolt-checkcast-kind 'boolean "[Z" v))))
    ((string=? p "java.lang.String")
     (if site
         (lambda (v) (if (string? v) v (t0-sf-call2 site jolt-checkcast "java.lang.String" v)))
         (lambda (v) (if (string? v) v (jolt-checkcast "java.lang.String" v)))))
    ((string=? p "java.lang.Long")
     (if site
         (lambda (v) (if (fixnum? v) v (t0-sf-call2 site jolt-checkcast "java.lang.Long" v)))
         (lambda (v) (if (fixnum? v) v (jolt-checkcast "java.lang.Long" v)))))
    ((string=? p "java.lang.Double")
     (if site
         (lambda (v) (if (flonum? v) v (t0-sf-call2 site jolt-checkcast "java.lang.Double" v)))
         (lambda (v) (if (flonum? v) v (jolt-checkcast "java.lang.Double" v)))))
    ((string=? p "java.math.BigDecimal")
     (if site
         (lambda (v) (if (jbigdec? v) v (t0-sf-call2 site jolt-checkcast "java.math.BigDecimal" v)))
         (lambda (v) (if (jbigdec? v) v (jolt-checkcast "java.math.BigDecimal" v)))))
    ((or (t0-string-index-char p #\.)
         (and (fx>? (string-length p) 0) (char=? (string-ref p 0) #\[)))
     (if site
         (lambda (v) (t0-sf-call2 site jolt-checkcast p v))
         (lambda (v) (jolt-checkcast p v))))
    ((string=? p "int")
     (if site (lambda (v) (t0-sf-call1 site jolt-unbox-int v)) jolt-unbox-int))
    ((string=? p "long")
     (if site (lambda (v) (t0-sf-call1 site jolt-unbox-long v)) jolt-unbox-long))
    ((string=? p "char")
     (if site (lambda (v) (t0-sf-call1 site jolt-unbox-char v)) jolt-unbox-char))
    ((string=? p "double")
     (if site
         (lambda (v) (if (flonum? v) v (t0-sf-call1 site jolt-unbox-double v)))
         (lambda (v) (if (flonum? v) v (jolt-unbox-double v)))))
    (else #f)))))

;; Compile argument IR vector ARGS and wrap each argument with its :arg-casts
;; entry when NODE carries :arg-casts matching (count args).
(define (t0-compile-cast-args node args cctx env next-slot max-box)
  (let* ((n (if (pvec? args) (pvec-count args) 0))
         (avec (make-vector n))
         (casts (t0-ir-get node t0-kw-arg-casts))
         (has-casts? (and (pvec? casts) (fx=? (pvec-count casts) n)))
         (site (and has-casts? (t0-make-site-cur cctx))))
    (let loop ((i 0))
      (when (fx<? i n)
        (let* ((afn (t0-compile-node (pvec-nth-d args i jolt-nil) cctx env next-slot max-box #f #f))
               (cf  (and has-casts? (t0-arg-caster (pvec-nth-d casts i jolt-nil) site))))
          (vector-set! avec i (if cf (lambda (frame) (cf (afn frame))) afn)))
        (loop (fx+ i 1))))
    avec))

;; Direct-native interop tables mirroring jolt.backend-scheme.interop (lines 34-154).
;; Returns a Scheme procedure taking (t arg...) for (m, n), or #f when absent.
(define (t0-string-direct-proc m n)
  (case n
    ((0)
     (cond
       ((string=? m "length")       string-length)
       ((string=? m "toString")     (lambda (t) t))
       ((string=? m "isEmpty")      (lambda (t) (fx=? (string-length t) 0)))
       ((string=? m "toUpperCase")  string-upcase)
       ((string=? m "toLowerCase")  string-downcase)
       ((string=? m "trim")         str-trim)
       ((string=? m "hashCode")     java-string-hash)
       ((string=? m "isBlank")      jolt-str-blank?)
       ((string=? m "strip")        (lambda (t) (jolt-str-strip t #t #t)))
       ((string=? m "stripLeading") (lambda (t) (jolt-str-strip t #t #f)))
       ((string=? m "stripTrailing") (lambda (t) (jolt-str-strip t #f #t)))
       ((string=? m "toCharArray")  jolt-str-to-char-array)
       ((string=? m "getBytes")     (lambda (t) (jolt-str-get-bytes t "utf-8")))
       ((string=? m "intern")       jolt-str-intern)
       (else #f)))
    ((1)
     (cond
       ((string=? m "charAt")              jolt-char-at)
       ((string=? m "indexOf")             (lambda (t a) (str-index-of-any t a 0)))
       ((string=? m "startsWith")          str-starts-with?)
       ((string=? m "endsWith")            str-ends-with?)
       ((string=? m "contains")            (lambda (t a) (fx>=? (str-index-of t (str-needle a) 0) 0)))
       ((string=? m "concat")              string-append)
       ((string=? m "equals")              jolt-str-equals?)
       ((string=? m "equalsIgnoreCase")    jolt-str-equals-ci?)
       ((string=? m "compareTo")           jolt-str-compare)
       ((string=? m "compareToIgnoreCase") jolt-str-compare-ci)
       ((string=? m "repeat")              jolt-str-repeat)
       ((string=? m "codePointAt")         jolt-str-code-point-at)
       ((string=? m "lastIndexOf")         jolt-str-last-index-of)
       ((string=? m "getBytes")            jolt-str-get-bytes)
       ((string=? m "matches")             jolt-str-matches?)
       ((string=? m "split")               (lambda (t a) (jolt-str-split t a 0)))
       (else #f)))
    ((2)
     (cond
       ((string=? m "indexOf")      (lambda (t a from) (str-index-of-any t a (jolt->idx from))))
       ((string=? m "substring")    (lambda (t a b) (jolt-substr t (jolt->idx a) (jolt->idx b))))
       ((string=? m "replace")      (lambda (t a b) (str-replace-literal t (str-needle a) (str-needle b))))
       ((string=? m "replaceAll")   jolt-str-replace-all)
       ((string=? m "replaceFirst") jolt-str-replace-first)
       ((string=? m "split")        jolt-str-split)
       ((string=? m "subSequence")  jolt-str-sub-sequence)
       (else #f)))
    ((4)
     (cond
       ((string=? m "regionMatches") jolt-str-region-matches4)
       (else #f)))
    ((5)
     (cond
       ((string=? m "regionMatches") jolt-str-region-matches5)
       (else #f)))
    (else #f)))

(define (t0-keyword-direct-proc m n)
  (case n
    ((0)
     (cond
       ((string=? m "sym")
        (lambda (t) (jolt-symbol (keyword-t-ns t) (keyword-t-name t))))
       ((string=? m "getName")      (lambda (t) (keyword-t-name t)))
       ((string=? m "getNamespace") (lambda (t) (or (keyword-t-ns t) jolt-nil)))
       ((string=? m "toString")
        (lambda (t)
          (string-append ":"
                         (if (keyword-t-ns t) (string-append (keyword-t-ns t) "/") "")
                         (keyword-t-name t))))
       ((string=? m "hashCode")
        (lambda (t)
          (jolt-s32 (+ (java-symbol-hash (keyword-t-name t) (keyword-t-ns t)) #x9e3779b9))))
       (else #f)))
    ((1)
     (if (string=? m "equals") eq? #f))
    (else #f)))

(define (t0-sb-direct-proc m n locked?)
  (case n
    ((0)
     (cond
       ((string=? m "toString") (if locked? sb-str* sb-str))
       ((string=? m "length")
        (if locked?
            (lambda (t) (->num (sb-length* t)))
            (lambda (t) (->num (sb-length t)))))
       ((string=? m "isEmpty")
        (if locked?
            (lambda (t) (fx=? (sb-length* t) 0))
            (lambda (t) (fx=? (sb-length t) 0))))
       (else #f)))
    ((1)
     (cond
       ((string=? m "append")
        (if locked?
            (lambda (t a) (sb-append*! t (sb-piece a)) t)
            (lambda (t a) (sb-append! t (sb-piece a)) t)))
       ((string=? m "charAt") (if locked? sb-char-at* sb-char-at))
       (else #f)))
    (else #f)))

(define (t0-proven-direct-proc tt m n)
  (cond
    ((eq? tt t0-kw-str)  (t0-string-direct-proc m n))
    ((eq? tt t0-kw-kw)   (t0-keyword-direct-proc m n))
    ((eq? tt t0-kw-sb)   (t0-sb-direct-proc m n #f))
    ((eq? tt t0-kw-sbuf) (t0-sb-direct-proc m n #t))
    (else #f)))

(define (t0-prepend-vec x v)
  (let* ((n (vector-length v))
         (out (make-vector (fx+ n 1))))
    (vector-set! out 0 x)
    (let loop ((i 0))
      (when (fx<? i n)
        (vector-set! out (fx+ i 1) (vector-ref v i))
        (loop (fx+ i 1))))
    out))

(define (t0-compile-host-call node cctx env next-slot max-box tail?)
  (let* ((m (t0-ir-get node t0-kw-method))
         (tt (t0-ir-get node t0-kw-target-type))
         (target-fn (t0-compile-node (t0-ir-get node t0-kw-target)
                                     cctx env next-slot max-box #f #f))
         (avec (t0-compile-cast-args node (t0-ir-get node t0-kw-args)
                                     cctx env next-slot max-box))
         (n (vector-length avec))
         (tail-site (and tail? (t0-make-tail-site-cur cctx)))
         (site (and (not tail?) (t0-make-site-cur cctx)))
         (proven-host? (or (eq? tt t0-kw-str) (eq? tt t0-kw-kw)
                           (eq? tt t0-kw-sb) (eq? tt t0-kw-sbuf)))
         (restore? (and (not tail?) (t0-cctx-trace? cctx) (not proven-host?)))
         (sw-slot (and restore? (t0-note-sw! cctx))))
    (unless (string? m)
      (t0-punt! cctx 'unsupported-op 'host-call))
    (let ((proven (t0-proven-direct-proc tt m n))
          (all-args (t0-prepend-vec target-fn avec)))
      (cond
        (proven
         (t0-apply-proc proven all-args tail-site site #f #f))
        ((or (string=? m "isDirectory") (string=? m "listFiles"))
         (t0-apply-proc
           (if (fxzero? n)
               (lambda (t) (jolt-host-call m t))
               (lambda args (apply jolt-host-call m args)))
           all-args tail-site site sw-slot restore?))
        ((and (fxzero? n) (fx>? (string-length m) 1) (char=? (string-ref m 0) #\-))
         (let ((fsite (jrec-field-site-make)))
           (t0-apply-proc (lambda (t) (jrec-field-site-ref/i fsite t m))
                          all-args tail-site site #f #f)))
        ((fx<=? n 3)
         (let ((hsite (jolt-host-site-make))
               (sd (t0-string-direct-proc m n))
               (kd (t0-keyword-direct-proc m n)))
           (t0-apply-proc
             (if (or sd kd)
                 (case n
                   ((0) (lambda (t)
                          (cond ((and sd (string? t)) (sd t))
                                ((and kd (keyword-t? t)) (kd t))
                                (else (jolt-host-site-call0 hsite t m)))))
                   ((1) (lambda (t v0)
                          (cond ((and sd (string? t)) (sd t v0))
                                ((and kd (keyword-t? t)) (kd t v0))
                                (else (jolt-host-site-call1 hsite t m v0)))))
                   (else (lambda (t v0 v1)
                           (cond ((and sd (string? t)) (sd t v0 v1))
                                 ((and kd (keyword-t? t)) (kd t v0 v1))
                                 (else (jolt-host-site-call2 hsite t m v0 v1))))))
                 (case n
                   ((0) (lambda (t) (jolt-host-site-call0 hsite t m)))
                   ((1) (lambda (t v0) (jolt-host-site-call1 hsite t m v0)))
                   ((2) (lambda (t v0 v1) (jolt-host-site-call2 hsite t m v0 v1)))
                   (else (lambda (t v0 v1 v2) (jolt-host-site-call3 hsite t m v0 v1 v2)))))
             all-args tail-site site sw-slot restore?)))
        (else
         (t0-apply-proc
           (lambda (t . rest)
             (record-method-dispatch t m (make-pvec (list->vector rest))))
           all-args tail-site site sw-slot restore?))))))

(define (t0-compile-host-static-ref node cctx)
  (let ((cls (t0-ir-get node t0-kw-class))
        (mem (t0-ir-get node t0-kw-member)))
    (unless (and (string? cls) (string? mem))
      (t0-punt! cctx 'unsupported-op 'host-static))
    (let ((site (host-static-site-make)))
      (lambda (frame) (host-static-ref-site site cls mem)))))

(define (t0-compile-host-static-call node fnode cctx env next-slot max-box tail?)
  (let* ((cls (t0-ir-get fnode t0-kw-class))
         (entry (t0-ir-get fnode t0-kw-entry))
         (mem (if (string? entry) entry (t0-ir-get fnode t0-kw-member)))
         (avec (t0-compile-cast-args node (t0-ir-get node t0-kw-args)
                                     cctx env next-slot max-box))
         (n (vector-length avec))
         ;; Match backend_scheme/calls.clj emit-host-static-call: tail host-static
         ;; calls emit a direct call without siting vreg 2.
         (tail-site #f)
         (site (and (not tail?) (t0-make-site-cur cctx)))
         (restore? (and (not tail?) (t0-cctx-trace? cctx)))
         (sw-slot (and restore? (t0-note-sw! cctx))))
    (unless (and (string? cls) (string? mem))
      (t0-punt! cctx 'unsupported-op 'host-static))
    (let ((hsite (host-static-site-make)))
      (t0-apply-proc
        (case n
          ((0) (lambda () ((host-static-proc-site/i hsite cls mem 0))))
          ((1) (lambda (v0) ((host-static-proc-site/i hsite cls mem 1) v0)))
          ((2) (lambda (v0 v1) ((host-static-proc-site/i hsite cls mem 2) v0 v1)))
          ((3) (lambda (v0 v1 v2) ((host-static-proc-site/i hsite cls mem 3) v0 v1 v2)))
          ((4) (lambda (v0 v1 v2 v3) ((host-static-proc-site/i hsite cls mem 4) v0 v1 v2 v3)))
          (else (lambda args (apply (host-static-proc-site/i hsite cls mem n) args))))
        avec tail-site site sw-slot restore?))))

(define (t0-compile-host-new node cctx env next-slot max-box tail?)
  (let* ((cls (t0-ir-get node t0-kw-class))
         (avec (t0-compile-cast-args node (t0-ir-get node t0-kw-args)
                                     cctx env next-slot max-box))
         (n (vector-length avec))
         (tail-site (and tail? (t0-make-tail-site-cur cctx)))
         (site (and (not tail?) (t0-make-site-cur cctx)))
         (restore? (and (not tail?) (t0-cctx-trace? cctx)))
         (sw-slot (and restore? (t0-note-sw! cctx))))
    (unless (string? cls)
      (t0-punt! cctx 'unsupported-op 'host-new))
    (let ((hsite (host-new-site-make)))
      (t0-apply-proc
        (case n
          ((0) (lambda () (host-new-site/i hsite cls)))
          ((1) (lambda (v0) (host-new-site/i hsite cls v0)))
          ((2) (lambda (v0 v1) (host-new-site/i hsite cls v0 v1)))
          ((3) (lambda (v0 v1 v2) (host-new-site/i hsite cls v0 v1 v2)))
          ((4) (lambda (v0 v1 v2 v3) (host-new-site/i hsite cls v0 v1 v2 v3)))
          (else (lambda args (apply host-new cls args))))
        avec tail-site site sw-slot restore?))))

(define (t0-compile-set-field node cctx env next-slot max-box tail?)
  (let* ((fld (t0-ir-get node t0-kw-field))
         (obj-fn (t0-compile-node (t0-ir-get node t0-kw-obj)
                                  cctx env next-slot max-box #f #f))
         (val-fn (t0-compile-node (t0-ir-get node t0-kw-val)
                                  cctx env next-slot max-box #f #f))
         (tail-site (and tail? (t0-make-tail-site-cur cctx)))
         (site (and (not tail?) (t0-make-site-cur cctx))))
    (unless (string? fld)
      (t0-punt! cctx 'unsupported-op 'set-field))
    (let ((kw (keyword #f fld))
          (fsite (jrec-field-site-make)))
      (t0-apply-proc (lambda (o v) (jolt-set-own-field! fsite o kw v))
                     (vector obj-fn val-fn) tail-site site #f #f))))

;; --- :coerce & numeric-pass helpers -----------------------------------------
(define (t0-cast-proc cast-fn fl-prim? fl-unbox? site)
  (let ((wrap (lambda (p) (if site (lambda (v) (t0-sf-call1 site p v)) p))))
    (cond
      ((string=? cast-fn "jolt-double")
       (if site
           (lambda (v) (if (flonum? v) v (t0-sf-call1 site jolt-double v)))
           (lambda (v) (if (flonum? v) v (jolt-double v)))))
      ((string=? cast-fn "jolt-long-cast")
       (if fl-prim?
           (wrap jolt-long-cast-prim)
           (if site
               (lambda (v) (if (fixnum? v) v (t0-sf-call1 site jolt-long-cast v)))
               (lambda (v) (if (fixnum? v) v (jolt-long-cast v))))))
      ((string=? cast-fn "jolt-int-cast")
       (wrap (if fl-prim? jolt-int-cast-prim jolt-int-cast)))
      ((string=? cast-fn "jolt-short-cast")
       (wrap (if fl-prim? jolt-short-cast-prim jolt-short-cast)))
      ((string=? cast-fn "jolt-byte-cast")
       (wrap (if fl-prim? jolt-byte-cast-prim jolt-byte-cast)))
      ((string=? cast-fn "jolt-char")
       (wrap (if fl-prim? jolt-char-prim jolt-char)))
      ((string=? cast-fn "jolt-unchecked-long")
       (if site
           (lambda (v) (if (fixnum? v) v (t0-sf-call1 site jolt-unchecked-long v)))
           (lambda (v) (if (fixnum? v) v (jolt-unchecked-long v)))))
      ((string=? cast-fn "jolt-unchecked-int") (wrap jolt-unchecked-int))
      ((string=? cast-fn "jolt-float")
       (wrap (if fl-unbox? jolt-float->flonum jolt-float)))
      ((string=? cast-fn "jolt-unchecked-float")
       (wrap (if fl-unbox? jolt-unchecked-float->flonum jolt-unchecked-float)))
      (else #f))))

(define (t0-compile-coerce node cctx env next-slot max-box tail?)
  (let* ((expr-fn (t0-compile-node (t0-ir-get node t0-kw-expr)
                                   cctx env next-slot max-box #f #f))
         (cast-fn (t0-ir-get node t0-kw-cast-fn))
         (kind    (t0-ir-get node t0-kw-kind))
         (site    (and (not tail?) (t0-make-site-cur cctx))))
    (cond
      ((string? cast-fn)
       (let* ((fl-prim?  (and (t0-cctx-num? cctx) (jolt-truthy? (t0-ir-get node t0-kw-fl-prim))))
              (fl-unbox? (and (t0-cctx-num? cctx) (jolt-truthy? (t0-ir-get node t0-kw-fl-unbox))))
              (proc (t0-cast-proc cast-fn fl-prim? fl-unbox? site)))
         (unless proc (t0-punt! cctx 'unsupported-op 'coerce))
         (lambda (frame) (proc (expr-fn frame)))))
      ((eq? kind t0-kw-double)
       (if site
           (lambda (frame)
             (let ((v (expr-fn frame)))
               (if (flonum? v) v (t0-sf-call1 site jolt->fl v))))
           (lambda (frame)
             (let ((v (expr-fn frame)))
               (if (flonum? v) v (jolt->fl v))))))
      ((eq? kind t0-kw-long)
       (if (jolt-truthy? (t0-ir-get node t0-kw-return?))
           (if site
               (lambda (frame)
                 (let ((v (expr-fn frame)))
                   (if (fixnum? v) v (t0-sf-call1 site jolt->fx-ret v))))
               (lambda (frame)
                 (let ((v (expr-fn frame)))
                   (if (fixnum? v) v (jolt->fx-ret v)))))
           (if site
               (lambda (frame)
                 (let ((v (expr-fn frame)))
                   (if (fixnum? v) v (t0-sf-call1 site jolt->fx v))))
               (lambda (frame)
                 (let ((v (expr-fn frame)))
                   (if (fixnum? v) v (jolt->fx v)))))))
      (else expr-fn))))

(define (t0-fl-op-proc name)
  (cond
    ((string=? name "flsqrt")      flsqrt)
    ((string=? name "flsin")       flsin)
    ((string=? name "flcos")       flcos)
    ((string=? name "fltan")       fltan)
    ((string=? name "flasin")      flasin)
    ((string=? name "flacos")      flacos)
    ((string=? name "flatan")      flatan)
    ((string=? name "flexp")       flexp)
    ((string=? name "fllog")       fllog)
    ((string=? name "flfloor")     flfloor)
    ((string=? name "flceiling")   flceiling)
    ((string=? name "jolt-fl-pow") (lambda (a b) (jolt-fl-pow a b)))
    ((string=? name "flabs")       flabs)
    (else #f)))

(define (t0-lng-op-proc name)
  (cond
    ((string=? name "jolt-l-abs")          (lambda (a) (jolt-l-abs a)))
    ((string=? name "jolt-l-min")          (lambda (a b) (jolt-l-min a b)))
    ((string=? name "jolt-l-max")          (lambda (a b) (jolt-l-max a b)))
    ((string=? name "jolt-floor-quotient") jolt-floor-quotient)
    ((string=? name "jolt-l-floor-mod")    (lambda (a b) (jolt-l-floor-mod a b)))
    ((string=? name "jolt-pquot")          (lambda (a b) (jolt-pquot a b)))
    ((string=? name "jolt-prem")           (lambda (a b) (jolt-prem a b)))
    (else #f)))

(define (t0-fold-binop binop avec tail-site site)
  (let ((n (vector-length avec)))
    (if (fx=? n 2)
        (t0-apply-proc binop avec tail-site site #f #f)
        (t0-apply-proc
          (lambda args
            (let loop ((xs (cdr args)) (acc (car args)))
              (if (null? xs) acc (loop (cdr xs) (binop acc (car xs))))))
          avec tail-site site #f #f))))

(define (t0-chain-cmp cmp2 avec tail-site site)
  (let ((n (vector-length avec)))
    (if (fx=? n 2)
        (t0-apply-proc cmp2 avec tail-site site #f #f)
        (t0-apply-proc
          (lambda args
            (let loop ((a (car args)) (xs (cdr args)))
              (or (null? xs)
                  (and (cmp2 a (car xs)) (loop (car xs) (cdr xs))))))
          avec tail-site site #f #f))))

;; Mirrors jolt.backend-scheme.calls/emit-numeric for :double, :long, :bigdec.
(define (t0-compile-num-kind-invoke kind nm avec cctx tail-site site)
  (let ((n (vector-length avec)))
    (cond
      ((eq? kind t0-kw-double)
       (if (fx=? n 1)
           (let ((a0 (vector-ref avec 0)))
             (cond
               ((or (string=? nm "inc") (string=? nm "unchecked-inc"))
                (t0-apply-proc (lambda (v) (fl+ v 1.0)) avec tail-site site #f #f))
               ((or (string=? nm "dec") (string=? nm "unchecked-dec"))
                (t0-apply-proc (lambda (v) (fl- v 1.0)) avec tail-site site #f #f))
               ((or (string=? nm "-") (string=? nm "unchecked-negate") (string=? nm "unchecked-subtract"))
                (t0-apply-proc fl- avec tail-site site #f #f))
               ((or (string=? nm "+") (string=? nm "*") (string=? nm "min") (string=? nm "max")
                    (string=? nm "unchecked-add") (string=? nm "unchecked-multiply"))
                a0)
               (else (t0-punt! cctx 'unsupported-op 'num-kind))))
           (cond
             ((or (string=? nm "+") (string=? nm "unchecked-add"))      (t0-fold-binop fl+ avec tail-site site))
             ((or (string=? nm "-") (string=? nm "unchecked-subtract")) (t0-fold-binop fl- avec tail-site site))
             ((or (string=? nm "*") (string=? nm "unchecked-multiply")) (t0-fold-binop fl* avec tail-site site))
             ((string=? nm "/")   (t0-fold-binop fl/ avec tail-site site))
             ((string=? nm "min") (t0-fold-binop flmin avec tail-site site))
             ((string=? nm "max") (t0-fold-binop flmax avec tail-site site))
             ((string=? nm "<")   (t0-chain-cmp fl<? avec tail-site site))
             ((string=? nm ">")   (t0-chain-cmp fl>? avec tail-site site))
             ((string=? nm "<=")  (t0-chain-cmp fl<=? avec tail-site site))
             ((string=? nm ">=")  (t0-chain-cmp fl>=? avec tail-site site))
             ((or (string=? nm "=") (string=? nm "==")) (t0-chain-cmp fl=? avec tail-site site))
             (else (t0-punt! cctx 'unsupported-op 'num-kind)))))
      ((eq? kind t0-kw-long)
       (if (fx=? n 1)
           (let ((a0 (vector-ref avec 0)))
             (cond
               ((string=? nm "inc") (t0-apply-proc (lambda (v) (jolt-l-inc v)) avec tail-site site #f #f))
               ((string=? nm "dec") (t0-apply-proc (lambda (v) (jolt-l-dec v)) avec tail-site site #f #f))
               ((string=? nm "-")   (t0-apply-proc (lambda (v) (jolt-l- v)) avec tail-site site #f #f))
               ((string=? nm "unchecked-inc")    (t0-apply-proc jolt-uncinc avec tail-site site #f #f))
               ((string=? nm "unchecked-dec")    (t0-apply-proc jolt-uncdec avec tail-site site #f #f))
               ((string=? nm "unchecked-negate") (t0-apply-proc jolt-uncneg avec tail-site site #f #f))
               ((string=? nm "unchecked-subtract") (t0-apply-proc (lambda (v) (jolt-uncsub2 0 v)) avec tail-site site #f #f))
               ((string=? nm "unchecked-inc-int")    (t0-apply-proc jolt-uncinci avec tail-site site #f #f))
               ((string=? nm "unchecked-dec-int")    (t0-apply-proc jolt-uncdeci avec tail-site site #f #f))
               ((string=? nm "unchecked-negate-int") (t0-apply-proc jolt-uncnegi avec tail-site site #f #f))
               ((string=? nm "__unchecked-inc-int")    (t0-apply-proc jolt-uncinciw avec tail-site site #f #f))
               ((string=? nm "__unchecked-dec-int")    (t0-apply-proc jolt-uncdeciw avec tail-site site #f #f))
               ((string=? nm "__unchecked-negate-int") (t0-apply-proc jolt-uncnegiw avec tail-site site #f #f))
               ((or (string=? nm "+") (string=? nm "*") (string=? nm "min") (string=? nm "max")
                    (string=? nm "unchecked-add") (string=? nm "unchecked-multiply"))
                a0)
               (else (t0-punt! cctx 'unsupported-op 'num-kind))))
           (cond
             ((string=? nm "+")
              (if (and (fx=? n 2) (not tail-site) (not site))
                  (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                    (lambda (frame) (let ((v0 (a0 frame))) (jolt-l+ v0 (a1 frame)))))
                  (t0-fold-binop (lambda (a b) (jolt-l+ a b)) avec tail-site site)))
             ((string=? nm "-")
              (if (and (fx=? n 2) (not tail-site) (not site))
                  (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                    (lambda (frame) (let ((v0 (a0 frame))) (jolt-l- v0 (a1 frame)))))
                  (t0-fold-binop (lambda (a b) (jolt-l- a b)) avec tail-site site)))
             ((string=? nm "*")
              (if (and (fx=? n 2) (not tail-site) (not site))
                  (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                    (lambda (frame) (let ((v0 (a0 frame))) (jolt-l* v0 (a1 frame)))))
                  (t0-fold-binop (lambda (a b) (jolt-l* a b)) avec tail-site site)))
             ((string=? nm "min")  (t0-fold-binop (lambda (a b) (jolt-l-min a b)) avec tail-site site))
             ((string=? nm "max")  (t0-fold-binop (lambda (a b) (jolt-l-max a b)) avec tail-site site))
             ((string=? nm "quot") (t0-fold-binop (lambda (a b) (jolt-l-quot a b)) avec tail-site site))
             ((string=? nm "rem")  (t0-fold-binop (lambda (a b) (jolt-l-rem a b)) avec tail-site site))
             ((string=? nm "mod")  (t0-fold-binop (lambda (a b) (jolt-l-mod a b)) avec tail-site site))
             ((string=? nm "unchecked-add")      (t0-fold-binop jolt-uncadd2 avec tail-site site))
             ((string=? nm "unchecked-subtract") (t0-fold-binop jolt-uncsub2 avec tail-site site))
             ((string=? nm "unchecked-multiply") (t0-fold-binop jolt-uncmul2 avec tail-site site))
             ((string=? nm "unchecked-add-int")       (t0-fold-binop jolt-uncaddi2 avec tail-site site))
             ((string=? nm "unchecked-subtract-int")  (t0-fold-binop jolt-uncsubi2 avec tail-site site))
             ((string=? nm "unchecked-multiply-int")  (t0-fold-binop jolt-uncmuli2 avec tail-site site))
             ((string=? nm "unchecked-divide-int")    (t0-fold-binop jolt-uncdivi2 avec tail-site site))
             ((string=? nm "unchecked-remainder-int") (t0-fold-binop jolt-uncremi2 avec tail-site site))
             ((string=? nm "__unchecked-add-int")       (t0-fold-binop jolt-uncaddi2w avec tail-site site))
             ((string=? nm "__unchecked-subtract-int")  (t0-fold-binop jolt-uncsubi2w avec tail-site site))
             ((string=? nm "__unchecked-multiply-int")  (t0-fold-binop jolt-uncmuli2w avec tail-site site))
             ((string=? nm "__unchecked-divide-int")    (t0-fold-binop jolt-uncdivi2w avec tail-site site))
             ((string=? nm "__unchecked-remainder-int") (t0-fold-binop jolt-uncremi2w avec tail-site site))
             ((string=? nm "<")   (t0-chain-cmp (lambda (a b) (jolt-l< a b)) avec tail-site site))
             ((string=? nm ">")   (t0-chain-cmp (lambda (a b) (jolt-l> a b)) avec tail-site site))
             ((string=? nm "<=")  (t0-chain-cmp (lambda (a b) (jolt-l<= a b)) avec tail-site site))
             ((string=? nm ">=")  (t0-chain-cmp (lambda (a b) (jolt-l>= a b)) avec tail-site site))
             ((or (string=? nm "=") (string=? nm "==")) (t0-chain-cmp (lambda (a b) (jolt-l= a b)) avec tail-site site))
             (else (t0-punt! cctx 'unsupported-op 'num-kind)))))
      ((eq? kind t0-kw-bigdec)
       (if (fx=? n 1)
           (let ((a0 (vector-ref avec 0)))
             (cond
               ((string=? nm "zero?") (t0-apply-proc jbd-zero? avec tail-site site #f #f))
               ((string=? nm "pos?")  (t0-apply-proc jbd-pos? avec tail-site site #f #f))
               ((string=? nm "neg?")  (t0-apply-proc jbd-neg? avec tail-site site #f #f))
               ((string=? nm "-")     (t0-apply-proc jbd-sub avec tail-site site #f #f))
               ((string=? nm "/")     (t0-apply-proc jbd-div avec tail-site site #f #f))
               ((or (string=? nm "+") (string=? nm "*") (string=? nm "min") (string=? nm "max"))
                a0)
               (else (t0-punt! cctx 'unsupported-op 'num-kind))))
           (cond
             ((string=? nm "+")    (t0-fold-binop jbd-add avec tail-site site))
             ((string=? nm "-")    (t0-fold-binop jbd-sub avec tail-site site))
             ((string=? nm "*")    (t0-fold-binop jbd-mul avec tail-site site))
             ((string=? nm "/")    (t0-fold-binop jbd-div avec tail-site site))
             ((string=? nm "min")  (t0-fold-binop jbd-min avec tail-site site))
             ((string=? nm "max")  (t0-fold-binop jbd-max avec tail-site site))
             ((string=? nm "quot") (t0-fold-binop jbd-quot avec tail-site site))
             ((string=? nm "rem")  (t0-fold-binop jbd-rem avec tail-site site))
             ((string=? nm "<")    (t0-chain-cmp jbd-lt? avec tail-site site))
             ((string=? nm ">")    (t0-chain-cmp jbd-gt? avec tail-site site))
             ((string=? nm "<=")   (t0-chain-cmp jbd-le? avec tail-site site))
             ((string=? nm ">=")   (t0-chain-cmp jbd-ge? avec tail-site site))
             (else (t0-punt! cctx 'unsupported-op 'num-kind)))))
      (else (t0-punt! cctx 'unsupported-op 'num-kind)))))

(define (t0-compile-div-prim dp avec tail-site site)
  (let ((n (vector-length avec)))
    (if (fx=? n 2)
        (t0-apply-proc (if (jolt-truthy? (pvec-nth-d dp 0 #f)) jolt-div2-prim jolt-div2)
                       avec tail-site site #f #f)
        (let* ((nsteps (fx- n 1))
               (flags (make-vector nsteps #f)))
          (let loop ((i 0))
            (when (fx<? i nsteps)
              (vector-set! flags i (jolt-truthy? (pvec-nth-d dp i #f)))
              (loop (fx+ i 1))))
          (t0-apply-proc
            (lambda args
              (let loop ((i 0) (acc (car args)) (xs (cdr args)))
                (if (fx<? i nsteps)
                    (loop (fx+ i 1)
                          (if (vector-ref flags i)
                              (jolt-div2-prim acc (car xs))
                              (jolt-div2 acc (car xs)))
                          (cdr xs))
                    acc)))
            avec tail-site site #f #f)))))

;; --- single-pass IR-to-closure compiler -------------------------------------
;; The var a reference names. A deferred body is compiled after its namespace
;; may have been removed or the var unmapped (remove-ns, ns-unmap); a fn the
;; eager compile built kept the vars it resolved when it was loaded, so the
;; deferred one resolves against the same: the cells its site pinned at load
;; (t0-pin-var-cells) answer first.
(define t0-pinned-cells (make-thread-parameter #f))
(define (t0-var-cell ns nm)
  (or (t0-pinned-ref ns nm) (var-cell-lookup ns nm)))
(define (t0-pinned-ref ns nm)
  (let ((pv (t0-pinned-cells)))
    (cond ((not pv) #f)
          ((vector? pv)
           (let loop ((i 0))
             (and (fx<? i (vector-length pv))
                  (let ((c (vector-ref pv i)))
                    (if (and (string=? (var-cell-name c) nm) (string=? (var-cell-ns c) ns))
                        c
                        (loop (fx+ i 1)))))))
          (else (hashtable-ref pv (string-append ns "/" nm) #f)))))
;; What a site's pinned cells are looked up in while it compiles: the vector
;; itself when short, a table keyed as var-table is past that.
(define (t0-pinned-lookup pv)
  (if (and pv (fx>? (vector-length pv) 8))
      (let ((t (make-hashtable string-hash string=?)))
        (vector-for-each
          (lambda (c) (hashtable-set! t (string-append (var-cell-ns c) "/" (var-cell-name c)) c))
          pv)
        t)
      pv))
;; The cells of every var a fn body names that exists now, or #f for none.
(define t0-reduce-ir-children-fn (var-deref "jolt.ir" "reduce-ir-children"))
(define (t0-pin-var-cells fn-node)
  (let ((seen (make-eq-hashtable)) (acc '()))
    (let walk ((nd fn-node))
      (let ((op (t0-ir-get nd t0-kw-op)))
        (when (or (eq? op t0-kw-var) (eq? op t0-kw-the-var))
          (let ((ns (t0-ir-get nd t0-kw-ns)) (nm (t0-ir-get nd t0-kw-name)))
            (when (and (string? ns) (string? nm))
              (let ((c (var-cell-lookup ns nm)))
                (when (and c (not (hashtable-contains? seen c)))
                  (hashtable-set! seen c #t)
                  (set! acc (cons c acc))))))))
      (t0-reduce-ir-children-fn (lambda (a ch) (walk ch) a) #f nd))
    (and (pair? acc) (list->vector acc))))

(define (t0-compile-var node)
  (let* ((ns (t0-ir-get node t0-kw-ns))
         (nm (t0-ir-get node t0-kw-name))
         (core-p (and (string? ns) (string=? ns "clojure.core")
                      (string? nm) (hashtable-ref t0-core-value-tbl nm #f))))
    (if core-p
        (lambda (frame) core-p)
        (let ((cell (t0-var-cell ns nm)))
          (if cell
              (lambda (frame) (var-cell-deref cell))
              ;; Late-bound / not-yet-interned var: resolve lazily on first eval so a
              ;; punted form never mutates var-table.
              (let ((c #f))
                (lambda (frame)
                  (unless c (set! c (jolt-var ns nm)))
                  (var-cell-deref c))))))))

(define (t0-compile-the-var node)
  (let* ((ns (t0-ir-get node t0-kw-ns))
         (nm (t0-ir-get node t0-kw-name))
         (cell (t0-var-cell ns nm)))
    (if cell
        (lambda (frame) cell)
        (let ((c #f))
          (lambda (frame)
            (unless c (set! c (jolt-var ns nm)))
            c)))))

(define (t0-compile-the-ns node)
  (let ((nm (t0-ir-get node t0-kw-name)))
    (lambda (frame) (intern-ns! nm))))

;; --- backward liveness & last-use slot clearing -----------------------------
;; Single-pass bitmask backward liveness over an arity or top-level form body.
;; Slot indices double as bit positions (fixnums for <=60 slots, exact bignums
;; seamlessly above), so shadowing bindings at distinct slots never collide.
;; Records:
;;   - :local node -> #t when its slot is dead after this read
;;   - :fn node    -> dead-mask (> 0) of captured slots dying right after capture
;;   - :if node    -> (cons then-dead else-dead) of frame slots dead on branch entry
;;   - :let node   -> unused-mask (> 0) of binding slots never read after init
;; For single-arity non-self-recurring ^:once fns, once-mask marks capture slots
;; 0..nc-1 whose once-box (caps vector stored in frame[once-slot]) is cleared to
;; #!bwp alongside frame[slot] at :local and nested :fn last-use points — never
;; on :if branch entry or :recur, preserving rerun-after-throw semantics.
(define (t0-linfo-set! li key val)
  (let ((t (t0-linfo-tbl li)))
    (unless t
      (set! t (make-eq-hashtable))
      (t0-linfo-tbl-set! li t))
    (hashtable-set! t key val)))

(define (t0-linfo-ref li key)
  (and li
       (let ((t (t0-linfo-tbl li)))
         (and t (hashtable-ref t key #f)))))

(define (t0-slot-range-mask base n)
  (if (fx<=? n 0)
      0
      (bitwise-arithmetic-shift-left (- (bitwise-arithmetic-shift-left 1 n) 1) base)))

(define (t0-mask->slots mask)
  (let loop ((m mask) (acc '()))
    (if (zero? m)
        (reverse acc)
        (let ((b (bitwise-first-bit-set m)))
          (loop (bitwise-xor m (bitwise-arithmetic-shift-left 1 b))
                (cons b acc))))))

(define (t0-env-slot env nm)
  (let ((e (t0-env-lookup env nm)))
    (and e (if (pair? e) (car e) e))))

(define (t0-clear-range! frame from to)
  (let loop ((i from))
    (when (fx<? i to)
      (vector-set! frame i #!bwp)
      (loop (fx+ i 1)))))

(define (t0-wrap-clear-before mask body-fn)
  (if (zero? mask)
      body-fn
      (let ((slots (t0-mask->slots mask)))
        (case (length slots)
          ((1) (let ((s0 (car slots)))
                 (lambda (frame)
                   (vector-set! frame s0 #!bwp)
                   (body-fn frame))))
          ((2) (let ((s0 (car slots)) (s1 (cadr slots)))
                 (lambda (frame)
                   (vector-set! frame s0 #!bwp)
                   (vector-set! frame s1 #!bwp)
                   (body-fn frame))))
          ((3) (let ((s0 (car slots)) (s1 (cadr slots)) (s2 (caddr slots)))
                 (lambda (frame)
                   (vector-set! frame s0 #!bwp)
                   (vector-set! frame s1 #!bwp)
                   (vector-set! frame s2 #!bwp)
                   (body-fn frame))))
          (else
           (let ((svec (list->vector slots))
                 (n (length slots)))
             (lambda (frame)
               (let loop ((i 0))
                 (when (fx<? i n)
                   (vector-set! frame (vector-ref svec i) #!bwp)
                   (loop (fx+ i 1))))
               (body-fn frame))))))))

(define (t0-wrap-clear-after dead-mask once-mask once-slot fn)
  (if (zero? dead-mask)
      fn
      (let* ((f-slots (t0-mask->slots dead-mask))
             (o-mask (if once-slot (bitwise-and dead-mask once-mask) 0))
             (o-slots (if (zero? o-mask) '() (t0-mask->slots o-mask))))
        (if (null? o-slots)
            (case (length f-slots)
              ((1) (let ((s0 (car f-slots)))
                     (lambda (frame)
                       (let ((r (fn frame)))
                         (vector-set! frame s0 #!bwp)
                         r))))
              ((2) (let ((s0 (car f-slots)) (s1 (cadr f-slots)))
                     (lambda (frame)
                       (let ((r (fn frame)))
                         (vector-set! frame s0 #!bwp)
                         (vector-set! frame s1 #!bwp)
                         r))))
              (else
               (let ((svec (list->vector f-slots))
                     (n (length f-slots)))
                 (lambda (frame)
                   (let ((r (fn frame)))
                     (let loop ((i 0))
                       (when (fx<? i n)
                         (vector-set! frame (vector-ref svec i) #!bwp)
                         (loop (fx+ i 1))))
                     r)))))
            (if (and (fx=? (length f-slots) 1) (fx=? (length o-slots) 1)
                     (fx=? (car f-slots) (car o-slots)))
                (let ((s0 (car f-slots)))
                  (lambda (frame)
                    (let ((r (fn frame)))
                      (vector-set! (vector-ref frame once-slot) s0 #!bwp)
                      (vector-set! frame s0 #!bwp)
                      r)))
                (let ((fvec (list->vector f-slots))
                      (nf (length f-slots))
                      (ovec (list->vector o-slots))
                      (no (length o-slots)))
                  (lambda (frame)
                    (let ((r (fn frame))
                          (ob (vector-ref frame once-slot)))
                      (let loop ((i 0))
                        (when (fx<? i no)
                          (vector-set! ob (vector-ref ovec i) #!bwp)
                          (loop (fx+ i 1))))
                      (let loop ((i 0))
                        (when (fx<? i nf)
                          (vector-set! frame (vector-ref fvec i) #!bwp)
                          (loop (fx+ i 1))))
                      r))))))))

(define (t0-self-recur? node)
  (and (pmap? node)
       (let ((op (t0-ir-get node t0-kw-op)))
         (cond
           ((eq? op t0-kw-recur) #t)
           ((or (eq? op t0-kw-loop) (eq? op t0-kw-fn) (eq? op t0-kw-load-time-value)) #f)
           ((eq? op t0-kw-if)
            (or (t0-self-recur? (t0-ir-get node t0-kw-then))
                (t0-self-recur? (t0-ir-get node t0-kw-else))))
           ((eq? op t0-kw-do)
            (t0-self-recur? (t0-ir-get node t0-kw-ret)))
           ((eq? op t0-kw-let)
            (t0-self-recur? (t0-ir-get node t0-kw-body)))
           ((eq? op t0-kw-try)
            (and (jolt-nil? (t0-ir-get node t0-kw-catch-sym))
                 (jolt-nil? (t0-ir-get node t0-kw-finally))
                 (t0-self-recur? (t0-ir-get node t0-kw-body))))
           (else #f)))))

(define (t0-outer-slot-uses node env limit-slot)
  (define (walk-vec v e acc)
    (if (pvec? v)
        (let ((n (pvec-count v)))
          (let loop ((i 0) (a acc))
            (if (fx<? i n)
                (loop (fx+ i 1) (walk (pvec-nth-d v i jolt-nil) e a))
                a)))
        acc))
  (define (walk nd e acc)
    (if (not (pmap? nd))
        acc
        (let ((op (t0-ir-get nd t0-kw-op)))
          (cond
            ((eq? op t0-kw-local)
             (let ((s (t0-env-slot e (t0-ir-get nd t0-kw-name))))
               (if (and s (fx<? s limit-slot))
                   (bitwise-ior acc (bitwise-arithmetic-shift-left 1 s))
                   acc)))
            ((or (eq? op t0-kw-const) (eq? op t0-kw-var))
             acc)
            ((eq? op t0-kw-invoke)
             (walk-vec (t0-ir-get nd t0-kw-args) e
                       (walk (t0-ir-get nd t0-kw-fn) e acc)))
            ((or (eq? op t0-kw-let) (eq? op t0-kw-loop))
             (let* ((bs (t0-ir-get nd t0-kw-bindings))
                    (n (if (pvec? bs) (pvec-count bs) 0))
                    (lr? (and (eq? op t0-kw-let)
                              (jolt-truthy? (t0-ir-get nd t0-kw-letrec)))))
               (if lr?
                   (let* ((e* (let loop ((i 0) (ee e))
                                (if (fx<? i n)
                                    (let ((b (pvec-nth-d bs i jolt-nil)))
                                      (loop (fx+ i 1) (cons (cons (pvec-nth-d b 0 jolt-nil) limit-slot) ee)))
                                    ee)))
                          (a1 (let loop ((i 0) (a acc))
                                (if (fx<? i n)
                                    (let ((b (pvec-nth-d bs i jolt-nil)))
                                      (loop (fx+ i 1) (walk (pvec-nth-d b 1 jolt-nil) e* a)))
                                    a))))
                     (walk (t0-ir-get nd t0-kw-body) e* a1))
                   (let loop ((i 0) (ee e) (a acc))
                     (if (fx<? i n)
                         (let* ((b (pvec-nth-d bs i jolt-nil))
                                (a1 (walk (pvec-nth-d b 1 jolt-nil) ee a)))
                           (loop (fx+ i 1) (cons (cons (pvec-nth-d b 0 jolt-nil) limit-slot) ee) a1))
                         (walk (t0-ir-get nd t0-kw-body) ee a))))))
            ((eq? op t0-kw-if)
             (let* ((a1 (walk (t0-ir-get nd t0-kw-test) e acc))
                    (a2 (walk (t0-ir-get nd t0-kw-then) e a1))
                    (el (t0-ir-get nd t0-kw-else)))
               (if (jolt-nil? el) a2 (walk el e a2))))
            ((eq? op t0-kw-do)
             (walk (t0-ir-get nd t0-kw-ret) e
                   (walk-vec (t0-ir-get nd t0-kw-statements) e acc)))
            ((eq? op t0-kw-fn)
             (let ((fns (t0-ir-get nd t0-kw-free-names)))
               (if (pvec? fns)
                   (let ((n (pvec-count fns)))
                     (let loop ((i 0) (a acc))
                       (if (fx<? i n)
                           (let ((s (t0-env-slot e (pvec-nth-d fns i jolt-nil))))
                             (loop (fx+ i 1)
                                   (if (and s (fx<? s limit-slot))
                                       (bitwise-ior a (bitwise-arithmetic-shift-left 1 s))
                                       a)))
                           a)))
                   acc)))
            ((eq? op t0-kw-recur)
             (walk-vec (t0-ir-get nd t0-kw-args) e acc))
            ((or (eq? op t0-kw-vector) (eq? op t0-kw-set))
             (walk-vec (t0-ir-get nd t0-kw-items) e acc))
            ((eq? op t0-kw-map)
             (let ((ps (t0-ir-get nd t0-kw-pairs)))
               (if (pvec? ps)
                   (let ((n (pvec-count ps)))
                     (let loop ((i 0) (a acc))
                       (if (fx<? i n)
                           (let* ((pr (pvec-nth-d ps i jolt-nil))
                                  (a1 (walk (pvec-nth-d pr 0 jolt-nil) e a)))
                             (loop (fx+ i 1) (walk (pvec-nth-d pr 1 jolt-nil) e a1)))
                           a)))
                   acc)))
            ((or (eq? op t0-kw-the-var) (eq? op t0-kw-the-ns) (eq? op t0-kw-quote)
                 (eq? op t0-kw-regex) (eq? op t0-kw-inst) (eq? op t0-kw-uuid)
                 (eq? op t0-kw-bigdec) (eq? op t0-kw-host-static) (eq? op t0-kw-load-time-value))
             acc)
            ((eq? op t0-kw-def)
             (let* ((me (t0-ir-get nd t0-kw-meta-expr))
                    (a1 (if (jolt-nil? me) acc (walk me e acc))))
               (if (jolt-truthy? (t0-ir-get nd t0-kw-no-init))
                   a1
                   (walk (t0-ir-get nd t0-kw-init) e a1))))
            ((eq? op t0-kw-defmacro)
             (let* ((me (t0-ir-get nd t0-kw-meta-expr))
                    (a1 (if (jolt-nil? me) acc (walk me e acc))))
               (walk (t0-ir-get nd t0-kw-fn) e a1)))
            ((or (eq? op t0-kw-throw) (eq? op t0-kw-coerce))
             (walk (t0-ir-get nd t0-kw-expr) e acc))
            ((eq? op t0-kw-try)
             (let* ((a1 (walk (t0-ir-get nd t0-kw-body) e acc))
                    (cs (t0-ir-get nd t0-kw-catch-sym))
                    (a2 (if (string? cs)
                            (let* ((rs (t0-ir-get nd t0-kw-catch-raw-sym))
                                   (e1 (cons (cons cs limit-slot) e))
                                   (e2 (if (string? rs) (cons (cons rs limit-slot) e1) e1)))
                              (walk (t0-ir-get nd t0-kw-catch-body) e2 a1))
                            a1))
                    (fin (t0-ir-get nd t0-kw-finally)))
               (if (jolt-nil? fin) a2 (walk fin e a2))))
            ((eq? op t0-kw-host-call)
             (walk-vec (t0-ir-get nd t0-kw-args) e
                       (walk (t0-ir-get nd t0-kw-target) e acc)))
            ((eq? op t0-kw-host-new)
             (walk-vec (t0-ir-get nd t0-kw-args) e acc))
            ((eq? op t0-kw-set-field)
             (walk (t0-ir-get nd t0-kw-val) e
                   (walk (t0-ir-get nd t0-kw-obj) e acc)))
            ((eq? op t0-kw-set-var)
             (walk (t0-ir-get nd t0-kw-val) e
                   (walk (t0-ir-get nd t0-kw-the-var) e acc)))
            (else acc)))))
  (walk node env 0))

(define (t0-analyze-liveness node env next-slot live0 li)
  (define (walk-vec-rev v e ns live)
    (if (pvec? v)
        (let loop ((i (fx- (pvec-count v) 1)) (l live))
          (if (fx>=? i 0)
              (loop (fx- i 1) (walk (pvec-nth-d v i jolt-nil) e ns l))
              l))
        live))
  (define (walk nd e ns live)
    (if (not (pmap? nd))
        live
        (let ((op (t0-ir-get nd t0-kw-op)))
          (cond
            ((eq? op t0-kw-local)
             (let ((s (t0-env-slot e (t0-ir-get nd t0-kw-name))))
               (if s
                   (let ((bit (bitwise-arithmetic-shift-left 1 s)))
                     (when (zero? (bitwise-and live bit))
                       (t0-linfo-set! li nd #t))
                     (bitwise-ior live bit))
                   live)))
            ((or (eq? op t0-kw-const) (eq? op t0-kw-var))
             live)
            ((eq? op t0-kw-invoke)
             (let ((l1 (walk-vec-rev (t0-ir-get nd t0-kw-args) e ns live)))
               (walk (t0-ir-get nd t0-kw-fn) e ns l1)))
            ((or (eq? op t0-kw-let) (eq? op t0-kw-loop))
             (let* ((is-loop? (eq? op t0-kw-loop))
                    (bs (t0-ir-get nd t0-kw-bindings))
                    (n (if (pvec? bs) (pvec-count bs) 0)))
               (if (fxzero? n)
                   (let* ((body-nd (t0-ir-get nd t0-kw-body))
                          (body-live (if is-loop?
                                         (bitwise-ior live (t0-outer-slot-uses body-nd e ns))
                                         live)))
                     (walk body-nd e ns body-live))
                   (let* ((lr? (and (not is-loop?)
                                    (jolt-truthy? (t0-ir-get nd t0-kw-letrec))))
                          (base ns)
                          (end-slot (fx+ base n)))
                     (if lr?
                         (let* ((e* (let loop ((i 0) (ee e))
                                      (if (fx<? i n)
                                          (let ((nm (pvec-nth-d (pvec-nth-d bs i jolt-nil) 0 jolt-nil)))
                                            (loop (fx+ i 1) (cons (cons nm (fx+ base i)) ee)))
                                          ee)))
                                (lb (walk (t0-ir-get nd t0-kw-body) e* end-slot live))
                                (lr-mask (t0-slot-range-mask base n))
                                (l-inits (let loop ((i (fx- n 1)) (l (bitwise-ior lb lr-mask)))
                                           (if (fx>=? i 0)
                                               (let ((init-nd (pvec-nth-d (pvec-nth-d bs i jolt-nil) 1 jolt-nil)))
                                                 (loop (fx- i 1) (walk init-nd e* end-slot l)))
                                               l))))
                           (bitwise-and l-inits (bitwise-not lr-mask)))
                         (let ((envs (make-vector (fx+ n 1))))
                           (vector-set! envs 0 e)
                           (let loop ((i 0) (ee e))
                             (when (fx<? i n)
                               (let* ((nm (pvec-nth-d (pvec-nth-d bs i jolt-nil) 0 jolt-nil))
                                      (e2 (cons (cons nm (fx+ base i)) ee)))
                                 (vector-set! envs (fx+ i 1) e2)
                                 (loop (fx+ i 1) e2))))
                           (let* ((e* (vector-ref envs n))
                                  (body-nd (t0-ir-get nd t0-kw-body))
                                  (body-live (if is-loop?
                                                 (bitwise-ior live (t0-outer-slot-uses body-nd e* base))
                                                 live))
                                  (lb (walk body-nd e* end-slot body-live))
                                  (unused 0))
                             (let loop ((i (fx- n 1)) (l lb))
                               (if (fx>=? i 0)
                                   (let* ((slot (fx+ base i))
                                          (bit (bitwise-arithmetic-shift-left 1 slot))
                                          (init-nd (pvec-nth-d (pvec-nth-d bs i jolt-nil) 1 jolt-nil)))
                                     ;; a loop binding too: recur's own args are
                                     ;; walked in the body, so one not live at
                                     ;; the body's entry is never read before a
                                     ;; recur overwrites it
                                     (when (zero? (bitwise-and l bit))
                                       (set! unused (bitwise-ior unused bit)))
                                     (loop (fx- i 1)
                                           (walk init-nd (vector-ref envs i) slot
                                                 (bitwise-and l (bitwise-not bit)))))
                                   (begin
                                     (unless (zero? unused)
                                       (t0-linfo-set! li nd unused))
                                     l))))))))))
            ((eq? op t0-kw-if)
             (let* ((then-nd (t0-ir-get nd t0-kw-then))
                    (else-nd (t0-ir-get nd t0-kw-else))
                    (lt (walk then-nd e ns live))
                    (le (if (jolt-nil? else-nd) live (walk else-nd e ns live)))
                    (then-dead (bitwise-and le (bitwise-not lt)))
                    (else-dead (bitwise-and lt (bitwise-not le))))
               (when (or (not (zero? then-dead)) (not (zero? else-dead)))
                 (t0-linfo-set! li nd (cons then-dead else-dead)))
               (walk (t0-ir-get nd t0-kw-test) e ns (bitwise-ior lt le))))
            ((eq? op t0-kw-fn)
             (let ((fns (t0-ir-get nd t0-kw-free-names)))
               (if (pvec? fns)
                   (let* ((n (pvec-count fns))
                          (used (let loop ((i 0) (u 0))
                                  (if (fx<? i n)
                                      (let ((s (t0-env-slot e (pvec-nth-d fns i jolt-nil))))
                                        (loop (fx+ i 1)
                                              (if s (bitwise-ior u (bitwise-arithmetic-shift-left 1 s)) u)))
                                      u)))
                          (dead (bitwise-and used (bitwise-not live))))
                     (unless (zero? dead)
                       (t0-linfo-set! li nd dead))
                     (bitwise-ior live used))
                   live)))
            ((eq? op t0-kw-do)
             (let ((l1 (walk (t0-ir-get nd t0-kw-ret) e ns live)))
               (walk-vec-rev (t0-ir-get nd t0-kw-statements) e ns l1)))
            ((or (eq? op t0-kw-vector) (eq? op t0-kw-set))
             (walk-vec-rev (t0-ir-get nd t0-kw-items) e ns live))
            ((eq? op t0-kw-map)
             (let ((ps (t0-ir-get nd t0-kw-pairs)))
               (if (pvec? ps)
                   (let loop ((i (fx- (pvec-count ps) 1)) (l live))
                     (if (fx>=? i 0)
                         (let* ((pr (pvec-nth-d ps i jolt-nil))
                                (l1 (walk (pvec-nth-d pr 1 jolt-nil) e ns l)))
                           (loop (fx- i 1) (walk (pvec-nth-d pr 0 jolt-nil) e ns l1)))
                         l))
                   live)))
            ((or (eq? op t0-kw-the-var) (eq? op t0-kw-the-ns) (eq? op t0-kw-quote)
                 (eq? op t0-kw-regex) (eq? op t0-kw-inst) (eq? op t0-kw-uuid)
                 (eq? op t0-kw-bigdec) (eq? op t0-kw-host-static) (eq? op t0-kw-load-time-value))
             live)
            ((eq? op t0-kw-recur)
             (walk-vec-rev (t0-ir-get nd t0-kw-args) e ns live))
            ((eq? op t0-kw-def)
             (let* ((l1 (if (jolt-truthy? (t0-ir-get nd t0-kw-no-init))
                            live
                            (walk (t0-ir-get nd t0-kw-init) e ns live)))
                    (me (t0-ir-get nd t0-kw-meta-expr)))
               (if (jolt-nil? me) l1 (walk me e ns l1))))
            ((eq? op t0-kw-defmacro)
             (let* ((l1 (walk (t0-ir-get nd t0-kw-fn) e ns live))
                    (me (t0-ir-get nd t0-kw-meta-expr)))
               (if (jolt-nil? me) l1 (walk me e ns l1))))
            ((or (eq? op t0-kw-throw) (eq? op t0-kw-coerce))
             (walk (t0-ir-get nd t0-kw-expr) e ns live))
            ((eq? op t0-kw-try)
             (let* ((fin-nd (t0-ir-get nd t0-kw-finally))
                    (has-fin? (not (jolt-nil? fin-nd)))
                    (lf (if has-fin? (walk fin-nd e ns live) live))
                    (cs (t0-ir-get nd t0-kw-catch-sym))
                    (has-catch? (string? cs))
                    (lc (if has-catch?
                            (let* ((rs (t0-ir-get nd t0-kw-catch-raw-sym))
                                   (has-raw? (string? rs))
                                   (catch-slot ns)
                                   (raw-slot (and has-raw? (fx+ ns 1)))
                                   (catch-end (if has-raw? (fx+ ns 2) (fx+ ns 1)))
                                   (e1 (cons (cons cs catch-slot) e))
                                   (e2 (if has-raw? (cons (cons rs raw-slot) e1) e1))
                                   (l0 (walk (t0-ir-get nd t0-kw-catch-body) e2 catch-end lf))
                                   (cmask (t0-slot-range-mask ns (if has-raw? 2 1))))
                              (bitwise-and l0 (bitwise-not cmask)))
                            lf)))
               (walk (t0-ir-get nd t0-kw-body) e ns (bitwise-ior lf lc))))
            ((eq? op t0-kw-host-call)
             (let ((l1 (walk-vec-rev (t0-ir-get nd t0-kw-args) e ns live)))
               (walk (t0-ir-get nd t0-kw-target) e ns l1)))
            ((eq? op t0-kw-host-new)
             (walk-vec-rev (t0-ir-get nd t0-kw-args) e ns live))
            ((eq? op t0-kw-set-field)
             (let ((l1 (walk (t0-ir-get nd t0-kw-val) e ns live)))
               (walk (t0-ir-get nd t0-kw-obj) e ns l1)))
            ((eq? op t0-kw-set-var)
             (let ((l1 (walk (t0-ir-get nd t0-kw-val) e ns live)))
               (walk (t0-ir-get nd t0-kw-the-var) e ns l1)))
            (else live)))))
  (walk node env next-slot live0))

(define (t0-compile-if node cctx env next-slot max-box recur-target tail?)
  (let* ((test-fn (t0-compile-node (t0-ir-get node t0-kw-test) cctx env next-slot max-box #f #f))
         (raw-then (t0-compile-node (t0-ir-get node t0-kw-then) cctx env next-slot max-box recur-target tail?))
         (else-nd (t0-ir-get node t0-kw-else))
         (t0-raw-else (if (jolt-nil? else-nd)
                          (lambda (frame) jolt-nil)
                          (t0-compile-node else-nd cctx env next-slot max-box recur-target tail?)))
         (br (t0-linfo-ref (t0-cctx-linfo cctx) node))
         (then-fn (if br (t0-wrap-clear-before (car br) raw-then) raw-then))
         (else-fn (if (and br (not (and tail? (jolt-nil? else-nd))))
                      (t0-wrap-clear-before (cdr br) t0-raw-else)
                      t0-raw-else)))
    (lambda (frame)
      (if (jolt-truthy? (test-fn frame))
          (then-fn frame)
          (else-fn frame)))))

(define (t0-compile-do node cctx env next-slot max-box recur-target tail?)
  (let* ((stmts (t0-ir-get node t0-kw-statements))
         (n (if (pvec? stmts) (pvec-count stmts) 0))
         (svec (make-vector n)))
    (let loop ((i 0))
      (when (fx<? i n)
        (vector-set! svec i
                     (t0-compile-node (pvec-nth-d stmts i jolt-nil) cctx env next-slot max-box #f #f))
        (loop (fx+ i 1))))
    (let ((ret-fn (t0-compile-node (t0-ir-get node t0-kw-ret) cctx env next-slot max-box recur-target tail?)))
      (case n
        ((0) ret-fn)
        ((1) (let ((s0 (vector-ref svec 0)))
               (lambda (frame) (s0 frame) (ret-fn frame))))
        ((2) (let ((s0 (vector-ref svec 0)) (s1 (vector-ref svec 1)))
               (lambda (frame) (s0 frame) (s1 frame) (ret-fn frame))))
        ((3) (let ((s0 (vector-ref svec 0)) (s1 (vector-ref svec 1)) (s2 (vector-ref svec 2)))
               (lambda (frame) (s0 frame) (s1 frame) (s2 frame) (ret-fn frame))))
        (else
         (lambda (frame)
           (let t0-loop ((i 0))
             (if (fx<? i n)
                 (begin ((vector-ref svec i) frame) (t0-loop (fx+ i 1)))
                 (ret-fn frame)))))))))

;; Compile sequential `[name init]` bindings starting at `base = next-slot`.
;; Returns `(values init-vec env* end-slot)`. Each init `i` finishes before
;; `frame[base + i]` is written, so `base .. base + n - 1` stay contiguous even
;; when an init contains nested `let`/`loop` forms.
(define (t0-compile-bindings binds cctx env next-slot max-box)
  (let* ((n (if (pvec? binds) (pvec-count binds) 0))
         (inits (make-vector n)))
    (let loop ((i 0) (e env) (slot next-slot))
      (if (fx<? i n)
          (let* ((b (pvec-nth-d binds i jolt-nil))
                 (nm (pvec-nth-d b 0 jolt-nil))
                 (init-nd (pvec-nth-d b 1 jolt-nil))
                 (init-fn (t0-compile-node init-nd cctx e slot max-box #f #f)))
            (vector-set! inits i init-fn)
            (t0-bump-max! max-box (fx+ slot 1))
            (loop (fx+ i 1) (cons (cons nm slot) e) (fx+ slot 1)))
          (values inits e slot)))))

(define (t0-wrap-bindings base inits body-fn unused-mask)
  (let ((n (vector-length inits)))
    (cond
      ((fxzero? n) body-fn)
      ((not (zero? unused-mask))
       (let ((keep (make-vector n #t)))
         (let loop ((i 0))
           (when (fx<? i n)
             (when (bitwise-bit-set? unused-mask (fx+ base i))
               (vector-set! keep i #f))
             (loop (fx+ i 1))))
         (if (fx=? n 1)
             (let ((i0 (vector-ref inits 0)))
               (if (vector-ref keep 0)
                   (lambda (frame) (vector-set! frame base (i0 frame)) (body-fn frame))
                   (lambda (frame) (i0 frame) (body-fn frame))))
             (lambda (frame)
               (let t0-loop ((i 0))
                 (if (fx<? i n)
                     (let ((v ((vector-ref inits i) frame)))
                       (when (vector-ref keep i)
                         (vector-set! frame (fx+ base i) v))
                       (t0-loop (fx+ i 1)))
                     (body-fn frame)))))))
      (else
       (case n
         ((1) (let ((i0 (vector-ref inits 0)))
                (lambda (frame)
                  (vector-set! frame base (i0 frame))
                  (body-fn frame))))
         ((2) (let ((i0 (vector-ref inits 0)) (i1 (vector-ref inits 1))
                    (s1 (fx+ base 1)))
                (lambda (frame)
                  (vector-set! frame base (i0 frame))
                  (vector-set! frame s1 (i1 frame))
                  (body-fn frame))))
         ((3) (let ((i0 (vector-ref inits 0)) (i1 (vector-ref inits 1))
                    (i2 (vector-ref inits 2))
                    (s1 (fx+ base 1)) (s2 (fx+ base 2)))
                (lambda (frame)
                  (vector-set! frame base (i0 frame))
                  (vector-set! frame s1 (i1 frame))
                  (vector-set! frame s2 (i2 frame))
                  (body-fn frame))))
         ((4) (let ((i0 (vector-ref inits 0)) (i1 (vector-ref inits 1))
                    (i2 (vector-ref inits 2)) (i3 (vector-ref inits 3))
                    (s1 (fx+ base 1)) (s2 (fx+ base 2)) (s3 (fx+ base 3)))
                (lambda (frame)
                  (vector-set! frame base (i0 frame))
                  (vector-set! frame s1 (i1 frame))
                  (vector-set! frame s2 (i2 frame))
                  (vector-set! frame s3 (i3 frame))
                  (body-fn frame))))
         (else
          (lambda (frame)
            (let t0-loop ((i 0))
              (if (fx<? i n)
                  (begin
                    (vector-set! frame (fx+ base i) ((vector-ref inits i) frame))
                    (t0-loop (fx+ i 1)))
                  (body-fn frame))))))))))

;; Compile `:letrec` (`letfn*`): allocate one mutable box per binding up front
;; so mutually recursive closures capture the shared box references while
;; non-`:letrec` locals remain flat by-value captures. Mirrors Scheme `letrec*`.
;; Punts on duplicate binding names or non-:fn initializers (op `letrec-shape`)
;; so Scheme `letrec*` enforces its exact duplicate-variable and undefined-variable
;; errors without conflating them with an unexpected `:letrec` punt.
(define (t0-compile-letrec binds body-nd cctx env next-slot max-box recur-target tail?)
  (let ((n (if (pvec? binds) (pvec-count binds) 0)))
    (if (fxzero? n)
        (t0-compile-node body-nd cctx env next-slot max-box recur-target tail?)
        (let* ((base next-slot)
               (end-slot (fx+ base n))
               (env*
                (let loop ((i 0) (e env) (seen '()))
                  (if (fx<? i n)
                      (let* ((b (pvec-nth-d binds i jolt-nil))
                             (nm (pvec-nth-d b 0 jolt-nil))
                             (init-nd (pvec-nth-d b 1 jolt-nil)))
                        (unless (and (string? nm)
                                     (not (member nm seen))
                                     (pmap? init-nd)
                                     (eq? (jolt-get init-nd t0-kw-op jolt-nil) t0-kw-fn))
                          (t0-punt! cctx 'unsupported-op 'letrec-shape))
                        (loop (fx+ i 1)
                              (cons (cons nm (cons (fx+ base i) #t)) e)
                              (cons nm seen)))
                      e)))
               (inits (make-vector n)))
          (t0-bump-max! max-box end-slot)
          ;; All n box slots are live during every init, so compile inits at end-slot.
          (let loop ((i 0))
            (when (fx<? i n)
              (let* ((b (pvec-nth-d binds i jolt-nil))
                     (init-nd (pvec-nth-d b 1 jolt-nil)))
                (vector-set! inits i
                             (t0-compile-node init-nd cctx env* end-slot max-box #f #f)))
              (loop (fx+ i 1))))
          (let ((body-fn (t0-compile-node body-nd cctx env* end-slot max-box recur-target tail?)))
            (case n
              ((1) (let ((i0 (vector-ref inits 0)))
                     (lambda (frame)
                       (let ((b0 (box jolt-nil)))
                         (vector-set! frame base b0)
                         (set-box! b0 (i0 frame))
                         (body-fn frame)))))
              ((2) (let ((i0 (vector-ref inits 0)) (i1 (vector-ref inits 1))
                         (s1 (fx+ base 1)))
                     (lambda (frame)
                       (let ((b0 (box jolt-nil)) (b1 (box jolt-nil)))
                         (vector-set! frame base b0)
                         (vector-set! frame s1 b1)
                         (set-box! b0 (i0 frame))
                         (set-box! b1 (i1 frame))
                         (body-fn frame)))))
              ((3) (let ((i0 (vector-ref inits 0)) (i1 (vector-ref inits 1)) (i2 (vector-ref inits 2))
                         (s1 (fx+ base 1)) (s2 (fx+ base 2)))
                     (lambda (frame)
                       (let ((b0 (box jolt-nil)) (b1 (box jolt-nil)) (b2 (box jolt-nil)))
                         (vector-set! frame base b0)
                         (vector-set! frame s1 b1)
                         (vector-set! frame s2 b2)
                         (set-box! b0 (i0 frame))
                         (set-box! b1 (i1 frame))
                         (set-box! b2 (i2 frame))
                         (body-fn frame)))))
              (else
               (lambda (frame)
                 (let t0-alloc ((i 0))
                   (when (fx<? i n)
                     (vector-set! frame (fx+ base i) (box jolt-nil))
                     (t0-alloc (fx+ i 1))))
                 (let t0-init ((i 0))
                   (when (fx<? i n)
                     (set-box! (vector-ref frame (fx+ base i)) ((vector-ref inits i) frame))
                     (t0-init (fx+ i 1))))
                 (body-fn frame)))))))))

(define (t0-has-numeric-wrapper? node)
  (and (pmap? node)
       (or (not (jolt-nil? (t0-ir-get node t0-kw-num-ret-guard)))
           (jolt-truthy? (t0-ir-get node t0-kw-fl-coerce))
           (jolt-truthy? (t0-ir-get node t0-kw-fl-unbox)))))

;; CALLS-OK: a call of the name is not a use (does the name ESCAPE as a value?)
(define (t0-fn-uses-self? arities fn-name . calls-ok)
  (define calls-ok? (and (pair? calls-ok) (car calls-ok)))
  (define found #f)
  (define (walk-vec v)
    (when (and (not found) (pvec? v))
      (let ((n (pvec-count v)))
        (let loop ((i 0))
          (when (and (not found) (fx<? i n))
            (walk (pvec-nth-d v i jolt-nil))
            (loop (fx+ i 1)))))))
  (define (walk-binds bs)
    (when (and (not found) (pvec? bs))
      (let ((n (pvec-count bs)))
        (let loop ((i 0))
          (when (and (not found) (fx<? i n))
            (let ((b (pvec-nth-d bs i jolt-nil)))
              (when (pvec? b) (walk (pvec-nth-d b 1 jolt-nil))))
            (loop (fx+ i 1)))))))
  (define (walk nd)
    (when (and (not found) (pmap? nd))
      (let ((op (t0-ir-get nd t0-kw-op)))
        (cond
          ((eq? op t0-kw-local)
           (when (equal? (t0-ir-get nd t0-kw-name) fn-name)
             (set! found #t)))
          ((or (eq? op t0-kw-const) (eq? op t0-kw-var) (eq? op t0-kw-quote)
               (eq? op t0-kw-the-var) (eq? op t0-kw-the-ns) (eq? op t0-kw-host-static))
           #f)
          ((eq? op t0-kw-invoke)
           (let ((f (t0-ir-get nd t0-kw-fn)))
             (unless (and calls-ok? (pmap? f) (eq? (t0-ir-get f t0-kw-op) t0-kw-local)
                          (equal? (t0-ir-get f t0-kw-name) fn-name))
               (walk f)))
           (walk-vec (t0-ir-get nd t0-kw-args)))
          ((or (eq? op t0-kw-let) (eq? op t0-kw-loop))
           (walk-binds (t0-ir-get nd t0-kw-bindings))
           (walk (t0-ir-get nd t0-kw-body)))
          ((eq? op t0-kw-if)
           (walk (t0-ir-get nd t0-kw-test))
           (walk (t0-ir-get nd t0-kw-then))
           (walk (t0-ir-get nd t0-kw-else)))
          ((eq? op t0-kw-do)
           (walk-vec (t0-ir-get nd t0-kw-statements))
           (walk (t0-ir-get nd t0-kw-ret)))
          ((eq? op t0-kw-fn)
           (let ((fns (t0-ir-get nd t0-kw-free-names)))
             (when (pvec? fns)
               (let ((n (pvec-count fns)))
                 (let loop ((i 0))
                   (when (and (not found) (fx<? i n))
                     (when (equal? (pvec-nth-d fns i jolt-nil) fn-name)
                       (set! found #t))
                     (loop (fx+ i 1))))))))
          ((or (eq? op t0-kw-vector) (eq? op t0-kw-set))
           (walk-vec (t0-ir-get nd t0-kw-items)))
          ((eq? op t0-kw-map)
           (let ((ps (t0-ir-get nd t0-kw-pairs)))
             (when (pvec? ps)
               (let ((n (pvec-count ps)))
                 (let loop ((i 0))
                   (when (and (not found) (fx<? i n))
                     (let ((pr (pvec-nth-d ps i jolt-nil)))
                       (when (pvec? pr)
                         (walk (pvec-nth-d pr 0 jolt-nil))
                         (walk (pvec-nth-d pr 1 jolt-nil))))
                     (loop (fx+ i 1))))))))
          ((eq? op t0-kw-recur)
           (walk-vec (t0-ir-get nd t0-kw-args)))
          ((eq? op t0-kw-host-call)
           (walk (t0-ir-get nd t0-kw-target))
           (walk-vec (t0-ir-get nd t0-kw-args)))
          ((or (eq? op t0-kw-throw) (eq? op t0-kw-coerce))
           (walk (t0-ir-get nd t0-kw-expr)))
          ((eq? op t0-kw-try)
           (walk (t0-ir-get nd t0-kw-body))
           (walk (t0-ir-get nd t0-kw-catch-body))
           (walk (t0-ir-get nd t0-kw-finally)))
          ((eq? op t0-kw-def)
           (unless (jolt-truthy? (t0-ir-get nd t0-kw-no-init))
             (walk (t0-ir-get nd t0-kw-init)))
           (walk (t0-ir-get nd t0-kw-meta-expr)))
          ((eq? op t0-kw-defmacro)
           (walk (t0-ir-get nd t0-kw-fn))
           (walk (t0-ir-get nd t0-kw-meta-expr)))
          ((eq? op t0-kw-host-new)
           (walk-vec (t0-ir-get nd t0-kw-args)))
          ((eq? op t0-kw-set-field)
           (walk (t0-ir-get nd t0-kw-obj))
           (walk (t0-ir-get nd t0-kw-val)))
          ((eq? op t0-kw-set-var)
           (walk (t0-ir-get nd t0-kw-the-var))
           (walk (t0-ir-get nd t0-kw-val)))
          (else #f)))))
  (let ((na (pvec-count arities)))
    (let loop ((i 0))
      (when (and (not found) (fx<? i na))
        (let ((a (pvec-nth-d arities i jolt-nil)))
          (when (pmap? a) (walk (t0-ir-get a t0-kw-body))))
        (loop (fx+ i 1)))))
  found)

;; True when no tail-position call in any arity of a fn can run a non-self jolt
;; fn (mirrors jolt.backend-scheme.session/*self-wrap* + lambda/fill-self-wrap).
;; Self-calls in such a fn skip vreg-2 save/restore completely.
(define (t0-fn-self-safe? arities fn-self fn-def-fqn num?)
  (define (safe-tail? nd)
    (if (not (pmap? nd))
        #t
        (let ((op (t0-ir-get nd t0-kw-op)))
          (cond
            ((or (eq? op t0-kw-const) (eq? op t0-kw-local) (eq? op t0-kw-var)
                 (eq? op t0-kw-the-var) (eq? op t0-kw-the-ns) (eq? op t0-kw-quote)
                 (eq? op t0-kw-vector) (eq? op t0-kw-map) (eq? op t0-kw-set)
                 (eq? op t0-kw-regex) (eq? op t0-kw-inst) (eq? op t0-kw-uuid)
                 (eq? op t0-kw-bigdec) (eq? op t0-kw-fn) (eq? op t0-kw-recur)
                 (eq? op t0-kw-throw) (eq? op t0-kw-host-static) (eq? op t0-kw-coerce))
             #t)
            ((eq? op t0-kw-invoke)
             (let ((fnode (t0-ir-get nd t0-kw-fn)))
               (or (t0-direct-self-call-for? fnode fn-self fn-def-fqn)
                   (and num?
                        (or (jolt-truthy? (t0-ir-get nd t0-kw-fl-aget))
                            (jolt-truthy? (t0-ir-get nd t0-kw-fl-aset))
                            (jolt-truthy? (t0-ir-get nd t0-kw-v-aget))
                            (jolt-truthy? (t0-ir-get nd t0-kw-v-aset))
                            (jolt-truthy? (t0-ir-get nd t0-kw-v-alength))
                            (jolt-truthy? (t0-ir-get nd t0-kw-v-aclone))
                            (jolt-truthy? (t0-ir-get nd t0-kw-b-aset))
                            (string? (t0-ir-get nd t0-kw-fl-op))
                            (string? (t0-ir-get nd t0-kw-lng-op))
                            (not (jolt-nil? (t0-ir-get nd t0-kw-num-kind)))
                            (pvec? (t0-ir-get nd t0-kw-div-prim))))
                   (and (pmap? fnode)
                        (eq? (t0-ir-get fnode t0-kw-op) t0-kw-var)
                        (let ((ns (t0-ir-get fnode t0-kw-ns))
                              (nm (t0-ir-get fnode t0-kw-name))
                              (args (t0-ir-get nd t0-kw-args)))
                          (and (string? ns) (string=? ns "clojure.core") (string? nm)
                               (hashtable-ref t0-no-jolt-call-ops nm #f)
                               (t0-native-op-resolve nm (if (pvec? args) (pvec-count args) 0))
                               #t))))))
            ((eq? op t0-kw-if)
             (and (safe-tail? (t0-ir-get nd t0-kw-then))
                  (let ((els (t0-ir-get nd t0-kw-else)))
                    (or (jolt-nil? els) (safe-tail? els)))))
            ((or (eq? op t0-kw-let) (eq? op t0-kw-loop))
             (safe-tail? (t0-ir-get nd t0-kw-body)))
            ((eq? op t0-kw-do)
             (safe-tail? (t0-ir-get nd t0-kw-ret)))
            ((eq? op t0-kw-try)
             (and (jolt-nil? (t0-ir-get nd t0-kw-catch-sym))
                  (jolt-nil? (t0-ir-get nd t0-kw-finally))
                  (safe-tail? (t0-ir-get nd t0-kw-body))))
            ((eq? op t0-kw-host-call)
             (let ((tt (t0-ir-get nd t0-kw-target-type)))
               (or (eq? tt t0-kw-str) (eq? tt t0-kw-kw)
                   (eq? tt t0-kw-sb) (eq? tt t0-kw-sbuf))))
            (else #f)))))
  (let ((na (pvec-count arities)))
    (let loop ((i 0))
      (if (fx>=? i na)
          #t
          (let ((a (pvec-nth-d arities i jolt-nil)))
            (and (pmap? a)
                 (safe-tail? (t0-ir-get a t0-kw-body))
                 (loop (fx+ i 1))))))))

;; True when `node` references only the single local `var-name`, needs no
;; vector frame slots, and (when `trace?`) needs no sw-slot restore. When
;; `allow-let1?` is #t, also permits a 1-binding non-letrec `:let` whose body
;; uses only its own binding (so `(let [r (k (dec n))] (inc r))` stays zero-alloc).
(define (t0-scalar-expr-ok? node var-name trace? self-safe? fn-self fn-def-fqn tail? allow-let1? num?)
  (define (ok-vec? v)
    (if (not (pvec? v))
        #t
        (let ((n (pvec-count v)))
          (let loop ((i 0))
            (or (fx>=? i n)
                (and (ok? (pvec-nth-d v i jolt-nil) #f)
                     (loop (fx+ i 1))))))))
  (define (ok? nd t?)
    (if (not (pmap? nd))
        #f
        (let ((op (t0-ir-get nd t0-kw-op)))
          (cond
            ((eq? op t0-kw-local)
             (equal? (t0-ir-get nd t0-kw-name) var-name))
            ((or (eq? op t0-kw-const) (eq? op t0-kw-var) (eq? op t0-kw-the-var)
                 (eq? op t0-kw-the-ns) (eq? op t0-kw-quote) (eq? op t0-kw-regex)
                 (eq? op t0-kw-inst) (eq? op t0-kw-uuid) (eq? op t0-kw-bigdec)
                 (eq? op t0-kw-host-static))
             #t)
            ((eq? op t0-kw-invoke)
             (let* ((fnode (t0-ir-get nd t0-kw-fn))
                    (args (t0-ir-get nd t0-kw-args))
                    (no-sw?
                     (or (not trace?)
                         t?
                         (and num?
                              (or (jolt-truthy? (t0-ir-get nd t0-kw-fl-aget))
                                  (jolt-truthy? (t0-ir-get nd t0-kw-fl-aset))
                                  (jolt-truthy? (t0-ir-get nd t0-kw-v-aget))
                                  (jolt-truthy? (t0-ir-get nd t0-kw-v-aset))
                                  (jolt-truthy? (t0-ir-get nd t0-kw-v-alength))
                                  (jolt-truthy? (t0-ir-get nd t0-kw-v-aclone))
                                  (jolt-truthy? (t0-ir-get nd t0-kw-b-aset))
                                  (string? (t0-ir-get nd t0-kw-fl-op))
                                  (string? (t0-ir-get nd t0-kw-lng-op))
                                  (not (jolt-nil? (t0-ir-get nd t0-kw-num-kind)))
                                  (pvec? (t0-ir-get nd t0-kw-div-prim))))
                         (and self-safe? (t0-direct-self-call-for? fnode fn-self fn-def-fqn))
                         (and (pmap? fnode)
                              (eq? (t0-ir-get fnode t0-kw-op) t0-kw-var)
                              (let ((ns (t0-ir-get fnode t0-kw-ns))
                                    (nm (t0-ir-get fnode t0-kw-name)))
                                (and (string? ns) (string=? ns "clojure.core") (string? nm)
                                     (hashtable-ref t0-no-jolt-call-ops nm #f)
                                     (t0-native-op-resolve nm (if (pvec? args) (pvec-count args) 0))
                                     #t))))))
               (and no-sw? (ok? fnode #f) (ok-vec? args))))
            ((eq? op t0-kw-if)
             (and (ok? (t0-ir-get nd t0-kw-test) #f)
                  (ok? (t0-ir-get nd t0-kw-then) t?)
                  (let ((els (t0-ir-get nd t0-kw-else)))
                    (or (jolt-nil? els) (ok? els t?)))))
            ((eq? op t0-kw-let)
             (and allow-let1?
                  (not (jolt-truthy? (t0-ir-get nd t0-kw-letrec)))
                  (let ((bs (t0-ir-get nd t0-kw-bindings)))
                    (and (pvec? bs) (fx=? (pvec-count bs) 1)
                         (let* ((b (pvec-nth-d bs 0 jolt-nil))
                                (bnm (pvec-nth-d b 0 jolt-nil))
                                (binit (pvec-nth-d b 1 jolt-nil))
                                (bbody (t0-ir-get nd t0-kw-body)))
                           (and (string? bnm)
                                (ok? binit #f)
                                (t0-scalar-expr-ok? bbody bnm trace? self-safe?
                                                    fn-self fn-def-fqn t? #f num?)))))))
            ((eq? op t0-kw-do)
             (and (ok-vec? (t0-ir-get nd t0-kw-statements))
                  (ok? (t0-ir-get nd t0-kw-ret) t?)))
            ((or (eq? op t0-kw-vector) (eq? op t0-kw-set))
             (ok-vec? (t0-ir-get nd t0-kw-items)))
            ((eq? op t0-kw-map)
             (let ((ps (t0-ir-get nd t0-kw-pairs)))
               (if (not (pvec? ps))
                   #t
                   (let ((n (pvec-count ps)))
                     (let loop ((i 0))
                       (or (fx>=? i n)
                           (let ((pr (pvec-nth-d ps i jolt-nil)))
                             (and (pvec? pr)
                                  (ok? (pvec-nth-d pr 0 jolt-nil) #f)
                                  (ok? (pvec-nth-d pr 1 jolt-nil) #f)
                                  (loop (fx+ i 1))))))))))
            ((eq? op t0-kw-host-call)
             (let ((tt (t0-ir-get nd t0-kw-target-type)))
               (and (or (not trace?) t?
                        (eq? tt t0-kw-str) (eq? tt t0-kw-kw)
                        (eq? tt t0-kw-sb) (eq? tt t0-kw-sbuf))
                    (ok? (t0-ir-get nd t0-kw-target) #f)
                    (ok-vec? (t0-ir-get nd t0-kw-args)))))
            ((or (eq? op t0-kw-coerce) (eq? op t0-kw-throw))
             (ok? (t0-ir-get nd t0-kw-expr) #f))
            (else #f)))))
  (ok? node tail?))

;; If `arg-nd` is a generic `:invoke` (0..3 args) that needs no vreg-2 restore
;; and no numeric/eval-site wrapper, compile it directly into a single fused
;; `t0-sf-k-inv*` or `t0-sf-let1-inv*` frame carrying `site` + `tail-site` + `aux`.
;; Sub-arguments are evaluated before entering the fused frame so a throw inside
;; a sub-argument never produces a duplicate enclosing frame.
(define (t0-compile-fused-generic-invoke arg-nd cctx env next-slot max-box tail-site aux frame-let?)
  (and (pmap? arg-nd)
       (t0-cctx-fn-frame cctx)
       (eq? (t0-ir-get arg-nd t0-kw-op) t0-kw-invoke)
       (not (t0-eval-site-key arg-nd #f (t0-cctx-armed cctx)))
       (or (not (t0-cctx-num? cctx))
           (and (not (t0-has-numeric-wrapper? arg-nd))
                (not (jolt-truthy? (t0-ir-get arg-nd t0-kw-fl-aget)))
                (not (jolt-truthy? (t0-ir-get arg-nd t0-kw-fl-aset)))
                (not (jolt-truthy? (t0-ir-get arg-nd t0-kw-v-aget)))
                (not (jolt-truthy? (t0-ir-get arg-nd t0-kw-v-aset)))
                (not (jolt-truthy? (t0-ir-get arg-nd t0-kw-v-alength)))
                (not (jolt-truthy? (t0-ir-get arg-nd t0-kw-v-aclone)))
                (not (jolt-truthy? (t0-ir-get arg-nd t0-kw-b-aset)))
                (not (string? (t0-ir-get arg-nd t0-kw-fl-op)))
                (not (string? (t0-ir-get arg-nd t0-kw-lng-op)))
                (jolt-nil? (t0-ir-get arg-nd t0-kw-num-kind))
                (not (pvec? (t0-ir-get arg-nd t0-kw-div-prim)))))
       (let* ((fnode (t0-ir-get arg-nd t0-kw-fn))
              (fop   (and (pmap? fnode) (t0-ir-get fnode t0-kw-op)))
              (args  (t0-ir-get arg-nd t0-kw-args))
              (n     (if (pvec? args) (pvec-count args) 0))
              (self? (t0-direct-self-call? fnode cctx))
              (trace? (t0-cctx-trace? cctx)))
         (and (fx<=? n 3)
              (not (eq? fop t0-kw-host-static))
              (or (not trace?) (and self? (t0-cctx-self-safe? cctx)))
              ;; Exclude clojure.core native ops and protocol call sites (cases 7/7b).
              (not (and (eq? fop t0-kw-var)
                        (let ((ns (t0-ir-get fnode t0-kw-ns))
                              (nm (t0-ir-get fnode t0-kw-name)))
                          (and (string? ns) (string? nm)
                               (or (and (string=? ns "clojure.core")
                                        (t0-native-op-resolve nm n))
                                   (and (fx>=? n 1)
                                        (pvec? (hc-protocol-call-key #f ns nm n))))))))
              (let* ((nl (and trace? (t0-node-line arg-nd)))
                     (prev-line (and nl (t0-cctx-cur-line cctx))))
                (when nl (t0-cctx-cur-line-set! cctx nl))
                (when (and trace? nl)
                  (t0-record-invoke-callsite! cctx nl fnode fop #f))
                (let* ((fn-fn (t0-compile-node fnode cctx env next-slot max-box #f #f))
                       (avec  (t0-compile-args args cctx env next-slot max-box))
                       (site  (t0-make-site-ext cctx (t0-cctx-cur-line cctx) tail-site aux)))
                  (when nl (t0-cctx-cur-line-set! cctx prev-line))
                  (cond
                    (frame-let?
                     (case n
                       ((0) (lambda (frame)
                              (let ((f (fn-fn frame)))
                                (t0-sf-let1-inv0 site frame f))))
                       ((1) (let ((a0 (vector-ref avec 0)))
                              (lambda (frame)
                                (let* ((f (fn-fn frame)) (v0 (a0 frame)))
                                  (t0-sf-let1-inv1 site frame f v0)))))
                       ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                              (lambda (frame)
                                (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)))
                                  (t0-sf-let1-inv2 site frame f v0 v1)))))
                       (else (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                               (lambda (frame)
                                 (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                                   (t0-sf-let1-inv3 site frame f v0 v1 v2)))))))
                    (tail-site
                     (case n
                       ((0) (lambda (frame)
                              (let ((f (fn-fn frame)))
                                (t0-sf-k-inv0-t site f))))
                       ((1) (let ((a0 (vector-ref avec 0)))
                              (lambda (frame)
                                (let* ((f (fn-fn frame)) (v0 (a0 frame)))
                                  (t0-sf-k-inv1-t site f v0)))))
                       ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                              (lambda (frame)
                                (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)))
                                  (t0-sf-k-inv2-t site f v0 v1)))))
                       (else (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                               (lambda (frame)
                                 (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                                   (t0-sf-k-inv3-t site f v0 v1 v2)))))))
                    (else
                     (case n
                       ((0) (lambda (frame)
                              (let ((f (fn-fn frame)))
                                (t0-sf-k-inv0 site f))))
                       ((1) (let ((a0 (vector-ref avec 0)))
                              (lambda (frame)
                                (let* ((f (fn-fn frame)) (v0 (a0 frame)))
                                  (t0-sf-k-inv1 site f v0)))))
                       ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                              (lambda (frame)
                                (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)))
                                  (t0-sf-k-inv2 site f v0 v1)))))
                       (else (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                               (lambda (frame)
                                 (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                                   (t0-sf-k-inv3 site f v0 v1 v2))))))))))))))

(define (t0-compile-let node cctx env next-slot max-box recur-target tail?)
  (let ((binds (t0-ir-get node t0-kw-bindings))
        (body-nd (t0-ir-get node t0-kw-body)))
    (cond
      ((jolt-truthy? (t0-ir-get node t0-kw-letrec))
       (t0-compile-letrec binds body-nd cctx env next-slot max-box recur-target tail?))
      ((and (pvec? binds) (fx=? (pvec-count binds) 1)
            (let* ((b (pvec-nth-d binds 0 jolt-nil))
                   (bnm (pvec-nth-d b 0 jolt-nil)))
              (and (string? bnm)
                   (t0-scalar-expr-ok? body-nd bnm
                                       (t0-cctx-trace? cctx)
                                       (t0-cctx-self-safe? cctx)
                                       (t0-cctx-fn-self cctx)
                                       (t0-cctx-fn-def-fqn cctx)
                                       tail? #f (t0-cctx-num? cctx)))))
       ;; Single-binding let whose body uses ONLY the new binding and needs no
       ;; frame slots: pass the init result directly as a scalar frame, freeing
       ;; the enclosing frame across the init call and fusing into 16 B/frame.
       (let* ((b (pvec-nth-d binds 0 jolt-nil))
              (bnm (pvec-nth-d b 0 jolt-nil))
              (init-nd (pvec-nth-d b 1 jolt-nil))
              (prev-li (t0-cctx-linfo cctx))
              (_ (t0-cctx-linfo-set! cctx (make-t0-linfo #f 0 #f)))
              (val-body-fn (t0-compile-node body-nd cctx (list (cons bnm 'scalar))
                                            0 (box 0) #f tail?))
              (_ (t0-cctx-linfo-set! cctx prev-li)))
         (or (t0-compile-fused-generic-invoke init-nd cctx env next-slot max-box #f val-body-fn #f)
             (let ((i0 (t0-compile-node init-nd cctx env next-slot max-box #f #f)))
               (lambda (frame) (val-body-fn (i0 frame)))))))
      (else
       (let ((unused (or (t0-linfo-ref (t0-cctx-linfo cctx) node) 0)))
         (if (and (pvec? binds) (fx=? (pvec-count binds) 1) (zero? unused))
             (let* ((b (pvec-nth-d binds 0 jolt-nil))
                    (bnm (pvec-nth-d b 0 jolt-nil))
                    (init-nd (pvec-nth-d b 1 jolt-nil))
                    (end-slot (fx+ next-slot 1))
                    (env* (cons (cons bnm next-slot) env))
                    (slot-body (cons next-slot #f))
                    (fused (t0-compile-fused-generic-invoke init-nd cctx env next-slot max-box
                                                            #f slot-body #t))
                    (i0 (and (not fused)
                             (t0-compile-node init-nd cctx env next-slot max-box #f #f))))
               (t0-bump-max! max-box end-slot)
               (let ((body-fn (t0-compile-node body-nd cctx env* end-slot max-box recur-target tail?)))
                 (if fused
                     (begin
                       (set-cdr! slot-body body-fn)
                       fused)
                     (lambda (frame)
                       (vector-set! frame next-slot (i0 frame))
                       (body-fn frame)))))
             (let-values (((inits env* end-slot) (t0-compile-bindings binds cctx env next-slot max-box)))
               (let ((body-fn (t0-compile-node body-nd
                                               cctx env* end-slot max-box recur-target tail?)))
                 (t0-wrap-bindings next-slot inits body-fn unused)))))))))

(define (t0-compile-loop node cctx env next-slot max-box tail?)
  (let ((binds (t0-ir-get node t0-kw-bindings))
        ;; bindings the body never reads: their inits and recur values run and
        ;; are not stored, so the slot does not hold the last value while the
        ;; next is computed -- compiled code (and the JVM's locals clearing)
        ;; keeps neither, and (loop [w []] (recur (mapv ...))) held two
        (unused (or (t0-linfo-ref (t0-cctx-linfo cctx) node) 0)))
    (let-values (((inits env* end-slot) (t0-compile-bindings binds cctx env next-slot max-box)))
      (let* ((k (vector-length inits))
             (body-cell (box #f))
             (target (make-t0-recur-target next-slot k body-cell end-slot unused))
             (ltvs0 (t0-cctx-pinned-ltvs cctx))
             (body-fn (t0-compile-node (t0-ir-get node t0-kw-body)
                                       cctx env* end-slot max-box target tail?))
             ;; a loop is compiled mid-run from its slots, and an unused one
             ;; holds nothing of its own
             (osr (and (eq? ltvs0 (t0-cctx-pinned-ltvs cctx)) (zero? unused)
                       (t0-make-osr node env next-slot cctx))))
        ;; the first pass runs the body directly; only back-edges count
        (set-box! body-cell (if osr (t0-osr-wrap osr body-fn) body-fn))
        (t0-wrap-bindings next-slot inits body-fn unused)))))

(define (t0-compile-recur node cctx env next-slot max-box recur-target)
  (unless recur-target
    (t0-punt! cctx 'unsupported-op 'recur))
  (let* ((args (jolt-get node t0-kw-args jolt-nil))
         (n (if (pvec? args) (pvec-count args) 0))
         (base (t0-recur-target-base recur-target))
         (body-cell (t0-recur-target-body-cell recur-target))
         (clear-from (t0-recur-target-clear-from recur-target))
         (clear-extra? (fx>? next-slot clear-from))
         (unused (t0-recur-target-unused recur-target)))
    (unless (fx=? n (t0-recur-target-arity recur-target))
      (t0-punt! cctx 'unsupported-op 'recur))
    (let ((avec (make-vector n)))
      (let loop ((i 0))
        (when (fx<? i n)
          (vector-set! avec i
                       (t0-compile-node (pvec-nth-d args i jolt-nil) cctx env next-slot max-box #f #f))
          (loop (fx+ i 1))))
     (if (not (zero? unused))
      ;; some binding is never read: every arg runs, in order, and only the
      ;; read ones are stored
      (let ((keep (let ((v (make-vector n #t)))
                    (let loop ((i 0))
                      (when (fx<? i n)
                        (when (bitwise-bit-set? unused (fx+ base i)) (vector-set! v i #f))
                        (loop (fx+ i 1))))
                    v)))
        (lambda (frame)
          (let ((tmp (make-vector n)))
            (let t0-eval-loop ((i 0))
              (when (fx<? i n)
                (vector-set! tmp i ((vector-ref avec i) frame))
                (t0-eval-loop (fx+ i 1))))
            (let t0-copy-loop ((i 0))
              (when (fx<? i n)
                (when (vector-ref keep i)
                  (vector-set! frame (fx+ base i) (vector-ref tmp i)))
                (t0-copy-loop (fx+ i 1))))
            (when clear-extra? (t0-clear-range! frame clear-from next-slot))
            ((unbox body-cell) frame))))
      ;; Evaluate all recur arguments left-to-right BEFORE mutating frame slots,
      ;; clear any loop-body local slots [base+n .. next-slot-1], then tail-call
      ;; the loop/fn body closure.
      (if clear-extra?
          (case n
            ((0) (lambda (frame)
                   (t0-clear-range! frame clear-from next-slot)
                   ((unbox body-cell) frame)))
            ((1) (let ((a0 (vector-ref avec 0)))
                   (lambda (frame)
                     (let ((v0 (a0 frame)))
                       (vector-set! frame base v0)
                       (t0-clear-range! frame clear-from next-slot)
                       ((unbox body-cell) frame)))))
            ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                       (s1 (fx+ base 1)))
                   (lambda (frame)
                     (let* ((v0 (a0 frame)) (v1 (a1 frame)))
                       (vector-set! frame base v0)
                       (vector-set! frame s1 v1)
                       (t0-clear-range! frame clear-from next-slot)
                       ((unbox body-cell) frame)))))
            ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                       (a2 (vector-ref avec 2))
                       (s1 (fx+ base 1)) (s2 (fx+ base 2)))
                   (lambda (frame)
                     (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                       (vector-set! frame base v0)
                       (vector-set! frame s1 v1)
                       (vector-set! frame s2 v2)
                       (t0-clear-range! frame clear-from next-slot)
                       ((unbox body-cell) frame)))))
            ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                       (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3))
                       (s1 (fx+ base 1)) (s2 (fx+ base 2)) (s3 (fx+ base 3)))
                   (lambda (frame)
                     (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                       (vector-set! frame base v0)
                       (vector-set! frame s1 v1)
                       (vector-set! frame s2 v2)
                       (vector-set! frame s3 v3)
                       (t0-clear-range! frame clear-from next-slot)
                       ((unbox body-cell) frame)))))
            (else
             (lambda (frame)
               (let ((tmp (make-vector n)))
                 (let t0-eval-loop ((i 0))
                   (when (fx<? i n)
                     (vector-set! tmp i ((vector-ref avec i) frame))
                     (t0-eval-loop (fx+ i 1))))
                 (let t0-copy-loop ((i 0))
                   (when (fx<? i n)
                     (vector-set! frame (fx+ base i) (vector-ref tmp i))
                     (t0-copy-loop (fx+ i 1))))
                 (t0-clear-range! frame clear-from next-slot)
                 ((unbox body-cell) frame)))))
          (case n
            ((0) (lambda (frame) ((unbox body-cell) frame)))
            ((1) (let ((a0 (vector-ref avec 0)))
                   (lambda (frame)
                     (vector-set! frame base (a0 frame))
                     ((unbox body-cell) frame))))
            ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                       (s1 (fx+ base 1)))
                   (lambda (frame)
                     (let* ((v0 (a0 frame))
                            (v1 (a1 frame)))
                       (vector-set! frame base v0)
                       (vector-set! frame s1 v1)
                       ((unbox body-cell) frame)))))
            ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                       (a2 (vector-ref avec 2))
                       (s1 (fx+ base 1)) (s2 (fx+ base 2)))
                   (lambda (frame)
                     (let* ((v0 (a0 frame))
                            (v1 (a1 frame))
                            (v2 (a2 frame)))
                       (vector-set! frame base v0)
                       (vector-set! frame s1 v1)
                       (vector-set! frame s2 v2)
                       ((unbox body-cell) frame)))))
            ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                       (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3))
                       (s1 (fx+ base 1)) (s2 (fx+ base 2)) (s3 (fx+ base 3)))
                   (lambda (frame)
                     (let* ((v0 (a0 frame))
                            (v1 (a1 frame))
                            (v2 (a2 frame))
                            (v3 (a3 frame)))
                       (vector-set! frame base v0)
                       (vector-set! frame s1 v1)
                       (vector-set! frame s2 v2)
                       (vector-set! frame s3 v3)
                       ((unbox body-cell) frame)))))
            (else
             (lambda (frame)
               (let ((tmp (make-vector n)))
                 (let t0-eval-loop ((i 0))
                   (when (fx<? i n)
                     (vector-set! tmp i ((vector-ref avec i) frame))
                     (t0-eval-loop (fx+ i 1))))
                 (let t0-copy-loop ((i 0))
                   (when (fx<? i n)
                     (vector-set! frame (fx+ base i) (vector-ref tmp i))
                     (t0-copy-loop (fx+ i 1))))
                 ((unbox body-cell) frame))))))))))

(define (t0-compile-args args cctx env next-slot max-box)
  (let* ((n (if (pvec? args) (pvec-count args) 0))
         (avec (make-vector n)))
    (let loop ((i 0))
      (when (fx<? i n)
        (vector-set! avec i
                     (t0-compile-node (pvec-nth-d args i jolt-nil) cctx env next-slot max-box #f #f))
        (loop (fx+ i 1))))
    avec))

(define (t0-compile-proto-invoke cell ns nm pk avec tail-site site sw-slot restore?)
  (let* ((proto (pvec-nth-d pk 0 jolt-nil))
         (method (pvec-nth-d pk 1 jolt-nil))
         (evm? (and (fx>? (pvec-count pk) 2)
                    (jolt-truthy? (pvec-nth-d pk 2 jolt-nil))))
         (shim (protocol-fn-of ns nm))
         (pm-key (and (not evm?) (intern-pm-key proto method)))
         (n (vector-length avec)))
    (define (t0-resolve-target vf v0)
      (if (and shim (eq? vf shim))
          (if evm?
              vf
              (let* ((d (jrec-pic-desc/i v0))
                     (f (and d (jrdesc-vtable-ref d pm-key))))
                (or f vf)))
          (let ((g (if shim
                       (protocol-direct-impl/site proto method v0 shim)
                       (protocol-direct-impl proto method v0))))
            (or g vf))))
    (cond
      (tail-site
       (case n
         ((1) (let ((a0 (vector-ref avec 0)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame))
                         (t (t0-resolve-target vf v0)))
                    (set-virtual-register! 2 tail-site)
                    (if (procedure? t) (t v0) (jolt-invoke-t1 t v0))))))
         ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame))
                         (t (t0-resolve-target vf v0)))
                    (set-virtual-register! 2 tail-site)
                    (if (procedure? t) (t v0 v1) (jolt-invoke-t2 t v0 v1))))))
         ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame))
                         (t (t0-resolve-target vf v0)))
                    (set-virtual-register! 2 tail-site)
                    (if (procedure? t) (t v0 v1 v2) (jolt-invoke-t3 t v0 v1 v2))))))
         ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                    (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame))
                         (t (t0-resolve-target vf v0)))
                    (set-virtual-register! 2 tail-site)
                    (if (procedure? t) (t v0 v1 v2 v3) (jolt-invoke-t4 t v0 v1 v2 v3))))))
         (else
          (lambda (frame)
            (let* ((vf (jolt-var-fn cell))
                   (vs (let loop ((i 0) (acc '()))
                         (if (fx<? i n)
                             (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                             (reverse acc))))
                   (t (t0-resolve-target vf (car vs))))
              (set-virtual-register! 2 tail-site)
              (if (procedure? t) (apply t vs) (apply jolt-invoke t vs)))))))
      (restore?
       (case n
         ((1) (let ((a0 (vector-ref avec 0)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame))
                         (t (t0-resolve-target vf v0)))
                    (t0-sfr-inv1 site (if sw-slot (vector-ref frame sw-slot) 0) t v0)))))
         ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame))
                         (t (t0-resolve-target vf v0)))
                    (t0-sfr-inv2 site (if sw-slot (vector-ref frame sw-slot) 0) t v0 v1)))))
         ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame))
                         (t (t0-resolve-target vf v0)))
                    (t0-sfr-inv3 site (if sw-slot (vector-ref frame sw-slot) 0) t v0 v1 v2)))))
         ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                    (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame))
                         (t (t0-resolve-target vf v0)))
                    (t0-sfr-inv4 site (if sw-slot (vector-ref frame sw-slot) 0) t v0 v1 v2 v3)))))
         (else
          (lambda (frame)
            (let* ((vf (jolt-var-fn cell))
                   (vs (let loop ((i 0) (acc '()))
                         (if (fx<? i n)
                             (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                             (reverse acc))))
                   (t (t0-resolve-target vf (car vs))))
              (t0-sfr-inv-n site (if sw-slot (vector-ref frame sw-slot) 0) t vs))))))
      (site
       (case n
         ((1) (let ((a0 (vector-ref avec 0)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame))
                         (t (t0-resolve-target vf v0)))
                    (t0-sf-inv1 site t v0)))))
         ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame))
                         (t (t0-resolve-target vf v0)))
                    (t0-sf-inv2 site t v0 v1)))))
         ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame))
                         (t (t0-resolve-target vf v0)))
                    (t0-sf-inv3 site t v0 v1 v2)))))
         ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                    (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame))
                         (t (t0-resolve-target vf v0)))
                    (t0-sf-inv4 site t v0 v1 v2 v3)))))
         (else
          (lambda (frame)
            (let* ((vf (jolt-var-fn cell))
                   (vs (let loop ((i 0) (acc '()))
                         (if (fx<? i n)
                             (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                             (reverse acc))))
                   (t (t0-resolve-target vf (car vs))))
              (t0-sf-inv-n site t vs))))))
      (else
       (case n
         ((1) (let ((a0 (vector-ref avec 0)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame))
                         (t (t0-resolve-target vf v0)))
                    (if (procedure? t) (t v0) (jolt-invoke-t1 t v0))))))
         ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame))
                         (t (t0-resolve-target vf v0)))
                    (if (procedure? t) (t v0 v1) (jolt-invoke-t2 t v0 v1))))))
         ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame))
                         (t (t0-resolve-target vf v0)))
                    (if (procedure? t) (t v0 v1 v2) (jolt-invoke-t3 t v0 v1 v2))))))
         ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                    (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                (lambda (frame)
                  (let* ((vf (jolt-var-fn cell))
                         (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame))
                         (t (t0-resolve-target vf v0)))
                    (if (procedure? t) (t v0 v1 v2 v3) (jolt-invoke-t4 t v0 v1 v2 v3))))))
         (else
          (lambda (frame)
            (let* ((vf (jolt-var-fn cell))
                   (vs (let loop ((i 0) (acc '()))
                         (if (fx<? i n)
                             (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                             (reverse acc))))
                   (t (t0-resolve-target vf (car vs))))
              (if (procedure? t) (apply t vs) (apply jolt-invoke t vs))))))))))

;; (proto . method) when this call is a protocol fn's dispatch with its names as
;; constants (backend_scheme.clj protocol-shim-call?), else #f.
(define (t0-protocol-dispatch-site fop fnode args)
  (and (eq? fop t0-kw-var)
       (pvec? args)
       (equal? (t0-ir-get fnode t0-kw-ns) "clojure.core")
       (let ((nm (t0-ir-get fnode t0-kw-name))
             (n (pvec-count args)))
         (and (or (and (equal? nm "protocol-dispatch1") (fx=? n 3))
                  (and (equal? nm "protocol-dispatch2") (fx=? n 4))
                  (and (equal? nm "protocol-dispatch3") (fx=? n 5)))
              (let ((p (pvec-nth-d args 0 jolt-nil)) (m (pvec-nth-d args 1 jolt-nil)))
                (and (pmap? p) (eq? (t0-ir-get p t0-kw-op) t0-kw-const)
                     (pmap? m) (eq? (t0-ir-get m t0-kw-op) t0-kw-const)
                     (string? (t0-ir-get p t0-kw-val)) (string? (t0-ir-get m t0-kw-val))
                     (cons (t0-ir-get p t0-kw-val) (t0-ir-get m t0-kw-val))))))))

;; The site's procedure, taking the call's own arguments (the two names first).
;; A record receiver reads its type's impl from its descriptor's dispatch
;; vector; anything else keys the site's cache by its descriptor, or by its type
;; when that alone decides the impl (rt.ss jolt-pic-host-key/i); a receiver with
;; neither resolves uncached. The cache is protocols.ss's: a vector published
;; whole and replaced on a miss (jolt-pic-add), stale once jolt-proto-epoch moves.
(define (t0-pic-dispatch-proc proto method nargs)
  (let ((id (intern-pm-key proto method))
        (cell (box jolt-pic-empty))
        (top (fx* 2 jolt-pic-n)))
    (define (scan v k)
      (let loop ((i 0))
        (and (fx<? i top)
             (if (eq? (vector-ref v i) k)
                 (vector-ref v (fx+ i 1))
                 (loop (fx+ i 2))))))
    (define (miss v k r)
      (let ((nv (jolt-pic-add v k proto method r)))
        (if (procedure? nv)
            nv
            (begin (set-box! cell nv) (vector-ref nv 1)))))
    (define (impl r)
      (let* ((d (jrec-pic-desc/i r))
             (f (and d (jrdesc-vtable-ref d id))))
        (or f
            (let ((v (unbox cell))
                  (k (or d (jolt-pic-host-key/i r))))
              (cond ((not k) (protocol-resolve proto method r))
                    ((fx=? (vector-ref v top) jolt-proto-epoch) (or (scan v k) (miss v k r)))
                    (else (miss v k r)))))))
    (case nargs
      ((3) (lambda (p m r) ((impl r) r)))
      ((4) (lambda (p m r a) ((impl r) r a)))
      (else (lambda (p m r a b) ((impl r) r a b))))))

(define (t0-compile-invoke node cctx env next-slot max-box tail?)
  (let* ((fnode (t0-ir-get node t0-kw-fn))
         (fop   (and (pmap? fnode) (t0-ir-get fnode t0-kw-op)))
         (args  (t0-ir-get node t0-kw-args))
         (num?  (t0-cctx-num? cctx))
         (line  (t0-cctx-node-line cctx))
         (tail-site (and tail? (t0-make-tail-site-cur cctx)))
         (site  (and (not tail?) (t0-make-site-cur cctx))))
    (when line
      (t0-record-invoke-callsite! cctx line fnode fop tail?))
    (or (and num?
             (let ((fl-op  (t0-ir-get node t0-kw-fl-op))
                   (lng-op (t0-ir-get node t0-kw-lng-op))
                   (nkind  (t0-ir-get node t0-kw-num-kind))
                   (dprim  (t0-ir-get node t0-kw-div-prim)))
               (cond
                 ;; 1. Hint-lowered flonum/float array reads & writes
                 ((jolt-truthy? (t0-ir-get node t0-kw-fl-aget))
                  (let* ((avec (t0-compile-args args cctx env next-slot max-box))
                         (wrap? (and (jolt-truthy? (t0-ir-get node t0-kw-fl-float))
                                     (not (jolt-truthy? (t0-ir-get node t0-kw-fl-unbox))))))
                    (t0-apply-proc
                      (if wrap? (lambda (v0 v1) (make-jfloat (jolt-flaget v0 v1))) jolt-flaget)
                      avec tail-site site #f #f)))
                 ((jolt-truthy? (t0-ir-get node t0-kw-fl-aset))
                  (let* ((avec (t0-compile-args args cctx env next-slot max-box))
                         (fl? (jolt-truthy? (t0-ir-get node t0-kw-fl-float)))
                         (wrap? (and fl? (not (jolt-truthy? (t0-ir-get node t0-kw-fl-unbox))))))
                    (t0-apply-proc
                      (cond (wrap? (lambda (v0 v1 v2) (make-jfloat (jolt-flaset-float v0 v1 v2))))
                            (fl?   jolt-flaset-float)
                            (else  jolt-flaset))
                      avec tail-site site #f #f)))
                 ;; 2. Hint-lowered boxed/byte array helpers
                 ((jolt-truthy? (t0-ir-get node t0-kw-v-aget))
                  (t0-apply-proc jolt-vaget (t0-compile-args args cctx env next-slot max-box) tail-site site #f #f))
                 ((jolt-truthy? (t0-ir-get node t0-kw-v-aset))
                  (t0-apply-proc jolt-vaset (t0-compile-args args cctx env next-slot max-box) tail-site site #f #f))
                 ((jolt-truthy? (t0-ir-get node t0-kw-v-alength))
                  (t0-apply-proc jolt-valength (t0-compile-args args cctx env next-slot max-box) tail-site site #f #f))
                 ((jolt-truthy? (t0-ir-get node t0-kw-v-aclone))
                  (t0-apply-proc jolt-vaclone (t0-compile-args args cctx env next-slot max-box) tail-site site #f #f))
                 ((jolt-truthy? (t0-ir-get node t0-kw-b-aset))
                  (t0-apply-proc jolt-baset (t0-compile-args args cctx env next-slot max-box) tail-site site #f #f))
                 ;; 3. Math flonum / fixnum & primitive quot/rem ops
                 ((string? fl-op)
                  (let ((p (t0-fl-op-proc fl-op)))
                    (unless p (t0-punt! cctx 'unsupported-op 'fl-op))
                    (t0-apply-proc p (t0-compile-args args cctx env next-slot max-box) tail-site site #f #f)))
                 ((string? lng-op)
                  (let ((p (t0-lng-op-proc lng-op)))
                    (unless p (t0-punt! cctx 'unsupported-op 'lng-op))
                    (t0-apply-proc p (t0-compile-args args cctx env next-slot max-box) tail-site site #f #f)))
                 ;; 4. Numeric-pass specialized arithmetic / comparison (:double, :long, :bigdec)
                 ((not (jolt-nil? nkind))
                  (let ((nm (and (eq? fop t0-kw-var) (t0-ir-get fnode t0-kw-name))))
                    (unless (string? nm) (t0-punt! cctx 'unsupported-op 'num-kind))
                    (t0-compile-num-kind-invoke nkind nm
                                                (t0-compile-args args cctx env next-slot max-box)
                                                cctx tail-site site)))
                 ;; 5. Mixed primitive/boxed division chain (:div-prim)
                 ((pvec? dprim)
                  (t0-compile-div-prim dprim (t0-compile-args args cctx env next-slot max-box) tail-site site))
                 (else #f))))
        (cond
      ;; 6. Static host method call (Class/method args*)
      ((eq? fop t0-kw-host-static)
       (t0-compile-host-static-call node fnode cctx env next-slot max-box tail?))
      ;; 6b. A protocol fn's own dispatch, (protocol-dispatchN "ns/P" "m" x args*),
      ;;     the body defprotocol gives each method: a per-site cache, as the
      ;;     compiled path's (calls.clj emit-pic-call). Every protocol fn a file
      ;;     defines is made here, so as a plain call each one resolved on every
      ;;     call a receiver that is not a record with its own impl. Ahead of
      ;;     7: protocol-dispatchN is a native op there too, cacheless.
      ((t0-protocol-dispatch-site fop fnode args)
       => (lambda (pm)
            (let* ((avec (t0-compile-args args cctx env next-slot max-box))
                   (restore? (and (not tail?) (t0-cctx-trace? cctx)))
                   (sw-slot (and restore? (t0-note-sw! cctx))))
              (t0-apply-proc (t0-pic-dispatch-proc (car pm) (cdr pm) (pvec-count args))
                             avec tail-site site sw-slot restore?))))
      ;; 7. clojure.core native op from jolt.op-registry
      ((and (eq? fop t0-kw-var)
            (let ((ns (t0-ir-get fnode t0-kw-ns))
                  (nm (t0-ir-get fnode t0-kw-name)))
              (and (string? ns) (string=? ns "clojure.core") (string? nm)
                   (let ((res (t0-native-op-resolve nm (if (pvec? args) (pvec-count args) 0))))
                     (and res (cons nm res))))))
       => (lambda (pair)
            (let* ((nm (car pair))
                   (resolved (cdr pair))
                   (nargs (if (pvec? args) (pvec-count args) 0))
                   (no-jolt? (hashtable-ref t0-no-jolt-call-ops nm #f))
                   (infallible? (hashtable-ref t0-infallible-ops nm #f))
                   (ts (and (not infallible?) tail-site)))
              (if (eq? resolved 'cmp1)
                  (let ((a0 (t0-compile-node (pvec-nth-d args 0 jolt-nil) cctx env next-slot max-box #f #f)))
                    (lambda (frame) (a0 frame) #t))
                  ;; Fuse tail (or infallible) 1-arg / const-operand 2-arg native op
                  ;; around a generic invoke into a single 16-byte `t0-sf-k-inv*` frame.
                  (or (and no-jolt? (or tail? infallible?) (fx=? nargs 1)
                           (t0-compile-fused-generic-invoke
                             (pvec-nth-d args 0 jolt-nil) cctx env next-slot max-box
                             ts resolved #f))
                      (and no-jolt? (or tail? infallible?) (fx=? nargs 2)
                           (let ((a0-nd (pvec-nth-d args 0 jolt-nil))
                                 (a1-nd (pvec-nth-d args 1 jolt-nil)))
                             (cond
                               ((and (pmap? a0-nd)
                                     (eq? (t0-ir-get a0-nd t0-kw-op) t0-kw-const)
                                     (not (and num? (t0-has-numeric-wrapper? a0-nd))))
                                (let ((c0 (t0-ir-get a0-nd t0-kw-val)))
                                  (t0-compile-fused-generic-invoke
                                    a1-nd cctx env next-slot max-box
                                    ts (lambda (v1) (resolved c0 v1)) #f)))
                               ((and (pmap? a1-nd)
                                     (eq? (t0-ir-get a1-nd t0-kw-op) t0-kw-const)
                                     (not (and num? (t0-has-numeric-wrapper? a1-nd))))
                                (let ((c1 (t0-ir-get a1-nd t0-kw-val)))
                                  (t0-compile-fused-generic-invoke
                                    a0-nd cctx env next-slot max-box
                                    ts (lambda (v0) (resolved v0 c1)) #f)))
                               (else #f))))
                      (let* ((avec (t0-compile-args args cctx env next-slot max-box))
                             (st (and (not infallible?) site))
                             (restore? (and (not tail?) (t0-cctx-trace? cctx) (not no-jolt?)))
                             (sw-slot (and restore? (t0-note-sw! cctx))))
                        (t0-apply-proc resolved avec ts st sw-slot restore?)))))))
      ;; 7b. Protocol method call site (JVM invokeinterface semantics: vtable
      ;;     fast path when the var holds the original protocol fn; direct-impl
      ;;     lookup by call-site generation under with-redefs / alter-var-root
      ;;     / defprotocol redefinition).
      ((and (eq? fop t0-kw-var)
            (pvec? args)
            (fx>=? (pvec-count args) 1)
            (let ((ns (t0-ir-get fnode t0-kw-ns))
                  (nm (t0-ir-get fnode t0-kw-name)))
              (and (string? ns) (string? nm)
                   (let ((pk (hc-protocol-call-key #f ns nm (pvec-count args))))
                     (and (pvec? pk) (list ns nm pk))))))
       => (lambda (info)
            (let* ((ns (car info))
                   (nm (cadr info))
                   (pk (caddr info))
                   (cell (t0-var-cell ns nm))
                   (avec (t0-compile-args args cctx env next-slot max-box))
                   (restore? (and (not tail?) (t0-cctx-trace? cctx)))
                   (sw-slot (and restore? (t0-note-sw! cctx))))
              (t0-compile-proto-invoke cell ns nm pk avec tail-site site sw-slot restore?))))
      ;; 8. Generic call (fn first, then args 0..n-1 left-to-right)
      (else
       (let* ((fn-fn (t0-compile-node fnode cctx env next-slot max-box #f #f))
              (avec (t0-compile-args args cctx env next-slot max-box))
              (n (vector-length avec))
              (self? (t0-direct-self-call? fnode cctx))
              (ts (and (not self?) tail-site))
              (restore? (and (not tail?) (t0-cctx-trace? cctx)
                             (not (and self? (t0-cctx-self-safe? cctx)))))
              (sw-slot (and restore? (t0-note-sw! cctx))))
         (cond
           (ts
            (case n
              ((0) (lambda (frame)
                     (let ((f (fn-fn frame)))
                       (set-virtual-register! 2 ts)
                       (if (procedure? f) (f) (jolt-invoke-t0 f)))))
              ((1) (let ((a0 (vector-ref avec 0)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)))
                         (set-virtual-register! 2 ts)
                         (if (procedure? f) (f v0) (jolt-invoke-t1 f v0))))))
              ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)))
                         (set-virtual-register! 2 ts)
                         (if (procedure? f) (f v0 v1) (jolt-invoke-t2 f v0 v1))))))
              ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                         (set-virtual-register! 2 ts)
                         (if (procedure? f) (f v0 v1 v2) (jolt-invoke-t3 f v0 v1 v2))))))
              ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                         (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                         (set-virtual-register! 2 ts)
                         (if (procedure? f) (f v0 v1 v2 v3) (jolt-invoke-t4 f v0 v1 v2 v3))))))
              (else
               (lambda (frame)
                 (let* ((f (fn-fn frame))
                        (vs (let loop ((i 0) (acc '()))
                              (if (fx<? i n)
                                  (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                                  (reverse acc)))))
                   (set-virtual-register! 2 ts)
                   (apply jolt-invoke f vs))))))
           (restore?
            (if sw-slot
                (case n
                  ((0) (lambda (frame) (t0-sfr-inv0 site (vector-ref frame sw-slot) (fn-fn frame))))
                  ((1) (let ((a0 (vector-ref avec 0)))
                         (lambda (frame)
                           (let* ((f (fn-fn frame)) (v0 (a0 frame)))
                             (t0-sfr-inv1 site (vector-ref frame sw-slot) f v0)))))
                  ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                         (lambda (frame)
                           (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)))
                             (t0-sfr-inv2 site (vector-ref frame sw-slot) f v0 v1)))))
                  ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                         (lambda (frame)
                           (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                             (t0-sfr-inv3 site (vector-ref frame sw-slot) f v0 v1 v2)))))
                  ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                             (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                         (lambda (frame)
                           (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                             (t0-sfr-inv4 site (vector-ref frame sw-slot) f v0 v1 v2 v3)))))
                  (else
                   (lambda (frame)
                     (let* ((f (fn-fn frame))
                            (vs (let loop ((i 0) (acc '()))
                                  (if (fx<? i n)
                                      (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                                      (reverse acc)))))
                       (t0-sfr-inv-n site (vector-ref frame sw-slot) f vs)))))
                (case n
                  ((0) (lambda (frame) (t0-sfr-inv0 site 0 (fn-fn frame))))
                  ((1) (let ((a0 (vector-ref avec 0)))
                         (lambda (frame)
                           (let* ((f (fn-fn frame)) (v0 (a0 frame)))
                             (t0-sfr-inv1 site 0 f v0)))))
                  ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                         (lambda (frame)
                           (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)))
                             (t0-sfr-inv2 site 0 f v0 v1)))))
                  ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                         (lambda (frame)
                           (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                             (t0-sfr-inv3 site 0 f v0 v1 v2)))))
                  ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                             (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                         (lambda (frame)
                           (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                             (t0-sfr-inv4 site 0 f v0 v1 v2 v3)))))
                  (else
                   (lambda (frame)
                     (let* ((f (fn-fn frame))
                            (vs (let loop ((i 0) (acc '()))
                                  (if (fx<? i n)
                                      (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                                      (reverse acc)))))
                       (t0-sfr-inv-n site 0 f vs)))))))
           (site
            (case n
              ((0) (lambda (frame) (t0-sf-inv0 site (fn-fn frame))))
              ((1) (let ((a0 (vector-ref avec 0)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)))
                         (t0-sf-inv1 site f v0)))))
              ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)))
                         (t0-sf-inv2 site f v0 v1)))))
              ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                         (t0-sf-inv3 site f v0 v1 v2)))))
              ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                         (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                         (t0-sf-inv4 site f v0 v1 v2 v3)))))
              (else
               (lambda (frame)
                 (let* ((f (fn-fn frame))
                        (vs (let loop ((i 0) (acc '()))
                              (if (fx<? i n)
                                  (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                                  (reverse acc)))))
                   (t0-sf-inv-n site f vs))))))
           (else
            (case n
              ((0) (lambda (frame)
                     (let ((f (fn-fn frame)))
                       (if (procedure? f) (f) (jolt-invoke-t0 f)))))
              ((1) (let ((a0 (vector-ref avec 0)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)))
                         (if (procedure? f) (f v0) (jolt-invoke-t1 f v0))))))
              ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)))
                         (if (procedure? f) (f v0 v1) (jolt-invoke-t2 f v0 v1))))))
              ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                         (if (procedure? f) (f v0 v1 v2) (jolt-invoke-t3 f v0 v1 v2))))))
              ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                         (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                     (lambda (frame)
                       (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                         (if (procedure? f) (f v0 v1 v2 v3) (jolt-invoke-t4 f v0 v1 v2 v3))))))
              (else
               (lambda (frame)
                 (let* ((f (fn-fn frame))
                        (vs (let loop ((i 0) (acc '()))
                              (if (fx<? i n)
                                  (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                                  (reverse acc)))))
                   (apply jolt-invoke f vs)))))))))))))

;; Extract an alist of (param-name . kind-kw) from an arity's :nhints or :ahints
;; (analyzer emits a pvec of [name kind] pairs; pmap also accepted).
(define (t0-hints->alist h)
  (cond
    ((pvec? h)
     (let ((n (pvec-count h)))
       (let loop ((i 0) (acc '()))
         (if (fx<? i n)
             (let ((pr (pvec-nth-d h i jolt-nil)))
               (if (and (pvec? pr) (fx>=? (pvec-count pr) 2))
                   (loop (fx+ i 1) (cons (cons (pvec-nth-d pr 0 jolt-nil)
                                               (pvec-nth-d pr 1 jolt-nil))
                                         acc))
                   (loop (fx+ i 1) acc)))
             (reverse acc)))))
    ((pmap? h)
     (pmap-fold h (lambda (k v acc) (cons (cons k v) acc)) '()))
    (else '())))

;; Apply parameter entry coercions (list of (slot . kind-kw)) left-to-right.
;; Route slow/throwing coercions through `t0-sf-call1` when `site` is present
;; so a ClassCastException preserves this fn's frame (matching compiled mode).
(define (t0-wrap-nhints nh-slots site inner-fn)
  (if (null? nh-slots)
      inner-fn
      (let* ((n (length nh-slots))
             (slots (make-vector n))
             (dbls  (make-vector n #f)))
        (let loop ((i 0) (xs nh-slots))
          (when (pair? xs)
            (vector-set! slots i (caar xs))
            (vector-set! dbls i (eq? (cdar xs) t0-kw-double))
            (loop (fx+ i 1) (cdr xs))))
        (if (fx=? n 1)
            (let ((s0 (vector-ref slots 0)))
              (if (vector-ref dbls 0)
                  (if site
                      (lambda (frame)
                        (let ((v (vector-ref frame s0)))
                          (unless (flonum? v)
                            (vector-set! frame s0 (t0-sf-call1 site jolt->fl v))))
                        (inner-fn frame))
                      (lambda (frame)
                        (let ((v (vector-ref frame s0)))
                          (unless (flonum? v) (vector-set! frame s0 (jolt->fl v))))
                        (inner-fn frame)))
                  (if site
                      (lambda (frame)
                        (let ((v (vector-ref frame s0)))
                          (unless (fixnum? v)
                            (vector-set! frame s0 (t0-sf-call1 site jolt->fx v))))
                        (inner-fn frame))
                      (lambda (frame)
                        (let ((v (vector-ref frame s0)))
                          (unless (fixnum? v) (vector-set! frame s0 (jolt->fx v))))
                        (inner-fn frame)))))
            (if site
                (lambda (frame)
                  (let t0-loop ((i 0))
                    (when (fx<? i n)
                      (let* ((s (vector-ref slots i))
                             (v (vector-ref frame s)))
                        (if (vector-ref dbls i)
                            (unless (flonum? v)
                              (vector-set! frame s (t0-sf-call1 site jolt->fl v)))
                            (unless (fixnum? v)
                              (vector-set! frame s (t0-sf-call1 site jolt->fx v)))))
                      (t0-loop (fx+ i 1))))
                  (inner-fn frame))
                (lambda (frame)
                  (let t0-loop ((i 0))
                    (when (fx<? i n)
                      (let* ((s (vector-ref slots i))
                             (v (vector-ref frame s)))
                        (if (vector-ref dbls i)
                            (unless (flonum? v) (vector-set! frame s (jolt->fl v)))
                            (unless (fixnum? v) (vector-set! frame s (jolt->fx v)))))
                      (t0-loop (fx+ i 1))))
                  (inner-fn frame)))))))

;; Validate ^doubles/^floats array-hinted params on arity entry & recur,
;; matching backend_scheme/lambda.clj's jolt-array-vec-of binding.
(define (t0-wrap-ahints ah-slots site body-fn)
  (if (null? ah-slots)
      body-fn
      (let ((svec (list->vector ah-slots))
            (n (length ah-slots)))
        (if site
            (lambda (frame)
              (let t0-loop ((i 0))
                (when (fx<? i n)
                  (t0-sf-call1 site jolt-array-vec-of (vector-ref frame (vector-ref svec i)))
                  (t0-loop (fx+ i 1))))
              (body-fn frame))
            (lambda (frame)
              (let t0-loop ((i 0))
                (when (fx<? i n)
                  (jolt-array-vec-of (vector-ref frame (vector-ref svec i)))
                  (t0-loop (fx+ i 1))))
              (body-fn frame))))))

(define (t0-compile-arity arity cctx cap-env fn-name self-slot pbase once-mask once-slot single? nc once?)
  (let* ((nh-alist (t0-hints->alist (t0-ir-get arity t0-kw-nhints)))
         (ah-alist (t0-hints->alist (t0-ir-get arity t0-kw-ahints)))
         (rn       (t0-ir-get arity t0-kw-ret-nhint))
         (params   (t0-ir-get arity t0-kw-params))
         (nf       (if (pvec? params) (pvec-count params) 0))
         (rest-nm  (t0-ir-get arity t0-kw-rest))
         (variadic? (string? rest-nm))
         (body-nd (t0-ir-get arity t0-kw-body))
         (body-tail? (not (or (eq? rn t0-kw-double) (eq? rn t0-kw-long))))
         (arity-site (and (or (pair? nh-alist) (pair? ah-alist) (not body-tail?))
                          (t0-make-site cctx arity)))
         (trace? (t0-cctx-trace? cctx))
         (self-rec? (t0-self-recur? body-nd))
         ;; Single-arity fixed 1-arg fn with no captures/self/hints/recur/frame-slots/sw-slot:
         ;; pass the single argument directly as `frame` (zero heap allocation per call).
         (scalar-frame?
          (and single? (not variadic?) (fx=? nf 1) (fxzero? nc)
               (not self-slot) (not once?)
               (null? nh-alist) (null? ah-alist)
               (not self-rec?)
               (let ((p0 (pvec-nth-d params 0 jolt-nil)))
                 (and (string? p0)
                      (t0-scalar-expr-ok? body-nd p0 trace?
                                          (t0-cctx-self-safe? cctx)
                                          (t0-cctx-fn-self cctx)
                                          (t0-cctx-fn-def-fqn cctx)
                                          body-tail? #t (t0-cctx-num? cctx)))))))
    (if scalar-frame?
        (let* ((p0 (pvec-nth-d params 0 jolt-nil))
               (li (make-t0-linfo #f 0 #f))
               (prev-li (t0-cctx-linfo cctx))
               (prev-sw (t0-cctx-sw-slot cctx))
               (prev-swu (t0-cctx-sw-used cctx))
               (_ (begin
                    (t0-cctx-linfo-set! cctx li)
                    (t0-cctx-sw-slot-set! cctx #f)
                    (t0-cctx-sw-used-set! cctx #f)))
               (raw-body (t0-compile-node body-nd cctx (list (cons p0 'scalar))
                                          0 (box 0) #f body-tail?))
               (_ (begin
                    (t0-cctx-linfo-set! cctx prev-li)
                    (t0-cctx-sw-slot-set! cctx prev-sw)
                    (t0-cctx-sw-used-set! cctx prev-swu)))
               (t0-entry-fn
                (cond
                  ((eq? rn t0-kw-double)
                   (if arity-site
                       (lambda (frame)
                         (let ((r (raw-body frame)))
                           (if (flonum? r) r (t0-sf-call1 arity-site jolt->fl r))))
                       (lambda (frame)
                         (let ((r (raw-body frame)))
                           (if (flonum? r) r (jolt->fl r))))))
                  ((eq? rn t0-kw-long)
                   (if arity-site
                       (lambda (frame)
                         (let ((r (raw-body frame)))
                           (if (fixnum? r) r (t0-sf-call1 arity-site jolt->fx-ret r))))
                       (lambda (frame)
                         (let ((r (raw-body frame)))
                           (if (fixnum? r) r (jolt->fx-ret r))))))
                  (else raw-body))))
          (make-t0-arity-spec 1 #f 0 -1 t0-entry-fn))
        (let* ((env0 (if self-slot (cons (cons fn-name self-slot) cap-env) cap-env))
               (env1 (let loop ((i 0) (e env0))
                       (if (fx<? i nf)
                           (loop (fx+ i 1) (cons (cons (pvec-nth-d params i jolt-nil) (fx+ pbase i)) e))
                           e)))
               (env2 (if variadic? (cons (cons rest-nm (fx+ pbase nf)) env1) env1))
               (n-params (if variadic? (fx+ nf 1) nf))
               (init-slot (fx+ pbase n-params))
               (sw-slot (and trace? init-slot))
               (sw-used (and trace? (box #f)))
               (body-slot (if trace? (fx+ init-slot 1) init-slot))
               (max-box (box init-slot))
               (body-cell (box #f))
               ;; Clear loop-body locals from `body-slot` (after `sw-slot`), never
               ;; touching `sw-slot` on fn-level `recur`.
               (rtarget (make-t0-recur-target pbase n-params body-cell body-slot 0))
               ;; Collect hinted param slots in left-to-right parameter order.
               (nh-slots
                (if (null? nh-alist)
                    '()
                    (let loop ((i 0) (acc '()))
                      (if (fx<? i nf)
                          (let* ((pnm (pvec-nth-d params i jolt-nil))
                                 (pr (assoc pnm nh-alist)))
                            (if (and pr (or (eq? (cdr pr) t0-kw-double) (eq? (cdr pr) t0-kw-long)))
                                (loop (fx+ i 1) (cons (cons (fx+ pbase i) (cdr pr)) acc))
                                (loop (fx+ i 1) acc)))
                          (reverse acc)))))
               (ah-slots
                (if (null? ah-alist)
                    '()
                    (let loop ((i 0) (acc '()))
                      (if (fx<? i nf)
                          (let* ((pnm (pvec-nth-d params i jolt-nil))
                                 (pr (assoc pnm ah-alist)))
                            (if (and pr (or (eq? (cdr pr) t0-kw-doubles) (eq? (cdr pr) t0-kw-floats)))
                                (loop (fx+ i 1) (cons (fx+ pbase i) acc))
                                (loop (fx+ i 1) acc)))
                          (reverse acc)))))
               ;; Run backward liveness over this arity's body. If the arity self-recurs
               ;; (a :recur targeting its own params), outer capture/self slots < pbase
               ;; read anywhere in the body stay live across iterations.
               (body-live (if (and self-rec? (fx>? pbase 0))
                              (t0-outer-slot-uses body-nd env2 pbase)
                              0))
               (li (make-t0-linfo #f (if self-rec? 0 once-mask) (if self-rec? #f once-slot)))
               (live-entry (t0-analyze-liveness body-nd env2 body-slot body-live li))
               ;; Clear any unused parameter slots right on entry (after nhints/ahints
               ;; validation, before the body runs) so ignored args never stay pinned.
               (param-mask (t0-slot-range-mask pbase n-params))
               (unused-params (bitwise-and param-mask (bitwise-not live-entry)))
               (prev-li (t0-cctx-linfo cctx))
               (prev-sw (t0-cctx-sw-slot cctx))
               (prev-swu (t0-cctx-sw-used cctx))
               (_ (begin
                    (t0-cctx-linfo-set! cctx li)
                    (t0-cctx-sw-slot-set! cctx sw-slot)
                    (t0-cctx-sw-used-set! cctx sw-used)))
               (raw-body0 (t0-compile-node body-nd cctx env2 body-slot max-box rtarget body-tail?))
               (_ (begin
                    (t0-cctx-linfo-set! cctx prev-li)
                    (t0-cctx-sw-slot-set! cctx prev-sw)
                    (t0-cctx-sw-used-set! cctx prev-swu)))
               (need-sw? (and sw-used (unbox sw-used)))
               (_ (when need-sw? (t0-bump-max! max-box (fx+ sw-slot 1))))
               (raw-body (t0-wrap-clear-before unused-params raw-body0))
               (body-fn (t0-wrap-ahints ah-slots arity-site raw-body))
               ;; Entry wrapper: first-entry :nhints coercions + outer :ret-nhint coercion.
               ;; `recur` jumps to body-cell (body-fn) directly, skipping entry coercions
               ;; and keeping tail recursion O(1) stack even with :ret-nhint.
               (with-nh (t0-wrap-nhints nh-slots arity-site body-fn))
               (t0-entry-fn0
                (cond
                  ((eq? rn t0-kw-double)
                   (if arity-site
                       (lambda (frame)
                         (let ((r (with-nh frame)))
                           (if (flonum? r) r (t0-sf-call1 arity-site jolt->fl r))))
                       (lambda (frame)
                         (let ((r (with-nh frame)))
                           (if (flonum? r) r (jolt->fl r))))))
                  ((eq? rn t0-kw-long)
                   (if arity-site
                       (lambda (frame)
                         (let ((r (with-nh frame)))
                           (if (fixnum? r) r (t0-sf-call1 arity-site jolt->fx-ret r))))
                       (lambda (frame)
                         (let ((r (with-nh frame)))
                           (if (fixnum? r) r (jolt->fx-ret r))))))
                  (else with-nh)))
               (t0-entry-fn
                (if need-sw?
                    ;; Read vreg 2 once at entry and unbox a boxed tail-site pair so
                    ;; non-tail calls inside this clause restore this value afterward
                    ;; (matching backend_scheme/lambda.clj site-entry).
                    (lambda (frame)
                      (let ((s (virtual-register 2)))
                        (if (box? s)
                            (let ((p (unbox s)))
                              (set-virtual-register! 2 p)
                              (vector-set! frame sw-slot p))
                            (vector-set! frame sw-slot s)))
                      (t0-entry-fn0 frame))
                    t0-entry-fn0)))
          (set-box! body-cell body-fn)
          ;; a fixed arity's own recur moves to the compiled fn (t0-fn-osr-wrap)
          (let ((rc (t0-recur-cells)))
            (when (and rc self-rec? (not variadic?))
              (set-box! rc (cons (vector body-cell pbase n-params) (unbox rc)))))
          (make-t0-arity-spec nf variadic? pbase (unbox max-box) t0-entry-fn)))))

(define (t0-compile-fn node cctx env)
  (let* ((free-names (t0-ir-get node t0-kw-free-names))
         (arities (t0-ir-get node t0-kw-arities))
         (fn-name (t0-ir-get node t0-kw-name))
         (has-self? (string? fn-name))
         (cls (let ((c (t0-ir-get node t0-kw-class)))
                (and (string? c) c)))
         (def-info0 (t0-cctx-def-info cctx))
         ;; def-info0 is #(ns nm reg-key reg-rec def-init-match?) when this :fn
         ;; is the direct :init of a :def. Clear immediately so nested :fn nodes
         ;; do not inherit it.
         (def-init? (and def-info0 (vector-ref def-info0 4)))
         (source-reg? (t0-cctx-source-reg? cctx))
         (qname (and has-self? def-init? source-reg?
                     (or (vector-ref def-info0 2)
                         (string-append (t0-munge-name (vector-ref def-info0 0))
                                        "/" (t0-munge-name fn-name)))))
         (fnsrc-ns (t0-cctx-fnsrc-ns cctx))
         (fnsrc-nm (and (not def-init?)
                        (not (jolt-nil? (t0-ir-get node t0-kw-src-form)))
                        (string? fnsrc-ns)
                        (not (t0-fnsrc-system-ns? fnsrc-ns))
                        (let* ((sn (t0-ir-get node t0-kw-src-ns))
                               (src-ns (if (string? sn) sn fnsrc-ns)))
                          (and (string? src-ns)
                               (or (eq? src-ns fnsrc-ns)
                                   (not (t0-fnsrc-system-ns? src-ns)))
                               (t0-next-fnsrc-name cctx (and has-self? fn-name))))))
         (fn-site (and has-self?
                       (or qname fnsrc-nm (t0-munge-name fn-name))))
         (fn-frame (or fn-site fnsrc-nm))
         (fn-rec (and def-info0 has-self? (vector-ref def-info0 3)))
         (fn-def-fqn (and def-info0 (cons (vector-ref def-info0 0)
                                          (vector-ref def-info0 1)))))
    (when def-info0 (t0-cctx-def-info-set! cctx #f))
    (unless (and (pvec? free-names) (pvec? arities) (fx>? (pvec-count arities) 0))
      (t0-punt! cctx 'unsupported-op 'fn))
    (when (and fnsrc-nm cls)
      (t0-cctx-fn-classes-set! cctx (cons (cons fnsrc-nm cls) (t0-cctx-fn-classes cctx))))
    ;; Resolve free names in the enclosing env for flat by-value capture.
    ;; Boxed `:letrec` locals copy the shared box reference into `caps` and
    ;; stay tagged as boxed in `cap-env`.
    (let* ((nc (pvec-count free-names))
           (cap-slots (if (fxzero? nc) t0-empty-frame (make-vector nc)))
           (cap-env
            (let loop ((i 0) (ce '()))
              (if (fx<? i nc)
                  (let* ((nm (pvec-nth-d free-names i jolt-nil))
                         (entry (t0-env-lookup env nm)))
                    (unless (and entry (or (fixnum? entry) (pair? entry)))
                      (t0-punt! cctx 'unsupported-op 'fn))
                    (if (pair? entry)
                        (begin
                          (vector-set! cap-slots i (car entry))
                          (loop (fx+ i 1) (cons (cons nm (cons i #t)) ce)))
                        (begin
                          (vector-set! cap-slots i entry)
                          (loop (fx+ i 1) (cons (cons nm i) ce)))))
                  ce)))
           (na (pvec-count arities))
           (single? (fx=? na 1))
           (once? (and (fx>? nc 0) (jolt-truthy? (t0-ir-get node t0-kw-once))))
           (single-self-rec? (and once? single?
                                  (let ((a0 (pvec-nth-d arities 0 jolt-nil)))
                                    (and (pmap? a0)
                                         (t0-self-recur? (t0-ir-get a0 t0-kw-body))))))
           (uses-self? (and has-self? (t0-fn-uses-self? arities fn-name)))
           (self-slot (and uses-self? nc))
           (after-self (if self-slot (fx+ nc 1) nc))
           ;; Single-arity non-self-recurring ^:once fns store their caps vector
           ;; at once-slot so last-use sites clear caps[i] directly; multi-arity
           ;; ^:once fns clear all caps on entry ('entry).
           (once-slot (and once? single? (not single-self-rec?) after-self))
           (once-mode (cond
                        ((not once?) #f)
                        ((not single?) 'entry)
                        (single-self-rec? 'self-recur)
                        (else once-slot)))
           (once-mask (if once-slot (t0-slot-range-mask 0 nc) 0))
           (pbase (if once-slot (fx+ after-self 1) after-self))
           (self-safe? (and (t0-cctx-trace? cctx)
                            (or has-self? def-init?)
                            (t0-fn-self-safe? arities (and has-self? fn-name) fn-def-fqn
                                              (t0-cctx-num? cctx))))
           (prev-armed (t0-cctx-armed cctx))
           (prev-site (t0-cctx-fn-site cctx))
           (prev-frame (t0-cctx-fn-frame cctx))
           (prev-rec (t0-cctx-fn-rec cctx))
           (prev-self (t0-cctx-fn-self cctx))
           (prev-fqn (t0-cctx-fn-def-fqn cctx))
           (prev-ss (t0-cctx-self-safe? cctx))
           (prev-kp (t0-cctx-known-procs cctx))
           (prev-line (t0-cctx-cur-line cctx))
           (prev-def-site (t0-cctx-fn-def-site cctx))
           (prev-ln-ln (t0-cctx-fn-ln-site-ln cctx))
           (prev-ln-site (t0-cctx-fn-ln-site cctx))
           (prev-in-fn (t0-cctx-in-fn? cctx))
           (_ (begin
                (t0-cctx-in-fn?-set! cctx #t)
                ;; Analyzer never stamps :eval-site inside a :fn body (:here is :fn).
                (t0-cctx-armed-set! cctx #f)
                (t0-cctx-fn-site-set! cctx fn-site)
                (t0-cctx-fn-frame-set! cctx fn-frame)
                (t0-cctx-fn-rec-set! cctx fn-rec)
                (t0-cctx-fn-self-set! cctx (and has-self? fn-name))
                (t0-cctx-fn-def-fqn-set! cctx fn-def-fqn)
                (t0-cctx-self-safe?-set! cctx self-safe?)
                (t0-cctx-cur-line-set! cctx #f)
                (t0-cctx-fn-def-site-set! cctx #f)
                (t0-cctx-fn-ln-site-ln-set! cctx #f)
                (t0-cctx-fn-ln-site-set! cctx #f)
                (when (and has-self? fn-site)
                  (t0-cctx-known-procs-set! cctx (cons (cons fn-name fn-site) prev-kp)))))
           (ltvs0 (t0-cctx-pinned-ltvs cctx))
           (rcells (box '()))
           (specs
            (parameterize ((t0-recur-cells rcells))
              (let loop ((i 0) (acc '()))
                (if (fx<? i na)
                    (loop (fx+ i 1)
                          (cons (t0-compile-arity (pvec-nth-d arities i jolt-nil)
                                                  cctx cap-env fn-name self-slot pbase
                                                  once-mask once-slot single? nc once?)
                                acc))
                    (reverse acc)))))
           (_ (begin
                (t0-cctx-armed-set! cctx prev-armed)
                (t0-cctx-fn-site-set! cctx prev-site)
                (t0-cctx-fn-frame-set! cctx prev-frame)
                (t0-cctx-fn-rec-set! cctx prev-rec)
                (t0-cctx-fn-self-set! cctx prev-self)
                (t0-cctx-fn-def-fqn-set! cctx prev-fqn)
                (t0-cctx-self-safe?-set! cctx prev-ss)
                (t0-cctx-known-procs-set! cctx prev-kp)
                (t0-cctx-cur-line-set! cctx prev-line)
                (t0-cctx-fn-def-site-set! cctx prev-def-site)
                (t0-cctx-fn-ln-site-ln-set! cctx prev-ln-ln)
                (t0-cctx-fn-ln-site-set! cctx prev-ln-site)
                (t0-cctx-in-fn?-set! cctx prev-in-fn)))
           ;; compiled once hot (t0-tierup!)
           (tier (let ((def? (and def-init? fn-def-fqn #t))
                       (boxed (let ((v (make-vector nc #f)))
                                (for-each (lambda (e) (when (pair? (cdr e)) (vector-set! v (cadr e) #t)))
                                          cap-env)
                                (and (exists (lambda (b) b) (vector->list v)) v))))
                   ;; a load-time-value ran once, here: compiled, it would run
                   ;; again (one a tier-up may repeat pins nothing, t0-repeatable-ltv?)
                   (and (eq? ltvs0 (t0-cctx-pinned-ltvs cctx))
                   (t0-make-tier node
                                 (if def?
                                     (car fn-def-fqn)
                                     (let ((sn (t0-ir-get node t0-kw-src-ns)))
                                       (if (string? sn) sn (t0-cctx-ns cctx))))
                                 (and def? (cdr fn-def-fqn))
                                 free-names boxed once?
                                 (and uses-self? (t0-fn-uses-self? arities fn-name #t) fn-name)
                                 ;; the specializer's owner rule (lambda.clj
                                 ;; psite-owner-for): a form's outermost literal,
                                 ;; closed over nothing, not a def's own init
                                 (and fnsrc-nm (not prev-in-fn) (fxzero? nc) (not def-init?)
                                      fnsrc-nm)))))
           (specs (if tier (map (lambda (a) (t0-heat-arity tier a)) specs) specs))
           (_ (when (and tier (not once?) (or self-slot (not (t0-tier-self tier))))
                (for-each (lambda (c)
                            (let ((cell (vector-ref c 0)))
                              (set-box! cell (t0-fn-osr-wrap tier (unbox cell) (vector-ref c 1)
                                                             (vector-ref c 2) self-slot nc))))
                          (unbox rcells))))
           ;; Compute arity bitmask, variadic fixed count, and multi-arity table.
           (mask 0)
           (vfixed #f)
           (max-fixed -1)
           (var-spec #f))
      (for-each
        (lambda (a)
          (let ((nf (t0-arity-spec-n-fixed a)))
            (if (t0-arity-spec-variadic? a)
                (begin
                  (set! mask (bitwise-ior mask (- (bitwise-arithmetic-shift-left 1 nf))))
                  (set! vfixed nf)
                  (set! var-spec a))
                (begin
                  (set! mask (bitwise-ior mask (bitwise-arithmetic-shift-left 1 nf)))
                  (when (fx>? nf max-fixed) (set! max-fixed nf))))))
        specs)
      (let* ((fixed-vec
              (if single?
                  #f
                  (let ((fv (make-vector (fx+ max-fixed 1) #f)))
                    (for-each
                      (lambda (a)
                        (unless (t0-arity-spec-variadic? a)
                          (vector-set! fv (t0-arity-spec-n-fixed a) a)))
                      specs)
                    fv)))
             (fspec (make-t0-fn-spec mask vfixed self-slot once-mode single?
                                     (and single? (car specs))
                                     fixed-vec var-spec cls #f
                                     (and fnsrc-nm
                                          (vector fnsrc-nm (t0-src-form (t0-ir-get node t0-kw-src-form))
                                                  (let ((sn (t0-ir-get node t0-kw-src-ns)))
                                                    (if (string? sn) sn fnsrc-ns))
                                                  free-names
                                                  (let ((bx (make-vector nc #f)))
                                                    (for-each (lambda (e)
                                                                (when (pair? (cdr e))
                                                                  (vector-set! bx (cadr e) #t)))
                                                              cap-env)
                                                    bx)))
                                     tier))
             (t0-base-fn
              ;; Specialize by-value capture copy at closure creation time.
              (case nc
                ((0) (lambda (frame) (t0-instantiate-fn fspec t0-empty-frame)))
                ((1) (let ((s0 (vector-ref cap-slots 0)))
                       (lambda (frame) (t0-instantiate-fn fspec (vector (vector-ref frame s0))))))
                ((2) (let ((s0 (vector-ref cap-slots 0)) (s1 (vector-ref cap-slots 1)))
                       (lambda (frame)
                         (t0-instantiate-fn fspec (vector (vector-ref frame s0)
                                                          (vector-ref frame s1))))))
                ((3) (let ((s0 (vector-ref cap-slots 0)) (s1 (vector-ref cap-slots 1))
                           (s2 (vector-ref cap-slots 2)))
                       (lambda (frame)
                         (t0-instantiate-fn fspec (vector (vector-ref frame s0)
                                                          (vector-ref frame s1)
                                                          (vector-ref frame s2))))))
                ((4) (let ((s0 (vector-ref cap-slots 0)) (s1 (vector-ref cap-slots 1))
                           (s2 (vector-ref cap-slots 2)) (s3 (vector-ref cap-slots 3)))
                       (lambda (frame)
                         (t0-instantiate-fn fspec (vector (vector-ref frame s0)
                                                          (vector-ref frame s1)
                                                          (vector-ref frame s2)
                                                          (vector-ref frame s3))))))
                (else
                 (lambda (frame)
                   (let ((caps (make-vector nc)))
                     (let t0-loop ((i 0))
                       (when (fx<? i nc)
                         (vector-set! caps i (vector-ref frame (vector-ref cap-slots i)))
                         (t0-loop (fx+ i 1))))
                     (t0-instantiate-fn fspec caps))))))
             (enclosing-li (t0-cctx-linfo cctx))
             (dead-mask (or (t0-linfo-ref enclosing-li node) 0)))
        (if (zero? dead-mask)
            t0-base-fn
            (t0-wrap-clear-after dead-mask
                                 (t0-linfo-once-mask enclosing-li)
                                 (t0-linfo-once-slot enclosing-li)
                                 t0-base-fn))))))

(define t0-lazy-mu (make-mutex))
;; :lazy-fn node -> the passes its body needs, as the load's prescan found
;; them (t0-prescan), for its compile to keep (under t0-lazy-mu)
(define t0-lazy-pass-modes (make-weak-eq-hashtable))

;; Full analysis has already resolved and checked the body. Only passes, Tier-0
;; construction, and the ordinary hot-tier source pack wait for the first call.
(define (t0-compile-lazy-fn node cctx env)
  (let* ((fn-node (t0-ir-get node t0-kw-fn))
         (arities (and (pmap? fn-node) (t0-ir-get fn-node t0-kw-arities)))
         (cls (let ((c (and (pmap? fn-node) (t0-ir-get fn-node t0-kw-class))))
                (and (string? c) c)))
         (ns (t0-cctx-ns cctx))
         (def-info (t0-cctx-def-info cctx))
         (trace? (t0-cctx-trace? cctx))
         (source-reg? (t0-cctx-source-reg? cctx))
         (fnsrc-ns (t0-cctx-fnsrc-ns cctx))
         (fnsrc-def (t0-cctx-fnsrc-def cctx))
         (dyn (t0-site-dyn))
         (epoch jolt-resolve-epoch)
         (mask 0)
         (vfixed #f))
    (unless (and (pmap? fn-node)
                 (eq? (t0-ir-get fn-node t0-kw-op) t0-kw-fn)
                 (pvec? arities) (fx>? (pvec-count arities) 0))
      (t0-punt! cctx 'unsupported-op 'lazy-fn))
    (for-each
      (lambda (a)
        (let ((params (and (pmap? a) (t0-ir-get a t0-kw-params))))
          (unless (pvec? params) (t0-punt! cctx 'unsupported-op 'lazy-fn))
          (let ((nf (pvec-count params)))
            (if (string? (t0-ir-get a t0-kw-rest))
                (begin
                  (set! mask (bitwise-ior mask (- (bitwise-arithmetic-shift-left 1 nf))))
                  (set! vfixed nf))
                (set! mask (bitwise-ior mask (bitwise-arithmetic-shift-left 1 nf)))))))
      (if (pvec? arities)
          (let loop ((i 0) (acc '()))
            (if (fx<? i (pvec-count arities))
                (loop (fx+ i 1) (cons (pvec-nth-d arities i jolt-nil) acc))
                (reverse acc)))
          '()))
    (let ((body (t0-pack-lazy-body fn-node))
          (cells (t0-pin-var-cells fn-node))
          (pass-mode (jolt-with-mutex t0-lazy-mu
                       (let ((m (hashtable-ref t0-lazy-pass-modes node 'unknown)))
                         (hashtable-delete! t0-lazy-pass-modes node)
                         m))))
     (lambda (frame)
      (let* ((fspec (make-t0-fn-spec mask vfixed #f #f #f #f #f #f cls #f #f #f))
             (site (make-t0-lazy-site 'cold #f body pass-mode cells ns dyn epoch def-info
                                      trace? source-reg? fnsrc-ns fnsrc-def))
             (w (make-arity-wrapper-procedure
                  (lambda args (apply (t0-materialize-lazy! site) args))
                  mask (make-t0-fn-data fspec t0-empty-frame))))
        (t0-lazy-site-wrapper-set! site w)
        (when vfixed (jolt-register-variadic! vfixed w))
        (jolt-with-mutex t0-stats-mu
          (set! t0-stat-lazy-created (+ t0-stat-lazy-created 1)))
        w)))))

;; The body a deferred fn keeps until its first call: the IR as analyzed, each
;; :src-form packed now, as the eager compile packs it (t0-make-tier), so what
;; stays behind is the IR and the packed source -- not the reader's forms, nor
;; the expansion log packing reads. A literal Tier-0 may build a constant from
;; is packed as the very form (t0-pack-keep), for a tier-up to find its
;; constant by (t0-live-consts), as it would had the constant been built first.
(define (t0-pack-lazy-body fn-node)
  (let ((keep (make-eq-hashtable)))
    (t0-reduce-lit-forms-fn (lambda (acc f) (hashtable-set! keep f #t) acc) #f fn-node)
    (t0-encode-ir
      (parameterize ((t0-pack-keep keep))
        (t0-map-src-forms-fn t0-pack-src fn-node)))))

;; --- a deferred body's IR, compact ------------------------------------------
;; The analyzed IR is maps and vectors, and an uncalled fn keeps it until its
;; first call: a small map costs a record and a slot vector, ~100 bytes for a
;; three-key node. Kept instead, a map is one Scheme vector, #(shape v ...),
;; its keys in a shape shared by every map with the same keys in the same
;; order, and a vector #(t0-ir-vec-tag e ...); the first call builds the maps
;; and vectors back, equal and in the same order. Only array-mode maps and
;; vectors without metadata are made compact; any other value is kept as it is,
;; and so is everything under the keys that hold data rather than IR (a
;; constant's value, a literal's form, a quoted form, metadata, the source and
;; the env it is analyzed in again). A node reached twice is kept once and
;; built back once, so the IR's sharing survives.
(define-record-type t0-ir-shape (fields keys) (nongenerative jolt-t0-ir-shape-v1))
(define t0-ir-vec-tag (string->uninterned-symbol "t0-ir-vec"))
(define t0-ir-shapes (make-eq-hashtable))   ; key -> (shape-or-#f . next level)
(define t0-ir-shape-mu (make-mutex))
(define t0-ir-data-keys
  (map (lambda (k) (keyword #f k)) '("val" "form" "lit-form" "src-form" "reenv" "meta")))

(define (t0-ir-shape-of root n)
  (jolt-with-mutex t0-ir-shape-mu
    (let loop ((i 0) (level t0-ir-shapes) (cell #f))
      (if (fx=? i n)
          (or (car cell)
              (let ((keys (make-vector n)))
                (do ((j 0 (fx+ j 1))) ((fx=? j n)) (vector-set! keys j (vector-ref root (fx* 2 j))))
                (let ((shape (make-t0-ir-shape keys)))
                  (set-car! cell shape)
                  shape)))
          (let* ((k (vector-ref root (fx* 2 i)))
                 (c (or (hashtable-ref level k #f)
                        (let ((c (cons #f (make-eq-hashtable))))
                          (hashtable-set! level k c)
                          c))))
            (loop (fx+ i 1) (cdr c) c))))))

(define (t0-encode-ir x)
  (let* ((memo (make-eq-hashtable))
         (shared? #f))
    (define (seen x build)
      (let ((v (hashtable-ref memo x #f)))
        (if v
            (begin (set! shared? #t) v)
            (let ((v (build)))
              (hashtable-set! memo x v)
              v))))
    (define (enc x)
      (cond
        ((and (pmap? x) (vector? (pmap-root x)) (jolt-nil? (pmap-meta x))
              (fx>? (pmap-cnt x) 0))
         (seen x
           (lambda ()
             (let* ((root (pmap-root x))
                    (n (pmap-cnt x))
                    (out (make-vector (fx+ n 1))))
               (vector-set! out 0 (t0-ir-shape-of root n))
               (do ((i 0 (fx+ i 1))) ((fx=? i n) out)
                 (let ((k (vector-ref root (fx* 2 i)))
                       (v (vector-ref root (fx+ (fx* 2 i) 1))))
                   (vector-set! out (fx+ i 1) (if (memq k t0-ir-data-keys) v (enc v)))))))))
        ((and (pvec? x) (not (pvec-ent x)) (jolt-nil? (pvec-meta x)) (fx>? (pvec-cnt x) 0))
         (seen x
           (lambda ()
             (let* ((v (pvec-v x))
                    (n (vector-length v))
                    (out (make-vector (fx+ n 1))))
               (vector-set! out 0 t0-ir-vec-tag)
               (do ((i 0 (fx+ i 1))) ((fx=? i n) out)
                 (vector-set! out (fx+ i 1) (enc (vector-ref v i))))))))
        (else x)))
    (let ((out (enc x)))
      ;; kept with whether any node is reached twice: one that is not is built
      ;; back without a table to share by
      (cons shared? out))))

(define (t0-decode-ir enc)
  (let ((memo (and (car enc) (make-eq-hashtable))))
    (let dec ((x (cdr enc)))
      (if (and (vector? x) (fx>? (vector-length x) 0))
          (let ((h (vector-ref x 0)))
            (cond
              ((and memo (hashtable-ref memo x #f)) => (lambda (v) v))
              ((t0-ir-shape? h)
               (let* ((keys (t0-ir-shape-keys h))
                      (n (vector-length keys))
                      (slots (make-vector (fx* 2 n))))
                 (do ((i 0 (fx+ i 1))) ((fx=? i n))
                   (vector-set! slots (fx* 2 i) (vector-ref keys i))
                   (vector-set! slots (fx+ (fx* 2 i) 1) (dec (vector-ref x (fx+ i 1)))))
                 (let ((m (make-pmap slots n)))
                   (when memo (hashtable-set! memo x m))
                   m)))
              ((eq? h t0-ir-vec-tag)
               (let* ((n (fx- (vector-length x) 1))
                      (v (make-vector n)))
                 (do ((i 0 (fx+ i 1))) ((fx=? i n))
                   (vector-set! v i (dec (vector-ref x (fx+ i 1)))))
                 (let ((p (make-pvec v)))
                   (when memo (hashtable-set! memo x p))
                   p)))
              (else x)))
          x))))

(define (t0-compile-def node cctx env next-slot max-box)
  (let* ((ns (t0-ir-get node t0-kw-ns))
         (nm (t0-ir-get node t0-kw-name))
         (no-init? (jolt-truthy? (t0-ir-get node t0-kw-no-init)))
         (meta-map (t0-ir-get node t0-kw-meta))
         (meta-expr (t0-ir-get node t0-kw-meta-expr))
         (has-meta-expr? (not (jolt-nil? meta-expr)))
         (has-meta? (or has-meta-expr?
                        (and (pmap? meta-map) (fx>? (pmap-cnt meta-map) 0))))
         (tok (t0-ir-get node t0-kw-inline-token))
         (has-tok? (string? tok))
         (trace? (t0-cctx-trace? cctx))
         (source-reg? (t0-cctx-source-reg? cctx))
         (pos (t0-ir-get node t0-kw-pos))
         (init-nd (and (not no-init?) (t0-ir-get node t0-kw-init)))
         (init-op (and (pmap? init-nd) (t0-ir-get init-nd t0-kw-op)))
         (init-is-fn? (or (eq? init-op t0-kw-fn) (eq? init-op t0-kw-lazy-fn)))
         (init-fn-nd (if (eq? init-op t0-kw-lazy-fn)
                         (t0-ir-get init-nd t0-kw-fn)
                         init-nd))
         (init-nm (and init-is-fn? (t0-ir-get init-fn-nd t0-kw-name)))
         (def-init-match? (and init-is-fn?
                               (or (not (string? init-nm))
                                   (and (string? nm) (string=? init-nm nm)))))
         (reg-src? (and (or trace? source-reg?)
                        init-is-fn? (string? init-nm) (pmap? pos)
                        (string? ns) (string? nm)))
         (reg-key (and reg-src?
                       (if source-reg?
                           (string-append (t0-munge-name ns) "/" (t0-munge-name init-nm))
                           (t0-munge-name init-nm))))
         (reg-file (and reg-src?
                        (let ((f (t0-ir-get pos hc-kw-file)))
                          (if (string? f) f jolt-nil))))
         (reg-line (and reg-src?
                        (let ((l (t0-ir-get pos t0-kw-line)))
                          (if (fixnum? l) l 0))))
         (reg-rec (and reg-src? (vector ns nm reg-file reg-line)))
         (prev-fnsrc-ns (t0-cctx-fnsrc-ns cctx))
         (prev-fnsrc-def (t0-cctx-fnsrc-def cctx))
         (prev-fnsrc-cnt (t0-cctx-fnsrc-cnt cctx))
         (prev-callsites (t0-cctx-callsites cctx))
         (prev-def (t0-cctx-def-info cctx)))
    (when (string? ns) (t0-cctx-fnsrc-ns-set! cctx ns))
    (t0-cctx-fnsrc-def-set! cctx (and (string? nm) nm))
    (t0-cctx-fnsrc-cnt-set! cctx (box 0))
    (t0-cctx-callsites-set! cctx (and trace? '()))
    (let* ((init-fn
            (if no-init?
                #f
                (begin
                  (t0-cctx-def-info-set!
                    cctx
                    (and init-is-fn? (string? ns) (string? nm)
                         (vector ns nm reg-key reg-rec def-init-match?)))
                  (let ((r (t0-compile-node init-nd cctx env next-slot max-box #f #f)))
                    (t0-cctx-def-info-set! cctx #f)
                    r))))
           (t0-meta-fn
            (cond
              (has-meta-expr?
               (t0-compile-node meta-expr cctx env next-slot max-box #f #f))
              (has-meta?
               (let ((mval (t0-materialize-quoted meta-map #f cctx)))
                 (lambda (frame) mval)))
              (else #f)))
           (cs-list (t0-cctx-callsites cctx)))
      (t0-cctx-fnsrc-ns-set! cctx prev-fnsrc-ns)
      (t0-cctx-fnsrc-def-set! cctx prev-fnsrc-def)
      (t0-cctx-fnsrc-cnt-set! cctx prev-fnsrc-cnt)
      (t0-cctx-callsites-set! cctx prev-callsites)
      (t0-cctx-def-info-set! cctx prev-def)
      (let* ((t0-base-fn
              (cond
                ((and no-init? has-meta?)
                 (lambda (frame)
                   (set-var-meta! ns nm (t0-meta-fn frame))
                   (declare-var! ns nm)))
                (no-init?
                 (lambda (frame) (declare-var! ns nm)))
                (has-meta?
                 (lambda (frame)
                   (let* ((m (t0-meta-fn frame))
                          (v (init-fn frame)))
                     (def-var-with-meta! ns nm v m))))
                (else
                 (lambda (frame)
                   (def-var-plain! ns nm (init-fn frame))))))
             (t0-def-fn
              (if has-tok?
                  (lambda (frame) (jolt-inline-mark! (t0-base-fn frame) tok))
                  t0-base-fn)))
        (cond
          ((and reg-src? (pair? cs-list))
           (let ((enqueued? #f))
             (lambda (frame)
               (let ((v (t0-def-fn frame)))
                 (jolt-register-source! reg-key ns nm reg-file reg-line)
                 (unless enqueued?
                   (set! enqueued? #t)
                   (t0-enqueue-callsites! cs-list))
                 v))))
          (reg-src?
           (lambda (frame)
             (let ((v (t0-def-fn frame)))
               (jolt-register-source! reg-key ns nm reg-file reg-line)
               v)))
          ((pair? cs-list)
           (let ((enqueued? #f))
             (lambda (frame)
               (let ((v (t0-def-fn frame)))
                 (unless enqueued?
                   (set! enqueued? #t)
                   (t0-enqueue-callsites! cs-list))
                 v))))
          (else t0-def-fn))))))

(define (t0-compile-quote node cctx)
  (let ((form (t0-ir-get node t0-kw-form)))
    ;; Materialize once at closure-generation time; defer to runtime only if a
    ;; malformed sourced literal throws (preserving dead-branch semantics).
    (let ((val (guard (e (#t t0-punt))
                 (t0-materialize-quoted form #t cctx))))
      (if (eq? val t0-punt)
          (lambda (frame) (t0-materialize-quoted form #t #f))
          (begin
            ;; any object with an identity: a reader-built record or type
            ;; literal is one too, kept as itself by t0-pack
            (unless (or (fixnum? form) (char? form) (boolean? form) (jolt-nil? form)
                        (keyword-t? form))
              (t0-live-const! form val))
            (lambda (frame) val))))))

(define (t0-compile-vector node cctx env next-slot max-box)
  (let* ((items (t0-ir-get node t0-kw-items))
         (n (if (pvec? items) (pvec-count items) 0)))
    (if (fxzero? n)
        (lambda (frame) empty-pvec)
        (let ((tvec (make-vector n)))
          (let loop ((i 0))
            (when (fx<? i n)
              (vector-set! tvec i
                           (t0-compile-node (pvec-nth-d items i jolt-nil) cctx env next-slot max-box #f #f))
              (loop (fx+ i 1))))
          (t0-maybe-hoist-coll
            node
            (case n
              ((1) (let ((t0 (vector-ref tvec 0)))
                     (lambda (frame) (jolt-vector (t0 frame)))))
              ((2) (let ((t0 (vector-ref tvec 0)) (t1 (vector-ref tvec 1)))
                     (lambda (frame)
                       (let* ((v0 (t0 frame)) (v1 (t1 frame)))
                         (jolt-vector v0 v1)))))
              ((3) (let ((t0 (vector-ref tvec 0)) (t1 (vector-ref tvec 1)) (t2 (vector-ref tvec 2)))
                     (lambda (frame)
                       (let* ((v0 (t0 frame)) (v1 (t1 frame)) (v2 (t2 frame)))
                         (jolt-vector v0 v1 v2)))))
              ((4) (let ((t0 (vector-ref tvec 0)) (t1 (vector-ref tvec 1))
                         (t2 (vector-ref tvec 2)) (t3 (vector-ref tvec 3)))
                     (lambda (frame)
                       (let* ((v0 (t0 frame)) (v1 (t1 frame)) (v2 (t2 frame)) (v3 (t3 frame)))
                         (jolt-vector v0 v1 v2 v3)))))
              (else
               (lambda (frame)
                 (let ((v (make-vector n)))
                   (let t0-loop ((i 0))
                     (if (fx<? i n)
                         (begin (vector-set! v i ((vector-ref tvec i) frame))
                                (t0-loop (fx+ i 1)))
                         (make-pvec v))))))))))))

(define (t0-compile-map node cctx env next-slot max-box tail?)
  (let* ((pairs (t0-ir-get node t0-kw-pairs))
         (n (if (pvec? pairs) (pvec-count pairs) 0)))
    (if (fxzero? n)
        (lambda (frame) empty-pmap)
        (let* ((n2 (fx* n 2))
               (tvec (make-vector n2))
               (key-nodes
                (let loop ((i 0) (ks '()))
                  (if (fx<? i n)
                      (let* ((pr (pvec-nth-d pairs i jolt-nil))
                             (kn (pvec-nth-d pr 0 jolt-nil))
                             (vn (pvec-nth-d pr 1 jolt-nil)))
                        (vector-set! tvec (fx* i 2)
                                     (t0-compile-node kn cctx env next-slot max-box #f #f))
                        (vector-set! tvec (fx+ (fx* i 2) 1)
                                     (t0-compile-node vn cctx env next-slot max-box #f #f))
                        (loop (fx+ i 1) (cons kn ks)))
                      ks)))
               (checked? (not (t0-distinct-const-keys? key-nodes)))
               (ctor (if checked? jolt-hash-map-checked jolt-hash-map))
               (ts (and checked? tail? (t0-make-tail-site-cur cctx)))
               (site (and checked? (not tail?) (t0-make-site-cur cctx))))
          (t0-maybe-hoist-coll
            node
            (cond
              ((or ts site)
               (t0-apply-proc ctor tvec ts site #f #f))
              ((fx=? n 1)
               (let ((k0 (vector-ref tvec 0)) (v0 (vector-ref tvec 1)))
                 (lambda (frame)
                   (let* ((rk0 (k0 frame)) (rv0 (v0 frame)))
                     (jolt-hash-map rk0 rv0)))))
              ((fx=? n 2)
               (let ((k0 (vector-ref tvec 0)) (v0 (vector-ref tvec 1))
                     (k1 (vector-ref tvec 2)) (v1 (vector-ref tvec 3)))
                 (lambda (frame)
                   (let* ((rk0 (k0 frame)) (rv0 (v0 frame))
                          (rk1 (k1 frame)) (rv1 (v1 frame)))
                     (ctor rk0 rv0 rk1 rv1)))))
              (else
               (lambda (frame)
                 (let t0-loop ((i 0) (acc '()))
                   (if (fx<? i n2)
                       (t0-loop (fx+ i 1) (cons ((vector-ref tvec i) frame) acc))
                       (apply ctor (reverse acc))))))))))))

(define (t0-compile-set node cctx env next-slot max-box tail?)
  (let* ((items (t0-ir-get node t0-kw-items))
         (n (if (pvec? items) (pvec-count items) 0)))
    (if (fxzero? n)
        (lambda (frame) empty-pset)
        (let* ((tvec (make-vector n))
               (item-nodes
                (let loop ((i 0) (ns '()))
                  (if (fx<? i n)
                      (let ((nd (pvec-nth-d items i jolt-nil)))
                        (vector-set! tvec i
                                     (t0-compile-node nd cctx env next-slot max-box #f #f))
                        (loop (fx+ i 1) (cons nd ns)))
                      ns)))
               (checked? (not (t0-distinct-const-keys? item-nodes)))
               (ctor (if checked? jolt-hash-set-checked jolt-hash-set))
               (ts (and checked? tail? (t0-make-tail-site-cur cctx)))
               (site (and checked? (not tail?) (t0-make-site-cur cctx))))
          (t0-maybe-hoist-coll
            node
            (cond
              ((or ts site)
               (t0-apply-proc ctor tvec ts site #f #f))
              ((fx=? n 1)
               (let ((t0 (vector-ref tvec 0)))
                 (lambda (frame) (jolt-hash-set (t0 frame)))))
              ((fx=? n 2)
               (let ((t0 (vector-ref tvec 0)) (t1 (vector-ref tvec 1)))
                 (lambda (frame)
                   (let* ((v0 (t0 frame)) (v1 (t1 frame)))
                     (ctor v0 v1)))))
              ((fx=? n 3)
               (let ((t0 (vector-ref tvec 0)) (t1 (vector-ref tvec 1)) (t2 (vector-ref tvec 2)))
                 (lambda (frame)
                   (let* ((v0 (t0 frame)) (v1 (t1 frame)) (v2 (t2 frame)))
                     (ctor v0 v1 v2)))))
              (else
               (lambda (frame)
                 (let t0-loop ((i 0) (acc '()))
                   (if (fx<? i n)
                       (t0-loop (fx+ i 1) (cons ((vector-ref tvec i) frame) acc))
                       (apply ctor (reverse acc))))))))))))

(define (t0-compile-hoisted-sourced node ctor)
  (let* ((src (t0-ir-get node t0-kw-source))
         ;; Build once at closure-generation time; defer to runtime only if
         ;; construction throws (so an unreached dead branch stays valid).
         (val (guard (e (#t t0-punt)) (ctor src))))
    (if (eq? val t0-punt)
        (lambda (frame) (ctor src))
        (begin
          (t0-live-const! (t0-ir-get node t0-kw-lit-form) val)
          (lambda (frame) val)))))

(define (t0-compile-throw node cctx env next-slot max-box tail?)
  (let* ((expr-nd (t0-ir-get node t0-kw-expr))
         (expr-fn (t0-compile-node expr-nd cctx env next-slot max-box #f #f))
         (line (and (t0-cctx-trace? cctx)
                    (or (t0-cctx-node-line cctx) (t0-node-line expr-nd) (t0-cctx-cur-line cctx)))))
    (if (t0-cctx-trace? cctx)
        ;; Match backend_scheme.clj emit-throw-node: throw never returns, so
        ;; write vreg 2 in BOTH tail and non-tail positions (0 outside a named fn).
        ;; When non-tail inside a fn with a frame name, also keep the frame site
        ;; live so non-tail throws (e.g. inside try/finally) preserve the frame.
        (let* ((fs (t0-cctx-fn-site cctx))
               (ts (if fs (box (cons fs (or line 0))) 0))
               (site (and (not tail?) (t0-make-site-at cctx line))))
          (if site
              (lambda (frame)
                (let ((v (expr-fn frame)))
                  (set-virtual-register! 2 ts)
                  (t0-sf-call1 site jolt-throw v)))
              (lambda (frame)
                (let ((v (expr-fn frame)))
                  (set-virtual-register! 2 ts)
                  (jolt-throw v)))))
        (let ((site (and (not tail?) (t0-make-site-at cctx #f))))
          (if site
              (lambda (frame) (t0-sf-call1 site jolt-throw (expr-fn frame)))
              (lambda (frame) (jolt-throw (expr-fn frame))))))))

(define (t0-compile-set-var node cctx env next-slot max-box tail?)
  (let* ((var-fn (t0-compile-node (t0-ir-get node t0-kw-the-var)
                                  cctx env next-slot max-box #f #f))
         (val-fn (t0-compile-node (t0-ir-get node t0-kw-val)
                                  cctx env next-slot max-box #f #f))
         (ts (and tail? (t0-make-tail-site-cur cctx)))
         (site (and (not tail?) (t0-make-site-cur cctx))))
    (t0-apply-proc jolt-set-var! (vector var-fn val-fn) ts site #f #f)))

;; Matches backend_scheme.clj emit-var-form `:defmacro`: define the expander
;; var with metadata, mark it a macro, and return jolt-nil.
(define (t0-compile-defmacro node cctx env next-slot max-box)
  (let* ((ns (t0-ir-get node t0-kw-ns))
         (nm (t0-ir-get node t0-kw-name))
         (prev-fnsrc-ns (t0-cctx-fnsrc-ns cctx))
         (prev-fnsrc-def (t0-cctx-fnsrc-def cctx))
         (prev-fnsrc-cnt (t0-cctx-fnsrc-cnt cctx)))
    (when (string? ns) (t0-cctx-fnsrc-ns-set! cctx ns))
    (t0-cctx-fnsrc-def-set! cctx (and (string? nm) nm))
    (t0-cctx-fnsrc-cnt-set! cctx (box 0))
    (let* ((fn-fn (t0-compile-node (t0-ir-get node t0-kw-fn)
                                   cctx env next-slot max-box #f #f))
           (meta-map (t0-ir-get node t0-kw-meta))
           (meta-expr (t0-ir-get node t0-kw-meta-expr))
           (t0-meta-fn (if (not (jolt-nil? meta-expr))
                           (t0-compile-node meta-expr cctx env next-slot max-box #f #f)
                           (let ((mval (t0-materialize-quoted meta-map #f cctx)))
                             (lambda (frame) mval)))))
      (t0-cctx-fnsrc-ns-set! cctx prev-fnsrc-ns)
      (t0-cctx-fnsrc-def-set! cctx prev-fnsrc-def)
      (t0-cctx-fnsrc-cnt-set! cctx prev-fnsrc-cnt)
      (lambda (frame)
        (let* ((m (t0-meta-fn frame))
               (f (fn-fn frame)))
          (def-var-with-meta! ns nm f m)
          ;; the var, as defn's is: (defmacro m [] 1) => #'user/m on the JVM.
          (mark-macro! ns nm))))))

;; A load-time-value a tier-up may run again: a reify site's layout,
;; (jolt.host/reify-site-shape <shape literal>). It is a function of the literal
;; and of the protocols of the moment, and a tier-up compiles only while nothing
;; the source names has been redefined since the site was made
;; (t0-tier-faithful?), so the compiled code lays out the same shape. Any other
;; load-time-value pins the fn and loop holding it to Tier-0: compiled, it would
;; run a second time. Pinned, every fn that builds a reify stayed interpreted,
;; ~4x the compiled cost of building one.
(define (t0-repeatable-ltv? nd)
  (and (pmap? nd)
       (eq? (t0-ir-get nd t0-kw-op) t0-kw-invoke)
       (let ((f (t0-ir-get nd t0-kw-fn))
             (args (t0-ir-get nd t0-kw-args)))
         (and (pmap? f)
              (eq? (t0-ir-get f t0-kw-op) t0-kw-var)
              (equal? (t0-ir-get f t0-kw-ns) "jolt.host")
              (equal? (t0-ir-get f t0-kw-name) "reify-site-shape")
              (pvec? args) (fx=? (pvec-count args) 1)
              (let ((a (pvec-nth-d args 0 jolt-nil)))
                (and (pmap? a)
                     (let ((op (t0-ir-get a t0-kw-op)))
                       (or (eq? op t0-kw-const) (eq? op t0-kw-vector)))))))))

;; Matches backend_scheme.clj emit-load-time-value / hoist-load-time:
;; `:expr` sees no enclosing locals and runs once at the start of the enclosing
;; top-level form's execution (never during compilation, so a punted form has
;; zero side effects), storing its value in a per-site hoisted box.
(define (t0-compile-load-time-value node cctx)
  (let* ((expr-nd (t0-ir-get node t0-kw-expr))
         (ltv-max (box 0))
         (prev-armed (t0-cctx-armed cctx))
         (prev-at (t0-cctx-site-at cctx))
         (prev-used (t0-cctx-site-used cctx))
         (prev-init (t0-cctx-site-init cctx))
         (prev-li (t0-cctx-linfo cctx))
         (prev-def (t0-cctx-def-info cctx))
         (prev-fs (t0-cctx-fn-site cctx))
         (prev-ff (t0-cctx-fn-frame cctx))
         (prev-fr (t0-cctx-fn-rec cctx))
         (prev-fself (t0-cctx-fn-self cctx))
         (prev-ffqn (t0-cctx-fn-def-fqn cctx))
         (prev-ss (t0-cctx-self-safe? cctx))
         (prev-sw (t0-cctx-sw-slot cctx))
         (prev-swu (t0-cctx-sw-used cctx))
         (prev-kp (t0-cctx-known-procs cctx))
         (prev-line (t0-cctx-cur-line cctx))
         (prev-nline (t0-cctx-node-line cctx))
         (prev-fds (t0-cctx-fn-def-site cctx))
         (prev-fln (t0-cctx-fn-ln-site-ln cctx))
         (prev-fls (t0-cctx-fn-ln-site cctx))
         (ltv-li (make-t0-linfo #f 0 #f)))
    (t0-cctx-armed-set! cctx #f)
    (t0-cctx-site-at-set! cctx 0)
    (t0-cctx-site-used-set! cctx #f)
    (t0-cctx-site-init-set! cctx #f)
    (t0-cctx-def-info-set! cctx #f)
    (t0-cctx-fn-site-set! cctx #f)
    (t0-cctx-fn-frame-set! cctx #f)
    (t0-cctx-fn-rec-set! cctx #f)
    (t0-cctx-fn-self-set! cctx #f)
    (t0-cctx-fn-def-fqn-set! cctx #f)
    (t0-cctx-self-safe?-set! cctx #f)
    (t0-cctx-sw-slot-set! cctx #f)
    (t0-cctx-sw-used-set! cctx #f)
    (t0-cctx-known-procs-set! cctx '())
    (t0-cctx-cur-line-set! cctx #f)
    (t0-cctx-node-line-set! cctx #f)
    (t0-cctx-fn-def-site-set! cctx #f)
    (t0-cctx-fn-ln-site-ln-set! cctx #f)
    (t0-cctx-fn-ln-site-set! cctx #f)
    (t0-analyze-liveness expr-nd '() 0 0 ltv-li)
    (t0-cctx-linfo-set! cctx ltv-li)
    (let ((expr-fn (t0-compile-node expr-nd cctx '() 0 ltv-max #f #f)))
      (t0-cctx-armed-set! cctx prev-armed)
      (t0-cctx-site-at-set! cctx prev-at)
      (t0-cctx-site-used-set! cctx prev-used)
      (t0-cctx-site-init-set! cctx prev-init)
      (t0-cctx-linfo-set! cctx prev-li)
      (t0-cctx-def-info-set! cctx prev-def)
      (t0-cctx-fn-site-set! cctx prev-fs)
      (t0-cctx-fn-frame-set! cctx prev-ff)
      (t0-cctx-fn-rec-set! cctx prev-fr)
      (t0-cctx-fn-self-set! cctx prev-fself)
      (t0-cctx-fn-def-fqn-set! cctx prev-ffqn)
      (t0-cctx-self-safe?-set! cctx prev-ss)
      (t0-cctx-sw-slot-set! cctx prev-sw)
      (t0-cctx-sw-used-set! cctx prev-swu)
      (t0-cctx-known-procs-set! cctx prev-kp)
      (t0-cctx-cur-line-set! cctx prev-line)
      (t0-cctx-node-line-set! cctx prev-nline)
      (t0-cctx-fn-def-site-set! cctx prev-fds)
      (t0-cctx-fn-ln-site-ln-set! cctx prev-fln)
      (t0-cctx-fn-ln-site-set! cctx prev-fls)
      (let* ((slots (unbox ltv-max))
             (t0-thunk (if (fxzero? slots)
                           (lambda () (expr-fn t0-empty-frame))
                           (lambda () (expr-fn (make-vector slots #!bwp)))))
             (val-box (box jolt-nil)))
        (t0-cctx-ltvs-set! cctx (cons (cons val-box t0-thunk) (t0-cctx-ltvs cctx)))
        (unless (t0-repeatable-ltv? expr-nd)
          (t0-cctx-pinned-ltvs-set! cctx (cons val-box (t0-cctx-pinned-ltvs cctx))))
        (lambda (frame) (unbox val-box))))))

;; Fiber-safe, interrupt-masked finally matching backend_scheme.clj emit-finally-wind.
;; `jolt-finally-in` MUST appear by name (eq?-checked by fibers.ss jolt-park-winders
;; so fiber parking skips finally without running it prematurely).
(define (t0-wrap-finally core-fn fin-fn)
  (lambda (frame)
    (let ((lv (virtual-register 7)))
      (set-virtual-register! 7 (fx+ lv 1))
      (jolt-wind-inline
        jolt-finally-in
        (begin
          (set-virtual-register! 7 (fx- (virtual-register 7) 1))
          (let ((r (core-fn frame)))
            (set-virtual-register! 7 (fx+ (virtual-register 7) 1))
            r))
        (lambda ()
          (when (fx>? (virtual-register 7) lv)
            (set-virtual-register! 7 (fx- (virtual-register 7) 1)))
          (fin-fn frame))))))

;; Fiber-safe try/catch/finally matching backend_scheme/sentinel.clj emit-standard-try.
;; Uses call/1cc + jolt-guard-body (never Scheme `guard`, which promotes one-shot
;; continuations to multi-shot and breaks call/1cc and fiber parking).
;; The try body runs non-tail whenever catch or finally is present.
(define (t0-compile-try node cctx env next-slot max-box tail?)
  (let* ((catch-sym (t0-ir-get node t0-kw-catch-sym))
         (has-catch? (string? catch-sym))
         (fin-nd (t0-ir-get node t0-kw-finally))
         (has-finally? (not (jolt-nil? fin-nd)))
         (trace? (t0-cctx-trace? cctx)))
    (when (and (not (jolt-nil? catch-sym)) (not has-catch?))
      (t0-punt! cctx 'unsupported-op 'try))
    (let* ((body-tail? (and tail? (not has-catch?) (not has-finally?)))
           (body-fn (t0-compile-node (t0-ir-get node t0-kw-body)
                                     cctx env next-slot max-box #f body-tail?))
           (body-max (unbox max-box))
           (t0-core-fn
            (if has-catch?
                (let* ((raw-sym (t0-ir-get node t0-kw-catch-raw-sym))
                       (has-raw? (string? raw-sym))
                       (catch-slot next-slot)
                       (raw-slot (and has-raw? (fx+ next-slot 1)))
                       (catch-end (if has-raw? (fx+ next-slot 2) (fx+ next-slot 1)))
                       (env1 (cons (cons catch-sym catch-slot) env))
                       (env2 (if has-raw? (cons (cons raw-sym raw-slot) env1) env1))
                       (sw-slot (and trace? (t0-note-sw! cctx))))
                  (t0-bump-max! max-box catch-end)
                  (let ((catch-fn (t0-compile-node (t0-ir-get node t0-kw-catch-body)
                                                   cctx env2 catch-end max-box #f #f)))
                    (cond
                      ((and trace? has-raw?)
                       (lambda (frame)
                         (let ((gr (call/1cc (lambda (k) (jolt-guard-body k (body-fn frame))))))
                           (if (jolt-caught? gr)
                               (let ((raw (jolt-caught-val gr)))
                                 (when (fx>? body-max catch-end)
                                   (t0-clear-range! frame catch-end body-max))
                                 (vector-set! frame catch-slot (jolt-unwrap-throw raw))
                                 (vector-set! frame raw-slot raw)
                                 (let ((cl (jolt-catch-enter!)))
                                   (set-virtual-register! 2 (if sw-slot (vector-ref frame sw-slot) 0))
                                   (let ((r (catch-fn frame)))
                                     (vector-set! frame catch-slot #!bwp)
                                     (vector-set! frame raw-slot #!bwp)
                                     (jolt-catch-leave! cl)
                                     (jolt-catch-complete!)
                                     r)))
                               gr))))
                      (trace?
                       (lambda (frame)
                         (let ((gr (call/1cc (lambda (k) (jolt-guard-body k (body-fn frame))))))
                           (if (jolt-caught? gr)
                               (let ((raw (jolt-caught-val gr)))
                                 (when (fx>? body-max catch-end)
                                   (t0-clear-range! frame catch-end body-max))
                                 (vector-set! frame catch-slot (jolt-unwrap-throw raw))
                                 (let ((cl (jolt-catch-enter!)))
                                   (set-virtual-register! 2 (if sw-slot (vector-ref frame sw-slot) 0))
                                   (let ((r (catch-fn frame)))
                                     (vector-set! frame catch-slot #!bwp)
                                     (jolt-catch-leave! cl)
                                     (jolt-catch-complete!)
                                     r)))
                               gr))))
                      (has-raw?
                       (lambda (frame)
                         (let ((gr (call/1cc (lambda (k) (jolt-guard-body k (body-fn frame))))))
                           (if (jolt-caught? gr)
                               (let ((raw (jolt-caught-val gr)))
                                 (when (fx>? body-max catch-end)
                                   (t0-clear-range! frame catch-end body-max))
                                 (vector-set! frame catch-slot (jolt-unwrap-throw raw))
                                 (vector-set! frame raw-slot raw)
                                 (let ((r (catch-fn frame)))
                                   (vector-set! frame catch-slot #!bwp)
                                   (vector-set! frame raw-slot #!bwp)
                                   (jolt-catch-complete!)
                                   r))
                               gr))))
                      (else
                       (lambda (frame)
                         (let ((gr (call/1cc (lambda (k) (jolt-guard-body k (body-fn frame))))))
                           (if (jolt-caught? gr)
                               (let ((raw (jolt-caught-val gr)))
                                 (when (fx>? body-max catch-end)
                                   (t0-clear-range! frame catch-end body-max))
                                 (vector-set! frame catch-slot (jolt-unwrap-throw raw))
                                 (let ((r (catch-fn frame)))
                                   (vector-set! frame catch-slot #!bwp)
                                   (jolt-catch-complete!)
                                   r))
                               gr)))))))
                body-fn)))
      (if has-finally?
          (let ((fin-fn (t0-compile-node fin-nd cctx env next-slot max-box #f #f)))
            (t0-wrap-finally t0-core-fn fin-fn))
          t0-core-fn))))

(define (t0-wrap-numeric-node node op cctx base-fn tail?)
  (let* ((guard-k (and (not tail?)
                       (let ((g (t0-ir-get node t0-kw-num-ret-guard)))
                         (and (not (jolt-nil? g)) g))))
         (fl-unbox? (jolt-truthy? (t0-ir-get node t0-kw-fl-unbox)))
         (fl-coerce? (jolt-truthy? (t0-ir-get node t0-kw-fl-coerce)))
         (fused? (and (eq? guard-k t0-kw-float) fl-unbox?))
         (need-unbox? (and fl-unbox?
                           (not (eq? op t0-kw-coerce))
                           (not (jolt-truthy? (t0-ir-get node t0-kw-fl-float)))
                           (not fused?)))
         (site (and (not tail?)
                    (or guard-k fl-coerce? need-unbox?)
                    (t0-make-site-cur cctx)))
         (t0-fn1 (cond
                   (fused?
                    (if site
                        (lambda (frame)
                          (let ((v (base-fn frame)))
                            (if (jfloat? v) (jfloat-fl v) (t0-sf-call1 site jolt-double v))))
                        (lambda (frame)
                          (let ((v (base-fn frame)))
                            (if (jfloat? v) (jfloat-fl v) (jolt-double v))))))
                   ((eq? guard-k t0-kw-float)
                    (if site
                        (lambda (frame)
                          (let ((v (base-fn frame)))
                            (if (jfloat? v) v (t0-sf-call1 site jolt-double v))))
                        (lambda (frame)
                          (let ((v (base-fn frame)))
                            (if (jfloat? v) v (jolt-double v))))))
                   (guard-k
                    (if site
                        (lambda (frame)
                          (let ((v (base-fn frame)))
                            (if (flonum? v) v (t0-sf-call1 site jolt-double v))))
                        (lambda (frame)
                          (let ((v (base-fn frame)))
                            (if (flonum? v) v (jolt-double v))))))
                   (else base-fn))))
    (cond
      (fl-coerce?
       (if site
           (lambda (frame)
             (let ((v (t0-fn1 frame)))
               (if (fixnum? v) (fixnum->flonum v) (t0-sf-call1 site jolt->fl v))))
           (lambda (frame)
             (let ((v (t0-fn1 frame)))
               (if (fixnum? v) (fixnum->flonum v) (jolt->fl v))))))
      (need-unbox?
       (if site
           (lambda (frame) (t0-sf-call1 site jfloat-unbox (t0-fn1 frame)))
           (lambda (frame) (jfloat-unbox (t0-fn1 frame)))))
      (else t0-fn1))))

;; Compute packed fixnum key for `:eval-site` when `armed` is true, matching
;; backend_scheme.clj `eval-site-key` (line*65536 + min(col,65535), negated for :def).
(define (t0-eval-site-key node def? armed)
  (and armed
       (let ((p (t0-ir-get node t0-kw-eval-site)))
         (and (pmap? p)
              (let ((l (t0-ir-get p t0-kw-line))
                    (c (t0-ir-get p t0-kw-column)))
                (and (fixnum? l) (fixnum? c)
                     (let ((k (fx+ (fx* l 65536) (fxmin c 65535))))
                       (if def? (fx- 0 k) k))))))))

;; The IR ops t0-compile-node-body compiles. Every op in jolt.ir/node-ops must be
;; here or in t0-allowed-punt-ops, and nothing may be here that node-ops lacks;
;; tier0-seam-test.ss checks both, so a new IR op is a decision for Tier-0 (handle
;; it or punt it), not a silent fall into the unsupported-op punt.
(define t0-handled-ops
  '(local const var invoke let if fn lazy-fn do def vector map quote loop recur
    host-call set throw try the-var the-ns host-static host-new coerce regex
    defmacro load-time-value set-field set-var inst uuid bigdec))

(define (t0-compile-node-body node op cctx env next-slot max-box recur-target tail?)
  (let ((t0-base-fn
         (cond
           ((eq? op t0-kw-local)
            ;; numeric/annotate already wrapped arithmetic :dcast uses in :coerce;
            ;; plain locals read their frame slot directly, :letrec locals unbox.
            ;; At a local's last use, clear frame[slot] (and once-box[slot] for
            ;; single-arity ^:once captures) to #!bwp immediately.
            (let ((entry (t0-env-lookup env (t0-ir-get node t0-kw-name))))
              (unless entry (t0-punt! cctx 'unsupported-op 'local))
              (if (eq? entry 'scalar)
                  (lambda (frame) frame)
                  (let* ((li (t0-cctx-linfo cctx))
                         (clear? (t0-linfo-ref li node))
                         (boxed? (pair? entry))
                         (slot (if boxed? (car entry) entry))
                         (once-slot (and clear? li (t0-linfo-once-slot li)))
                         (clear-once? (and once-slot
                                           (bitwise-bit-set? (t0-linfo-once-mask li) slot))))
                    (cond
                      ((and boxed? clear-once?)
                       (lambda (frame)
                         (let ((b (vector-ref frame slot)))
                           (vector-set! (vector-ref frame once-slot) slot #!bwp)
                           (vector-set! frame slot #!bwp)
                           (if (box? b) (unbox b) b))))
                      ((and boxed? clear?)
                       (lambda (frame)
                         (let ((b (vector-ref frame slot)))
                           (vector-set! frame slot #!bwp)
                           (if (box? b) (unbox b) b))))
                      (boxed?
                       (lambda (frame)
                         (let ((b (vector-ref frame slot)))
                           (if (box? b) (unbox b) b))))
                      (clear-once?
                       (lambda (frame)
                         (let ((v (vector-ref frame slot)))
                           (vector-set! (vector-ref frame once-slot) slot #!bwp)
                           (vector-set! frame slot #!bwp)
                           v)))
                      (clear?
                       (lambda (frame)
                         (let ((v (vector-ref frame slot)))
                           (vector-set! frame slot #!bwp)
                           v)))
                      (else
                       (lambda (frame) (vector-ref frame slot))))))))
           ((eq? op t0-kw-const)
            (let ((v (t0-ir-get node t0-kw-val)))
              (lambda (frame) v)))
           ((eq? op t0-kw-var)         (t0-compile-var node))
           ((eq? op t0-kw-invoke)      (t0-compile-invoke node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-let)         (t0-compile-let node cctx env next-slot max-box recur-target tail?))
           ((eq? op t0-kw-if)          (t0-compile-if node cctx env next-slot max-box recur-target tail?))
           ((eq? op t0-kw-fn)          (t0-compile-fn node cctx env))
           ((eq? op t0-kw-lazy-fn)     (t0-compile-lazy-fn node cctx env))
           ((eq? op t0-kw-do)          (t0-compile-do node cctx env next-slot max-box recur-target tail?))
           ((eq? op t0-kw-def)         (t0-compile-def node cctx env next-slot max-box))
           ((eq? op t0-kw-vector)      (t0-compile-vector node cctx env next-slot max-box))
           ((eq? op t0-kw-map)         (t0-compile-map node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-quote)       (t0-compile-quote node cctx))
           ((eq? op t0-kw-loop)        (t0-compile-loop node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-recur)       (t0-compile-recur node cctx env next-slot max-box recur-target))
           ((eq? op t0-kw-host-call)   (t0-compile-host-call node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-set)         (t0-compile-set node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-throw)       (t0-compile-throw node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-try)         (t0-compile-try node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-the-var)     (t0-compile-the-var node))
           ((eq? op t0-kw-the-ns)      (t0-compile-the-ns node))
           ((eq? op t0-kw-host-static) (t0-compile-host-static-ref node cctx))
           ((eq? op t0-kw-host-new)    (t0-compile-host-new node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-coerce)      (t0-compile-coerce node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-regex)       (t0-compile-hoisted-sourced node jolt-regex))
           ((eq? op t0-kw-defmacro)    (t0-compile-defmacro node cctx env next-slot max-box))
           ((eq? op t0-kw-load-time-value) (t0-compile-load-time-value node cctx))
           ((eq? op t0-kw-set-field)   (t0-compile-set-field node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-set-var)     (t0-compile-set-var node cctx env next-slot max-box tail?))
           ((eq? op t0-kw-inst)        (t0-compile-hoisted-sourced node jolt-inst-from-string))
           ((eq? op t0-kw-uuid)        (t0-compile-hoisted-sourced node jolt-uuid-from-string))
           ((eq? op t0-kw-bigdec)      (t0-compile-hoisted-sourced node jolt-bigdec-from-string))
           (else (t0-punt! cctx 'unsupported-op (t0-op->symbol op))))))
    (if (t0-cctx-num? cctx)
        (t0-wrap-numeric-node node op cctx t0-base-fn tail?)
        t0-base-fn)))

;; Compile an IR node with `:eval-site` bracketing matching backend_scheme.clj `emit`.
(define (t0-compile-node node cctx env next-slot max-box recur-target tail?)
  (unless (pmap? node)
    (t0-punt! cctx 'unsupported-op 'unknown))
  (let* ((op (t0-ir-get node t0-kw-op))
         (armed (t0-cctx-armed cctx))
         (def? (and armed (eq? op t0-kw-def)))
         (k (and armed (t0-eval-site-key node def? #t)))
         (nl (and (t0-cctx-trace? cctx) (t0-node-line node)))
         (prev-nline (t0-cctx-node-line cctx))
         (prev-line (and nl (t0-cctx-cur-line cctx))))
    (t0-cctx-node-line-set! cctx nl)
    (when nl (t0-cctx-cur-line-set! cctx nl))
    (let ((t0-res
           (if k
               (let ((prev-at (t0-cctx-site-at cctx))
                     (prev-used (t0-cctx-site-used cctx))
                     (prev-init (t0-cctx-site-init cctx)))
                 (when prev-used (set-box! prev-used #t))
                 (if (not (fx=? k prev-at))
                     (let* ((init-nd (and def? (t0-ir-get node t0-kw-init)))
                            (init-op (and (pmap? init-nd) (t0-ir-get init-nd t0-kw-op)))
                            (used (and def?
                                       (box (not (or (not init-nd) (jolt-nil? init-nd)
                                                     (eq? init-op t0-kw-const)
                                                     (eq? init-op t0-kw-fn)
                                                     (eq? init-op t0-kw-lazy-fn)
                                                     (eq? init-op t0-kw-var)
                                                     (eq? init-op t0-kw-quote))))))
                            (fn #f))
                       (t0-cctx-site-at-set! cctx k)
                       (t0-cctx-site-used-set! cctx (or used prev-used))
                       (t0-cctx-site-init-set! cctx (if def? init-nd prev-init))
                       (set! fn (t0-compile-node-body node op cctx env next-slot max-box recur-target tail?))
                       (t0-cctx-site-at-set! cctx prev-at)
                       (t0-cctx-site-used-set! cctx prev-used)
                       (t0-cctx-site-init-set! cctx prev-init)
                       (cond
                         ((and used (not (unbox used))) fn)
                         ((and def? (fxzero? prev-at)) fn)
                         ((or (fxzero? prev-at) (eq? node prev-init))
                          (lambda (frame)
                            (jolt-eval-site-in k)
                            (fn frame)))
                         (else
                          (lambda (frame)
                            (jolt-eval-site-in k)
                            (jolt-eval-site-out prev-at (fn frame))))))
                     (t0-compile-node-body node op cctx env next-slot max-box recur-target tail?)))
               (t0-compile-node-body node op cctx env next-slot max-box recur-target tail?))))
      (t0-cctx-node-line-set! cctx prev-nline)
      (when nl (t0-cctx-cur-line-set! cctx prev-line))
      t0-res)))

(define (t0-leaf-op? op)
  (or (eq? op t0-kw-const) (eq? op t0-kw-var) (eq? op t0-kw-the-var)
      (eq? op t0-kw-the-ns) (eq? op t0-kw-quote) (eq? op t0-kw-regex)
      (eq? op t0-kw-inst) (eq? op t0-kw-uuid) (eq? op t0-kw-bigdec)
      (eq? op t0-kw-host-static)))

(define t0-num-source-core-ops
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (s) (hashtable-set! h s #t))
              '("double?" "quot" "rem" "bit-and" "bit-or" "bit-xor"
                "double-array" "float-array" "long-array" "int-array"
                "byte-array" "object-array"))
    h))

(define t0-num-consumer-core-ops
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (s) (hashtable-set! h s #t))
              '("+" "-" "*" "/" "inc" "dec" "min" "max" "quot" "rem" "mod"
                "<" ">" "<=" ">=" "=" "==" "zero?" "pos?" "neg?"
                "unchecked-add" "unchecked-subtract" "unchecked-multiply"
                "unchecked-inc" "unchecked-dec" "unchecked-negate"
                "unchecked-add-int" "unchecked-subtract-int" "unchecked-multiply-int"
                "unchecked-divide-int" "unchecked-remainder-int"
                "unchecked-inc-int" "unchecked-dec-int" "unchecked-negate-int"
                "__unchecked-add-int" "__unchecked-subtract-int" "__unchecked-multiply-int"
                "__unchecked-divide-int" "__unchecked-remainder-int"
                "__unchecked-inc-int" "__unchecked-dec-int" "__unchecked-negate-int"
                "aget" "aset" "alength" "aclone"))
    h))

(define (t0-nonempty-hints? h)
  (or (and (pvec? h) (fx>? (pvec-count h) 0))
      (and (pmap? h) (fx>? (pmap-cnt h) 0))))

;; Single-pass zero-allocation pre-scan over an analyzed IR tree:
;;   1. Detects early punts (unsupported / permanent-punt ops: :ffi-layout,
;;      :ffi-fn, :ffi-callable, :native-region, :host, :let-values,
;;      :inline-guard, :proto-guard) BEFORE running const-fold/numeric/annotate
;;      so punted forms never pay the passes twice and execute with zero side
;;      effects.
;;   2. Determines whether numeric/annotate can attach any annotation Tier-0
;;      observes (requires both a numeric/array kind source and a consumer).
;; Returns (values early-punt-pair-or-#f pass-mode) where pass-mode is:
;;   #f    — no passes needed
;;   'fold — const-fold only (a :load-time-value sits inside an :if branch)
;;   'all  — const-fold + numeric/annotate (numeric source + consumer present)
(define (t0-prescan node)
  (let ((has-source? #f)
        (has-consumer? #f)
        (has-ltv-in-if? #f)
        (in-if-branch? #f)
        (punt #f))
    (define (walk-vec v)
      (when (pvec? v)
        (let ((n (pvec-count v)))
          (let loop ((i 0))
            (when (and (not punt) (fx<? i n))
              (walk (pvec-nth-d v i jolt-nil))
              (loop (fx+ i 1)))))))
    (define (walk-bindings bs)
      (when (pvec? bs)
        (let ((n (pvec-count bs)))
          (let loop ((i 0))
            (when (and (not punt) (fx<? i n))
              (let ((b (pvec-nth-d bs i jolt-nil)))
                (when (pvec? b)
                  (walk (pvec-nth-d b 1 jolt-nil))))
              (loop (fx+ i 1)))))))
    (define (walk nd)
      (unless punt
        (if (not (pmap? nd))
            (set! punt (cons 'unsupported-op 'unknown))
            (let ((op (t0-ir-get nd t0-kw-op)))
              (cond
                ((eq? op t0-kw-local)
                 (unless (jolt-nil? (t0-ir-get nd t0-kw-dcast))
                   (set! has-source? #t)
                   (set! has-consumer? #t)))
                ((eq? op t0-kw-const)
                 (when (flonum? (t0-ir-get nd t0-kw-val))
                   (set! has-source? #t)))
                ((eq? op t0-kw-var) #f)
                ((eq? op t0-kw-lazy-fn)
                 ;; Unsupported bodies must take compiled fallback now. The
                 ;; passes the body needs are its own, run on its first call:
                 ;; noted for it (t0-lazy-pass-modes), not the outer form's.
                 (let ((s0 has-source?) (c0 has-consumer?)
                       (l0 has-ltv-in-if?) (i0 in-if-branch?))
                   (set! has-source? #f)
                   (set! has-consumer? #f)
                   (set! has-ltv-in-if? #f)
                   (set! in-if-branch? #f)
                   (walk (t0-ir-get nd t0-kw-fn))
                   (unless punt
                     (jolt-with-mutex t0-lazy-mu
                       (hashtable-set! t0-lazy-pass-modes nd (pass-mode))))
                   (set! has-source? s0)
                   (set! has-consumer? c0)
                   (set! has-ltv-in-if? l0)
                   (set! in-if-branch? i0)))
                ((eq? op t0-kw-invoke)
                 (unless (jolt-nil? (t0-ir-get nd t0-kw-jvm-prim-ret))
                   (set! has-source? #t)
                   (set! has-consumer? #t))
                 (when (eq? (t0-ir-get nd t0-kw-num-read) t0-kw-double)
                   (set! has-source? #t))
                 (let ((fnode (t0-ir-get nd t0-kw-fn)))
                   (walk fnode)
                   (when (and (not punt) (pmap? fnode))
                     (unless (jolt-nil? (t0-ir-get fnode t0-kw-num-ret))
                       (set! has-source? #t)
                       (set! has-consumer? #t))
                     (let ((fop (t0-ir-get fnode t0-kw-op)))
                       (cond
                         ((eq? fop t0-kw-var)
                          (let ((ns (t0-ir-get fnode t0-kw-ns))
                                (nm (t0-ir-get fnode t0-kw-name)))
                            (when (and (string? ns) (string=? ns "clojure.core") (string? nm))
                              (when (hashtable-ref t0-num-source-core-ops nm #f)
                                (set! has-source? #t))
                              (when (hashtable-ref t0-num-consumer-core-ops nm #f)
                                (set! has-consumer? #t)))))
                         ((eq? fop t0-kw-host-static)
                          (let ((cls (t0-ir-get fnode t0-kw-class)))
                            (when (and (string? cls)
                                       (or (string=? cls "Math")
                                           (string=? cls "java.lang.Math")))
                              (set! has-consumer? #t))))))))
                 (walk-vec (t0-ir-get nd t0-kw-args)))
                ((eq? op t0-kw-let)
                 (walk-bindings (t0-ir-get nd t0-kw-bindings))
                 (walk (t0-ir-get nd t0-kw-body)))
                ((eq? op t0-kw-if)
                 (walk (t0-ir-get nd t0-kw-test))
                 (let ((prev-if in-if-branch?))
                   (set! in-if-branch? #t)
                   (walk (t0-ir-get nd t0-kw-then))
                   (let ((els (t0-ir-get nd t0-kw-else)))
                     (unless (jolt-nil? els) (walk els)))
                   (set! in-if-branch? prev-if)))
                ((eq? op t0-kw-fn)
                 (let ((arities (t0-ir-get nd t0-kw-arities)))
                   (when (pvec? arities)
                     (let ((na (pvec-count arities)))
                       (let loop ((i 0))
                         (when (and (not punt) (fx<? i na))
                           (let ((a (pvec-nth-d arities i jolt-nil)))
                             (when (pmap? a)
                               (when (or (t0-nonempty-hints? (t0-ir-get a t0-kw-nhints))
                                         (t0-nonempty-hints? (t0-ir-get a t0-kw-ahints)))
                                 (set! has-source? #t))
                               (walk (t0-ir-get a t0-kw-body))))
                           (loop (fx+ i 1))))))))
                ((eq? op t0-kw-do)
                 (walk-vec (t0-ir-get nd t0-kw-statements))
                 (walk (t0-ir-get nd t0-kw-ret)))
                ((eq? op t0-kw-def)
                 (unless (jolt-truthy? (t0-ir-get nd t0-kw-no-init))
                   (walk (t0-ir-get nd t0-kw-init)))
                 (let ((me (t0-ir-get nd t0-kw-meta-expr)))
                   (unless (jolt-nil? me) (walk me))))
                ((or (eq? op t0-kw-vector) (eq? op t0-kw-set))
                 (walk-vec (t0-ir-get nd t0-kw-items)))
                ((eq? op t0-kw-map)
                 (let ((pairs (t0-ir-get nd t0-kw-pairs)))
                   (when (pvec? pairs)
                     (let ((n (pvec-count pairs)))
                       (let loop ((i 0))
                         (when (and (not punt) (fx<? i n))
                           (let ((pr (pvec-nth-d pairs i jolt-nil)))
                             (when (pvec? pr)
                               (walk (pvec-nth-d pr 0 jolt-nil))
                               (walk (pvec-nth-d pr 1 jolt-nil))))
                           (loop (fx+ i 1))))))))
                ((or (eq? op t0-kw-quote) (eq? op t0-kw-the-var) (eq? op t0-kw-the-ns)
                     (eq? op t0-kw-regex) (eq? op t0-kw-inst)
                     (eq? op t0-kw-uuid) (eq? op t0-kw-host-static))
                 #f)
                ((eq? op t0-kw-loop)
                 (set! has-source? #t)
                 (walk-bindings (t0-ir-get nd t0-kw-bindings))
                 (walk (t0-ir-get nd t0-kw-body)))
                ((eq? op t0-kw-recur)
                 (walk-vec (t0-ir-get nd t0-kw-args)))
                ((eq? op t0-kw-host-call)
                 (if (not (jolt-nil? (t0-ir-get nd t0-kw-jvm-prim-ret)))
                     (begin (set! has-source? #t) (set! has-consumer? #t))
                     (let ((tt (t0-ir-get nd t0-kw-target-type)))
                       (when (or (eq? tt t0-kw-str) (eq? tt t0-kw-kw))
                         (set! has-source? #t))))
                 (walk (t0-ir-get nd t0-kw-target))
                 (walk-vec (t0-ir-get nd t0-kw-args)))
                ((eq? op t0-kw-throw)
                 (walk (t0-ir-get nd t0-kw-expr)))
                ((eq? op t0-kw-try)
                 (walk (t0-ir-get nd t0-kw-body))
                 (let ((cs (t0-ir-get nd t0-kw-catch-sym)))
                   (cond
                     ((string? cs)
                      (walk (t0-ir-get nd t0-kw-catch-body)))
                     ((not (jolt-nil? cs))
                      (set! punt (cons 'unsupported-op 'try)))))
                 (let ((fin (t0-ir-get nd t0-kw-finally)))
                   (unless (jolt-nil? fin) (walk fin))))
                ((eq? op t0-kw-defmacro)
                 (walk (t0-ir-get nd t0-kw-fn))
                 (let ((me (t0-ir-get nd t0-kw-meta-expr)))
                   (unless (jolt-nil? me) (walk me))))
                ((eq? op t0-kw-host-new)
                 (walk-vec (t0-ir-get nd t0-kw-args)))
                ((eq? op t0-kw-set-field)
                 (walk (t0-ir-get nd t0-kw-obj))
                 (walk (t0-ir-get nd t0-kw-val)))
                ((eq? op t0-kw-set-var)
                 (walk (t0-ir-get nd t0-kw-the-var))
                 (walk (t0-ir-get nd t0-kw-val)))
                ((eq? op t0-kw-load-time-value)
                 ;; Force const-fold ONLY when a :load-time-value sits inside an
                 ;; :if branch so dead-branch LTVs are folded away before hoisting
                 ;; while unconditional LTVs (such as every `reify`) stay pass-free.
                 ;; ir-child-layout treats :load-time-value as a leaf (passes do
                 ;; not walk its :expr), so preserve numeric/branch flags across
                 ;; :expr while still scanning :expr for early punts.
                 (when in-if-branch? (set! has-ltv-in-if? #t))
                 (let ((s0 has-source?) (c0 has-consumer?) (i0 in-if-branch?))
                   (set! in-if-branch? #f)
                   (walk (t0-ir-get nd t0-kw-expr))
                   (set! has-source? s0)
                   (set! has-consumer? c0)
                   (set! in-if-branch? i0)))
                ((eq? op t0-kw-coerce)
                 (set! has-source? #t)
                 (set! has-consumer? #t)
                 (walk (t0-ir-get nd t0-kw-expr)))
                ((eq? op t0-kw-bigdec)
                 (set! has-source? #t))
                (else
                 (set! punt (cons 'unsupported-op (t0-op->symbol op)))))))))
    (define (pass-mode)
      (cond
        ((and has-source? has-consumer?) 'all)
        (has-ltv-in-if? 'fold)
        (else #f)))
    (walk node)
    (values punt (pass-mode))))

;; Run the pure dev passes matching compiled mode's run-passes:
;;   #f    — no passes needed
;;   'fold — const-fold alone (dead-branch :load-time-value elimination)
;;   'all  — const-fold + numeric/annotate (numeric/array kind source + consumer)
;; Returns `t0-punt` if a required pass var is missing.
(define (t0-prepare-ir node pass-mode)
  (cond
    ((not pass-mode) node)
    ((eq? pass-mode 'fold)
     (if (procedure? t0-const-fold-fn)
         (t0-const-fold-fn node)
         t0-punt))
    (else
     (if (and (procedure? t0-const-fold-fn) (procedure? t0-numeric-annotate-fn))
         (t0-numeric-annotate-fn (t0-const-fold-fn node))
         t0-punt))))

(define t0-ce-with-site-dyn #f)
(define t0-ce-compile-fn-node #f)
(define (t0-ce-global name)
  (let ((f (sa-baked-global name)))
    (unless (procedure? f) (error 't0-lazy-fn "the compiler is unavailable" name))
    f))

;; The deferred body compiled: (factory . callsites), or (punt . node) when
;; Tier-0 cannot compile it, NODE the decoded IR the compiled fallback emits.
(define (t0-compile-lazy-site site)
  (unless t0-ce-with-site-dyn
    (set! t0-ce-with-site-dyn (t0-ce-global 'ce-with-site-dyn)))
  (t0-ce-with-site-dyn
   (t0-lazy-site-dyn site)
   (lambda ()
     ;; No analysis or replay: the retained node is complete, its source
     ;; packed already (t0-pack-lazy-body).
     (parameterize ((t0-site-epoch-override (t0-lazy-site-epoch site))
                    (t0-pinned-cells (t0-pinned-lookup (t0-lazy-site-cells site))))
       (let ((node (t0-decode-ir (t0-lazy-site-node site))))
         (let-values (((early-punt pass-mode)
                       (let ((m (t0-lazy-site-pass-mode site)))
                         (if (eq? m 'unknown) (t0-prescan node) (values #f m)))))
           (let ((prepared (if early-punt t0-punt (t0-prepare-ir node pass-mode))))
             (if (eq? prepared t0-punt)
                 (cons 'punt node)
                 (let* ((top-li (make-t0-linfo #f 0 #f))
                        (res (call/1cc
                               (lambda (punt-k)
                                 (let ((cctx (make-t0-cctx
                                               punt-k #f (t0-lazy-site-ns site) (t0-lazy-site-trace? site)
                                               (t0-lazy-site-source-reg? site) (eq? pass-mode 'all)
                                               top-li (t0-lazy-site-fnsrc-ns site))))
                                   (t0-analyze-liveness prepared '() 0 0 top-li)
                                   (t0-cctx-def-info-set! cctx (t0-lazy-site-def-info site))
                                   (t0-cctx-fnsrc-def-set! cctx (t0-lazy-site-fnsrc-def site))
                                   (t0-cctx-fnsrc-cnt-set! cctx (box 0))
                                   (t0-cctx-callsites-set! cctx (and (t0-lazy-site-trace? site) '()))
                                   (let ((factory (t0-compile-fn prepared cctx '())))
                                     (for-each (lambda (p) (image-register-fn-class! (car p) (cdr p)))
                                               (t0-cctx-fn-classes cctx))
                                     (vector factory (t0-cctx-callsites cctx))))))))
                   (if (vector? res)
                       (cons (vector-ref res 0) (vector-ref res 1))
                       (cons 'punt node)))))))))))

;; What Tier-0 punts on in a deferred body is compiled from its IR instead, as
;; the eager load would have compiled the whole definition: the def's own
;; init, its name and line, under the bindings it was analyzed under.
(define (t0-compile-lazy-fallback site node)
  (unless t0-ce-compile-fn-node
    (set! t0-ce-compile-fn-node (t0-ce-global 'ce-compile-fn-node)))
  (let* ((di (t0-lazy-site-def-info site))
         (ns (if di (vector-ref di 0) (t0-lazy-site-ns site)))
         (nm (and di (vector-ref di 1))))
    ;; the compile answers a maker of the fn's captures, none here; the code it
    ;; emits names its vars by (jolt-var ns name), held to the site's pins
    (parameterize ((t0-pinned-cells (t0-pinned-lookup (t0-lazy-site-cells site)))
                   (jolt-var-pins t0-pinned-ref))
     ((t0-ce-compile-fn-node (t0-map-src-forms-fn t0-src-form node)
                             ns nm (t0-ir-get node t0-kw-reenv)
                             (t0-lazy-site-dyn site))))))

(define (t0-materialize-lazy! site)
  (let ((w (t0-lazy-site-wrapper site)))
    (when (jolt-with-mutex t0-lazy-mu
            (and (not (eq? (t0-lazy-site-state site) 'done))
                 (begin
                   (when (eq? (t0-lazy-site-state site) 'cold)
                     (t0-lazy-site-state-set! site 'compiling))
                   #t)))
      ;; Compile outside the lock: peers may do equivalent work, but only the
      ;; first publisher installs a procedure and counts a materialization.
      (guard (e (#t
                 (jolt-with-mutex t0-lazy-mu
                   (unless (eq? (t0-lazy-site-state site) 'done)
                     (t0-lazy-site-state-set! site 'cold)))
                 (raise e)))
        (let ((compiled (t0-compile-lazy-site site)))
          (if (eq? (car compiled) 'punt)
              (let ((q (t0-compile-lazy-fallback site (cdr compiled))))
                (unless (and (procedure? q)
                             (= (procedure-arity-mask q) (procedure-arity-mask w)))
                  (error 't0-lazy-fn "compiled fn disagrees with its parsed arity"))
                (t0-publish-lazy! site (lambda () (set-wrapper-procedure-procedure! w q))))
              (let* ((factory (car compiled))
                     (callsites (cdr compiled))
                     (probe (factory t0-empty-frame))
                     (fspec (and (wrapper-procedure? probe)
                                 (let ((d (wrapper-procedure-data probe)))
                                   (and (t0-fn-data? d) (t0-fn-data-spec d))))))
                (unless fspec (error 't0-lazy-fn "materialization did not make a Tier-0 fn"))
                (t0-publish-lazy! site
                  (lambda ()
                    (t0-instantiate-lazy-fn! fspec w)
                    (when (pair? callsites) (t0-enqueue-callsites! callsites)))))))))
    (jolt-with-mutex t0-lazy-mu (wrapper-procedure-procedure w))))

;; the first to finish installs its procedure; a peer's equivalent one is dropped
(define (t0-publish-lazy! site install!)
  (jolt-with-mutex t0-lazy-mu
    (unless (eq? (t0-lazy-site-state site) 'done)
      (install!)
      (t0-lazy-site-state-set! site 'done)
      (jolt-with-mutex t0-stats-mu
        (set! t0-stat-lazy-materialized (+ t0-stat-lazy-materialized 1))))))

;; --- Tier-0 entry point -----------------------------------------------------
;; Probed by host/chez/compile-eval.ss via (sa-baked-global 'jolt-tier0-try-eval).
;; Returns either a zero-arg thunk (executed by compile-eval.ss's `ce-run-thunk`)
;; or `t0-punt` to fall back to the native compiler pipeline. `form` and `outer`
;; are forwarded for later trace/profile pellets.
(define (jolt-tier0-try-eval node ctx ns armed form outer)
  (if (not (t0-enabled?))
      t0-punt
      (let ((reason (t0-mode-punt-reason)))
        (if reason
            (t0-record-punt! reason #f)
            (let* ((is-map? (pmap? node))
                   (op (and is-map? (t0-ir-get node t0-kw-op))))
              (let-values (((early-punt needs-passes?)
                            (if (and is-map? (t0-leaf-op? op))
                                (values #f #f)
                                (t0-prescan node))))
                (if early-punt
                    (t0-record-punt! (car early-punt) (cdr early-punt))
                    (let ((prepared (t0-prepare-ir node needs-passes?)))
                      (if (eq? prepared t0-punt)
                          (t0-record-punt! 'missing-passes #f)
                          (let* ((max-box (box 0))
                                 (cctx #f)
                                 (trace? (and (jolt-ce-trace-frames?) #t))
                                 (source-reg? (t0-source-reg?))
                                 (num? (eq? needs-passes? 'all))
                                 (top-fnsrc-ns
                                  (or (and is-map?
                                           (let ((v (t0-ir-get prepared t0-kw-ns)))
                                             (and (string? v) v)))
                                      (and is-map?
                                           (let ((v (t0-ir-get prepared t0-kw-fnsrc-ns)))
                                             (and (string? v) v)))
                                      (and (string? ns) ns)))
                                 (res (call/1cc
                                        (lambda (punt-k)
                                         (parameterize ((t0-pack-memo (box #f)))
                                          (let ((top-li (make-t0-linfo #f 0 #f)))
                                            (unless (and is-map? (t0-leaf-op? op))
                                              (t0-analyze-liveness prepared '() 0 0 top-li))
                                            (set! cctx (make-t0-cctx punt-k armed ns trace? source-reg? num?
                                                                     top-li top-fnsrc-ns))
                                            (t0-compile-node prepared cctx '() 0 max-box #f #f)))))))
                            (if (pair? res)
                                (t0-record-punt! (car res) (cdr res))
                                (let ((top-slots (unbox max-box))
                                      (ltvs (reverse (t0-cctx-ltvs cctx)))
                                      (fn-classes (reverse (t0-cctx-fn-classes cctx))))
                                  (t0-record-executed!)
                                  (let ((run-body
                                         (if (null? ltvs)
                                             (if (fxzero? top-slots)
                                                 (lambda () (res t0-empty-frame))
                                                 (lambda () (res (make-vector top-slots #!bwp))))
                                             (let ((ltv-vec (list->vector ltvs))
                                                   (nltv (length ltvs)))
                                               (if (fxzero? top-slots)
                                                   (lambda ()
                                                     (let t0-loop ((i 0))
                                                       (when (fx<? i nltv)
                                                         (let ((p (vector-ref ltv-vec i)))
                                                           (set-box! (car p) ((cdr p))))
                                                         (t0-loop (fx+ i 1))))
                                                     (res t0-empty-frame))
                                                   (lambda ()
                                                     (let t0-loop ((i 0))
                                                       (when (fx<? i nltv)
                                                         (let ((p (vector-ref ltv-vec i)))
                                                           (set-box! (car p) ((cdr p))))
                                                         (t0-loop (fx+ i 1))))
                                                     (res (make-vector top-slots #!bwp))))))))
                                    (if (null? fn-classes)
                                        run-body
                                        (let ((fc-vec (list->vector fn-classes))
                                              (nfc (length fn-classes)))
                                          (lambda ()
                                            (let t0-loop ((i 0))
                                              (when (fx<? i nfc)
                                                (let ((p (vector-ref fc-vec i)))
                                                  (image-register-fn-class! (car p) (cdr p)))
                                                (t0-loop (fx+ i 1))))
                                            (run-body)))))))))))))))))

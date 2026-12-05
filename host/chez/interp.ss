;; interp.ss — Tier-0 Chez Scheme IR interpreter (seam & punt-all skeleton).
;;
;; Loaded on Chez right after host/chez/seed/image.ss and immediately before
;; host/chez/compile-eval.ss (so gate-boot.ss and make-gateboot.ss include it,
;; while build.ss drop-compiler? drops it alongside 'image and 'compile-eval,
;; and Gambit never loads it).
;;
;; Naming rule (record-shadow-check.ss): every top-level definition in this file
;; is prefixed with `t0-`, except the single probed entry `jolt-tier0-try-eval`
;; and the stats accessor `jolt-tier0-stats`.
;;
;; Seam contract with host/chez/compile-eval.ss:
;;   - Load order note: interp.ss loads immediately before compile-eval.ss, so
;;     references to compile-eval.ss globals (`jolt-check-in-build`,
;;     `jolt-aot-capture`, `jolt-ce-trace-frames?`, etc.) must appear ONLY
;;     inside lambdas, never evaluated at top-level load time.
;;   - compile-eval.ss probes `jolt-tier0-try-eval`, `t0-enabled?`, and `t0-punt`
;;     via `sa-baked-global` (never `(load "host/chez/interp.ss")`, since Gambit
;;     ##includes compile-eval.ss).
;;   - When `(t0-enabled?)` is #f (default), compile-eval.ss stays on the
;;     unchanged `jolt-analyze-emit-form` -> `ce-run-emitted` path (the only
;;     extra off-path work is the per-top-level-form `(t0-enabled?)` getenv).
;;   - When `(t0-enabled?)` is #t, `ce-compile-eval-one` analyzes the form via
;;     the shared `ce-analyze-form` helper, then invokes
;;     `(jolt-tier0-try-eval node ctx ns armed form outer)` OUTSIDE
;;     `hc-probe-expansions` and `jolt-name-frame`.
;;   - `jolt-tier0-try-eval` returns either `t0-punt` (checked with `eq?`) or a
;;     zero-arg thunk that evaluates the compiled form.
;;   - On `t0-punt`, `jolt-tier0-try-eval` MUST NOT have executed any side
;;     effects or mutated `jolt-eval-site-cell`; compile-eval.ss routes the
;;     punt through `jolt-analyze-emit-form` (reusing the pre-analyzed
;;     frame/node/ctx so hooks on `jolt-analyze-emit-form` still observe it)
;;     and `ce-run-emitted`.
;;   - When `jolt-tier0-try-eval` returns a thunk (jolt-63..), compile-eval.ss
;;     runs it through `ce-run-thunk`, which handles `(jolt-site-reset!)`,
;;     `jolt-eval-site-armed` / `jolt-eval-site-cell`, and turning
;;     `jolt-aot-capture` off during execution.

;; Unique punt sentinel (eq?-tested by compile-eval.ss; never a Clojure value).
(define t0-punt (list 't0-punt))

;; --- feature flag -----------------------------------------------------------
;; Read dynamically from the environment so baked images (flat.so, gate.so,
;; target/release/jolt) honor the caller's JOLT_TIER0 rather than heap-build
;; time. Default #f; enabled for "1", "true", "yes", "on" (case-insensitive).
(define (t0-enabled?)
  (let ((e (getenv "JOLT_TIER0")))
    (and (string? e)
         (let ((s (string-downcase e)))
           (or (string=? s "1")
               (string=? s "true")
               (string=? s "yes")
               (string=? s "on"))))))

;; --- stats & punt counters --------------------------------------------------
;; Thread-safe counters for verification and punt-census reporting.
(define t0-stats-mu (make-mutex))
(define t0-stat-attempts 0)
(define t0-stat-executed 0)
(define t0-stat-punted 0)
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

;; Reset all Tier-0 counters (used by tests and punt-census harnesses).
(define (t0-stats-reset!)
  (jolt-with-mutex t0-stats-mu
    (set! t0-stat-attempts 0)
    (set! t0-stat-executed 0)
    (set! t0-stat-punted 0)
    (hashtable-clear! t0-stat-by-reason)
    (hashtable-clear! t0-stat-by-op)))

;; Return a snapshot alist:
;;   ((attempts . N) (executed . N) (punted . N)
;;    (by-reason . ((reason . N) ...))
;;    (by-op . ((op . N) ...)))
(define (jolt-tier0-stats)
  (jolt-with-mutex t0-stats-mu
    (list (cons 'attempts  t0-stat-attempts)
          (cons 'executed  t0-stat-executed)
          (cons 'punted    t0-stat-punted)
          (cons 'by-reason (t0-hashtable->alist t0-stat-by-reason))
          (cons 'by-op     (t0-hashtable->alist t0-stat-by-op)))))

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

;; References to compile-eval.ss globals (`jolt-check-in-build`,
;; `jolt-aot-capture`, `jolt-ce-trace-frames?`) live strictly inside this
;; lambda because interp.ss loads before compile-eval.ss.
(define (t0-mode-punt-reason)
  (cond
    ((sa-profile-instrumenting?) 'profile)
    ((jolt-debug-locals-instrumenting?) 'debug-locals)
    ((hc-compiler-direct-linking?) 'direct-linking)
    ((t0-compile-files?) 'compile-files)
    ((jolt-check-in-build) 'in-build)
    ((t0-build-aot-cache?) 'build-aot-cache)
    ((jolt-aot-capture) 'aot-capture)
    ((jolt-ce-trace-frames?) 'trace-frames)
    ((t0-gambit-target?) 'gambit-target)
    (else #f)))

;; --- IR op inspection -------------------------------------------------------
(define t0-kw-op (keyword #f "op"))
(define (t0-node-op node)
  (let ((op (jolt-get node t0-kw-op jolt-nil)))
    (if (keyword-t? op)
        (string->symbol (keyword-t-name op))
        'unknown)))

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
            ;; Punt-all skeleton (jolt-62): record the top-level IR op and hand
            ;; back to compile-eval.ss's native emit+run path.
            (t0-record-punt! 'unsupported-op (t0-node-op node))))))

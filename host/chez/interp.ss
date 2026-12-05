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
    ((not (eq? jolt-analyze-emit-form ce-default-analyze-emit-form)) 'emit-hook)
    ((t0-gambit-target?) 'gambit-target)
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
(define t0-kw-nhints       (keyword #f "nhints"))
(define t0-kw-ret-nhint    (keyword #f "ret-nhint"))
(define t0-kw-dcast        (keyword #f "dcast"))
(define t0-kw-init         (keyword #f "init"))
(define t0-kw-no-init      (keyword #f "no-init"))
(define t0-kw-meta         (keyword #f "meta"))
(define t0-kw-meta-expr    (keyword #f "meta-expr"))
(define t0-kw-inline-token (keyword #f "inline-token"))
(define t0-kw-form         (keyword #f "form"))
(define t0-kw-items        (keyword #f "items"))
(define t0-kw-pairs        (keyword #f "pairs"))
(define t0-kw-source       (keyword #f "source"))
(define t0-kw-eval-site    (keyword #f "eval-site"))
(define t0-kw-expr         (keyword #f "expr"))
(define t0-kw-catch-sym    (keyword #f "catch-sym"))
(define t0-kw-catch-raw-sym (keyword #f "catch-raw-sym"))
(define t0-kw-catch-body   (keyword #f "catch-body"))
(define t0-kw-finally      (keyword #f "finally"))

(define (t0-op->symbol op)
  (if (keyword-t? op)
      (string->symbol (keyword-t-name op))
      'unknown))

;; --- compile-time and runtime records ---------------------------------------
;; All record types carry the `t0-` prefix and nongenerative uids.
(define-record-type t0-cctx
  (fields punt-k armed)
  (nongenerative jolt-t0-cctx-v1))

(define-record-type t0-recur-target
  (fields base arity body-cell)
  (nongenerative jolt-t0-recur-target-v1))

(define-record-type t0-arity-spec
  (fields n-fixed variadic? pbase frame-size body)
  (nongenerative jolt-t0-arity-spec-v1))

(define-record-type t0-fn-spec
  (fields mask vfixed self-slot single? single-arity fixed-vec var-spec)
  (nongenerative jolt-t0-fn-spec-v1))

(define-record-type t0-fn-data
  (fields spec caps)
  (nongenerative jolt-t0-fn-data-v1))

(define t0-empty-frame (vector))

(define (t0-punt! cctx reason op)
  ((t0-cctx-punt-k cctx) (cons reason op)))

;; --- lexical environment helpers --------------------------------------------
;; env is an alist of (name-string . slot-fixnum), searched from the front so
;; inner bindings and later sequential let/loop bindings shadow earlier ones.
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
              (if (and (pmap? k) (eq? (jolt-get k t0-kw-op jolt-nil) t0-kw-const))
                  (check-const (cdr ks) (cons (jolt-get k t0-kw-val jolt-nil) vals))
                  #f))))))

(define (t0-eager-const-coll? node)
  (and (pmap? node)
       (let ((op (jolt-get node t0-kw-op jolt-nil)))
         (cond
           ((or (eq? op t0-kw-const) (eq? op t0-kw-quote) (eq? op t0-kw-regex)) #t)
           ((eq? op t0-kw-vector)
            (let* ((items (jolt-get node t0-kw-items jolt-nil))
                   (n (if (pvec? items) (pvec-count items) 0)))
              (let loop ((i 0))
                (or (fx>=? i n)
                    (and (t0-eager-const-coll? (pvec-nth-d items i jolt-nil))
                         (loop (fx+ i 1)))))))
           ((eq? op t0-kw-set)
            (let* ((items (jolt-get node t0-kw-items jolt-nil))
                   (n (if (pvec? items) (pvec-count items) 0)))
              (let loop ((i 0))
                (or (fx>=? i n)
                    (and (t0-eager-const-coll? (pvec-nth-d items i jolt-nil))
                         (loop (fx+ i 1)))))))
           ((eq? op t0-kw-map)
            (let* ((pairs (jolt-get node t0-kw-pairs jolt-nil))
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
            (lambda (frame) val)))
      build-fn))

;; --- flat frame & closure runtime helpers -----------------------------------
(define (t0-make-frame frame-size caps self-slot self-box)
  (if (fxzero? frame-size)
      t0-empty-frame
      (let ((f (make-vector frame-size jolt-nil))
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

(define (t0-enter-fixed0 spec caps self-slot self-box)
  (let ((f (t0-make-frame (t0-arity-spec-frame-size spec) caps self-slot self-box)))
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed1 spec caps self-slot self-box a0)
  (let ((f (t0-make-frame (t0-arity-spec-frame-size spec) caps self-slot self-box)))
    (vector-set! f (t0-arity-spec-pbase spec) a0)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed2 spec caps self-slot self-box a0 a1)
  (let ((f (t0-make-frame (t0-arity-spec-frame-size spec) caps self-slot self-box))
        (pb (t0-arity-spec-pbase spec)))
    (vector-set! f pb a0)
    (vector-set! f (fx+ pb 1) a1)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed3 spec caps self-slot self-box a0 a1 a2)
  (let ((f (t0-make-frame (t0-arity-spec-frame-size spec) caps self-slot self-box))
        (pb (t0-arity-spec-pbase spec)))
    (vector-set! f pb a0)
    (vector-set! f (fx+ pb 1) a1)
    (vector-set! f (fx+ pb 2) a2)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed4 spec caps self-slot self-box a0 a1 a2 a3)
  (let ((f (t0-make-frame (t0-arity-spec-frame-size spec) caps self-slot self-box))
        (pb (t0-arity-spec-pbase spec)))
    (vector-set! f pb a0)
    (vector-set! f (fx+ pb 1) a1)
    (vector-set! f (fx+ pb 2) a2)
    (vector-set! f (fx+ pb 3) a3)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-fixed-list spec caps self-slot self-box args)
  (let ((f (t0-make-frame (t0-arity-spec-frame-size spec) caps self-slot self-box)))
    (t0-fill-args! f (t0-arity-spec-pbase spec) args)
    ((t0-arity-spec-body spec) f)))

(define (t0-enter-var-list spec caps self-slot self-box args)
  (let ((f (t0-make-frame (t0-arity-spec-frame-size spec) caps self-slot self-box)))
    (t0-fill-variadic-args! f (t0-arity-spec-pbase spec) (t0-arity-spec-n-fixed spec) args)
    ((t0-arity-spec-body spec) f)))

(define (t0-lookup-fixed fixed-vec n)
  (and (fx<? n (vector-length fixed-vec))
       (vector-ref fixed-vec n)))

;; Construct the inner Chez procedure for one Tier-0 `:fn` instance.
;; Always wrapped in `make-arity-wrapper-procedure` by `t0-instantiate-fn`, so
;; Chez enforces the exact arity mask before entering here.
(define (t0-make-fn-proc fspec caps self-box)
  (let ((self-slot (t0-fn-spec-self-slot fspec)))
    (if (t0-fn-spec-single? fspec)
        (let* ((a (t0-fn-spec-single-arity fspec))
               (nf (t0-arity-spec-n-fixed a))
               (pb (t0-arity-spec-pbase a))
               (fs (t0-arity-spec-frame-size a))
               (body (t0-arity-spec-body a)))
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
              (case nf
                ((0) (if (fxzero? fs)
                         (lambda () (body t0-empty-frame))
                         (lambda ()
                           (let ((f (t0-make-frame fs caps self-slot self-box)))
                             (body f)))))
                ((1) (lambda (a0)
                       (let ((f (t0-make-frame fs caps self-slot self-box)))
                         (vector-set! f pb a0)
                         (body f))))
                ((2) (lambda (a0 a1)
                       (let ((f (t0-make-frame fs caps self-slot self-box)))
                         (vector-set! f pb a0)
                         (vector-set! f (fx+ pb 1) a1)
                         (body f))))
                ((3) (lambda (a0 a1 a2)
                       (let ((f (t0-make-frame fs caps self-slot self-box)))
                         (vector-set! f pb a0)
                         (vector-set! f (fx+ pb 1) a1)
                         (vector-set! f (fx+ pb 2) a2)
                         (body f))))
                ((4) (lambda (a0 a1 a2 a3)
                       (let ((f (t0-make-frame fs caps self-slot self-box)))
                         (vector-set! f pb a0)
                         (vector-set! f (fx+ pb 1) a1)
                         (vector-set! f (fx+ pb 2) a2)
                         (vector-set! f (fx+ pb 3) a3)
                         (body f))))
                (else (lambda args
                        (let ((f (t0-make-frame fs caps self-slot self-box)))
                          (t0-fill-args! f pb args)
                          (body f)))))))
        ;; Multi-arity: fixed arity always beats variadic arity on overlap.
        (let ((fixed-vec (t0-fn-spec-fixed-vec fspec))
              (var-spec (t0-fn-spec-var-spec fspec)))
          (case-lambda
            (()
             (let ((a (t0-lookup-fixed fixed-vec 0)))
               (if a
                   (t0-enter-fixed0 a caps self-slot self-box)
                   (t0-enter-var-list var-spec caps self-slot self-box '()))))
            ((a0)
             (let ((a (t0-lookup-fixed fixed-vec 1)))
               (if a
                   (t0-enter-fixed1 a caps self-slot self-box a0)
                   (t0-enter-var-list var-spec caps self-slot self-box (list a0)))))
            ((a0 a1)
             (let ((a (t0-lookup-fixed fixed-vec 2)))
               (if a
                   (t0-enter-fixed2 a caps self-slot self-box a0 a1)
                   (t0-enter-var-list var-spec caps self-slot self-box (list a0 a1)))))
            ((a0 a1 a2)
             (let ((a (t0-lookup-fixed fixed-vec 3)))
               (if a
                   (t0-enter-fixed3 a caps self-slot self-box a0 a1 a2)
                   (t0-enter-var-list var-spec caps self-slot self-box (list a0 a1 a2)))))
            ((a0 a1 a2 a3)
             (let ((a (t0-lookup-fixed fixed-vec 4)))
               (if a
                   (t0-enter-fixed4 a caps self-slot self-box a0 a1 a2 a3)
                   (t0-enter-var-list var-spec caps self-slot self-box (list a0 a1 a2 a3)))))
            (args
             (let* ((n (length args))
                    (a (t0-lookup-fixed fixed-vec n)))
               (if a
                   (t0-enter-fixed-list a caps self-slot self-box args)
                   (t0-enter-var-list var-spec caps self-slot self-box args)))))))))

;; Mint one fresh arity-wrapped procedure instance for a `:fn` site.
;; Never registers any internal interp.ss code-name in variadic tables; instead
;; registers variadic arity per wrapper via `jolt-register-variadic!`.
(define (t0-instantiate-fn fspec caps)
  (let* ((self-box (and (t0-fn-spec-self-slot fspec) (box #f)))
         (proc (t0-make-fn-proc fspec caps self-box))
         (w (make-arity-wrapper-procedure
             proc
             (t0-fn-spec-mask fspec)
             (make-t0-fn-data fspec caps)))
         (vfixed (t0-fn-spec-vfixed fspec)))
    (when self-box (set-box! self-box w))
    (when vfixed (jolt-register-variadic! vfixed w))
    w))

;; --- single-pass IR-to-closure compiler -------------------------------------
(define (t0-compile-var node)
  (let* ((ns (jolt-get node t0-kw-ns jolt-nil))
         (nm (jolt-get node t0-kw-name jolt-nil))
         (cell (var-cell-lookup ns nm)))
    (if cell
        (lambda (frame) (var-cell-deref cell))
        ;; Late-bound / not-yet-interned var: resolve lazily on first eval so a
        ;; punted form never mutates var-table.
        (let ((c #f))
          (lambda (frame)
            (unless c (set! c (jolt-var ns nm)))
            (var-cell-deref c))))))

(define (t0-compile-the-var node)
  (let* ((ns (jolt-get node t0-kw-ns jolt-nil))
         (nm (jolt-get node t0-kw-name jolt-nil))
         (cell (var-cell-lookup ns nm)))
    (if cell
        (lambda (frame) cell)
        (let ((c #f))
          (lambda (frame)
            (unless c (set! c (jolt-var ns nm)))
            c)))))

(define (t0-compile-the-ns node)
  (let ((nm (jolt-get node t0-kw-name jolt-nil)))
    (lambda (frame) (intern-ns! nm))))

(define (t0-compile-if node cctx env next-slot max-box recur-target)
  (let* ((test-fn (t0-compile-node (jolt-get node t0-kw-test jolt-nil) cctx env next-slot max-box #f #f))
         (then-fn (t0-compile-node (jolt-get node t0-kw-then jolt-nil) cctx env next-slot max-box recur-target #f))
         (else-nd (jolt-get node t0-kw-else jolt-nil))
         (else-fn (if (jolt-nil? else-nd)
                      (lambda (frame) jolt-nil)
                      (t0-compile-node else-nd cctx env next-slot max-box recur-target #f))))
    (lambda (frame)
      (if (jolt-truthy? (test-fn frame))
          (then-fn frame)
          (else-fn frame)))))

(define (t0-compile-do node cctx env next-slot max-box recur-target)
  (let* ((stmts (jolt-get node t0-kw-statements jolt-nil))
         (n (if (pvec? stmts) (pvec-count stmts) 0))
         (svec (make-vector n)))
    (let loop ((i 0))
      (when (fx<? i n)
        (vector-set! svec i
                     (t0-compile-node (pvec-nth-d stmts i jolt-nil) cctx env next-slot max-box #f #f))
        (loop (fx+ i 1))))
    (let ((ret-fn (t0-compile-node (jolt-get node t0-kw-ret jolt-nil) cctx env next-slot max-box recur-target #f)))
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
           (let loop ((i 0))
             (if (fx<? i n)
                 (begin ((vector-ref svec i) frame) (loop (fx+ i 1)))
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

(define (t0-wrap-bindings base inits body-fn)
  (let ((n (vector-length inits)))
    (case n
      ((0) body-fn)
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
         (let loop ((i 0))
           (if (fx<? i n)
               (begin
                 (vector-set! frame (fx+ base i) ((vector-ref inits i) frame))
                 (loop (fx+ i 1)))
               (body-fn frame))))))))

(define (t0-compile-let node cctx env next-slot max-box recur-target)
  (when (jolt-truthy? (jolt-get node t0-kw-letrec jolt-nil))
    (t0-punt! cctx 'unsupported-op 'letrec))
  (let ((binds (jolt-get node t0-kw-bindings jolt-nil)))
    (let-values (((inits env* end-slot) (t0-compile-bindings binds cctx env next-slot max-box)))
      (let ((body-fn (t0-compile-node (jolt-get node t0-kw-body jolt-nil)
                                      cctx env* end-slot max-box recur-target #f)))
        (t0-wrap-bindings next-slot inits body-fn)))))

(define (t0-compile-loop node cctx env next-slot max-box)
  (let ((binds (jolt-get node t0-kw-bindings jolt-nil)))
    (let-values (((inits env* end-slot) (t0-compile-bindings binds cctx env next-slot max-box)))
      (let* ((k (vector-length inits))
             (body-cell (box #f))
             (target (make-t0-recur-target next-slot k body-cell))
             (body-fn (t0-compile-node (jolt-get node t0-kw-body jolt-nil)
                                       cctx env* end-slot max-box target #f)))
        (set-box! body-cell body-fn)
        (t0-wrap-bindings next-slot inits body-fn)))))

(define (t0-compile-recur node cctx env next-slot max-box recur-target)
  (unless recur-target
    (t0-punt! cctx 'unsupported-op 'recur))
  (let* ((args (jolt-get node t0-kw-args jolt-nil))
         (n (if (pvec? args) (pvec-count args) 0))
         (base (t0-recur-target-base recur-target))
         (body-cell (t0-recur-target-body-cell recur-target)))
    (unless (fx=? n (t0-recur-target-arity recur-target))
      (t0-punt! cctx 'unsupported-op 'recur))
    (let ((avec (make-vector n)))
      (let loop ((i 0))
        (when (fx<? i n)
          (vector-set! avec i
                       (t0-compile-node (pvec-nth-d args i jolt-nil) cctx env next-slot max-box #f #f))
          (loop (fx+ i 1))))
      ;; Evaluate all recur arguments left-to-right BEFORE mutating frame slots,
      ;; then tail-call the loop/fn body closure.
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
             (let eval-loop ((i 0))
               (when (fx<? i n)
                 (vector-set! tmp i ((vector-ref avec i) frame))
                 (eval-loop (fx+ i 1))))
             (let copy-loop ((i 0))
               (when (fx<? i n)
                 (vector-set! frame (fx+ base i) (vector-ref tmp i))
                 (copy-loop (fx+ i 1))))
             ((unbox body-cell) frame))))))))

(define (t0-compile-invoke node cctx env next-slot max-box)
  (let* ((fn-fn (t0-compile-node (jolt-get node t0-kw-fn jolt-nil) cctx env next-slot max-box #f #f))
         (args (jolt-get node t0-kw-args jolt-nil))
         (n (if (pvec? args) (pvec-count args) 0))
         (avec (make-vector n)))
    (let loop ((i 0))
      (when (fx<? i n)
        (vector-set! avec i
                     (t0-compile-node (pvec-nth-d args i jolt-nil) cctx env next-slot max-box #f #f))
        (loop (fx+ i 1))))
    ;; Left-to-right eval (fn first, then args 0..n-1), specialized for 0-4 args
    ;; with direct call when procedure? else jolt-invoke-tN, plus variadic fallback.
    (case n
      ((0) (lambda (frame)
             (let ((f (fn-fn frame)))
               (if (procedure? f) (f) (jolt-invoke-t0 f)))))
      ((1) (let ((a0 (vector-ref avec 0)))
             (lambda (frame)
               (let* ((f (fn-fn frame))
                      (v0 (a0 frame)))
                 (if (procedure? f) (f v0) (jolt-invoke-t1 f v0))))))
      ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
             (lambda (frame)
               (let* ((f (fn-fn frame))
                      (v0 (a0 frame))
                      (v1 (a1 frame)))
                 (if (procedure? f) (f v0 v1) (jolt-invoke-t2 f v0 v1))))))
      ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
             (lambda (frame)
               (let* ((f (fn-fn frame))
                      (v0 (a0 frame))
                      (v1 (a1 frame))
                      (v2 (a2 frame)))
                 (if (procedure? f) (f v0 v1 v2) (jolt-invoke-t3 f v0 v1 v2))))))
      ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                 (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
             (lambda (frame)
               (let* ((f (fn-fn frame))
                      (v0 (a0 frame))
                      (v1 (a1 frame))
                      (v2 (a2 frame))
                      (v3 (a3 frame)))
                 (if (procedure? f) (f v0 v1 v2 v3) (jolt-invoke-t4 f v0 v1 v2 v3))))))
      (else
       (lambda (frame)
         (let* ((f (fn-fn frame))
                (vs (let loop ((i 0) (acc '()))
                      (if (fx<? i n)
                          (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                          (reverse acc)))))
           (apply jolt-invoke f vs)))))))

(define (t0-compile-arity arity cctx cap-env fn-name self-slot pbase)
  (let ((nh (jolt-get arity t0-kw-nhints jolt-nil))
        (rn (jolt-get arity t0-kw-ret-nhint jolt-nil)))
    ;; Numeric param/return hint coercions are owned by jolt-65; punt until then.
    ;; Note: analyzer emits :nhints as a non-empty vector of [name kind] pairs.
    (when (or (and (pvec? nh) (fx>? (pvec-count nh) 0))
              (and (pmap? nh) (fx>? (pmap-cnt nh) 0))
              (not (jolt-nil? rn)))
      (t0-punt! cctx 'unsupported-op 'fn-nhint))
    (let* ((params (jolt-get arity t0-kw-params jolt-nil))
           (nf (if (pvec? params) (pvec-count params) 0))
           (rest-nm (jolt-get arity t0-kw-rest jolt-nil))
           (variadic? (string? rest-nm))
           (env0 (if self-slot (cons (cons fn-name self-slot) cap-env) cap-env))
           (env1 (let loop ((i 0) (e env0))
                   (if (fx<? i nf)
                       (loop (fx+ i 1) (cons (cons (pvec-nth-d params i jolt-nil) (fx+ pbase i)) e))
                       e)))
           (env2 (if variadic? (cons (cons rest-nm (fx+ pbase nf)) env1) env1))
           (n-params (if variadic? (fx+ nf 1) nf))
           (init-slot (fx+ pbase n-params))
           (max-box (box init-slot))
           (body-cell (box #f))
           (rtarget (make-t0-recur-target pbase n-params body-cell))
           (body-fn (t0-compile-node (jolt-get arity t0-kw-body jolt-nil)
                                     cctx env2 init-slot max-box rtarget #f)))
      (set-box! body-cell body-fn)
      (make-t0-arity-spec nf variadic? pbase (unbox max-box) body-fn))))

(define (t0-compile-fn node cctx env)
  (let* ((free-names (jolt-get node t0-kw-free-names jolt-nil))
         (arities (jolt-get node t0-kw-arities jolt-nil))
         (fn-name (jolt-get node t0-kw-name jolt-nil))
         (has-self? (string? fn-name)))
    (unless (and (pvec? free-names) (pvec? arities) (fx>? (pvec-count arities) 0))
      (t0-punt! cctx 'unsupported-op 'fn))
    ;; Resolve free names in the enclosing env for flat by-value capture.
    (let* ((nc (pvec-count free-names))
           (cap-slots (make-vector nc))
           (cap-env
            (let loop ((i 0) (ce '()))
              (if (fx<? i nc)
                  (let* ((nm (pvec-nth-d free-names i jolt-nil))
                         (s (t0-env-lookup env nm)))
                    (unless s (t0-punt! cctx 'unsupported-op 'fn))
                    (vector-set! cap-slots i s)
                    (loop (fx+ i 1) (cons (cons nm i) ce)))
                  ce)))
           (self-slot (and has-self? nc))
           (pbase (if has-self? (fx+ nc 1) nc))
           (na (pvec-count arities))
           (specs
            (let loop ((i 0) (acc '()))
              (if (fx<? i na)
                  (loop (fx+ i 1)
                        (cons (t0-compile-arity (pvec-nth-d arities i jolt-nil)
                                                cctx cap-env fn-name self-slot pbase)
                              acc))
                  (reverse acc))))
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
      (let* ((single? (fx=? na 1))
             (fixed-vec
              (if single?
                  #f
                  (let ((fv (make-vector (fx+ max-fixed 1) #f)))
                    (for-each
                      (lambda (a)
                        (unless (t0-arity-spec-variadic? a)
                          (vector-set! fv (t0-arity-spec-n-fixed a) a)))
                      specs)
                    fv)))
             (fspec (make-t0-fn-spec mask vfixed self-slot single?
                                     (and single? (car specs))
                                     fixed-vec var-spec)))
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
               (let loop ((i 0))
                 (when (fx<? i nc)
                   (vector-set! caps i (vector-ref frame (vector-ref cap-slots i)))
                   (loop (fx+ i 1))))
               (t0-instantiate-fn fspec caps)))))))))

(define (t0-compile-def node cctx env next-slot max-box)
  (let* ((ns (jolt-get node t0-kw-ns jolt-nil))
         (nm (jolt-get node t0-kw-name jolt-nil))
         (no-init? (jolt-truthy? (jolt-get node t0-kw-no-init jolt-nil)))
         (meta-map (jolt-get node t0-kw-meta jolt-nil))
         (meta-expr (jolt-get node t0-kw-meta-expr jolt-nil))
         (has-meta-expr? (not (jolt-nil? meta-expr)))
         (has-meta? (or has-meta-expr?
                        (and (pmap? meta-map) (fx>? (pmap-cnt meta-map) 0))))
         (tok (jolt-get node t0-kw-inline-token jolt-nil))
         (has-tok? (string? tok))
         (init-fn (if no-init?
                      #f
                      (t0-compile-node (jolt-get node t0-kw-init jolt-nil)
                                       cctx env next-slot max-box #f #f)))
         (meta-fn (cond
                    (has-meta-expr?
                     (t0-compile-node meta-expr cctx env next-slot max-box #f #f))
                    (has-meta?
                     (let ((mval (t0-materialize-quoted meta-map #f cctx)))
                       (lambda (frame) mval)))
                    (else #f)))
         (base-fn
          (cond
            ((and no-init? has-meta?)
             (lambda (frame)
               (set-var-meta! ns nm (meta-fn frame))
               (declare-var! ns nm)))
            (no-init?
             (lambda (frame) (declare-var! ns nm)))
            (has-meta?
             (lambda (frame)
               (let* ((m (meta-fn frame))
                      (v (init-fn frame)))
                 (def-var-with-meta! ns nm v m))))
            (else
             (lambda (frame)
               (def-var-plain! ns nm (init-fn frame)))))))
    (if has-tok?
        (lambda (frame) (jolt-inline-mark! (base-fn frame) tok))
        base-fn)))

(define (t0-compile-quote node cctx)
  (let ((form (jolt-get node t0-kw-form jolt-nil)))
    ;; Materialize once at closure-generation time; defer to runtime only if a
    ;; malformed sourced literal throws (preserving dead-branch semantics).
    (let ((val (guard (e (#t t0-punt))
                 (t0-materialize-quoted form #t cctx))))
      (if (eq? val t0-punt)
          (lambda (frame) (t0-materialize-quoted form #t #f))
          (lambda (frame) val)))))

(define (t0-compile-vector node cctx env next-slot max-box)
  (let* ((items (jolt-get node t0-kw-items jolt-nil))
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
                   (let loop ((i 0))
                     (if (fx<? i n)
                         (begin (vector-set! v i ((vector-ref tvec i) frame))
                                (loop (fx+ i 1)))
                         (make-pvec v))))))))))))

(define (t0-compile-map node cctx env next-slot max-box)
  (let* ((pairs (jolt-get node t0-kw-pairs jolt-nil))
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
               (ctor (if (t0-distinct-const-keys? key-nodes)
                         jolt-hash-map
                         jolt-hash-map-checked)))
          (t0-maybe-hoist-coll
            node
            (case n
              ((1) (let ((k0 (vector-ref tvec 0)) (v0 (vector-ref tvec 1)))
                     (lambda (frame)
                       (let* ((rk0 (k0 frame)) (rv0 (v0 frame)))
                         (jolt-hash-map rk0 rv0)))))
              ((2) (let ((k0 (vector-ref tvec 0)) (v0 (vector-ref tvec 1))
                         (k1 (vector-ref tvec 2)) (v1 (vector-ref tvec 3)))
                     (lambda (frame)
                       (let* ((rk0 (k0 frame)) (rv0 (v0 frame))
                              (rk1 (k1 frame)) (rv1 (v1 frame)))
                         (ctor rk0 rv0 rk1 rv1)))))
              (else
               (lambda (frame)
                 (let loop ((i 0) (acc '()))
                   (if (fx<? i n2)
                       (loop (fx+ i 1) (cons ((vector-ref tvec i) frame) acc))
                       (apply ctor (reverse acc))))))))))))

(define (t0-compile-set node cctx env next-slot max-box)
  (let* ((items (jolt-get node t0-kw-items jolt-nil))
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
               (ctor (if (t0-distinct-const-keys? item-nodes)
                         jolt-hash-set
                         jolt-hash-set-checked)))
          (t0-maybe-hoist-coll
            node
            (case n
              ((1) (let ((t0 (vector-ref tvec 0)))
                     (lambda (frame) (jolt-hash-set (t0 frame)))))
              ((2) (let ((t0 (vector-ref tvec 0)) (t1 (vector-ref tvec 1)))
                     (lambda (frame)
                       (let* ((v0 (t0 frame)) (v1 (t1 frame)))
                         (ctor v0 v1)))))
              ((3) (let ((t0 (vector-ref tvec 0)) (t1 (vector-ref tvec 1)) (t2 (vector-ref tvec 2)))
                     (lambda (frame)
                       (let* ((v0 (t0 frame)) (v1 (t1 frame)) (v2 (t2 frame)))
                         (ctor v0 v1 v2)))))
              (else
               (lambda (frame)
                 (let loop ((i 0) (acc '()))
                   (if (fx<? i n)
                       (loop (fx+ i 1) (cons ((vector-ref tvec i) frame) acc))
                       (apply ctor (reverse acc))))))))))))

(define (t0-compile-hoisted-sourced node ctor)
  (let* ((src (jolt-get node t0-kw-source jolt-nil))
         ;; Build once at closure-generation time; defer to runtime only if
         ;; construction throws (so an unreached dead branch stays valid).
         (val (guard (e (#t t0-punt)) (ctor src))))
    (if (eq? val t0-punt)
        (lambda (frame) (ctor src))
        (lambda (frame) val))))

(define (t0-compile-throw node cctx env next-slot max-box)
  (let ((expr-fn (t0-compile-node (jolt-get node t0-kw-expr jolt-nil)
                                  cctx env next-slot max-box #f #f)))
    (lambda (frame) (jolt-throw (expr-fn frame)))))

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

;; Fiber-safe try/catch/finally matching backend_scheme.clj emit-try.
;; Uses call/1cc + jolt-guard-body (never Scheme `guard`, which promotes one-shot
;; continuations to multi-shot and breaks call/1cc and fiber parking).
;; The try body runs non-tail whenever catch or finally is present.
(define (t0-compile-try node cctx env next-slot max-box)
  (let* ((catch-sym (jolt-get node t0-kw-catch-sym jolt-nil))
         (has-catch? (string? catch-sym))
         (fin-nd (jolt-get node t0-kw-finally jolt-nil))
         (has-finally? (not (jolt-nil? fin-nd))))
    (when (and (not (jolt-nil? catch-sym)) (not has-catch?))
      (t0-punt! cctx 'unsupported-op 'try))
    (let* ((body-fn (t0-compile-node (jolt-get node t0-kw-body jolt-nil)
                                     cctx env next-slot max-box #f #f))
           (core-fn
            (if has-catch?
                (let* ((raw-sym (jolt-get node t0-kw-catch-raw-sym jolt-nil))
                       (has-raw? (string? raw-sym))
                       (catch-slot next-slot)
                       (raw-slot (and has-raw? (fx+ next-slot 1)))
                       (catch-end (if has-raw? (fx+ next-slot 2) (fx+ next-slot 1)))
                       (env1 (cons (cons catch-sym catch-slot) env))
                       (env2 (if has-raw? (cons (cons raw-sym raw-slot) env1) env1)))
                  (t0-bump-max! max-box catch-end)
                  (let ((catch-fn (t0-compile-node (jolt-get node t0-kw-catch-body jolt-nil)
                                                   cctx env2 catch-end max-box #f #f)))
                    (if has-raw?
                        (lambda (frame)
                          (let ((gr (call/1cc (lambda (k) (jolt-guard-body k (body-fn frame))))))
                            (if (jolt-caught? gr)
                                (let ((raw (jolt-caught-val gr)))
                                  (vector-set! frame catch-slot (jolt-unwrap-throw raw))
                                  (vector-set! frame raw-slot raw)
                                  (let ((r (catch-fn frame)))
                                    (jolt-catch-complete!)
                                    r))
                                gr)))
                        (lambda (frame)
                          (let ((gr (call/1cc (lambda (k) (jolt-guard-body k (body-fn frame))))))
                            (if (jolt-caught? gr)
                                (let ((raw (jolt-caught-val gr)))
                                  (vector-set! frame catch-slot (jolt-unwrap-throw raw))
                                  (let ((r (catch-fn frame)))
                                    (jolt-catch-complete!)
                                    r))
                                gr))))))
                body-fn)))
      (if has-finally?
          (let ((fin-fn (t0-compile-node fin-nd cctx env next-slot max-box #f #f)))
            (t0-wrap-finally core-fn fin-fn))
          core-fn))))

(define (t0-compile-node node cctx env next-slot max-box recur-target root-def?)
  (unless (pmap? node)
    (t0-punt! cctx 'unsupported-op 'unknown))
  ;; Until jolt-66 adds :eval-site bracketing, punt non-root sited nodes when
  ;; jolt-eval-site-armed is active so CompilerException line:col stays exact.
  (when (and (t0-cctx-armed cctx)
             (not root-def?)
             (not (jolt-nil? (jolt-get node t0-kw-eval-site jolt-nil))))
    (t0-punt! cctx 'eval-site #f))
  (let ((op (jolt-get node t0-kw-op jolt-nil)))
    (cond
      ((eq? op t0-kw-const)
       (let ((v (jolt-get node t0-kw-val jolt-nil)))
         (lambda (frame) v)))
      ((eq? op t0-kw-local)
       ;; ^double/^long let/loop local arithmetic casts are owned by jolt-65.
       (unless (jolt-nil? (jolt-get node t0-kw-dcast jolt-nil))
         (t0-punt! cctx 'unsupported-op 'local-dcast))
       (let ((slot (t0-env-lookup env (jolt-get node t0-kw-name jolt-nil))))
         (unless slot (t0-punt! cctx 'unsupported-op 'local))
         (lambda (frame) (vector-ref frame slot))))
      ((eq? op t0-kw-var)     (t0-compile-var node))
      ((eq? op t0-kw-the-var) (t0-compile-the-var node))
      ((eq? op t0-kw-the-ns)  (t0-compile-the-ns node))
      ((eq? op t0-kw-if)      (t0-compile-if node cctx env next-slot max-box recur-target))
      ((eq? op t0-kw-do)      (t0-compile-do node cctx env next-slot max-box recur-target))
      ((eq? op t0-kw-let)     (t0-compile-let node cctx env next-slot max-box recur-target))
      ((eq? op t0-kw-loop)    (t0-compile-loop node cctx env next-slot max-box))
      ((eq? op t0-kw-recur)   (t0-compile-recur node cctx env next-slot max-box recur-target))
      ((eq? op t0-kw-invoke)  (t0-compile-invoke node cctx env next-slot max-box))
      ((eq? op t0-kw-fn)      (t0-compile-fn node cctx env))
      ((eq? op t0-kw-def)     (t0-compile-def node cctx env next-slot max-box))
      ((eq? op t0-kw-quote)   (t0-compile-quote node cctx))
      ((eq? op t0-kw-vector)  (t0-compile-vector node cctx env next-slot max-box))
      ((eq? op t0-kw-map)     (t0-compile-map node cctx env next-slot max-box))
      ((eq? op t0-kw-set)     (t0-compile-set node cctx env next-slot max-box))
      ((eq? op t0-kw-regex)   (t0-compile-hoisted-sourced node jolt-regex))
      ((eq? op t0-kw-inst)    (t0-compile-hoisted-sourced node jolt-inst-from-string))
      ((eq? op t0-kw-uuid)    (t0-compile-hoisted-sourced node jolt-uuid-from-string))
      ((eq? op t0-kw-bigdec)  (t0-compile-hoisted-sourced node jolt-bigdec-from-string))
      ((eq? op t0-kw-throw)   (t0-compile-throw node cctx env next-slot max-box))
      ((eq? op t0-kw-try)     (t0-compile-try node cctx env next-slot max-box))
      (else (t0-punt! cctx 'unsupported-op (t0-op->symbol op))))))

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
            (let* ((max-box (box 0))
                   (root-def? (and (pmap? node)
                                   (eq? (jolt-get node t0-kw-op jolt-nil) t0-kw-def)))
                   (res (call/1cc
                          (lambda (punt-k)
                            (let ((cctx (make-t0-cctx punt-k armed)))
                              (t0-compile-node node cctx '() 0 max-box #f root-def?))))))
              (if (pair? res)
                  (t0-record-punt! (car res) (cdr res))
                  (let ((top-slots (unbox max-box)))
                    (t0-record-executed!)
                    (if (fxzero? top-slots)
                        (lambda () (res t0-empty-frame))
                        (lambda () (res (make-vector top-slots jolt-nil)))))))))))

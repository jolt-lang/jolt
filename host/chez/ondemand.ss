;; ondemand.ss — the on-demand analyzer: raw Clojure forms straight to
;; closures, compiled as execution reaches them.
;;
;; Loaded on Chez immediately before host/chez/compile-eval.ss. Off by default;
;; on with JOLT_ON_DEMAND=1 or for a `jolt script` process (od-force-enable!).
;;
;; Instead of running the whole-form Clojure AOT analyzer (jolt.analyzer),
;; soft-type checker (jolt.passes.types/check-form), and IR passes eagerly on
;; every top-level form during `require`, this compiles raw Clojure forms
;; directly in Chez Scheme to flat-frame closures, strictly ON DEMAND:
;;   1. `fn*` and `fn` (and top-level `defn`/`defn-`/`defmacro`) skip full body
;;      macroexpansion and analysis at definition time — only parameter arities
;;      are scanned to mint an exact-arity wrapper procedure, plus a lightweight
;;      pre-scan for literal `(def name ...)` / `(defmacro name ...)` forms that
;;      interns those vars unbound in the defining ns. Each individual arity is
;;      analyzed and compiled on its first invocation (hot-swapped in place for
;;      single-arity).
;;   2. `if` (and `when`/`when-not`, plus every macro expanding to `if` such as
;;      `cond`, `case`, `and`, `or`, `if-let`, `when-let`) compiles ONLY the test
;;      expression up front; `then` and `else` branches are pre-scanned for `def`
;;      and macroexpanded, analyzed, and compiled lazily on first entry and cached.
;;   3. `try` pre-scans `catch` bodies for `def`, and compiles `catch` clauses
;;      lazily ONLY if an exception is actually thrown and caught.
;;   4. Unsupported constructs (FFI, native regions, `*unchecked-math*` arithmetic,
;;      compile-time errors needing full diagnostics, AOT capture/build/direct-
;;      linking/profiling/debug-locals modes) punt at top level to the standard
;;      compile-eval pipeline; lazily-compiled fn arities and `if` branches fall
;;      back per arity/branch when they punt (catch-clause fallback is limited;
;;      see `od-make-lazy-catch`).
;;   5. A call jolt.passes.numeric would give primitive semantics (a typed
;;      operand at `/`, a cast or long arithmetic, the operand typed by its own
;;      form or by a typed let/loop local) goes to the compiler via
;;      od-numeric-kind-call?, except for checked loop counter steps handled
;;      here (od-counter-step). Fns get the class names the analyzer gives
;;      them (od-fn-class-name).
;;
;; An arity called often (JOLT_OD_TIER_THRESHOLD calls, default 64; 0 never) is
;; compiled by the full compiler and its closure replaced (od-try-tier-arity!).
;; That must not be observable, so it replays the macro expansions already made
;; and leaves alone an arity whose recompile could expand a macro again, resolve a
;; name to another var, or make a second copy of a collection constant.
;;
;; Deliberate semantic differences of lazy resolution (inherent to on-demand):
;;   - quot and rem by zero say "Divide by zero" where compiled code that proves
;;     both operands primitive longs says "/ by zero".
;;   - A later `(defn ...)` / var redefinition (e.g. `(defn inc ...)`) or macro
;;     redefinition that happens after a fn is defined, but before that fn's
;;     first call, is seen when the fn body is first compiled.
;;   - A forward reference to a var not yet defined at fn definition time
;;     succeeds if the var is defined before the fn's first call.
;;   - Compile-time errors inside a fn body (or untaken `if` branch / `catch`
;;     clause) surface on first execution of that arity/branch/catch rather than
;;     at definition time.
;;   - The definition-time `def` pre-scan interns literal `(def name ...)` /
;;     `(defmacro name ...)` forms outside `quote` / `syntax-quote` template data
;;     (and `comment`), not `def`s that would only appear after macroexpansion.
;;   - A ^:once fn, a lazy seq's body among them, that threw in a try or a loop whose
;;     value it uses still has the captures that the reference gives to a fn it makes of
;;     the try or the loop, when it runs again.
;;   - Two threads making an arity's first call at once both compile it, so its
;;     macros can expand twice. One of them waiting for the other could deadlock:
;;     expanding runs user code.
;;   - A scalar literal (string, symbol, regex, number) a fn returns is another,
;;     equal object once the fn has tiered up; only `identical?` can tell.

;; --- helpers ---------------------------------------------------------------
(define (od-hashtable->alist ht)
  (let-values (((ks vs) (hashtable-entries ht)))
    (let loop ((i 0) (acc '()))
      (if (>= i (vector-length ks))
          acc
          (loop (+ i 1) (cons (cons (vector-ref ks i) (vector-ref vs i)) acc))))))

(define od-compile-files-cell (var-cell-lookup "clojure.core" "*compile-files*"))
(define (od-compile-files?)
  (unless od-compile-files-cell
    (set! od-compile-files-cell (var-cell-lookup "clojure.core" "*compile-files*")))
  (and od-compile-files-cell
       (jolt-truthy? (var-cell-deref od-compile-files-cell))))

;; loader.ss defines ldr-build-aot-cache?, which is absent in gate-boot.ss;
;; probe lazily via sa-baked-global and cache once present.
(define od-ldr-build-aot-cache-param #f)
(define (od-build-aot-cache?)
  (unless od-ldr-build-aot-cache-param
    (let ((p (sa-baked-global 'ldr-build-aot-cache?)))
      (when (procedure? p) (set! od-ldr-build-aot-cache-param p))))
  (and od-ldr-build-aot-cache-param (od-ldr-build-aot-cache-param) #t))

(define od-kw-gambit (keyword #f "gambit"))
(define od-backend-target-fn (var-deref "jolt.backend-scheme.session" "target"))
(define (od-gambit-target?)
  (and (procedure? od-backend-target-fn)
       (eq? (od-backend-target-fn) od-kw-gambit)))

(define-record-type od-recur-target
  (fields base arity body-cell counters)
  (nongenerative jolt-od-recur-target-v2))

(define od-empty-frame (vector))

(define (od-make-frame frame-size caps self-slot self-box)
  (if (fxzero? frame-size)
      od-empty-frame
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

(define (od-fill-args! f pbase args)
  (let loop ((i pbase) (xs args))
    (when (pair? xs)
      (vector-set! f i (car xs))
      (loop (fx+ i 1) (cdr xs)))))

(define (od-fill-variadic-args! f pbase n-fixed args)
  (let loop ((i 0) (xs args))
    (if (fx<? i n-fixed)
        (begin
          (vector-set! f (fx+ pbase i) (car xs))
          (loop (fx+ i 1) (cdr xs)))
        (vector-set! f (fx+ pbase n-fixed) (jolt-rest-seq xs)))))

(define od-core-value-tbl (make-hashtable string-hash string=?))
(define od-native-op-tbl  (make-hashtable string-hash string=?))

(define (od-init-op-tables!)
  (let ((cvp   (var-deref "jolt.op-registry" "core-value-procs"))
        (nops  (var-deref "jolt.op-registry" "native-ops"))
        (oari  (var-deref "jolt.op-registry" "op-arity"))
        (fops  (var-deref "jolt.op-registry" "fixed-arity-ops"))
        (cmp1s (var-deref "jolt.op-registry" "cmp1-ops"))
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
    (when (pmap? cvp)
      (pmap-fold cvp
        (lambda (nm proc-name acc)
          (when (and (string? nm) (string? proc-name))
            (let ((p (sa-baked-global (string->symbol proc-name))))
              (when (procedure? p)
                (hashtable-set! od-core-value-tbl nm p))))
          acc)
        #f))
    (when (pmap? nops)
      (pmap-fold nops
        (lambda (nm call-name acc)
          (when (and (string? nm) (string? call-name))
            (let* ((p0 (sa-baked-global (string->symbol call-name)))
                   (p  (if (procedure? p0) p0 (hashtable-ref od-core-value-tbl nm #f)))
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
                (hashtable-set! od-native-op-tbl nm (vector p ap-fn fixed is-cmp1?)))))
          acc)
        #f))))

(od-init-op-tables!)

;; Resolve call-position clojure.core native op NM at arity N.
;; Returns 'cmp1 for 1-arg vacuous comparisons, a Scheme procedure when NM
;; lowers natively at arity N, or #f to fall back to generic invoke.
(define (od-native-op-resolve nm n)
  (let ((e (hashtable-ref od-native-op-tbl nm #f)))
    (and e
         (let ((ap (vector-ref e 1)))
           (and (or (not ap) (jolt-truthy? (ap n)))
                (if (and (fx=? n 1) (vector-ref e 3))
                    'cmp1
                    (let ((fp (assv n (vector-ref e 2))))
                      (if fp (cdr fp) (vector-ref e 0)))))))))

(define (od-string-direct-proc m n)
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
       ((string=? m "substring")           jolt-str-substring-from)
       ((string=? m "toUpperCase")         jolt-str-upcase-in)
       ((string=? m "toLowerCase")         jolt-str-downcase-in)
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

;; The String methods the compiler calls by name (interop.clj string-named-methods).
(define (od-string-named-proc m n)
  (and (member m (case n
                   ((0) '("chars" "codePoints" "lines"))
                   ((1) '("formatted" "contentEquals" "codePointBefore"))
                   ((2) '("startsWith" "lastIndexOf" "codePointCount" "offsetByCodePoints"))
                   ((4) '("getChars"))
                   (else '())))
       (lambda (t . as) (jolt-string-method m t as))))
(define (od-keyword-direct-proc m n)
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
       ((string=? m "hashCode")     java-keyword-hash)
       (else #f)))
    ((1)
     (if (string=? m "equals") eq? #f))
    (else #f)))

(define (od-prepend-vec x v)
  (let* ((n (vector-length v))
         (out (make-vector (fx+ n 1))))
    (vector-set! out 0 x)
    (let loop ((i 0))
      (when (fx<? i n)
        (vector-set! out (fx+ i 1) (vector-ref v i))
        (loop (fx+ i 1))))
    out))

(define (od-compile-proto-invoke cell ns nm pk avec)
  (let* ((proto (pvec-nth-d pk 0 jolt-nil))
         (method (pvec-nth-d pk 1 jolt-nil))
         (evm? (and (fx>? (pvec-count pk) 2)
                    (jolt-truthy? (pvec-nth-d pk 2 jolt-nil))))
         (shim (protocol-fn-of ns nm))
         (pm-key (and (not evm?) (intern-pm-key proto method)))
         (n (vector-length avec)))
    (define (od-resolve-target vf v0)
      (if (and shim (eq? vf shim))
          (if evm?
              vf
              (let* ((d (jrec-pic-desc/i v0))
                     (f (if d
                            (jrdesc-vtable-ref d pm-key)
                            (proto-host-vtable-ref pm-key v0))))
                (or f vf)))
          (let ((g (if shim
                       (protocol-direct-impl/site proto method v0 shim)
                       (protocol-direct-impl proto method v0))))
            (or g vf))))
    (case n
      ((1) (let ((a0 (vector-ref avec 0)))
             (lambda (frame)
               (let* ((vf (jolt-var-fn cell))
                      (v0 (a0 frame))
                      (t (od-resolve-target vf v0)))
                 (if (procedure? t) (t v0) (jolt-invoke-t1 t v0))))))
      ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
             (lambda (frame)
               (let* ((vf (jolt-var-fn cell))
                      (v0 (a0 frame)) (v1 (a1 frame))
                      (t (od-resolve-target vf v0)))
                 (if (procedure? t) (t v0 v1) (jolt-invoke-t2 t v0 v1))))))
      ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
             (lambda (frame)
               (let* ((vf (jolt-var-fn cell))
                      (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame))
                      (t (od-resolve-target vf v0)))
                 (if (procedure? t) (t v0 v1 v2) (jolt-invoke-t3 t v0 v1 v2))))))
      ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                 (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
             (lambda (frame)
               (let* ((vf (jolt-var-fn cell))
                      (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame))
                      (t (od-resolve-target vf v0)))
                 (if (procedure? t) (t v0 v1 v2 v3) (jolt-invoke-t4 t v0 v1 v2 v3))))))
      (else
       (lambda (frame)
         (let* ((vf (jolt-var-fn cell))
                (vs (let loop ((i 0) (acc '()))
                      (if (fx<? i n)
                          (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                          (reverse acc))))
                (t (od-resolve-target vf (car vs))))
           (if (procedure? t) (apply t vs) (apply jolt-invoke t vs))))))))

(define (od-wrap-finally core-fn fin-fn)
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

(define od-punt (list 'od-punt))

;; --- feature flag -----------------------------------------------------------
;; Cached on first consult so baked images (flat.so, gate.so, target/release/jolt)
;; read the runtime process's JOLT_ON_DEMAND once instead of calling getenv on
;; every form.
(define od-enabled-cache 'unset)

(define (od-enabled?)
  (let ((c od-enabled-cache))
    (if (eq? c 'unset)
        (let* ((e (getenv "JOLT_ON_DEMAND"))
               (v (and (string? e)
                       (or (string=? e "1")
                           (let ((s (string-downcase e)))
                             (or (string=? s "true")
                                 (string=? s "yes")
                                 (string=? s "on")))))))
          (set! od-enabled-cache v)
          v)
        c)))

;; `jolt script` turns the mode on for its own process whatever JOLT_ON_DEMAND
;; says, without setting the variable a child process would inherit.
(define (od-force-enable!) (set! od-enabled-cache #t))

;; --- stats & instrumentation ------------------------------------------------
(define od-stats-mu (make-mutex))
(define od-stat-top-forms 0)
(define od-stat-defn-fast 0)
(define od-stat-fns-created 0)
(define od-stat-arities-compiled 0)
(define od-stat-branches-created 0)
(define od-stat-branches-compiled 0)
(define od-stat-catches-created 0)
(define od-stat-catches-compiled 0)
(define od-stat-punts 0)
(define od-stat-punt-reasons (make-eq-hashtable))
(define od-stat-arities-tiered 0)
(define od-stat-tier-refused 0)
(define od-stat-tier-refuse-reasons (make-eq-hashtable))
(define od-stat-tier-failed 0)
(define od-time-fn-compile-ns 0)
(define od-time-branch-compile-ns 0)
(define od-time-tier-compile-ns 0)
(define od-time-top-ns 0)

(define (jolt-ondemand-stats)
  (jolt-with-mutex od-stats-mu
    (list (cons 'top-forms od-stat-top-forms)
          (cons 'defn-fast od-stat-defn-fast)
          (cons 'fns-created od-stat-fns-created)
          (cons 'arities-compiled od-stat-arities-compiled)
          (cons 'arities-tiered od-stat-arities-tiered)
          (cons 'tier-refused od-stat-tier-refused)
          (cons 'tier-refuse-reasons (od-hashtable->alist od-stat-tier-refuse-reasons))
          (cons 'tier-failed od-stat-tier-failed)
          (cons 'branches-created od-stat-branches-created)
          (cons 'branches-compiled od-stat-branches-compiled)
          (cons 'catches-created od-stat-catches-created)
          (cons 'catches-compiled od-stat-catches-compiled)
          (cons 'punts od-stat-punts)
          (cons 'punt-reasons (od-hashtable->alist od-stat-punt-reasons))
          (cons 'top-ms (/ od-time-top-ns 1000000.0))
          (cons 'fn-compile-ms (/ od-time-fn-compile-ns 1000000.0))
          (cons 'branch-compile-ms (/ od-time-branch-compile-ns 1000000.0))
          (cons 'tier-compile-ms (/ od-time-tier-compile-ns 1000000.0)))))

(define (od-record-punt! reason)
  (jolt-with-mutex od-stats-mu
    (set! od-stat-punts (+ od-stat-punts 1))
    (hashtable-update! od-stat-punt-reasons reason (lambda (n) (+ n 1)) 0))
  od-punt)

(define (od-record-tier-refuse! reason)
  (jolt-with-mutex od-stats-mu
    (set! od-stat-tier-refused (+ od-stat-tier-refused 1))
    (hashtable-update! od-stat-tier-refuse-reasons reason (lambda (n) (+ n 1)) 0)))

(define (od-record-tier-failed! dt)
  (jolt-with-mutex od-stats-mu
    (set! od-stat-tier-failed (+ od-stat-tier-failed 1))
    (set! od-time-tier-compile-ns (+ od-time-tier-compile-ns dt))))

(define (od-record-tier-ok! dt)
  (jolt-with-mutex od-stats-mu
    (set! od-stat-arities-tiered (+ od-stat-arities-tiered 1))
    (set! od-time-tier-compile-ns (+ od-time-tier-compile-ns dt))))

;; --- keywords & symbols -----------------------------------------------------
(define od-kw-arglists (keyword #f "arglists"))
(define od-kw-inline   (keyword #f "inline"))
(define od-kw-inline-arities (keyword #f "inline-arities"))
(define od-kw-doc      (keyword #f "doc"))
(define od-kw-private  (keyword #f "private"))
(define od-kw-tag      (keyword #f "tag"))
(define od-kw-line     (keyword #f "line"))
(define od-kw-column   (keyword #f "column"))
(define od-kw-file     (keyword #f "file"))
(define od-kw-jolt-objx (keyword "jolt" "objx"))
(define od-kw-same-objx (keyword "jolt" "same-objx"))
(define od-kw-mutable-field (keyword "jolt" "mutable-field"))

(define od-sym-amp-form (jolt-symbol #f "&form"))
(define od-sym-amp-env  (jolt-symbol #f "&env"))
(define od-sym-core-fn  (jolt-symbol "clojure.core" "fn"))
(define od-sym-fn*      (jolt-symbol #f "fn*"))
(define od-kw-once      (keyword #f "once"))
(define od-sym-once-fn* (jolt-symbol/meta #f "fn*" (jolt-assoc1 empty-pmap od-kw-once #t)))
(define od-sym-do       (jolt-symbol #f "do"))
(define od-sym-let*     (jolt-symbol #f "let*"))
(define od-sym-mutable-slot (jolt-symbol "clojure.core" "__deftype-mutable-slot"))
(define od-sym-fallback-result (jolt-symbol #f "od-fallback-result"))
(define od-sym-try      (jolt-symbol #f "try"))
(define od-sym-finally  (jolt-symbol #f "finally"))
(define od-sym-volatile (jolt-symbol "clojure.core" "volatile!"))
(define od-sym-vreset   (jolt-symbol "clojure.core" "vreset!"))
(define od-sym-deref    (jolt-symbol "clojure.core" "deref"))

(define od-lazy-mu (make-mutex))

;; --- compile-time environment capture & restoration -------------------------
;; Captured at fn/branch/catch creation and rebound around lazy analysis and
;; run-time fallback compiles so:
;;  - fallback compiles never leak `*ns*` to the caller, and
;;  - macros, `*unchecked-math*`, `*allow-unresolved-vars*`, `*file*`,
;;    `*assert*`, and mode flags observe definition-time compile settings
;;    rather than the first caller's live dynamic bindings.
(define od-cenv-var-specs
  '(("clojure.core" . "*file*")
    ("clojure.core" . "*source-path*")
    ("clojure.core" . "*unchecked-math*")
    ("clojure.core" . "*assert*")
    ("clojure.core" . "*allow-unresolved-vars*")
    ("clojure.core" . "*warn-on-reflection*")
    ("clojure.core" . "*compile-files*")
    ("clojure.core" . "*compiler-options*")
    ("jolt.host"    . "*invoke-rewrite*")))

(define od-cenv-cells #f)
(define (od-cenv-cells!)
  (or od-cenv-cells
      (let* ((n (length od-cenv-var-specs))
             (v (make-vector n #f))
             (all? #t))
        (let loop ((i 0) (xs od-cenv-var-specs))
          (when (pair? xs)
            (let ((c (var-cell-lookup (caar xs) (cdar xs))))
              (vector-set! v i c)
              (unless c (set! all? #f)))
            (loop (fx+ i 1) (cdr xs))))
        (when all? (set! od-cenv-cells v))
        v)))

(define-record-type od-compile-env
  ;; line-base: the line the top-level form starts on (ce-unit-line-base), which
  ;; objx-pos-id counts a class's position from, as the compiled path does.
  ;; objx: the class the code compiled under this env sits in (a fn's own class
  ;; name, or ns$evalN for a top-level form that is not a def), #f at namespace
  ;; level. See od-fn-class-name.
  ;; unit: the top-level form, as jolt-emit-form holds it, or #f
  (fields ns cells vals line-base objx unit)
  (nongenerative jolt-od-compile-env-v3))

(define (od-capture-compile-env ns . top)
  ;; TOP: the top-level form, when the env is a top-level form's, and its unit
  ;; (ce-new-form-unit); then 'ns-level keeps it at namespace level (a def the fast
  ;; path makes)
  (let* ((cells (od-cenv-cells!))
         (n (vector-length cells))
         (vals (make-vector n jolt-nil)))
    (let loop ((i 0))
      (when (fx<? i n)
        (let ((c (vector-ref cells i)))
          (when c (vector-set! vals i (var-cell-deref c))))
        (loop (fx+ i 1))))
    (let* ((cenv (make-od-compile-env ns cells vals
                                      (and (pair? top) (ce-unit-line-base (car top)))
                                      #f
                                      (and (pair? top) (cadr top)))))
      (if (and (pair? top) (null? (cddr top)) (not (od-def-form? (car top))))
          (od-cenv-in-class cenv (od-top-eval-class cenv (car top)))
          cenv))))

;; The same env, for code inside the class named CLS.
(define (od-cenv-in-class cenv cls)
  (make-od-compile-env (od-compile-env-ns cenv) (od-compile-env-cells cenv)
                       (od-compile-env-vals cenv) (od-compile-env-line-base cenv) cls
                       (od-compile-env-unit cenv)))

(define (od-with-compile-env cenv thunk)
  (let* ((ns (od-compile-env-ns cenv))
         (cells (od-compile-env-cells cenv))
         (vals (od-compile-env-vals cenv))
         (n (vector-length cells))
         (pairs (let loop ((i (fx- n 1)) (acc '()))
                  (if (fx<? i 0)
                      acc
                      (let ((c (vector-ref cells i)))
                        (loop (fx- i 1)
                              (if c (cons (cons c (vector-ref vals i)) acc) acc))))))
         (pairs (if star-ns-cell
                    (cons (cons star-ns-cell (intern-ns! ns)) pairs)
                    pairs))
         (run (lambda ()
                (if (procedure? od-ldr-build-aot-cache-param)
                    (parameterize ((jolt-aot-capture #f)
                                   (jolt-eval-site-armed #f)
                                   (jolt-check-in-build #f)
                                   (od-ldr-build-aot-cache-param #f))
                      (thunk))
                    (parameterize ((jolt-aot-capture #f)
                                   (jolt-eval-site-armed #f)
                                   (jolt-check-in-build #f))
                      (thunk))))))
    (if star-ns-cell
        (dyn-with-frame pairs run)
        (parameterize ((chez-current-ns-param ns))
          (if (null? pairs) (run) (dyn-with-frame pairs run))))))

;; A lexical env is a list of these, innermost first. slot is the local's frame
;; slot, or (slot . #t) for a letfn* name, whose slot holds a box. kind lists what
;; jolt.passes.numeric might type the local, double, long or both, or is (boolean)
;; for one a loop's primitive recur check reads (od-init-kind), else #f. tag is the class the
;; compiler knows the local by -- its ^Tag, the class its init constructs or its
;; catch names, as written -- else #f, or 'array or 'class for one whose init has a
;; type only the compiler can say (od-init-class). place is #f, or what makes the name stand for a
;; mutable field of the instance a deftype method runs on (jolt.analyzer add-place): a
;; list of the instance's own local, the field's binder and its (key index count). Such
;; a local's slot is only what a closure captures the field's value by (od-compile-fn).
(define-record-type od-local
  (fields name slot (immutable kind od-local-kind-of) tag place)
  (nongenerative jolt-od-local-v3)
  (protocol (lambda (new)
              (case-lambda ((name slot) (new name slot #f #f #f))
                           ((name slot kind) (new name slot kind #f #f))
                           ((name slot kind tag) (new name slot kind tag #f))
                           ((name slot kind tag place) (new name slot kind tag place))))))
(define (od-place-self l) (car (od-local-place l)))
(define (od-place-binder l) (cadr (od-local-place l)))
(define (od-place-key l) (caddr (od-local-place l)))
;; The field a place L stands for, read or written where the code stands.
(define (od-place-read l)
  (let ((site (jrec-field-site-make)) (self (od-local-slot (od-place-self l))) (key (od-place-key l)))
    (lambda (frame) (jrec-own-field site (vector-ref frame self) key))))
(define (od-place-write l val-fn)
  (let ((site (jrec-field-site-make)) (self (od-local-slot (od-place-self l))) (key (od-place-key l)))
    (lambda (frame) (jolt-set-own-field! site (vector-ref frame self) key (val-fn frame)))))
;; The locals among LOCALS that hold a value: what a fallback's fn takes.
(define (od-value-locals locals)
  (if (exists od-local-place locals)
      (filter (lambda (l) (not (od-local-place l))) locals)
      locals))
;; LOCAL as a parameter of the fn a fallback compiles around its code, with its tag, or
;; marked as one the code around it gives a type (hints.clj add-param).
(define od-kw-unknown-type (keyword "jolt" "unknown-type"))
(define (od-local->param l)
  (let ((tag (od-local-tag l)))
    (if tag
        (jolt-symbol/meta #f (od-local-name l)
                          (if (symbol? tag)
                              (jolt-assoc1 empty-pmap od-kw-unknown-type #t)
                              (jolt-assoc1 empty-pmap od-kw-tag tag)))
        (jolt-symbol #f (od-local-name l)))))
;; BODY as a fn of LOCALS, and the call of one on their values in FRAME. A fn takes
;; at most 20 params, so more captures than that nest. A place is bound in the fn as
;; the deftype macro bound it, so it is one to the compiler.
(define od-max-params 20)
(define (od-split-at l n)
  (let loop ((l l) (n n) (acc '()))
    (if (or (null? l) (fx=? n 0)) (cons (reverse acc) l) (loop (cdr l) (fx- n 1) (cons (car l) acc)))))
(define (od-capture-fn locals body)
  (let ((places (filter od-local-place locals)))
    (let loop ((locals (od-value-locals locals)))
      (let ((p (od-split-at locals od-max-params)))
        (jolt-list od-sym-fn* (make-pvec (list->vector (map od-local->param (car p))))
                   (cond ((pair? (cdr p)) (loop (cdr p)))
                         ((null? places) body)
                         (else (jolt-list od-sym-let* (make-pvec (list->vector (od-place-bindings places)))
                                          body))))))))
(define (od-place-bindings places)
  (fold-right (lambda (l acc)
                (cons* (od-place-binder l)
                       (apply jolt-list od-sym-mutable-slot
                              (jolt-symbol #f (od-local-name (od-place-self l)))
                              (cddr (od-local-place l)))
                       acc))
              '() places))
(define (od-apply-captures proc vals)
  (let loop ((proc proc) (vals vals))
    (let ((p (od-split-at vals od-max-params)))
      (if (null? (cdr p)) (apply proc vals) (loop (apply proc (car p)) (cdr p))))))
;; Build a specialized closure that passes LOCALS' values from a frame to PROC
;; without allocating a list or calling od-split-at for the common 0..4 / <=20 cases.
;; EMPTY!, unless it is #f, empties the slots of those that PROC is the last to read.
(define (od-make-frame-capture-caller proc locals empty!)
  (let* ((locals (od-value-locals locals))
         (n (length locals))
         (all-plain? (for-all (lambda (l) (not (pair? (od-local-slot l)))) locals)))
    (cond
      ((fx=? n 0) (lambda (fr) (proc)))
      ((and all-plain? (fx=? n 1))
       (let ((s0 (od-local-slot (car locals))))
         (lambda (fr) (let ((v0 (vector-ref fr s0))) (when empty! (empty! fr)) (proc v0)))))
      ((and all-plain? (fx=? n 2))
       (let ((s0 (od-local-slot (car locals))) (s1 (od-local-slot (cadr locals))))
         (lambda (fr)
           (let ((v0 (vector-ref fr s0)) (v1 (vector-ref fr s1)))
             (when empty! (empty! fr))
             (proc v0 v1)))))
      ((and all-plain? (fx=? n 3))
       (let ((s0 (od-local-slot (car locals))) (s1 (od-local-slot (cadr locals)))
             (s2 (od-local-slot (caddr locals))))
         (lambda (fr)
           (let ((v0 (vector-ref fr s0)) (v1 (vector-ref fr s1)) (v2 (vector-ref fr s2)))
             (when empty! (empty! fr))
             (proc v0 v1 v2)))))
      ((and all-plain? (fx=? n 4))
       (let ((s0 (od-local-slot (car locals))) (s1 (od-local-slot (cadr locals)))
             (s2 (od-local-slot (caddr locals))) (s3 (od-local-slot (cadddr locals))))
         (lambda (fr)
           (let ((v0 (vector-ref fr s0)) (v1 (vector-ref fr s1))
                 (v2 (vector-ref fr s2)) (v3 (vector-ref fr s3)))
             (when empty! (empty! fr))
             (proc v0 v1 v2 v3)))))
      (else
       (lambda (fr)
         (let ((vals (map (lambda (l) (od-local-value l fr)) locals)))
           (when empty! (empty! fr))
           (if (fx<=? n od-max-params) (apply proc vals) (od-apply-captures proc vals))))))))
;; Read LOCAL's value from a closure's CAPS vector (and optional SELF-SLOT / SELF-BOX).
(define (od-cap-value local caps self-slot self-box)
  (let ((sl (od-local-slot local)))
    (cond
      ((pair? sl) (unbox (vector-ref caps (car sl))))
      ((and self-slot (fx=? sl self-slot)) (unbox self-box))
      (else (vector-ref caps sl)))))
;; Apply capture factory PROC once at closure instantiation from CAPS/SELF-BOX.
(define (od-apply-captures-from-caps proc locals caps self-slot self-box)
  (let* ((locals (od-value-locals locals)) (n (length locals)))
    (case n
      ((0) (proc))
      ((1) (proc (od-cap-value (car locals) caps self-slot self-box)))
      ((2) (proc (od-cap-value (car locals) caps self-slot self-box)
                 (od-cap-value (cadr locals) caps self-slot self-box)))
      ((3) (proc (od-cap-value (car locals) caps self-slot self-box)
                 (od-cap-value (cadr locals) caps self-slot self-box)
                 (od-cap-value (caddr locals) caps self-slot self-box)))
      ((4) (proc (od-cap-value (car locals) caps self-slot self-box)
                 (od-cap-value (cadr locals) caps self-slot self-box)
                 (od-cap-value (caddr locals) caps self-slot self-box)
                 (od-cap-value (cadddr locals) caps self-slot self-box)))
      (else
       (let ((vals (map (lambda (l) (od-cap-value l caps self-slot self-box)) locals)))
         (if (fx<=? n od-max-params)
             (apply proc vals)
             (let loop ((p proc) (vs vals))
               (let ((sp (od-split-at vs od-max-params)))
                 (if (null? (cdr sp)) (apply p vs) (loop (apply p (car sp)) (cdr sp)))))))))))
(define (od-has-letfn-local? locals)
  (exists (lambda (l) (pair? (od-local-slot l))) locals))
(define (od-sym-tag sym) (od-meta-tag (hc-sym-meta sym)))
;; The :tag in the metadata M as a symbol or a string, or #f. A var's may be the Class.
(define (od-meta-tag m)
  (let ((t (if (pmap? m) (jolt-get m od-kw-tag jolt-nil) jolt-nil)))
    (cond ((or (symbol-t? t) (string? t)) t)
          ((jclass? t) (jclass-name t))
          (else #f))))

;; The value LOCAL holds in FRAME.
(define (od-local-value local frame)
  (let ((sl (od-local-slot local)))
    (if (pair? sl)
        (unbox (vector-ref frame (car sl)))
        (vector-ref frame sl))))

;; LOCALS with the instance that the places among them read, under a name of its own
;; when another local has taken its name.
(define (od-with-self locals)
  (let* ((place (find od-local-place locals)) (self (and place (od-place-self place))))
    (if (or (not self) (memq self locals))
        locals
        (let ((alias (make-od-local (symbol-t-name (jolt-gensym)) (od-local-slot self))))
          (cons alias
                (map (lambda (l)
                       (if (od-local-place l)
                           (make-od-local (od-local-name l) (od-local-slot l) (od-local-kind-of l) (od-local-tag l)
                                          (cons alias (cdr (od-local-place l))))
                           l))
                     locals))))))
;; Keep only the innermost (first-seen) binding for each local name in `env`.
(define (od-innermost env)
  (let loop ((e env) (seen '()) (acc '()))
    (if (null? e)
        (reverse acc)
        (let ((nm (od-local-name (car e))))
          (if (member nm seen)
              (loop (cdr e) seen acc)
              (loop (cdr e) (cons nm seen) (cons (car e) acc)))))))
(define (od-dedup-env env) (od-with-self (od-innermost env)))

;; Record one macro expansion made by OD so a fallback compile replays it once.
;; The second field is FORM with sets for the reader's set forms, which a core macro
;; around it would have made, or #f when there is nothing of the kind in it. FORM
;; may be so already (od-compile-list-form), and the compiler's own equal copy.
(define (od-record-expansion! exp-box form expanded)
  (when exp-box
    (let* ((made? #f)
           (nf (hc-walk-form
                 (lambda (x)
                   (or (hc-macro-visit x)
                       (begin
                         (unless (or (symbol-t? x) (cseq? x) (pvec? x) (pmap? x) (empty-list-t? x)
                                     (keyword-t? x) (string? x) (fixnum? x) (flonum? x)
                                     (boolean? x) (char? x) (jolt-nil? x))
                           (set! made? #t))
                         #f)))
                 (make-eq-hashtable) form))
           (nf* (and (or made? (not (eq? nf form))) nf)))
      (set-box! exp-box (cons (vector form nf* expanded) (unbox exp-box))))))
;; One macro step on FORM, recorded in EXP-BOX -> the expansion, or an hc-raised for an
;; expander that throws. FORM is then the compiler's, which takes what was raised from the
;; record and reports it at its place, without running the expander again.
(define (od-expand-recorded ctx form env objx exp-box)
  (let ((expanded (guard (e (#t (make-hc-raised e))) (od-expand-1 ctx form env objx))))
    (od-record-expansion! exp-box form expanded)
    expanded))

;; Run `jolt-compile-eval-form-fallback` with any expansions already recorded in
;; `exp-box` installed in `hc-replay-expansions` so macros do not expand twice.
;; Always binds `hc-replay-expansions` (even to #f when empty) so a nested tier-up
;; or fallback inside an outer compile never inherits the outer replay list. CONSTS
;; is hc-replay-consts for the compile: a tier-up's, else '().
;; UNIT: the form's unit (ce-new-form-unit), when it is a top-level form that a
;; punt gave up on, so the names it takes are the ones already handed out.
(define (od-fallback-eval form ns outer exp-box consts . unit)
  (let ((exps (and exp-box (unbox exp-box))))
    (parameterize ((hc-replay-expansions (if (pair? exps) (box (reverse exps)) #f))
                   (hc-replay-consts consts)
                   (ce-punted-unit (and (pair? unit) (car unit))))
      (jolt-compile-eval-form-fallback form ns outer))))

;; --- compile context & helpers ----------------------------------------------
(define-record-type od-cctx
  ;; pending-def: (init-form . name) while a def's init is compiled, so the fn
  ;; that init is takes the def's name for its class, as the compiled path does.
  ;; size-box: optional arity-owned box for growing the arity frame when a lazy
  ;; branch compiles.
  ;; tier-ctx: the enclosing arity's od-tier-ctx, or #f when it cannot tier up.
  ;; call-head?: #t while compiling a collection in call-head position (whose
  ;; identity cannot escape).
  ;; site?: #t while compiling what a top-level def's value evaluates outside
  ;; any fn, whose calls name themselves if they throw (od-sited).
  ;; life: the od-life of what is being compiled.
  ;; reads: (local box ...) for the last reads, so far, of each local it may empty.
  (fields punt-k cenv actx (mutable ltvs) exp-box (mutable pending-def)
          size-box tier-ctx (mutable call-head?) (mutable site?) (mutable life) (mutable reads))
  (nongenerative jolt-od-cctx-v8)
  (protocol (lambda (new)
              (case-lambda
                ((punt-k cenv actx ltvs exp-box life)
                 (new punt-k cenv actx ltvs exp-box #f #f #f #f #f life '()))
                ((punt-k cenv actx ltvs exp-box size-box tier-ctx life)
                 (new punt-k cenv actx ltvs exp-box #f size-box tier-ctx #f #f life '()))))))

;; --- a local's last use ------------------------------------------------------
;; The reference empties a local at its last use (Compiler's LocalBindingExpr), so what
;; a loop or a call walks is not held by the local it came in. So does the code here:
;; the last read of a local empties its slot in the frame. Which read is the last comes
;; out as a form compiles, since its parts compile in the order they run: a read makes a
;; box of #t, the next read on its path sets that to #f, and a read whose box still has
;; #t when it runs empties the slot. A form whose parts compile in another order is
;; compiled under od-no-life, where a read empties nothing.
;;
;; What compiles when it is reached (a branch, a catch, a fn) is a read, where it
;; stands, of each local it may name, and is given no others (od-defer).
;;
;; An od-life says which locals a piece of code may empty: those it binds, whose slots
;; start at FLOOR, and those around it that are in FREE. A loop's body runs again, so
;; it may empty none around it. ONCE is #f, or (n . slot) in a ^:once fn, which may
;; empty its N captures as well, both in the frame and in the vector they came in,
;; which SLOT has.
(define-record-type od-life
  (fields floor free once)
  (nongenerative jolt-od-life-v1))
(define od-no-life (make-od-life (most-positive-fixnum) '() #f))

(define (od-with-life cctx life thunk)
  (let ((outer (od-cctx-life cctx)))
    (od-cctx-life-set! cctx life)
    (let ((v (thunk)))
      (od-cctx-life-set! cctx outer)
      v)))

;; L is read here: the read's box, or #f when the slot is to be kept.
(define (od-note-read! cctx l)
  (let* ((reads (od-cctx-reads cctx))
         (prior (assq l reads))
         (others (if prior (remq prior reads) reads))
         (life (od-cctx-life cctx))
         (slot (od-local-slot l))
         (b (and (fixnum? slot) (not (od-local-place l))
                 (or (fx>=? slot (od-life-floor life)) (memq l (od-life-free life)))
                 (box #t))))
    (when prior (for-each (lambda (b) (set-box! b #f)) (cdr prior)))
    (od-cctx-reads-set! cctx (if b (cons (list l b) others) others))
    b))
;; After both branches of an if, whose last reads are all last ones: OTHER has those of
;; the branch compiled first, as od-cctx-reads was after it.
(define (od-join-reads! cctx other)
  (for-each
    (lambda (e)
      (let* ((reads (od-cctx-reads cctx)) (e2 (assq (car e) reads)))
        (cond ((not e2) (od-cctx-reads-set! cctx (cons e reads)))
              ((not (eq? e e2))
               (od-cctx-reads-set! cctx (cons (append e (cdr e2)) (remq e2 reads)))))))
    other))
;; The reads of LOCALS by code that compiles when it is reached, as (local . box) pairs.
;; Once all around that code has compiled, od-last answers the locals it is the last to
;; read.
(define (od-note-reads! cctx locals)
  (let loop ((ls locals) (acc '()))
    (if (null? ls)
        acc
        (let ((b (od-note-read! cctx (car ls))))
          (loop (cdr ls) (if b (cons (cons (car ls) b) acc) acc))))))
(define (od-last reads)
  (let loop ((rs reads) (acc '()))
    (cond ((null? rs) acc)
          ((unbox (cdar rs)) (loop (cdr rs) (cons (caar rs) acc)))
          (else (loop (cdr rs) acc)))))

;; A ^:once fn that runs again finds nil in a capture it has read for the last time, as
;; the reference's field is.
(define (od-empty-slot! frame slot once)
  (vector-set! frame slot #!bwp)
  (when (and once (fx<? slot (car once)))
    (vector-set! (vector-ref frame (cdr once)) slot jolt-nil)))
(define (od-empty-slots! frame locals once)
  (for-each (lambda (l) (od-empty-slot! frame (od-local-slot l) once)) locals))

;; Set by run-corpus.ss (JOLT_CORPUS_READS): called with the name of a local whose read
;; finds its slot empty, which is an error in this file, a part that compiles ahead of
;; one it runs after.
(define od-emptied-read! #f)
;; The code of a read of L, whose slot is a plain one.
(define (od-read-local cctx l)
  (let* ((slot (od-local-slot l))
         (once (od-life-once (od-cctx-life cctx)))
         (last? (od-note-read! cctx l))
         (read
          (cond
            ((not last?) (lambda (frame) (vector-ref frame slot)))
            ((and once (fx<? slot (car once)))
             (lambda (frame)
               (let ((v (vector-ref frame slot)))
                 (when (unbox last?) (od-empty-slot! frame slot once))
                 v)))
            (else
             (lambda (frame)
               (let ((v (vector-ref frame slot)))
                 (when (unbox last?) (vector-set! frame slot #!bwp))
                 v))))))
    (if od-emptied-read!
        (lambda (frame)
          (let ((v (read frame)))
            (when (eq? v #!bwp) (od-emptied-read! (od-local-name l)))
            v))
        read)))

;; The locals of ENV that FORM may read, and whether a macro that is not clojure.core's
;; is in it. That one, or a var's :inline fn, may read any, and a macro of clojure.core
;; none that its form does not name, but for proxy-super, which reads `this`.
(define (od-locals-named actx env form)
  (define named '())
  (define macro? #f)
  (define any? #f)
  (define (add! l) (unless (memq l named) (set! named (cons l named))))
  (define (name! nm) (let ((l (od-env-local env nm))) (and l (begin (add! l) #t))))
  (define (quote? h)
    (and (symbol-t? h) (jolt-nil? (hc-sym-ns h)) (string=? (symbol-t-name h) "quote")))
  (define (called! c)
    (let ((core? (string=? (var-cell-ns c) "clojure.core")))
      (cond ((not (macro-var? c))
             (let ((m (and (not core?) (var-cell-meta c))))
               (when (and (pmap? m) (not (jolt-nil? (jolt-get m od-kw-inline jolt-nil)))) (set! any? #t))))
            ((not core?) (set! macro? #t))
            ((string=? (var-cell-name c) "proxy-super") (name! "this")))))
  (define (scan-meta m quoted?)
    (when (pmap? m)
      (pmap-fold m (lambda (k v a) (unless (or (fixnum? v) (string? v)) (scan v quoted?)) a) #f)))
  (define (scan-pvec f quoted?)
    (let ((n (pvec-count f)))
      (let loop ((i 0))
        (when (fx<? i n) (scan (pvec-nth-d f i jolt-nil) quoted?) (loop (fx+ i 1))))))
  (define (scan-list xs quoted?)
    (when (pair? xs)
      (let ((quoted? (or quoted? (quote? (car xs)))))
        (for-each (lambda (x) (scan x quoted?)) xs))))
  (define (scan f quoted?)
    (cond
      (macro? #f)
      ((symbol-t? f)
       (scan-meta (hc-sym-meta f) quoted?)
       (unless (or (and (jolt-nil? (hc-sym-ns f)) (name! (symbol-t-name f))) quoted?)
         (let ((c (hc-resolve-cell actx f))) (when c (called! c)))))
      ((pair? f) (scan-list f quoted?))
      ((pvec? f) (scan-meta (hc-coll-meta f) quoted?) (scan-pvec f quoted?))
      ((or (cseq? f) (jolt-lazyseq? f))
       (scan-meta (hc-coll-meta f) quoted?) (scan-list (seq->list f) quoted?))
      ((pmap? f)
       (scan-meta (hc-coll-meta f) quoted?)
       (pmap-fold f (lambda (k v a) (scan k quoted?) (scan v quoted?) a) #f))
      ((hc-set? f) (scan-meta (hc-coll-meta f) quoted?) (scan-pvec (hc-set-items f) quoted?))
      (else #f)))
  (scan form #f)
  (values (if (or macro? any?) (od-innermost env) named) macro?))
;; Does FORM mention a macro that is not clojure.core's, outside a quote?
(define (od-mentions-foreign-macro? actx form)
  (let-values (((named macro?) (od-locals-named actx '() form))) macro?))
;; LOCALS and the instances that the places among them read.
(define (od-with-instances locals)
  (fold-left (lambda (ls l)
               (let ((self (and (od-local-place l) (od-place-self l))))
                 (if (and self (not (memq self ls))) (cons self ls) ls)))
             locals locals))
;; FORM, in ENV, compiles when it is reached. The locals it may read, which are the ones
;; it is given, as another may be empty by then, and the reads it is (od-note-reads!).
(define (od-defer cctx env form)
  (if (null? env)
      (values '() '())
      (let-values (((named macro?) (od-locals-named (od-cctx-actx cctx) env form)))
        (let ((ls (od-with-instances named)))
          (values (filter (lambda (l) (memq l ls)) env) (od-note-reads! cctx ls))))))

;; --- what a tier-up needs to know --------------------------------------------
;; What an arity's on-demand compile, and its lazy branches' and catches' after it,
;; learn that deciding its tier-up needs (od-try-tier-arity!). Everything is under
;; od-lazy-mu, and only while open?: the decision closes it, dropping the lists so
;; branches still holding it keep nothing alive.
;;   source:   #(pvec raw-body outer-env), what the compiler is given, once the
;;             arity has compiled
;;   epoch:    jolt-resolve-epoch-in/names its ns before the arity compiled
;;   exps:     the macro expansions made, newest first (od-record-expansion!)
;;   consts:   (cell . value) of each ^:const var inlined, and (cell .
;;             od-not-macro) of each var called while it was no macro
;;   colls:    (form . value) of each collection constant made, whose identity
;;             the compiled code has to keep (od-tier-compile)
;;   branches: (compiled-cell . form) of each lazy branch
;;   refusal:  the first reason not to tier up, or #f
(define-record-type od-tier-ctx
  (fields epoch (mutable source) (mutable exps) (mutable consts) (mutable colls)
          (mutable branches) (mutable refusal) (mutable open?))
  (nongenerative jolt-od-tier-ctx-v2)
  (protocol (lambda (new) (lambda (epoch) (new epoch #f '() '() '() '() #f #t)))))
(define-syntax od-when-tier-open
  (syntax-rules ()
    ((_ tc body ...)
     (when tc
       (jolt-with-mutex od-lazy-mu
         (when (od-tier-ctx-open? tc) body ...))))))
(define (od-tier-ctx-close! tc) (od-tier-ctx-settle! tc (lambda () #f)))
;; Close TC, answering what CHECK does of it just before: nothing another thread's
;; branch learns can fall between the two.
(define (od-tier-ctx-settle! tc check)
  (od-when-tier-open tc
    (let ((answer (check)))
      (od-tier-ctx-open?-set! tc #f)
      (od-tier-ctx-source-set! tc #f)
      (od-tier-ctx-exps-set! tc '())
      (od-tier-ctx-consts-set! tc '())
      (od-tier-ctx-colls-set! tc '())
      (od-tier-ctx-branches-set! tc '())
      answer)))
;; Mark the arity of TC ineligible for tier-up with REASON (first reason wins).
(define (od-tier-ctx-refuse! tc reason)
  (od-when-tier-open tc
    (unless (od-tier-ctx-refusal tc) (od-tier-ctx-refusal-set! tc reason))))
(define (od-refuse-tier! cctx reason) (od-tier-ctx-refuse! (od-cctx-tier-ctx cctx) reason))
;; FORM, a collection or a quote in value position, made the constant V. The same
;; form compiled into two constants (a macro that used an argument twice) is
;; refused: the compiled code could be given only one of them for it.
(define (od-note-tier-coll! cctx form v)
  (let ((tc (od-cctx-tier-ctx cctx)))
    (od-when-tier-open tc
      (if (assq form (od-tier-ctx-colls tc))
          (unless (od-tier-ctx-refusal tc) (od-tier-ctx-refusal-set! tc 'const-coll-dup))
          (od-tier-ctx-colls-set! tc (cons (cons form v) (od-tier-ctx-colls tc)))))))
;; The compiler takes FORM, a branch or a catch body of TC's arity, over. It reports
;; neither the macros it expands nor the constants it makes, for a tier-up to
;; replay, so a form with either keeps the arity on demand. EXP-BOX holds the
;; expansions made before the punt.
(define (od-tier-ctx-note-punted! tc actx form exp-box)
  (when tc
    (cond
      ((od-mentions-foreign-macro? actx form) (od-tier-ctx-refuse! tc 'punted-macro))
      ((or (od-mentions-tier-const? actx form)
           (exists (lambda (e) (od-mentions-tier-const? actx (vector-ref e 2))) (unbox exp-box)))
       (od-tier-ctx-refuse! tc 'punted-const)))))
;; Keep the expansions of one compile unit (the arity, a branch, a catch body) for
;; the tier-up to replay.
(define (od-tier-ctx-note-exps! tc exp-box)
  (when (pair? (unbox exp-box))
    (od-when-tier-open tc
      (od-tier-ctx-exps-set! tc (append (unbox exp-box) (od-tier-ctx-exps tc))))))

;; CCTX for a form whose parts the enclosing arity's tier-up need not know of.
(define (od-cctx-untiered cctx)
  (make-od-cctx (od-cctx-punt-k cctx) (od-cctx-cenv cctx) (od-cctx-actx cctx) '() (od-cctx-exp-box cctx)
                od-no-life))

(define (od-cctx-ns cctx)
  (od-compile-env-ns (od-cctx-cenv cctx)))

(define (od-unchecked-math? cctx)
  (let ((c (vector-ref (od-compile-env-cells (od-cctx-cenv cctx)) 2)))
    (if c (jolt-truthy? (var-cell-deref c)) (hc-unchecked-math?))))

(define (od-punt! cctx reason)
  ((od-cctx-punt-k cctx) (cons 'punt reason)))

(define (od-bump-max! max-box n)
  (when (fx>? n (unbox max-box))
    (set-box! max-box n)))

(define (od-env-lookup env name)
  (let ((l (od-env-local env name))) (and l (od-local-slot l))))
(define (od-env-local env name)
  (let loop ((e env))
    (cond ((null? e) #f)
          ((string=? (od-local-name (car e)) name) (car e))
          (else (loop (cdr e))))))

(define (od-mode-punt-reason)
  (cond
    ((od-compile-files?) 'compile-files)
    ((od-build-aot-cache?) 'aot-cache)
    ((od-gambit-target?) 'gambit)
    ((jolt-check-in-build) 'in-build)
    ((jolt-aot-capture) 'aot-capture)
    ((hc-compiler-direct-linking?) 'direct-linking)
    ((sa-profile-instrumenting?) 'profile)
    ((jolt-debug-locals-instrumenting?) 'debug-locals)
    ((not (eq? jolt-analyze-emit-form ce-default-analyze-emit-form)) 'custom-emit-hook)
    ((hc-invoke-rewriter) 'invoke-rewrite)
    (else #f)))

;; Grow frame vector from `live-n` live slots to `needed` slots. LAST are the locals
;; that only code running on the new one still reads.
(define (od-grow-frame frame live-n needed last)
  (let ((nf (make-vector needed #!bwp))
        (copy-n (fxmin live-n (vector-length frame))))
    (let loop ((i 0))
      (when (fx<? i copy-n)
        (vector-set! nf i (vector-ref frame i))
        (loop (fx+ i 1))))
    (od-empty-slots! frame last #f)
    nf))

;; What a fn made here captures of FRAME: SLOTS of it, in a vector of K, one for each
;; slot the frame has around the fn. READS are the reads that is (od-note-reads!), in a
;; fn of ONCE (od-life).
(define (od-copy-caps frame k slots reads once)
  (let ((c (make-vector k #!bwp)))
    (let loop ((ss slots))
      (when (pair? ss)
        (vector-set! c (car ss) (vector-ref frame (car ss)))
        (loop (cdr ss))))
    (let loop ((rs reads))
      (when (pair? rs)
        (when (unbox (cdar rs)) (od-empty-slot! frame (od-local-slot (caar rs)) once))
        (loop (cdr rs))))
    c))
(define (od-frame-slot l) (let ((s (od-local-slot l))) (if (pair? s) (car s) s)))

;; Build &env pmap for macro expansion ONLY when lexical locals exist.
(define (od-amp-env env)
  (if (null? env)
      empty-pmap
      (let loop ((e env) (m empty-pmap))
        (if (null? e)
            m
            (loop (cdr e) (jolt-assoc1 m (jolt-symbol #f (od-local-name (car e))) jolt-nil))))))

;; Expand one macro step on `form` in `ctx`/`env`.
;; Runs hc-sq-expand-all first (zero-alloc when no syntax-quote is present)
;; so macros inspecting their args see lowered backticks.
;; OBJX is the class path the expander sees around FORM (jolt.analyzer.objx
;; expand-1-in), which a reify names its class by: od-objx-path's, or :top.
(define od-objx-cell #f)
(define (od-expand-1 ctx form env objx)
  (unless od-objx-cell
    (set! od-objx-cell (var-cell-lookup "jolt.analyzer.objx" "*objx*")))
  (let* ((f (hc-sq-expand-all ctx form))
         (step (lambda () (hc-expand-1-raw ctx f (od-amp-env env)))))
    (hc-propagate-pos form
      (if od-objx-cell (dyn-with-frame (list (cons od-objx-cell objx)) step) (step)))))

;; Unwrap (with-meta [params] meta) -> [params], the metadata on it.
(define (od-strip-arglist-meta x)
  (if (and (cseq? x) (not (empty-list-t? x)))
      (let ((items (seq->list x)))
        (if (and (fx=? (length items) 3)
                 (symbol-t? (car items))
                 (string=? (symbol-t-name (car items)) "with-meta")
                 (pvec? (cadr items)))
            (if (pmap? (caddr items))
                (jolt-with-meta (cadr items) (caddr items))
                (cadr items))
            x))
      x))

;; Does `sym` resolve to `clojure.core/<target-name>` (and not shadowed)?
(define (od-core-sym? ctx sym target-name)
  (and (symbol-t? sym)
       (let ((nm (symbol-t-name sym))
             (sns (hc-sym-ns sym)))
         (cond
           ((not (jolt-nil? sns))
            (and (string=? sns "clojure.core") (string=? nm target-name)))
           ((string=? nm target-name)
            (let ((c (hc-resolve-cell ctx sym)))
              (and c (string=? (var-cell-ns c) "clojure.core")
                   (string=? (var-cell-name c) target-name))))
           (else #f)))))

;; --- quoted materialization --------------------------------------------------
;; The value of a quoted form. A live value that is not data (a fn or a
;; StringBuilder a macro put there) punts: the compiler rebuilds it or refuses it.
(define (od-quoted cctx form)
  (cond
    ((hc-literal? form) form)
    ;; A macro can quote a Class in metadata. Resolve it like a class
    ;; symbol so one type hint need not compile a whole table of vars (SCI).
    ((hc-class-value? form) (jolt-class-for (hc-class-value-name form)))
    ((symbol-t? form)
     (let ((m (hc-sym-meta form))
           (sns (hc-sym-ns form))
           (nm (symbol-t-name form)))
       (let ((ns-arg (if (jolt-nil? sns) #f sns)))
         (if (and (pmap? m) (fx>? (pmap-cnt m) 0))
             (jolt-symbol/meta ns-arg nm (od-quoted cctx m))
             (jolt-symbol ns-arg nm)))))
    ((hc-set? form)
     (let* ((items (hc-set-items form))
            (n (pvec-count items)))
       (let loop ((i 0) (s empty-pset))
         (if (fx<? i n)
             (loop (fx+ i 1) (pset-conj s (od-quoted cctx (pvec-nth-d items i jolt-nil))))
             (let ((m (hc-coll-meta form)))
               (if (jolt-nil? m) s (jolt-with-meta s (od-quoted cctx m))))))))
    ((empty-list-t? form) form)
    ((or (cseq? form) (jolt-lazyseq? form))
     (let* ((xs (seq->list form))
            (res (list->jolt-list (map-flat (lambda (x) (od-quoted cctx x)) xs)))
            (m (hc-coll-meta form)))
       (if (pmap? m)
           (let ((m2 (jolt-dissoc m od-kw-file)))
             (if (fx>? (pmap-cnt m2) 0) (jolt-with-meta res (od-quoted cctx m2)) res))
           res)))
    ((pvec? form)
     (let* ((n (pvec-count form))
            (v (make-vector n)))
       (let loop ((i 0))
         (when (fx<? i n)
           (vector-set! v i (od-quoted cctx (pvec-nth-d form i jolt-nil)))
           (loop (fx+ i 1))))
       (let ((pv (make-pvec v))
             (m (hc-coll-meta form)))
         (if (jolt-nil? m) pv (jolt-with-meta pv (od-quoted cctx m))))))
    ((hc-map? form)
     (let* ((pairs (hc-map-pairs form))
            (n (pvec-count pairs)))
       (let loop ((i 0) (acc empty-pmap))
         (if (fx<? i n)
             (let ((pr (pvec-nth-d pairs i jolt-nil)))
               (loop (fx+ i 1)
                     (jolt-assoc1 acc
                                  (od-quoted cctx (pvec-nth-d pr 0 jolt-nil))
                                  (od-quoted cctx (pvec-nth-d pr 1 jolt-nil)))))
             (let ((m (hc-coll-meta form)))
               (if (jolt-nil? m) acc (jolt-with-meta acc (od-quoted cctx m))))))))
    ((hc-inst? form) (jolt-inst-from-string (hc-inst-source form)))
    ((hc-uuid? form) (jolt-uuid-from-string (hc-uuid-source form)))
    ((hc-bigdec? form) (jolt-bigdec-from-string (hc-bigdec-source form)))
    ;; a copy, as compiled code makes: a constant does not follow the object
    ((jutil-rebuild-class form)
     (od-refuse-tier! cctx 'embedded-coll)
     (jutil-rebuild form (lambda (x) (od-quoted cctx x))))
    ((hc-regex? form) form)
    (else (od-punt! cctx 'embedded-value))))

;; --- call / apply helpers ---------------------------------------------------
;; The deftype macro supplies a literal field key, index and width. Even if a
;; branch with a user macro keeps the method from tiering up, cache its slot
;; by descriptor. The ordinary field helpers handle a different layout, final
;; fields and primitive coercion. Dynamic operands still run through the op.
(define (od-slot-site proc args avec)
  (and (or (eq? proc jrec-slot-read) (eq? proc jrec-slot-write!))
       (keyword-t? (cadr args)) (fixnum? (caddr args)) (fixnum? (cadddr args))
       (let ((site (jrec-field-site-make)) (obj-fn (vector-ref avec 0)) (key (cadr args)))
         (if (eq? proc jrec-slot-read)
             (lambda (frame) (jrec-own-field site (obj-fn frame) key))
             (let ((val-fn (vector-ref avec 4)))
               (lambda (frame)
                 (let* ((obj (obj-fn frame)) (v (val-fn frame)))
                   (jolt-set-own-field! site obj key v))))))))

(define (od-apply-proc proc avec)
  (let ((n (vector-length avec)))
    (case n
      ((0) (lambda (frame) (proc)))
      ((1) (let ((a0 (vector-ref avec 0)))
             (lambda (frame) (proc (a0 frame)))))
      ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
             (lambda (frame) (let* ((v0 (a0 frame)) (v1 (a1 frame))) (proc v0 v1)))))
      ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
             (lambda (frame) (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame))) (proc v0 v1 v2)))))
      ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                 (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
             (lambda (frame) (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)) (v3 (a3 frame)))
                               (proc v0 v1 v2 v3)))))
      (else
       (lambda (frame)
         (let loop ((i 0) (acc '()))
           (if (fx<? i n)
               (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
               (apply proc (reverse acc)))))))))

(define (od-apply-fn fn-fn avec)
  (let ((n (vector-length avec)))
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
               (let* ((f (fn-fn frame)) (v0 (a0 frame)) (v1 (a1 frame))
                      (v2 (a2 frame)) (v3 (a3 frame)))
                 (if (procedure? f) (f v0 v1 v2 v3) (jolt-invoke-t4 f v0 v1 v2 v3))))))
      (else
       (lambda (frame)
         (let* ((f (fn-fn frame))
                (vs (let loop ((i 0) (acc '()))
                      (if (fx<? i n)
                          (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                          (reverse acc)))))
           (if (procedure? f) (apply f vs) (apply jolt-invoke f vs))))))))

(define (od-apply-var-cell cell avec)
  (let ((n (vector-length avec)))
    (case n
      ((0) (lambda (frame)
             (let ((f (var-cell-deref cell)))
               (if (procedure? f) (f) (jolt-invoke-t0 f)))))
      ((1) (let ((a0 (vector-ref avec 0)))
             (lambda (frame)
               (let* ((f (var-cell-deref cell)) (v0 (a0 frame)))
                 (if (procedure? f) (f v0) (jolt-invoke-t1 f v0))))))
      ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
             (lambda (frame)
               (let* ((f (var-cell-deref cell)) (v0 (a0 frame)) (v1 (a1 frame)))
                 (if (procedure? f) (f v0 v1) (jolt-invoke-t2 f v0 v1))))))
      ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
             (lambda (frame)
               (let* ((f (var-cell-deref cell)) (v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                 (if (procedure? f) (f v0 v1 v2) (jolt-invoke-t3 f v0 v1 v2))))))
      ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                 (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
             (lambda (frame)
               (let* ((f (var-cell-deref cell)) (v0 (a0 frame)) (v1 (a1 frame))
                      (v2 (a2 frame)) (v3 (a3 frame)))
                 (if (procedure? f) (f v0 v1 v2 v3) (jolt-invoke-t4 f v0 v1 v2 v3))))))
      (else
       (lambda (frame)
         (let* ((f (var-cell-deref cell))
                (vs (let loop ((i 0) (acc '()))
                      (if (fx<? i n)
                          (loop (fx+ i 1) (cons ((vector-ref avec i) frame) acc))
                          (reverse acc)))))
           (if (procedure? f) (apply f vs) (apply jolt-invoke f vs))))))))

;; --- fn class names ---------------------------------------------------------
;; The class a fn compiles into, named as jolt.analyzer's fn-objx-env names it:
;; the enclosing class (or the namespace), then $name for a fn a def names at
;; namespace level, $name__N for one a def names inside another class or for a
;; named fn, $fn__N for any other; a top-level form that is not a def is the
;; class ns$evalN; a type's method is OF the class its arglist names, and code the
;; reference has inline is in the class around it. N comes from objx-pos-id, from
;; the form's position counted
;; from the top-level form's first line, so a fn is named the same here as on
;; the compiled path. The analyzer's other classes (a try or loop wrapped in a
;; fn of its own) are not tracked: a fn inside one names itself after the fn
;; around it.
(define od-kw-form-hash (keyword "jolt.analyzer.objx" "form-hash"))
(define od-kw-jolt-defn (keyword "jolt" "defn"))
(define od-pos-id-cell #f)

;; A top-level form whose head names a def* runs at namespace level; any other
;; is the class ns$evalN (jolt.analyzer.load-eval def-head?).
(define (od-def-form? form)
  (and (cseq? form) (not (empty-list-t? form))
       (let ((h (seq-first form)))
         (and (symbol-t? h)
              (let ((n (symbol-t-name h)))
                (and (fx>=? (string-length n) 3)
                     (string=? (substring n 0 3) "def")
                     (not (member n '("defmethod-setup" "defmulti-setup")))))))))

;; defn's own fn* carries ^:jolt/defn on its name: its class is the def's.
(define (od-defn-self-name? sym)
  (let ((m (hc-sym-meta sym)))
    (and (pmap? m) (jolt-truthy? (jolt-get m od-kw-jolt-defn jolt-nil)))))

;; THUNK with a class's position counted as the unit CENV is of counts it.
(define (od-with-unit cenv thunk)
  (parameterize ((jolt-emit-line-base (od-compile-env-line-base cenv))
                 (jolt-emit-form (od-compile-env-unit cenv)))
    (thunk)))

(define (od-pos-id cenv form hash?)
  (unless od-pos-id-cell
    (set! od-pos-id-cell (var-cell-lookup "jolt.analyzer.objx" "objx-pos-id")))
  (let* ((pos (hc-form-position form))
         (id (and od-pos-id-cell
                  (od-with-unit cenv
                    (lambda ()
                      (jolt-invoke (var-cell-deref od-pos-id-cell)
                                   (if (and hash? (pmap? pos) (jolt-emit-line-base))
                                       (jolt-assoc1 pos od-kw-form-hash (jolt-emit-form-hash))
                                       pos)))))))
    (cond ((string? id) id)
          ((number? id) (number->string id))
          (else (od-next-anon-id)))))

(define od-anon-id 0)
(define (od-next-anon-id)
  (jolt-with-mutex od-stats-mu
    (set! od-anon-id (+ od-anon-id 1))
    (number->string od-anon-id)))

(define (od-class-seg simple)
  (let ((m (class-munge-name simple)))
    (let loop ((cs (string->list m)) (acc '()))
      (cond ((null? cs) (apply string-append "$" (reverse acc)))
            ((char=? (car cs) #\.) (loop (cdr cs) (cons "_DOT_" acc)))
            (else (loop (cdr cs) (cons (string (car cs)) acc)))))))

(define (od-top-eval-class cenv form)
  (string-append (class-munge-name (od-compile-env-ns cenv))
                 (od-class-seg (string-append "eval" (od-pos-id cenv form #t)))))

;; The path of the class code under CENV sits in, or nil at namespace level.
(define od-kw-class (keyword #f "class"))
(define od-kw-top (keyword #f "top"))
(define (od-objx-path cenv)
  (let ((c (od-compile-env-objx cenv)))
    (if c (jolt-vector (jolt-assoc1 empty-pmap od-kw-class c)) jolt-nil)))

;; KIND is named (a named fn), def (a fn a def names NAME) or fn.
(define (od-fn-class-name cenv form kind name)
  (guard (e (#t #f))
    (let ((objx (od-compile-env-objx cenv)))
      (string-append
        (or objx (class-munge-name (od-compile-env-ns cenv)))
        (od-class-seg
          (case kind
            ((named) (string-append name "__" (od-pos-id cenv form (not objx))))
            ((def) (if objx (string-append name "__" (od-pos-id cenv form #f)) name))
            (else (string-append "fn__" (od-pos-id cenv form (not objx))))))))))

;; --- lazy per-arity fn representation & on-demand compilation ---------------
(define od-tier-threshold-cache 'unset)
(define (od-tier-threshold)
  (let ((c od-tier-threshold-cache))
    (if (eq? c 'unset)
        (let* ((e (getenv "JOLT_OD_TIER_THRESHOLD"))
               (n (and (string? e) (string->number e)))
               (v (if (and (fixnum? n) (fx>=? n 0)) n 64)))
          (set! od-tier-threshold-cache v)
          v)
        c)))

;; An arity's on-demand code. size-box: its frame size, which a lazy branch may
;; grow. direct: when the compiler took the arity, its procedure, or (factory .
;; outer-env) for one with captures; else #f. lazy?: may a branch grow the frame?
;; caps-slot: where the body of a ^:once fn has the vector of its captures, else #f.
(define-record-type od-arity-code
  (fields size-box body pbase self-slot direct lazy? caps-slot)
  (nongenerative jolt-od-arity-code-v2))

(define-record-type od-lazy-arity
  (fields n-fixed variadic? pvec raw-body
          ;; its od-arity-code, or #f before the first call
          (mutable compiled)
          ;; cached 0-capture fast proc for multi-arity dispatch (or #f)
          (mutable fast-proc)
          ;; tier-up state: #f (eligible), 'compiling, 'done, proc0 (0-cap), or (cons factory outer-env)
          (mutable tier-state)
          ;; its od-tier-ctx until tier-up is decided, or #f
          (mutable tier-ctx)
          ;; countdown to tier-up across all instances of this arity
          (mutable calls-left))
  (nongenerative jolt-od-lazy-arity-v3)
  (protocol (lambda (new)
              (lambda (n-fixed variadic? pvec raw-body compiled)
                (new n-fixed variadic? pvec raw-body compiled #f #f #f (od-tier-threshold))))))

(define-record-type od-lazy-fn-spec
  (fields cenv fn-name nc cap-env mask vfixed single?
          single-arity fixed-vec var-arity
          is-fn-macro?
          ;; the JVM class name (class f) reports, or #f; see od-fn-class-name
          class-name
          (mutable class-token)
          ;; the var's name for a defn's fn (od-defn-self-name), or #f
          defn-name
          ;; is it ^:once, with captures to let go of?
          once?)
  (nongenerative jolt-od-lazy-fn-spec-v5))

;; Report the class name of a lazy fn so
;; (class f), (str f) and ArityException messages name it as the compiled path
;; would rather than as the AFunction$fn__0 stand-in.
(define (od-lazy-fn-proc-spec p)
  (and (wrapper-procedure? p)
       (let ((d (wrapper-procedure-data p)))
         (and (od-lazy-fn-spec? d) (od-lazy-fn-spec-class-name d) d))))
(define od-prev-class-name-hook procedure-class-name-hook)
(set! procedure-class-name-hook
  (lambda (p)
    (let ((spec (od-lazy-fn-proc-spec p)))
      (if spec
          (od-lazy-fn-spec-class-name spec)
          (od-prev-class-name-hook p)))))
(define od-prev-class-token-hook procedure-class-token-hook)
(set! procedure-class-token-hook
  (lambda (p)
    (let ((spec (od-lazy-fn-proc-spec p)))
      (if spec
          (or (od-lazy-fn-spec-class-token spec)
              (let ((t (jolt-class-for (od-lazy-fn-spec-class-name spec))))
                (od-lazy-fn-spec-class-token-set! spec t)
                t))
          (od-prev-class-token-hook p)))))

;; Inspect raw parameter vector `pvec` (may contain destructuring patterns)
;; -> (values n-fixed variadic? plain-syms?)
;; A primitive hint (^long x, ^double [a b]) makes the compiler coerce the
;; value; this evaluator does not, so whatever carries one is punted.
(define (od-tag-name m)
  (let ((t (if (pmap? m) (jolt-get m od-kw-tag jolt-nil) jolt-nil)))
    (cond ((symbol-t? t) (symbol-t-name t)) ((string? t) t) (else #f))))
(define (od-prim-tag? m)
  (and (pmap? m)
       (let ((t (jolt-get m od-kw-tag jolt-nil)))
         (and (symbol-t? t) (jolt-nil? (hc-sym-ns t))
              (member (symbol-t-name t) '("long" "double" "int" "float" "short" "byte"))
              #t))))
;; An array hint makes the compiler read the array strictly (a nil is the
;; NullPointerException), and a functional interface's adapts the fn bound to it.
(define (od-strict-tag? tag)
  (let* ((nm (cond ((string? tag) tag)
                   ((symbol-t? tag) (and (jolt-nil? (hc-sym-ns tag)) (symbol-t-name tag)))
                   (else #f)))
         (starts? (lambda (s p)
                    (let ((n (string-length p)))
                      (and (fx>? (string-length s) n) (string=? (substring s 0 n) p))))))
    (if (not nm)
        (symbol-t? tag)                 ; an array class symbol, String/1
        (or (member nm '("bytes" "shorts" "ints" "longs" "floats" "doubles" "chars"
                         "booleans" "objects"))
            (starts? nm "[")
            (let* ((c (resolve-class-hint nm)) (c (if (string? c) c nm)))
              (or (starts? c "[") (starts? c "java.util.function.")
                  (member c '("java.io.FileFilter" "java.io.FilenameFilter"))))))))
(define (od-prim-hinted-sym? x)
  (and (symbol-t? x)
       (or (od-prim-tag? (hc-sym-meta x))
           (let ((t (od-sym-tag x))) (and t (od-strict-tag? t) #t)))))
(define (od-tagged-sym? x)
  (let ((m (hc-sym-meta x)))
    (and (pmap? m) (not (jolt-nil? (jolt-get m od-kw-tag jolt-nil))))))
;; Might the compiler type INIT as a primitive, which a class hint on its local
;; contradicts (jolt.analyzer.hints/prim-init-cast-kind)? No for a value that is
;; not a number, a var, a constructor call, and a call of a local or of a fn from
;; outside clojure.core with no primitive return; anything else may be one.
(define (od-maybe-prim-init? cctx env init)
  (cond
    ((number? init) #t)
    ((symbol-t? init)
     (and (jolt-nil? (hc-sym-ns init)) (od-env-local env (symbol-t-name init)) #t))
    ((or (jolt-lazyseq? init) (and (cseq? init) (not (empty-list-t? init))))
     (let ((h (jolt-first init)))
       (if (symbol-t? h)
           (let* ((nm (symbol-t-name h)) (n (string-length nm)))
             (not (or (and (jolt-nil? (hc-sym-ns h)) (od-env-local env nm))
                      (member nm '("new" "quote" "fn" "fn*"))
                      (and (fx>? n 1) (char=? (string-ref nm (fx- n 1)) #\.))
                      (let ((c (hc-resolve-cell (od-cctx-actx cctx) h)))
                        (and c (not (macro-var? c))
                             (not (string=? (var-cell-ns c) "clojure.core"))
                             (not (od-kinded? cctx env 'double init))
                             (not (od-kinded? cctx env 'long init)))))))
           #t)))
    (else #f)))
(define (od-prim-hinted-params? pvec)
  (or (od-prim-tag? (hc-coll-meta pvec))
      (let ((n (pvec-count pvec)))
        (let loop ((i 0))
          (and (fx<? i n)
               (or (od-prim-hinted-sym? (pvec-nth-d pvec i jolt-nil))
                   (loop (fx+ i 1))))))))

;; Could FORM recur onto the enclosing loop or arity: does it mention `recur`
;; outside a quote or a nested loop/fn (whose recur is its own), or name a macro
;; from outside clojure.core, whose expansion may hold a recur its call doesn't
;; show, and which a threading macro is given as an argument? A branch that could is compiled with its `if`, not lazily: a punt found
;; only once the loop is running could not be handed to the compiler, which has
;; no way to recur into this frame. clojure.core's macros only recur in a loop
;; of their own, so their calls are scanned like any other list.
(define (od-foreign-macro? actx h)
  (let ((c (hc-resolve-cell actx h)))
    (and c (macro-var? c) (not (string=? (var-cell-ns c) "clojure.core")))))
(define (od-mentions-recur? actx form)
  (let scan ((form form))
    (cond
      ((symbol-t? form)
       (or (and (jolt-nil? (hc-sym-ns form)) (string=? (symbol-t-name form) "recur"))
           (od-foreign-macro? actx form)))
      ((pvec? form)
       (let ((n (pvec-count form)))
         (let loop ((i 0))
           (and (fx<? i n)
                (or (scan (pvec-nth-d form i jolt-nil))
                    (loop (fx+ i 1)))))))
      ((or (cseq? form) (jolt-lazyseq? form))
       (let ((items (seq->list form)))
         (and (pair? items)
              (let ((h (car items)))
                (cond
                  ((and (symbol-t? h) (jolt-nil? (hc-sym-ns h))
                        (member (symbol-t-name h) '("quote" "loop" "loop*" "fn" "fn*")))
                   #f)
                  (else
                   (let loop ((xs items))
                     (and (pair? xs)
                          (or (scan (car xs)) (loop (cdr xs)))))))))))
      (else #f))))

;; A parameter list: how many are fixed, whether one is a rest, and whether each is a
;; plain symbol. The count is #f for a list no fn has (hints.clj parse-params): a
;; qualified name, or an & that other than one name follows.
(define (od-scan-params pvec)
  (define (amp? p) (and (symbol-t? p) (string=? (symbol-t-name p) "&")))
  (define (qualified? p) (and (symbol-t? p) (not (jolt-nil? (hc-sym-ns p)))))
  (let ((n (pvec-count pvec)))
    (let loop ((i 0) (plain? #t))
      (if (fx>=? i n)
          (values i #f plain?)
          (let ((p (pvec-nth-d pvec i jolt-nil)))
            (cond
              ((qualified? p) (values #f #f #f))
              ((amp? p)
               (let ((rp (and (fx=? (fx+ i 2) n) (pvec-nth-d pvec (fx+ i 1) jolt-nil))))
                 (if (or (not rp) (amp? rp) (qualified? rp))
                     (values #f #t #f)
                     (values i #t (and plain? (symbol-t? rp))))))
              (else (loop (fx+ i 1) (and plain? (symbol-t? p))))))))))

;; Does a map lead the body of a fn, with a form after it? It is the condition map,
;; which is no code of the body, whether or not it has :pre or :post.
(define (od-has-conditions? raw-body)
  (and (pair? raw-body)
       (pair? (cdr raw-body))
       (hc-map? (car raw-body))))

;; Extract fixed param names (list of strings) and optional rest param name (string or #f)
;; from a plain-symbol pvec.
;; NAME's tag among the params of PVEC, the last one by that name.
(define (od-param-tag pvec name)
  (let loop ((i (fx- (pvec-count pvec) 1)))
    (and (fx>=? i 0)
         (let ((p (pvec-nth-d pvec i jolt-nil)))
           (if (and (symbol-t? p) (string=? (symbol-t-name p) name))
               (od-sym-tag p)
               (loop (fx- i 1)))))))
(define (od-plain-param-names pvec)
  (let ((n (pvec-count pvec)))
    (let loop ((i 0) (fixed '()))
      (if (fx>=? i n)
          (values (reverse fixed) #f)
          (let ((p (pvec-nth-d pvec i jolt-nil)))
            (if (and (symbol-t? p) (jolt-nil? (hc-sym-ns p))
                     (string=? (symbol-t-name p) "&"))
                (let ((rp (pvec-nth-d pvec (fx+ i 1) jolt-nil)))
                  (values (reverse fixed) (symbol-t-name rp)))
                (loop (fx+ i 1) (cons (symbol-t-name p) fixed))))))))

;; Expand one destructuring or pre/post arity through clojure.core/fn on demand.
;; Returns (values expanded-pvec expanded-body-list) or #f on unexpected shape.
(define (od-expand-arity-via-fn actx pvec raw-body env)
  (let* ((form (apply jolt-list (cons od-sym-core-fn (cons pvec raw-body))))
         (exp (od-expand-1 actx form env jolt-nil)))
    (if (and (cseq? exp) (not (empty-list-t? exp)))
        (let* ((items (seq->list exp))
               (rest1 (cdr items))
               ;; skip optional name
               (rest2 (if (and (pair? rest1) (symbol-t? (car rest1))) (cdr rest1) rest1)))
          (cond
            ((and (pair? rest2) (pvec? (od-strip-arglist-meta (car rest2))))
             (values (od-strip-arglist-meta (car rest2)) (cdr rest2)))
            ((and (pair? rest2) (cseq? (car rest2)))
             (let ((cl (seq->list (car rest2))))
               (values (od-strip-arglist-meta (car cl)) (cdr cl))))
            (else (values #f #f))))
        (values #f #f))))

;; A rest param's value as the arguments that pass it on: the seq itself, unwalked
;; (it may be infinite), as jolt-apply* hands one to a variadic fn.
(define (od-rest-args rs)
  (if (jolt-nil? rs) '() (list (make-lazy-rest rs))))

;; The name SPEC's arity is compiled under when it is a defn's only one, so its
;; self-calls get the compiler's direct path (calls/defn-self-call), else #f.
(define (od-defn-self-name spec ns outer-env)
  (let* ((dn (od-lazy-fn-spec-defn-name spec))
         (cell (and dn (od-lazy-fn-spec-single? spec) (null? outer-env)
                    (var-cell-lookup ns dn))))
    (and cell (not (var-cell-dynamic? cell)) dn)))

;; BODY in a fn* that binds SYMS, in nested ones past od-max-params.
(define (od-wrap-const-syms syms body)
  (if (null? syms)
      body
      (let ((p (od-split-at syms od-max-params)))
        (jolt-list od-sym-fn* (make-pvec (list->vector (car p)))
                   (if (null? (cdr p)) body (od-wrap-const-syms (cdr p) body))))))

;; PROC, compiled from od-wrap-const-syms of the symbols of VALS, applied to them.
(define (od-apply-const-vals proc vals)
  (let loop ((p proc) (vs vals))
    (if (null? vs)
        p
        (let ((sp (od-split-at vs od-max-params)))
          (if (null? (cdr sp))
              (apply p vs)
              (loop (apply p (car sp)) (cdr sp)))))))

;; Build the fallback/tier-up fn* form for an arity, preserving the arity's
;; enclosing class name (:jolt/objx on pvec) and top-level line base (:line on
;; the outer form) so nested fns compile with identical class names.
;; DEFN-SELF-NAME is od-defn-self-name's answer; it does not name the class, which
;; :jolt/objx has. CONST-SYMS are bound outside OUTER-ENV, to be applied first
;; (od-apply-const-vals). A place in OUTER-ENV is one inside too (od-compile-fn), which
;; the mark that kept it one says to the compiler.
(define (od-wrap-arity-for-fallback spec cenv pvec raw-body outer-env defn-self-name const-syms)
  (let* ((cls (od-lazy-fn-spec-class-name spec))
         (mark (lambda (v k x)
                 (let ((m (jolt-meta v)))
                   (jolt-with-meta v (jolt-assoc1 (if (pmap? m) m empty-pmap) k x)))))
         (pvec* (if (string? cls) (mark pvec od-kw-jolt-objx cls) pvec))
         (pvec* (if (exists od-local-place outer-env) (mark pvec* od-kw-same-objx #t) pvec*))
         (fn* (if (od-lazy-fn-spec-once? spec) od-sym-once-fn* od-sym-fn*))
         (fn-form
          (if defn-self-name
              (let ((self-sym (jolt-symbol/meta #f defn-self-name
                                                (jolt-assoc1 empty-pmap od-kw-jolt-defn #t))))
                (apply jolt-list (cons fn* (cons self-sym (cons pvec* raw-body)))))
              (apply jolt-list (cons fn* (cons pvec* raw-body)))))
         (wrapped1 (if (null? outer-env) fn-form (od-capture-fn outer-env fn-form)))
         (wrapped0 (if (null? const-syms) wrapped1 (od-wrap-const-syms const-syms wrapped1)))
         (lb (od-compile-env-line-base cenv)))
    (if (and (fixnum? lb) (fx>? lb 0))
        (let ((m (jolt-meta wrapped0)))
          (jolt-with-meta wrapped0
            (jolt-assoc1 (if (pmap? m) m empty-pmap) od-kw-line lb)))
        wrapped0)))

;; Compile one `od-lazy-arity` on demand (called on first invocation of that arity).
;; Returns its `od-arity-code` and caches it on `arity`.
(define (od-force-arity! spec arity)
  (or (od-lazy-arity-compiled arity)
      (let* ((t0 (jolt-mono-nanos))
             (cenv (let ((c (od-lazy-fn-spec-cenv spec))
                         (cls (od-lazy-fn-spec-class-name spec)))
                     (if cls (od-cenv-in-class c cls) c)))
             (ns (od-compile-env-ns cenv))
             (epoch (jolt-resolve-epoch-in/names ns))
             (fn-name (od-lazy-fn-spec-fn-name spec))
             (nc (od-lazy-fn-spec-nc spec))
             (cap-env (od-lazy-fn-spec-cap-env spec))
             (pvec0 (od-lazy-arity-pvec arity))
             (raw-body0 (od-lazy-arity-raw-body arity)))
        (od-with-compile-env cenv
          (lambda ()
            (let* ((actx (make-analyze-ctx ns))
                   ;; fn is a macro, so its body holds sets, not the reader's forms
                   ;; for them, whose elements run in another order
                   (raw-body0 (if (od-lazy-fn-spec-is-fn-macro? spec)
                                  (map (lambda (x) (hc-macro-arg/ctx actx x)) raw-body0)
                                  raw-body0))
                   (needs-expand?
                    (and (od-lazy-fn-spec-is-fn-macro? spec)
                         (let-values (((nf var? plain?) (od-scan-params pvec0)))
                           (or (not plain?) (od-has-conditions? raw-body0))))))
              (let-values (((pvec raw-body)
                            (if needs-expand?
                                (let-values (((ep eb) (od-expand-arity-via-fn actx pvec0 raw-body0 cap-env)))
                                  (if ep (values ep eb) (values pvec0 raw-body0)))
                                (values pvec0 raw-body0))))
                (let-values (((fixed-names rest-name) (od-plain-param-names pvec)))
                  (let* ((self-slot (and fn-name nc))
                         (pbase (if self-slot (fx+ nc 1) nc))
                         (env0 (if self-slot (cons (make-od-local fn-name self-slot) cap-env) cap-env))
                         (outer-env (od-dedup-env env0))
                         (nf (length fixed-names))
                         (nparams (if rest-name (fx+ nf 1) nf))
                         (env1 (let loop ((ps fixed-names) (slot pbase) (e env0))
                                 (if (null? ps)
                                     (if rest-name
                                         (cons (make-od-local rest-name slot) e)
                                         e)
                                     (loop (cdr ps) (fx+ slot 1) (cons (make-od-local (car ps) slot #f (od-param-tag pvec (car ps))) e)))))
                         ;; one that recurs to its start reads its captures again
                         (caps-slot (and (od-lazy-fn-spec-once? spec)
                                         (not (exists (lambda (f) (od-mentions-recur? actx f)) raw-body))
                                         (fx+ pbase nparams)))
                         (next-slot (fx+ pbase nparams (if caps-slot 1 0)))
                         (life (make-od-life pbase (if caps-slot cap-env '())
                                             (and caps-slot (cons nc caps-slot))))
                         (max-box (box next-slot))
                         (tier-eligible? (and (fx>? (od-tier-threshold) 0)
                                              (not (od-has-letfn-local? outer-env))))
                         (exp-box (box '()))
                         (tier-ctx (and tier-eligible? (make-od-tier-ctx epoch)))
                         (body-cell (box #f))
                         (rtarget (make-od-recur-target pbase nparams body-cell #f))
                         (res
                          (call/1cc
                            (lambda (punt-k)
                              (when (or (od-prim-hinted-params? pvec0) (od-prim-hinted-params? pvec))
                                (punt-k (cons 'punt 'prim-hint)))
                              (let ((cctx (make-od-cctx punt-k cenv actx '() exp-box
                                                        max-box tier-ctx life)))
                                (let ((bfn (od-compile-body raw-body cctx env1 next-slot max-box rtarget #t)))
                                  (let ((ltvs (reverse (od-cctx-ltvs cctx))))
                                    (unless (null? ltvs)
                                      (for-each (lambda (p) (set-box! (car p) ((cdr p)))) ltvs)))
                                  bfn))))))
                    (if (and (pair? res) (eq? (car res) 'punt))
                        ;; Fallback: compile this single arity via standard compile-eval!
                        ;; Bind self-name (when present) as an outer param receiving the outer
                        ;; wrapper from frame[self-slot] so multi-arity self-calls reach all
                        ;; arities rather than only this single arity.
                        (let* ((_ (od-record-punt! (cdr res)))
                               (_ (od-tier-ctx-close! tier-ctx))
                               (wrapped (od-wrap-arity-for-fallback spec cenv pvec raw-body outer-env
                                                                    (od-defn-self-name spec ns outer-env) '()))
                               (proc0 (od-fallback-eval wrapped ns #f exp-box '()))
                               (direct (if (null? outer-env)
                                           proc0
                                           (cons proc0 outer-env))))
                          (let* ((cap-caller (and (pair? outer-env)
                                                  (od-make-frame-capture-caller proc0 outer-env #f)))
                                 (fb-fn
                                  (if (null? outer-env)
                                      (lambda (frame)
                                        (let ((args (let loop ((i 0) (acc '()))
                                                      (if (fx<? i nf)
                                                          (loop (fx+ i 1) (cons (vector-ref frame (fx+ pbase i)) acc))
                                                          (if rest-name
                                                              (append (reverse acc) (od-rest-args (vector-ref frame (fx+ pbase nf))))
                                                              (reverse acc))))))
                                          (apply proc0 args)))
                                      (lambda (frame)
                                        (let* ((p (cap-caller frame))
                                               (args (let loop ((i 0) (acc '()))
                                                       (if (fx<? i nf)
                                                           (loop (fx+ i 1) (cons (vector-ref frame (fx+ pbase i)) acc))
                                                           (if rest-name
                                                               (append (reverse acc) (od-rest-args (vector-ref frame (fx+ pbase nf))))
                                                               (reverse acc))))))
                                          (apply p args)))))
                                 (compiled (make-od-arity-code (box next-slot) fb-fn pbase self-slot direct #f #f)))
                            (jolt-with-mutex od-lazy-mu
                              (unless (od-lazy-arity-compiled arity)
                                (od-lazy-arity-compiled-set! arity compiled)
                                (od-lazy-arity-tier-state-set! arity 'done)))
                            (od-lazy-arity-compiled arity)))
                        (begin
                          (set-box! body-cell res)
                          (let* ((dt (- (jolt-mono-nanos) t0))
                                 (refused (and tier-ctx (od-tier-ctx-refusal tier-ctx)))
                                 (lazy? (or (not tier-ctx) (pair? (od-tier-ctx-branches tier-ctx))))
                                 (compiled (make-od-arity-code max-box res pbase self-slot #f lazy? caps-slot)))
                            (if refused
                                (od-tier-ctx-close! tier-ctx)
                                (begin
                                  (od-tier-ctx-note-exps! tier-ctx exp-box)
                                  (od-when-tier-open tier-ctx
                                    (od-tier-ctx-source-set! tier-ctx (vector pvec raw-body outer-env)))))
                            (when refused (od-record-tier-refuse! refused))
                            (jolt-with-mutex od-stats-mu
                              (set! od-stat-arities-compiled (+ od-stat-arities-compiled 1))
                              (set! od-time-fn-compile-ns (+ od-time-fn-compile-ns dt)))
                            (jolt-with-mutex od-lazy-mu
                              (unless (od-lazy-arity-compiled arity)
                                (od-lazy-arity-compiled-set! arity compiled)
                                (if (and tier-ctx (not refused))
                                    (od-lazy-arity-tier-ctx-set! arity tier-ctx)
                                    (od-lazy-arity-tier-state-set! arity 'done))))
                            (od-lazy-arity-compiled arity)))))))))))))

;; Compile the arity of TC with the compiler, as its first call would have: the
;; procedure, or (factory . outer-env) for one with captures. A symbol instead is
;; the reason not to, 'failed when the compile did not work out. Closes TC. The
;; lists it holds are never mutated, only replaced, so they are read here without
;; the lock.
(define (od-tier-compile spec tc)
  (let* ((colls (od-tier-ctx-colls tc))
         (binds (map (lambda (p) (vector (car p) (jolt-gensym) #f)) colls))
         (result (od-tier-compile-with spec tc binds)))
    (or (od-tier-ctx-settle! tc
          (lambda ()
            (and (not (symbol? result))
                 (or (od-tier-ctx-refusal tc)
                     ;; a branch another thread reached meanwhile made one more
                     (and (not (eq? colls (od-tier-ctx-colls tc))) 'tier-raced)))))
        (cond
          ((symbol? result) result)
          ;; one the compiler never came to by that form has its own copy
          ((not (for-all (lambda (b) (vector-ref b 2)) binds)) 'const-coll-unmatched)
          (else
           (let ((proc (od-apply-const-vals (car result) (map cdr colls))) (outer-env (cdr result)))
             (cond
               ((not (procedure? proc)) 'failed)
               ((null? outer-env) proc)
               (else (cons proc outer-env)))))))))
;; What the compiler makes of TC's source with BINDS (hc-replay-consts) for its
;; constants, as (proc . outer-env), or the reason not to. PROC takes the
;; constants first, if there are any.
(define (od-tier-compile-with spec tc binds)
  (let* ((cls (od-lazy-fn-spec-class-name spec))
         (cenv0 (od-lazy-fn-spec-cenv spec))
         (cenv (if cls (od-cenv-in-class cenv0 cls) cenv0))
         (ns (od-compile-env-ns cenv)))
    (cond
      ((od-tier-ctx-refusal tc))
      ;; the JVM resolves a name once, when it compiles the fn: the compiler
      ;; could now find another var for one (rt.ss jolt-resolve-epoch)
      ((not (fx= (od-tier-ctx-epoch tc) (jolt-resolve-epoch-in/names ns))) 'names-changed)
      ((not (for-all (lambda (p)
                      (if (eq? (cdr p) od-not-macro)
                          (not (macro-var? (car p)))
                          (eq? (var-cell-root (car p)) (cdr p))))
                    (od-tier-ctx-consts tc)))
       'const-changed)
      (else
       (guard (e (#t 'failed))
         (od-with-compile-env cenv
           (lambda ()
             (let ((actx (make-analyze-ctx ns)))
               (if (exists (lambda (p) (and (not (unbox (car p)))
                                            (od-mentions-foreign-macro? actx (cdr p))))
                           (od-tier-ctx-branches tc))
                   'foreign-macro
                   (let* ((source (od-tier-ctx-source tc))
                          (outer-env (vector-ref source 2))
                          (proc (od-fallback-eval
                                  (od-wrap-arity-for-fallback
                                    spec cenv (vector-ref source 0) (vector-ref source 1) outer-env
                                    (od-defn-self-name spec ns outer-env)
                                    (map (lambda (b) (vector-ref b 1)) binds))
                                  ns #f (box (od-tier-ctx-exps tc)) binds)))
                     (if (procedure? proc) (cons proc outer-env) 'failed)))))))))))

;; Attempt to tier up a hot on-demand arity to Jolt's native compiler.
;; Runs AT MOST ONCE per arity; any refusal or compile error silently leaves
;; the arity on its on-demand closure.
(define (od-try-tier-arity! spec arity)
  (let ((tiered (lambda (st) (and (or (procedure? st) (pair? st)) st))))
    (cond
      ((od-lazy-arity-tier-state arity) => tiered)
      (else
       ;; Masked from claim to answer: an interrupt of this fiber would otherwise
       ;; pass for a compile that failed, or leave the arity claimed for good.
       (jolt-fiber-masked
         (lambda ()
           (if (jolt-with-mutex od-lazy-mu
                 (and (not (od-lazy-arity-tier-state arity))
                      (begin (od-lazy-arity-tier-state-set! arity 'compiling) #t)))
               ;; The mode is asked once the arity is claimed: asking it runs
               ;; Clojure code, which can call this arity (a deref rebound).
               (if (od-mode-punt-reason)
                   (begin
                     (jolt-with-mutex od-lazy-mu (od-lazy-arity-tier-state-set! arity #f))
                     #f)
                   (let* ((t0 (jolt-mono-nanos))
                          (tc (od-lazy-arity-tier-ctx arity))
                          (result (od-tier-compile spec tc))
                          (code (tiered result))
                          (dt (- (jolt-mono-nanos) t0)))
                     (cond (code (od-record-tier-ok! dt))
                           ((eq? result 'failed) (od-record-tier-failed! dt))
                           (else (od-record-tier-refuse! result)))
                     (jolt-with-mutex od-lazy-mu
                       (od-lazy-arity-tier-state-set! arity (or code 'done))
                       (od-lazy-arity-tier-ctx-set! arity #f)
                       (when (procedure? code)
                         (od-lazy-arity-fast-proc-set! arity code)))
                     code))
               (tiered (od-lazy-arity-tier-state arity)))))))))

;; A macro that returns a live fn (or splices one out of a var's metadata): the
;; compiler rebuilds it from its source, which the spec still has. One whose
;; code names a local it captured is left to the compiler's refusal, as the JVM
;; refuses a closure there.
(define od-prev-embed-plan-hook image-embed-plan-hook)
(set! image-embed-plan-hook
  (lambda (p)
    (or (od-prev-embed-plan-hook p)
        (let ((d (and (wrapper-procedure? p) (wrapper-procedure-data p))))
          (and (od-lazy-fn-spec? d)
               (let ((clauses (map (lambda (a)
                                     (apply jolt-list (cons (od-lazy-arity-pvec a) (od-lazy-arity-raw-body a))))
                                   (od-spec-arities d)))
                     (name (od-lazy-fn-spec-fn-name d)))
                 (and (not (od-mentions-any? (map od-local-name (od-lazy-fn-spec-cap-env d)) clauses))
                      (jolt-hash-map
                        (keyword #f "kind") (keyword #f "fnsrc")
                        (keyword #f "form")
                        (apply jolt-list (if (od-lazy-fn-spec-is-fn-macro? d) od-sym-core-fn od-sym-fn*)
                               (append (if name (list (jolt-symbol #f name)) '()) clauses))
                        (keyword #f "ns") (od-compile-env-ns (od-lazy-fn-spec-cenv d))
                        (keyword #f "frees") empty-pvec
                        (keyword #f "vals") empty-pvec))))))))
(define (od-spec-arities spec)
  (if (od-lazy-fn-spec-single? spec)
      (list (od-lazy-fn-spec-single-arity spec))
      (append (filter values (vector->list (od-lazy-fn-spec-fixed-vec spec)))
              (let ((v (od-lazy-fn-spec-var-arity spec))) (if v (list v) '())))))

;; Instantiate a native compiled procedure from DIRECT (either a 0-cap proc0 or
;; (cons factory outer-env)), or #f when caps/letfn/self-box prevent eager instantiation.
(define (od-instantiate-direct direct caps self-slot self-box)
  (cond
    ((procedure? direct) direct)
    ((and (pair? direct)
          (not (od-has-letfn-local? (cdr direct)))
          (or (not self-slot) (and self-box (unbox self-box))))
     (od-apply-captures-from-caps (car direct) (cdr direct) caps self-slot self-box))
    (else #f)))

;; Build a fast inner procedure for a compiled single-arity fn (zero lazy overhead!).
;; Reads `(unbox size-box)` when the arity has lazy branches so frame growth happens once.
(define (od-make-fast-single-proc compiled nf variadic? caps self-box)
  (let* ((size-box (od-arity-code-size-box compiled))
         (body (od-arity-code-body compiled))
         (pb (od-arity-code-pbase compiled))
         (self-slot (od-arity-code-self-slot compiled))
         (direct (od-arity-code-direct compiled))
         (has-lazy? (od-arity-code-lazy? compiled))
         (caps-slot (od-arity-code-caps-slot compiled))
         (native (and direct (od-instantiate-direct direct caps self-slot self-box))))
    (or native
        (and caps-slot
             (let ((frame (lambda ()
                            (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                              (vector-set! f caps-slot caps)
                              f))))
               (if (and (fxzero? nf) (not variadic?))
                   (lambda () (body (frame)))
                   (lambda args
                     (let ((f (frame)))
                       (if variadic?
                           (od-fill-variadic-args! f pb nf args)
                           (od-fill-args! f pb args))
                       (body f))))))
        (if variadic?
            (case nf
              ((0) (lambda r
                     (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                       (vector-set! f pb (jolt-rest-seq r))
                       (body f))))
              ((1) (lambda (a0 . r)
                     (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                       (vector-set! f pb a0)
                       (vector-set! f (fx+ pb 1) (jolt-rest-seq r))
                       (body f))))
              ((2) (lambda (a0 a1 . r)
                     (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                       (vector-set! f pb a0)
                       (vector-set! f (fx+ pb 1) a1)
                       (vector-set! f (fx+ pb 2) (jolt-rest-seq r))
                       (body f))))
              (else (lambda args
                      (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                        (od-fill-variadic-args! f pb nf args)
                        (body f)))))
            (let ((plain0? (and (fxzero? (vector-length caps)) (not self-slot) (fxzero? pb)))
                  (fixed-fs (and (not has-lazy?) (unbox size-box))))
              (case nf
                ((0) (cond
                       ((and fixed-fs (fxzero? fixed-fs)) (lambda () (body od-empty-frame)))
                       (plain0? (lambda () (body (make-vector (unbox size-box) #!bwp))))
                       (else (lambda () (body (od-make-frame (unbox size-box) caps self-slot self-box))))))
                ((1) (cond
                       ((and plain0? fixed-fs (fx=? fixed-fs 1)) (lambda (a0) (body (vector a0))))
                       (plain0? (lambda (a0)
                                  (let ((f (make-vector (unbox size-box) #!bwp)))
                                    (vector-set! f 0 a0)
                                    (body f))))
                       (else (lambda (a0)
                               (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                                 (vector-set! f pb a0)
                                 (body f))))))
                ((2) (cond
                       ((and plain0? fixed-fs (fx=? fixed-fs 2)) (lambda (a0 a1) (body (vector a0 a1))))
                       (plain0? (lambda (a0 a1)
                                  (let ((f (make-vector (unbox size-box) #!bwp)))
                                    (vector-set! f 0 a0)
                                    (vector-set! f 1 a1)
                                    (body f))))
                       (else (lambda (a0 a1)
                               (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                                 (vector-set! f pb a0)
                                 (vector-set! f (fx+ pb 1) a1)
                                 (body f))))))
                ((3) (cond
                       ((and plain0? fixed-fs (fx=? fixed-fs 3)) (lambda (a0 a1 a2) (body (vector a0 a1 a2))))
                       (plain0? (lambda (a0 a1 a2)
                                  (let ((f (make-vector (unbox size-box) #!bwp)))
                                    (vector-set! f 0 a0)
                                    (vector-set! f 1 a1)
                                    (vector-set! f 2 a2)
                                    (body f))))
                       (else (lambda (a0 a1 a2)
                               (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                                 (vector-set! f pb a0)
                                 (vector-set! f (fx+ pb 1) a1)
                                 (vector-set! f (fx+ pb 2) a2)
                                 (body f))))))
                ((4) (cond
                       ((and plain0? fixed-fs (fx=? fixed-fs 4)) (lambda (a0 a1 a2 a3) (body (vector a0 a1 a2 a3))))
                       (plain0? (lambda (a0 a1 a2 a3)
                                  (let ((f (make-vector (unbox size-box) #!bwp)))
                                    (vector-set! f 0 a0)
                                    (vector-set! f 1 a1)
                                    (vector-set! f 2 a2)
                                    (vector-set! f 3 a3)
                                    (body f))))
                       (else (lambda (a0 a1 a2 a3)
                               (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                                 (vector-set! f pb a0)
                                 (vector-set! f (fx+ pb 1) a1)
                                 (vector-set! f (fx+ pb 2) a2)
                                 (vector-set! f (fx+ pb 3) a3)
                                 (body f))))))
                (else (lambda args
                        (let ((f (od-make-frame (unbox size-box) caps self-slot self-box)))
                          (od-fill-args! f pb args)
                          (body f))))))))))

;; Wrap a single-arity fast proc with a low-overhead countdown that promotes hot
;; arities to Jolt's native compiler and hot-swaps the wrapper once promoted.
(define (od-wrap-tier-proc spec arity caps self-box self-slot fast-p swap!)
  (let ((st (od-lazy-arity-tier-state arity)))
    (cond
      ((or (procedure? st) (pair? st))
       (or (od-instantiate-direct st caps self-slot self-box) fast-p))
      ((eq? st 'done) fast-p)
      (else
       (let ((nf (od-lazy-arity-n-fixed arity))
             (var? (od-lazy-arity-variadic? arity))
             (promote!
              (lambda ()
                (let* ((t (od-try-tier-arity! spec arity))
                       (p (or (and t (od-instantiate-direct t caps self-slot self-box))
                              fast-p)))
                  ;; Only remove countdown once tiering finished (succeeded or gave up)
                  (unless (eq? (od-lazy-arity-tier-state arity) 'compiling)
                    (swap! p))
                  p))))
         (if var?
             (lambda args
               (let ((c (od-lazy-arity-calls-left arity)))
                 (if (fx>? c 0)
                     (begin (od-lazy-arity-calls-left-set! arity (fx- c 1))
                            (apply fast-p args))
                     (apply (promote!) args))))
             (case nf
               ((0) (lambda ()
                      (let ((c (od-lazy-arity-calls-left arity)))
                        (if (fx>? c 0)
                            (begin (od-lazy-arity-calls-left-set! arity (fx- c 1)) (fast-p))
                            ((promote!))))))
               ((1) (lambda (a0)
                      (let ((c (od-lazy-arity-calls-left arity)))
                        (if (fx>? c 0)
                            (begin (od-lazy-arity-calls-left-set! arity (fx- c 1)) (fast-p a0))
                            ((promote!) a0)))))
               ((2) (lambda (a0 a1)
                      (let ((c (od-lazy-arity-calls-left arity)))
                        (if (fx>? c 0)
                            (begin (od-lazy-arity-calls-left-set! arity (fx- c 1)) (fast-p a0 a1))
                            ((promote!) a0 a1)))))
               ((3) (lambda (a0 a1 a2)
                      (let ((c (od-lazy-arity-calls-left arity)))
                        (if (fx>? c 0)
                            (begin (od-lazy-arity-calls-left-set! arity (fx- c 1)) (fast-p a0 a1 a2))
                            ((promote!) a0 a1 a2)))))
               ((4) (lambda (a0 a1 a2 a3)
                      (let ((c (od-lazy-arity-calls-left arity)))
                        (if (fx>? c 0)
                            (begin (od-lazy-arity-calls-left-set! arity (fx- c 1)) (fast-p a0 a1 a2 a3))
                            ((promote!) a0 a1 a2 a3)))))
               (else (lambda args
                       (let ((c (od-lazy-arity-calls-left arity)))
                         (if (fx>? c 0)
                             (begin (od-lazy-arity-calls-left-set! arity (fx- c 1))
                                    (apply fast-p args))
                             (apply (promote!) args))))))))))))

;; Build and cache a 0-capture multi-arity fast proc on ARITY.
(define (od-force-multi-fast! spec arity)
  (or (od-lazy-arity-fast-proc arity)
      (let* ((c (or (od-lazy-arity-compiled arity) (od-force-arity! spec arity)))
             (nf (od-lazy-arity-n-fixed arity))
             (var? (od-lazy-arity-variadic? arity))
             (fp (od-make-fast-single-proc c nf var? od-empty-frame #f))
             (p (od-wrap-tier-proc spec arity od-empty-frame #f #f fp
                  (lambda (np)
                    (jolt-with-mutex od-lazy-mu
                      (od-lazy-arity-fast-proc-set! arity np))))))
        (jolt-with-mutex od-lazy-mu
          (unless (od-lazy-arity-fast-proc arity)
            (od-lazy-arity-fast-proc-set! arity p)))
        (od-lazy-arity-fast-proc arity))))

;; Build and cache a per-instance multi-arity fast proc in INST-PROCS[idx].
(define (od-force-multi-inst! spec arity caps self-box inst-procs idx)
  (or (vector-ref inst-procs idx)
      (let* ((c (or (od-lazy-arity-compiled arity) (od-force-arity! spec arity)))
             (nf (od-lazy-arity-n-fixed arity))
             (var? (od-lazy-arity-variadic? arity))
             (self-slot (od-arity-code-self-slot c))
             (fp (od-make-fast-single-proc c nf var? caps self-box))
             (p (od-wrap-tier-proc spec arity caps self-box self-slot fp
                  (lambda (np) (vector-set! inst-procs idx np)))))
        (vector-set! inst-procs idx p)
        p)))

;; Instantiate one lazy fn wrapper procedure for `spec` with captured outer `caps`.
(define (od-instantiate-lazy-fn spec caps)
  (let* ((self-box (and (od-lazy-fn-spec-fn-name spec) (box #f)))
         (vfixed (od-lazy-fn-spec-vfixed spec)))
    (if (od-lazy-fn-spec-single? spec)
        (let* ((arity (od-lazy-fn-spec-single-arity spec))
               (nf (od-lazy-arity-n-fixed arity))
               (var? (od-lazy-arity-variadic? arity))
               (already (od-lazy-arity-compiled arity)))
          (if already
              ;; Already compiled on an earlier instance: build fast proc directly!
              (let ((w (make-arity-wrapper-procedure void (od-lazy-fn-spec-mask spec) spec)))
                (when self-box (set-box! self-box w))
                (let* ((self-slot (od-arity-code-self-slot already))
                       (fp (od-make-fast-single-proc already nf var? caps self-box))
                       (p (od-wrap-tier-proc spec arity caps self-box self-slot fp
                            (lambda (np)
                              (jolt-with-mutex od-lazy-mu
                                (set-wrapper-procedure-procedure! w np))))))
                  (set-wrapper-procedure-procedure! w p))
                (when vfixed (jolt-register-variadic! vfixed w))
                w)
              ;; Not yet compiled: hot-swap wrapper procedure on first call!
              (letrec ((w (make-arity-wrapper-procedure
                           (lambda args
                             (let* ((c (od-force-arity! spec arity))
                                    (self-slot (od-arity-code-self-slot c))
                                    (fp (od-make-fast-single-proc c nf var? caps self-box))
                                    (p (od-wrap-tier-proc spec arity caps self-box self-slot fp
                                         (lambda (np)
                                           (jolt-with-mutex od-lazy-mu
                                             (set-wrapper-procedure-procedure! w np))))))
                               (jolt-with-mutex od-lazy-mu
                                 (set-wrapper-procedure-procedure! w p))
                               (apply p args)))
                           (od-lazy-fn-spec-mask spec)
                           spec)))
                (when self-box (set-box! self-box w))
                (when vfixed (jolt-register-variadic! vfixed w))
                w)))
        ;; Multi-arity: each arity compiles independently on its first call and
        ;; caches a direct fast-proc (no per-call argument list allocation!).
        (let* ((fvec (od-lazy-fn-spec-fixed-vec spec))
               (flen (vector-length fvec))
               (var-ar (od-lazy-fn-spec-var-arity spec))
               (top0? (and (fxzero? (vector-length caps)) (not self-box)))
               (proc
                (if top0?
                    (let ((a0-ar (or (and (fx<? 0 flen) (vector-ref fvec 0)) var-ar))
                          (a1-ar (or (and (fx<? 1 flen) (vector-ref fvec 1)) var-ar))
                          (a2-ar (or (and (fx<? 2 flen) (vector-ref fvec 2)) var-ar))
                          (a3-ar (or (and (fx<? 3 flen) (vector-ref fvec 3)) var-ar))
                          (a4-ar (or (and (fx<? 4 flen) (vector-ref fvec 4)) var-ar)))
                      (case-lambda
                        (()
                         (let ((p (od-lazy-arity-fast-proc a0-ar)))
                           (if p (p) ((od-force-multi-fast! spec a0-ar)))))
                        ((a0)
                         (let ((p (od-lazy-arity-fast-proc a1-ar)))
                           (if p (p a0) ((od-force-multi-fast! spec a1-ar) a0))))
                        ((a0 a1)
                         (let ((p (od-lazy-arity-fast-proc a2-ar)))
                           (if p (p a0 a1) ((od-force-multi-fast! spec a2-ar) a0 a1))))
                        ((a0 a1 a2)
                         (let ((p (od-lazy-arity-fast-proc a3-ar)))
                           (if p (p a0 a1 a2) ((od-force-multi-fast! spec a3-ar) a0 a1 a2))))
                        ((a0 a1 a2 a3)
                         (let ((p (od-lazy-arity-fast-proc a4-ar)))
                           (if p (p a0 a1 a2 a3) ((od-force-multi-fast! spec a4-ar) a0 a1 a2 a3))))
                        (args
                         (let* ((n (length args))
                                (a (or (and (fx<? n flen) (vector-ref fvec n)) var-ar))
                                (p (or (od-lazy-arity-fast-proc a) (od-force-multi-fast! spec a))))
                           (apply p args)))))
                    (let ((inst-procs (make-vector (fx+ flen 1) #f)))
                      (case-lambda
                        (()
                         (let* ((fixed (and (fx<? 0 flen) (vector-ref fvec 0)))
                                (idx (if fixed 0 flen))
                                (p (or (vector-ref inst-procs idx)
                                       (od-force-multi-inst! spec (or fixed var-ar) caps self-box inst-procs idx))))
                           (p)))
                        ((a0)
                         (let* ((fixed (and (fx<? 1 flen) (vector-ref fvec 1)))
                                (idx (if fixed 1 flen))
                                (p (or (vector-ref inst-procs idx)
                                       (od-force-multi-inst! spec (or fixed var-ar) caps self-box inst-procs idx))))
                           (p a0)))
                        ((a0 a1)
                         (let* ((fixed (and (fx<? 2 flen) (vector-ref fvec 2)))
                                (idx (if fixed 2 flen))
                                (p (or (vector-ref inst-procs idx)
                                       (od-force-multi-inst! spec (or fixed var-ar) caps self-box inst-procs idx))))
                           (p a0 a1)))
                        ((a0 a1 a2)
                         (let* ((fixed (and (fx<? 3 flen) (vector-ref fvec 3)))
                                (idx (if fixed 3 flen))
                                (p (or (vector-ref inst-procs idx)
                                       (od-force-multi-inst! spec (or fixed var-ar) caps self-box inst-procs idx))))
                           (p a0 a1 a2)))
                        ((a0 a1 a2 a3)
                         (let* ((fixed (and (fx<? 4 flen) (vector-ref fvec 4)))
                                (idx (if fixed 4 flen))
                                (p (or (vector-ref inst-procs idx)
                                       (od-force-multi-inst! spec (or fixed var-ar) caps self-box inst-procs idx))))
                           (p a0 a1 a2 a3)))
                        (args
                         (let* ((n (length args))
                                (fixed (and (fx<? n flen) (vector-ref fvec n)))
                                (idx (if fixed n flen))
                                (p (or (vector-ref inst-procs idx)
                                       (od-force-multi-inst! spec (or fixed var-ar) caps self-box inst-procs idx))))
                           (apply p args)))))))
               (w (make-arity-wrapper-procedure proc (od-lazy-fn-spec-mask spec) spec)))
          (when self-box (set-box! self-box w))
          (when vfixed (jolt-register-variadic! vfixed w))
          w))))

;; Build an `od-lazy-fn-spec` from raw fn clauses WITHOUT analyzing any body.
;; `rest-items` is either `([params] body...)` or `(([p1] b1...) ([p2] b2...) ...)`.
(define (od-make-lazy-fn-spec cenv fn-name rest-items env nc is-fn-macro? cctx class-name defn-name once?)
  (when (null? rest-items)
    (od-punt! cctx 'invalid-fn))
  (let* ((first0 (od-strip-arglist-meta (car rest-items)))
         (arity
          (lambda (pv body)
            (let-values (((nf var? plain?) (od-scan-params pv)))
              (unless (and nf (or plain? is-fn-macro?)) (od-punt! cctx 'invalid-fn-params))
              (make-od-lazy-arity nf var? pv body #f))))
         (arities
          (cond
            ((pvec? first0) (list (arity first0 (cdr rest-items))))
            ((and (cseq? first0) (not (empty-list-t? first0)))
             (map (lambda (cl)
                    (unless (and (cseq? cl) (not (empty-list-t? cl)))
                      (od-punt! cctx 'invalid-fn-clause))
                    (let* ((es (seq->list cl))
                           (pv (od-strip-arglist-meta (car es))))
                      (unless (pvec? pv)
                        (od-punt! cctx 'invalid-fn-params))
                      (arity pv (cdr es))))
                  rest-items))
            (else (od-punt! cctx 'invalid-fn-params))))
         (single? (fx=? (length arities) 1))
         (mask 0)
         (vfixed #f)
         (max-fixed -1)
         (seen 0)
         (var-ar #f))
    ;; overloads the compiler refuses (check-fn-arities, and more than 20 required
    ;; params) go to it, which says why
    (for-each
      (lambda (a)
        (let ((nf (od-lazy-arity-n-fixed a)))
          (when (or (fx>? nf 20)
                    (if (od-lazy-arity-variadic? a)
                        (or var-ar (fx>? max-fixed nf))
                        (or (fxlogbit? nf seen) (and vfixed (fx>? nf vfixed)))))
            (od-punt! cctx 'invalid-fn-arities))
          (unless (od-lazy-arity-variadic? a) (set! seen (fxlogor seen (fxsll 1 nf))))
          (if (od-lazy-arity-variadic? a)
              (begin
                (set! mask (bitwise-ior mask (- (bitwise-arithmetic-shift-left 1 nf))))
                (set! vfixed nf)
                (set! var-ar a))
              (begin
                (set! mask (bitwise-ior mask (bitwise-arithmetic-shift-left 1 nf)))
                (when (fx>? nf max-fixed) (set! max-fixed nf))))))
      arities)
    (let ((fvec (if single?
                    #f
                    (let ((fv (make-vector (fx+ max-fixed 1) #f)))
                      (for-each
                        (lambda (a)
                          (unless (od-lazy-arity-variadic? a)
                            (vector-set! fv (od-lazy-arity-n-fixed a) a)))
                        arities)
                      fv))))
      (jolt-with-mutex od-stats-mu
        (set! od-stat-fns-created (+ od-stat-fns-created 1)))
      (make-od-lazy-fn-spec cenv fn-name nc env mask vfixed single?
                            (and single? (car arities)) fvec var-ar
                            is-fn-macro? class-name #f defn-name (and once? (fx>? nc 0))))))

(define (od-own-meta? form)
  (let ((m (hc-coll-meta form)))
    (and (pmap? m)
         (pmap-fold m (lambda (k v a)
                        (or a (not (memv k (list hc-kw-line hc-kw-column hc-kw-file)))))
                    #f))))
;; True when FORM is an unmeta'd set literal whose elements are all scalar
;; literals (e.g. #{:xml :xhtml}): used in direct call-head position, neither
;; the set nor any non-literal element can escape to an `identical?` check.
(define (od-literal-set? form)
  (and (hc-set? form)
       (jolt-nil? (hc-coll-meta form))
       (let* ((items (hc-set-items form))
              (n (pvec-count items)))
         (let loop ((i 0))
           (or (fx>=? i n)
               (and (hc-literal? (pvec-nth-d items i jolt-nil))
                    (loop (fx+ i 1))))))))
(define (od-quoted-has-identity? x)
  (or (and (jutil-rebuild-class x) #t)
      (and (pvec? x) (fx>? (pvec-count x) 0))
      (and (hc-map? x) (fx>? (pvec-count (hc-map-pairs x)) 0))
      (and (hc-set? x) (fx>? (pvec-count (hc-set-items x)) 0))
      (and (or (cseq? x) (jolt-lazyseq? x)) (not (empty-list-t? x)))))
(define (od-ltv-sym? x)
  (and (symbol-t? x) (equal? (hc-sym-ns x) "jolt.host") (string=? (symbol-t-name x) "load-time-value")))
;; Does nested fn body FORM contain any constant whose identity or value would
;; diverge if the enclosing arity tiered up (non-empty constant/quoted coll,
;; embedded Java collection, inline ^:const var, or load-time-value)?
(define (od-mentions-tier-const? actx form)
  (let scan ((f form))
    (cond
      ((jutil-rebuild-class f) #t)
      ((od-ltv-sym? f) #t)
      ((symbol-t? f)
       (let ((c (hc-resolve-cell actx f)))
         (and c (var-cell-defined? c) (hc-cell-inline-const? c))))
      ((or (pvec? f) (hc-map? f) (hc-set? f))
       (or (and (od-constant-form? f) (fx>? (jolt-count f) 0))
           (cond
             ((pvec? f)
              (let ((n (pvec-count f)))
                (let loop ((i 0))
                  (and (fx<? i n) (or (scan (pvec-nth-d f i jolt-nil)) (loop (fx+ i 1)))))))
             ((hc-map? f)
              (pmap-fold f (lambda (k v a) (or a (scan k) (scan v))) #f))
             (else
              (let* ((items (hc-set-items f)) (n (pvec-count items)))
                (let loop ((i 0))
                  (and (fx<? i n) (or (scan (pvec-nth-d items i jolt-nil)) (loop (fx+ i 1))))))))))
      ((pair? f) (or (scan (car f)) (scan (cdr f))))
      ((or (cseq? f) (jolt-lazyseq? f))
       (let ((items (seq->list f)))
         (and (pair? items)
              (let ((h (car items)))
                (cond
                  ((and (symbol-t? h) (jolt-nil? (hc-sym-ns h))
                        (string=? (symbol-t-name h) "quote"))
                   (and (pair? (cdr items)) (od-quoted-has-identity? (cadr items))))
                  ((od-literal-set? h)
                   (exists scan (cdr items)))
                  (else
                   (exists scan items)))))))
      (else #f))))

(define (od-compile-fn form items cctx env next-slot is-fn-macro?)
  (let* ((rest0 (cdr items))
         (named? (and (pair? rest0) (symbol-t? (car rest0))))
         (fn-name (and named? (symbol-t-name (car rest0))))
         (rest-items (if named? (cdr rest0) rest0))
         (_ (when (od-mentions-typed-local? cctx env rest-items)
              (od-punt! cctx 'numeric-kind)))
         ;; metadata of its own is the fn's: the compiler puts it there
         (_ (when (od-own-meta? form) (od-punt! cctx 'fn-meta)))
         (cenv (od-cctx-cenv cctx))
         (pd (od-cctx-pending-def cctx))
         (def-name (and pd (eq? (car pd) form) (cdr pd)))
         (alm (od-first-arglist-meta rest-items))
         (same-objx? (od-same-objx-fn? (car items) alm))
         (own-cls (jolt-get alm od-kw-jolt-objx jolt-nil))
         (cls (cond
                ((string? own-cls) own-cls)
                (same-objx? (od-compile-env-objx cenv))
                ((and named? (not (od-defn-self-name? (car rest0))))
                 (od-fn-class-name cenv form 'named fn-name))
                (def-name (od-fn-class-name cenv form 'def def-name))
                (named? (od-fn-class-name cenv form 'def fn-name))
                (else (od-fn-class-name cenv form 'fn #f))))
         ;; It captures the locals it may read and no others. A nested fn mentioning a
         ;; foreign macro or a constant/inline-const also makes the enclosing arity
         ;; ineligible for tier-up.
         (scan (let-values (((named macro?) (od-locals-named (od-cctx-actx cctx) env rest-items)))
                 (cons named macro?)))
         (named (car scan))
         (_ (when (cdr scan) (od-refuse-tier! cctx 'nested-macro)))
         (_ (when (and (od-cctx-tier-ctx cctx)
                       (od-mentions-tier-const? (od-cctx-actx cctx) rest-items))
              (od-refuse-tier! cctx 'nested-const)))
         ;; A deftype's mutable field is captured as the value it holds when the fn is
         ;; made, a plain local in the fn (jolt.analyzer capture-places), but stays a
         ;; place in code the reference has inline.
         (by-value? (and (exists od-local-place named) (not same-objx?)))
         (places (if by-value? (filter od-local-place named) '()))
         (captured (if by-value? named (od-with-instances named)))
         (cap-env (map (lambda (l)
                         (if (and by-value? (od-local-place l))
                             (make-od-local (od-local-name l) (od-local-slot l) #f
                                            (od-sym-tag (od-place-binder l)))
                             l))
                       (filter (lambda (l) (memq l captured)) env)))
         (cap-nc (if (null? cap-env) 0 next-slot))
         (slots (map od-frame-slot cap-env))
         (reads (od-note-reads! cctx (od-with-instances named)))
         (once (od-life-once (od-cctx-life cctx)))
         (once? (and (not is-fn-macro?)
                     (let ((m (hc-sym-meta (car items))))
                       (and (pmap? m) (jolt-truthy? (jolt-get m od-kw-once jolt-nil))))))
         (defn-self? (and named? (od-defn-self-name? (car rest0))))
         (spec (od-make-lazy-fn-spec cenv
                                     (and named? (not defn-self?) fn-name)
                                     rest-items
                                     cap-env cap-nc is-fn-macro? cctx cls
                                     (and defn-self? fn-name) once?)))
    (od-prescan-spec-defs! (od-cctx-actx cctx) (od-cctx-ns cctx) spec)
    (cond
      ((fxzero? cap-nc) (lambda (frame) (od-instantiate-lazy-fn spec od-empty-frame)))
      ((null? places)
       (lambda (frame)
         (od-instantiate-lazy-fn spec (od-copy-caps frame cap-nc slots reads once))))
      (else
       (let ((pslots (map od-local-slot places)) (preads (map od-place-read places)))
         (lambda (frame)
           (for-each (lambda (slot read) (vector-set! frame slot (read frame))) pslots preads)
           (od-instantiate-lazy-fn spec (od-copy-caps frame cap-nc slots reads once))))))))
;; The metadata of a fn form's first arglist, nil when it has none.
(define (od-first-arglist-meta rest-items)
  (let* ((p (if (pair? rest-items) (car rest-items) jolt-nil))
         (p (if (and (cseq? p) (not (empty-list-t? p))) (seq-first p) p)))
    (if (pvec? p) (jolt-meta p) jolt-nil)))
;; Is a fn form with this HEAD, and ALM on its first arglist, code the reference has
;; inline (jolt.analyzer same-objx-fn?)?
(define (od-same-objx-fn? head alm)
  (define (marked? m) (jolt-truthy? (jolt-get m od-kw-same-objx jolt-nil)))
  (or (marked? (hc-sym-meta head)) (marked? alm)))

;; --- definition-time def pre-scan (interns unbound vars without analyzing) --
(define (od-prescan-defs! actx ns form)
  (let walk ((f form) (sq-depth 0))
    (cond
      ((or (hc-literal? f) (symbol-t? f) (empty-list-t? f)) #f)
      ((pvec? f)
       (let ((m (hc-coll-meta f)))
         (unless (jolt-nil? m) (walk m sq-depth)))
       (let ((n (pvec-count f)))
         (let loop ((i 0))
           (when (fx<? i n)
             (walk (pvec-nth-d f i jolt-nil) sq-depth)
             (loop (fx+ i 1))))))
      ((hc-map? f)
       (let ((m (hc-coll-meta f)))
         (unless (jolt-nil? m) (walk m sq-depth)))
       (pmap-fold f (lambda (k v _) (walk k sq-depth) (walk v sq-depth) #f) #f))
      ((hc-set? f)
       (let ((m (hc-coll-meta f)))
         (unless (jolt-nil? m) (walk m sq-depth)))
       (if (pset? f)
           (pset-fold f (lambda (x _) (walk x sq-depth) #f) #f)
           (let* ((items (hc-set-items f))
                  (n (pvec-count items)))
             (let loop ((i 0))
               (when (fx<? i n)
                 (walk (pvec-nth-d items i jolt-nil) sq-depth)
                 (loop (fx+ i 1)))))))
      ((or (cseq? f) (jolt-lazyseq? f))
       (let ((m (hc-coll-meta f)))
         (unless (jolt-nil? m) (walk m sq-depth)))
       (let ((items (seq->list f)))
         (when (pair? items)
           (let* ((h (car items))
                  (hname (and (symbol-t? h) (symbol-t-name h)))
                  (hns (and (symbol-t? h) (hc-sym-ns h)))
                  (core-or-bare? (and hname (or (jolt-nil? hns)
                                                (and (string? hns) (string=? hns "clojure.core"))))))
             (cond
               ;; (clojure.core/syntax-quote x) enters/deepens template data
               ((rdr-marker? f "syntax-quote")
                (when (pair? (cdr items))
                  (walk (cadr items) (fx+ sq-depth 1))))
               ;; Inside syntax-quote template: only unquote(-splicing) exits a level
               ((fx>? sq-depth 0)
                (if (or (rdr-marker? f "unquote") (rdr-marker? f "unquote-splicing"))
                    (when (pair? (cdr items))
                      (walk (cadr items) (fx- sq-depth 1)))
                    (for-each (lambda (x) (walk x sq-depth)) items)))
               ;; (quote ...) is opaque data
               ((and core-or-bare? (string=? hname "quote"))
                #f)
               ;; (comment ...) expands to nil and never interns vars
               ((and core-or-bare? (string=? hname "comment")
                     (od-core-sym? actx h "comment"))
                #f)
               ;; (def name ...) / (defmacro name ...)
               ((and core-or-bare?
                     (or (string=? hname "def") (string=? hname "defmacro")))
                (let ((n (length items)))
                  (when (fx>=? n 2)
                    (let ((name-sym (cadr items)))
                      (when (and (or (string=? hname "defmacro")
                                     (fx<=? n 3)
                                     (and (fx=? n 4) (string? (caddr items))))
                                 (symbol-t? name-sym)
                                 (jolt-nil? (hc-sym-ns name-sym)))
                        (let ((sm (hc-sym-meta name-sym)))
                          (unless (jolt-nil? sm) (walk sm 0)))
                        (hc-intern! actx ns (symbol-t-name name-sym))))
                    (for-each (lambda (x) (walk x 0)) (cddr items)))))
               (else
                (for-each (lambda (x) (walk x 0)) items)))))))
      (else #f))))

(define (od-prescan-defs-list! actx ns forms)
  (for-each (lambda (f) (od-prescan-defs! actx ns f)) forms))

(define (od-prescan-spec-defs! actx ns spec)
  (if (od-lazy-fn-spec-single? spec)
      (od-prescan-defs-list! actx ns (od-lazy-arity-raw-body (od-lazy-fn-spec-single-arity spec)))
      (let ((fvec (od-lazy-fn-spec-fixed-vec spec))
            (var-ar (od-lazy-fn-spec-var-arity spec)))
        (when fvec
          (let ((n (vector-length fvec)))
            (let loop ((i 0))
              (when (fx<? i n)
                (let ((a (vector-ref fvec i)))
                  (when a (od-prescan-defs-list! actx ns (od-lazy-arity-raw-body a))))
                (loop (fx+ i 1))))))
        (when var-ar
          (od-prescan-defs-list! actx ns (od-lazy-arity-raw-body var-ar))))))

;; --- body & bindings compilation --------------------------------------------
;; FORM's value is dropped. Nothing is read when it is a local, as in the reference, so
;; its slot is not emptied here.
(define (od-compile-statement form cctx env next-slot max-box)
  (let ((l (and (symbol-t? form) (od-bare-local env form))))
    (cond (l (od-note-reads! cctx (od-with-instances (list l))) (lambda (frame) jolt-nil))
          (else (od-compile form cctx env next-slot max-box #f #f)))))
(define (od-host-sym? sym target-ns target-name)
  (and (symbol-t? sym)
       (let ((sns (hc-sym-ns sym)))
         (and (not (jolt-nil? sns))
              (string=? sns target-ns)
              (string=? (symbol-t-name sym) target-name)))))

(define (od-pop-bindings-form? cctx env fin)
  (and (pair? fin) (null? (cdr fin))
       (let* ((x (car fin))
              (xl (and (cseq? x) (not (empty-list-t? x)) (seq->list x))))
         (and xl (null? (cdr xl))
              (let ((h (car xl)))
                (and (symbol-t? h)
                     (not (and (jolt-nil? (hc-sym-ns h))
                               (od-env-local env (symbol-t-name h))))
                     (od-core-sym? (od-cctx-actx cctx) h "pop-thread-bindings")))))))

(define (od-push-binding-form cctx env form)
  (let ((xl (and (cseq? form) (not (empty-list-t? form)) (seq->list form))))
    (and xl
         (let ((h (car xl)) (args (cdr xl)))
           (cond
             ((and (od-host-sym? h "jolt.host" "push-binding1!")
                   (fx=? (length args) 2))
              (cons 'single args))
             ((and (symbol-t? h)
                   (not (and (jolt-nil? (hc-sym-ns h))
                             (od-env-local env (symbol-t-name h))))
                   (od-core-sym? (od-cctx-actx cctx) h "push-thread-bindings")
                   (fx=? (length args) 1))
              (cons 'frame args))
             (else #f))))))

(define (od-try-pop-bindings-body cctx env form)
  (let ((xl (and (cseq? form) (not (empty-list-t? form)) (seq->list form))))
    (and xl (symbol-t? (car xl))
         (jolt-nil? (hc-sym-ns (car xl)))
         (not (od-env-local env "try"))
         (string=? (symbol-t-name (car xl)) "try")
         (let loop ((xs (cdr xl)) (body '()) (fin #f))
           (if (null? xs)
               (and fin
                    (od-pop-bindings-form? cctx env fin)
                    (reverse body))
               (let* ((x (car xs))
                      (sub (and (cseq? x) (not (empty-list-t? x)) (seq->list x)))
                      (sh (and sub (symbol-t? (car sub)) (jolt-nil? (hc-sym-ns (car sub)))
                               (symbol-t-name (car sub)))))
                 (cond
                   (fin #f)
                   ((and sh (string=? sh "catch")) #f)
                   ((and sh (string=? sh "finally"))
                    (loop (cdr xs) body (cdr sub)))
                   (else (loop (cdr xs) (cons x body) #f)))))))))

;; Fuse (push-binding1! / push-thread-bindings) + (try BODY (finally (pop-thread-bindings)))
;; so vreg 7 stays raised across both the push->winder edge and the pop.
(define (od-compile-masked-binding-pair push-form try-form cctx env next-slot max-box)
  (let ((push (od-push-binding-form cctx env push-form)))
    (and push
         (let ((try-body (od-try-pop-bindings-body cctx env try-form)))
           (and try-body
                (if (eq? (car push) 'single)
                    (let* ((cell-fn (od-compile (cadr push) cctx env next-slot max-box #f #f))
                           (val-fn  (od-compile (caddr push) cctx env next-slot max-box #f #f))
                           (body-fn (od-compile-body try-body cctx env next-slot max-box #f #f)))
                      (lambda (frame)
                        (let* ((cell (cell-fn frame))
                               (val  (val-fn frame)))
                          (dyn-check-push cell val)
                          (let ((lv (virtual-register 7)))
                            (set-virtual-register! 7 (fx+ lv 1))
                            (dyn-push-frame! (list (cons cell val)))
                            (jolt-wind-inline
                              jolt-finally-in
                              (begin
                                (set-virtual-register! 7 (fx- (virtual-register 7) 1))
                                (let ((r (body-fn frame)))
                                  (set-virtual-register! 7 (fx+ (virtual-register 7) 1))
                                  r))
                              (lambda ()
                                (jolt-pop-thread-bindings/masked! lv)))))))
                    (let* ((map-fn  (od-compile (cadr push) cctx env next-slot max-box #f #f))
                           (body-fn (od-compile-body try-body cctx env next-slot max-box #f #f)))
                      (lambda (frame)
                        (let ((pairs (thread-binding-pairs (map-fn frame))))
                          (let ((lv (virtual-register 7)))
                            (set-virtual-register! 7 (fx+ lv 1))
                            (dyn-push-frame! pairs)
                            (jolt-wind-inline
                              jolt-finally-in
                              (begin
                                (set-virtual-register! 7 (fx- (virtual-register 7) 1))
                                (let ((r (body-fn frame)))
                                  (set-virtual-register! 7 (fx+ (virtual-register 7) 1))
                                  r))
                              (lambda ()
                                (jolt-pop-thread-bindings/masked! lv)))))))))))))

(define (od-compile-body forms cctx env next-slot max-box recur-target tail?)
  (cond
    ((null? forms) (lambda (frame) jolt-nil))
    ((null? (cdr forms))
     (od-compile (car forms) cctx env next-slot max-box recur-target tail?))
    (else
     (let* ((rev (reverse forms))
            (fused (od-compile-masked-binding-pair (cadr rev) (car rev) cctx env next-slot max-box))
            (fns (if fused
                     (let loop ((fs (reverse (cddr rev))) (acc '()))
                       (if (null? fs)
                           (reverse (cons fused acc))
                           (loop (cdr fs)
                                 (cons (od-compile-statement (car fs) cctx env next-slot max-box) acc))))
                     (let loop ((fs forms) (acc '()))
                       (if (null? (cdr fs))
                           (reverse (cons (od-compile (car fs) cctx env next-slot max-box recur-target tail?) acc))
                           (loop (cdr fs)
                                 (cons (od-compile-statement (car fs) cctx env next-slot max-box) acc)))))))
       (case (length fns)
         ((1) (car fns))
         ((2) (let ((f0 (car fns)) (f1 (cadr fns)))
                (lambda (frame) (f0 frame) (f1 frame))))
         ((3) (let ((f0 (car fns)) (f1 (cadr fns)) (f2 (caddr fns)))
                (lambda (frame) (f0 frame) (f1 frame) (f2 frame))))
         (else
          (let* ((vec (list->vector fns))
                 (last-i (fx- (vector-length vec) 1)))
            (lambda (frame)
              (let loop ((i 0))
                (if (fx=? i last-i)
                    ((vector-ref vec i) frame)
                    (begin
                      ((vector-ref vec i) frame)
                      (loop (fx+ i 1)))))))))))))

;; Check if a binding vector `[k1 v1 ...]` has even length and all plain-symbol LHS.
(define (od-plain-bvec? bvec)
  (and (pvec? bvec)
       (let ((n (pvec-count bvec)))
         (and (even? n)
              (let loop ((i 0))
                (or (fx>=? i n)
                    (and (od-local-name? (pvec-nth-d bvec i jolt-nil))
                         (loop (fx+ i 2)))))))))
;; Can X name a local? A qualified symbol is the compiler's to refuse.
(define (od-local-name? x) (and (symbol-t? x) (jolt-nil? (hc-sym-ns x))))

;; Is binder BSYM a deftype's mutable field (30-macros.clj field-local)?
(define (od-place-binder? bsym)
  (let ((m (hc-sym-meta bsym)))
    (and (pmap? m) (jolt-truthy? (jolt-get m od-kw-mutable-field jolt-nil)))))
;; The local of such a binder, whose INIT-FORM is the read of the field,
;; (__deftype-mutable-slot this :f i n).
(define (od-make-place bsym init-form env slot)
  (let ((read (cdr (seq->list init-form))) (tag (od-tag-name (hc-sym-meta bsym))))
    (make-od-local (symbol-t-name bsym) slot
                   (cond ((member tag '("long" "int" "short" "byte")) '(long))
                         ((member tag '("double" "float")) '(double))
                         (else #f))
                   #f
                   (cons* (od-env-local env (symbol-t-name (car read))) bsym (cdr read)))))
;; INITS has no entry for a place, whose slot comes after those of the values: it is
;; read when it is referred to.
(define (od-compile-bindings bvec cctx env next-slot max-box . loop?)
  (unless (od-plain-bvec? bvec)
    (od-punt! cctx 'invalid-binding))
  (let* ((n (pvec-count bvec))
         (k (fxquotient n 2))
         (np (let count ((i 0) (np 0))
               (if (fx>=? i k) np
                   (count (fx+ i 1) (if (od-place-binder? (pvec-nth-d bvec (fx* i 2) jolt-nil)) (fx+ np 1) np)))))
         (inits (make-vector (fx- k np)))
         (end (fx+ next-slot k)))
    (let loop ((i 0) (slot next-slot) (pslot (fx- end np)) (e env))
      (cond
        ((fx>=? i k)
         (od-bump-max! max-box end)
         (values inits e end))
        ((od-place-binder? (pvec-nth-d bvec (fx* i 2) jolt-nil))
         (loop (fx+ i 1) slot (fx+ pslot 1)
               (cons (od-make-place (pvec-nth-d bvec (fx* i 2) jolt-nil)
                                    (pvec-nth-d bvec (fx+ (fx* i 2) 1) jolt-nil) e pslot)
                     e)))
        (else
          (let* ((bsym (pvec-nth-d bvec (fx* i 2) jolt-nil))
                 (_ (when (od-prim-hinted-sym? bsym) (od-punt! cctx 'prim-hint)))
                 (nm (symbol-t-name bsym))
                 (init-form (pvec-nth-d bvec (fx+ (fx* i 2) 1) jolt-nil))
                 ;; only the compiler can say the hint is wrong
                 (_ (when (and (od-tagged-sym? bsym) (od-maybe-prim-init? cctx e init-form))
                      (od-punt! cctx 'prim-hint)))
                 ;; a fn bound here is named by the local, as a def's is
                 (init-fn (begin
                            (od-cctx-pending-def-set! cctx (cons init-form nm))
                            (let ((f (od-compile init-form cctx e slot max-box #f #f)))
                              (od-cctx-pending-def-set! cctx #f)
                              f)))
                 (kind (od-init-kind cctx e init-form (pair? loop?))))
            ;; A primitive boolean loop local rejects a boxed recur argument.
            ;; Let the analyzer decide before a fast counter step bypasses it.
            (when (and (pair? loop?) (equal? kind '(boolean)))
              (od-punt! cctx 'prim-hint))
            (vector-set! inits (fx- slot next-slot) init-fn)
            (loop (fx+ i 1) (fx+ slot 1) pslot
                  (cons (make-od-local nm slot kind (or (od-sym-tag bsym) (od-init-class cctx e init-form)))
                        e))))))))

;; The class form of a constructor call, (Foo. x) or (new Foo x), else #f.
(define (od-ctor-class-form form)
  (and (cseq? form) (not (empty-list-t? form))
       (let ((h (seq-first form)))
         (and (symbol-t? h) (jolt-nil? (hc-sym-ns h))
              (let ((nm (symbol-t-name h)))
                (cond ((od-ctor-head? nm)
                       (jolt-symbol #f (substring nm 0 (fx- (string-length nm) 1))))
                      ((string=? nm "new")
                       (let ((c (jolt-first (jolt-next form)))) (and (symbol-t? c) c)))
                      (else #f)))))))

;; What the compiler knows a local bound to INIT by (hints.clj jvm-type): the class a
;; constructor names, the array a maker makes, what another local has; #f for an Object;
;; and where INIT has a type that only the compiler can say, 'array when that may be an
;; array or a nil's, and 'class when it is another. A call that gets its overload by such
;; a type is the compiler's (records-interop.ss method-picked-by-type?).
(define (od-init-class cctx env init)
  (cond ((jolt-nil? init) 'array)
        ((od-ctor-class-form init))
        ((od-array-maker-class cctx env init))
        ((and (symbol-t? init) (not (od-sym-tag init)) (od-bare-local env init)) => od-local-tag)
        (else (od-form-type cctx env init))))
(define od-array-makers
  '(("char-array" . "[C") ("chars" . "[C") ("byte-array" . "[B") ("bytes" . "[B")
    ("short-array" . "[S") ("shorts" . "[S") ("int-array" . "[I") ("ints" . "[I")
    ("long-array" . "[J") ("longs" . "[J") ("float-array" . "[F") ("floats" . "[F")
    ("double-array" . "[D") ("doubles" . "[D") ("boolean-array" . "[Z") ("booleans" . "[Z")
    ("object-array" . "[Ljava.lang.Object;")))
(define (od-array-maker-class cctx env init)
  (and (cseq? init) (not (empty-list-t? init)) (not (od-list-tag init))
       (let* ((h (seq-first init)) (p (and (symbol-t? h) (assoc (symbol-t-name h) od-array-makers))))
         (and p (not (od-bare-local env h)) (od-core-sym? (od-cctx-actx cctx) h (car p)) (cdr p)))))
;; The members, static ones among them, that may answer an array.
(define od-array-members
  '("toCharArray" "toChars" "array" "clone" "copyOf" "copyOfRange" "getChars" "toArray"))
;; The local the symbol SYM names in ENV, or #f.
(define (od-bare-local env sym)
  (and (jolt-nil? (hc-sym-ns sym)) (od-env-local env (symbol-t-name sym))))
;; The tag the list FORM is written with, or #f.
(define (od-list-tag form) (od-meta-tag (hc-coll-meta form)))
;; What a call of the var CELL may be tagged with: its own :tag and its arglists'.
(define (od-cell-tags cell)
  (let* ((m (var-cell-meta cell))
         (arglists (if (pmap? m) (jolt-get m od-kw-arglists jolt-nil) jolt-nil)))
    (filter values (cons (od-meta-tag m)
                         (map (lambda (a) (od-meta-tag (jolt-meta a))) (seq->list (jolt-seq arglists)))))))
(define (od-tag-type t)
  (cond ((or (not t) (symbol? t)) t) ((od-strict-tag? t) 'array) (else 'class)))
;; 'array, 'class or #f for FORM, asked of it as it is written, so it errs towards a
;; type: a special form or a macro has any that something in it has.
(define (od-form-type cctx env form)
  (define actx (od-cctx-actx cctx))
  (define (wider a b) (if (or (eq? a 'array) (eq? b 'array)) 'array (or a b)))
  (define (any-of f xs) (fold-left (lambda (t x) (wider t (f x))) #f xs))
  (define (cell-type c) (any-of od-tag-type (od-cell-tags c)))
  (define (dotted? nm) (and (fx>? (string-length nm) 0) (char=? (string-ref nm 0) #\.)))
  (define (member-type nm)
    (if (member (if (dotted? nm) (substring nm 1 (string-length nm)) nm) od-array-members) 'array 'class))
  (define (symbol-type sym)
    (let ((nm (symbol-t-name sym)))
      (cond ((od-sym-tag sym) => od-tag-type)
            ((od-bare-local env sym) => (lambda (l) (od-tag-type (od-local-tag l))))
            ((hc-resolve-cell actx sym) => cell-type)
            ;; a static field, or a member that a macro calls, (-> s .toCharArray)
            ((or (not (jolt-nil? (hc-sym-ns sym))) (dotted? nm) (member nm od-array-members))
             (member-type nm))
            (else #f))))
  (define (var-call-type c nm args form)
    (let ((core? (string=? (var-cell-ns c) "clojure.core")))
      (cond ((and core? (or (string=? nm "aclone") (assoc nm od-array-makers))) 'array)
            ((and core? (member nm '("proxy" "reify"))) 'class)
            ((not (macro-var? c)) (cell-type c))
            (core? (any-of type args))
            ((od-recorded-expansion cctx form) => type)
            (else 'array))))
  (define (call-type h args form)
    (let ((nm (symbol-t-name h)) (ns (hc-sym-ns h)))
      (cond
        ((or (od-bare-local env h) (member nm '("quote" "fn" "fn*"))) #f)
        ((od-special-name h nm ns) (any-of type args))
        ((hc-resolve-cell actx h) => (lambda (c) (var-call-type c nm args form)))
        ((not (jolt-nil? ns)) (member-type nm))
        ((string=? nm ".") (wider 'class (any-of type args)))
        ;; a call on a target with no type is reflective, and an Object
        ((dotted? nm) (and (pair? args) (or (string? (car args)) (type (car args))) (member-type nm)))
        ((or (string=? nm "new") (od-ctor-head? nm)) 'class)
        (else #f))))
  (define (type form)
    (cond
      ((symbol-t? form) (symbol-type form))
      ((pvec? form) (any-of type (seq->list form)))         ; a let's bindings
      ((or (jolt-lazyseq? form) (and (cseq? form) (not (empty-list-t? form))))
       (let ((h (jolt-first form)))
         (cond ((od-list-tag form) => od-tag-type)
               ((symbol-t? h) (call-type h (cdr (seq->list form)) form))
               (else #f))))
      (else #f)))
  (type form))

(define (od-wrap-bindings base inits body-fn)
  (let ((k (vector-length inits)))
    (case k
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
           (when (fx<? i k)
             (vector-set! frame (fx+ base i) ((vector-ref inits i) frame))
             (loop (fx+ i 1))))
         (body-fn frame))))))

;; --- lazy branch compiler (if / when / when-not) ----------------------------
;; Compiles `branch-form` ONLY when the branch is actually taken at runtime.
;; If the branch needs more frame slots than `parent-slots`, the cached thunk
;; grows `frame` once (preserving outer slots and supporting tail `recur`!).
;; Compile a punted subform via the full compiler (with optional outer lexical bindings).
;; Caller must already be inside `(od-with-compile-env cenv ...)`.
;; LAST are the locals of ENV that FORM is the last to read, in a fn of ONCE (od-life).
(define (od-fallback-compile-expr cenv form env exp-box last once)
  (let* ((ns (od-compile-env-ns cenv))
         (dedup (od-dedup-env env))
         ;; FORM is a branch or catch body, never the wrapper's tail: a recur in it
         ;; would otherwise recur onto the wrapper. Bound in a let*, a recur is
         ;; not in tail position, but the compiler checks the recur's argument
         ;; count against the wrapper's first. When FORM can reach a recur, it runs
         ;; in a finally instead, where the compiler reports "Can only recur from
         ;; tail position" ahead of the count, as it does for the code as written.
         (body (if (od-mentions-recur? (make-analyze-ctx ns) form)
                   (jolt-list od-sym-let*
                              (jolt-vector od-sym-fallback-result (jolt-list od-sym-volatile jolt-nil))
                              (jolt-list od-sym-try jolt-nil
                                         (jolt-list od-sym-finally
                                                    (jolt-list od-sym-vreset od-sym-fallback-result form)))
                              (jolt-list od-sym-deref od-sym-fallback-result))
                   (jolt-list od-sym-let* (jolt-vector od-sym-fallback-result form)
                              od-sym-fallback-result)))
         (wrapped (if (null? dedup)
                      (jolt-list od-sym-fn* empty-pvec body)
                      (od-capture-fn dedup body)))
         (proc (od-fallback-eval wrapped ns #f exp-box '())))
    (od-make-frame-capture-caller proc dedup
      (and (pair? last) (lambda (frame) (od-empty-slots! frame last once))))))

;; ENV and READS are what od-defer makes of BRANCH-FORM, in a fn of ONCE (od-life).
(define (od-make-lazy-branch cenv branch-form env parent-slots recur-target tail?
                             arity-size-box tier-ctx site? reads once)
  (jolt-with-mutex od-stats-mu
    (set! od-stat-branches-created (+ od-stat-branches-created 1)))
  (let ((cell (box #f)))
    (od-when-tier-open tier-ctx
      (od-tier-ctx-branches-set! tier-ctx
        (cons (cons cell branch-form) (od-tier-ctx-branches tier-ctx))))
    (lambda (frame)
      (let ((f (unbox cell)))
        (if f
            (f frame)
            (let ((compiled-fn
                   (od-with-compile-env cenv
                     (lambda ()
                       (let* ((t0 (jolt-mono-nanos))
                              (ns (od-compile-env-ns cenv))
                              (actx (make-analyze-ctx ns))
                              (local-max (box parent-slots))
                              (exp-box (box '()))
                              (last (od-last reads))
                              (res
                               (call/1cc
                                 (lambda (punt-k)
                                   (let ((cctx (make-od-cctx punt-k cenv actx '() exp-box
                                                             arity-size-box tier-ctx
                                                             (make-od-life parent-slots last once))))
                                     (od-cctx-site?-set! cctx site?)
                                     (let ((bfn (od-compile branch-form cctx env parent-slots local-max recur-target tail?)))
                                       (let ((ltvs (reverse (od-cctx-ltvs cctx))))
                                         (unless (null? ltvs)
                                           (for-each (lambda (p) (set-box! (car p) ((cdr p)))) ltvs)))
                                       bfn))))))
                         (let* ((cfn
                                 (if (and (pair? res) (eq? (car res) 'punt))
                                     (begin
                                       (od-record-punt! (cdr res))
                                       (od-tier-ctx-note-punted! tier-ctx actx branch-form exp-box)
                                       (od-fallback-compile-expr cenv branch-form env exp-box last once))
                                     (let ((needed (unbox local-max)))
                                       (when (and arity-size-box (fx>? needed (unbox arity-size-box)))
                                         (jolt-with-mutex od-lazy-mu
                                           (when (fx>? needed (unbox arity-size-box))
                                             (set-box! arity-size-box needed))))
                                       (if (fx>? needed parent-slots)
                                           (lambda (fr)
                                             (if (fx<? (vector-length fr) needed)
                                                 (res (od-grow-frame fr parent-slots needed last))
                                                 (res fr)))
                                           res))))
                                (dt (- (jolt-mono-nanos) t0)))
                           (jolt-with-mutex od-stats-mu
                             (set! od-stat-branches-compiled (+ od-stat-branches-compiled 1))
                             (set! od-time-branch-compile-ns (+ od-time-branch-compile-ns dt)))
                           (od-tier-ctx-note-exps! tier-ctx exp-box)
                           (jolt-with-mutex od-lazy-mu
                             (unless (unbox cell)
                               (set-box! cell cfn)))
                           (unbox cell)))))))
              (compiled-fn frame)))))))

(define (od-compile-if test-form then-form else-form has-else? cctx env next-slot max-box recur-target tail?)
  (let* ((cenv (od-cctx-cenv cctx))
         (test-fn (od-compile test-form cctx env next-slot max-box #f #f))
         (branch (lambda (form)
                   (cond
                     ((hc-literal? form) (lambda (frame) form))
                     ((and (symbol-t? form) (jolt-nil? (hc-sym-ns form))
                           (od-env-lookup env (symbol-t-name form)))
                      (od-compile-symbol form cctx env))
                     ((or (and recur-target (od-mentions-recur? (od-cctx-actx cctx) form))
                          (od-mentions-typed-local? cctx env form))
                      (od-compile form cctx env next-slot max-box recur-target tail?))
                     (else
                      (let-values (((env reads) (od-defer cctx env form)))
                        (od-make-lazy-branch cenv form env next-slot recur-target tail?
                                             (od-cctx-size-box cctx)
                                             (od-cctx-tier-ctx cctx)
                                             (od-cctx-site? cctx)
                                             reads (od-life-once (od-cctx-life cctx))))))))
         (before (od-cctx-reads cctx))
         (then-fn (branch then-form))
         (then-reads (od-cctx-reads cctx))
         (_ (od-cctx-reads-set! cctx before))
         (else-fn (if has-else? (branch else-form) (lambda (frame) jolt-nil)))
         (_ (od-join-reads! cctx then-reads)))
    (lambda (frame)
      (if (jolt-truthy? (test-fn frame))
          (then-fn frame)
          (else-fn frame)))))

;; --- loop / recur / letfn* --------------------------------------------------
(define (od-compile-loop items cctx env next-slot max-box tail?)
  (when (null? (cdr items)) (od-punt! cctx 'invalid-loop))
  (let ((bvec (cadr items)))
    (let-values (((inits env* end-slot) (od-compile-bindings bvec cctx env next-slot max-box #t)))
      (let* ((k (vector-length inits))
             (body-cell (box #f))
             (target (make-od-recur-target next-slot k body-cell (od-loop-counters bvec k)))
             (body-fn (od-with-life cctx
                        (make-od-life next-slot '() (od-life-once (od-cctx-life cctx)))
                        (lambda ()
                          (od-compile-body (cddr items) cctx env* end-slot max-box target tail?)))))
        (set-box! body-cell body-fn)
        (od-wrap-bindings next-slot inits body-fn)))))

;; A fixnum-init loop slot stays a primitive long when every recur updates
;; that same slot with inc or dec. Check the binding by slot, since a let may
;; shadow it. A different update on any path can demote the slot, so a mix
;; goes to the compiler for the full loop-kinds fixpoint. As with all recur
;; forms, these are compiled before the loop body runs (od-compile-if).
(define (od-loop-counters bvec k)
  (let ((slots (make-vector k #f)))
    (do ((i 0 (fx+ i 1))) ((fx=? i k) slots)
      (when (fixnum? (pvec-nth-d bvec (fx+ (fx* 2 i) 1) jolt-nil))
        (vector-set! slots i 'literal)))))

(define (od-counter-step form cctx env slot)
  (and (cseq? form) (not (empty-list-t? form))
       (let ((xs (seq->list form)))
         (and (fx=? (length xs) 2)
              (symbol-t? (car xs)) (symbol-t? (cadr xs))
              (jolt-nil? (hc-sym-ns (cadr xs)))
              (eqv? (od-env-lookup env (symbol-t-name (cadr xs))) slot)
              (not (and (jolt-nil? (hc-sym-ns (car xs)))
                        (od-env-local env (symbol-t-name (car xs)))))
              (not (od-unchecked-math? cctx))
              (let ((step (cond ((od-core-sym? (od-cctx-actx cctx) (car xs) "inc")
                                 (lambda (frame) (jolt-l-inc (vector-ref frame slot))))
                                ((od-core-sym? (od-cctx-actx cctx) (car xs) "dec")
                                 (lambda (frame) (jolt-l-dec (vector-ref frame slot))))
                                (else #f))))
                (when step (od-note-read! cctx (od-env-local env (symbol-t-name (cadr xs)))))
                step)))))

(define (od-recur-counter target i form cctx env)
  (let* ((slots (od-recur-target-counters target))
         (prior (and slots (vector-ref slots i))))
    (and prior
         (let* ((step (od-counter-step form cctx env (fx+ (od-recur-target-base target) i)))
                (kind (if step 'step 'other)))
           (unless (or (eq? prior 'literal) (eq? prior kind))
             (od-punt! cctx 'numeric-kind))
           (vector-set! slots i kind)
           step))))

(define (od-compile-recur items cctx env next-slot max-box recur-target)
  (unless recur-target (od-punt! cctx 'invalid-recur))
  (let* ((arg-forms (cdr items))
         (n (length arg-forms))
         (base (od-recur-target-base recur-target))
         (body-cell (od-recur-target-body-cell recur-target)))
    (unless (fx=? n (od-recur-target-arity recur-target))
      (od-punt! cctx 'invalid-recur-arity))
    (let ((avec (make-vector n)))
      (let loop ((i 0) (xs arg-forms))
        (when (pair? xs)
          (vector-set! avec i
                       (or (od-recur-counter recur-target i (car xs) cctx env)
                           (od-compile (car xs) cctx env next-slot max-box #f #f)))
          (loop (fx+ i 1) (cdr xs))))
      (case n
        ((0) (lambda (frame) ((unbox body-cell) frame)))
        ((1) (let ((a0 (vector-ref avec 0)))
               (lambda (frame)
                 (vector-set! frame base (a0 frame))
                 ((unbox body-cell) frame))))
        ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (s1 (fx+ base 1)))
               (lambda (frame)
                 (let* ((v0 (a0 frame)) (v1 (a1 frame)))
                   (vector-set! frame base v0)
                   (vector-set! frame s1 v1)
                   ((unbox body-cell) frame)))))
        ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2))
                   (s1 (fx+ base 1)) (s2 (fx+ base 2)))
               (lambda (frame)
                 (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                   (vector-set! frame base v0)
                   (vector-set! frame s1 v1)
                   (vector-set! frame s2 v2)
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
                   ((unbox body-cell) frame)))))
        (else
         (lambda (frame)
           (let ((tmp (make-vector n)))
             (let loop ((i 0))
               (when (fx<? i n)
                 (vector-set! tmp i ((vector-ref avec i) frame))
                 (loop (fx+ i 1))))
             (let loop ((i 0))
               (when (fx<? i n)
                 (vector-set! frame (fx+ base i) (vector-ref tmp i))
                 (loop (fx+ i 1))))
             ((unbox body-cell) frame))))))))

(define (od-compile-letfn* items cctx env next-slot max-box recur-target tail?)
  (when (null? (cdr items)) (od-punt! cctx 'invalid-letfn))
  (let ((bvec (cadr items)))
    (unless (od-plain-bvec? bvec) (od-punt! cctx 'invalid-letfn))
    (let* ((n (pvec-count bvec))
           (k (fxquotient n 2))
           (end-slot (fx+ next-slot k))
           (env* (let loop ((i 0) (e env))
                   (if (fx>=? i k)
                       e
                       (let ((nm (symbol-t-name (pvec-nth-d bvec (fx* i 2) jolt-nil))))
                         (loop (fx+ i 1) (cons (make-od-local nm (cons (fx+ next-slot i) #t)) e)))))))
      (od-bump-max! max-box end-slot)
      (let ((inits (make-vector k)))
        (let loop ((i 0))
          (when (fx<? i k)
            (vector-set! inits i
                         (od-compile (pvec-nth-d bvec (fx+ (fx* i 2) 1) jolt-nil)
                                     cctx env* end-slot max-box #f #f))
            (loop (fx+ i 1))))
        (let ((body-fn (od-compile-body (cddr items) cctx env* end-slot max-box recur-target tail?)))
          (lambda (frame)
            (let loop ((i 0))
              (when (fx<? i k)
                (vector-set! frame (fx+ next-slot i) (box jolt-nil))
                (loop (fx+ i 1))))
            (let loop ((i 0))
              (when (fx<? i k)
                (set-box! (vector-ref frame (fx+ next-slot i))
                          ((vector-ref inits i) frame))
                (loop (fx+ i 1))))
            (body-fn frame)))))))

;; --- try / lazy catch / finally ---------------------------------------------
(define (od-catch-all-name? nm)
  (or (string=? nm "Throwable") (string=? nm "java.lang.Throwable")
      (string=? nm "Object")    (string=? nm "java.lang.Object")))

;; Build a lazy catch dispatcher over raw catch clauses `((catch Cls e body...) ...)`.
;; Compiled ONLY if an exception is actually thrown at runtime!
;; ENV and READS are what od-defer makes of CATCHES, in a fn of ONCE (od-life).
(define (od-make-lazy-catch cenv catches env parent-slots arity-size-box tier-ctx reads once)
  (jolt-with-mutex od-stats-mu
    (set! od-stat-catches-created (+ od-stat-catches-created 1)))
  (let ((cell (box #f)))
    (lambda (frame ex-val)
      (let ((f (unbox cell)))
        (if f
            (f frame ex-val)
            (let ((compiled
                   (od-with-compile-env cenv
                     (lambda ()
                       (let* ((t0 (jolt-mono-nanos))
                              (ns (od-compile-env-ns cenv))
                              (actx (make-analyze-ctx ns))
                              (catch-slot parent-slots)
                              (catch-end (fx+ parent-slots 1))
                              (local-max (box catch-end))
                              (last (od-last reads))
                              (clauses
                               (map (lambda (cl)
                                      (let* ((cform (cadr cl))
                                             (bsym (caddr cl))
                                             (bname (symbol-t-name bsym))
                                             (bodyf (cdddr cl))
                                             (cname (and (symbol-t? cform) (symbol-t-name cform)))
                                             (all? (or (not cname) (od-catch-all-name? cname)))
                                             (cls-val (and (not all?)
                                                           (let ((c (hc-resolve-cell actx cform)))
                                                             (if (and c (var-cell-defined? c))
                                                                 (var-cell-deref c)
                                                                 (jolt-class-for cname)))))
                                             (env* (cons (make-od-local bname catch-slot #f
                                                                        (or (od-sym-tag bsym) (and (symbol-t? cform) cform)))
                                                         env))
                                             (exp-box (box '()))
                                             (res
                                              (call/1cc
                                                (lambda (punt-k)
                                                  (let ((cctx (make-od-cctx punt-k cenv actx '() exp-box
                                                                            arity-size-box tier-ctx
                                                                            (make-od-life catch-slot last once))))
                                                    (let ((bfn (od-compile-body bodyf cctx env* catch-end local-max #f #f)))
                                                      (let ((ltvs (reverse (od-cctx-ltvs cctx))))
                                                        (unless (null? ltvs)
                                                          (for-each (lambda (p) (set-box! (car p) ((cdr p)))) ltvs)))
                                                      bfn)))))
                                             (bfn
                                              (if (and (pair? res) (eq? (car res) 'punt))
                                                  (begin
                                                    (od-record-punt! (cdr res))
                                                    (od-tier-ctx-note-punted! tier-ctx actx bodyf exp-box)
                                                    (if (null? bodyf)
                                                        (lambda (fr) jolt-nil)
                                                        (let ((bexpr (if (null? (cdr bodyf))
                                                                         (car bodyf)
                                                                         (apply jolt-list (cons od-sym-do bodyf)))))
                                                          (od-fallback-compile-expr cenv bexpr env* exp-box last once))))
                                                  (begin
                                                    (od-tier-ctx-note-exps! tier-ctx exp-box)
                                                    res))))
                                        (vector all? cls-val cname bfn)))
                                    catches))
                              (needed (unbox local-max))
                              (dispatch
                               (lambda (fr ex)
                                 (let ((fr2 (if (fx<? (vector-length fr) needed)
                                                (od-grow-frame fr parent-slots needed last)
                                                fr)))
                                   (let loop ((cs clauses))
                                     (if (null? cs)
                                         (jolt-throw ex)
                                         (let* ((c (car cs))
                                                (all? (vector-ref c 0))
                                                (cls-val (vector-ref c 1))
                                                (cname (vector-ref c 2))
                                                (bfn (vector-ref c 3)))
                                           (if (or all?
                                                   (instance-check (jolt-class-arg cls-val) ex)
                                                   (jolt-truthy? ((var-deref "clojure.core" "__catch-broad?") cname ex)))
                                               (begin
                                                 (vector-set! fr2 catch-slot ex)
                                                 (bfn fr2))
                                               (loop (cdr cs)))))))))
                              (dt (- (jolt-mono-nanos) t0)))
                         (jolt-with-mutex od-stats-mu
                           (set! od-stat-catches-compiled (+ od-stat-catches-compiled 1))
                           (set! od-time-branch-compile-ns (+ od-time-branch-compile-ns dt)))
                         (jolt-with-mutex od-lazy-mu
                           (unless (unbox cell)
                             (set-box! cell dispatch)))
                         (unbox cell))))))
              (compiled frame ex-val)))))))

(define (od-compile-try items cctx env next-slot max-box tail?)
  ;; Split into body forms, catch clauses, optional finally forms.
  (let loop ((xs (cdr items)) (body '()) (catches '()) (fin #f))
    (if (null? xs)
        (let* ((body-forms (reverse body))
               (catch-list (reverse catches))
               (has-catch? (pair? catch-list))
               (has-fin? (and fin #t))
               (body-tail? (and tail? (not has-catch?) (not has-fin?)))
               (body-fn (od-compile-body body-forms cctx env next-slot max-box #f body-tail?))
               (_ (when (and has-catch? (od-mentions-typed-local? cctx env catch-list))
                    (od-punt! cctx 'numeric-kind)))
               (_ (when (and has-catch? (od-mentions-foreign-macro? (od-cctx-actx cctx) catch-list))
                    (od-refuse-tier! cctx 'catch-macro)))
               (core-fn
                (if has-catch?
                    (let ((catch-fn (let-values (((env reads) (od-defer cctx env catch-list)))
                                      (od-make-lazy-catch (od-cctx-cenv cctx) catch-list env next-slot
                                                          (od-cctx-size-box cctx)
                                                          (od-cctx-tier-ctx cctx)
                                                          reads (od-life-once (od-cctx-life cctx))))))
                      (lambda (frame)
                        (let ((gr (call/1cc (lambda (k) (jolt-guard-body k (body-fn frame))))))
                          (if (jolt-caught? gr)
                              (let* ((raw (jolt-caught-val gr))
                                     (ex (jolt-unwrap-throw raw))
                                     (cl (jolt-catch-enter!))
                                     (r (catch-fn frame ex)))
                                (jolt-catch-leave! cl)
                                (jolt-catch-complete!)
                                r)
                              gr))))
                    body-fn)))
          (if has-fin?
              (let ((fin-fn (od-compile-body fin cctx env next-slot max-box #f #f)))
                (od-wrap-finally core-fn fin-fn))
              core-fn))
        (let* ((x (car xs))
               (xl (and (cseq? x) (not (empty-list-t? x)) (seq->list x)))
               (h (and xl (symbol-t? (car xl)) (jolt-nil? (hc-sym-ns (car xl)))
                       (symbol-t-name (car xl)))))
          (cond
            (fin (od-punt! cctx 'invalid-try))
            ((and h (string=? h "catch"))
             (unless (and (fx>=? (length xl) 3) (od-local-name? (caddr xl)))
               (od-punt! cctx 'invalid-try))
             (loop (cdr xs) body (cons xl catches) #f))
            ((and h (string=? h "finally"))
             (loop (cdr xs) body catches (cdr xl)))
            ((pair? catches) (od-punt! cctx 'invalid-try))
            (else (loop (cdr xs) (cons x body) catches #f)))))))

;; --- def / defn / defmacro --------------------------------------------------
(define (od-unquote-arglists v)
  (let ((q (ce-quoted-datum v)))
    (if q q v)))

;; Does the :tag V of a def name a class? A string is a constant and a call,
;; ^{:tag 'String}, is evaluated. The compiler names the class of an array symbol,
;; ^String/1.
(define (od-tag-class? cctx v)
  (when (and (symbol-t? v) (not (jolt-nil? (hc-sym-ns v)))) (od-punt! cctx 'array-tag))
  (not (or (cseq? v) (string? v))))
;; Build runtime metadata evaluator thunk for a def/defn/defmacro metadata pmap.
(define (od-compile-meta-map base-meta form cctx env next-slot max-box)
  (let* ((pos (hc-form-position form))
         (m0 (if (pmap? base-meta) base-meta empty-pmap))
         (m1 (if (pmap? pos)
                 (let* ((has-f (not (jolt-nil? (jolt-get pos od-kw-file jolt-nil))))
                        (pos2 (if has-f pos
                                  (let ((fc (var-cell-lookup "clojure.core" "*file*")))
                                    (jolt-assoc1 pos od-kw-file
                                                 (let ((fv (and fc (var-cell-deref fc))))
                                                   (if (string? fv) fv "NO_SOURCE_FILE")))))))
                   (pmap-fold pos2 (lambda (k v acc) (jolt-assoc1 acc k v)) m0))
                 m0)))
    (if (fxzero? (pmap-cnt m1))
        #f
        ;; Check if all entries are static (the 99% case) to avoid per-entry thunks!
        (let* ((dynamic? #f)
               (static-m
                (pmap-fold m1
                  (lambda (k v acc)
                    (cond
                      ((eq? k od-kw-arglists)
                       (jolt-assoc1 acc k (od-quoted cctx (od-unquote-arglists v))))
                      ((and (eq? k od-kw-tag) (od-tag-class? cctx v))
                       (let ((c (od-tag->fqn cctx v)))
                         (jolt-assoc1 acc k (if (string? c) (jolt-class-for c) (od-quoted cctx v)))))
                      ((ce-static-datum? v)
                       (jolt-assoc1 acc k v))
                      (else
                       (set! dynamic? #t)
                       acc)))
                  empty-pmap)))
          (if (not dynamic?)
              (lambda (frame) static-m)
              ;; Dynamic metadata: compile non-static entries
              (let ((dyn-entries '()))
                (pmap-fold m1
                  (lambda (k v _)
                    (unless (or (eq? k od-kw-arglists) (and (eq? k od-kw-tag) (od-tag-class? cctx v))
                                (ce-static-datum? v))
                      (set! dyn-entries
                            (cons (cons k (od-compile v cctx env next-slot max-box #f #f))
                                  dyn-entries)))
                    #f)
                  #f)
                (lambda (frame)
                  (let loop ((es dyn-entries) (m static-m))
                    (if (null? es)
                        m
                        (loop (cdr es)
                              (jolt-assoc1 m (caar es) ((cdar es) frame))))))))))))

;; Can the symbol X name a var of the namespace being compiled?
(define (od-def-name? cctx x)
  (and (symbol-t? x)
       (or (jolt-nil? (hc-sym-ns x)) (equal? (hc-sym-ns x) (od-cctx-ns cctx)))))
(define (od-compile-def form items cctx env next-slot max-box)
  (let ((n (length items)))
    (when (or (fx<? n 2) (fx>? n 4) (and (fx=? n 4) (not (string? (caddr items)))))
      (od-punt! cctx 'invalid-def))
    (let ((name-sym (cadr items)))
      (unless (od-def-name? cctx name-sym) (od-punt! cctx 'invalid-def))
      (let ((nm (symbol-t-name name-sym))
            (ns (od-cctx-ns cctx))
            (actx (od-cctx-actx cctx)))
        (hc-intern! actx ns nm)
        (if (fx<? n 3)
            (let ((mfn (od-compile-meta-map (hc-sym-meta name-sym) form cctx env next-slot max-box)))
              (if mfn
                  (lambda (frame)
                    (set-var-meta! ns nm (mfn frame))
                    (declare-var! ns nm))
                  (lambda (frame) (declare-var! ns nm))))
            (let* ((has-doc (and (fx=? n 4) (string? (caddr items))))
                   (val-form (if has-doc (cadddr items) (caddr items)))
                   ;; a defn outside any class returns the primitive its name
                   ;; is hinted with (analyzer.clj analyze-def)
                   (_ (when (and (od-prim-tag? (hc-sym-meta name-sym))
                                 (not (od-compile-env-objx (od-cctx-cenv cctx)))
                                 (cseq? val-form)
                                 (let ((is (seq->list val-form)))
                                   (and (pair? is) (pair? (cdr is)) (symbol-t? (cadr is))
                                        (od-defn-self-name? (cadr is)))))
                        (od-punt! cctx 'prim-return)))
                   (base0 (let ((sm (hc-sym-meta name-sym))) (if (pmap? sm) sm empty-pmap)))
                   (base1 (if has-doc (jolt-assoc1 base0 od-kw-doc (caddr items)) base0))
                   (base1 (if (and (member (od-tag-name base1) '("long" "double"))
                                   (or (symbol-t? val-form) (cseq? val-form)))
                              (jolt-assoc1 base1 hc-kw-jolt-num-ret hc-kw-none)
                              base1))
                   (init-fn (begin
                              (od-cctx-pending-def-set! cctx (cons val-form nm))
                              (let ((f (od-compile val-form cctx env next-slot max-box #f #f)))
                                (od-cctx-pending-def-set! cctx #f)
                                f)))
                   (mfn (od-compile-meta-map base1 form cctx env next-slot max-box)))
              (if mfn
                  (lambda (frame)
                    (let* ((m (mfn frame))
                           (v (init-fn frame)))
                      (def-var-with-meta! ns nm v m)))
                  (lambda (frame)
                    (def-var-plain! ns nm (init-fn frame))))))))))

;; A macro's two implicit params are left out of :arglists (clojure.core's
;; defn-declared-params).
(define (od-macro-arglists arglists)
  (define (named? p i nm)
    (let ((x (pvec-nth-d p i jolt-nil))) (and (symbol-t? x) (string=? (symbol-t-name x) nm))))
  (and arglists
       (apply jolt-list
              (map (lambda (p)
                     (if (and (pvec? p) (fx>=? (pvec-count p) 2) (named? p 0 "&form"))
                         (let ((v (apply jolt-vector (cddr (seq->list p)))) (m (jolt-meta p)))
                           (if (jolt-nil? m) v (jolt-with-meta v m)))
                         p))
                   (seq->list arglists)))))
(define (od-compile-defmacro form items cctx env next-slot max-box)
  (when (fx<? (length items) 2) (od-punt! cctx 'invalid-defmacro))
  (let* ((name-sym (cadr items))
         (nm (begin (unless (od-def-name? cctx name-sym) (od-punt! cctx 'invalid-defmacro))
                    (symbol-t-name name-sym)))
         (ns (od-cctx-ns cctx))
         (actx (od-cctx-actx cctx))
         (after0 (cddr items))
         (doc (and (pair? after0) (string? (car after0)) (car after0)))
         (after1 (if doc (cdr after0) after0))
         (attr (and (pair? after1) (hc-map? (car after1)) (car after1)))
         (after2 (if attr (cdr after1) after1))
         (split (ce-macro-trail-attr after2))
         (after-meta (car split))
         (trail (cdr split))
         (arglists (od-macro-arglists (ce-derive-arglists after-meta)))
         (base0 (let ((sm (hc-sym-meta name-sym))) (if (pmap? sm) sm empty-pmap)))
         (base1 (if arglists (jolt-assoc1 base0 od-kw-arglists arglists) base0))
         (base2 (if doc (jolt-assoc1 base1 od-kw-doc doc) base1))
         (base3 (if attr (pmap-fold attr (lambda (k v a) (jolt-assoc1 a k v)) base2) base2))
         (base4 (if trail (pmap-fold trail (lambda (k v a) (jolt-assoc1 a k v)) base3) base3))
         (macro-arities (ce-macro-arities after-meta)))
    (hc-intern! actx ns nm)
    (let* ((cap-env (let-values (((env reads) (od-defer cctx env macro-arities))) env))
           (cap-nc (if (null? cap-env) 0 next-slot))
           (slots (map od-frame-slot cap-env))
           (spec (od-make-lazy-fn-spec (od-cctx-cenv cctx) #f macro-arities cap-env cap-nc #t cctx
                                       (od-fn-class-name (od-cctx-cenv cctx) form 'def nm)
                                       #f #f))
           (_ (od-prescan-spec-defs! actx ns spec))
           (fn-fn (if (fxzero? cap-nc)
                      (lambda (frame) (od-instantiate-lazy-fn spec od-empty-frame))
                      (lambda (frame)
                        (od-instantiate-lazy-fn spec (od-copy-caps frame cap-nc slots '() #f)))))
           (mfn (od-compile-meta-map base4 form cctx env next-slot max-box)))
      (lambda (frame)
        (let* ((m (if mfn (mfn frame) empty-pmap))
               (f (fn-fn frame))
               (c (def-var-with-meta! ns nm f m)))
          (mark-macro! ns nm)
          c)))))

;; Fast-path top-level (defn name [doc] [attr] arities [trail]) and (defn- ...).
;; Avoids running Clojure's `defn` macro AND avoids analyzing any fn body!
(define (od-eval-defn-fast form items ns actx private? exp-box unit)
  (let ((n (length items)))
    (if (fx<? n 3)
        od-punt
        (let ((name-sym (cadr items)))
          (if (or (not (symbol-t? name-sym))
                  ;; a primitive return: the compiler coerces the value
                  (od-prim-tag? (hc-sym-meta name-sym)))
              od-punt
              (let* ((nm (symbol-t-name name-sym))
                     (after0 (cddr items))
                     (doc (and (pair? after0) (pair? (cdr after0)) (string? (car after0)) (car after0)))
                     (after1 (if doc (cdr after0) after0))
                     (attr (and (pair? after1) (pair? (cdr after1)) (hc-map? (car after1)) (car after1)))
                     (after2 (if attr (cdr after1) after1))
                     (split (ce-macro-trail-attr after2))
                     (after-meta (car split))
                     (trail (cdr split))
                     (arglists (od-macro-arglists (ce-derive-arglists after-meta))))
                (if (not arglists)
                    od-punt
                    (let ((res
                           (call/1cc
                             (lambda (punt-k)
                               (let* ((cenv (od-capture-compile-env ns form unit 'ns-level))
                                      (cctx (make-od-cctx punt-k cenv actx '() exp-box od-no-life))
                                      ;; unnamed, as the compiled defn's fn is: a
                                      ;; self-call goes through the var
                                      (spec (od-make-lazy-fn-spec cenv #f after-meta '() 0 #t cctx
                                                                  (od-fn-class-name cenv form 'def nm)
                                                                  nm #f))
                                      (base0 (let ((sm (hc-sym-meta name-sym))) (if (pmap? sm) sm empty-pmap)))
                                      (base1 (if private? (jolt-assoc1 base0 od-kw-private #t) base0))
                                      (base2 (jolt-assoc1 base1 od-kw-arglists arglists))
                                      (base3 (if doc (jolt-assoc1 base2 od-kw-doc doc) base2))
                                      (base4 (if attr (pmap-fold attr (lambda (k v a) (jolt-assoc1 a k v)) base3) base3))
                                      (base5 (if trail (pmap-fold trail (lambda (k v a) (jolt-assoc1 a k v)) base4) base4))
                                      (max-box (box 0))
                                      (mfn (od-compile-meta-map base5 form cctx '() 0 max-box)))
                                 (hc-intern! actx ns nm)
                                 (od-prescan-spec-defs! actx ns spec)
                                 (let* ((f (od-instantiate-lazy-fn spec od-empty-frame))
                                        (m (if mfn
                                               (let ((fr (if (fxzero? (unbox max-box))
                                                             od-empty-frame
                                                             (make-vector (unbox max-box) #!bwp))))
                                                 (mfn fr))
                                               empty-pmap)))
                                   (jolt-with-mutex od-stats-mu
                                     (set! od-stat-defn-fast (+ od-stat-defn-fast 1)))
                                   (def-var-with-meta! ns nm f m)))))))
                      (if (and (pair? res) (eq? (car res) 'punt))
                          od-punt
                          res)))))))))

;; --- interop helpers --------------------------------------------------------
(define (od-method-head? nm)
  (let ((n (string-length nm)))
    (and (fx>? n 1)
         (char=? (string-ref nm 0) #\.)
         (not (char=? (string-ref nm 1) #\-))
         (not (char=? (string-ref nm 1) #\.)))))

(define (od-field-head? nm)
  (let ((n (string-length nm)))
    (and (fx>? n 2)
         (char=? (string-ref nm 0) #\.)
         (char=? (string-ref nm 1) #\-))))

(define (od-ctor-head? nm)
  (let ((n (string-length nm)))
    (and (fx>? n 1)
         (char=? (string-ref nm (fx- n 1)) #\.)
         (not (char=? (string-ref nm 0) #\.)))))

(define (od-compile-arg-list arg-forms cctx env next-slot max-box)
  (let* ((n (length arg-forms))
         (avec (make-vector n)))
    (let loop ((i 0) (xs arg-forms))
      (when (pair? xs)
        (vector-set! avec i (od-compile (car xs) cctx env next-slot max-box #f #f))
        (loop (fx+ i 1) (cdr xs))))
    avec))

;; A call whose receiver class or static overload the compiler resolves casts and
;; unboxes its arguments, or calls the overload's own member
;; (jolt.analyzer.hints host-call-resolution, static-invoke). This evaluator
;; reaches a member by name alone, so a call the signature table
;; (records-interop.ss register-method-sig!) has an entry for goes to the compiler.
(define (od-instance-sig? m argc)
  (and (fx>? argc 0)
       (exists (lambda (e) (and (not (vector-ref e 1)) (fx=? argc (length (vector-ref e 2)))))
               (hashtable-ref method-sigs-tbl m '()))))
(define (od-static-sig? cls m argc)
  (and (fx>? argc 0) (string? cls)
       (let ((c (resolve-class-hint cls)))
         (method-sig-registered? (if (string? c) c cls) m #t argc))))
;; Resolve a class tag symbol/string to its canonical FQN string, or 'unknown: the
;; class the namespace maps it to, else the host's of that name, as
;; jolt.analyzer.hints/tag-class does.
(define (od-tag->fqn cctx tag)
  (let ((nm (cond ((string? tag) tag)
                  ((symbol-t? tag) (and (jolt-nil? (hc-sym-ns tag)) (symbol-t-name tag)))
                  (else #f))))
    (or (and nm (or (ns-class-name (od-cctx-ns cctx) nm) (resolve-class-hint nm)))
        'unknown)))
;; The class of the static field SYM names, System/out, as the compiler types it, or #f.
(define (od-static-field-class cctx sym)
  (and (not (jolt-nil? (hc-sym-ns sym)))
       (let* ((c (od-tag->fqn cctx (hc-sym-ns sym)))
              (r (and (string? c) (method-call-class c (symbol-t-name sym) #t 0))))
         (and (string? r) r))))
;; The receiver's known class FQN string, 'unknown when the compiler might know
;; its class from a complex expression, 'maybe for a local bound to one (od-init-class),
;; or #f when the receiver is untyped Object.
(define (od-receiver-class cctx env target)
  (cond
    ((string? target) "java.lang.String")
    ((symbol-t? target)
     (let ((t (or (od-sym-tag target)
                  (let ((l (and (jolt-nil? (hc-sym-ns target)) (od-env-local env (symbol-t-name target)))))
                    (if l
                        (od-local-tag l)
                        (let ((c (hc-resolve-cell (od-cctx-actx cctx) target)))
                          (if c
                              (od-meta-tag (var-cell-meta c))
                              (od-static-field-class cctx target))))))))
       (and t (if (symbol? t) 'maybe (od-tag->fqn cctx t)))))
    ((od-ctor-class-form target) => (lambda (c) (od-tag->fqn cctx c)))
    (else 'unknown)))
;; Has CELL no :tag, on the var or an arglist? What it holds and what a call of it
;; answers are Objects to the compiler then.
(define (od-untagged-cell? cell) (null? (od-cell-tags cell)))
;; True when FORM is guaranteed to have JVM static type Object or String (never
;; nil, primitive, array, or a narrowed tag), so StringBuilder.append(Object/String)
;; and String.valueOf(Object/String) cannot be ambiguous or unbox/cast.
(define (od-plain-ref-or-str? cctx env a)
  (cond
    ((string? a) #t)
    ((symbol-t? a)
     (and (not (od-sym-tag a))
          (if (and (jolt-nil? (hc-sym-ns a)) (od-env-local env (symbol-t-name a)))
              (let ((l (od-env-local env (symbol-t-name a))))
                (and l (memq (od-local-tag l) '(#f class)) (not (od-local-kind-of l))))
              (let ((c (hc-resolve-cell (od-cctx-actx cctx) a)))
                (and c (var-cell-defined? c) (not (macro-var? c))
                     (not (hc-cell-inline-const? c))
                     (od-untagged-cell? c))))))
    ((and (cseq? a) (not (empty-list-t? a)) (not (od-list-tag a)))
     (let ((h (seq-first a)))
       (and (symbol-t? h)
            (not (od-sym-tag h))
            (not (and (jolt-nil? (hc-sym-ns h)) (od-env-local env (symbol-t-name h))))
            (cond
              ((od-core-sym? (od-cctx-actx cctx) h "str") #t)
              ((od-core-sym? (od-cctx-actx cctx) h "or")
               (let ((xs (cdr (seq->list a))))
                 (and (fx=? (length xs) 2)
                      (string? (cadr xs))
                      (od-plain-ref-or-str? cctx env (car xs)))))
              (else
               (let ((c (hc-resolve-cell (od-cctx-actx cctx) h)))
                 (and c (var-cell-defined? c) (not (macro-var? c))
                      (not (string=? (var-cell-ns c) "clojure.core"))
                      (not (hc-cell-num-ret c))
                      (od-untagged-cell? c))))))))
    (else #f)))
;; The one-argument member the compiler emits for a receiver it knows to be a CLS
;; (jolt.backend-scheme.interop), as a procedure of receiver and argument, when
;; the argument needs no cast; else #f.
(define (od-known-member cls m arg-forms cctx env)
  (and (fx=? (length arg-forms) 1)
       (or (and (string=? m "append")
                (member cls '("java.lang.StringBuilder" "java.lang.StringBuffer"))
                (od-plain-ref-or-str? cctx env (car arg-forms))
                (if (string=? cls "java.lang.StringBuilder")
                    (lambda (t x) (sb-append! t (sb-object-piece x)) t)
                    (lambda (t x) (sb-append*! t (sb-object-piece x)) t)))
           ;; System/out and System/err
           (and (equal? cls "java.io.PrintStream")
                (member m '("print" "println"))
                (od-plain-ref-or-str? cctx env (car arg-forms))
                (let ((entry (string-append m "(Object)")))
                  (lambda (t x)
                    (record-method-dispatch t (host-overload-name t entry m 1) (jolt-vector x)))))
           (and (equal? cls "java.lang.String")
                (string=? m "concat")
                (let ((a (car arg-forms)))
                  (or (string? a)
                      (and (cseq? a) (not (empty-list-t? a))
                           (let ((h (seq-first a)))
                             (and (symbol-t? h)
                                  (not (and (jolt-nil? (hc-sym-ns h)) (od-env-local env (symbol-t-name h))))
                                  (od-core-sym? (od-cctx-actx cctx) h "str"))))))
                string-append))))
;; The member the compiler emits for a receiver of class CLS, or #f; KNOWN is
;; od-known-member's. The receiver may still be nil, or anything a hint is wrong
;; about, so it is tested as in compiled code (rt.ss jolt-hinted-call/i), where a
;; call by name would read a map's key. LOCAL is what the program calls it.
(define (od-hinted-member cls m n local known)
  (define (checked ok? cls direct)
    (let ((class (string->symbol cls)) (method (string->symbol m)))
      (and direct
           (case n
             ((0) (lambda (t) (if (ok? t) (direct t) (jolt-receiver-fail t class method local))))
             ((1) (lambda (t a) (if (ok? t) (direct t a) (jolt-receiver-fail t class method local a))))
             ((2) (lambda (t a b) (if (ok? t) (direct t a b) (jolt-receiver-fail t class method local a b))))
             (else (lambda (t . as)
                     (if (ok? t) (apply direct t as) (apply jolt-receiver-fail t class method local as))))))))
  (cond
    ((not (string? cls)) #f)
    ((string=? cls "java.lang.String")
     (checked string? cls (or known (od-string-direct-proc m n) (od-string-named-proc m n))))
    ;; Object's, so a value that is no keyword has it too
    ((and (string=? cls "clojure.lang.Keyword") (string=? m "equals") (fx=? n 1))
     (checked jolt-some?-fn "java.lang.Object"
              (lambda (t a) (if (keyword-t? t) (eq? t a) (record-method-dispatch t m (jolt-vector a))))))
    ((string=? cls "clojure.lang.Keyword") (checked keyword-t? cls (od-keyword-direct-proc m n)))
    ((member cls '("java.lang.StringBuilder" "java.lang.StringBuffer"))
     (checked jolt-some?-fn cls
              (or known
                  (and (fxzero? n)
                       (string=? cls "java.lang.StringBuilder")
                       (cond ((string=? m "toString") sb-str) ((string=? m "length") sb-length) (else #f))))))
    (else (checked jolt-some?-fn cls known))))
(define (od-compile-host-call m target-form arg-forms cctx env next-slot max-box)
  (let* ((rcls (od-receiver-class cctx env target-form))
         (argc (length arg-forms))
         (known (od-known-member rcls m arg-forms cctx env))
         (local (if (and (symbol-t? target-form) (jolt-nil? (hc-sym-ns target-form))
                         (od-env-local env (symbol-t-name target-form)))
                    (symbol-t-name target-form)
                    "target")))
    (when (and rcls
               (not known)
               (or (string=? m "sym")
                   (cond ((string? rcls) (and (fx>? argc 0) (method-sig-registered? rcls m #f argc)))
                         ((eq? rcls 'maybe) (method-picked-by-type? m argc))
                         (else (od-instance-sig? m argc)))))
      (od-punt! cctx 'resolved-method))
    (od-compile-member m (od-hinted-member rcls m argc local known) target-form arg-forms cctx env next-slot max-box)))
;; KNOWN is the member itself (od-hinted-member), or #f to find it by name.
(define (od-compile-member m known target-form arg-forms cctx env next-slot max-box)
  (let* ((target-fn (od-compile target-form cctx env next-slot max-box #f #f))
         (avec (od-compile-arg-list arg-forms cctx env next-slot max-box))
         (n (vector-length avec))
         (all-args (od-prepend-vec target-fn avec)))
    (cond
      (known (od-apply-proc known all-args))
      ((or (string=? m "isDirectory") (string=? m "listFiles"))
       (od-apply-proc
         (if (fxzero? n)
             (lambda (t) (jolt-host-call m t))
             (lambda args (apply jolt-host-call m args)))
         all-args))
      ((and (fxzero? n) (fx>? (string-length m) 1) (char=? (string-ref m 0) #\-))
       (let ((fsite (jrec-field-site-make)))
         (od-apply-proc (lambda (t) (jrec-field-site-ref/i fsite t m)) all-args)))
      ((fx<=? n 3)
       (let ((hsite (jolt-host-site-make))
             (sd (od-string-direct-proc m n))
             (kd (od-keyword-direct-proc m n)))
         (od-apply-proc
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
           all-args)))
      (else
       (od-apply-proc
         (lambda (t . rest)
           (record-method-dispatch t m (make-pvec (list->vector rest))))
         all-args)))))

(define (od-compile-host-new cls arg-forms cctx env next-slot max-box)
  (let* ((actx (od-cctx-actx cctx))
         (own (hc-deftype-ctor-class actx cls))
         (cls* (if (string? own) own cls))
         (avec (od-compile-arg-list arg-forms cctx env next-slot max-box))
         (n (vector-length avec))
         (hsite (host-new-site-make)))
    (od-apply-proc
      (case n
        ((0) (lambda () (host-new-site/i hsite cls*)))
        ((1) (lambda (v0) (host-new-site/i hsite cls* v0)))
        ((2) (lambda (v0 v1) (host-new-site/i hsite cls* v0 v1)))
        ((3) (lambda (v0 v1 v2) (host-new-site/i hsite cls* v0 v1 v2)))
        ((4) (lambda (v0 v1 v2 v3) (host-new-site/i hsite cls* v0 v1 v2 v3)))
        (else (lambda args (apply host-new cls* args))))
      avec)))

(define (od-static-class-ns actx sns nm cctx)
  (let ((own (hc-deftype-ctor-class actx sns)))
    (cond
      ((string? own) own)
      ((hc-host-class-name? actx sns) sns)
      (else
       (let ((target (hc-namespace-for actx sns)))
         (cond
           ((and (hc-ns-shaped-name? sns) (not target))
            (od-punt! cctx 'unknown-namespace))
           ((and target (not (string=? target "jolt.host"))
                 (not (hc-allow-unresolved-vars?)))
            (od-punt! cctx 'no-such-var))
           (else (or target sns))))))))

(define (od-compile-host-static-call cls mem arg-forms cctx env next-slot max-box)
  (let* ((c (and (string? cls) (let ((r (resolve-class-hint cls))) (if (string? r) r cls))))
         ;; the overload the compiler picks for such an argument
         (mem (cond ((and (equal? c "java.lang.String")
                          (string=? mem "valueOf")
                          (fx=? (length arg-forms) 1)
                          (od-plain-ref-or-str? cctx env (car arg-forms)))
                     "valueOf(Object)")
                    ((od-static-sig? cls mem (length arg-forms)) (od-punt! cctx 'resolved-static))
                    (else mem)))
         (avec (od-compile-arg-list arg-forms cctx env next-slot max-box))
         (n (vector-length avec))
         (hsite (host-static-site-make)))
    (od-apply-proc
      (case n
        ((0) (lambda () ((host-static-proc-site/i hsite cls mem 0))))
        ((1) (lambda (v0) ((host-static-proc-site/i hsite cls mem 1) v0)))
        ((2) (lambda (v0 v1) ((host-static-proc-site/i hsite cls mem 2) v0 v1)))
        ((3) (lambda (v0 v1 v2) ((host-static-proc-site/i hsite cls mem 3) v0 v1 v2)))
        ((4) (lambda (v0 v1 v2 v3) ((host-static-proc-site/i hsite cls mem 4) v0 v1 v2 v3)))
        (else (lambda args (apply (host-static-proc-site/i hsite cls mem n) args))))
      avec)))

(define (od-resolve-class-target actx target env)
  (and (symbol-t? target)
       (jolt-nil? (hc-sym-ns target))
       (not (od-env-lookup env (symbol-t-name target)))
       (let ((nm (symbol-t-name target)))
         (cond
           ((let ((own (hc-deftype-ctor-class actx nm))) (and (string? own) own)))
           ((hc-host-class-name? actx nm) nm)
           (else #f)))))

(define (od-compile-dot items cctx env next-slot max-box)
  (when (fx<? (length items) 3) (od-punt! cctx 'invalid-dot))
  (let* ((member0 (caddr items))
         (items* (if (and (cseq? member0) (not (empty-list-t? member0)))
                     (let ((ml (seq->list member0)))
                       (cons (car items) (cons (cadr items) ml)))
                     items))
         (target (cadr items*))
         (member (caddr items*))
         (args (cdddr items*))
         (actx (od-cctx-actx cctx))
         (cls-tgt (od-resolve-class-target actx target env)))
    (cond
      ((and cls-tgt (symbol-t? member)
            (fx>? (string-length (symbol-t-name member)) 1)
            (char=? (string-ref (symbol-t-name member) 0) #\-))
       (let ((fld (substring (symbol-t-name member) 1 (string-length (symbol-t-name member))))
             (site (host-static-site-make)))
         (lambda (frame) (host-static-ref-site site cls-tgt fld))))
      ((and cls-tgt (symbol-t? member) (null? args))
       (let ((mem (symbol-t-name member)))
         (lambda (frame)
           (let ((v (host-static-ref cls-tgt mem)))
             (if (procedure? v) (v) v)))))
      ((and cls-tgt (symbol-t? member))
       (od-compile-host-static-call cls-tgt (symbol-t-name member) args cctx env next-slot max-box))
      ((symbol-t? member)
       (od-compile-host-call (symbol-t-name member) target args cctx env next-slot max-box))
      ((keyword-t? member)
       (let ((tfn (od-compile target cctx env next-slot max-box #f #f)))
         (lambda (frame) (jolt-get (tfn frame) member))))
      (else (od-punt! cctx 'invalid-dot)))))

(define (od-compile-set! items cctx env next-slot max-box)
  (unless (fx=? (length items) 3) (od-punt! cctx 'invalid-set!))
  (let* ((target (cadr items))
         (actx (od-cctx-actx cctx))
         (local (and (symbol-t? target) (jolt-nil? (hc-sym-ns target))
                     (od-env-local env (symbol-t-name target)))))
    (define (compiled form) (od-compile form cctx env next-slot max-box #f #f))
    (define (compiled-value) (compiled (caddr items)))
    ;; (set! (.-FLD OBJ) v): OBJ is evaluated before v, and compiled before it, since a
    ;; local's last use is the last read compiled
    (define (field-write obj fld)
      (let* ((obj-fn (compiled obj))
             (val-fn (compiled-value))
             (kw (keyword #f fld))
             (fsite (jrec-field-site-make)))
        (lambda (frame)
          (let* ((o (obj-fn frame)) (v (val-fn frame)))
            (jolt-set-own-field! fsite o kw v)))))
    (cond
      ((and local (od-local-place local))
       (let ((val-fn (compiled-value)))
         (od-note-read! cctx (od-place-self local))
         (od-place-write local val-fn)))
      (local (od-punt! cctx 'invalid-set!))
      ((symbol-t? target)
       (let ((cell (hc-resolve-cell actx target)))
         ;; what is no var to the analyzer (analyze-set-value) is refused there
         (unless (and cell (var-cell-defined? cell) (not (macro-var? cell))
                      (not (hc-cell-inline-const? cell))
                      (not (hc-host-class-name? actx (symbol-t-name target)))
                      (or (string=? (var-cell-ns cell) (od-cctx-ns cctx)) (not (var-private? cell))))
           (od-punt! cctx 'invalid-set!))
         (let ((val-fn (compiled-value)))
           (lambda (frame) (jolt-set-var! cell (val-fn frame))))))
      ((and (cseq? target) (not (empty-list-t? target)))
       (let* ((ti (seq->list target))
              (th (car ti))
              (thn (and (symbol-t? th) (symbol-t-name th))))
         (cond
           ((not thn) (od-punt! cctx 'invalid-set!))
           ((and (fx>? (string-length thn) 1) (char=? (string-ref thn 0) #\.))
            (field-write (cadr ti) (substring thn (if (od-field-head? thn) 2 1) (string-length thn))))
           ((and (string=? thn ".") (fx=? (length ti) 3) (symbol-t? (caddr ti)))
            (let* ((cls-tgt (od-resolve-class-target actx (cadr ti) env))
                   (mn (symbol-t-name (caddr ti)))
                   (mn (if (and (fx>? (string-length mn) 1) (char=? (string-ref mn 0) #\-))
                           (substring mn 1 (string-length mn))
                           mn)))
              (if cls-tgt
                  (let ((sf (var-deref "jolt.host" "set-static-field!")) (val-fn (compiled-value)))
                    (lambda (frame) (sf cls-tgt mn (val-fn frame))))
                  (field-write (cadr ti) mn))))
           (else (od-punt! cctx 'invalid-set!)))))
      (else (od-punt! cctx 'invalid-set!)))))

(define (od-note-tier-cell! cctx cell v)
  (let ((tc (od-cctx-tier-ctx cctx)))
    (od-when-tier-open tc
      (od-tier-ctx-consts-set! tc (cons (cons cell v) (od-tier-ctx-consts tc))))))
(define (od-const-ref cctx cell)
  (let ((v (var-cell-root cell)))
    (od-note-tier-cell! cctx cell v)
    (lambda (frame) v)))
;; A var compiled as a call before the defmacro that names it has run: the
;; compiler would expand it. A var that holds a value moves the resolve epoch when
;; it turns into a macro (rt.ss var-cell-macro-flag!); a first definition does not.
(define od-not-macro (list 'not-macro))
;; --- symbol resolution ------------------------------------------------------
(define (od-compile-symbol sym cctx env)
  (let ((nm (symbol-t-name sym))
        (sns (hc-sym-ns sym))
        (actx (od-cctx-actx cctx)))
    (cond
      ;; 1. Lexical local
      ((and (jolt-nil? sns) (od-env-local env nm))
       => (lambda (l)
            (let ((entry (od-local-slot l)))
              (cond
                ((od-local-place l) (od-note-read! cctx (od-place-self l)) (od-place-read l))
                ((pair? entry)
                 (let ((slot (car entry)))
                   (lambda (frame) (unbox (vector-ref frame slot)))))
                (else (od-read-local cctx l))))))
      ;; 2. Qualified symbol ns/nm
      ((not (jolt-nil? sns))
       ;; Clojure 1.12 qualified method value or array class -> punt (rare)
       (when (and (fx>? (string-length nm) 1) (char=? (string-ref nm 0) #\.))
         (od-punt! cctx 'method-value))
       (let ((cell (hc-resolve-cell actx sym)))
         (if (and cell (var-cell-defined? cell))
             (cond
               ((and (not (string=? (var-cell-ns cell) (od-cctx-ns cctx)))
                     (var-private? cell))
                (od-punt! cctx 'private-var))
               ((macro-var? cell)
                (if (and (string=? (var-cell-ns cell) "clojure.core")
                         (string=? (var-cell-name cell) "instance?"))
                    (let ((p (var-deref "jolt.host" "instance-of")))
                      (lambda (frame) p))
                    (od-punt! cctx 'macro-value)))
               ((and (string=? (var-cell-ns cell) "clojure.core")
                     (hashtable-ref od-core-value-tbl (var-cell-name cell) #f))
                => (lambda (core-p) (lambda (frame) core-p)))
               ((hc-cell-inline-const? cell) (od-const-ref cctx cell))
               (else
                (lambda (frame) (var-cell-deref cell))))
             ;; Check Class/new or Array/N -> punt
             (begin
               (when (or (string=? nm "new")
                         (and (fx=? (string-length nm) 1)
                              (char>=? (string-ref nm 0) #\1)
                              (char<=? (string-ref nm 0) #\9)))
                 (od-punt! cctx 'qualified-class-special))
               (let ((cls (od-static-class-ns actx sns nm cctx))
                     (site (host-static-site-make)))
                 (lambda (frame) (host-static-ref-site site cls nm)))))))
      ;; 3. Unqualified global symbol
      (else
       (let ((cell (hc-resolve-cell actx sym)))
         (if (and cell (var-cell-defined? cell))
             (cond
               ((and (not (string=? (var-cell-ns cell) (od-cctx-ns cctx)))
                     (var-private? cell)
                     (not (and (string=? (var-cell-ns cell) "clojure.core")
                               (hashtable-ref hc-native-op-name-table (var-cell-name cell) #f))))
                (od-punt! cctx 'private-var))
               ((macro-var? cell)
                (if (and (string=? (var-cell-ns cell) "clojure.core")
                         (string=? (var-cell-name cell) "instance?"))
                    (let ((p (var-deref "jolt.host" "instance-of")))
                      (lambda (frame) p))
                    (od-punt! cctx 'macro-value)))
               ((and (string=? (var-cell-ns cell) "clojure.core")
                     (hashtable-ref od-core-value-tbl (var-cell-name cell) #f))
                => (lambda (core-p) (lambda (frame) core-p)))
               ((hc-cell-inline-const? cell) (od-const-ref cctx cell))
               (else
                (lambda (frame) (var-cell-deref cell))))
             (cond
               ((hc-fq-class-name? nm)
                (if (hc-class-provided? nm)
                    (let ((c (jolt-class-for nm))) (lambda (frame) c))
                    (od-punt! cctx 'unresolved-class)))
               ((and (fx>? (string-length nm) 0) (char-upper-case? (string-ref nm 0))
                     (host-class-has-statics? nm))
                (let ((c (jolt-class-for nm))) (lambda (frame) c)))
               ((and (fx>? (string-length nm) 0) (char-upper-case? (string-ref nm 0))
                     (chez-deftype-simple->tag nm))
                => (lambda (dtag) (let ((c (jolt-class-for dtag))) (lambda (frame) c))))
               ((hc-allow-unresolved-vars?)
                (let ((c #f) (cns (od-cctx-ns cctx)))
                  (lambda (frame)
                    (unless c (set! c (jolt-var cns nm)))
                    (var-cell-deref c))))
               (else (od-punt! cctx 'unresolved-symbol)))))))))

;; --- collection literal compilation -----------------------------------------
;; A literal of constants is one object, however often it runs.
(define (od-constant-form? form)
  (cond
    ((hc-literal? form) #t)
    ((empty-list-t? form) (jolt-nil? (hc-coll-meta form)))
    ((cseq? form) (and (ce-quoted-datum form) #t))
    ((pvec? form)
     (and (jolt-nil? (hc-coll-meta form)) (for-all od-constant-form? (seq->list form))))
    ((hc-map? form)
     (and (jolt-nil? (hc-coll-meta form)) (od-constant-form? (hc-map-pairs form))))
    ((hc-set? form)
     (and (jolt-nil? (hc-coll-meta form)) (od-constant-form? (hc-set-items form))))
    (else #f)))
(define (od-wrap-coll-meta form base-fn cctx env next-slot max-box)
  (let ((m (hc-coll-meta form)))
    (if (jolt-nil? m)
        (if (od-constant-form? form)
            (let ((v (base-fn od-empty-frame)))
              (lambda (frame) v))
            base-fn)
        (let ((mfn (od-compile m cctx env next-slot max-box #f #f)))
          (lambda (frame)
            (let* ((v (base-fn frame)) (mv (mfn frame)))
              (jolt-with-meta v mv)))))))

(define (od-compile-vector form cctx env next-slot max-box)
  (let* ((n (pvec-count form))
         (base-fn
          (if (fxzero? n)
              (lambda (frame) empty-pvec)
              (let ((avec (make-vector n)))
                (let loop ((i 0))
                  (when (fx<? i n)
                    (vector-set! avec i (od-compile (pvec-nth-d form i jolt-nil) cctx env next-slot max-box #f #f))
                    (loop (fx+ i 1))))
                (case n
                  ((1) (let ((a0 (vector-ref avec 0)))
                         (lambda (frame) (jolt-vector (a0 frame)))))
                  ((2) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)))
                         (lambda (frame) (let* ((v0 (a0 frame)) (v1 (a1 frame))) (jolt-vector v0 v1)))))
                  ((3) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1)) (a2 (vector-ref avec 2)))
                         (lambda (frame) (let* ((v0 (a0 frame)) (v1 (a1 frame)) (v2 (a2 frame)))
                                           (jolt-vector v0 v1 v2)))))
                  ((4) (let ((a0 (vector-ref avec 0)) (a1 (vector-ref avec 1))
                             (a2 (vector-ref avec 2)) (a3 (vector-ref avec 3)))
                         (lambda (frame) (let* ((v0 (a0 frame)) (v1 (a1 frame))
                                                (v2 (a2 frame)) (v3 (a3 frame)))
                                           (jolt-vector v0 v1 v2 v3)))))
                  (else
                   (lambda (frame)
                     (let ((v (make-vector n)))
                       (let loop ((i 0))
                         (when (fx<? i n)
                           (vector-set! v i ((vector-ref avec i) frame))
                           (loop (fx+ i 1))))
                       (make-pvec v)))))))))
    (od-wrap-coll-meta form base-fn cctx env next-slot max-box)))

(define (od-compile-map form cctx env next-slot max-box)
  (let* ((pairs (hc-map-pairs form))
         (n (pvec-count pairs))
         (base-fn
          (if (fxzero? n)
              (lambda (frame) empty-pmap)
              (let ((kvec (make-vector n))
                    (vvec (make-vector n)))
                (let loop ((i 0))
                  (when (fx<? i n)
                    (let ((pr (pvec-nth-d pairs i jolt-nil)))
                      (vector-set! kvec i (od-compile (pvec-nth-d pr 0 jolt-nil) cctx env next-slot max-box #f #f))
                      (vector-set! vvec i (od-compile (pvec-nth-d pr 1 jolt-nil) cctx env next-slot max-box #f #f)))
                    (loop (fx+ i 1))))
                (case n
                  ((1) (let ((k0 (vector-ref kvec 0)) (v0 (vector-ref vvec 0)))
                         (lambda (frame)
                           (let* ((rk0 (k0 frame)) (rv0 (v0 frame)))
                             (jolt-hash-map rk0 rv0)))))
                  ((2) (let ((k0 (vector-ref kvec 0)) (v0 (vector-ref vvec 0))
                             (k1 (vector-ref kvec 1)) (v1 (vector-ref vvec 1)))
                         (lambda (frame)
                           (let* ((rk0 (k0 frame)) (rv0 (v0 frame))
                                  (rk1 (k1 frame)) (rv1 (v1 frame)))
                             (jolt-hash-map-checked rk0 rv0 rk1 rv1)))))
                  (else
                   (lambda (frame)
                     (let loop ((i 0) (kvs '()))
                       (if (fx<? i n)
                           (let* ((rk ((vector-ref kvec i) frame))
                                  (rv ((vector-ref vvec i) frame)))
                             (loop (fx+ i 1) (cons rv (cons rk kvs))))
                           (kvs->jolt-hash-map-checked (reverse kvs)))))))))))
    (od-wrap-coll-meta form base-fn cctx env next-slot max-box)))

(define (od-compile-set form cctx env next-slot max-box)
  (let* ((items (hc-set-items form))
         (n (pvec-count items))
         (base-fn
          (if (fxzero? n)
              (lambda (frame) empty-pset)
              (let ((avec (make-vector n)))
                (let loop ((i 0))
                  (when (fx<? i n)
                    (vector-set! avec i (od-compile (pvec-nth-d items i jolt-nil) cctx env next-slot max-box #f #f))
                    (loop (fx+ i 1))))
                (lambda (frame)
                  (let loop ((i 0) (xs '()))
                    (if (fx<? i n)
                        (loop (fx+ i 1) (cons ((vector-ref avec i) frame) xs))
                        (list->jolt-hash-set-checked (reverse xs)))))))))
    (od-wrap-coll-meta form base-fn cctx env next-slot max-box)))

;; --- numeric kinds the compiler would prove ----------------------------------
;; The compiler's numeric pass (jolt.passes.numeric) types an operand from its
;; form and then takes the JVM's primitive overload: (/ 1.0 0.0) is ##Inf where
;; the boxed division raises, (byte 127.000001) is out of range where a boxed
;; double truncates first, and (* (long x) 3) overflows where jolt's integers
;; promote. Apart from simple counter steps (od-counter-step), a call with
;; a typed operand goes to the compiler. A local is typed by its init (od-init-kind).
(define od-long-cast-names
  '("long" "int" "short" "byte" "char" "unchecked-long" "unchecked-int"
    "unchecked-short" "unchecked-byte" "unchecked-char"))
(define od-cast-names
  (append '("double" "float" "unchecked-double" "unchecked-float") od-long-cast-names))
(define od-long-arith-names
  '("inc" "dec" "+" "-" "*" "min" "max" "quot" "rem" "bit-and" "bit-or" "bit-xor"
    "bit-not" "bit-shift-left" "bit-shift-right" "unsigned-bit-shift-right"
    "unchecked-inc" "unchecked-dec" "unchecked-negate" "unchecked-add"
    "unchecked-subtract" "unchecked-multiply"))
;; --- locals the numeric pass would type --------------------------------------
;; The pass types a let or loop local from its init (a float or a cast, an
;; arithmetic result over one, or, for a loop, a fixnum literal: a literal-init
;; loop counter is a primitive long that raises on overflow). Rather than run
;; that type flow here, a local whose init might be typed is noted, and a call
;; that would follow primitive rules on it punts, as a call on a typed form
;; does. Punting where the pass would have left the local generic (a loop
;; whose recur demotes it) only hands the arity to the compiler, which agrees.
;; The kind is kept on the binding's own env entry (od-local), so a shadowing
;; local has its own.
(define (od-local-kind env form)
  (and (symbol-t? form) (jolt-nil? (hc-sym-ns form))
       (let ((l (od-env-local env (symbol-t-name form))))
         (and l (od-local-kind-of l)))))

(define od-arith-names (cons "/" od-long-arith-names))
;; Might FORM have primitive kind KIND (double, long or boolean)? Asked of the form as
;; written, so it errs towards yes, which only punts more: arithmetic has the kind
;; when an operand has, and a special form or a clojure.core macro when anything
;; in it has. Another macro is read through the expansion this compile made of it,
;; and may have any kind when there is none yet.
(define (od-kinded? cctx env kind form)
  (let ((actx (od-cctx-actx cctx)) (double? (eq? kind 'double)))
    (let kinded? ((form form))
      (cond
        ((flonum? form) double?)
        ((symbol-t? form)
         (if (and (jolt-nil? (hc-sym-ns form)) (od-env-local env (symbol-t-name form)))
             (and (memq kind (or (od-local-kind env form) '())) #t)
             (and double? (od-double-const? (hc-resolve-cell actx form)))))
        ;; a let's binding vector, inside a form that is scanned whole
        ((pvec? form) (and (not (eq? kind 'boolean)) (exists kinded? (seq->list form))))
        ((or (jolt-lazyseq? form) (and (cseq? form) (not (empty-list-t? form))))
         (let* ((items (seq->list form)) (h (and (pair? items) (car items))))
           (and (symbol-t? h) (od-call-kinded? cctx env kind form h (cdr items) kinded?))))
        (else #f)))))
(define (od-call-kinded? cctx env kind form h args kinded?)
  (let* ((double? (eq? kind 'double))
         (actx (od-cctx-actx cctx))
         (nm (symbol-t-name h)) (ns (hc-sym-ns h)) (bare? (jolt-nil? ns)))
    (cond
      ((and bare? (od-env-local env nm)) #f)
      ((member nm '("quote" "fn" "fn*")) #f)
      ;; A loop initializer can emit a primitive boolean through an inlined
      ;; predicate, a host call or two boolean branches (hints.clj emits-boolean?).
      ;; Only the compiler knows a host member's actual return type.
      ((eq? kind 'boolean)
       (or (and bare? (fx>? (string-length nm) 0) (char=? (string-ref nm 0) #\.))
           (and (not bare?) (hc-host-class-name? actx ns))
           (member nm '("boolean" "nil?" "zero?" "pos?" "neg?" "NaN?" "infinite?" "reduced?"
                        "instance?" "instance-check" "identical?" "=" "==" "<" "<=" ">" ">="))
           (and (string=? nm "if") (fx=? (length args) 3)
                (kinded? (cadr args)) (kinded? (caddr args)))
           (let ((x (od-recorded-expansion cctx form))) (and x (kinded? x)))))
      ((od-special-name h nm ns) (exists kinded? args))
      ((hc-resolve-cell actx h) =>
       (lambda (cell)
         (cond
           ((not (string=? (var-cell-ns cell) "clojure.core"))
            (if (macro-var? cell)
                (let ((x (od-recorded-expansion cctx form)))
                  (or (not x) (kinded? x)))
                (and (memq (hc-cell-num-ret cell)
                           (if double? (list hc-kw-double hc-kw-float) (list hc-kw-long)))
                     #t)))
           ((macro-var? cell) (exists kinded? args))
           ((member nm od-long-cast-names) #t)
           ((member nm od-cast-names) double?)
           ((member nm od-arith-names) (exists kinded? args))
           ((string=? nm "aget") double?)
           ((string=? nm "alength") (not double?))
           (else (and double? (eq? (hc-cell-num-ret cell) hc-kw-double))))))
      ;; (. x doubleValue), (. x field)
      ((and bare? (string=? nm "."))
       (exists (lambda (a)
                 (let ((a (if (and (cseq? a) (not (empty-list-t? a))) (seq-first a) a)))
                   (and (symbol-t? a)
                        (or (and double? (member (string-append "." (symbol-t-name a)) od-double-methods) #t)
                            (od-prim-field? kind (symbol-t-name a))))))
               args))
      ((and bare? (fx>? (string-length nm) 1) (char=? (string-ref nm 0) #\.)
            (pair? args) (null? (cdr args))
            (od-prim-field? kind (substring nm 1 (string-length nm))))
       #t)
      (else (and double? (or (member nm od-double-methods)
                             (member ns '("Math" "java.lang.Math" "StrictMath" "java.lang.StrictMath"
                                          "Double" "java.lang.Double" "Float" "java.lang.Float")))
                 #t)))))
;; Is MEMBER ("f" or "-f") a field some deftype declares with a primitive hint of
;; KIND? The receiver's class is not known here, so any type's field counts.
(define (od-prim-field? kind member-name)
  (let ((nm (if (and (fx>? (string-length member-name) 1) (char=? (string-ref member-name 0) #\-))
                (substring member-name 1 (string-length member-name))
                member-name)))
    (exists (lambda (p)
              (and (member p (if (eq? kind 'double) '("double" "float") '("long" "int" "short" "byte"))) #t))
            (chez-prim-field-name-prims nm))))
;; A method that answers a primitive double or float, as (.doubleValue x).
(define od-double-methods
  '(".doubleValue" ".floatValue" ".nextDouble" ".nextFloat" ".nextGaussian"))
;; A ^:const var holding a double is that literal at each use.
(define (od-double-const? cell)
  (and cell (hc-cell-inline-const? cell) (flonum? (var-cell-root cell))))
;; What this compile expanded the macro call FORM into, or #f.
(define (od-recorded-expansion cctx form)
  (let ((exps (od-cctx-exp-box cctx)))
    (and exps
         (let ((e (find (lambda (e) (eq? (vector-ref e 0) form)) (unbox exps))))
           (and e (vector-ref e 2))))))
;; The kinds a local bound to INIT may have, asked once INIT is compiled: both
;; double and long for (long x), which od-kinded? says yes to for either.
(define (od-init-kind cctx env init loop?)
  (let ((long (if (or (and loop? (fixnum? init)) (od-kinded? cctx env 'long init)) '(long) '())))
    (cond ((od-kinded? cctx env 'double init) (cons 'double long))
          ((pair? long) long)
          ((od-kinded? cctx env 'boolean init) '(boolean))
          (else #f))))

;; Code compiled apart from where its locals are bound (a lazy branch, a catch, a nested
;; fn) falls back with them as plain wrapper params, untyped. So code that names a numeric
;; local, or that may call a member its arguments' types pick and names a local that may be
;; an array, is compiled with the binding: a branch eagerly, and a catch or fn by punting
;; the code around it.
(define (od-mentions-typed-local? cctx env form)
  (define (names-where pred locals)
    (fold-right (lambda (l acc) (if (pred l) (cons (od-local-name l) acc) acc)) '() locals))
  (or (od-mentions-any? (names-where od-local-kind-of (od-dedup-env env)) form)
      (and (od-mentions-any? (names-where (lambda (l) (eq? (od-local-tag l) 'array)) env) form)
           (or (od-some-symbol? od-picked-member? form)
               (od-mentions-foreign-macro? (od-cctx-actx cctx) form)))))
(define (od-mentions-any? names form)
  (and (pair? names)
       (od-some-symbol? (lambda (s) (and (jolt-nil? (hc-sym-ns s)) (member (symbol-t-name s) names) #t))
                        form)))
;; Is SYM, as in .append or String/valueOf, a member with an overload that its arguments'
;; types pick? The . and .. forms may name any member.
(define (od-picked-member? sym)
  (let* ((nm (symbol-t-name sym)) (n (string-length nm))
         (dot? (and (fx>? n 1) (char=? (string-ref nm 0) #\.)))
         (m (if dot? (substring nm 1 n) nm)))
    (or (string=? nm ".") (string=? nm "..")
        (and (or dot? (not (jolt-nil? (hc-sym-ns sym))))
             (exists (lambda (argc) (method-picked-by-type? m argc)) '(1 2 3))))))
(define (od-some-symbol? pred form)
  (let scan ((f form))
    (cond
      ((symbol-t? f) (pred f))
      ((pair? f) (or (scan (car f)) (scan (cdr f))))
      ((pvec? f)
       (let ((n (pvec-count f)))
         (let loop ((i 0))
           (and (fx<? i n) (or (scan (pvec-nth-d f i jolt-nil)) (loop (fx+ i 1)))))))
      ((or (cseq? f) (jolt-lazyseq? f)) (scan (seq->list f)))
      ((pmap? f) (pmap-fold f (lambda (k v a) (or a (scan k) (scan v))) #f))
      ((hc-set? f) (scan (hc-set-items f)))
      (else #f))))

(define (od-numeric-kind-call? cctx env hname args)
  (cond
    ((or (string=? hname "/") (member hname od-cast-names))
     (exists (lambda (a) (od-kinded? cctx env 'double a)) args))
    ((member hname od-long-arith-names)
     (exists (lambda (a) (od-kinded? cctx env 'long a)) args))
    (else #f)))

;; --- main expression compiler -----------------------------------------------
(define (od-special-name head hname hns)
  (cond
    ((not (symbol-t? head)) #f)
    ((jolt-nil? hns)
     (if (member hname '("quote" "if" "do" "def" "fn*" "let*" "loop*" "recur"
                         "throw" "try" "var" "letfn*" "set!" "defmacro"
                         "monitor-enter" "monitor-exit"))
         hname
         #f))
    ((string=? hns "clojure.core")
     (if (member hname '("quote" "if" "do" "def" "fn*" "let*" "loop*" "recur"
                         "throw" "try" "var" "letfn*" "set!" "defmacro"
                         "monitor-enter" "monitor-exit" "syntax-quote"))
         hname
         #f))
    ((and (string=? hns "jolt.host") (string=? hname "load-time-value"))
     "load-time-value")
    (else #f)))

;; :inline metadata on a var: a direct call expands to the form the inline fn
;; returns for the argument forms (Compiler.isInline parity). Returns a
;; one-element list of the expanded form (so a nil expansion still hits), or #f;
;; :inline-arities, when present, is an IFn over the argument count (a set or
;; predicate fn).
(define (od-var-inline actx cctx head args)
  (let ((cell (hc-resolve-cell actx head)))
    (and cell (var-cell-defined? cell) (not (macro-var? cell))
         ;; A private var of another ns is not this branch's to expand: let the
         ;; direct-call arm punt before any inline metadata or predicate runs,
         ;; as the analyzer's private check precedes the inline fn.
         (not (and (not (string=? (var-cell-ns cell) (od-cctx-ns cctx)))
                   (var-private? cell)
                   (not (and (string=? (var-cell-ns cell) "clojure.core")
                             (hashtable-ref hc-native-op-name-table (var-cell-name cell) #f)))))
         (let ((m (var-cell-meta cell)))
           (and m (not (jolt-nil? m))
                (let ((inl (jolt-get m od-kw-inline jolt-nil)))
                  (and (not (jolt-nil? inl))
                       (let ((iar (jolt-get m od-kw-inline-arities jolt-nil)))
                         (and (or (jolt-nil? iar)
                                  (jolt-truthy? (jolt-invoke iar (->num (length args)))))
                              (list (apply jolt-invoke inl args)))))))))))

;; (HEAD . ARGS), a call of more than two arguments to an op clojure.core inlines as
;; left-nested pairs, as those pairs, or #f when one call answers the same: no argument
;; from the third on is a form whose evaluation could show that it comes after the
;; first pair's (jolt.op-registry :paired?, calls.clj paired-call).
(define od-op-registry (var-deref "jolt.op-registry" "op-registry"))
(define od-kw-paired? (keyword #f "paired?"))
(define (od-paired-form actx head args)
  (and (pair? args) (pair? (cdr args)) (pair? (cddr args))
       (exists (lambda (a) (or (cseq? a) (jolt-lazyseq? a) (pvec? a) (hc-map? a) (hc-set? a))) (cddr args))
       (let ((cell (hc-resolve-cell actx head)))
         (and cell (string=? (var-cell-ns cell) "clojure.core")
              (jolt-truthy? (jolt-get (jolt-get od-op-registry (var-cell-name cell) jolt-nil)
                                      od-kw-paired? jolt-nil))
              (fold-left (lambda (acc a) (jolt-list head acc a))
                         (jolt-list head (car args) (cadr args))
                         (cddr args))))))

;; F, FORM's code, recording FORM's position as the current site as it runs, as
;; the back end brackets it (backend_scheme.clj emit): a throw leaves the innermost
;; unfinished one there for the CompilerException the load or eval raises
;; (compile-eval.ss ce-run-sited). A def's own is negated.
(define (od-sited form def? f)
  (let* ((p (hc-form-position form))
         (l (and (pmap? p) (jolt-get p hc-kw-line)))
         (c (and (pmap? p) (jolt-get p hc-kw-column))))
    (if (not (and (fixnum? l) (fixnum? c)))
        f
        (let* ((k (fx+ (fx* 65536 l) (fxmin 65535 c))) (k (if def? (fx- k) k)))
          (lambda (frame)
            (let ((cell (jolt-eval-site-cell)))
              (if cell
                  (let ((outer (unbox cell)))
                    (set-box! cell k)
                    (let ((v (f frame))) (set-box! cell outer) v))
                  (f frame))))))))

;; In a top-level def's value (od-cctx-site?) a call is a site, and so is a let,
;; loop, letfn, try or throw, whose inside is not (jolt.analyzer stamp-eval-site).
(define (od-compile-list form cctx env next-slot max-box recur-target tail?)
  (let ((go (lambda () (od-compile-list-form form cctx env next-slot max-box recur-target tail?))))
    (if (or (not (od-cctx-site? cctx)) (empty-list-t? form) (jolt-nil? (jolt-seq form)))
        (go)
        (let* ((head (seq-first form)) (sym? (symbol-t? head)) (actx (od-cctx-actx cctx))
               (nm (and sym? (symbol-t-name head)))
               (sf (and sym? (od-special-name head nm (hc-sym-ns head))))
               (shadowed? (and sym? (jolt-nil? (hc-sym-ns head)) (od-env-lookup env nm) #t)))
          (cond
            ((and sf (string=? sf "def")) (od-sited form #t (go)))
            ((or (and sf (member sf '("let*" "loop*" "letfn*" "try" "throw")))
                 (and sym? (not sf) (not shadowed?)
                      (or (od-core-sym? actx head "let") (od-core-sym? actx head "loop"))))
             (od-cctx-site?-set! cctx #f)
             (let ((f (go)))
               (od-cctx-site?-set! cctx #t)
               (od-sited form #f f)))
            ((or sf (and sym? (not shadowed?) (hc-macro? actx head))) (go))
            (else (od-sited form #f (go))))))))

(define (od-compile-list-form form cctx env next-slot max-box recur-target tail?)
  (let ((items (seq->list form)))
    (if (null? items)
        (lambda (frame) jolt-empty-list)
        (let* ((head (car items))
               (args (cdr items))
               (is-sym? (symbol-t? head))
               (hname (and is-sym? (symbol-t-name head)))
               (hns (and is-sym? (hc-sym-ns head)))
               (bare? (and is-sym? (jolt-nil? hns)))
               (shadowed? (and bare? (od-env-lookup env hname) #t))
               (sf (od-special-name head hname hns))
               (actx (od-cctx-actx cctx)))
          ;; Under *unchecked-math*, punt arithmetic calls to analyzer for exact rewrites
          (when (and is-sym? (not shadowed?) (od-unchecked-math? cctx)
                     (member hname '("+" "*" "-" "inc" "dec"
                                     "unchecked-add-int" "unchecked-subtract-int"
                                     "unchecked-multiply-int" "unchecked-divide-int"
                                     "unchecked-remainder-int" "unchecked-inc-int"
                                     "unchecked-dec-int" "unchecked-negate-int")))
            (od-punt! cctx 'unchecked-math))
          (cond
            ;; 1. Special forms (never shadowed by locals or macros)
            (sf
             (cond
               ((string=? sf "quote")
                (unless (fx=? (length items) 2) (od-punt! cctx 'invalid-quote))
                (let ((v (od-quoted cctx (hc-sq-expand-all actx (cadr items)))))
                  (when (and (not (od-cctx-call-head? cctx))
                             (or (and (pvec? v) (fx>? (pvec-count v) 0))
                                 (and (pmap? v) (fx>? (pmap-cnt v) 0))
                                 (and (pset? v) (fx>? (jolt-count v) 0))
                                 (cseq? v)))
                    (od-note-tier-coll! cctx form v))
                  (lambda (frame) v)))
               ((string=? sf "if")
                (let ((n (length items)))
                  (unless (or (fx=? n 3) (fx=? n 4)) (od-punt! cctx 'invalid-if))
                  (od-prescan-defs! actx (od-cctx-ns cctx) (caddr items))
                  (when (fx=? n 4) (od-prescan-defs! actx (od-cctx-ns cctx) (cadddr items)))
                  (od-compile-if (cadr items) (caddr items)
                                 (and (fx=? n 4) (cadddr items)) (fx=? n 4)
                                 cctx env next-slot max-box recur-target tail?)))
               ((string=? sf "do")
                (od-compile-body args cctx env next-slot max-box recur-target tail?))
               ((string=? sf "let*")
                (when (null? args) (od-punt! cctx 'invalid-let))
                (let-values (((inits env* end-slot) (od-compile-bindings (car args) cctx env next-slot max-box)))
                  (let ((body-fn (od-compile-body (cdr args) cctx env* end-slot max-box recur-target tail?)))
                    (od-wrap-bindings next-slot inits body-fn))))
               ((string=? sf "loop*")
                (od-compile-loop items cctx env next-slot max-box tail?))
               ((string=? sf "recur")
                (od-compile-recur items cctx env next-slot max-box recur-target))
               ((string=? sf "letfn*")
                (od-compile-letfn* items cctx env next-slot max-box recur-target tail?))
               ((string=? sf "fn*")
                (od-compile-fn form items cctx env next-slot #f))
               ((string=? sf "def")
                (od-with-life cctx od-no-life
                  (lambda () (od-compile-def form items cctx env next-slot max-box))))
               ((string=? sf "defmacro")
                (od-with-life cctx od-no-life
                  (lambda () (od-compile-defmacro form items cctx env next-slot max-box))))
               ((string=? sf "try")
                (for-each
                  (lambda (x)
                    (when (and (cseq? x) (not (empty-list-t? x)))
                      (let ((xl (seq->list x)))
                        (when (and (symbol-t? (car xl)) (jolt-nil? (hc-sym-ns (car xl)))
                                   (string=? (symbol-t-name (car xl)) "catch")
                                   (fx>=? (length xl) 4))
                          (od-prescan-defs-list! actx (od-cctx-ns cctx) (cdddr xl))))))
                  args)
                (od-compile-try items cctx env next-slot max-box tail?))
               ((string=? sf "throw")
                (unless (fx=? (length items) 2) (od-punt! cctx 'invalid-throw))
                (let ((efn (od-compile (cadr items) cctx env next-slot max-box #f #f)))
                  (lambda (frame) (jolt-throw (efn frame)))))
               ((string=? sf "var")
                (unless (and (fx=? (length items) 2) (symbol-t? (cadr items)))
                  (od-punt! cctx 'invalid-var))
                (let ((cell (hc-resolve-cell actx (cadr items))))
                  (unless (and cell (var-cell-defined? cell))
                    (od-punt! cctx 'unresolved-var))
                  (lambda (frame) cell)))
               ((string=? sf "set!")
                (od-with-life cctx od-no-life
                  (lambda () (od-compile-set! items cctx env next-slot max-box))))
               ((string=? sf "syntax-quote")
                (od-compile (hc-syntax-quote-lower actx (cadr items))
                            cctx env next-slot max-box recur-target tail?))
               ((string=? sf "monitor-enter")
                (unless (fx=? (length items) 2) (od-punt! cctx 'invalid-monitor))
                (let ((efn (od-compile (cadr items) cctx env next-slot max-box #f #f)))
                  (lambda (frame) (jolt-monitor-enter (efn frame)))))
               ((string=? sf "monitor-exit")
                (unless (fx=? (length items) 2) (od-punt! cctx 'invalid-monitor))
                (let ((efn (od-compile (cadr items) cctx env next-slot max-box #f #f)))
                  (lambda (frame) (jolt-monitor-exit (efn frame)))))
               ((string=? sf "load-time-value")
                (unless (fx=? (length items) 2) (od-punt! cctx 'invalid-ltv))
                (od-refuse-tier! cctx 'load-time-value)
                (let* ((lmax (box 0))
                       (efn (od-with-life cctx (make-od-life 0 '() #f)
                              (lambda () (od-compile (cadr items) cctx '() 0 lmax #f #f))))
                       (slots (unbox lmax))
                       (thunk (if (fxzero? slots)
                                  (lambda () (efn od-empty-frame))
                                  (lambda () (efn (make-vector slots #!bwp)))))
                       (vbox (box jolt-nil)))
                  (od-cctx-ltvs-set! cctx (cons (cons vbox thunk) (od-cctx-ltvs cctx)))
                  (lambda (frame) (unbox vbox))))
               (else (od-punt! cctx 'unknown-special))))

            ;; 2. Direct fast-paths for core macros (skipping Clojure macroexpansion!),
            ;; which are given sets for the reader's set forms as any macro is
            ((and is-sym? (not shadowed?)
                  (exists (lambda (nm) (string=? hname nm)) '("let" "loop" "when" "when-not"))
                  (hc-macro? actx head)
                  (let ((f (hc-macro-arg/ctx actx form))) (and (not (eq? f form)) f)))
             => (lambda (f)
                  (od-compile-list f cctx env next-slot max-box recur-target tail?)))
            ((and is-sym? (not shadowed?) (od-core-sym? actx head "fn"))
             (od-compile-fn form items cctx env next-slot #t))

            ((and is-sym? (not shadowed?) (od-core-sym? actx head "let")
                  (pair? args) (od-plain-bvec? (car args)))
             (let-values (((inits env* end-slot) (od-compile-bindings (car args) cctx env next-slot max-box)))
               (let ((body-fn (od-compile-body (cdr args) cctx env* end-slot max-box recur-target tail?)))
                 (od-wrap-bindings next-slot inits body-fn))))

            ((and is-sym? (not shadowed?) (od-core-sym? actx head "loop")
                  (pair? args) (od-plain-bvec? (car args)))
             (od-compile-loop items cctx env next-slot max-box tail?))

            ((and is-sym? (not shadowed?) (od-core-sym? actx head "when") (pair? args))
             (od-prescan-defs-list! actx (od-cctx-ns cctx) (cdr args))
             (let ((then-form (if (null? (cdr args))
                                  jolt-nil
                                  (if (null? (cddr args))
                                      (cadr args)
                                      (apply jolt-list (cons od-sym-do (cdr args)))))))
               (od-compile-if (car args) then-form jolt-nil #f
                              cctx env next-slot max-box recur-target tail?)))

            ((and is-sym? (not shadowed?) (od-core-sym? actx head "when-not") (pair? args))
             (od-prescan-defs-list! actx (od-cctx-ns cctx) (cdr args))
             (let ((else-form (if (null? (cdr args))
                                  jolt-nil
                                  (if (null? (cddr args))
                                      (cadr args)
                                      (apply jolt-list (cons od-sym-do (cdr args)))))))
               (od-compile-if (car args) jolt-nil else-form #t
                              cctx env next-slot max-box recur-target tail?)))

            ;; 3. General macro call -> expand 1 step & recurse
            ((and is-sym? (not shadowed?) (hc-macro? actx head))
             (let ((cell (hc-resolve-cell actx head)))
               (when (and cell (not (string=? (var-cell-ns cell) (od-cctx-ns cctx)))
                          (var-private? cell))
                 (od-punt! cctx 'private-macro)))
             (let* ((cenv (od-cctx-cenv cctx))
                    (expanded (od-with-unit cenv
                                (lambda ()
                                  (od-expand-recorded actx form env (od-objx-path cenv)
                                                      (od-cctx-exp-box cctx))))))
               (when (hc-raised? expanded) (od-punt! cctx 'macro-expand-error))
               (od-compile expanded cctx env next-slot max-box recur-target tail?)))

            ;; 4. FFI / native special forms -> punt to full compiler
            ((and is-sym? (not (jolt-nil? hns))
                  (or (and (string=? hns "jolt.ffi")
                           (member hname '("__cfn" "__cfn-pointer" "__layout" "__ccallable")))
                      (and (string=? hns "jolt.native")
                           (string=? hname "__region"))))
             (od-punt! cctx 'ffi-or-native))

            ;; 5. Bare interop heads
            ((and bare? (not shadowed?) (od-method-head? hname))
             (when (null? args) (od-punt! cctx 'invalid-member))
             (od-compile-host-call (substring hname 1 (string-length hname))
                                   (car args) (cdr args) cctx env next-slot max-box))

            ((and bare? (not shadowed?) (od-field-head? hname))
             (when (null? args) (od-punt! cctx 'invalid-member))
             (od-compile-host-call (substring hname 1 (string-length hname))
                                   (car args) (cdr args) cctx env next-slot max-box))

            ((and bare? (not shadowed?) (od-ctor-head? hname))
             (od-compile-host-new (substring hname 0 (fx- (string-length hname) 1))
                                  args cctx env next-slot max-box))

            ((and bare? (not shadowed?) (string=? hname "new")
                  (pair? args) (symbol-t? (car args)))
             (od-compile-host-new (symbol-t-name (car args))
                                  (cdr args) cctx env next-slot max-box))

            ((and bare? (not shadowed?) (string=? hname "."))
             (od-compile-dot items cctx env next-slot max-box))

            ;; 6. Qualified interop heads: (ns/Rec. ...) (Class/new ...) (Class/.m ...)
            ((and is-sym? (not (jolt-nil? hns)) (od-ctor-head? hname))
             (let* ((base (substring hname 0 (fx- (string-length hname) 1)))
                    (resolved-ns (or (chez-resolve-alias (od-cctx-ns cctx) hns) hns))
                    (fqn (string-append resolved-ns "." base)))
               (od-compile-host-new fqn args cctx env next-slot max-box)))

            ((and is-sym? (not (jolt-nil? hns))
                  (fx>? (string-length hname) 1) (char=? (string-ref hname 0) #\.))
             (when (null? args) (od-punt! cctx 'invalid-member))
             (od-compile-host-call (substring hname 1 (string-length hname))
                                   (car args) (cdr args) cctx env next-slot max-box))

            ;; 7. Keyword lookup call: (:k m) / (:k m default)
            ((and (keyword-t? head) (or (fx=? (length args) 1) (fx=? (length args) 2)))
             (if (fx=? (length args) 1)
                 (let ((a0 (od-compile (car args) cctx env next-slot max-box #f #f)))
                   (lambda (frame) (jolt-get (a0 frame) head)))
                 (let ((a0 (od-compile (car args) cctx env next-slot max-box #f #f))
                       (a1 (od-compile (cadr args) cctx env next-slot max-box #f #f)))
                   (lambda (frame) (let* ((m (a0 frame)) (d (a1 frame))) (jolt-get m head d))))))

            ;; 7b. Direct call through a var carrying :inline metadata expands
            ;; to the form its inline fn returns (Compiler.isInline parity).
            ((and is-sym? (not shadowed?) (od-var-inline actx cctx head args))
             => (lambda (hit)
                  (od-compile (car hit) cctx env next-slot max-box recur-target tail?)))

            ((and is-sym? (not shadowed?) (od-paired-form actx head args))
             => (lambda (pairs)
                  (od-compile pairs cctx env next-slot max-box recur-target tail?)))

            ;; 8. Direct symbol call (native core op, protocol call, var call, or Class/static)
            ((and is-sym? (not shadowed?))
             (let ((cell (hc-resolve-cell actx head)))
               (cond
                 ((and cell (var-cell-defined? cell))
                  (let* ((vns (var-cell-ns cell))
                         (vnm (var-cell-name cell))
                         (nargs (length args)))
                    (when (and (not (string=? vns (od-cctx-ns cctx)))
                               (var-private? cell)
                               (not (and (string=? vns "clojure.core")
                                         (hashtable-ref hc-native-op-name-table vnm #f))))
                      (od-punt! cctx 'private-var))
                    (when (jolt-var-unbound? (var-cell-root cell))
                      (od-note-tier-cell! cctx cell od-not-macro))
                    ;; Compile the operands before asking their kinds. That way
                    ;; od-kinded? can read the recorded macro expansions, instead
                    ;; of treating every unexpanded user macro as numeric.
                    (let ((avec (od-compile-arg-list args cctx env next-slot max-box)))
                      (when (and (string=? vns "clojure.core") (pair? args)
                                 (od-numeric-kind-call? cctx env vnm args))
                        (od-punt! cctx 'numeric-kind))
                      (cond
                        ;; 8a. clojure.core native op fast path!
                        ((and (string=? vns "clojure.core")
                              (od-native-op-resolve vnm nargs))
                         => (lambda (resolved)
                              (if (eq? resolved 'cmp1)
                                  (let ((a0 (vector-ref avec 0)))
                                    (lambda (frame) (a0 frame) #t))
                                  (or (od-slot-site resolved args avec)
                                      (od-apply-proc resolved avec)))))
                        ;; 8b. Protocol method call fast path!
                        ((and (fx>=? nargs 1)
                              (let ((pk (hc-protocol-call-key #f vns vnm nargs)))
                                (and (pvec? pk) pk)))
                         => (lambda (pk) (od-compile-proto-invoke cell vns vnm pk avec)))
                        ;; 8c. Ordinary var call (cached var-cell!)
                        (else (od-apply-var-cell cell avec))))))
                 ;; 8d. Qualified non-var: (Class/new ...) or (Class/staticMethod ...)
                 ((not (jolt-nil? hns))
                  (if (string=? hname "new")
                      (od-compile-host-new (od-static-class-ns actx hns hname cctx)
                                           args cctx env next-slot max-box)
                      (let ((cls (od-static-class-ns actx hns hname cctx)))
                        (od-compile-host-static-call cls hname args cctx env next-slot max-box))))
                 ;; 8e. Unresolved bare call -> compile head (will punt with rich error or late-bind)
                 (else
                  (let ((fn-fn (od-compile head cctx env next-slot max-box #f #f))
                        (avec (od-compile-arg-list args cctx env next-slot max-box)))
                    (od-apply-fn fn-fn avec))))))

            ;; 9. Generic call (local fn, computed fn expr, map/vec/set as fn)
            (else
             (let* ((fn-fn (if (od-literal-set? head)
                               (let ((prev-ch (od-cctx-call-head? cctx)))
                                 (od-cctx-call-head?-set! cctx #t)
                                 (let ((f (od-compile head cctx env next-slot max-box #f #f)))
                                   (od-cctx-call-head?-set! cctx prev-ch)
                                   f))
                               (od-compile head cctx env next-slot max-box #f #f)))
                    (avec (od-compile-arg-list args cctx env next-slot max-box)))
               (od-apply-fn fn-fn avec))))))))

;; A collection form, by COMPILE-KIND, one of the three above. identical? can tell a
;; non-empty constant one from an equal copy, so it is noted for the tier-up to
;; keep; what is inside goes with it, and is not. In call-head position, as
;; (#{:a :b} x), it cannot escape.
(define (od-compile-coll compile-kind form cctx env next-slot max-box)
  (if (and (od-cctx-tier-ctx cctx) (od-constant-form? form))
      (let* ((f (compile-kind form (od-cctx-untiered cctx) env next-slot max-box))
             (v (f od-empty-frame)))
        (unless (or (od-cctx-call-head? cctx) (fxzero? (jolt-count v)))
          (od-note-tier-coll! cctx form v))
        f)
      (compile-kind form cctx env next-slot max-box)))

(define (od-compile form cctx env next-slot max-box recur-target tail?)
  (cond
    ((hc-literal? form) (lambda (frame) form))
    ((symbol-t? form) (od-compile-symbol form cctx env))
    ((pvec? form) (od-compile-coll od-compile-vector form cctx env next-slot max-box))
    ((hc-map? form) (od-compile-coll od-compile-map form cctx env next-slot max-box))
    ((hc-set? form) (od-compile-coll od-compile-set form cctx env next-slot max-box))
    ((empty-list-t? form)
     (od-wrap-coll-meta form (lambda (frame) form) cctx env next-slot max-box))
    ((or (cseq? form) (jolt-lazyseq? form))
     (od-compile-list form cctx env next-slot max-box recur-target tail?))
    ((hc-regex? form) (lambda (frame) form))
    ((hc-inst? form)
     (let ((v (jolt-inst-from-string (hc-inst-source form)))) (lambda (frame) v)))
    ((hc-uuid? form)
     (let ((v (jolt-uuid-from-string (hc-uuid-source form)))) (lambda (frame) v)))
    ((hc-bigdec? form)
     (let ((v (jolt-bigdec-from-string (hc-bigdec-source form)))) (lambda (frame) v)))
    ((hc-tagged? form) (od-punt! cctx 'unknown-data-reader))
    ((jutil-rebuild-class form)
     (let ((v (od-quoted cctx form))) (lambda (frame) v)))
    (else (od-punt! cctx 'embedded-value))))

;; --- top-level entry point --------------------------------------------------
;; Called from host/chez/compile-eval.ss `jolt-compile-eval-form*` when
;; JOLT_ON_DEMAND=1. Returns either the evaluated result directly, or `od-punt`
;; to fall back cleanly to the standard pipeline.
(define (od-eval-top-one form ns outer exp-box unit)
  (unless (string=? ns (chez-current-ns)) (set-chez-ns! ns))
  (cond
    ((ce-top-do? form)
     (let loop ((fs (cdr (seq->list form))) (result jolt-nil) (cur ns))
       (if (null? fs)
           result
           (let* ((sub (hc-propagate-pos form (car fs)))
                  (sub-exp-box (box '()))
                  (sub-unit (ce-new-form-unit sub))
                  (r (od-eval-top-one sub cur outer sub-exp-box sub-unit)))
             (if (eq? r od-punt)
                 ;; Fall back to full compile-eval for just this subform,
                 ;; replaying any macro expansions OD already ran on it.
                 (let ((r2 (od-fallback-eval sub cur outer sub-exp-box '() sub-unit)))
                   (loop (cdr fs) r2 (chez-current-ns)))
                 (loop (cdr fs) r (chez-current-ns)))))))
    (else
     (jolt-enter-form! form)
     (let ((actx (make-analyze-ctx ns)))
       ;; Fast-path top-level defn / defn- BEFORE macroexpansion!
       (cond
         ((and (cseq? form) (not (empty-list-t? form))
               (let ((h (seq-first form)))
                 (and (symbol-t? h)
                      (or (od-core-sym? actx h "defn")
                          (od-core-sym? actx h "defn-")))))
          (let* ((items (seq->list form))
                 (priv? (string=? (symbol-t-name (car items)) "defn-"))
                 (r (od-eval-defn-fast form items ns actx priv? exp-box unit)))
            (if (eq? r od-punt)
                (od-record-punt! 'defn-fast-miss)
                (begin
                  (jolt-with-mutex od-stats-mu
                    (set! od-stat-top-forms (+ od-stat-top-forms 1)))
                  r))))
         ;; Top-level macro call -> expand 1 step & re-enter (handles top-level `do`!)
         ((and (cseq? form) (not (empty-list-t? form))
               (let ((h (seq-first form)))
                 (and (symbol-t? h)
                      (not (od-special-name h (symbol-t-name h) (hc-sym-ns h)))
                      (not (od-core-sym? actx h "fn"))
                      (not (od-core-sym? actx h "let"))
                      (not (od-core-sym? actx h "loop"))
                      (not (od-core-sym? actx h "when"))
                      (not (od-core-sym? actx h "when-not"))
                      (hc-macro? actx h))))
          (let ((cell (hc-resolve-cell actx (seq-first form))))
            (if (and cell (not (string=? (var-cell-ns cell) ns))
                     (var-private? cell))
                (od-record-punt! 'private-macro)
                (let ((expanded (ce-with-form-unit unit
                                  (lambda () (od-expand-recorded actx form '() od-kw-top exp-box)))))
                  (if (hc-raised? expanded)
                      (od-record-punt! 'macro-expand-error)
                      (od-eval-top-one expanded ns (or outer form) exp-box unit))))))
         ;; Direct compile + execute of one top-level form!
         (else
          (let* ((cenv (od-capture-compile-env ns form unit))
                 (max-box (box 0))
                 (ltvs-box (box '()))
                 (res
                  (call/1cc
                    (lambda (punt-k)
                      (let* ((cctx (make-od-cctx punt-k cenv actx '() exp-box (make-od-life 0 '() #f)))
                             (_ (when (and (cseq? form) (not (empty-list-t? form)))
                                  (let ((h (seq-first form)))
                                    (when (and (symbol-t? h)
                                               (equal? "def" (od-special-name h (symbol-t-name h) (hc-sym-ns h))))
                                      (od-cctx-site?-set! cctx #t)))))
                             (fn (od-compile form cctx '() 0 max-box #f #f)))
                        (set-box! ltvs-box (reverse (od-cctx-ltvs cctx)))
                        fn)))))
            (if (and (pair? res) (eq? (car res) 'punt))
                (od-record-punt! (cdr res))
                (begin
                  (jolt-with-mutex od-stats-mu
                    (set! od-stat-top-forms (+ od-stat-top-forms 1)))
                  (for-each (lambda (p) (set-box! (car p) ((cdr p)))) (unbox ltvs-box))
                  (let ((slots (unbox max-box)))
                    (if (fxzero? slots)
                        (res od-empty-frame)
                        (res (make-vector slots #!bwp)))))))))))))

(define (jolt-ondemand-try-eval form ns . maybe-outer)
  (if (not (od-enabled?))
      od-punt
      (let ((reason (od-mode-punt-reason)))
        (if reason
            (od-record-punt! reason)
            (let* ((outer (if (pair? maybe-outer) (car maybe-outer) #f))
                   (exp-box (box '()))
                   (t0 (jolt-mono-nanos))
                   (unit (ce-new-form-unit form))
                   (r (od-eval-top-one form ns outer exp-box unit))
                   (dt (- (jolt-mono-nanos) t0)))
              (jolt-with-mutex od-stats-mu
                (set! od-time-top-ns (+ od-time-top-ns dt)))
              (if (and (eq? r od-punt) (pair? (unbox exp-box)))
                  (od-fallback-eval form ns outer exp-box '() unit)
                  r))))))

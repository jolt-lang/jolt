;; Helpers retained for the on-demand analyzer only.
(define (t0-hashtable->alist ht)
  (let-values (((ks vs) (hashtable-entries ht)))
    (let loop ((i 0) (acc '()))
      (if (>= i (vector-length ks))
          acc
          (loop (+ i 1) (cons (cons (vector-ref ks i) (vector-ref vs i)) acc))))))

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
;; Three answers come from the compiler's back half, which a jolt binary loads
;; only when something compiles (compile-eval.ss jolt-ensure-compiler-back!).
;; Evaluation must not load it to ask, so each is read from the back once it is
;; there and otherwise is what the back would say before anyone configured it:
;; the target is :chez (only the back's set-target! changes it), so no
;; namespace but nil is a fnsrc system namespace; source registration is what
;; the runtime asked for, which compile-eval.ss mirrors as it queues the setting.
;; compile-eval.ss loads after this file, so its names are read inside lambdas.
(define (t0-back-fn ns name)
  (and (jolt-compiler-back-loaded?)
       (let ((f (var-deref ns name))) (and (procedure? f) f))))
(define t0-backend-target-fn #f)
(define (t0-gambit-target?)
  (unless t0-backend-target-fn
    (set! t0-backend-target-fn (t0-back-fn "jolt.backend-scheme.session" "target")))
  (and t0-backend-target-fn
       (eq? (t0-backend-target-fn) t0-kw-gambit)))


(define-record-type t0-recur-target
  ;; unused: a mask of the target's own slots its body never reads (a loop
  ;; binding the liveness pass found dead), whose recur value is computed and
  ;; not stored; 0 for a fn's params
  (fields base arity body-cell clear-from unused)
  (nongenerative jolt-t0-recur-target-v3))

(define t0-empty-frame (vector))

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

(define (t0-prepend-vec x v)
  (let* ((n (vector-length v))
         (out (make-vector (fx+ n 1))))
    (vector-set! out 0 x)
    (let loop ((i 0))
      (when (fx<? i n)
        (vector-set! out (fx+ i 1) (vector-ref v i))
        (loop (fx+ i 1))))
    out))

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

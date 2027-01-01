;; Arithmetic keeps its call's source position. Run:
;;   chez --script test/chez/arith-source-test.ss
;;
;; The sampler (jolt.profile/sample-lines) names a stopped frame's line from the
;; source object Chez keeps for the frame's return point. The numeric fast-path
;; ops (jolt-l+, jolt-n<, …) are macros, and a syntax-rules template carries no
;; source of its own, so every call the expansion makes (the out-of-line generic
;; +, jolt-add2, the overflow throw) had a return point with no position: a loop
;; whose body is arithmetic sampled at its defn line (jolt-1q1xz).
;;
;; What this pins, per op in op-registry at every kind and arity it lowers:
;;   1. every return point at a call carries a position. Chez gives the ones it
;;      makes itself (event checks) no sexpr, and a variable reference's (the
;;      unbound check, where no timer stops a frame) is a bare symbol;
;;   2. the expansion of the annotated read is the expansion of the plain read,
;;      so carrying positions changes nothing about the code that runs.
;; The op list comes from the registry, so an op added later is covered.

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

(define (emitf ns str)
  (let-values (((f j) (rdr-read-form str 0 (string-length str))))
    (let ((ctx (make-analyze-ctx ns)))
      (jolt-ce-emit (jolt-ce-run-passes (jolt-ce-analyze ctx f) ctx)))))

;; The emitted text read the way the traced eval path reads it
;; (compile-eval.ss jolt-ce-scm-datum), and read plain.
(define (annotated-datum scm) (annotated-datum-in "arith-source" scm))
(define (annotated-datum-in name scm)
  (let ((sfd (make-source-file-descriptor name
                                          (open-bytevector-input-port (string->utf8 scm)))))
    (call-with-values
     (lambda () (get-datum/annotations (open-string-input-port scm) sfd 0))
     (lambda (a p) a))))
(define (plain-datum scm) (read (open-input-string scm)))

;; A field of one of Chez's inspector records, by name, through its rtd chain.
(define (record-field rec name)
  (let loop ((rtd (record-rtd rec)))
    (and rtd
         (let ((names (vector->list (record-type-field-names rtd))))
           (let find ((ns names) (i 0))
             (cond ((null? ns) (loop (record-type-parent rtd)))
                   ((eq? (car ns) name) ((record-accessor rtd i) rec))
                   (else (find (cdr ns) (+ i 1)))))))))

;; Every code object the value reaches: the procedure's own, and those of the
;; closures it holds (a fn's arities and the identity wrapper).
(define (code-objects v)
  (let ((seen '()))
    (let walk ((v v))
      (when (procedure? v)
        (let ((c (#%$closure-code v)))
          (unless (memq c seen)
            (set! seen (cons c seen))
            (do ((i 0 (fx+ i 1))) ((fx= i (#%$code-free-count c)))
              (walk (#%$closure-ref v i)))))))
    seen))

;; (sexpr . bfp) for every return point that came from source, #f for a position in
;; another file than NAME: a macro's own, when its file was read annotated.
(define (source-return-points v name)
  (apply append
         (map (lambda (c)
                (let ((info (#%$code-info c)))
                  (if (not info) '()
                      (let ((rpis (record-field info 'rpis)))
                        (if (not (vector? rpis)) '()
                            (filter values
                                    (map (lambda (r)
                                           (let ((sx (record-field r 'sexpr))
                                                 (so (record-field r 'src)))
                                             (and (pair? sx)
                                                  (cons sx (and so
                                                                (string=? name (source-file-descriptor-path
                                                                                 (source-object-sfd so)))
                                                                (source-object-bfp so))))))
                                         (vector->list rpis))))))))
              (code-objects v))))

(define (compile-annotated scm)
  (parameterize ((generate-inspector-information #t)
                 (generate-procedure-source-information #f))
    (compile (annotated-datum scm))))

(define (expansion-text d)
  (parameterize ((print-gensym #f))
    (format "~s" (expand/optimize d))))

(define (check-src label src)
  (let ((scm (emitf "u" src)))
    (let ((rps (source-return-points (compile-annotated scm) "arith-source")))
      (for-each
       (lambda (rp)
         (ok (format "~a: return point ~s has a source position" label (car rp)) (cdr rp)))
       rps))
    (ok (format "~a: annotated read expands as the plain read does" label)
        (string=? (expansion-text (annotated-datum scm)) (expansion-text (plain-datum scm))))))

;; --- the matrix, straight out of the registry -----------------------------
(define (first-n xs n) (if (= n 0) '() (cons (car xs) (first-n (cdr xs) (- n 1)))))
(define (sep-join sep xs)
  (if (null? xs) "" (fold-left (lambda (a x) (string-append a sep x)) (car xs) (cdr xs))))
(define (op-ref op)
  (if (and (> (string-length op) 2) (string=? (substring op 0 2) "__"))
      (string-append "clojure.core/" op)
      op))

;; :lng/:dbl seeded by a param hint, :obj by none (the generic jolt-n path), and
;; :bd by a literal operand, since there is no ^bigdec hint. AROUND puts the call in
;; its fn: last, where the calls it makes are tail calls and leave no return point, or
;; with more to do after it, where each one does.
(define (last-in-fn call) call)
(define (then-nil call) (string-append "(do " call " nil)"))
(define (fn-src op kind n around)
  (let* ((ps (map (lambda (i) (string-append "p" (number->string i))) (iota n)))
         (hint (cond ((string=? kind "lng") "^long ")
                     ((string=? kind "dbl") "^double ")
                     (else "")))
         (params (sep-join " " (map (lambda (p) (string-append hint p)) ps)))
         (args (if (string=? kind "bd") (cons "1M" (cdr ps)) ps)))
    (string-append "(fn* ([" params "] " (around (string-append "(" (op-ref op) " " (sep-join " " args) ")")) "))")))

(define cases
  (jolt-compile-eval
   "(vec (for [[op spec] jolt.op-registry/op-registry
               kind [:obj :dbl :lng :bd]
               :when (or (= kind :obj) (get spec kind))
               n [1 2 3]
               :when ((get spec :arity (fn [_] true)) n)]
           [op (name kind) n]))"
   "u"))

(let loop ((i 0))
  (when (< i (pvec-count cases))
    (let* ((row  (pvec-nth-d cases i jolt-nil))
           (op   (pvec-nth-d row 0 jolt-nil))
           (kind (pvec-nth-d row 1 jolt-nil))
           (n    (pvec-nth-d row 2 jolt-nil)))
      (let ((label (string-append op "/" kind "/arity-" (number->string n))))
        (check-src label (fn-src op kind n last-in-fn))
        (check-src (string-append label ", not last") (fn-src op kind n then-nil))))
    (loop (+ i 1))))

;; The other calls the back end open-codes, each with more to do after it.
(for-each
  (lambda (call) (check-src call (string-append "(fn* ([a b c] " (then-nil call) "))")))
  '("(nth a 1)" "(nth a 1 c)" "(let [[x y] a] x)" "(let [{:keys [x y]} a] x)" "(:k a)" "(:k a b)"
    "(get a :k)" "(get a b c)" "(get-in a [:x])" "(assoc-in a [:x] b)" "(update a :k inc)"
    "(instance? String a)" "(instance? clojure.lang.IDeref a)" "(try (b) (catch Exception e (c)))"
    "(.indexOf \"abc\" a)" "(.-x a)" "(.foo a b)" "(Character/isDigit a)" "(Character/isWhitespace a)"
    "(Long/parseLong a)" "(Math/abs a)" "(java.util.UUID. a b)" "(StringBuilder. a)"
    "(aget a b)" "(aset a b c)" "(alength a)" "(str a)" "(str a b c)" "(not= a b)" "(subs a b)"
    "(a b)" "((b a) c)" "(a b c a b c)" "(case a 1 (b) (c))" "[(b) (c)]" "{(b) (c)}" "#{(b)}"))

;; The shape the bead was found on: sample_fixture.clj's spin, a loop whose body
;; is nothing but arithmetic.
(check-src "spin loop"
           "(fn* ([n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (+ acc (bit-and i 7))) acc))))")

;; The seam itself (scheme-adapter-runtime.ss sa-define-sourced-syntax): the
;; walk goes into quoted data too, which Chez strips, so a quoted template
;; still evaluates to the plain datum; a template temporary named like an
;; operand stays apart from it; and the template's call reads at the use.
(sa-define-sourced-syntax arith-source-probe
  (syntax-rules ()
    ((_ a b) (let ((x a) (y b)) (list (quote (1 (2))) (< x y) (vector-ref (vector x) 0))))))
(let* ((scm "(lambda (y x) (car (arith-source-probe y x)))")
       (f (compile-annotated scm))
       (g (compile-annotated "(lambda (y x) (arith-source-probe y x))")))
  (ok "seam: a quoted template evaluates to the plain datum"
      (equal? (car (g 1/2 1/3)) '(1 (2))))
  (ok "seam: a template temporary named like an operand stays apart"
      (equal? (cdr (g 1/2 1/3)) '(#f 1/2)))
  (ok "seam: the template's call reads at the use"
      (let ((rps (source-return-points f "arith-source")))
        (and (pair? rps) (andmap (lambda (rp) (eqv? (cdr rp) 19)) rps)))))


;; An operand keeps its own position even when the use came from another file:
;; a macro read from one file whose template uses the op on its own operand,
;; expanded in a second file. The operand's call is in the second file.
(eval (annotated-datum-in "arith-source-macro"
        "(define-syntax arith-source-wrap (syntax-rules () ((_ e) (car (arith-source-probe e 2)))))"))
(let* ((scm "(lambda (g y) (arith-source-wrap (g y)))")
       (f (parameterize ((generate-inspector-information #t)
                         (generate-procedure-source-information #f))
            (compile (annotated-datum-in "arith-source-user" scm))))
       (rp (find (lambda (rp) (equal? (car rp) '(g y))) (source-return-points f "arith-source-user"))))
  (ok (format "seam: an operand from another file than the use keeps its own position (~s)" rp)
      (and rp (eqv? (cdr rp) 33))))

;; Under compile-profile the use counts once, as any call form does: the template
;; pieces carry its position for the inspector but no profile counter of their
;; own, so jolt.profile's :evals for the line is not multiplied by the expansion.
(let* ((scm (emitf "u" "(fn* ([a b] (+ a b)))"))
       (d (annotated-datum-in "arith-source-profile" scm))
       (f (parameterize ((compile-profile 'source)) (compile d))))
  (f 1 2)
  (let* ((counts (filter (lambda (e) (equal? (source-file-descriptor-path (source-object-sfd (car e)))
                                             "arith-source-profile"))
                         (profile-dump)))
         (spans (map (lambda (e) (cons (source-object-bfp (car e)) (source-object-efp (car e)))) counts))
         (dup (let loop ((ss spans))
                (cond ((null? ss) #f) ((member (car ss) (cdr ss)) (car ss)) (else (loop (cdr ss)))))))
    (ok (format "profile: one counter per source span (~s has more)" dup) (not dup))))

(printf "~a/~a passed  (~a ops x kinds x arities from op-registry)\n"
        (- total fails) total (pvec-count cases))
(when (> fails 0) (exit 1))

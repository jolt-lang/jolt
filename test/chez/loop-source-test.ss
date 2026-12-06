;; A loop's interrupt check carries the loop's source position
;; (host/chez/chez-patches/0014-trap-check-source.patch, jolt-1q1xz). Run:
;;   chez --script test/chez/loop-source-test.ss
;;
;; Chez polls for interrupts at a check it places in every loop, and a timer
;; interrupt (the sampler's tick) is delivered there. A loop whose body makes no
;; out-of-line call is only ever stopped at that check, and stock Chez builds
;; the check's event call with no source, so every sample of such a loop read at
;; its fn's def line. The patch gives the check the position of the loop's own
;; jump back to its head, the call the check guards, as the JVM charges a
;; safepoint poll to its back edge.
;;
;; What this pins:
;;   a. the compiled loop has a return point with no sexpr (Chez's own) whose
;;      source is the loop's self-call, for a check placed on a branch (one arm
;;      loops, the shape every jolt loop has) and at the loop's head (every arm
;;      loops);
;;   b. a timer interrupt delivered in the loop stops a frame whose source is
;;      that self-call, for a Scheme loop and for jolt's emitted spin loop.
;;
;; Every row needs the patched kernel, which test/chez/trap-source-probe.ss
;; asks after; a kernel without 0014 reports and passes, unless
;; JOLT_REQUIRE_LOCKFREE_CHEZ=1 says it must carry the patches (CI).

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

(define required? (equal? (getenv "JOLT_REQUIRE_LOCKFREE_CHEZ") "1"))
(load "test/chez/trap-source-probe.ss")
(define patched? (trap-check-has-source?))

(define (emitf ns str)
  (let-values (((f j) (rdr-read-form str 0 (string-length str))))
    (let ((ctx (make-analyze-ctx ns)))
      (jolt-ce-emit (jolt-ce-run-passes (jolt-ce-analyze ctx f) ctx)))))

(define sfd-name "loop-source")
(define (annotated-datum scm)
  (let ((sfd (make-source-file-descriptor sfd-name (open-bytevector-input-port (string->utf8 scm)))))
    (call-with-values
     (lambda () (get-datum/annotations (open-string-input-port scm) sfd 0))
     (lambda (a p) a))))
(define (compile-annotated scm)
  (parameterize ((generate-inspector-information #t)
                 (generate-procedure-source-information #f))
    (compile (annotated-datum scm))))

(define (record-field rec name)
  (let loop ((rtd (record-rtd rec)))
    (and rtd
         (let find ((ns (vector->list (record-type-field-names rtd))) (i 0))
           (cond ((null? ns) (loop (record-type-parent rtd)))
                 ((eq? (car ns) name) ((record-accessor rtd i) rec))
                 (else (find (cdr ns) (+ i 1))))))))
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
;; the bfps of the return points Chez made itself (no sexpr) that have a source
(define (own-return-point-bfps v)
  (apply append
         (map (lambda (c)
                (let* ((info (#%$code-info c))
                       (rpis (and info (record-field info 'rpis))))
                  (if (vector? rpis)
                      (filter values
                              (map (lambda (r)
                                     (let ((so (record-field r 'src)))
                                       (and (not (record-field r 'sexpr)) so
                                            (source-object-bfp so))))
                                   (vector->list rpis)))
                      '())))
              (code-objects v))))

;; Whether the text at BFP is a call to a loop: the self-call a check guards.
(define (self-call-at? scm bfp loop-prefix)
  (let ((m (string-length loop-prefix)))
    (and (fixnum? bfp) (<= (+ bfp 1 m) (string-length scm))
         (string=? (substring scm bfp (+ bfp 1 m)) (string-append "(" loop-prefix)))))

;; The source of the frame each timer interrupt stopped while THUNK ran: the
;; frame below the handler's own, as the sampler walks it.
(define (sample-sources thunk)
  (let ((hits '()) (old (timer-interrupt-handler)))
    (define (frame-bfp k)
      (let ((o ((inspect/object k) 'link)))
        (and (eq? (o 'type) 'continuation)
             (call-with-values (lambda () (o 'source-object))
               (case-lambda
                 ((so) (and so (equal? (source-file-descriptor-path (source-object-sfd so)) sfd-name)
                            (source-object-bfp so)))
                 (_ #f))))))
    (timer-interrupt-handler
     (lambda () (call/cc (lambda (k) (set! hits (cons (frame-bfp k) hits)))) (set-timer 997)))
    (set-timer 997)
    (thunk)
    (set-timer 0)
    (timer-interrupt-handler old)
    hits))

(define (check-loop label scm loop-prefix run)
  (let ((f (compile-annotated scm)))
    (ok (format "a. ~a: the interrupt check's return point is the loop's self-call" label)
        (exists (lambda (bfp) (self-call-at? scm bfp loop-prefix)) (own-return-point-bfps f)))
    (when run
      (let* ((hits (sample-sources (lambda () (run f))))
             (good (length (filter (lambda (b) (self-call-at? scm b loop-prefix)) hits))))
        (ok (format "b. ~a: interrupts stop at the self-call (~a of ~a samples)" label good (length hits))
            (and (> (length hits) 20) (>= (* 10 good) (* 9 (length hits)))))))))

(define branch-loop
  "(lambda (n) (let loop ((i 0) (acc 0)) (if (fx< i n) (loop (fx+ i 1) (fx+ acc (fxand i 7))) acc)))")
(define head-loop
  "(lambda (n) (let loop ((i 0)) (if (fx< i n) (loop (fx+ i 1)) (loop (fx- i n)))))")
(define spin-scm
  (emitf "u" "(fn* ([n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (+ acc (bit-and i 7))) acc))))"))

(define (self-call-bfps scm)
  (let loop ((bs (own-return-point-bfps (compile-annotated scm))) (acc '()))
    (cond ((null? bs) (reverse acc))
          ((and (fixnum? (car bs)) (char=? (string-ref scm (car bs)) #\()
                (not (memv (car bs) acc)))
           (loop (cdr bs) (cons (car bs) acc)))
          (else (loop (cdr bs) acc)))))
;; A loop inside another: each loop's check reads at its own jump back, not
;; at the inner loop's, which the outer loop's arm walks first.
(define nested-loop
  "(lambda (n m) (let outer ((i 0) (acc 0)) (if (fx< i n) (outer (fx+ i 1) (let inner ((j 0) (a acc)) (if (fx< j m) (inner (fx+ j 1) (fx+ a 1)) a))) acc)))")
(define nested-spin-scm
  (emitf "u" "(fn* ([n m] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (loop [j 0 a acc] (if (< j m) (recur (inc j) (+ a 1)) a))) acc))))"))

(if (or patched? required?)
    (begin
      (let ((bfps (self-call-bfps nested-loop)))
        (ok (format "a. nested loops: the outer check is the outer self-call (~s)" bfps)
            (exists (lambda (b) (self-call-at? nested-loop b "outer")) bfps))
        (ok (format "a. nested loops: the inner check is the inner self-call (~s)" bfps)
            (exists (lambda (b) (self-call-at? nested-loop b "inner")) bfps)))
      (let ((bfps (self-call-bfps nested-spin-scm)))
        (ok (format "a. jolt's nested loops: each check reads at its own loop (~s)" bfps)
            (= 2 (length (filter (lambda (b) (self-call-at? nested-spin-scm b "loop")) bfps)))))
      (check-loop "a loop on one branch" branch-loop "loop" (lambda (f) (f 30000000)))
      (check-loop "a loop on every branch" head-loop "loop" #f)
      (check-loop "jolt's spin loop" spin-scm "loop" (lambda (f) (f 30000000))))
    (printf "SKIP: the rows need the patched Chez (chez-patches/0014); this one lacks it\n"))

(printf "~a/~a passed~a\n" (- total fails) total
        (if (or patched? required?) "" " (kernel without 0014: every row skipped)"))
(when (> fails 0) (exit 1))

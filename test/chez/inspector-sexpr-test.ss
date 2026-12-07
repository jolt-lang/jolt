;; Inspector information without the s-expressions
;; (host/chez/chez-patches/0015-inspector-info-without-sexprs.patch). Run:
;;   chez --script test/chez/inspector-sexpr-test.ss
;;
;; Stock Chez fills every code object's inspector information with an
;; s-expression printed from the expanded code: the whole lambda for the code
;; object and the call for each return point. jolt reads only the source
;; positions (a frame's line, the sampler's), and the s-expressions were two
;; thirds of a compiled namespace's live heap and half of its .so. With the
;; patch, asking for procedure source information alongside inspector
;; information keeps the positions and drops the s-expressions; jolt's launcher
;; asks for both (build-jolt.ss).
;;
;; What this pins:
;;   a. inspector + procedure source: no code object or return point carries an
;;      s-expression, and the code object and its return points keep their
;;      source positions;
;;   b. inspector alone: the s-expressions are still there, as stock Chez has
;;      them, so loop-source-test's "a return point Chez made itself has no
;;      sexpr" still tells its return points apart;
;;   c. a frame stopped in code compiled under (a) still reads its position.
;;
;; Rows a and c need the patched kernel; a kernel without 0015 reports and
;; passes, unless JOLT_REQUIRE_LOCKFREE_CHEZ=1 says it must carry the patches
;; (CI).

(import (chezscheme))

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

(define required? (equal? (getenv "JOLT_REQUIRE_LOCKFREE_CHEZ") "1"))

(define (record-field rec name)
  (let loop ((rtd (record-rtd rec)))
    (and rtd
         (let find ((ns (vector->list (record-type-field-names rtd))) (i 0))
           (cond ((null? ns) (loop (record-type-parent rtd)))
                 ((eq? (car ns) name) ((record-accessor rtd i) rec))
                 (else (find (cdr ns) (+ i 1))))))))

(define sfd-name "inspector-sexpr")
(define scm
  "(lambda (f xs) (let loop ((xs xs) (acc '())) (if (null? xs) acc (loop (cdr xs) (cons (f (car xs)) acc)))))")
(define (compile-with proc-source?)
  (let* ((sfd (make-source-file-descriptor sfd-name (open-bytevector-input-port (string->utf8 scm))))
         (d (call-with-values
             (lambda () (get-datum/annotations (open-string-input-port scm) sfd 0))
             (lambda (a p) a))))
    (parameterize ((generate-inspector-information #t)
                   (generate-procedure-source-information proc-source?))
      (compile d))))
(define (info-of f) (#%$code-info (#%$closure-code f)))
(define (rpis-of f)
  (let ((rpis (record-field (info-of f) 'rpis)))
    (if (vector? rpis) (vector->list rpis) '())))

(define lean (compile-with #t))
(define full (compile-with #f))
(define patched? (not (record-field (info-of lean) 'sexpr)))

(cond
  ((not patched?)
   (printf "inspector-sexpr: this Chez does not carry chez-patches/0015~a\n"
           (if required? "" "; skipping the rows that need it"))
   (ok "the kernel carries chez-patches/0015" (not required?)))
  (else
   (ok "a. the code object has no s-expression" (not (record-field (info-of lean) 'sexpr)))
   (ok "a. the code object keeps its source" (source-object? (record-field (info-of lean) 'src)))
   (ok "a. there are return points" (pair? (rpis-of lean)))
   (ok "a. no return point has an s-expression"
       (for-all (lambda (r) (not (record-field r 'sexpr))) (rpis-of lean)))
   (ok "a. the return points keep their sources"
       (exists (lambda (r) (source-object? (record-field r 'src))) (rpis-of lean)))
   ;; c. an error in the fn the loop calls: the loop's frame, stopped at the
   ;; call (f (car xs)), reads at a position in this source.
   (let ((pos (call/cc
               (lambda (k)
                 (with-exception-handler
                  (lambda (e)
                    (k (let loop ((o (inspect/object (condition-continuation e))) (n 0))
                         (and o (< n 20) (eq? (o 'type) 'continuation)
                              (or (call-with-values (lambda () (o 'source-object))
                                    (case-lambda
                                      ((so) (and so (equal? (source-file-descriptor-path
                                                             (source-object-sfd so))
                                                            sfd-name)
                                                 (source-object-bfp so)))
                                      (_ #f)))
                                  (loop (o 'link) (+ n 1)))))))
                  (lambda () (lean (lambda (x) (vector-ref x 0)) (list (vector 1) 'not-a-vector))))))))
     (ok "c. a frame in the loop reads its position" (fixnum? pos)))))

(ok "b. inspector information alone keeps the code object's s-expression"
    (pair? (record-field (info-of full) 'sexpr)))
(ok "b. inspector information alone keeps the return points' s-expressions"
    (exists (lambda (r) (record-field r 'sexpr)) (rpis-of full)))

(printf "inspector-sexpr: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))

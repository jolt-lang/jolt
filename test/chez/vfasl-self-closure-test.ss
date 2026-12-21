;; vfasl-self-closure-test.ss — a procedure that refers to itself is eq? to
;; itself in a vfasl image (host/chez/chez-patches/0018-vfasl-self-closure.patch).
;;
;; A procedure with no free variables is a constant of the code that names it, its
;; own code included. Stock Chez 10.4.1's vfasl writer copied the code before it
;; recorded the closure, met the closure again in the code's relocations, and
;; copied it twice: the variable held one and the procedure's references to itself
;; the other. In a built binary (def g (fn self [x] (if x self 1))) gave
;; (identical? g (g true)) false, and a map keyed by g missed. Plain
;; compile-file/load was always right.
;;
;; The vfasl row needs the patched Chez. On a stock one it reports and passes,
;; unless JOLT_REQUIRE_LOCKFREE_CHEZ=1 says the kernel must carry jolt's patches.
;;
;;   chez --script test/chez/vfasl-self-closure-test.ss
(import (chezscheme))

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (if pred (printf "PASS: ~a\n" name)
      (begin (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name))))

(define tmp "target/vfasl-self-closure-gate")
(unless (file-exists? "target") (mkdir "target"))
(unless (file-exists? tmp) (mkdir tmp))
(define src (string-append tmp "/probe.ss"))
(define so (string-append tmp "/probe.so"))
(define vso (string-append tmp "/probe.vso"))
(for-each (lambda (f) (when (file-exists? f) (delete-file f))) (list src so vso))

;; one procedure, and two that refer to each other
(with-output-to-file src
  (lambda ()
    (write '(define vsc-self (letrec ((f (lambda (x) (if x f 1)))) f)))
    (write '(define vsc-pair
              (letrec ((a (lambda (x) (if x a b))) (b (lambda (x) (if x b a)))) (cons a b))))))
(parameterize ((current-output-port (open-output-string)))
  (compile-file src so))
(vfasl-convert-file so vso #f)

(define (same?)
  (let ((f (top-level-value 'vsc-self)) (p (top-level-value 'vsc-pair)))
    (and (eq? f (f #t)) (eqv? 1 (f #f))
         (eq? (car p) ((car p) #t)) (eq? (cdr p) ((car p) #f))
         (eq? (cdr p) ((cdr p) #t)) (eq? (car p) ((cdr p) #f)))))

(load so)
(ok "plain fasl: a procedure is eq? to its own reference to itself" (same?))
(load vso)
(let ((r (same?)))
  (if (or (foreign-entry? "(cs)lockfree_activation")
          (equal? (getenv "JOLT_REQUIRE_LOCKFREE_CHEZ") "1"))
      (ok "vfasl: a procedure is eq? to its own reference to itself" r)
      (printf "vfasl-self-closure: stock Chez (~a), not checked\n" (if r "right" "wrong"))))

(printf "vfasl-self-closure: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))

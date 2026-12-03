;; fx-digits.ss on 30-bit fixnums (#2068). Run from repo root:
;;   chez --script test/chez/fx-digits-width-test.ss
;;
;; The multiply-shift divides need 61-bit fixnums; on a 32-bit target (tpb32b)
;; the products wrap, and the garbage quotient indexed an unsafe string-set!.
;; A 64-bit host cannot run a 30-bit build, so this file binds fixnum-width and
;; most-positive-fixnum to the 30-bit values as macros BEFORE loading
;; fx-digits.ss, which is what cp0's folding of the real primitives gives a
;; tpb32b compile. It checks that every divide then expands to fxquotient alone,
;; that the powers-of-ten table holds fixnums of that width only, and that the
;; digits are right across the 30-bit range. The host's own expansion is checked
;; too: there the multiply-shift is the only arm.
(import (chezscheme))
(load "host/chez/scheme-adapter-runtime.ss")

(define total 0)
(define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

(define (expansion env form)
  (parameterize ((interaction-environment env)) (expand/optimize form)))
(define (mentions? form x)
  (cond ((pair? form) (or (mentions? (car form) x) (mentions? (cdr form) x)))
        ((vector? form) (mentions? (vector->list form) x))
        (else (equal? form x))))

;; --- the host build: multiply-shift, nothing else ---------------------------
(define host-env (copy-environment (interaction-environment)))
(parameterize ((interaction-environment host-env))
  (load "host/chez/fx-digits.ss"))
(let ((q100 (expansion host-env '(lambda (m) (fx-quot100 m))))
      (q10 (expansion host-env '(lambda (m) (fx-quot10 m)))))
  (ok "64-bit fx-quot100 multiplies" (mentions? q100 42949673))
  (ok "64-bit fx-quot10 multiplies" (mentions? q10 429496730))
  (ok "64-bit width test folded away" (not (or (mentions? q100 'fixnum-width) (mentions? q10 'fixnum-width)))))

;; --- a 30-bit build ----------------------------------------------------------
(define narrow-env (copy-environment (interaction-environment)))
(eval '(define-syntax fixnum-width (syntax-rules () ((_) 30))) narrow-env)
(eval '(define-syntax most-positive-fixnum (syntax-rules () ((_) 536870911))) narrow-env)
(parameterize ((interaction-environment narrow-env))
  (load "host/chez/fx-digits.ss"))
(let ((q100 (expansion narrow-env '(lambda (m) (fx-quot100 m))))
      (q10 (expansion narrow-env '(lambda (m) (fx-quot10 m)))))
  (ok "30-bit fx-quot100 has no multiply" (not (mentions? q100 42949673)))
  (ok "30-bit fx-quot10 has no multiply" (not (mentions? q10 429496730))))
(let ((pow10 (eval 'fx-pow10 narrow-env)))
  (ok "30-bit pow10 table is 10^0..10^8" (equal? pow10 '#(1 10 100 1000 10000 100000 1000000 10000000 100000000))))
(define narrow-digits
  (eval '(lambda (m)
           (let* ((len (fx-decimal-length m)) (s (make-string len #\0)))
             (fx-fill-digits! s m len)
             s))
        narrow-env))
(define (check-digits m)
  (let ((got (narrow-digits m)))
    (unless (string=? got (number->string m))
      (ok (format "30-bit digits of ~a (got ~s)" m got) #f))))
(do ((k 0 (fx+ k 1))) ((fx= k 10))
  (let ((p (expt 10 k)))
    (when (<= p 536870911) (check-digits p))
    (when (<= (- p 1) 536870911) (when (> p 1) (check-digits (- p 1))))
    (when (<= (+ p 1) 536870911) (check-digits (+ p 1)))))
(for-each check-digits '(1 9 13 99 100 832040 9999999 10000000 123456789 536870911))
(do ((i 0 (fx+ i 1))) ((fx= i 20000))
  (check-digits (random 536870912)))
(set! total (+ total 1))

(printf "fx-digits width: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))

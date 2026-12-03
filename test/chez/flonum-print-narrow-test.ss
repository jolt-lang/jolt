;; number-print.ss on 30-bit fixnums (tpb32b, tpb32l). Run from repo root:
;;   chez --script test/chez/flonum-print-narrow-test.ss
;;
;; A 64-bit host cannot run a 30-bit build, so this loads the printer twice.
;; The wide copy is the one flonumprint pins to Double.toString. The narrow copy
;; is expanded with JOLT_NARROW_HASH=1, which selects number-print.ss's /g arm as
;; a cross build to a 32-bit target does, and with every fixnum operator it can
;; reach -- fx*, the unsafe sa-ufx* family, flonum->fixnum -- replaced by one
;; that raises when an operand or result leaves the 30-bit fixnum range. On the
;; target those operations wrap or fault; here they fail loudly. The narrow
;; printer must then agree with the wide one, digit for digit.
(import (chezscheme))
(load "host/chez/scheme-adapter-runtime.ss")
(load "host/chez/hasheq.ss")
(load "host/chez/fx-digits.ss")
(load "host/chez/number-print.ss")
(define wide-string jolt-flonum->string)
(define wide-digits jolt-flonum-digits)

(define narrow-env (copy-environment (interaction-environment)))
(putenv "JOLT_NARROW_HASH" "1")
(parameterize ((interaction-environment narrow-env))
  (load "host/chez/hasheq.ss"))
(define (n30 x)
  (if (and (#3%fixnum? x) (<= -536870912 x 536870911))
      x
      (error 'narrow "not a 30-bit fixnum" x)))
(eval `(define n30 ',n30) narrow-env)
(for-each
  (lambda (pr)
    (eval `(define-syntax ,(car pr) (syntax-rules () ((_ a ...) (n30 (,(cadr pr) (n30 a) ...)))))
          narrow-env))
  '((fx+ +) (fx- -) (fx* *) (fxquotient quotient) (fxremainder remainder)
    (fxand bitwise-and) (fxior bitwise-ior) (fxxor bitwise-xor)
    (fxsll bitwise-arithmetic-shift-left) (fxsra bitwise-arithmetic-shift-right)
    (sa-ufx+ +) (sa-ufx- -) (sa-ufx* *) (sa-ufxand bitwise-and) (sa-ufxior bitwise-ior)
    (sa-ufxxor bitwise-xor) (sa-ufxsll bitwise-arithmetic-shift-left)
    (sa-ufxsra bitwise-arithmetic-shift-right) (flonum->fixnum exact)))
(for-each
  (lambda (pr)
    (eval `(define-syntax ,(car pr) (syntax-rules () ((_ a ...) (,(cadr pr) (n30 a) ...))))
          narrow-env))
  '((fx= =) (fx< <) (fx> >) (fx<= <=) (fx>= >=) (fx=? =) (fx<? <) (fx>? >) (fx<=? <=) (fx>=? >=)
    (sa-ufx=? =) (sa-ufx<? <) (sa-ufx>=? >=)))
(eval '(define-syntax fixnum-width (syntax-rules () ((_) 30))) narrow-env)
(eval '(define-syntax most-positive-fixnum (syntax-rules () ((_) 536870911))) narrow-env)
(parameterize ((interaction-environment narrow-env))
  (load "host/chez/fx-digits.ss")
  (load "host/chez/number-print.ss"))
(define narrow-string (eval 'jolt-flonum->string narrow-env))
(define narrow-digits (eval 'jolt-flonum-digits narrow-env))

(define total 0)
(define fails 0)
(define (agree x0)
  (let ((x (inexact x0)))
    (set! total (+ total 1))
    (let ((a (wide-string x))
          (b (guard (e (#t (format "raised: ~a ~s" (condition-message e)
                                   (if (irritants-condition? e) (condition-irritants e) '()))))
               (narrow-string x)))
          (c (guard (e (#t #f)) (narrow-digits x))))
      (unless (and (string=? a b) (equal? (wide-digits x) c))
        (set! fails (+ fails 1))
        (when (< fails 20) (printf "FAIL: ~s wide=~a narrow=~a\n" x a b))))))

(define (random-double)
  (let ((bv (make-bytevector 8)))
    (bytevector-u32-native-set! bv 0 (random (expt 2 32)))
    (bytevector-u32-native-set! bv 4 (random (expt 2 32)))
    (let ((x (bytevector-ieee-double-native-ref bv 0)))
      (if (and (fl= x x) (not (fl= (flabs x) +inf.0))) x (random-double)))))

(for-each agree
  '(1.1 0.1 1200.0 -2.5 0.001 9.99e-4 1e7 12345678.0 832040.0 3.141592653589793
    123456789012345.0 1e15 1234567890123456.0 1.5e-22 1e-23 0.30000000000000004 1e23
    0.0 -0.0 5e-324 1e-323 2.2250738585072014e-308 1.7976931348623157e308
    9007199254740993.0 -650605845684.15625))
(random-seed 20261203)
(do ((i 0 (+ i 1))) ((= i 20000))
  (agree (random-double))
  (let ((m (random (expt 10 (+ 1 (random 17))))) (j (random 25)))
    (agree (/ m (expt 10 j)))
    (agree (- (* m (expt 10 (random 8))))))
  (agree (* 0.1 i)) (agree (/ i 3.0)))
(do ((i 1 (+ i 1))) ((= i 1000))
  (agree (* i 4.9e-324))
  (agree (expt 2.0 (- i 1100))))

(printf "flonum-print narrow: ~a/~a agree\n" (- total fails) total)
(exit (if (= fails 0) 0 1))

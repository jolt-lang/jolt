;; java.math.MathContext and the RoundingMode constants it carries — shared by
;; both hosts. It is the value clojure.core/*math-context* holds, so it has to
;; construct wherever with-precision expands, which is every target: Gambit has
;; no BigDecimal for it to round, but (with-precision 5 ...) still binds one.
;; The rounding itself is java/bigdec.ss's (Chez), which reads a context through
;; the jbd-mc accessors here, and which also declares RoundingMode as an enum
;; (java/enums.ss); a target without enums registers the constants as plain
;; statics (gambit/host-vars.ss).
;;
;; A MathContext is a jhost "math-context" whose state is
;; #(precision RoundingMode-constant mode-name). Immutable: a precision of at
;; least 0 and a RoundingMode constant.

;; A RoundingMode constant carries its NAME, the string the rounding rules
;; (bigdec.ss jbd-round-inc?) dispatch on.
(define jbd-rounding-mode-names
  '("UP" "DOWN" "CEILING" "FLOOR" "HALF_UP" "HALF_DOWN" "HALF_EVEN" "UNNECESSARY"))
(define (jbd-rounding-mode-constant? x) (and (jhost? x) (string=? (jhost-tag x) "rounding-mode")))
(define jbd-rounding-mode-constants
  (map (lambda (n) (cons n (make-jhost "rounding-mode" n))) jbd-rounding-mode-names))

(define-jhost-tag-pred (jbd-mc? t) (string=? t "math-context"))
(define (jbd-mc-precision mc) (vector-ref (jhost-state mc) 0))
(define (jbd-mc-rounding mc) (vector-ref (jhost-state mc) 1))
(define (jbd-mc-mode mc) (vector-ref (jhost-state mc) 2))
(define (jbd-rounding-mode-const name) (cdr (assoc name jbd-rounding-mode-constants)))
(define (jbd-make-mc prec rm) (make-jhost "math-context" (vector prec rm (jhost-state rm))))
(define (jbd-mc->string mc)
  (string-append "precision=" (number->string (jbd-mc-precision mc))
                 " roundingMode=" (jbd-mc-mode mc)))
;; MathContext.hashCode: precision + 59 * roundingMode.hashCode(), the enum
;; constant's identity hash being what Enum.hashCode answers here too
(define (jbd-mc-hash mc)
  (i32 (+ (jbd-mc-precision mc) (* 59 (jolt-identity-hasheq (jbd-mc-rounding mc))))))
(define (jbd-mc=? a b)
  (and (jbd-mc? a) (jbd-mc? b)
       (= (jbd-mc-precision a) (jbd-mc-precision b))
       (eq? (jbd-mc-rounding a) (jbd-mc-rounding b))))
;; An int parameter: a long past int's range is RT.intCast's overflow, and a
;; non-integer fits no constructor at all.
(define (jbd-mc-int-arg n)
  (cond ((not (and (number? n) (exact? n) (integer? n)))
         (throw-jvm 'IllegalArgumentException "No matching ctor found for class java.math.MathContext"))
        ((<= -2147483648 n 2147483647) n)
        (else (throw-jvm 'ArithmeticException "integer overflow"))))
(define (jbd-mc-digits p)
  (if (< p 0) (throw-jvm 'IllegalArgumentException "Digits < 0") p))
;; Integer.parseInt: an optional sign, then decimal digits, within int's range;
;; #f for anything else
(define (jbd-parse-java-int str)
  (let* ((n (string-length str))
         (sign (and (> n 0) (memv (string-ref str 0) '(#\+ #\-)) (string-ref str 0)))
         (body (if sign (substring str 1 n) str)))
    (and (> (string-length body) 0)
         (let loop ((cs (string->list body)))
           (or (null? cs) (and (char>=? (car cs) #\0) (char<=? (car cs) #\9) (loop (cdr cs)))))
         (let ((v (* (if (eqv? sign #\-) -1 1) (string->number body))))
           (and (<= -2147483648 v 2147483647) v)))))
;; MathContext(String): exactly the form toString prints. Every malformed
;; string is the one "bad string format"; a well-formed negative precision is
;; still "Digits < 0".
(define (jbd-mc-parse s)
  (define (bad) (throw-jvm 'IllegalArgumentException "bad string format"))
  (let ((n (string-length s)))
    (unless (and (>= n 10) (string=? (substring s 0 10) "precision=")) (bad))
    (let* ((fence (let loop ((i 10))
                    (cond ((= i n) (bad))
                          ((char=? (string-ref s i) #\space) i)
                          (else (loop (+ i 1))))))
           (p (or (jbd-parse-java-int (substring s 10 fence)) (bad)))
           (off (+ fence 1)))
      (unless (and (<= (+ off 13) n) (string=? (substring s off (+ off 13)) "roundingMode="))
        (bad))
      (let ((name (substring s (+ off 13) n)))
        (unless (member name jbd-rounding-mode-names) (bad))
        (jbd-make-mc (jbd-mc-digits p) (jbd-rounding-mode-const name))))))
(define (jbd-mc-ctor . args)
  (cond
    ((and (pair? args) (null? (cdr args)))
     (let ((x (car args)))
       (cond ((string? x) (jbd-mc-parse x))
             ((jolt-nil? x) (throw-jvm 'NullPointerException "null String"))
             (else (jbd-make-mc (jbd-mc-digits (jbd-mc-int-arg x))
                                (jbd-rounding-mode-const "HALF_UP"))))))
    ((and (pair? args) (pair? (cdr args)) (null? (cddr args)))
     (let ((p (jbd-mc-digits (jbd-mc-int-arg (car args)))) (rm (cadr args)))
       (cond ((jolt-nil? rm) (throw-jvm 'NullPointerException "null RoundingMode"))
             ((jbd-rounding-mode-constant? rm) (jbd-make-mc p rm))
             (else (jolt-checkcast-fail rm "java.math.RoundingMode")))))
    (else (throw-jvm 'IllegalArgumentException "No matching ctor found for class java.math.MathContext"))))
(define jbd-mc-unlimited (jbd-make-mc 0 (jbd-rounding-mode-const "HALF_UP")))
(define jbd-mc-statics
  (list (cons "UNLIMITED" jbd-mc-unlimited)
        (cons "DECIMAL32" (jbd-make-mc 7 (jbd-rounding-mode-const "HALF_EVEN")))
        (cons "DECIMAL64" (jbd-make-mc 16 (jbd-rounding-mode-const "HALF_EVEN")))
        (cons "DECIMAL128" (jbd-make-mc 34 (jbd-rounding-mode-const "HALF_EVEN")))))
;; the simple name too, which an (import '[java.math MathContext]) call site uses
(for-each
  (lambda (n)
    (register-class-ctor! n jbd-mc-ctor)
    (register-class-statics! n jbd-mc-statics))
  '("MathContext" "java.math.MathContext"))
(register-host-methods! "math-context"
  (list (cons "getPrecision" jbd-mc-precision)
        (cons "getRoundingMode" jbd-mc-rounding)
        (cons "equals" jbd-mc=?)
        (cons "hashCode" jbd-mc-hash)
        (cons "toString" jbd-mc->string)))
(register-str-render! jbd-mc? jbd-mc->string)
;; = and hash are MathContext.equals / hashCode: it is a value on the JVM
(register-eq-arm-last! (lambda (a b) (or (jbd-mc? a) (jbd-mc? b))) jbd-mc=?)
(register-hash-arm-last! jbd-mc? jbd-mc-hash)

;; BigDecimal. A jbigdec is {unscaled, scale} over Chez arbitrary-precision exact
;; integers; its value is unscaled * 10^-scale (1.5M = {15,1}, 1.00M = {100,2},
;; 3M = {3,0}). M-suffix literals read to a :bigdec form that the back end lowers
;; to jolt-bigdec-from-string; bigdec coerces a number/string. Equality is by
;; value (1.0M = 1.00M), str drops the M, pr keeps it, class is
;; java.math.BigDecimal.
;;
;; Arithmetic follows java.math.BigDecimal's scale rules: add/sub align to the
;; larger scale; multiply adds scales; divide gives the exact quotient at the
;; preferred scale (the dividend's less the divisor's) or throws
;; ArithmeticException on a non-terminating expansion (a bound *math-context*
;; rounds instead). Clojure contagion: a bigdec mixed with an
;; integer or ratio stays a bigdec; a flonum operand wins (the result is a
;; double). jbd-add/-sub/-mul/-div, jbd-min/-max, the jbd-lt?/…/zero? helpers,
;; and jbd-quot/-rem are the shared engine. Two paths reach it, both leaving the
;; inlined fast path untouched:
;;   - the seq.ss binary dispatch: every generic op (any position — (+ (bigdec x)
;;     1), (reduce + bigs), (quot 10.0 3M)) whose operand is outside Chez's tower
;;     falls to the jolt-*-slow hooks extended below.
;;   - static call position ((+ 1.5M 2.5M), (< a b), (zero? b)): jolt.passes.numeric
;;     tags the invoke :num-kind :bigdec when every operand is statically a bigdec
;;     (M literal or a let-bound copy, integer literals allowed), and the back end
;;     lowers it directly to the jbd op.

(define-record-type jbigdec (fields unscaled scale) (nongenerative chez-jbigdec-v1))


;; "1.50" -> {150,2}; "3" -> {3,0}; "-0.0" -> {0,1}; ".5" -> {5,1};
;; "1.0E300" -> {10,-299}; "1.5E-7" -> {15,8}. This is BigDecimal(char[], int,
;; int)'s parser, step for step, because which NumberFormatException a bad input
;; gets is decided by the order it reads in: a sign, then digits (any Unicode
;; Nd digit) with at most one '.', then an optional e/E exponent of at most ten
;; significant digits. Running off the end of the input is the JVM's
;; ArrayIndexOutOfBoundsException, which it wraps as the cause of a
;; NumberFormatException with no message ("" and "1e" do; "x" does not).
;; This host has BigDecimal values, so a macro's 1M argument is one
;; (host-contract.ss hc-literal-form->value). Gambit answers #f.
(define jolt-host-bigdec? #t)
(define (jolt-bigdec-from-string s) (jbd-parse-chars s 0 (string-length s)))
(define jbd-nfe-bad-char-tail
  " is neither a decimal digit number, decimal point, nor \"e\" notation exponential mark.")
(define (jbd-parse-chars s off len)
  (define total (string-length s))
  (define (nfe msg) (throw-jvm 'NumberFormatException msg))
  (define (at i)
    (if (and (>= i 0) (< i total))
        (string-ref s i)
        (jolt-throw
         (jolt-host-throwable "java.lang.NumberFormatException" jolt-nil
           (jolt-host-throwable "java.lang.ArrayIndexOutOfBoundsException"
             (string-append "Index " (number->string i) " out of bounds for length "
                            (number->string total)))))))
  ;; an ASCII digit, or another Unicode Nd digit's value (Character.digit)
  (define (digit c)
    (let ((cp (char->integer c)))
      (if (and (fx>=? cp 48) (fx<=? cp 57)) (fx- cp 48) (char-nd-value cp))))
  ;; parseExp: OFF is at the e, LEN counts from it
  (define (parse-exp off len)
    (let* ((off (+ off 1)) (c (at off)) (len (- len 1))
           (neg (char=? c #\-))
           (signed (or neg (char=? c #\+)))
           (off (if signed (+ off 1) off))
           (c (if signed (at off) c))
           (len (if signed (- len 1) len)))
      (when (<= len 0) (nfe "No exponent digits."))
      (let skip ((off off) (c c) (len len))
        (if (and (> len 10) (eqv? (digit c) 0))
            (let ((off (+ off 1))) (skip off (at off) (- len 1)))
            (begin
              (when (> len 10) (nfe "Too many nonzero exponent digits."))
              (let loop ((off off) (c c) (len len) (exp 0))
                (let* ((v (or (digit c) (nfe "Not a digit.")))
                       (exp (+ (* exp 10) v)))
                  (if (= len 1)
                      (if neg (- exp) exp)
                      (let ((off (+ off 1))) (loop off (at off) (- len 1) exp))))))))))
  (when (or (< off 0) (< len 0) (> (+ off len) total))
    (nfe "Bad offset or len arguments for char[] input."))
  (let* ((c0 (at off))
         (neg (char=? c0 #\-))
         (signed (or neg (char=? c0 #\+)))
         (off (if signed (+ off 1) off))
         (len (if signed (- len 1) len))
         ;; past 18 characters the JVM takes its non-compact loop, which words
         ;; a stray character differently
         (compact (<= len 18)))
    ;; P is the last K digits, folded into U 17 at a time: into a long U one at a
    ;; time copies it for each
    (let loop ((off off) (len len) (dot #f) (any #f) (u 0) (p 0) (k 0) (scl 0))
      (define (finish scl)
        (unless any (nfe "No digits found."))
        (unless (<= -2147483648 scl 2147483647) (nfe "Exponent overflow."))
        (let ((u (if (eqv? u 0) p (+ (* u (expt 10 k)) p)))) (make-jbigdec (if neg (- u) u) scl)))
      (if (<= len 0)
          (finish scl)
          (let* ((c (at off)) (d (digit c)))
            (cond
              (d (let ((p (fx+ (fx* p 10) d)) (off (fx+ off 1)) (len (fx- len 1)) (scl (if dot (fx+ scl 1) scl)))
                   (if (fx=? k 16)
                       (loop off len dot #t (+ (* u 100000000000000000) p) 0 0 scl)
                       (loop off len dot #t u p (fx+ k 1) scl))))
              ((char=? c #\.)
               (when dot (nfe "Character array contains more than one decimal point."))
               (loop (+ off 1) (- len 1) #t any u p k scl))
              ((or (char=? c #\e) (char=? c #\E)) (finish (- scl (parse-exp off len))))
              (compact (nfe (string-append "Character " (string c) jbd-nfe-bad-char-tail)))
              (else (nfe "Character array is missing \"e\" notation exponential mark."))))))))

;; bigdec coercion: a bigdec is itself; an exact integer keeps scale 0; a ratio
;; expands to its exact decimal (throwing ArithmeticException if non-terminating);
;; a string parses as a BigDecimal literal; a flonum routes through its Double.toString
;; text (BigDecimal/valueOf semantics). Inf/NaN/garbage raise NumberFormatException.
(define (jolt-bigdec x)
  (cond
    ((fixnum? x) (make-jbigdec x 0))
    ((jbigdec? x) x)
    ;; BigDecimal.valueOf of the double a Float widens to, as clojure.core/bigdec
    ((jfloat? x) (jolt-bigdec (jfloat-fl x)))
    ((and (number? x) (exact? x) (integer? x)) (make-jbigdec x 0))
    ((and (number? x) (exact? x) (rational? x)) (jbd-rational->bigdec x))
    ((string? x) (jolt-bigdec-from-string x))
    ((and (flonum? x) (or (nan? x) (infinite? x))) (jolt-bigdec-nonfinite-throw x))
    ((number? x) (jolt-bigdec-from-string (jolt-num->string x)))
    ;; a proxy of BigDecimal: the value it was built with
    ((jolt-decimal? x) ((jolt-num-operand x) x jbd-one))
    ;; clojure.core/bigdec takes any other Number (an AtomicLong) as its long
    ((jolt-num-slow? x) (make-jbigdec (jolt-cast-truncate-slow x) 0))
    ;; nil passes every instance? test in clojure.core/bigdec and dies in its
    ;; final Number cast: a NullPointerException
    ((jolt-nil? x)
     (throw-jvm 'NullPointerException (jolt-null-invoke "String.toCharArray()" "val")))
    (else (jbd-no-ctor))))

;; 10^N for an N of 0 or more. expt multiplies it out each time, which is most of what
;; bringing two short values to one scale costs.
(define jbd-powers (list->vector (map (lambda (i) (expt 10 i)) (iota 23))))
(define (jbd-pow10 n) (if (and (fixnum? n) (fx<? n 23)) (vector-ref jbd-powers n) (expt 10 n)))

;; value equality, whatever the scales
(define (jbigdec=? a b) (eqv? 0 (jbd-compare2 a b)))

;; --- a value's size without 10^scale ------------------------------------------
;; 1E-1000000000M is a few characters in a data file and a billion digits as
;; 10^scale, so what only asks how large a value is asks here first. |x| is at
;; least 10^(e-1) and less than 10^e for the exponent e.
(define (jbd-digits n) (string-length (number->string (abs n))))
;; precision: significant digits in the unscaled value; zero has precision 1.
(define (jbd-precision bd)
  (if (= 0 (jbigdec-unscaled bd)) 1 (jbd-digits (jbigdec-unscaled bd))))
(define (jbd-exponent bd) (- (jbd-precision bd) (jbigdec-scale bd)))
(define (jbd-signum bd)
  (let ((u (jbigdec-unscaled bd))) (cond ((< u 0) -1) ((> u 0) 1) (else 0))))
;; A scale, or the distance between two, that is cheaper to multiply out than the
;; digits of a value are to count.
(define-syntax jbd-near? (syntax-rules () ((_ e) (let ((n e)) (and (<= n 400) (>= n -400))))))
(define-syntax jbd-far-apart?
  (syntax-rules () ((_ a b) (not (jbd-near? (- (jbigdec-scale a) (jbigdec-scale b)))))))

;; render the decimal text (no M), matching java.math.BigDecimal.toString: plain
;; decimal when the adjusted exponent (precision-1-scale) is >= -6 and scale >= 0,
;; else scientific d(.ddd)E+/-exp. Zero follows the same rule: "0.00" at scale
;; 2, but "0E+1" at scale -1 and "0E-10" at scale 10.
(define (jbigdec->string bd)
  (let* ((u (jbigdec-unscaled bd)) (sc (jbigdec-scale bd))
         (neg (< u 0)) (digs (number->string (abs u))))
    (define (prefix body) (if neg (string-append "-" body) body))
    (let* ((dlen (string-length digs))
           (adjexp (- (+ dlen -1) sc)))
      (prefix
        (if (or (< sc 0) (< adjexp -6))
            (string-append
              (if (= dlen 1) digs
                  (string-append (substring digs 0 1) "." (substring digs 1 dlen)))
              "E" (if (>= adjexp 0) "+" "-") (number->string (abs adjexp)))
            (cond ((= sc 0) digs)
                  ((<= dlen sc) (string-append "0." (make-string (- sc dlen) #\0) digs))
                  (else (string-append (substring digs 0 (- dlen sc)) "."
                                       (substring digs (- dlen sc) dlen)))))))))

;; The double or the float nearest a value; NEAREST answers it for an exact number.
;; 10^309 and more is an infinity in either, and less than 10^-324 a zero of the
;; value's sign.
(define (jbd->floating bd nearest)
  (let ((u (jbigdec-unscaled bd)) (s (jbigdec-scale bd)))
    (define (expanded) (nearest (/ u (expt 10 s))))
    (cond ((jbd-near? s) (expanded))
          ((eqv? u 0) 0.0)
          (else (let ((e (jbd-exponent bd)))
                  (cond ((> e 309) (if (< u 0) -inf.0 +inf.0))
                        ((< e -323) (if (< u 0) -0.0 0.0))
                        (else (expanded))))))))
;; value as a Chez flonum (for double contagion: a flonum operand wins). A double holds
;; 2^53 and 10^22 and all below them exactly, so one division or multiplication of two
;; such rounds the value as the exact arithmetic would.
(define jbd-flonum-powers (vector-map exact->inexact jbd-powers))
(define (jbigdec->flonum b)
  (let ((u (jbigdec-unscaled b)) (s (jbigdec-scale b)))
    (cond ((not (and (fixnum? u) (<= -9007199254740992 u 9007199254740992) (<= -22 s 22)))
           (jbd->floating b exact->inexact))
          ((fx<? s 0) (fl* (fixnum->flonum u) (vector-ref jbd-flonum-powers (fx- s))))
          (else (fl/ (fixnum->flonum u) (vector-ref jbd-flonum-powers s))))))

;; coerce an exact operand to a bigdec; pass a bigdec through. Used on the
;; non-flonum mixed path (bigdec + long -> bigdec). A Ratio converts like
;; Numbers.toBigDecimal — exact decimal expansion or throw on non-terminating.
(define (jbd-coerce x)
  (cond ((jbigdec? x) x)
        ((and (number? x) (exact? x) (integer? x)) (make-jbigdec x 0))
        ((and (number? x) (exact? x) (rational? x)) (jbd-rational->bigdec x))
        ;; Numbers.toBigDecimal casts anything else to Number: nil is the
        ;; NullPointerException, a string or other non-number the
        ;; ClassCastException, as for any other arithmetic operand.
        (else (jolt-num-cast-throw x))))

;; --- core arithmetic on the {unscaled, scale} pair --------------------------
;; align two bigdecs to a common scale, returning (unscaled-a unscaled-b scale).
(define (jbd-align a b)
  (define (times10 u n) (if (eqv? u 0) 0 (* u (jbd-pow10 n))))
  (let ((sa (jbigdec-scale a)) (sb (jbigdec-scale b)))
    (cond
      ((= sa sb) (values (jbigdec-unscaled a) (jbigdec-unscaled b) sa))
      ((> sa sb) (values (jbigdec-unscaled a) (times10 (jbigdec-unscaled b) (- sa sb)) sa))
      (else      (values (times10 (jbigdec-unscaled a) (- sb sa)) (jbigdec-unscaled b) sb)))))

(define (jbd2+ a b) (let-values (((ua ub s) (jbd-align a b))) (make-jbigdec (+ ua ub) s)))
(define (jbd2- a b) (let-values (((ua ub s) (jbd-align a b))) (make-jbigdec (- ua ub) s)))
(define (jbd2* a b) (make-jbigdec (* (jbigdec-unscaled a) (jbigdec-unscaled b))
                                  (+ (jbigdec-scale a) (jbigdec-scale b))))
(define (jbd-negate a) (make-jbigdec (- (jbigdec-unscaled a)) (jbigdec-scale a)))

;; exact rational -> bigdec at minimal scale, or throw if non-terminating. den must
;; factor into 2s and 5s; scale = max(count2, count5). Under a bound
;; *math-context* it is Numbers.toBigDecimal's Ratio arm, the numerator divided by
;; the denominator through BigDecimalOps.divide, which rounds to the context:
;; (with-precision 5 (+ 1M 1/3)) is 1.3333M where the exact expansion throws.
(define (jbd-rational->bigdec r)
  (if (jbd-math-context)
      (jbd2-div (make-jbigdec (numerator r) 0) (make-jbigdec (denominator r) 0))
      (jbd-rational->bigdec/exact r)))
(define (jbd-rational->bigdec/exact r)
  (let ((p (numerator r)) (q (denominator r)))
    (let loop ((d q) (c2 0) (c5 0))
      (cond
        ((= d 1) (let ((sc (max c2 c5)))
                   (make-jbigdec (* p (quotient (expt 10 sc) q)) sc)))
        ((= 0 (modulo d 2)) (loop (quotient d 2) (+ c2 1) c5))
        ((= 0 (modulo d 5)) (loop (quotient d 5) c2 (+ c5 1)))
        (else (jolt-throw (jolt-host-throwable
                           "java.lang.ArithmeticException"
                           "Non-terminating decimal expansion; no exact representable decimal result.")))))))

;; floor(log10 |r|) for a nonzero exact rational.
(define (jbd-exp10 r)
  (let ((n (abs (numerator r))) (d (denominator r)))
    (if (>= n d)
        (- (jbd-digits (quotient n d)) 1)
        (let loop ((x (* n 10)) (e -1))
          (if (>= x d) e (loop (* x 10) (- e 1)))))))
;; round an exact rational to `prec` significant digits (the MathContext divide).
(define (jbd-rational-prec r prec mode)
  (if (= r 0)
      (make-jbigdec 0 0)
      (let* ((neg (< r 0)) (ar (abs r))
             (s (- prec 1 (jbd-exp10 ar)))
             (scaled (* ar (expt 10 s)))
             (q (floor scaled)) (frac (- scaled q))
             (q2 (if (jbd-round-inc? q frac 1 mode neg) (+ q 1) q))
             (res (make-jbigdec (if neg (- q2) q2) s)))
        ;; a carry can add a digit (9.99 -> 10.0); re-normalizing drops an exact
        ;; trailing zero, never re-rounds.
        (if (> (jbd-digits q2) prec) (jbd-round-prec res prec mode) res))))

;; A quotient's preferred scale (java.math.BigDecimal's) is the dividend's scale
;; less the divisor's. x with trailing zeros dropped while its scale is above
;; pref (BigDecimal.stripZerosToMatchScale), and x padded with zeros up to pref.
(define (jbd-strip-to x pref)
  (let loop ((u (jbigdec-unscaled x)) (s (jbigdec-scale x)))
    (if (and (> s pref) (not (= u 0)) (= 0 (remainder u 10)))
        (loop (quotient u 10) (- s 1))
        (make-jbigdec u s))))
(define (jbd-pad-to x pref)
  (let ((s (jbigdec-scale x)))
    (if (< s pref)
        (make-jbigdec (* (jbigdec-unscaled x) (expt 10 (- pref s))) pref)
        x)))

;; MC is the context to round to, or #f for the exact quotient; METHOD? is a
;; call of BigDecimal.divide itself, which words a zero divisor its own way
;; rather than as clojure.lang.Numbers' divide.
(define (jbd2-div a b) (jbd2-div/mc a b (jbd-math-context) #f))
(define (jbd2-div/mc a b mc method?)
  (when (= 0 (jbigdec-unscaled b))
    (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException"
                  (cond ((not method?) "Divide by zero")
                        ((= 0 (jbigdec-unscaled a)) "Division undefined")
                        (else "Division by zero")))))
  ;; The unscaled values' quotient, an exact rational, has the digits of the answer.
  ;; The preferred scale, a's less b's, only places the point: it is 0 here and added
  ;; at the end. Unlimited context: the exact quotient, or throw on a non-terminating
  ;; expansion. A bound *math-context* instead rounds to its precision. Either way the
  ;; result sits as near the preferred scale as its digits allow, as
  ;; BigDecimal.divide's does: trailing zeros go only down to it, and an exact
  ;; quotient is padded up to it, so (/ 2.50M 0.5M) is 5.0M. A zero quotient is zero
  ;; at that scale.
  (let* ((r (/ (jbigdec-unscaled a) (jbigdec-unscaled b)))
         (q (cond
              ((= r 0) (make-jbigdec 0 0))
              ;; BigDecimal.divide(divisor, mc) strips toward the preferred scale only
              ;; an exact quotient (divideAndRound's zero remainder): an inexact one
              ;; keeps every digit of the precision, so (with-precision 5 (/ 1M 0.33333M))
              ;; is 3.0000M
              (mc (let ((q (jbd-rational-prec r (jbd-mc-precision mc) (jbd-mc-mode mc))))
                    (if (= r (/ (jbigdec-unscaled q) (expt 10 (jbigdec-scale q))))
                        (jbd-strip-to q 0)
                        q)))
              (else (jbd-rational->bigdec/exact r)))))
    (make-jbigdec (jbigdec-unscaled q)
                  (+ (jbigdec-scale q) (- (jbigdec-scale a) (jbigdec-scale b))))))

;; quot is BigDecimal.divideToIntegralValue: the quotient truncated toward zero,
;; at the preferred scale (trailing zeros dropped down to it, padded up to it),
;; so (quot 7.5M 2) is 3.0M and (quot 20M 2.0M) is 1E+1M. Under a bound
;; *math-context* of precision p it is divideToIntegralValue(mc), which ignores
;; the rounding mode: an integer part of more than p digits keeps only p of
;; them, and is "Division impossible" when that drops a nonzero digit; padding
;; toward the preferred scale stops at p digits.
(define (jbd-int-quot a b) (jbd-int-quot/mc a b (jbd-math-context) #f))
;; The engine. MC is the bound *math-context* quot honours, or #f; METHOD? is a
;; call of the BigDecimal method itself (divideToIntegralValue, remainder), which
;; takes no *math-context* and words a zero divisor as BigDecimal.divide does
;; rather than as clojure.lang.Numbers' quot.
(define (jbd-int-quot/mc a b mc method?)
  (when (= 0 (jbigdec-unscaled b))
    (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException"
                  (cond ((not method?) "Divide by zero")
                        ((= 0 (jbigdec-unscaled a)) "Division undefined")
                        (else "Division by zero")))))
  (let* ((q (if (and (jbd-far-apart? a b) (< (jbd-exponent a) (jbd-exponent b)))
                0
                (let-values (((ua ub s) (jbd-align a b))) (quotient ua ub))))
         (pref (- (jbigdec-scale a) (jbigdec-scale b)))
         (p (and mc (jbd-mc-precision mc))))
    (cond
      ((= q 0) (make-jbigdec 0 pref))
      ((not p) (jbd-pad-to (jbd-strip-to (make-jbigdec q 0) pref) pref))
      ((> (jbd-digits q) p)
       (let ((div (expt 10 (- (jbd-digits q) p))))
         (unless (= 0 (remainder q div))
           (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException" "Division impossible")))
         (jbd-strip-to (make-jbigdec (quotient q div) (- p (jbd-digits q))) pref)))
      ((and (> pref 0) (< (jbd-digits q) p))
       (jbd-pad-to (make-jbigdec q 0) (min pref (- p (jbd-digits q)))))
      (else (jbd-strip-to (make-jbigdec q 0) pref)))))
;; rem is BigDecimal.remainder: a less (quot a b) times b, so it takes its scale
;; from that product as well as from a.
(define (jbd-int-rem a b)
  (jbd2- a (jbd2* (jbd-int-quot a b) b)))

;; scale-independent ordering: compare unscaled values aligned to a common scale.
;; Scales far apart are not aligned: the signs settle it, or else the exponents, and
;; under equal exponents the alignment writes no more digits than the longer value has.
(define (jbd-compare2 a b)
  (let ((ua (jbigdec-unscaled a)) (ub (jbigdec-unscaled b)) (d (- (jbigdec-scale a) (jbigdec-scale b))))
    (define (order x y) (cond ((< x y) -1) ((> x y) 1) (else 0)))
    (define (aligned)
      (if (> d 0) (order ua (* ub (jbd-pow10 d))) (order (* ua (jbd-pow10 (- d))) ub)))
    (cond ((eqv? d 0) (order ua ub))
          ((jbd-near? d) (aligned))
          (else (let ((sa (jbd-signum a)) (sb (jbd-signum b)))
                  (cond ((not (eqv? sa sb)) (order sa sb))
                        ((eqv? sa 0) 0)
                        (else (let ((e (order (jbd-exponent a) (jbd-exponent b))))
                                (if (eqv? e 0) (aligned) (* sa e))))))))))

;; --- *math-context* (with-precision) -----------------------------------------
;; with-precision binds clojure.core/*math-context* to a java.math.MathContext,
;; and every exact bigdec result of a Numbers op rounds through it. The class
;; and its jbd-mc accessors are java/math-context.ss's, which both hosts load.
;; The bound context, or #f for none. Precision 0 is MathContext.UNLIMITED's:
;; exact arithmetic, as with no context. Numbers casts the bound value, so
;; anything else there is its ClassCastException. Every op asks, so the var is not looked
;; up by its name each time.
(define jbd-mc-cell (jolt-var "clojure.core" "*math-context*"))
(define (jbd-math-context)
  (if (var-cell-nil? jbd-mc-cell) #f (jbd-bound-math-context)))
(define (jbd-bound-math-context)
  (let* ((bound (dyn-binding-value jbd-mc-cell))
         (mc (if (eq? bound dyn-no-binding) (var-cell-root jbd-mc-cell) bound)))
    (cond ((jolt-nil? mc) #f)
          ((jbd-mc? mc) (if (eqv? 0 (jbd-mc-precision mc)) #f mc))
          (else (jolt-checkcast-fail mc "java.math.MathContext")))))

;; should |value| = q + r/div (0 <= r < div) round up in magnitude? neg is the
;; value's sign; r/div may be exact rationals (the division path).
(define (jbd-round-inc? q r div mode neg)
  (cond ((= r 0) #f)
        ((string=? mode "UP") #t)
        ((string=? mode "DOWN") #f)
        ((string=? mode "CEILING") (not neg))
        ((string=? mode "FLOOR") neg)
        ((string=? mode "HALF_DOWN") (> (* 2 r) div))
        ((string=? mode "HALF_EVEN")
         (let ((c (- (* 2 r) div)))
           (cond ((> c 0) #t) ((< c 0) #f) (else (odd? q)))))
        ((string=? mode "UNNECESSARY")
         (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException" "Rounding necessary")))
        (else (>= (* 2 r) div))))     ; HALF_UP, the MathContext default

;; round a bigdec to `prec` significant digits with `mode` (a RoundingMode name).
(define (jbd-round-prec bd prec mode)
  (let ((u (jbigdec-unscaled bd)) (s (jbigdec-scale bd)))
    (if (= u 0)
        bd
        (let ((digs (jbd-digits u)))
          (if (<= digs prec)
              bd
              (let* ((drop (- digs prec)) (div (expt 10 drop))
                     (neg (< u 0)) (au (abs u))
                     (q (quotient au div)) (r (remainder au div))
                     (q2 (if (jbd-round-inc? q r div mode neg) (+ q 1) q))
                     (res (make-jbigdec (if neg (- q2) q2) (- s drop))))
                ;; a carry can add a digit back (99 -> 100 at precision 2)
                (if (> (jbd-digits q2) prec) (jbd-round-prec res prec mode) res)))))))
(define (jbd-mc-round x)
  (let ((mc (and (jbigdec? x) (jbd-math-context))))
    (if mc (jbd-round-prec x (jbd-mc-precision mc) (jbd-mc-mode mc)) x)))

;; A binary op over operands that may mix bigdec / integer / flonum. flonum-op is
;; the native fallback for the double-contagion path; bd-op is the exact bigdec op
;; (its result rounds through a bound *math-context*).
(define (jbd-binop flonum-op bd-op a b)
  (if (or (flonum? a) (flonum? b))
      (flonum-op (if (jbigdec? a) (jbigdec->flonum a) a)
                 (if (jbigdec? b) (jbigdec->flonum b) b))
      (jbd-mc-round (bd-op (jbd-coerce a) (jbd-coerce b)))))
;; The + of the ops. A context keeps few enough digits that two values far apart need not
;; be written out at one scale.
(define (jbd-add2 a b)
  (cond ((and (jbd-far-apart? a b) (jbd-math-context)) => (lambda (mc) (jbd-add/mc a b mc)))
        (else (jbd2+ a b))))
;; a - b is Numbers.minus, a + (negate b), and negating a BigDecimal b already
;; rounds under *math-context*: (with-precision 3 (- 2.675M 2.675M)) is -0.005M.
;; An exact b negates exactly first, so a ratio converts negated and a directed
;; rounding mode rounds -1/3, not 1/3: (with-precision 5 :rounding FLOOR
;; (- 1M 1/3)) is 0.66666M.
(define (jbd-sub2 a b)
  (cond ((jbigdec? b) (jbd-binop + jbd-add2 a (jbd-mc-round (jbd-negate b))))
        ((and (number? b) (exact? b)) (jbd-binop + jbd-add2 a (- b)))
        (else (jbd-binop - jbd2- a b))))

;; --- variadic engine ops (Phase-2 emit targets + value-position folds) -------
(define (jbd-fold flonum-op bd-op init xs)
  (let loop ((acc init) (rest xs))
    (if (null? rest) acc (loop (jbd-binop flonum-op bd-op acc (car rest)) (cdr rest)))))

(define (jbd-add . xs)
  (cond ((null? xs) (make-jbigdec 0 0))
        ((null? (cdr xs)) (car xs))
        (else (jbd-fold + jbd-add2 (car xs) (cdr xs)))))
(define (jbd-sub . xs)
  (cond ((null? xs) (throw-jvm (quote ArityException) "Wrong number of args (0) passed to: -"))
        ((null? (cdr xs)) (if (jbigdec? (car xs)) (jbd-mc-round (jbd-negate (car xs))) (- (car xs))))
        (else (fold-left jbd-sub2 (car xs) (cdr xs)))))
(define (jbd-mul . xs)
  (cond ((null? xs) (make-jbigdec 1 0))
        ((null? (cdr xs)) (car xs))
        (else (jbd-fold * jbd2* (car xs) (cdr xs)))))
(define (jbd-div . xs)
  (cond ((null? xs) (throw-jvm (quote ArityException) "Wrong number of args (0) passed to: /"))
        ((null? (cdr xs)) (jbd-binop / jbd2-div (make-jbigdec 1 0) (car xs)))
        (else (jbd-fold / jbd2-div (car xs) (cdr xs)))))

;; comparison / predicate helpers (Phase-2 emit targets). A flonum operand demotes
;; to the native comparison on the flonum values.
(define (jbd-cmp-num op flop a b)
  (if (or (flonum? a) (flonum? b))
      (flop (if (jbigdec? a) (jbigdec->flonum a) a) (if (jbigdec? b) (jbigdec->flonum b) b))
      (op (jbd-compare2 (jbd-coerce a) (jbd-coerce b)) 0)))
(define (jbd-lt? a b) (jbd-cmp-num < < a b))
(define (jbd-gt? a b) (jbd-cmp-num > > a b))
(define (jbd-le? a b) (jbd-cmp-num <= <= a b))
(define (jbd-ge? a b) (jbd-cmp-num >= >= a b))
(define (jbd-zero? a) (= 0 (jbigdec-unscaled a)))
(define (jbd-pos? a) (> (jbigdec-unscaled a) 0))
(define (jbd-neg? a) (< (jbigdec-unscaled a) 0))
(define (jbd-quot a b) (jbd-int-quot (jbd-coerce a) (jbd-coerce b)))
(define (jbd-rem a b) (jbd-int-rem (jbd-coerce a) (jbd-coerce b)))

;; min/max compare by value but return the ORIGINAL operand (its type and scale
;; unchanged), matching java/Clojure: (min 1M 2.0) -> 1M, (max 1M 2.0) -> 2.0,
;; (min 1.50M 2M) -> 1.50M. Comparison handles a bigdec mixed with an int / flonum.
(define (jbd-value-compare a b)
  (cond ((and (jbigdec? a) (jbigdec? b)) (jbd-compare2 a b))
        ((or (flonum? a) (flonum? b))
         (let ((fa (if (jbigdec? a) (jbigdec->flonum a) a)) (fb (if (jbigdec? b) (jbigdec->flonum b) b)))
           (cond ((< fa fb) -1) ((> fa fb) 1) (else 0))))
        (else (jbd-compare2 (jbd-coerce a) (jbd-coerce b)))))
;; strict comparison so a tie keeps the second operand, like Clojure's
;; (if (< x y) x y) / (if (> x y) x y): (max 1.5M 1.50M) -> 1.50M.
(define (jbd-min2 a b) (if (< (jbd-value-compare a b) 0) a b))
(define (jbd-max2 a b) (if (> (jbd-value-compare a b) 0) a b))
(define (jbd-min x . xs) (fold-left jbd-min2 x xs))
(define (jbd-max x . xs) (fold-left jbd-max2 x xs))

;; --- wire into the value model ----------------------------------------------
(def-var! "clojure.core" "bigdec"
  (lambda (x) (if (and (not (number? x)) (not (string? x)) (jolt-decimal? x)) x (jolt-bigdec x))))

;; The seq.ss binary numeric dispatch (jolt-add2/… and the jolt-n* macros) routes
;; any op whose operand is outside Chez's tower to the *-slow hooks; extend each
;; with a bigdec arm. Every arithmetic position (call, value, higher-order)
;; funnels through these, so contagion and *math-context* rounding apply
;; uniformly. min/max need no arm: the generic jolt-min2 compares through
;; jolt-num-cmp and returns the original operand.
;; Slow-hook arms are registered through the core's register-num-arm! (seq.ss) —
;; bigdec never mutates a core var directly. jbd-num-arm registers a binary arm:
;; handler runs when either operand is a BigDecimal, otherwise the chain
;; declines to prev. The other operand is one too, or a number of Chez's: the ops
;; take a Float, an atomic or a proxy as the number it stands for first.
(register-num-kind! (record-type-descriptor jbigdec) #t #f)
(define (jbd-num-arm op handler)
  (register-num-arm! op
    (lambda (prev)
      (lambda (a b)
        (if (or (jbigdec? a) (jbigdec? b)) (handler a b) (prev a b))))))
(jbd-num-arm 'add-slow (lambda (a b) (jbd-binop + jbd-add2 a b)))
(jbd-num-arm 'sub-slow jbd-sub2)
(jbd-num-arm 'mul-slow (lambda (a b) (jbd-binop * jbd2* a b)))
(jbd-num-arm 'div-slow (lambda (a b) (jbd-binop / jbd2-div a b)))
;; compare, sort and sorted collections come here too: a BigDecimal and any other number
;; are ordered by value, whatever the scales
(define (jbd-numberish? x) (or (jbigdec? x) (number? x)))
(register-num-arm! 'num-cmp-slow
  (lambda (prev)
    (lambda (a b)
      (if (and (or (jbigdec? a) (jbigdec? b)) (jbd-numberish? a) (jbd-numberish? b))
          (jbd-value-compare a b)
          (prev a b)))))
;; quot/rem/mod: a double operand demotes to the double path; exact operands use
;; the integer-division bigdec ops (mod = rem, floor-adjusted to the divisor's sign).
(define (jbd->num x) (if (jbigdec? x) (jbigdec->flonum x) x))
(jbd-num-arm 'quot-slow
  (lambda (a b) (if (or (flonum? a) (flonum? b))
                    (jolt-quot (jbd->num a) (jbd->num b))
                    (jbd-int-quot (jbd-coerce a) (jbd-coerce b)))))
(jbd-num-arm 'rem-slow
  (lambda (a b) (if (or (flonum? a) (flonum? b))
                    (jolt-rem (jbd->num a) (jbd->num b))
                    (jbd-int-rem (jbd-coerce a) (jbd-coerce b)))))
(jbd-num-arm 'mod-slow
  (lambda (a b)
    (if (or (flonum? a) (flonum? b))
        (jolt-mod (jbd->num a) (jbd->num b))
        (let* ((bb (jbd-coerce b))
               (m (jbd-int-rem (jbd-coerce a) bb)))
          (if (or (jbd-zero? m) (eq? (jbd-neg? m) (jbd-neg? bb))) m (jbd-mc-round (jbd2+ m bb)))))))
;; the one-operand ops, each written into its arm: the sign tests are a compare
(define jbd-one (make-jbigdec 1 0))
(define jbd-minus-one (make-jbigdec -1 0))
(define-syntax jbd-num-arm1
  (syntax-rules ()
    ((_ op (x) body) (register-num-arm! op (lambda (prev) (lambda (x) (if (jbigdec? x) body (prev x))))))))
;; unary minus is Numbers.negate and abs Numbers.abs: a BigDecimal keeps its scale,
;; and rounds under *math-context*
(jbd-num-arm1 'negate-slow (x) (jbd-mc-round (jbd-negate x)))
(jbd-num-arm1 'abs-slow (x) (jbd-mc-round (if (< (jbigdec-unscaled x) 0) (jbd-negate x) x)))
(jbd-num-arm1 'inc-slow (x) (jbd-mc-round (jbd-add2 x jbd-one)))
(jbd-num-arm1 'dec-slow (x) (jbd-mc-round (jbd-add2 x jbd-minus-one)))
(jbd-num-arm1 'zero?-slow (x) (eqv? (jbigdec-unscaled x) 0))
(jbd-num-arm1 'pos?-slow (x) (> (jbigdec-unscaled x) 0))
(jbd-num-arm1 'neg?-slow (x) (< (jbigdec-unscaled x) 0))

;; rationalize: reference Clojure goes through BigDecimal.valueOf(double) — the
;; SHORTEST decimal print of the double, not its exact binary value — so
;; (rationalize 1.1) is 11/10. A bigdec is exact already; other exacts pass through.
(define (jolt-rationalize x)
  (cond ((jfloat? x) (jolt-rationalize (jfloat-fl x)))
        ((jbigdec? x) (/ (jbigdec-unscaled x) (expt 10 (jbigdec-scale x))))
        ((jolt-decimal? x) (jolt-rationalize (jolt-bigdec x)))
        ((flonum? x)
         (if (or (nan? x) (infinite? x))
             (jolt-throw (jolt-host-throwable "java.lang.NumberFormatException"
                                              (string-append "Invalid input: " (number->string x))))
             (let ((bd (jolt-bigdec-from-string (jolt-num->string x))))
               (/ (jbigdec-unscaled bd) (expt 10 (jbigdec-scale bd))))))
        ((or (jolt-number? x) (jolt-nil? x)) x)
        (else (jolt-num-cast-throw x))))
(def-var! "clojure.core" "rationalize" jolt-rationalize)
;; A take or drop of a BigDecimal steps over its ceiling: 0 for one that is not
;; positive, +inf.0 for one past every fixnum. Worked out from the digits first, so a
;; huge scale never makes 10^scale.
(define (jbd-count x)
  (let ((e (jbd-exponent x)))
    (cond ((<= (jbigdec-unscaled x) 0) 0)
          ((<= e 0) 1)
          ((> e 19) +inf.0)
          (else (ceiling (/ (jbigdec-unscaled x) (expt 10 (jbigdec-scale x))))))))
(register-num-arm! 'num-count
  (lambda (prev) (lambda (x) (if (jbigdec? x) (jbd-count x) (prev x)))))

;; double/float of a bigdec is its flonum value.
(register-num-arm! 'double-slow
  (lambda (prev)
    (lambda (x) (if (jbigdec? x) (jbigdec->flonum x) (prev x)))))
;; floatValue rounds the decimal itself, not its double
(register-num-arm! 'float-slow
  (lambda (prev)
    (lambda (x)
      (if (jbigdec? x) (jbd->floating x exact->single) (prev x)))))

;; bigint truncates it, and an unchecked cast, an array element and a string's key
;; read its longValue. The checked casts and an index are its double's, which has the
;; integer part of the value unless that is long or the fraction is close enough to 1
;; for the double to round up to the next integer.
(define (jbd-short-integer x)
  (let ((u (jbigdec-unscaled x)) (s (jbigdec-scale x)))
    (define (short q) (and (< -4398046511104 q 4398046511104) q))
    (cond ((not (fixnum? u)) #f)
          ((eqv? s 0) (short u))
          ((<= 1 s 18)
           (let* ((p (jbd-pow10 s)) (q (quotient u p)))
             (and (< (* 1024 (- (abs u) (* (abs q) p))) (* 1023 p)) (short q))))
          (else #f))))
(register-num-arm! 'long-cast-slow
  (lambda (prev) (lambda (x) (or (and (jbigdec? x) (jbd-short-integer x)) (prev x)))))
(register-num-arm! 'cast-truncate-slow
  (lambda (prev) (lambda (x) (if (jbigdec? x) (jbd->integer x) (prev x)))))
(register-num-arm! 'integral-value-slow
  (lambda (prev) (lambda (x bits) (if (jbigdec? x) (jbd->long x) (prev x bits)))))

;; equality: a bigdec equals only another bigdec, by value (matching (= 3M 3) = false).
(register-eq-arm! (lambda (a b) (or (jbigdec? a) (jbigdec? b)))
                  (lambda (a b) (and (jbigdec? a) (jbigdec? b) (jbigdec=? a b))))

;; == value-equality across the tower — with a double both sides compare as
;; doubles, otherwise as bigdec ((== 3M 3) is true while (= 3M 3) stays false).
(define (jbd-equiv2 a b)
  (cond
    ((or (flonum? a) (flonum? b))
     (let ((fa (if (jbigdec? a) (jbigdec->flonum a) (if (flonum? a) a (exact->inexact a))))
           (fb (if (jbigdec? b) (jbigdec->flonum b) (if (flonum? b) b (exact->inexact b)))))
       (= fa fb)))
    (else (jbigdec=? (jbd-coerce a) (jbd-coerce b)))))
(register-num-arm! 'num-equiv-slow
  (lambda (prev)
    (lambda (a b)
      (if (or (jbigdec? a) (jbigdec? b)) (jbd-equiv2 a b) (prev a b)))))

;; str drops the M; pr/pr-str keep it.
(register-str-render! jbigdec? jbigdec->string)
(register-pr-arm! jbigdec? (lambda (x) (string-append (jbigdec->string x) "M")))

;; U (not zero) without its trailing zeros, and the scale that leaves. One at a
;; time past a fixnum copies U for each; here the power of ten that goes doubles.
(define (jbd-strip u sc)
  (if (fixnum? u)
      (let loop ((u u) (sc sc))
        (if (fx=? 0 (fxremainder u 10)) (loop (fxquotient u 10) (- sc 1)) (values u sc)))
      (let strip ((u u) (sc sc) (e 1) (p 10))
        (if (= 0 (remainder u p))
            (let-values (((u sc) (strip (quotient u p) (- sc e) (* 2 e) (* p p))))
              (if (= 0 (remainder u p)) (values (quotient u p) (- sc e)) (values u sc)))
            (values u sc)))))
;; hasheq: Clojure Numbers.hasheq(BigDecimal) — strip trailing zeros, then
;; strippedUnscaled.hashCode() * 31 + stripped.scale() (int32). Matches JVM so
;; bigdec keys collide correctly and (= 1.5M 1.50M) implies equal hashes.
;; stripTrailingZeros keeps going below scale 0 (100M strips to 1E+2, hash 29),
;; and every zero hashes as BigDecimal.ZERO, since stripping leaves a zero's
;; scale alone.
(define (jbigdec-hasheq bd)
  (if (= 0 (jbigdec-unscaled bd))
      0
      (let-values (((u sc) (jbd-strip (jbigdec-unscaled bd) (jbigdec-scale bd))))
        (i32 (+ (* 31 (big-integer-hashcode u)) sc)))))
(register-hash-arm! jbigdec? jbigdec-hasheq)
(register-hash-follows-equality! (lambda (x) (jbigdec? x)))
;; BigDecimal.hashCode and .equals: 31*unscaledValue().hashCode() + scale, and
;; the same unscaled value at the same scale. Nothing is stripped, so 10M is
;; 310 and 1.00M is 3102 where hash answers 30 and 31.
(define (jbigdec-java-hashcode bd)
  (i32 (+ (* 31 (big-integer-hashcode (jbigdec-unscaled bd))) (jbigdec-scale bd))))
(define (jbigdec-java-equals? b x)
  (and (jbigdec? x)
       (= (jbigdec-scale b) (jbigdec-scale x))
       (= (jbigdec-unscaled b) (jbigdec-unscaled x))))

;; class / decimal?
(register-class-arm! jbigdec? (lambda (x) "java.math.BigDecimal"))
(register-num-arm! 'decimal? (lambda (prev) (lambda (x) (or (jbigdec? x) (prev x)))))
(def-var! "clojure.core" "decimal?" jolt-decimal?)

;; --- java.math.BigDecimal as a host class -----------------------------------
;; The bigdec VALUE model above is complete (literals, arithmetic, class, hash);
;; what was missing is the class itself as a construction target. Clojure code
;; that wants an exact scale writes (BigDecimal. "1.50") rather than calling
;; bigdec — tools.reader's own number reader does, which is why reading "1M"
;; through it failed with "No matching ctor found for class BigDecimal".
;; The constructors the JDK has: a String, a char[] (whole or a region), a
;; double (its exact binary value, not valueOf's shortest decimal), an integer,
;; and an unscaled integer with a scale, each optionally rounded to a trailing
;; MathContext. jolt has one integer type, so the BigInteger(unscaled, scale)
;; pair also takes a long, which the JVM would refuse (see :integer-box-model).
(define (jbd-from-double d)
  (if (or (nan? d) (infinite? d))
      (throw-jvm 'NumberFormatException "Infinite or NaN")
      (jbd-rational->bigdec/exact (exact d))))
(define (jbd-ctor-value x)
  (cond ((string? x) (jolt-bigdec-from-string x))
        ((char-array-arg? x) (jolt-bigdec-from-string (char-array->string x)))
        ((flonum? x) (jbd-from-double x))
        (else (jolt-bigdec x))))
(define (jbd-int-arg? n) (and (number? n) (exact? n) (integer? n)))
(define (jbd-no-ctor)
  (throw-jvm 'IllegalArgumentException "No matching ctor found for class java.math.BigDecimal"))
(define jbd-class-ctor
  (case-lambda
    ((x) (jbd-ctor-value x))
    ((x y)
     (cond ((not (jbd-int-arg? y)) (jbd-round-mc (jbd-ctor-value x) (jbd-mc-arg y)))
           ((jbd-int-arg? x) (make-jbigdec x y))
           (else (jbd-no-ctor))))
    ((x y z)
     (cond ((and (char-array-arg? x) (jbd-int-arg? y) (jbd-int-arg? z))
            (jbd-parse-chars (char-array->string x) y z))
           ((and (jbd-int-arg? x) (jbd-int-arg? y)) (jbd-round-mc (make-jbigdec x y) (jbd-mc-arg z)))
           (else (jbd-no-ctor))))
    ((x y z mc)
     (if (and (char-array-arg? x) (jbd-int-arg? y) (jbd-int-arg? z))
         (jbd-round-mc (jbd-parse-chars (char-array->string x) y z) (jbd-mc-arg mc))
         (jbd-no-ctor)))
    (args (jbd-no-ctor))))
(define jbd-class-statics
  ;; BigDecimal.valueOf(long unscaled, int scale) is unscaled x 10^-scale — the
  ;; scale is the value, not a formatting hint. Dropping it returned 50 where the
  ;; JVM returns 0.050.
  (list (cons "valueOf"
              (lambda (x . rest)
                ;; nil fits neither valueOf(long) nor valueOf(double)
                (when (jolt-nil? x)
                  (throw-jvm (quote IllegalArgumentException) "No matching method valueOf found taking 1 args"))
                (if (null? rest)
                    (jolt-bigdec x)
                    (make-jbigdec (jnum->exact x) (jnum->exact (car rest))))))
        (cons "ZERO" (jolt-bigdec-from-string "0"))
        (cons "ONE" (jolt-bigdec-from-string "1"))
        (cons "TEN" (jolt-bigdec-from-string "10"))))
(for-each
  (lambda (n)
    (register-class-ctor! n jbd-class-ctor)
    (register-class-statics! n jbd-class-statics))
  '("BigDecimal" "java.math.BigDecimal"))

;; --- java.math.BigDecimal's INSTANCE members ---------------------------------
;; The value model above is complete and the class answers its ctor and statics,
;; but a jbigdec is a RECORD, not a jhost, so none of the shim method tables
;; reach it: every (.scale b), (.movePointLeft b 6), (.setScale b 4 …) walked the
;; whole dispatch chain and ended at "No matching method … for class
;; java.math.BigDecimal" — or, for a zero-argument member, at the field spelling
;; of the same miss. The JDK's instance API is defined entirely over the unscaled
;; value and the scale, which is exactly what the record carries, so the members
;; are that arithmetic under the Java names, with Java's scale rules — those
;; rules being the whole reason a caller reaches for .movePointLeft or .setScale
;; instead of ordinary arithmetic.

;; RoundingMode is an enum (java/enums.ss) whose constants (java/math-context.ss)
;; carry their NAME, the string jbd-round-inc? dispatches on. BigDecimal's
;; pre-Java-5 ROUND_* ints are registered beside them because plenty of ported
;; code still passes those.
;; RoundingMode.valueOf(int): the legacy BigDecimal.ROUND_* number
(register-enum-class! "java.math.RoundingMode" jbd-rounding-mode-constants
  (lambda (n)
    (let ((i (and (number? n) (exact? n) (integer? n) n)))
      (if (and i (<= 0 i 7))
          (cdr (list-ref jbd-rounding-mode-constants i))
          (throw-jvm 'IllegalArgumentException "argument out of range")))))
(class-statics-merge! "java.math.BigDecimal"
  (let loop ((ns jbd-rounding-mode-names) (i 0) (acc '()))
    (if (null? ns) (reverse acc)
        (loop (cdr ns) (+ i 1) (cons (cons (string-append "ROUND_" (car ns)) i) acc)))))

;; Normalize whatever spelling arrived — the enum name, a keyword/symbol, or one
;; of the legacy ints — to the mode name jbd-round-inc? reads. An unknown
;; spelling is the JVM's IllegalArgumentException rather than a silent HALF_UP.
(define (jbd-mode-normalize s)
  (list->string (map (lambda (c) (if (char=? c #\-) #\_ (char-upcase c))) (string->list s))))
(define (jbd-rounding-mode x)
  (let ((name (cond ((jbd-rounding-mode-constant? x) (jhost-state x))
                    ((string? x) (jbd-mode-normalize x))
                    ((symbol-t? x) (jbd-mode-normalize (symbol-t-name x)))
                    ((keyword? x) (jbd-mode-normalize (keyword-t-name x)))
                    ((and (number? x) (exact? x) (integer? x) (<= 0 x 7))
                     (list-ref jbd-rounding-mode-names x))
                    (else #f))))
    (if (and name (member name jbd-rounding-mode-names))
        name
        (throw-jvm (quote IllegalArgumentException)
          (string-append "Invalid rounding mode: " (jolt-final-str x))))))

;; setScale: scaling UP multiplies the unscaled value and is always exact;
;; scaling DOWN divides by the dropped power of ten and rounds. The 1-argument
;; form is RoundingMode.UNNECESSARY, so it raises ArithmeticException exactly
;; when the digits it would drop are not all zero — jbd-round-inc? owns that
;; throw already.
(define (jbd-set-scale bd new-scale mode)
  (let ((u (jbigdec-unscaled bd)) (s (jbigdec-scale bd)))
    (cond
      ((= new-scale s) bd)
      ((> new-scale s) (make-jbigdec (* u (expt 10 (- new-scale s))) new-scale))
      (else
       (let* ((div (expt 10 (- s new-scale)))
              (neg (< u 0)) (au (abs u))
              (q (quotient au div)) (r (remainder au div))
              (q2 (if (jbd-round-inc? q r div mode neg) (+ q 1) q)))
         (make-jbigdec (if neg (- q2) q2) new-scale))))))

;; movePointLeft(n) is this x 10^-n at scale max(scale+n, 0), and movePointRight
;; is the same with -n — so each accepts a negative argument and becomes the
;; other, as on the JVM. A scale that would go negative is folded back into the
;; unscaled value, which is what keeps the pair exact inverses.
(define (jbd-move-point bd n)
  (let ((s (+ (jbigdec-scale bd) n)) (u (jbigdec-unscaled bd)))
    (if (>= s 0) (make-jbigdec u s) (make-jbigdec (* u (expt 10 (- s))) 0))))

;; stripTrailingZeros drops trailing zero digits from the unscaled value,
;; lowering the scale past zero when they sit left of the point (Java 8's
;; behaviour: 600 -> 6E+2). Zero strips to 0 at scale 0.
(define (jbd-strip-trailing-zeros bd)
  (if (= (jbigdec-unscaled bd) 0)
      (make-jbigdec 0 0)
      (let-values (((u sc) (jbd-strip (jbigdec-unscaled bd) (jbigdec-scale bd)))) (make-jbigdec u sc))))

;; toPlainString never uses exponent notation, however extreme the scale.
(define (jbd->plain-string bd)
  (let ((u (jbigdec-unscaled bd)) (sc (jbigdec-scale bd)))
    (if (<= sc 0)
        (number->string (* u (expt 10 (- sc))))
        (let* ((neg (< u 0)) (digs (number->string (abs u))) (dlen (string-length digs))
               (body (if (<= dlen sc)
                         (string-append "0." (make-string (- sc dlen) #\0) digs)
                         (string-append (substring digs 0 (- dlen sc))
                                        "." (substring digs (- dlen sc) dlen)))))
          (if neg (string-append "-" body) body)))))

;; toBigInteger, the value truncated toward zero
(define (jbd->integer bd)
  (let ((u (jbigdec-unscaled bd)) (s (jbigdec-scale bd)))
    (cond ((or (eqv? u 0) (and (not (jbd-near? s)) (<= (jbd-exponent bd) 0))) 0)
          ((<= s 0) (* u (expt 10 (- s))))
          (else (quotient u (expt 10 s))))))
;; longValue, the low 64 bits of that, which are all 0 from a scale of -64 down: 10^64
;; is a multiple of 2^64. intValue, shortValue and byteValue keep the low bits of it.
(define (jbd->long bd)
  (if (<= (jbigdec-scale bd) -64) 0 (num-wrap (jbd->integer bd) 64)))
(define (jbd-narrow bits) (lambda (bd) (num-wrap (jbd->long bd) bits)))
;; The exact ones refuse a fraction, and one with a width a value outside it. A value
;; of more integer digits than a long has (never a fixnum with a scale of 0 or more) is
;; refused for that, whatever its fraction.
(define (jbd-arithmetic-throw message)
  (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException" message)))
(define (jbd->integer-exact bd)
  (let ((v (jbd->integer bd)))
    (if (jbigdec=? bd (make-jbigdec v 0)) v (jbd-arithmetic-throw "Rounding necessary"))))
(define (jbd-narrow-exact bits)
  (lambda (bd)
    (unless (or (and (fixnum? (jbigdec-unscaled bd)) (>= (jbigdec-scale bd) 0)) (jbd-zero? bd))
      (when (> (jbd-exponent bd) 19) (jbd-arithmetic-throw "Overflow")))
    (let ((v (jbd->integer-exact bd)))
      (if (= v (num-wrap v bits)) v (jbd-arithmetic-throw "Overflow")))))

;; A MathContext argument. nil is the method's NullPointerException reading
;; mc.precision; another class is the reflector's cast (a resolved call casts
;; first, records-interop.ss).
(define (jbd-mc-arg x)
  (cond ((jbd-mc? x) x)
        ((jolt-nil? x)
         (throw-jvm 'NullPointerException "Cannot read field \"precision\" because \"mc\" is null"))
        (else (jolt-reflect-cast-fail x "java.math.MathContext"))))
;; BigDecimal.doRound: x to the context's precision, untouched under precision 0
;; (MathContext.UNLIMITED). An UNNECESSARY context that has to drop a nonzero
;; digit raises "Rounding necessary" (jbd-round-inc?).
(define (jbd-round-mc bd mc)
  (let ((prec (jbd-mc-precision mc)))
    (if (= prec 0) bd (jbd-round-prec bd prec (jbd-mc-mode mc)))))
;; A context of precision 0 means the exact operation; the engines take #f for it.
(define (jbd-mc-or-exact mc) (and (not (= 0 (jbd-mc-precision mc))) mc))

;; add(augend, mc): the exact sum rounded, except that a zero operand leaves the
;; other one (rounded) at a scale as near the larger operand scale as the
;; precision allows, as BigDecimal.add does. Its preAlign is here too: where the digits of
;; the value of the larger scale all end below the last one the context keeps, a 1 of its
;; sign three places under that one rounds as they do.
(define (jbd-pre-align big small p)
  (let ((ulp (+ (- (jbigdec-scale big) (jbd-precision big)) p))
        (top (+ (- (jbigdec-scale small) (jbd-precision small)) 1)))
    (if (and (> top (+ (jbigdec-scale big) 2)) (> top (+ ulp 2)))
        (make-jbigdec (jbd-signum small) (+ (max (jbigdec-scale big) ulp) 3))
        small)))
(define (jbd-add/mc a b mc)
  (let ((p (jbd-mc-precision mc)))
    (cond
      ((= p 0) (jbd2+ a b))
      ((or (= 0 (jbigdec-unscaled a)) (= 0 (jbigdec-unscaled b)))
       (let ((pref (max (jbigdec-scale a) (jbigdec-scale b))))
         (if (and (= 0 (jbigdec-unscaled a)) (= 0 (jbigdec-unscaled b)))
             (make-jbigdec 0 pref)
             (let* ((r (jbd-round-mc (if (= 0 (jbigdec-unscaled a)) b a) mc))
                    (s (jbigdec-scale r)))
               (cond ((= s pref) r)
                     ((> s pref) (jbd-strip-to r pref))
                     (else (let ((pd (- p (jbd-precision r))) (sd (- pref s)))
                             (jbd-pad-to r (if (>= pd sd) pref (+ s pd))))))))))
      ((jbd-near? (- (jbigdec-scale a) (jbigdec-scale b))) (jbd-round-mc (jbd2+ a b) mc))
      (else (let-values (((big small) (if (< (jbigdec-scale a) (jbigdec-scale b)) (values a b) (values b a))))
              (jbd-round-mc (jbd2+ big (jbd-pre-align big small p)) mc))))))

;; divide's shapes: exact (ArithmeticException on a non-terminating expansion),
;; rounded to a MathContext, rounded at THIS value's scale, and rounded at a
;; caller-named scale. The method takes no *math-context*: only Numbers' / does.
;; The divisor must be a BigDecimal: divide(BigDecimal) is a single overload, so
;; another class is the reflector's cast; divide has several two- and
;; three-argument overloads, so there no overload matches at all.
(define (jbd-divide bd args)
  (let ((d (car args)) (rest (cdr args)))
    (when (and (pair? rest) (not (jbigdec? d)) (not (jolt-nil? d)))
      (throw-jvm 'IllegalArgumentException
                 (string-append "No matching method divide found taking "
                                (number->string (length args)) " args for class java.math.BigDecimal")))
    (cond
      ((null? rest) (jbd2-div/mc bd (jbd-arg d jbd-npe-signum-divisor) #f #t))
      ((jbd-mc? (car rest))
       (jbd2-div/mc bd (jbd-arg d jbd-npe-scale-divisor) (jbd-mc-or-exact (car rest)) #t))
      ((null? (cdr rest))
       (jbd-divide-scaled bd (jbd-arg d jbd-npe-intCompact-divisor)
                          (jbigdec-scale bd) (jbd-rounding-mode (car rest))))
      (else
       (jbd-divide-scaled bd (jbd-arg d jbd-npe-intCompact-divisor)
                          (jnum->exact (car rest)) (jbd-rounding-mode (cadr rest)))))))
(define (jbd-divide-scaled bd d scale mode)
  ;; the scaled divide reaches BigDecimal's long-division helper, whose zero
  ;; divisor is the JVM's integer "/ by zero"
  (when (= 0 (jbigdec-unscaled d))
    (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException" "/ by zero")))
  ;; the exact quotient as a rational, then one rescale — the same rounding step
  ;; setScale takes, so both spellings round identically.
  (let* ((pref (- (jbigdec-scale bd) (jbigdec-scale d)))
         (scaled (* (/ (jbigdec-unscaled bd) (jbigdec-unscaled d)) (expt 10 (- scale pref))))
         (neg (< scaled 0)) (a (abs scaled))
         (q (floor a)) (rem (- a q))
         (q2 (if (jbd-round-inc? q rem 1 mode neg) (+ q 1) q)))
    (make-jbigdec (if neg (- q2) q2) scale)))

;; divideToIntegralValue and remainder, with or without a context: quot's
;; engine as the methods run it (no *math-context*, BigDecimal.divide's zero
;; wording). remainder is this less the integral quotient times the divisor.
(define (jbd-int-quot-method a b mc) (jbd-int-quot/mc a b mc #t))
(define (jbd-rem-method a b mc) (jbd2- a (jbd2* (jbd-int-quot-method a b mc) b)))
(define (jbd-quot-rem-array a b mc)
  (let ((q (jbd-int-quot-method a b mc)))
    (make-jolt-array (vector q (jbd2- a (jbd2* q b))) "java.math.BigDecimal")))

(define (jbd-invalid-operation)
  (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException" "Invalid operation")))
(define (jbd-pow bd n)
  (let ((k (jnum->exact n)))
    (when (or (< k 0) (> k 999999999)) (jbd-invalid-operation))
    (make-jbigdec (expt (jbigdec-unscaled bd) k) (* (jbigdec-scale bd) k))))
;; pow(n, mc) is the X3.274 algorithm BigDecimal runs, not the exact power
;; rounded: square-and-multiply over n's 31 low bits at a working precision of
;; mc.precision + digits(n) + 1, a negative n's reciprocal taken at that
;; precision too, and one final rounding. Its intermediate roundings decide the
;; last digit, so it is reproduced step for step.
(define (jbd-pow/mc bd n mc)
  (let ((k (jnum->exact n)) (p (jbd-mc-precision mc)))
    (cond
      ((= p 0) (jbd-pow bd k))
      ((or (< k -999999999) (> k 999999999)) (jbd-invalid-operation))
      ((= k 0) (make-jbigdec 1 0))
      (else
       (let* ((mag (abs k)) (elength (jbd-digits mag)))
         (when (> elength p) (jbd-invalid-operation))
         (let* ((wmc (jbd-make-mc (+ p elength 1) (jbd-mc-rounding mc)))
                (mul (lambda (x y) (jbd-round-mc (jbd2* x y) wmc))))
           (let loop ((bit 30) (acc (make-jbigdec 1 0)) (seen #f))
             (if (< bit 0)
                 (jbd-round-mc (if (< k 0) (jbd2-div/mc (make-jbigdec 1 0) acc wmc #t) acc) mc)
                 (let* ((set (bitwise-bit-set? mag bit))
                        (acc (if set (mul acc bd) acc))
                        (seen (or seen set)))
                   (loop (- bit 1) (if (and seen (> bit 0)) (mul acc acc) acc) seen))))))))))

;; sqrt(mc): the square root correctly rounded to the context, which is what
;; BigDecimal's Newton iteration and fix-ups deliver, then set at the preferred
;; scale (this.scale()/2) as far as the precision allows. Precision 0 or
;; UNNECESSARY asks for the exact root, and its absence is "Computed square
;; root not exact." rather than a rounding error.
(define (jbd-sqrt/mc bd mc)
  (let ((u (jbigdec-unscaled bd)) (s (jbigdec-scale bd)))
    (cond
      ((< u 0) (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException"
                             "Attempted square root of negative BigDecimal")))
      ((= u 0) (make-jbigdec 0 (quotient s 2)))
      (else
       (let* ((p (jbd-mc-precision mc)) (mode (jbd-mc-mode mc))
              (st (jbd-strip-trailing-zeros bd))
              ;; a large scale is halved by itself: the root of u * 10^(-s) is that of
              ;; u * 10^(2h-s), at a scale h larger
              (h (if (jbd-near? (jbigdec-scale st)) 0 (quotient (jbigdec-scale st) 2)))
              (v (/ (jbigdec-unscaled st) (expt 10 (- (jbigdec-scale st) (* 2 h)))))
              (exact-only (or (= p 0) (string=? mode "UNNECESSARY")))
              ;; the root's significant digits: the context's, or for an exact
              ;; root enough for any root of v (an N-digit square has a root of
              ;; at most N/2 + 1 digits)
              (tp (if (= p 0) (+ (quotient (jbd-precision st) 2) 1) p))
              ;; the root's scale k puts exactly tp digits before the point of
              ;; root * 10^k, whose floor q is the integer square root of x
              (k (- tp 1 (floor (/ (jbd-exp10 v) 2))))
              (x (* v (expt 10 (* 2 k))))
              (q (let-values (((r rem) (exact-integer-sqrt (floor x)))) r))
              (exact (= (* q q) x))
              (root
               (cond
                 (exact (make-jbigdec q (+ k h)))
                 (exact-only (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException"
                                           "Computed square root not exact.")))
                 ;; where the root lies against q + 1/2 is where 4x lies against
                 ;; (2q+1)^2, handed to the rounding rule as a fraction of 4
                 (else
                  (let* ((c (- (* 4 x) (let ((o (+ (* 2 q) 1))) (* o o))))
                         (q2 (if (jbd-round-inc? q (cond ((< c 0) 1) ((= c 0) 2) (else 3)) 4 mode #f)
                                 (+ q 1) q))
                         (r (make-jbigdec q2 (+ k h))))
                    (if (> (jbd-digits q2) tp) (jbd-round-prec r tp mode) r)))))
              (pref (quotient s 2)))
         (if (= (jbigdec-scale root) pref)
             root
             ;; root.stripTrailingZeros().add(0 at the preferred scale, precision p)
             (let* ((r (jbd-strip-trailing-zeros root)) (rs (jbigdec-scale r)))
               (cond ((>= rs pref) r)
                     ((= p 0) (jbd-pad-to r pref))
                     (else (let ((pd (- p (jbd-precision r))) (sd (- pref rs)))
                             (jbd-pad-to r (if (>= pd sd) pref (+ rs pd)))))))))))))

;; A BigDecimal parameter's argument: Class.cast's refusal for another class,
;; since only an unresolved call gets here with one; nil is the method's own NPE.
;; NPE names the field or method the JDK's body reaches first through the
;; parameter, which differs by member and overload; the messages are built once.
(define (jbd-own-arg x) (jbd-arg x jbd-npe-scale-val))
(define (jbd-arg x npe)
  (cond ((jbigdec? x) x)
        ((jolt-nil? x) (throw-jvm 'NullPointerException npe))
        (else (jolt-reflect-cast-fail x "java.math.BigDecimal"))))
(define (jbd-npe-field field param)
  (string-append "Cannot read field \"" field "\" because \"" param "\" is null"))
(define (jbd-npe-call method param)
  (string-append "Cannot invoke \"java.math.BigDecimal." method "()\" because \"" param "\" is null"))
(define jbd-npe-scale-val (jbd-npe-field "scale" "val"))
(define jbd-npe-intCompact-augend (jbd-npe-field "intCompact" "augend"))
(define jbd-npe-intCompact-divisor (jbd-npe-field "intCompact" "divisor"))
(define jbd-npe-intCompact-subtrahend (jbd-npe-field "intCompact" "subtrahend"))
(define jbd-npe-intCompact-val (jbd-npe-field "intCompact" "val"))
(define jbd-npe-negate-subtrahend (jbd-npe-call "negate" "subtrahend"))
(define jbd-npe-scale-divisor (jbd-npe-field "scale" "divisor"))
(define jbd-npe-scale-multiplicand (jbd-npe-field "scale" "multiplicand"))
(define jbd-npe-signum-augend (jbd-npe-call "signum" "augend"))
(define jbd-npe-signum-divisor (jbd-npe-call "signum" "divisor"))
(define jbd-instance-members
  (list
   ;; --- scale and rounding ---------------------------------------------------
   (cons "scale" (lambda (b) (->num (jbigdec-scale b))))
   (cons "precision" (lambda (b) (->num (jbd-precision b))))
   (cons "unscaledValue" (lambda (b) (jbigdec-unscaled b)))
   (cons "signum" (lambda (b) (->num (let ((u (jbigdec-unscaled b))) (cond ((< u 0) -1) ((> u 0) 1) (else 0))))))
   (cons "setScale"
         (lambda (b n . rest)
           (jbd-set-scale b (jnum->exact n)
                          (if (null? rest) "UNNECESSARY" (jbd-rounding-mode (car rest))))))
   (cons "movePointLeft" (lambda (b n) (jbd-move-point b (jnum->exact n))))
   (cons "movePointRight" (lambda (b n) (jbd-move-point b (- (jnum->exact n)))))
   (cons "scaleByPowerOfTen"
         (lambda (b n) (make-jbigdec (jbigdec-unscaled b) (- (jbigdec-scale b) (jnum->exact n)))))
   (cons "stripTrailingZeros" jbd-strip-trailing-zeros)
   (cons "round" (lambda (b mc) (jbd-round-mc b (jbd-mc-arg mc))))
   (cons "ulp" (lambda (b) (make-jbigdec 1 (jbigdec-scale b))))
   ;; --- sign and arithmetic --------------------------------------------------
   ;; A method rounds only to a MathContext it is handed: *math-context* is
   ;; Clojure's (Numbers'), and (with-precision 2 (.add 1.234M 1M)) is 2.234M.
   (cons "negate" (case-lambda ((b) (jbd-negate b))
                               ((b mc) (jbd-round-mc (jbd-negate b) (jbd-mc-arg mc)))))
   (cons "abs" (case-lambda ((b) (if (< (jbigdec-unscaled b) 0) (jbd-negate b) b))
                            ((b mc) (jbd-round-mc (if (< (jbigdec-unscaled b) 0) (jbd-negate b) b)
                                                  (jbd-mc-arg mc)))))
   (cons "plus" (case-lambda ((b) b) ((b mc) (jbd-round-mc b (jbd-mc-arg mc)))))
   ;; The operand must be a BigDecimal, as the JVM's parameter is: a long, a
   ;; double or a ratio is the reflector's cast (a resolved call casts first,
   ;; records-interop.ss), not a value to convert.
   (cons "add" (case-lambda
                 ((b x) (jbd2+ b (jbd-arg x jbd-npe-intCompact-augend)))
                 ((b x mc)
                  (let ((mc (jbd-mc-arg mc)))
                    (jbd-add/mc b (jbd-arg x (if (= 0 (jbd-mc-precision mc))
                                                 jbd-npe-intCompact-augend
                                                 jbd-npe-signum-augend))
                                mc)))))
   (cons "subtract" (case-lambda
                      ((b x) (jbd2- b (jbd-arg x jbd-npe-intCompact-subtrahend)))
                      ((b x mc) (jbd-add/mc b (jbd-negate (jbd-arg x jbd-npe-negate-subtrahend))
                                            (jbd-mc-arg mc)))))
   (cons "multiply" (case-lambda
                      ((b x) (jbd2* b (jbd-arg x jbd-npe-scale-multiplicand)))
                      ((b x mc) (jbd-round-mc (jbd2* b (jbd-arg x jbd-npe-scale-multiplicand))
                                              (jbd-mc-arg mc)))))
   (cons "divide" (lambda (b . args) (jbd-divide b args)))
   (cons "remainder" (case-lambda
                       ((b x) (jbd-rem-method b (jbd-arg x jbd-npe-scale-divisor) #f))
                       ((b x mc) (jbd-rem-method b (jbd-arg x jbd-npe-intCompact-val)
                                                 (jbd-mc-or-exact (jbd-mc-arg mc))))))
   (cons "divideToIntegralValue"
         (case-lambda ((b x) (jbd-int-quot-method b (jbd-arg x jbd-npe-scale-divisor) #f))
                      ((b x mc) (jbd-int-quot-method b (jbd-arg x jbd-npe-intCompact-val)
                                                     (jbd-mc-or-exact (jbd-mc-arg mc))))))
   (cons "divideAndRemainder"
         (case-lambda ((b x) (jbd-quot-rem-array b (jbd-arg x jbd-npe-scale-divisor) #f))
                      ((b x mc) (jbd-quot-rem-array b (jbd-arg x jbd-npe-intCompact-val)
                                                    (jbd-mc-or-exact (jbd-mc-arg mc))))))
   (cons "pow" (case-lambda ((b n) (jbd-pow b n))
                            ((b n mc) (jbd-pow/mc b n (jbd-mc-arg mc)))))
   (cons "sqrt" (lambda (b mc)
                  (if (jolt-nil? mc)
                      (throw-jvm 'NullPointerException
                                 "Cannot invoke \"java.math.MathContext.getPrecision()\" because \"mc\" is null")
                      (jbd-sqrt/mc b (jbd-mc-arg mc)))))
   ;; min/max(BigDecimal), like compareTo below: another class is the
   ;; reflector's cast (a resolved call casts first), nil the method's NPE. Two
   ;; values that differ only in scale answer the receiver, not Numbers' second.
   (cons "min" (lambda (b x) (let ((v (jbd-coerce (jbd-own-arg x)))) (if (<= (jbd-compare2 b v) 0) b v))))
   (cons "max" (lambda (b x) (let ((v (jbd-coerce (jbd-own-arg x)))) (if (>= (jbd-compare2 b v) 0) b v))))
   ;; --- comparison, conversion, identity ------------------------------------
   ;; compareTo(BigDecimal): a resolved call casts first (records-interop.ss
   ;; jolt-checkcast), so another class here is the reflector's cast; nil is
   ;; still the method's NullPointerException
   (cons "compareTo" (lambda (b x) (->num (jbd-compare2 b (jbd-coerce (jbd-own-arg x))))))
   ;; The JDK pair, scale-sensitive: (.equals 1.5M 1.50M) is false and the two
   ;; hash apart, while = and hash (jbigdec=?, jbigdec-hasheq) compare by value.
   ;; The members keep the JDK's contract with each other, as the operators keep
   ;; Clojure's.
   (cons "equals" (lambda (b x) (jbigdec-java-equals? b x)))
   (cons "hashCode" (lambda (b) (->num (jbigdec-java-hashcode b))))
   (cons "toBigInteger" jbd->integer)
   (cons "toBigIntegerExact" jbd->integer-exact)
   (cons "longValue" jbd->long)
   (cons "intValue" (jbd-narrow 32))
   (cons "shortValue" (jbd-narrow 16))
   (cons "byteValue" (jbd-narrow 8))
   (cons "longValueExact" (jbd-narrow-exact 64))
   (cons "intValueExact" (jbd-narrow-exact 32))
   (cons "shortValueExact" (jbd-narrow-exact 16))
   (cons "byteValueExact" (jbd-narrow-exact 8))
   (cons "doubleValue" jbigdec->flonum)
   (cons "floatValue" jolt-unchecked-float)
   (cons "toString" jbigdec->string)
   (cons "toPlainString" jbd->plain-string)))

(define jbd-instance-tbl (make-hashtable string-hash string=?))
(for-each (lambda (p) (hashtable-set! jbd-instance-tbl (car p) (cdr p))) jbd-instance-members)

(register-method-arm! arm-priority-bigdec
  (lambda (obj method-name rest-args)
    (if (jbigdec? obj)
        (let ((f (hashtable-ref jbd-instance-tbl method-name #f)))
          (if f
              (apply f obj (if (jolt-nil? rest-args) '() (seq->list rest-args)))
              'pass))
        'pass)))

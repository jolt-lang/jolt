;; biginteger.ss -- java.math.BigInteger: its constructors, statics and methods.
;;
;; jolt has one integer type, Chez's exact integer, so a BigInteger is an integer like
;; any other: its class is Long's or BigInt's by its size, and what these methods take
;; and answer is that integer. A Long therefore has them too, where the JVM's does not.

;; ---- constructors --------------------------------------------------------------------
;; (BigInteger. s) | (BigInteger. s radix) — parse a string in the given radix
;; (default 10). tools.reader's integer parser builds (BigInteger. digits radix).
;; (BigInteger. signum magnitude-bytes) is another JVM constructor: an unsigned
;; big-endian magnitude with an explicit sign, which is how a digest is turned into
;; a number before hex-formatting it (Selmer's {{ x|hash:"md5" }} filter does
;; (format "%032x" (BigInteger. 1 bs))). Each byte contributes its UNSIGNED value,
;; so the sign of jolt's signed byte array does not leak into the result.
(define (bigint-magnitude bytes off len)
  (check-from-index-size off len (ja-len bytes) #f)
  ;; by halves: a byte at a time copies the whole number for each
  (let convert ((off off) (len len))
    (if (fx<=? len 64)
        (let ((end (fx+ off len)))
          (let loop ((i off) (acc 0))
            (if (fx>=? i end)
                acc
                (loop (fx+ i 1)
                      (+ (* acc 256) (bitwise-and (jnum->exact (ja-ref bytes i)) #xFF))))))
        (let ((lo (fxsrl len 1)))
          (bitwise-ior (bitwise-arithmetic-shift-left (convert off (fx- len lo)) (fx* 8 lo))
                       (convert (fx+ off (fx- len lo)) lo))))))
(define (bigint-nfe msg) (throw-jvm 'NumberFormatException msg))
(define (bigint-from-magnitude signum bytes off len)
  (let ((mag (bigint-magnitude bytes off len)) (signum (sr-int-arg signum)))
    (unless (<= -1 signum 1) (bigint-nfe "Invalid signum value"))
    (when (and (eqv? signum 0) (not (eqv? mag 0))) (bigint-nfe "signum-magnitude mismatch"))
    (* signum mag)))
;; the bytes as a big-endian two's-complement number
(define (bigint-from-bytes bytes off len)
  (when (eqv? (ja-len bytes) 0) (bigint-nfe "Zero length BigInteger"))
  (let ((mag (bigint-magnitude bytes off len)))
    (if (and (> len 0) (logbit? (- (* 8 len) 1) mag)) (- mag (expt 256 len)) mag)))
;; BigInteger.randomBits: NBITS bits out of rnd.nextBytes
(define (bigint-random nbits rnd)
  (when (< nbits 0) (throw-jvm 'IllegalArgumentException "numBits must be non-negative"))
  (let* ((n (quotient (+ nbits 7) 8)) (ba (na-byte-array (make-bytevector n 0))))
    (record-method-dispatch rnd "nextBytes" (jolt-list ba))
    (bitwise-and (bigint-magnitude ba 0 n) (- (expt 2 nbits) 1))))
;; A prime of exactly NBITS bits, by Miller-Rabin over the first 40 primes
;; whatever certainty was asked for.
(define bigint-small-primes
  '(2 3 5 7 11 13 17 19 23 29 31 37 41 43 47 53 59 61 67 71 73 79 83 89 97 101 103 107 109 113
    127 131 137 139 149 151 157 163 167 173))
(define (bigint-mod-expt b e m)
  (let loop ((b (modulo b m)) (e e) (r 1))
    (if (eqv? e 0)
        r
        (loop (modulo (* b b) m) (bitwise-arithmetic-shift-right e 1)
              (if (odd? e) (modulo (* r b) m) r)))))
(define (bigint-prime? n)
  (cond ((memv n bigint-small-primes) #t)
        ((or (< n 2) (exists (lambda (p) (eqv? 0 (modulo n p))) bigint-small-primes)) #f)
        (else
         (let split ((d (- n 1)) (s 0))
           (if (even? d)
               (split (quotient d 2) (+ s 1))
               (for-all (lambda (a)
                          (let ((x (bigint-mod-expt a d n)))
                            (or (eqv? x 1)
                                (let loop ((x x) (i 1))
                                  (or (eqv? x (- n 1))
                                      (and (< i s) (loop (modulo (* x x) n) (+ i 1))))))))
                        bigint-small-primes))))))
(define (bigint-random-prime nbits rnd)
  (when (< nbits 2) (throw-jvm 'ArithmeticException "bitLength < 2"))
  (let ((top (expt 2 (- nbits 1))))
    (let loop ()
      (let* ((x (bitwise-ior top (bigint-random nbits rnd)))
             (x (if (> nbits 2) (bitwise-ior x 1) x)))
        (if (bigint-prime? x) x (loop))))))
;; The overload the arguments' classes pick, as the reflector does.
(define bigint-ctor
  (let* ((none (lambda () (throw-no-ctor "java.math.BigInteger")))
         (text? (lambda (x) (or (string? x) (jolt-nil? x))))
         (random-sym (jolt-symbol #f "java.util.Random"))
         (random? (lambda (x) (jolt-truthy? (instance-check random-sym x)))))
    (case-lambda
      ((a)
       (cond ((text? a) (parse-int-or-throw a 10 "big"))
             ((byte-array-arg? a) (bigint-from-bytes a 0 (ja-len a)))
             (else (none))))
      ((a b)
       (cond ((and (text? a) (ctor-int-arg? b)) (parse-int-or-throw a (sr-int-arg b) "big"))
             ((and (ctor-int-arg? a) (byte-array-arg? b)) (bigint-from-magnitude a b 0 (ja-len b)))
             ((and (ctor-int-arg? a) (random? b)) (bigint-random (sr-int-arg a) b))
             (else (none))))
      ((a b c)
       (cond ((and (byte-array-arg? a) (ctor-int-arg? b) (ctor-int-arg? c))
              (bigint-from-bytes a (sr-int-arg b) (sr-int-arg c)))
             ((and (ctor-int-arg? a) (ctor-int-arg? b) (random? c)) (bigint-random-prime (sr-int-arg a) c))
             (else (none))))
      ((a b c d)
       (if (and (ctor-int-arg? a) (byte-array-arg? b) (ctor-int-arg? c) (ctor-int-arg? d))
           (bigint-from-magnitude a b (sr-int-arg c) (sr-int-arg d))
           (none)))
      (_ (none)))))

;; ---- arguments -----------------------------------------------------------------------
;; A BigInteger parameter: nil fails in the method, by the field it reads first (NPE is
;; that message), and any other value of another class is the reflector's cast.
(define (bigint-arg x npe)
  (cond ((and (number? x) (exact? x) (integer? x)) x)
        ((number-proxy-big-integer? x) (reify-delegate x))
        (else (jolt-reflect-cast-fail x "java.math.BigInteger" npe))))
(define (bigint-npe-field field param)
  (string-append "Cannot read field \"" field "\" because \"" param "\" is null"))
(define bigint-npe-signum (bigint-npe-field "signum" "val"))
(define bigint-npe-mag (bigint-npe-field "mag" "val"))
(define bigint-npe-modulus (bigint-npe-field "signum" "m"))
(define bigint-npe-bits
  "Cannot invoke \"java.math.BigInteger.intLength()\" because \"val\" is null")
(define (bigint-arith-throw msg) (throw-jvm 'ArithmeticException msg))
(define (bigint-divisor x)
  (let ((d (bigint-arg x bigint-npe-mag)))
    (when (eqv? d 0) (bigint-arith-throw "BigInteger divide by zero"))
    d))
(define (bigint-modulus x)
  (let ((m (bigint-arg x bigint-npe-modulus)))
    (unless (> m 0) (bigint-arith-throw "BigInteger: modulus not positive"))
    m))
(define (bigint-bit-address x)
  (let ((i (jolt-box-int x)))
    (when (< i 0) (bigint-arith-throw "Negative bit address"))
    i))

;; ---- arithmetic ----------------------------------------------------------------------
(define (bigint-pair a b) (make-jolt-array (vector a b) "java.math.BigInteger"))
(define (bigint-pow n e)
  (let ((e (jolt-box-int e)))
    (when (< e 0) (bigint-arith-throw "Negative exponent"))
    (expt n e)))
;; Euclid's algorithm, with the coefficient of A alone
(define (bigint-mod-inverse a m)
  (let loop ((r0 m) (r1 (modulo a m)) (t0 0) (t1 1))
    (cond ((eqv? r1 0)
           (unless (eqv? r0 1) (bigint-arith-throw "BigInteger not invertible."))
           (modulo t0 m))
          (else (let ((q (quotient r0 r1)))
                  (loop r1 (- r0 (* q r1)) t1 (- t0 (* q t1))))))))
(define (bigint-mod-pow n e m)
  (let ((e (bigint-arg e (bigint-npe-field "signum" "exponent"))) (m (bigint-modulus m)))
    (cond ((eqv? m 1) 0)
          ((< e 0) (bigint-mod-expt (bigint-mod-inverse n m) (- e) m))
          (else (bigint-mod-expt n e m)))))
(define (bigint-sqrt n k)
  (when (< n 0) (bigint-arith-throw "Negative BigInteger"))
  (call-with-values (lambda () (exact-integer-sqrt n)) k))
(define (bigint-next-prime n)
  (when (< n 0) (bigint-arith-throw (string-append "start < 0: " (number->string n))))
  (if (< n 2)
      2
      (let loop ((x (if (even? n) (+ n 1) (+ n 2))))
        (if (bigint-prime? x) x (loop (+ x 2))))))

;; ---- bits and bytes ------------------------------------------------------------------
;; N shifted left by BY, to the right when it is negative
(define (bigint-shift n by) (bitwise-arithmetic-shift n by))
;; the bits that differ from the sign
(define (bigint-bit-count n) (bitwise-bit-count (if (< n 0) (bitwise-not n) n)))
;; big-endian two's complement, in as few bytes as hold the sign
(define (bigint->bytes n)
  (let* ((len (+ (quotient (integer-length n) 8) 1)) (bv (make-bytevector len)))
    ;; by halves, as bigint-magnitude reads them
    (let fill ((n n) (off 0) (len len))
      (if (fx<=? len 64)
          (let loop ((i (fx+ off (fx- len 1))) (n n))
            (when (fx>=? i off)
              (bytevector-u8-set! bv i (bitwise-and n #xFF))
              (loop (fx- i 1) (bitwise-arithmetic-shift-right n 8))))
          (let ((lo (fxsrl len 1)))
            (fill (bitwise-arithmetic-shift-right n (fx* 8 lo)) off (fx- len lo))
            (fill (bitwise-bit-field n 0 (fx* 8 lo)) (fx+ off (fx- len lo)) lo))))
    (na-byte-array bv)))
(define (bigint-exact n bits kind)
  (unless (< (integer-length n) bits)
    (bigint-arith-throw (string-append "BigInteger out of " kind " range")))
  n)

;; ---- the members ---------------------------------------------------------------------
;; (name arities expr): a method of an exact integer N given the list ARGS, a member of
;; number-method-tbl. A double and a Ratio have none of them.
(define-syntax define-integer-methods
  (syntax-rules ()
    ((_ (n args) (name (arity ...) expr) ...)
     (begin
       (begin
         (hashtable-set! number-method-arities name (number-arity-mask '(arity ...)))
         (hashtable-set! number-method-tbl name
           (lambda (n args) (if (num-exact-integer? n) expr (dispatch-miss n name args)))))
       ...))))
(define-integer-methods (n args)
  ("negate" (0) (- n))
  ("abs" (0) (abs n))
  ("signum" (0) (cond ((> n 0) 1) ((< n 0) -1) (else 0)))
  ("add" (1) (+ n (bigint-arg (car args) bigint-npe-signum)))
  ("subtract" (1) (- n (bigint-arg (car args) bigint-npe-signum)))
  ("multiply" (1) (* n (bigint-arg (car args) bigint-npe-signum)))
  ("parallelMultiply" (1) (* n (bigint-arg (car args) bigint-npe-signum)))
  ("divide" (1) (quotient n (bigint-divisor (car args))))
  ("remainder" (1) (remainder n (bigint-divisor (car args))))
  ("divideAndRemainder" (1)
   (let ((d (bigint-divisor (car args)))) (bigint-pair (quotient n d) (remainder n d))))
  ("mod" (1) (modulo n (bigint-modulus (car args))))
  ("modPow" (2) (bigint-mod-pow n (car args) (cadr args)))
  ("modInverse" (1)
   (let ((m (bigint-modulus (car args)))) (if (eqv? m 1) 0 (bigint-mod-inverse n m))))
  ("pow" (1) (bigint-pow n (car args)))
  ("gcd" (1) (gcd n (bigint-arg (car args) bigint-npe-signum)))
  ("sqrt" (0) (bigint-sqrt n (lambda (s r) s)))
  ("sqrtAndRemainder" (0) (bigint-sqrt n bigint-pair))
  ("min" (1) (min n (bigint-arg (car args) bigint-npe-signum)))
  ("max" (1) (max n (bigint-arg (car args) bigint-npe-signum)))
  ("isProbablePrime" (1)
   (or (<= (jolt-box-int (car args)) 0) (bigint-prime? (abs n))))
  ("nextProbablePrime" (0) (bigint-next-prime n))
  ("and" (1) (bitwise-and n (bigint-arg (car args) bigint-npe-bits)))
  ("or" (1) (bitwise-ior n (bigint-arg (car args) bigint-npe-bits)))
  ("xor" (1) (bitwise-xor n (bigint-arg (car args) bigint-npe-bits)))
  ("andNot" (1) (bitwise-and n (bitwise-not (bigint-arg (car args) bigint-npe-bits))))
  ("not" (0) (bitwise-not n))
  ("shiftLeft" (1) (bigint-shift n (jolt-box-int (car args))))
  ("shiftRight" (1) (bigint-shift n (- (jolt-box-int (car args)))))
  ("testBit" (1) (bitwise-bit-set? n (bigint-bit-address (car args))))
  ("setBit" (1) (bitwise-copy-bit n (bigint-bit-address (car args)) 1))
  ("clearBit" (1) (bitwise-copy-bit n (bigint-bit-address (car args)) 0))
  ("flipBit" (1) (bitwise-xor n (bitwise-arithmetic-shift-left 1 (bigint-bit-address (car args)))))
  ("getLowestSetBit" (0) (bitwise-first-bit-set n))
  ("bitLength" (0) (integer-length n))
  ("bitCount" (0) (bigint-bit-count n))
  ("toByteArray" (0) (bigint->bytes n))
  ("longValueExact" (0) (bigint-exact n 64 "long"))
  ("intValueExact" (0) (bigint-exact n 32 "int"))
  ("shortValueExact" (0) (bigint-exact n 16 "short"))
  ("byteValueExact" (0) (bigint-exact n 8 "byte"))
  ;; clojure.lang.BigInt's own
  ("toBigInteger" (0) n)
  ("toBigDecimal" (0) (jolt-bigdec n))
  ("quotient" (1) (quotient n (bigint-divisor (car args))))
  ("lt" (1) (< n (bigint-arg (car args) bigint-npe-signum))))

(define bigint-statics
  (list (cons "ZERO" 0) (cons "ONE" 1) (cons "TWO" 2) (cons "TEN" 10)
        (cons "valueOf" (lambda (n) (jolt-unbox-long n)))
        (cons "probablePrime"
              (lambda (bits rnd)
                (when (jolt-nil? rnd)
                  (throw-jvm 'NullPointerException
                             "Cannot invoke \"java.util.Random.nextInt()\" because \"rnd\" is null"))
                (bigint-random-prime (jolt-box-int bits) rnd)))))
(for-each (lambda (name)
            (register-class-ctor! name bigint-ctor)
            (register-class-statics! name bigint-statics))
          '("BigInteger" "java.math.BigInteger"))

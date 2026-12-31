;; clojure.math and java.lang.Math — one implementation for both, over the
;; host's numeric procedures. Portable: R7RS arithmetic plus jolt's own runtime
;; names, so the Chez and Gambit hosts include the same file.
;;
;; clojure.math is registered as native bindings, NOT a .clj file — so there's no
;; source tier to emit. The def-var! shims here back each clojure.math fn. The
;; analyzer knows the clojure.math ns exists, so a ref like clojure.math/sqrt
;; lowers to a var-deref; these cells back it at runtime.
;;
;; Every clojure.math result is a double (inputs arrive as flonums; the host's
;; sqrt/sin/expt/... return flonums for flonum args). Semantics match
;; Clojure 1.11 clojure.math: round = floor(x+0.5), rint = round-half-even,
;; floor/ceil/floor-div return doubles, to-degrees/to-radians via PI.

;; clojure.math's PI/E are java.lang.Math's, which the JDK defines as compile-time
;; double literals — not the host libm's atan(1)/exp(1). Pinned as literals so a
;; host whose libm rounds exp(1) one ulp high (bionic's) still answers the JVM's
;; value. java.lang.Math's PI and E below are these.
(define jolt-math-pi 3.141592653589793)
(define jolt-math-e 2.718281828459045)

;; Math.cbrt is fdlibm's cbrt (the JDK's FdLibm.Cbrt), ported over the high
;; word of the double so every host answers the JVM's digits. The host libm's
;; pow does not: bionic's pow(2.5, 1/3) lands one ulp from glibc's and the
;; JVM's, and with 1/3 already rounded a tiny input drifts further. fdlibm is
;; itself not always correctly rounded (cbrt 2.5 is one ulp low), and that is
;; the answer the JVM gives.
(define (cbrt-with-hi x h)                          ; the subnormal path keeps the low word
  (sa-bits->flonum (+ (* h 4294967296) (bitwise-and (sa-flonum->bits x) #xffffffff))))
(define (jolt-math-cbrt x)
  (let* ((x (exact->inexact x))
         (hx0 (sa-flonum-hi32 x))
         (sign (bitwise-and hx0 #x80000000))
         (hx (bitwise-xor hx0 sign)))
    (cond
      ((>= hx #x7ff00000) (fl+ x x))                       ; NaN, Inf
      ((fl= x 0.0) x)                                     ; +-0
      (else
       (let* ((x (flabs x))
              (t (if (< hx #x00100000)                      ; subnormal
                     (let ((t (fl* 18014398509481984.0 x))) ; 2^54
                       (cbrt-with-hi t (+ (quotient (sa-flonum-hi32 t) 3) 696219795)))
                     (sa-hi32->flonum (+ (quotient hx 3) 715094163))))
              (r (fl/ (fl* t t) x))
              (s (fl+ 5.42857142857142815906e-01 (fl* r t)))
              (t (fl* t (fl+ 3.57142857142857150787e-01
                             (fl/ 1.60714285714285720630e+00
                                  (fl+ s 1.41428571428571436819e+00
                                       (fl/ -7.05306122448979611050e-01 s))))))
              ;; chop t to 20 bits and make it larger than cbrt(x)
              (t (sa-hi32->flonum (+ (sa-flonum-hi32 t) 1)))
              (s (fl* t t))
              (r (fl/ x s))
              (w (fl+ t t))
              (r (fl/ (fl- r t) (fl+ w r)))
              (t (fl+ t (fl* t r))))
         (if (= sign 0) t (fl- t)))))))

;; java.lang.Math.round(double) -> long: NaN->0, +Inf->Long/MAX_VALUE, -Inf->
;; Long/MIN_VALUE, out-of-long-range saturates, and the greatest double below 0.5
;; (0.49999999999999994) rounds to 0 — its x+0.5 sums to exactly 1.0. Else (long)
;; floor(x + 0.5). clojure.math/round and Math/round both route here.
(define jolt-math-long-max 9223372036854775807)
(define jolt-math-long-min -9223372036854775808)
(define (jolt-math-round x)
  (let ((d (if (and (number? x) (real? x)) (exact->inexact x) x)))
    (cond
      ((nan? d) 0)
      ((infinite? d) (if (fl> d 0.0) jolt-math-long-max jolt-math-long-min))
      ;; 0.49999999999999994: largest double < 0.5, whose +0.5 rounds up to 1.0
      ((and (fl< d 0.5) (fl>= (fl+ d 0.5) 1.0)) 0)
      (else
       (let ((r (floor (+ d 0.5))))
         (cond ((> r jolt-math-long-max) jolt-math-long-max)
               ((< r jolt-math-long-min) jolt-math-long-min)
               (else (exact r))))))))
;; JDK 21 multiplies by one rounded constant; dividing pi*d by 180 rounds twice
(define (jolt-math-to-degrees r) (fl* (exact->inexact r) 57.29577951308232))
(define (jolt-math-to-radians d) (fl* (exact->inexact d) 0.017453292519943295))
;; java.lang.Math.hypot is fdlibm's e_hypot.c (the JDK's FdLibm.Hypot), ported
;; so it answers the JVM's digits: within one ulp, and not always the nearest
;; double. With a >= b >= 0 it is sqrt(a^2 + b^2), where the larger product is
;; split at the high word of a double so that little of it is lost to rounding;
;; a^2 when a > 2b, else 2ab + (a-b)^2. Both are scaled by a power of two first
;; when a square would overflow or underflow, and a b under 2^-60 of a adds
;; nothing. Inf if either is Inf, even beside a NaN.
(define (hypot-medium a b ha hb)                    ; HA, HB: the high words of a, b
  (let ((w (fl- a b)))
    (if (fl> w b)
        (let* ((t1 (sa-hi32->flonum ha)) (t2 (fl- a t1)))
          (flsqrt (fl- (fl* t1 t1) (fl- (fl* b (fl- b)) (fl* t2 (fl+ a t1))))))
        (let* ((a (fl+ a a))
               (y1 (sa-hi32->flonum hb)) (y2 (fl- b y1))
               (t1 (sa-hi32->flonum (+ ha #x00100000))) (t2 (fl- a t1)))
          (flsqrt (fl- (fl* t1 y1) (fl- (fl* w (fl- w)) (fl+ (fl* t1 y2) (fl* t2 b)))))))))
(define hypot-2^600 (inexact (expt 2 600)))
(define hypot-2^-600 (inexact (expt 2 -600)))
(define (hypot-scaled a b by back)
  (let ((a (fl* a by)) (b (fl* b by)))
    (fl* back (hypot-medium a b (sa-flonum-hi32 a) (sa-flonum-hi32 b)))))
(define (jolt-math-hypot x y)
  (let* ((x (flabs (if (flonum? x) x (inexact x))))
         (y (flabs (if (flonum? y) y (inexact y))))
         (a (if (fl> y x) y x))
         (b (if (fl> y x) x y)))
    (cond
      ((or (fl= x +inf.0) (fl= y +inf.0)) +inf.0)
      ((or (nan? x) (nan? y)) +nan.0)
      (else
       (let ((ha (sa-flonum-hi32 a)) (hb (sa-flonum-hi32 b)))
         (cond
           ((> (- ha hb) #x3c00000) (fl+ a b))
           ((fl> a 3.273390607896142e150) (hypot-scaled a b hypot-2^-600 hypot-2^600)) ; 2^500
           ((fl>= b 3.054936363499605e-151) (hypot-medium a b ha hb))                  ; 2^-500
           ((fl= b 0.0) a)
           ;; b subnormal: fdlibm splits by the unscaled high words, which come to
           ;; nothing beside the scaled values
           ((fl< b 2.2250738585072014e-308)
            (fl* 2.2250738585072014e-308
                 (hypot-medium (fl* a 4.49423283715579e307) (fl* b 4.49423283715579e307) 0 0)))
           (else (hypot-scaled a b hypot-2^600 hypot-2^-600))))))))
;; java.lang.Math.expm1, fdlibm's s_expm1.c (what StrictMath runs), so it
;; answers the JVM's bits; the old Taylor series was up to 4 ulps off for
;; |x| < 0.5. Reduce x = k*ln2 + r (hi - lo, c the rounding of that), take
;; expm1(r) from a rational approximation, then scale by 2^k. The thresholds are
;; fdlibm's high-word tests as doubles: 56*ln2 (below it, -1.0), 0.5*ln2 (k=0),
;; 1.5*ln2 (k=±1), 2^-54 (x itself). +Inf->+Inf, -Inf->-1.0, NaN->NaN, a zero is
;; itself.
(define (jolt-math-expm1 x)
  (let* ((x (if (flonum? x) x (inexact x)))
         (y (flabs x))
         (neg (fl< x 0.0)))
    (cond
      ((nan? x) x)
      ((fl= x +inf.0) x)
      ((fl= x -inf.0) -1.0)
      ((fl> x 709.782712893384) +inf.0)
      ((and neg (fl>= y 38.81622314453125)) -1.0)
      ((fl< y 5.551115123125783e-17) x)
      (else
       (let*-values
           (((k hi lo)
             (cond
               ((fl< y 0.3465735912322998) (values 0 x 0.0))
               ((fl< y 1.0397205352783203)
                (if neg
                    (values -1 (fl+ x 6.93147180369123816490e-01) -1.90821492927058770002e-10)
                    (values 1 (fl- x 6.93147180369123816490e-01) 1.90821492927058770002e-10)))
               (else
                (let* ((k (exact (truncate (fl+ (fl* 1.44269504088896338700e+00 x) (if neg -0.5 0.5)))))
                       (t (inexact k)))
                  (values k (fl- x (fl* t 6.93147180369123816490e-01))
                          (fl* t 1.90821492927058770002e-10))))))
            ((r) (fl- hi lo))
            ((c) (if (= k 0) 0.0 (fl- (fl- hi r) lo)))
            ((hfx) (fl* 0.5 r))
            ((hxs) (fl* r hfx))
            ((r1) (fl+ 1.0 (fl* hxs (fl+ -3.33333333333331316428e-02
                    (fl* hxs (fl+ 1.58730158725481460165e-03
                      (fl* hxs (fl+ -7.93650757867487942473e-05
                        (fl* hxs (fl+ 4.00821782732936239552e-06
                          (fl* hxs -2.01099218183624371326e-07)))))))))))
            ((t) (fl- 3.0 (fl* r1 hfx)))
            ((e) (fl* hxs (fl/ (fl- r1 t) (fl- 6.0 (fl* r t))))))
         (if (= k 0)
             (fl- r (fl- (fl* r e) hxs))
             (let ((e (fl- (fl- (fl* r (fl- e c)) c) hxs)))
               (cond
                 ((= k -1) (fl- (fl* 0.5 (fl- r e)) 0.5))
                 ((= k 1) (if (fl< r -0.25)
                              (fl* -2.0 (fl- e (fl+ r 0.5)))
                              (fl+ 1.0 (fl* 2.0 (fl- r e)))))
                 ((or (<= k -2) (> k 56))
                  (let ((y (fl- 1.0 (fl- e r))))
                    (fl- (if (= k 1024)
                             (fl* (fl* y 2.0) (inexact (expt 2 1023)))
                             (fl* y (inexact (expt 2 k))))
                         1.0)))
                 ((< k 20)
                  (fl* (fl- (fl- 1.0 (inexact (expt 2 (- k)))) (fl- e r)) (inexact (expt 2 k))))
                 (else
                  (fl* (fl+ (fl- r (fl+ e (inexact (expt 2 (- k))))) 1.0) (inexact (expt 2 k))))))))))))
;; java.lang.Math.log1p is fdlibm's s_log1p.c (StrictMath.log1p), ported over
;; the high word like cbrt above so every host answers the JVM's bits. Going
;; through the host's log did not: bionic's log is an ulp from glibc's and
;; macOS's, so log1p 0.64 came out one ulp off on Android. Reduce 1+x to
;; 2^k * (1+f) with sqrt(2)/2 < 1+f < sqrt(2), keep c, the rounding error of
;; 1+x, then log(1+f) = f - s*(f - R) for s = f/(2+f) and R a polynomial in s^2.
;; log1p(-1)->-Inf, log1p(<-1)->NaN, +Inf->+Inf, NaN->NaN, and a zero is itself,
;; so -0.0 keeps its sign.
(define (jolt-math-log1p x)
  (let* ((x (if (flonum? x) x (inexact x)))
         (hxu (sa-flonum-hi32 x))
         (hx (if (>= hxu #x80000000) (- hxu #x100000000) hxu))   ; fdlibm's signed int
         (ax (bitwise-and hxu #x7fffffff)))
    (cond
      ((nan? x) x)
      ((and (< hx #x3FDA827A) (>= ax #x3ff00000))               ; x <= -1
       (if (fl= x -1.0) -inf.0 +nan.0))
      ((and (< hx #x3FDA827A) (< ax #x3e200000))                ; |x| < 2^-29
       (if (< ax #x3c900000) x (fl- x (fl* (fl* x x) 0.5))))
      ((>= hx #x7ff00000) (fl+ x x))                            ; +Inf
      (else
       (let*-values
           (((k f c hu)
             (if (and (< hx #x3FDA827A) (or (> hx 0) (<= hx (- #xbfd2bec3 #x100000000))))
                 (values 0 x 0.0 1)                             ; -0.2929 < x < 0.41422
                 (let*-values
                     (((u c) (if (< hx #x43400000)
                                 (let* ((u (fl+ 1.0 x))
                                        (k (- (bitwise-arithmetic-shift-right (sa-flonum-hi32 u) 20) 1023)))
                                   (values u (fl/ (if (> k 0) (fl- 1.0 (fl- u x)) (fl- x (fl- u 1.0))) u)))
                                 (values x 0.0)))
                      ((hu0) (sa-flonum-hi32 u))
                      ((k) (- (bitwise-arithmetic-shift-right hu0 20) 1023))
                      ((hu) (bitwise-and hu0 #x000fffff)))
                   (if (< hu #x6a09e)
                       (values k (fl- (cbrt-with-hi u (bitwise-ior hu #x3ff00000)) 1.0) c hu)
                       (values (+ k 1) (fl- (cbrt-with-hi u (bitwise-ior hu #x3fe00000)) 1.0) c
                               (bitwise-arithmetic-shift-right (- #x00100000 hu) 2))))))
            ((ln2-hi) 6.93147180369123816490e-01)
            ((ln2-lo) 1.90821492927058770002e-10)
            ((dk) (inexact k))
            ((hfsq) (fl* (fl* 0.5 f) f)))
         (if (= hu 0)                                           ; |f| < 2^-20
             (if (fl= f 0.0)
                 (if (= k 0) 0.0 (fl+ (fl* dk ln2-hi) (fl+ c (fl* dk ln2-lo))))
                 (let ((r (fl* hfsq (fl- 1.0 (fl* 0.66666666666666666 f)))))
                   (if (= k 0)
                       (fl- f r)
                       (fl- (fl* dk ln2-hi) (fl- (fl- r (fl+ (fl* dk ln2-lo) c)) f)))))
             (let* ((s (fl/ f (fl+ 2.0 f)))
                    (z (fl* s s))
                    (r (fl* z (fl+ 6.666666666666735130e-01
                               (fl* z (fl+ 3.999999999940941908e-01
                                (fl* z (fl+ 2.857142874366239149e-01
                                 (fl* z (fl+ 2.222219843214978396e-01
                                  (fl* z (fl+ 1.818357216161805012e-01
                                   (fl* z (fl+ 1.531383769920937332e-01
                                    (fl* z 1.479819860511658591e-01)))))))))))))))
               (if (= k 0)
                   (fl- f (fl- hfsq (fl* s (fl+ hfsq r))))
                   (fl- (fl* dk ln2-hi)
                        (fl- (fl- hfsq (fl+ (fl* s (fl+ hfsq r)) (fl+ (fl* dk ln2-lo) c))) f))))))))))
;; floor-div/floor-mod take ^long args and return a long. Coerce each operand
;; toward zero (Java's ^long cast) so a double like 7.0 becomes 7, then compute
;; on exact integers so the result is a long, not a double.
(define (jolt-math-floor-div a b)
  (let ((a (exact-long a)) (b (exact-long b)))
    (if (eqv? b 0) (jolt-l-div0-throw) (floor (/ a b)))))
(define (jolt-math-floor-mod a b)
  (let ((a (exact-long a)) (b (exact-long b)))
    (if (eqv? b 0) (jolt-l-div0-throw) (- a (* b (floor (/ a b)))))))

;; --- IEEE 754 bit-level ops ---------------------------------------------------
;; The JDK defines copySign/nextUp/nextDown/nextAfter/ulp/getExponent on the raw
;; bit pattern, so -0.0 keeps its sign and a step is exactly one representable
;; double. The pattern comes from the host (sa-flonum->bits): an unsigned 64-bit
;; integer, sign bit on top, 11 exponent bits, 52 mantissa bits. For a negative
;; double a larger pattern is a larger magnitude. A NaN reads as the JVM's
;; canonical one, as doubleToLongBits answers it; dbl->raw-bits keeps its sign
;; and payload, as doubleToRawLongBits does (a flonum carries both through
;; every move and the host's bit cast).
(define dbl-sign-bit (expt 2 63))
(define dbl-mant-unit (expt 2 52))
(define dbl-min-value 4.9406564584124654e-324)
(define (dbl-negative? x) (or (< x 0.0) (eqv? x -0.0)))
;; e with 2^e <= m < 2^(e+1), for an exact positive rational m
(define (dbl-binary-exponent m)
  (let loop ((e (exact (floor (log (inexact m) 2)))))
    (cond ((> (expt 2 e) m) (loop (- e 1)))
          ((<= (expt 2 (+ e 1)) m) (loop (+ e 1)))
          (else e))))
(define (dbl->bits x)
  (let ((x (if (flonum? x) x (exact->inexact x))))
    (if (nan? x)
        #x7ff8000000000000
        (sa-flonum->bits x))))
(define (dbl->raw-bits x) (sa-flonum->bits (if (flonum? x) x (exact->inexact x))))
(define (bits->dbl b) (sa-bits->flonum b))

(define (jolt-math-copy-sign m s)
  (let* ((m (exact->inexact (jolt-need-num m)))
         (a (if (dbl-negative? m) (- m) m)))
    (if (dbl-negative? (exact->inexact (jolt-need-num s))) (- a) a)))

;; Math.signum: NaN and both zeros come back as themselves
(define (jolt-math-signum x)
  (let ((x (exact->inexact (jolt-need-num x))))
    (cond ((nan? x) x) ((> x 0.0) 1.0) ((< x 0.0) -1.0) (else x))))

;; one representable double up / down; d+0.0 folds -0.0 into 0.0 first, as the
;; JDK does, so both zeros step to the same neighbour
(define (jolt-math-next-up x)
  (let ((d (+ (exact->inexact (jolt-need-num x)) 0.0)))
    (cond ((or (nan? d) (= d +inf.0)) d)
          ((= d 0.0) dbl-min-value)
          (else (bits->dbl (if (> d 0.0) (+ (dbl->bits d) 1) (- (dbl->bits d) 1)))))))
(define (jolt-math-next-down x)
  (let ((d (+ (exact->inexact (jolt-need-num x)) 0.0)))
    (cond ((or (nan? d) (= d -inf.0)) d)
          ((= d 0.0) (- dbl-min-value))
          (else (bits->dbl (if (> d 0.0) (- (dbl->bits d) 1) (+ (dbl->bits d) 1)))))))
(define (jolt-math-next-after start direction)
  (let ((s (exact->inexact (jolt-need-num start)))
        (d (exact->inexact (jolt-need-num direction))))
    (cond ((> s d) (jolt-math-next-down s))
          ((< s d) (jolt-math-next-up s))
          ((= s d) d)
          (else (+ s d)))))                        ; a NaN

;; Math.getExponent: the unbiased exponent field; 1024 for Inf/NaN, -1023 for
;; zero and subnormals
(define (jolt-math-get-exponent x)
  (- (quotient (modulo (dbl->bits (jolt-need-num x)) dbl-sign-bit) dbl-mant-unit) 1023))

;; Math.ulp: the gap to the next double away from zero
(define (jolt-math-ulp x)
  (let* ((d (exact->inexact (jolt-need-num x))) (e (jolt-math-get-exponent d)))
    (cond ((= e 1024) (abs d))                     ; Inf -> Inf, NaN -> NaN
          ((= e -1023) dbl-min-value)              ; zero, subnormal
          (else (exact->inexact (expt 2 (- e 52)))))))

;; Math.scalb: d * 2^n rounded once, in exact arithmetic so a result that lands
;; among the subnormals rounds as the JDK's does. n is clamped first: past
;; +/-2200 every finite non-zero d has already overflowed or underflowed.
(define (jolt-math-scalb x n)
  (let ((d (exact->inexact (jolt-need-num x)))
        (n (max -2200 (min 2200 (exact (truncate (jolt-need-num n)))))))
    (if (or (nan? d) (infinite? d) (= d 0.0))
        d
        (let ((r (exact->inexact (* (exact d) (expt 2 n)))))
          (if (= r 0.0) (jolt-math-copy-sign 0.0 d) r)))))

;; Math.IEEEremainder: x - y*n with n = x/y rounded half-even, exactly. A zero
;; result takes x's sign.
(define (jolt-math-ieee-remainder x y)
  (let ((x (exact->inexact (jolt-need-num x))) (y (exact->inexact (jolt-need-num y))))
    (cond ((or (nan? x) (nan? y) (infinite? x) (= y 0.0)) +nan.0)
          ((infinite? y) x)
          (else
           (let* ((ex (exact x)) (ey (exact y))
                  (r (exact->inexact (- ex (* ey (round (/ ex ey)))))))
             (if (= r 0.0) (jolt-math-copy-sign 0.0 x) r))))))

;; Math.max / Math.min: a double argument makes it the double overload, where NaN
;; wins and -0.0 is below 0.0; two integers compare as longs. Two distinct
;; ordered doubles take one compare; the zero and NaN rules only run on a tie or
;; an unordered pair.
(define (jolt-math-max a b)
  (if (and (flonum? a) (flonum? b))
      (cond ((fl> a b) a)
            ((fl< a b) b)
            ((fl= a b) (if (dbl-negative? a) b a))        ; equal: only ±0.0 differ
            ((nan? a) a)
            (else b))
      (if (or (flonum? a) (flonum? b))
          (jolt-math-max (exact->inexact a) (exact->inexact b))
          (if (> a b) a b))))
(define (jolt-math-min a b)
  (if (and (flonum? a) (flonum? b))
      (cond ((fl< a b) a)
            ((fl> a b) b)
            ((fl= a b) (if (dbl-negative? a) a b))
            ((nan? a) a)
            (else b))
      (if (or (flonum? a) (flonum? b))
          (jolt-math-min (exact->inexact a) (exact->inexact b))
          (if (< a b) a b))))

;; Math.addExact and kin over longs: the exact result, or ArithmeticException
;; "long overflow" when it leaves the long range
(define (jolt-math-long-exact r)
  (if (and (>= r -9223372036854775808) (<= r 9223372036854775807))
      r
      (throw-jvm 'ArithmeticException "long overflow")))
;; a clojure.math ^long parameter: RT.longCast, so a NaN is 0 and a double
;; past the long range is "Value out of range for long" (truncate and exact
;; raised a raw Chez condition on NaN or an infinity, and a big double widened)
(define (exact-long x) (jolt-long-cast (jolt-need-num x)))
(define (jolt-math-add-exact a b) (jolt-math-long-exact (+ (exact-long a) (exact-long b))))
(define (jolt-math-subtract-exact a b) (jolt-math-long-exact (- (exact-long a) (exact-long b))))
(define (jolt-math-multiply-exact a b) (jolt-math-long-exact (* (exact-long a) (exact-long b))))
(define (jolt-math-increment-exact a) (jolt-math-long-exact (+ (exact-long a) 1)))
(define (jolt-math-decrement-exact a) (jolt-math-long-exact (- (exact-long a) 1)))
(define (jolt-math-negate-exact a) (jolt-math-long-exact (- (exact-long a))))

;; clojure.math fns take ^double parameters, so an argument is a DOUBLE before the
;; op sees it. Coercing only the result was wrong at the poles: Chez raises on
;; exact (atan 0 0), (log 0) and (expt 0 -1) where the doubles answer 0.0, ##-Inf
;; and ##Inf. The result coerce stays for the fns that keep a flonum exact-free.
(define (->dbl x) (exact->inexact (jolt-need-num x)))
(define (m1 f) (lambda (x) (exact->inexact (f (->dbl x)))))
(define (m2 f) (lambda (a b) (exact->inexact (f (->dbl a) (->dbl b)))))
;; a real result stays a flonum; a complex result becomes +nan.0. Chez extends
;; several real-domain ops (sqrt/expt/log/asin/acos, and log's kin log10/log1p)
;; onto the complex plane for out-of-domain real inputs, but Java/clojure.math
;; returns NaN there. real? is #t for a flonum and #f for a Chez complex, so this
;; guards exactly the complex leak; NaN/Inf are real and pass through unchanged.
(define (real-or-nan x) (if (and (number? x) (real? x)) (exact->inexact x) +nan.0))
(define (m1c f) (lambda (x) (real-or-nan (f (->dbl x)))))
(define (m2c f) (lambda (a b) (real-or-nan (f (->dbl a) (->dbl b)))))
;; Math.pow, and clojure.math/pow which is it: Java's special cases, not C's. A
;; NaN exponent is NaN even over a base of 1.0, and a base of magnitude 1.0 to an
;; infinite power is NaN, where expt (C's pow) answers 1.0 for both. The proven-
;; double lowering, jolt-fl-pow in seq.ss, makes the same two checks, and the
;; same squaring: a double to the power 2.0 is a*a, as HotSpot answers, where
;; the host pow can land an ulp away. Both take doubles and use flexpt, whose
;; other special cases are Java's; the generic expt went complex (so NaN) for a
;; negative base, where (pow ##-Inf 2.5) is ##Inf and (pow -0.0 -0.3) ##Inf.
(define (jolt-math-pow a b)
  (cond ((fl= b 2.0) (fl* a a))
        ((or (nan? b) (and (infinite? b) (fl= (flabs a) 1.0))) +nan.0)
        (else (flexpt a b))))
;; the clojure.math fns implemented above take their numbers as given; these
;; take any jolt number first, as the m1/m2 wrappers do (a Float is the double
;; it widens to, which is what clojure.math's ^double parameters receive)
(define (n1 f) (lambda (x) (f (jolt-need-num x))))
(define (n2 f) (lambda (a b) (f (jolt-need-num a) (jolt-need-num b))))
(def-var! "clojure.math" "sqrt" (m1c sqrt))
(def-var! "clojure.math" "cbrt" (n1 jolt-math-cbrt))
(def-var! "clojure.math" "pow" (lambda (a b) (jolt-math-pow (->dbl a) (->dbl b))))
(def-var! "clojure.math" "exp" (m1 exp))
(def-var! "clojure.math" "expm1" (lambda (x) (jolt-math-expm1 (->dbl x))))
(def-var! "clojure.math" "log" (m1c log))
;; Math.log10 is fdlibm's e_log10 (the JDK's FdLibm.Log10), ported over the
;; high word as cbrt is above; it also backs clojure.math/log10 so the two never
;; disagree. ln(x)/ln(10), which (log x 10.0) is, misses exact powers of ten:
;; log10(1000.0) came out 2.9999999999999996. fdlibm splits x into 2^k * m with
;; m in [1,2) (or [0.5,1) when k<0) and adds k*log10(2) in two parts, so a power
;; of ten lands on its integer.
;; fdlibm's e_log (the JDK's FdLibm.Log) for a positive normal finite x: the
;; natural log log10 is built on. The host libm's log is not the same function
;; (one or two ulps apart on about 1 in 3000 doubles), so log10 over it missed
;; the JVM's digits.
(define (fdlibm-log x)
  (let* ((hx0 (sa-flonum-hi32 x))
         (k0 (- (quotient hx0 1048576) 1023))
         (hx (bitwise-and hx0 #x000fffff))
         (i (bitwise-and (+ hx #x95f64) #x100000))
         (x (cbrt-with-hi x (bitwise-ior hx (bitwise-xor i #x3ff00000))))   ; x or x/2
         (k (+ k0 (quotient i 1048576)))
         (f (fl- x 1.0))
         (dk (exact->inexact k))
         (ln2-hi 6.93147180369123816490e-01)
         (ln2-lo 1.90821492927058770002e-10))
    (if (< (bitwise-and #x000fffff (+ 2 hx)) 3)                           ; |f| < 2^-20
        (if (fl= f 0.0)
            (if (= k 0) 0.0 (fl+ (fl* dk ln2-hi) (fl* dk ln2-lo)))
            (let ((r (fl* (fl* f f) (fl- 0.5 (fl* 0.33333333333333333 f)))))
              (if (= k 0)
                  (fl- f r)
                  (fl- (fl* dk ln2-hi) (fl- (fl- r (fl* dk ln2-lo)) f)))))
        (let* ((s (fl/ f (fl+ 2.0 f)))
               (z (fl* s s))
               (w (fl* z z))
               (t1 (fl* w (fl+ 3.999999999940941908e-01
                               (fl* w (fl+ 2.222219843214978396e-01
                                           (fl* w 1.531383769920937332e-01))))))
               (t2 (fl* z (fl+ 6.666666666666735130e-01
                               (fl* w (fl+ 2.857142874366239149e-01
                                           (fl* w (fl+ 1.818357216161805012e-01
                                                       (fl* w 1.479819860511658591e-01))))))))
               (r (fl+ t2 t1)))
          (if (> (bitwise-ior (- hx #x6147a) (- #x6b851 hx)) 0)
              (let ((hfsq (fl* 0.5 (fl* f f))))
                (if (= k 0)
                    (fl- f (fl- hfsq (fl* s (fl+ hfsq r))))
                    (fl- (fl* dk ln2-hi)
                         (fl- (fl- hfsq (fl+ (fl* s (fl+ hfsq r)) (fl* dk ln2-lo))) f))))
              (if (= k 0)
                  (fl- f (fl* s (fl- f r)))
                  (fl- (fl* dk ln2-hi) (fl- (fl- (fl* s (fl- f r)) (fl* dk ln2-lo)) f))))))))
(define (jolt-math-log10 x)
  (let ((x (exact->inexact x)))
    (cond
      ((nan? x) x)
      ((fl= x 0.0) -inf.0)
      ((fl< x 0.0) +nan.0)
      ((infinite? x) x)
      (else
       (let* ((sub? (< (sa-flonum-hi32 x) #x00100000))
              (x (if sub? (fl* x 18014398509481984.0) x))        ; 2^54
              (hx (sa-flonum-hi32 x))
              (k (+ (if sub? -54 0) (- (quotient hx 1048576) 1023)))
              (i (if (< k 0) 1 0))
              (m (cbrt-with-hi x (+ (bitwise-and hx #x000fffff) (* (- #x3ff i) 1048576))))
              (y (exact->inexact (+ k i)))
              (z (fl+ (fl* y 3.69423907715893078616e-13)            ; log10(2) lo
                      (fl* 4.34294481903251816668e-01 (fdlibm-log m)))))  ; 1/ln(10)
         (fl+ z (fl* y 3.01029995663611771306e-01)))))))           ; log10(2) hi
(def-var! "clojure.math" "log10" (lambda (x) (jolt-math-log10 (->dbl x))))
(def-var! "clojure.math" "log1p" (lambda (x) (jolt-math-log1p (->dbl x))))
(def-var! "clojure.math" "sin" (m1 sin))
(def-var! "clojure.math" "cos" (m1 cos))
(def-var! "clojure.math" "tan" (m1 tan))
(def-var! "clojure.math" "asin" (m1c asin))
(def-var! "clojure.math" "acos" (m1c acos))
(def-var! "clojure.math" "atan" (m1 atan))
;; clojure.math/atan2 is atan2(y, x); Chez's 2-arg atan is (atan y x).
(def-var! "clojure.math" "atan2" (m2 atan))
(def-var! "clojure.math" "sinh" (m1 sinh))
(def-var! "clojure.math" "cosh" (m1 cosh))
(def-var! "clojure.math" "tanh" (m1 tanh))
(def-var! "clojure.math" "floor" (m1 floor))
(def-var! "clojure.math" "ceil" (m1 ceiling))
(def-var! "clojure.math" "rint" (m1 round))
(def-var! "clojure.math" "round" (n1 jolt-math-round))
(def-var! "clojure.math" "signum" jolt-math-signum)
(def-var! "clojure.math" "to-degrees" (n1 jolt-math-to-degrees))
(def-var! "clojure.math" "to-radians" (n1 jolt-math-to-radians))
(def-var! "clojure.math" "hypot" (n2 jolt-math-hypot))
(def-var! "clojure.math" "floor-div" (n2 jolt-math-floor-div))
(def-var! "clojure.math" "floor-mod" (n2 jolt-math-floor-mod))
(def-var! "clojure.math" "E" jolt-math-e)
(def-var! "clojure.math" "PI" jolt-math-pi)
(def-var! "clojure.math" "IEEE-remainder" jolt-math-ieee-remainder)
(def-var! "clojure.math" "copy-sign" jolt-math-copy-sign)
(def-var! "clojure.math" "get-exponent" jolt-math-get-exponent)
(def-var! "clojure.math" "next-after" jolt-math-next-after)
(def-var! "clojure.math" "next-up" jolt-math-next-up)
(def-var! "clojure.math" "next-down" jolt-math-next-down)
(def-var! "clojure.math" "ulp" jolt-math-ulp)
(def-var! "clojure.math" "scalb" jolt-math-scalb)
(def-var! "clojure.math" "random" (lambda () (jolt-random 1.0)))
(def-var! "clojure.math" "add-exact" jolt-math-add-exact)
(def-var! "clojure.math" "subtract-exact" jolt-math-subtract-exact)
(def-var! "clojure.math" "multiply-exact" jolt-math-multiply-exact)
(def-var! "clojure.math" "increment-exact" jolt-math-increment-exact)
(def-var! "clojure.math" "decrement-exact" jolt-math-decrement-exact)
(def-var! "clojure.math" "negate-exact" jolt-math-negate-exact)
;; clojure.math's :arglists, with the reference's ^double/^long tags. They are
;; what the JVM compiler reads to call a clojure.math fn through its primitive
;; interface, so (/ (clojure.math/sqrt 4) 0) is the double division, ##Inf; the
;; analyzer reads a ^double on every arglist the same way (host-contract.ss
;; hc-cell-num-ret, #2044). Every fn tagged ^double here answers a flonum for any
;; number (make rettype checks it).
(define clojure-math-arglists
  ;; name, return tag, then each parameter's name and tag (#f: untagged)
  '(("IEEE-remainder" "double" ("dividend" . "double") ("divisor" . "double"))
    ("acos" "double" ("a" . "double")) ("asin" "double" ("a" . "double"))
    ("atan" "double" ("a" . "double")) ("atan2" "double" ("y" . "double") ("x" . "double"))
    ("cbrt" "double" ("a" . "double")) ("ceil" "double" ("a" . "double"))
    ("copy-sign" "double" ("magnitude" . "double") ("sign" . "double"))
    ("cos" "double" ("a" . "double")) ("cosh" "double" ("x" . "double"))
    ("exp" "double" ("a" . "double")) ("expm1" "double" ("x" . "double"))
    ("floor" "double" ("a" . "double")) ("get-exponent" #f ("d" . "double"))
    ("hypot" "double" ("x" . "double") ("y" . "double"))
    ("log" "double" ("a" . "double")) ("log10" "double" ("a" . "double"))
    ("log1p" "double" ("x" . "double"))
    ("next-after" "double" ("start" . "double") ("direction" . "double"))
    ("next-down" "double" ("d" . "double")) ("next-up" "double" ("d" . "double"))
    ("pow" "double" ("a" . "double") ("b" . "double")) ("random" "double")
    ("rint" "double" ("a" . "double")) ("round" "long" ("a" . "double"))
    ("scalb" "double" ("d" . "double") ("scaleFactor" . #f))
    ("signum" "double" ("d" . "double")) ("sin" "double" ("a" . "double"))
    ("sinh" "double" ("x" . "double")) ("sqrt" "double" ("a" . "double"))
    ("tan" "double" ("a" . "double")) ("tanh" "double" ("x" . "double"))
    ("to-degrees" "double" ("r" . "double")) ("to-radians" "double" ("deg" . "double"))
    ("ulp" "double" ("d" . "double"))
    ("add-exact" "long" ("x" . "long") ("y" . "long"))
    ("subtract-exact" "long" ("x" . "long") ("y" . "long"))
    ("multiply-exact" "long" ("x" . "long") ("y" . "long"))
    ("increment-exact" "long" ("a" . "long")) ("decrement-exact" "long" ("a" . "long"))
    ("negate-exact" "long" ("a" . "long"))
    ("floor-div" "long" ("x" . "long") ("y" . "long"))
    ("floor-mod" "long" ("x" . "long") ("y" . "long"))))
(let ((kw-tag (keyword #f "tag")) (kw-arglists (keyword #f "arglists")))
  (define (tag-meta t) (if t (jolt-hash-map kw-tag (jolt-symbol #f t)) jolt-nil))
  (for-each
    (lambda (e)
      (let* ((params (map (lambda (p) (jolt-symbol/meta #f (car p) (tag-meta (cdr p)))) (cddr e)))
             (v (apply jolt-vector params))
             (arglist (if (cadr e) (jolt-with-meta v (tag-meta (cadr e))) v)))
        (set-var-meta! "clojure.math" (car e) (jolt-hash-map kw-arglists (jolt-list arglist)))))
    clojure-math-arglists))

;; ---- java.lang.Math -------------------------------------------------------
;; java.lang.Math: sqrt/pow/floor/ceil/trig/log/exp always return a DOUBLE on the
;; JVM (Chez's sqrt/expt return EXACT for exact args, e.g. (sqrt 9) -> 3), so coerce
;; to flonum. round -> long (exact); abs/max/min preserve the argument's type.
;; Every Math method takes numbers (PI/E are values, not methods), and each one
;; hands its argument to a host numeric primitive. Check at the boundary: the
;; condition Chez raises for a wrong-typed operand carries no class, so it would
;; escape as #object[:object] with no catch clause able to select it. The hot path
;; does not come through here — a Math call over proven flonums lowers to a native
;; Chez flonum op (jolt.passes.numeric).
;; Every method but the long ones takes doubles, so its arguments become doubles
;; here, as clojure.math's do above (exact (Math/atan2 0 0) raised in Chez).
(define math-long-methods
  '("floorDiv" "floorMod" "addExact" "subtractExact" "multiplyExact"
    "incrementExact" "decrementExact" "negateExact"))
;; The long methods have only int and long overloads, so anything that is not an
;; integer in the long range (a double, a Float, a ratio, a BigDecimal, a BigInt
;; past the long range, a char, nil) matches none of them, as on the JVM.
(define (math-long-arg? x)
  (or (fixnum? x)
      (and (number? x) (exact? x) (integer? x)
           (<= -9223372036854775808 x 9223372036854775807))))
(define (math-no-long-overload name n)
  (throw-jvm 'IllegalArgumentException
             (string-append "No matching method " name " found taking "
                            (number->string n) " args")))
(define (math-checked entry)
  (let ((f (cdr entry)) (name (car entry)))
    (cond
      ((not (procedure? f)) entry)
      ((member name math-long-methods)
       ;; every long method takes one or two arguments
       (cons name
             (host-arity-like f
               (case-lambda
                 ((a) (if (math-long-arg? a) (f a) (math-no-long-overload name 1)))
                 ((a b) (if (and (math-long-arg? a) (math-long-arg? b))
                            (f a b)
                            (math-no-long-overload name 2)))
                 (args (math-no-long-overload name (length args)))))))
      (else (cons name (host-arity-like f (lambda args (apply f (map ->dbl args)))))))))
;; --- java.lang.Math's float overloads ------------------------------------------
;; A Float argument picks Math's float overload where there is one, so the answer
;; is a Float computed at single precision: (Math/ulp (float 2.5)) is the gap to
;; the next FLOAT, 2.3841858E-7, not the next double. round(float) is an int.
;; Anything else (a double among the arguments, or a method with no float
;; overload) keeps the double path in java/math.ss.
(define flt-min-value 1.401298464324817e-45)
(define (flt-of-bits b) (jfloat-fl (jolt-int-bits->float b)))
(define (flt-bits x) (flt->bits x))
;; the unbiased exponent field of a float's pattern: 128 for Inf/NaN, -127 for
;; zero and subnormals
(define (flt-exponent d)
  (- (bitwise-and (bitwise-arithmetic-shift-right (flt-bits d) 23) #xff) 127))
(define (flt-next-up d)
  (let ((d (+ d 0.0)))
    (cond ((or (nan? d) (= d +inf.0)) d)
          ((= d 0.0) flt-min-value)
          ((> d 0.0) (flt-of-bits (+ (flt-bits d) 1)))
          (else (flt-of-bits (- (flt-bits d) 1))))))
(define (flt-next-down d)
  (let ((d (+ d 0.0)))
    (cond ((or (nan? d) (= d -inf.0)) d)
          ((= d 0.0) (- flt-min-value))
          ((> d 0.0) (flt-of-bits (- (flt-bits d) 1)))
          (else (flt-of-bits (+ (flt-bits d) 1))))))
(define (flt-ulp d)
  (let ((e (flt-exponent d)))
    (cond ((= e 128) (abs d))
          ((= e -127) flt-min-value)
          (else (exact->inexact (expt 2 (- e 23)))))))
(define (flt-result d) (make-jfloat (jolt-unchecked-float->flonum d)))
(define (math-float-overload name double-impl float-impl)
  (cons name
        (lambda (x)
          (if (jfloat? x) (float-impl (jfloat-fl x)) (double-impl (jolt-need-num x))))))
(define (math-float-overload2 name double-impl float-impl)
  (cons name
        (lambda (x y)
          (if (jfloat? x) (float-impl (jfloat-fl x) y) (double-impl (jolt-need-num x) (jolt-need-num y))))))
(define (both-floats name double-impl float-impl)
  (cons name
        (lambda (a b)
          (if (and (jfloat? a) (jfloat? b))
              (make-jfloat (float-impl (jfloat-fl a) (jfloat-fl b)))
              (double-impl (jolt-need-num a) (jolt-need-num b))))))

(define math-float-overloads
  (list
    ;; abs(long) wraps: Long.MIN_VALUE is its own absolute value
    (math-float-overload "abs" (lambda (x) (if (and (exact? x) (integer? x)) (jvm-wrap (abs x) 64) (abs x)))
                         (lambda (d) (make-jfloat (abs d))))
    (math-float-overload "signum" jolt-math-signum (lambda (d) (make-jfloat (jolt-math-signum d))))
    (math-float-overload "ulp" jolt-math-ulp (lambda (d) (make-jfloat (flt-ulp d))))
    (math-float-overload "nextUp" jolt-math-next-up (lambda (d) (make-jfloat (flt-next-up d))))
    (math-float-overload "nextDown" jolt-math-next-down (lambda (d) (make-jfloat (flt-next-down d))))
    (math-float-overload "getExponent" jolt-math-get-exponent flt-exponent)
    ;; Math.round(float): an int, so past the int range it saturates there
    (math-float-overload "round" jolt-math-round
      (lambda (d) (max -2147483648 (min 2147483647 (jolt-math-round d)))))
    ;; nextAfter(float, double) and scalb(float, int): the second argument is
    ;; whatever it is, the result a float
    (math-float-overload2 "nextAfter" jolt-math-next-after
      (lambda (d dir)
        (let ((dir (jolt-double dir)))
          (make-jfloat
            (cond ((> d dir) (flt-next-down d))
                  ((< d dir) (flt-next-up d))
                  ((= d dir) (jolt-unchecked-float->flonum dir))
                  (else (+ d dir)))))))
    (math-float-overload2 "scalb" jolt-math-scalb
      (lambda (d n) (flt-result (jolt-math-scalb d n))))
    (both-floats "max" jolt-math-max jolt-math-max)
    (both-floats "min" jolt-math-min jolt-math-min)
    (both-floats "copySign" jolt-math-copy-sign jolt-math-copy-sign)))

;; StrictMath has the same statics (jolt answers both with the host libm)
(define math-statics
  (append math-float-overloads
  (map math-checked
  (list (cons "sqrt" (lambda (x) (real-or-nan (sqrt x))))
        ;; cbrt/log10 (and hypot/expm1/log1p below) share the clojure.math impls
        ;; above so Math/x and clojure.math/x never diverge.
        (cons "cbrt" (lambda (x) (jolt-math-cbrt (->dbl x))))
        (cons "pow" (lambda (a b) (jolt-math-pow (->dbl a) (->dbl b))))
        ;; hypot/expm1/log1p route to the numerically-stable clojure.math impls
        ;; so Math/hypot doesn't overflow and expm1/log1p keep
        ;; full precision near zero.
        (cons "hypot" (lambda (a b) (jolt-math-hypot (->dbl a) (->dbl b))))
        (cons "floor" (lambda (x) (->dbl (floor x))))
        (cons "ceil" (lambda (x) (->dbl (ceiling x))))
        (cons "rint" (lambda (x) (->dbl (round x))))            ; round-half-even -> double
        ;; Math.floorDiv/floorMod: integer floor division / modulus (long -> long).
        (cons "floorMod" (lambda (a b) (if (zero? b) (jolt-l-div0-throw) (exact (- a (* b (floor (/ a b))))))))
        (cons "sin" (lambda (x) (->dbl (sin x)))) (cons "cos" (lambda (x) (->dbl (cos x))))
        (cons "tan" (lambda (x) (->dbl (tan x)))) (cons "asin" (lambda (x) (real-or-nan (asin x))))
        (cons "acos" (lambda (x) (real-or-nan (acos x)))) (cons "atan" (lambda (x) (->dbl (atan x))))
        ;; Math.atan2(y, x) — Chez's 2-arg atan is (atan y x).
        (cons "atan2" (lambda (y x) (->dbl (atan y x))))
        (cons "sinh" (lambda (x) (->dbl (sinh x)))) (cons "cosh" (lambda (x) (->dbl (cosh x))))
        (cons "tanh" (lambda (x) (->dbl (tanh x))))
        (cons "log" (lambda (x) (real-or-nan (log x)))) (cons "log10" (lambda (x) (jolt-math-log10 (->dbl x))))
        (cons "log1p" (lambda (x) (jolt-math-log1p (->dbl x))))
        (cons "exp" (lambda (x) (->dbl (exp x))))
        (cons "expm1" (lambda (x) (jolt-math-expm1 (->dbl x))))
        (cons "toRadians" (lambda (d) (jolt-math-to-radians d)))
        (cons "toDegrees" (lambda (r) (jolt-math-to-degrees r)))
        ;; the IEEE 754 bit-level ops and the exact long arithmetic, shared with
        ;; clojure.math; test.check's double generator uses
        ;; getExponent and scalb
        (cons "IEEEremainder" (lambda (x y) (jolt-math-ieee-remainder x y)))
        (cons "addExact" (lambda (a b) (jolt-math-add-exact a b)))
        (cons "subtractExact" (lambda (a b) (jolt-math-subtract-exact a b)))
        (cons "multiplyExact" (lambda (a b) (jolt-math-multiply-exact a b)))
        (cons "incrementExact" (lambda (a) (jolt-math-increment-exact a)))
        (cons "decrementExact" (lambda (a) (jolt-math-decrement-exact a)))
        (cons "negateExact" (lambda (a) (jolt-math-negate-exact a)))
        (cons "PI" jolt-math-pi) (cons "E" jolt-math-e)
        (cons "random" (lambda args (jolt-random 1.0)))))))
(register-class-statics! "Math" math-statics)
(register-class-statics! "StrictMath" math-statics)
;; Integer/valueOf: a call no overload fits at compile time takes the
;; Reflector's member (records-interop.ss); Math's are math-int.ss's.
(register-reflect-member! "java.lang.Integer" "Integer" "valueOf" 1)

;; ---- Double / Float bit casts -----------------------------------------------
;; Over the bit patterns above, as the JVM's signed long/int. doubleToLongBits
;; folds every NaN into the canonical 0x7ff8000000000000; doubleToRawLongBits
;; keeps a NaN's sign and payload.
(define (unsigned->signed u width)
  (if (>= u (expt 2 (- width 1))) (- u (expt 2 width)) u))
;; Convert an unsigned 32-bit pattern to signed 32-bit (Java's int). Generic
;; ops keep 32-bit Chez targets (30-bit fixnums) exact without fx range errors.
(define (u32->s32 u)
  (if (< u #x80000000) u (- u #x100000000)))
(define (jolt-double->long-bits x)
  (let ((d (if (flonum? x) x (exact->inexact (jolt-need-num x)))))
    (if (nan? d) #x7ff8000000000000 (sa-flonum->s64 d))))
(define (jolt-double->raw-long-bits x)
  (sa-flonum->s64 (if (flonum? x) x (exact->inexact (jolt-need-num x)))))
(define (jolt-long-bits->double n)
  (if (or (fixnum? n) (and (bignum? n) (sa-bignum-s64? n)))
      (sa-s64->flonum n)
      (sa-bits->flonum (modulo (exact (jolt-need-num n)) #x10000000000000000))))

;; Float: the argument is cast like (float x) (RT.floatCast: past Float/MAX_VALUE,
;; an infinity included, is IllegalArgumentException), rounded once to single
;; precision (8 exponent bits, 23 mantissa bits, half-even), then encoded.
(define (flt->bits x)
  (let ((d (if (flonum? x) x (jolt-double x))))
    (if (nan? d) #x7fc00000 (sa-flonum->f32-bits d))))
;; floatToRawIntBits: a NaN keeps its sign and payload. A float NaN is held as
;; the double it widens to, its 23-bit payload in the top of the double's 52
;; (bits->flt below builds it that way, flsingle leaves a narrowed NaN that way),
;; so the payload is the double's shifted back down. A double NaN with nothing
;; in those bits narrows to a quiet NaN, as the JVM's d2f does.
(define (flt->raw-bits x)
  (let ((d (if (flonum? x) x (jolt-double x))))
    (if (nan? d)
        (let* ((b (sa-flonum->bits d))
               (m (bitwise-and (bitwise-arithmetic-shift-right b 29) #x7fffff)))
          (+ (if (>= b dbl-sign-bit) #x80000000 0) #x7f800000 (if (= m 0) #x400000 m)))
        (sa-flonum->f32-bits d))))
;; The pattern, sign clear, of an exact positive rational M rounded once to
;; single precision. Taking M exact rather than a double is what lets a caller
;; ask about a decimal without rounding it to a double first (byte-buffer.ss
;; finding the shortest digits of a float).
(define (flt-mag->bits m)
  (let ((e (dbl-binary-exponent m)))
    (if (>= e -126)
        (let* ((q (round (* m (expt 2 (- 23 e)))))   ; 2^23..2^24
               (e (if (= q (expt 2 24)) (+ e 1) e))
               (q (if (= q (expt 2 24)) (expt 2 23) q)))
          (if (> e 127)
              #x7f800000
              (+ (* (+ e 127) (expt 2 23)) (- q (expt 2 23)))))
        ;; subnormal; a round up to 2^23 is the smallest normal's
        ;; pattern, which the sum already spells
        (round (* m (expt 2 149))))))
(define (bits->flt b)
  (let ((r (bitwise-and b #x7fffffff)))
    (if (> r #x7f800000)
        ;; a NaN, built bit by bit so its sign and payload survive (a hardware
        ;; widening would quiet a signaling one)
        (let ((mant (bitwise-and r #x7fffff)))
          (sa-bits->flonum (+ (if (>= b #x80000000) dbl-sign-bit 0)
                              #x7ff0000000000000
                              (* mant #x20000000))))
        (sa-f32-bits->flonum b))))
;; The float nearest the exact rational Q, rounded once, as a flonum. Rounding to
;; a double first can land halfway between two floats, and then round the wrong
;; way. An integer a double holds exactly has no such first step.
(define (exact->single q)
  (cond ((and (fixnum? q) (fx<=? -9007199254740992 q 9007199254740992)) (flsingle (fixnum->flonum q)))
        ((< q 0) (fl- (exact->single (- q))))   ; -0.0 when nothing is left of it
        ((>= q 340282366920938463463374607431768211456) +inf.0) ; 2^128
        ((<= (* q 1427247692705959881058285969449495136382746624) 1) 0.0) ; 2^-150, a tie with 0
        (else (bits->flt (flt-mag->bits q)))))
(define (jolt-float->int-bits x) (u32->s32 (flt->bits (jolt-float->flonum x))))
;; A signaling float NaN. A float is held as the double it widens to, and the
;; JVM's widening (f2d) quiets a signaling NaN, so (double f) has to answer the
;; quiet one; but floatToRawIntBits of the float itself still sees the signaling
;; bits. The jfloat holds the quiet double, so every widening and every
;; arithmetic op reads what the JVM's would at no cost, and its exact bits are
;; kept beside it here, keyed by the jfloat, for the raw reads. Only
;; intBitsToFloat (and a ByteBuffer or DataInput read) makes one.
(define sig-float-bits (make-weak-eq-hashtable))
(define sig-float-mu (make-mutex))
;; the Float an unsigned 32-bit pattern holds
(define (flt-bits->jfloat b)
  (let ((r (bitwise-and b #x7fffffff)))
    (if (> r #x7f800000)
        (if (= (bitwise-and r #x400000) 0)
            (let ((f (make-jfloat (bits->flt (bitwise-ior b #x400000)))))
              (jolt-with-mutex sig-float-mu (hashtable-set! sig-float-bits f b))
              f)
            (make-jfloat (bits->flt b)))
        (make-jfloat (sa-f32-bits->flonum b)))))
;; floatToRawIntBits of X as an unsigned pattern, a signaling NaN's own bits.
;; TO-FLONUM narrows anything that is not a Float: the checked cast for the
;; Float method, the unchecked one for a ByteBuffer store (a double past
;; Float/MAX_VALUE is an infinity there, as (float) is).
(define (jolt-float-raw-bits x to-flonum)
  (if (jfloat? x)
      (let ((d (jfloat-fl x)))
        (if (nan? d)
            (or (jolt-with-mutex sig-float-mu (hashtable-ref sig-float-bits x #f))
                (flt->raw-bits d))
            (sa-flonum->f32-bits d)))
      (let ((d (to-flonum x)))
        (if (nan? d)
            (flt->raw-bits d)
            (sa-flonum->f32-bits d)))))
(define (jolt-int-bits->float n)
  (flt-bits->jfloat
    (if (or (fixnum? n) (bignum? n))
        (bitwise-and n #xffffffff)
        (bitwise-and (exact (jolt-need-num n)) #xffffffff))))

;; Double.compare: numeric order, except that -0.0 sorts below 0.0 and NaN above
;; everything, itself included equal to itself; that tie-break is the bit
;; patterns compared as signed longs.
(define (jolt-double-compare a b)
  (let ((a (exact->inexact (jolt-need-num a))) (b (exact->inexact (jolt-need-num b))))
    (cond ((< a b) -1)
          ((> a b) 1)
          (else (let ((x (jolt-double->long-bits a)) (y (jolt-double->long-bits b)))
                  (cond ((= x y) 0) ((< x y) -1) (else 1)))))))

(register-class-statics! "Double"
  (list (cons "compare" (lambda (a b) (jolt-double-compare a b)))
        (cons "doubleToLongBits" (lambda (x) (jolt-double->long-bits x)))
        (cons "doubleToRawLongBits" (lambda (x) (jolt-double->raw-long-bits x)))
        (cons "longBitsToDouble" (lambda (n) (jolt-long-bits->double n)))
        ;; sum/max/min(double, double), hashCode(double): one overload each
        (cons "sum" (lambda (a b) (fl+ (jolt-unbox-double a) (jolt-unbox-double b))))
        (cons "max" (lambda (a b) (jolt-math-max (jolt-unbox-double a) (jolt-unbox-double b))))
        (cons "min" (lambda (a b) (jolt-math-min (jolt-unbox-double a) (jolt-unbox-double b))))
        (cons "hashCode" (lambda (a) (let ((u (bitwise-and (jolt-double->long-bits (jolt-unbox-double a))
                                                           #xFFFFFFFFFFFFFFFF)))
                                       (unsigned->signed (bitwise-and (bitwise-xor u (bitwise-arithmetic-shift-right u 32))
                                                                      #xFFFFFFFF)
                                                         32))))))
;; Float.toString: the shortest decimal that reads back as the float, which is
;; not a double's shortest digits now that (float 0.1) holds the float's exact
;; value 0.10000000149011612. Float.toString writes at least one digit after
;; the point, so in its scientific range (below 10^-3, from 10^7) the shortest
;; form has two significant digits: Float.MIN_VALUE is 1.4E-45, never 1.0E-45.
;; Answers the decimal as a double, whose own printing then spells it.
(define (flt-shortest x)
  (let ((x (jolt-unchecked-float->flonum x)))
    (if (or (nan? x) (infinite? x) (= x 0.0))
        x
        (let* ((m (exact (abs x)))
               (bits (flt-mag->bits m))
               (e10 (let loop ((e (exact (floor (/ (log (inexact m)) (log 10))))))
                      (cond ((> (expt 10 e) m) (loop (- e 1)))
                            ((<= (expt 10 (+ e 1)) m) (loop (+ e 1)))
                            (else e))))
               (d (let loop ((n (if (or (< m 1/1000) (>= m 10000000)) 2 1)))
                    (if (> n 9)
                        (inexact m)
                        ;; the nearest N-digit decimal, else the one on the
                        ;; float's other side: at a power of two the float
                        ;; below is half as far as the one above, so the
                        ;; farther neighbour can read back when the nearer
                        ;; does not (2^-96 is 1.2621775E-29, as the JDK says)
                        (let* ((s (expt 10 (- e10 (- n 1))))
                               (q (/ m s))
                               (near (round q))
                               (far (if (< near q) (+ near 1) (- near 1))))
                          (cond ((and (> near 0) (= (flt-mag->bits (* near s)) bits))
                                 (inexact (* near s)))
                                ((and (not (integer? q)) (> far 0)
                                      (= (flt-mag->bits (* far s)) bits))
                                 (inexact (* far s)))
                                (else (loop (+ n 1)))))))))
          (if (< x 0.0) (- d) d)))))
;; Float.parseFloat/valueOf: the decimal rounded once to single precision, past
;; the float range an infinity (a parse does not range-check like the cast).
(define (jolt-parse-float s)
  (if (or (number? s) (jfloat? s))
      (make-jfloat (jolt-unchecked-float->flonum s))
      (make-jfloat (parse-float-or-throw s))))
;; Float.compare: numeric order, then -0.0 below 0.0 and NaN above everything,
;; which is the order of the signed bit patterns.
(define (jolt-float-compare a b)
  (let ((x (jolt-float->flonum a)) (y (jolt-float->flonum b)))
    (cond ((< x y) -1)
          ((> x y) 1)
          (else (let ((bx (unsigned->signed (flt->bits x) 32))
                      (by (unsigned->signed (flt->bits y) 32)))
                  (cond ((= bx by) 0) ((< bx by) -1) (else 1)))))))

;; A float parameter, the two ways the JVM fills one. An argument the compiler
;; has as a primitive double narrows unchecked (d2f): 1e39 is Infinity. Any other
;; argument reaches the call boxed, and RT.floatCast takes a Float as it is and
;; any other Number's doubleValue range-checked: 1e39, and an infinite double,
;; are "Value out of range for float", NaN passes, nil fails unboxing and a
;; non-Number is a ClassCastException. The shims below take the boxed way; a
;; call whose float arguments are typed primitive doubles is resolved to their
;; "(d2f...)" entries (records-interop.ss float-d2f-entries), which narrow
;; unchecked and add nothing to the call.
(define (jolt-unbox-float-slow x)
  (if (jfloat? x)
      (jfloat-fl x)
      (let ((d (jolt-unbox-double x)))
        ;; the message names the argument, a BigInt as itself
        (if (or (fl< d (fl- fl-float-max)) (fl> d fl-float-max))
            (jolt-cast-range-throw "float" x)
            (flsingle d)))))
(define-syntax jolt-unbox-float
  (syntax-rules ()
    ((_ e) (let ((x e))
             (if (and (flonum? x) (fl<= x fl-float-max) (fl>= x (fl- fl-float-max)))
                 (flsingle x)
                 (jolt-unbox-float-slow x))))))
(define-syntax jolt-d2f
  (syntax-rules ()
    ((_ e) (let ((x e)) (if (flonum? x) (flsingle x) (jolt-unbox-float-slow x))))))
;; One member over its float parameters, BODY over them narrowed: the
;; boxed-path member and, for each nonempty set of parameter positions taken as
;; primitive doubles, the "(d2f<positions>)" entry. A macro, so BODY is open
;; code in each.
(define-syntax float-member
  (syntax-rules ()
    ((_ name (x) body)
     (list (cons name (lambda (a) (let ((x (jolt-unbox-float a))) body)))
           (cons (string-append name "(d2f0)") (lambda (a) (let ((x (jolt-d2f a))) body)))))
    ((_ name (x y) body)
     (list (cons name (lambda (a b) (let* ((x (jolt-unbox-float a)) (y (jolt-unbox-float b))) body)))
           (cons (string-append name "(d2f0)") (lambda (a b) (let* ((x (jolt-d2f a)) (y (jolt-unbox-float b))) body)))
           (cons (string-append name "(d2f1)") (lambda (a b) (let* ((x (jolt-unbox-float a)) (y (jolt-d2f b))) body)))
           (cons (string-append name "(d2f01)") (lambda (a b) (let* ((x (jolt-d2f a)) (y (jolt-d2f b))) body)))))))
(define (flt-compare x y)
  (cond ((fl< x y) -1)
        ((fl> x y) 1)
        (else (let ((bx (unsigned->signed (flt->bits x) 32))
                    (by (unsigned->signed (flt->bits y) 32)))
                (cond ((= bx by) 0) ((< bx by) -1) (else 1))))))
(register-class-statics! "Float"
  (append
   (float-member "isNaN" (d) (nan? d))
   (float-member "isInfinite" (d) (infinite? d))
   (float-member "isFinite" (d) (not (or (nan? d) (infinite? d))))
   (float-member "toString" (d) (jolt-str-piece (flt-shortest d)))
   (float-member "compare" (x y) (flt-compare x y))
   (float-member "floatToIntBits" (d) (u32->s32 (flt->bits d)))
   (float-member "sum" (x y) (make-jfloat (flsingle (fl+ x y))))
   (float-member "max" (x y) (make-jfloat (jolt-math-max x y)))
   (float-member "min" (x y) (make-jfloat (jolt-math-min x y)))
   (float-member "hashCode" (d) (u32->s32 (flt->bits d)))
   (float-member "valueOf(float)" (d) (make-jfloat d))
  (list (cons "parseFloat" jolt-parse-float)
        ;; valueOf(String), and what an argument jolt cannot type reaches: the
        ;; JVM compiler may have resolved valueOf(float) from a primitive. A
        ;; resolved valueOf(float) calls its own entry, and a call no overload
        ;; fits the Reflector's below.
        (cons "valueOf" jolt-parse-float)
        (cons "valueOf(reflect)" (lambda (x)
                                   (cond ((or (string? x) (jolt-nil? x)) (jolt-parse-float x))
                                         ((jfloat? x) x)
                                         (else (jolt-reflect-no-method "valueOf" 1)))))
        ;; Floats, as on the JVM: (str Float/MAX_VALUE) is 3.4028235E38
        (cons "MAX_VALUE" (make-jfloat 3.4028234663852886e38))
        (cons "MIN_VALUE" (make-jfloat 1.401298464324817e-45))
        (cons "MIN_NORMAL" (make-jfloat 1.1754943508222875e-38))
        (cons "POSITIVE_INFINITY" (make-jfloat +inf.0))
        (cons "NEGATIVE_INFINITY" (make-jfloat -inf.0))
        (cons "NaN" (make-jfloat +nan.0))
        ;; the raw bits keep a signaling NaN Float's own pattern
        (cons "floatToRawIntBits"
              (lambda (x) (u32->s32 (jolt-float-raw-bits x (lambda (v) (jolt-unbox-float v))))))
        (cons "floatToRawIntBits(d2f0)"
              (lambda (x) (u32->s32 (jolt-float-raw-bits x (lambda (v) (jolt-d2f v))))))
        (cons "intBitsToFloat" (lambda (n) (jolt-int-bits->float n))))))

;; Double.toHexString and Float.toHexString: the JDK's spelling of the bits, a
;; normal value 1.<hex>p<exponent> and a subnormal 0.<hex>p-1022, the fraction's
;; trailing zeros dropped down to one digit. A Float subnormal is the double
;; spelling of its value scaled into the double's subnormal range, as the JDK
;; writes it, with p-126 for p-1022.
(define (double-hex-string d)
  (cond
    ((nan? d) "NaN")
    ((infinite? d) (if (> d 0.0) "Infinity" "-Infinity"))
    (else
     (let* ((bits (dbl->raw-bits d))
            (e (bitwise-and (bitwise-arithmetic-shift-right bits 52) #x7FF))
            (m (bitwise-and bits #xFFFFFFFFFFFFF))
            (sign (if (>= bits dbl-sign-bit) "-0x" "0x")))
       (if (and (= e 0) (= m 0))
           (string-append sign "0.0p0")
           (let* ((h (number->string (+ m (expt 2 52)) 16))   ; 1, then the 13 digits
                  (digits (string-downcase (substring h 1 14)))
                  (end (let loop ((i 13))
                         (if (and (> i 1) (char=? (string-ref digits (- i 1)) #\0)) (loop (- i 1)) i))))
             (string-append sign (if (= e 0) "0." "1.") (substring digits 0 end)
                            "p" (number->string (if (= e 0) -1022 (- e 1023))))))))))
(define (float-hex-string f)
  (if (and (< (abs f) 1.1754943508222875e-38) (not (= f 0.0)))
      (let ((s (double-hex-string (* f (expt 2.0 -896)))))
        (string-append (substring s 0 (- (string-length s) 5)) "-126"))
      (double-hex-string f)))
;; Float.float16ToFloat(short) and floatToFloat16(float), IEEE 754 binary16 to
;; and from binary32 as the JDK converts them: round to nearest even. A NaN is
;; what HotSpot's intrinsic (the hardware conversion, which JDK 21 uses in the
;; interpreter as well) answers, not the Java fallback's: it comes out quiet,
;; with its sign and the payload bits that fit, and the rest dropped.
(define (float16->jfloat h)
  (let* ((sign (bitwise-and h #x8000)) (e (bitwise-arithmetic-shift-right (bitwise-and h #x7C00) 10)) (m (bitwise-and h #x3FF)))
    (cond
      ((= e 0) (make-jfloat (let ((v (* (exact->inexact m) (expt 2.0 -24)))) (if (= sign 0) v (- v)))))
      ((= e 31) (if (= m 0)
                       (make-jfloat (if (= sign 0) +inf.0 -inf.0))
                       (jolt-int-bits->float (bitwise-ior (bitwise-arithmetic-shift-left sign 16) #x7FC00000 (bitwise-arithmetic-shift-left m 13)))))
      (else (jolt-int-bits->float (bitwise-ior (bitwise-arithmetic-shift-left sign 16) (bitwise-arithmetic-shift-left (+ (- e 15) 127) 23) (bitwise-arithmetic-shift-left m 13)))))))
(define (float-bits->float16 b)
  (let* ((sign (bitwise-and (bitwise-arithmetic-shift-right b 16) #x8000)) (a (bitwise-and b #x7FFFFFFF)))
    (unsigned->signed
     (cond
       ((> a #x7F800000)                      ; NaN: sign, then the payload's high bits
        (bitwise-ior sign #x7E00 (bitwise-and (bitwise-arithmetic-shift-right b 13) #x3FF)))
       ((>= a #x477FF000) (bitwise-ior sign #x7C00)) ; at or past MAX_VALUE + 1/2 ulp: infinity
       ((<= a #x33000000) sign)                ; at or below half the least subnormal: zero
       (else
        (let* ((exp (- (bitwise-arithmetic-shift-right a 23) 127))
               (delta (if (< exp -14) (- -14 exp) 0))
               (exp (if (< exp -14) -15 exp))
               (signif (bitwise-ior (bitwise-and b #x7FFFFF) (if (> delta 0) #x800000 0)))
               (bits (bitwise-arithmetic-shift-right signif (+ 13 delta)))
               (lsb (bitwise-and signif (bitwise-arithmetic-shift-left 1 (+ 13 delta))))
               (round (bitwise-and signif (bitwise-arithmetic-shift-left 1 (+ 12 delta))))
               (sticky (bitwise-and signif (- (bitwise-arithmetic-shift-left 1 (+ 12 delta)) 1)))
               (bits (if (and (not (= round 0)) (not (= (bitwise-ior lsb sticky) 0))) (+ bits 1) bits)))
          (bitwise-ior sign (+ (bitwise-arithmetic-shift-left (+ exp 15) 10) bits)))))
     16)))
;; a short parameter the compiler resolves: RT.shortCast
(define (jolt-unbox-short x)
  (cond ((and (fixnum? x) (>= x -32768) (<= x 32767)) x)
        ((jolt-nil? x)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"java.lang.Number.doubleValue()\" because \"x\" is null"))
        ((or (number? x) (jfloat? x) (jbigdec? x)) (jolt-short-cast x))
        (else (jolt-checkcast-fail x "java.lang.Number"))))
(register-class-statics! "Double"
  (list (cons "toHexString" (lambda (x) (double-hex-string (jolt-unbox-double x))))))
(register-class-statics! "Float"
  (append
   (float-member "toHexString" (d) (float-hex-string d))
   (list (cons "float16ToFloat" (lambda (h) (float16->jfloat (bitwise-and (jolt-unbox-short h) #xFFFF))))
         ;; the raw bits, so a NaN Float keeps its payload
         (cons "floatToFloat16"
               (lambda (x) (float-bits->float16 (jolt-float-raw-bits x (lambda (v) (jolt-unbox-float v))))))
         (cons "floatToFloat16(d2f0)"
               (lambda (x) (float-bits->float16 (jolt-float-raw-bits x (lambda (v) (jolt-d2f v)))))))))

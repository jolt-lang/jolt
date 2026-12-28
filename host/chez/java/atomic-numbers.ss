;; atomic-numbers.ss — AtomicInteger and AtomicLong as the java.lang.Numbers they
;; are.
;;
;; On the JVM an atomic is a Number with no arithmetic category of its own, so
;; Numbers.ops takes it as a long: (+ (AtomicLong. 1) 1) is 2, (nth v (AtomicLong. 1))
;; and (aget a (AtomicLong. 1)) read element 1, (= (AtomicLong. 1) 1) is true. This
;; file registers the two with the hooks that own those answers, as
;; java/bigdec.ss does for BigDecimal and float.ss for Float. AtomicBoolean and
;; AtomicReference are no Numbers and stay out.
;;
;; What an atomic is NOT: an integer (integer? and int? are false, so it is no key
;; of a vector, and even? and the bit operations refuse it), Comparable, or equal
;; to its value under .equals or hash — each is its own object, since its value
;; changes. = to a number but hashed apart from it, one makes a poor map key, on the
;; JVM too: an array map takes two atomics holding 5 for one key, a hash map for two,
;; but for the 1 time in 32 that their hashes share a slot.
;;
;; Every operation reads the atomic once. After bigdec.ss and float.ss, whose
;; numbers an unboxed atomic then meets by their own arms.

(define (atomic-number-unbox x) (if (atomic-number? x) (unbox (atomic-box x)) x))

(register-boxed-number-arms! atomic-number? atomic-number-unbox)

;; The casts and an index read the value. RT.longCast reads a Number it does not
;; know through doubleValue, so past 2^53 the JVM's (long an-atomic) rounds; the
;; exact value is answered here, as (unchecked-long an-atomic) answers there.
(register-num-arm! 'cast-truncate-slow
  (lambda (prev) (lambda (x) (if (atomic-number? x) (atomic-number-unbox x) (prev x)))))
(register-num-arm! 'double-slow
  (lambda (prev) (lambda (x) (if (atomic-number? x) (exact->inexact (atomic-number-unbox x)) (prev x)))))

;; hash is Object.hashCode's, so a hash map finds an atomic it holds after the value
;; has changed. Registered because a type with an = arm no longer hashes by identity on its own.
(register-hash-arm! atomic-number? jolt-identity-hasheq)
;; Numbers.equal, over the long; and Numbers.compare, which takes a pair of
;; Numbers only: an atomic against anything else is the core's refusal.
(define (atomic-number-either? a b) (or (atomic-number? a) (atomic-number? b)))
(register-eq-arm! atomic-number-either?
  (lambda (a b) (jolt=2 (atomic-number-unbox a) (atomic-number-unbox b))))
(register-compare-arm!
  (lambda (a b) (and (atomic-number-either? a b) (jolt-number? a) (jolt-number? b)))
  (lambda (a b) (jolt-compare (atomic-number-unbox a) (atomic-number-unbox b))))

;; Number's projections that the shared atomic table (host-static-classes.ss)
;; does not have: a long narrows to a short or a byte by its low bits.
(for-each
  (lambda (tag)
    (register-host-methods! tag
      (list (cons "doubleValue" (lambda (self) (jolt-double (atomic-number-unbox self))))
            (cons "floatValue" (lambda (self) (jolt-float (atomic-number-unbox self))))
            (cons "shortValue" (lambda (self) (unsigned->signed (bitwise-and (atomic-number-unbox self) #xffff) 16)))
            (cons "byteValue" (lambda (self) (unsigned->signed (bitwise-and (atomic-number-unbox self) #xff) 8))))))
  '("atomic-long" "atomic-integer"))

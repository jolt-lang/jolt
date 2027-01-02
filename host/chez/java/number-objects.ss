;; number-objects.ss — the java.lang.Numbers that are objects rather than values: an
;; AtomicInteger, an AtomicLong, and a proxy whose class is a Number.
;;
;; Numbers.ops knows the JDK's and Clojure's own number classes and takes any other
;; Number as a long: (+ (AtomicLong. 1) 1) is 2, (nth v (AtomicLong. 1)) and
;; (aget a (AtomicLong. 1)) read element 1, (= (AtomicLong. 1) 1) is true. This file
;; registers them with the hooks that own those answers, as java/bigdec.ss does for
;; BigDecimal and float.ss for Float. AtomicBoolean and AtomicReference are no
;; Numbers and stay out.
;;
;; What they are NOT: an integer (integer? and int? are false, so one is no key of a
;; vector, and even? and the bit operations refuse it) -- but for a proxy of
;; BigInteger, as one of BigDecimal is decimal? --, Comparable, or equal to
;; their value under .equals or hash — each is its own object, since its value may
;; change. = to a number but hashed apart from it, one makes a poor map key, on the
;; JVM too: an array map takes two atomics holding 5 for one key, a hash map for two,
;; but for the 1 time in 32 that their hashes share a slot.
;;
;; Every operation reads the object once.

;; ---- an atomic --------------------------------------------------------------------
(define (atomic-number-value x) (unbox (atomic-box x)))
(define (double-atomic-number? x)
  (and (jhost? x)
       (or (string=? (jhost-tag x) "double-adder")
           (string=? (jhost-tag x) "double-accumulator"))))
(define (double-atomic-number-value x)
  (if (string=? (jhost-tag x) "double-adder")
      (double-adder-sum x)
      (double-accumulator-get x)))

;; ---- a proxy ----------------------------------------------------------------------
;; It is called for its value, so a method the proxy's body has is the one that
;; answers, and a proxy over a class with a value of its own (an AtomicLong) answers
;; from that. Its longValue meets an exact number and its doubleValue a double; the
;; checked casts, an index and a double parameter are its doubleValue, the unchecked
;; casts, an array element and a string's key its longValue or intValue.
(define (number-proxy? x)
  (and (jreify? x) (jreify-proxy? x) (reify-isa? x "java.lang.Number")))
;; The method's answer, which the proxy's class unboxes as a Number.
(define (number-proxy-call x method unboxed)
  (let ((v (record-method-dispatch x method jolt-nil)))
    (if (jolt-nil? v)
        (throw-jvm 'NullPointerException
                   (string-append "Cannot invoke \"java.lang.Number." method
                                  "()\" because the return value of \"clojure.lang.IFn.invoke(Object)\" is null"))
        (unboxed v))))
(define (number-proxy-long x) (number-proxy-call x "longValue" jolt-unchecked-long))
(define (number-proxy-double x) (number-proxy-call x "doubleValue" jolt-double))

;; ---- both ---------------------------------------------------------------------------
(define (number-object? x) (and (record? x) (or (atomic-number? x) (double-atomic-number? x) (number-proxy? x))))
;; A proxy of BigInteger or BigDecimal has the value it was built with, which the
;; operations that ask instanceof use in place of longValue: any beside a ratio or a
;; BigDecimal, and a BigInteger's beside an integer past a long.
(define (number-proxy-of? x class) (and (record? x) (number-proxy? x) (reify-isa? x class)))
(define (number-proxy-big-integer? x) (number-proxy-of? x "java.math.BigInteger"))
(define (number-proxy-big-decimal? x) (number-proxy-of? x "java.math.BigDecimal"))
(define (number-proxy-exact x other)
  (cond ((jbigdec? other)
         (and (or (number-proxy-big-integer? x) (number-proxy-big-decimal? x)) (reify-delegate x)))
        ((not (and (number? other) (exact? other) (not (fixnum? other)))) #f)
        ((number-proxy-big-integer? x) (reify-delegate x))
        ((and (not (integer? other)) (number-proxy-big-decimal? x)) (jolt-rationalize (reify-delegate x)))
        (else #f)))
;; the number a proxy does arithmetic as, beside OTHER
(define (number-proxy-operand x other)
  (cond ((jolt-floating? other) (number-proxy-double x))
        ((number-proxy-exact x other))
        (else (number-proxy-long x))))
;; ...and either of them; X itself when it is no such object
(define (number-object-operand x other)
  (cond ((atomic-number? x) (atomic-number-value x))
        ((double-atomic-number? x) (double-atomic-number-value x))
        ((number-proxy? x) (number-proxy-operand x other))
        (else x)))

(define (jhost-number? x) (or (atomic-number? x) (double-atomic-number? x)))
(define (jhost-number-value x)
  (if (atomic-number? x) (atomic-number-value x) (double-atomic-number-value x)))
(register-num-kind! (record-type-descriptor jhost) jhost-number? (lambda (x other) (jhost-number-value x)))
(register-num-kind! (record-type-descriptor jreify) number-proxy? number-proxy-operand)

(register-num-arm! 'num-unbox
  (lambda (prev) (lambda (x) (cond ((atomic-number? x) (atomic-number-value x))
                                   ((double-atomic-number? x) (double-atomic-number-value x))
                                   (else (prev x))))))
;; RT.longCast takes a BigInteger's own value and any other Number's double, so past 2^53
;; the JVM's (long an-atomic) rounds; the exact value is answered here, as
;; (unchecked-long an-atomic) answers there.
(register-num-arm! 'long-cast-slow
  (lambda (prev)
    (lambda (x)
      (cond ((jbigdec? x) (prev x))     ; the usual one here: spare it the two questions
            ((atomic-number? x) (atomic-number-value x))
            ((double-atomic-number? x) (double-value->integer (double-atomic-number-value x)))
            ((number-proxy-big-integer? x) (jolt-long-cast (reify-delegate x)))
            (else (prev x))))))
(register-num-arm! 'cast-truncate-slow
  (lambda (prev)
    (lambda (x)
      (cond ((atomic-number? x) (atomic-number-value x))
            ((double-atomic-number? x) (double-value->integer (double-atomic-number-value x)))
            ;; (bigint x) and the casts ask instanceof BigInteger, BigDecimal first
            ((number-proxy-big-integer? x) (reify-delegate x))
            ((number-proxy-big-decimal? x) (prev (reify-delegate x)))
            ((number-proxy? x) (double-value->integer (number-proxy-double x)))
            (else (prev x))))))
(register-num-arm! 'double-slow
  (lambda (prev)
    (lambda (x)
      (cond ((atomic-number? x) (exact->inexact (atomic-number-value x)))
            ((double-atomic-number? x) (double-atomic-number-value x))
            ((number-proxy? x) (number-proxy-double x))
            (else (prev x))))))
(register-num-arm! 'float-slow
  (lambda (prev)
    (lambda (x)
      (cond ((atomic-number? x) (jolt-unchecked-float->flonum (atomic-number-value x)))
            ((double-atomic-number? x) (jolt-unchecked-float->flonum (double-atomic-number-value x)))
            ((number-proxy? x) (number-proxy-call x "floatValue" jolt-unchecked-float->flonum))
            (else (prev x))))))
(register-num-arm! 'integral-value-slow
  (lambda (prev)
    (lambda (x bits)
      (cond ((not (number-proxy? x)) (prev x bits))
            ((fx=? bits 64) (number-proxy-long x))
            (else (number-proxy-call x "intValue" jolt-unchecked-int))))))

;; = between two Numbers. It is by value and category, one of these being
;; an integer whatever it meets, so its longValue or, beside a BigInt, a BigInteger's
;; own value; against anything else it is the object's own equals.
(define (number-object-integer x other)
  (number-object-operand x (if (and (number? other) (exact? other) (integer? other)) other 0)))
(define (number-object-pair? a b)
  (and (or (number-object? a) (number-object? b)) (jolt-number? a) (jolt-number? b)))
(register-eq-arm-last! number-object-pair?
  (lambda (a b) (or (eq? a b) (jolt=2 (number-object-integer a b) (number-object-integer b a)))))
;; hash is the object's hashCode: a proxy's own, that of the value a proxy of BigInteger
;; or BigDecimal was built with, else Object's, so a hash map finds an atomic it holds
;; after the value has changed. Registered because a type with an = arm no longer
;; hashes by identity on its own.
(register-hash-arm! number-object?
  (lambda (x)
    (cond ((and (jreify? x) (reify-declared-hash x)) => (lambda (h) (call-declared-hash h x)))
          ((number-proxy-big-integer? x) (big-integer-hashcode (reify-delegate x)))
          ((number-proxy-big-decimal? x) (jbigdec-java-hashcode (reify-delegate x)))
          (else (jolt-identity-hasheq x)))))
;; print-method writes a Number as its str, a BigDecimal with an M behind it; an
;; atomic's arm is by its box (host-static-classes.ss)
(register-pr-arm! number-proxy?
  (lambda (x)
    (let ((s (java-string-of x)))
      (if (number-proxy-big-decimal? x) (string-append s "M") s))))

;; ---- integer? and decimal?, which ask the class ---------------------------------------
(set! number-object-integer? number-proxy-big-integer?)
(register-num-arm! 'decimal? (lambda (prev) (lambda (x) (or (prev x) (number-proxy-big-decimal? x)))))
(def-var! "clojure.core" "decimal?" jolt-decimal?)

;; ---- Number's own methods -------------------------------------------------------------
(define (int-low-bits n mask bits) (unsigned->signed (bitwise-and n mask) bits))
;; the projections that the shared atomic table (host-static-classes.ss) does not have
(for-each
  (lambda (tag)
    (register-host-methods! tag
      (list (cons "doubleValue" (lambda (self) (jolt-double (atomic-number-value self))))
            (cons "floatValue" (lambda (self) (jolt-unchecked-float (atomic-number-value self))))
            (cons "shortValue" (lambda (self) (int-low-bits (atomic-number-value self) #xffff 16)))
            (cons "byteValue" (lambda (self) (int-low-bits (atomic-number-value self) #xff 8))))))
  '("atomic-long" "atomic-integer"))
;; what a proxy's body leaves out: shortValue and byteValue are the low bits of
;; intValue, and the four abstract methods refuse
(register-abstract-methods! "java.lang.Number"
  (append
    (map (lambda (m) (cons m (lambda (self . _) (throw-jvm 'UnsupportedOperationException m))))
         '("intValue" "longValue" "floatValue" "doubleValue"))
    (map (lambda (r)
           (cons (car r)
                 (lambda (self) (int-low-bits (number-proxy-call self "intValue" jolt-unchecked-int) (cadr r) (caddr r)))))
         '(("shortValue" #xffff 16) ("byteValue" #xff 8)))))

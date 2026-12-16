;; array-hints.ss — the cast an array type hint makes, the one rule every hinted
;; array access follows.
;;
;; A hint (^doubles ^floats ^longs ^ints ^shorts ^bytes ^chars ^booleans
;; ^objects) is the JVM's checkcast to that array class, made where the body USES
;; the local as an array: aget, aset, alength, aclone. A parameter or local the
;; body never reads that way is never cast, so (defn f [^longs a] 1) answers 1
;; for nil or "x". Each use casts, and a value the hint does not fit raises what
;; the JVM's cast raises: nil the NullPointerException the operation names
;; ("Cannot load from long array"), anything else a ClassCastException naming
;; both classes ("class [I cannot be cast to class [J").
;;
;; What a hint fits is the ARRAY'S KIND, not its backing: a double[] and a
;; float[] share a flvector, and a long[], an int[] and a short[] an fxvector.
;; A primitive hint fits its own element kind only. ^objects fits any reference
;; array -- an Object[], a String[], an int[][] -- since each is an Object[] on
;; the JVM, and no primitive one.
;;
;; The back end lowers every hinted access through this rule
;; (jolt.passes.numeric array-rules, :akind on the node): the helpers in
;; natives-array.ss take the hint as their last argument and cast with
;; jolt-array-cast; an inline flvector read casts with jolt-fl-backing; and a
;; ^doubles/^floats parameter or let local casts once where it is bound
;; (jolt-array-vec-of), since its backing never changes. That one may not raise
;; at the binding, so a value it does not fit binds as an array-cast-miss, and
;; the flvector-ref the body makes on it faults: host-faults.ss words that
;; fault from the miss, with the same procedures.
;;
;; Loaded before host-faults.ss, which reads array-cast-miss? on any fault.
;; jolt-array?, jolt-array-kind and jolt-array-vec are natives-array.ss's,
;; loaded later: the macros here expand only where a cast is used, and there
;; the adapter's define-record-type open-codes the test and the reads that
;; follow it as one type test (scheme-adapter-runtime.ss).

;; The runtime takes a hint as the element kind it fits, spelled as
;; jolt-array-kind spells an array's: ^doubles is 'double, ^longs 'long, ...,
;; and ^objects is 'object (jolt.backend-scheme.session akind-lit). An array of
;; kind K fits hint E when K is E, or when E is 'object and K is a typed
;; reference array's component class (a string): one eq? in the common case.
(define-syntax array-hint-fits?
  (syntax-rules ()
    ((_ kind e)
     (let ((k kind) (h e))
       (or (eq? k h) (and (eq? h 'object) (string? k)))))))

;; The JVM class a hint casts to: "[J", or "[Ljava.lang.Object;" for ^objects.
(define (array-hint-class e) (na-kind-class-name e))
;; The hint an IR node's :akind names (:longs -> 'long), for Tier-0, which
;; reads the keyword's name; the back end spells it the same way.
(define (array-hint-of-akind name)
  (cdr (assoc name '(("doubles" . double) ("floats" . float) ("longs" . long) ("ints" . int)
                     ("shorts" . short) ("bytes" . byte) ("chars" . char) ("booleans" . boolean)
                     ("objects" . object)))))

;; The exception the cast of X raises, for operation OP: 'load (aget), 'store
;; (aset), 'length (alength) or 'clone (aclone). The JVM names the null
;; EXPRESSION ("because \"xs\" is null"); jolt sees the value, so "the array".
(define (array-cast-fault-class x)
  (if (jolt-nil? x) "java.lang.NullPointerException" "java.lang.ClassCastException"))
(define (array-cast-fault-message x h op)
  (if (jolt-nil? x)
      (let ((word (if (memq h '(byte boolean)) "byte/boolean" (symbol->string h))))
        (case op
          ((load) (string-append "Cannot load from " word " array because the array is null"))
          ((store) (string-append "Cannot store to " word " array because the array is null"))
          ((length) "Cannot read the array length because the array is null")
          (else (string-append "Cannot invoke \"" (array-hint-class h)
                               ".clone()\" because the array is null"))))
      (string-append "class " (if (jolt-array? x) (na-array-class-name x) (jolt-class-label x))
                     " cannot be cast to class " (array-hint-class h))))
(define (jolt-array-cast-fail x h op)
  (jolt-throw (jolt-host-throwable (array-cast-fault-class x)
                                   (array-cast-fault-message x h op))))

;; Whether X is an array hint H fits: the cast's whole test.
(define-syntax array-cast-fits?
  (syntax-rules ()
    ((_ x h) (let ((y x)) (and (jolt-array? y) (array-hint-fits? (jolt-array-kind y) h))))))
;; BODY with the variable A cast to hint H for operation OP, else the raise. The
;; raise is in tail position, so a helper whose cast succeeds takes no frame for
;; it: binding the cast's value (let* ((a (cast a ...))) ...) made each boxed
;; hinted read ~1ns dearer (bench/arrays 877 -> 940 ms).
(define-syntax with-array-cast
  (syntax-rules ()
    ((_ (a h op) body ...)
     (if (array-cast-fits? a h) (let () body ...) (jolt-array-cast-fail a h op)))))
;; X cast to hint H for operation OP, as an expression: X itself when it fits.
(define-syntax jolt-array-cast
  (syntax-rules ()
    ((_ a h op) (let ((x a)) (with-array-cast (x h op) x)))))

;; The backing flvector of A cast to ^doubles or ^floats, for an inline
;; flvector-ref / flvector-set! (calls.clj emit-fl-aget / emit-fl-aset).
(define-syntax jolt-fl-backing
  (syntax-rules ()
    ((_ a h op) (jolt-array-vec (jolt-array-cast a h op)))))

;; What a ^doubles/^floats binding casts to when the value does not fit: the
;; value and the hint, for the read through it to fault on and be worded from.
(define-record-type (array-cast-miss make-array-cast-miss array-cast-miss?)
  (fields value hint) (nongenerative jolt-array-cast-miss-v1))

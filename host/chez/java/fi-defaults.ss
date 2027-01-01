;; fi-defaults.ss — interfaces' default methods, and those and the static methods
;; of the java.util.function interfaces and java.util.Comparator.
;;
;; On the JVM every Predicate has negate/and/or, every Function andThen/compose,
;; every Consumer andThen, whatever implements it: a lambda, a reify, or the
;; adapter Clojure 1.12 wraps a fn in for a ^Predicate-hinted local. Here an
;; interface's defaults are registered against its NAME (iface-defaults!) and found
;; through the receiver's class graph (value-host-tags) at the end of the dispatch
;; chain (dispatch-miss, records-dispatch.ss), so a reify or deftype that declares
;; the interface answers them unless it defines the method itself. java.util's
;; collection interfaces register theirs in coll-defaults.ss and
;; jutil-coll-views.ss.
;;
;; What a default answers is again an instance of a functional interface: a jhost
;; tagged "fi-lambda:<interface>" over a Scheme procedure (jolt-fi-call calls it
;; directly). Its class is <interface>$$Lambda, a subtype of the interface, so
;; instance? holds and its own defaults chain: (.negate (.and p q)).
;;
;; Loaded after host-static-classes.ss (register-class-statics!) and
;; class-hierarchy.ss (jhost-tag->fqn).

;; interface -> (abstract method name, its argument count)
(define fi-iface-methods
  '(("java.util.function.Function" "apply" 1)
    ("java.util.function.BiFunction" "apply" 2)
    ("java.util.function.UnaryOperator" "apply" 1)
    ("java.util.function.BinaryOperator" "apply" 2)
    ("java.util.function.Predicate" "test" 1)
    ("java.util.function.BiPredicate" "test" 2)
    ("java.util.function.IntPredicate" "test" 1)
    ("java.util.function.LongPredicate" "test" 1)
    ("java.util.function.DoublePredicate" "test" 1)
    ("java.util.function.Consumer" "accept" 1)
    ("java.util.function.BiConsumer" "accept" 2)
    ("java.util.function.IntConsumer" "accept" 1)
    ("java.util.function.LongConsumer" "accept" 1)
    ("java.util.function.DoubleConsumer" "accept" 1)
    ("java.util.function.Supplier" "get" 0)
    ("java.util.function.IntUnaryOperator" "applyAsInt" 1)
    ("java.util.function.LongUnaryOperator" "applyAsLong" 1)
    ("java.util.function.DoubleUnaryOperator" "applyAsDouble" 1)
    ("java.util.Comparator" "compare" 2)))

(define (fi-lambda-tag iface) (string-append "fi-lambda:" iface))
(define (make-fi-lambda iface proc) (make-jhost (fi-lambda-tag iface) (vector proc)))

;; Each interface's lambda class: the tag's class, a subtype of the interface,
;; answering the abstract method by calling its procedure. Fixed arities, so the
;; host-method arity check reads the method's real shape. The class is final, its
;; package's own and written in no other.
(for-each
 (lambda (e)
   (let* ((iface (car e)) (tag (fi-lambda-tag iface)) (fqn (string-append iface "$$Lambda")))
     (hashtable-set! jhost-tag->fqn tag fqn)
     (jch-register-supers! fqn (list iface))
     (jch-mark-final! fqn) (jch-mark-inner! fqn) (jch-mark-package-private! fqn)
     (register-host-methods! tag
       (list (cons (cadr e)
                   (case (caddr e)
                     ((0) (lambda (self) ((fi-lambda-proc self))))
                     ((1) (lambda (self a) ((fi-lambda-proc self) a)))
                     (else (lambda (self a b) ((fi-lambda-proc self) a b)))))))))
 fi-iface-methods)
;; Comparator's own methods answer serializable lambdas
(jch-register-supers! "java.util.Comparator$$Lambda" '("java.util.Comparator" "java.io.Serializable"))

;; ---- the defaults ------------------------------------------------------------
;; interface -> ((method-name argc proc) ...); proc takes the receiver first.
(define iface-default-tbl (make-hashtable string-hash string=?))
(define iface-default-mu (make-mutex))
;; a shim's tag list -> the rows found through it, ((method-name argc proc) ...):
;; a class's methods are looked up many times and its interfaces change never
(define iface-default-memo (make-weak-eq-hashtable))
(define (iface-defaults! iface rows)
  (jolt-with-mutex iface-default-mu
    (hashtable-set! iface-default-tbl iface (append rows (hashtable-ref iface-default-tbl iface '())))
    (set! iface-default-memo (make-weak-eq-hashtable))))
(define (iface-default-rows iface) (hashtable-ref iface-default-tbl iface '()))
(define (iface-default-pick rows name argc)
  (find (lambda (r) (and (fx=? (cadr r) argc) (string=? (car r) name))) rows))

(define (fi-test p args) (jolt-truthy? (apply jolt-fi-call p "test" args)))
;; negate / and / or of a predicate interface, over its test arity
(define (fi-predicate-defaults! iface)
  (iface-defaults! iface
    (list (list "negate" 0
                (lambda (self) (make-fi-lambda iface (lambda args (not (fi-test self args))))))
          (list "and" 1
                (lambda (self o)
                  (make-fi-lambda iface (lambda args (and (fi-test self args) (fi-test o args))))))
          (list "or" 1
                (lambda (self o)
                  (make-fi-lambda iface (lambda args (or (fi-test self args) (fi-test o args)))))))))
(for-each fi-predicate-defaults!
          '("java.util.function.Predicate" "java.util.function.BiPredicate"
            "java.util.function.IntPredicate" "java.util.function.LongPredicate"
            "java.util.function.DoublePredicate"))

;; andThen / compose of a one-argument function interface whose argument and
;; result interfaces share the method name (Function, IntUnaryOperator, …)
(define (fi-unary-defaults! iface m)
  (iface-defaults! iface
    (list (list "andThen" 1
                (lambda (self g)
                  (make-fi-lambda iface (lambda (x) (jolt-fi-call g m (jolt-fi-call self m x))))))
          (list "compose" 1
                (lambda (self g)
                  (make-fi-lambda iface (lambda (x) (jolt-fi-call self m (jolt-fi-call g m x)))))))))
(fi-unary-defaults! "java.util.function.Function" "apply")
(fi-unary-defaults! "java.util.function.IntUnaryOperator" "applyAsInt")
(fi-unary-defaults! "java.util.function.LongUnaryOperator" "applyAsLong")
(fi-unary-defaults! "java.util.function.DoubleUnaryOperator" "applyAsDouble")
;; BiFunction.andThen(Function): a BiFunction applying the Function to the result
(iface-defaults! "java.util.function.BiFunction"
  (list (list "andThen" 1
              (lambda (self g)
                (make-fi-lambda "java.util.function.BiFunction"
                  (lambda (a b) (jolt-fi-call g "apply" (jolt-fi-call self "apply" a b))))))))
;; Consumer.andThen(Consumer): both, in order
(define (fi-consumer-defaults! iface)
  (iface-defaults! iface
    (list (list "andThen" 1
                (lambda (self o)
                  (make-fi-lambda iface
                    (lambda args
                      (apply jolt-fi-call self "accept" args)
                      (apply jolt-fi-call o "accept" args)
                      jolt-nil)))))))
(for-each fi-consumer-defaults!
          '("java.util.function.Consumer" "java.util.function.BiConsumer"
            "java.util.function.IntConsumer" "java.util.function.LongConsumer"
            "java.util.function.DoubleConsumer"))

;; Comparator's reversed and thenComparing*, and its static comparing* and nulls*:
;; each answers a Comparator that compares through the ones it was made from.
(define (cmp-lambda proc) (make-fi-lambda "java.util.Comparator" proc))
(define (cmp-need! x) (when (jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil)))
(define (cmp-key-fn? x) (or (rd-ifn? x) (rd-instance-of? "java.util.function.Function" x)))
;; by what the key extractor F answers from METHOD, for each side in turn. IFACE is
;; the functional interface F is passed as.
(define (cmp-by f iface method compare)
  (cmp-need! f)
  (unless (or (rd-ifn? f) (rd-instance-of? iface f)) (jolt-cast-throw f iface))
  (cmp-lambda (lambda (a b)
                (let* ((ka (jolt-fi-call f method a)) (kb (jolt-fi-call f method b))) (compare ka kb)))))
(define (cmp-natural a b)
  (when (jolt-nil? a)
    (throw-jvm 'NullPointerException
               "Cannot invoke \"java.lang.Comparable.compareTo(Object)\" because the return value of \"java.util.function.Function.apply(Object)\" is null"))
  (tm-natural-compare a b))
(define cmp-comparing
  (case-lambda
    ((f) (cmp-by f "java.util.function.Function" "apply" cmp-natural))
    ((f c) (cmp-need! c) (cmp-by f "java.util.function.Function" "apply" (tm-comparator->cmpf c)))))
;; a fn's answer as the primitive its functional interface returns: an integer no int
;; holds overflows
(define (cmp-int-key x)
  (if (and (number? x) (exact? x) (integer? x) (not (<= -2147483648 x 2147483647)))
      (throw-jvm 'ArithmeticException "integer overflow")
      (jolt-int-cast x)))
(define (cmp-order a b) (cond ((< a b) -1) ((> a b) 1) (else 0)))
(define (cmp-comparing-int f)
  (cmp-by f "java.util.function.ToIntFunction" "applyAsInt" (lambda (a b) (cmp-order (cmp-int-key a) (cmp-int-key b)))))
(define (cmp-comparing-long f)
  (cmp-by f "java.util.function.ToLongFunction" "applyAsLong" (lambda (a b) (cmp-order (jolt-long-cast a) (jolt-long-cast b)))))
(define (cmp-comparing-double f)
  (cmp-by f "java.util.function.ToDoubleFunction" "applyAsDouble" (lambda (a b) (jolt-double-compare (jolt-double a) (jolt-double b)))))
;; Comparators.NullComparator: nil before or after everything else, and two others by
;; REAL, which may be nil (they are equal). State #(nil-first? real).
(define (make-null-comparator first? real)
  (unless (or (jolt-nil? real) (jolt-comparator? real)) (jolt-cast-throw real "java.util.Comparator"))
  (make-jhost "null-comparator" (vector first? real)))
(hashtable-set! jhost-tag->fqn "null-comparator" "java.util.Comparators$NullComparator")
(jch-register-supers! "java.util.Comparators$NullComparator" '("java.util.Comparator" "java.io.Serializable"))
(define-jhost-tag-pred (null-comparator? t) (string=? t "null-comparator"))
(define (ncmp-first? c) (vector-ref (jhost-state c) 0))
(define (ncmp-real c) (vector-ref (jhost-state c) 1))
(register-host-methods! "null-comparator"
  (list (cons "compare" (lambda (self a b)
                          (cond ((jolt-nil? a) (cond ((jolt-nil? b) 0) ((ncmp-first? self) -1) (else 1)))
                                ((jolt-nil? b) (if (ncmp-first? self) 1 -1))
                                ((jolt-nil? (ncmp-real self)) 0)
                                (else ((tm-comparator->cmpf (ncmp-real self)) a b)))))
        (cons "reversed" (lambda (self)
                           (let ((real (ncmp-real self)))
                             (make-null-comparator (not (ncmp-first? self)) (if (jolt-nil? real) real (tm-reverse-of real))))))))
;; thenComparing(Comparator); a NullComparator keeps nil where it is and refines REAL
(define (cmp-then self other)
  (cmp-need! other)
  (if (null-comparator? self)
      (make-null-comparator (ncmp-first? self)
                            (if (jolt-nil? (ncmp-real self)) other (cmp-then (ncmp-real self) other)))
      (let ((by-self (tm-comparator->cmpf self)) (by-other (tm-comparator->cmpf other)))
        (cmp-lambda (lambda (a b) (let ((r (by-self a b))) (if (eqv? r 0) (by-other a b) r)))))))
;; the others go through SELF's thenComparing(Comparator), which its type may define
(define (cmp-then-by self other) (record-method-dispatch self "thenComparing" (list->cseq (list other))))
(iface-defaults! "java.util.Comparator"
  (list (list "reversed" 0 tm-reverse-of)
        ;; thenComparing(Comparator) or thenComparing(Function). A fn is a Comparator,
        ;; which the Reflector prefers; a keyword or a map is only a Function.
        (list "thenComparing" 1
              (lambda (self x)
                (cond ((or (jolt-nil? x) (jolt-comparator? x)) (cmp-then self x))
                      ((cmp-key-fn? x) (cmp-then self (cmp-comparing x)))
                      (else (no-method-throw "thenComparing" self 1)))))
        (list "thenComparing" 2 (lambda (self f c) (cmp-then-by self (cmp-comparing f c))))
        (list "thenComparingInt" 1 (lambda (self f) (cmp-then-by self (cmp-comparing-int f))))
        (list "thenComparingLong" 1 (lambda (self f) (cmp-then-by self (cmp-comparing-long f))))
        (list "thenComparingDouble" 1 (lambda (self f) (cmp-then-by self (cmp-comparing-double f))))))
;; thenComparing(Function), which a call whose argument the compiler types a Function
;; resolves to (records-interop.ss)
(def-var! "jolt.host" "comparator-then-by-key" (lambda (self f) (cmp-then-by self (cmp-comparing f))))

;; The row for NAME at ARGC arguments among the interfaces TAGS names that FROM?
;; lets one come from, with its interface in front, or #f. The most specific
;; interface's wins, as for a JVM class: a List's removeFirst, not
;; SequencedCollection's.
(define (iface-default-among tags name argc from?)
  (let loop ((tags tags) (best #f))
    (if (null? tags)
        best
        (let* ((rows (hashtable-ref iface-default-tbl (car tags) #f))
               (r (and rows (iface-default-pick rows name argc))))
          (loop (cdr tags)
                (if (and r (from? (car tags)) (or (not best) (jch-isa? (car tags) (car best))))
                    (cons (car tags) r)
                    best))))))
(define (iface-default-shim tags name argc)
  (let ((known (iface-default-pick (jolt-with-mutex iface-default-mu (hashtable-ref iface-default-memo tags '()))
                                   name argc)))
    (if known
        (caddr known)
        (let ((hit (iface-default-among tags name argc (lambda (iface) #t))))
          (and hit
               (begin
                 (jolt-with-mutex iface-default-mu
                   (hashtable-set! iface-default-memo tags
                                   (cons (cdr hit) (hashtable-ref iface-default-memo tags '()))))
                 (cadddr hit)))))))
;; The same among the interfaces of a type of the program, which has only what the
;; interface itself has a body for (a shim also has what its abstract class writes:
;; Map's isEmpty is AbstractMap's). An interface that declares the method again,
;; abstract, takes the default back, as Deque does SequencedCollection's getFirst.
(define (iface-default-own tags name argc)
  (let ((abstract? (lambda (iface) (iface-abstract-method? iface name argc))))
    (let ((hit (iface-default-among tags name argc (lambda (iface) (not (abstract? iface))))))
      (and hit
           (not (exists (lambda (t) (and (abstract? t) (jch-isa? t (car hit)))) tags))
           (cadddr hit)))))
;; A proxy has what its abstract class inherits. A method of the interfaces beside
;; it is the proxy's own to refuse when its body has none, a default included.
(define (iface-default-proxy tags name argc)
  (let ((hit (iface-default-among tags name argc (lambda (iface) #t))))
    (and hit
         (if (exists (lambda (c) (and (hashtable-ref abstract-methods-tbl c #f) (jch-isa? c (car hit)))) tags)
             (cadddr hit)
             (lambda (self . args) (throw-jvm 'UnsupportedOperationException name))))))
;; The default METHOD-NAME of ARGC arguments OBJ's class inherits, or #f. A fn is a
;; Comparator.
(define (iface-default-find obj method-name argc)
  (cond
    ((jhost? obj) (iface-default-shim (value-host-tags obj) method-name argc))
    ((jrec? obj) (iface-default-own (value-host-tags obj) method-name argc))
    ((jreify? obj)
     ((if (jreify-proxy? obj) iface-default-proxy iface-default-own) (value-host-tags obj) method-name argc))
    ((and (procedure? obj) (jolt-fn? obj))
     (let ((r (iface-default-pick (iface-default-rows "java.util.Comparator") method-name argc)))
       (and r (caddr r))))
    (else #f)))
(set-iface-default-hook! iface-default-find)

;; ---- statics -------------------------------------------------------------------
(register-class-statics! "java.util.function.Function"
  (list (cons "identity" (lambda () (make-fi-lambda "java.util.function.Function" (lambda (x) x))))))
(register-class-statics! "java.util.function.UnaryOperator"
  (list (cons "identity" (lambda () (make-fi-lambda "java.util.function.UnaryOperator" (lambda (x) x))))))
(register-class-statics! "java.util.function.Predicate"
  (list (cons "not" (lambda (p)
                      (make-fi-lambda "java.util.function.Predicate"
                        (lambda (x) (not (fi-test p (list x)))))))
        ;; isEqual(target): Objects.equals against the target
        (cons "isEqual" (lambda (t)
                          (make-fi-lambda "java.util.function.Predicate"
                            (lambda (x) (objects-equals? t x)))))))
(register-class-statics! "java.util.Comparator"
  (list (cons "comparing" cmp-comparing)
        (cons "comparingInt" cmp-comparing-int)
        (cons "comparingLong" cmp-comparing-long)
        (cons "comparingDouble" cmp-comparing-double)
        (cons "nullsFirst" (lambda (c) (make-null-comparator #t c)))
        (cons "nullsLast" (lambda (c) (make-null-comparator #f c)))))
;; Map.Entry's comparators, and its copyOf: a KeyValueHolder, as Map.entry answers
(define (cmp-entry-part m) (lambda (e) (record-method-dispatch e m jolt-nil)))
(define (cmp-entries m)
  (let ((part (cmp-entry-part m)))
    (case-lambda
      (() (cmp-lambda (lambda (a b) (let* ((x (part a)) (y (part b))) (cmp-entry-natural m x y)))))
      ((c) (cmp-need! c)
           (let ((cmpf (tm-comparator->cmpf c)))
             (cmp-lambda (lambda (a b) (let* ((x (part a)) (y (part b))) (cmpf x y)))))))))
(define (cmp-entry-natural m x y)
  (when (jolt-nil? x)
    (throw-jvm 'NullPointerException
               (string-append "Cannot invoke \"java.lang.Comparable.compareTo(Object)\" because the return value of \"java.util.Map$Entry."
                              m "()\" is null")))
  (tm-natural-compare x y))
(register-class-statics! "java.util.Map$Entry"
  (list (cons "comparingByKey" (cmp-entries "getKey"))
        (cons "comparingByValue" (cmp-entries "getValue"))
        (cons "copyOf" (lambda (e)
                         (cmp-need! e)
                         (if (and (jhost? e) (string=? (jhost-tag e) "jx-kvholder"))
                             e
                             (make-jx-kv (record-method-dispatch e "getKey" jolt-nil) (record-method-dispatch e "getValue" jolt-nil)))))))

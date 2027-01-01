;; jutil-concurrent.ss — java.util's legacy synchronized collections and the
;; java.util.concurrent ones (jolt-urj36): Vector, Stack, Hashtable, BitSet,
;; PriorityQueue, ConcurrentLinkedQueue, ConcurrentLinkedDeque,
;; CopyOnWriteArrayList, CopyOnWriteArraySet, ConcurrentSkipListMap and
;; ConcurrentSkipListSet. Each has its JDK 21 public API and class, the
;; iterator its JDK class answers (removing where the JDK's does), printing,
;; equality and hashing through the java.util registry, Clojure's seq / count /
;; get / contains? / nth where the JVM gives them, and a jolt.image codec
;; (image-codecs.ss).
;;
;; Thread safety, by class. Every lock here is a MONITOR, not a mutex: their
;; methods run user code (equals, hashCode, a comparator, a compute function),
;; which may park a fiber, and a fiber may hold a monitor across a park where a
;; held mutex would wedge its carrier (host/chez/locks.ss).
;;   - Vector, Stack and Hashtable hold their OWN monitor for every method, as
;;     their methods are synchronized on themselves, so (locking v …) around a
;;     walk excludes them as on the JVM; their iterators take it per step.
;;   - ConcurrentLinkedQueue / Deque hold a private monitor for every change and
;;     every step of an iterator; an iterator is weakly consistent: it walks the
;;     live node chain, skipping what was removed, and a node it stands on keeps
;;     its link onward after removal.
;;   - CopyOnWriteArrayList / Set and ConcurrentSkipListMap / Set are copy on
;;     write: a reader takes the published (immutable) array or tree with no
;;     lock; a writer, under a private monitor, builds the new one and publishes
;;     it with one store after a release fence. tools/cow-publish-model.pl checks
;;     that protocol (make cowpublishmodel).
;;   - PriorityQueue and BitSet are not thread-safe on the JVM either.
;;
;; Tags start "jx-", so they register through jutil-views.ss's jx table.
;; Loaded after jutil-views.ss, tree-map.ss and jutil-coll-views.ss, whose
;; helpers (jxc-*, jx-isa?) and reversed() view it uses.

;; ======================================================================================
;; Vector and Stack
;; ======================================================================================
;; State #(arraylist monitor capacity increment). The elements live in an ArrayList
;; of their own (host-static-classes.ss), which every method reaches under the
;; monitor, so Vector is ArrayList's representation and behavior with Vector's
;; lock, legacy methods and capacity accounting on top. capacity() follows the
;; JDK's growth rule (double, or grow by capacityIncrement), since programs
;; print it.
(define (vec-al v) (vector-ref (jhost-state v) 0))
(define (vec-mu v) (vector-ref (jhost-state v) 1))
(define (vec-cap v) (vector-ref (jhost-state v) 2))
(define (vec-cap! v c) (vector-set! (jhost-state v) 2 c))
(define (vec-incr v) (vector-ref (jhost-state v) 3))
(define (vec-size v) (al-cnt (vec-al v)))
;; the vector's own monitor, as Vector's methods are synchronized on it
(define (jx-own-monitor! h i) (vector-set! (jhost-state h) i (object-monitor h)) h)
(define (vec-list v) (jolt-call-with-monitor (vec-mu v) (lambda () (al->list (vec-al v)))))
;; slot 4 is modCount: every structural change bumps it, and an iterator that
;; sees it move throws ConcurrentModificationException, as Vector$Itr does
(define (make-jx-vector tag xs cap incr) (jx-own-monitor! (make-jhost tag (vector (make-arraylist xs) #f cap incr 0)) 1))
(define (vec-mod v) (vector-ref (jhost-state v) 4))
(define (vec-mod! v) (vector-set! (jhost-state v) 4 (fxand (fx+ 1 (vec-mod v)) #x3fffffff)))
(define vec-structural '("add" "addAll" "remove" "clear" "replaceAll" "sort" "removeFirst" "removeLast"))
;; a change only when it removes something, as Vector's bulkRemove counts one
(define vec-structural-if-changed '("removeIf"))
(define (vec-grow! v min)
  (let ((old (vec-cap v)))
    (when (> min old)
      (vec-cap! v (+ old (max (- min old) (if (> (vec-incr v) 0) (vec-incr v) old)))))))
(define (vec-call v m . args)
  (when (member m vec-structural) (vec-mod! v))
  (let ((r (jx-call (vec-al v) m args)))
    (when (and (member m vec-structural-if-changed) (jolt-truthy? r)) (vec-mod! v))
    r))
(define (vec-remove-range! v from n) (vec-mod! v) (al-remove-range! (vec-al v) from n))
;; The body under the monitor M, for a few reads that cannot raise, wait or run a program's
;; code: nothing is left to undo, so it needs no closure and no unwinding.
(define-syntax with-monitor-masked
  (syntax-rules ()
    ((_ m e ...)
     (let ((mon m))
       (monitor-enter-masked! mon)
       (let ((r (let () e ...)))
         (monitor-exit* mon #t)
         r)))))
(define-syntax with-vec
  (syntax-rules () ((_ v e ...) (jolt-call-with-monitor (vec-mu v) (lambda () e ...)))))
;; the ArrayList members a Vector answers as they are, under its lock
(define vec-plain
  '(("size" 0) ("isEmpty" 0) ("contains" 1) ("indexOf" 1) ("lastIndexOf" 1) ("toArray" 0 1)
    ("clear" 0) ("containsAll" 1) ("removeIf" 1)
    ("forEach" 1) ("replaceAll" 1) ("sort" 1) ("getFirst" 0) ("getLast" 0) ("removeFirst" 0) ("removeLast" 0)))
(define (vec-index-from xs x from step)
  ;; indexOf(o, index) / lastIndexOf(o, index): from INDEX in direction STEP
  (let ((v (list->vector xs)))
    (let loop ((i from))
      (cond ((or (fx<? i 0) (fx>=? i (vector-length v))) -1)
            ((objects-equals? x (vector-ref v i)) i)
            (else (loop (fx+ i step)))))))
(define (vec-index! v i)
  (cond ((fx>=? i (vec-size v)) (throw-exc "java.lang.ArrayIndexOutOfBoundsException" i))
        ((fx<? i 0) (throw-jvm 'ArrayIndexOutOfBoundsException
                               (string-append "Index " (number->string i) " out of bounds for length " (number->string (vec-cap v)))))))
;; elementAt, setElementAt and removeElementAt word an index past the end their own way
(define (vec-below-size! v i)
  (unless (fx<? i (vec-size v))
    (throw-jvm 'ArrayIndexOutOfBoundsException
               (string-append (number->string i) " >= " (number->string (vec-size v))))))
(define (vec-enumeration v) (make-jhost "jx-vector-enum" (vector v 0)))
;; remove(Object) is removeElement, which counts a change found or not
(define (vec-remove-element self x)
  (with-vec self
    (let ((i (vec-index-from (al->list (vec-al self)) x 0 1)))
      (vec-mod! self)
      (and (fx>=? i 0) (begin (al-remove-at! (vec-al self) i) #t)))))
;; Vector's bulkRemove asks about every element before it takes one out
(define (vec-bulk-remove doomed)
  (lambda (self c) (jutil-need-coll c) (with-vec self (vec-call self "removeIf" (doomed c)))))
(define vector-methods
  (append
    (list (cons "removeAll" (vec-bulk-remove cd-asker)) (cons "retainAll" (vec-bulk-remove cd-lacks)))
    (map (lambda (m)
           (cons (car m)
                 (host-arity-of (cdr m) #t
                   (lambda (self . args) (with-vec self (apply vec-call self (car m) args))))))
         vec-plain)
    (list
      (cons "add" (case-lambda
                    ((self x) (with-vec self (vec-grow! self (fx+ 1 (vec-size self))) (vec-call self "add" x)))
                    ((self i x) (with-vec self
                                  (let ((i (jnum->exact i)))
                                    (unless (and (fx>=? i 0) (fx<=? i (vec-size self)))
                                      (throw-jvm 'ArrayIndexOutOfBoundsException
                                                 (string-append (number->string i) " > " (number->string (vec-size self)))))
                                    (vec-grow! self (fx+ 1 (vec-size self)))
                                    (vec-call self "add" (->num i) x))))))
      (cons "addAll" (case-lambda
                       ((self c) (let ((xs (jutil-arg-elems c)))
                                   (with-vec self (vec-grow! self (+ (vec-size self) (length xs)))
                                     (vec-call self "addAll" (jutil-elems->arg xs)))))
                       ((self i c) (let ((xs (jutil-arg-elems c)))
                                     (with-vec self (vec-grow! self (+ (vec-size self) (length xs)))
                                       (vec-call self "addAll" i (jutil-elems->arg xs)))))))
      (cons "addFirst" (lambda (self x) (with-vec self (vec-grow! self (fx+ 1 (vec-size self))) (vec-call self "add" (->num 0) x)) jolt-nil))
      (cons "addLast" (lambda (self x) (with-vec self (vec-grow! self (fx+ 1 (vec-size self))) (vec-call self "add" x)) jolt-nil))
      (cons "addElement" (lambda (self x) (with-vec self (vec-grow! self (fx+ 1 (vec-size self))) (vec-call self "add" x)) jolt-nil))
      (cons "insertElementAt" (lambda (self x i)
                                (with-vec self
                                  (let ((i (jnum->exact i)))
                                    (unless (and (fx>=? i 0) (fx<=? i (vec-size self)))
                                      (throw-jvm 'ArrayIndexOutOfBoundsException
                                                 (string-append (number->string i) " > " (number->string (vec-size self)))))
                                    (vec-grow! self (fx+ 1 (vec-size self)))
                                    (vec-call self "add" (->num i) x)
                                    jolt-nil))))
      ;; get / set / remove(int) check the index themselves: past the end is
      ;; Vector's "Array index out of range", a negative one the array's own
      (cons "get" (lambda (self i) (with-vec self (let ((i (jnum->exact i))) (vec-index! self i) (al-ref (vec-al self) i)))))
      (cons "set" (lambda (self i x) (with-vec self (let ((i (jnum->exact i))) (vec-index! self i)
                                                      (let ((old (al-ref (vec-al self) i))) (al-set! (vec-al self) i x) old)))))
      (cons "remove(int)" (lambda (self i)
                            (with-vec self
                              (vec-index! self i) (vec-mod! self)
                              (let ((old (al-ref (vec-al self) i))) (al-remove-at! (vec-al self) i) old))))
      (cons "remove" vec-remove-element)
      (cons "elementAt" (lambda (self i)
                          (with-vec self
                            (let ((i (jnum->exact i)))
                              (vec-below-size! self i)
                              (vec-index! self i)
                              (al-ref (vec-al self) i)))))
      (cons "firstElement" (lambda (self) (with-vec self (if (fx=? 0 (vec-size self)) (throw-jvm 'NoSuchElementException jolt-nil)
                                                             (al-ref (vec-al self) 0)))))
      (cons "lastElement" (lambda (self) (with-vec self (if (fx=? 0 (vec-size self)) (throw-jvm 'NoSuchElementException jolt-nil)
                                                            (al-ref (vec-al self) (fx- (vec-size self) 1))))))
      (cons "setElementAt" (lambda (self x i)
                             (with-vec self
                               (let ((i (jnum->exact i)))
                                 (vec-below-size! self i)
                                 (vec-index! self i)
                                 (al-set! (vec-al self) i x) jolt-nil))))
      (cons "removeElementAt" (lambda (self i)
                                (with-vec self
                                  (let ((i (jnum->exact i)))
                                    (vec-below-size! self i)
                                    (when (fx<? i 0) (throw-exc "java.lang.ArrayIndexOutOfBoundsException" i))
                                    (vec-mod! self) (al-remove-at! (vec-al self) i) jolt-nil))))
      (cons "removeElement" vec-remove-element)
      (cons "removeAllElements" (lambda (self) (with-vec self (vec-call self "clear")) jolt-nil))
      (cons "indexOf" (case-lambda
                        ((self x) (with-vec self (->num (vec-index-from (al->list (vec-al self)) x 0 1))))
                        ((self x i) (with-vec self
                                      (let ((i (jnum->exact i)))
                                        (when (fx<? i 0) (vec-index! self i))
                                        (->num (vec-index-from (al->list (vec-al self)) x i 1)))))))
      (cons "lastIndexOf" (case-lambda
                            ((self x) (with-vec self (->num (vec-index-from (al->list (vec-al self)) x (fx- (vec-size self) 1) -1))))
                            ((self x i) (with-vec self
                                          (let ((i (jnum->exact i)))
                                            (when (fx>=? i (vec-size self))
                                              (throw-jvm 'IndexOutOfBoundsException
                                                         (string-append (number->string i) " >= " (number->string (vec-size self)))))
                                            (->num (vec-index-from (al->list (vec-al self)) x i -1)))))))
      (cons "setSize" (lambda (self n)
                        (with-vec self
                          (let ((n (jnum->exact n)))
                            (when (fx<? n 0) (vec-index! self n))
                            (vec-grow! self n)
                            (vec-mod! self)
                            (let loop () (when (fx>? (vec-size self) n) (al-remove-at! (vec-al self) (fx- (vec-size self) 1)) (loop)))
                            (let loop () (when (fx<? (vec-size self) n) (al-push! (vec-al self) jolt-nil) (loop)))
                            jolt-nil))))
      (cons "capacity" (lambda (self) (with-vec self (->num (vec-cap self)))))
      ;; both count a structural change as the JDK's do: trimToSize always,
      ;; ensureCapacity for any positive request, whether or not it grows
      (cons "ensureCapacity" (lambda (self n)
                               (with-vec self
                                 (when (> (jnum->exact n) 0) (vec-mod! self) (vec-grow! self (jnum->exact n))))
                               jolt-nil))
      (cons "trimToSize" (lambda (self) (with-vec self (vec-mod! self) (vec-cap! self (vec-size self))) jolt-nil))
      (cons "copyInto" (lambda (self arr)
                         (unless (or (jolt-nil? arr) (and (jolt-array? arr) (na-ref-kind? (jolt-array-kind arr))))
                           (jolt-checkcast-fail arr "[Ljava.lang.Object;"))
                         (with-vec self
                           (sys-arraycopy (make-jolt-array (list->vector (al->list (vec-al self))) 'object) 0
                                          arr 0 (vec-size self)))
                         jolt-nil))
      (cons "elements" (lambda (self) (vec-enumeration self)))
      (cons "iterator" (lambda (self) (with-vec self (make-jhost "jx-vector-itr" (vector self 0 -1 (vec-mod self))))))
      (cons "listIterator" (case-lambda
                             ((self) (make-cd-list-iterator self 0))
                             ;; the bound and the count the iterator expects are of one moment
                             ((self i) (with-vec self
                                         (let ((i (jnum->exact i)))
                                           (unless (and (fx>=? i 0) (fx<=? i (vec-size self)))
                                             (throw-jvm 'IndexOutOfBoundsException (string-append "Index: " (number->string i))))
                                           (make-cd-list-iterator self i))))))
      (cons "subList" (lambda (self from to)
                        (with-vec self (jx-wrap-sync 'ralist (make-cd-sublist self (jnum->exact from) (jnum->exact to)) (vec-mu self)))))
      (cons "clone" (lambda (self)
                      (with-vec self (make-jx-vector (jhost-tag self) (al->list (vec-al self)) (vec-cap self) (vec-incr self))))))))
(define stack-methods
  (list
    (cons "push" (lambda (self x) (with-vec self (vec-grow! self (fx+ 1 (vec-size self))) (vec-call self "add" x)) x))
    (cons "pop" (lambda (self)
                  (with-vec self
                    (when (fx=? 0 (vec-size self)) (throw-jvm 'EmptyStackException jolt-nil))
                    (let ((x (al-ref (vec-al self) (fx- (vec-size self) 1))))
                      (vec-mod! self) (al-remove-at! (vec-al self) (fx- (vec-size self) 1)) x))))
    (cons "peek" (lambda (self)
                   (with-vec self
                     (when (fx=? 0 (vec-size self)) (throw-jvm 'EmptyStackException jolt-nil))
                     (al-ref (vec-al self) (fx- (vec-size self) 1)))))
    (cons "empty" (lambda (self) (with-vec self (fx=? 0 (vec-size self)))))
    (cons "search" (lambda (self x)
                     (with-vec self
                       (let ((i (vec-index-from (al->list (vec-al self)) x (fx- (vec-size self) 1) -1)))
                         (->num (if (fx<? i 0) -1 (fx- (vec-size self) i)))))))))
(jx-class! "jx-vector" "java.util.Vector" '("java.util.AbstractList" "java.util.List" "java.util.RandomAccess" "java.lang.Cloneable" "java.io.Serializable"))
(jx-class! "jx-stack" "java.util.Stack" '("java.util.Vector"))
(register-host-methods! "jx-vector" vector-methods)
(register-modcount! "jx-vector" vec-mod)
(register-modcount! "jx-stack" vec-mod)
(register-host-methods! "jx-stack" (append vector-methods stack-methods))
(register-range-remover! "jx-vector" vec-remove-range!)
(register-range-remover! "jx-stack" vec-remove-range!)
;; a run of the elements at a time (jutil-colls.ss walk-on), read under the lock
(define (vec-walk v)
  (let run ((i 0))
    (with-monitor-masked (vec-mu v)
      (let* ((al (vec-al v)) (es (al-vec al)) (h (al-head al)) (n (al-cnt al)) (e (fxmin n (fx+ i walk-run))))
        (let loop ((j (fx- e 1)) (acc (if (fx=? e n) '() (lambda () (run e)))))
          (if (fx<? j i) acc (loop (fx- j 1) (cons (vector-ref es (fx+ h j)) acc))))))))
(for-each (lambda (t)
            (jx-register! t 'ralist vec-list (lambda (v) (with-vec v (vec-size v))) #f #f)
            (register-jutil-walk! t vec-walk))
          '("jx-vector" "jx-stack"))
(define (vec-ctor tag)
  (case-lambda
    (() (make-jx-vector tag '() 10 0))
    ((x) (if (ctor-int-arg? x)
             (make-jx-vector tag '() (ctor-capacity x "Capacity") 0)
             (let ((xs (ctor-collection-elems "java.util.Vector" x "toArray"))) (make-jx-vector tag xs (length xs) 0))))
    ((c i) (unless (and (ctor-int-arg? c) (ctor-int-arg? i)) (throw-no-ctor "java.util.Vector"))
           (make-jx-vector tag '() (ctor-capacity c "Capacity") (sr-int-arg i)))))
(register-class-ctor! "java.util.Vector" (vec-ctor "jx-vector"))
(register-class-ctor! "Vector" (lookup-class class-ctors-tbl "java.util.Vector"))
(register-class-ctor! "java.util.Stack" (lambda () (make-jx-vector "jx-stack" '() 10 0)))
(register-class-ctor! "Stack" (lookup-class class-ctors-tbl "java.util.Stack"))
;; Vector$Itr, as the JDK writes it: a cursor, the last index handed out, and the
;; modCount it expects, each step under the vector's monitor.
;; State #(vector cursor last-returned expected-modcount)
(define (vit-vec it) (vector-ref (jhost-state it) 0))
(define (vit-ref it i) (vector-ref (jhost-state it) i))
(define (vit-set! it i x) (vector-set! (jhost-state it) i x))
(define (vit-comod! it) (unless (fx=? (vit-ref it 3) (vec-mod (vit-vec it))) (throw-jvm 'ConcurrentModificationException jolt-nil)))
(define (vit-next! it)
  (let ((v (vit-vec it)))
    (with-vec v
      (vit-comod! it)
      (let ((i (vit-ref it 1)))
        (unless (fx<? i (vec-size v)) (throw-jvm 'NoSuchElementException jolt-nil))
        (vit-set! it 1 (fx+ i 1))
        (vit-set! it 2 i)
        (al-ref (vec-al v) i)))))
(jx-class! "jx-vector-itr" "java.util.Vector$Itr" '("java.util.Iterator"))
(register-host-methods! "jx-vector-itr"
  (list (cons "hasNext" (lambda (self) (not (fx=? (vit-ref self 1) (vec-size (vit-vec self))))))
        (cons "next" (lambda (self) (vit-next! self)))
        (cons "remove" (lambda (self)
                         (when (fx=? -1 (vit-ref self 2)) (throw-jvm 'IllegalStateException jolt-nil))
                         (let ((v (vit-vec self)))
                           (with-vec v
                             (vit-comod! self)
                             (vec-mod! v)
                             (al-remove-at! (vec-al v) (vit-ref self 2))
                             (vit-set! self 3 (vec-mod v))
                             (vit-set! self 1 (vit-ref self 2))
                             (vit-set! self 2 -1)))
                         jolt-nil))
        (cons "forEachRemaining" (lambda (self f)
                                   (let loop () (when (fx<? (vit-ref self 1) (vec-size (vit-vec self)))
                                                  (jolt-fi-call f "accept" (vit-next! self)) (loop)))
                                   jolt-nil))))
(register-seq-arm-last! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "jx-vector-itr")))
  (lambda (it) (let ((xs (list-tail (vec-list (vit-vec it)) (fxmin (vit-ref it 1) (vec-size (vit-vec it))))))
                 (if (null? xs) jolt-nil (list->cseq xs)))))
;; elements(): Vector$1, an Enumeration over the live vector
(jx-class! "jx-vector-enum" "java.util.Vector$1" '("java.util.Enumeration"))
(register-host-methods! "jx-vector-enum"
  (list (cons "hasMoreElements" (lambda (self) (let ((v (vit-vec self))) (with-vec v (fx<? (vector-ref (jhost-state self) 1) (vec-size v))))))
        (cons "nextElement" (lambda (self)
                              (let ((v (vit-vec self)) (i (vector-ref (jhost-state self) 1)))
                                (with-vec v
                                  (unless (fx<? i (vec-size v)) (throw-jvm 'NoSuchElementException "Vector Enumeration"))
                                  (vector-set! (jhost-state self) 1 (fx+ i 1))
                                  (al-ref (vec-al v) i)))))))

;; ======================================================================================
;; Hashtable
;; ======================================================================================
;; The JDK's own table, ported: an array of buckets, each a chain with the
;; newest entry first, index (hash & 0x7FFFFFFF) mod capacity, a rehash to
;; 2n+1 buckets at the load factor's threshold, iteration from the last bucket
;; to the first. That is what makes (str ht) print in the JVM's order, which
;; programs show. Keys and values are never null. Every method holds the
;; table's monitor; keySet / values / entrySet are Collections.synchronized*
;; views over it on the same lock, as the JDK's are.
;; State #(buckets count threshold load-factor monitor modcount); an entry is a
;; mutable #(hash key value next).
(define (ht-buckets h) (vector-ref (jhost-state h) 0))
(define (ht-count h) (vector-ref (jhost-state h) 1))
(define (ht-count! h n) (vector-set! (jhost-state h) 1 n))
(define (ht-threshold h) (vector-ref (jhost-state h) 2))
(define (ht-lf h) (vector-ref (jhost-state h) 3))
(define (ht-mu h) (vector-ref (jhost-state h) 4))
(define (ht-mod! h) (vector-set! (jhost-state h) 5 (fx+ 1 (vector-ref (jhost-state h) 5))))
(define-syntax with-ht
  (syntax-rules () ((_ h e ...) (jolt-call-with-monitor (ht-mu h) (lambda () e ...)))))
;; the entries under the table's monitor, for a caller outside this file
;; (image-codecs.ss): with-ht is a macro, and a file compiled before this one
;; loads cannot expand it
(define (ht-entry-list/locked h) (with-ht h (ht-entry-list h)))
(define ht-max-array 2147483639)   ; Integer.MAX_VALUE - 8
(define (ht-threshold-for cap lf) (exact (floor (min (* cap lf) (+ ht-max-array 1)))))
(define (make-jx-hashtable cap lf)
  (let ((cap (if (eqv? cap 0) 1 cap)))
    (jx-own-monitor! (make-jhost "jx-hashtable" (vector (make-vector cap #f) 0 (ht-threshold-for cap lf) lf #f 0)) 4)))
(define (ht-hash k) (jolt-java-hashcode k))
(define (ht-index hash n) (modulo (bitwise-and hash #x7FFFFFFF) n))
(define (he-hash e) (vector-ref e 0))
(define (he-key e) (vector-ref e 1))
(define (he-val e) (vector-ref e 2))
(define (he-next e) (vector-ref e 3))
(define (ht-find h k)
  (let* ((hash (ht-hash k)) (b (ht-buckets h)))
    (let loop ((e (vector-ref b (ht-index hash (vector-length b)))))
      (cond ((not e) #f)
            ((and (= (he-hash e) hash) (objects-equals? (he-key e) k)) e)
            (else (loop (he-next e)))))))
(define (ht-rehash! h)
  (let* ((old (ht-buckets h)) (oldn (vector-length old))
         (newn (+ (* 2 oldn) 1)) (new (make-vector newn #f)))
    (vector-set! (jhost-state h) 2 (ht-threshold-for newn (ht-lf h)))
    (vector-set! (jhost-state h) 0 new)
    (ht-mod! h)
    (do ((i (fx- oldn 1) (fx- i 1))) ((fx<? i 0))
      (let loop ((e (vector-ref old i)))
        (when e
          (let ((next (he-next e)) (idx (ht-index (he-hash e) newn)))
            (vector-set! e 3 (vector-ref new idx))
            (vector-set! new idx e)
            (loop next)))))))
(define (ht-put! h k v)
  (jxc-npe-if-nil! k v)
  (let ((e (ht-find h k)))
    (if e
        (let ((old (he-val e))) (vector-set! e 2 v) old)
        (begin
          (when (>= (ht-count h) (ht-threshold h)) (ht-rehash! h))
          (let* ((hash (ht-hash k)) (b (ht-buckets h)) (idx (ht-index hash (vector-length b))))
            (vector-set! b idx (vector hash k v (vector-ref b idx)))
            (ht-count! h (fx+ 1 (ht-count h)))
            (ht-mod! h)
            jolt-nil)))))
(define (ht-remove! h k)
  (jxc-npe-if-nil! k)
  (let* ((hash (ht-hash k)) (b (ht-buckets h)) (idx (ht-index hash (vector-length b))))
    (let loop ((e (vector-ref b idx)) (prev #f))
      (cond ((not e) cd-absent)
            ((and (= (he-hash e) hash) (objects-equals? (he-key e) k))
             (if prev (vector-set! prev 3 (he-next e)) (vector-set! b idx (he-next e)))
             (ht-count! h (fx- (ht-count h) 1))
             (ht-mod! h)
             (he-val e))
            (else (loop (he-next e) e))))))
;; the walk forEach and replaceAll make, the first bucket first: F of each entry, after
;; which the table must have the entries it had
(define (ht-walk h f)
  (let ((b (ht-buckets h)) (m (ht-mod h)))
    (do ((i 0 (fx+ i 1))) ((fx=? i (vector-length b)) jolt-nil)
      (let loop ((e (vector-ref b i)))
        (when e
          (f e)
          (let ((next (he-next e)))
            (unless (fx=? m (ht-mod h)) (jutil-cme!))
            (loop next)))))))
;; the function of a compute method, called with the table as it found it
(define (ht-apply-checked h f . args)
  (let* ((m (ht-mod h)) (v (apply jolt-fi-call f "apply" args)))
    (unless (fx=? m (ht-mod h)) (jutil-cme!))
    v))
;; every entry, in the Enumerator's order: the last bucket first
(define (ht-entry-list h)
  (let ((b (ht-buckets h)))
    (let outer ((i (fx- (vector-length b) 1)) (acc '()))
      (if (fx<? i 0)
          (reverse acc)
          (outer (fx- i 1) (let chain ((e (vector-ref b i)) (acc acc)) (if e (chain (he-next e) (cons e acc)) acc)))))))
(define (ht-ref h k) (jxc-npe-if-nil! k) (let ((e (ht-find h k))) (if e (he-val e) cd-absent)))
(define (ht-live-entry h e) (make-jhost "jx-hashtable-entry" (vector h e)))
(define (ht-pairs h) (with-ht h (map (lambda (e) (ht-live-entry h e)) (ht-entry-list h))))
(define (ht-clear! h)
  (vector-fill! (ht-buckets h) #f) (ht-count! h 0) (ht-mod! h))
(define hashtable-methods
  (jutil-fn-rows (list
    (cons "size" (lambda (self) (with-ht self (->num (ht-count self)))))
    (cons "isEmpty" (lambda (self) (with-ht self (fx=? 0 (ht-count self)))))
    (cons "get" (lambda (self k) (with-ht self (let ((v (ht-ref self k))) (if (eq? v cd-absent) jolt-nil v)))))
    (cons "containsKey" (lambda (self k) (with-ht self (not (eq? (ht-ref self k) cd-absent)))))
    (cons "contains" (lambda (self v) (jxc-npe-if-nil! v)
                       (with-ht self (and (exists (lambda (e) (objects-equals? v (he-val e))) (ht-entry-list self)) #t))))
    (cons "containsValue" (lambda (self v) (jxc-npe-if-nil! v)
                            (with-ht self (and (exists (lambda (e) (objects-equals? v (he-val e))) (ht-entry-list self)) #t))))
    (cons "put" (lambda (self k v) (with-ht self (ht-put! self k v))))
    (cons "remove" (case-lambda
                     ((self k) (with-ht self (let ((v (ht-remove! self k))) (if (eq? v cd-absent) jolt-nil v))))
                     ((self k v) (jxc-npe-if-nil! v)
                                 (with-ht self
                                   (let ((cur (ht-ref self k)))
                                     (if (and (not (eq? cur cd-absent)) (objects-equals? cur v))
                                         (begin (ht-remove! self k) #t) #f))))))
    (cons "putAll" (lambda (self m)
                     (let ((es (jutil-map-arg-elems m)))
                       (with-ht self (for-each (lambda (e) (ht-put! self (jolt-nth e 0) (jolt-nth e 1))) es)))
                     jolt-nil))
    (cons "clear" (lambda (self) (with-ht self (ht-clear! self)) jolt-nil))
    (cons "clone" (lambda (self)
                    (with-ht self
                      (let ((c (make-jx-hashtable (vector-length (ht-buckets self)) (ht-lf self))))
                        ;; the same chains, copied bucket by bucket
                        (let ((b (ht-buckets self)) (nb (ht-buckets c)))
                          (do ((i 0 (fx+ i 1))) ((fx=? i (vector-length b)))
                            (vector-set! nb i (let copy ((e (vector-ref b i)))
                                                (and e (vector (he-hash e) (he-key e) (he-val e) (copy (he-next e))))))))
                        (ht-count! c (ht-count self))
                        (vector-set! (jhost-state c) 2 (ht-threshold self))
                        c))))
    (cons "keys" (lambda (self) (make-ht-enumerator self 'key)))
    (cons "elements" (lambda (self) (make-ht-enumerator self 'value)))
    (cons "keySet" (lambda (self) (jutil-view self 0 (lambda () (jx-wrap-sync 'set (make-jhost "jx-hashtable-keyset" (vector self)) (ht-mu self))))))
    (cons "values" (lambda (self) (jutil-view self 1 (lambda () (jx-wrap-sync 'coll (make-jhost "jx-hashtable-values" (vector self)) (ht-mu self))))))
    (cons "entrySet" (lambda (self) (jutil-view self 2 (lambda () (jx-wrap-sync 'set (make-jhost "jx-hashtable-entryset" (vector self)) (ht-mu self))))))
    (cons "getOrDefault" (lambda (self k d) (with-ht self (let ((v (ht-ref self k))) (if (eq? v cd-absent) d v)))))
    (cons "putIfAbsent" (lambda (self k v)
                          (jxc-npe-if-nil! v)
                          (with-ht self (let ((cur (ht-ref self k))) (if (eq? cur cd-absent) (ht-put! self k v) cur)))))
    (cons "replace" (case-lambda
                      ((self k v) (jxc-npe-if-nil! k v)
                                  (with-ht self (let ((e (ht-find self k)))
                                                  (if e (let ((old (he-val e))) (vector-set! e 2 v) old) jolt-nil))))
                      ((self k old v) (jxc-npe-if-nil! k old v)
                                      (with-ht self (let ((e (ht-find self k)))
                                                      (if (and e (objects-equals? (he-val e) old))
                                                          (begin (vector-set! e 2 v) #t) #f))))))
    (cons "computeIfAbsent" (lambda (self k f)
                              (with-ht self
                                (let ((cur (ht-ref self k)))
                                  (if (eq? cur cd-absent)
                                      (let ((nv (ht-apply-checked self f k)))
                                        (unless (jolt-nil? nv) (ht-put! self k nv))
                                        nv)
                                      cur)))))
    (cons "computeIfPresent" (lambda (self k f)
                               (with-ht self
                                 (let ((cur (ht-ref self k)))
                                   (if (eq? cur cd-absent)
                                       jolt-nil
                                       (let ((nv (ht-apply-checked self f k cur)))
                                         (if (jolt-nil? nv) (ht-remove! self k) (ht-put! self k nv))
                                         nv))))))
    (cons "compute" (lambda (self k f)
                      (with-ht self
                        (let* ((cur (ht-ref self k))
                               (nv (ht-apply-checked self f k (if (eq? cur cd-absent) jolt-nil cur))))
                          (cond ((not (jolt-nil? nv)) (ht-put! self k nv) nv)
                                ((not (eq? cur cd-absent)) (ht-remove! self k) jolt-nil)
                                (else jolt-nil))))))
    ;; a Hashtable's takes a nil value, which leaves an absent key absent
    (cons "merge" (lambda (self k v f)
                    (jxc-npe-if-nil! f)
                    (with-ht self
                      (let* ((cur (ht-ref self k))
                             (nv (if (eq? cur cd-absent) v (ht-apply-checked self f cur v))))
                        (if (jolt-nil? nv)
                            (begin (ht-remove! self k) jolt-nil)
                            (begin (ht-put! self k nv) nv))))))
    (cons "forEach" (lambda (self f)
                      (with-ht self
                        (ht-walk self (lambda (e) (jolt-fi-call f "accept" (he-key e) (he-val e)))))))
    (cons "replaceAll" (lambda (self f)
                         (with-ht self
                           (ht-walk self (lambda (e)
                                           (let ((nv (jolt-fi-call f "apply" (he-key e) (he-val e))))
                                             (jxc-npe-if-nil! nv)
                                             (vector-set! e 2 nv))))))))))
(jx-class! "jx-hashtable" "java.util.Hashtable" '("java.util.Dictionary" "java.util.Map" "java.lang.Cloneable" "java.io.Serializable"))
(jch-register-supers! "java.util.Dictionary" '())
(register-host-methods! "jx-hashtable" hashtable-methods)
(jx-register! "jx-hashtable" 'map ht-pairs (lambda (h) (with-ht h (ht-count h)))
              ;; ht-ref refuses a nil key: (get ht nil) is NullPointerException, as Map.get is
              (lambda (h k) (with-ht h (not (eq? (ht-ref h k) cd-absent))))
              (lambda (h k d) (with-ht h (let ((v (ht-ref h k))) (if (eq? v cd-absent) d v)))))
(define (ht-ctor . args)
  (cond ((null? args) (make-jx-hashtable 11 0.75))
        ((and (ctor-int-arg? (car args)) (null? (cdr args)))
         (let ((c (jnum->exact (car args))))
           (when (< c 0) (throw-jvm 'IllegalArgumentException (string-append "Illegal Capacity: " (number->string c))))
           (make-jx-hashtable c 0.75)))
        ((and (ctor-int-arg? (car args)) (pair? (cdr args)))
         (let ((c (jnum->exact (car args))) (lf (jolt-unbox-double (cadr args))))
           (when (< c 0) (throw-jvm 'IllegalArgumentException (string-append "Illegal Capacity: " (number->string c))))
           (when (or (<= lf 0) (nan? lf)) (throw-jvm 'IllegalArgumentException (string-append "Illegal Load: " (jolt-str-piece lf))))
           (make-jx-hashtable c lf)))
        (else
         (let* ((es (jxc-elems (if (jolt-nil? (car args))
                                   (throw-jvm 'NullPointerException (jolt-null-invoke "java.util.Map.size()" "t"))
                                   (ctor-map "java.util.Hashtable" (car args)))))
                (h (make-jx-hashtable (max (* 2 (length es)) 11) 0.75)))
           (for-each (lambda (e) (ht-put! h (jolt-nth e 0) (jolt-nth e 1))) es)
           h))))
(register-class-ctor! "java.util.Hashtable" (case-lambda (() (ht-ctor)) ((a) (ht-ctor a)) ((a b) (ht-ctor a b))))
(register-class-ctor! "Hashtable" (lookup-class class-ctors-tbl "java.util.Hashtable"))
;; Hashtable$Entry: the chain node itself, so setValue writes into the table
(jx-class! "jx-hashtable-entry" "java.util.Hashtable$Entry" '("java.util.Map$Entry"))
(define (hte-e x) (vector-ref (jhost-state x) 1))
(define (hte-h x) (vector-ref (jhost-state x) 0))
(register-jutil-entry! "jx-hashtable-entry" (lambda (x) (cons (he-key (hte-e x)) (with-ht (hte-h x) (he-val (hte-e x))))))
(register-host-methods! "jx-hashtable-entry"
  (list (cons "setValue" (lambda (self v)
                           (jxc-npe-if-nil! v)
                           (with-ht (hte-h self) (let ((old (he-val (hte-e self)))) (vector-set! (hte-e self) 2 v) old))))))
;; Hashtable$Enumerator: both the Enumeration keys() / elements() answer and the
;; Iterator of the three views. It walks a snapshot of the chain nodes; remove
;; takes the last one it returned out of the table, by key. State
;; #(table remaining last kind iterator?) with kind key / value / entry.
;; slot 5: the modCount an Iterator (not an Enumeration) expects, as the JDK's
;; Enumerator checks it only when it is one
(define (ht-mod h) (vector-ref (jhost-state h) 5))
(define (make-ht-enumerator h kind . iter?)
  (with-ht h
    (make-jhost "jx-hashtable-enumerator"
                (vector h (ht-entry-list h) #f kind (and (pair? iter?) (car iter?)) (ht-mod h)))))
(define (hten-comod! it)
  (let ((st (jhost-state it)))
    (when (and (vector-ref st 4) (not (fx=? (vector-ref st 5) (ht-mod (vector-ref st 0)))))
      (throw-jvm 'ConcurrentModificationException jolt-nil))))
(define (hten-project it e)
  (case (vector-ref (jhost-state it) 3)
    ((key) (he-key e)) ((value) (he-val e)) (else (ht-live-entry (vector-ref (jhost-state it) 0) e))))
(define (hten-next! it)
  (hten-comod! it)
  (let* ((st (jhost-state it)) (es (vector-ref st 1)))
    (when (null? es) (throw-jvm 'NoSuchElementException "Hashtable Enumerator"))
    (vector-set! st 1 (cdr es))
    (vector-set! st 2 (car es))
    (hten-project it (car es))))
(jx-class! "jx-hashtable-enumerator" "java.util.Hashtable$Enumerator" '("java.util.Enumeration" "java.util.Iterator"))
(register-host-methods! "jx-hashtable-enumerator"
  (list (cons "hasMoreElements" (lambda (self) (pair? (vector-ref (jhost-state self) 1))))
        (cons "nextElement" (lambda (self) (hten-next! self)))
        (cons "hasNext" (lambda (self) (pair? (vector-ref (jhost-state self) 1))))
        (cons "next" (lambda (self) (hten-next! self)))
        (cons "asIterator" (lambda (self) self))
        (cons "remove" (lambda (self)
                         (let* ((st (jhost-state self)) (e (vector-ref st 2)))
                           (unless (vector-ref st 4) (throw-jvm 'UnsupportedOperationException jolt-nil))
                           (unless e (throw-jvm 'IllegalStateException "Hashtable Enumerator"))
                           (hten-comod! self)
                           (with-ht (vector-ref st 0) (ht-remove! (vector-ref st 0) (he-key e))
                             (vector-set! st 5 (ht-mod (vector-ref st 0))))
                           (vector-set! st 2 #f)
                           jolt-nil)))
        (cons "forEachRemaining" (lambda (self f)
                                   (let loop ()
                                     (when (pair? (vector-ref (jhost-state self) 1))
                                       (jolt-fi-call f "accept" (hten-next! self))
                                       (loop)))
                                   jolt-nil))))
(register-seq-arm-last! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "jx-hashtable-enumerator")))
  (lambda (it) (let ((es (vector-ref (jhost-state it) 1)))
                 (if (null? es) jolt-nil (list->cseq (map (lambda (e) (hten-project it e)) es))))))
;; the three views, which the synchronized wrappers above hold the table's lock
;; around. State #(table).
(define (htv-table v) (vector-ref (jhost-state v) 0))
(define (htv-methods kind has? remove!)
  (list (cons "size" (lambda (self) (->num (ht-count (htv-table self)))))
        (cons "isEmpty" (lambda (self) (fx=? 0 (ht-count (htv-table self)))))
        (cons "contains" (lambda (self x) (has? (htv-table self) x)))
        (cons "remove" (lambda (self x) (remove! (htv-table self) x)))
        (cons "clear" (lambda (self) (ht-clear! (htv-table self)) jolt-nil))
        (cons "iterator" (lambda (self) (make-ht-enumerator (htv-table self) kind #t)))
        (cons "toArray" (case-lambda ((self) (cd-to-array (htv-elems kind self) '()))
                                     ((self a) (cd-to-array (htv-elems kind self) (list a)))))))
(define (htv-elems kind v)
  (let ((h (htv-table v)))
    (map (lambda (e) (case kind ((key) (he-key e)) ((value) (he-val e)) (else (ht-live-entry h e))))
         (with-ht h (ht-entry-list h)))))
(define (ht-has-entry? h x)
  (let ((kv (map-entry-kv x)))
    (and kv (not (jolt-nil? (car kv)))
         (let ((e (ht-find h (car kv)))) (and e (objects-equals? (he-val e) (cdr kv)))))))
(define (ht-has-key? h k) (jutil-need-arg k) (and (ht-find h k) #t))
(jx-class! "jx-hashtable-keyset" "java.util.Hashtable$KeySet" '("java.util.AbstractSet"))
(register-host-methods! "jx-hashtable-keyset"
  (htv-methods 'key ht-has-key? (lambda (h k) (jutil-need-arg k) (not (eq? (ht-remove! h k) cd-absent)))))
(jx-register! "jx-hashtable-keyset" 'set (lambda (v) (htv-elems 'key v)) (lambda (v) (ht-count (htv-table v)))
              (lambda (v k) (ht-has-key? (htv-table v) k)) #f)
(jx-class! "jx-hashtable-values" "java.util.Hashtable$ValueCollection" '("java.util.AbstractCollection"))
(register-host-methods! "jx-hashtable-values"
  (htv-methods 'value (lambda (h x) (jutil-need-arg x) (and (exists (lambda (e) (objects-equals? x (he-val e))) (ht-entry-list h)) #t))
               (lambda (h x) (let ((e (find (lambda (e) (objects-equals? x (he-val e))) (ht-entry-list h))))
                               (if e (begin (ht-remove! h (he-key e)) #t) #f)))))
(jx-register! "jx-hashtable-values" 'coll (lambda (v) (htv-elems 'value v)) (lambda (v) (ht-count (htv-table v))) #f #f)
(jx-class! "jx-hashtable-entryset" "java.util.Hashtable$EntrySet" '("java.util.AbstractSet"))
(register-host-methods! "jx-hashtable-entryset"
  (htv-methods 'entry ht-has-entry?
               (lambda (h x) (if (ht-has-entry? h x) (begin (ht-remove! h (car (map-entry-kv x))) #t) #f))))
;; Hashtable$EntrySet.add takes a Map.Entry, and refuses it
(register-host-methods! "jx-hashtable-entryset"
  (list (cons "add" (lambda (self e) (unless (jolt-nil? e) (jx-entry-kv e)) (jx-uoe)))))
(jx-register! "jx-hashtable-entryset" 'entries (lambda (v) (htv-elems 'entry v)) (lambda (v) (ht-count (htv-table v)))
              (lambda (v x) (ht-has-entry? (htv-table v) x)) #f)
(for-each (lambda (t) (register-modcount! t (lambda (v) (ht-mod (htv-table v)))))
          '("jx-hashtable-keyset" "jx-hashtable-values" "jx-hashtable-entryset"))

;; ======================================================================================
;; BitSet
;; ======================================================================================
;; The bits are one exact nonnegative integer, bit i of it being bit i of the
;; set, or the same as octets, least significant first, once a bit or a range has
;; been changed: an integer is copied whole for each change, which made filling a set
;; quadratic. bs-octets moves a set to that form; bs-bits reads either as the integer
;; and bs-bits! puts an integer back, for the operations on whole sets. What the JDK's long[] adds on top is its LENGTH, which size() reports
;; and programs print. State #(bits words sticky?): words is words.length, and
;; sticky? the JDK's sizeIsSticky (a size the caller asked for, kept by clone).
;; Growth follows ensureCapacity: double the words, or what is required.
(define (bs-bits b)
  (let ((x (vector-ref (jhost-state b) 0))) (if (bytevector? x) (bs-octets->int x) x)))
;; By halves: Chez's bytevector-uint-ref and -set! take quadratic time.
(define (bs-octets->int bv)
  (let convert ((at 0) (n (bs-octets-used bv)))
    (cond ((fx=? n 0) 0)
          ((fx<=? n 256) (bytevector-uint-ref bv at 'little n))
          (else (let ((lo (fx* 128 (fxquotient n 256))))
                  (bitwise-ior (convert at lo)
                               (bitwise-arithmetic-shift-left (convert (fx+ at lo) (fx- n lo)) (fx* 8 lo))))))))
(define (bs-int->octets! x bv)
  (let convert ((x x) (at 0) (n (fxquotient (fx+ (bitwise-length x) 7) 8)))
    (cond ((eqv? x 0) bv)
          ((fx<=? n 256) (bytevector-uint-set! bv at x 'little n) bv)
          (else (let ((lo (fx* 128 (fxquotient n 256))))
                  (convert (bitwise-bit-field x 0 (fx* 8 lo)) at lo)
                  (convert (bitwise-arithmetic-shift-right x (fx* 8 lo)) (fx+ at lo) (fx- n lo)))))))
;; one past the last octet that is not zero
(define (bs-octets-used bv)
  (let loop ((i (bytevector-length bv)))
    (cond ((fx=? i 0) 0) ((fx=? 0 (bytevector-u8-ref bv (fx- i 1))) (loop (fx- i 1))) (else i))))
;; B's octets, with room for bit LAST
(define (bs-octets b last)
  (let* ((x (vector-ref (jhost-state b) 0)) (need (+ 1 (bitwise-arithmetic-shift-right last 3)))
         (have (if (bytevector? x) (bytevector-length x) (fxquotient (fx+ (bitwise-length x) 7) 8))))
    (if (and (bytevector? x) (<= need have))
        x
        (let ((bv (make-bytevector (if (<= need have) (fxmax 8 have) (max 8 need (* 2 have))) 0)))
          (if (bytevector? x) (bytevector-copy! x 0 bv 0 have) (bs-int->octets! x bv))
          (vector-set! (jhost-state b) 0 bv)
          bv))))
;; The bits [FROM, TO), FROM < TO, a mask at a time: what holds them, an octet or a
;; small set's integer, becomes (OP it mask)
(define (bs-change! b from to op)
  (let ((x (vector-ref (jhost-state b) 0)))
    ;; a small set stays an integer while its bits fit a fixnum
    (if (and (fixnum? x) (<= to 59))
        (vector-set! (jhost-state b) 0 (op x (fx- (fxsll 1 to) (fxsll 1 from))))
        (bs-change-octets! b from to op))))
(define (bs-change-octets! b from to op)
  (let* ((bv (bs-octets b (- to 1))) (from (exact from)) (to (exact to))
         (i0 (fxsrl from 3)) (i1 (fxsrl (fx- to 1) 3)))
    (do ((i i0 (fx+ i 1))) ((fx>? i i1))
      (let* ((lo (if (fx=? i i0) (fxand from 7) 0))
             (hi (if (fx=? i i1) (fx+ 1 (fxand (fx- to 1) 7)) 8))
             (mask (fx- (fxsll 1 hi) (fxsll 1 lo))))
        (bytevector-u8-set! bv i (op (bytevector-u8-ref bv i) mask))))))
(define (bs-set-octet o m) (fxior o m))
(define (bs-clear-octet o m) (fxand o (fxnot m)))
(define (bs-flip-octet o m) (fxxor o m))
(define (bs-small b) (let ((x (vector-ref (jhost-state b) 0))) (and (fixnum? x) x)))
;; clearing past the last bit held adds no room, as it adds no words
(define (bs-clear! b from to)
  (let ((to (min to (let ((x (vector-ref (jhost-state b) 0)))
                      (if (bytevector? x) (fx* 8 (bytevector-length x)) (bitwise-length x))))))
    (when (< from to) (bs-change! b from to bs-clear-octet))))
;; the first bit at or after I that is set, or past the octets; with FLIP 255, clear
(define (bs-scan-up bv i flip)
  (let ((n (bytevector-length bv)))
    (let loop ((k (fxsrl i 3)) (keep (fxand 255 (fxsll 255 (fxand i 7)))))
      (if (fx>=? k n)
          #f
          (let ((o (fxand keep (fxxor flip (bytevector-u8-ref bv k)))))
            (if (fx=? o 0) (loop (fx+ k 1) 255) (fx+ (fx* 8 k) (fxfirst-bit-set o))))))))
(define (bs-scan-down bv i flip)
  (let loop ((k (fxsrl i 3)) (keep (fx- (fxsll 2 (fxand i 7)) 1)))
    (if (fx<? k 0)
        -1
        (let ((o (fxand keep (fxxor flip (bytevector-u8-ref bv k)))))
          (if (fx=? o 0) (loop (fx- k 1) 255) (fx+ (fx* 8 k) (fx- (fxlength o) 1)))))))
(define (bs-bits! b n) (vector-set! (jhost-state b) 0 n))
(define (bs-words b) (vector-ref (jhost-state b) 1))
(define (bs-sticky? b) (vector-ref (jhost-state b) 2))
(define (bs-word-index i) (bitwise-arithmetic-shift-right i 6))
(define (bs-words-for nbits) (fx+ 1 (bs-word-index (fx- nbits 1))))
(define (make-jx-bitset bits words sticky?) (make-jhost "jx-bitset" (vector bits words sticky?)))
(define (bs-words-in-use n) (quotient (+ (bitwise-length n) 63) 64))
(define (bs-ensure! b required)
  (when (fx<? (bs-words b) required)
    (vector-set! (jhost-state b) 1 (fxmax (fx* 2 (bs-words b)) required))
    (vector-set! (jhost-state b) 2 #f)))
(define (bs-expand-to! b word-index) (bs-ensure! b (fx+ word-index 1)))
(define (bs-ioobe msg . xs)
  (throw-jvm 'IndexOutOfBoundsException (apply string-append msg (map number->string xs))))
(define (bs-check-index! i) (when (< i 0) (bs-ioobe "bitIndex < 0: " i)))
(define (bs-check-range! from to)
  (when (< from 0) (bs-ioobe "fromIndex < 0: " from))
  (when (< to 0) (bs-ioobe "toIndex < 0: " to))
  (when (> from to) (throw-jvm 'IndexOutOfBoundsException
                               (string-append "fromIndex: " (number->string from) " > toIndex: " (number->string to)))))
(define (bs-of x) (unless (jx-bitset? x) (jx-npe)) x)
(define (bs-set-bits b) ; the set bits, ascending
  (let ((bv (bs-octets b 0)))
    (let loop ((i (bs-scan-down bv (fx- (fx* 8 (bytevector-length bv)) 1) 0)) (acc '()))
      (cond ((fx<? i 0) acc)
            ((fx=? i 0) (cons 0 acc))
            (else (loop (bs-scan-down bv (fx- i 1) 0) (cons i acc)))))))
(define (bs-string b)
  (let loop ((xs (bs-set-bits b)) (acc '()))
    (if (null? xs)
        (string-append "{" (strings-append (reverse acc)) "}")
        (loop (cdr xs) (cons (string-append (if (null? acc) "" ", ") (number->string (car xs))) acc)))))
(define (bs-signed64 x)
  (let ((m (bitwise-and x #xFFFFFFFFFFFFFFFF))) (if (>= m #x8000000000000000) (- m #x10000000000000000) m)))
(define (bs-word bv i) ; the octets past the end are 0
  (let ((at (fx* 8 i)) (n (bytevector-length bv)))
    (if (fx<=? (fx+ at 8) n)
        (bytevector-s64-ref bv at 'little)
        (let loop ((k (fx- n 1)) (w 0))
          (if (fx<? k at) (bs-signed64 w) (loop (fx- k 1) (+ (* 256 w) (bytevector-u8-ref bv k))))))))
(define (bs-words-used bv) (fxquotient (fx+ (bs-octets-used bv) 7) 8))
(define (bs-hash b)
  ;; h = 1234; h ^= words[i] * (i + 1), from the top word down; (int)((h >> 32) ^ h)
  (let* ((bv (bs-octets b 0))
         (h (let loop ((i (fx- (bs-words-used bv) 1)) (h 1234))
              (if (fx<? i 0) h
                  (loop (fx- i 1) (bs-signed64 (bitwise-xor h (bs-signed64 (* (bs-word bv i) (fx+ i 1))))))))))
    (i32 (bitwise-xor (bitwise-arithmetic-shift-right h 32) h))))
(define (bs-trim-copy b)
  ;; clone(): trimToSize unless the size is sticky
  (let ((n (bs-bits b)))
    (make-jx-bitset n (if (bs-sticky? b) (bs-words b) (bs-words-in-use n)) (bs-sticky? b))))
(define (bs-set-range! b from to on?)
  (bs-check-range! from to)
  (unless (= from to)
    (if on?
        (begin (bs-expand-to! b (bs-word-index (- to 1))) (bs-change! b from to bs-set-octet))
        (bs-clear! b from to))))
(define (bs-clear-bit! b i) (bs-check-index! i) (bs-clear! b i (+ i 1)))
(define bitset-methods
  (list
    (cons "set" (case-lambda
                  ((self i) (let ((i (jnum->exact i))) (bs-check-index! i) (bs-expand-to! self (bs-word-index i))
                              (bs-change! self i (+ i 1) bs-set-octet)) jolt-nil)
                  ((self i x) (if (boolean? x)
                                  (let ((i (jnum->exact i)))
                                    (if x (bs-set-range! self i (+ i 1) #t)
                                        (bs-clear-bit! self i)))
                                  (bs-set-range! self (jnum->exact i) (jnum->exact x) #t))
                              jolt-nil)
                  ((self from to on?) (bs-set-range! self (jnum->exact from) (jnum->exact to) (jolt-truthy? on?)) jolt-nil)))
    (cons "clear" (case-lambda
                    ((self) (bs-bits! self 0) jolt-nil)
                    ((self i) (bs-clear-bit! self (jnum->exact i)) jolt-nil)
                    ((self from to) (bs-set-range! self (jnum->exact from) (jnum->exact to) #f) jolt-nil)))
    (cons "flip" (case-lambda
                   ((self i) (let ((i (jnum->exact i))) (bs-check-index! i) (bs-expand-to! self (bs-word-index i))
                               (bs-change! self i (+ i 1) bs-flip-octet)) jolt-nil)
                   ((self from to) (let ((from (jnum->exact from)) (to (jnum->exact to)))
                                     (bs-check-range! from to)
                                     (unless (= from to)
                                       (bs-expand-to! self (bs-word-index (- to 1)))
                                       (bs-change! self from to bs-flip-octet)))
                                   jolt-nil)))
    (cons "get" (case-lambda
                  ((self i) (let ((i (jnum->exact i))) (bs-check-index! i)
                              (let ((x (vector-ref (jhost-state self) 0)))
                                (if (bytevector? x)
                                    (and (< i (fx* 8 (bytevector-length x)))
                                         (fxbit-set? (bytevector-u8-ref x (fxsrl i 3)) (fxand i 7)))
                                    (bitwise-bit-set? x i)))))
                  ((self from to)
                   (let ((from (jnum->exact from)) (to (jnum->exact to)))
                     (bs-check-range! from to)
                     (let ((len (bitwise-length (bs-bits self))))
                       (if (or (<= len from) (= from to))
                           (make-jx-bitset 0 0 #t)
                           (let ((to (min to len)))
                             (make-jx-bitset (bitwise-bit-field (bs-bits self) from to) (bs-words-for (- to from)) #t))))))))
    (cons "cardinality" (lambda (self)
                          (let* ((x (bs-small self)) (bv (if x '#vu8() (bs-octets self 0))) (m (bytevector-length bv)))
                            (do ((i 0 (fx+ i 1)) (n (if x (fxbit-count x) 0) (fx+ n (fxbit-count (bytevector-u8-ref bv i)))))
                                ((fx=? i m) (->num n))))))
    (cons "length" (lambda (self)
                     (if (bs-small self)
                         (->num (fxlength (bs-small self)))
                         (let ((bv (bs-octets self 0)))
                           (->num (fx+ 1 (bs-scan-down bv (fx- (fx* 8 (bytevector-length bv)) 1) 0)))))))
    (cons "size" (lambda (self) (->num (fx* 64 (bs-words self)))))
    (cons "isEmpty" (lambda (self)
                      (if (bs-small self) (fx=? 0 (bs-small self)) (not (bs-scan-up (bs-octets self 0) 0 0)))))
    (cons "nextSetBit" (lambda (self from)
                         (let ((from (jnum->exact from)))
                           (when (< from 0) (bs-ioobe "fromIndex < 0: " from))
                           (->num (or (cond ((not (fixnum? from)) #f)
                                          ((bs-small self)
                                           => (lambda (x)
                                                (let ((s (if (fx<? from 61) (fxsrl x from) 0)))
                                                  (and (not (fx=? s 0)) (fx+ from (fxfirst-bit-set s))))))
                                          (else (bs-scan-up (bs-octets self 0) from 0)))
                                    -1)))))
    (cons "nextClearBit" (lambda (self from)
                           (let ((from (jnum->exact from)))
                             (when (< from 0) (bs-ioobe "fromIndex < 0: " from))
                             (let ((bv (bs-octets self 0)))
                               (->num (or (bs-scan-up bv from 255) (max from (fx* 8 (bytevector-length bv)))))))))
    (cons "previousSetBit" (lambda (self from)
                             (let ((from (jnum->exact from)))
                               (cond ((= from -1) (->num -1))
                                     ((< from -1) (bs-ioobe "fromIndex < -1: " from))
                                     (else (let ((bv (bs-octets self 0)))
                                             (->num (bs-scan-down bv (min from (fx- (fx* 8 (bytevector-length bv)) 1)) 0))))))))
    (cons "previousClearBit" (lambda (self from)
                               (let ((from (jnum->exact from)))
                                 (cond ((= from -1) (->num -1))
                                       ((< from -1) (bs-ioobe "fromIndex < -1: " from))
                                       (else (let ((bv (bs-octets self 0)))
                                               (->num (if (>= from (fx* 8 (bytevector-length bv)))
                                                          from
                                                          (bs-scan-down bv from 255)))))))))
    (cons "and" (lambda (self o) (bs-bits! self (bitwise-and (bs-bits self) (bs-bits (bs-of o)))) jolt-nil))
    (cons "or" (lambda (self o) (bs-ensure! self (bs-words-in-use (bs-bits (bs-of o))))
                 (bs-bits! self (bitwise-ior (bs-bits self) (bs-bits o))) jolt-nil))
    (cons "xor" (lambda (self o) (bs-ensure! self (bs-words-in-use (bs-bits (bs-of o))))
                  (bs-bits! self (bitwise-xor (bs-bits self) (bs-bits o))) jolt-nil))
    (cons "andNot" (lambda (self o) (bs-bits! self (bitwise-and (bs-bits self) (bitwise-not (bs-bits (bs-of o))))) jolt-nil))
    (cons "intersects" (lambda (self o) (not (zero? (bitwise-and (bs-bits self) (bs-bits (bs-of o)))))))
    (cons "equals" (lambda (self o) (and (jx-bitset? o) (= (bs-bits self) (bs-bits o)))))
    (cons "hashCode" (lambda (self) (->num (bs-hash self))))
    (cons "toString" (lambda (self) (bs-string self)))
    (cons "clone" (lambda (self) (bs-trim-copy self)))
    (cons "toLongArray" (lambda (self)
                          (let* ((bv (bs-octets self 0)) (n (bs-words-used bv)))
                            (make-jolt-array (na-fill 'long n n 0
                                               (lambda (put) (do ((i 0 (fx+ i 1))) ((fx=? i n)) (put (bs-word bv i)))))
                                             'long))))
    (cons "toByteArray" (lambda (self)
                          (let* ((bv (bs-octets self 0)) (n (bs-octets-used bv)) (out (make-bytevector n)))
                            (bytevector-copy! bv 0 out 0 n)
                            (na-byte-array out))))
    (cons "stream" (lambda (self) (make-stream 'int (list->cseq (map-flat ->num (bs-set-bits self))))))))
(jx-class! "jx-bitset" "java.util.BitSet" '("java.lang.Cloneable" "java.io.Serializable"))
(register-host-methods! "jx-bitset" bitset-methods)
(register-class-ctor! "java.util.BitSet"
  (case-lambda
    (() (make-jx-bitset 0 1 #f))
    ((nbits) (let ((n (jnum->exact nbits)))
               (when (< n 0) (throw-jvm 'NegativeArraySizeException (string-append "nbits < 0: " (number->string n))))
               (make-jx-bitset 0 (if (= n 0) 0 (bs-words-for n)) #t)))))
(register-class-ctor! "BitSet" (lookup-class class-ctors-tbl "java.util.BitSet"))
;; = and hash are BitSet.equals / hashCode: a BitSet is a value on the JVM
(define-jhost-tag-pred (jx-bitset? t) (string=? t "jx-bitset"))
(register-eq-arm-last! (lambda (a b) (or (jx-bitset? a) (jx-bitset? b)))
  (lambda (a b) (and (jx-bitset? a) (jx-bitset? b) (= (bs-bits a) (bs-bits b)))))
(register-hash-arm-last! jx-bitset? bs-hash)
(define (bs-from-octets bv) ; valueOf: trailing zero words dropped
  (make-jx-bitset bv (bs-words-used bv) #f))
(register-class-statics! "java.util.BitSet"
  (list (cons "valueOf"
              (lambda (a)
                (define (of-longs n long-at)
                  (let ((bv (make-bytevector (fx* 8 n))))
                    (do ((i 0 (fx+ i 1))) ((fx=? i n) (bs-from-octets bv))
                      (bytevector-s64-set! bv (fx* 8 i) (jnum->exact (long-at i)) 'little))))
                (case (cond ((jolt-array? a) (jolt-array-kind a))
                            ((bb? a) 'byte-buffer)
                            ((nb? a) (and (eq? (nb-kind a) 'long) 'long-buffer))
                            (else a))
                  ((long) (of-longs (ja-len a) (lambda (i) (ja-ref a i))))
                  ((byte) (let* ((n (ja-len a)) (bv (make-bytevector n)))
                            (do ((i 0 (fx+ i 1))) ((fx=? i n) (bs-from-octets bv))
                              (bytevector-s8-set! bv i (jnum->exact (ja-ref a i))))))
                  ;; a buffer gives its elements from position to limit and stays where it is
                  ((byte-buffer) (bs-from-octets (bb-remaining-bytes a)))
                  ((long-buffer) (let ((from (bb-pos a)))
                                   (of-longs (nb-remaining a) (lambda (i) (nb-ref a (fx+ from i))))))
                  (else
                   (when (jolt-nil? a) (throw-null-array "longs"))
                   (throw-jvm 'IllegalArgumentException "No matching method valueOf found taking 1 args")))))))

;; ======================================================================================
;; PriorityQueue
;; ======================================================================================
;; The JDK's binary heap, ported line for line (siftUp / siftDown / removeAt /
;; heapify / bulkRemove), so iteration — which walks the heap array — and
;; toString come out in the JVM's order, and an iterator's remove of an element
;; the heap moves behind it hands that element back later (forgetMeNot).
;; State #(array size comparator-object cmpf modcount); not thread-safe, as on
;; the JDK.
(define (pq-q p) (vector-ref (jhost-state p) 0))
(define (pq-n p) (vector-ref (jhost-state p) 1))
(define (pq-n! p n) (vector-set! (jhost-state p) 1 n))
(define (pq-cmp-obj p) (vector-ref (jhost-state p) 2))
(define (pq-cmpf p) (vector-ref (jhost-state p) 3))
(define (pq-mod p) (vector-ref (jhost-state p) 4))
(define (pq-mod! p) (vector-set! (jhost-state p) 4 (fx+ 1 (pq-mod p))))
(define (pq-natural? p) (jolt-nil? (pq-cmp-obj p)))
(define (make-jx-pq cmp-obj cap)
  (make-jhost "jx-priority-queue"
              (vector (make-vector (fxmax cap 1) jolt-nil) 0 cmp-obj
                      (if (jolt-nil? cmp-obj) tm-natural-compare (tm-comparator->cmpf cmp-obj)) 0)))
(define (pq-grow! p)
  (let* ((old (pq-q p)) (n (vector-length old))
         (new (make-vector (if (fx<? n 64) (fx+ (fx* 2 n) 2) (fx+ n (fxsra n 1))) jolt-nil)))
    (do ((i 0 (fx+ i 1))) ((fx=? i n)) (vector-set! new i (vector-ref old i)))
    (vector-set! (jhost-state p) 0 new)))
(define (pq-check-elem! p x)
  ;; siftUpComparable casts the element to Comparable before it compares
  (when (jolt-nil? x) (jx-npe))
  (when (pq-natural? p) (tm-natural-compare x x)))
(define (pq-sift-up! p k x)
  (let ((q (pq-q p)) (cmp (pq-cmpf p)))
    (let loop ((k k))
      (if (fx>? k 0)
          (let* ((parent (fxsrl (fx- k 1) 1)) (e (vector-ref q parent)))
            (if (>= (cmp x e) 0)
                (vector-set! q k x)
                (begin (vector-set! q k e) (loop parent))))
          (vector-set! q k x)))))
(define (pq-sift-down! p k x n)
  (let ((q (pq-q p)) (cmp (pq-cmpf p)) (half (fxsrl n 1)))
    (let loop ((k k))
      (if (fx<? k half)
          (let* ((child (fx+ (fx* 2 k) 1)) (right (fx+ child 1))
                 (child (if (and (fx<? right n) (> (cmp (vector-ref q child) (vector-ref q right)) 0)) right child))
                 (c (vector-ref q child)))
            (if (<= (cmp x c) 0)
                (vector-set! q k x)
                (begin (vector-set! q k c) (loop child))))
          (vector-set! q k x)))))
(define (pq-heapify! p)
  (let ((n (pq-n p)) (q (pq-q p)))
    (do ((i (fx- (fxsrl n 1) 1) (fx- i 1))) ((fx<? i 0))
      (pq-sift-down! p i (vector-ref q i) n))))
(define (pq-offer! p x)
  (pq-check-elem! p x)
  (pq-mod! p)
  (let ((i (pq-n p)))
    (when (fx>=? i (vector-length (pq-q p))) (pq-grow! p))
    (pq-sift-up! p i x)
    (pq-n! p (fx+ i 1))
    #t))
(define (pq-poll! p)
  (let ((n (pq-n p)))
    (if (fx=? n 0)
        jolt-nil
        (let* ((q (pq-q p)) (result (vector-ref q 0)) (n (fx- n 1)) (x (vector-ref q n)))
          (pq-mod! p)
          (vector-set! q n jolt-nil)
          (pq-n! p n)
          (when (fx>? n 0) (pq-sift-down! p 0 x n))
          result))))
;; removeAt(i): the element moved into a slot before i, or #f
(define (pq-remove-at! p i)
  (let* ((q (pq-q p)) (s (fx- (pq-n p) 1)))
    (pq-mod! p)
    (pq-n! p s)
    (if (fx=? s i)
        (begin (vector-set! q i jolt-nil) #f)
        (let ((moved (vector-ref q s)))
          (vector-set! q s jolt-nil)
          (pq-sift-down! p i moved s)
          (if (eq? (vector-ref q i) moved)
              (begin (pq-sift-up! p i moved)
                     (if (eq? (vector-ref q i) moved) #f moved))
              #f)))))
(define (pq-index-of p x eq)
  (let ((q (pq-q p)) (n (pq-n p)))
    (let loop ((i 0)) (cond ((fx=? i n) -1) ((eq x (vector-ref q i)) i) (else (loop (fx+ i 1)))))))
(define (pq-list p) (let ((q (pq-q p))) (let loop ((i (fx- (pq-n p) 1)) (acc '())) (if (fx<? i 0) acc (loop (fx- i 1) (cons (vector-ref q i) acc))))))
(define (pq-bulk-remove! p doomed?)
  (pq-mod! p)
  (let* ((q (pq-q p)) (end (pq-n p)) (expected (pq-mod p))
         (dead (let loop ((i 0) (acc '())) (if (fx=? i end) (reverse acc) (loop (fx+ i 1) (if (jolt-truthy? (doomed? (vector-ref q i))) (cons i acc) acc))))))
    (unless (fx=? expected (pq-mod p)) (throw-jvm 'ConcurrentModificationException jolt-nil))
    (if (null? dead)
        #f
        (let loop ((i 0) (w 0) (dead dead))
          (cond ((fx<? i end)
                 (if (and (pair? dead) (fx=? (car dead) i))
                     (loop (fx+ i 1) w (cdr dead))
                     (begin (vector-set! q w (vector-ref q i)) (loop (fx+ i 1) (fx+ w 1) dead))))
                (else (do ((k w (fx+ k 1))) ((fx=? k end)) (vector-set! q k jolt-nil))
                      (pq-n! p w)
                      (pq-heapify! p)
                      #t))))))
(define (pq-fill! p xs) ; initElementsFromCollection: in order, no heapify
  (for-each (lambda (x) (when (jolt-nil? x) (jx-npe))) xs)
  (let ((v (list->vector xs)))
    (vector-set! (jhost-state p) 0 (if (fx=? 0 (vector-length v)) (make-vector 1 jolt-nil) v))
    (pq-n! p (vector-length v))))
(define priority-queue-methods
  (jutil-fn-rows (list
    (cons "add" (lambda (self x) (pq-offer! self x)))
    (cons "offer" (lambda (self x) (pq-offer! self x)))
    (cons "poll" (lambda (self) (pq-poll! self)))
    (cons "peek" (lambda (self) (if (fx=? 0 (pq-n self)) jolt-nil (vector-ref (pq-q self) 0))))
    (cons "element" (lambda (self) (if (fx=? 0 (pq-n self)) (throw-jvm 'NoSuchElementException jolt-nil) (vector-ref (pq-q self) 0))))
    (cons "remove" (case-lambda
                     ((self) (if (fx=? 0 (pq-n self)) (throw-jvm 'NoSuchElementException jolt-nil) (pq-poll! self)))
                     ((self x) (let ((i (pq-index-of self x objects-equals?)))
                                 (if (fx<? i 0) #f (begin (pq-remove-at! self i) #t))))))
    (cons "size" (lambda (self) (->num (pq-n self))))
    (cons "isEmpty" (lambda (self) (fx=? 0 (pq-n self))))
    (cons "clear" (lambda (self) (pq-mod! self) (vector-fill! (pq-q self) jolt-nil) (pq-n! self 0) jolt-nil))
    (cons "contains" (lambda (self x) (fx>=? (pq-index-of self x objects-equals?) 0)))
    (cons "comparator" (lambda (self) (pq-cmp-obj self)))
    (cons "toArray" (jxc-to-array pq-list))
    (cons "iterator" (lambda (self) (make-jhost "jx-pq-itr" (vector self 0 -1 '() #f (pq-mod self)))))
    (cons "addAll" (lambda (self c)
                     (when (eq? c self) (throw-jvm 'IllegalArgumentException jolt-nil))
                     (fold-left (lambda (ch x) (pq-offer! self x) #t) #f (jutil-arg-elems c))))
    (cons "forEach" (lambda (self f)
                      (let ((m (pq-mod self)))
                        (for-each (lambda (x) (jolt-fi-call f "accept" x)) (pq-list self))
                        (unless (fx=? m (pq-mod self)) (throw-jvm 'ConcurrentModificationException jolt-nil)))
                      jolt-nil))
    (cons "removeIf" (lambda (self f) (pq-bulk-remove! self (lambda (x) (jolt-fi-call f "test" x)))))
    (cons "removeAll" (lambda (self c) (jutil-need-coll c) (pq-bulk-remove! self (cd-asker c))))
    (cons "retainAll" (lambda (self c) (jutil-need-coll c) (pq-bulk-remove! self (cd-lacks c)))))))
(jx-class! "jx-priority-queue" "java.util.PriorityQueue" '("java.util.AbstractQueue" "java.io.Serializable"))
(jch-register-supers! "java.util.AbstractQueue" '("java.util.AbstractCollection" "java.util.Queue"))
(register-host-methods! "jx-priority-queue" priority-queue-methods)
(jx-register! "jx-priority-queue" 'coll pq-list (lambda (p) (pq-n p)) #f #f)
;; what an iterator hands out, a run at a time (jutil-colls.ss walk-on)
(register-jutil-walk! "jx-priority-queue"
  (lambda (p)
    (let ((q (pq-q p)) (m (pq-mod p)))
      (walk-index (i 0 (pq-n p)) (unless (fx=? m (pq-mod p)) (jutil-cme!)) (vector-ref q i)))))
(define (pq-copy x cmp) (let ((p (make-jx-pq cmp 1))) (pq-fill! p (jxc-elems x)) p))
(define (pq-of-collection x)
  (cond ((and (jhost? x) (string=? (jhost-tag x) "jx-priority-queue")) (pq-copy x (pq-cmp-obj x)))
        ((tm-is? tm-sorted-set-sym x) (pq-copy x (jx-call x "comparator" '())))
        (else (let ((p (make-jx-pq jolt-nil 1)))
                (pq-fill! p (ctor-collection-elems "java.util.PriorityQueue" x "toArray"))
                (pq-heapify! p)
                p))))
;; the (capacity) or (capacity comparator) ARGS of the priority queue class FQN, the
;; capacity an int of 1 or more: MAKE of the comparator and the capacity
(define (pq-of-sizes fqn make args)
  (let ((cap (car args)) (cmp (if (pair? (cdr args)) (cadr args) jolt-nil)))
    (unless (and (ctor-int-arg? cap) (or (jolt-nil? cmp) (jolt-comparator? cmp))) (throw-no-ctor fqn))
    (let ((n (sr-int-arg cap)))
      (when (< n 1) (throw-jvm 'IllegalArgumentException jolt-nil))
      (make cmp n))))
(define (pq-ctor . args)
  (cond ((null? args) (make-jx-pq jolt-nil 11))
        ((or (pair? (cdr args)) (ctor-int-arg? (car args))) (pq-of-sizes "java.util.PriorityQueue" make-jx-pq args))
        (else
         (let ((x (car args)))
           (cond ((jolt-nil? x) (tm-ctor-npe "java.util.PriorityQueue.comparator()" "c"))
                 ((jolt-comparator? x) (make-jx-pq x 11))
                 (else (pq-of-collection x)))))))
;; the constructors by their argument's type, as TreeMap's (tree-map.ss)
(register-class-statics! "java.util.PriorityQueue"
  (append
    (list (cons (ctor-member '("java.util.Comparator")) (lambda (c) (make-jx-pq c 11)))
          (cons (ctor-member '("java.util.Collection")) (lambda (c) (pq-of-collection c))))
    (map (lambda (cls)
           (cons (ctor-member (list cls))
                 (lambda (c)
                   (when (jolt-nil? c) (tm-ctor-npe (string-append cls ".comparator()") "c"))
                   (pq-of-collection c))))
         '("java.util.PriorityQueue" "java.util.SortedSet"))))
(register-class-ctor! "java.util.PriorityQueue" (case-lambda (() (pq-ctor)) ((a) (pq-ctor a)) ((a b) (pq-ctor a b))))
(register-class-ctor! "PriorityQueue" (lookup-class class-ctors-tbl "java.util.PriorityQueue"))
;; PriorityQueue$Itr. State #(queue cursor lastRet forgetMeNot lastRetElt expectedModCount)
(define (pqi-ref it i) (vector-ref (jhost-state it) i))
(define (pqi-set! it i x) (vector-set! (jhost-state it) i x))
(define (pqi-comod! it) (unless (fx=? (pqi-ref it 5) (pq-mod (pqi-ref it 0))) (throw-jvm 'ConcurrentModificationException jolt-nil)))
(define (pqi-has-next? it) (or (fx<? (pqi-ref it 1) (pq-n (pqi-ref it 0))) (pair? (pqi-ref it 3))))
(define (pqi-next! it)
  (pqi-comod! it)
  (let ((p (pqi-ref it 0)) (cursor (pqi-ref it 1)))
    (cond ((fx<? cursor (pq-n p)) (pqi-set! it 2 cursor) (pqi-set! it 1 (fx+ cursor 1)) (vector-ref (pq-q p) cursor))
          ((pair? (pqi-ref it 3))
           (let ((x (car (pqi-ref it 3)))) (pqi-set! it 2 -1) (pqi-set! it 3 (cdr (pqi-ref it 3))) (pqi-set! it 4 x) x))
          (else (throw-jvm 'NoSuchElementException jolt-nil)))))
;; iterator-seq's chunk fill (records-dispatch.ss): up to 32 nexts, the count
;; checked once, since nothing runs between them
(define (pqi-fill it buf)
  (and (fx=? (pqi-ref it 5) (pq-mod (pqi-ref it 0)))
       (let* ((p (pqi-ref it 0)) (q (pq-q p)) (n (pq-n p)) (c (pqi-ref it 1))
              (k (if (fx<? c n) (fxmin 32 (fx- n c)) 0)))
         ;; the heap array first, in one run
         (do ((j 0 (fx+ j 1))) ((fx=? j k)) (vector-set! buf j (vector-ref q (fx+ c j))))
         (when (fx>? k 0) (pqi-set! it 2 (fx+ c (fx- k 1))) (pqi-set! it 1 (fx+ c k)))
         ;; then the elements a remove moved behind the cursor
         (let loop ((j k))
           (if (and (fx<? j 32) (pair? (pqi-ref it 3)))
               (let ((x (car (pqi-ref it 3))))
                 (pqi-set! it 2 -1) (pqi-set! it 3 (cdr (pqi-ref it 3))) (pqi-set! it 4 x)
                 (vector-set! buf j x)
                 (loop (fx+ j 1)))
               j)))))
(register-iterator-seq-fill! '("jx-pq-itr") pqi-fill pqi-next!)
(jx-class! "jx-pq-itr" "java.util.PriorityQueue$Itr" '("java.util.Iterator"))
(register-host-methods! "jx-pq-itr"
  (list (cons "hasNext" (lambda (self) (pqi-has-next? self)))
        (cons "next" pqi-next!)
        (cons "remove" (lambda (self)
                         (pqi-comod! self)
                         (let ((p (pqi-ref self 0)) (last (pqi-ref self 2)))
                           (cond ((not (fx=? last -1))
                                  (let ((moved (pq-remove-at! p last)))
                                    (pqi-set! self 2 -1)
                                    (if moved
                                        (pqi-set! self 3 (append (pqi-ref self 3) (list moved)))
                                        (pqi-set! self 1 (fx- (pqi-ref self 1) 1)))))
                                 ((pqi-ref self 4)
                                  (let ((i (pq-index-of p (pqi-ref self 4) eq?)))
                                    (when (fx>=? i 0) (pq-remove-at! p i)))
                                  (pqi-set! self 4 #f))
                                 (else (throw-jvm 'IllegalStateException jolt-nil)))
                           (pqi-set! self 5 (pq-mod p))
                           jolt-nil)))
        (cons "forEachRemaining" (lambda (self f)
                                   (let loop () (when (pqi-has-next? self) (jolt-fi-call f "accept" (pqi-next! self)) (loop)))
                                   jolt-nil))))
(jx-register! "jx-pq-itr" 'iter
  (lambda (it) (let ((p (pqi-ref it 0)))
                 (append (list-tail (pq-list p) (fxmin (pqi-ref it 1) (pq-n p))) (pqi-ref it 3))))
  #f #f #f)

;; ======================================================================================
;; ConcurrentLinkedQueue and ConcurrentLinkedDeque
;; ======================================================================================
;; A doubly linked chain between two sentinels, every change and every read
;; under the queue's monitor. A node is #(item next prev); removing one marks its
;; item dead and unlinks it from its neighbours but leaves its own links, so an
;; iterator standing on it walks on to what follows. That, and an iterator that
;; reads the next item ahead as the JDK's Itr does (nextNode / nextItem), is the
;; JDK's weak consistency: an element removed after the iterator read it ahead is
;; still handed out. Nothing is nil: an element may be false, so death is a
;; marker. State #(head-sentinel tail-sentinel monitor).
(define cl-dead (list 'cl-dead))
(define (cl-node item next prev) (vector item next prev))
(define (cln-item n) (vector-ref n 0))
(define (cln-next n) (vector-ref n 1))
(define (cln-prev n) (vector-ref n 2))
(define (cl-head q) (vector-ref (jhost-state q) 0))
(define (cl-tail q) (vector-ref (jhost-state q) 1))
(define (cl-mu q) (vector-ref (jhost-state q) 2))
(define-syntax with-cl
  (syntax-rules () ((_ q e ...) (jolt-call-with-monitor (cl-mu q) (lambda () e ...)))))
(define (make-jx-clq tag xs)
  (let* ((h (cl-node cl-dead #f #f)) (t (cl-node cl-dead #f h)))
    (vector-set! h 1 t)
    (let ((q (make-jhost tag (vector h t (make-monitor)))))
      (for-each (lambda (x) (cl-link-last! q x)) xs)
      q)))
(define (cl-sentinel? q n) (or (eq? n (cl-head q)) (eq? n (cl-tail q))))
(define (cl-link-before! next x)
  (when (jolt-nil? x) (jx-npe))
  (let* ((prev (cln-prev next)) (n (cl-node x next prev)))
    (vector-set! prev 1 n) (vector-set! next 2 n)))
(define (cl-link-last! q x) (cl-link-before! (cl-tail q) x))
(define (cl-link-first! q x) (cl-link-before! (cln-next (cl-head q)) x))
(define (cl-unlink! n)
  (unless (eq? (cln-item n) cl-dead)
    (vector-set! n 0 cl-dead)
    (let ((p (cln-prev n)) (x (cln-next n)))
      (vector-set! p 1 x) (vector-set! x 2 p))))
(define (cl-first-node q) (let ((n (cln-next (cl-head q)))) (if (eq? n (cl-tail q)) #f n)))
(define (cl-last-node q) (let ((n (cln-prev (cl-tail q)))) (if (eq? n (cl-head q)) #f n)))
(define (cl-list q)
  (with-cl q
    (let loop ((n (cln-prev (cl-tail q))) (acc '()))
      (if (eq? n (cl-head q)) acc (loop (cln-prev n) (cons (cln-item n) acc))))))
;; the same a run at a time (jutil-colls.ss walk-on), each read under the monitor: the
;; walk goes on from the last node it read, removed since or not
(define (cl-walk q)
  (let run ((at (cl-head q)))
    (with-monitor-masked (cl-mu q)
      (let ((end (cl-tail q)))
        (let skip ((a (cln-next at)))
          (cond ((or (not a) (eq? a end)) '())
                ((eq? (cln-item a) cl-dead) (skip (cln-next a)))
                (else
                 (let ahead ((n a) (room (fx- walk-run 1)))
                   (let ((after (vector-ref n 1)))
                     (if (or (fx=? room 0) (eq? after end))
                         (let back ((m n) (acc (if (eq? after end) '() (lambda () (run n)))))
                           (let ((acc (cons (vector-ref m 0) acc)))
                             (if (eq? m a) acc (back (vector-ref m 2) acc))))
                         (ahead after (fx- room 1))))))))))))
(define (cl-count q) (with-cl q (let loop ((n (cln-next (cl-head q))) (k 0)) (if (eq? n (cl-tail q)) k (loop (cln-next n) (fx+ k 1))))))
(define (cl-find q x forward?)
  (let ((end (if forward? (cl-tail q) (cl-head q))))
    (let loop ((n (if forward? (cln-next (cl-head q)) (cln-prev (cl-tail q)))))
      (cond ((eq? n end) #f)
            ((objects-equals? x (cln-item n)) n)
            (else (loop (if forward? (cln-next n) (cln-prev n))))))))
(define (cl-take! q first?)
  (with-cl q
    (let ((n (if first? (cl-first-node q) (cl-last-node q))))
      (if n (let ((x (cln-item n))) (cl-unlink! n) x) cl-dead))))
(define (cl-peek q first?)
  (with-cl q (let ((n (if first? (cl-first-node q) (cl-last-node q)))) (if n (cln-item n) cl-dead))))
(define (cl-or-nil x) (if (eq? x cl-dead) jolt-nil x))
(define (cl-or-throw x) (if (eq? x cl-dead) (throw-jvm 'NoSuchElementException jolt-nil) x))
(define (cl-remove-occurrence! q x forward?)
  (with-cl q (let ((n (cl-find q x forward?))) (if n (begin (cl-unlink! n) #t) #f))))
(define (cl-bulk-remove! q doomed?)
  ;; the live (node . item) pairs, read under the lock; each item is tested
  ;; outside it, so the test only ever sees an element, and its node is unlinked
  ;; if it is still there
  (fold-left (lambda (changed p)
               (if (jolt-truthy? (doomed? (cdr p)))
                   (or (with-cl q (and (not (eq? (cln-item (car p)) cl-dead)) (begin (cl-unlink! (car p)) #t))) changed)
                   changed))
             #f
             (with-cl q (let loop ((n (cln-prev (cl-tail q))) (acc '()))
                          (cond ((eq? n (cl-head q)) acc)
                                ((eq? (cln-item n) cl-dead) (loop (cln-prev n) acc))
                                (else (loop (cln-prev n) (cons (cons n (cln-item n)) acc))))))))
;; Itr / DescendingItr: #(queue next-node next-item last-node forward?)
(define (make-cl-itr tag q forward?)
  (let ((it (make-jhost tag (vector q #f #f #f forward?))))
    (with-cl q (cli-advance! it (if forward? (cl-head q) (cl-tail q))))
    it))
(define (cli-ref it i) (vector-ref (jhost-state it) i))
(define (cli-advance! it from)
  ;; the next live node after FROM in the walk's direction, with its item read now
  (let* ((q (cli-ref it 0)) (fwd? (cli-ref it 4)) (end (if fwd? (cl-tail q) (cl-head q))))
    (let loop ((n (if fwd? (cln-next from) (cln-prev from))))
      (cond ((or (not n) (eq? n end)) (vector-set! (jhost-state it) 1 #f) (vector-set! (jhost-state it) 2 #f))
            ((eq? (cln-item n) cl-dead) (loop (if fwd? (cln-next n) (cln-prev n))))
            (else (vector-set! (jhost-state it) 1 n) (vector-set! (jhost-state it) 2 (cln-item n)))))))
(define (cli-next! it)
  (let ((n (cli-ref it 1)))
    (unless n (throw-jvm 'NoSuchElementException jolt-nil))
    (let ((x (cli-ref it 2)))
      (vector-set! (jhost-state it) 3 n)
      (with-cl (cli-ref it 0) (cli-advance! it n))
      x)))
(define cl-itr-methods
  (list (cons "hasNext" (lambda (self) (and (cli-ref self 1) #t)))
        (cons "next" (lambda (self) (cli-next! self)))
        (cons "remove" (lambda (self)
                         (let ((n (cli-ref self 3)))
                           (unless n (throw-jvm 'IllegalStateException jolt-nil))
                           (with-cl (cli-ref self 0) (cl-unlink! n))
                           (vector-set! (jhost-state self) 3 #f)
                           jolt-nil)))
        (cons "forEachRemaining" (lambda (self f)
                                   (let loop () (when (cli-ref self 1) (jolt-fi-call f "accept" (cli-next! self)) (loop)))
                                   jolt-nil))))
(define (cli-rest it) ; what the iterator has not handed out yet, for (seq it)
  (let ((n (cli-ref it 1)))
    (if (not n) '()
        (let ((q (cli-ref it 0)) (fwd? (cli-ref it 4)))
          (with-cl q
            (let loop ((m (if fwd? (cln-next n) (cln-prev n))) (acc (list (cli-ref it 2))))
              (cond ((or (not m) (cl-sentinel? q m)) (reverse acc))
                    ((eq? (cln-item m) cl-dead) (loop (if fwd? (cln-next m) (cln-prev m)) acc))
                    (else (loop (if fwd? (cln-next m) (cln-prev m)) (cons (cln-item m) acc))))))))))
(for-each (lambda (p)
            (jx-class! (car p) (cdr p) '("java.util.Iterator"))
            (register-host-methods! (car p) cl-itr-methods)
            (jx-register! (car p) 'iter cli-rest #f #f #f))
          '(("jx-clq-itr" . "java.util.concurrent.ConcurrentLinkedQueue$Itr")
            ("jx-cld-itr" . "java.util.concurrent.ConcurrentLinkedDeque$Itr")
            ("jx-cld-desc-itr" . "java.util.concurrent.ConcurrentLinkedDeque$DescendingItr")))
(define (cl-add-all! q c)
  (when (eq? c q) (throw-jvm 'IllegalArgumentException jolt-nil))
  (let ((xs (jutil-arg-elems c)))
    (for-each (lambda (x) (when (jolt-nil? x) (jx-npe))) xs)
    (with-cl q (for-each (lambda (x) (cl-link-last! q x)) xs))
    (pair? xs)))
(define (cl-common-methods itr-tag)
  (jutil-fn-rows (list
    (cons "size" (lambda (self) (->num (cl-count self))))
    (cons "isEmpty" (lambda (self) (not (with-cl self (cl-first-node self)))))
    (cons "contains" (lambda (self x) (and (not (jolt-nil? x)) (with-cl self (cl-find self x #t)) #t)))
    (cons "iterator" (lambda (self) (make-cl-itr itr-tag self #t)))
    (cons "toArray" (jxc-to-array cl-list))
    (cons "addAll" (lambda (self c) (cl-add-all! self c)))
    (cons "clear" (lambda (self) (with-cl self (let loop () (let ((n (cl-first-node self))) (when n (cl-unlink! n) (loop))))) jolt-nil))
    (cons "forEach" (lambda (self f) (for-each (lambda (x) (jolt-fi-call f "accept" x)) (cl-list self)) jolt-nil))
    (cons "removeIf" (lambda (self f) (cl-bulk-remove! self (lambda (x) (jolt-fi-call f "test" x)))))
    (cons "removeAll" (lambda (self c) (jutil-need-coll c) (cl-bulk-remove! self (cd-asker c))))
    (cons "retainAll" (lambda (self c) (jutil-need-coll c) (cl-bulk-remove! self (cd-lacks c))))
    (cons "offer" (lambda (self x) (with-cl self (cl-link-last! self x)) #t))
    (cons "add" (lambda (self x) (with-cl self (cl-link-last! self x)) #t))
    (cons "poll" (lambda (self) (cl-or-nil (cl-take! self #t))))
    (cons "peek" (lambda (self) (cl-or-nil (cl-peek self #t))))
    (cons "element" (lambda (self) (cl-or-throw (cl-peek self #t)))))))
(define clq-methods
  (append (cl-common-methods "jx-clq-itr")
          (list (cons "remove" (case-lambda
                                 ((self) (cl-or-throw (cl-take! self #t)))
                                 ((self x) (and (not (jolt-nil? x)) (cl-remove-occurrence! self x #t))))))))
(define cld-methods
  (append (cl-common-methods "jx-cld-itr")
          (list
            (cons "remove" (case-lambda
                             ((self) (cl-or-throw (cl-take! self #t)))
                             ((self x) (when (jolt-nil? x) (jx-npe)) (cl-remove-occurrence! self x #t))))
            (cons "contains" (lambda (self x) (and (not (jolt-nil? x)) (with-cl self (cl-find self x #t)) #t)))
            (cons "addFirst" (lambda (self x) (with-cl self (cl-link-first! self x)) jolt-nil))
            (cons "addLast" (lambda (self x) (with-cl self (cl-link-last! self x)) jolt-nil))
            (cons "offerFirst" (lambda (self x) (with-cl self (cl-link-first! self x)) #t))
            (cons "offerLast" (lambda (self x) (with-cl self (cl-link-last! self x)) #t))
            (cons "push" (lambda (self x) (with-cl self (cl-link-first! self x)) jolt-nil))
            (cons "pop" (lambda (self) (cl-or-throw (cl-take! self #t))))
            (cons "pollFirst" (lambda (self) (cl-or-nil (cl-take! self #t))))
            (cons "pollLast" (lambda (self) (cl-or-nil (cl-take! self #f))))
            (cons "peekFirst" (lambda (self) (cl-or-nil (cl-peek self #t))))
            (cons "peekLast" (lambda (self) (cl-or-nil (cl-peek self #f))))
            (cons "getFirst" (lambda (self) (cl-or-throw (cl-peek self #t))))
            (cons "getLast" (lambda (self) (cl-or-throw (cl-peek self #f))))
            (cons "removeFirst" (lambda (self) (cl-or-throw (cl-take! self #t))))
            (cons "removeLast" (lambda (self) (cl-or-throw (cl-take! self #f))))
            (cons "removeFirstOccurrence" (lambda (self x) (when (jolt-nil? x) (jx-npe)) (cl-remove-occurrence! self x #t)))
            (cons "removeLastOccurrence" (lambda (self x) (when (jolt-nil? x) (jx-npe)) (cl-remove-occurrence! self x #f)))
            (cons "descendingIterator" (lambda (self) (make-cl-itr "jx-cld-desc-itr" self #f)))
            (cons "reversed" (lambda (self) (make-jhost "jx-reverse-deque" (vector self)))))))
(jx-class! "jx-clq" "java.util.concurrent.ConcurrentLinkedQueue" '("java.util.AbstractQueue" "java.util.Queue" "java.io.Serializable"))
(jx-class! "jx-cld" "java.util.concurrent.ConcurrentLinkedDeque" '("java.util.AbstractCollection" "java.util.Deque" "java.io.Serializable"))
(register-host-methods! "jx-clq" clq-methods)
(register-host-methods! "jx-cld" cld-methods)
(jx-register! "jx-clq" 'coll cl-list cl-count #f #f)
(jx-register! "jx-cld" 'coll cl-list cl-count #f #f)
(register-jutil-walk! "jx-clq" cl-walk)
(register-jutil-walk! "jx-cld" cl-walk)
(for-each (lambda (p)
            (register-class-ctor! (car p) (case-lambda (() (make-jx-clq (cdr p) '())) ((c) (make-jx-clq (cdr p) (ctor-only-collection-elems (car p) c)))))
            (register-class-ctor! (substring (car p) 21 (string-length (car p))) (lookup-class class-ctors-tbl (car p))))
          '(("java.util.concurrent.ConcurrentLinkedQueue" . "jx-clq") ("java.util.concurrent.ConcurrentLinkedDeque" . "jx-cld")))

;; ======================================================================================
;; CopyOnWriteArrayList and CopyOnWriteArraySet
;; ======================================================================================
;; The elements are a Scheme vector that is never changed once published. A
;; reader takes the published vector with no lock; a writer, under the list's
;; monitor, builds a new vector from the published one and publishes it with one
;; store behind a release fence (tools/cow-publish-model.pl, make
;; cowpublishmodel). An iterator is the vector it started from (COWIterator), so
;; it never sees a later write and refuses remove. State #(vector monitor).
(define (cow-vec l) (vector-ref (jhost-state l) 0))
(define (cow-list l) (vector->list (cow-vec l)))
(define (cow-n l) (vector-length (cow-vec l)))
(define (cow-publish! l v) (memory-order-release) (vector-set! (jhost-state l) 0 v))
(define-syntax with-cow
  (syntax-rules () ((_ l e ...) (jolt-call-with-monitor (vector-ref (jhost-state l) 1) (lambda () e ...)))))
(define (make-jx-cow tag xs) (make-jhost tag (vector (list->vector xs) (make-monitor))))
(define (cow-index-of v x from to)
  (let loop ((i from)) (cond ((fx>=? i to) -1) ((objects-equals? x (vector-ref v i)) i) (else (loop (fx+ i 1))))))
(define (cow-last-index-of v x from)
  (let loop ((i from)) (cond ((fx<? i 0) -1) ((objects-equals? x (vector-ref v i)) i) (else (loop (fx- i 1))))))
(define (cow-insert v i xs)
  (let* ((n (vector-length v)) (k (length xs)) (new (make-vector (fx+ n k))))
    (do ((j 0 (fx+ j 1))) ((fx=? j i)) (vector-set! new j (vector-ref v j)))
    (let loop ((xs xs) (j i)) (unless (null? xs) (vector-set! new j (car xs)) (loop (cdr xs) (fx+ j 1))))
    (do ((j i (fx+ j 1))) ((fx=? j n)) (vector-set! new (fx+ j k) (vector-ref v j)))
    new))
(define (cow-delete v i)
  (let* ((n (vector-length v)) (new (make-vector (fx- n 1))))
    (do ((j 0 (fx+ j 1))) ((fx=? j i)) (vector-set! new j (vector-ref v j)))
    (do ((j (fx+ i 1) (fx+ j 1))) ((fx=? j n)) (vector-set! new (fx- j 1) (vector-ref v j)))
    new))
(define (cow-index! i n) (unless (and (fx>=? i 0) (fx<? i n)) (throw-jvm 'IndexOutOfBoundsException (string-append "Index " (number->string i) " out of bounds for length " (number->string n)))))
;; the list itself indexes its array, so a bad index is the array's exception
(define (cow-aindex! i n) (unless (and (fx>=? i 0) (fx<? i n)) (throw-jvm 'ArrayIndexOutOfBoundsException (string-append "Index " (number->string i) " out of bounds for length " (number->string n)))))
(define (cow-add-index! i n) (unless (and (fx>=? i 0) (fx<=? i n)) (throw-jvm 'IndexOutOfBoundsException (string-append "Index: " (number->string i) ", Size: " (number->string n)))))
;; V without the elements from FROM up to TO that are DOOMED?, or #f when none is
(define (cow-without v from to doomed?)
  (let loop ((i 0) (kept '()))
    (cond ((fx=? i (vector-length v)) (and (fx<? (length kept) i) (list->vector (reverse kept))))
          ((and (fx>=? i from) (fx<? i to) (jolt-truthy? (doomed? (vector-ref v i)))) (loop (fx+ i 1) kept))
          (else (loop (fx+ i 1) (cons (vector-ref v i) kept))))))
(define (cow-remove-if! l doomed?)
  ;; the test runs on a snapshot outside the lock; the write publishes only if
  ;; nothing changed meanwhile, else it tests again — removeIf is atomic on the JDK
  (let retry ()
    (let* ((v (cow-vec l)) (new (cow-without v 0 (vector-length v) doomed?)))
      (and new
           (or (with-cow l (and (eq? v (cow-vec l)) (begin (cow-publish! l new) #t)))
               (retry))))))
(define (cow-add-if-absent! l x)
  (with-cow l (let ((v (cow-vec l)))
                (if (fx>=? (cow-index-of v x 0 (vector-length v)) 0) #f
                    (begin (cow-publish! l (cow-insert v (vector-length v) (list x))) #t)))))
(define (cow-remove-element l x)
  (with-cow l (let* ((v (cow-vec l)) (i (cow-index-of v x 0 (vector-length v))))
                (and (fx>=? i 0) (begin (cow-publish! l (cow-delete v i)) #t)))))
(define cow-list-methods
  (jutil-fn-rows (list
    (cons "size" (lambda (self) (->num (cow-n self))))
    (cons "isEmpty" (lambda (self) (fx=? 0 (cow-n self))))
    (cons "get" (lambda (self i) (let ((v (cow-vec self)) (i (jnum->exact i))) (cow-aindex! i (vector-length v)) (vector-ref v i))))
    (cons "set" (lambda (self i x)
                  (with-cow self
                    (let* ((v (cow-vec self)) (i (jnum->exact i)))
                      (cow-aindex! i (vector-length v))
                      ;; setting an element to itself keeps the array, so a subList stays valid
                      (let ((old (vector-ref v i)))
                        (unless (eq? old x)
                          (let ((new (vector-copy v))) (vector-set! new i x) (cow-publish! self new)))
                        old)))))
    (cons "add" (case-lambda
                  ((self x) (with-cow self (cow-publish! self (cow-insert (cow-vec self) (cow-n self) (list x)))) #t)
                  ((self i x) (with-cow self (let ((i (jnum->exact i))) (cow-add-index! i (cow-n self))
                                               (cow-publish! self (cow-insert (cow-vec self) i (list x))))) jolt-nil)))
    (cons "addAll" (case-lambda
                     ((self c) (let ((xs (jutil-arg-elems c)))
                                 (and (pair? xs)
                                      (with-cow self (cow-publish! self (cow-insert (cow-vec self) (cow-n self) xs)) #t))))
                     ((self i c) (let ((xs (jutil-arg-elems c)))
                                   (with-cow self (let ((i (jnum->exact i))) (cow-add-index! i (cow-n self))
                                                    (and (pair? xs)
                                                         (begin (cow-publish! self (cow-insert (cow-vec self) i xs)) #t))))))))
    (cons "addIfAbsent" (lambda (self x) (cow-add-if-absent! self x)))
    (cons "addAllAbsent" (lambda (self c)
                           (let ((xs (jutil-arg-elems c)))
                             (with-cow self
                               (let* ((v (cow-vec self))
                                      (new (fold-left (lambda (acc x) (if (or (fx>=? (cow-index-of v x 0 (vector-length v)) 0) (exists (lambda (y) (objects-equals? x y)) acc)) acc (append acc (list x)))) '() xs)))
                                 (unless (null? new) (cow-publish! self (cow-insert v (vector-length v) new)))
                                 (->num (length new)))))))
    (cons "remove" cow-remove-element)
    (cons "remove(int)" (lambda (self i)
                          (with-cow self (let ((v (cow-vec self))) (cow-aindex! i (vector-length v))
                                           (let ((old (vector-ref v i))) (cow-publish! self (cow-delete v i)) old)))))
    (cons "clear" (lambda (self) (with-cow self (cow-publish! self (vector))) jolt-nil))
    (cons "contains" (lambda (self x) (let ((v (cow-vec self))) (fx>=? (cow-index-of v x 0 (vector-length v)) 0))))
    (cons "indexOf" (case-lambda
                      ((self x) (let ((v (cow-vec self))) (->num (cow-index-of v x 0 (vector-length v)))))
                      ((self x i) (let ((v (cow-vec self)) (i (jnum->exact i)))
                                    (when (and (fx<? i 0) (fx>? (vector-length v) 0)) (cow-aindex! i (vector-length v)))
                                    (->num (cow-index-of v x (fxmax i 0) (vector-length v)))))))
    (cons "lastIndexOf" (case-lambda
                          ((self x) (let ((v (cow-vec self))) (->num (cow-last-index-of v x (fx- (vector-length v) 1)))))
                          ((self x i) (let ((v (cow-vec self)) (i (jnum->exact i)))
                                        (when (fx>=? i (vector-length v)) (cow-aindex! i (vector-length v)))
                                        (->num (cow-last-index-of v x i))))))
    (cons "removeIf" (lambda (self f) (cow-remove-if! self (lambda (x) (jolt-fi-call f "test" x)))))
    (cons "removeAll" (lambda (self c) (jutil-need-coll c) (cow-remove-if! self (cd-asker c))))
    (cons "retainAll" (lambda (self c) (jutil-need-coll c) (cow-remove-if! self (cd-lacks c))))
    (cons "replaceAll" (lambda (self f)
                         (with-cow self
                           (let* ((old (cow-vec self)) (n (vector-length old)) (new (make-vector n jolt-nil)))
                             (do ((i 0 (fx+ i 1))) ((fx=? i n) (cow-publish! self new))
                               (vector-set! new i (jolt-fi-call f "apply" (vector-ref old i))))))
                         jolt-nil))
    (cons "sort" (lambda (self c)
                   (with-cow self
                     (let ((cmp (if (jolt-nil? c) tm-natural-compare (tm-comparator->cmpf c))))
                       (cow-publish! self (list->vector (list-sort (lambda (a b) (< (cmp a b) 0)) (cow-list self))))))
                   jolt-nil))
    (cons "forEach" (lambda (self f) (vector-for-each (lambda (x) (jolt-fi-call f "accept" x)) (cow-vec self)) jolt-nil))
    (cons "toArray" (jxc-to-array cow-list))
    (cons "iterator" (lambda (self) (make-jhost "jx-cow-itr" (vector (cow-vec self) 0))))
    (cons "listIterator" (case-lambda
                           ((self) (make-jhost "jx-cow-itr" (vector (cow-vec self) 0)))
                           ((self i) (let ((v (cow-vec self)) (i (jnum->exact i)))
                                       (unless (and (fx>=? i 0) (fx<=? i (vector-length v)))
                                         (throw-jvm 'IndexOutOfBoundsException (string-append "Index: " (number->string i) ", Size: " (number->string (vector-length v)))))
                                       (make-jhost "jx-cow-itr" (vector v i))))))
    (cons "subList" (lambda (self from to)
                      (let ((from (jnum->exact from)) (to (jnum->exact to)) (v (cow-vec self)))
                        (unless (and (fx>=? from 0) (fx<=? to (vector-length v)) (fx<=? from to))
                          (throw-jvm 'IndexOutOfBoundsException jolt-nil))
                        (make-jhost "jx-cow-sublist" (vector self from (fx- to from) v)))))
    (cons "getFirst" (lambda (self) (let ((v (cow-vec self))) (if (fx=? 0 (vector-length v)) (throw-jvm 'NoSuchElementException jolt-nil) (vector-ref v 0)))))
    (cons "getLast" (lambda (self) (let ((v (cow-vec self))) (if (fx=? 0 (vector-length v)) (throw-jvm 'NoSuchElementException jolt-nil) (vector-ref v (fx- (vector-length v) 1))))))
    (cons "removeFirst" (lambda (self) (with-cow self (let ((v (cow-vec self)))
                                                       (when (fx=? 0 (vector-length v)) (throw-jvm 'NoSuchElementException jolt-nil))
                                                       (cow-publish! self (cow-delete v 0)) (vector-ref v 0)))))
    (cons "removeLast" (lambda (self) (with-cow self (let* ((v (cow-vec self)) (n (vector-length v)))
                                                      (when (fx=? 0 n) (throw-jvm 'NoSuchElementException jolt-nil))
                                                      (cow-publish! self (cow-delete v (fx- n 1))) (vector-ref v (fx- n 1))))))
    (cons "addFirst" (lambda (self x) (with-cow self (cow-publish! self (cow-insert (cow-vec self) 0 (list x)))) jolt-nil))
    (cons "addLast" (lambda (self x) (with-cow self (cow-publish! self (cow-insert (cow-vec self) (cow-n self) (list x)))) jolt-nil))
    (cons "clone" (lambda (self) (make-jhost "jx-cow-list" (vector (cow-vec self) (make-monitor))))))))
(jx-class! "jx-cow-list" "java.util.concurrent.CopyOnWriteArrayList" '("java.util.List" "java.util.RandomAccess" "java.lang.Cloneable" "java.io.Serializable"))
(register-host-methods! "jx-cow-list" cow-list-methods)
(jx-register! "jx-cow-list" 'ralist cow-list cow-n #f #f)
(define (cow-walk self) (let ((v (cow-vec self))) (walk-index (i 0 (vector-length v)) (vector-ref v i))))
(register-jutil-walk! "jx-cow-list" cow-walk)
(register-class-ctor! "java.util.concurrent.CopyOnWriteArrayList"
  (case-lambda (() (make-jx-cow "jx-cow-list" '()))
               ((c) (make-jx-cow "jx-cow-list"
                      (if (and (jolt-array? c) (eq? (jolt-array-kind c) 'object))
                          (ja->list c)
                          (ctor-collection-elems "java.util.concurrent.CopyOnWriteArrayList" c "toArray"))))))
(register-class-ctor! "CopyOnWriteArrayList" (lookup-class class-ctors-tbl "java.util.concurrent.CopyOnWriteArrayList"))
;; COWIterator: a cursor over one published vector. #(vector cursor)
(define (cowi-v it) (vector-ref (jhost-state it) 0))
(define (cowi-i it) (vector-ref (jhost-state it) 1))
(define (cowi-i! it i) (vector-set! (jhost-state it) 1 i))
(jx-class! "jx-cow-itr" "java.util.concurrent.CopyOnWriteArrayList$COWIterator" '("java.util.ListIterator"))
(register-host-methods! "jx-cow-itr"
  (list (cons "hasNext" (lambda (self) (fx<? (cowi-i self) (vector-length (cowi-v self)))))
        (cons "hasPrevious" (lambda (self) (fx>? (cowi-i self) 0)))
        (cons "next" (lambda (self) (let ((i (cowi-i self)))
                                      (unless (fx<? i (vector-length (cowi-v self))) (throw-jvm 'NoSuchElementException jolt-nil))
                                      (cowi-i! self (fx+ i 1)) (vector-ref (cowi-v self) i))))
        (cons "previous" (lambda (self) (let ((i (fx- (cowi-i self) 1)))
                                          (when (fx<? i 0) (throw-jvm 'NoSuchElementException jolt-nil))
                                          (cowi-i! self i) (vector-ref (cowi-v self) i))))
        (cons "nextIndex" (lambda (self) (->num (cowi-i self))))
        (cons "previousIndex" (lambda (self) (->num (fx- (cowi-i self) 1))))
        (cons "remove" (lambda (self) (jx-uoe))) (cons "set" (lambda (self x) (jx-uoe))) (cons "add" (lambda (self x) (jx-uoe)))
        (cons "forEachRemaining" (lambda (self f)
                                   (let loop () (when (fx<? (cowi-i self) (vector-length (cowi-v self)))
                                                  (let ((x (vector-ref (cowi-v self) (cowi-i self))))
                                                    (cowi-i! self (fx+ 1 (cowi-i self))) (jolt-fi-call f "accept" x) (loop))))
                                   jolt-nil))))
(jx-register! "jx-cow-itr" 'iter (lambda (it) (list-tail (vector->list (cowi-v it)) (cowi-i it))) #f #f #f)
;; COWSubList: a window onto the list, which a write to the list from outside it
;; invalidates (ConcurrentModificationException), as the JDK's. #(list offset size expected-vector)
(define (cows-l s) (vector-ref (jhost-state s) 0))
(define (cows-off s) (vector-ref (jhost-state s) 1))
(define (cows-n s) (vector-ref (jhost-state s) 2))
(define (cows-check! s) (unless (eq? (cow-vec (cows-l s)) (vector-ref (jhost-state s) 3)) (throw-jvm 'ConcurrentModificationException jolt-nil)))
(define (cows-resync! s dn) (vector-set! (jhost-state s) 2 (fx+ (cows-n s) dn)) (vector-set! (jhost-state s) 3 (cow-vec (cows-l s))))
(define (cows-elems s) (cows-check! s) (let ((v (cow-vec (cows-l s)))) (let loop ((i (fx- (cows-n s) 1)) (acc '())) (if (fx<? i 0) acc (loop (fx- i 1) (cons (vector-ref v (fx+ (cows-off s) i)) acc))))))
(define (cows-locked s thunk) (with-cow (cows-l s) (cows-check! s) (thunk)))
;; every element is asked about with no lock held, and none goes if the list was written
;; meanwhile
(define (cows-remove-if! s doomed?)
  (cows-check! s)
  (let* ((v (cow-vec (cows-l s))) (new (cow-without v (cows-off s) (fx+ (cows-off s) (cows-n s)) doomed?)))
    (cows-locked s
      (lambda ()
        (and new
             (begin (cow-publish! (cows-l s) new)
                    (cows-resync! s (fx- (vector-length new) (vector-length v)))
                    #t))))))
(jx-class! "jx-cow-sublist" "java.util.concurrent.CopyOnWriteArrayList$COWSubList" '("java.util.List" "java.util.RandomAccess"))
(register-host-methods! "jx-cow-sublist"
  (list (cons "size" (lambda (self) (cows-check! self) (->num (cows-n self))))
        (cons "removeIf" (lambda (self p) (when (jolt-nil? p) (jx-npe)) (cows-remove-if! self (lambda (x) (jolt-fi-call p "test" x)))))
        (cons "removeAll" (lambda (self c) (jutil-need-coll c) (cows-remove-if! self (cd-asker c))))
        (cons "retainAll" (lambda (self c) (jutil-need-coll c) (cows-remove-if! self (cd-lacks c))))
        (cons "get" (lambda (self i) (cows-check! self) (let ((i (jnum->exact i))) (cow-index! i (cows-n self)) (vector-ref (cow-vec (cows-l self)) (fx+ (cows-off self) i)))))
        (cons "set" (lambda (self i x) (cows-locked self (lambda () (let ((i (jnum->exact i))) (cow-index! i (cows-n self))
                                                                       (let ((old (jx-call (cows-l self) "set" (list (->num (fx+ (cows-off self) i)) x)))) (cows-resync! self 0) old))))))
        (cons "add" (case-lambda
                      ((self x) (cows-locked self (lambda () (jx-call (cows-l self) "add" (list (->num (fx+ (cows-off self) (cows-n self))) x)) (cows-resync! self 1) #t)))
                      ((self i x) (cows-locked self (lambda () (let ((i (jnum->exact i))) (cow-add-index! i (cows-n self))
                                                                 (jx-call (cows-l self) "add" (list (->num (fx+ (cows-off self) i)) x)) (cows-resync! self 1) jolt-nil))))))
        (cons "remove(int)" (lambda (self i)
                              (cows-locked self
                                (lambda ()
                                  (cow-index! i (cows-n self))
                                  (let ((old (cd-remove-at (cows-l self) (fx+ (cows-off self) i)))) (cows-resync! self -1) old)))))
        (cons "remove" (lambda (self x)
                         (cows-locked self
                           (lambda ()
                             (let ((i (cow-index-of (cow-vec (cows-l self)) x (cows-off self) (fx+ (cows-off self) (cows-n self)))))
                               (and (fx>=? i 0) (begin (cd-remove-at (cows-l self) i) (cows-resync! self -1) #t)))))))
        (cons "clear" (lambda (self) (cows-locked self (lambda () (let loop () (when (fx>? (cows-n self) 0) (cd-remove-at (cows-l self) (cows-off self)) (cows-resync! self -1) (loop))))) jolt-nil))
        (cons "iterator" (lambda (self) (make-jhost "jx-cow-sublist-itr" (vector (list->vector (cows-elems self)) 0))))))
(jx-register! "jx-cow-sublist" 'ralist cows-elems (lambda (s) (cows-check! s) (cows-n s)) #f #f)
(jx-class! "jx-cow-sublist-itr" "java.util.concurrent.CopyOnWriteArrayList$COWSubListIterator" '("java.util.ListIterator"))
(register-host-methods! "jx-cow-sublist-itr" (host-method-entries "jx-cow-itr"))
(jx-register! "jx-cow-sublist-itr" 'iter (lambda (it) (list-tail (vector->list (cowi-v it)) (cowi-i it))) #f #f #f)
;; CopyOnWriteArraySet: a CopyOnWriteArrayList in which add is addIfAbsent.
(define cow-set-methods
  (jutil-fn-rows (list
    (cons "size" (lambda (self) (->num (cow-n self))))
    (cons "isEmpty" (lambda (self) (fx=? 0 (cow-n self))))
    (cons "contains" (lambda (self x) (let ((v (cow-vec self))) (fx>=? (cow-index-of v x 0 (vector-length v)) 0))))
    (cons "add" (lambda (self x) (cow-add-if-absent! self x)))
    (cons "addAll" (lambda (self c)
                     (let ((xs (jutil-arg-elems c)))
                       (with-cow self
                         (let* ((v (cow-vec self))
                                (new (fold-left (lambda (acc x) (if (or (fx>=? (cow-index-of v x 0 (vector-length v)) 0) (exists (lambda (y) (objects-equals? x y)) acc)) acc (append acc (list x)))) '() xs)))
                           (unless (null? new) (cow-publish! self (cow-insert v (vector-length v) new)))
                           (pair? new))))))
    (cons "remove" cow-remove-element)
    (cons "clear" (lambda (self) (with-cow self (cow-publish! self (vector))) jolt-nil))
    (cons "removeIf" (lambda (self f) (cow-remove-if! self (lambda (x) (jolt-fi-call f "test" x)))))
    (cons "removeAll" (lambda (self c) (jutil-need-coll c) (cow-remove-if! self (cd-asker c))))
    (cons "retainAll" (lambda (self c) (jutil-need-coll c) (cow-remove-if! self (cd-lacks c))))
    (cons "containsAll" (lambda (self c) (let ((v (cow-vec self))) (for-all (lambda (x) (fx>=? (cow-index-of v x 0 (vector-length v)) 0)) (jutil-arg-elems c)))))
    (cons "forEach" (lambda (self f) (vector-for-each (lambda (x) (jolt-fi-call f "accept" x)) (cow-vec self)) jolt-nil))
    (cons "toArray" (jxc-to-array cow-list))
    (cons "iterator" (lambda (self) (make-jhost "jx-cow-itr" (vector (cow-vec self) 0)))))))
(jx-class! "jx-cow-set" "java.util.concurrent.CopyOnWriteArraySet" '("java.util.AbstractSet" "java.io.Serializable"))
(register-host-methods! "jx-cow-set" cow-set-methods)
(jx-register! "jx-cow-set" 'set cow-list cow-n
              (lambda (s x) (let ((v (cow-vec s))) (fx>=? (cow-index-of v x 0 (vector-length v)) 0))) #f)
(define (cow-dedupe xs) (reverse (fold-left (lambda (acc x) (if (exists (lambda (y) (objects-equals? x y)) acc) acc (cons x acc))) '() xs)))
(register-class-ctor! "java.util.concurrent.CopyOnWriteArraySet"
  (case-lambda (() (make-jx-cow "jx-cow-set" '())) 
               ((c) (make-jx-cow "jx-cow-set"
                      (cow-dedupe (ctor-only-collection-elems "java.util.concurrent.CopyOnWriteArraySet" c))))))
(register-class-ctor! "CopyOnWriteArraySet" (lookup-class class-ctors-tbl "java.util.concurrent.CopyOnWriteArraySet"))

;; ======================================================================================
;; ConcurrentSkipListMap and ConcurrentSkipListSet
;; ======================================================================================
;; tree-map.ss's TreeMap with a monitor in its root (tmr-concurrent?): the same
;; persistent tree, views and navigation, under the JDK's classes. A write — a
;; put, a remove, an iterator's remove, and the read and write of a putIfAbsent or a
;; pollFirstEntry together — holds the root's monitor and publishes the new tree with
;; one store behind a release fence; a read takes the published tree with no lock
;; (tools/cow-publish-model.pl). A function the caller passes (compute, merge,
;; removeIf, …) runs with no lock held, for it may wait for a thread that writes the
;; map: its answer goes in only while the mapping it was made from is still there, and
;; else it is asked again. Iteration walks a snapshot, which the JDK's weak consistency
;; allows, and hands out AbstractMap$SimpleImmutableEntry snapshots, as the JDK's
;; iterators do. Nil keys, values and arguments are NullPointerException.
;;
;; Each tree-map.ss tag has a tag here; a call strips it back to the tree-map.ss
;; tag (same state vector), runs that method, and gives what comes back — a view,
;; an iterator, an entry — this file's tag in turn.
(define cs-tag-table
  '(("treemap" "jx-cslm" "ConcurrentSkipListMap" root)
    ("treemap-asc-sub" "jx-cslm-sub" "ConcurrentSkipListMap$SubMap" view)
    ("treemap-desc-sub" "jx-cslm-dsub" "ConcurrentSkipListMap$SubMap" view)
    ("treeset" "jx-csls" "ConcurrentSkipListSet" root)
    ("treemap-keyset" "jx-cslm-keyset" "ConcurrentSkipListMap$KeySet" view)
    ("treemap-values" "jx-cslm-values" "ConcurrentSkipListMap$Values" view)
    ("treemap-submap-values" "jx-cslm-subvalues" "ConcurrentSkipListMap$Values" view)
    ("treemap-entryset" "jx-cslm-entryset" "ConcurrentSkipListMap$EntrySet" view)
    ("treemap-asc-entryset" "jx-cslm-subentryset" "ConcurrentSkipListMap$EntrySet" view)
    ("treemap-desc-entryset" "jx-cslm-dsubentryset" "ConcurrentSkipListMap$EntrySet" view)
    ("treemap-entry-iterator" "jx-cslm-entry-itr" "ConcurrentSkipListMap$EntryIterator" iter)
    ("treemap-key-iterator" "jx-cslm-key-itr" "ConcurrentSkipListMap$KeyIterator" iter)
    ("treemap-value-iterator" "jx-cslm-value-itr" "ConcurrentSkipListMap$ValueIterator" iter)
    ("treemap-submap-entry-iterator" "jx-cslm-sub-entry-itr" "ConcurrentSkipListMap$SubMap$SubMapEntryIterator" iter)
    ("treemap-submap-key-iterator" "jx-cslm-sub-key-itr" "ConcurrentSkipListMap$SubMap$SubMapKeyIterator" iter)
    ("treemap-desc-submap-entry-iterator" "jx-cslm-dsub-entry-itr" "ConcurrentSkipListMap$SubMap$SubMapEntryIterator" iter)
    ("treemap-desc-submap-key-iterator" "jx-cslm-dsub-key-itr" "ConcurrentSkipListMap$SubMap$SubMapKeyIterator" iter)
    ("treemap-submap-value-iterator" "jx-cslm-sub-value-itr" "ConcurrentSkipListMap$SubMap$SubMapValueIterator" iter)))
(define cs-by-base (make-hashtable string-hash string=?))
(define cs-to-base (make-hashtable string-hash string=?))
(for-each (lambda (r) (hashtable-set! cs-by-base (car r) (cadr r)) (hashtable-set! cs-to-base (cadr r) (car r))) cs-tag-table)
(define (cs-base x) (make-jhost (hashtable-ref cs-to-base (jhost-tag x) #f) (jhost-state x)))
(define (cs-snapshot-entry e)
  (make-jhost "immutable-entry" (vector (vector-ref (jhost-state e) 1) (tm-live-entry-value e))))
(define (cs-out r)
  (if (jhost? r)
      (let ((t (jhost-tag r)))
        (cond ((hashtable-ref cs-by-base t #f) => (lambda (cs) (make-jhost cs (jhost-state r))))
              ((string=? t "treemap-entry") (cs-snapshot-entry r))
              (else r)))
      r))
(define (cs-root x) (vector-ref (jhost-state x) 0))
;; the methods that read the tree and then write it in one step
(define cs-atomic '("putIfAbsent" "pollFirstEntry" "pollLastEntry" "pollFirst" "pollLast" "removeFirst" "removeLast"))
(define (cs-atomically v thunk) (jolt-call-with-monitor (vector-ref (v-root v) 4) thunk))
;; K's mapping from OLD, the value a read answered (tm-absent for none), to NEW, or
;; out of the map when NEW is tm-absent. #f when it is another by now.
(define (cs-swap! v k old new)
  (cs-atomically v
    (lambda ()
      (and (eq? (v-ref v k) old)
           (begin (if (eq? new tm-absent) (v-remove! v k) (v-put! v k new)) #t)))))
;; the same while the value there equals OLD
(define (cs-swap-equal! v k old new)
  (let loop ()
    (let ((cur (v-ref v k)))
      (and (not (eq? cur tm-absent))
           (objects-equals? old cur)
           (or (cs-swap! v k cur new) (loop))))))
;; what (ASK value) answers in place of the value, nil for no mapping on both sides
(define (cs-recompute! v k ask)
  (let loop ()
    (let* ((old (v-ref v k)) (none? (eq? old tm-absent)) (new (ask (if none? jolt-nil old))))
      (cond ((and none? (jolt-nil? new)) new)
            ((cs-swap! v k old (if (jolt-nil? new) tm-absent new)) new)
            (else (loop))))))
(define (cs-of-value f) (lambda (old) (if (jolt-nil? old) old (f old))))
(define cs-map-methods
  (list
    (cons "computeIfAbsent" (lambda (v k f)
                              (let ((old (v-get v k)))
                                (if (jolt-nil? old)
                                    (let ((new (jolt-fi-call f "apply" k)))
                                      (if (or (jolt-nil? new) (cs-swap! v k tm-absent new)) new (v-get v k)))
                                    old))))
    (cons "computeIfPresent" (lambda (v k f) (cs-recompute! v k (cs-of-value (lambda (old) (jolt-fi-call f "apply" k old))))))
    (cons "compute" (lambda (v k f) (cs-recompute! v k (lambda (old) (jolt-fi-call f "apply" k old)))))
    (cons "merge" (lambda (v k val f)
                    (cs-recompute! v k (lambda (old) (if (jolt-nil? old) val (jolt-fi-call f "apply" old val))))))
    (cons "replaceAll" (lambda (v f)
                         (for-each (lambda (k)
                                     (cs-recompute! v k (cs-of-value (lambda (old)
                                                                       (let ((new (jolt-fi-call f "apply" k old)))
                                                                         (if (jolt-nil? new) (jx-npe) new))))))
                                   (v-keys v))
                         jolt-nil))
    (cons "remove" (case-lambda
                     ((v k) (v-remove! v k))
                     ((v k old) (cs-swap-equal! v k old tm-absent))))
    ;; a sub-map refuses a key outside its range, as its put does
    (cons "replace" (case-lambda
                      ((v k new)
                       (cs-check-range v k)
                       (cs-atomically v (lambda () (if (v-contains? v k) (v-put! v k new) jolt-nil))))
                      ((v k old new) (cs-check-range v k) (cs-swap-equal! v k old new))))))
(define (cs-check-range v k)
  (unless (v-in-range? v k) (throw-jvm 'IllegalArgumentException "key out of range")))
;; removeIf over the values or the entries, each taken out if its value is still the
;; one the predicate saw
(define (cs-remove-if of-entry)
  (cons "removeIf"
        (lambda (v p)
          (fold-left (lambda (gone? k)
                       (let ((x (v-ref v k)))
                         (or (and (not (eq? x tm-absent))
                                  (jolt-truthy? (jolt-fi-call p "test" (of-entry k x)))
                                  (cs-swap-equal! v k x tm-absent))
                             gone?)))
                     #f (v-keys v)))))
(define (cs-entry-of k x) (make-jhost "immutable-entry" (vector k x)))
;; the methods written here in place of the BASE tag's own
(define (cs-own-methods base)
  (cond ((member base tm-map-tags) cs-map-methods)
        ((member base tm-values-tags) (list (cs-remove-if (lambda (k x) x))))
        ((member base tm-entryset-tags) (list (cs-remove-if cs-entry-of)))
        (else '())))
(define (cs-check-args! name args)
  (cond ((string=? name "equals") #f)
        ;; remove(key, value): a nil value matches nothing, and is not an error
        ((and (string=? name "remove") (pair? (cdr args)))
         (when (jolt-nil? (car args)) (jx-npe)))
        ((string=? name "getOrDefault") (when (jolt-nil? (car args)) (jx-npe)))
        (else (for-each (lambda (a) (when (jolt-nil? a) (jx-npe))) args))))
(define (cs-wrap kind name proc)
  (host-arity-like proc
    (if (eq? kind 'iter)
        (lambda (self . args) (cs-out (apply proc (cs-base self) args)))
        (lambda (self . args)
          (cs-check-args! name args)
          (let ((v (cs-base self)))
            (cs-out (if (member name cs-atomic)
                        (cs-atomically v (lambda () (apply proc v args)))
                        (apply proc v args))))))))
(define (cs-new-root cmp)
  ;; a TreeMap root with the lock in a fifth slot (tmr-concurrent?)
  (let ((r (tm-make-root cmp))) (vector (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) 0 (make-monitor))))
(define (make-cs tag root) (make-jhost tag (vector root tm-unbounded #f tm-unbounded #f #f #f)))
;; the same persistent tree under a root of its own, or a copy of a part of one
(define (cs-clone x)
  (if (tm-whole? (cs-base x))
      (let ((r (cs-root x))) (make-cs (jhost-tag x) (vector (tmr-sm r) (tmr-cmp-obj r) (tmr-cmpf r) 0 (make-monitor))))
      (csls-of-sorted-set x)))
(for-each
  (lambda (r)
    (let ((base (car r)) (tag (cadr r)) (kind (cadddr r)))
      (jx-class! tag (string-append "java.util.concurrent." (caddr r)))
      (register-host-methods! tag
        (append
          (map (lambda (m) (cons (car m) (cs-wrap kind (car m) (cdr m))))
               (let ((own (cs-own-methods base)))
                 (append own (filter (lambda (m) (not (or (string=? (car m) "clone") (assoc (car m) own))))
                                     (host-method-entries base)))))
          (if (eq? kind 'root) (list (cons "clone" cs-clone)) '())))))
  cs-tag-table)
;; what the rest of the runtime sees: = / hash / str / seq / count / get / contains?
;; (v-size reads the state vector alone, so it needs no tree-map.ss tag)
(define (cs-base-call f) (lambda (x . args) (apply f (cs-base x) args)))
;; (seq x) walks the tree it was made from, handing out (of key value)
(define (cs-walks! tag of) (register-jutil-walk! tag (lambda (x) (v-walk (cs-base x) of))))
(for-each
  (lambda (r)
    (let* ((base (car r)) (tag (cadr r)) (kind (cadddr r)))
      (cond
        ((eq? kind 'iter)
         (jx-register! tag 'iter (lambda (it) (map cs-out (tmi-left it))) #f #f #f))
        ((member base tm-map-tags)
         ;; seq / first / reduce hand out the JDK's SimpleImmutableEntry snapshots
         (jx-register! tag 'map (lambda (m) (map tm-snapshot-entry (v-entries (cs-base m)))) v-size (cs-base-call v-contains?)
                       (lambda (m k d) (let ((x (v-ref (cs-base m) k))) (if (eq? x tm-absent) d x))))
         (cs-walks! tag cs-entry-of))
        ((member base tm-set-tags)
         (jx-register! tag 'set (cs-base-call v-keys) v-size (cs-base-call v-contains?) #f)
         (cs-walks! tag (lambda (k x) k)))
        ((member base tm-entryset-tags)
         (jx-register! tag 'entries (lambda (v) (map tm-snapshot-entry (v-entries (cs-base v))))
                       v-size (cs-base-call tm-entry-in?) #f)
         (cs-walks! tag cs-entry-of))
        (else
         (jx-register! tag 'coll (lambda (v) (map e-val (v-entries (cs-base v)))) v-size #f #f)
         (cs-walks! tag (lambda (k x) x))))))
  cs-tag-table)
(jch-register-supers! "java.util.concurrent.ConcurrentMap" '("java.util.Map"))
(jch-register-supers! "java.util.concurrent.ConcurrentNavigableMap" '("java.util.concurrent.ConcurrentMap" "java.util.NavigableMap"))
(jch-register-supers! "java.util.concurrent.ConcurrentSkipListMap"
  '("java.util.AbstractMap" "java.util.concurrent.ConcurrentNavigableMap" "java.lang.Cloneable" "java.io.Serializable"))
(jch-register-supers! "java.util.concurrent.ConcurrentSkipListMap$SubMap"
  '("java.util.AbstractMap" "java.util.concurrent.ConcurrentNavigableMap" "java.io.Serializable"))
(jch-register-supers! "java.util.concurrent.ConcurrentSkipListMap$KeySet" '("java.util.AbstractSet" "java.util.NavigableSet"))
(jch-register-supers! "java.util.concurrent.ConcurrentSkipListMap$Values" '("java.util.AbstractCollection"))
(jch-register-supers! "java.util.concurrent.ConcurrentSkipListMap$EntrySet" '("java.util.AbstractSet"))
(jch-register-supers! "java.util.concurrent.ConcurrentSkipListSet"
  '("java.util.AbstractSet" "java.util.NavigableSet" "java.lang.Cloneable" "java.io.Serializable"))
(for-each (lambda (c) (jch-register-supers! (string-append "java.util.concurrent." c) '("java.util.Iterator")))
          '("ConcurrentSkipListMap$EntryIterator" "ConcurrentSkipListMap$KeyIterator" "ConcurrentSkipListMap$ValueIterator"
            "ConcurrentSkipListMap$SubMap$SubMapEntryIterator" "ConcurrentSkipListMap$SubMap$SubMapKeyIterator"
            "ConcurrentSkipListMap$SubMap$SubMapValueIterator"))
(set! tm-publish-fence (lambda () (memory-order-release)))
(set! tm-root-write (lambda (r thunk) (jolt-call-with-monitor (vector-ref r 4) thunk)))
(set! tm-foreign-view (lambda (x) (and (jhost? x) (hashtable-ref cs-to-base (jhost-tag x) #f) (cs-base x))))
;; As TreeMap's and TreeSet's (tree-map.ss): a sorted source keeps its comparator,
;; any other goes in under the natural order, and a call resolved by its
;; argument's type takes that overload.
(define (cslm-copy m cmp)
  (let ((r (cs-new-root cmp)))
    (for-each (lambda (e) (tmr-put! r (jolt-nth e 0) (jolt-nth e 1))) (jutil-map-arg-elems m))
    (make-cs "jx-cslm" r)))
(define (cslm-of-map m)
  (when (jolt-nil? m) (tm-ctor-npe "java.util.Map.entrySet()" "m"))
  (cslm-copy m jolt-nil))
(define (cslm-of-sorted-map m)
  (when (jolt-nil? m) (tm-ctor-npe "java.util.SortedMap.comparator()" "m"))
  (cslm-copy m (jx-call m "comparator" '())))
(register-class-ctor! "java.util.concurrent.ConcurrentSkipListMap"
  (case-lambda
    (() (make-cs "jx-cslm" (cs-new-root jolt-nil)))
    ((x) (cond ((jolt-nil? x) (cslm-of-map x))
               ((tm-is? tm-sorted-map-sym x) (cslm-of-sorted-map x))
               ((ctor-map? x) (cslm-of-map x))
               ((jolt-comparator? x) (make-cs "jx-cslm" (cs-new-root x)))
               (else (tm-ctor-arg-error "java.util.concurrent.ConcurrentSkipListMap"))))))
(register-class-ctor! "ConcurrentSkipListMap" (lookup-class class-ctors-tbl "java.util.concurrent.ConcurrentSkipListMap"))
(register-class-statics! "java.util.concurrent.ConcurrentSkipListMap"
  (list (cons (ctor-member '("java.util.Comparator")) (lambda (c) (make-cs "jx-cslm" (cs-new-root c))))
        (cons (ctor-member '("java.util.Map")) (lambda (m) (cslm-of-map m)))
        (cons (ctor-member '("java.util.SortedMap")) (lambda (m) (cslm-of-sorted-map m)))))
(define (csls-copy c cmp)
  (let ((r (cs-new-root cmp)))
    (for-each (lambda (k) (when (jolt-nil? k) (jx-npe)) (tmr-put-raw! r k #t)) (jxc-elems c))
    (make-cs "jx-csls" r)))
(define (csls-of-collection c)
  (when (jolt-nil? c) (tm-ctor-npe "java.util.Collection.iterator()" "c"))
  (csls-copy c jolt-nil))
(define (csls-of-sorted-set s)
  (when (jolt-nil? s) (tm-ctor-npe "java.util.SortedSet.comparator()" "s"))
  (csls-copy s (jx-call s "comparator" '())))
(register-class-ctor! "java.util.concurrent.ConcurrentSkipListSet"
  (case-lambda
    (() (make-cs "jx-csls" (cs-new-root jolt-nil)))
    ((x) (cond ((or (jolt-nil? x) (tm-is? tm-sorted-set-sym x)) (csls-of-sorted-set x))
               ((ctor-collection? x) (csls-of-collection x))
               ((jolt-comparator? x) (make-cs "jx-csls" (cs-new-root x)))
               (else (tm-ctor-arg-error "java.util.concurrent.ConcurrentSkipListSet"))))))
(register-class-statics! "java.util.concurrent.ConcurrentSkipListSet"
  (list (cons (ctor-member '("java.util.Comparator")) (lambda (c) (make-cs "jx-csls" (cs-new-root c))))
        (cons (ctor-member '("java.util.Collection")) (lambda (c) (csls-of-collection c)))
        (cons (ctor-member '("java.util.SortedSet")) (lambda (s) (csls-of-sorted-set s)))))
(register-class-ctor! "ConcurrentSkipListSet" (lookup-class class-ctors-tbl "java.util.concurrent.ConcurrentSkipListSet"))

;; ---- what jutil-coll-views.ss registers on these classes' tags -------------------
;; Its views override the classes' own members, so they register here, after them:
;; this file loads on first reference (lazy-shims.ss), the views file with the
;; boot. Moved from jutil-coll-views.ss with the split (#1517); the helpers they
;; call (spl-*, jx-reversed-by, seq-view-methods) stay there.
(for-each (lambda (t) (register-host-methods! t seq-view-methods)) '("jx-cslm" "jx-cslm-sub" "jx-cslm-dsub"))
(register-host-methods! "jx-cow-list" (jx-reversed-by "jx-cow-reversed"))
(for-each (lambda (r) (register-host-methods! (car r) (list (cons "spliterator" (cdr r)))))
  (list
    ;; a copy-on-write collection's is a snapshot of the array at creation
    (cons "jx-cow-list" (spl-snapshot-of "java.util.Spliterators$ArraySpliterator" (fxior spl-OSS spl-IMMUTABLE)))
    (cons "jx-cow-set" (spl-snapshot-of "java.util.Spliterators$ArraySpliterator" (fxior spl-SIZED spl-SUBSIZED spl-IMMUTABLE spl-DISTINCT)))
    (cons "jx-clq" (lambda (self) (make-iter-spl "java.util.concurrent.ConcurrentLinkedQueue$CLQSpliterator"
                                                 (fxior spl-ORDERED spl-NONNULL spl-CONCURRENT) (spl-it self) spl-long-max)))
    (cons "jx-cld" (lambda (self) (make-iter-spl "java.util.concurrent.ConcurrentLinkedDeque$CLDSpliterator"
                                                 (fxior spl-ORDERED spl-NONNULL spl-CONCURRENT) (spl-it self) spl-long-max)))
    (cons "jx-csls" (lambda (self) (make-vec-spl "java.util.concurrent.ConcurrentSkipListMap$KeySpliterator"
                                                 (fxior spl-DISTINCT spl-SORTED spl-ORDERED spl-NONNULL spl-CONCURRENT)
                                                 (jxc-elems self) (jx-call self "comparator" '()))))
    (cons "jx-cslm-keyset" (lambda (self) (make-vec-spl "java.util.concurrent.ConcurrentSkipListMap$KeySpliterator"
                                                        (fxior spl-DISTINCT spl-SORTED spl-ORDERED spl-NONNULL spl-CONCURRENT)
                                                        (jxc-elems self) (jx-call self "comparator" '()))))
    (cons "jx-cslm-values" (spl-vec-of "java.util.concurrent.ConcurrentSkipListMap$ValueSpliterator"
                                       (fxior spl-ORDERED spl-NONNULL spl-CONCURRENT)))
    (cons "jx-cslm-entryset" (lambda (self) (make-vec-spl "java.util.concurrent.ConcurrentSkipListMap$EntrySpliterator"
                                                          (fxior spl-DISTINCT spl-SORTED spl-ORDERED spl-NONNULL spl-CONCURRENT)
                                                          (jxc-elems self) (spl-entry-cmp (tmr-cmp-obj (cs-root self))))))
    (cons "jx-priority-queue" (spl-vec-of "java.util.PriorityQueue$PriorityQueueSpliterator" (fxior spl-SIZED spl-SUBSIZED spl-NONNULL)))
    (cons "jx-vector" (lambda (self) (make-live-spl "java.util.Vector$VectorSpliterator" spl-OSS self)))
    (cons "jx-stack" (lambda (self) (make-live-spl "java.util.Vector$VectorSpliterator" spl-OSS self)))))

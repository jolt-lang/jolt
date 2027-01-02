;; host-static-classes.ss — instantiable host object classes: ArrayList, HashMap,
;; the String/Reader/Writer/Tokenizer shims, BigInteger/MapEntry ctors, and URL
;; codecs. Holds the tagged-table method dispatch (the (.method ...) arm on a jhost)
;; and the pluggable instance? hook. Loaded after host-static-methods.ss; the
;; `Class/member` static methods live there, the registry core in host-static.ss.

;; ---- java.util.ArrayList ----------------------------------------------------
;; A mutable list backed by a growable Scheme vector. State is #(backing count);
;; .add amortizes O(1) and .get is O(1) (a list backing made both O(n)). medley's
;; stateful transducers (window / partition-between) build one with .add / .size /
;; .toArray / .clear / .remove. (ArrayList.) | (ArrayList. n) | (ArrayList. coll).
;; State: #(backing-vector count head). Logical index i lives at physical
;; head+i. The head offset makes FRONT operations O(1) — removeFirst/poll/pop
;; advance head, addFirst/push retreat into head slack — where shifting the
;; whole vector made the standard deque worklist idiom (.poll + .add, or
;; tools.reader's .remove(0) on its pending-splice LinkedList) O(n^2). When an
;; append finds the physical end full it compacts into the head slack if that
;; is at least half the buffer (each compacted element was paid for by a prior
;; front-removal, so appends stay amortized O(1)), and grows otherwise.
;;
;; Slot 3 is the modCount, as AbstractList's: every structural change (an add,
;; an insert, a remove, a clear) bumps it, and an iterator, a listIterator, a
;; subList and a spliterator each remember the count they started from and
;; raise ConcurrentModificationException when it has moved (tools/failfast-model.pl
;; checks the protocol). A set is no structural change and does not bump. A
;; list restored from an image written before the slot has three slots: it reads
;; as count 0 and gains the slot on its first bump.
(define al-min-cap 8)
(define (al-mc self)
  (let ((st (jhost-state self))) (if (fx>? (vector-length st) 3) (vector-ref st 3) 0)))
(define-syntax al-bump!
  ;; inline: every add and remove pays it
  (syntax-rules ()
    ((_ self) (let ((st (jhost-state self)))
                (if (fx>? (vector-length st) 3)
                    (vector-set! st 3 (fxand (fx+ (vector-ref st 3) 1) #x3fffffff))
                    (al-upgrade-mc! self))))))
(define (al-upgrade-mc! self)
  (let ((st (jhost-state self)))
    (jhost-state-set! self (vector (vector-ref st 0) (vector-ref st 1) (vector-ref st 2) 1))))
;; The backing vector. A LinkedList changed through its iterator holds a pair there
;; instead, (vector . (at . len)): LEN free slots before element AT, so that a walk
;; adding or removing as it goes moves each element once and not the tail for every
;; change. The iterator reads around the gap (al-gap-index); for anything else it is
;; closed here, into a new vector, so that threads which only read the list may do it
;; at once. The elements before the gap keep their slots, so the head does not move.
(define-syntax al-st-vec
  (syntax-rules ()
    ((_ st) (let ((v (vector-ref st 0))) (if (pair? v) (al-close-gap! st v) v)))))
(define (al-vec self) (al-st-vec (jhost-state self)))
(define (al-close-gap! st g)
  (let* ((v (car g)) (h (vector-ref st 2)) (at (fx+ h (cadr g))) (len (cddr g)) (end (fx+ h (vector-ref st 1)))
         (nv (make-vector (vector-length v) jolt-nil)))
    (do ((k h (fx+ k 1))) ((fx=? k at)) (vector-set! nv k (vector-ref v k)))
    (do ((k at (fx+ k 1))) ((fx=? k end)) (vector-set! nv k (vector-ref v (fx+ k len))))
    (vector-set! st 0 nv)
    nv))
(define (al-gap-index st g i)
  (fx+ (vector-ref st 2) i (if (fx>=? i (cadr g)) (cddr g) 0)))
(define (al-gap-ref st i)
  (let ((g (vector-ref st 0)))
    (if (pair? g)
        (vector-ref (car g) (al-gap-index st g i))
        (vector-ref g (fx+ (vector-ref st 2) i)))))
(define (al-gap-set! st i x)
  (let ((g (vector-ref st 0)))
    (if (pair? g)
        (vector-set! (car g) (al-gap-index st g i) x)
        (vector-set! g (fx+ (vector-ref st 2) i) x))))
;; the gap to element I; its slots stay nil, so they hold nothing alive
(define (al-move-gap! st g i)
  (let ((v (car g)) (h (vector-ref st 2)) (at (cadr g)) (len (cddr g)))
    (unless (fx=? len 0)
      (do ((k at (fx+ k 1))) ((fx>=? k i))
        (vector-set! v (fx+ h k) (vector-ref v (fx+ h k len)))
        (vector-set! v (fx+ h k len) jolt-nil))
      (do ((k (fx- at 1) (fx- k 1))) ((fx<? k i))
        (vector-set! v (fx+ h k len) (vector-ref v (fx+ h k)))
        (vector-set! v (fx+ h k) jolt-nil)))
    (set-car! (cdr g) i)))
;; Is a change at I made through the gap? In a short tail moving it is cheaper.
(define (al-gap-at? self i)
  (or (pair? (vector-ref (jhost-state self) 0))
      (and (al-linked? self) (fx>? i 0) (fx>? (fx- (al-cnt self) i) 64))))
(define (al-gap-remove! self i)
  (al-bump! self)
  (let* ((st (jhost-state self)) (g0 (vector-ref st 0)) (g (if (pair? g0) g0 (cons g0 (cons i 0)))))
    (al-move-gap! st g i)
    (vector-set! (car g) (fx+ (vector-ref st 2) i (cddr g)) jolt-nil)
    (set-cdr! (cdr g) (fx+ (cddr g) 1))
    (vector-set! st 1 (fx- (vector-ref st 1) 1))
    (vector-set! st 0 g)))
(define (al-gap-insert! self i x)
  (al-bump! self)
  (let* ((st (jhost-state self)) (g0 (vector-ref st 0)) (n (vector-ref st 1))
         (g (if (and (pair? g0) (fx>? (cddr g0) 0))
                (begin (al-move-gap! st g0 i) g0)
                ;; none, or it is full: a new vector with room for half as many again
                (let* ((v (al-st-vec st)) (h (vector-ref st 2)) (room (fx+ al-min-cap (fxsrl n 1)))
                       (nv (make-vector (fx+ n room) jolt-nil)))
                  (do ((k 0 (fx+ k 1))) ((fx=? k i)) (vector-set! nv k (vector-ref v (fx+ h k))))
                  (do ((k i (fx+ k 1))) ((fx=? k n)) (vector-set! nv (fx+ k room) (vector-ref v (fx+ h k))))
                  (vector-set! st 2 0)
                  (cons nv (cons i room))))))
    (vector-set! (car g) (fx+ (vector-ref st 2) i) x)
    (set-car! (cdr g) (fx+ i 1))
    (set-cdr! (cdr g) (fx- (cddr g) 1))
    (vector-set! st 1 (fx+ n 1))
    (vector-set! st 0 g)))
(define (al-cnt self) (vector-ref (jhost-state self) 1))
(define (al-cnt! self n) (vector-set! (jhost-state self) 1 n))
(define (al-head self) (vector-ref (jhost-state self) 2))
(define (al-head! self h) (vector-set! (jhost-state self) 2 h))
(define (al-ref self i) (vector-ref (al-vec self) (fx+ (al-head self) i)))
;; get/set past the end is an IndexOutOfBoundsException, never the buffer's
;; spare slot.
(define (al-check-index! self i)
  (unless (and (fixnum? i) (fx>=? i 0) (fx<? i (al-cnt self)))
    (let ((is (number->string i)) (n (number->string (al-cnt self))))
      (if (al-linked? self)
          (throw-jvm 'IndexOutOfBoundsException (string-append "Index: " is ", Size: " n))
          ;; Arrays.asList reads its array, whose refusal is the narrower class
          (throw-jvm (if (string=? (jhost-tag self) "arrays-aslist") 'ArrayIndexOutOfBoundsException 'IndexOutOfBoundsException)
                     (string-append "Index " is " out of bounds for length " n))))))
(define (al-set! self i x) (vector-set! (al-vec self) (fx+ (al-head self) i) x))
(define (make-arraylist xs)               ; xs: a Scheme list of initial elements
  (let* ((n (length xs)) (cap (fxmax al-min-cap n)) (v (make-vector cap jolt-nil)))
    (let loop ((i 0) (xs xs)) (when (pair? xs) (vector-set! v i (car xs)) (loop (fx+ i 1) (cdr xs))))
    (make-jhost "arraylist" (vector v n 0 0))))
;; room for one more element at the physical tail: compact into head slack or
;; grow (doubling), either way head returns to 0.
(define (al-ensure-tail! self)
  (let* ((v (al-vec self)) (n (al-cnt self)) (h (al-head self)))
    (when (fx=? (fx+ h n) (vector-length v))
      (if (fx>=? h n)
          (begin
            (do ((i 0 (fx+ i 1))) ((fx=? i n)) (vector-set! v i (vector-ref v (fx+ h i))))
            (do ((i n (fx+ i 1))) ((fx=? i (fx+ h n))) (vector-set! v i jolt-nil))
            (al-head! self 0))
          (let ((nv (make-vector (fxmax al-min-cap (fx* 2 (vector-length v))) jolt-nil)))
            (do ((i 0 (fx+ i 1))) ((fx=? i n)) (vector-set! nv i (vector-ref v (fx+ h i))))
            (vector-set! (jhost-state self) 0 nv)
            (al-head! self 0))))))
(define (al-push! self x)
  (al-bump! self)                       ; first: it may replace an old image's state
  ;; the state read once: an append with room is a store and a count
  (let* ((st (jhost-state self)) (v (al-st-vec st)) (n (vector-ref st 1))
         (i (fx+ (vector-ref st 2) n)))
    (if (fx<? i (vector-length v))
        (begin (vector-set! v i x) (vector-set! st 1 (fx+ n 1)))
        (begin
          (al-ensure-tail! self)
          (vector-set! (al-vec self) (fx+ (al-head self) n) x)
          (al-cnt! self (fx+ n 1))))))
;; Room before the first element, and as much after the last: a list only ever added
;; to at the front (a LinkedList used as a stack) moved every element for each add.
;; Both ends, or one worked at both would move them for every change of side.
(define (al-open-head! self)
  (let* ((v (al-vec self)) (n (al-cnt self)) (h (al-head self)) (room (fx+ n al-min-cap))
         (nv (make-vector (fx+ n (fx* 2 room)) jolt-nil)))
    (do ((k 0 (fx+ k 1))) ((fx=? k n)) (vector-set! nv (fx+ room k) (vector-ref v (fx+ h k))))
    (vector-set! (jhost-state self) 0 nv)
    (al-head! self room)))
(define (al-insert-at! self i x)
  (al-bump! self)
  (when (and (fx=? i 0) (fx=? (al-head self) 0) (fx>? (al-cnt self) al-min-cap)) (al-open-head! self))
  (let ((n (al-cnt self)) (h (al-head self)))
    (if (and (fx=? i 0) (fx>? h 0))
        (begin (al-head! self (fx- h 1))
               (vector-set! (al-vec self) (fx- h 1) x)
               (al-cnt! self (fx+ n 1)))
        (begin
          (al-ensure-tail! self)
          (let ((v (al-vec self)) (h (al-head self)))
            (let shift ((j (fx+ h n))) (when (fx>? j (fx+ h i)) (vector-set! v j (vector-ref v (fx- j 1))) (shift (fx- j 1))))
            (vector-set! v (fx+ h i) x) (al-cnt! self (fx+ n 1)))))))
(define (al-remove-at! self i)
  (al-bump! self)
  (let* ((st (jhost-state self)) (v (al-st-vec st)) (n (vector-ref st 1)) (h (vector-ref st 2)))
    (if (fx=? i 0)
        (begin (vector-set! v h jolt-nil)
               (vector-set! st 1 (fx- n 1))
               ;; empty resets head so a drained deque reuses the whole buffer
               (vector-set! st 2 (if (fx=? n 1) 0 (fx+ h 1))))
        (begin
          (let shift ((j (fx+ h i))) (when (fx<? j (fx+ h (fx- n 1))) (vector-set! v j (vector-ref v (fx+ j 1))) (shift (fx+ j 1))))
          (vector-set! v (fx+ h (fx- n 1)) jolt-nil) (vector-set! st 1 (fx- n 1))))))
(define (al->list self)                   ; the `count` live elements as a Scheme list
  (let ((v (al-vec self)) (h (al-head self)))
    (let loop ((i (fx- (al-cnt self) 1)) (acc '())) (if (fx<? i 0) acc (loop (fx- i 1) (cons (vector-ref v (fx+ h i)) acc))))))
;; Collection.toArray, both overloads, for any modeled collection that can hand
;; over its live elements in iteration order. Written against a LIST rather than
;; against ArrayList's backing vector because toArray is a Collection method, not
;; a List one: HashSet inherits exactly this contract and shares the code below,
;; and whatever is modeled next needs only its own element list. An argument that
;; is a function is Collection.toArray(IntFunction): toArray of the array it makes
;; for a length of 0.
(define (jcoll-to-array elems args)
  (let ((n (length elems)))
    (cond
      ((and (pair? args) (null? (cdr args))
            (or (rd-ifn? (car args))
                (rd-instance-of? "java.util.function.IntFunction" (car args))))
       (jcoll-to-array elems
         (list (jolt-checkcast "[Ljava.lang.Object;" (jolt-fi-call (car args) "apply" (->num 0))))))
      ;; Collection.toArray() returns a new Object[], never a Clojure vector.
      ((null? args)
       (make-jolt-array (list->vector elems) 'object))
      ((null? (cdr args))
       (let ((dst (car args)))
         (unless (and (jolt-array? dst)
                      (na-ref-kind? (jolt-array-kind dst)))
           (jolt-cast-throw dst "[Ljava.lang.Object;"))
         ;; an element the array's class cannot hold is ArrayStoreException
         (let ((cap (ja-len dst)) (kind (jolt-array-kind dst)))
           (when (string? kind)
             (for-each (lambda (x)
                         (unless (na-ref-storable? kind x)
                           (throw-jvm 'ArrayStoreException (jolt-class-label x))))
                       elems))
           (if (fx<? cap n)
               ;; toArray(T[]) answers an array of the argument's own runtime
               ;; type, so a too-small String[] is replaced by a String[].
               (make-jolt-array (list->vector elems) kind)
               (begin
                 (let fill ((i 0) (es elems))
                   (unless (null? es)
                     (ja-set! dst i (car es))
                     (fill (fx+ i 1) (cdr es))))
                 ;; The Java overload marks the logical end when the caller's
                 ;; destination has spare capacity; later cells stay untouched.
                 (when (fx>? cap n) (ja-set! dst n jolt-nil))
                 dst)))))
      (else
       (throw-jvm 'IllegalArgumentException
                  "Collection.toArray expects zero or one argument")))))
;; What the collection constructors take, by the parameter's type: a Collection,
;; a Map, or an int capacity. FIRST is the call the JDK makes on it first, which
;; a nil's NullPointerException names; anything else is no overload's argument.
(define (ctor-arg-check fqn x sym param first)
  (cond ((jolt-nil? x)
         (throw-jvm 'NullPointerException
                    (string-append "Cannot invoke \"" (symbol-t-name sym) "." first "()\" because \""
                                   param "\" is null")))
        ((jolt-truthy? (instance-check sym x)) x)
        (else (throw-no-ctor fqn))))
(define (ctor-collection-elems fqn x first)
  (unless (ctor-collection? x) (ctor-arg-check fqn x ctor-collection-sym "c" first))
  (seq->list (jolt-seq x)))
;; ...where that is the one overload with an argument, so another class is the cast's
(define (ctor-only-collection-elems fqn x)
  (if (or (jolt-nil? x) (ctor-collection? x))
      (ctor-collection-elems fqn x "toArray")
      (jolt-checkcast-fail x "java.util.Collection")))
(define (ctor-map fqn x)
  (if (ctor-map? x) x (ctor-arg-check fqn x ctor-map-sym "m" "size")))
;; does X go to an int parameter? (a double or a ratio does not)
(define (ctor-int-arg? x) (and (number? x) (exact? x) (integer? x)))
(define (ctor-capacity x what)
  (let ((n (if (and (fixnum? x) (fx<=? 0 x #x7FFFFFFF)) x (sr-int-arg x))))
    (when (< n 0)
      (throw-jvm 'IllegalArgumentException (string-append "Illegal " what ": " (number->string n))))
    n))
;; (capacity), (capacity loadFactor): the hash classes check both and size
;; nothing by them here.
(define (hash-ctor-sizes fqn cap . lf)
  (unless (and (number? cap) (or (null? lf) (number? (jfloat-unbox (car lf))))) (throw-no-ctor fqn))
  (ctor-capacity cap "initial capacity")
  (when (pair? lf)
    (let ((f (inexact (jfloat-unbox (car lf)))))
      (unless (> f 0.0)
        (throw-jvm 'IllegalArgumentException (string-append "Illegal load factor: " (jolt-str-piece f)))))))
(define arraylist-ctor
  (host-arity-of '(0 1) #f
    (case-lambda
      (() (make-arraylist '()))
      ((x) (if (ctor-int-arg? x)
               (begin (ctor-capacity x "Capacity") (make-arraylist '()))
               (make-arraylist (ctor-collection-elems "java.util.ArrayList" x "toArray"))))
      (_ (throw-no-ctor "java.util.ArrayList")))))
(register-class-ctor! "ArrayList" arraylist-ctor)
(register-class-ctor! "java.util.ArrayList" arraylist-ctor)
;; toString / equals / hashCode of the collection shims come from the shared
;; java.util registry (java/jutil-colls.ss); each shim registers below.

;; The default methods java.lang.Iterable, java.util.Collection and java.util.List
;; give every collection, over a shim's element list. The function argument is a
;; java.util.function interface, so it goes through jolt-fi-call: a Clojure fn is
;; invoked (1.12 coerces it) and a reify implementing the interface has its
;; method called. A Predicate answer counts by truthiness — the JVM would cast it
;; to Boolean, and a fn returning a non-boolean raises there (a superset here).
(define (jcoll-for-each elems f)
  (for-each (lambda (x) (jolt-fi-call f "accept" x)) elems)
  jolt-nil)
(define (jcoll-keep elems pred)
  (filter (lambda (x) (not (jolt-truthy? (jolt-fi-call pred "test" x)))) elems))
;; List.sort(Comparator): a nil comparator is the natural order; the sort is
;; stable, as the JDK's is.
(define (jcoll-sorted elems cmp)
  (list-sort (cmp->less (if (jolt-nil? cmp) tm-natural-compare cmp)) elems))
;; Write the same number of elements back in place, which is not a structural change
;; (a LinkedList's sort and replaceAll go element by element through set on the JDK).
(define (al-fill! self xs)
  (let loop ((i 0) (xs xs)) (unless (null? xs) (al-set! self i (car xs)) (loop (fx+ i 1) (cdr xs)))))
(define (al-clear! self)
  (al-bump! self)
  (vector-set! (jhost-state self) 0 (make-vector al-min-cap jolt-nil))
  (al-cnt! self 0) (al-head! self 0))
(define (al-cme!) (throw-jvm 'ConcurrentModificationException jolt-nil))
(define (al-check! self expected) (unless (fx=? expected (al-mc self)) (al-cme!)))
(define (al-linked? self) (string=? (jhost-tag self) "linkedlist"))

;; ---- the live iterators ----------------------------------------------------
;; ArrayList$Itr / $ListItr, LinkedList$ListItr, Arrays$ArrayItr,
;; ImmutableCollections$ListItr: a cursor into the list as it is now, the index
;; last handed out, and the modCount expected (#f for a list with no structural
;; changes to watch). hasNext never checks the count — ArrayList's is
;; cursor != size and LinkedList's cursor < size, which is why removing the
;; second-to-last element inside a for-each ends the loop quietly on both and
;; why a cleared ArrayList's iterator still answers hasNext — and next checks it
;; before anything else. State #(list cursor lastRet expected kind) where kind
;; is ne (ArrayList), lt (LinkedList) or fixed (no structural changes: remove
;; and add refuse).
(define (make-al-iterator self tag cursor)
  (let ((kind (vector-ref (al-itr-of self) 0)))
    ;; slot 5: where a forEachRemaining began
    (make-jhost tag (vector self cursor -1 (and (not (eq? kind 'fixed)) (al-mc self)) kind 0))))
;; #(kind iterator-tag list-iterator-tag) by the tag of the list
(define-jhost-tag-pred (al-itr-of t)
  (cond ((string=? t "arraylist") '#(ne "arraylist-iterator" "arraylist-listitr"))
        ((string=? t "linkedlist") '#(lt "linkedlist-iterator" "linkedlist-iterator"))
        ((string=? t "arrays-aslist") '#(fixed "arrays-aslist-iterator" "arraylist-listitr"))
        ((string=? t "immutable-list") '#(fixed "immutable-list-iterator" "immutable-list-iterator"))
        (else '#(fixed "arraylist-iterator" "arraylist-listitr"))))
(define (ali-l it) (vector-ref (jhost-state it) 0))
(define (ali-c it) (vector-ref (jhost-state it) 1))
(define (ali-c! it v) (vector-set! (jhost-state it) 1 v))
(define (ali-lr it) (vector-ref (jhost-state it) 2))
(define (ali-lr! it v) (vector-set! (jhost-state it) 2 v))
(define (ali-exp it) (vector-ref (jhost-state it) 3))
(define (ali-exp! it v) (vector-set! (jhost-state it) 3 v))
(define (ali-kind it) (vector-ref (jhost-state it) 4))
(define (ali-check! it) (let ((e (ali-exp it))) (when e (al-check! (ali-l it) e))))
;; hasNext and next are the hot pair: one read of the iterator's state and one
;; of the list's each, no accessor calls
(define (ali-has-next? it)
  (let* ((st (jhost-state it)) (c (vector-ref st 1)) (n (vector-ref (jhost-state (vector-ref st 0)) 1)))
    (if (eq? (vector-ref st 4) 'ne) (not (fx=? c n)) (fx<? c n))))
(define (ali-next it)
  (let* ((st (jhost-state it)) (lst (jhost-state (vector-ref st 0))) (e (vector-ref st 3)))
    (when (and e (not (fx=? e (if (fx>? (vector-length lst) 3) (vector-ref lst 3) 0)))) (al-cme!))
    (let ((i (vector-ref st 1)))
      (unless (and (fx>=? i 0) (fx<? i (vector-ref lst 1))) (throw-jvm 'NoSuchElementException jolt-nil))
      (vector-set! st 1 (fx+ i 1)) (vector-set! st 2 i)
      (al-gap-ref lst i))))
(define (ali-refuse-fixed it) (when (eq? (ali-kind it) 'fixed) (throw-jvm 'UnsupportedOperationException "remove")))
(define (ali-remove it)
  (ali-refuse-fixed it)
  ;; ArrayList refuses a remove with nothing handed out before it checks the
  ;; count; LinkedList checks the count first
  (if (eq? (ali-kind it) 'lt)
      (begin (ali-check! it) (when (fx<? (ali-lr it) 0) (throw-jvm 'IllegalStateException jolt-nil)))
      (begin (when (fx<? (ali-lr it) 0) (throw-jvm 'IllegalStateException jolt-nil)) (ali-check! it)))
  (let ((l (ali-l it)) (lr (ali-lr it)))
    (if (al-gap-at? l lr) (al-gap-remove! l lr) (al-remove-at! l lr))
    (ali-c! it lr) (ali-lr! it -1) (ali-exp! it (al-mc l))
    jolt-nil))
(define (ali-c-start it) (vector-ref (jhost-state it) 5))
(define (ali-for-each-remaining it f)
  (when (jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
  (vector-set! (jhost-state it) 5 (ali-c it))
  (let* ((l (ali-l it)) (e (ali-exp it)) (n0 (al-cnt l)))
    ;; run while nothing changed, then check once (ArrayList reads up to the size
    ;; it started with, LinkedList up to the size as it goes)
    (let loop ()
      (let ((i (ali-c it)))
        (when (and (fx<? i (if (eq? (ali-kind it) 'lt) (al-cnt l) n0)) (or (not e) (fx=? e (al-mc l))))
          (ali-c! it (fx+ i 1)) (ali-lr! it i)
          (jolt-fi-call f "accept" (al-gap-ref (jhost-state l) i))
          (loop))))
    ;; ArrayList's checks only when it had elements left to walk; LinkedList's always
    (when (or (eq? (ali-kind it) 'lt) (fx<? (ali-c-start it) n0)) (ali-check! it))
    jolt-nil))
(define (ali-has-previous? it) (fx>? (vector-ref (jhost-state it) 1) 0))
(define (ali-previous it)
  (let* ((st (jhost-state it)) (lst (jhost-state (vector-ref st 0))) (e (vector-ref st 3)))
    (when (and e (not (fx=? e (if (fx>? (vector-length lst) 3) (vector-ref lst 3) 0)))) (al-cme!))
    (let ((i (fx- (vector-ref st 1) 1)))
      (when (fx<? i 0) (throw-jvm 'NoSuchElementException jolt-nil))
      (vector-set! st 1 i) (vector-set! st 2 i)
      (al-gap-ref lst i))))
(define (ali-set it x)
  (when (eq? (ali-kind it) 'fixed)
    (unless (string=? (jhost-tag (ali-l it)) "arrays-aslist") (throw-jvm 'UnsupportedOperationException "set")))
  (when (fx<? (ali-lr it) 0) (throw-jvm 'IllegalStateException jolt-nil))
  (ali-check! it)
  (when (eq? (ali-kind it) 'fixed) (aslist-store-check! (ali-l it) x))
  (al-gap-set! (jhost-state (ali-l it)) (ali-lr it) x)
  jolt-nil)
(define (ali-add it x)
  (when (eq? (ali-kind it) 'fixed) (throw-jvm 'UnsupportedOperationException "add"))
  (ali-check! it)
  (let ((l (ali-l it)) (i (ali-c it)))
    (if (al-gap-at? l i) (al-gap-insert! l i x) (al-insert-at! l i x))
    (ali-c! it (fx+ i 1)) (ali-lr! it -1) (ali-exp! it (al-mc l))
    jolt-nil))
(define al-itr-methods
  (list (cons "hasNext" ali-has-next?) (cons "next" ali-next) (cons "remove" ali-remove)
        (cons "forEachRemaining" ali-for-each-remaining)))
(define al-listitr-methods
  (append al-itr-methods
          (list (cons "hasPrevious" ali-has-previous?)
                (cons "previous" ali-previous)
                (cons "nextIndex" (lambda (self) (->num (ali-c self))))
                (cons "previousIndex" (lambda (self) (->num (fx- (ali-c self) 1))))
                (cons "set" ali-set) (cons "add" ali-add))))
(define al-iterator-classes
  '(("arraylist-iterator" "java.util.ArrayList$Itr" #f)
    ("arraylist-listitr" "java.util.ArrayList$ListItr" #t)
    ("linkedlist-iterator" "java.util.LinkedList$ListItr" #t)
    ("arrays-aslist-iterator" "java.util.Arrays$ArrayItr" #f)
    ("immutable-list-iterator" "java.util.ImmutableCollections$ListItr" #t)))
(for-each (lambda (r)
            (hashtable-set! jhost-tag->fqn (car r) (cadr r))
            (jch-register-supers! (cadr r) (if (caddr r) '("java.util.ListIterator") '("java.util.Iterator")))
            (register-host-methods! (car r) (if (caddr r) al-listitr-methods al-itr-methods)))
          al-iterator-classes)
;; iterator-seq's chunk fill (records-dispatch.ss): up to 32 rounds of hasNext
;; and next with nothing between them, so the count is checked once and the
;; elements copied; any state where next would throw goes back to the loop.
(define (ali-fill it buf)
    (let* ((st (jhost-state it)) (lst (jhost-state (vector-ref st 0)))
           (e (vector-ref st 3)) (c (vector-ref st 1)) (size (vector-ref lst 1)))
      (and (or (not e) (fx=? e (if (fx>? (vector-length lst) 3) (vector-ref lst 3) 0)))
           (fx>=? c 0) (fx<=? c size)
           (let ((n (fxmin 32 (fx- size c))) (v (al-st-vec lst)) (base (fx+ (vector-ref lst 2) c)))
             (do ((j 0 (fx+ j 1))) ((fx=? j n)) (vector-set! buf j (vector-ref v (fx+ base j))))
             (when (fx>? n 0)
               (vector-set! st 1 (fx+ c n))
               (vector-set! st 2 (fx+ c (fx- n 1))))
             n))))
(register-iterator-seq-fill! (map car al-iterator-classes) ali-fill ali-next)
;; (seq it): what the iterator would hand out from here, as the list is now
(register-seq-arm-last! (lambda (x) (and (jhost? x) (assoc (jhost-tag x) al-iterator-classes) #t))
  (lambda (it)
    (let ((l (ali-l it)))
      (let loop ((i (fx- (al-cnt l) 1)) (acc '()))
        (if (fx<? i (ali-c it)) (if (null? acc) jolt-nil (list->cseq acc)) (loop (fx- i 1) (cons (al-ref l i) acc)))))))
(define (al-iterator self) (make-al-iterator self (vector-ref (al-itr-of self) 1) 0))
(define (al-list-iterator self i)
  (let ((n (al-cnt self)))
    (unless (and (fixnum? i) (fx>=? i 0) (fx<=? i n))
      (throw-jvm 'IndexOutOfBoundsException
                 (string-append "Index: " (if (number? i) (number->string i) "?") ", Size: " (number->string n)))))
  (make-al-iterator self (vector-ref (al-itr-of self) 2) i))

;; ---- the bulk operations -----------------------------------------------------
;; Each as the JDK's own, so an action that changes the list part way through
;; is caught the same way: ArrayList's walk its array while the count holds and
;; check it once at the end; LinkedList's are the Iterable / Collection / List
;; defaults over its ListItr, which see the change at the next step.
(define (al-for-each self f)
  (when (jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
  (if (al-linked? self)
      (let ((it (al-iterator self)))
        (let loop () (when (ali-has-next? it) (jolt-fi-call f "accept" (ali-next it)) (loop))))
      (let ((e (al-mc self)) (n (al-cnt self)))
        (let loop ((i 0))
          (when (and (fx<? i n) (fx=? e (al-mc self))) (jolt-fi-call f "accept" (al-ref self i)) (loop (fx+ i 1))))
        (al-check! self e)))
  jolt-nil)
(define (al-remove-if self pred)
  (when (jolt-nil? pred) (throw-jvm 'NullPointerException jolt-nil))
  (if (al-linked? self)
      ;; Collection.removeIf, which removes through the iterator as it goes. Here what
      ;; it picked goes at the end in one pass, or when PRED throws, as there.
      (let* ((e (al-mc self)) (dead '())
             (drop! (lambda ()
                      (and (pair? dead) (begin (al-remove-all-at! self (reverse dead)) #t)))))
        (guard (x (#t (when (fx=? e (al-mc self)) (drop!)) (raise x)))
          (let loop ((i 0))
            (when (fx<? i (al-cnt self))
              (al-check! self e)
              (when (jolt-truthy? (jolt-fi-call pred "test" (al-ref self i))) (set! dead (cons i dead)))
              (loop (fx+ i 1)))))
        (when (pair? dead) (al-check! self e))
        (drop!))
      (al-remove-if-in! self pred 0 (al-cnt self))))
;; ArrayList's own, over the indexes from FROM up to TO: every element there is asked
;; about before any goes
(define (al-remove-if-in! self pred from to)
  (when (jolt-nil? pred) (throw-jvm 'NullPointerException jolt-nil))
  (let* ((e (al-mc self))
         (dead (let loop ((i from) (acc '()))
                 (if (fx=? i to) acc
                     (loop (fx+ i 1) (if (jolt-truthy? (jolt-fi-call pred "test" (al-ref self i))) (cons i acc) acc))))))
    (al-check! self e)
    (and (pair? dead) (begin (al-remove-all-at! self (reverse dead)) #t))))
;; Drop the elements at the indexes DEAD (ascending, one at least): one pass that
;; moves the survivors down, where removing them one at a time moves the tail for
;; each.
(define (al-remove-all-at! self dead)
  (al-bump! self)
  (let ((v (al-vec self)) (h (al-head self)) (n (al-cnt self)))
    (let loop ((from (car dead)) (to (car dead)) (dead dead))
      (cond ((fx=? from n)
             (do ((k to (fx+ k 1))) ((fx=? k n)) (vector-set! v (fx+ h k) jolt-nil))
             (al-cnt! self to))
            ((and (pair? dead) (fx=? from (car dead))) (loop (fx+ from 1) to (cdr dead)))
            (else (vector-set! v (fx+ h to) (vector-ref v (fx+ h from)))
                  (loop (fx+ from 1) (fx+ to 1) dead))))))
;; the N elements from index FROM on, for a subList's clear
(define (al-remove-range! self from n)
  (al-bump! self)
  (let* ((v (al-vec self)) (h (al-head self)) (cnt (al-cnt self)) (left (fx- cnt n)))
    (do ((k from (fx+ k 1))) ((fx=? k left))
      (vector-set! v (fx+ h k) (vector-ref v (fx+ h k n))))
    (do ((k left (fx+ k 1))) ((fx=? k cnt)) (vector-set! v (fx+ h k) jolt-nil))
    (al-cnt! self left)))
;; removeAll and retainAll over those indexes: what C holds goes (DROP-HELD? #t) or
;; stays (#f)
(define (al-remove-held self c drop-held?) (al-remove-held-in! self c drop-held? 0 (al-cnt self)))
(define (al-remove-held-in! self c drop-held? from to)
  (jutil-need-coll c)
  (let* ((has? (cd-asker c))
         (goes? (lambda (i) (eq? (and (has? (al-ref self i)) #t) drop-held?))))
    (let first ((i from))
      (cond ((fx>=? i to) #f)
            ((not (goes? i)) (first (fx+ i 1)))
            (else
             (let* ((dead (list i)) (drop! (lambda () (al-remove-all-at! self (reverse dead)))))
               ;; when C's contains throws, what it doomed before is gone
               (guard (e (#t (drop!) (raise e)))
                 (do ((i (fx+ i 1) (fx+ i 1))) ((fx>=? i to)) (when (goes? i) (set! dead (cons i dead)))))
               (drop!)
               #t))))))
;; the first element equal to X, or the last one, and whether there was one
(define (al-remove-occurrence self x last?)
  (let loop ((k (if last? (fx- (al-cnt self) 1) 0)))
    (cond ((or (fx<? k 0) (fx>=? k (al-cnt self))) #f)
          ((objects-equals? x (al-ref self k)) (al-remove-at! self k) #t)
          (else (loop (if last? (fx- k 1) (fx+ k 1)))))))
(define (al-replace-all self f)
  (when (jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
  (if (al-linked? self)
      (let ((it (al-list-iterator self 0)))
        (let loop () (when (ali-has-next? it) (ali-set it (jolt-fi-call f "apply" (ali-next it))) (loop))))
      (let ((e (al-mc self)) (n (al-cnt self)))
        (let loop ((i 0))
          (when (and (fx<? i n) (fx=? e (al-mc self)))
            (al-set! self i (jolt-fi-call f "apply" (al-ref self i))) (loop (fx+ i 1))))
        (al-check! self e)
        (al-bump! self)))
  jolt-nil)
(define (al-sort self cmp)
  (let* ((e (al-mc self)) (sorted (jcoll-sorted (al->list self) cmp)))
    (if (al-linked? self)
        (al-fill! self sorted)
        (begin (al-check! self e) (al-fill! self sorted) (al-bump! self))))
  jolt-nil)
(define (al-add-all self . a)
  ;; (.addAll coll) appends; (.addAll i coll) inserts at i. ArrayList counts a
  ;; change even when the collection is empty; LinkedList does not.
  (let* ((at-i (= 2 (length a)))
         (i (if at-i (jnum->exact (car a)) (al-cnt self)))
         (xs (jutil-arg-elems (if at-i (cadr a) (car a)))))
    (unless (and (fx>=? i 0) (fx<=? i (al-cnt self)))
      (throw-jvm 'IndexOutOfBoundsException (string-append "Index: " (number->string i) ", Size: " (number->string (al-cnt self)))))
    (when (and (null? xs) (not (al-linked? self))) (al-bump! self))
    (if (fx=? i (al-cnt self))
        (for-each (lambda (x) (al-push! self x)) xs)
        (when (pair? xs) (al-insert-all-at! self i xs)))
    (pair? xs)))
;; XS in before index I: the tail moves once, not once for each of them.
(define (al-insert-all-at! self i xs)
  (al-bump! self)
  (let* ((m (length xs)) (v (al-vec self)) (h (al-head self)) (n (al-cnt self))
         (room? (fx<=? (fx+ h n m) (vector-length v)))
         (nv (if room? v (make-vector (fxmax al-min-cap (fx* 2 (fx+ n m))) jolt-nil)))
         (nh (if room? h 0)))
    (unless room?
      (do ((k 0 (fx+ k 1))) ((fx=? k i)) (vector-set! nv k (vector-ref v (fx+ h k)))))
    (do ((k (fx- n 1) (fx- k 1))) ((fx<? k i))
      (vector-set! nv (fx+ nh k m) (vector-ref v (fx+ h k))))
    (do ((k (fx+ nh i) (fx+ k 1)) (l xs (cdr l))) ((null? l)) (vector-set! nv k (car l)))
    (unless room? (vector-set! (jhost-state self) 0 nv) (al-head! self 0))
    (al-cnt! self (fx+ n m))))
(define arraylist-methods
  (list
    (cons "forEach" al-for-each)
    (cons "removeIf" al-remove-if)
    (cons "removeAll" (lambda (self c) (al-remove-held self c #t)))
    (cons "retainAll" (lambda (self c) (al-remove-held self c #f)))
    (cons "replaceAll" al-replace-all)
    (cons "sort" al-sort)
    (cons "add" (lambda (self . a)
                  ;; (.add x) -> append+true; (.add i x) -> insert at i, returns nil.
                  (if (= 1 (length a))
                      (begin (al-push! self (car a)) #t)
                      (let ((i (jnum->exact (car a))))
                        (unless (and (fixnum? i) (fx>=? i 0) (fx<=? i (al-cnt self)))
                          (throw-jvm 'IndexOutOfBoundsException
                                     (string-append "Index: " (number->string i) ", Size: " (number->string (al-cnt self)))))
                        (al-insert-at! self i (cadr a)) jolt-nil))))
    (cons "addAll" al-add-all)
    (cons "get" (lambda (self i) (let ((idx (jnum->exact i))) (al-check-index! self idx) (al-ref self idx))))
    (cons "set" (lambda (self i x)
                  (let* ((idx (jnum->exact i)) (_ (al-check-index! self idx)) (old (al-ref self idx)))
                    (al-set! self idx x) old)))
    (cons "size" (lambda (self) (->num (al-cnt self))))
    (cons "isEmpty" (lambda (self) (fx=? 0 (al-cnt self))))
    ;; remove(Object): the first equal element, answering whether there was one. An
    ;; integer is an element too; a call resolved to remove(int) takes the row below
    ;; (host-static.ss host-overload-name).
    (cons "remove" (lambda (self x) (al-remove-occurrence self x #f)))
    (cons "remove(int)" (lambda (self i)
                          (al-check-index! self i)
                          (let ((old (al-ref self i))) (al-remove-at! self i) old)))
    (cons "clear" (lambda (self) (al-clear! self) jolt-nil))
    (cons "contains" (lambda (self x) (and (memp (lambda (e) (objects-equals? x e)) (al->list self)) #t)))
    (cons "toArray" (lambda (self . args) (jcoll-to-array (al->list self) args)))
    (cons "iterator" (lambda (self) (al-iterator self)))
    (cons "listIterator" (case-lambda ((self) (al-list-iterator self 0)) ((self i) (al-list-iterator self (jnum->exact i)))))))
;; ArrayList's capacity methods: trimToSize is always a structural change on the
;; JDK (it counts one before looking); ensureCapacity is one when the backing
;; array grows, which here is when the request exceeds the buffer jolt holds
(define arraylist-capacity-methods
  (list (cons "trimToSize" (lambda (self) (al-bump! self) jolt-nil))
        (cons "ensureCapacity" (lambda (self n)
                                 (when (> (jnum->exact n) (vector-length (al-vec self))) (al-bump! self))
                                 jolt-nil))))

;; java.util.SequencedCollection (JDK 21): List and Deque both have it, so the
;; first/last accessors and mutators sit on the shared ArrayList table and
;; LinkedList inherits them. On an empty list the accessors raise
;; NoSuchElementException, as on the JVM.
;; the JDK raises these with no message
(define (al-first self)
  (if (fx=? 0 (al-cnt self)) (throw-jvm 'NoSuchElementException jolt-nil) (al-ref self 0)))
(define (al-last self)
  (if (fx=? 0 (al-cnt self)) (throw-jvm 'NoSuchElementException jolt-nil) (al-ref self (fx- (al-cnt self) 1))))
(define sequenced-list-methods
  (list
    (cons "addFirst" (lambda (self x) (al-insert-at! self 0 x) jolt-nil))
    (cons "addLast" (lambda (self x) (al-push! self x) jolt-nil))
    (cons "removeFirst" (lambda (self) (let ((o (al-first self))) (al-remove-at! self 0) o)))
    (cons "removeLast" (lambda (self) (let ((o (al-last self))) (al-remove-at! self (fx- (al-cnt self) 1)) o)))
    (cons "getFirst" al-first) (cons "getLast" al-last)))
(register-host-methods! "arraylist"
  (append arraylist-methods arraylist-capacity-methods sequenced-list-methods
          (list (cons "clone" (lambda (self) (make-arraylist (al->list self)))))))
(register-modcount! "arraylist" al-mc)
(register-modcount! "linkedlist" al-mc)

;; java.util.LinkedList: the ArrayList backing plus the Deque surface. Its
;; iterator is a ListItr (cursor < size), and its bulk operations are the
;; List / Collection defaults (al-for-each and friends dispatch on the tag).
;; tools.reader holds pending splice forms in one and (seq)s / .remove(0)s it.
(define (ll-poll-first self) (if (fx=? 0 (al-cnt self)) jolt-nil (let ((o (al-first self))) (al-remove-at! self 0) o)))
(define (ll-poll-last self) (if (fx=? 0 (al-cnt self)) jolt-nil (let ((o (al-last self))) (al-remove-at! self (fx- (al-cnt self) 1)) o)))
;; LinkedList$DescendingIterator: a ListItr walked backward from the end
(define (make-ll-desc-iterator self)
  (make-jhost "linkedlist-desc-iterator" (al-list-iterator self (al-cnt self))))
(hashtable-set! jhost-tag->fqn "linkedlist-desc-iterator" "java.util.LinkedList$DescendingIterator")
(jch-register-supers! "java.util.LinkedList$DescendingIterator" '("java.util.Iterator"))
(register-host-methods! "linkedlist-desc-iterator"
  (list (cons "hasNext" (lambda (self) (fx>? (ali-c (jhost-state self)) 0)))
        (cons "next" (lambda (self) (ali-previous (jhost-state self))))
        (cons "remove" (lambda (self) (ali-remove (jhost-state self))))))
(define linkedlist-methods
  (append arraylist-methods sequenced-list-methods
    (list
      (cons "offer" (lambda (self x) (al-push! self x) #t))
      (cons "offerFirst" (lambda (self x) (al-insert-at! self 0 x) #t))
      (cons "offerLast" (lambda (self x) (al-push! self x) #t))
      (cons "peek" (lambda (self) (if (fx=? 0 (al-cnt self)) jolt-nil (al-first self))))
      (cons "peekFirst" (lambda (self) (if (fx=? 0 (al-cnt self)) jolt-nil (al-first self))))
      (cons "peekLast" (lambda (self) (if (fx=? 0 (al-cnt self)) jolt-nil (al-last self))))
      (cons "element" al-first)
      (cons "poll" ll-poll-first)
      (cons "pollFirst" ll-poll-first)
      (cons "pollLast" ll-poll-last)
      (cons "push" (lambda (self x) (al-insert-at! self 0 x) jolt-nil))
      (cons "pop" (lambda (self) (let ((o (al-first self))) (al-remove-at! self 0) o)))
      (cons "removeFirstOccurrence" (lambda (self x) (al-remove-occurrence self x #f)))
      (cons "removeLastOccurrence" (lambda (self x) (al-remove-occurrence self x #t)))
      (cons "descendingIterator" make-ll-desc-iterator)
      ;; remove() is removeFirst; remove(Object) as the list's
      (cons "remove" (case-lambda ((self) (let ((o (al-first self))) (al-remove-at! self 0) o))
                                  ((self x) (al-remove-occurrence self x #f)))))))
(define (make-linkedlist xs)
  (let ((al (make-arraylist xs))) (make-jhost "linkedlist" (jhost-state al))))
(register-host-methods! "linkedlist" linkedlist-methods)
(let ((ctor (case-lambda
              (() (make-linkedlist '()))
              ((x) (make-linkedlist (ctor-only-collection-elems "java.util.LinkedList" x)))
              (_ (throw-no-ctor "java.util.LinkedList")))))
  (register-class-ctor! "LinkedList" ctor)
  (register-class-ctor! "java.util.LinkedList" ctor))

;; ArrayDeque is a ring buffer of its own (java/array-deque.ss).

;; ArrayList / LinkedList are Iterable: (seq al) walks the elements (nil if empty),
;; so (seq pending-forms) and reduce/into over one work like the JVM.
(define-jhost-tag-pred (al-family? t)
  (or (string=? t "arraylist") (string=? t "linkedlist")
      (string=? t "arrays-aslist") (string=? t "immutable-list")))
;; …through its iterator, 32 elements to a chunk, as clojure.lang.RT seqs an
;; Iterable (chunkIteratorSeq): the chunks after the first are read when the walk
;; reaches them, so a change made meanwhile is a ConcurrentModificationException,
;; as it is on the JVM, where doseq or reduce over a list they change raises one.
(define (al-chunked-seq it)
  ;; a chunk is up to 32 of the iterator's next elements, copied from the
  ;; backing in one step: its next would check the count before each, and
  ;; nothing runs between them, so one check answers for the chunk
  (if (not (ali-has-next? it))
      jolt-nil
      (let* ((st (jhost-state it)) (l (vector-ref st 0)) (c (vector-ref st 1))
             (k (fxmin 32 (fx- (al-cnt l) c))))
        (when (fx<=? k 0) (ali-next it))               ; past the end: next says what
        (ali-check! it)
        (let ((bv (al-vec l)) (h (al-head l)))
          (vector-set! st 1 (fx+ c k)) (vector-set! st 2 (fx+ c k -1))
          ;; whether more follow is asked as the chunk is made, as the JDK's
          ;; chunkIteratorSeq asks it: a list of 32 or fewer is settled then.
          ;; The chunk goes out as plain cells ending in that tail, the shape
          ;; first/next (doseq) walks fastest
          (let ((tail (if (ali-has-next? it) (jolt-make-lazy-seq (lambda () (al-chunked-seq it))) jolt-nil)))
            (let loop ((i (fx- k 1)) (rest tail))
              (if (fx<? i 0) rest
                  (loop (fx- i 1) (make-cseq (vector-ref bv (fx+ h c i)) rest sk-cons jolt-nil)))))))))
;; An empty list is nil without an iterator: RT.seq's first hasNext answers it,
;; and a reader that asks (seq pending-forms) before every form it reads
;; (clojure.tools.reader's read*) asks it of an empty LinkedList almost always.
(define al-family-seq
  (lambda (x)
    (cond ((fx=? (al-cnt x) 0) jolt-nil)
          ((eq? (vector-ref (al-itr-of x) 0) 'fixed) (list->cseq (al->list x)))
          (else (al-chunked-seq (al-iterator x))))))
(register-seq-arm! al-family? al-family-seq)
;; ...and ahead of the arm walk (seq.ss jolt-seq-host-first): no later arm
;; claims an ArrayList-family value, so answering it first changes no answer.
;; Any other host object goes straight to its tag's arm.
(let ((arm-of (host-arm-finder (lambda () jolt-seq-arms))))
  (set-jolt-seq-host-first!
    (lambda (x)
      (and (jhost? x)
           (if (al-family? x)
               (al-family-seq x)
               (let ((seq-of (arm-of x))) (and seq-of (seq-of x))))))))
(let ((arm-of (host-arm-finder (lambda () jolt-count-arms))))
  (set-jolt-count-host-first!
    (lambda (x) (and (jhost? x) (let ((count-of (arm-of x))) (and count-of (count-of x)))))))

;; ---- StringWriter -----------------------------------------------------------
;; Writer.write(int) writes the CHAR for that code; append(char) appends the char.
;; What one value puts into a stream. A number is the CHARACTER with that code
;; (write(int) writes one unit, not the digits). A char[] is its characters —
;; every write and print overload that takes one is defined that way, and it used
;; to render as "#object[[C …]" straight into the stream. A byte[] is NOT handled
;; here: print/println have no byte[] overload on the JVM and fall to
;; print(Object), so it renders as an object, and only write puts its bytes out.
;; char-array-arg? is string-builder.ss's, char-array-piece natives-array.ss's.
(define (byte-array-arg? x) (and (jolt-array? x) (eq? (jolt-array-kind x) 'byte)))
;; What print(x) and println(x) put out: String.valueOf, so a number is its
;; digits where write(int)'s is a character. A char[] is its characters, by name and
;; from print(char[]), and its toString from print(Object).
(define (print-piece x)
  (if (char-array-arg? x) (char-array-piece x 0 (ja-len x)) (print-object-piece x)))
(define (print-object-piece x) (if (jsurr? x) x (render-piece x)))
;; BUF is the name of the parameter whose length the JDK reads of a nil
(define (print-chars-piece buf)
  (lambda (x) (if (jolt-nil? x) (throw-null-array buf) (print-piece x))))
;; The members of a sink that prints. PUT takes the sink, the piece, #f for none, and
;; whether a newline follows it. The piece is made before PUT takes the sink's lock
;; (stream-lock.ss).
(define (print-row put piece) (lambda (self x) (put self (piece x) #f) jolt-nil))
(define (println-row put piece) (lambda (self x) (put self (piece x) #t) jolt-nil))
(define (println-by-name put)
  (case-lambda ((self) (put self #f #t) jolt-nil)
               ((self x) (put self (print-piece x) #t) jolt-nil)))
;; write(int) writes one UTF-16 unit: a char's one-char string, or for a
;; surrogate the unit value, which the sink pairs with its partner (#1455).
;; The JDK keeps only the low 16 bits of the int. A supplementary code point
;; (U+10000..U+10FFFF) is written whole instead: a jolt char is a code point,
;; so (.write w (int c)) over a string's chars hands one over, and keeping its
;; low 16 bits would write a different character with no error. Anything else
;; outside the BMP keeps the JDK's low 16 bits.
(define (unit-piece n)
  (if (and (fixnum? n) (fx>=? n #x10000) (fx<=? n #x10FFFF))
      (string (integer->char n))
      (let ((u (if (and (fixnum? n) (fx>=? n 0) (fx<=? n #xFFFF)) n (bitwise-and n #xFFFF))))
        (if (and (fx>=? u #xD800) (fx<=? u #xDFFF)) (jolt-surrogate u) (string (integer->char u))))))

;; --- surrogate units written one at a time to a sink with no builder -----------
;; A StringWriter pairs units in its StringBuffer (string-builder.ss). A sink
;; that goes straight to a port has nowhere to hold a high unit while it waits
;; for its low one. A stream keeps it itself (stream-lock.ss jstream-half); the
;; half of any other sink, a port-writer's port, waits in a table. sink-text is
;; what a piece puts out now: a string as it is; a high unit nothing yet; a low
;; one after its high unit the character the two spell; a unit with no partner
;; U+FFFD. Closing a sink writes (sink-text sink ""), so a high unit that came
;; last is not dropped with it. The table's count is read unlocked as the "no
;; port waits" test, so a plain string write takes no lock.
(define sink-pending (make-weak-eq-hashtable))
(define sink-pending-mu (make-mutex))
(define (sink-text sink p)
  (if (jstream? sink)
      (let ((hi (jstream-half sink)))
        (if (and (not hi) (string? p))
            p
            (paired-text hi p (lambda (half) (jstream-half-set! sink half)))))
      (if (and (string? p) (fx=? sink-pending-live 0))
          p
          (jolt-with-mutex sink-pending-mu
            (let ((hi (hashtable-ref sink-pending sink #f)))
              (paired-text hi p
                (lambda (half)
                  (set! sink-pending-live
                        (fx+ sink-pending-live (fx- (if half 1 0) (if hi 1 0))))
                  (if half
                      (hashtable-set! sink-pending sink half)
                      (hashtable-delete! sink-pending sink)))))))))
;; What P puts out after HI, the half that waits or #f. KEEP! takes the half that
;; waits from then on, or #f, when that changes.
(define (paired-text hi p keep!)
  (cond
    ((string? p) (when hi (keep! #f)) (if hi (string-append jolt-replacement-string p) p))
    ((jsurr-high? p) (keep! (jsurr-unit p)) (if hi jolt-replacement-string ""))
    ((torn-text? p)
     (let ((lead (torn-text-lead p)) (trail (torn-text-trail p)))
       (when (or hi trail) (keep! trail))
       (string-append (cond ((and hi lead) (string (surrogates->char hi lead)))
                            ((or hi lead) jolt-replacement-string)
                            (else ""))
                      (torn-text-text p))))
    (hi (keep! #f) (string (surrogates->char hi (jsurr-unit p))))
    (else jolt-replacement-string)))
;; Does a half wait in SINK?
(define (sink-holds-half? sink)
  (if (jstream? sink)
      (and (jstream-half sink) #t)
      (and (not (fx=? sink-pending-live 0))
           (jolt-with-mutex sink-pending-mu (hashtable-contains? sink-pending sink)))))
;; A port-writer's sink is its live port, so stdout and a with-out-str capture
;; never pair with each other; core print's own writes to the port (printing.ss)
;; key by it too, so print of each half of a pair puts out the character.
(set-jolt-port-text! sink-text)
;; The bytes a byte[] .write argument carries, with the JVM's 3-arg (off len)
;; region applied. A region outside the array raises before anything is written,
;; as every JDK stream does. It used to clamp, which wrote part of what the
;; caller asked for, or other bytes than it asked for, and reported success.
;; Raising loses nothing already written: exit flushes the process streams.
(define (byte-array-range x rest)
  (let ((bv (na-bytearray->bv x)))
    (if (and (pair? rest) (pair? (cdr rest)))
        (let* ((off (jnum->exact (car rest)))
               (len (jnum->exact (cadr rest))))
          (jvm-range-check 'IndexOutOfBoundsException (bytevector-length bv) off (+ off len))
          (let ((sub (make-bytevector len)))
            (bytevector-copy! bv off sub 0 len)
            sub))
        bv)))
;; write(String, off, len) over S into SINK. The JDK's writers differ on a bad
;; region, and a PrintWriter hands the call to its target, so the target decides:
;; - StringWriter: IndexOutOfBoundsException (its StringBuffer's append check).
;; - BufferedWriter: nothing at all for a len that is not positive, whatever off
;;   is, as its javadoc says; else String.getChars's StringIndexOutOfBounds. One
;;   sits under PrintWriter-on and under a PrintWriter on a PrintStream (as on
;;   any OutputStream, which make-print-writer wraps in a real one).
;; - OutputStreamWriter, FileWriter, *out*: the encoder refuses a negative len
;;   with a plain IndexOutOfBounds, and getChars the rest with the String one.
;; - PipedWriter: java.io.Writer's own, String.getChars for every bad region.
;; A region whose end passes the int range raises too; the JDK's BufferedWriter
;; overflows there and writes nothing.
(define (string-write-range sink s off len)
  (let* ((t (let loop ((w sink))
              (if (and (jhost? w) (string=? (jhost-tag w) "print-writer")) (loop (pw-target w)) w)))
         (tag (and (jhost? t) (jhost-tag t))))
    (if (and (<= len 0)
             (or (buffered-char-writer? t)
                 (equal? tag "print-writer-on")
                 (equal? tag "print-stream")))
        ""
        (begin
          (jvm-range-check (if (or (equal? tag "writer") (and (< len 0) (not (equal? tag "piped-writer"))))
                               'IndexOutOfBoundsException
                               'StringIndexOutOfBoundsException)
                           (string-length s) off (+ off len))
          (substring s off (+ off len))))))
;; What a .write argument puts into a TEXT sink. *out*, which stands for System/out's
;; stream too, also takes the byte[] a PrintStream does: (.write *out* (.getBytes s))
;; is how ported code writes raw output. The bytes decode as UTF-8, the encoding jolt
;; renders in; they are sliced before decoding, since the offsets are byte offsets
;; and cutting the decoded string would land in the middle of a multi-byte
;; character. A sink with a real descriptor under it takes the bytes themselves —
;; see pw-write-bytes! below.
;; Writer has write(int), write(String), write(char[]) and the two with a region;
;; anything else has no overload, a char among them. A value a primitive int
;; parameter takes is an Integer, Long, Short or Byte, not a BigInt.
(define (writer-int? x)
  (or (fixnum? x)
      (and (number? x)
           (member (jolt-class-name x)
                   '("java.lang.Long" "java.lang.Integer" "java.lang.Short" "java.lang.Byte"))
           #t)))
;; Which of the JDK's writers SINK is, for the calls they answer differently: what
;; a nil is refused with (or, by a StringWriter, written as), and whether a bad
;; char[] region says what it was.
(define (writer-family sink)
  (let ((tag (jhost-tag sink)))
    (cond ((string=? tag "writer") 'string)
          ((string=? tag "piped-writer") 'piped)
          ((member tag '("print-writer" "print-writer-on")) 'print)
          ((buffered-char-writer? sink) 'buffered)
          (else 'encoder))))
(define (writer-nil sink rest)
  (let ((family (writer-family sink)))
    (cond
      ((null? rest)
       (case family
         ((string) "null")
         ((print) (throw-null-array "buf"))
         (else (throw-jvm 'NullPointerException (jolt-null-invoke "String.length()" "str")))))
      ((memq family '(string print piped)) (throw-null-array "cbuf"))
      ((and (eq? family 'buffered) (<= (jnum->exact (cadr rest)) 0)) "")
      (else (throw-jvm 'NullPointerException
                       (jolt-null-invoke "String.getChars(int, int, char[], int)"
                                         (if (eq? family 'buffered) "s" "str")))))))
;; The LEN characters of a String or char[] from OFF on, or #f when they are not all
;; there or none are asked for, which each kind of writer answers in its own way.
(define (writer-range-piece x off len)
  (and (fixnum? off) (fixnum? len) (fx<=? 0 off) (fx<? 0 len)
       (cond ((string? x)
              (let ((n (string-length x)))
                (cond ((fx=? len n) (and (fx=? off 0) x))
                      ((fx<=? len (fx- n off)) (substring x off (fx+ off len)))
                      (else #f))))
             ((char-array-arg? x) (and (fx<=? len (fx- (ja-len x) off)) (char-array-piece x off len)))
             (else #f))))
(define (writer-piece-range sink x rest)
  (define (refuse) (no-method-throw "write" sink (fx+ 1 (length rest))))
  (define (bytes?) (and (byte-array-arg? x) (string=? (jhost-tag sink) "port-writer")))
  (cond
    ((null? rest)
     (cond ((string? x) x)
           ((writer-int? x) (unit-piece (jnum->exact x)))
           ((char-array-arg? x) (char-array-piece x 0 (ja-len x)))
           ((jolt-nil? x) (writer-nil sink rest))
           ((bytes?) (utf8-bytes->string (byte-array-range x rest)))
           (else (refuse))))
    ((not (and (pair? (cdr rest)) (null? (cddr rest)) (writer-int? (car rest)) (writer-int? (cadr rest))))
     (refuse))
    ((writer-range-piece x (car rest) (cadr rest)))
    ((string? x) (string-write-range sink x (jnum->exact (car rest)) (jnum->exact (cadr rest))))
    ;; a char[] region is (off, len) over the array's own units
    ((char-array-arg? x)
     (let ((off (jnum->exact (car rest))) (len (jnum->exact (cadr rest))))
       (check-from-index-size off len (ja-len x) (eq? (writer-family sink) 'encoder))
       (char-array-chunk x off len 'IndexOutOfBoundsException)))
    ((jolt-nil? x) (writer-nil sink rest))
    ((bytes?) (utf8-bytes->string (byte-array-range x rest)))
    (else (refuse))))
;; append(char), append(CharSequence) and append(CharSequence, start, end)
(define (writer-append-text sink x rest)
  (define (csq?) (or (string? x) (jolt-nil? x) (rd-instance-of? "java.lang.CharSequence" x)))
  (if (if (null? rest)
          (or (string? x) (char? x) (jsurr? x) (csq?))
          (and (pair? (cdr rest)) (null? (cddr rest))
               (writer-int? (car rest)) (writer-int? (cadr rest)) (csq?)))
      (append-text x rest)
      (no-method-throw "append" sink (fx+ 1 (length rest)))))
;; Same accumulator as StringBuilder, and for the same reason: writing to a
;; StringWriter a piece at a time — which is what printStackTrace and every
;; print-to-a-writer path does — used to copy the whole buffer per write.
;; As on the JDK, a StringWriter writes into a StringBuffer and synchronizes on
;; it: the writer and its getBuffer share one store, whose lock is that buffer.
(register-class-ctor! "StringWriter"
  (lambda args
    (let ((size (if (null? args) 16 (jnum->exact (car args)))))
      (when (< size 0) (throw-jvm 'IllegalArgumentException "Negative buffer size"))
      (let ((st (make-sb-state "" size)))
        (make-locked-sb "string-buffer" st)
        (make-jhost "writer" st)))))
(register-host-methods! "writer"
  (list (cons "write" (lambda (self x . rest) (sb-append*! self (writer-piece-range self x rest)) jolt-nil))
        ;; a nil String is written as "null", whole or in part; a nil char[] is refused
        (cons "write([C)" (lambda (self x . rest)
                            (when (jolt-nil? x) (throw-null-array "cbuf"))
                            (sb-append*! self (writer-piece-range self x rest)) jolt-nil))
        (cons "write(String)" (lambda (self s off len)
                                (sb-append*! self (writer-piece-range self (if (jolt-nil? s) "null" s) (list off len)))
                                jolt-nil))
        (cons "append" (lambda (self x . rest) (sb-append*! self (writer-append-text self x rest)) self))
        (cons "flush" (lambda (self) jolt-nil))
        (cons "close" (lambda (self) jolt-nil))
        (cons "getBuffer" (lambda (self) (vector-ref (jhost-state self) 2)))
        (cons "toString" (lambda (self) (sb-str* self)))))
;; (str sw) / print a StringWriter -> its accumulated content, like the JVM
;; (str calls toString) — data.csv writes CSV to a StringWriter and reads it back.
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "writer"))) sb-str*)

;; a writer over a real Chez port — the values *out* / *err* hold. write/append
;; push to the port (so (.write *out* s) and (binding [*out* *err*] …) work);
;; it isn't a buffer, so toString is empty. Lets libraries that touch *out*/*err*
;; (tools.logging, selmer) compile and run.
;; *out*/*err* resolve their port LIVE — 'out -> (current-output-port), 'err ->
;; (current-error-port) — so a (.write *out* …) / (.flush *out*) follows a
;; with-out-str redirect (with-output-to-string rebinds current-output-port) the
;; same way print/__write do. Storing the startup port instead pinned *out* to the
;; real stdout, so rewrite-clj's (z/print) — which writes via *out* — escaped the
;; capture. A stored port object (should any other code make a port-writer) is used
;; as-is.
;;
;; 'stdout / 'stderr are the other half of that: the PROCESS streams, resolved
;; once at startup and never again. They back System/out and System/err, which
;; the JVM does NOT route through *out* — a with-out-str captures (print …) and
;; leaves (.println System/out …) going to the terminal. Resolving them live
;; through (current-output-port) like 'out made jolt capture both, so a library
;; that deliberately writes past the capture (a progress bar, a prompt, a logger
;; writing to the real stderr) had its output swallowed into the string instead.
(define port-writer-stdout (current-output-port))
(define port-writer-stderr (current-error-port))
(define (port-writer-port self)
  (let* ((st (jhost-state self)) (p (vector-ref st 0)))
    (cond ((eq? p 'out) (current-output-port))
          ((eq? p 'err) (current-error-port))
          ((eq? p 'stdout) port-writer-stdout)
          ((eq? p 'stderr) port-writer-stderr)
          ;; a with-out-str capture (printing.ss): its string port on the thread
          ;; that opened it, a thread-safe remote port anywhere else
          ((fx> (vector-length st) 1) (capture-writer-port st))
          (else p))))

;; The process streams also have a BYTE path. System/out and System/err are
;; java.io.PrintStreams — OutputStreams — so bytes written to one have to reach
;; the descriptor as they are, and (io/copy System/in System/out) is the cat.
;; Decoding them as UTF-8 first replaced every byte that was not text with U+FFFD.
;; Chez's process port is textual and re-encodes whatever it is given, so the
;; bytes go out through a second port on the same descriptor. That port is
;; UNBUFFERED and the textual one is flushed ahead of it, so the two stay in the
;; order they were written even when stdout is a pipe.
;;
;; Only the real process stream takes this path: with-out-str resolves 'out to a
;; string port, which can only take characters, so a byte[] written there decodes
;; as before.
(define pw-byte-port-mu (make-mutex))
(define pw-stdout-bytes (box #f))
(define pw-stderr-bytes (box #f))
(define (pw-byte-port-memo cell open)
  (unless (unbox cell)
    (jolt-with-mutex pw-byte-port-mu
      (unless (unbox cell) (set-box! cell (open (buffer-mode none))))))
  (unbox cell))
(define (pw-byte-port port)
  (cond ((eq? port port-writer-stdout) (pw-byte-port-memo pw-stdout-bytes standard-output-port))
        ((eq? port port-writer-stderr) (pw-byte-port-memo pw-stderr-bytes standard-error-port))
        (else #f)))
;; Writes bv to the descriptor behind a process stream; #f when there is none, so
;; the caller falls back to writing it as text.
(define (pw-write-bytes! self bv)
  (let* ((port (port-writer-port self))
         (bp (pw-byte-port port)))
    (and bp
         (begin (flush-output-port port)
                ;; past the textual port, so under its failure rule by hand
                (jolt-process-stream-write port (lambda () (put-bytevector bp bv)))
                #t))))
;; print / println / printf are PrintStream's, and System/out is a port-writer, so
;; ported code writing (.println System/out …) lands here. println with no argument
;; is the bare newline, as on the JVM.
(define (port-writer-print! self piece newline?)
  (let ((p (port-writer-port self)))
    (display (sink-text p (or piece "")) p)
    (when newline? (display "\n" p))))
(register-host-methods! "port-writer"
  (list (cons "write" (lambda (self x . rest)
                        (unless (and (byte-array-arg? x)
                                     (pw-write-bytes! self (byte-array-range x rest)))
                          (let ((p (port-writer-port self))) (display (sink-text p (writer-piece-range self x rest)) p)))
                        jolt-nil))
        (cons "append" (lambda (self x . rest)
                         (let ((p (port-writer-port self))) (display (sink-text p (writer-append-text self x rest)) p)) self))
        (cons "print" (print-row port-writer-print! print-piece))
        (cons "print(Object)" (print-row port-writer-print! print-object-piece))
        (cons "print([C)" (print-row port-writer-print! (print-chars-piece "cbuf")))
        (cons "println" (println-by-name port-writer-print!))
        (cons "println(Object)" (println-row port-writer-print! print-object-piece))
        (cons "println([C)" (println-row port-writer-print! (print-chars-piece "cbuf")))
        (cons "flush" (lambda (self) (flush-output-port (port-writer-port self)) jolt-nil))
        (cons "close" (lambda (self) jolt-nil))
        ;; PrintStream/PrintWriter.checkError: flush, then whether the stream has
        ;; failed — only a process stream can, the others raise
        (cons "checkError" (lambda (self)
                             (let ((p (port-writer-port self)))
                               (flush-output-port p)
                               (jolt-process-stream-failed? p))))
        (cons "toString" host-object-tostring)))
(def-dynvar! "clojure.core" "*out*" (make-jhost "port-writer" (vector 'out)))
(def-dynvar! "clojure.core" "*err*" (make-jhost "port-writer" (vector 'err)))

;; System/out and System/err — the process's own streams, so unlike *out*/*err*
;; they are NOT affected by a (binding [*out* …]) or a with-out-str, matching the
;; JVM. Ported code writes to them directly ((.println System/out …)). They are
;; port-writers over the 'stdout / 'stderr ports resolved at startup; io-streams.ss
;; then wraps each in the PrintStream shim, because on the JVM System.out is a
;; java.io.PrintStream and not the java.io.PrintWriter *out* is, and libraries
;; branch on that class.
;;
;; They live in the MUTABLE static cells rather than the plain statics table,
;; because setOut/setErr replace them wholesale — clojure.tools.logging's
;; log-capture! points them at a PrintStream over a proxy so every write becomes a
;; log record. Both spellings get the cell, since a read resolves the class name as
;; written.
(define system-out-writer (make-jhost "port-writer" (vector 'stdout)))
(define system-err-writer (make-jhost "port-writer" (vector 'stderr)))
(register-class-statics! "System"
  (list (cons "out" system-out-writer)
        (cons "err" system-err-writer)))
(define (sys-set-stream! member v)
  (for-each (lambda (c) (vector-set! (mutable-static-cell c member #t) 0 v))
            '("System" "java.lang.System"))
  jolt-nil)
(sys-set-stream! "out" system-out-writer)
(sys-set-stream! "err" system-err-writer)
(register-class-statics! "System"
  (list (cons "setOut" (lambda (v) (sys-set-stream! "out" v)))
        (cons "setErr" (lambda (v) (sys-set-stream! "err" v)))))

;; PrintWriter — a thin wrapper over a target writer. clojure.data.json's pretty
;; printer builds (PrintWriter. *out*) where *out* is bound to clojure.pprint's
;; pretty-writer (a jolt record), so text for one of those routes column-aware
;; through clojure.pprint/-write.
;;
;; A target that is a Writer in its own right — a host writer (file-backed,
;; OutputStreamWriter, BufferedWriter, a nested PrintWriter) or a proxy/reify
;; java.io.Writer — is called the way the JDK's PrintWriter calls its `out`:
;; text (write(String), print, append, a char[]) as write(s, 0, len), a single
;; char (write(int), append(char)) as write(c), the line separator
;; as write("\n"), and flush/close as its own flush/close. Which overload a
;; proxy receives is observable: a java.io.Writer proxy need only define the
;; abstract write(cbuf, off, len), and one that does must work.
(define (pw-target self) (vector-ref (jhost-state self) 0))
;; Whether the target is a Writer of its own, decided once: it never changes.
;; State is #(target trouble? writer? auto-flush? closed?); an image from before
;; has fewer.
(define (pw-writer? self)
  (let ((st (jhost-state self)))
    (if (fx> (vector-length st) 2) (vector-ref st 2) (pw-writer-target? (vector-ref st 0)))))
;; A PrintStream answers 'print-stream: it takes bytes, so a char goes to it as text.
(define (pw-writer-target? t)
  (or (and (print-stream? t) 'print-stream)
      (and (jhost? t)
           (not (string=? (jhost-tag t) "port-writer"))
           (not (string=? (jhost-tag t) "writer"))
           (not (sb-jhost? t)))
      (and (not (jhost? t)) (iface-method t "write" #f) #t)))
;; Text into a target that is not a Writer of its own: stdout/stderr, a
;; StringWriter/StringBuilder, or clojure.pprint's pretty-writer.
(define (pw-emit-text self t s)
  (cond
    ;; through port-writer-port, not the raw slot: a port-writer holds the SYMBOL
    ;; 'out / 'err and resolves it per call, so a (PrintWriter. *out*) built inside
    ;; a with-out-str writes to the capture rather than past it.
    ;; S may be a surrogate unit (#1455): a builder pairs it itself, the other
    ;; two through sink-text, a port with what else is written to it.
    ((and (jhost? t) (string=? (jhost-tag t) "port-writer"))
     (let ((p (port-writer-port t))) (display (sink-text p s) p)))
    ((jhost? t) (sb-append*! t s))
    (else (jolt-invoke (var-deref "clojure.pprint" "-write") t (sink-text self s)))))
(define (pw-text! self s)
  (let ((t (pw-target self)) (w (pw-writer? self)))
    (cond
      ((not w) (pw-emit-text self t s))
      ((torn-text? s)
       (when (torn-text-lead s) (pw-char! self (torn-text-lead s)))
       (pw-text! self (torn-text-text s))
       (when (torn-text-trail s) (pw-char! self (torn-text-trail s))))
      ((eq? w 'print-stream) (record-method-dispatch t "append" (jolt-list s)))
      ((jsurr? s) (record-method-dispatch t "write" (jolt-list (->num (jsurr-unit s)))))
      (else (record-method-dispatch t "write" (jolt-list s (->num 0) (->num (string-length s))))))))
(define (pw-char! self c)                 ; c: the char's code
  (let ((t (pw-target self)) (w (pw-writer? self)))
    (cond
      ((not w) (pw-emit-text self t (unit-piece c)))
      ((eq? w 'print-stream) (record-method-dispatch t "append" (jolt-list (unit-piece c))))
      (else (record-method-dispatch t "write" (jolt-list (->num c)))))))
(define (pw-newline! self)
  (let ((t (pw-target self)))
    (if (pw-writer? self)
        (record-method-dispatch t "write" (jolt-list "\n"))
        (pw-emit-text self t "\n"))))
(define (pw-pass! self name)              ; flush / close, when the target has one
  (let ((t (pw-target self)))
    (when (or (and (jhost? t) (host-method-ref (jhost-tag t) name))
              (and (not (jhost? t)) (iface-method t name #f)))
      (record-method-dispatch t name jolt-nil))
    jolt-nil))
;; A PrintWriter never throws an IOException from its target: it records it,
;; checkError reports it, and the call returns as if it had written. An
;; InterruptedIOException re-asserts the thread's interrupt instead, and
;; anything that is not an IOException propagates, as in the JDK's PrintWriter.
(define (pw-trouble? self)
  (let ((st (jhost-state self))) (and (fx> (vector-length st) 1) (vector-ref st 1))))
(define (pw-trouble! self)
  (let ((st (jhost-state self)))
    (if (fx> (vector-length st) 1)
        (vector-set! st 1 #t)
        (jhost-state-set! self (vector (vector-ref st 0) #t (pw-writer-target? (vector-ref st 0)))))))
(define pw-ioexception (jolt-symbol #f "java.io.IOException"))
(define pw-interrupted-io (jolt-symbol #f "java.io.InterruptedIOException"))
;; Closed (slot 4): every later call writes nothing and sets the error, as the
;; JDK's ensureOpen does. An image from before has no slot.
(define (pw-closed? self)
  (let ((st (jhost-state self))) (and (fx> (vector-length st) 4) (vector-ref st 4))))
;; Only a Writer target can raise one: a StringWriter, StringBuilder or process
;; stream cannot, and those run the body straight, with no guard and no closure
;; (both cost ~25% of a print into a StringWriter).
(define-syntax pw-guarded
  (syntax-rules ()
    ;; the body arrives as (lambda () body ...), written so to read as a thunk
    ((_ self (_lambda () body ...))
     (let ((s self))
       (cond ((pw-closed? s) (pw-trouble! s) jolt-nil)
             ((pw-writer? s) (pw-guarded* s (lambda () body ...)))
             (else body ...))))))
(define (pw-guarded* self thunk) (swallow-io-exception self pw-trouble! thunk))
;; THUNK's value, or nil when it raises an IOException, which TROUBLE! records for
;; checkError. A PrintStream's guard too. As jolt's try is (rt.ss jolt-guard).
(define (swallow-io-exception self trouble! thunk)
  (let ((r (call/1cc (lambda (k) (jolt-guard-body k (thunk))))))
    (if (jolt-caught? r)
        (let* ((raw (jolt-caught-val r)) (v (jolt-unwrap-throw raw)))
          (cond
            ((not (jolt-truthy? (instance-check pw-ioexception v))) (raise raw))
            ((jolt-truthy? (instance-check pw-interrupted-io v))
             (record-method-dispatch (host-static-call "Thread" "currentThread") "interrupt" jolt-nil))
            (else (trouble! self)))
          jolt-nil)
        r)))
(define (pw-close! self)
  (unless (pw-closed? self)
    (pw-guarded self
      (lambda ()
        (pw-pass! self "close")
        (let ((st (jhost-state self)))
          (when (fx> (vector-length st) 4) (vector-set! st 4 #t))))))
  jolt-nil)
;; PrintWriter(out[, autoFlush[, charset]]). An OutputStream target is wrapped
;; the way the JDK wraps it, new BufferedWriter(new OutputStreamWriter(out[, cs])),
;; so the stream receives bytes. A PrintStream keeps the text path it always had,
;; which is what (PrintWriter. System/out) relies on. autoFlush, slot 3, flushes
;; after println, printf and format, as the JDK's does.
(define pw-output-stream (jolt-symbol #f "java.io.OutputStream"))
(define (pw-wrap-output-stream t cs-args)
  (if (and (not (print-stream? t)) (jolt-truthy? (instance-check pw-output-stream t)))
      (host-new "java.io.BufferedWriter" (apply host-new "java.io.OutputStreamWriter" t cs-args))
      t))
;; PrintWriter(fileName[, csn | charset]) and PrintWriter(File[, ...]) open the
;; file as a FileOutputStream (truncating it, FileNotFoundException when it
;; cannot), with no autoFlush: their second argument is the charset.
(define (make-print-writer args)
  (let* ((t0 (wrapped-stream (if (pair? args) (car args) jolt-nil) "writer"))
         (rest (if (pair? args) (cdr args) '()))
         (file? (or (string? t0) (jolt-file? t0)))
         (auto? (and (not file?) (pair? rest) (jolt-truthy? (car rest))))
         (t (if file?
                (pw-wrap-output-stream (host-new "java.io.FileOutputStream" t0) rest)
                (pw-wrap-output-stream t0 (if (pair? rest) (cdr rest) '())))))
    (make-jstream "print-writer" (vector t #f (pw-writer-target? t) auto? #f) (stream-lock-over t))))
(define (pw-auto-flush! self)
  (let ((st (jhost-state self)))
    (when (and (fx> (vector-length st) 3) (vector-ref st 3))
      (pw-guarded self (lambda () (pw-pass! self "flush"))))))
(register-class-ctor! "PrintWriter" (lambda args (make-print-writer args)))
(register-class-ctor! "java.io.PrintWriter" (lambda args (make-print-writer args)))
(define (pw-print! self piece newline?)   ; print(char) too is text: write(s, 0, 1)
  (stream-call self #f
    (begin
      (pw-guarded self
        (lambda ()
          (when piece (pw-text! self piece))
          (when newline? (pw-newline! self))))
      (when newline? (pw-auto-flush! self)))))
(register-host-methods! "print-writer"
  ;; write takes (buf off len) and renders an int as its character; append takes
  ;; (csq start end) and renders everything as text. Sharing append-text between
  ;; them read the 3-arg write's LENGTH as an end index and printed (.write w 65)
  ;; as "65" rather than "A".
  (list (cons "write" (lambda (self x . rest)
                        (pw-guarded self
                          (lambda ()
                            (if (and (null? rest) (writer-int? x))
                                (pw-char! self (jnum->exact x))
                                (pw-text! self (writer-piece-range self x rest)))))
                        jolt-nil))
        (cons "print" (print-row pw-print! print-piece))
        (cons "print(Object)" (print-row pw-print! print-object-piece))
        (cons "print([C)" (print-row pw-print! (print-chars-piece "buf")))
        (cons "println" (println-by-name pw-print!))
        (cons "println(Object)" (println-row pw-print! print-object-piece))
        (cons "println([C)" (println-row pw-print! (print-chars-piece "buf")))
        (cons "append" (lambda (self x . rest)
                         (cond
                           ((and (null? rest) (or (char? x) (jsurr? x)))
                            (let ((c (if (char? x) (char->integer x) (jsurr-unit x))))
                              (stream-call self #f (pw-guarded self (lambda () (pw-char! self c))))))
                           (else
                            (let ((s (writer-append-text self x rest)))
                              (stream-call self #f (pw-guarded self (lambda () (pw-text! self s)))))))
                         self))
        (cons "printf" (lambda (self a . rest)
                         (jvm-format-pieces a rest
                           (lambda (piece) (pw-guarded self (lambda () (pw-text! self piece)))))
                         (pw-auto-flush! self)
                         self))
        (cons "format" (lambda (self a . rest)
                         (jvm-format-pieces a rest
                           (lambda (piece) (pw-guarded self (lambda () (pw-text! self piece)))))
                         (pw-auto-flush! self)
                         self))
        (cons "flush" (lambda (self) (pw-guarded self (lambda () (pw-pass! self "flush")))))
        (cons "close" pw-close!)
        ;; flush, then its own flag, then the target's answer when it has one: a
        ;; PrintWriter over System/out reports the process stream failing, as
        ;; the JDK's delegates to the PrintStream it wraps
        (cons "checkError" (lambda (self)
                             (unless (pw-closed? self)
                               (pw-guarded self (lambda () (pw-pass! self "flush"))))
                             (or (pw-trouble? self)
                                 (let ((t (pw-target self)))
                                   (and (jhost? t) (host-method-ref (jhost-tag t) "checkError")
                                        (jolt-truthy? (record-method-dispatch t "checkError" jolt-nil)))))))
        (cons "toString" host-object-tostring)))

;; PrintWriter-on — a PrintWriter over a writer that accumulates writes and, on
;; flush, hands the accumulated string to flush-fn and clears it, unless there is
;; none. close flushes, then calls close-fn if given; a second close does nothing.
;; (binding [*out* (PrintWriter-on f nil)] …) routes print/pr through it because
;; they write via the jhost's "write" method.
;; State is #(buffer flush-fn close-fn closed?), the buffer a box with the pieces written
;; since the last flush, newest first.
(define (pwo-buf self) (vector-ref (jhost-state self) 0))
(define (pwo-flush-fn self) (vector-ref (jhost-state self) 1))
(define (pwo-close-fn self) (vector-ref (jhost-state self) 2))
(define (pwo-closed? self) (vector-ref (jhost-state self) 3))
(define (pwo-text self) (strings-append (reverse (unbox (pwo-buf self)))))
(define (pwo-add! self s)
  (unless (fx=? (string-length s) 0)
    (stream-call self (pwo-put! self s) (pwo-put! self s))))
(define (pwo-put! self s)
  (let ((b (pwo-buf self))) (set-box! b (cons s (unbox b))) #t))
(define (pwo-flush! self)
  (let ((b (pwo-buf self)) (ff (pwo-flush-fn self)))
    (unless (or (pwo-closed? self) (null? (unbox b)))
      (unless (jolt-nil? ff) (jolt-invoke ff (pwo-text self)))
      (set-box! b '()))
    jolt-nil))
(define jolt-print-writer-on
  (case-lambda
    ((flush-fn close-fn) (jolt-print-writer-on flush-fn close-fn #f))
    ((flush-fn close-fn autoflush?)
     (make-print-writer
       (list (make-jstream "print-writer-on" (vector (box '()) flush-fn close-fn #f) (new-program-lock))
             autoflush?)))))
(register-host-methods! "print-writer-on"
  (list (cons "write" (lambda (self x . rest)
                        (pwo-add! self (sink-text self (writer-piece-range self x rest)))
                        jolt-nil))
        (cons "append" (lambda (self x . rest)
                         (pwo-add! self (sink-text self (writer-append-text self x rest)))
                         self))
        (cons "flush" pwo-flush!)
        (cons "close" (lambda (self)
                        (unless (pwo-closed? self)
                          (pwo-add! self (sink-text self ""))
                          (pwo-flush! self)
                          (vector-set! (jhost-state self) 3 #t)
                          (let ((cf (pwo-close-fn self)))
                            (unless (jolt-nil? cf) (jolt-invoke cf))))
                        jolt-nil))
        (cons "toString" pwo-text)))
(def-var! "clojure.core" "PrintWriter-on" jolt-print-writer-on)

;; ---- java.util.HashMap ------------------------------------------------------
;; A mutable map keyed by jolt values (hm-hash / Object.equals). State
;; #(chez-hashtable key-order modcount) — a Properties adds its defaults and
;; writethrough after them. Slot 2 is HashMap's modCount: a new key, a removed
;; key and every clear (an empty map's too) bump it; a put over an existing key
;; does not. The fail-fast views' iterators, forEach, replaceAll, the compute
;; family and the HashSet over the same storage watch it (jolt-i6iwq).
;; Constructors: () | (capacity) | (capacity load-factor) [sizing args ignored] |
;; (Map m) [copy]. Enough of the Map surface for libraries that build a fast lookup
;; (malli's fast-registry: (doto (HashMap. 1024 0.25) (.putAll m)) then .get).
;;
;; [1 2], an (ArrayList. [1 2]) and a program's own List of the two are one key, as are a
;; record and a map with its entries, so a collection is hashed by its hashCode, the one
;; hash that all of those share, spread as HashMap.hash does. A vector, map, set or record
;; keeps it (natives-misc.ss). Among the other values equal ones have one hasheq.
;; a hasheq as the table takes it: nonnegative, in 30 bits
(define-syntax hm-spread-hasheq
  (syntax-rules ()
    ((_ e) (let ((h e)) (bitwise-and (if (and (integer? h) (exact? h)) (abs h) 0) #x3FFFFFFF)))))
(define (hm-hash k)
  ;; A keyword already holds its signed 32-bit hasheq. Keep the same
  ;; nonnegative hash as the general path (also used for iteration order).
  ;; fxabs/fxand only when both fit a fixnum: on a 32-bit Chez a 32-bit
  ;; khash and #x3FFFFFFF are bignums, so use the generic exact-integer ops.
  (if (keyword-t? k)
      (let ((h (keyword-t-khash k)))
        (if (and (fixnum? h) (fixnum? #x3FFFFFFF))
            (fxand (fxabs h) #x3FFFFFFF)
            (bitwise-and (abs h) #x3FFFFFFF)))
      (if (or (string? k) (fixnum? k) (symbol-t? k) (flonum? k))
          (hm-spread-hasheq (jolt-hash k))
          (cond ((hm-kept-hashcode k) => hm-spread)
                ((or (number? k) (not (hm-hashcode-key? k))) (hm-spread-hasheq (jolt-hash k)))
                (else (hm-spread (jolt-java-hashcode k)))))))
;; a hashCode, spread for a table that takes its low bits as HashMap.hash spreads it
(define (hm-spread h)
  (if (fixnum? #x3FFFFFFF)
      (fxand (fxxor h (fxsrl (fxand h #xFFFFFFFF) 16)) #x3FFFFFFF)
      (bitwise-and (bitwise-xor h (bitwise-arithmetic-shift-right h 16)) #x3FFFFFFF)))
(define (hm-hashcode-key? k)
  (or (jolt-coll? k) (jrec? k)
      (if (jhost? k) (jutil-any-kind k)
          (or (jreify? k) (jolt-sequential? k) (htable-sorted? k) (jolt-lazyseq? k)))))
;; The family's key equality. Chez calls a table's equivalence with the STORED
;; key first; the JDK's HashMap, LinkedHashMap, HashSet, WeakHashMap,
;; ConcurrentHashMap and Map.of/Set.of all test `k == key || key.equals(k)`,
;; calling equals on the lookup key (the probe). The two orders agree for any
;; symmetric equals; they differ for one that is not, such as a transient strong
;; probe that knows how to match a weakly held key that only matches its own kind
;; (replikativ/spindel#489). java.util.Hashtable asks the stored key
;; (e.key.equals(key)) and keeps its own table (jutil-concurrent.ss). Two keys of one
;; bucket whose kept hashCodes differ are told apart by those, as the JDK does by the
;; hash in its node, so a lookup rarely compares two collections that are not equal.
(define (hm-key=? stored probe)
  (cond ((eq? stored probe) #t)
        ((keyword-t? probe) #f)
        ((hm-kept-hashcode probe)
         => (lambda (h)
              (let ((s (hm-kept-hashcode stored)))
                (and (or (not s) (= h s)) (objects-equals? probe stored)))))
        (else (objects-equals? probe stored))))
(define (hm-kept-hashcode k)
  (cond ((pvec? k) (hash-slot-hashcode (pvec-hasheq k)))
        ((pmap? k) (hash-slot-hashcode (pmap-hasheq k)))
        ((jrec? k) (hash-slot-hashcode (jrec-hasheq k)))
        ((pset? k) (hash-slot-hashcode (pset-hasheq k)))
        (else #f)))
(define (hm-tbl self) (vector-ref (jhost-state self) 0))
;; insertion order for iteration (seq/keySet/values/entrySet render
;; deterministically; the JVM's hash order is arbitrary, insertion order is the
;; deterministic superset jolt's small maps already use).
;; The slot holds the keys newest first, as a plain list, until the map needs more of
;; them: a walk of a large one (hm-keys-walk), which must not turn the list round each
;; time it begins, or the removal of a key that is not the newest, for which filtering
;; the list would be linear in the map. From then on it is an hm-order: OLD, the keys a
;; walk has turned, oldest first, and NEW, those put since, newest first. A walk begins
;; at OLD, and turns NEW behind it only when there are more in NEW, so that turning keeps
;; a put amortized O(1). A removal takes a key off either end. The first one that finds
;; its key at neither makes INDEX, and from there the lists hold cells (key . live?) and
;; INDEX the cell of each key: a removal clears its key's cell and a walk passes it by,
;; so a returning key sits where it was last inserted. Dead cells are swept once they
;; outnumber live keys, keeping a removal amortized O(1). A small map that never removes
;; keeps the plain list and pays nothing for this.
;; Two threads may walk one map that neither writes, so a walk that turns the lists makes
;; a new hm-order and stores it whole; only a put or a removal writes one in place.
(define-record-type hm-order
  (fields (mutable old) (mutable n-old) (mutable new) (mutable n-new) (mutable index) (mutable dead)))
(define (hm-ord self) (vector-ref (jhost-state self) 1))
(define (hm-ord! self v) (vector-set! (jhost-state self) 1 v))
;; the keys (or cells) CS, dead ones left out, ahead of ACC in the opposite order
(define (hm-turn cs ix acc)
  (cond ((null? cs) acc)
        ((and ix (not (cdar cs))) (hm-turn (cdr cs) ix acc))
        (else (hm-turn (cdr cs) ix (cons (car cs) acc)))))
(define (hm-order-turned o)
  (let* ((ix (hm-order-index o))
         (old (hm-turn (hm-turn (hm-order-old o) ix '()) ix (hm-turn (hm-order-new o) ix '()))))
    (make-hm-order old (length old) '() 0 ix 0)))
;; the map's hm-order, with OLD no shorter than NEW
(define (hm-order-to-walk self)
  (let ((o (hm-ord self)))
    (define (keep! o) (memory-order-release) (hm-ord! self o) o)
    (cond ((not (hm-order? o)) (keep! (make-hm-order (reverse o) (hashtable-size (hm-tbl self)) '() 0 #f 0)))
          ((fx>? (hm-order-n-new o) (hm-order-n-old o)) (keep! (hm-order-turned o)))
          (else o))))
;; the live keys, oldest first, as a walk (jutil-colls.ss walk-on)
(define (hm-order-walk o)
  (let ((ks (walk-queue (hm-order-old o) (hm-order-new o))))
    (if (hm-order-index o) (walk-project (lambda (c) (if (cdr c) (car c) walk-skip)) ks) ks)))
;; what F answers of each of them, in a list
(define (hm-order-map f o)
  (let ((ix (hm-order-index o)))
    (define (onto cs acc)
      (cond ((null? cs) acc)
            ((not ix) (onto (cdr cs) (cons (f (car cs)) acc)))
            ((cdar cs) (onto (cdr cs) (cons (f (caar cs)) acc)))
            (else (onto (cdr cs) acc))))
    (onto (reverse (hm-order-old o)) (onto (hm-order-new o) '()))))
(define (hm-order-index! self o)
  (let ((ix (hm-like-table self)))
    (define (cells ks) (map-flat (lambda (k) (let ((c (cons k #t))) (hashtable-set! ix k c) c)) ks))
    (hm-order-old-set! o (cells (hm-order-old o)))
    (hm-order-new-set! o (cells (hm-order-new o)))
    (hm-order-index-set! o ix)
    ix))
;; takes K, which SAME? knows its own by, out of the order
(define (hm-order-drop! self o k same?)
  (define (pop-new!)
    (hm-order-new-set! o (cdr (hm-order-new o))) (hm-order-n-new-set! o (fx- (hm-order-n-new o) 1)))
  (define (pop-old!)
    (hm-order-old-set! o (cdr (hm-order-old o))) (hm-order-n-old-set! o (fx- (hm-order-n-old o) 1)))
  (define (drop-cell! ix)
    (let ((c (hashtable-ref ix k #f)) (new (hm-order-new o)) (old (hm-order-old o)))
      (when c
        (hashtable-delete! ix k)
        (set-cdr! c #f)
        (cond ((and (pair? new) (eq? c (car new))) (pop-new!))
              ;; the dead ones behind it go too, so that a walk begins at a live key
              ((and (pair? old) (eq? c (car old)))
               (let loop ()
                 (pop-old!)
                 (when (and (pair? (hm-order-old o)) (not (cdar (hm-order-old o)))) (loop))))
              (else
               (hm-order-dead-set! o (fx+ (hm-order-dead o) 1))
               (when (fx>? (hm-order-dead o) (fx+ (hashtable-size (hm-tbl self)) 32))
                 (hm-ord! self (hm-order-turned o))))))))
  (let ((new (hm-order-new o)) (old (hm-order-old o)) (ix (hm-order-index o)))
    (cond (ix (drop-cell! ix))
          ((and (pair? new) (same? (car new) k)) (pop-new!))
          ((and (pair? old) (same? (car old) k)) (pop-old!))
          (else (drop-cell! (hm-order-index! self o))))))
;; slot 3 is a ConcurrentHashMap's claims (chm-claim!); '() elsewhere
(define (hm-state tbl ord) (vector tbl ord 0 '()))
;; A ConcurrentHashMap's state adds slot 4, its private monitor, which every
;; write and every walk of the key order holds, and slot 5, how many threads
;; wait in chm-await-key! for another's claim on a key to end.
(define (chm-state tbl) (vector tbl '() 0 '() (make-monitor) 0))
(define (hm-chm? self) (string=? (jhost-tag self) "chm"))
;; Before a second thread exists (jolt-mt?, values.ss) there is no writer to
;; exclude, so the body runs as it is: the monitor is most of a single-threaded
;; put's cost. Unless another owner holds a claim (chm-claim!): fibers drained on
;; this one thread can, and waiting that claim out needs the monitor.
(define-syntax with-chm
  (syntax-rules ()
    ((_ self e ...)
     (let ((st (jhost-state self)))
       (if (and (not jolt-mt?) (chm-claims-mine? st))
           (begin e ...)
           (jolt-call-with-monitor (vector-ref st 4) (lambda () e ...)))))))
;; A Properties is synchronized on itself, as the JDK's writes are: slot 5 holds
;; its own monitor, so (locking props ...) excludes its methods. The same
;; single-threaded shortcut as with-chm, unless this thread holds the monitor
;; already (a locking block around the call) and so must enter it again.
(define (props-state tbl ord defaults writethrough)
  (vector tbl ord 0 defaults writethrough #f))
(define (props-own-monitor! self) (vector-set! (jhost-state self) 5 (object-monitor self)) self)
(define-syntax with-props
  (syntax-rules ()
    ((_ self e ...)
     (let ((m (vector-ref (jhost-state self) 5)))
       (if (and (not jolt-mt?) (not (vector-ref m monitor-i-owner)))
           (begin e ...)
           (jolt-call-with-monitor m (lambda () e ...)))))))
;; The body under the lock of a map of the family that has one; the state of any other is
;; the four slots of hm-state.
(define-syntax with-hm
  (syntax-rules ()
    ((_ self e ...)
     (cond ((fx=? (vector-length (jhost-state self)) 4) e ...)
           ((hm-chm? self) (with-chm self e ...))
           (else (with-props self e ...))))))
(define (chm-claims-mine? st)
  (let ((cs (vector-ref st 3)))
    (or (null? cs)
        (let ((me (chm-owner))) (for-all (lambda (c) (eqv? (chm-claim-owner c) me)) cs)))))
(define (hm-mc self) (vector-ref (jhost-state self) 2))
(define-syntax hm-bump!
  ;; inline: every new key and every removal pays it
  (syntax-rules ()
    ((_ self) (let ((st (jhost-state self)))
                (vector-set! st 2 (fxand (fx+ (vector-ref st 2) 1) #x3fffffff))))))
;; A WeakHashMap's table is weak, so it cannot keep its keys in a list: its slot
;; holds a version token instead, a fresh one per structural change (what a
;; view's iterator checks), and its keys come from the table, in the table's
;; order, as the JDK's come in hash order.
(define (hm-weak? self) (hashtable-weak? (hm-tbl self)))
(define hm-absent (list 'hm-absent))
;; K mapped to V, and last in the key order when it is new. Answers the value it had, nil
;; for none.
(define (hm-put! self k v)
  (let ((old (hashtable-ref (hm-tbl self) k hm-absent)))
    (cond ((eq? old hm-absent) (hm-put-new! self k v) jolt-nil)
          (else (hashtable-set! (hm-tbl self) k v) old))))
;; The tables hash K before the order lists it, for K may be the collection itself.
(define (hm-put-new! self k v)
  (let* ((o (hm-ord self))
         (ix (and (hm-order? o) (hm-order-index o)))
         (cell (if ix (cons k #t) k)))
    (when ix (hashtable-set! ix k cell))
    (hashtable-set! (hm-tbl self) k v)
    (hm-bump! self)
    (cond ((hm-weak? self) (hm-ord! self (list 'v)))
          ((hm-order? o)
           (hm-order-n-new-set! o (fx+ (hm-order-n-new o) 1))
           (hm-order-new-set! o (cons cell (hm-order-new o))))
          (else (hm-ord! self (cons k o))))))
;; values compare as the map's keys do: by identity in an IdentityHashMap
(define (hm-veq? self a b)
  (if (eq? (hashtable-equivalence-function (hm-tbl self)) eq?) (eq? a b) (objects-equals? a b)))
;; an empty table of this map's kind (weak, identity, or equality-keyed)
(define (hm-like-table self)
  (let* ((t (hm-tbl self)) (same-key? (hashtable-equivalence-function t)))
    (cond ((hashtable-weak? t) (if (eq? same-key? eq?) (make-weak-eq-hashtable)
                                                      (make-weak-hashtable hm-hash same-key?)))
          ((eq? same-key? eq?) (make-eq-hashtable))
          (else (make-hashtable hm-hash same-key?)))))
;; A removal detaches what was handed out for the key (an entrySet node keeps
;; the value it last saw, as the JDK's removed Node does); jutil-coll-views.ss
;; installs the hook once a map has handed one out.
(define hm-detach-hook #f)
(define (hm-drop-key! self k)
  (when hm-detach-hook (hm-detach-hook self k))
  (hm-bump! self)
  ;; k is already out of the table. Popping the newest key (a stack-like use)
  ;; leaves a plain list plain; the front check goes by the table's own key
  ;; equivalence (two equal keys are two keys in an IdentityHashMap).
  (if (hm-weak? self)
      (hm-ord! self (list 'v))
      (let ((o (hm-ord self)) (same? (hashtable-equivalence-function (hm-tbl self))))
        (cond ((null? o))
              ((and (pair? o) (same? (car o) k)) (hm-ord! self (cdr o)))
              (else (hm-order-drop! self (hm-order-to-walk self) k same?))))))
(define (hm-clear! self)
  (when hm-detach-hook (hm-detach-hook self hm-detach-hook))
  (hm-bump! self)
  (hashtable-clear! (hm-tbl self))
  (hm-ord! self (if (hm-weak? self) (list 'v) '())))
;; A ConcurrentHashMap's and a Properties' walks take the order and the values
;; under the map's lock, so a walk racing a write sees each key with the value it
;; had, never a key whose value a remove already took.
(define (hm-keys-ordered self) (with-hm self (hm-keys-ordered* self)))
(define (hm-pairs-ordered self)          ; ((k . v) ...) in the map's order
  (define (pairs) (let ((t (hm-tbl self))) (map-flat (lambda (k) (cons k (hashtable-ref t k jolt-nil))) (hm-keys-ordered* self))))
  (with-hm self (pairs)))
(define (hm-keys-ordered* self)
  (if (hm-weak? self)
      ;; by hash: the same keys come out in the same order whatever the
      ;; history of the table (an image restore included). Not the JDK's bucket
      ;; order (known-divergences); the Map contract leaves it unspecified
      (map-flat cdr (list-sort (lambda (a b) (< (car a) (car b)))
                          (map-flat (lambda (k) (cons (hm-hash k) k)) (vector->list (hashtable-keys (hm-tbl self))))))
      (let ((o (hm-ord self)))
        (cond ((not (hm-order? o)) (reverse o))
              ((and (null? (hm-order-new o)) (not (hm-order-index o))) (hm-order-old o))
              (else (hm-order-map jutil-identity o))))))
;; The map's keys as a walk (jutil-colls.ss walk-on), taken under its lock where
;; hm-keys-ordered is. A small map's are read whole, and so are a WeakHashMap's.
(define (hm-reads-whole? self) (or (fx<=? (hashtable-size (hm-tbl self)) 64) (hm-weak? self)))
(define (hm-keys-walk self)
  (define (walk) (hm-order-walk (hm-order-to-walk self)))
  (if (hm-reads-whole? self) (hm-keys-ordered self) (with-hm self (walk))))
;; what F answers of each key, as a walk
(define (hm-keys-walk-map self f)
  (if (hm-reads-whole? self) (hm-keys-ordered-map self f) (walk-project f (hm-keys-walk self))))
;; (map f (hm-keys-ordered self)) in one pass: the newest-first key list folds
;; straight into an oldest-first result, with no reversed copy to map over.
;; Under the map's lock where hm-keys-ordered takes one.
(define (hm-keys-ordered-map self f)
  (define (walk)
    (if (hm-weak? self)
        (map f (hm-keys-ordered* self))
        (let ((o (hm-ord self)))
          (if (hm-order? o)
              (hm-order-map f o)
              (let loop ((ks o) (acc '()))
                (if (null? ks) acc (loop (cdr ks) (cons (f (car ks)) acc))))))))
  (with-hm self (walk)))
;; A hashmap-shaped jhost: the HashMap family and java.util.Properties, which is
;; a Hashtable with two string-typed accessors on top and so carries the same
;; #(table key-order) state. One predicate for every question about that shape —
;; seq, count, contains?, get, copy-into — so a new member of the family cannot
;; be map-like through one of them and opaque through another.
(define-jhost-tag-pred (hm-hashmap? t)
  (or (string=? t "hashmap") (string=? t "properties") (string=? t "chm")
      (string=? t "jx-weak-hashmap") (string=? t "jx-identity-hashmap")
      (string=? t "jolt-env-map")))
(define (hm-copy-into-ordered! self src)  ; copy a jolt map or hashmap, keeping insertion order
  (if (hm-hashmap? src)
      (for-each (lambda (kv) (hm-put! self (car kv) (cdr kv))) (hm-pairs-ordered src))
      (for-each (lambda (e) (hm-put! self (jolt-nth e 0) (jolt-nth e 1))) (jutil-map-arg-elems src))))
(register-class-ctor! "HashMap"
  (let ((new (lambda () (make-jhost "hashmap" (hm-state (make-hashtable hm-hash hm-key=?) '())))))
    (case-lambda
      (() (new))
      ((x) (if (ctor-int-arg? x)
               (begin (hash-ctor-sizes "java.util.HashMap" x) (new))
               (let ((self (new)))
                 (hm-copy-into-ordered! self (ctor-map "java.util.HashMap" x))
                 self)))
      ((cap lf) (hash-ctor-sizes "java.util.HashMap" cap lf) (new))
      (_ (throw-no-ctor "java.util.HashMap")))))
;; How a HashMap-shaped map's own walks and compute methods answer a change
;; made under them: a HashMap checks its modCount once a forEach / replaceAll
;; walk ends and around each compute-family function; an IdentityHashMap and a
;; WeakHashMap after every element (their compute methods are Map's defaults,
;; which check nothing); a ConcurrentHashMap and a Properties never.
(define (hm-ff-kind self)
  (let ((t (jhost-tag self)))
    (cond ((string=? t "hashmap") 'end)
          ((or (string=? t "jx-weak-hashmap") (string=? t "jx-identity-hashmap")) 'step)
          (else #f))))
;; (f k v) over the map in its order. Under a HashMap's walk a key removed by
;; an earlier call is not reached, as the JDK's table walk does not reach an
;; unlinked node.
(define (hm-walk self f)
  (let ((kind (hm-ff-kind self)) (t (hm-tbl self)) (mc (hm-mc self)))
    (if kind
        (for-each (lambda (k)
                    (case kind
                      ((end) (when (or (fx=? mc (hm-mc self)) (hashtable-contains? t k))
                               (f k (hashtable-ref t k jolt-nil))))
                      (else (f k (hashtable-ref t k jolt-nil))
                            (unless (fx=? mc (hm-mc self)) (jutil-cme!)))))
                  (hm-keys-ordered self))
        ;; weakly consistent: the entries as they stood when the walk began
        (for-each (lambda (kv) (f (car kv) (cdr kv))) (hm-pairs-ordered self)))
    (when (and (eq? kind 'end) (not (fx=? mc (hm-mc self)))) (jutil-cme!))
    jolt-nil))
;; a HashMap's compute family: a function that changed the map's structure is
;; a ConcurrentModificationException once it returns
(define (hm-apply-checked self f method . args)
  (if (eq? (hm-ff-kind self) 'end)
      (let* ((mc (hm-mc self)) (v (apply jolt-fi-call f method args)))
        (unless (fx=? mc (hm-mc self)) (jutil-cme!))
        v)
      (apply jolt-fi-call f method args)))
;; jolt-fi-call (records-dispatch.ss) calls the java.util.function argument.
(define hashmap-methods
  (jutil-fn-rows (list (cons "put" hm-put!)
        (cons "get" (lambda (self k) (hashtable-ref (hm-tbl self) k jolt-nil)))
        (cons "getOrDefault" (lambda (self k d) (hashtable-ref (hm-tbl self) k d)))
        ;; The java.util.Map default methods. A mapping to null counts as absent,
        ;; like the JVM's, and each returns what the JVM's returns (putIfAbsent
        ;; the PREVIOUS value — nil when it did insert; the compute/merge family
        ;; the NEW value). The function argument is called through jolt-invoke,
        ;; so a Clojure fn, a reify'd Function/BiFunction and a jolt keyword all
        ;; work as the mapper.
        (cons "putIfAbsent" (lambda (self k v)
          (let ((old (hashtable-ref (hm-tbl self) k jolt-nil)))
            (if (jolt-nil? old)
                (begin (hm-put! self k v) jolt-nil)
                old))))
        (cons "computeIfAbsent" (lambda (self k f)
          (let ((old (hashtable-ref (hm-tbl self) k jolt-nil)))
            (if (jolt-nil? old)
                (let ((v (hm-apply-checked self f "apply" k)))
                  (unless (jolt-nil? v) (hm-put! self k v))
                  v)
                old))))
        (cons "computeIfPresent" (lambda (self k f)
          (let ((old (hashtable-ref (hm-tbl self) k jolt-nil)))
            (if (jolt-nil? old)
                jolt-nil
                (let ((v (hm-apply-checked self f "apply" k old)))
                  (if (jolt-nil? v)
                      (begin (hashtable-delete! (hm-tbl self) k) (hm-drop-key! self k) jolt-nil)
                      (begin (hm-put! self k v) v)))))))
        (cons "compute" (lambda (self k f)
          (let* ((old (hashtable-ref (hm-tbl self) k jolt-nil))
                 (v (hm-apply-checked self f "apply" k old)))
            (cond ((not (jolt-nil? v)) (hm-put! self k v) v)
                  ;; a nil result removes a key that is present, mapped to nil included
                  ((not (hashtable-contains? (hm-tbl self) k)) jolt-nil)
                  (else (hashtable-delete! (hm-tbl self) k) (hm-drop-key! self k) jolt-nil)))))
        (cons "merge" (lambda (self k v f)
          (check-merge-args! v f)
          (let* ((old (hashtable-ref (hm-tbl self) k jolt-nil))
                 (v (if (jolt-nil? old) v (hm-apply-checked self f "apply" old v))))
            (cond ((not (jolt-nil? v)) (hm-put! self k v) v)
                  ;; an absent key stays absent, the key order untouched
                  ((not (hashtable-contains? (hm-tbl self) k)) jolt-nil)
                  (else (hashtable-delete! (hm-tbl self) k) (hm-drop-key! self k) jolt-nil)))))
        ;; replace only touches a key that is already mapped — including one
        ;; mapped to nil, which is why this asks containsKey rather than reading
        ;; the value like putIfAbsent does.
        (cons "replace" (case-lambda
          ((self k v)
           (if (hashtable-contains? (hm-tbl self) k)
               (let ((old (hashtable-ref (hm-tbl self) k jolt-nil)))
                 (hashtable-set! (hm-tbl self) k v) old)
               jolt-nil))
          ((self k old v)
           (let ((cur (hashtable-ref (hm-tbl self) k hm-absent)))
             (and (not (eq? cur hm-absent)) (objects-equals? cur old)
                  (begin (hashtable-set! (hm-tbl self) k v) #t))))))
        (cons "forEach" (lambda (self f)
          (hm-walk self (lambda (k v) (jolt-fi-call f "accept" k v)))))
        ;; Map.replaceAll(BiFunction): every value becomes f(key, value); a key
        ;; the function removed stays removed
        (cons "replaceAll" (lambda (self f)
          (let ((t (hm-tbl self)) (mc (hm-mc self)))
            (hm-walk self (lambda (k v)
                            (let ((nv (jolt-fi-call f "apply" k v)))
                              (when (or (fx=? mc (hm-mc self)) (hashtable-contains? t k))
                                (hashtable-set! t k nv))))))))
        (cons "containsKey" (lambda (self k) (if (hashtable-contains? (hm-tbl self) k) #t #f)))
        (cons "containsValue" (lambda (self v)
          (let ((found #f))
            (vector-for-each (lambda (k) (when (hm-veq? self v (hashtable-ref (hm-tbl self) k jolt-nil)) (set! found #t)))
                             (hashtable-keys (hm-tbl self))) found)))
        (cons "size" (lambda (self) (hashtable-size (hm-tbl self))))
        (cons "isEmpty" (lambda (self) (= 0 (hashtable-size (hm-tbl self)))))
        (cons "remove" (case-lambda
                         ;; a key that is not there changes nothing, so the
                         ;; key order (what a view's iterator checks) is untouched
                         ((self k) (if (hashtable-contains? (hm-tbl self) k)
                                       (let ((old (hashtable-ref (hm-tbl self) k jolt-nil)))
                                         (hashtable-delete! (hm-tbl self) k)
                                         (hm-drop-key! self k) old)
                                       jolt-nil))
                         ;; remove(key, value): only when mapped to exactly that
                         ((self k v) (if (and (hashtable-contains? (hm-tbl self) k)
                                              (hm-veq? self v (hashtable-ref (hm-tbl self) k jolt-nil)))
                                         (begin (hashtable-delete! (hm-tbl self) k) (hm-drop-key! self k) #t)
                                         #f))))
        (cons "clone" (lambda (self)
                        (let ((m (make-jhost (jhost-tag self) (hm-state (hm-like-table self) (if (hm-weak? self) (list 'v) '())))))
                          (hm-copy-into-ordered! m self)
                          m)))
        (cons "clear" (lambda (self) (hm-clear! self) jolt-nil))
        (cons "putAll" (lambda (self m) (hm-copy-into-ordered! self m) jolt-nil))
        ;; keySet / values / entrySet are live views (jutil-coll-views.ss), as
        ;; the JDK's HashMap$KeySet / $Values / $EntrySet are
        (cons "keySet" (lambda (self) (jutil-view self 0 (lambda () (make-jhost "jx-hm-keyset" (vector self))))))
        (cons "values" (lambda (self) (jutil-view self 1 (lambda () (make-jhost "jx-hm-values" (vector self))))))
        (cons "entrySet" (lambda (self) (jutil-view self 2 (lambda () (make-jhost "jx-hm-entryset" (vector self)))))))))
(register-host-methods! "hashmap" hashmap-methods)
(register-host-methods! "jx-weak-hashmap" hashmap-methods)
(register-host-methods! "jx-identity-hashmap" hashmap-methods)

;; java.util.Properties — a Hashtable of strings with getProperty/setProperty and
;; a DEFAULTS chain. The JVM is precise about which operations see that chain:
;; getProperty, propertyNames and stringPropertyNames do; the inherited Hashtable
;; surface (get, containsKey, keySet, values, size) does NOT. Checked against the
;; reference — a Properties holding only defaults answers isEmpty true and an
;; empty keySet, while its propertyNames lists them.
;;
;; The WRITE-THROUGH target is jolt's own. jolt computes most system properties on
;; read (user.dir tracks the source roots, java.class.path the resolved paths), so
;; the object System/getProperties hands back cannot be where they are kept; but a
;; setProperty through it must be what System/getProperty reports, and the other way
;; round, so writes go to both.
;;
;; System/getProperties used to return a plain map, which answered .getProperty
;; as a key lookup and so read nil for every system property — how a library that
;; reads them through the Properties API saw nothing.
(define (make-properties-jhost . defaults)
  (props-own-monitor!
    (make-jhost "properties"
                (props-state (make-hashtable hm-hash hm-key=?) (quote ())
                             (if (pair? defaults) (car defaults) #f) #f))))
(define (props-slot self i)
  (let ((st (jhost-state self)))
    (and (fx>? (vector-length st) i) (vector-ref st i))))
(define (props-defaults self) (props-slot self 3))
(define (props-writethrough self) (props-slot self 4))
;; getProperty answers only STRING values, as on the JVM: a non-string mapping is
;; invisible to it (get still sees it) and the default is returned instead. The
;; defaults are themselves searched by getProperty, so a Properties whose
;; defaults is another Properties walks the WHOLE chain, as the JVM's recursive
;; defaults.getProperty does.
(define (props-string-ref self k dflt)
  (let ((v (hashtable-ref (hm-tbl self) k jolt-nil)))
    (cond ((string? v) v)
          ((not (jolt-nil? v)) dflt)
          (else (let ((d (props-defaults self)))
                  (cond ((not d) dflt)
                        ((and (jhost? d) (string=? (jhost-tag d) "properties"))
                         (props-string-ref d k dflt))
                        (else (let ((dv (jolt-get d k jolt-nil)))
                                (if (string? dv) dv dflt)))))))))
;; every name the object can answer for: its own keys plus its defaults' — down
;; the whole chain, since propertyNames enumerates it all on the JVM too.
(define (props-names self)
  (let* ((own (hm-keys-ordered self))
         (d (props-defaults self))
         (inherited
          (cond ((not d) (quote ()))
                ((and (jhost? d) (string=? (jhost-tag d) "properties")) (props-names d))
                (else (seq->list (jolt-keys d))))))
    (append own
            (filter (lambda (k) (not (hashtable-contains? (hm-tbl self) k))) inherited))))
(define (props-put! self k v)
  (hm-put! self k v)
  (let ((wt (props-writethrough self)))
    (when wt (jolt-with-mutex sys-prop-mu (hashtable-set! wt k (jolt-str-piece v))))))
;; --- Properties.load ---------------------------------------------------------
;; The JDK's .properties line format (Properties.load0 / LineReader / loadConvert):
;; blank lines and lines whose first non-whitespace char is # or ! are skipped;
;; a line ending in an odd number of backslashes continues on the next line with
;; its leading whitespace skipped; the key ends at the first unescaped =, : or
;; whitespace, then whitespace and one =/: separator are skipped before the value;
;; \t \n \r \f \uXXXX are unescaped and any other escaped char stands for itself.
(define (props-ws-char? c)
  (let ((n (char->integer c))) (or (= n 32) (= n 9) (= n 12))))
(define (props-hex-value c)
  (let ((n (char->integer c)))
    (cond ((and (>= n 48) (<= n 57)) (- n 48))
          ((and (>= n 65) (<= n 70)) (- n 55))
          ((and (>= n 97) (<= n 102)) (- n 87))
          (else -1))))
(define (props-unescape s)
  (let ((n (string-length s)))
    (let loop ((i 0) (out '()))
      (cond
        ((fx>=? i n) (jolt-str-units (reverse out)))
        ((char=? (string-ref s i) #\\)
         (if (fx>=? (fx+ i 1) n)
             (loop (fx+ i 1) out)
             (let ((c (string-ref s (fx+ i 1))))
               (case c
                 ((#\t) (loop (fx+ i 2) (cons #\tab out)))
                 ((#\n) (loop (fx+ i 2) (cons #\newline out)))
                 ((#\r) (loop (fx+ i 2) (cons #\return out)))
                 ((#\f) (loop (fx+ i 2) (cons (integer->char 12) out)))
                 ((#\u)
                  (when (fx>? (fx+ i 6) n)
                    (throw-jvm 'IllegalArgumentException "Malformed \\uxxxx encoding."))
                  (let hex ((k 0) (v 0))
                    (if (fx=? k 4)
                        (loop (fx+ i 6) (cons (jolt-code-point->char v) out))
                        (let ((d (props-hex-value (string-ref s (fx+ i 2 k)))))
                          (if (< d 0)
                              (throw-jvm 'IllegalArgumentException "Malformed \\uxxxx encoding.")
                              (hex (fx+ k 1) (+ (* v 16) d)))))))
                 (else (loop (fx+ i 2) (cons c out)))))))
        (else (loop (fx+ i 1) (cons (string-ref s i) out)))))))
(define (props-process-line self line)
  (let* ((n (string-length line))
         (key-end n)
         (value-start n)
         (ws-stop? #f))
    (let scan ((k 0))
      (cond
        ((fx>=? k n) (set! key-end n) (set! value-start n))
        ((char=? (string-ref line k) #\\)
         (let ((k2 (fx+ k 1)))
           (if (fx>=? k2 n)
               (begin (set! key-end k2) (set! value-start k2))
               (scan (fx+ k2 1)))))
        ((or (char=? (string-ref line k) #\=) (char=? (string-ref line k) #\:))
         (set! key-end k) (set! value-start (fx+ k 1)))
        ((props-ws-char? (string-ref line k))
         (set! key-end k) (set! value-start (fx+ k 1)) (set! ws-stop? #t))
        (else (scan (fx+ k 1)))))
    (let skip ((vs value-start))
      (cond
        ((and (fx<? vs n) (props-ws-char? (string-ref line vs))) (skip (fx+ vs 1)))
        ((and ws-stop? (fx<? vs n)
              (or (char=? (string-ref line vs) #\=) (char=? (string-ref line vs) #\:)))
         (let skip2 ((vs2 (fx+ vs 1)))
           (if (and (fx<? vs2 n) (props-ws-char? (string-ref line vs2)))
               (skip2 (fx+ vs2 1))
               (set! value-start vs2))))
        (else (set! value-start vs))))
    (props-put! self
                (props-unescape (substring line 0 key-end))
                (props-unescape (substring line value-start n)))))
;; One logical line from TEXT at START, as the JDK 21 LineReader.readLine:
;; continuation, comment and blank-line rules included. Returns (values line
;; next-index), line #f at EOF; a line reduced to empty by a trailing backslash
;; is still a line (""), which load0 stores under the empty key.
(define (props-next-line text start)
  (let ((n (string-length text)))
    (define (finish line len preceding-bs)
      (let* ((line (if preceding-bs (cdr line) line))
             (len (if preceding-bs (fx- len 1) len)))
        (if (fx=? len 0) "" (list->string (reverse line)))))
    (let loop ((i start) (line '()) (len 0) (skip-white #t)
               (appended-begin #f) (preceding-bs #f))
      (if (fx>=? i n)
          (if (fx=? len 0)
              (values #f i)
              (values (finish line len preceding-bs) i))
          (let* ((c (string-ref text i)) (i2 (fx+ i 1)))
            (cond
              ((and skip-white (props-ws-char? c))
               (loop i2 line len #t appended-begin preceding-bs))
              ((and skip-white (not appended-begin)
                    (or (char=? c #\newline) (char=? c #\return)))
               (loop i2 line len #t appended-begin preceding-bs))
              ((and (fx=? len 0) (or (char=? c #\#) (char=? c #\!)))
               ;; Comment: consume the rest of the physical line, newline too.
               (let consume ((j i2))
                 (cond
                   ((fx>=? j n) (values #f j))
                   ((let ((d (string-ref text j)))
                      (or (char=? d #\newline) (char=? d #\return)))
                    (loop (fx+ j 1) '() 0 #t #f #f))
                   (else (consume (fx+ j 1))))))
              (else
               (cond
                 ((and (not (char=? c #\newline)) (not (char=? c #\return)))
                  (loop i2 (cons c line) (fx+ len 1) #f #f
                        (if (char=? c #\\) (not preceding-bs) #f)))
                 ((fx=? len 0)
                  (loop i2 '() 0 #t #f #f))
                 ;; JDK reads ahead at EOL before the continuation branch, so a
                 ;; trailing backslash on the very last line returns len-1.
                 ((fx>=? i2 n)
                  (values (finish line len preceding-bs) i2))
                 (preceding-bs
                  (let ((i3 (if (and (char=? c #\return) (fx<? i2 n)
                                     (char=? (string-ref text i2) #\newline))
                                (fx+ i2 1) i2)))
                    (loop i3 (cdr line) (fx- len 1) #t #t #f)))
                 (else
                  (values (list->string (reverse line)) i2))))))))))
(define (props-load-text self text)
  (let loop ((i 0))
    (let-values (((line next) (props-next-line text i)))
      (when line
        (props-process-line self line)
        (loop next)))))
(define (props-load-stream in)
  (let loop ((chars '()))
    (let ((b (stream-read-byte in)))
      (if (eof-object? b)
          (list->string (reverse chars))
          (loop (cons (integer->char b) chars))))))
(define (props-load self x)
  (when (jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil))
  (props-load-text self
    (if (or (in-stream? x) (user-in-stream? x))
        (props-load-stream x)
        (drain-reader x)))
  jolt-nil)

;; The mappings are in a ConcurrentHashMap on the JDK, which takes no null: how many of
;; a method's leading arguments may not be one. remove(key, null) removes nothing.
(define props-non-null
  '(("get" . 1) ("getOrDefault" . 1) ("containsKey" . 1) ("containsValue" . 1) ("contains" . 1)
    ("getProperty" . 1) ("remove" . 1) ("put" . 2) ("putIfAbsent" . 2) ("setProperty" . 2)
    ("replace" . 3) ("computeIfAbsent" . 2) ("computeIfPresent" . 2) ("compute" . 2) ("merge" . 3)))
(define (props-refusing-null n proc)
  (make-arity-wrapper-procedure
    (case-lambda
      ((self a) (jutil-need-arg a) (proc self a))
      ((self a b)
       (jutil-need-arg a)
       (when (fx>? n 1) (jutil-need-arg b))
       (proc self a b))
      ((self a b c)
       (jutil-need-arg a)
       (when (fx>? n 1) (jutil-need-arg b))
       (when (fx>? n 2) (jutil-need-arg c))
       (proc self a b c))
      ((self . r) (apply proc self r)))
    (procedure-arity-mask proc)
    #f))
;; What else changes a map does so in a System/getProperties through its own put and
;; remove (Map's default methods, coll-defaults.ss), which send the change on.
(define props-by-put
  '("putIfAbsent" "replace" "replaceAll" "computeIfAbsent" "computeIfPresent" "compute" "merge"))
(define (props-sending-on name proc)
  (make-arity-wrapper-procedure
    (lambda (self . args)
      (apply (if (props-writethrough self) (cd-map-default name (length args)) proc) self args))
    (procedure-arity-mask proc)
    #f))

;; the System properties' writethrough table (host-static-methods.ss) is shared
;; with System/setProperty, so its writes take that table's mutex
(define props-methods
  (append
    hashmap-methods
    (list
      (cons "load" props-load)
      (cons "getProperty" (case-lambda ((self k) (props-string-ref self k jolt-nil))
                                       ((self k dflt) (props-string-ref self k dflt))))
      ;; setProperty delegates to put on the JVM, so it returns THIS object's
      ;; previous value and never the one it was shadowing in the defaults.
      (cons "setProperty" (lambda (self k v)
                            (let ((old (hashtable-ref (hm-tbl self) k jolt-nil)))
                              (props-put! self k (jolt-str-piece v))
                              old)))
      (cons "put" (lambda (self k v)
                    (let ((old (hashtable-ref (hm-tbl self) k jolt-nil)))
                      (props-put! self k v) old)))
      (cons "putAll" (lambda (self m)
                       (for-each (lambda (e)
                                   (let ((k (jolt-nth e 0)) (v (jolt-nth e 1)))
                                     (jutil-need-arg k)
                                     (jutil-need-arg v)
                                     (props-put! self k v)))
                                 (jutil-map-arg-elems m))
                       jolt-nil))
      (cons "remove" (letrec ((rm (case-lambda
                                    ((self k)
                                     (let ((old (hashtable-ref (hm-tbl self) k jolt-nil)))
                                       ;; an absent key changes nothing, the key order included
                                       (when (hashtable-contains? (hm-tbl self) k)
                                         (hashtable-delete! (hm-tbl self) k)
                                         (hm-drop-key! self k))
                                       (let ((wt (props-writethrough self)))
                                         (when wt (jolt-with-mutex sys-prop-mu (hashtable-delete! wt k))))
                                       old))
                                    ;; remove(key, value): only when mapped to exactly that
                                    ((self k v)
                                     (and (hashtable-contains? (hm-tbl self) k)
                                          (objects-equals? v (hashtable-ref (hm-tbl self) k jolt-nil))
                                          (begin (rm self k) #t))))))
                       rm))
      (cons "clear" (lambda (self)
                      (hm-clear! self)
                      (let ((wt (props-writethrough self)))
                        (when wt (jolt-with-mutex sys-prop-mu (hashtable-clear! wt))))
                      jolt-nil))
      ;; the two enumerations that DO span the defaults chain.
      (cons "stringPropertyNames"
            (lambda (self) (apply jolt-hash-set
                             (filter (lambda (k) (string? (props-string-ref self k #f)))
                                     (props-names self)))))
      (cons "propertyNames" (lambda (self) (seq-enumeration (list->cseq (props-names self)))))
      ;; Hashtable's, over the object's own mappings
      (cons "keys" (lambda (self) (seq-enumeration (list->cseq (hm-keys-ordered self)))))
      (cons "elements" (lambda (self) (seq-enumeration (list->cseq (map-flat cdr (hm-pairs-ordered self))))))
      (cons "contains" (cdr (assoc "containsValue" hashmap-methods)))
      (cons "clone" (lambda (self)
                      (let ((c (if (props-defaults self) (make-properties-jhost (props-defaults self)) (make-properties-jhost))))
                        (hm-copy-into-ordered! c self)
                        c))))))
;; The JDK's Properties synchronizes every write and forEach on the object (a
;; compute function runs under it there too); reads go to its table unlocked.
(define props-synchronized
  '("put" "putIfAbsent" "setProperty" "load" "remove" "clear" "putAll" "replace" "replaceAll"
    "merge" "compute" "computeIfAbsent" "computeIfPresent" "forEach"))
(define (props-locked proc)
  (make-arity-wrapper-procedure
    (case-lambda
      ((self) (with-props self (proc self)))
      ((self a) (with-props self (proc self a)))
      ((self a b) (with-props self (proc self a b)))
      ((self a b c) (with-props self (proc self a b c)))
      ((self . r) (with-props self (apply proc self r))))
    (procedure-arity-mask proc)
    #f))
(register-host-methods! "properties"
  (map (lambda (m)
         (let* ((name (car m))
                (f (if (member name props-by-put) (props-sending-on name (cdr m)) (cdr m)))
                (f (if (member name props-synchronized) (props-locked f) f))
                (n (assoc name props-non-null)))
           (cons name (if n (props-refusing-null (cdr n) f) f))))
       props-methods))
;; (), (initialCapacity), (Properties defaults)
(define properties-ctor
  (case-lambda
    (() (make-properties-jhost))
    ((x) (cond ((jolt-nil? x) (make-properties-jhost))
               ((ctor-int-arg? x) (ctor-capacity x "initial capacity") (make-properties-jhost))
               ((rd-instance-of? "java.util.Properties" x) (make-properties-jhost x))
               (else (throw-no-ctor "java.util.Properties"))))))
(register-class-ctor! "Properties" properties-ctor)
(register-class-ctor! "java.util.Properties" properties-ctor)
;; System/getProperties: real entries, so get/count/seq see them as on the JVM,
;; brought up to M, what the properties are now, per call so user.dir and
;; java.class.path stay current, with writes going through to the override store.
(define sys-props #f)
(define (system-properties! m)
  (unless sys-props
    (let ((p (props-own-monitor!
               (make-jhost "properties" (props-state (make-hashtable hm-hash hm-key=?) (quote ()) #f sys-prop-table)))))
      (jolt-with-mutex sys-prop-mu (unless sys-props (set! sys-props p)))))
  (for-each (lambda (e) (sys-props-put! (jolt-nth e 0) (jolt-nth e 1))) (seq->list (jolt-seq m)))
  sys-props)
(define (sys-props-put! k v)
  (with-props sys-props
    (unless (equal? v (hashtable-ref (hm-tbl sys-props) k #f)) (hm-put! sys-props k v))))
;; System/setProperty or clearProperty has written K: the object says what
;; System/getProperty does.
(define (sys-props-show! k)
  (when sys-props
    (with-props sys-props
      (let ((v (sys-get-property k)))
        (cond ((not (jolt-nil? v)) (sys-props-put! k v))
              ((hashtable-contains? (hm-tbl sys-props) k)
               (hashtable-delete! (hm-tbl sys-props) k)
               (hm-drop-key! sys-props k)))))))

;; java.util.concurrent.ConcurrentHashMap — the HashMap shim's storage under a
;; tag of its own, so it is its own class: a ConcurrentMap, refusing null keys
;; and values, whose views are weakly consistent (jutil-coll-views.ss).
;; (get a-chm k) reads the map (clojure.core/get).
;;
;; Every write, and every walk of the key order, holds the map's private monitor
;; (chm-state): two writers corrupt a Chez hashtable, and the key order is a
;; second structure each write keeps in step with the table. A read of one key
;; (get, containsKey, size) takes no lock; against a locked writer it can only
;; see the value the write is replacing.
;;
;; The compute family runs its function OUTSIDE the monitor, as the JDK runs it
;; holding only the key's own bin: the key is CLAIMED instead (slot 3), and
;; another thread's write to that key waits until the claim ends
;; (chm-await-key!) while writes to other keys go through. Holding the monitor
;; across the function would deadlock a function that waits on another thread
;; writing any key of the map, which the JDK does not.
;; While computeIfAbsent, or compute over an absent key, runs its function, the
;; JDK holds a ReservationNode in the key's bin, and a write that reaches that
;; bin from inside the function is IllegalStateException "Recursive update"
;; (jolt-2gc66): such a claim is RESERVED. Over a present key the JDK holds the
;; bin's lock, which its own thread re-enters, so the function's own writes to
;; the key go through. Which OTHER keys share the bin is the JDK's table layout,
;; so only the claimed key itself is refused here (known-divergences).
(define (make-chm-jhost . args)
  (let ((self (make-jhost "chm" (chm-state (make-hashtable hm-hash hm-key=?)))))
    (when (pair? args)
      (if (ctor-int-arg? (car args))
          (when (< (sr-int-arg (car args)) 0) (throw-jvm 'IllegalArgumentException jolt-nil))
          (chm-put-all! self (ctor-map "java.util.concurrent.ConcurrentHashMap" (car args)))))
    self))
(register-class-ctor! "ConcurrentHashMap" make-chm-jhost)
(register-class-ctor! "java.util.concurrent.ConcurrentHashMap" make-chm-jhost)
(define (chm-npe!) (throw-jvm 'NullPointerException jolt-nil))
(define (chm-method name) (cdr (assoc name hashmap-methods)))
(define (chm-owner)
  (let ((r (virtual-register jolt-vreg-current-fiber))) (if (eq? r 0) (get-thread-id) r)))
(define (chm-monitor self) (vector-ref (jhost-state self) 4))
(define-record-type chm-claim (fields owner key reserved?))
;; Under the monitor: wait out another owner's claim on k (the wait lets the
;; monitor go). Every claim on one key is one owner's, since a second owner
;; waits here; a reserved one of this owner's own is the Recursive update.
(define (chm-await-key! self k)
  (let ((st (jhost-state self)))
    (let loop ()
      (unless (null? (vector-ref st 3))
        (let ((on-k (filter (lambda (c) (hm-key=? (chm-claim-key c) k)) (vector-ref st 3))))
          (cond ((null? on-k))
                ((not (eqv? (chm-claim-owner (car on-k)) (chm-owner)))
                 (vector-set! st 5 (fx+ (vector-ref st 5) 1))
                 (guard (e (#t (vector-set! st 5 (fx- (vector-ref st 5) 1)) (raise e)))
                   (monitor-object-wait! (chm-monitor self) #f))
                 (vector-set! st 5 (fx- (vector-ref st 5) 1))
                 (loop))
                ((exists chm-claim-reserved? on-k)
                 (throw-jvm 'IllegalStateException "Recursive update"))))))))
(define (chm-claim! self k reserved?)   ; under the monitor, after chm-await-key!
  (let ((c (make-chm-claim (chm-owner) k reserved?)) (st (jhost-state self)))
    (vector-set! st 3 (cons c (vector-ref st 3)))
    c))
(define (chm-release! self c)           ; under the monitor
  (let ((st (jhost-state self)))
    (vector-set! st 3 (remq c (vector-ref st 3)))
    (unless (eqv? 0 (vector-ref st 5)) (monitor-notify! (chm-monitor self) #t))))
;; under the monitor: k mapped to v, or to nothing when v is nil
(define (chm-store! self k v)
  (let ((t (hm-tbl self)))
    (cond ((not (jolt-nil? v)) (hm-put! self k v))
          ((hashtable-contains? t k) (hashtable-delete! t k) (hm-drop-key! self k)))
    v))
(define chm-reserve (list 'reserve))
(define chm-lock (list 'lock))
;; One compute-family call. Under the monitor, once no other owner claims k,
;; (start old) answers the call's result, or chm-reserve / chm-lock to claim k;
;; then (call old) runs with the monitor let go and its value is stored. A call
;; that throws leaves the map as it was; the claim ends either way, except that
;; a fiber parking inside the function keeps it.
(define (chm-compute! self k start call)
  (let* ((old jolt-nil)
         (s (with-chm self
              (chm-await-key! self k)
              (set! old (hashtable-ref (hm-tbl self) k jolt-nil))
              (let ((d (start old)))
                (cond ((eq? d chm-reserve) (chm-claim! self k #t))
                      ((eq? d chm-lock) (chm-claim! self k #f))
                      (else d))))))
    (if (chm-claim? s)
        (let ((done #f))
          (dynamic-wind
            (lambda () #f)
            (lambda ()
              (let ((v (call old)))
                (set! done #t)
                (with-chm self (chm-release! self s) (chm-store! self k v))))
            (lambda ()
              (unless (or done (jolt-park-unwinding?))
                (set! done #t)
                (with-chm self (chm-release! self s))))))
        s)))
(define (chm-put-all! self m)
  (for-each (lambda (e)
              (let ((k (jolt-nth e 0)) (v (jolt-nth e 1)))
                (when (or (jolt-nil? k) (jolt-nil? v)) (chm-npe!))
                (with-chm self (chm-await-key! self k) (chm-store! self k v))))
            (if (hm-hashmap? m)
                (map-flat (lambda (kv) (make-map-entry (car kv) (cdr kv))) (hm-pairs-ordered m))
                (jutil-map-arg-elems m))))
(define (chm-has-value? self v)
  (when (jolt-nil? v) (chm-npe!))
  (and (exists (lambda (kv) (objects-equals? v (cdr kv))) (hm-pairs-ordered self)) #t))
;; hashmap's methods, refusing a null key or value as ConcurrentHashMap does;
;; fixed arities, so a call allocates nothing for the check
(register-host-methods! "chm"
  (append hashmap-methods
          (let ((put (chm-method "put")) (pia (chm-method "putIfAbsent"))
                (rm (chm-method "remove")) (rep (chm-method "replace")))
            (list (cons "put" (lambda (self k v)
                                (when (or (jolt-nil? k) (jolt-nil? v)) (chm-npe!))
                                (with-chm self (chm-await-key! self k) (put self k v))))
                  (cons "putIfAbsent" (lambda (self k v)
                                        (when (or (jolt-nil? k) (jolt-nil? v)) (chm-npe!))
                                        (with-chm self (chm-await-key! self k) (pia self k v))))
                  (cons "get" (lambda (self k) (when (jolt-nil? k) (chm-npe!)) (hashtable-ref (hm-tbl self) k jolt-nil)))
                  (cons "getOrDefault" (lambda (self k d) (when (jolt-nil? k) (chm-npe!)) (hashtable-ref (hm-tbl self) k d)))
                  (cons "containsKey" (lambda (self k) (when (jolt-nil? k) (chm-npe!)) (if (hashtable-contains? (hm-tbl self) k) #t #f)))
                  (cons "containsValue" chm-has-value?)
                  (cons "contains" chm-has-value?)
                  (cons "mappingCount" (lambda (self) (hashtable-size (hm-tbl self))))
                  (cons "remove" (case-lambda
                                   ((self k) (when (jolt-nil? k) (chm-npe!))
                                    (with-chm self (chm-await-key! self k) (rm self k)))
                                   ;; remove(key, null) removes nothing, as the JDK's
                                   ((self k v) (when (jolt-nil? k) (chm-npe!))
                                    (and (not (jolt-nil? v))
                                         (with-chm self (chm-await-key! self k) (rm self k v))))))
                  (cons "replace" (case-lambda
                                    ((self k v) (when (or (jolt-nil? k) (jolt-nil? v)) (chm-npe!))
                                     (with-chm self (chm-await-key! self k) (rep self k v)))
                                    ((self k old v) (when (or (jolt-nil? k) (jolt-nil? old) (jolt-nil? v)) (chm-npe!))
                                     (with-chm self
                                       (chm-await-key! self k)
                                       (if (and (hashtable-contains? (hm-tbl self) k)
                                                (objects-equals? old (hashtable-ref (hm-tbl self) k jolt-nil)))
                                           (begin (hashtable-set! (hm-tbl self) k v) #t)
                                           #f)))))
                  (cons "merge" (lambda (self k v f)
                                  (when (or (jolt-nil? k) (jolt-nil? v) (jolt-nil? f)) (chm-npe!))
                                  (chm-compute! self k
                                    (lambda (old) (if (jolt-nil? old) (chm-store! self k v) chm-lock))
                                    (lambda (old) (jolt-fi-call f "apply" old v)))))
                  (cons "computeIfPresent" (lambda (self k f)
                                             (when (or (jolt-nil? k) (jolt-nil? f)) (chm-npe!))
                                             (chm-compute! self k
                                               (lambda (old) (if (jolt-nil? old) jolt-nil chm-lock))
                                               (lambda (old) (jolt-fi-call f "apply" k old)))))
                  ;; a present key answers its value from one lock-free lookup, as
                  ;; the JDK's does from the bin's first node: the map holds no
                  ;; nil, so nil is absent
                  (cons "computeIfAbsent"
                        (lambda (self k f)
                          (when (or (jolt-nil? k) (jolt-nil? f)) (chm-npe!))
                          (let ((old (hashtable-ref (hm-tbl self) k jolt-nil)))
                            (if (jolt-nil? old)
                                (chm-compute! self k
                                  (lambda (old) (if (jolt-nil? old) chm-reserve old))
                                  (lambda (old) (jolt-fi-call f "apply" k)))
                                old))))
                  (cons "compute" (lambda (self k f)
                                    (when (or (jolt-nil? k) (jolt-nil? f)) (chm-npe!))
                                    (chm-compute! self k
                                      (lambda (old) (if (jolt-nil? old) chm-reserve chm-lock))
                                      (lambda (old) (jolt-fi-call f "apply" k old)))))
                  (cons "putAll" (lambda (self m) (chm-put-all! self m) jolt-nil))
                  (cons "clear" (lambda (self) (with-chm self (hm-clear! self)) jolt-nil))
                  ;; each value becomes f(key, value) unless a write changed it
                  ;; meanwhile, when f sees the new one, as the JDK's replaceNode
                  ;; loop does; f runs with the monitor let go
                  (cons "replaceAll" (lambda (self f)
                                       (jutil-need-arg f)
                                       (for-each (lambda (kv)
                                                   (let loop ((v (cdr kv)))
                                                     (let ((nv (jolt-fi-call f "apply" (car kv) v)))
                                                       (when (jolt-nil? nv) (chm-npe!))
                                                       (let ((cur (with-chm self
                                                                    (chm-await-key! self (car kv))
                                                                    (let ((cur (hashtable-ref (hm-tbl self) (car kv) jolt-nil)))
                                                                      (if (objects-equals? v cur)
                                                                          (begin (hashtable-set! (hm-tbl self) (car kv) nv) jolt-nil)
                                                                          cur)))))
                                                         (unless (jolt-nil? cur) (loop cur))))))
                                                 (hm-pairs-ordered self))
                                       jolt-nil))
                  (cons "clone" (lambda (self) (make-chm-jhost self)))))))
;; the (capacity ...) or (map) a fresh SELF was made with
(define (hm-ctor-fill! self fqn negative args)
  (when (pair? args)
    (if (ctor-int-arg? (car args))
        (let ((n (sr-int-arg (car args))))
          (when (< n 0) (throw-jvm 'IllegalArgumentException (string-append negative (number->string n)))))
        (hm-copy-into-ordered! self (ctor-map fqn (car args))))))
;; WeakHashMap: the HashMap shim over a weak table (Chez's generic weak
;; hashtables hold their keys weakly under jolt's own hash and equality), so an
;; entry whose key nothing else holds goes at the next collection, as on the JDK.
(define (make-weak-hashmap-jhost . args)
  (let ((self (make-jhost "jx-weak-hashmap" (hm-state (make-weak-hashtable hm-hash hm-key=?) (list 'v)))))
    (hm-ctor-fill! self "java.util.WeakHashMap" "Illegal Initial Capacity: " args)
    self))
(register-class-ctor! "WeakHashMap" make-weak-hashmap-jhost)
(register-class-ctor! "java.util.WeakHashMap" make-weak-hashmap-jhost)
;; IdentityHashMap: the HashMap shim over an eq? table, so a key — and a value
;; where the JDK compares one (containsValue, remove(k, v)) — is matched by
;; reference, as == matches it.
(define (make-identity-hashmap-jhost . args)
  (let ((self (make-jhost "jx-identity-hashmap" (hm-state (make-eq-hashtable) '()))))
    (hm-ctor-fill! self "java.util.IdentityHashMap" "expectedMaxSize is negative: " args)
    self))
(register-class-ctor! "IdentityHashMap" make-identity-hashmap-jhost)
(register-class-ctor! "java.util.IdentityHashMap" make-identity-hashmap-jhost)
;; java.util.concurrent.atomic.Atomic{Reference,Integer,Long,Boolean}: a
;; thread-safe mutable cell (mutex-guarded, shared heap). One "atomic" jhost
;; serves all four; the numeric ops are meaningful only on Integer/Long.
;; AtomicReference CAS compares object identity, while the primitive wrappers
;; compare their unboxed values. Keep that closed distinction in the cell
;; instead of making the shared CAS path guess from the values it contains (or
;; calling a stored, potentially generic comparator while the mutex is held).
;; One jhost SHAPE serves all four, but each reports its own JVM class, so the
;; tag has to carry the kind: (class (AtomicLong. 1)) is AtomicLong, not a
;; placeholder, and only the two numeric ones answer true to (instance? Number x).
;; Same reason the two ThreadLocal storage shims carry separate tags — a caller
;; asks which one it holds with instance?. The kind stays in the state as well:
;; the CAS and conversion paths switch on it, and reading a symbol beats parsing
;; the tag string back.
(define (atomic-tag-for kind)
  (case kind
    ((integer) "atomic-integer")
    ((long) "atomic-long")
    ((boolean) "atomic-boolean")
    (else "atomic-reference")))
;; A jhost is a nongenerative record, so an atomic written into a jolt image
;; travels with its tag STRING, and this build still reads image formats 2 to 7.
;; Every atomic dumped before the tag split carries the old shared "atomic", and
;; a tag with no method table answers no method at all — the restored cell would
;; be inert. Registering every method under it keeps those images working
;; exactly as they did: the methods read the kind out of the state, and an old
;; atomic reports :object to (class x) there, as it always has (there is one FQN
;; per tag, and the old tag names four classes).
(define atomic-legacy-tag "atomic")
(define (make-atomic init kind)
  (make-jhost (atomic-tag-for kind) (vector (box init) (make-mutex) kind)))
(define (atomic-box self) (vector-ref (jhost-state self) 0))
;; AtomicInteger and AtomicLong are Numbers (number-objects.ss), and print-method
;; writes a Number as its str under pr and print alike: 5, not #object[...].
;; AtomicBoolean and AtomicReference are not, and keep the #object form.
(define-jhost-tag-pred (atomic-number? t)
  (or (string=? t "atomic-long") (string=? t "atomic-integer")))
(register-pr-arm! atomic-number? (lambda (x) (jolt-num->string (unbox (atomic-box x)))))
(define (atomic-lock self) (vector-ref (jhost-state self) 1))
(define (atomic-kind self) (vector-ref (jhost-state self) 2))
;; Convert a modeled Java method argument at the signature boundary. Numeric
;; atomic cells never contain an unbounded jolt integer: the constructor and
;; every value-taking method accept exactly the primitive width named by their
;; Java signature. Keep this outside the mutex because conversion may throw.
(define (atomic-convert self value)
  (case (atomic-kind self)
    ((integer) (jolt-int-cast value))
    ((long) (jolt-long-cast value))
    (else value)))
;; Java's primitive atomic arithmetic is two's-complement arithmetic. Its
;; result wraps even though a checked cast at a method boundary rejects an
;; out-of-range argument. VALUE is an exact sum or difference of already
;; converted cell data, so this helper is leaf-only inside the counted mutex.
(define (atomic-wrap self value)
  (case (atomic-kind self)
    ((integer) (jolt-unchecked-int value))
    ((long) (jolt-wrap64 value))
    (else value)))
(define (atomic-numeric-transition! self delta return-old?)
  (jolt-with-mutex (atomic-lock self)
    (let* ((old (unbox (atomic-box self)))
           (next (atomic-wrap self (+ old delta))))
      (set-box! (atomic-box self) next)
      (if return-old? old next))))
;; Whether compareAndSet finds the value it expects.
(define (atomic-same? self current expected)
  (case (atomic-kind self)
    ((reference boolean) (eq? current expected))
    ((integer long) (= current expected))
    (else #f)))
;; CAS under the atomic's mutex. updateAndGet/getAndUpdate run the user fn
;; LOCK-FREE in a CAS retry loop (JVM parity), so the fn may re-enter the same
;; atomic; a mutex-held fn deadlocked on the non-recursive Chez mutex there
;; (PSL R4 cluster 4).
(define (atomic-cas! self o n)
  (let ((expected (atomic-convert self o))
        (next (atomic-convert self n)))
    (jolt-with-mutex (atomic-lock self)
      (if (atomic-same? self (unbox (atomic-box self)) expected)
          (begin (set-box! (atomic-box self) next) #t)
          #f))))
;; compareAndExchange: the value that was there, EXPECTED itself when N replaced it.
(define (atomic-exchange! self o n)
  (let ((expected (atomic-convert self o))
        (next (atomic-convert self n)))
    (jolt-with-mutex (atomic-lock self)
      (let ((current (unbox (atomic-box self))))
        (when (atomic-same? self current expected) (set-box! (atomic-box self) next))
        current))))
;; The members that read, write and compare-and-set, with the JDK's memory-order
;; variants of each. The variants are the strong operation here: every access is
;; ordered by the mutex or by the release barrier of a plain set, which is more
;; than any of them promises. The atomic arrays take them too (atomic-arrays.ss).
(define (atomic-access-methods get set cas exchange)
  (define (named f . names) (map (lambda (nm) (cons nm f)) names))
  (append (named get "get" "getPlain" "getOpaque" "getAcquire")
          (named set "set" "lazySet" "setPlain" "setOpaque" "setRelease")
          (named cas "compareAndSet" "weakCompareAndSet" "weakCompareAndSetPlain"
                 "weakCompareAndSetVolatile" "weakCompareAndSetAcquire" "weakCompareAndSetRelease")
          (named exchange "compareAndExchange" "compareAndExchangeAcquire" "compareAndExchangeRelease")))
;; updateAndGet / getAndUpdate / accumulateAndGet / getAndAccumulate: F runs
;; LOCK-FREE in a CAS retry loop (JVM parity), so it may re-enter the same atomic.
;; atomic-cas! re-normalizes V and N, which keeps every CAS caller behind one
;; typed boundary; conversion is idempotent.
(define (atomic-update! self f return-old?)
  (let loop ((v (unbox (atomic-box self))))
    (let ((n (atomic-convert self (f v))))
      (if (atomic-cas! self v n) (if return-old? v n) (loop (unbox (atomic-box self)))))))
;; The functional interface's method: AtomicInteger takes IntUnaryOperator /
;; IntBinaryOperator (applyAsInt), AtomicLong the Long pair (applyAsLong), and
;; AtomicReference UnaryOperator / BinaryOperator (apply). A reify of the
;; primitive interface has only its own method, so "apply" refused it.
(define (atomic-fi-method self)
  (case (atomic-kind self)
    ((integer) "applyAsInt")
    ((long) "applyAsLong")
    (else "apply")))
(let ((ref-ctor (lambda args
                  (make-atomic (if (pair? args) (car args) jolt-nil) 'reference)))
      (int-ctor (lambda args
                  (make-atomic (jolt-int-cast (if (pair? args) (car args) 0)) 'integer)))
      (long-ctor (lambda args
                   (make-atomic (jolt-long-cast (if (pair? args) (car args) 0)) 'long)))
      (bool-ctor (lambda args
                   (make-atomic (if (pair? args) (car args) #f) 'boolean))))
  (for-each (lambda (n) (register-class-ctor! n ref-ctor))
            '("AtomicReference" "java.util.concurrent.atomic.AtomicReference"))
  (for-each (lambda (n) (register-class-ctor! n int-ctor))
            '("AtomicInteger" "java.util.concurrent.atomic.AtomicInteger"))
  (for-each (lambda (n) (register-class-ctor! n long-ctor))
            '("AtomicLong" "java.util.concurrent.atomic.AtomicLong"))
  (for-each (lambda (n) (register-class-ctor! n bool-ctor))
            '("AtomicBoolean" "java.util.concurrent.atomic.AtomicBoolean")))
;; The methods read the kind out of the state, so the four tags share them, and
;; each tag takes the ones its class has: AtomicBoolean has no update members and
;; only the two numbers have arithmetic.
(let* ((access
  (append
   (atomic-access-methods
     (lambda (self) (unbox (atomic-box self)))
     ;; Serialization of the plain set method against read-modify-write
     ;; methods is a separate concern. Preserve its current write boundary
     ;; here while ensuring conversion completes before state changes.
     (lambda (self v)
       (let ((next (atomic-convert self v)))
         ;; set is a volatile write: what was built before it is visible to
         ;; a get on another thread
         (memory-order-release)
         (set-box! (atomic-box self) next)
         jolt-nil))
     (lambda (self o n) (atomic-cas! self o n))
     (lambda (self o n) (atomic-exchange! self o n)))
   (list
        (cons "getAndSet" (lambda (self v)
          (let ((next (atomic-convert self v)))
            (jolt-with-mutex (atomic-lock self)
              (let ((o (unbox (atomic-box self))))
                (set-box! (atomic-box self) next)
                o)))))
        (cons "toString" (lambda (self) (java-string-of (unbox (atomic-box self))))))))
       (update
  (list (cons "updateAndGet" (lambda (self f)
          (atomic-update! self (lambda (v) (jolt-fi-call f (atomic-fi-method self) v)) #f)))
        (cons "getAndUpdate" (lambda (self f)
          (atomic-update! self (lambda (v) (jolt-fi-call f (atomic-fi-method self) v)) #t)))
        (cons "accumulateAndGet" (lambda (self x f)
          (let ((x (atomic-convert self x)))
            (atomic-update! self (lambda (v) (jolt-fi-call f (atomic-fi-method self) v x)) #f))))
        (cons "getAndAccumulate" (lambda (self x f)
          (let ((x (atomic-convert self x)))
            (atomic-update! self (lambda (v) (jolt-fi-call f (atomic-fi-method self) v x)) #t))))))
       (arithmetic
  (list (cons "incrementAndGet"
          (lambda (self) (atomic-numeric-transition! self 1 #f)))
        (cons "decrementAndGet"
          (lambda (self) (atomic-numeric-transition! self -1 #f)))
        (cons "getAndIncrement"
          (lambda (self) (atomic-numeric-transition! self 1 #t)))
        (cons "getAndDecrement"
          (lambda (self) (atomic-numeric-transition! self -1 #t)))
        (cons "addAndGet" (lambda (self d)
          (let ((delta (atomic-convert self d)))
            (atomic-numeric-transition! self delta #f))))
        (cons "getAndAdd" (lambda (self d)
          (let ((delta (atomic-convert self d)))
            (atomic-numeric-transition! self delta #t))))
        (cons "intValue" (lambda (self)
          (if (eq? (atomic-kind self) 'long)
              (jolt-unchecked-int (unbox (atomic-box self)))
              (jnum->exact (unbox (atomic-box self))))))
        (cons "longValue" (lambda (self) (jnum->exact (unbox (atomic-box self))))))))
  (register-host-methods! "atomic-boolean" access)
  (register-host-methods! "atomic-reference" (append access update))
  (for-each (lambda (t) (register-host-methods! t (append access update arithmetic)))
            (list "atomic-integer" "atomic-long" atomic-legacy-tag)))
;; java.util.Collections/unmodifiable* and synchronized*, and the empty and
;; fixed collections, are in jutil-views.ss.

;; Collections/enumeration: an Enumeration over a collection's elements, which
;; enumeration-seq and SequenceInputStream drive. Collections/list drains any
;; Enumeration (a StringTokenizer, a reify) into a fresh ArrayList. Running
;; past the end is NoSuchElementException with no message, as the JDK's.
(define (seq-enum-rest self) (vector-ref (jhost-state self) 0))
(define (seq-enumeration c) (make-jhost "seq-enumeration" (vector (jolt-seq c))))
(register-host-methods! "seq-enumeration"
  (list (cons "hasMoreElements" (lambda (self) (not (jolt-nil? (seq-enum-rest self)))))
        (cons "nextElement"
              (lambda (self)
                (let ((s (seq-enum-rest self)))
                  (when (jolt-nil? s) (throw-jvm 'NoSuchElementException jolt-nil))
                  (vector-set! (jhost-state self) 0 (jolt-next s))
                  (jolt-first s))))))
(register-class-statics! "java.util.Collections"
  (list (cons "enumeration" (lambda (c) (jutil-need-coll c) (seq-enumeration c)))
        (cons "list"
              (lambda (e)
                (jutil-need-instance e "java.util.Enumeration")
                (let loop ((acc '()))
                  (if (jolt-truthy? (record-method-dispatch e "hasMoreElements" jolt-nil))
                      (loop (cons (record-method-dispatch e "nextElement" jolt-nil) acc))
                      (make-arraylist (reverse acc))))))))

;; A mutable set over the same value-keyed hashtable (element -> #t).
;; Constructors: () | (capacity) [ignored] | (coll) [copy].
(define-jhost-tag-pred (hs-hashset? t) (string=? t "hashset"))
(define (hs->list self) (hm-keys-ordered self))
(define (make-hs tag elems)
  (let ((self (make-jhost tag (hm-state (make-hashtable hm-hash hm-key=?) '()))))
    (for-each (lambda (x) (hs-add! self x)) elems)
    self))
(define (hs-add! self x)
  (and (not (hashtable-contains? (hm-tbl self) x))
       (begin (hm-put-new! self x #t) #t)))
(define hs-ctor
  (case-lambda
    (() (make-hs "hashset" '()))
    ((x) (if (ctor-int-arg? x)
             (begin (hash-ctor-sizes "java.util.HashSet" x) (make-hs "hashset" '()))
             (make-hs "hashset" (ctor-collection-elems "java.util.HashSet" x "size"))))
    ((cap lf) (hash-ctor-sizes "java.util.HashSet" cap lf) (make-hs "hashset" '()))
    (_ (throw-no-ctor "java.util.HashSet"))))
(register-class-ctor! "HashSet" hs-ctor)
(register-class-ctor! "java.util.HashSet" hs-ctor)
;; HashMap.newHashMap / HashSet.newHashSet (JDK 19): sized for N mappings, which
;; this table needs no hint for
(define (hm-sized-new what make)
  (lambda (n)
    (when (< (jnum->exact n) 0)
      (throw-jvm 'IllegalArgumentException
                 (string-append "Negative number of " what ": " (jolt-str-piece n))))
    (make)))
(register-class-statics! "java.util.HashMap"
  (list (cons "newHashMap" (hm-sized-new "mappings" (lambda () (make-jhost "hashmap" (hm-state (make-hashtable hm-hash hm-key=?) '())))))))
(register-class-statics! "java.util.HashSet"
  (list (cons "newHashSet" (hm-sized-new "elements" (lambda () (make-hs "hashset" '()))))))
;; the linked subclasses inherit them
(register-class-statics! "java.util.LinkedHashMap"
  (list (cons "newHashMap" (host-static-ref "java.util.HashMap" "newHashMap"))))
(register-class-statics! "java.util.LinkedHashSet"
  (list (cons "newHashSet" (host-static-ref "java.util.HashSet" "newHashSet"))))

(define (hs-remove! self x)
  (and (hashtable-contains? (hm-tbl self) x)
       (begin (hashtable-delete! (hm-tbl self) x) (hm-drop-key! self x) #t)))
(register-host-methods! "hashset"
  (list (cons "add" hs-add!)
        ;; an absent element changes nothing, the modCount included
        (cons "remove" hs-remove!)
        (cons "contains" (lambda (self x) (if (hashtable-contains? (hm-tbl self) x) #t #f)))
        (cons "addAll" (lambda (self c)
                         (fold-left (lambda (ch x) (or (hs-add! self x) ch)) #f (jutil-arg-elems c))))
        (cons "containsAll" (lambda (self c)
                              (for-all (lambda (x) (hashtable-contains? (hm-tbl self) x)) (jutil-arg-elems c))))
        (cons "removeAll" (lambda (self c)
                            (jutil-set-remove-all! (hashtable-size (hm-tbl self)) c
                                                   (lambda (x) (hs-remove! self x)) (lambda () (hs->list self)))))
        (cons "retainAll" (lambda (self c)
                            (jutil-retain-all! c (lambda (x) (hs-remove! self x)) (hs->list self))))
        (cons "clone" (lambda (self) (make-hs (jhost-tag self) (hs->list self))))
        ;; HashMap$KeyIterator: fail-fast over the set's modCount
        (cons "iterator" (lambda (self) (hs-iterator self)))
        (cons "size" (lambda (self) (hashtable-size (hm-tbl self))))
        (cons "isEmpty" (lambda (self) (= 0 (hashtable-size (hm-tbl self)))))
        (cons "clear" (lambda (self) (hm-clear! self) jolt-nil))
        ;; The Collection method, not a List one — a HashSet answers it on the
        ;; JVM and had none here at all, so (.toArray h) was "No matching field
        ;; found: toArray for class java.util.HashSet". Same jcoll-to-array the
        ;; ArrayList family uses, over the set's own iteration order.
        (cons "toArray" (lambda (self . args) (jcoll-to-array (hs->list self) args)))
        ;; Iterable.forEach and Collection.removeIf, the defaults HashSet keeps:
        ;; over its iterator, so a change the action makes is caught at the
        ;; next element
        (cons "forEach" (lambda (self f) (jutil-walk-for-each (hs-iterator self) f)))
        (cons "removeIf" (lambda (self pred) (jutil-walk-remove-if (hs-iterator self) pred)))))
(define (hs-iterator self)
  (make-jutil-ff-iterator "hashset-iterator" (hm-keys-walk self)
                          (lambda (x) (hashtable-delete! (hm-tbl self) x) (hm-drop-key! self x))
                          jutil-identity (jhost-state self) 2))
(register-jutil-iterator! "hashset-iterator")
;; reduce over a fail-fast collection walks its iterator (seq.ss
;; jolt-reduce-iter-hook); a Map is no Iterable and reduces over its seq
;; The setup is paid per reduce, so it asks no more than it must: an ArrayList
;; or LinkedList is known by its tag and gets its iterator built directly; any
;; other collection's iterator method, and its iterator's hasNext and next, are
;; looked up once per collection tag and remembered by the tag object (a tag is
;; the literal its constructor passes, so the ones seen are few), for as long
;; as no host method table changes (host-methods-epoch). Entries are
;; #(tag epoch iterator #(iterator-tag hasNext next)), the last filled by the
;; first walk and replaced whole, as host-tostring-last is.
(define reduce-iter-seen '())
(define reduce-iter-mu (make-mutex))
(define (reduce-iter-entry t)
  (let loop ((es reduce-iter-seen))
    (cond ((null? es) #f)
          ((and (eq? (vector-ref (car es) 0) t) (fx=? (vector-ref (car es) 1) host-methods-epoch)) (car es))
          (else (loop (cdr es))))))
(define (reduce-iter-learn! x)
  (and (not (eq? (jutil-coll-kind x) 'map))
       (let ((m (host-method-ref (jhost-tag x) "iterator")))
         (and m
              (let ((e (vector (jhost-tag x) host-methods-epoch m (vector #f #f #f))))
                (jolt-with-mutex reduce-iter-mu
                  (set! reduce-iter-seen
                        (cons e (if (fx<? (length reduce-iter-seen) 32) reduce-iter-seen '()))))
                e)))))
(set! jolt-reduce-iter-hook
  (lambda (x)
    (define mc (jutil-modcount-reader x))
    (cond ((not mc) (iterable-stepper x)) ; records-dispatch.ss
          ((al-family? x)
           ;; ArrayList$Itr / LinkedList$ListItr, stepped directly
           (let ((it (al-iterator x)))
             (lambda () (if (ali-has-next? it) (ali-next it) reduce-iter-done))))
          ((not (mc x)) #f)             ; a view of one that keeps no count
          (else
           (let ((e (or (reduce-iter-entry (jhost-tag x)) (reduce-iter-learn! x))))
             (and e
                  (let* ((it ((vector-ref e 2) x))
                         (c (let ((c (vector-ref e 3)))
                              (if (and (jhost? it) (eq? (jhost-tag it) (vector-ref c 0)))
                                  c
                                  (let ((c (vector (and (jhost? it) (jhost-tag it))
                                                   (iterator-seq-method it "hasNext")
                                                   (iterator-seq-method it "next"))))
                                    (vector-set! e 3 c)
                                    c))))
                         (has? (vector-ref c 1)) (next (vector-ref c 2)))
                    (lambda () (if (jolt-truthy? (has? it)) (next it) reduce-iter-done)))))))))
(register-modcount! "hashset" hm-mc)
(register-modcount! "hashmap" hm-mc)
(register-modcount! "jx-weak-hashmap" hm-mc)
(register-modcount! "jx-identity-hashmap" hm-mc)
(register-seq-arm! hs-hashset? (lambda (x) (jutil-ff-seq x (hm-keys-walk x))))

;; the HashMap family and HashSet are a java.util.Map / Set to =, hash, pr, str
;; and reduce-kv (java/jutil-colls.ss), in their insertion order. An ArrayList
;; (and Arrays$ArrayList, ImmutableCollections$ListN) is a RandomAccess List,
;; printed [..]; a LinkedList a List, printed (..); an ArrayDeque only a
;; Collection, which keeps the identity equals/hashCode registered above and
;; prints as #object over its toString.
;; the entries =, hash and print walk, which see only keys and values
(define (hm-entries self)
  (map-flat (lambda (kv) (make-map-entry (car kv) (cdr kv))) (hm-pairs-ordered self)))
;; A Map seqs through its entrySet's iterator on the JVM (RT.seq), so a seq
;; yields the map's own live entries (HashMap$Node, ConcurrentHashMap$MapEntry
;; ...), as a LinkedHashMap's already does, not detached MapEntry pairs
;; (jolt-12zv0). The entrySet views (jutil-coll-views.ss) build them from the
;; key order, never back through here. A walk (jutil-colls.ss walk-on).
(define (hm-seq-entries self)
  (let ((t (jhost-tag self)))
    (if (or (string=? t "hashmap") (string=? t "jx-identity-hashmap") (string=? t "jx-weak-hashmap"))
        (hm-node-walk self)
        (jutil-coll-walk (record-method-dispatch self "entrySet" jolt-nil)))))
(register-jutil-coll! "hashmap" 'map hm-entries)
(register-jutil-coll! "chm" 'map hm-entries)
(register-jutil-coll! "jx-weak-hashmap" 'map hm-entries)
(register-jutil-coll! "jx-identity-hashmap" 'map hm-entries)
(register-jutil-coll! "properties" 'map hm-entries)
(register-jutil-coll! "hashset" 'set hs->list)
(for-each (lambda (t) (register-jutil-walk! t hm-seq-entries))
          '("hashmap" "chm" "jx-weak-hashmap" "jx-identity-hashmap" "properties"))
(register-jutil-walk! "hashset" hm-keys-walk)
(register-jutil-coll! "arraylist" 'ralist al->list)
(register-jutil-coll! "linkedlist" 'list al->list)
;; Collection.toArray on the TreeSet / TreeMap views (java/tree-map.ss), which
;; are shared with targets that have no Java arrays.
(for-each (lambda (tag)
            (register-host-methods! tag
              (list (cons "toArray" (case-lambda
                                      ((self) (jcoll-to-array (tm-elems self) '()))
                                      ((self a) (jcoll-to-array (tm-elems self) (list a))))))))
          (append '("treeset" "treemap-keyset") tm-values-tags tm-entryset-tags))
(register-get-arm! hm-hashmap?
                   (lambda (coll k d) (hashtable-ref (hm-tbl coll) k d)))
;; count / contains? over the mutable map shim (clojure.core/count + contains?,
;; which core.cache's SoftCache uses on its backing ConcurrentHashMap).
(define jhost-hashmap? hm-hashmap?)
(register-count-arm! jhost-hashmap? (lambda (c) (hashtable-size (hm-tbl c))))
(register-contains-arm! jhost-hashmap?
  (lambda (c k) (if (hashtable-contains? (hm-tbl c) k) #t #f)))

;; What a Reader or a Writer is made over, NAME in the JDK's constructor, which reads its
;; class or its length and so refuses nil there and not at the first use.
(define (wrapped-stream x name)
  (if (jolt-nil? x)
      (throw-jvm 'NullPointerException (jolt-null-invoke "Object.getClass()" name))
      x))

;; ---- StringReader -----------------------------------------------------------
;; state: a vector #(string pos marked), marked at the start until mark is called.
(register-class-ctor! "StringReader"
  ;; src is a String or a char[] ((StringReader. (char-array s)) — selmer's parser
  ;; reads templates this way); a char-array becomes the string of its chars.
  (lambda (src . _)
    (when (jolt-nil? src) (throw-jvm 'NullPointerException (jolt-null-invoke "String.length()" "s")))
    (make-jstream "string-reader"
      (vector (cond ((string? src) src)
                    ((jolt-array? src) (strings-append (map-flat jolt-str-piece (seq->list (jolt-seq src)))))
                    (else (jolt-str-piece src)))
              0 0 #f)
      (new-stream-lock))))
;; Slot 3 is set on the string-reader io/reader hands back over an in-memory
;; source (a jar entry, a baked resource): that one is a BufferedReader on the
;; JVM, to class and instance? alike, where a constructed StringReader is not. It has
;; no mark until mark is called.
(define (string-reader-buffered? x)
  (let ((st (jhost-state x))) (and (fx>? (vector-length st) 3) (vector-ref st 3))))
(define (string-reader-buffered! x)
  (let ((st (jhost-state x)))
    (when (fx>? (vector-length st) 3) (vector-set! st 2 #f) (vector-set! st 3 #t))
    x))
(define (buffered-string-reader? x)
  (and (jhost? x) (string=? (jhost-tag x) "string-reader") (string-reader-buffered? x)))
;; Objects.checkFromIndexSize over an array of N elements, before anything is
;; read or written. BARE? for the JDK's own checks, which give no message.
(define (check-from-index-size off len n bare?)
  (when (or (< off 0) (< len 0) (> (+ off len) n))
    (throw-jvm 'IndexOutOfBoundsException
               (if bare?
                   jolt-nil
                   (string-append "Range [" (number->string off) ", " (number->string off) " + "
                                  (number->string len) ") out of bounds for length "
                                  (number->string n))))))
;; Reader.read(char[]) and Reader.read(char[], int, int) are BOTH overloads on
;; java.io.Reader, and the one-argument form means "fill the whole array". Only
;; the three-argument form was destructured here, so `(.read r cbuf)` — the
;; shorter spelling, and the one a streaming loop reaches for first — died in
;; `caddr: incorrect list structure` on every reader in this file rather than
;; reading anything. char-reader (io-streams.ss) already defaulted correctly;
;; this is the same defaulting, shared by the readers that did not.
(define (reader-read-buf-args rest)
  (let ((cbuf (car rest)))
    (when (jolt-nil? cbuf) (throw-null-array "cbuf"))
    (if (>= (length rest) 3)
        (let ((off (jnum->exact (cadr rest))) (len (jnum->exact (caddr rest))))
          (check-from-index-size off len (ja-len cbuf) #f)
          (values cbuf off len))
        (values cbuf 0 (ja-len cbuf)))))

;; read(cbuf, off, len) for a reader that hands out one character at a time:
;; GET1 answers a char or the eof object, MORE? whether another GET1 would
;; answer without blocking. The JVM's contract is "block until SOME input is
;; available" and then hand back what is there, not "fill the buffer": a read
;; that waits for LEN characters over a pipe, a socket or a terminal stalls
;; until the sender has said more, which an SSE stream or an interactive
;; protocol never does. So only the first character may block. The byte side
;; is the same rule (in-stream's read, io-streams.ss).
(define (reader-fill-available! buf off len get1 more?)
  (let loop ((i 0))
    (if (or (>= i len) (and (> i 0) (not (more?))))
        (->num i)
        (let ((c (get1)))
          (if (eof-object? c)
              (if (= i 0) -1 (->num i))
              (begin (ja-set! buf (+ off i) c) (loop (+ i 1))))))))

;; Does reader R say its next read would not block? A reader that cannot
;; answer — a reify with no ready, one whose ready throws — says no, which is
;; java.io.Reader's own default.
(define (reader-ready? r)
  (define (ask) (jolt-truthy? (record-method-dispatch r "ready" jolt-nil)))
  (if (or (jhost? r) (iface-method r "ready" #f)) (ask) (guard (_ (#t #f)) (ask))))

;; Reader.read(CharBuffer), which every java.io.Reader inherits: the buffer's
;; remaining room is read through the reader's own read(char[],int,int) and put
;; at its position, which advances by what was read. The JDK's own body for a
;; buffer with no array, and the same answer for one with an array; a read-only
;; buffer raises the JDK's ReadOnlyBufferException from the put.
(define (reader-read-charbuffer self cb)
  (let* ((rem (nb-remaining cb))
         (tmp (na-char-array rem))
         (n (jnum->exact (record-method-dispatch self "read" (jolt-list tmp 0 rem)))))
    (when (> n 0) (nb-put cb tmp 0 n))
    (->num n)))
;; A reader's "read" method with the CharBuffer overload in front of it.
(define (with-charbuffer-read read)
  (case-lambda
    ((self) (read self))
    ((self x . rest)
     (if (and (null? rest) (nb? x))
         (reader-read-charbuffer self x)
         (apply read self x rest)))))
;; The char[] methods of *in*, SELF, a reify over the text reader T (reader.ss).
(def-var! "clojure.core" "__text-read-chars"
  (lambda (self t buf . range)
    (cond
      ((and (null? range) (nb? buf)) (reader-read-charbuffer self buf))
      (else
       (txr-open! t)
       (let*-values (((buf off len) (reader-read-buf-args (cons buf range)))
                     ((s) (if (eqv? len 0) "" (txr-read-text t len))))
         (if (jolt-nil? s)
             -1
             (let ((n (string-length s)))
               (do ((i 0 (fx+ i 1))) ((fx=? i n) (->num n))
                 (ja-set! buf (fx+ off i) (string-ref s i))))))))))
(def-var! "clojure.core" "__text-unread-chars"
  (lambda (t buf . range)
    (let ((off (if (pair? range) (jnum->exact (car range)) 0))
          (len (if (pair? range) (jnum->exact (cadr range)) (ja-len buf))))
      (txr-room! t len)
      (txr-unread-text! t (char-array-region buf off len)))))

;; How far a reader may be read past its mark, checked before anything else is.
(define (read-ahead-limit n0)
  (let ((n (jolt-box-int n0)))
    (when (< n 0) (throw-jvm 'IllegalArgumentException "Read-ahead limit < 0"))
    n))
;; close drops the string; every read reaches it through sr-s, which then
;; raises what a closed java.io.StringReader does.
(define (sr-s self)
  (or (vector-ref (jhost-state self) 0)
      (throw-jvm 'java.io.IOException "Stream closed")))
(define (sr-pos self) (vector-ref (jhost-state self) 1))
(define (sr-pos! self p) (vector-set! (jhost-state self) 1 p))
;; The next line, or #f at the end.
(define (string-reader-line self)
  (let* ((s (sr-s self)) (p (sr-pos self)) (len (string-length s)))
    (and (< p len) (string-reader-line-to self s p (or (line-end-in s p len) len)))))
;; The line from P to STOP, where its terminator or the end of S is.
(define (string-reader-line-to self s p stop)
  (sr-pos! self (cond ((fx=? stop (string-length s)) stop) ((crlf-at? s stop) (fx+ stop 2)) (else (fx+ stop 1))))
  (substring s p stop))
;; read(), but for a closed reader's, which is #f (stream-lock.ss stream-held)
(define (string-reader-held-char self)
  (let* ((st (held-state self)) (s (held-ref st 0)) (p (held-ref st 1)))
    (and s
         (if (fx<? p (string-length s))
             (begin (held-set! st 1 (fx+ p 1)) (char->integer (string-ref s p)))
             -1))))
(register-held-method! "string-reader" "read" string-reader-held-char)
;; readLine(), when the line has a terminator and is no longer than is looked for under a
;; held lock, else #f
(define (string-reader-held-line self)
  (let* ((st (held-state self)) (s (held-ref st 0)) (p (held-ref st 1)))
    (and s
         (let ((stop (line-end-in s p (fxmin (string-length s) (fx+ p held-line-length)))))
           (and stop (string-reader-line-to self s p stop))))))
(register-held-method! "string-reader" "readLine" string-reader-held-line)
(register-host-methods! "string-reader"
  (list (cons "read" (with-charbuffer-read (lambda (self . rest)
                       (let ((s (sr-s self)) (p (sr-pos self)))
                         (cond
                           ;; .read() -> one char code, -1 at EOF
                           ((null? rest) (string-reader-held-char self))
                           ;; .read(cbuf, off, len) -> fill cbuf, return count or -1 at EOF
                           (else
                            (let-values (((cbuf off len) (reader-read-buf-args rest)))
                              (let ((slen (string-length s)))
                                (cond
                                  ((eqv? len 0) (->num 0))
                                  ((>= p slen) -1)
                                  (else
                                    (let ((n (min len (- slen p)))
                                          (v (and (jolt-array? cbuf) (jolt-array-vec cbuf))))
                                      ;; a char[] is backed by a string: one block copy
                                      (if (and (string? v) (fixnum? off) (fx>=? off 0) (fx>=? n 0)
                                               (fx<=? (fx+ off n) (string-length v)))
                                          (sa-string-copy-range! v off s p (+ p n))
                                          (let loop ((i 0)) (when (< i n) (ja-set! cbuf (+ off i) (string-ref s (+ p i))) (loop (+ i 1)))))
                                      (sr-pos! self (+ p n)) (->num n))))))))))))
        (cons "markSupported" (lambda (self) #t))
        (cons "mark" (lambda (self limit)
                       (read-ahead-limit limit)
                       (sr-s self)
                       (vector-set! (jhost-state self) 2 (sr-pos self))
                       jolt-nil))
        (cons "reset" (lambda (self)
                        (sr-s self)
                        (sr-pos! self (or (vector-ref (jhost-state self) 2)
                                          (throw-jvm 'java.io.IOException "Stream not marked")))
                        jolt-nil))
        ;; skip moves within the string, back as well as on, and answers how far;
        ;; at the end it answers 0 and stays there
        (cons "skip" (lambda (self n)
                       (let ((len (string-length (sr-s self))) (p (sr-pos self)))
                         (if (>= p len)
                             (->num 0)
                             (let ((to (max 0 (min len (+ p (jnum->exact n))))))
                               (sr-pos! self to)
                               (->num (- to p)))))))
        ;; readLine: the next line without its terminator, nil at EOF — what
        ;; line-seq drives over a BufferedReader. \n, \r and \r\n all end a line,
        ;; which is java.io.BufferedReader's rule; a LONE \r used to be carried
        ;; into the line, so text written by a classic-Mac-era tool read as one
        ;; enormous line.
        (cons "readLine" (lambda (self) (or (string-reader-line self) jolt-nil)))
        ;; lines: BufferedReader over jolt's own readers IS the wrapped reader
        (cons "lines" (lambda (self) (reader-line-stream self string-reader-held-line string-reader-line)))
        (cons "ready" (lambda (self) (sr-s self) #t))
        (cons "close" (lambda (self) (vector-set! (jhost-state self) 0 #f) jolt-nil))))

;; ---- PushbackReader ---------------------------------------------------------
;; state: a vector #(wrapped-reader pushed-list line-numbering? line column skip-lf?
;;                   at-line-start? prev-at-line-start? owned-reader line-pending?)
;; The counters split the way clojure.lang.LineNumberingPushbackReader's do. LINE
;; (0-based, as java.io.LineNumberReader keeps it) is counted BELOW the pushback,
;; so a character read twice through an unread counts once; skip-lf? marks the
;; \n of a \r\n, already counted, and is 'line when readLine took that line, whose \n
;; a bulk read then passes over too; line-pending? is JDK 21's end-of-input rule —
;; the stream ending after anything but a line terminator ends one more line,
;; once. COLUMN (1-based) and at-line-start? are the pushback reader's own, moved
;; by every read including one out of the pushback: a newline or the end of input
;; puts the column back to 1, anything else moves it on, and an unread steps it
;; back. prev-at-line-start? is what an unread restores at-line-start? to.
;;
;; wrapped-reader is what reads come from, and a form read replaces it: the
;; drain-parse-refill path of host-reader-read (io.ss) drains it and puts a
;; StringReader over the unconsumed tail in its place. owned-reader is the
;; reader the constructor was handed, which that swap never touches, and it is
;; what close closes (jolt-lang/jolt#1117) -- closing slot 0 after a read closed
;; the in-memory tail and left the file open until a GC.
;; Slot 10 is the pushback buffer's size, 1 unless the constructor names one, and
;; slot 11 is set by close; slot 12 is pbr-unbuffered?, or put-back for a reader that
;; is there to hold what a read gave back (pbr-put-under); slot 13 is what was read since
;; captureString, newest character first, or #f. An image from before may have none of them.
(define (make-pbr-state rdr line-numbering? size)
  (let ((size (if (pair? size) (jnum->exact (car size)) 1)))
    (unless (> size 0) (throw-jvm 'IllegalArgumentException "size <= 0"))
    (vector rdr '() line-numbering? 0 1 #f #t #t rdr #f size #f
            (and line-numbering? (string-reader-jhost? rdr)) #f)))
(define (pbr-capture st) (and (fx>? (vector-length st) 13) (vector-ref st 13)))
(define (pbr-capture! st cs) (when (fx>? (vector-length st) 13) (vector-set! st 13 cs)))
;; A line-numbering reader is buffered: the first read of one over a StringReader
;; takes the text (all of it, where the JVM's takes 8192 characters at a time) into
;; a StringReader of its own in slot 0, and leaves the program's at the end.
(define (pbr-unbuffered? st) (and (fx>? (vector-length st) 12) (eq? (vector-ref st 12) #t)))
(define (pbr-buffer! st)
  (let* ((sr (vector-ref st 0)) (s (sr-s sr)) (own (host-new "StringReader" s)))
    (sr-pos! own (sr-pos sr))
    (sr-pos! sr (string-length s))
    (vector-set! st 0 own)
    (vector-set! st 12 #f)))
(define (pbr-open! st)
  (when (and (fx>? (vector-length st) 11) (vector-ref st 11))
    (throw-jvm 'java.io.IOException "Stream closed")))
;; Room for N more characters above what is pushed back, or the JDK's IOException.
(define (pbr-room! st n)
  (when (fx>? (vector-length st) 11)
    (when (vector-ref st 11) (pbr-open! st))
    (let loop ((left (- (vector-ref st 10) n)) (l (vector-ref st 1)))
      (cond ((< left 0) (throw-jvm 'java.io.IOException "Pushback buffer overflow"))
            ((pair? l) (loop (- left 1) (cdr l)))))))
(register-class-ctor! "PushbackReader"
  (lambda (rdr . size)
    (wrapped-stream rdr "in")
    (make-jstream "pushback-reader" (make-pbr-state rdr #f size) (stream-lock-over rdr))))
;; Fully-qualified aliases so (java.io.PushbackReader. …) / (java.io.StringReader. …)
;; resolve to these built-ins even when a library defines a deftype of the same
;; simple name (tools.reader), which would otherwise take the bare-name slot.
(register-class-ctor! "java.io.PushbackReader" (lookup-class class-ctors-tbl "PushbackReader"))
(register-class-ctor! "java.io.StringReader" (lookup-class class-ctors-tbl "StringReader"))
;; clojure.lang.LineNumberingPushbackReader is pushback over java.io.LineNumberReader,
;; and that reader normalizes line terminators: \r, \n and \r\n each read as a single
;; \n and bump the line number. So a source read through it looks the same whether it
;; was written on Unix, Windows or a classic Mac — tools.reader's source logging
;; depends on that, and without it a \r leaks through as its own character.
;; Its own jhost tag, not "pushback-reader": the value has to report
;; clojure.lang.LineNumberingPushbackReader for tools.reader's
;; (extend LineNumberingPushbackReader IndexingReader …) to dispatch. The methods
;; are shared with the plain reader below, so the two cannot drift.
(define (make-lnpbr rdr . size)
  (wrapped-stream rdr "in")
  ;; the size is its LineNumberReader's buffer; the pushback stays one character
  (when (and (pair? size) (<= (jnum->exact (car size)) 0))
    (throw-jvm 'IllegalArgumentException "Buffer size <= 0"))
  (make-jstream "line-numbering-pushback-reader" (make-pbr-state rdr #t '()) (stream-lock-over rdr)))
(register-class-ctor! "LineNumberingPushbackReader" make-lnpbr)
(register-class-ctor! "clojure.lang.LineNumberingPushbackReader" make-lnpbr)
;; One code unit from any reader, -1 at EOF. A PushbackReader asks for every
;; character it hands out, and the by-name dispatch cost ten times the read, so a
;; host reader's method is cached by tag, under the stamps a call site's cache
;; has (host-static.ss host-site-hit). Held for several tags at once: a program
;; reading two kinds of reader in turn would otherwise miss on every character.
;; #(entries arms epoch), an immutable alist of (tag . proc), replaced whole.
(define read-unit-cache (vector '() #f -1))
(define (read-unit r)
  (let ((c read-unit-cache))
    (cond ((and (jhost? r)
                (eq? (vector-ref c 1) method-dispatch-arms)
                (fx=? (vector-ref c 2) host-methods-epoch)
                (assq (jhost-tag r) (vector-ref c 0)))
           => (lambda (e) ((cdr e) r)))
          ((jhost? r) (read-unit-miss r))
          (else (record-method-dispatch r "read" jolt-nil)))))
;; host-site-miss reads, and leaves #(tag proc arms epoch) in SITE when the
;; method is one a site may keep.
(define (read-unit-miss r)
  (let* ((site (jolt-host-site-make))
         (u (host-site-miss site r "read" '()))
         (s (unbox site)))
    (when s
      (let* ((c read-unit-cache)
             (live? (and (eq? (vector-ref c 1) (vector-ref s 2))
                         (fx=? (vector-ref c 2) (vector-ref s 3))
                         (fx<? (length (vector-ref c 0)) 8)))
             (next (vector (cons (cons (vector-ref s 0) (vector-ref s 1))
                                 (if live? (vector-ref c 0) '()))
                           (vector-ref s 2) (vector-ref s 3))))
        (memory-order-release)
        (set! read-unit-cache next)))
    u))
;; The end of the input ends the line it is in, once.
(define (pbr-end-line! st)
  (when (vector-ref st 9)
    (vector-set! st 3 (+ 1 (vector-ref st 3)))
    (vector-set! st 9 #f)))
;; One character from the wrapped reader: the LineNumberReader half, which owns the
;; line count. read() folds each terminator to a \n; a bulk read is RAW?, the
;; character as it stands. Pushback sits ABOVE this (as it does on the JVM), so an
;; unread \n is handed straight back and does not count a second line.
(define (pbr-next st raw?)
  (when (pbr-unbuffered? st) (pbr-buffer! st))
  (let* ((c (read-unit (vector-ref st 0)))
         (n (if (fixnum? c) c (and (number? c) (jnum->exact c)))))
    (cond
      ((and (vector-ref st 5) (eqv? n 10))     ; the \n of a \r\n pair, already counted
       (let ((line? (eq? (vector-ref st 5) 'line)))
         (vector-set! st 5 #f)
         (if (and raw? (not line?)) c (pbr-next st raw?))))
      (else (pbr-count-line! st c n raw?)))))
;; C, which the wrapped reader answered and whose number is N, as it is handed out.
(define (pbr-count-line! st c n raw?)
  (vector-set! st 5 (eqv? n 13))
  (cond
    ((or (eqv? n 13) (eqv? n 10))
     (vector-set! st 3 (+ 1 (vector-ref st 3)))
     (vector-set! st 9 #f)
     (if raw? c (->num 10)))
    ((or (jolt-nil? c) (and n (< n 0)))
     ;; a bulk read ends the line only when it has nothing else to answer
     (unless raw? (pbr-end-line! st))
     c)
    (else (vector-set! st 9 #t) c)))
;; What read() of C does to the column and the line start. LINE-START?: C is a line feed
;; or the end of the input.
(define (pbr-count-column! st line-start?)
  (held-set! st 7 (held-ref st 6))
  (held-set! st 6 line-start?)
  (held-set! st 4 (if line-start? 1 (+ 1 (held-ref st 4)))))
;; unread of the unit U, and the same back.
(define (pbr-push-unit! st u)
  (vector-set! st 4 (- (vector-ref st 4) 1))
  (vector-set! st 1 (cons u (vector-ref st 1)))
  (vector-set! st 6 (vector-ref st 7)))

;; read(), when what it answers is pushed back or held by the wrapped reader, else #f
;; (stream-lock.ss stream-held). So is unread(int | char) with room for one more. A
;; capture, and the \n that may follow a \r, are left to the methods.
(define (pushback-reader-held-char self)
  (let* ((st (held-state self)) (pushed (held-ref st 1)))
    (and (if (null? pushed) (jstream? (held-ref st 0)) (fixnum? (car pushed)))
         (pbr-plain? st)
         (let ((c (if (null? pushed)
                      (pbr-held-unit st)
                      (begin (held-set! st 1 (cdr pushed)) (car pushed)))))
           (and c
                (begin (pbr-count-column! st (or (fx=? c 10) (fx=? c -1)))
                       c))))))
(define (pushback-reader-held-unread self ch)
  (let ((st (held-state self)))
    (and (pbr-plain? st)
         (or (fixnum? ch) (char? ch))
         (let room ((n 1) (l (vector-ref st 1)))
           (if (null? l)
               (<= n (vector-ref st 10))
               (and (fx<? n 8) (room (fx+ n 1) (cdr l)))))
         (begin (pbr-push-unit! st (if (char? ch) (char->integer ch) ch))
                jolt-nil))))
(register-held-method! "pushback-reader" "read" pushback-reader-held-char)
(register-held-method! "pushback-reader" "unread" pushback-reader-held-unread)
;; Open, and with no capture.
(define (pbr-plain? st)
  (and (fx>? (vector-length st) 13) (not (vector-ref st 11)) (not (vector-ref st 13))))
(define (pbr-held-unit st)
  (cond ((not (vector-ref st 2)) (reader-held-char (vector-ref st 0)))
        ((or (vector-ref st 5) (pbr-unbuffered? st)) #f)
        ((reader-held-char (vector-ref st 0)) => (lambda (c) (pbr-count-line! st c c #f)))
        (else #f)))
;; read() of R, which the reader that asks has the lock of, from what R holds, else #f. A
;; library's own read of it (class-extensions.ss) is called as any method is.
(define (reader-held-char r)
  (and (jstream? r)
       (not (fx=? (caar method-dispatch-arms) arm-priority-user-override))
       (let ((tag (jhost-tag r)))
         (cond ((eq? tag string-reader-tag) (string-reader-held-char r))
               ((eq? tag reader-adapter-tag) (ra-held-char r))
               ((eq? tag char-reader-tag) (char-reader-held-char r))
               (else #f)))))
;; Every java.io.Reader has close(), so the JVM's PushbackReader.close can call
;; in.close() unconditionally. jolt can be handed something a JVM PushbackReader
;; could not, a program's reify with a read and no close at all, and dispatching one at
;; it would throw where the JVM has nothing to throw about. So a record or reify is
;; asked whether it HAS the method; a host reader (io/reader, StringReader, the port
;; readers) always does and is dispatched straight.
(define (pbr-closeable? rdr)
  (if (or (jrec? rdr) (jreify? rdr))
      (and (iface-method rdr "close" #f) #t)
      #t))
;; The three parts of a bulk read. What was pushed back goes to BUF first: how many.
(define (pbr-read-pushed! st buf off len)
  (let loop ((i 0) (pushed (vector-ref st 1)))
    (if (or (null? pushed) (>= i len))
        (begin (vector-set! st 1 pushed) i)
        (begin (ja-set! buf (+ off i) (unit->jolt-char (char->cp (car pushed)))) (loop (+ i 1) (cdr pushed))))))
(define (pbr-read-inner! st buf off len)
  (reader-adapter-inner-read (vector-ref st 0) buf off len))
;; A LineNumberReader's: its first character may block, the rest are only what the
;; wrapped reader has, and each is counted. LineNumberingPushbackReader overrides read()
;; alone, so no column moves. A reader found at its end has ended its line.
(define (pbr-read-lines! st buf off len)
  (jnum->exact
    (let ((asked? #f))
      (reader-fill-available! buf off len
        (lambda ()
          (let ((u (pbr-next st #t)))
            (if (or (jolt-nil? u) (< (jnum->exact u) 0))
                (begin (unless asked? (pbr-end-line! st)) (eof-object))
                (begin (set! asked? #t) (unit->jolt-char (jnum->exact u))))))
        (lambda () (reader-ready? (vector-ref st 0)))))))
(define (pbr-ready? self)
  (let ((st (jhost-state self)))
    (pbr-open! st)
    (or (pair? (vector-ref st 1)) (reader-ready? (vector-ref st 0)))))
(define (pbr-no-mark) (throw-jvm 'java.io.IOException "mark/reset not supported"))
(define (reader-skip-check! n)
  (when (< n 0) (throw-jvm 'IllegalArgumentException "skip value is negative")))
;; skip: what is pushed back first, then the wrapped reader's own skip. A
;; LineNumberReader's reads the characters in bulk, so it counts their lines and
;; moves no column.
(define (pbr-skip self n0)
  (let ((st (jhost-state self)) (n (jnum->exact n0)))
    (reader-skip-check! n)
    (pbr-open! st)
    (let loop ((i 0))
      (cond ((>= i n) (->num i))
            ((pair? (vector-ref st 1)) (vector-set! st 1 (cdr (vector-ref st 1))) (loop (+ i 1)))
            ((vector-ref st 2)
             (let ((c (pbr-next st #t)))
               (if (or (jolt-nil? c) (< (jnum->exact c) 0))
                   (begin (pbr-end-line! st) (->num i))
                   (loop (+ i 1)))))
            (else (->num (+ i (jnum->exact (record-method-dispatch (vector-ref st 0) "skip"
                                             (jolt-vector (->num (- n i))))))))))))
(define (pbr-read self)
  (let* ((st (held-state self)) (len (vector-length st)) (pushed (held-ref st 1)))
    (when (and (fx>? len 11) (held-ref st 11)) (pbr-open! st))
    (let* ((c (cond
                ((pair? pushed) (held-set! st 1 (cdr pushed)) (car pushed))
                ((held-ref st 2) (pbr-next st #f))
                (else (read-unit (held-ref st 0)))))
           (n (if (fixnum? c) c (and (number? c) (jnum->exact c)))))
      (pbr-count-column! st (or (eqv? n 10) (eqv? n -1) (jolt-nil? c)))
      (when (and (fx>? len 13) (held-ref st 13) n (>= n 0))
        (pbr-capture! st (cons (integer->char n) (pbr-capture st))))
      c)))
;; .read(cbuf, off, len) -> what is pushed back, and then, with room left, one bulk read of
;; the wrapped reader. Count, or -1 at immediate EOF.
(define (pbr-read-array self args)
  (let ((st (jhost-state self)))
    (pbr-open! st)
    (let*-values (((cbuf off len) (reader-read-buf-args args))
                  ((pushed) (pbr-read-pushed! st cbuf off len)))
      (if (>= pushed len)
          (->num pushed)
          (let ((n ((if (vector-ref st 2) pbr-read-lines! pbr-read-inner!)
                    st cbuf (+ off pushed) (- len pushed))))
            (->num (cond ((>= n 0) (+ pushed n)) ((= pushed 0) -1) (else pushed))))))))
(register-host-methods! "pushback-reader"
  (list (cons "read" (with-charbuffer-read
                       (case-lambda ((self) (pbr-read self)) ((self . args) (pbr-read-array self args)))))
        (cons "markSupported" (lambda (self) #f))
        (cons "mark" (lambda (self limit) (pbr-no-mark)))
        (cons "reset" (lambda (self) (pbr-no-mark)))
        ;; PushbackReader.ready: something pushed back, or the wrapped reader ready
        (cons "ready" pbr-ready?)
        (cons "skip" pbr-skip)
        (cons "unread"
          (lambda (self ch . rest)
            (let ((st (jhost-state self)))
              (define (push-chars! off len)
                (pbr-room! st len)
                (let loop ((i (- (+ off len) 1)) (acc (vector-ref st 1)))
                  (if (< i off)
                      (vector-set! st 1 acc)
                      (loop (- i 1) (cons (->num (char->cp (ja-ref ch i))) acc)))))
              (cond
                ;; unread(char[] cbuf, off, len) — push cbuf[off,off+len) so cbuf[off]
                ;; reads back first (the list head).
                ((pair? rest) (push-chars! (jnum->exact (car rest)) (jnum->exact (cadr rest))))
                ((and (not (number? ch)) (char-array-arg? ch)) (push-chars! 0 (ja-len ch)))
                ;; unread(int|char) — push one code unit back, and step the counters and
                ;; the capture back over it (only this arity is
                ;; LineNumberingPushbackReader's own; the char[] ones are
                ;; PushbackReader's and leave them)
                (else
                 (pbr-room! st 1)
                 (pbr-push-unit! st (if (number? ch) ch (->num (char->cp ch))))
                 (let ((cs (pbr-capture st)))
                   (cond ((pair? cs) (pbr-capture! st (cdr cs)))
                         (cs (throw-jvm 'StringIndexOutOfBoundsException
                                        "Index -1 out of bounds for length 0")))))))
            jolt-nil))
        ;; What was read from here on is kept, and getString answers it, once.
        (cons "captureString"
          (lambda (self) (pbr-capture! (jhost-state self) '()) jolt-nil))
        (cons "getString"
          (lambda (self)
            (let* ((st (jhost-state self)) (cs (pbr-capture st)))
              (pbr-capture! st #f)
              (if cs (list->string (reverse cs)) jolt-nil))))
        ;; java.io.PushbackReader.close() is `in.close()` — it closes the reader it
        ;; WRAPS, and a no-op here leaked every one of them (jolt-lang/jolt#1109).
        ;; with-open over a PushbackReader is the normal spelling, so nothing else
        ;; ever closed the wrapped reader: jolt.loader brackets each source file
        ;; that way (stdlib/jolt/loader.clj), so every file it loaded stayed open
        ;; for the life of the process. Invisible on POSIX, where an open
        ;; descriptor does not stop an unlink; on Windows it makes the directory
        ;; undeletable, which is how it was found.
        ;;
        ;; Only the PUSHBACK readers delegate. The other no-op closes in this file
        ;; ("writer", "string-reader", ...) are over in-memory buffers, where a
        ;; no-op is exactly what the JDK does.
        (cons "close"
          (lambda (self)
            (let* ((st (jhost-state self)) (rdr (vector-ref st 8)))
              (when (fx>? (vector-length st) 11) (vector-set! st 11 #t))
              (when (and (not (jolt-nil? rdr)) (pbr-closeable? rdr))
                (record-method-dispatch rdr "close" jolt-nil)))
            jolt-nil))
        ;; 1-based, like clojure.lang.LineNumberingPushbackReader's own +1 over the
        ;; underlying LineNumberReader. A plain PushbackReader counts nothing.
        (cons "getLineNumber" (lambda (self) (->num (+ 1 (vector-ref (jhost-state self) 3)))))
        ;; setLineNumber(n): the NEXT getLineNumber answers n — the JVM stores
        ;; n-1 on the underlying LineNumberReader and adds its 1 back on read.
        ;; clojure.main/renumbering-read re-reads a form under the line it
        ;; came from this way.
        (cons "setLineNumber"
          (lambda (self n) (vector-set! (jhost-state self) 3 (- (jnum->exact n) 1)) jolt-nil))
        (cons "atLineStart" (lambda (self) (vector-ref (jhost-state self) 6)))
        (cons "getColumnNumber" (lambda (self) (->num (vector-ref (jhost-state self) 4))))
        ;; readLine: the next line without its terminator, nil at EOF. On the JVM
        ;; only the line-numbering subclass has it (from its BufferedReader half);
        ;; the shared method table gives it to the plain PushbackReader as well,
        ;; which is a superset with one reasonable meaning. Goes through this
        ;; table's own `read`, so the pushback buffer and the \r\n folding above
        ;; are both honored rather than re-implemented.
        (cons "readLine"
          (lambda (self)
            ;; a line that was not empty: LineNumberReader.readLine read the end of it
            (define (line-done!)
              (let ((st (jhost-state self)))
                (when (vector-ref st 5) (vector-set! st 5 'line))))
            (let loop ((acc '()))
              (let* ((u (read-unit self))
                     (n (and (number? u) (jnum->exact u))))
                (cond
                  ((or (jolt-nil? u) (and n (< n 0)))
                   ;; captured as the reference has it: the first character's own read, and
                   ;; then the rest of the line, null when there is none, with a newline
                   (let* ((st (jhost-state self)) (cs (pbr-capture st)))
                     (when (and cs (pair? acc))
                       (pbr-capture! st (append (if (null? (cdr acc)) (list #\newline #\l #\l #\u #\n)
                                                    (list #\newline))
                                                cs))))
                   (if (null? acc) jolt-nil (list->string (reverse acc))))
                  ((eqv? n 10)
                   (when (pair? acc) (line-done!))
                   (list->string (reverse (if (and (pair? acc) (char=? (car acc) #\return))
                                              (cdr acc) acc))))
                  (else (loop (cons (integer->char n) acc))))))))))
;; The line-numbering subclass IS a PushbackReader — same methods, same table.
;; Only the class it reports differs (see make-lnpbr).
(alias-host-methods! "line-numbering-pushback-reader" "pushback-reader")

;; ---- StringTokenizer --------------------------------------------------------
;; State #(string position delimiters return-delims?). A token is looked for when it is
;; asked for, by the delimiters as they are then: nextToken(delims) changes them for good.
(define (st-delim? st c)
  (let* ((ds (vector-ref st 2)) (n (string-length ds)))
    (let loop ((i 0)) (and (fx<? i n) (or (char=? c (string-ref ds i)) (loop (fx+ i 1)))))))
;; where the first token at or after I starts
(define (st-token-start st i)
  (jutil-need-arg (vector-ref st 2))
  (if (vector-ref st 3)
      i
      (let* ((s (vector-ref st 0)) (n (string-length s)))
        (let loop ((i i)) (if (and (fx<? i n) (st-delim? st (string-ref s i))) (loop (fx+ i 1)) i)))))
;; and the end of the one that starts at I. Only a delimiter that is handed out too can
;; start one, and it is one by itself.
(define (st-token-end st i)
  (let* ((s (vector-ref st 0)) (n (string-length s)))
    (let loop ((j i))
      (cond ((fx=? j n) j)
            ((not (st-delim? st (string-ref s j))) (loop (fx+ j 1)))
            ((fx=? i j) (fx+ j 1))
            (else j)))))
;; A tokenizer in an image written before the scan has #(token-vector position): the
;; tokens left become a string again, about a character none of them has.
(define (st-state self)
  (let ((st (jhost-state self)))
    (if (vector? (vector-ref st 0))
        (let* ((toks (list-tail (vector->list (vector-ref st 0)) (vector-ref st 1)))
               (sep (let loop ((c 0))
                      (let ((c1 (integer->char c)))
                        (if (exists (lambda (t) (memv c1 (string->list t))) toks) (loop (fx+ c 1)) (string c1)))))
               (new (vector (fold-left (lambda (s t) (string-append s sep t)) "" toks) 0 sep #f)))
          (jhost-state-set! self new)
          new)
        st)))
(define (st-next! self)
  (let* ((st (st-state self)) (s (vector-ref st 0)) (i (st-token-start st (vector-ref st 1))))
    (vector-set! st 1 i)
    (unless (fx<? i (string-length s)) (throw-jvm 'NoSuchElementException jolt-nil))
    (let ((e (st-token-end st i)))
      (vector-set! st 1 e)
      (substring s i e))))
(define (st-more? self)
  (let ((st (st-state self)))
    (fx<? (st-token-start st (vector-ref st 1)) (string-length (vector-ref st 0)))))
(define (st-count self)
  (let* ((st (st-state self)) (n (string-length (vector-ref st 0))))
    (let loop ((i (vector-ref st 1)) (count 0))
      (if (fx>=? i n)
          count
          (let ((i (st-token-start st i)))
            (if (fx>=? i n) count (loop (st-token-end st i) (fx+ count 1))))))))
(define string-tokenizer-ctor
  (case-lambda
    ((s) (string-tokenizer-ctor s " \t\n\r\f" #f))
    ((s delims) (string-tokenizer-ctor s delims #f))
    ((s delims return?)
     (when (jolt-nil? s) (throw-jvm 'NullPointerException (jolt-null-invoke "String.length()" "str")))
     (jolt-checkcast "java.lang.String" s)
     (jolt-checkcast "java.lang.String" delims)
     (make-jhost "string-tokenizer" (vector s 0 delims (jolt-truthy? return?))))))
(register-class-ctor! "StringTokenizer" string-tokenizer-ctor)
(register-host-methods! "string-tokenizer"
  (list (cons "hasMoreTokens" st-more?)
        (cons "countTokens" (lambda (self) (->num (st-count self))))
        (cons "nextToken" (case-lambda
                            ((self) (st-next! self))
                            ((self delims)
                             (jolt-checkcast "java.lang.String" delims)
                             (vector-set! (st-state self) 2 delims)
                             (st-next! self))))
        ;; StringTokenizer implements java.util.Enumeration — enumeration-seq drives
        ;; it through these, so alias them onto the token methods.
        (cons "hasMoreElements" st-more?)
        (cons "nextElement" st-next!)))

;; ---- StringJoiner -----------------------------------------------------------
;; state: #(delimiter prefix suffix empty-value parts-reversed count body-length)
;; editscript's :clj string patch (sreplace-character) builds its result through
;; one, a part per edit, so add is O(1) (a cons, plus a running body length that
;; makes length O(1) as on the JDK) and toString fills ONE preallocated string
;; back to front from the reversed parts -- no intermediate strings and no
;; apply over a list as long as the edit script.
;; empty-value is #f until setEmptyValue; until then an empty joiner renders
;; prefix+suffix, as the JDK does.
(define (sj-arg x) (java-string-of x))
;; a constructor or setEmptyValue argument: Objects.requireNonNull's NPE for nil
(define (sj-required x what)
  (if (eq? x jolt-nil)
      (throw-jvm 'NullPointerException (string-append "The " what " must not be null"))
      (sj-arg x)))
(define-syntax sj-st (syntax-rules () ((_ self i) (vector-ref (jhost-state self) i))))
(define (sj-count self) (sj-st self 5))
;; delimiters + parts, without prefix/suffix
(define (sj-body-length self)
  (let ((n (sj-count self)))
    (if (fx=? n 0)
        0
        (fx+ (sj-st self 6) (fx* (fx- n 1) (string-length (sj-st self 0)))))))
(define (sj-empty-value? self) (and (fx=? (sj-count self) 0) (sj-st self 3)))
(define (sj-length self)
  (or (and (sj-empty-value? self) (string-length (sj-st self 3)))
      (fx+ (string-length (sj-st self 1)) (sj-body-length self)
           (string-length (sj-st self 2)))))
;; Copy the body into OUT ending at index END, back to front.
(define (sj-fill-body! self out end)
  (let ((delim (sj-st self 0)) (dl (string-length (sj-st self 0))))
    (let loop ((ps (sj-st self 4)) (end end))
      (unless (null? ps)
        (let* ((p (car ps)) (pl (string-length p)) (at (fx- end pl)))
          (sa-string-copy-range! out at p 0 pl)
          (unless (null? (cdr ps))
            (sa-string-copy-range! out (fx- at dl) delim 0 dl)
            (loop (cdr ps) (fx- at dl))))))))
(define (sj-body self)
  (let* ((n (sj-body-length self)) (out (make-string n)))
    (sj-fill-body! self out n)
    out))
(define (sj-render self)
  (if (sj-empty-value? self)
      (sj-st self 3)
      (let* ((pre (sj-st self 1)) (suf (sj-st self 2))
             (total (sj-length self)) (out (make-string total))
             (sl (string-length suf)))
        (sa-string-copy-range! out 0 pre 0 (string-length pre))
        (sj-fill-body! self out (fx- total sl))
        (sa-string-copy-range! out (fx- total sl) suf 0 sl)
        out)))
(define (sj-add! self x)
  (let ((st (jhost-state self)) (s (sj-arg (jolt-checkcast "java.lang.CharSequence" x))))
    (vector-set! st 4 (cons s (vector-ref st 4)))
    (vector-set! st 5 (fx+ (vector-ref st 5) 1))
    (vector-set! st 6 (fx+ (vector-ref st 6) (string-length s)))
    self))
(define (sj-make delim prefix suffix)
  (make-jhost "string-joiner"
    (vector (sj-required delim "delimiter") (sj-required prefix "prefix")
            (sj-required suffix "suffix") #f '() 0 0)))
(register-class-ctor! "StringJoiner"
  (case-lambda
    ((delim) (sj-make delim "" ""))
    ((delim prefix suffix) (sj-make delim prefix suffix))))
(register-host-methods! "string-joiner"
  (list (cons "add" sj-add!)
        (cons "toString" sj-render)
        (cons "length" (lambda (self) (->num (sj-length self))))
        (cons "setEmptyValue"
              (lambda (self v) (vector-set! (jhost-state self) 3 (sj-required v "empty value")) self))
        ;; merge adds OTHER's joined parts, without its prefix/suffix, as one
        ;; element -- and nothing at all when other has no parts
        (cons "merge"
              (lambda (self other)
                (when (eq? other jolt-nil) (throw-jvm 'NullPointerException jolt-nil))
                (if (fx>? (sj-count other) 0) (sj-add! self (sj-body other)) self)))))

;; ---- String / MapEntry constructors -----------------------------------------
;; (String. bytes [charset]) decodes bytes (a bytevector OR a jolt byte-array)
;; with the named charset (UTF-8 default; ISO-8859-1/latin1/ascii = one byte per
;; char); else stringify. clj-http-lite's body coercion is (String. ^[B body cs).
(define (string-charset-name rest)
  (if (pair? rest)
      (let ((c (car rest)))
        ;; via charset-arg-name: a "charset" jhost's state is the
        ;; #(canonical-name encode-max) vector charset-for-name builds, not an
        ;; alist, and assq on it raised "improperly formed alist" — so
        ;; (String. bytes (Charset/forName …)) threw where the JVM decodes.
        (cond ((or (string? c) (and (jhost? c) (string=? (jhost-tag c) "charset")))
               (charset-arg-name c))
              (else "UTF-8")))
      "UTF-8"))
;; Direct UTF-8 decode of bv[off .. off+len) matching Java's UTF-8 decoder:
;; whole bytevectors and slices > 16 bytes go straight to utf8-bytes->string
;; (%utf8-java-plain? + Chez's C utf8->string), avoiding both
;; the byte-at-a-time loop cost at optimize-level 2 and discarding/re-decoding
;; an ASCII prefix on non-ASCII buffers. Short proper slices (<= 16 bytes)
;; decode directly into out without allocating a temporary slice bytevector,
;; finishing any non-ASCII/BOM/malformed bytes in-place via %utf8-java-step.
(define (decode-utf8-bv-slice bv off len)
  (cond
    ((fx=? len 0) (make-string 0))
    ((and (fx=? off 0) (fx=? len (bytevector-length bv)))
     (utf8-bytes->string bv))
    ((fx>? len 16)
     (let ((slice (make-bytevector len)))
       (bytevector-copy! bv off slice 0 len)
       (utf8-bytes->string slice)))
    (else
     (let ((out (make-string len))
           (end (sa-ufx+ off len)))
       (let loop ((i 0) (j off))
         (if (sa-ufx<? j end)
             (let ((b (bytevector-u8-ref bv j)))
               (if (sa-ufx<? b 128)
                   (begin
                     (sa-ustring-set! out i (integer->char b))
                     (loop (sa-ufx+ i 1) (sa-ufx+ j 1)))
                   (let jloop ((j j) (o i))
                     (if (sa-ufx>=? j end)
                         (if (sa-ufx=? o len) out (substring out 0 o))
                         (let-values (((c next) (%utf8-java-step bv j end #f)))
                           (sa-ustring-set! out o (integer->char c))
                           (jloop next (sa-ufx+ o 1)))))))
             out))))))
(define (decode-latin1-bv-slice bv off len)
  (let ((out (make-string len)))
    (let loop ((i 0) (j off))
      (if (sa-ufx<? i len)
          (begin
            (sa-ustring-set! out i (integer->char (bytevector-u8-ref bv j)))
            (loop (sa-ufx+ i 1) (sa-ufx+ j 1)))
          out))))
;; a byte past 127 is not ASCII, and the JVM's decoder replaces it with
;; U+FFFD rather than reading it as Latin-1
(define (decode-us-ascii-bv-slice bv off len)
  (let ((out (make-string len)))
    (let loop ((i 0) (j off))
      (if (sa-ufx<? i len)
          (let ((b (bytevector-u8-ref bv j)))
            (sa-ustring-set! out i (if (sa-ufx<? b 128) (integer->char b) #\xFFFD))
            (loop (sa-ufx+ i 1) (sa-ufx+ j 1)))
          out))))
;; Decode bv[off .. off+len) under cs-arg (string, Charset jhost, or #f for
;; default UTF-8). Canonical names skip charset-lookup / ascii-string-down
;; allocation; everything else falls through to charset-canonical-down and
;; java-decode-all (preserving all aliases and UnsupportedEncodingException).
(define (decode-bv-slice bv off len cs-arg)
  (if (not cs-arg)
      (decode-utf8-bv-slice bv off len)
      (let ((name (cond ((string? cs-arg) cs-arg)
                        ((and (jhost? cs-arg) (string=? (jhost-tag cs-arg) "charset"))
                         (charset-name cs-arg))
                        (else "UTF-8"))))
        (cond
          ((or (string=? name "UTF-8") (string=? name "utf-8"))
           (decode-utf8-bv-slice bv off len))
          ((or (string=? name "ISO-8859-1") (string=? name "iso-8859-1"))
           (decode-latin1-bv-slice bv off len))
          ((or (string=? name "US-ASCII") (string=? name "us-ascii"))
           (decode-us-ascii-bv-slice bv off len))
          (else
           (let ((cs (charset-canonical-down name)))
             (cond
               ((string=? cs "utf-8") (decode-utf8-bv-slice bv off len))
               ((string=? cs "iso-8859-1") (decode-latin1-bv-slice bv off len))
               ((string=? cs "us-ascii") (decode-us-ascii-bv-slice bv off len))
               ;; UTF-16, UTF-32 and everything iconv knows: the same incremental
               ;; decoders an InputStreamReader streams through (natives-str.ss),
               ;; run over the slice at once.
               (else
                (let ((slice (if (and (fx=? off 0) (fx=? len (bytevector-length bv)))
                                 bv
                                 (let ((out (make-bytevector len)))
                                   (bytevector-copy! bv off out 0 len)
                                   out))))
                  (java-decode-all slice cs name))))))))))
;; utf8-bytes->string, not utf8->string: Java's decoder replaces malformed
;; input per RUN and Chez's per SEQUENCE, so the two differ on overlongs
;; and on a leading BOM (natives-str.ss has the table). Every byte->text
;; seam below this -- (String. bytes), slurp of a byte array or a byte
;; stream, .readAllBytes, the CharsetDecoder, a zip entry name -- inherits
;; this decoder (jolt-dta.13).
(define (decode-bytevector bv rest)
  (decode-bv-slice bv 0 (bytevector-length bv) (if (pair? rest) (car rest) #f)))
;; String's checkBoundsOffCount for byte[]/bytevector slices, with the JDK
;; exception class and message.
(define (string-slice-range n off len)
  (if (and (fixnum? off) (fixnum? len))
      (if (and (fx>=? off 0) (fx>=? len 0) (fx<=? off (fx- n len)))
          (values off len)
          (throw-jvm 'StringIndexOutOfBoundsException
                     (string-append "Range [" (number->string off) ", " (number->string off)
                                    " + " (number->string len) ") out of bounds for length "
                                    (number->string n))))
      (let ((eo (jnum->exact off)) (el (jnum->exact len)))
        (unless (and (>= eo 0) (>= el 0) (<= eo (- n el)))
          (throw-jvm 'StringIndexOutOfBoundsException
                     (string-append "Range [" (number->string eo) ", " (number->string eo)
                                    " + " (number->string el) ") out of bounds for length "
                                    (number->string n))))
        (values eo el))))
;; Resolve a bytevector or byte jolt-array slice to (values bv off len) with
;; zero copy for bytevector-backed byte arrays (only legacy boxed-vector byte
;; arrays copy their slice into a temporary bytevector).
(define (bytes-source-slice x off len)
  (if (bytevector? x)
      (let-values (((o l) (string-slice-range (bytevector-length x) off len)))
        (values x o l))
      (let ((v (jolt-array-vec x)))
        (if (bytevector? v)
            (let-values (((o l) (string-slice-range (bytevector-length v) off len)))
              (values v o l))
            (let-values (((o l) (string-slice-range (ja-len x) off len)))
              (let ((tmp (make-bytevector l)))
                (ja-bytes->bv! x o tmp 0 l)
                (values tmp 0 l)))))))
(define (bytes-source-whole x)
  (if (bytevector? x)
      x
      (let ((v (jolt-array-vec x)))
        (if (bytevector? v) v (na-bytearray->bv x)))))
;; The deprecated String(byte[] ascii, int hibyte [, int offset, int count]):
;; each char is hibyte's low 8 bits over the byte's, no charset involved.
;; Because hi has its low 8 bits clear, either every byte lands in the UTF-16
;; surrogate block (#xD800..#xDFFF -> all U+FFFD) or no byte ever can, so the
;; inner loop needs no per-byte surrogate test.
(define (string-from-hibyte-bv bv off len hibyte)
  (if (fx=? len 0)
      (make-string 0)
      (let ((hi (fxsll (fxand (if (fixnum? hibyte) hibyte (jolt-unchecked-int hibyte)) #xff) 8)))
        (cond
          ((fx=? hi 0)
           (let ((out (make-string len)))
             (let loop ((i 0) (j off))
               (if (sa-ufx<? i len)
                   (begin
                     (sa-ustring-set! out i (integer->char (bytevector-u8-ref bv j)))
                     (loop (sa-ufx+ i 1) (sa-ufx+ j 1)))
                   out))))
          ((and (fx>=? hi #xD800) (fx<=? hi #xDF00))
           (make-string len #\xFFFD))
          (else
           (let ((out (make-string len)))
             (let loop ((i 0) (j off))
               (if (sa-ufx<? i len)
                   (begin
                     (sa-ustring-set! out i (integer->char (sa-ufxior hi (bytevector-u8-ref bv j))))
                     (loop (sa-ufx+ i 1) (sa-ufx+ j 1)))
                   out))))))))
;; String(int[] codePoints, int offset, int count). The range check is the JDK's
;; checkBoundsOffCount, then every element must be a code point (0..0x10FFFF) or
;; it is IllegalArgumentException naming the value. A surrogate is a valid code
;; point there; as in the other joiners, a high unit followed by a low one pairs
;; into the code point and a lone unit is U+FFFD.
(define (string-from-code-points a off cnt)
  (let ((n (ja-len a)))
    (unless (and (fixnum? off) (fixnum? cnt) (fx>=? off 0) (fx>=? cnt 0) (fx<=? (fx+ off cnt) n))
      (throw-jvm 'StringIndexOutOfBoundsException
                 (string-append "Range [" (number->string off) ", " (number->string off)
                                " + " (number->string cnt) ") out of bounds for length "
                                (number->string n))))
    (let ((end (fx+ off cnt)))
      (do ((i off (fx+ i 1))) ((fx=? i end))
        (let ((c (ja-ref a i)))
          (unless (and (>= c 0) (<= c #x10FFFF))
            (throw-jvm 'IllegalArgumentException (number->string c)))))
      (let loop ((i off) (acc '()))
        (if (fx>=? i end)
            (list->string (reverse acc))
            (let ((c (ja-ref a i))
                  (d (if (fx<? (fx+ i 1) end) (ja-ref a (fx+ i 1)) -1)))
              (cond
                ((and (<= #xD800 c #xDBFF) (<= #xDC00 d #xDFFF))
                 (loop (fx+ i 2) (cons (integer->char (+ #x10000 (* (- c #xD800) #x400) (- d #xDC00))) acc)))
                ((<= #xD800 c #xDFFF) (loop (fx+ i 1) (cons #\xFFFD acc)))
                (else (loop (fx+ i 1) (cons (integer->char c) acc))))))))))
(define (string-from-char-array x off cnt)
  (let* ((v (jolt-array-vec x))
         (n (ja-len x))
         (ok? (and (fixnum? off) (fixnum? cnt)
                   (fx>=? off 0) (fx>=? cnt 0) (fx<=? (fx+ off cnt) n))))
    ;; String's checkBoundsOffCount: same exception and message as the
    ;; byte[] slice above, before any character is read.
    (unless ok?
      (throw-jvm 'StringIndexOutOfBoundsException
                 (string-append "Range [" (number->string off) ", " (number->string off)
                                " + " (number->string cnt) ") out of bounds for length "
                                (number->string n))))
    (cond
      ;; NOT substring: Chez's substring is ~2.2x slower than an
      ;; explicit copy of the same bytes (measured on 8.1M characters,
      ;; x20: whole 1301ms vs 589ms for string-copy, half 831ms vs
      ;; 374ms for make-string + string-copy!). Since the backing is
      ;; already a string, the whole-array case — which is what
      ;; (String. ca) means — is exactly string-copy.
      ((and ok? (string? v))
       (if (and (fx=? off 0) (fx=? cnt (string-length v)))
           (string-copy v)
           (let ((out (make-string cnt)))
             (sa-string-copy-range! out 0 v off (fx+ off cnt))
             out)))
      ;; the boxed backing, which may hold surrogate units: the
      ;; region joiner pairs them (natives-array.ss, #1455)
      ((and ok? (vector? v)) (char-array-region x off cnt))
      (else
       (let ((out (make-string cnt)))
         (let loop ((i 0))
           (if (fx=? i cnt) out
               (begin (string-set! out i (ja-ref x (fx+ off i)))
                      (loop (fx+ i 1))))))))))
(define (string-no-ctor) (throw-no-ctor "java.lang.String"))
(define (string-null-array)
  (throw-jvm 'NullPointerException "Cannot read the array length because \"bytes\" is null"))
(define (string-byte-source? x)
  (or (bytevector? x) (and (jolt-array? x) (eq? (jolt-array-kind x) 'byte))))
;; an int parameter of a String constructor takes an integer and nothing else: a
;; double, nil or keyword finds no constructor
(define (string-ctor-int? n) (or (fixnum? n) (and (number? n) (exact? n) (integer? n))))
;; a charset argument: its name, a Charset, or nil, which finds a constructor and
;; is refused inside it
(define (string-ctor-charset? c)
  (or (string? c) (jolt-nil? c) (and (jhost? c) (string=? (jhost-tag c) "charset"))))
(define (string-ctor-decode bv off len cs)
  (if (jolt-nil? cs)
      (throw-jvm 'NullPointerException jolt-nil)
      (decode-bv-slice bv off len cs)))
;; Fixed-arity case-lambda avoids rest-list allocation and `apply` on every
;; (String. ...) call, and decodes byte[]/bytevector slices directly from the
;; backing bytevector with no intermediate bytevector copy.
(define jolt-new-string
  (case-lambda
    (() (make-string 0))
    ((x)
     (cond ((jolt-nil? x)
            (throw-jvm 'NullPointerException
                       (jolt-null-invoke "java.lang.AbstractStringBuilder.getValue()" "asb")))
           ((string? x) (string-copy x))
           ((bytevector? x) (decode-utf8-bv-slice x 0 (bytevector-length x)))
           ((jolt-array? x)
            (let ((k (jolt-array-kind x)))
              (cond ((eq? k 'byte)
                     (let ((bv (bytes-source-whole x)))
                       (decode-utf8-bv-slice bv 0 (bytevector-length bv))))
                    ((eq? k 'char) (string-from-char-array x 0 (ja-len x)))
                    ((eq? k 'int)
                     (throw-jvm 'IllegalArgumentException "No matching ctor found for class java.lang.String"))
                    (else (throw-no-ctor "java.lang.String")))))
           ;; String(StringBuilder) and String(StringBuffer)
           ((sb-jhost? x) (jolt-str-piece x))
           (else (throw-no-ctor "java.lang.String"))))
    ((x a)
     (cond ((not (or (string-ctor-int? a) (string-ctor-charset? a))) (string-no-ctor))
           ((jolt-nil? x) (string-null-array))
           ((string-byte-source? x)
            (let ((bv (bytes-source-whole x)))
              (if (number? a)
                  (string-from-hibyte-bv bv 0 (bytevector-length bv) a)
                  (string-ctor-decode bv 0 (bytevector-length bv) a))))
           (else (string-no-ctor))))
    ((x a b)
     (cond ((not (and (string-ctor-int? a) (string-ctor-int? b))) (string-no-ctor))
           ((jolt-nil? x) (string-null-array))
           ((string-byte-source? x)
            (let-values (((bv off len) (bytes-source-slice x a b)))
              (decode-utf8-bv-slice bv off len)))
           ((and (jolt-array? x) (eq? (jolt-array-kind x) 'char))
            (string-from-char-array x a b))
           ((and (jolt-array? x) (eq? (jolt-array-kind x) 'int))
            (string-from-code-points x a b))
           (else (string-no-ctor))))
    ((x a b c)
     (cond ((not (and (string-ctor-int? a) (string-ctor-int? b)
                      (or (string-ctor-int? c) (string-ctor-charset? c))))
            (string-no-ctor))
           ((jolt-nil? x) (string-null-array))
           ((not (string-byte-source? x)) (string-no-ctor))
           ((number? c)
            (let-values (((bv off len) (bytes-source-slice x b c)))
              (string-from-hibyte-bv bv off len a)))
           (else
            (let-values (((bv off len) (bytes-source-slice x a b)))
              (string-ctor-decode bv off len c)))))
    ((x . rest) (string-no-ctor))))
;; new String() is the empty string
(register-class-ctor! "String" jolt-new-string)
(register-class-ctor! "MapEntry" (lambda (k v) (make-map-entry k v)))
;; clojure.lang.APersistentVector$RSeq: the reverse seq of an Indexed value from
;; index i down to 0, as an IPersistentVector deftype's rseq builds it
;; (clojure.core.Vec). The same lazy cells a native vector's rseq uses, so the
;; class answer and the walk match.
(define lz-indexed-rseq
  (register-lazy-src! 'indexed-rseq (lambda (v i) (indexed->rseq v i))))
(define (indexed->rseq v i)
  (if (fx<? i 0)
      jolt-nil
      (make-cseqn (jolt-nth v i) (make-lazy-src lz-indexed-rseq v (fx- i 1)) sk-rseq jolt-nil (fx+ i 1))))
(let ((rseq-ctor (lambda (v i) (indexed->rseq v (jnum->exact i)))))
  (register-class-ctor! "APersistentVector$RSeq" rseq-ctor)
  (register-class-ctor! "clojure.lang.APersistentVector$RSeq" rseq-ctor))
;; clojure.lang.MapEntry/create — the static factory clojure.walk and kin use
;; when rebuilding map entries.
(register-class-statics! "MapEntry" (list (cons "create" (lambda (k v) (make-map-entry k v)))))
;; FileSystemException(file) and (file, other, reason): the strings are kept as
;; given (no native path rendering: the caller wrote them) and the message is built
;; from them as getMessage builds it. A class under it has one or the other or both.
(define (exc-of-file c file other reason)
  (let* ((given (lambda (x) (if (jolt-nil? (exc-string x)) #f x)))
         (file (given file)) (other (given other)) (reason (given reason)))
    (jolt-host-throwable/detail c
      (or (fs-exception-message-for #f file other reason) jolt-nil)
      (vector file other reason))))
(register-exc-ctor!
  (lambda (c)
    (case-lambda ((file) (exc-of-file c file jolt-nil jolt-nil))
                 ((file other reason) (exc-of-file c file other reason))))
  "java.nio.file.FileSystemException" "java.nio.file.AccessDeniedException"
  "java.nio.file.FileAlreadyExistsException" "java.nio.file.NoSuchFileException"
  "java.nio.file.NotLinkException")
(register-exc-ctor!
  (lambda (c) (lambda (file) (exc-of-file c file jolt-nil jolt-nil)))
  "java.nio.file.DirectoryNotEmptyException" "java.nio.file.FileSystemLoopException"
  "java.nio.file.NotDirectoryException")
(register-exc-ctor!
  (lambda (c) (lambda (file other reason) (exc-of-file c file other reason)))
  "java.nio.file.AtomicMoveNotSupportedException")

;; java.sql.SQLException(reason, SQLState, vendorCode), every prefix of it, and a
;; cause after any of those or alone. BatchUpdateException puts its int[] update
;; counts before the cause, and keeps a copy of them. The parameter lists are
;; spelled s, n, a and c: a String, an int, the counts, a Throwable; the arguments
;; pick the first they fit. The detail vector is what throwable-detail-accessors
;; (records-interop.ss) reads: SQLState, vendor code, counts; then the next
;; exception setNextException chains on.
(define (sql-exc-ctor . shapes)
  (define (fits? shape args)
    (and (fx=? (string-length shape) (length args))
         (for-all (lambda (k x)
                    (case k
                      ((#\n) (and (integer? x) (exact? x)))
                      ((#\s) (or (jolt-nil? x) (string? x)))
                      ((#\a) (or (jolt-nil? x) (and (jolt-array? x) (eq? (jolt-array-kind x) 'int))))
                      ((#\l) (or (jolt-nil? x) (and (jolt-array? x) (eq? (jolt-array-kind x) 'long))))
                      (else (or (jolt-nil? x) (exc-throwable? x)))))
                  (string->list shape) args)))
  (lambda (c)
    (host-arity-of (map string-length shapes) #f
      (lambda args
        (let* ((shape (or (find (lambda (s) (fits? s args)) shapes) (throw-no-ctor c)))
               (given (map cons (string->list shape) args))
               (value (lambda (k default) (let ((p (assv k given))) (if p (cdr p) default))))
               (strings (map cdr (filter (lambda (p) (char=? (car p) #\s)) given)))
               (counts (let ((a (assv #\a given)))
                         (if a (cdr a) (value #\l jolt-nil))))
               (cause (value #\c jolt-nil))
               (msg (cond ((pair? strings) (car strings))
                          ((jolt-nil? cause) jolt-nil)
                          (else (jolt-str-piece cause))))
               (code (let ((n (value #\n #f)))
                       (if n (jolt-box-int n) 0)))
               (detail (vector (if (and (pair? strings) (pair? (cdr strings))) (cadr strings) jolt-nil)
                               code
                               (if (jolt-nil? counts)
                                   jolt-nil
                                   (make-jolt-array (ja-copy counts) (jolt-array-kind counts)))
                               jolt-nil)))
          (if (assv #\c given)
              (throwable-given/detail c msg cause detail)
              (jolt-host-throwable/detail c msg detail)))))))
(let-values (((keys vals) (hashtable-entries jvm-class-parents)))
  (vector-for-each
    (lambda (c supers)
      (when (jch-isa? c "java.sql.SQLException")
        (register-exc-ctor! (sql-exc-ctor "" "s" "c" "sc" "ss" "ssn" "ssc" "ssnc") c)))
    keys vals))
(register-exc-ctor! (sql-exc-ctor "" "c" "a" "sa" "ac" "ssa" "sac" "ssna" "ssac" "ssnac" "ssnlc")
  "java.sql.BatchUpdateException")
;; JVM exception ctors, derived from the ONE exception hierarchy in
;; class-hierarchy.ss: every class under Throwable gets what make-exc-ctor
;; (records-interop.ss, shared with Gambit) answers for it.
(let-values (((keys vals) (hashtable-entries jvm-class-parents)))
  (vector-for-each
    (lambda (canonical supers)
      (when (jch-isa? canonical "Throwable")
        (let ((ctor (make-exc-ctor canonical)))
          (when ctor
            (register-class-ctor! (jch-last-segment canonical) ctor)
            (register-class-ctor! canonical ctor)))))
    keys vals))
;; getUpdateCounts hands out a copy of the stored counts as int[], and
;; getLargeUpdateCounts the same counts as long[].
(define (sql-copy-counts v want-kind)
  (if (eq? (jolt-array-kind v) want-kind)
      (make-jolt-array (ja-copy v) want-kind)
      (let* ((n (ja-len v))
             (dst (make-jolt-array (na-make-backing n want-kind 0) want-kind)))
        (do ((i 0 (fx+ i 1))) ((fx=? i n) dst)
          (let ((x (ja-ref v i)))
            (ja-set! dst i (if (eq? want-kind 'int) (jolt-box-int x) x)))))))
(set! throwable-detail-value
  (lambda (name v)
    (cond ((not (jolt-array? v)) v)
          ((string=? name "getLargeUpdateCounts") (sql-copy-counts v 'long))
          ((string=? name "getUpdateCounts") (sql-copy-counts v 'int))
          (else (make-jolt-array (ja-copy v) (jolt-array-kind v))))))
;; The getters bean reads off a throwable. throwable-method is a dispatch over
;; the receiver, so they are declared by class (host-static.ss
;; register-bean-getters!): Throwable's own, ExceptionInfo's data, and each
;; exception class's detail accessors from the table that already lists them.
(register-bean-getters! "java.lang.Throwable"
  '("getMessage" "getLocalizedMessage" "getCause" "getStackTrace" "getSuppressed"))
(register-bean-getters! "clojure.lang.ExceptionInfo" '("getData"))
;; ...and the other classes whose methods are a dispatch over the receiver.
(register-bean-getters! "java.sql.SQLException" '("getNextException"))
(register-bean-getters! "java.util.Date"
  '("getTime" "getYear" "getMonth" "getDate" "getDay" "getHours" "getMinutes" "getSeconds"
    "getTimezoneOffset"))
(register-bean-getters! "java.sql.Timestamp" '("getNanos"))
(register-bean-getters! "java.util.UUID" '("getMostSignificantBits" "getLeastSignificantBits"))
(register-bean-getters! "java.io.File"
  '("getPath" "getName" "getParent" "getParentFile" "getAbsolutePath" "getAbsoluteFile"
    "getCanonicalPath" "getCanonicalFile"
    "getTotalSpace" "getFreeSpace" "getUsableSpace"
    "isAbsolute" "isDirectory" "isFile" "isHidden"))
(for-each (lambda (row)
            (register-bean-getters! (car row)
              (filter (lambda (n) (not (throwable-detail-field? n))) (map car (cdr row)))))
          throwable-detail-accessors)

;; ---- URLEncoder / URLDecoder (www-form-urlencoded) --------------------------
;; Both honour the charset argument, which they used to ignore and always encode
;; UTF-8 — so (URLEncoder/encode "\u3044" "Shift_JIS") is %82%A2, not %E3%81%84.
;;
;; The conversion is per RUN, not per string or per character, which is what the
;; JVM does: unreserved ASCII passes through as itself and only the characters
;; between them are converted, together. It matters for a stateful charset —
;; UTF-16 writes a byte-order mark at the head of whatever it is handed, so
;; (URLEncoder/encode "foo/bar" "UTF-16") is foo%FE%FF%00%2Fbar, one mark before
;; the escaped "/" rather than one at the head of the whole string.
(define (url-unreserved-char? c)
  (let ((b (char->integer c)))
    (or (and (>= b 48) (<= b 57)) (and (>= b 65) (<= b 90)) (and (>= b 97) (<= b 122))
        (= b 46) (= b 42) (= b 95) (= b 45))))
(define hex-digits "0123456789ABCDEF")
;; The charset is validated up front, as on the JVM: a name the host cannot honour
;; is an error even when the input happens to be all-unreserved and no conversion
;; would have run.
(define (url-charset cs)
  (let ((name (charset-arg-name cs)))
    (if (charset-known? name) cs (unsupported-encoding-throw name))))
(define (url-encode s . rest)
  (let* ((str (jolt-str-piece s))
         (cs (url-charset (if (null? rest) "UTF-8" (car rest))))
         (n (string-length str))
         (out '()))
    (define (emit-escaped! bv)
      (do ((i 0 (+ i 1))) ((= i (bytevector-length bv)))
        (let ((b (bytevector-u8-ref bv i)))
          (set! out (cons (string-ref hex-digits (bitwise-and b 15))
                     (cons (string-ref hex-digits (bitwise-arithmetic-shift-right b 4))
                       (cons #\% out)))))))
    (let loop ((i 0))
      (if (>= i n)
          (list->string (reverse out))
          (let ((c (string-ref str i)))
            (cond
              ((url-unreserved-char? c) (set! out (cons c out)) (loop (+ i 1)))
              ((char=? c #\space) (set! out (cons #\+ out)) (loop (+ i 1)))
              (else
               (let run ((j i))
                 (if (and (< j n)
                          (not (url-unreserved-char? (string-ref str j)))
                          (not (char=? (string-ref str j) #\space)))
                     (run (+ j 1))
                     (begin (emit-escaped! (charset-encode-bv (substring str i j) cs))
                            (loop j)))))))))))
(define (hexv c)
  (cond ((and (char<=? #\0 c) (char<=? c #\9)) (- (char->integer c) 48))
        ((and (char<=? #\A c) (char<=? c #\F)) (- (char->integer c) 55))
        ((and (char<=? #\a c) (char<=? c #\f)) (- (char->integer c) 87))
         (else (throw-jvm 'IllegalArgumentException "URLDecoder: illegal hex escape"))))
(define (url-decode s . rest)
  (when (and (pair? rest) (equal? (car rest) ""))
    (unsupported-encoding-throw "URLDecoder: empty string enc parameter"))
  (let* ((str (jolt-str-piece s))
         (cs (list (url-charset (if (null? rest) "UTF-8" (car rest)))))
         (n (string-length str))
         (out '()))
    (let loop ((i 0))
      (if (>= i n)
          (list->string (reverse out))
          (let ((c (string-ref str i)))
            (cond
              ((char=? c #\+) (set! out (cons #\space out)) (loop (+ i 1)))
              ((char=? c #\%)
               (let run ((j i) (bytes '()))
                 (if (and (< j n) (char=? (string-ref str j) #\%))
                     (run (+ j 3) (cons (+ (* 16 (hexv (string-ref str (+ j 1))))
                                           (hexv (string-ref str (+ j 2))))
                                        bytes))
                     (let ((dec (decode-bytevector (u8-list->bytevector (reverse bytes)) cs)))
                       (do ((k 0 (+ k 1))) ((= k (string-length dec)))
                         (set! out (cons (string-ref dec k) out)))
                       (loop j)))))
              (else (set! out (cons c out)) (loop (+ i 1)))))))))
(define (u8-list->bytevector lst)
  (let ((bv (make-bytevector (length lst))))
    (let loop ((l lst) (i 0)) (if (null? l) bv (begin (bytevector-u8-set! bv i (car l)) (loop (cdr l) (+ i 1)))))))
;; Registered under the QUALIFIED name, which mirrors to the short one (see
;; class-statics-merge!): the short spelling alone left both classes with working
;; statics and no class TOKEN, because forname-known? consults the statics table
;; by FQN only. So (Class/forName "java.net.URLDecoder") was a
;; ClassNotFoundException while (URLDecoder/decode …) worked — and an interpreter
;; that resolves the qualifier as a classname before the static (SCI, which is how
;; kmet evaluates extensions) could not reach the static at all. Their rows in the
;; class graph are in class-hierarchy.ss. #999.
(register-class-statics! "java.net.URLEncoder" (list (cons "encode" url-encode)))
(register-class-statics! "java.net.URLDecoder" (list (cons "decode" url-decode)))
;; Charset is registered further down, under the qualified name — which mirrors
;; to the short one — and answers with a charset OBJECT (charset-for-name, which
;; validates the name and carries the encoding). A second short-name registration
;; stood here answering with the canonical name string, and was overwritten member
;; for member by that one: dead, and JOLT_DEBUG reported the overwrite as drift
;; between two host files.

;; ---- Base64 (RFC 4648) ------------------------------------------------------
;; One codec, two alphabets: basic (+/) and URL-safe (-_), section 5 of the RFC.
;; An encoder jhost carries (vector alphabet pad? line-width line-sep) and a
;; decoder (vector alphabet pad? mime?), so getUrlEncoder/getUrlDecoder,
;; getMimeEncoder/getMimeDecoder and .withoutPadding are the SAME tags with
;; different state — .withoutPadding returns a fresh encoder, like the JDK's
;; (whose encoders are immutable), and each decoder rejects the other
;; alphabet's chars because its table holds only its own alphabet.
;;
;; The MIME pair is the other half of RFC 2045: the encoder breaks its output
;; into lines and the decoder IGNORES every character outside the alphabet, which
;; is what makes a PEM/PKCS#8 body — wrapped at 64 columns, newlines and all —
;; decodable at all. The basic decoder refuses those line breaks, so it is no
;; substitute, and every PEM-reading path (JWT, service-account login) failed on
;; the first decode without them (#955).
(define b64-alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
(define b64url-alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")
(define (b64-state-ref self i dflt)
  (let ((st (jhost-state self)))
    (if (and (vector? st) (> (vector-length st) i)) (vector-ref st i) dflt)))
(define (b64-self-alphabet self) (b64-state-ref self 0 b64-alphabet))
(define (b64-self-pad? self) (b64-state-ref self 1 #t))
(define (b64-self-width self) (b64-state-ref self 2 0))
(define (b64-self-sep self) (b64-state-ref self 3 ""))
(define (b64-self-mime? self) (b64-state-ref self 2 #f))
(define (b64-byte-array? x) (and (jolt-array? x) (eq? (jolt-array-kind x) 'byte)))
;; The bytes of a byte[] argument: null is a NullPointerException naming the
;; parameter, and anything but a byte[] a ClassCastException.
(define (b64-bytes x name)
  (cond ((b64-byte-array? x) (na-bytearray->bv x))
        ((jolt-nil? x) (throw-null-array name))
        (else (jolt-checkcast-fail x "[B"))))
;; The bytes of SRC as base64 text, itself in bytes. Three bytes give four
;; characters; a tail of one or two gives two or three, and = up to four when
;; PAD?. SEP goes between lines of WIDTH characters and never after the last one,
;; the JDK's MIME shape. WIDTH is a multiple of 4, so a line ends where a group
;; does; 0 (every encoder but the MIME one) wraps nothing.
(define (b64-encode src alphabet pad? width sep)
  (let* ((n (bytevector-length src))
         (tail (fxremainder n 3))
         (text (fx+ (fx* 4 (fxquotient n 3))
                    (cond ((fx=? tail 0) 0) (pad? 4) (else (fx+ tail 1)))))
         (seplen (string-length sep))
         (breaks (if (and (fx>? width 0) (fx>? text 0)) (fxquotient (fx- text 1) width) 0))
         (out (make-bytevector (fx+ text (fx* breaks seplen)) 61)))
    (define (byte i) (bytevector-u8-ref src i))
    ;; the character of the low 6 bits of V
    (define (put! at v)
      (bytevector-u8-set! out at (char->integer (string-ref alphabet (fxlogand v 63)))))
    (let loop ((i 0) (at 0) (col 0))
      (cond
        ((fx=? i n) out)
        ((and (fx=? col width) (fx>? width 0))
         (do ((k 0 (fx+ k 1))) ((fx=? k seplen))
           (bytevector-u8-set! out (fx+ at k) (char->integer (string-ref sep k))))
         (loop i (fx+ at seplen) 0))
        ((fx>=? (fx- n i) 3)
         (let ((v (fxlogor (fxsll (byte i) 16) (fxsll (byte (fx+ i 1)) 8) (byte (fx+ i 2)))))
           (put! at (fxsra v 18))
           (put! (fx+ at 1) (fxsra v 12))
           (put! (fx+ at 2) (fxsra v 6))
           (put! (fx+ at 3) v)
           (loop (fx+ i 3) (fx+ at 4) (fx+ col 4))))
        ;; the tail; what follows its characters in OUT is = already
        ((fx=? tail 1)
         (put! at (fxsra (byte i) 2))
         (put! (fx+ at 1) (fxsll (byte i) 4))
         out)
        (else
         (let ((v (fxlogor (fxsll (byte i) 8) (byte (fx+ i 1)))))
           (put! at (fxsra v 10))
           (put! (fx+ at 1) (fxsra v 4))
           (put! (fx+ at 2) (fxsll v 2))
           out))))))
;; a character's 6 bits, -2 for =, -1 for anything else
(define (b64-decode-table alphabet)
  (let ((t (make-vector 256 -1)))
    (vector-set! t (char->integer #\=) -2)
    (do ((i 0 (fx+ i 1))) ((fx=? i 64) t)
      (vector-set! t (char->integer (string-ref alphabet i)) i))))
(define b64-decode-tbl (b64-decode-table b64-alphabet))
(define b64url-decode-tbl (b64-decode-table b64url-alphabet))
;; Base64.Decoder.decode: whole 4-character groups, then a tail of 2 or 3 that may
;; go unpadded. Padding that is there must complete its group and end the input. A
;; MIME decoder skips what is outside the alphabet, after the padding too.
(define (b64-fail msg) (throw-jvm 'IllegalArgumentException msg))
(define (b64-decode src alphabet mime?)
  (let* ((n (bytevector-length src))
         (table (if (eq? alphabet b64url-alphabet) b64url-decode-tbl b64-decode-tbl)))
    (define (val i) (vector-ref table (bytevector-u8-ref src i)))
    (when (and (fx=? n 1) (not mime?))
      (b64-fail "Input byte[] should at least have 2 bytes for base64 bytes"))
    ;; upper bound: 3 bytes for every 4 characters, begun or whole
    (let ((out (make-bytevector (fx* 3 (fxquotient (fx+ n 3) 4)))))
      (define (put! at v) (bytevector-u8-set! out at (fxlogand v 255)))
      ;; HAVE characters of the open group are in ACC; I is the next to read
      (define (finish i at acc have padded?)
        (let ((end (case have
                     ((0) (if padded? (b64-fail "Input byte array has wrong 4-byte ending unit") at))
                     ((1) (b64-fail "Last unit does not have enough valid bits"))
                     ((2) (put! at (fxsra acc 4)) (fx+ at 1))
                     (else (put! at (fxsra acc 10)) (put! (fx+ at 1) (fxsra acc 2)) (fx+ at 2)))))
          (let skip ((i i))
            (cond ((fx=? i n) (if (fx=? end (bytevector-length out)) out (let ((r (make-bytevector end))) (bytevector-copy! out 0 r 0 end) r)))
                  ((and mime? (fx<? (val i) 0)) (skip (fx+ i 1)))
                  (else (b64-fail (string-append "Input byte array has incorrect ending byte at "
                                                 (number->string (if mime? (fx+ i 1) i)))))))))
      (let loop ((i 0) (at 0) (acc 0) (have 0))
        (if (fx=? i n)
            (finish i at acc have #f)
            (let ((v (val i)))
              (cond
                ((fx>=? v 0)
                 (let ((acc (fxlogor (fxsll acc 6) v)))
                   (if (fx=? have 3)
                       (begin (put! at (fxsra acc 16)) (put! (fx+ at 1) (fxsra acc 8)) (put! (fx+ at 2) acc)
                              (loop (fx+ i 1) (fx+ at 3) 0 0))
                       (loop (fx+ i 1) at acc (fx+ have 1)))))
                ((fx=? v -2)
                 ;; "xx" wants a second = right after this one
                 (cond ((not (fx=? have 2)) (finish (fx+ i 1) at acc have #t))
                       ((and (fx<? (fx+ i 1) n) (fx=? (bytevector-u8-ref src (fx+ i 1)) 61))
                        (finish (fx+ i 2) at acc have #t))
                       (else (b64-fail "Input byte array has wrong 4-byte ending unit"))))
                (mime? (loop (fx+ i 1) at acc have))
                (else (b64-fail (string-append "Illegal base64 character "
                                               (string-downcase
                                                (number->string (let ((b (bytevector-u8-ref src i)))
                                                                  (if (fx>? b 127) (fx- b 256) b))
                                                                16))))))))))))
(define (b64-self-encode self src)
  (b64-encode src (b64-self-alphabet self) (b64-self-pad? self) (b64-self-width self) (b64-self-sep self)))
(define (b64-self-decode self src)
  (b64-decode src (b64-self-alphabet self) (b64-self-mime? self)))
;; encode(src, dst) and decode(src, dst): the result goes to the start of DST, and
;; the answer is its length.
(define (b64-into! bv dst too-small)
  (let ((n (bytevector-length bv)))
    (when (jolt-nil? dst) (throw-null-array "dst"))
    (unless (b64-byte-array? dst) (jolt-checkcast-fail dst "[B"))
    (when (fx<? (ja-len dst) n) (b64-fail too-small))
    (ja-bv->bytes! bv 0 dst 0 n)
    (->num n)))
(register-host-methods! "b64-encoder"
  (list (cons "encode"
              (case-lambda
                ((self x)
                 (cond ((or (b64-byte-array? x) (jolt-nil? x))
                        (na-bv->bytearray (b64-self-encode self (b64-bytes x "src"))))
                       ((bb? x) (let ((out (b64-self-encode self (bb-remaining-bytes x))))
                                  (bb-pos! x (bb-limit x))
                                  (bytes->byte-buffer out)))
                       (else (no-method-throw "encode" self 1))))
                ((self src dst)
                 (b64-into! (b64-self-encode self (b64-bytes src "src")) dst
                            "Output byte array is too small for encoding all input bytes"))))
        (cons "encodeToString"
              (lambda (self src)
                (let ((out (b64-self-encode self (b64-bytes src "src"))))
                  (decode-latin1-bv-slice out 0 (bytevector-length out)))))
        (cons "withoutPadding"
              (lambda (self) (make-jhost "b64-encoder"
                               (vector (b64-self-alphabet self) #f
                                       (b64-self-width self) (b64-self-sep self)))))
        (cons "wrap"
              (lambda (self dst)
                (when (jolt-nil? dst) (throw-jvm 'NullPointerException jolt-nil))
                (b64-wrap-out-stream self dst)))))
;; Base64.Encoder.wrap(OutputStream): encodes 3-byte triplets into DST as bytes
;; arrive, inserting MIME line separators when configured, and flushes any
;; remaining 1- or 2-byte tail on close() before closing DST.
(define (b64-wrap-out-stream self dst)
  (let ((alpha (b64-self-alphabet self))
        (pad? (b64-self-pad? self))
        (width (b64-self-width self))
        (sep (b64-self-sep self))
        (b0 0) (b1 0) (leftover 0) (linepos 0) (closed? #f))
    (define (emit-bv! bv len)
      (when (fx>? len 0)
        (let ((slice (if (fx=? len (bytevector-length bv))
                         bv
                         (let ((s (make-bytevector len))) (bytevector-copy! bv 0 s 0 len) s))))
          (record-method-dispatch dst "write"
            (list->cseq (list (na-bv->bytearray slice) (->num 0) (->num len)))))))
    (define (check-newline! out oi)
      (if (and (fx>? width 0) (fx>=? linepos width))
          (let ((slen (bytevector-length sep)))
            (bytevector-copy! sep 0 out oi slen)
            (set! linepos 0)
            (fx+ oi slen))
          oi))
    (define (alpha-byte idx) (char->integer (string-ref alpha idx)))
    (define (encode-chunk bv start count)
      (when closed? (throw-jvm 'IOException "Stream is closed"))
      (when (fx>? count 0)
        (let* ((sep-len (if (fx>? width 0) (bytevector-length sep) 0))
               (max-groups (fx+ 1 (fxquotient (fx+ count leftover) 3)))
               (out (make-bytevector (fx* max-groups (fx+ 4 sep-len))))
               (oi 0)
               (i start)
               (end (fx+ start count)))
          (let loop ()
            (when (fx<? i end)
              (let ((byte (bytevector-u8-ref bv i)))
                (set! i (fx+ i 1))
                (cond
                  ((fx=? leftover 0) (set! b0 byte) (set! leftover 1))
                  ((fx=? leftover 1) (set! b1 byte) (set! leftover 2))
                  (else
                   (set! oi (check-newline! out oi))
                   (let ((n (fxior (fxsll b0 16) (fxsll b1 8) byte)))
                     (bytevector-u8-set! out oi (alpha-byte (fxand (fxsrl n 18) 63)))
                     (bytevector-u8-set! out (fx+ oi 1) (alpha-byte (fxand (fxsrl n 12) 63)))
                     (bytevector-u8-set! out (fx+ oi 2) (alpha-byte (fxand (fxsrl n 6) 63)))
                     (bytevector-u8-set! out (fx+ oi 3) (alpha-byte (fxand n 63)))
                     (set! oi (fx+ oi 4))
                     (set! linepos (fx+ linepos 4))
                     (set! leftover 0)))))
              (loop)))
          (emit-bv! out oi)))
      count)
    (define (flush-tail!)
      (when (fx>? leftover 0)
        (let* ((sep-len (if (fx>? width 0) (bytevector-length sep) 0))
               (out (make-bytevector (fx+ 4 sep-len)))
               (oi (check-newline! out 0)))
          (if (fx=? leftover 1)
              (begin
                (bytevector-u8-set! out oi (alpha-byte (fxsrl b0 2)))
                (bytevector-u8-set! out (fx+ oi 1) (alpha-byte (fxsll (fxand b0 3) 4)))
                (set! oi (fx+ oi 2))
                (when pad?
                  (bytevector-u8-set! out oi 61)
                  (bytevector-u8-set! out (fx+ oi 1) 61)
                  (set! oi (fx+ oi 2))))
              (begin
                (bytevector-u8-set! out oi (alpha-byte (fxsrl b0 2)))
                (bytevector-u8-set! out (fx+ oi 1) (alpha-byte (fxior (fxsll (fxand b0 3) 4) (fxsrl b1 4))))
                (bytevector-u8-set! out (fx+ oi 2) (alpha-byte (fxsll (fxand b1 15) 2)))
                (set! oi (fx+ oi 3))
                (when pad?
                  (bytevector-u8-set! out oi 61)
                  (set! oi (fx+ oi 1)))))
          (set! leftover 0)
          (emit-bv! out oi))))
    (let ((port (parameterize ((custom-port-buffer-size 1))
                  (make-custom-binary-output-port
                    "b64-enc-out"
                    encode-chunk
                    #f #f
                    (lambda ()
                      (unless closed?
                        (set! closed? #t)
                        (body-then-close flush-tail!
                                         (lambda () (record-method-dispatch dst "close" jolt-nil)))))))))
      (make-jstream "out-stream"
                    (vector port #f #f #f #f dst #f #f #f "java.io.OutputStream")
                    (new-stream-lock)))))
;; .wrap(InputStream) is the JDK 21 DecInputStream, step for step: it reads the
;; source a byte at a time and decodes as it goes, so a source that stays open (a
;; pipe, a socket) gives the bytes decoded so far without waiting for its end. A
;; read decodes whole 4-character groups into the caller's range; a group that
;; does not fit keeps its last bytes (rpos) for the next read. Characters outside
;; the alphabet are skipped by a MIME decoder and an IOException naming the
;; character for the others. `=` ends the stream (nothing after it is read), and
;; so does the source's end, where a 2- or 3-character tail decodes and a lone
;; character is an error. Each read starts a fresh group, so after an error the
;; next read carries on from the source's next character.
(define (b64-wrap-in-stream self src)
  (let ((table (if (eq? (b64-self-alphabet self) b64url-alphabet) b64url-decode-tbl b64-decode-tbl))
        (mime? (b64-self-mime? self))
        (bits 0)      ; the group being decoded, 24 bits
        (wpos 0)      ; where the next character's 6 bits go: 24, 18, 12, 6, 0
        (rpos 0)      ; where the next byte to hand out sits: 24, 16, 8, 0
        (eof? #f) (closed? #f))
    (define (src-read) (jnum->exact (record-method-dispatch src "read" jolt-nil)))
    (define (fail msg) (throw-jvm 'IOException msg))
    (define (put! bv i x) (bytevector-u8-set! bv i (fxand x 255)))
    (define (check) (when closed? (fail "Stream is closed")))
    ;; the group's bytes still owed, once the stream has ended
    (define (leftovers bv off pos limit)
      (set! eof? #t)
      (let loop ((pos pos))
        (if (and (fx>=? (fx- rpos 8) wpos) (fx<? pos limit))
            (begin (set! rpos (fx- rpos 8))
                   (put! bv pos (fxsra bits rpos))
                   (loop (fx+ pos 1)))
            (if (or (fx>? pos off) (fx>=? (fx- rpos 8) wpos)) (fx- pos off) -1))))
    (define (at-eof bv off pos limit)
      (when (fx=? wpos 18) (fail "Base64 stream has one un-decoded dangling byte."))
      (set! rpos 24)
      (leftovers bv off pos limit))
    ;; `=` after 2 characters needs a second one; anywhere but after 2 or 3 it is wrong
    (define (padding bv off pos limit)
      (when (or (fx>=? wpos 18) (and (fx=? wpos 12) (not (eqv? (src-read) 61))))
        (fail (string-append "Illegal base64 ending sequence:" (number->string wpos))))
      (set! rpos 24)
      (leftovers bv off pos limit))
    (define (decode bv off pos limit)
      (set! bits 0)
      (set! wpos 24)
      (let loop ((pos pos))
        (let ((i (src-read)))
          (if (< i 0)
              (at-eof bv off pos limit)
              (let ((v (if (< i 256) (vector-ref table i) -1)))
                (cond
                  ((fx=? v -1)
                   (if mime?
                       (loop pos)
                       (fail (string-append "Illegal base64 character 0x"
                                            (string-downcase (number->string i 16))))))
                  ((fx=? v -2) (padding bv off pos limit))
                  (else
                   (set! wpos (fx- wpos 6))
                   (set! bits (fxior bits (fxsll v wpos)))
                   (cond
                     ((fx>? wpos 0) (loop pos))
                     ((fx>=? (fx- limit pos) 3)
                      (put! bv pos (fxsra bits 16))
                      (put! bv (fx+ pos 1) (fxsra bits 8))
                      (put! bv (fx+ pos 2) bits)
                      (set! bits 0)
                      (set! wpos 24)
                      (if (fx=? (fx+ pos 3) limit) (fx- limit off) (loop (fx+ pos 3))))
                     (else
                      (put! bv pos (fxsra bits 16))
                      (if (fx=? (fx+ pos 1) limit)
                          (set! rpos 16)
                          (begin (put! bv (fx+ pos 1) (fxsra bits 8))
                                 (set! rpos 8)))
                      (fx- limit off))))))))))
    ;; read(byte[], off, len) on a bytevector range
    (define (fill bv off len)
      (check)
      (let ((limit (fx+ off len)))
        (cond
          ((fx=? len 0) 0)
          (eof? (leftovers bv off off limit))
          (else
           (let* ((pos (if (fx=? rpos 16)
                           (begin (put! bv off (fxsra bits 8)) (set! rpos 8) (fx+ off 1))
                           off))
                  (pos (if (and (fx=? rpos 8) (fx<? pos limit))
                           (begin (put! bv pos bits) (set! rpos 0) (fx+ pos 1))
                           pos)))
             (if (fx=? pos limit) len (decode bv off pos limit)))))))
    (make-ops-in-stream
     src fill 3
     (lambda () (check) (jnum->exact (record-method-dispatch src "available" jolt-nil)))
     (lambda () (unless closed? (set! closed? #t) (record-method-dispatch src "close" jolt-nil)))
     check
     "java.io.InputStream")))
(register-host-methods! "b64-decoder"
  (list (cons "decode"
              (case-lambda
                ((self x)
                 (cond ((string? x) (na-bv->bytearray (b64-self-decode self (charset-encode-bv x "ISO-8859-1"))))
                       ((or (b64-byte-array? x) (jolt-nil? x))
                        (na-bv->bytearray (b64-self-decode self (b64-bytes x "src"))))
                       ;; a buffer that does not decode keeps its position
                       ((bb? x) (let ((out (b64-self-decode self (bb-remaining-bytes x))))
                                  (bb-pos! x (bb-limit x))
                                  (bytes->byte-buffer out)))
                       (else (no-method-throw "decode" self 1))))
                ((self src dst)
                 (b64-into! (b64-self-decode self (b64-bytes src "src")) dst
                            "Output byte array is too small for decoding all input bytes"))))
        (cons "wrap" b64-wrap-in-stream)))
;; getMimeEncoder(lineLength, lineSeparator): the JDK rounds the length DOWN to a
;; multiple of 4 (so a line never splits a 4-character group), treats a
;; non-positive length as "no line separator at all", and refuses a separator
;; containing a character of the base64 alphabet — which would make the output
;; undecodable by its own decoder.
(define b64-mime-width 76)
(define b64-mime-sep "\r\n")
(define (b64-mime-encoder width sep)
  (when (jolt-nil? sep) (throw-jvm 'NullPointerException jolt-nil))
  (let* ((w (* 4 (quotient (max 0 width) 4)))
         (bytes (b64-bytes sep "lineSeparator"))
         ;; one character a byte
         (sep (decode-latin1-bv-slice bytes 0 (bytevector-length bytes))))
    (let loop ((i 0))
      (cond ((= i (string-length sep))
             (make-jhost "b64-encoder" (vector b64-alphabet #t w sep)))
            ((or (char=? (string-ref sep i) #\=) (memv (string-ref sep i) (string->list b64-alphabet)))
             (throw-jvm 'IllegalArgumentException
                        (string-append "Illegal base64 line separator character 0x"
                                       (string-downcase (number->string (char->integer (string-ref sep i)) 16)))))
            (else (loop (+ i 1)))))))
(register-class-statics! "Base64"
  (list (cons "getEncoder" (lambda () (make-jhost "b64-encoder" (vector b64-alphabet #t 0 ""))))
        (cons "getDecoder" (lambda () (make-jhost "b64-decoder" (vector b64-alphabet #t #f))))
        (cons "getUrlEncoder" (lambda () (make-jhost "b64-encoder" (vector b64url-alphabet #t 0 ""))))
        (cons "getUrlDecoder" (lambda () (make-jhost "b64-decoder" (vector b64url-alphabet #t #f))))
        (cons "getMimeEncoder"
              (lambda args
                (if (null? args)
                    (make-jhost "b64-encoder" (vector b64-alphabet #t b64-mime-width b64-mime-sep))
                    (b64-mime-encoder (jnum->exact (car args)) (cadr args)))))
        (cons "getMimeDecoder" (lambda () (make-jhost "b64-decoder" (vector b64-alphabet #t #t))))))

;; ---- java.util.regex.Pattern ------------------------------------------------
;; Pattern/compile returns a jolt-regex value (regex-t), so str/replace, re-find,
;; .split etc. accept it transparently.
;; Pattern.quote: \Q…\E around s. A \E inside s would end the quote early, so it is
;; spelled \E (end) \\E (a literal backslash-E) \Q (resume).
(define (pattern-quote s)
  (let loop ((i 0) (start 0) (parts (list "\\Q")))
    (cond ((>= (+ i 1) (string-length s))
           (apply string-append
                  (reverse (cons "\\E" (cons (substring s start (string-length s)) parts)))))
          ((and (char=? (string-ref s i) #\\) (char=? (string-ref s (+ i 1)) #\E))
           (loop (+ i 2) (+ i 2) (cons "\\E\\\\E\\Q" (cons (substring s start i) parts))))
          (else (loop (+ i 1) start parts)))))
;; The flag constants, as the JVM ints (java.util.regex.Pattern). They are exact
;; integers: a library builds a flags word with bit-or, which a flonum refused.
(define pattern-flag-bits
  '(("UNIX_LINES" . 1) ("CASE_INSENSITIVE" . 2) ("COMMENTS" . 4) ("MULTILINE" . 8)
    ("LITERAL" . 16) ("DOTALL" . 32) ("UNICODE_CASE" . 64) ("CANON_EQ" . 128)
    ("UNICODE_CHARACTER_CLASS" . 256)))
;; A regex-t carries its source and nothing else (the layout travels raw in
;; images, so it is frozen), so a flags word compiles as the equivalent inline
;; (?…) group, which the translator reads and .flags reads back. LITERAL has no
;; inline spelling: the source is quoted instead, as Pattern.quote does. CANON_EQ
;; has no effect here.
(define pattern-flag-letters
  '((1 . #\d) (2 . #\i) (4 . #\x) (8 . #\m) (32 . #\s) (64 . #\u) (256 . #\U)))
(define (pattern-check-flags flags)
  (unless (<= 0 flags 511)
    (throw-jvm 'IllegalArgumentException
               (string-append "Unknown flag 0x"
                              (string-downcase (number->string (bitwise-and flags #xffffffff) 16)))))
  flags)
(define (pattern-flags-source s flags)
  (let* ((flags (pattern-check-flags (jnum->exact flags)))
         (on? (lambda (bit) (= (bitwise-and flags bit) bit)))
         (letters (apply string-append
                         (map (lambda (e) (if (on? (car e)) (string (cdr e)) ""))
                              pattern-flag-letters)))
         (body (if (on? 16) (pattern-quote s) s)))
    (if (string=? letters "")
        body
        (string-append "(?" letters ")" body))))
;; A String parameter of the Pattern and Matcher statics; METHOD on VAR is what a
;; null fails at.
(define (regex-string-arg s method var)
  (if (string? s) s (jolt-cast-throw s "java.lang.String" (jolt-null-invoke method var))))
(define pattern-compile
  (case-lambda
    ((s) (jolt-regex (regex-string-arg s "String.isEmpty()" "this.pattern")))
    ((s flags) (jolt-regex (pattern-flags-source (regex-string-arg s "String.isEmpty()" "this.pattern")
                                                 flags)))))
;; Matcher.quoteReplacement: s with a backslash before each \ and $
(define (matcher-quote-replacement s)
  (if (or (string-has-char? s #\\) (string-has-char? s #\$))
      (let ((out (open-output-string)))
        (string-for-each (lambda (c)
                           (when (memv c '(#\\ #\$)) (write-char #\\ out))
                           (write-char c out))
                         s)
        (get-output-string out))
      s))
(register-class-statics! "java.util.regex.Pattern"
  (append
    (list (cons "compile" pattern-compile)
          (cons "quote" (lambda (s) (pattern-quote (regex-string-arg s "String.indexOf(String)" "s"))))
          (cons "matches" (lambda (re s) (jolt-matcher-matches (jolt-re-matcher (pattern-compile re) s)))))
    pattern-flag-bits))
(register-class-statics! "java.util.regex.Matcher"
  (list (cons "quoteReplacement"
              (lambda (s) (matcher-quote-replacement (regex-string-arg s "String.indexOf(int)" "s"))))))
;; record-method-dispatch already routes string? -> jolt-string-method. Add a
;; regex-t arm (Pattern .split / .matcher-less surface used by corpus) by wrapping
;; once more — a regex-t isn't a jhost.
(register-method-arm! arm-priority-regex
  (lambda (obj method-name rest-args)
   ;; receiver first, then the cheap conversion — see dot-forms.ss's arm
   (if (not (or (regex-t? obj) (jolt-matcher? obj)))
    'pass
    (let ((rest (method-rest-args->list rest-args)))
      (cond
        ((regex-t? obj)
         (cond ((string=? method-name "split")
                ;; .split returns a String[] — a real array, the same shape
                ;; String.split answers with. The optional second argument is the
                ;; JVM's limit; it used to be dropped, so
                ;; (.split COLON "user:pass:word" 2) split three ways.
                (jvm-split-array (regex-t-irx obj) (rx-charseq->string (car rest)) (split-limit-arg rest 1)))
               ((string=? method-name "splitWithDelimiters")
                (unless (fx=? (length rest) 2) (dispatch-miss obj method-name rest))
                (jvm-split-with-delimiters-array (regex-t-irx obj) (rx-charseq->string (car rest)) (split-limit-arg rest 1)))
               ((string=? method-name "pattern") (regex-t-source obj))
               ((or (string=? method-name "toString")) (regex-t-source obj))
               ;; (.matcher pattern s) -> a Matcher (matcher-t) for stepping matches.
               ((string=? method-name "matcher") (jolt-re-matcher obj (car rest)))
               ;; callers use it to decide whether a pattern is one they can handle
               ;; (test.chuck's string-from-regex)
               ((string=? method-name "flags") (rx-flags obj))
               (else (dispatch-miss obj method-name rest))))
        ;; java.util.regex.Matcher: .matches (anchored whole-region), .find
        ;; (next match, or the next at-or-after an index), .group [n],
        ;; .groupCount, and the region controls .region / .regionStart /
        ;; .regionEnd / .reset.
        ((jolt-matcher? obj)
         (cond ((let ((m (assoc method-name matcher-method-arities)))
                  (and m (not (memv (length rest) (cdr m)))))
                ;; (.matches m 1) answered true: the arms never read what they
                ;; were not given. The JVM has no such overload.
                (dispatch-miss obj method-name rest))
               ((string=? method-name "matches") (jolt-matcher-matches obj))
               ((string=? method-name "lookingAt") (jolt-matcher-looking-at obj))
               ;; .find() resumes at the scan cursor; .find(from) resets and
               ;; scans from `from`.
               ((string=? method-name "find")
                (if (pair? rest)
                    (jolt-matcher-find-from obj (jnum->exact (car rest)))
                    (jolt-matcher-find obj)))
               ((string=? method-name "group") (apply jolt-matcher-group obj rest))
               ((string=? method-name "groupCount") (jolt-matcher-group-count obj))
               ;; a String, or a Function of the match
               ((and (member method-name '("replaceAll" "replaceFirst"))
                     (matcher-replacement-arg? (car rest)))
                (jolt-matcher-replace obj (car rest) (string=? method-name "replaceAll")))
               ((string=? method-name "region")
                (jolt-matcher-region obj (jnum->exact (car rest)) (jnum->exact (cadr rest))))
               ((string=? method-name "regionStart") (matcher-t-rstart obj))
               ((string=? method-name "regionEnd") (matcher-t-rend obj))
               ;; .reset(cs) — a new input on the same pattern — is not modelled;
               ;; only the no-argument reset, which is the one region and
               ;; find(int) are defined in terms of.
               ((and (string=? method-name "reset") (null? rest)) (matcher-reset! obj))
               ;; start/end of the last successful find (whole match, or group n)
               ((string=? method-name "start")
                (jolt-matcher-bound obj (if (pair? rest) (car rest) 0) #f))
               ((string=? method-name "end")
                (jolt-matcher-bound obj (if (pair? rest) (car rest) 0) #t))
               (else (dispatch-miss obj method-name rest))))
        (else 'pass))))))

(define (matcher-replacement-arg? r)
  (or (string? r) (jolt-nil? r) (rd-ifn? r) (rd-instance-of? "java.util.function.Function" r)))
;; Matcher's overloads by argument count; a name not here is unchecked.
(define matcher-method-arities
  '(("matches" 0) ("lookingAt" 0) ("find" 0 1) ("group" 0 1) ("groupCount" 0)
    ("replaceAll" 1) ("replaceFirst" 1) ("region" 2) ("regionStart" 0) ("regionEnd" 0)
    ("start" 0 1) ("end" 0 1)))

;; ---- def-var! the registry entry points so emit can also reach them ---------
(def-var! "clojure.core" "host-static-ref" host-static-ref)
(def-var! "clojure.core" "host-static-call" (lambda (c m . a) (apply host-static-call c m a)))
(def-var! "clojure.core" "host-new" (lambda (c . a) (apply host-new c a)))

;; Clojure-visible class-registration hooks. A host shim (e.g. reitit.trie-jolt,
;; which mirrors the reitit.Trie Java class) registers a constructor proc or a
;; map of static members against a class token so (Class. args) / (Class/member
;; args) resolve to it. The statics argument is a jolt map {member-name -> val}.
(define (jmap->static-alist m)
  (let loop ((s (jolt-seq m)) (acc '()))
    (if (jolt-nil? s) acc
        (let ((e (jolt-first s)))
          (loop (jolt-seq (jolt-rest s)) (cons (cons (jolt-nth e 0) (jolt-nth e 1)) acc))))))
(def-var! "clojure.core" "__register-class-ctor!"
  (lambda (name proc) (register-class-ctor-user! name proc) jolt-nil))
(def-var! "clojure.core" "__register-class-statics!"
  (lambda (name members) (register-class-statics-user! name (jmap->static-alist members)) jolt-nil))

;; ---- tagged-table method dispatch + pluggable instance? --------------------
;; A jolt library can build stateful host objects with (jolt.host/tagged-table
;; tag) and dispatch (.method obj ...) to handlers registered here, keyed by the
;; table's "jolt/type" tag — the htable analogue of the jhost method registry
;; above. jolt-lang/http-client uses this to emulate java.net URL /
;; HttpURLConnection / java.io byte streams so clj-http-lite runs unchanged.
(define tagged-methods-tbl (make-hashtable string-hash string=?))   ; tag-key -> (method-ht)
(define (tag->method-key tag)
  (if (keyword-t? tag)
      (let ((ns (keyword-t-ns tag)))
        (if (and ns (not (jolt-nil? ns))) (string-append ns "/" (keyword-t-name tag)) (keyword-t-name tag)))
      (jolt-str-piece tag)))
;; hsc-mu (java/class-model.ss) covers this registry too: it is reachable from
;; Clojure as clojure.core/__register-class-methods!, so from a namespace load,
;; which is now parallel. Single-key reads stay unlocked — strong hashtables,
;; per var-table.

;; The probe and the create are ONE step. Split, two threads registering methods
;; for one tag each built their own inner table and published it over the other's,
;; so every method in the loser's batch vanished — the same shape as the protocol
;; registry's type-registry. The member writes go under the same lock, since they
;; mutate the table this just published.
(define (register-tagged-methods! tag members)
  (jolt-with-mutex hsc-mu
    (let* ((key (tag->method-key tag))
           (h (or (hashtable-ref tagged-methods-tbl key #f)
                  (let ((nh (make-hashtable string-hash string=?)))
                    (hashtable-set! tagged-methods-tbl key nh) nh))))
      (for-each (lambda (p) (hashtable-set! h (car p) (cdr p))) members))))

;; The method a tagged table would dispatch, or #f. The dispatch arm above is the
;; caller; this is for runtime code that must ASK whether a library object
;; answers a method before deciding how to resolve (java/io.ss's io/resource
;; 2-arity: a loader object with getResource resolves in its own context).
(define (tagged-method-lookup obj name)
  (let* ((tag (and (htable? obj) (htable-str-ref obj "jolt/type" #f)))
         (mh (and tag (hashtable-ref tagged-methods-tbl (tag->method-key tag) #f))))
    (and mh (hashtable-ref mh name #f))))

;; htable arm: dispatch (.method obj a*) through the table's tag method registry;
;; an unregistered method falls through (sorted colls are htables too).
(register-method-arm! arm-priority-htable
  (lambda (obj method-name rest-args)
    (let ((tag (and (htable? obj) (htable-str-ref obj "jolt/type" #f))))
      (let* ((mh (and tag (hashtable-ref tagged-methods-tbl (tag->method-key tag) #f)))
             (f  (and mh (hashtable-ref mh method-name #f))))
        (cond
          (f (apply f obj (if (jolt-nil? rest-args) '() (seq->list rest-args))))
          ;; a stream marked as answering the java.io contract inherits the
          ;; methods InputStream / OutputStream write over read / write, as a
          ;; proxy of either does (io-streams.ss stream-contract-method)
          ((and tag (stream-contract-method obj method-name))
           => (lambda (g) (apply g obj (if (jolt-nil? rest-args) '() (seq->list rest-args)))))
          (else 'pass))))))

(def-var! "clojure.core" "__register-class-methods!"
  (lambda (tag members) (register-tagged-methods! tag (jmap->static-alist members)) jolt-nil))

;; java.lang.ThreadLocal / java.lang.InheritableThreadLocal.
;;
;; Both keep their values with the running thread or fiber (fibers.ss jolt-thread-locals).
;; They differ in one thing, what a thread made by another starts with: nothing, so it runs
;; its own initialValue, or a copy of its creator's values (childValue(parentValue), which
;; answers the parent's). Hence two tables: the inheritable one is copied for a new thread.
;;
;; A table holds its entries for the life of the thread, where the JVM's ThreadLocalMap
;; holds weak keys and drops an unreachable ThreadLocal early. The usual shape (a top-level
;; defonce) is live for the process either way, and .remove, the JVM's own answer for
;; releasing a value, deletes the entry here too. A weak table would cost every collection
;; a scan of entries whose keys are long-lived by construction (the per-thread-cache
;; reasoning in hasheq.ss).
(define tl-unset (list 'tl-unset))
;; The running thread's (KEY . value), which is its table's own entry, so that setting the
;; cdr sets the value. The value is tl-unset until there is one.
(define (tl-entry inheritable? key)
  (let* ((p (or (jolt-thread-locals)
                (let ((p (vector #f #f '(#f . #f)))) (jolt-thread-locals-set! p) p)))
         (i (if inheritable? 1 0))
         (t (or (vector-ref p i) (let ((t (make-eq-hashtable))) (vector-set! p i t) t)))
         (e (hashtable-cell t key tl-unset)))
    (vector-set! p 2 e)
    e))

;; state: #(inheritable? init) — init is the initialValue source: a thunk (the proxy
;; lowering), a java.util.function.Supplier (withInitial), or nil (the bare constructor,
;; whose initialValue returns null).
(define (tl-initial self)
  (let ((f (vector-ref (jhost-state self) 1)))
    (cond ((jolt-nil? f) jolt-nil)
          ;; a reified Supplier, the argument withInitial takes on the JVM. A
          ;; plain fn is accepted too: jolt has no functional-interface coercion,
          ;; so requiring the reify would only make the shim harder to call than
          ;; the class it models.
          ((iface-method f "get" 1) (record-method-dispatch f "get" jolt-nil))
          (else (jolt-invoke f)))))
(define (tl-entry-of self)
  (let* ((p (jolt-thread-locals)) (e (and p (vector-ref p 2))))
    (if (and e (eq? (car e) self)) e (tl-entry (vector-ref (jhost-state self) 0) self))))
(define (tl-clear! self)
  (let* ((p (jolt-thread-locals))
         (t (and p (vector-ref p (if (vector-ref (jhost-state self) 0) 1 0)))))
    (when t
      (hashtable-delete! t self)
      (vector-set! p 2 '(#f . #f)))))

;; init: a thunk / Supplier / nil. inheritable?: build the InheritableThreadLocal.
(define jolt-make-thread-local
  (case-lambda
    ;; the one-argument shape the pre-jolt-uecg seed's proxy lowering calls, kept
    ;; so a bootstrap pass driven by an older seed still mints (it means the plain
    ;; class, which is what that lowering produced for `proxy [ThreadLocal]`).
    ((init) (jolt-make-thread-local init jolt-nil))
    ((init inheritable?)
     (if (jolt-truthy? inheritable?)
         (make-jhost "inheritable-threadlocal" (vector #t init))
         (make-jhost "threadlocal" (vector #f init))))))

;; .get computes initialValue on the first read and REMEMBERS it, so a fn with a
;; side effect (test.check's split, a spawned process) runs once per thread and
;; not once per read.
(register-host-methods! "threadlocal"
  (list (cons "get" (lambda (self)
                      (let ((v (cdr (tl-entry-of self))))
                        (if (eq? v tl-unset)
                            (let ((nv (tl-initial self))) (set-cdr! (tl-entry-of self) nv) nv)
                            v))))
        (cons "set" (lambda (self v) (set-cdr! (tl-entry-of self) v) jolt-nil))
        (cons "remove" (lambda (self) (tl-clear! self) jolt-nil))))
;; ALIAS, not a second registration: the two tags differ only in the class they
;; report and in the table the state vector selects, so they must never grow
;; separate method tables that can drift.
(alias-host-methods! "inheritable-threadlocal" "threadlocal")

(for-each (lambda (nm) (register-class-ctor! nm (lambda args (jolt-make-thread-local jolt-nil jolt-nil))))
          '("ThreadLocal" "java.lang.ThreadLocal"))
(for-each (lambda (nm) (register-class-ctor! nm (lambda args (jolt-make-thread-local jolt-nil #t))))
          '("InheritableThreadLocal" "java.lang.InheritableThreadLocal"))
(register-class-statics! "java.lang.ThreadLocal"
  (list (cons "withInitial" (lambda (supplier) (jolt-make-thread-local supplier jolt-nil)))))
(def-var! "jolt.host" "make-thread-local" jolt-make-thread-local)

;; Pluggable instance? — a library registers (fn [class-name-string val] -> true
;; | false | nil); nil means "not my class, fall through". First non-nil wins.
;; user-instance-checks lives in records-interop.ss.
(register-instance-check-user-arm!
  ;; the type arg can be any value (an unbound class var's marker reaches here
  ;; from pprint's write hook when the type failed to load): only a class NAME
  ;; is the library seam's business, and only a value a library can model
  ;; (records-interop.ss library-instance-exempt?)
  (lambda (type-sym val)
    (if (or (not (symbol-t? type-sym)) (library-instance-exempt? val))
        'pass
        (let ((tname (symbol-t-name type-sym)))
          (let loop ((fs user-instance-checks))
            (if (null? fs)
                'pass
                (let ((r (seam-invoke2 (car fs) tname val)))
                  (if (jolt-nil? r) (loop (cdr fs)) (if (jolt-truthy? r) #t #f)))))))))
;; the bump retires every instance? answer cached while no library arm existed
;; (records-interop.ss jolt-instance-site) — the arm may claim any of them now
(def-var! "clojure.core" "__register-instance-check!"
  (lambda (f)
    (set! user-instance-checks (append user-instance-checks (list f)))
    (set! instance-arms-epoch (fx+ instance-arms-epoch 1))
    jolt-nil))

;; ---- value-semantics seams -------------------------------------------------
;; A seam fn is jolt code the HOST calls, from inside =/hash/str/compare/class of
;; any value -- the compiler and the runtime included, between any two user
;; calls. Its tail calls store their site pair (rt.ss jolt-site!) and nothing
;; clears it on return, so the pair outlived the call: every later throw from
;; host code reported the predicate as its innermost frame (jolt-lang/time's
;; jolt.time.impl/jt? showed up in every nREPL error once it loaded). The host
;; called it, so no live jolt frame can be its caller; put the slot back when it
;; returns. A throw out of the seam fn leaves its own pair, which is genuine.
(define (seam-invoke1 f x)
  (let* ((s (virtual-register jolt-vreg-site)) (r (jolt-invoke f x)))
    (set-virtual-register! jolt-vreg-site s)
    r))
(define (seam-invoke2 f a b)
  (let* ((s (virtual-register jolt-vreg-site)) (r (jolt-invoke f a b)))
    (set-virtual-register! jolt-vreg-site s)
    r))
;; A library that models its own host values (java.time via jolt-lang/time) needs
;; those values to compare, hash, print, and order like the real thing. These
;; expose the internal arm registries to Clojure: pred/handler are Clojure fns,
;; and results are coerced to the Scheme forms each arm expects (a boolean for
;; eq, an integer for hash/compare, a string for str/pr). pred should be cheap
;; and return false for values it doesn't own — it runs on the slow path of every
;; =/hash/compare/print.
(def-var! "clojure.core" "__register-eq!"
  (lambda (pred handler)
    (register-eq-arm! (lambda (a b) (jolt-truthy? (seam-invoke2 pred a b)))
                      (lambda (a b) (jolt-truthy? (seam-invoke2 handler a b))))
    jolt-nil))
(def-var! "clojure.core" "__register-hash!"
  (lambda (pred handler)
    (register-hash-arm! (lambda (x) (jolt-truthy? (seam-invoke1 pred x)))
                        (lambda (x) (seam-invoke1 handler x)))
    jolt-nil))
(def-var! "clojure.core" "__register-str!"
  (lambda (pred render)
    (let ((p (lambda (x) (jolt-truthy? (seam-invoke1 pred x)))))
      ;; asked live in every narrowed print walk (print-arms-for, host-static.ss)
      (print-arm-live! p)
      (register-str-render! p (lambda (x) (seam-invoke1 render x))))
    jolt-nil))
(def-var! "clojure.core" "__register-pr!"
  (lambda (pred render)
    (let ((p (lambda (x) (jolt-truthy? (seam-invoke1 pred x)))))
      (print-arm-live! p)
      (register-pr-arm! p (lambda (x) (seam-invoke1 render x))))
    jolt-nil))
(def-var! "clojure.core" "__register-compare!"
  (lambda (pred handler)
    (register-compare-arm! (lambda (a b) (jolt-truthy? (seam-invoke2 pred a b)))
                           (lambda (a b) (seam-invoke2 handler a b)))
    jolt-nil))

;; __register-class! makes a library's own host values answer (class x)/(type x)
;; AND dispatch protocols extended to their class. class-fn returns the class name;
;; tags-fn returns the list of class/interface names the value satisfies (its own
;; plus supertypes), which value-host-tags (records.ss) feeds to protocol dispatch.
;; Without this, (class x) is :object and (extend-protocol P TheClass …) never fires.
(define jt-user-value-tags-arms '())
(let ((prev value-host-tags))
  (set! value-host-tags
    (lambda (obj)
      (let loop ((as jt-user-value-tags-arms))
        (cond ((null? as) (prev obj))
              (((caar as) obj) ((cdar as) obj))
              (else (loop (cdr as))))))))
(def-var! "clojure.core" "__register-class!"
  (lambda (pred class-fn tags-fn)
    (let ((p (lambda (x) (jolt-truthy? (seam-invoke1 pred x)))))
      (register-class-arm-checked! p (lambda (x) (seam-invoke1 class-fn x)))
      (set! jt-user-value-tags-arms
            (append jt-user-value-tags-arms
                    (list (cons p (lambda (x) (lib-class-tags (seam-invoke1 class-fn x) (seam-invoke1 tags-fn x))))))))
    jolt-nil))

;; Does a value tagged TAGS, which has no tag TNAME, answer instance? for it by its
;; simple name IFACE? A qualified TNAME takes a simple tag only when no qualified
;; tag in the list has that segment. jch-tags spells every class both ways, so
;; demo.Process is not java.lang.Process (whose list holds "Process" only as
;; java.lang.Process's short form), as jch-isa? has it. A library's simple-only
;; tags (__register-class!) still match either spelling.
(define (hsc-simple-name-in-tags? tname iface tags)
  (and (member iface tags)
       (or (string=? tname iface)
           (not (exists (lambda (t) (and (not (string=? t iface))
                                         (string=? (hsc-last-segment t) iface)))
                        tags)))))

(register-instance-check-arm!
  (lambda (type-sym val)
    ;; the value's own class-graph tags (value-host-tags) are authoritative — the
    ;; SAME source protocol dispatch reads, so instance? and extend-protocol can't
    ;; disagree about the interfaces a builtin implements.
    (let ((tname (symbol-t-name type-sym)) (tags (value-host-tags val)))
      (if (member tname tags)
          #t
      (let* ((iface (jch-simple-name-for tname))
             (hit (cond
                   ((hsc-simple-name-in-tags? tname iface tags) #t)
                   ((or (string=? iface "IMapEntry") (string=? iface "MapEntry")) (jolt-map-entry? val))
                   ;; IRecord applies only to defrecord, not bare deftype (JVM contract).
                   ((string=? iface "IRecord") (jrec-record? val))
                   ;; reader jhosts — data.json re-wraps a reader in a new
                   ;; PushbackReader unless (instance? PushbackReader r), so this
                   ;; must hold for repeated reads from one reader to work.
                   ((string=? iface "PushbackReader")
                    (and (jhost? val) (pushback-reader-tag? (jhost-tag val))))
                   ((string=? iface "StringReader")
                    (and (jhost? val) (string=? (jhost-tag val) "string-reader")
                         (not (string-reader-buffered? val))))
                   ((string=? iface "Reader") (reader-jhost? val))
                   ;; ...but a PushbackReader is NOT a BufferedReader: on the JVM
                   ;; it extends FilterReader, and library code branches on the
                   ;; difference — tools.reader's read-line routes a BufferedReader
                   ;; through *in* and reads anything else char by char. What
                   ;; io/reader hands back is an in-memory StringReader here and a
                   ;; BufferedReader on the JVM, so the string-reader tag keeps
                   ;; answering true; a bare (java.io.StringReader. s) shares that
                   ;; tag and answers with it (known-divergences, :host-model).
                   ;; what io/reader made is one (a string-reader it marked, a
                   ;; char-reader classed BufferedReader); a StringReader, a
                   ;; FileReader or an InputStreamReader is not
                   ((string=? iface "BufferedReader")
                    (cond ((and (char-reader? val) (stream-class val))
                           => (lambda (c) (jch-isa? c "java.io.BufferedReader")))
                          ((not (reader-jhost? val)) #f)
                          ((pushback-reader-tag? (jhost-tag val)) #f)
                          ((member (jhost-tag val) '("piped-reader" "char-array-reader")) #f)
                          ((string=? (jhost-tag val) "string-reader") (string-reader-buffered? val))
                          (else #t)))
                   (else 'none))))
        (if (eq? hit 'none) 'pass (if hit #t #f)))))))

;; The Class methods that answer with an ARRAY — reflection over the constructor
;; table, and the annotation surface (jolt models no annotations, so every class
;; reports none, which is the JVM's own answer for an unannotated class). The rest
;; of java.lang.Class is java/class-model.ss, shared with the Gambit target, which
;; has no arrays; these join the same "class" table.
(register-host-methods! "class"
  (list (cons "getConstructors" (lambda (self) (class-constructors self)))
        (cons "getDeclaredConstructors" (lambda (self) (class-constructors self)))
        (cons "getAnnotations" (lambda (self) (make-jolt-array (vector) "java.lang.annotation.Annotation")))
        (cons "getDeclaredAnnotations" (lambda (self) (make-jolt-array (vector) "java.lang.annotation.Annotation")))))

;; ---- java.lang.reflect.Modifier ---------------------------------------------
;; The bit constants and their predicates, the JVM's values, over whatever int a
;; caller has — Class.getModifiers here, and a member's modifiers read the same.
(define (mod-bit? m bit) (if (fx=? 0 (fxand (jnum->exact m) bit)) #f #t))
;; Modifier.toString's rendering, as a procedure rather than only as a registered
;; static: the reflective member objects (java/natives-array.ss) spell their own
;; toString the way the JVM does — "public static final java.lang.Object Foo.BAR" —
;; and must name the modifiers with the very words Modifier/toString would.
(define (jmod-string m)
  (let loop ((ps (list (cons 1 "public") (cons 4 "protected") (cons 2 "private")
                       (cons 1024 "abstract") (cons 8 "static") (cons 16 "final")
                       (cons 32 "synchronized") (cons 256 "native") (cons 2048 "strictfp")
                       (cons 128 "transient") (cons 64 "volatile") (cons 512 "interface")))
             (acc '()))
    (if (null? ps)
        (let ((names (reverse acc)))
          (if (null? names) ""
              (fold-left (lambda (a b) (string-append a " " b)) (car names) (cdr names))))
        (loop (cdr ps) (if (mod-bit? m (caar ps)) (cons (cdar ps) acc) acc)))))
(register-class-statics! "java.lang.reflect.Modifier"
  (list (cons "PUBLIC" (->num 1)) (cons "PRIVATE" (->num 2)) (cons "PROTECTED" (->num 4))
        (cons "STATIC" (->num 8)) (cons "FINAL" (->num 16)) (cons "SYNCHRONIZED" (->num 32))
        (cons "VOLATILE" (->num 64)) (cons "TRANSIENT" (->num 128)) (cons "NATIVE" (->num 256))
        (cons "INTERFACE" (->num 512)) (cons "ABSTRACT" (->num 1024)) (cons "STRICT" (->num 2048))
        (cons "isPublic" (lambda (m) (mod-bit? m 1)))
        (cons "isPrivate" (lambda (m) (mod-bit? m 2)))
        (cons "isProtected" (lambda (m) (mod-bit? m 4)))
        (cons "isStatic" (lambda (m) (mod-bit? m 8)))
        (cons "isFinal" (lambda (m) (mod-bit? m 16)))
        (cons "isSynchronized" (lambda (m) (mod-bit? m 32)))
        (cons "isVolatile" (lambda (m) (mod-bit? m 64)))
        (cons "isTransient" (lambda (m) (mod-bit? m 128)))
        (cons "isNative" (lambda (m) (mod-bit? m 256)))
        (cons "isInterface" (lambda (m) (mod-bit? m 512)))
        (cons "isAbstract" (lambda (m) (mod-bit? m 1024)))
        (cons "isStrict" (lambda (m) (mod-bit? m 2048)))
        ;; Modifier.toString lists the set bits in the JLS's canonical order.
        (cons "toString" jmod-string)))

;; ---- constructors as values -------------------------------------------------
;; Enough of java.lang.reflect.Constructor to pick a constructor by arity and call
;; it, which is how a Clojure-level reader builds a #ns.Rec[…] literal: find the
;; constructor whose parameter count matches, then invoke it. jolt knows the arity
;; of a deftype or defrecord constructor from its declared fields; for any other
;; class it has no signature to report, so getConstructors is empty there and a
;; caller sees the same "no matching constructor" it would for a real mismatch.
;; A record also carries the JVM's (fields + meta + ext-map) constructor, so an
;; arity-counting caller finds the same two it would on the JVM.
(define ctor-arity-probe '(0 1 2 3 4 5))
(define (ctor-obj cls arity) (make-jhost "class-ctor" (vector cls arity)))
;; A Constructor[], as Class.getConstructors answers.
(define (class-constructors cls)
  (make-jolt-array (list->vector (seq->list (jolt-seq (class-constructor-list cls))))
                   "java.lang.reflect.Constructor"))
(define (class-constructor-list cls)
  (lazy-shims-class! (jclass-name cls))
  (let* ((nm (jclass-name cls))
         (prims (hashtable-ref chez-record-prim-tbl nm #f)))
    (cond
      ;; a deftype or defrecord: its fields ARE its signature
      (prims (let ((n (vector-length prims)))
             (if (hashtable-ref chez-record-type-tbl nm #f)
                 (jolt-vector (ctor-obj cls n) (ctor-obj cls (+ n 2)))
                 (jolt-vector (ctor-obj cls n)))))
      ;; a host class jolt backs: the arities its registered constructor accepts.
      ;; Many are variadic and coerce, so the probe stops at 5 rather than claiming
      ;; every arity; past that a caller gets the constructor's own error.
      ((lookup-class class-ctors-tbl nm)
       => (lambda (c)
            (let ((mask (procedure-arity-mask c)))
              (apply jolt-vector
                     (map (lambda (k) (ctor-obj cls k))
                          (filter (lambda (k) (bitwise-bit-set? mask k)) ctor-arity-probe))))))
      (else (jolt-vector)))))
;; "long,java.lang.Object", the parameter list a member's toString prints between its
;; parens. jolt has a signature for the constructor of a program's type, whose fields it
;; is, and for a method of a program's interface; any other parameter is an Object, and
;; what is real of such a list is its length.
(define (jreflect-param-str types)
  (if (null? types)
      ""
      (fold-left (lambda (acc t) (string-append acc "," t)) (car types) (cdr types))))
(define (ctor-param-types self)
  (let* ((st (jhost-state self))
         (fields (map (lambda (f) (or (cadr f) "java.lang.Object")) (chez-type-fields (jclass-name (vector-ref st 0))))))
    (append fields (object-classes (fxmax 0 (fx- (vector-ref st 1) (length fields)))))))
(register-host-methods! "class-ctor"
  (list (cons "getParameterCount" (lambda (self) (->num (vector-ref (jhost-state self) 1))))
        (cons "getParameterTypes"
              (lambda (self)
                (make-jolt-array (list->vector (map jolt-class-for (ctor-param-types self))) "java.lang.Class")))
        (cons "getDeclaringClass" (lambda (self) (vector-ref (jhost-state self) 0)))
        ;; Constructor.getName is the DECLARING CLASS's fully qualified name on
        ;; the JVM, not a member name of its own.
        (cons "getName" (lambda (self) (jclass-name (vector-ref (jhost-state self) 0))))
        (cons "getModifiers" (lambda (self) (->num 1)))
        (cons "getExceptionTypes" (lambda (self) (make-jolt-array (vector) "java.lang.Class")))
        (cons "setAccessible" (lambda (self v) jolt-nil))
        ;; Constructor.newInstance(Object... initargs): from Clojure the varargs
        ;; arrive as ONE array, which is the argument list, and a nil is the empty
        ;; one (sci.impl.reflector's box-args answers nil for no parameters) — the
        ;; same contract Method.invoke reads (java/natives-array.ss). Arguments
        ;; spelled out loose pass straight through.
        (cons "newInstance"
              (lambda (self . args)
                (apply reflect-construct (vector-ref (jhost-state self) 0)
                       (reflect-varargs args))))
        ;; the JVM's shape, "public user.Foo(long,java.lang.Object)", which tells two
        ;; constructors of a class apart
        (cons "toString"
              (lambda (self)
                (string-append "public " (jclass-name (vector-ref (jhost-state self) 0))
                               "(" (jreflect-param-str (ctor-param-types self)) ")")))))
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "class-ctor")))
                      (lambda (x) (record-method-dispatch x "toString" jolt-nil)))

;; ---- clojure.lang.Reflector -------------------------------------------------
;; The reflective entry points Clojure code reaches for by name. Each is the
;; dynamic form of an interop call jolt already performs, so they route to the
;; same registries rather than to a second mechanism.
(define (reflect-args a) (if (jolt-nil? a) '() (seq->list (jolt-seq a))))
;; The trailing Object... of a reflective call (Constructor.newInstance,
;; Method.invoke) as the argument list: a lone array IS the list, a lone nil is
;; the empty one — as on the JVM, where a null varargs array means none — and
;; loose arguments are themselves.
(define (reflect-varargs args)
  (cond ((and (pair? args) (null? (cdr args)) (jolt-array? (car args))) (ja->list (car args)))
        ((and (pair? args) (null? (cdr args)) (jolt-nil? (car args))) '())
        (else args)))
(define (reflect-construct cls . args)
  (apply host-new (if (jclass? cls) (jclass-name cls) (jolt-str-piece cls)) args))
;; clojure.lang.Var / Symbol / Keyword statics — all four used to raise "No
;; dependency provides", and typedclojure gensyms every fresh type variable
;; through Symbol/intern. Var.find is find-var, missing-namespace error
;; included; Var.intern is spelled out
;; below, where it parts ways with clojure.core/intern. Symbol.intern / create are `symbol` (the first slash
;; splits the namespace); Keyword.intern is `keyword`; Keyword.find answers only
;; a keyword the intern table already holds, nil otherwise, as on the JVM.
(register-class-statics! "clojure.lang.Var"
  (list (cons "getThreadBindingFrame" (lambda () (dyn-binding-stack)))
        (cons "resetThreadBindingFrame" jolt-reset-thread-binding-frame!)
        (cons "find" (lambda (sym) (jolt-find-var sym)))
        ;; Var.intern is NOT clojure.core/intern: the two-argument overload takes a
        ;; symbol and findOrCreates the namespace, where clojure.core/intern raises
        ;; on a missing one; and only the Namespace overload takes a root, so a
        ;; symbol with one is the JVM's ClassCastException.
        (cons "intern" (lambda (ns sym . root)
          (when (and (pair? root) (not (jns? ns)))
            (throw-jvm (quote ClassCastException)
                       "class clojure.lang.Symbol cannot be cast to class clojure.lang.Namespace"))
          (unless (jns? ns) (jolt-create-ns ns))
          (apply jolt-intern ns sym root)))))
(register-class-statics! "clojure.lang.Symbol"
  (list (cons "intern" (lambda args (apply jolt-symbol-new args)))
        (cons "create" (lambda args (apply jolt-symbol-new args)))))
(define (keyword-find . args)
  (let-values (((ns name)
                (if (= (length args) 2)
                    (values (let ((n (car args))) (if (jolt-nil? n) #f (jolt-need-string n))) (jolt-need-string (cadr args)))
                    (let ((s (jolt-symbol-new (car args))))   ; a symbol, or a string split at its first slash
                      (values (symbol-t-ns s) (symbol-t-name s))))))
    (or (keyword-lookup ns name)
        jolt-nil)))
(register-class-statics! "clojure.lang.Keyword"
  (list (cons "intern" (lambda args (apply jolt-keyword args)))
        (cons "find" keyword-find)))
(register-class-statics! "clojure.lang.Reflector"
  (list (cons "invokeConstructor"
              (lambda (cls args) (apply reflect-construct cls (reflect-args args))))
        (cons "invokeStaticMethod"
              (lambda (cls method args)
                (apply host-static-call (if (jclass? cls) (jclass-name cls) (jolt-str-piece cls))
                       (jolt-str-piece method) (reflect-args args))))
        (cons "invokeInstanceMethod"
              (lambda (target method args)
                (record-method-dispatch target (jolt-str-piece method)
                                        (list->cseq (reflect-args args)))))
        ;; The two companions a reflective caller reaching a member through
        ;; getMethods (java/natives-array.ss) needs. prepRet unboxes a primitive
        ;; return on the JVM; jolt reports Object for every return type, so the
        ;; value passes through. getAsMethodOfAccessibleBase opens a member
        ;; declared by a non-public class; jolt's members carry no accessibility
        ;; state to open, and its classes are public, so the member stands.
        (cons "prepRet" (lambda (c ret) ret))
        (cons "getAsMethodOfAccessibleBase" (lambda (c m target) m))))
;; (class x) on a jclass value returns java.lang.Class, so (instance? Class
;; (class y)) and class-based dispatch see the correct JVM class.
(register-class-arm! jclass? (lambda (x) "java.lang.Class"))

;; (jolt.host/table? x) — is x a host tagged-table?
(def-var! "jolt.host" "table?" (lambda (x) (if (htable? x) #t #f)))

;; --- Arrays.asList ----------------------------------------------------------
;; A fixed-size List VIEW of the array: .set writes the array and aset shows
;; through the list, and add/remove raise UnsupportedOperationException, as
;; java.util.Arrays$ArrayList does. The view shares the array's backing vector
;; in ArrayList's state layout — #(backing count head) — so the ArrayList
;; accessors read it unchanged. A reference array's backing is a plain vector
;; and is never replaced (only fxvector and string backings promote), so the
;; view cannot detach from its array. The view of a String[], or of any array of one
;; class, has two slots more, ArrayList's modCount and the array's kind: what is set
;; through it is checked as the array's own store is.
;;
;; asList is varargs: an Object[] is the list's array, and loose elements get a
;; fresh one, the looseness String/format already has.
;; A lone nil is the null array the JVM's asList(T...) is handed, so it raises
;; NullPointerException (it used to be a one-element list of nil).
(define (arrays-as-list . args)
  (when (and (pair? args) (null? (cdr args)) (jolt-nil? (car args)))
    (throw-jvm 'NullPointerException "Cannot read the array length because \"array\" is null"))
  (let ((arr (if (and (= 1 (length args)) (jolt-array? (car args))
                      (na-ref-kind? (jolt-array-kind (car args))))
                 (car args)
                 (make-jolt-array (list->vector args) 'object))))
    (make-jhost "arrays-aslist"
                (if (string? (jolt-array-kind arr))
                    (vector (jolt-array-vec arr) (ja-len arr) 0 0 (jolt-array-kind arr))
                    (vector (jolt-array-vec arr) (ja-len arr) 0)))))
(define (aslist-store-check! self x)
  (let ((st (jhost-state self)))
    (when (fx>? (vector-length st) 4)
      (unless (na-ref-storable? (vector-ref st 4) x)
        (throw-jvm 'ArrayStoreException (jolt-class-label x))))))
(define (aslist-unsupported . _) (throw-jvm 'UnsupportedOperationException jolt-nil))
(define (aslist-set! self i x)
  (let* ((i (jnum->exact i)) (old (begin (al-check-index! self i) (al-ref self i))))
    (aslist-store-check! self x)
    (al-set! self i x)
    old))
(define arrays-aslist-methods
  (let ((read-only (lambda (name) (cdr (assoc name arraylist-methods)))))
    (append
      (map (lambda (n) (cons n (read-only n)))
           '("get" "size" "isEmpty" "contains" "toArray" "iterator"))
      (list (cons "set" aslist-set!) (cons "getFirst" al-first) (cons "getLast" al-last))
      (map (lambda (e) (cons (car e) (host-arity-of (cdr e) #t aslist-unsupported)))
           ;; addAll and the two removes are AbstractList's (coll-defaults.ss):
           ;; addAll and remove(Object) refuse only when there is an element to add
           ;; or remove
           '(("add" 1 2) ("clear" 0)
             ("addFirst" 1) ("addLast" 1) ("removeFirst" 0) ("removeLast" 0))))))
(register-host-methods! "arrays-aslist" arrays-aslist-methods)
(register-jutil-coll! "arrays-aslist" 'ralist al->list)

;; An unmodifiable List (java.util.ImmutableCollections$ListN) — what
;; Stream.toList and List.copyOf answer: every reader of the ArrayList table, and
;; every mutator, set included, raises UnsupportedOperationException. Same state
;; layout as the ArrayList, #(backing count head).
(define (make-immutable-list xs)
  (make-jhost "immutable-list" (vector (list->vector xs) (length xs) 0)))
(register-host-methods! "immutable-list"
  (append
    (map (lambda (n) (cons n (cdr (assoc n arraylist-methods))))
         '("get" "size" "isEmpty" "contains" "toArray" "iterator" "forEach"))
    (list (cons "getFirst" al-first) (cons "getLast" al-last))
    (map (lambda (e) (cons (car e) (host-arity-of (cdr e) #t aslist-unsupported)))
         '(("set" 2) ("add" 1 2) ("addAll" 1 2) ("remove" 1) ("remove(int)" 1) ("clear" 0) ("removeIf" 1)
           ("replaceAll" 1) ("sort" 1) ("addFirst" 1) ("addLast" 1)
           ("removeFirst" 0) ("removeLast" 0)))))
(register-jutil-coll! "immutable-list" 'ralist al->list)

;; --- java.util.Arrays -------------------------------------------------------
;; Arrays/sort sorts IN PLACE and returns void, so it writes back through the
;; array's own backing (whichever of the four natives-array.ss picks for the
;; element kind) rather than building a new array — orchard.profile relies on
;; (doto (Arrays/copyOfRange …) Arrays/sort). list-sort is a stable merge sort,
;; matching Arrays.sort over objects. The comparator goes through cmp->less, the
;; shared comparator seam, so a reify/deftype Comparator works here exactly as it
;; does in sort / sort-by.
;; JVM overloads: sort(a), sort(a, cmp), sort(a, from, to), sort(a, from, to, cmp).
;; Two args means a comparator — sort(a, from) is not an overload. A nil one, or
;; none, is the element type's own order: Double.compare over a double[] or
;; float[], compareTo over a reference array.
(define (arrays-natural-less? a)
  (let ((kind (jolt-array-kind a)))
    (cond ((memq kind '(double float))
           (lambda (x y) (fx<? (jolt-double-compare x y) 0)))
          ((na-ref-kind? kind) (cmp->less tm-natural-compare))
          (else jolt-compare-less?))))
(define (arrays-sort! a from to cmp)
  (when (jolt-nil? a) (arrays-null-array "a"))
  (let* ((f (jnum->exact from))
         (t (if to (jnum->exact to) (ja-len a)))
         (less? (if (jolt-nil? cmp) (arrays-natural-less? a) (cmp->less cmp)))
         (items (let loop ((i f) (acc '()))
                  (if (fx>=? i t) (reverse acc) (loop (fx+ i 1) (cons (ja-ref a i) acc))))))
    (let loop ((i f) (xs (list-sort less? items)))
      (if (null? xs) jolt-nil
          (begin (ja-set! a i (car xs)) (loop (fx+ i 1) (cdr xs)))))))
;; Arrays.fill(a, [from, to,] v): the value narrowed to the element kind, and a
;; typed reference array checks it against its component class once — the JVM
;; stores it slot by slot, so a refused value leaves every slot as it was, and an
;; empty range stores nothing and refuses nothing.
;; The Reflector's paramArgTypeMatch for a primitive array's element parameter
;; (fill's value, binarySearch's key), which no overload fits otherwise: a double
;; takes a Double or a Float, a float only a Float, a long or an int a Long, a
;; char a Character, a boolean a Boolean. A byte or a short takes only its own
;; box on the JVM, which jolt cannot tell from a Long (one exact-integer type),
;; so any integer passes there. A reference array takes any value; fill's store
;; check refuses what its component class does.
(define (arrays-elem-arg-ok? kind v)
  (case kind
    ((double) (or (flonum? v) (jfloat? v)))
    ((float) (jfloat? v))
    ((long int short byte)
     (or (fixnum? v)
         (and (number? v) (exact? v) (integer? v)
              (<= -9223372036854775808 v 9223372036854775807))))
    ((char) (char? v))
    ((boolean) (boolean? v))
    (else #t)))
(define (arrays-elem-arg-check! a v member n)
  (when (and (jolt-array? a) (not (arrays-elem-arg-ok? (jolt-array-kind a) v)))
    (throw-jvm 'IllegalArgumentException
               (string-append "No matching method " member " found taking "
                              (number->string n) " args"))))
(define (arrays-fill! a f t v)
  (let* ((kind (jolt-array-kind a)) (v (na-elem-of kind v)))
    (when (and (string? kind) (< f t)) (na-ref-store-check! a f kind v))
    (do ((i f (fx+ i 1))) ((fx>=? i t) jolt-nil) (ja-set! a i v))))
;; Arrays.rangeCheck's out-of-range index.
(define (arrays-range-throw i) (throw-exc "java.lang.ArrayIndexOutOfBoundsException" i))
(define arrays-sort
  (case-lambda
    ((a) (arrays-sort! a 0 #f jolt-nil))
    ((a cmp) (arrays-sort! a 0 #f cmp))
    ;; the range checked first, as Arrays.rangeCheck does
    ((a from to) (arrays-range-check! a (jnum->exact from) (jnum->exact to) "a")
                 (arrays-sort! a from to jolt-nil))
    ((a from to cmp) (arrays-range-check! a (jnum->exact from) (jnum->exact to) "a")
                     (arrays-sort! a from to cmp))))

;; --- Arrays.compare / compareUnsigned / mismatch ----------------------------
;; Each answers what the element type's own compare does at the first index the
;; two ranges differ, then the length difference: Byte/Short/Character.compare
;; are x - y, Integer/Long/Double.compare are -1, 0 or 1. A reference array's
;; elements compare with compareTo, a null element before any other.
;; Arrays.rangeCheck, as fill above throws it, after the NPE a null array gets.
(define (arrays-null-array name)
  (throw-jvm 'NullPointerException
             (string-append "Cannot read the array length because \"" name "\" is null")))
(define (arrays-range-check! a f t name)
  (when (jolt-nil? a) (arrays-null-array name))
  (cond ((> f t)
         (throw-jvm 'IllegalArgumentException
                    (string-append "fromIndex(" (number->string f)
                                   ") > toIndex(" (number->string t) ")")))
        ((< f 0) (arrays-range-throw f))
        ((> t (ja-len a)) (arrays-range-throw t))))
(define (arrays-sign n) (cond ((< n 0) -1) ((> n 0) 1) (else 0)))
;; Double.compare: -0.0 before 0.0, NaN after everything and equal to itself.
(define (arrays-fl-compare x y)
  (cond ((fl<? x y) -1)
        ((fl>? x y) 1)
        ((eqv? x y) 0)
        ((flnan? x) (if (flnan? y) 0 1))
        ((flnan? y) -1)
        ((eqv? x -0.0) -1)              ; x is -0.0, y is 0.0
        (else 1)))
(define (arrays-elem-compare kind x y unsigned?)
  (case kind
    ((byte) (if unsigned? (fx- (fxand x 255) (fxand y 255)) (fx- x y)))
    ((short) (if unsigned? (fx- (fxand x #xFFFF) (fxand y #xFFFF)) (fx- x y)))
    ((char) (fx- (char->integer x) (char->integer y)))
    ((int) (arrays-sign (if unsigned? (- (logand x #xFFFFFFFF) (logand y #xFFFFFFFF)) (- x y))))
    ((long) (arrays-sign (if unsigned?
                             (- (logand x #xFFFFFFFFFFFFFFFF) (logand y #xFFFFFFFFFFFFFFFF))
                             (- x y))))
    ((boolean) (cond ((eq? x y) 0) (x 1) (else -1)))
    ((double float) (arrays-fl-compare x y))
    (else (cond ((eq? x y) 0)
                ((jolt-nil? x) -1)
                ((jolt-nil? y) 1)
                (else (jnum->exact (jolt-compare x y)))))))
;; The two ranges' elements are equal as mismatch reads them: a primitive by its
;; bits (so NaN matches NaN and -0.0 does not match 0.0), a reference element by
;; equals.
(define (arrays-elem-same? kind x y)
  (if (na-ref-kind? kind) (objects-equals? x y) (eqv? x y)))
(define (arrays-backing a) (jolt-array-vec a))
;; An element as its backing holds it: a float[] element stays a flonum, so the
;; double compare reads it directly.
(define (arrays-backing-ref v i)
  (cond ((fxvector? v) (fxvector-ref v i))
        ((vector? v) (vector-ref v i))
        ((string? v) (string-ref v i))
        ((bytevector? v) (bytevector-s8-ref v i))
        (else (flvector-ref v i))))
(define (arrays-compare-range a af at b bf bt unsigned?)
  (let ((kind (jolt-array-kind a)) (va (arrays-backing a)) (vb (arrays-backing b))
        (n (min (- at af) (- bt bf))))
    (let loop ((i 0))
      (if (= i n)
          (- (- at af) (- bt bf))
          (let ((c (arrays-elem-compare kind (arrays-backing-ref va (+ af i)) (arrays-backing-ref vb (+ bf i))
                                        unsigned?)))
            (if (eqv? c 0) (loop (+ i 1)) c))))))
(define (arrays-mismatch-range a af at b bf bt)
  (let ((kind (jolt-array-kind a)) (va (arrays-backing a)) (vb (arrays-backing b))
        (la (- at af)) (lb (- bt bf)))
    (let ((n (min la lb)))
      (let loop ((i 0))
        (cond ((= i n) (if (= la lb) -1 n))
              ((arrays-elem-same? kind (arrays-backing-ref va (+ af i)) (arrays-backing-ref vb (+ bf i)))
               (loop (+ i 1)))
              (else i))))))
;; The two-array forms accept null arrays (null before any array); the range
;; forms do not.
(define (arrays-compare-entry unsigned?)
  (case-lambda
    ((a b)
     (cond ((eq? a b) 0)
           ((jolt-nil? a) -1)
           ((jolt-nil? b) 1)
           (else (arrays-compare-range a 0 (ja-len a) b 0 (ja-len b) unsigned?))))
    ((a af at b bf bt)
     (let ((af (jnum->exact af)) (at (jnum->exact at)) (bf (jnum->exact bf)) (bt (jnum->exact bt)))
       (arrays-range-check! a af at "a")
       (arrays-range-check! b bf bt "b")
       (arrays-compare-range a af at b bf bt unsigned?)))))
;; compareUnsigned exists for the integral arrays only, as on the JVM.
(define (arrays-unsigned-check! a)
  (unless (or (jolt-nil? a) (memq (jolt-array-kind a) '(byte short int long)))
    (throw-jvm 'IllegalArgumentException "No matching field or method: java.util.Arrays/compareUnsigned")))
(define arrays-compare (arrays-compare-entry #f))
(define arrays-compare-unsigned
  (let ((f (arrays-compare-entry #t)))
    (case-lambda
      ((a b) (arrays-unsigned-check! a) (arrays-unsigned-check! b) (f a b))
      ((a af at b bf bt) (arrays-unsigned-check! a) (arrays-unsigned-check! b) (f a af at b bf bt)))))
(define arrays-mismatch
  (case-lambda
    ((a b)
     (when (jolt-nil? a) (arrays-null-array "a"))
     (when (jolt-nil? b) (arrays-null-array "b"))
     (arrays-mismatch-range a 0 (ja-len a) b 0 (ja-len b)))
    ((a af at b bf bt)
     (let ((af (jnum->exact af)) (at (jnum->exact at)) (bf (jnum->exact bf)) (bt (jnum->exact bt)))
       (arrays-range-check! a af at "a")
       (arrays-range-check! b bf bt "b")
       (arrays-mismatch-range a af at b bf bt)))))
;; --- Arrays.toString / deepToString ----------------------------------------
;; "[a, b]": the elements comma-separated, "null" for a nil array or element.
(define (arrays-join-strings parts)
  (string-append "[" (jolt-str-join-comma parts) "]"))
(define (arrays-to-string a)
  (if (jolt-nil? a) "null"
      (arrays-join-strings
       (map-flat java-string-of (ja->list a)))))
;; deepToString descends into nested arrays: a reference array as deepToString,
;; a primitive one as toString, and an array already being rendered (one that
;; contains itself) as "[...]".
(define (arrays-deep-to-string a)
  (let walk ((a a) (outer '()))
    (if (jolt-nil? a) "null"
        (let ((rendering (cons a outer)))
          (arrays-join-strings
           (map-flat (lambda (x)
                       (cond ((jolt-nil? x) "null")
                             ((not (jolt-array? x)) (jolt-str-piece x))
                             ((not (na-ref-kind? (jolt-array-kind x))) (arrays-to-string x))
                             ((memq x rendering) "[...]")
                             (else (walk x rendering))))
                     (ja->list a)))))))
;; hashCode's sum, an array inside by its own
(define (arrays-deep-hash-code a)
  (if (jolt-nil? a)
      0
      (fold-left (lambda (h x)
                   (i32 (+ (* 31 h)
                           (cond ((not (jolt-array? x)) (jolt-java-hashcode x))
                                 ((na-ref-kind? (jolt-array-kind x)) (arrays-deep-hash-code x))
                                 (else (arrays-hash-code x))))))
                 1 (ja->list a))))

;; --- Arrays.binarySearch ----------------------------------------------------
;; The JDK's binarySearch0 over [from, to): the index of KEY, else -(insertion
;; point + 1). A primitive array compares as its element type's compare does
;; (a double by Double.compare's order, the key first narrowed to the element
;; type as the overload's parameter is); a reference array by compareTo, or by
;; the comparator given (nil is natural order).
(define (arrays-binary-search a from to key cmp)
  (let* ((kind (jolt-array-kind a))
         (key (if (na-ref-kind? kind) key (na-elem-of kind key)))
         ;; a primitive element read off the backing, as compare reads it (a
         ;; float[] element stays the flonum the double order takes)
         (ref (if (na-ref-kind? kind)
                  (lambda (i) (ja-ref a i))
                  (let ((v (arrays-backing a))) (lambda (i) (arrays-backing-ref v i)))))
         (c (cond ((not (na-ref-kind? kind))
                   (lambda (x) (arrays-elem-compare kind x key #f)))
                  ((jolt-nil? cmp) (lambda (x) (jnum->exact (jolt-compare x key))))
                  (else (let ((f (jolt-comparator->cmp cmp)))
                          (lambda (x) (jnum->exact (f x key))))))))
    (let loop ((low from) (high (- to 1)))
      (if (> low high)
          (- (+ low 1))
          (let* ((mid (quotient (+ low high) 2)) (r (c (ref mid))))
            (cond ((< r 0) (loop (+ mid 1) high))
                  ((> r 0) (loop low (- mid 1)))
                  (else mid)))))))
(define arrays-binary-search-static
  (case-lambda
    ((a key)
     (when (jolt-nil? a) (arrays-null-array "a"))
     (arrays-elem-arg-check! a key "binarySearch" 2)
     (arrays-binary-search a 0 (ja-len a) key jolt-nil))
    ((a key cmp)
     (when (jolt-nil? a) (arrays-null-array "a"))
     (arrays-binary-search a 0 (ja-len a) key cmp))
    ((a from to key)
     (arrays-elem-arg-check! a key "binarySearch" 4)
     (let ((f (jnum->exact from)) (t (jnum->exact to)))
       (arrays-range-check! a f t "a")
       (arrays-binary-search a f t key jolt-nil)))
    ((a from to key cmp)
     (let ((f (jnum->exact from)) (t (jnum->exact to)))
       (arrays-range-check! a f t "a")
       (arrays-binary-search a f t key cmp)))))

;; Arrays.equals: of two arrays, or a range of each, by a comparator where one is given
(define arrays-equals
  (let ((same? (lambda (a af at b bf bt cmp)
                 (let ((c (jolt-comparator->cmp cmp)))
                   (and (= (- at af) (- bt bf))
                        (let loop ((i 0))
                          (or (= (+ af i) at)
                              (and (eqv? 0 (jnum->exact (c (ja-ref a (+ af i)) (ja-ref b (+ bf i)))))
                                   (loop (+ i 1))))))))))
    (case-lambda
      ((a b)
       (cond ((and (jolt-nil? a) (jolt-nil? b)) #t)
             ((or (jolt-nil? a) (jolt-nil? b)) #f)
             (else (ja-equal? a b))))
      ((a b cmp)
       (jutil-need-arg cmp)
       (cond ((eq? a b) #t)
             ((or (jolt-nil? a) (jolt-nil? b)) #f)
             (else (same? a 0 (ja-len a) b 0 (ja-len b) cmp))))
      ((a af at b bf bt)
       (let ((af (jnum->exact af)) (at (jnum->exact at)) (bf (jnum->exact bf)) (bt (jnum->exact bt)))
         (arrays-range-check! a af at "a")
         (arrays-range-check! b bf bt "b")
         (eqv? -1 (arrays-mismatch-range a af at b bf bt))))
      ((a af at b bf bt cmp)
       (jutil-need-arg cmp)
       (let ((af (jnum->exact af)) (at (jnum->exact at)) (bf (jnum->exact bf)) (bt (jnum->exact bt)))
         (arrays-range-check! a af at "a")
         (arrays-range-check! b bf bt "b")
         (same? a af at b bf bt cmp))))))

;; What stands where a static takes an array. The overloads by element type take nothing
;; but one, and two arrays of one element type. A form with a comparator, and a deep one,
;; is the only one of its count and takes an Object[], to which the argument is cast.
(define arrays-object-forms
  '(("sort" 2) ("sort" 4) ("parallelSort" 2) ("parallelSort" 4) ("binarySearch" 3) ("binarySearch" 5)
    ("equals" 3) ("equals" 7) ("deepEquals" 2) ("deepToString" 1) ("deepHashCode" 1)))
(define (arrays-no-overload name argc)
  (throw-jvm 'IllegalArgumentException
             (string-append "No matching method " name " found taking " (number->string argc) " args")))
(define (arrays-one-check name argc)
  (if (member (list name argc) arrays-object-forms)
      (lambda (a)
        (unless (or (jolt-nil? a) (and (jolt-array? a) (na-ref-kind? (jolt-array-kind a))))
          (jolt-checkcast-fail a "[Ljava.lang.Object;")))
      (lambda (a) (unless (or (jolt-array? a) (jolt-nil? a)) (arrays-no-overload name argc)))))
(define (arrays-two-check name argc)
  (let ((one! (arrays-one-check name argc)))
    (if (member (list name argc) arrays-object-forms)
        (lambda (a b) (one! a) (one! b))
        (lambda (a b)
          (one! a) (one! b)
          (unless (or (jolt-nil? a) (jolt-nil? b))
            (let ((ka (jolt-array-kind a)) (kb (jolt-array-kind b)))
              (unless (or (eq? ka kb) (and (na-ref-kind? ka) (na-ref-kind? kb)))
                (arrays-no-overload name argc))))))))
;; F, the static NAME, of an array and what else it takes; TWO? it takes two arrays, the
;; second after the first or after the first's range
(define (arrays-static name two? f)
  (let ((c1 (arrays-one-check name 1))
        (c2 (if two? (arrays-two-check name 2) (let ((c (arrays-one-check name 2))) (lambda (a b) (c a)))))
        (c3 (if two? (arrays-two-check name 3) (let ((c (arrays-one-check name 3))) (lambda (a b) (c a)))))
        (c4 (arrays-one-check name 4))
        (c5 (arrays-one-check name 5))
        (c6 (arrays-two-check name 6))
        (c7 (arrays-two-check name 7)))
    (make-arity-wrapper-procedure
      (case-lambda
        ((a) (c1 a) (f a))
        ((a b) (c2 a b) (f a b))
        ((a b c) (c3 a b) (f a b c))
        ((a b c d) (c4 a) (f a b c d))
        ((a b c d e) (c5 a) (f a b c d e))
        ((a b c d e g) (c6 a d) (f a b c d e g))
        ((a b c d e g h) (c7 a d) (f a b c d e g h)))
      (procedure-arity-mask f)
      #f)))
(let ((arrays-statics
       (list
         (cons "equals" arrays-equals)
         (cons "fill" (case-lambda
                        ((a v) (when (jolt-nil? a) (arrays-null-array "a"))
                               (arrays-elem-arg-check! a v "fill" 2)
                               (arrays-fill! a 0 (ja-len a) v))
                        ((a from to v)
                         (when (jolt-nil? a) (arrays-null-array "a"))
                         (arrays-elem-arg-check! a v "fill" 4)
                         (let ((f (jnum->exact from)) (t (jnum->exact to)))
                           (cond ((> f t)
                                  (throw-jvm 'IllegalArgumentException
                                             (string-append "fromIndex(" (number->string f)
                                                            ") > toIndex(" (number->string t) ")")))
                                 ((< f 0) (arrays-range-throw f))
                                 ((> t (ja-len a)) (arrays-range-throw t)))
                           (arrays-fill! a f t v)))))
         ;; The tail past the source is the element kind's ZERO — nil in a
         ;; reference array, #\nul in a char[], false in a boolean[] — not the 0
         ;; every kind used to get regardless.
         ;; The shared prefix moves through ja-copy-range! (natives-array.ss), the
         ;; block copy behind System/arraycopy: element by element through
         ;; ja-ref/ja-set! a 64 KB byte[] took ~1.2 ms, the block move ~10 us.
         (cons "copyOf" (lambda (a n)
                          (when (jolt-nil? a) (arrays-null-array "original"))
                          (let* ((len (jnum->exact n)) (kind (jolt-array-kind a))
                                 (out (make-jolt-array (na-make-backing len kind (na-zero-of kind)) kind)))
                            (ja-copy-range! a 0 out 0 (min len (ja-len a)))
                            out)))
         ;; copyOfRange(a, from, to) as the JDK writes it: from > to is its
         ;; IllegalArgumentException ("from > to"), the copy is arraycopy of what the
         ;; source has, so a from outside [0, length] raises what arraycopy raises,
         ;; and a `to` past the end leaves the kind's zero.
         (cons "copyOfRange" (lambda (a from to)
                               (when (jolt-nil? a) (arrays-null-array "original"))
                               (let* ((f (jnum->exact from)) (tt (jnum->exact to))
                                      (alen (ja-len a)) (kind (jolt-array-kind a)))
                                 (when (> f tt)
                                   (throw-jvm 'IllegalArgumentException
                                              (string-append (number->string f) " > " (number->string tt))))
                                 (let* ((len (- tt f))
                                        (out (make-jolt-array (na-make-backing len kind (na-zero-of kind)) kind)))
                                   (sys-arraycopy a f out 0 (min len (- alen f)))
                                   out))))
         (cons "sort" arrays-sort)
         ;; parallelSort has sort's overloads and result; jolt sorts on the
         ;; calling thread, which a JVM also does below its parallel threshold.
         (cons "parallelSort" arrays-sort)
         (cons "compare" arrays-compare)
         (cons "compareUnsigned" arrays-compare-unsigned)
         (cons "mismatch" arrays-mismatch)
         (cons "deepEquals" (lambda (a b) (objects-deep-equals? a b)))
         ;; Arrays.hashCode, every overload: 31*h + the element's hash from 1, the
         ;; element hashed as its primitive's wrapper does (an int[] element is
         ;; its value, a long[] one Long.hashCode), and 0 for a nil array.
         (cons "hashCode" (lambda (a) (->num (arrays-hash-code a))))
         ;; Arrays.toString is "[a, b]" — comma-separated element toString, "null"
         ;; for a nil array. It used to print the elements as a jolt VECTOR, which
         ;; renders "[a b]" (no commas) and pr-quotes a string element.
         (cons "toString" arrays-to-string)
         (cons "deepToString" arrays-deep-to-string)
         (cons "deepHashCode" (lambda (a) (->num (arrays-deep-hash-code a))))
         (cons "binarySearch" arrays-binary-search-static))))
  (let ((statics
         (cons (cons "asList" arrays-as-list)
               (map (lambda (r)
                      (cons (car r)
                            (arrays-static (car r)
                                           (member (car r) '("equals" "deepEquals" "compare" "compareUnsigned" "mismatch"))
                                           (cdr r))))
                    arrays-statics))))
    (register-class-statics! "Arrays" statics)
    (register-class-statics! "java.util.Arrays" statics)))

;; --- java.util.Objects ------------------------------------------------------
;; The null-safe forms of equals/hashCode/toString, over the same seams a value's
;; own .equals and .hashCode take (record-method-dispatch, jolt-java-hashcode), so
;; Objects/equals on two jolt values answers what (.equals a b) does: an array is
;; equal only to itself, a vector equals a list with the same elements.
;; objects-equals? itself lives in natives-misc.ss, which both hosts load.
(define (objects-deep-equals? a b)
  (cond ((eq? a b) #t)
        ((or (jolt-nil? a) (jolt-nil? b)) #f)
        ((and (jolt-array? a) (jolt-array? b))
         ;; Arrays.deepEquals0: two reference arrays (any component class — a
         ;; String[] against an Object[]) compare element-wise, two primitive
         ;; arrays only when their element type is the same
         (and (let ((ka (jolt-array-kind a)) (kb (jolt-array-kind b)))
                (or (eq? ka kb) (and (na-ref-kind? ka) (na-ref-kind? kb))))
              (= (ja-len a) (ja-len b))
              (let loop ((i 0))
                (or (fx=? i (ja-len a))
                    (and (objects-deep-equals? (ja-ref a i) (ja-ref b i)) (loop (fx+ i 1)))))))
        (else (objects-equals? a b))))
;; Arrays.hashCode(Object[]), which Objects.hash is: 31*h + hash(e) from 1, in
;; 32-bit int arithmetic, nil hashing to 0.
(define (objects-hash-of xs)
  (fold-left (lambda (h x) (i32 (+ (* 31 h) (jolt-java-hashcode x)))) 1 xs))
(define (arrays-hash-code a)
  (if (jolt-nil? a)
      0
      (let ((kind (jolt-array-kind a)) (n (ja-len a)))
        (let loop ((i 0) (h 1))
          (if (fx=? i n)
              h
              (let* ((x (ja-ref a i))
                     (eh (case kind
                           ((int short byte) (i32 (jnum->exact x)))
                           ((char) (char->integer x))
                           (else (jolt-java-hashcode x)))))
                (loop (fx+ i 1) (i32 (+ (* 31 h) eh)))))))))
;; A Supplier argument: a reified Supplier's get, or a plain fn (as withInitial
;; takes above).
(define (objects-supply f)
  (if (iface-method f "get" 1) (record-method-dispatch f "get" jolt-nil) (jolt-invoke f)))
(define (objects-npe msg) (throw-jvm 'NullPointerException msg))
;; Objects.checkIndex's answer, over integers already of the overload's width
(define (objects-check-index i n)
  (if (and (>= i 0) (< i n))
      i
      (throw-jvm 'IndexOutOfBoundsException
                 (string-append "Index " (number->string i) " out of bounds for length " (number->string n)))))
;; Objects.checkFromToIndex(from, to, length): the JDK's inclusive-exclusive range.
(define (objects-check-from-to-index from to length)
  (if (and (>= from 0) (<= from to) (<= to length))
      from
      (throw-jvm 'IndexOutOfBoundsException
                 (string-append "Range [" (number->string from) ", " (number->string to)
                                ") out of bounds for length " (number->string length)))))
;; Objects.checkFromIndexSize(from, size, length)
(define (objects-check-from-index-size from size length)
  (if (and (>= from 0) (>= size 0) (<= from length) (<= size (- length from)))
      from
      (throw-jvm 'IndexOutOfBoundsException
                 (string-append "Range [" (number->string from) ", " (number->string from)
                                " + " (number->string size) ") out of bounds for length "
                                (number->string length)))))
(let ((objects-statics
       (list
         (cons "equals" (lambda (a b) (objects-equals? a b)))
         (cons "deepEquals" (lambda (a b) (objects-deep-equals? a b)))
         (cons "hashCode" (lambda (o) (->num (jolt-java-hashcode o))))
         ;; varargs: an Object[] is the values, loose values are too
         (cons "hash" (lambda xs
                        (->num (objects-hash-of
                                 (if (and (= 1 (length xs)) (jolt-array? (car xs))
                                          (na-ref-kind? (jolt-array-kind (car xs))))
                                     (ja->list (car xs))
                                     xs)))))
         (cons "toString"
               (case-lambda
                 ((o) (java-string-of o))
                 ((o d) (if (jolt-nil? o) d (jolt-str-piece o)))))
         (cons "isNull" (lambda (o) (jolt-nil? o)))
         (cons "nonNull" (lambda (o) (not (jolt-nil? o))))
         ;; the message is a String, or a Supplier of one asked only on failure
         (cons "requireNonNull"
               (case-lambda
                 ((o) (if (jolt-nil? o) (objects-npe jolt-nil) o))
                 ((o m) (if (jolt-nil? o)
                            (objects-npe (cond ((string? m) m)
                                               ((jolt-nil? m) jolt-nil)
                                               (else (objects-supply m))))
                            o))))
         (cons "requireNonNullElse"
               (lambda (o d)
                 (cond ((not (jolt-nil? o)) o)
                       ((not (jolt-nil? d)) d)
                       (else (objects-npe "defaultObj")))))
         (cons "requireNonNullElseGet"
               (lambda (o s)
                 (cond ((not (jolt-nil? o)) o)
                       ((jolt-nil? s) (objects-npe "supplier"))
                       (else (let ((v (objects-supply s)))
                               (if (jolt-nil? v) (objects-npe "supplier.get()") v))))))
         (cons "compare"
               (lambda (a b c) (if (eq? a b) 0 ((jolt-comparator-fn c) a b))))
         ;; checkIndex(int, int) and (long, long): a call the compiler resolves to
         ;; the long one takes its own member (records-interop.ss); this one is the
         ;; int overload, which the Reflector also picks for an untyped call (it is
         ;; first in getMethods order), so a long wraps to its intValue
         (cons "checkIndex" (lambda (i n) (objects-check-index (jvm-wrap (jnum->exact i) 32)
                                                               (jvm-wrap (jnum->exact n) 32))))
         (cons "checkIndex(long)" (lambda (i n) (objects-check-index (jnum->exact i) (jnum->exact n))))
         ;; checkFromToIndex and checkFromIndexSize: the int overload wraps, the
         ;; long one (records-interop.ss) does not, as checkIndex's two do
         (cons "checkFromToIndex"
               (lambda (from to length)
                 (objects-check-from-to-index (jvm-wrap (jnum->exact from) 32)
                                              (jvm-wrap (jnum->exact to) 32)
                                              (jvm-wrap (jnum->exact length) 32))))
         (cons "checkFromToIndex(long)"
               (lambda (from to length)
                 (objects-check-from-to-index (jnum->exact from) (jnum->exact to) (jnum->exact length))))
         (cons "checkFromIndexSize"
               (lambda (from size length)
                 (objects-check-from-index-size (jvm-wrap (jnum->exact from) 32)
                                                (jvm-wrap (jnum->exact size) 32)
                                                (jvm-wrap (jnum->exact length) 32))))
         (cons "checkFromIndexSize(long)"
               (lambda (from size length)
                 (objects-check-from-index-size (jnum->exact from) (jnum->exact size) (jnum->exact length)))))))
  (register-class-statics! "Objects" objects-statics)
  (register-class-statics! "java.util.Objects" objects-statics))

;; --- java.util.Random -------------------------------------------------------
;; Java-compatible LCG: java.util.Random's exact algorithm.
;; State is #(seed) where seed is a 48-bit exact integer.
;; Reference: JDK java.util.Random source.

(define random-multiplier #x5DEECE66D)
(define random-addend #xB)
(define random-mask #xFFFFFFFFFFFF)  ;; (1<<48)-1

(define (random-init-seed given-seed)
  (bitwise-and (bitwise-xor (exact (truncate given-seed)) random-multiplier) random-mask))

(define (random-next bits seed-vec)
  (let* ((old-seed (vector-ref seed-vec 0))
         (new-seed (bitwise-and (+ (* old-seed random-multiplier) random-addend) random-mask)))
    (vector-set! seed-vec 0 new-seed)
    (bitwise-arithmetic-shift-right new-seed (- 48 bits))))

;; Convert an unsigned 32-bit value to signed 32-bit (Java's (int) cast).
(define (random-u32->s32 v)
  (if (>= v #x80000000) (- v #x100000000) v))

;; Simulate Java's 32-bit signed addition/subtraction overflow — used for the
;; rejection-sampling check in nextInt(bound): (u - r + bound - 1) < 0,
;; where the overflow of the intermediate 32-bit signed expression is the
;; rejection criterion.
(define (random-overflow-lt0 u r bound)
  (let ((raw (+ (- u r) bound -1)))
    (< (random-u32->s32 (bitwise-and raw #xFFFFFFFF)) 0)))

(for-each
  (lambda (nm)
    (register-class-ctor! nm
      (lambda args
        ;; No-seed (Random.) used (truncate (current-time)) — current-time returns a
        ;; time OBJECT, not a number, so truncate threw and the no-arg ctor never
        ;; worked at all. The JVM seeds this instance from nanoTime mixed with a
        ;; uniquifier; jolt-random is already seeded per process and per thread, so
        ;; drawing the 48-bit seed from it gives distinct instances the same way.
        (let ((given (if (pair? args) (jnum->exact (car args)) (jolt-random 281474976710656))))
          ;; #(seed have-next-next-gaussian? next-next-gaussian)
          (make-jhost "random" (vector (random-init-seed given) #f 0.0))))))
  '("Random" "java.util.Random"))
;; Random.nextGaussian: the JDK's polar method, which draws a pair and caches the
;; second for the next call; setSeed drops the cached one. A state written
;; before the cache slots (one slot) gains them on first use.
(define (random-gaussian-state self)
  (let ((st (jhost-state self)))
    (if (fx=? (vector-length st) 3)
        st
        (let ((nst (vector (vector-ref st 0) #f 0.0))) (jhost-state-set! self nst) nst))))
(define (random-next-int st) (random-u32->s32 (random-next 32 st)))
;; nextInt(origin, bound) is RandomSupport.boundedNextInt over nextInt(), which
;; does not draw as nextInt(bound) does.
(define (random-next-int-range next st origin bound)
  (let ((o (sr-int-arg origin)) (b (sr-int-arg bound)))
    (sr-check-range o b)
    (bounded-int next st o b)))
(define (random-next-long st)
  (let* ((hi (random-u32->s32 (random-next 32 st)))
         (lo (random-u32->s32 (random-next 32 st))))
    (->num (+ (* hi (expt 2 32)) lo))))
(define (random-next-double st)
  (* (+ (* (random-next 26 st) (expt 2 27)) (random-next 27 st)) (/ 1.0 (expt 2 53))))
(define (random-next-float-raw st)
  (/ (random-next 24 st) (exact->inexact (expt 2 24))))
(define (random-next-gaussian-std self)
  (let ((st (random-gaussian-state self)))
    (if (vector-ref st 1)
        (begin (vector-set! st 1 #f) (vector-ref st 2))
        (let loop ()
          (let* ((v1 (- (* 2.0 (random-next-double st)) 1.0))
                 (v2 (- (* 2.0 (random-next-double st)) 1.0))
                 (s (+ (* v1 v1) (* v2 v2))))
            (if (or (>= s 1.0) (= s 0.0))
                (loop)
                (let ((m (sqrt (/ (* -2.0 (log s)) s))))
                  (vector-set! st 1 #t)
                  (vector-set! st 2 (* v2 m))
                  (* v1 m))))))))
(define (random-bounded-double draw a)
  (cond
    ((null? a) (draw))
    ((null? (cdr a))
     (let ((b (jolt-unbox-double (car a))))
       (unless (and (> b 0.0) (< b +inf.0))
         (throw-jvm 'IllegalArgumentException "bound must be finite and positive"))
       (let ((r (* (draw) b))) (if (>= r b) (sr-next-down b) r))))
    (else
     (let ((o (jolt-unbox-double (car a))) (b (jolt-unbox-double (cadr a))))
       (unless (and (finite? o) (finite? b) (< o b))
         (throw-jvm 'IllegalArgumentException "bound must be greater than origin"))
       (let* ((d (draw))
              (r (if (< (- b o) +inf.0)
                     (+ (* d (- b o)) o)
                     (let ((ho (* 0.5 o))) (* (+ (* d (- (* 0.5 b) ho)) ho) 2.0)))))
         (if (>= r b) (sr-next-down b) r))))))
(define (random-bounded-float draw a)
  (make-jfloat
    (cond
      ((null? a) (draw))
      ((null? (cdr a))
       (let ((b (flsingle (jolt-unbox-double (car a)))))
         (unless (and (> b 0.0) (< b +inf.0))
           (throw-jvm 'IllegalArgumentException "bound must be finite and positive"))
         (let ((r (flsingle (* (draw) b)))) (if (>= r b) (tlr-float-next-down b) r))))
      (else
       (let ((o (flsingle (jolt-unbox-double (car a))))
             (b (flsingle (jolt-unbox-double (cadr a)))))
         (unless (and (finite? o) (finite? b) (< o b))
           (throw-jvm 'IllegalArgumentException "bound must be greater than origin"))
         (let* ((d (draw))
                (diff (flsingle (- b o)))
                (r (if (< diff +inf.0)
                       (flsingle (+ (flsingle (* d diff)) o))
                       (let ((ho (flsingle (* 0.5 o))))
                         (flsingle (* (flsingle (+ (flsingle (* d (flsingle (- (flsingle (* 0.5 b)) ho)))) ho)) 2.0))))))
           (if (>= r b) (tlr-float-next-down b) r)))))))
(define (random-next-int-args self a)
  (let ((st (jhost-state self)))
    (cond
      ((null? a) (random-next-int st))
      ((pair? (cdr a)) (random-next-int-range random-next-int st (car a) (cadr a)))
      (else
        (let ((bound (sr-int-arg (car a))))
          (if (<= bound 0)
              (throw-jvm (quote IllegalArgumentException) "bound must be positive")
              (let ((m (- bound 1)))
                (if (fx=? (bitwise-and bound m) 0)
                    (->num (random-u32->s32
                             (bitwise-arithmetic-shift-right
                               (* bound (random-next 31 st)) 31)))
                    (let loop ((u (random-u32->s32 (random-next 31 st))))
                      (let ((r (modulo u bound)))
                        (if (random-overflow-lt0 u r bound)
                            (loop (random-u32->s32 (random-next 31 st)))
                            (->num r))))))))))))
(define (random-next-long-args self a)
  (let ((st (jhost-state self)))
    (cond
      ((null? a) (random-next-long st))
      ((null? (cdr a))
       (let ((b (sr-long-arg (car a))))
         (sr-check-bound b)
         (bounded-long random-next-long st 0 b)))
      (else
       (let ((o (sr-long-arg (car a))) (b (sr-long-arg (cadr a))))
         (sr-check-range o b)
         (bounded-long random-next-long st o b))))))
(register-host-methods! "random"
  (list
    (cons "setSeed" (lambda (self seed)
                      (let ((st (random-gaussian-state self)))
                        (vector-set! st 0 (random-init-seed (jnum->exact seed)))
                        (vector-set! st 1 #f)
                        jolt-nil)))
    (cons "nextGaussian"
          (case-lambda
            ((self) (random-next-gaussian-std self))
            ((self mean sd)
             (let ((m (jolt-unbox-double mean)) (s (jolt-unbox-double sd)))
               (when (< s 0.0)
                 (throw-jvm 'IllegalArgumentException "standard deviation must be non-negative"))
               (+ m (* s (random-next-gaussian-std self)))))))
    ;; nextBytes draws one nextInt() per FOUR bytes, taking them low-to-high — it
    ;; does not draw 8 bits per byte, which consumed the LCG four times as fast and
    ;; produced a different stream from the JVM's for the same seed. Elements are
    ;; signed bytes (the JVM's (byte)rnd cast).
    (cons "nextBytes" (lambda (self ba)
                        (let* ((n (ja-len ba)) (st (jhost-state self)))
                          (let loop ((i 0))
                            (when (fx<? i n)
                              (let inner ((rnd (random-u32->s32 (random-next 32 st)))
                                          (k (min (fx- n i) 4)) (i i))
                                (if (fx=? k 0) (loop i)
                                    (begin (ja-set! ba i (na-byte-of (bitwise-and rnd #xff)))
                                           (inner (bitwise-arithmetic-shift-right rnd 8)
                                                  (fx- k 1) (fx+ i 1)))))))
                          jolt-nil)))
    (cons "nextInt" (lambda (self . a) (random-next-int-args self a)))
    (cons "nextLong" (lambda (self . a) (random-next-long-args self a)))
    (cons "nextDouble" (lambda (self . a)
                         (let ((st (jhost-state self)))
                           (random-bounded-double (lambda () (random-next-double st)) a))))
    ;; 24 bits over 2^24, which a float holds exactly
    (cons "nextFloat" (lambda (self . a)
                        (let ((st (jhost-state self)))
                          (random-bounded-float (lambda () (random-next-float-raw st)) a))))
    (cons "nextBoolean" (lambda (self) (fx=? 1 (random-next 1 (jhost-state self)))))
    (cons "ints" (lambda (self . a) (tlr-stream 'int (lambda (r) (random-next-int-args self r)) a)))
    (cons "longs" (lambda (self . a) (tlr-stream 'long (lambda (r) (random-next-long-args self r)) a)))
    (cons "doubles" (lambda (self . a)
                      (let ((st (jhost-state self)))
                        (tlr-stream 'double (lambda (r) (random-bounded-double (lambda () (random-next-double st)) r)) a))))))

;; --- java.util.SplittableRandom ------------------------------------------------
;; SplitMix64, the JDK's algorithm step for step: a 64-bit seed advanced by an
;; odd gamma, each output a mix of the new seed. State is #(seed gamma) held as
;; unsigned 64-bit values; results come back as the JVM's signed long/int.
;; test.check's JavaUtilSplittableRandom is a port of this class, and its suite
;; checks the port against the real one draw for draw.
(define sr-mask64 #xFFFFFFFFFFFFFFFF)
(define sr-golden #x9e3779b97f4a7c15)
(define (sr-u64 x) (bitwise-and x sr-mask64))
(define (sr-s64 x) (let ((u (sr-u64 x))) (if (>= u #x8000000000000000) (- u #x10000000000000000) u)))
(define (sr-s32 x) (let ((u (bitwise-and x #xFFFFFFFF))) (if (>= u #x80000000) (- u #x100000000) u)))
(define (sr-xorshift z n) (bitwise-xor z (bitwise-arithmetic-shift-right z n)))
(define (sr-mix64 z)
  (let* ((z (sr-u64 (* (sr-xorshift z 30) #xbf58476d1ce4e5b9)))
         (z (sr-u64 (* (sr-xorshift z 27) #x94d049bb133111eb))))
    (sr-xorshift z 31)))
(define (sr-mix32 z)
  (let ((z (sr-u64 (* (sr-xorshift z 33) #x62a9d9ed799705f5))))
    (sr-s32 (bitwise-arithmetic-shift-right (sr-u64 (* (sr-xorshift z 28) #xcb24d0a5c88c35b3)) 32))))
(define (sr-mix-gamma z)
  (let* ((z (sr-u64 (* (sr-xorshift z 33) #xff51afd7ed558ccd)))
         (z (sr-u64 (* (sr-xorshift z 33) #xc4ceb9fe1a85ec53)))
         (z (bitwise-ior (sr-xorshift z 33) 1)))
    (if (< (bitwise-bit-count (sr-xorshift z 1)) 24)
        (bitwise-xor z #xaaaaaaaaaaaaaaaa)
        z)))
(define (make-splittable-random seed gamma)
  (make-jhost "splittable-random" (vector (sr-u64 seed) gamma)))
(define (sr-next-seed! st)
  (let ((s (sr-u64 (+ (vector-ref st 0) (vector-ref st 1)))))
    (vector-set! st 0 s)
    s))
(define (sr-next-long st) (sr-s64 (sr-mix64 (sr-next-seed! st))))
(define (sr-next-int st) (sr-mix32 (sr-next-seed! st)))
(define (sr-next-double st)
  (* (bitwise-arithmetic-shift-right (sr-mix64 (sr-next-seed! st)) 11) (expt 2.0 -53)))
;; An argument to a long or int parameter narrows the way reflective dispatch
;; narrows it on the JVM, through Number.longValue/intValue: an integer wraps to
;; the parameter's width and a double saturates (NaN is 0). So (.nextInt r
;; 3000000000) reaches the JDK as a negative bound and throws its "bound must be
;; positive", instead of drawing from a range no int can reach.
(define (sr-narrow x lo hi wrap)
  (if (flonum? x)
      (cond ((not (= x x)) 0)
            ((<= x (inexact lo)) lo)
            ((>= x (inexact hi)) hi)
            (else (exact (truncate x))))
      (wrap (exact (truncate x)))))
(define (sr-long-arg x)
  (sr-narrow x #x-8000000000000000 #x7FFFFFFFFFFFFFFF sr-s64))
(define (sr-int-arg x)
  (sr-narrow x #x-80000000 #x7FFFFFFF sr-s32))
;; Math.nextDown: the largest double below d, for a bounded nextDouble that
;; rounded up to its bound. Both zeros step to -Double/MIN_VALUE.
(define (sr-next-down d)
  (if (= d 0.0)
      -4.9406564584124654e-324
      (let ((bv (make-bytevector 8)))
        (bytevector-ieee-double-set! bv 0 d (endianness little))
        (let ((bits (bytevector-s64-ref bv 0 (endianness little))))
          (bytevector-s64-set! bv 0 (if (> d 0.0) (- bits 1) (+ bits 1)) (endianness little))
          (bytevector-ieee-double-ref bv 0 (endianness little))))))
;; RandomSupport.boundedNextLong / boundedNextInt: rejection sampling written with
;; the JVM's wrapping arithmetic, so the draws consumed match the JDK's.
(define (bounded-long next st origin bound)
  (let ((r (next st)))
    (let* ((n (sr-s64 (- bound origin))) (m (sr-s64 (- n 1))))
      (cond
        ((= 0 (bitwise-and n m)) (sr-s64 (+ (bitwise-and r m) origin)))
        ((> n 0)
         (let loop ((u (bitwise-arithmetic-shift-right (sr-u64 r) 1)))
           (let ((r (remainder u n)))
             (if (< (sr-s64 (- (+ u m) r)) 0)
                 (loop (bitwise-arithmetic-shift-right (sr-u64 (next st)) 1))
                 (sr-s64 (+ r origin))))))
        (else
         (let loop ((r r))
           (if (or (< r origin) (>= r bound)) (loop (next st)) r)))))))
(define (sr-bounded-long st origin bound) (bounded-long sr-next-long st origin bound))
;; NEXT is the generator's nextInt() over ST.
(define (bounded-int next st origin bound)
  (let ((r (next st)))
    (let* ((n (sr-s32 (- bound origin))) (m (sr-s32 (- n 1))))
      (cond
        ((= 0 (bitwise-and n m)) (sr-s32 (+ (bitwise-and r m) origin)))
        ((> n 0)
         (let loop ((u (bitwise-arithmetic-shift-right (bitwise-and r #xFFFFFFFF) 1)))
           (let ((r (remainder u n)))
             (if (< (sr-s32 (- (+ u m) r)) 0)
                 (loop (bitwise-arithmetic-shift-right (bitwise-and (next st) #xFFFFFFFF) 1))
                 (sr-s32 (+ r origin))))))
        (else
         (let loop ((r r))
           (if (or (< r origin) (>= r bound)) (loop (next st)) r)))))))
(define (sr-bounded-int st origin bound) (bounded-int sr-next-int st origin bound))
(define (sr-check-bound bound)
  (unless (> bound 0) (throw-jvm 'IllegalArgumentException "bound must be positive")))
(define (sr-check-range origin bound)
  (unless (< origin bound) (throw-jvm 'IllegalArgumentException "bound must be greater than origin")))

(for-each
  (lambda (nm)
    (register-class-ctor! nm
      (lambda args
        (if (pair? args)
            (make-splittable-random (sr-long-arg (car args)) sr-golden)
            ;; the JDK seeds a no-arg instance from a shared generator; jolt-random
            ;; is seeded per process and per thread, which serves the same purpose
            (let ((s (jolt-random #x10000000000000000)))
              (make-splittable-random (sr-mix64 s) (sr-mix-gamma (sr-u64 (+ s sr-golden)))))))))
  '("SplittableRandom" "java.util.SplittableRandom"))
(register-host-methods! "splittable-random"
  (list
    (cons "split" (lambda (self)
                    (let* ((st (jhost-state self))
                           (seed (sr-next-long st)))
                      (make-splittable-random seed (sr-mix-gamma (sr-next-seed! st))))))
    (cons "nextLong" (lambda (self . a)
                       (let ((st (jhost-state self)))
                         (cond
                           ((null? a) (sr-next-long st))
                           ((null? (cdr a))
                            (let ((b (sr-long-arg (car a))))
                              (sr-check-bound b)
                              (sr-bounded-long st 0 b)))
                           (else
                            (let ((o (sr-long-arg (car a))) (b (sr-long-arg (cadr a))))
                              (sr-check-range o b)
                              (sr-bounded-long st o b)))))))
    (cons "nextInt" (lambda (self . a)
                      (let ((st (jhost-state self)))
                        (cond
                          ((null? a) (sr-next-int st))
                          ((null? (cdr a))
                           (let ((b (sr-int-arg (car a))))
                             (sr-check-bound b)
                             (sr-bounded-int st 0 b)))
                          (else
                           (let ((o (sr-int-arg (car a))) (b (sr-int-arg (cadr a))))
                             (sr-check-range o b)
                             (sr-bounded-int st o b)))))))
    (cons "nextDouble" (lambda (self . a)
                         (let ((st (jhost-state self)))
                           (cond
                             ((null? a) (sr-next-double st))
                             ((null? (cdr a))
                              (let ((b (jolt-unbox-double (car a))))
                                (unless (and (> b 0.0) (< b +inf.0))
                                  (throw-jvm 'IllegalArgumentException "bound must be finite and positive"))
                                (let ((r (* (sr-next-double st) b)))
                                  (if (>= r b) (sr-next-down b) r))))
                             (else
                              ;; RandomSupport.checkRange + boundedNextDouble: both
                              ;; ends finite, and a span that overflows to Infinity
                              ;; is drawn at half scale and doubled back
                              (let ((o (jolt-unbox-double (car a))) (b (jolt-unbox-double (cadr a))))
                                (unless (and (finite? o) (finite? b) (< o b))
                                  (throw-jvm 'IllegalArgumentException "bound must be greater than origin"))
                                (let* ((d (sr-next-double st))
                                       (r (if (< (- b o) +inf.0)
                                              (+ (* d (- b o)) o)
                                              (let ((ho (* 0.5 o)))
                                                (* (+ (* d (- (* 0.5 b) ho)) ho) 2.0)))))
                                  (if (>= r b) (sr-next-down b) r))))))))
    (cons "nextBoolean" (lambda (self) (< (sr-next-int (jhost-state self)) 0)))))

;; --- java.util.concurrent.ThreadLocalRandom ------------------------------------
;; One shared instance, as on the JDK, whose draws come from the calling thread's
;; own SplitMix64 state (the generator above), seeded on the thread's first draw.
;; Bounded draws go through the same RandomSupport rejection sampling as
;; SplittableRandom, in exact integers, so a nextLong range past 2^53 is drawn
;; exactly. setSeed is UnsupportedOperationException, as on the JDK.
;; The state is among the running thread's or fiber's ThreadLocals (tl-entry), under a key
;; of its own, NOT in a thread parameter: a forked thread inherits a parameter's value, so
;; a thread started after its parent drew would share the parent's state vector and both
;; would advance it unsynchronized.
(define tlr-state-key (list 'tlr-state))
(define (tlr-st)
  (let ((e (tl-entry #f tlr-state-key)))
    (when (eq? (cdr e) tl-unset)
      (let ((s (jolt-random #x10000000000000000)))
        (set-cdr! e (vector (sr-u64 (sr-mix64 s)) (sr-mix-gamma (sr-u64 (+ s sr-golden)))))))
    (cdr e)))
(define tlr-instance (make-jhost "thread-local-random" #f))
;; Math.nextDown for a float
(define (tlr-float-next-down f)
  (if (= f 0.0)
      (- (expt 2.0 -149))
      (let ((bv (make-bytevector 4)))
        (bytevector-ieee-single-set! bv 0 f (endianness little))
        (let ((bits (bytevector-s32-ref bv 0 (endianness little))))
          (bytevector-s32-set! bv 0 (if (> f 0.0) (- bits 1) (+ bits 1)) (endianness little))
          (bytevector-ieee-single-ref bv 0 (endianness little))))))
(define (tlr-next-float st)
  (* (bitwise-arithmetic-shift-right (bitwise-and (sr-next-int st) #xFFFFFFFF) 8) (expt 2.0 -24)))
;; the polar method over the thread's doubles: one value per call
(define (tlr-next-gaussian st)
  (let loop ()
    (let* ((v1 (- (* 2.0 (sr-next-double st)) 1.0))
           (v2 (- (* 2.0 (sr-next-double st)) 1.0))
           (s (+ (* v1 v1) (* v2 v2))))
      (if (or (>= s 1.0) (= s 0.0))
          (loop)
          (* v1 (sqrt (/ (* -2.0 (log s)) s)))))))
(define (tlr-stream kind draw args)
  ;; ints/longs/doubles: () unlimited, (size), (origin bound), (size origin bound)
  (let* ((cls (case kind
                ((int) "java.util.stream.IntStream")
                ((long) "java.util.stream.LongStream")
                (else "java.util.stream.DoubleStream")))
         (n (length args))
         (size (and (odd? n) (sr-long-arg (car args))))
         (range (cond ((= n 2) args) ((= n 3) (cdr args)) (else '()))))
    (when (and size (< size 0))
      (throw-jvm 'IllegalArgumentException "size must be non-negative"))
    (unless (null? range)
      ;; validate range when the stream is made without consuming an RNG draw
      (case kind
        ((int) (sr-check-range (sr-int-arg (car range)) (sr-int-arg (cadr range))))
        ((long) (sr-check-range (sr-long-arg (car range)) (sr-long-arg (cadr range))))
        (else
         (let ((o (jolt-unbox-double (car range))) (b (jolt-unbox-double (cadr range))))
           (unless (and (finite? o) (finite? b) (< o b))
             (throw-jvm 'IllegalArgumentException "bound must be greater than origin"))))))
    (let ((s (host-static-call cls "generate" (lambda () (draw range)))))
      (if size (record-method-dispatch s "limit" (list->cseq (list size))) s))))
(define (tlr-next-int . a)
  (let ((st (tlr-st)))
    (cond ((null? a) (sr-next-int st))
          ((null? (cdr a)) (let ((b (sr-int-arg (car a)))) (sr-check-bound b) (sr-bounded-int st 0 b)))
          (else (let ((o (sr-int-arg (car a))) (b (sr-int-arg (cadr a))))
                  (sr-check-range o b) (sr-bounded-int st o b))))))
(define (tlr-next-long . a)
  (let ((st (tlr-st)))
    (cond ((null? a) (sr-next-long st))
          ((null? (cdr a)) (let ((b (sr-long-arg (car a)))) (sr-check-bound b) (sr-bounded-long st 0 b)))
          (else (let ((o (sr-long-arg (car a))) (b (sr-long-arg (cadr a))))
                  (sr-check-range o b) (sr-bounded-long st o b))))))
(define (tlr-next-double . a)
  (let ((st (tlr-st)))
    (cond
      ((null? a) (sr-next-double st))
      ((null? (cdr a))
       (let ((b (jolt-unbox-double (car a))))
         (unless (and (> b 0.0) (< b +inf.0))
           (throw-jvm 'IllegalArgumentException "bound must be finite and positive"))
         (let ((r (* (sr-next-double st) b))) (if (>= r b) (sr-next-down b) r))))
      (else
       (let ((o (jolt-unbox-double (car a))) (b (jolt-unbox-double (cadr a))))
         (unless (and (finite? o) (finite? b) (< o b))
           (throw-jvm 'IllegalArgumentException "bound must be greater than origin"))
         (let* ((d (sr-next-double st))
                (r (if (< (- b o) +inf.0)
                       (+ (* d (- b o)) o)
                       (let ((ho (* 0.5 o))) (* (+ (* d (- (* 0.5 b) ho)) ho) 2.0)))))
           (if (>= r b) (sr-next-down b) r)))))))
(register-class-statics! "java.util.concurrent.ThreadLocalRandom"
  (list (cons "current" (lambda () tlr-instance))))
(register-host-methods! "thread-local-random"
  (list
    (cons "nextInt" (lambda (self . a) (apply tlr-next-int a)))
    (cons "nextLong" (lambda (self . a) (apply tlr-next-long a)))
    (cons "nextDouble" (lambda (self . a) (apply tlr-next-double a)))
    (cons "nextBoolean" (lambda (self) (< (sr-next-int (tlr-st)) 0)))
    (cons "nextFloat"
          (lambda (self . a)
            (let ((st (tlr-st)))
              (make-jfloat
                (cond
                  ((null? a) (tlr-next-float st))
                  ((null? (cdr a))
                   (let ((b (flsingle (jolt-unbox-double (car a)))))
                     (unless (and (> b 0.0) (< b +inf.0))
                       (throw-jvm 'IllegalArgumentException "bound must be finite and positive"))
                     (let ((r (flsingle (* (tlr-next-float st) b))))
                       (if (>= r b) (tlr-float-next-down b) r))))
                  (else
                   (let ((o (flsingle (jolt-unbox-double (car a))))
                         (b (flsingle (jolt-unbox-double (cadr a)))))
                     (unless (and (finite? o) (finite? b) (< o b))
                       (throw-jvm 'IllegalArgumentException "bound must be greater than origin"))
                     (let ((r (flsingle (+ (flsingle (* (tlr-next-float st) (flsingle (- b o)))) o))))
                       (if (>= r b) (tlr-float-next-down b) r)))))))))
    (cons "nextGaussian"
          (lambda (self . a)
            (let ((g (tlr-next-gaussian (tlr-st))))
              (if (null? a)
                  g
                  (let ((mean (jolt-unbox-double (car a))) (sd (jolt-unbox-double (cadr a))))
                    (when (< sd 0.0)
                      (throw-jvm 'IllegalArgumentException "standard deviation must be non-negative"))
                    (+ mean (* sd g)))))))
    (cons "nextBytes"
          (lambda (self ba)
            (let ((n (ja-len ba)) (st (tlr-st)))
              (let loop ((i 0))
                (when (fx<? i n)
                  (let inner ((rnd (sr-next-int st)) (k (min (fx- n i) 4)) (i i))
                    (if (fx=? k 0) (loop i)
                        (begin (ja-set! ba i (na-byte-of (bitwise-and rnd #xff)))
                               (inner (bitwise-arithmetic-shift-right rnd 8) (fx- k 1) (fx+ i 1)))))))
              jolt-nil)))
    (cons "ints" (lambda (self . a) (tlr-stream 'int (lambda (r) (apply tlr-next-int r)) a)))
    (cons "longs" (lambda (self . a) (tlr-stream 'long (lambda (r) (apply tlr-next-long r)) a)))
    (cons "doubles" (lambda (self . a) (tlr-stream 'double (lambda (r) (apply tlr-next-double r)) a)))
    (cons "setSeed" (lambda (self seed) (throw-jvm 'UnsupportedOperationException jolt-nil)))))

;; --- java.security.SecureRandom ----------------------------------------------
;; Every draw comes straight from the OS CSPRNG (jolt-random-bytes), so there is
;; no seed and no internal state to carry: unlike java.util.Random above, two
;; instances are not distinguishable and none of this is reproducible. That is
;; the contract — SecureRandom promises unpredictability, and the JVM explicitly
;; does not promise a repeatable stream for a given seed.
(define (sr-uint n)
  (let ((bv (jolt-random-bytes n)))
    (let loop ((i 0) (acc 0))
      (if (fx=? i n) acc (loop (fx+ i 1) (+ (* acc 256) (bytevector-u8-ref bv i)))))))

(define (secure-next-int st) (random-u32->s32 (sr-uint 4)))
(define (sr-next-int-bound bound)
  (if (<= bound 0)
      (throw-jvm (quote IllegalArgumentException) "bound must be positive")
      ;; Rejection sampling, not a bare modulo: taking (mod u bound) over a range
      ;; that is not a multiple of bound makes the low residues more likely, which
      ;; is a real bias in something callers reach for to pick tokens and salts.
      (let loop ()
        (let* ((u (bitwise-and (sr-uint 4) #x7fffffff))
               (r (modulo u bound)))
          (if (<= (- u r) (- 2147483648 bound)) (->num r) (loop))))))

;; (SecureRandom. seed) is accepted and the seed ignored: the JVM's seeded ctor
;; SUPPLEMENTS entropy rather than replacing it, so ignoring it cannot make the
;; output weaker than the caller asked for. Every algorithm the JDK has reads the
;; OS source here; a SecureRandom's state is the name it was asked for.
(define (sr-make algorithm) (make-jhost "securerandom" algorithm))
(define (sr-windows?) (eq? (sa-os-family) 'windows))
(define (sr-new . args) (sr-make (if (sr-windows?) "DRBG" "NativePRNG")))
(define (sr-strong) (sr-make (if (sr-windows?) "Windows-PRNG" "NativePRNGBlocking")))
;; (algorithm provider toString), in the JDK of this OS
(define (sr-algorithms)
  (append '(("DRBG" "SUN" "Hash_DRBG,SHA-256,128,reseed_only") ("SHA1PRNG" "SUN" "SecureRandom"))
          (if (sr-windows?)
              '(("Windows-PRNG" "SunMSCAPI" "PRNG"))
              '(("NativePRNG" "SUN" "NativePRNG") ("NativePRNGBlocking" "SUN" "Blocking")
                ("NativePRNGNonBlocking" "SUN" "NonBlocking")))))
(define (sr-algorithm name)                    ; its row, or #f: a name has no case
  (find (lambda (a) (string-ci=? (car a) name)) (sr-algorithms)))
;; getInstance(algorithm [, provider]); a provider's name does have a case
(define sr-get-instance
  (let ((no-algorithm (lambda msg (throw-exc "java.security.NoSuchAlgorithmException" (apply string-append msg))))
        (check-name (lambda (name)
                      (when (jolt-nil? name) (throw-jvm 'NullPointerException "null algorithm name"))
                      (jolt-checkcast "java.lang.String" name))))
    (case-lambda
      ((name)
       (check-name name)
       (unless (sr-algorithm name) (no-algorithm name " SecureRandom not available"))
       (sr-make name))
      ((name provider)
       (check-name name)
       (when (or (jolt-nil? provider) (equal? provider ""))
         (throw-jvm 'IllegalArgumentException "missing provider"))
       (jolt-checkcast "java.lang.String" provider)
       (unless (exists (lambda (a) (string=? (cadr a) provider)) (sr-algorithms))
         (throw-exc "java.security.NoSuchProviderException" (string-append "no such provider: " provider)))
       (let ((a (sr-algorithm name)))
         (unless (and a (string=? (cadr a) provider))
           (no-algorithm "no such algorithm: " name " for provider " provider)))
       (sr-make name)))))
;; Both spellings share one member table: a fresh closure per spelling
;; re-registers the member with a different value, and JOLT_DEBUG then reports the
;; runtime's own boot as registry drift.
(for-each
  (lambda (nm)
    (register-class-ctor! nm sr-new)
    (register-class-statics! nm
      (list (cons "getInstance" sr-get-instance)
            (cons "getInstanceStrong" sr-strong))))
  '("SecureRandom" "java.security.SecureRandom"))

(define (make-security-provider name version info)
  (make-jhost "security-provider" (vector name version info)))
(register-host-methods! "security-provider"
  (list
    (cons "getName" (lambda (self) (vector-ref (jhost-state self) 0)))
    (cons "getVersionStr" (lambda (self) (vector-ref (jhost-state self) 1)))
    (cons "getVersion" (lambda (self) (string->number (vector-ref (jhost-state self) 1))))
    (cons "getInfo" (lambda (self) (vector-ref (jhost-state self) 2)))
    (cons "get" (lambda (self k) jolt-nil))
    (cons "getProperty" (case-lambda ((self k) jolt-nil) ((self k d) d)))
    (cons "size" (lambda (self) 0))
    (cons "isEmpty" (lambda (self) #t))
    (cons "toString" (lambda (self)
                       (string-append (vector-ref (jhost-state self) 0) " version "
                                      (vector-ref (jhost-state self) 1))))))
(define sr-sun-provider (make-security-provider "SUN" "21" "SUN (DSA key/parameter generation; DSA signing; SHA-1, MD5 digests; SecureRandom)"))
(define sr-mscapi-provider (make-security-provider "SunMSCAPI" "21" "Sun's Microsoft Crypto API provider"))
(register-jutil-coll! "security-provider" 'map (lambda (self) '()))
(register-get-arm-last! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "security-provider")))
                        (lambda (x k d) d))
(register-host-methods! "securerandom"
  (list
    (cons "getAlgorithm" (lambda (self) (jhost-state self)))
    (cons "getProvider" (lambda (self)
                          (let ((row (sr-algorithm (jhost-state self))))
                            (if (and row (string=? (cadr row) "SunMSCAPI"))
                                sr-mscapi-provider
                                sr-sun-provider))))
    (cons "toString" (lambda (self) (caddr (sr-algorithm (jhost-state self)))))
    (cons "nextBytes" (lambda (self ba)
                        (let ((n (ja-len ba)))
                          (ja-bv->bytes! (jolt-random-bytes n) 0 ba 0 n)
                          jolt-nil)))
    (cons "nextInt" (lambda (self . a)
                      (cond ((null? a) (secure-next-int #f))
                            ((null? (cdr a)) (sr-next-int-bound (sr-int-arg (car a))))
                            (else (random-next-int-range secure-next-int #f (car a) (cadr a))))))
    (cons "nextLong" (lambda (self)
                       (let ((u (sr-uint 8)))
                         (->num (if (>= u #x8000000000000000) (- u #x10000000000000000) u)))))
    (cons "nextDouble" (lambda (self)
                         (* (bitwise-and (sr-uint 7) (- (expt 2 53) 1)) (/ 1.0 (expt 2 53)))))
    (cons "nextFloat" (lambda (self)
                        (make-jfloat (/ (bitwise-and (sr-uint 3) (- (expt 2 24) 1))
                                        (exact->inexact (expt 2 24))))))
    (cons "nextBoolean" (lambda (self) (fx=? 1 (bitwise-and (sr-uint 1) 1))))
    (cons "generateSeed" (lambda (self n)
                           (na-bv->bytearray (jolt-random-bytes (exact (truncate n))))))
    ;; setSeed supplements on the JVM and never replaces; with an OS source there
    ;; is nothing to supplement, so it is a no-op rather than a weakening.
    (cons "setSeed" (lambda (self . _) jolt-nil))))

;; --- java.util.Optional -----------------------------------------------------
;; Returned by getters across java.time / java.net.http (e.g. HttpRequest.timeout,
;; HttpClient.connectTimeout). Value-equal so (= (Optional/of x) (Optional/of x)).
(define (jt-optional present? value) (make-jhost "optional" (vector present? value)))
(define jt-optional-empty (jt-optional #f jolt-nil))
(define-jhost-tag-pred (opt? t) (string=? t "optional"))
(define (opt-present? o) (vector-ref (jhost-state o) 0))
(define (opt-value o) (vector-ref (jhost-state o) 1))
(let ((statics (list (cons "of" (lambda (v) (if (jolt-nil? v) (throw-jvm 'NullPointerException "Optional.of(null)") (jt-optional #t v))))
                     (cons "ofNullable" (lambda (v) (if (jolt-nil? v) jt-optional-empty (jt-optional #t v))))
                     (cons "empty" (lambda _ jt-optional-empty)))))
  (register-class-statics! "Optional" statics)
  (register-class-statics! "java.util.Optional" statics))
(register-host-methods! "optional"
  (list (cons "isPresent" (lambda (o) (opt-present? o)))
        (cons "isEmpty" (lambda (o) (not (opt-present? o))))
        (cons "get" (lambda (o) (if (opt-present? o) (opt-value o) (throw-jvm 'NoSuchElementException "No value present"))))
        (cons "orElse" (lambda (o d) (if (opt-present? o) (opt-value o) d)))
        (cons "orElseGet" (lambda (o f) (if (opt-present? o) (opt-value o) (jolt-fi-call f "get"))))
        (cons "ifPresent" (lambda (o f) (when (opt-present? o) (jolt-fi-call f "accept" (opt-value o))) jolt-nil))
        (cons "equals" (lambda (o x) (jolt=2 o x)))
        (cons "hashCode" (lambda (o) (opt-hashcode o)))
        (cons "toString" (lambda (o) (if (opt-present? o)
                                         (string-append "Optional[" (jolt-str-piece (opt-value o)) "]")
                                         "Optional.empty")))))
(register-eq-arm! (lambda (a b) (or (opt? a) (opt? b)))
                  (lambda (a b) (and (opt? a) (opt? b) (eq? (opt-present? a) (opt-present? b))
                                     (or (not (opt-present? a)) (objects-equals? (opt-value a) (opt-value b))))))
;; Optional.equals is the values' .equals (1.0 and (float 1.0) differ, where =
;; would call them equal), and Optional.hashCode is its value's hashCode, 0 when
;; empty — the pair agrees, as = and hash have to.
(define (opt-hashcode o) (if (opt-present? o) (i32 (jolt-java-hashcode (opt-value o))) 0))
(register-hash-arm! opt? opt-hashcode)

;; --- java.util.OptionalDouble -----------------------------------------------
(define (jt-optional-double present? val) (make-jhost "optional-double" (vector present? val)))
(define jt-optional-double-empty (jt-optional-double #f 0.0))
(define-jhost-tag-pred (opt-double? t) (string=? t "optional-double"))
(define (opt-double-present? o) (vector-ref (jhost-state o) 0))
(define (opt-double-value o) (vector-ref (jhost-state o) 1))
(let ((statics (list (cons "of" (lambda (v) (jt-optional-double #t (jolt-unbox-double v))))
                     (cons "empty" (lambda () jt-optional-double-empty)))))
  (register-class-statics! "OptionalDouble" statics)
  (register-class-statics! "java.util.OptionalDouble" statics))
(register-host-methods! "optional-double"
  (list (cons "isPresent" opt-double-present?)
        (cons "isEmpty" (lambda (o) (not (opt-double-present? o))))
        (cons "getAsDouble" (lambda (o) (if (opt-double-present? o) (opt-double-value o)
                                            (throw-jvm 'NoSuchElementException "No value present"))))
        (cons "orElse" (lambda (o d) (if (opt-double-present? o) (opt-double-value o) (jolt-unbox-double d))))
        (cons "orElseGet" (lambda (o f) (if (opt-double-present? o) (opt-double-value o)
                                            (jolt-unbox-double (jolt-fi-call f "getAsDouble")))))
        (cons "orElseThrow"
              (case-lambda
                ((o) (if (opt-double-present? o) (opt-double-value o)
                         (throw-jvm 'NoSuchElementException "No value present")))
                ((o f) (if (opt-double-present? o) (opt-double-value o)
                           (let ((e (jolt-fi-call f "get")))
                             (when (jolt-nil? e) (throw-jvm 'NullPointerException jolt-nil))
                             (jolt-throw e))))))
        (cons "ifPresent" (lambda (o f)
                            (when (opt-double-present? o) (jolt-fi-call f "accept" (opt-double-value o)))
                            jolt-nil))
        (cons "ifPresentOrElse" (lambda (o f empty-act)
                                  (if (opt-double-present? o)
                                      (jolt-fi-call f "accept" (opt-double-value o))
                                      (jolt-fi-call empty-act "run"))
                                  jolt-nil))
        (cons "stream" (lambda (o)
                         (if (opt-double-present? o)
                             (host-static-call "java.util.stream.DoubleStream" "of" (opt-double-value o))
                             (host-static-call "java.util.stream.DoubleStream" "empty"))))
        (cons "equals" (lambda (o x) (jolt=2 o x)))
        (cons "hashCode" (lambda (o) (opt-double-hashcode o)))
        (cons "toString" (lambda (o) (if (opt-double-present? o)
                                         (string-append "OptionalDouble[" (jolt-str-piece (opt-double-value o)) "]")
                                         "OptionalDouble.empty")))))
(register-eq-arm! (lambda (a b) (or (opt-double? a) (opt-double? b)))
                  (lambda (a b) (and (opt-double? a) (opt-double? b)
                                     (eq? (opt-double-present? a) (opt-double-present? b))
                                     (or (not (opt-double-present? a))
                                         (= (jolt-double-compare (opt-double-value a) (opt-double-value b)) 0)))))
(define (opt-double-hashcode o)
  (if (opt-double-present? o) (i32 (jolt-java-hashcode (opt-double-value o))) 0))
(register-hash-arm! opt-double? opt-double-hashcode)

;; class hierarchy lives in class-hierarchy.ss (jvm-class-parents).
;; fn classes (ns$name) inherit AFunction (handled by jch-direct-supers).

;; (instance? Class e) on a throwable tagged-table carrying a JVM :class matches the
;; carried class or any of its ancestors, so a library's (catch UnknownHostException
;; e …) / (catch IOException e …) matches the ex-info envelope it threw. jch-isa?
;; decides: a simple name matches by segment, a qualified one only by its full name,
;; so a record named IOException is not java.io.IOException. Mirrors the (class e)
;; arm (host-table.ss) for catch dispatch, which lowers to (instance? C e).
;; Non-match returns 'pass so other arms still run.
(register-instance-check-arm!
  (lambda (type-sym val)
    (let ((cls (and (htable? val) (htable-str-ref val "class" #f))))
      (if (and (string? cls) (jch-isa? cls (symbol-t-name type-sym)))
          #t
          'pass))))

;; ---- (class x) for host-shim values ------------------------------------------
;; jhost-backed shims report their JVM class instead of falling through to the
;; opaque :object rendering, so class-driven dispatch (and type-classification
;; libraries reading (type x)) see the real name.
;; jhost value class names derive from the single jhost-tag->fqn registry
;; (class-hierarchy.ss) — one row per shim tag, shared with value-host-tags and
;; the instance? arm below so all three stay in agreement.
(register-class-arm!
  (lambda (x) (and (jhost? x) (jhost-fqn (jhost-tag x)) #t))
  (lambda (x) (jhost-fqn (jhost-tag x))))
;; An iterator is a seq walked by hasNext/next, which is what
;; clojure.lang.SeqIterator is; the JVM's per-collection inner classes
;; (PersistentVector$2) have no counterpart in jolt's single representation.
;; Without a row here (class it) leaked the :object taxonomy keyword and
;; (instance? java.util.Iterator it) was false — value-host-tags reads the
;; class arms, so this one row answers class, instance? and protocol dispatch.
(register-class-arm! jiterator? (lambda (x) "clojure.lang.SeqIterator"))
;; sorted collections and transients report their JVM classes. jolt's one
;; transient-map representation reports TransientHashMap (the JVM also has
;; PersistentArrayMap$TransientArrayMap for small maps).
(register-class-arm! htable-sorted-map? (lambda (x) "clojure.lang.PersistentTreeMap"))
(register-class-arm! htable-sorted-set? (lambda (x) "clojure.lang.PersistentTreeSet"))
(register-class-arm!
  (lambda (x) (and (jolt-transient? x) #t))
  transient-class-name)
;; instance? for these shims derives from the class graph: the value's class name
;; (jhost-fqn) walked through jch-isa? answers interface questions —
;; (instance? java.util.List an-ArrayList), Deque/Queue/Collection/Iterable chains.
;; Widening only: an unknown pairing passes to the other arms, never denies.
(register-instance-check-arm!
  (lambda (type-sym val)
    (if (and (jhost? val) (symbol-t? type-sym))
        (let ((fqn (jhost-fqn (jhost-tag val))))
          (if fqn
              (let* ((tname (symbol-t-name type-sym))
                     (q (or (resolve-class-hint tname) tname)))
                (if (jch-isa? fqn q) #t 'pass))
              'pass))
        'pass)))
;; count over the mutable collection shims, like RT.count over a java.util
;; Collection/Map on the JVM. Each shim registers a count arm (the hashmap arm
;; is registered with its get/contains arms above); jolt-count walks the arms
;; newest-first for jhost values, so these replace an earlier set!-wrap of
;; jolt-count that duplicated the hashmap arm.
(register-count-arm! al-family? (lambda (c) (al-cnt c)))
(register-count-arm! hs-hashset? (lambda (c) (hashtable-size (hm-tbl c))))
;; contains? on a java.util.Set is Set.contains (RT.contains)
(register-contains-arm! hs-hashset? (lambda (c k) (if (hashtable-contains? (hm-tbl c) k) #t #f)))
;; (seq a-HashMap) walks its entrySet, like RT.seqFrom over a java.util.Map: the
;; map's own entries in the map's own order (hm-seq-entries)
(register-seq-arm! hm-hashmap? (lambda (x) (jutil-ff-seq x (hm-seq-entries x))))
;; Which shims are Iterable (seqable?) is the java.util registry's answer
;; (jutil-colls.ss jhost-seqable-shim?): every shim above registers there.
;; a reader-conditional value reports its JVM class, not its tagged-map backing.
(define (reader-conditional-value? x)
  (jolt-reader-conditional-record? x))
(register-class-arm! reader-conditional-value? (lambda (x) "clojure.lang.ReaderConditional"))
;; so does a tagged literal
(register-class-arm! jtagged? (lambda (x) "clojure.lang.TaggedLiteral"))
;; a multimethod reports its JVM class.
(register-class-arm! (lambda (x) (jolt-multifn? x)) (lambda (x) "clojure.lang.MultiFn"))
;; …and answers its public constructor, MultiFn(String, IFn, Object,
;; IPersistentMap). `defmulti` and `defprotocol` written in jolt never reach it —
;; they expand to defmulti-setup / make-protocol, which build the value directly —
;; but code that constructs a multimethod REFLECTIVELY spells it this way, and
;; that is not a corner case: sci.impl.multimethods/multi-fn-impl is
;; (new clojure.lang.MultiFn name dispatch-fn default hierarchy), and SCI's
;; defprotocol expands to defmulti, so without this constructor no SCI context
;; could define a protocol at all ("No matching ctor found for class
;; clojure.lang.MultiFn"). The hierarchy argument is an IRef on the JVM, deref'd
;; per dispatch (SCI passes #'clojure.core/global-hierarchy); nil means the
;; global hierarchy, which is how the multifn record spells "none of my own".
(let ((multifn-ctor
       (lambda (name dispatch default hierarchy)
         (make-multifn (jolt-str-piece name) dispatch default
                       (if (jolt-nil? hierarchy) #f hierarchy)))))
  (register-class-ctor! "MultiFn" multifn-ctor)
  (register-class-ctor! "clojure.lang.MultiFn" multifn-ctor))
;; exact-own-class fallback: (instance? C x) is true when C names x's own class —
;; covers checks against a captured (class y) value (transient classes, MultiFn)
;; that no interface arm models. Widening only. The class's ANCESTRY needs no
;; arm of its own: the interface arm above reads value-host-tags, which derives
;; from the class graph for every value whose class arm names a modeled class,
;; so a multimethod is an AFn and a transient is Counted the moment the graph
;; says so. (An ancestry walk here, ahead of the base, was measured at 1.26x on
;; an (instance? IPersistentMap a-vector) miss — the value's class name is the
;; expensive part, and this arm already pays it once.)
(register-instance-check-arm!
  (lambda (type-sym val)
    (if (symbol-t? type-sym)
        (let* ((tn (symbol-t-name type-sym))
               (q (or (resolve-class-hint tn) tn))
               (cn (jolt-class-name val)))
          (if (and (string? cn) (string=? cn q)) #t 'pass))
        'pass)))
;; (instance? Class x) / (instance? java.lang.Class x): a jclass value IS a Class
(register-instance-check-arm!
  (lambda (type-sym val)
    (let ((tn (symbol-t-name type-sym)))
      (if (member tn '("Class" "java.lang.Class"))
          (jclass? val)
          'pass))))
;; nth over the java.util List shims and a StringBuilder, as RT.nthFrom reads
;; them once the index is cast to an int: a CharSequence by charAt, a RandomAccess
;; List by its own get, which refuses an index past its end in its own words.
;; Anything else, a List that is not RandomAccess (a LinkedList, a view of one)
;; included, is the base nth's to refuse. Whether a shim is a RandomAccess List is
;; the kind it registered with (jutil-colls.ss), so a List shim loaded later needs
;; nothing here.
;; This stays a set!-wrap of jolt-nth rather than a registered arm: unlike
;; jolt-count (which has a register-count-arm! registry), jolt-nth is an inline
;; case-lambda with no nth-arm registry. See the note by register-count-arm! in
;; collections.ss — jolt-nth's migration to an arm registry is deferred until it
;; gets its own bench guard.
(define %shim-nth jolt-nth)
;; jolt's own kinds go straight to the base nth: every nth the runtime makes --
;; a vector called as a fn, PersistentList/create, a destructure's fallback --
;; comes through here, and the shims' type tests were most of its cost for a
;; vector.
(define-syntax shim-nth-native?
  (syntax-rules () ((_ c) (or (pvec? c) (string? c) (cseq? c) (jolt-nil? c)))))
(define (ralist? coll) (eq? (jutil-coll-kind coll) 'ralist))
(define (ralist-idx i0) (let ((i (->idx i0))) (index-int-check! i) i))
(define ralist-get-site (jolt-host-site-make))
(define (ralist-ref coll i)
  (if (al-family? coll)
      (begin (al-check-index! coll i) (al-ref coll i))
      (jolt-host-site-call1 ralist-get-site coll "get" (->num i))))
(set! jolt-nth
  (case-lambda
    ((coll i) (cond ((shim-nth-native? coll) (%shim-nth coll i))
                    ((ralist? coll) (ralist-ref coll (ralist-idx i)))
                    ((sb-jhost? coll) (%shim-nth (sb-str* coll) i))
                    (else (%shim-nth coll i))))
    ((coll i d) (cond ((shim-nth-native? coll) (%shim-nth coll i d))
                      ((ralist? coll)
                       (let ((i (ralist-idx i)))
                         (if (and (fx>=? i 0) (fx<? i (jolt-count coll))) (ralist-ref coll i) d)))
                      ((sb-jhost? coll) (%shim-nth (sb-str* coll) i d))
                      (else (%shim-nth coll i d))))))
(def-var! "clojure.core" "nth" jolt-nth)

;; --- java.nio.charset ---------------------------------------------------------
;; Charset as a jhost "charset" over #(canonical-name encode-max): encode-max is
;; the largest char code the charset encodes (#x10FFFF for UTF-*, i.e. every
;; char — Chez strings are full Unicode). forName is case-insensitive and
;; accepts the JVM's common aliases; unknown names throw
;; UnsupportedCharsetException, malformed ones IllegalCharsetNameException (the
;; JVM's distinction: IllegalCharsetNameException for names that can't be a
;; charset name, UnsupportedCharsetException for well-formed but unknown).
;; Charset.checkName: ASCII letters and digits, and after the first character - + : _ .
(define (charset-legal-name? s)
  (let ((n (string-length s)))
    (and (fx>? n 0)
         (let loop ((i 0))
           (or (fx=? i n)
               (and (let ((c (string-ref s i)))
                      (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)
                          (and (fx>? i 0) (memv c '(#\- #\+ #\: #\_ #\.)))))
                    (loop (fx+ i 1))))))))
;; (canonical-name encode-max alias …). The alias lists are the JVM's own —
;; java.nio.charset.Charset/aliases, read off OpenJDK 21 — because that is what
;; libraries pass: clj-http-lite hands (Charset/forName body-encoding) whatever
;; the caller wrote, and "ASCII" is how everyone spells US-ASCII. Matching only
;; the canonical names threw UnsupportedCharsetException on names the JVM
;; resolves. The UTF-32 family is here too; the encode/decode paths below
;; already handled it, but forName rejected it.
(define charset-table
  '(("US-ASCII" 127
     "ASCII" "ascii7" "646" "ANSI_X3.4-1968" "ANSI_X3.4-1986" "IBM367"
     "ISO646-US" "ISO_646.irv:1991" "iso_646.irv:1983" "cp367" "csASCII"
     "iso-ir-6" "us")
    ("ISO-8859-1" 255
     "latin1" "l1" "819" "8859_1" "IBM-819" "IBM819" "ISO8859-1" "ISO8859_1"
     "ISO_8859-1" "ISO_8859-1:1987" "ISO_8859_1" "cp819" "csISOLatin1"
     "iso-ir-100")
    ("UTF-8"    #x10FFFF "UTF8" "unicode-1-1-utf-8")
    ("UTF-16"   #x10FFFF "UTF_16" "UnicodeBig" "unicode" "utf16")
    ("UTF-16BE" #x10FFFF "UTF_16BE" "ISO-10646-UCS-2" "UnicodeBigUnmarked" "X-UTF-16BE")
    ("UTF-16LE" #x10FFFF "UTF_16LE" "UnicodeLittleUnmarked" "X-UTF-16LE")
    ("UTF-32"   #x10FFFF "UTF32" "UTF_32")
    ("UTF-32BE" #x10FFFF "UTF_32BE" "X-UTF-32BE")
    ("UTF-32LE" #x10FFFF "UTF_32LE" "X-UTF-32LE")))

(define (charset-lookup s)
  (let loop ((t charset-table))
    (cond ((null? t) #f)
          ;; the canonical name and every alias, case-insensitively (the JVM's
          ;; forName is case-insensitive over both).
          ((let names ((ns (cons (caar t) (cddar t))))
             (cond ((null? ns) #f)
                   ((string-ci=? s (car ns)) #t)
                   (else (names (cdr ns)))))
           (cons (caar t) (cadar t)))
          (else (loop (cdr t))))))

;; A charset name (canonical or alias) lowercased to its CANONICAL form, so the
;; encode/decode dispatches below match one spelling each instead of carrying
;; their own partial alias lists — which is how (.getBytes s "l1") used to
;; silently produce UTF-8 bytes. An unknown name passes through unchanged and
;; still hits each dispatch's UTF-8 fallback.
(define (charset-canonical-down s)
  (let ((hit (charset-lookup s)))
    (ascii-string-down (if hit (car hit) s))))
;; the name forName and isSupported are given, checked as both check it first
(define (charset-checked-name s)
  (when (jolt-nil? s) (throw-jvm 'IllegalArgumentException "Null charset name"))
  (let ((s (jolt-str-piece s)))
    (unless (charset-legal-name? s)
      (throw-exc "java.nio.charset.IllegalCharsetNameException" s))
    s))
;; The table lists the charsets Chez encodes natively; the rest come from the
;; system iconv. Every caller that takes a charset by name takes what either has.
(define (charset-known? name) (or (charset-lookup name) (iconv-known? name)))
(define (charset-for-name s)
  (let* ((s (charset-checked-name s)) (hit (charset-lookup s)))
    (cond
      (hit (make-jhost "charset" (vector (car hit) (cdr hit))))
      ((iconv-known? s) (make-jhost "charset" (vector s #x10FFFF)))
      (else (throw-exc "java.nio.charset.UnsupportedCharsetException" s)))))
(define (charset-name c) (vector-ref (jhost-state c) 0))
(define (charset-encode-max c) (vector-ref (jhost-state c) 1))
;; does jolt encode NAME itself, not through iconv?
(define (charset-own? name)
  (and (member (charset-canonical-down name)
               '("utf-8" "iso-8859-1" "us-ascii" "utf-16" "utf-16be" "utf-16le" "utf-32" "utf-32be" "utf-32le"))
       #t))
;; One charset ARGUMENT — a name string or a Charset object — as its name string.
;; A Charset jhost does not render to its name (jolt-str-piece gives
;; "#object[java.nio.charset.Charset]"), so encoding through an object used to
;; match no arm and fall through to the UTF-8 default: (.getBytes "õ" (Charset/
;; forName "ISO-8859-1")) returned the UTF-8 bytes [195 181] instead of [245].
;; ASCII-only text and an explicit UTF-8 request both hid it.
(define (charset-arg-name c)
  (cond ((string? c) c)
        ((and (jhost? c) (string=? (jhost-tag c) "charset")) (charset-name c))
        ((jolt-nil? c) (throw-jvm 'NullPointerException jolt-nil))
        (else (jolt-str-piece c))))
;; Charset.availableCharsets: a SortedMap from each charset's canonical name to
;; the Charset, over the table above. muuntaja reads its keySet at load to know
;; which charsets a request may name. The system iconv decodes more than these,
;; through forName, but has no list to give, so the map holds the ones jolt
;; encodes itself.
(define (charset-available)
  (let ((m (tm-new-map jolt-nil)))
    (for-each (lambda (e) (v-put! m (car e) (make-jhost "charset" (vector (car e) (cadr e)))))
              charset-table)
    m))
(register-class-statics! "java.nio.charset.Charset"
  (list (cons "forName" charset-for-name)
        (cons "availableCharsets" charset-available)
        (cons "defaultCharset" (lambda () (make-jhost "charset" (vector "UTF-8" #x10FFFF))))
        (cons "isSupported" (lambda (s) (if (charset-known? (charset-checked-name s)) #t #f)))))
(register-host-methods! "charset"
  (list (cons "name" (lambda (c) (charset-name c)))
        (cons "displayName" (lambda (c) (charset-name c)))
        (cons "toString" (lambda (c) (charset-name c)))
        (cons "newEncoder" (lambda (c) (make-jhost "charset-encoder" (vector c))))
        ;; #(charset malformed-action unmappable-action replacement) — the
        ;; JVM's defaults are REPORT for both actions and U+FFFD for the
        ;; replacement. The methods that read these live in charset-coding.ss,
        ;; which loads after this file (it needs ByteBuffer).
        (cons "newDecoder" (lambda (c) (make-jhost "charset-decoder" (vector c #f #f "\xFFFD;"))))
        (cons "canEncode" (lambda (c) #t))
        (cons "equals" (lambda (c o) (and (jhost? o) (string=? (jhost-tag o) "charset")
                                          (string=? (charset-name c) (charset-name o)))))
        (cons "hashCode" (lambda (c) (java-string-hashcode (charset-name c))))))
;; CharsetEncoder.canEncode: over a string, every char must fit; over a char the
;; char itself. An iconv charset has no top character, so it is asked.
(register-host-methods! "charset-encoder"
  (list (cons "canEncode"
              (lambda (e x)
                (let* ((cs (vector-ref (jhost-state e) 0)) (lim (charset-encode-max cs)))
                  (cond ((and (or (char? x) (string? x)) (not (charset-own? (charset-name cs))))
                         (iconv-can-encode? (if (char? x) (string x) x) (charset-name cs)))
                        ((char? x) (if (<= (char->integer x) lim) #t #f))
                        ((string? x) (let loop ((i 0))
                                       (cond ((= i (string-length x)) #t)
                                             ((> (char->integer (string-ref x i)) lim) #f)
                                             (else (loop (+ i 1))))))
                        (else #f)))))
        (cons "charset" (lambda (e) (vector-ref (jhost-state e) 0)))))
(register-host-methods! "charset-decoder"
  (list (cons "charset" (lambda (d) (vector-ref (jhost-state d) 0)))))
(register-class-arm! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "charset"))) (lambda (x) "java.nio.charset.Charset"))
;; Charset equality, hash and order go by canonical name, as Charset.equals,
;; hashCode and compareTo (case-insensitive) do.
(define-jhost-tag-pred (charset-jhost? t) (string=? t "charset"))
(register-eq-arm! (lambda (a b) (or (charset-jhost? a) (charset-jhost? b)))
                  (lambda (a b) (and (charset-jhost? a) (charset-jhost? b)
                                     (string=? (charset-name a) (charset-name b)))))
(register-hash-arm! charset-jhost? (lambda (c) (java-string-hashcode (charset-name c))))
(register-compare-arm! (lambda (a b) (and (charset-jhost? a) (charset-jhost? b)))
                       (lambda (a b) (jvm-string-ci-compare (charset-name a) (charset-name b))))
(register-class-arm! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "charset-encoder"))) (lambda (x) "java.nio.charset.CharsetEncoder"))
(register-class-arm! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "charset-decoder"))) (lambda (x) "java.nio.charset.CharsetDecoder"))

;; --- resolve/ns-resolve return the Class for a class mapping ------------------
;; A JVM ns mapping is a var or a Class, and resolve hands back whichever the
;; symbol names. jolt's base resolve (ns.ss) is var-only, so it re-registers here
;; with two class-aware layers on top:
;;   - a resolved var that IS the class model's registration for its own name —
;;     a class-token var (String, java.lang.Long) or a deftype/defrecord name var
;;     holding its ctor — resolves through to the class value. A user var that
;;     merely holds a class ((def MyCls String)) keeps resolving to the var,
;;     which is what the JVM's def would produce. The name must match the class
;;     (FQN or simple), so ->Rec ctor vars stay vars.
;;   - an unresolved symbol classifies as a class the same way, through the same
;;     jolt-class-for interner, so (= (resolve 'X) X) holds for every class form
;;     the asking namespace maps: dotted names (java.util.Map) and the java.lang
;;     auto-imports.
;;
;; Both layers answer the JVM's question, which is per-NAMESPACE: "does this ns
;; map this name to a class", not "does this class exist". The distinction is not
;; academic — jolt keeps a class-token var in clojure.core for EVERY class it
;; models (above) so a bare `Pattern` self-evaluates, and reading those as
;; mappings made (resolve 'Path) answer in a namespace that never imported
;; java.nio.file.Path. typedclojure's (u/def-object Path ...) guards on exactly
;; that resolve before emitting its deftype, so the guard fired, the deftype was
;; skipped, and the Path-maker it also emits never existed (jolt-17w2).
(define (rsv-registration-class c)
  (let ((cn (class-value-name (var-cell-root c))))
    (and cn
         (let ((nm (var-cell-name c)))
           (and (or (string=? nm cn) (string=? nm (hsc-last-segment cn)))
                (var-cell-root c))))))
;; Is that registration a mapping the asking namespace HAS? jolt holds a ns's own
;; class mappings as cells in that ns — (:import ...) binds the short name there
;; (natives-str.ss), deftype/defrecord binds its own name there (protocols.ss) —
;; so a cell found in the asking ns is one by construction. Beyond that only the
;; two kinds the JVM makes visible everywhere answer: a fully-qualified name, and
;; the java.lang auto-imports. The clojure.core class tokens for everything else
;; are the class MODEL and stay invisible to resolve.
(define (rsv-mapping-visible? c ns)
  (let ((nm (var-cell-name c)))
    (or (string=? (var-cell-ns c) ns)
        (hc-fq-class-name? nm)
        (and (jolt-default-import-fqn nm) #t))))
(define (rsv-class-for-name nm)
  ;; Only a class the host actually MODELS answers, and the syntactic dotted-name
  ;; shape is deliberately not enough: resolve is how tooling feature-detects a
  ;; class (compliment gates its JDK9 module scanner on resolving
  ;; java.lang.module.ModuleFinder), and a token for a class jolt cannot back
  ;; sends such code down paths that then die on the missing pieces — the
  ;; instance? macro reads a class answer here as "the symbol evaluates to that
  ;; class" and emits it unquoted, so answering for an unbacked java.lang name
  ;; (ExceptionInInitializerError, which nothing registers) turns fipp's
  ;; (catch ExceptionInInitializerError _) into an unresolved symbol.
  ;; A symbol in CODE asks hc-resolve-global, which accepts a class the runtime
  ;; or a provider supplies (and throws ClassNotFoundException otherwise).
  ;; A bare name needs no arm here: every one a namespace maps and jolt models is
  ;; a cell — an :import, a deftype, or the clojure.core token the class model
  ;; registers for each auto-import it knows — so jolt-resolve already found it.
  ;; jch-known-exact?, not jch-known?: the latter falls back to the last dotted
  ;; segment, so fake.pkg.String answered java.lang.String's registration and
  ;; resolve handed back a token for a class that exists nowhere — the opposite
  ;; of the feature-detection answer this is here to give.
  ;; a deftype/defrecord by any dotted spelling, a lowercase type name included
  ;; (my_ns.t.exception-record): the case of the last segment says nothing there.
  (cond
   ((deftype-tag-of-name nm) => jolt-class-for)
   (else
  (and (hc-fq-class-name? nm)
       (let* ((find (lambda ()
                      (or (deftype-tag-of-name nm)
                          (and (or (jch-known-exact? nm) (host-class-registered? nm)) nm)
                          ;; the JVM spelling of a deftype in a dashed namespace
                          ;; (rf.def_two.R3), what a library builds from
                          ;; (namespace-munge *ns*) — the same class, one token
                          (jch-registered-name nm))))
              (c (or (find)
                     (and (lib-try-autoload! nm) (find)))))
         (and c (jolt-class-for c)))))))
(define (rsv-through v sym ns)
  (cond ((jolt-nil? v)
         (or (and (symbol-t? sym) (not (string? (symbol-t-ns sym)))
                  (rsv-class-for-name (symbol-t-name sym)))
             jolt-nil))
        ;; a class registration the ns does not map is NOT the var either — the
        ;; JVM has no such var to hand back, so the answer is nil. Nor has it one
        ;; under a qualified name, my.ns/Rec, which names a var and nothing else.
        ((rsv-registration-class v)
         => (lambda (root)
              (if (and (symbol-t? sym) (not (string? (symbol-t-ns sym))) (rsv-mapping-visible? v ns))
                  root
                  jolt-nil)))
        (else v)))
;; An array class symbol — Component/N, N one digit 1-9 (Clojure 1.12) — resolves
;; to that array's Class when the component does, and raises the reference's
;; ClassNotFoundException "Unable to resolve component classname" when it does not. #f for any other
;; symbol. The component is a primitive name or whatever class the bare symbol
;; resolves to in the namespace.
(define rsv-array-prim-letters
  '(("boolean" . "Z") ("byte" . "B") ("char" . "C") ("short" . "S") ("int" . "I")
    ("long" . "J") ("float" . "F") ("double" . "D")))
(define (rsv-array-class sym resolve-component)
  (and (symbol-t? sym) (string? (symbol-t-ns sym))
       (let ((nm (symbol-t-name sym)))
         (and (fx=? (string-length nm) 1) (char<=? #\1 (string-ref nm 0) #\9)))
       (let* ((cn (symbol-t-ns sym))
              (dims (fx- (char->integer (string-ref (symbol-t-name sym) 0)) (char->integer #\0)))
              (prefix (make-string dims #\[))
              (letter (assoc cn rsv-array-prim-letters)))
         (if letter
             (jolt-class-for (string-append prefix (cdr letter)))
             (let ((c (resolve-component (jolt-symbol #f cn))))
               (if (jclass? c)
                   (jolt-class-for (string-append prefix "L" (jclass-name c) ";"))
                   (throw-jvm 'ClassNotFoundException
                              (string-append "Unable to resolve component classname: " cn))))))))
(def-var! "clojure.core" "resolve"
  (case-lambda
    ((sym) (or (rsv-array-class sym (lambda (s) (rsv-through (jolt-resolve s) s (chez-current-ns))))
               (rsv-through (jolt-resolve sym) sym (chez-current-ns))))
    ;; the &env arity: a local named sym answers nil, never a class
    ((env sym) (if (and (pmap? env) (pmap-contains? env sym))
                   jolt-nil
                   (rsv-through (jolt-resolve env sym) sym (chez-current-ns))))))
(def-var! "clojure.core" "ns-resolve"
  (case-lambda
    ((ns-desig sym)
     (rsv-through (jolt-ns-resolve ns-desig sym) sym
                  (jns-name (jolt-the-ns ns-desig))))
    ;; the &env arity, as on resolve: a local named sym answers nil
    ((ns-desig env sym)
     (if (and (pmap? env) (pmap-contains? env sym))
         jolt-nil
         (rsv-through (jolt-ns-resolve ns-desig sym) sym
                      (jns-name (jolt-the-ns ns-desig)))))))

;; --- ns-imports reports the namespace's own class mappings --------------------
;; A JVM namespace maps class names as well as vars: the java.lang auto-imports
;; everywhere, an (:import ...) into the ns that asked for it, a deftype/defrecord
;; into the ns that defines it. ns.ss returns the auto-imports alone because the
;; class model does not exist yet where it is defined; this reads the other two
;; back off the namespace itself rather than keeping a second table that could
;; drift out of step with the cells resolve answers from.
(define hsc-default-imports
  (pmap-fold jolt-default-imports
             (lambda (k v acc) (jolt-assoc acc k (jolt-class-for v)))
             (jolt-hash-map)))
(define (hsc-ns-import-class c)
  ;; the cell is the ns's mapping FOR a class only when it is bound under that
  ;; class's own simple name, so Foo counts and ->Foo / map->Foo do not.
  (and (var-cell-defined? c)
       (let ((cn (class-value-name (var-cell-root c))))
         (and cn (string=? (var-cell-name c) (hsc-last-segment cn))
              (jolt-class-for cn)))))
(define (hsc-ns-imports . desig)
  (let ((cns (if (pair? desig) (ns-existing-name (car desig)) (chez-current-ns))))
    (fold-left (lambda (m c)
                 (let ((cls (hsc-ns-import-class c)))
                   (if cls (jolt-assoc m (jolt-symbol #f (var-cell-name c)) cls) m)))
               hsc-default-imports
               (ns-cells-list cns))))
(set! jolt-ns-imports hsc-ns-imports)   ; so ns-map (ns.ss) sees them too
(def-var! "clojure.core" "ns-imports" hsc-ns-imports)
;; ...and the other half of that: a cell that IS a class mapping is an import, so
;; ns-interns / ns-publics / the refers built from clojure.core's publics must not
;; report it as a var. Without this the class tokens above are public vars of
;; clojure.core, every namespace refers them, and the refer shadows the very
;; ns-imports entry this section just built ((ns-map 'user) answered the token var
;; for String where the JVM answers the class). A token is there under its class's
;; full name as well, "java.lang.String", which is no mapping of any namespace.
(set! ns-cell-class-mapping? (lambda (c) (and (var-cell-defined? c) (rsv-registration-class c) #t)))

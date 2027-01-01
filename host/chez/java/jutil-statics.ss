;; jutil-statics.ss — the java.util.Collections statics that few programs call: the
;; list algorithms (binarySearch, copy, fill, rotate, shuffle, swap, ...), and the
;; singleton, empty sorted, asLifoQueue and newSequencedSetFromMap collections.
;;
;; An algorithm works on its arguments through their own methods, as the JDK's do:
;; a checked view checks each element that goes in, and an immutable list refuses at
;; the first write, so a call with nothing to write is not refused.
;;
;; Loaded on first reference (lazy-shims.ss), after jutil-coll-views.ss.

;; ---- the algorithms ------------------------------------------------------------------
(define (jxa-size c) (jnum->exact (jx-call c "size" '())))
(define (jxa-get l i) (jx-call l "get" (list (->num i))))
(define (jxa-set! l i x) (jx-call l "set" (list (->num i) x)))
(define (jxa-non-nil! x what)
  (when (jolt-nil? x)
    (throw-jvm 'NullPointerException (string-append "Cannot invoke \"java.util." what "\" is null"))))
(define (jxa-swap! l i j) (jxa-set! l i (jxa-set! l j (jxa-get l i))))

(define (jxa-add-all! c xs)
  (jxa-non-nil! xs "Collection.add(Object)\" because \"elements")
  (jutil-checkcast "java.util.Collection" c)
  (fold-left (lambda (changed x) (or (jolt-truthy? (jx-call c "add" (list x))) changed)) #f (jx-seq-list xs)))
(define (jxa-fill! l x)
  (let ((n (jxa-size l)))
    (do ((i 0 (fx+ i 1))) ((fx=? i n) jolt-nil) (jxa-set! l i x))))
(define (jxa-copy! dest src)
  (jutil-checkcast "java.util.List" dest)
  (jutil-checkcast "java.util.List" src)
  (let ((n (jxa-size src)))
    (when (fx>? n (jxa-size dest)) (throw-jvm 'IndexOutOfBoundsException "Source does not fit in dest"))
    (do ((i 0 (fx+ i 1)) (xs (jx-seq-list src) (cdr xs))) ((fx=? i n) jolt-nil) (jxa-set! dest i (car xs)))))
(define (jxa-rotate! l distance)
  (let* ((n (jxa-size l)) (d (if (fx=? n 0) 0 (modulo (jnum->exact distance) n))))
    (unless (eqv? d 0)
      (let ((xs (list->vector (jx-seq-list l))))
        (do ((i 0 (fx+ i 1))) ((fx=? i n)) (jxa-set! l (fxmod (fx+ i d) n) (vector-ref xs i)))))
    jolt-nil))
;; the JDK's walk, so a seeded Random gives the JVM's order
(define (jxa-shuffle! l rnd)
  (do ((i (jxa-size l) (fx- i 1))) ((fx<=? i 1) jolt-nil)
    (jxa-swap! l (fx- i 1) (jnum->exact (jx-call rnd "nextInt" (list (->num i)))))))
(define (jxa-replace-all! l old new)
  (let ((n (jxa-size l)))
    (let loop ((i 0) (hit #f))
      (cond ((fx=? i n) hit)
            ((objects-equals? old (jxa-get l i)) (jxa-set! l i new) (loop (fx+ i 1) #t))
            (else (loop (fx+ i 1) hit))))))
(define (jxa-binary-search l key cmp)
  (let ((f (if (jolt-nil? cmp) tm-natural-compare (tm-comparator->cmpf cmp))))
    (let loop ((lo 0) (hi (fx- (jxa-size l) 1)))
      (if (fx>? lo hi)
          (->num (fx- -1 lo))
          (let* ((mid (fxsra (fx+ lo hi) 1)) (c (f (jxa-get l mid) key)))
            (cond ((< c 0) (loop (fx+ mid 1) hi))
                  ((> c 0) (loop lo (fx- mid 1)))
                  (else (->num mid))))))))
;; which collection is walked and which is asked is the JDK's choice: contains is a
;; Set's own business, and may be by a comparator
(define (jxa-disjoint a b)
  (define (set-like? c) (or (pset? c) (memq (jutil-coll-kind c) '(set entries))))
  (define (none? walk ask) (not (exists (cd-asker ask) (jx-seq-list walk))))
  (jutil-checkcast "java.util.Collection" a)
  (jutil-checkcast "java.util.Collection" b)
  (jxa-non-nil! a "Collection.size()\" because \"c1")
  (jxa-non-nil! b "Collection.size()\" because \"c2")
  (cond ((set-like? a) (none? b a))
        ((set-like? b) (none? a b))
        ((fx>? (jxa-size a) (jxa-size b)) (none? b a))
        (else (none? a b))))
(define (jxa-index-of-sublist source target from-end?)
  (jutil-need-instance source "java.util.List")
  (jutil-need-instance target "java.util.List")
  (let* ((s (list->vector (jx-seq-list source))) (t (list->vector (jx-seq-list target)))
         (n (vector-length t)) (last (fx- (vector-length s) n)))
    (define (at? i)
      (let loop ((k 0))
        (or (fx=? k n)
            (and (objects-equals? (vector-ref t k) (vector-ref s (fx+ i k))) (loop (fx+ k 1))))))
    (let loop ((i (if from-end? last 0)))
      (cond ((or (fx<? i 0) (fx>? i last)) -1)
            ((at? i) (->num i))
            (else (loop (if from-end? (fx- i 1) (fx+ i 1))))))))

;; ---- singleton and singletonMap --------------------------------------------------------
;; AbstractSet and AbstractMap over one element: what would add or remove refuses, and
;; removing what is not there changes nothing. State #(x), #(key value).
(define (jx1-x s) (vector-ref (jhost-state s) 0))
(define (jx1-v m) (vector-ref (jhost-state m) 1))
(define (jx1-has? s x) (objects-equals? x (jx1-x s)))
(define (jx1-refuse arities) (host-arity-of arities #t jx-uoe))
(define (make-jx1-set x) (make-jhost "jx-singleton-set" (vector x)))
(define (jx1-entry m) (make-jhost "jx-simple-imm-entry" (vector (jx1-x m) (jx1-v m))))
(jx-class! "jx-singleton-set" "java.util.Collections$SingletonSet" '("java.util.AbstractSet" "java.io.Serializable"))
(jx-register! "jx-singleton-set" 'set (lambda (s) (list (jx1-x s))) (lambda (s) 1) jx1-has? #f)
(jx-register-imm-iter! "jx-singleton-iter" "java.util.Collections$1")
(register-host-methods! "jx-singleton-set"
  (list (cons "size" (lambda (self) 1))
        (cons "isEmpty" (lambda (self) #f))
        (cons "contains" jx1-has?)
        (cons "iterator" (lambda (self) (jx-iter-from-list "jx-singleton-iter" (list (jx1-x self)))))
        (cons "remove" (lambda (self x) (if (jx1-has? self x) (jx-uoe) #f)))
        (cons "removeIf" (jx1-refuse '(1)))
        (cons "clear" (jx1-refuse '(0)))))
(jx-class! "jx-singleton-map" "java.util.Collections$SingletonMap" '("java.util.AbstractMap" "java.io.Serializable"))
(jx-register! "jx-singleton-map" 'map (lambda (m) (list (jx1-entry m))) (lambda (m) 1) jx1-has?
              (lambda (m k d) (if (jx1-has? m k) (jx1-v m) d)))
(register-host-methods! "jx-singleton-map"
  (append
    (map (lambda (m) (cons (car m) (jx1-refuse (cdr m))))
         '(("put" 2) ("putIfAbsent" 2) ("replace" 2 3) ("replaceAll" 1) ("compute" 2) ("computeIfAbsent" 2)
           ("computeIfPresent" 2) ("merge" 3) ("clear" 0)))
    (list (cons "size" (lambda (self) 1))
          (cons "isEmpty" (lambda (self) #f))
          (cons "get" (lambda (self k) (if (jx1-has? self k) (jx1-v self) jolt-nil)))
          (cons "getOrDefault" (lambda (self k d) (if (jx1-has? self k) (jx1-v self) d)))
          (cons "containsKey" jx1-has?)
          (cons "containsValue" (lambda (self v) (objects-equals? v (jx1-v self))))
          (cons "putAll" (lambda (self m)
                           (when (jolt-nil? m)
                             (throw-jvm 'NullPointerException "Cannot invoke \"java.util.Map.entrySet()\" because \"m\" is null"))
                           (if (null? (jutil-map-arg-elems m)) jolt-nil (jx-uoe))))
          (cons "remove" (case-lambda ((self k) (if (jx1-has? self k) (jx-uoe) jolt-nil))
                                      ((self k v) (jx-uoe))))
          (cons "keySet" (lambda (self) (make-jx1-set (jx1-x self))))
          (cons "values" (lambda (self) (make-jx1-set (jx1-v self))))
          (cons "entrySet" (lambda (self) (make-jx1-set (jx1-entry self))))
          (cons "forEach" (lambda (self f) (jolt-fi-call f "accept" (jx1-x self) (jx1-v self)) jolt-nil)))))

;; ---- the empty ones -----------------------------------------------------------------------
;; One instance of each. The sorted ones are the unmodifiable navigable views of an
;; empty TreeSet and TreeMap, under a class of their own.
;; Each is made when first asked for: a TreeMap needs clojure.core's sorted maps, and
;; this file may load before they exist.
(define (jx-empty-sorted! tag from fqn super inner-class)
  (let ((o (hashtable-ref jx-ops-tbl from #f)))
    (jx-class! tag fqn (list super "java.io.Serializable"))
    (jx-register! tag (vector-ref o 0) (vector-ref o 2) (vector-ref o 1) (vector-ref o 3) (vector-ref o 4))
    (register-host-methods! tag (host-method-entries from))
    ;; made outside the lock, since a constructor may park its fiber: the first in is the one
    (let ((one #f) (mu (make-mutex)))
      (lambda ()
        (or (jolt-with-mutex mu one)
            (let ((o (make-jhost tag (vector (host-new inner-class)))))
              (jolt-with-mutex mu
                (unless one (set! one o))
                one)))))))
(define jx-the-empty-navset
  (jx-empty-sorted! "jx-empty-navset" "jx-unmod-navset" "java.util.Collections$UnmodifiableNavigableSet$EmptyNavigableSet"
                    "java.util.Collections$UnmodifiableNavigableSet" "java.util.TreeSet"))
(define jx-the-empty-navmap
  (jx-empty-sorted! "jx-empty-navmap" "jx-unmod-navmap" "java.util.Collections$UnmodifiableNavigableMap$EmptyNavigableMap"
                    "java.util.Collections$UnmodifiableNavigableMap" "java.util.TreeMap"))
(define (jx-no-such-element . _) (throw-jvm 'NoSuchElementException jolt-nil))
(jx-class! "jx-empty-listiter" "java.util.Collections$EmptyListIterator"
           '("java.util.Collections$EmptyIterator" "java.util.ListIterator"))
(register-host-methods! "jx-empty-listiter"
  (append
    (host-method-entries "jx-empty-iter")
    (list (cons "hasPrevious" (lambda (self) #f))
          (cons "previous" (lambda (self) (jx-no-such-element)))
          (cons "nextIndex" (lambda (self) 0))
          (cons "previousIndex" (lambda (self) -1))
          (cons "set" (lambda (self x) (throw-jvm 'IllegalStateException jolt-nil)))
          (cons "add" (lambda (self x) (jx-uoe))))))
(define jx-the-empty-listiter (make-jhost "jx-empty-listiter" (vector)))
(jx-class! "jx-empty-enum" "java.util.Collections$EmptyEnumeration" '("java.util.Enumeration"))
(register-host-methods! "jx-empty-enum"
  (list (cons "hasMoreElements" (lambda (self) #f))
        (cons "nextElement" (lambda (self) (jx-no-such-element)))
        (cons "asIterator" (lambda (self) jx-the-empty-iter))))
(define jx-the-empty-enum (make-jhost "jx-empty-enum" (vector)))

;; ---- asLifoQueue ---------------------------------------------------------------------------
;; A Queue whose head is the Deque's: what it adds goes first. State #(deque).
(define (jx-lifo-to name method)
  (cons name (lambda (self . args) (jx-call (jxw-inner self) method args))))
(jx-class! "jx-lifo-queue" "java.util.Collections$AsLIFOQueue" '("java.util.AbstractQueue" "java.io.Serializable"))
(jx-register! "jx-lifo-queue" 'coll jxw-elems jxw-count #f #f)
(register-host-methods! "jx-lifo-queue"
  (append
    (map (lambda (r) (cons (car r) (host-arity-of (cddr r) #t (cdr (jx-lifo-to (car r) (cadr r))))))
         '(("offer" "offerFirst" 1) ("poll" "pollFirst" 0) ("peek" "peekFirst" 0) ("element" "getFirst" 0)
           ("size" "size" 0) ("isEmpty" "isEmpty" 0) ("contains" "contains" 1) ("containsAll" "containsAll" 1)
           ("clear" "clear" 0) ("iterator" "iterator" 0) ("toArray" "toArray" 0 1) ("removeAll" "removeAll" 1)
           ("retainAll" "retainAll" 1) ("removeIf" "removeIf" 1) ("forEach" "forEach" 1) ("toString" "toString" 0)))
    (list (cons "add" (lambda (self x) (jx-call (jxw-inner self) "addFirst" (list x)) #t))
          (cons "remove" (case-lambda ((self) (jx-call (jxw-inner self) "removeFirst" '()))
                                      ((self x) (jx-call (jxw-inner self) "remove" (list x))))))))

;; ---- newSequencedSetFromMap ------------------------------------------------------------------
;; newSetFromMap's set, over a SequencedMap. State #(map).
(define (jx-seqset-key e) (if (jolt-nil? e) (jx-no-such-element) (jolt-nth e 0)))
(jx-class! "jx-seqset-from-map" "java.util.Collections$SequencedSetFromMap"
           '("java.util.Collections$SetFromMap" "java.util.SequencedSet"))
(jx-register! "jx-seqset-from-map" 'set jx-set-from-map-keys jx-set-from-map-count
              (vector-ref (hashtable-ref jx-ops-tbl "jx-set-from-map" #f) 3) #f)
(register-modcount! "jx-seqset-from-map" jx-set-from-map-modcount)
(register-jutil-walk! "jx-seqset-from-map" jx-set-from-map-walk)
(register-host-methods! "jx-seqset-from-map"
  (append
    (host-method-entries "jx-set-from-map")
    (map (lambda (r) (cons (car r) (lambda (self x) (jx-call (jx-set-from-map-m self) (cdr r) (list x #t)) jolt-nil)))
         '(("addFirst" . "putFirst") ("addLast" . "putLast")))
    (map (lambda (r) (cons (car r) (lambda (self) (jx-seqset-key (jx-call (jx-set-from-map-m self) (cdr r) '())))))
         '(("getFirst" . "firstEntry") ("getLast" . "lastEntry")
           ("removeFirst" . "pollFirstEntry") ("removeLast" . "pollLastEntry")))
    (list (cons "reversed" (lambda (self)
                             (make-jhost "jx-seqset-from-map"
                                         (vector (jx-call (jx-set-from-map-m self) "reversed" '()))))))))

;; ---- the statics ---------------------------------------------------------------------------
(register-class-statics! "java.util.Collections"
  (list (cons "addAll" jxa-add-all!)
        (cons "fill" (jx-static-of jx-list-param jxa-fill!))
        (cons "copy" jxa-copy!)
        (cons "swap" (jx-static-of jx-list-param
                       (lambda (l i j) (jxa-swap! l (jnum->exact i) (jnum->exact j)) jolt-nil)))
        (cons "rotate" (jx-static-of jx-list-param jxa-rotate!))
        (cons "shuffle" (jx-static-of jx-list-param
                          (case-lambda ((l) (jxa-shuffle! l (host-new "java.util.Random")))
                                       ((l rnd) (jxa-shuffle! l rnd)))))
        (cons "replaceAll" (jx-static-of jx-list-param jxa-replace-all!))
        (cons "binarySearch" (jx-static-of jx-list-param
                               (case-lambda ((l key) (jxa-binary-search l key jolt-nil))
                                            ((l key cmp) (jxa-binary-search l key cmp)))))
        (cons "disjoint" jxa-disjoint)
        (cons "indexOfSubList" (lambda (s t) (jxa-index-of-sublist s t #f)))
        (cons "lastIndexOfSubList" (lambda (s t) (jxa-index-of-sublist s t #t)))
        (cons "singleton" make-jx1-set)
        (cons "singletonMap" (lambda (k v) (make-jhost "jx-singleton-map" (vector k v))))
        (cons "emptySortedSet" jx-the-empty-navset)
        (cons "emptyNavigableSet" jx-the-empty-navset)
        (cons "emptySortedMap" jx-the-empty-navmap)
        (cons "emptyNavigableMap" jx-the-empty-navmap)
        (cons "emptyListIterator" (lambda () jx-the-empty-listiter))
        (cons "emptyEnumeration" (lambda () jx-the-empty-enum))
        (cons "asLifoQueue" (lambda (d) (jutil-checkcast "java.util.Deque" d) (when (jolt-nil? d) (jx-npe))
                              (make-jhost "jx-lifo-queue" (vector d))))
        (cons "newSequencedSetFromMap"
              (lambda (m)
                (jutil-checkcast "java.util.SequencedMap" m)
                (make-jhost "jx-seqset-from-map" (vector (jx-set-from-map-m (jx-new-set-from-map m))))))))

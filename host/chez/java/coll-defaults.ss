;; coll-defaults.ss — the methods java.util's abstract classes and interfaces give
;; every collection: AbstractCollection's containsAll / removeAll / retainAll,
;; AbstractList's indexOf / lastIndexOf / listIterator / subList, the Map, Queue and
;; sequenced collections' defaults, Iterator.forEachRemaining. The ones that answer
;; a view or a spliterator are in jutil-coll-views.ss.
;;
;; A shim registers the methods its representation answers directly. The JDK
;; class it models inherits the rest from AbstractCollection, AbstractList,
;; AbstractMap or an interface default, and those are written once here over
;; the members every collection has — size, iterator, get, set, add(int, E),
;; remove(int), put, remove(Object), containsKey — reached by dispatch, so an
;; override in the shim, or in a proxy over it, is what they call. They are rows
;; of fi-defaults.ss's table (iface-defaults!), found at the end of the dispatch
;; chain (dispatch-miss) through the receiver's class graph, so a method a shim
;; defines itself always wins and a hit on a shim's own table costs nothing.
;;
;; Loaded after fi-defaults.ss.

(define (cd-call self m . args)
  (record-method-dispatch self m (if (null? args) jolt-nil (list->cseq args))))
(define (cd-truthy? x) (jolt-truthy? x))
(define cd-size-site (jolt-host-site-make))
(define (cd-size self) (jnum->exact (jolt-host-site-call0 cd-size-site self "size")))
(define (cd-elems c) (seq->list (jolt-seq c)))
;; The first true answer of F over the elements of C, or #f. A program's own collection
;; hands each one over before its iterator is asked for the next, so a walk that stops,
;; or a consumer that throws, leaves the rest unread: it may have no end. A shim's
;; iterator has nobody's code to run.
(define (cd-own? c) (or (jrec? c) (jreify? c)))
(define (cd-some f c)
  (if (cd-own? c)
      (let ((it (cd-call c "iterator")))
        (let loop ()
          (and (cd-truthy? (cd-call it "hasNext"))
               (or (f (cd-call it "next")) (loop)))))
      (exists f (cd-elems c))))
;; a walk through ITERATOR, removing what DROP? picks; #t when anything went
(define (cd-iter-remove! self drop?)
  (let ((it (cd-call self "iterator")))
    (let loop ((changed #f))
      (if (cd-truthy? (cd-call it "hasNext"))
          (let ((x (cd-call it "next")))
            (if (drop? x)
                (begin (cd-call it "remove") (loop #t))
                (loop changed)))
          changed))))
(define (cd-index-check! i n)
  (unless (and (fx>=? i 0) (fx<? i n))
    (throw-jvm 'IndexOutOfBoundsException
               (string-append "Index " (number->string i) " out of bounds for length " (number->string n)))))
(define (cd-range-check! from to n)
  (cond ((fx<? from 0) (throw-jvm 'IndexOutOfBoundsException (string-append "fromIndex = " (number->string from))))
        ((fx>? to n) (throw-jvm 'IndexOutOfBoundsException (string-append "toIndex = " (number->string to))))
        ((fx>? from to) (throw-jvm 'IllegalArgumentException
                                   (string-append "fromIndex(" (number->string from) ") > toIndex(" (number->string to) ")")))))
;; toArray(), toArray(T[]) and Collection.toArray(IntFunction)
(define cd-to-array jcoll-to-array)

;; AbstractCollection.remove(Object): the first element equal to X, through the
;; iterator, so a collection whose iterator refuses has nothing refused for an
;; element it does not hold.
(define (cd-remove self x)
  (let ((it (cd-call self "iterator")))
    (let loop ()
      (cond ((not (cd-truthy? (cd-call it "hasNext"))) #f)
            ((objects-equals? x (cd-call it "next")) (cd-call it "remove") #t)
            (else (loop))))))
;; List.remove(int), which "remove" by name is not (host-static.ss host-overload-name).
(define (cd-remove-at self i)
  (cd-call self (host-overload-name self "remove(int)" "remove" 1) (->num i)))

;; AbstractCollection.removeAll walks the receiver; AbstractSet's, of a larger
;; receiver, removes each element C gives (so a Hashtable's key set refuses a nil
;; in it, and a TreeSet compares with its own order).
(define (cd-remove-all! self c)
  (jutil-need-coll c)
  (if (and (rd-instance-of? "java.util.Set" self) (fx>? (cd-size self) (cd-size c)))
      (cd-each-changes? (lambda (x) (cd-call self "remove" x)) c)
      (cd-iter-remove! self (cd-asker/ended c #t))))
;; what retainAll removes
(define (cd-lacks c) (let ((has? (cd-asker c))) (lambda (x) (not (has? x)))))
;; does CHANGE! of any element of C answer true: every one is asked
(define (cd-each-changes? change! c)
  (let ((changed #f))
    (cd-some (lambda (x) (when (cd-truthy? (change! x)) (set! changed #t)) #f) c)
    changed))

;; Iterable's defaults: forEach here, spliterator in jutil-coll-views.ss
;; F may change the collection, which its count of changes, if it keeps one, tells
(define (cd-for-each self f)
  (jutil-need-arg f)
  (if (jutil-coll-kind self)
      (let* ((walk (jutil-walk-of self)) (count (jutil-modcount-reader self)) (e (and count (count self))))
        (let loop ((xs (if walk (walk-on (walk self)) (jutil-coll-elems self))))
          (unless (null? xs)
            (when (and e (not (eqv? e (count self)))) (jutil-cme!))
            ;; read on before F can change what is read
            (let ((rest (walk-rest xs)))
              (jolt-fi-call f "accept" (car xs))
              (loop rest)))))
      (cd-some (lambda (x) (jolt-fi-call f "accept" x) #f) self))
  jolt-nil)

;; ---- AbstractCollection -------------------------------------------------------------
(define cd-collection-defaults
  (list
    (list "isEmpty" 0 (lambda (self) (fx=? 0 (cd-size self))))
    ;; AbstractCollection.add: a collection that defines no add refuses one
    (list "add" 1 (lambda (self x) (throw-jvm 'UnsupportedOperationException jolt-nil)))
    (list "contains" 1 (lambda (self x) (and (cd-some (lambda (e) (objects-equals? x e)) self) #t)))
    (list "containsAll" 1 (lambda (self c)
                            (jutil-need-coll c)
                            (not (cd-some (lambda (x) (not (cd-truthy? (cd-call self "contains" x)))) c))))
    (list "addAll" 1 (lambda (self c) (jutil-need-coll c) (cd-each-changes? (lambda (x) (cd-call self "add" x)) c)))
    (list "remove" 1 cd-remove)
    (list "removeAll" 1 cd-remove-all!)
    (list "retainAll" 1 (lambda (self c) (jutil-need-coll c) (cd-iter-remove! self (cd-lacks c))))
    (list "removeIf" 1 (lambda (self p) (jutil-need-arg p) (cd-iter-remove! self (lambda (x) (cd-truthy? (jolt-fi-call p "test" x))))))
    (list "clear" 0 (lambda (self) (cd-iter-remove! self (lambda (x) #t)) jolt-nil))
    (list "toArray" 0 (lambda (self) (cd-to-array (cd-elems self) '())))
    (list "toArray" 1 (lambda (self a) (cd-to-array (cd-elems self) (list a))))
    (list "forEach" 1 cd-for-each)))

;; ---- AbstractList -------------------------------------------------------------------
(define (cd-index-of self x)
  (if (cd-own? self)
      (let ((it (cd-call self "listIterator")))
        (let loop ((i 0))
          (cond ((not (cd-truthy? (cd-call it "hasNext"))) -1)
                ((objects-equals? x (cd-call it "next")) i)
                (else (loop (fx+ i 1))))))
      (let loop ((xs (cd-elems self)) (i 0))
        (cond ((null? xs) -1) ((objects-equals? x (car xs)) i) (else (loop (cdr xs) (fx+ i 1)))))))
;; from the end, as AbstractList looks
(define (cd-last-index-of self x)
  (if (cd-own? self)
      (let* ((n (cd-size self)) (it (cd-call self "listIterator" (->num n))))
        (let loop ((i (fx- n 1)))
          (cond ((not (cd-truthy? (cd-call it "hasPrevious"))) -1)
                ((objects-equals? x (cd-call it "previous")) i)
                (else (loop (fx- i 1))))))
      (let loop ((xs (cd-elems self)) (i 0) (hit -1))
        (if (null? xs) hit (loop (cdr xs) (fx+ i 1) (if (objects-equals? x (car xs)) i hit))))))
(define (cd-get self i) (cd-call self "get" (->num i)))
(define (cd-non-empty! self)
  (when (if (cd-own? self) (cd-truthy? (cd-call self "isEmpty")) (fx=? 0 (cd-size self)))
    (throw-jvm 'NoSuchElementException jolt-nil)))
(define cd-list-defaults
  (list
    (list "indexOf" 1 (lambda (self x) (->num (cd-index-of self x))))
    (list "lastIndexOf" 1 (lambda (self x) (->num (cd-last-index-of self x))))
    (list "add" 1 (lambda (self x) (cd-call self "add" (->num (cd-size self)) x) #t))
    (list "listIterator" 0 (lambda (self) (make-cd-list-iterator self 0)))
    (list "listIterator" 1 (lambda (self i)
                             (let ((i (jnum->exact i)) (n (cd-size self)))
                               (unless (and (fx>=? i 0) (fx<=? i n))
                                 (throw-jvm 'IndexOutOfBoundsException (string-append "Index: " (number->string i))))
                               (make-cd-list-iterator self i))))
    (list "iterator" 0 (lambda (self) (make-cd-list-iterator self 0)))
    (list "subList" 2 (lambda (self from to) (make-cd-sublist self (jnum->exact from) (jnum->exact to))))
    (list "replaceAll" 1 (lambda (self f)
                           (jutil-need-arg f)
                           (do ((i 0 (fx+ i 1))) ((fx=? i (cd-size self)) jolt-nil)
                             (cd-call self "set" (->num i) (jolt-fi-call f "apply" (cd-get self i))))))
    (list "sort" 1 (lambda (self cmp)
                     (let ((xs (jcoll-sorted (cd-elems self) cmp)))
                       (let loop ((xs xs) (i 0))
                         (unless (null? xs) (cd-call self "set" (->num i) (car xs)) (loop (cdr xs) (fx+ i 1))))
                       jolt-nil)))
    (list "getFirst" 0 (lambda (self) (cd-non-empty! self) (cd-get self 0)))
    (list "getLast" 0 (lambda (self) (cd-non-empty! self) (cd-get self (fx- (cd-size self) 1))))
    (list "addFirst" 1 (lambda (self x) (cd-call self "add" (->num 0) x) jolt-nil))
    (list "addLast" 1 (lambda (self x) (cd-call self "add" x) jolt-nil))
    (list "remove(int)" 1 (lambda (self i) (throw-jvm 'UnsupportedOperationException jolt-nil)))
    (list "removeFirst" 0 (lambda (self) (cd-non-empty! self) (cd-remove-at self 0)))
    (list "removeLast" 0 (lambda (self) (cd-non-empty! self) (cd-remove-at self (fx- (cd-size self) 1))))
    (list "addAll" 2 (lambda (self i c)
                       (let ((i (jnum->exact i)) (n (cd-size self)))
                         (unless (and (fx>=? i 0) (fx<=? i n))
                           (throw-jvm 'IndexOutOfBoundsException
                                      (string-append "Index: " (number->string i) ", Size: " (number->string n)))))
                       (let ((xs (jutil-arg-elems c)))
                         (let loop ((xs xs) (k (jnum->exact i)))
                           (unless (null? xs) (cd-call self "add" (->num k) (car xs)) (loop (cdr xs) (fx+ k 1))))
                         (pair? xs))))))

;; A ListIterator over any List, through its get / set / add / remove, so it is
;; live as AbstractList's is. State #(list cursor last-returned expected);
;; last-returned is -1 when nothing may be removed or set, and expected is the
;; list's modCount when it keeps one (jutil-modcount), checked as
;; AbstractList.ListItr checks it. Each tag is one JDK class.
(define (cd-list-iterator-tag lst)
  (let ((c (guard (e (#t #f)) (jolt-class-name lst))))
    (cond ((equal? c "java.util.ArrayList") "cd-arraylist-listitr")
          ((member c '("java.util.Vector" "java.util.Stack")) "cd-vector-listitr")
          (else "cd-abstractlist-listitr"))))
(define (make-cd-list-iterator lst i)
  (make-jhost (cd-list-iterator-tag lst) (vector lst i -1 (jutil-modcount lst))))
(define (cdi-check! it)
  (let ((e (vector-ref (jhost-state it) 3)))
    (when (and e (not (eqv? e (jutil-modcount (cdi-list it))))) (jutil-cme!))))
(define (cdi-resync! it) (vector-set! (jhost-state it) 3 (jutil-modcount (cdi-list it))))
(define (cdi-list it) (vector-ref (jhost-state it) 0))
(define (cdi-cursor it) (vector-ref (jhost-state it) 1))
(define (cdi-cursor! it i) (vector-set! (jhost-state it) 1 i))
(define (cdi-last it) (vector-ref (jhost-state it) 2))
(define (cdi-last! it i) (vector-set! (jhost-state it) 2 i))
(define (cdi-need-last it)
  (when (fx<? (cdi-last it) 0) (throw-jvm 'IllegalStateException jolt-nil)))
(define cd-list-iterator-methods
  (list
    (cons "hasNext" (lambda (self) (fx<? (cdi-cursor self) (cd-size (cdi-list self)))))
    (cons "next" (lambda (self)
                   (cdi-check! self)
                   (let ((i (cdi-cursor self)))
                     (unless (fx<? i (cd-size (cdi-list self))) (throw-jvm 'NoSuchElementException jolt-nil))
                     (cdi-cursor! self (fx+ i 1)) (cdi-last! self i)
                     (cd-get (cdi-list self) i))))
    (cons "hasPrevious" (lambda (self) (fx>? (cdi-cursor self) 0)))
    (cons "previous" (lambda (self)
                       (cdi-check! self)
                       (let ((i (fx- (cdi-cursor self) 1)))
                         (when (fx<? i 0) (throw-jvm 'NoSuchElementException jolt-nil))
                         (cdi-cursor! self i) (cdi-last! self i)
                         (cd-get (cdi-list self) i))))
    (cons "nextIndex" (lambda (self) (->num (cdi-cursor self))))
    (cons "previousIndex" (lambda (self) (->num (fx- (cdi-cursor self) 1))))
    (cons "remove" (lambda (self)
                     (cdi-need-last self)
                     (cdi-check! self)
                     (cd-remove-at (cdi-list self) (cdi-last self))
                     (when (fx<? (cdi-last self) (cdi-cursor self)) (cdi-cursor! self (fx- (cdi-cursor self) 1)))
                     (cdi-last! self -1)
                     (cdi-resync! self)
                     jolt-nil))
    (cons "set" (lambda (self x)
                  (cdi-need-last self)
                  (cdi-check! self)
                  (cd-call (cdi-list self) "set" (->num (cdi-last self)) x)
                  jolt-nil))
    (cons "add" (lambda (self x)
                  (cdi-check! self)
                  (cd-call (cdi-list self) "add" (->num (cdi-cursor self)) x)
                  (cdi-resync! self)
                  (cdi-cursor! self (fx+ (cdi-cursor self) 1))
                  (cdi-last! self -1)
                  jolt-nil))
    (cons "forEachRemaining" (lambda (self f)
                               (let loop ()
                                 (when (fx<? (cdi-cursor self) (cd-size (cdi-list self)))
                                   (jolt-fi-call f "accept" (cd-call self "next"))
                                   (loop)))
                               jolt-nil))))
(for-each (lambda (p)
            (hashtable-set! jhost-tag->fqn (car p) (cdr p))
            (jch-register-supers! (cdr p) '("java.util.ListIterator"))
            (register-host-methods! (car p) cd-list-iterator-methods))
          '(("cd-arraylist-listitr" . "java.util.ArrayList$ListItr")
            ("cd-vector-listitr" . "java.util.Vector$ListItr")
            ("cd-abstractlist-listitr" . "java.util.AbstractList$ListItr")
            ("cd-vec-listitr" . "clojure.lang.APersistentVector$1")))
(let ((refuse (lambda _ (throw-jvm 'UnsupportedOperationException jolt-nil))))
  (register-host-methods! "cd-vec-listitr"
    (append (list (cons "set" (lambda (self x) (refuse))) (cons "add" (lambda (self x) (refuse)))
                  (cons "remove" (lambda (self) (refuse))))
            (remp (lambda (m) (member (car m) '("set" "add" "remove"))) cd-list-iterator-methods))))
(jch-register-supers! "java.util.ListIterator" '("java.util.Iterator"))
(register-seq-arm-last! (lambda (x) (and (jhost? x) (member (jhost-tag x) '("cd-arraylist-listitr" "cd-vector-listitr"
                                                                       "cd-abstractlist-listitr" "cd-vec-listitr")) #t))
  (lambda (it)
    (let ((lst (cdi-list it)))
      (let loop ((i (fx- (cd-size lst) 1)) (acc '()))
        (if (fx<? i (cdi-cursor it))
            (if (null? acc) jolt-nil (list->cseq acc))
            (loop (fx- i 1) (cons (cd-get lst i) acc)))))))

;; subList: a live window onto its list, as AbstractList's SubList is — reads and
;; writes go through the parent at the offset, and a structural change made
;; through it moves its end. When the root list keeps a modCount the window
;; remembers it: a structural change made to the root any other way makes
;; every use of the window a ConcurrentModificationException, and one made
;; through the window (or a window inside it) carries the new count and size up
;; to each window it sits in, as the JDK's updateSizeAndModCount does.
;; State #(root offset size expected outer-window). Each tag is one JDK class,
;; by the root's.
(define (cd-sublist-tag lst)
  (let ((c (guard (e (#t #f)) (jolt-class-name lst))))
    (cond ((equal? c "java.util.ArrayList") "cd-arraylist-sublist")
          ((jch-isa? c "java.util.RandomAccess") "cd-ra-sublist")
          (else "cd-sublist"))))
(define (make-cd-sublist lst from to)
  (cd-range-check! from to (cd-size lst))
  (make-jhost (cd-sublist-tag lst) (vector lst from (fx- to from) (jutil-modcount lst) #f)))
(define (cds-parent s) (vector-ref (jhost-state s) 0))
(define (cds-off s) (vector-ref (jhost-state s) 1))
(define (cds-n s) (vector-ref (jhost-state s) 2))
(define (cds-n! s n) (vector-set! (jhost-state s) 2 n))
(define (cds-st s) (jhost-state s))
(define (cds-expected s) (let ((st (cds-st s))) (and (fx>? (vector-length st) 3) (vector-ref st 3))))
(define (cds-outer s) (let ((st (cds-st s))) (and (fx>? (vector-length st) 4) (vector-ref st 4))))
(define (cds-check! s)
  (let ((e (cds-expected s)))
    (when (and e (not (eqv? e (jutil-modcount (cds-parent s))))) (jutil-cme!))))
;; after a structural change made through S: S and each window holding it take
;; the size change and the root's new count
(define (cds-moved! s delta)
  (let loop ((w s))
    (when w
      (cds-n! w (fx+ (cds-n w) delta))
      (when (cds-expected w) (vector-set! (cds-st w) 3 (jutil-modcount (cds-parent w))))
      (loop (cds-outer w)))))
(define (cds-elems s)
  (cds-check! s)
  (let ((p (cds-parent s)) (o (cds-off s)))
    (let loop ((i (fx- (cds-n s) 1)) (acc '()))
      (if (fx<? i 0) acc (loop (fx- i 1) (cons (cd-get p (fx+ o i)) acc))))))
;; AbstractList.removeRange for the lists that move their tail once for it, by tag:
;; (remove! list from n). Any other list has its elements removed one at a time.
(define cds-range-removers (list (cons "arraylist" al-remove-range!) (cons "linkedlist" al-remove-range!)))
(define (register-range-remover! tag remove!)
  (set! cds-range-removers (cons (cons tag remove!) cds-range-removers)))
(define (cds-add-all! s i c)
  (unless (and (fx>=? i 0) (fx<=? i (cds-n s)))
    (throw-jvm 'IndexOutOfBoundsException
               (string-append "Index: " (number->string i) ", Size: " (number->string (cds-n s)))))
  (let ((xs (jutil-arg-elems c)))
    (cds-check! s)
    (and (pair? xs)
         (begin
           (cd-call (cds-parent s) "addAll" (->num (fx+ (cds-off s) i)) (list->cseq xs))
           (cds-moved! s (length xs))
           #t))))
(define (cds-range-remover lst)
  (let ((r (and (jhost? lst) (assoc (jhost-tag lst) cds-range-removers)))) (and r (cdr r))))
(define cd-sublist-methods
  (list
    (cons "size" (lambda (self) (cds-check! self) (->num (cds-n self))))
    (cons "get" (lambda (self i)
                  (let ((i (jnum->exact i))) (cd-index-check! i (cds-n self)) (cds-check! self)
                    (cd-get (cds-parent self) (fx+ (cds-off self) i)))))
    (cons "set" (lambda (self i x)
                  (let ((i (jnum->exact i))) (cd-index-check! i (cds-n self)) (cds-check! self)
                    (cd-call (cds-parent self) "set" (->num (fx+ (cds-off self) i)) x))))
    (cons "add" (case-lambda
                  ((self x) (cds-check! self)
                            (cd-call (cds-parent self) "add" (->num (fx+ (cds-off self) (cds-n self))) x)
                            (cds-moved! self 1) #t)
                  ((self i x)
                   (let ((i (jnum->exact i)))
                     (unless (and (fx>=? i 0) (fx<=? i (cds-n self)))
                       (throw-jvm 'IndexOutOfBoundsException (string-append "Index: " (number->string i))))
                     (cds-check! self)
                     (cd-call (cds-parent self) "add" (->num (fx+ (cds-off self) i)) x)
                     (cds-moved! self 1)
                     jolt-nil))))
    (cons "remove" (lambda (self x)
                     (cds-check! self)
                     (let ((i (cd-index-of self x)))
                       (and (fx>=? i 0)
                            (begin (cd-remove-at (cds-parent self) (fx+ (cds-off self) i))
                                   (cds-moved! self -1) #t)))))
    ;; the index is checked before the count, as SubList checks it
    (cons "remove(int)" (lambda (self i)
                          (cd-index-check! i (cds-n self)) (cds-check! self)
                          (let ((old (cd-remove-at (cds-parent self) (fx+ (cds-off self) i))))
                            (cds-moved! self -1) old)))
    (cons "addAll" (case-lambda ((self c) (cds-add-all! self (cds-n self) c))
                                ((self i c) (cds-add-all! self (jnum->exact i) c))))
    (cons "clear" (lambda (self)
                    (cds-check! self)
                    (let ((n (cds-n self)))
                      (cond ((fx=? n 0) #f)
                            ((cds-range-remover (cds-parent self))
                             => (lambda (remove!) (remove! (cds-parent self) (cds-off self) n)))
                            (else (do ((k 0 (fx+ k 1))) ((fx=? k n))
                                    (cd-remove-at (cds-parent self) (cds-off self)))))
                      (cds-moved! self (fx- 0 n)))
                    jolt-nil))
    ;; made without a check: the window inside reports a change on first use
    (cons "subList" (lambda (self from to)
                      (let ((from (jnum->exact from)) (to (jnum->exact to)))
                        (cd-range-check! from to (cds-n self))
                        (make-jhost (jhost-tag self) (vector (cds-parent self) (fx+ (cds-off self) from) (fx- to from)
                                                             (cds-expected self) self)))))))
(for-each (lambda (p)
            (hashtable-set! jhost-tag->fqn (car p) (cadr p))
            (register-host-methods! (car p) cd-sublist-methods)
            (register-jutil-coll! (car p) (caddr p) cds-elems))
          '(("cd-arraylist-sublist" "java.util.ArrayList$SubList" ralist)
            ("cd-ra-sublist" "java.util.AbstractList$RandomAccessSubList" ralist)
            ("cd-sublist" "java.util.AbstractList$SubList" list)))
(jch-register-supers! "java.util.AbstractList" '("java.util.AbstractCollection" "java.util.List"))
(jch-register-supers! "java.util.AbstractList$SubList" '("java.util.AbstractList"))
(jch-register-supers! "java.util.AbstractList$RandomAccessSubList" '("java.util.AbstractList$SubList" "java.util.RandomAccess"))
(jch-register-supers! "java.util.ArrayList$SubList" '("java.util.AbstractList" "java.util.RandomAccess"))
;; ArrayList's SubList filters its part of the list as the list does the whole of it;
;; the other two remove through their iterator.
(define (cds-filtering remove-in!)
  (lambda (self x)
    (cds-check! self)
    (let* ((l (cds-parent self)) (n (al-cnt l)) (from (cds-off self)))
      (and (remove-in! l x from (fx+ from (cds-n self)))
           (begin (cds-moved! self (fx- (al-cnt l) n)) #t)))))
(register-host-methods! "cd-arraylist-sublist"
  (list (cons "removeIf" (cds-filtering al-remove-if-in!))
        (cons "removeAll" (cds-filtering (lambda (l c from to) (al-remove-held-in! l c #t from to))))
        (cons "retainAll" (cds-filtering (lambda (l c from to) (al-remove-held-in! l c #f from to))))))
(define-jhost-tag-pred (cd-sublist? t)
  (and (member t '("cd-arraylist-sublist" "cd-ra-sublist" "cd-sublist")) #t))
(register-seq-arm-last! cd-sublist? (lambda (x) (let ((xs (cds-elems x))) (if (null? xs) jolt-nil (list->cseq xs)))))
(register-count-arm-last! cd-sublist? (lambda (x) (cds-check! x) (cds-n x)))
;; a window's modCount is its root's: an iterator over it sees a change made
;; through the window or to the root
(for-each (lambda (t) (register-modcount! t (lambda (s) (jutil-modcount (cds-parent s)))))
          '("cd-arraylist-sublist" "cd-ra-sublist" "cd-sublist"))

;; ---- Map -------------------------------------------------------------------------------
(define cd-absent (list 'cd-absent))
;; get first and containsKey only for a nil, as the JDK's defaults ask them
(define (cd-map-ref self k)
  (let ((v (cd-call self "get" k)))
    (if (and (jolt-nil? v) (not (cd-truthy? (cd-call self "containsKey" k)))) cd-absent v)))
(define (cd-non-nil! x) (when (jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil)))
(define (cd-map-entries self) (cd-elems (cd-call self "entrySet")))
(define (cd-ek e) (jolt-nth e 0))
(define (cd-ev e) (jolt-nth e 1))
(define (cd-iterable-map? x) (and (not (jhost? x)) (rd-instance-of? "java.lang.Iterable" x)))
(define cd-map-defaults
  (list
    (list "isEmpty" 0 (lambda (self) (fx=? 0 (cd-size self))))
    (list "containsValue" 1 (lambda (self x) (and (exists (lambda (e) (objects-equals? x (cd-ev e))) (cd-map-entries self)) #t)))
    (list "getOrDefault" 2 (lambda (self k d) (let ((v (cd-map-ref self k))) (if (eq? v cd-absent) d v))))
    (list "putAll" 1 (lambda (self m) (for-each (lambda (e) (cd-call self "put" (cd-ek e) (cd-ev e))) (jutil-map-arg-elems m)) jolt-nil))
    (list "putIfAbsent" 2 (lambda (self k v)
                            (let ((old (cd-call self "get" k)))
                              (if (jolt-nil? old) (cd-call self "put" k v) old))))
    (list "remove" 2 (lambda (self k v)
                       (let ((old (cd-map-ref self k)))
                         (if (and (not (eq? old cd-absent)) (objects-equals? old v))
                             (begin (cd-call self "remove" k) #t)
                             #f))))
    (list "replace" 2 (lambda (self k v)
                        (if (eq? (cd-map-ref self k) cd-absent) jolt-nil (cd-call self "put" k v))))
    (list "replace" 3 (lambda (self k old v)
                        (let ((cur (cd-map-ref self k)))
                          (if (and (not (eq? cur cd-absent)) (objects-equals? cur old))
                              (begin (cd-call self "put" k v) #t)
                              #f))))
    (list "computeIfAbsent" 2 (lambda (self k f)
                                (cd-non-nil! f)
                                (let ((old (cd-call self "get" k)))
                                  (if (jolt-nil? old)
                                      (let ((nv (jolt-fi-call f "apply" k)))
                                        (unless (jolt-nil? nv) (cd-call self "put" k nv))
                                        nv)
                                      old))))
    (list "computeIfPresent" 2 (lambda (self k f)
                                 (cd-non-nil! f)
                                 (let ((old (cd-call self "get" k)))
                                   (if (jolt-nil? old)
                                       jolt-nil
                                       (let ((nv (jolt-fi-call f "apply" k old)))
                                         (if (jolt-nil? nv) (cd-call self "remove" k) (cd-call self "put" k nv))
                                         nv)))))
    (list "compute" 2 (lambda (self k f)
                        (cd-non-nil! f)
                        (let* ((old (cd-call self "get" k)) (nv (jolt-fi-call f "apply" k old)))
                          (cond ((not (jolt-nil? nv)) (cd-call self "put" k nv) nv)
                                ((cd-truthy? (cd-call self "containsKey" k)) (cd-call self "remove" k) jolt-nil)
                                (else jolt-nil)))))
    (list "merge" 3 (lambda (self k v f)
                      (check-merge-args! v f)
                      (let* ((old (cd-call self "get" k))
                             (nv (if (jolt-nil? old) v (jolt-fi-call f "apply" old v))))
                        (if (jolt-nil? nv)
                            (begin (cd-call self "remove" k) jolt-nil)
                            (begin (cd-call self "put" k nv) nv)))))
    ;; A type that is Iterable too, as a defrecord is, has two one-argument
    ;; forEach methods: what fits a Consumer takes Iterable's, as for a jolt map
    ;; (records-dispatch.ss dot-coll-method).
    (list "forEach" 1 (lambda (self f)
                        (cd-non-nil! f)
                        (cond
                          ((and (rd-consumer-arg? f) (cd-iterable-map? self))
                           (car (rd-for-each-elements self f)))
                          ((or (rd-ifn? f) (rd-instance-of? "java.util.function.BiConsumer" f))
                           (for-each (lambda (e) (jolt-fi-call f "accept" (cd-ek e) (cd-ev e))) (cd-map-entries self))
                           jolt-nil)
                          ((cd-iterable-map? self) (no-method-throw "forEach" self 1))
                          (else (jolt-reflect-cast-fail f "java.util.function.BiConsumer")))))
    (list "replaceAll" 1 (lambda (self f)
                           (cd-non-nil! f)
                           ;; a shim's put of a key it has; the entry's setValue
                           ;; elsewhere, since a Map someone wrote may refuse put.
                           ;; A clojure.lang.MapEntry's setValue refuses.
                           (for-each (lambda (e)
                                       (let ((v (jolt-fi-call f "apply" (cd-ek e) (cd-ev e))))
                                         (cond ((jhost? self) (cd-call self "put" (cd-ek e) v))
                                               ((pvec? e) (throw-jvm 'UnsupportedOperationException jolt-nil))
                                               (else (cd-call e "setValue" v)))))
                                     (cd-map-entries self))
                           jolt-nil))))

;; ---- Queue / Deque / Iterator -------------------------------------------------------------
(define cd-queue-defaults
  (list
    (list "element" 0 (lambda (self)
                        (if (fx=? 0 (cd-size self)) (throw-jvm 'NoSuchElementException jolt-nil) (cd-call self "peek"))))
    (list "remove" 0 (lambda (self)
                       (if (fx=? 0 (cd-size self)) (throw-jvm 'NoSuchElementException jolt-nil) (cd-call self "poll"))))
    (list "add" 1 (lambda (self x)
                    (if (cd-truthy? (cd-call self "offer" x)) #t (throw-jvm 'IllegalStateException "Queue full"))))))
(define cd-iterator-defaults
  (list
    (list "forEachRemaining" 1 (lambda (self f)
                                 (let loop ()
                                   (when (cd-truthy? (cd-call self "hasNext"))
                                     (jolt-fi-call f "accept" (cd-call self "next"))
                                     (loop)))
                                 jolt-nil))
    (list "remove" 0 (lambda (self) (throw-jvm 'UnsupportedOperationException "remove")))))

;; ---- the sequenced collections and maps ------------------------------------------------------
;; Each end is reached through an iterator of the collection or of its reversed(); a
;; sorted one's through first and last, and nothing is added at an end a comparator
;; decides.
(define (cd-refuse self . _) (throw-jvm 'UnsupportedOperationException jolt-nil))
(define (cd-take it) (let ((x (cd-call it "next"))) (cd-call it "remove") x))
(define (cd-reversed-iterator self) (cd-call (cd-call self "reversed") "iterator"))
(define cd-sequenced-defaults
  (list
    (list "addFirst" 1 cd-refuse)
    (list "addLast" 1 cd-refuse)
    (list "getFirst" 0 (lambda (self) (cd-call (cd-call self "iterator") "next")))
    (list "getLast" 0 (lambda (self) (cd-call (cd-reversed-iterator self) "next")))
    (list "removeFirst" 0 (lambda (self) (cd-take (cd-call self "iterator"))))
    (list "removeLast" 0 (lambda (self) (cd-take (cd-reversed-iterator self))))))
(define (cd-remove-end self end) (let ((x (cd-call self end))) (cd-call self "remove" x) x))
(define cd-sorted-set-defaults
  (list
    (list "addFirst" 1 cd-refuse)
    (list "addLast" 1 cd-refuse)
    (list "getFirst" 0 (lambda (self) (cd-call self "first")))
    (list "getLast" 0 (lambda (self) (cd-call self "last")))
    (list "removeFirst" 0 (lambda (self) (cd-remove-end self "first")))
    (list "removeLast" 0 (lambda (self) (cd-remove-end self "last")))))
(define cd-navigable-set-defaults
  (list
    (list "removeFirst" 0 (lambda (self) (cd-non-empty! self) (cd-call self "pollFirst")))
    (list "removeLast" 0 (lambda (self) (cd-non-empty! self) (cd-call self "pollLast")))
    (list "reversed" 0 (lambda (self) (cd-call self "descendingSet")))))
;; the entry an iterator over M's entries is at, or nil: a copy, whose setValue refuses
(define (cd-end-entry m take?)
  (let ((it (cd-call (cd-call m "entrySet") "iterator")))
    (if (cd-truthy? (cd-call it "hasNext"))
        (let ((e (jx-nullable-entry (cd-call it "next")))) (when take? (cd-call it "remove")) e)
        jolt-nil)))
(define cd-sequenced-map-defaults
  (list
    (list "firstEntry" 0 (lambda (self) (cd-end-entry self #f)))
    (list "lastEntry" 0 (lambda (self) (cd-end-entry (cd-call self "reversed") #f)))
    (list "pollFirstEntry" 0 (lambda (self) (cd-end-entry self #t)))
    (list "pollLastEntry" 0 (lambda (self) (cd-end-entry (cd-call self "reversed") #t)))
    (list "putFirst" 2 cd-refuse)
    (list "putLast" 2 cd-refuse)))
(define cd-navigable-map-defaults
  (list (list "reversed" 0 (lambda (self) (cd-call self "descendingMap")))))

;; ---- Enumeration --------------------------------------------------------------------------
;; Enumeration.asIterator(): an Iterator that asks the enumeration. State #(enumeration)
(hashtable-set! jhost-tag->fqn "jx-enum-iterator" "java.util.Enumeration$1")
(jch-register-supers! "java.util.Enumeration$1" '("java.util.Iterator"))
(register-host-methods! "jx-enum-iterator"
  (list (cons "hasNext" (lambda (self) (cd-call (vector-ref (jhost-state self) 0) "hasMoreElements")))
        (cons "next" (lambda (self) (cd-call (vector-ref (jhost-state self) 0) "nextElement")))))

(for-each (lambda (r) (iface-defaults! (car r) (cdr r)))
  (list
    ;; a Map that is Iterable too has Map.forEach beside it, which picks between them
    (cons "java.lang.Iterable"
          (list (list "forEach" 1 (lambda (self f)
                                    (if (rd-instance-of? "java.util.Map" self)
                                        ((cd-map-default "forEach" 1) self f)
                                        (cd-for-each self f))))))
    (cons "java.util.Collection" cd-collection-defaults)
    (cons "java.util.SequencedCollection" cd-sequenced-defaults)
    (cons "java.util.List" cd-list-defaults)
    (cons "java.util.SortedSet" cd-sorted-set-defaults)
    (cons "java.util.NavigableSet" cd-navigable-set-defaults)
    (cons "java.util.Map" cd-map-defaults)
    (cons "java.util.SequencedMap" cd-sequenced-map-defaults)
    (cons "java.util.NavigableMap" cd-navigable-map-defaults)
    (cons "java.util.Queue" cd-queue-defaults)
    (cons "java.util.Iterator" cd-iterator-defaults)
    (cons "java.util.Enumeration"
          (list (list "asIterator" 0 (lambda (self) (make-jhost "jx-enum-iterator" (vector self))))))))
;; The two collection methods records-dispatch.ss's jolt collections answer
;; through these shims (its set-rd-coll-hooks! note).
;;
;; Collection.toArray(T[]), RT.seqToPassedArray: into the array when it is long
;; enough, with a nil after the last element when it is longer; else into a new
;; one of its component class. toArray(IntFunction) is toArray of what the
;; function makes of 0. Nil is the Object[] overload's (the first the Reflector
;; finds), which fails reading its length; anything else fits neither.
(define (cd-to-array-into obj a)
  (cond
    ((jolt-nil? a)
     (throw-jvm 'NullPointerException "Cannot read the array length because \"dest\" is null"))
    ((and (jolt-array? a) (let ((k (jolt-array-kind a))) (or (eq? k 'object) (string? k))))
     (let* ((kind (jolt-array-kind a))
            (xs (let ((s (jolt-seq obj))) (if (jolt-nil? s) '() (seq->list s))))
            (n (length xs)) (alen (ja-len a))
            (dest (if (> n alen) (make-jolt-array (na-make-backing n kind jolt-nil) kind) a)))
       (let loop ((xs xs) (i 0))
         (unless (null? xs)
           (when (string? kind) (na-ref-store-check! dest i kind (car xs)))
           (ja-set! dest i (car xs))
           (loop (cdr xs) (fx+ i 1))))
       (when (< n alen) (ja-set! dest n jolt-nil))
       dest))
    ((or (rd-ifn? a) (rd-instance-of? "java.util.function.IntFunction" a))
     (cd-to-array-into obj (jolt-checkcast "[Ljava.lang.Object;" (jolt-fi-call a "apply" 0))))
    (else (no-method-throw "toArray" obj 1))))
;; Collection.toArray(IntFunction), the overload a call whose argument the compiler
;; types an IntFunction resolves to (records-interop.ss registers it as that
;; signature's entry). The receiver's own dispatch answers: a type that defines
;; toArray keeps its own, and a nil receiver is a NullPointerException.
(define (jolt-collection-to-array c f)
  (record-method-dispatch c "toArray" (list->cseq (list f))))
(def-var! "jolt.host" "collection-to-array" jolt-collection-to-array)
(define (cd-map-default name argc)
  (let loop ((ds cd-map-defaults))
    (cond ((null? ds) #f)
          ((and (string=? (caar ds) name) (fx=? (cadar ds) argc)) (caddar ds))
          (else (loop (cdr ds))))))
;; List.listIterator over a jolt collection of KIND (dot-coll-kind), by the class
;; the JVM gives each: a vector's own, over nth, which checks no starting index;
;; a list's or seq's over an unmodifiable copy; a LazySeq's over an ArrayList of
;; its elements, so that one takes set, add and remove.
(define (cd-coll-list-iterator obj kind args)
  (if (eq? kind 'vec)
      (begin
        (when (pair? args) (jutil-need-arg (car args)))
        (make-jhost "cd-vec-listitr" (vector obj (if (pair? args) (jnum->exact (car args)) 0) -1 #f)))
      (let ((it (apply cd-call (make-arraylist (seq->list (jolt-seq obj))) "listIterator" args)))
        (if (eq? kind 'lazy) it (make-jhost "jx-unmod-listiter" (vector it))))))
;; List.subList of a list or seq, on the same two copies. LAZY? is it a LazySeq?
(define (cd-coll-sub-list obj lazy? from to)
  (let ((part (cd-call (make-arraylist (seq->list (jolt-seq obj))) "subList" from to)))
    (if lazy? part (jx-wrap-unmod 'ralist part))))
(set-rd-coll-hooks! cd-to-array-into cd-map-default cd-coll-list-iterator cd-coll-sub-list)

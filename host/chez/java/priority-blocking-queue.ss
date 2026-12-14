;; java.util.concurrent.PriorityBlockingQueue — an unbounded, thread-safe
;; PriorityQueue whose take waits for an element.
;;
;; The heap is PriorityQueue's (jutil-concurrent.ss): the state vector starts
;; with the same five slots, #(array size comparator-object cmpf modcount), so
;; pq-offer!, pq-poll!, pq-remove-at! and the rest run on it as they are, and
;; iteration and toString come out in the heap order the JDK's do. Two slots
;; follow, the mutex every operation holds and the condition take waits on.
;;
;; The queue is unbounded: add, offer and put never wait, and remainingCapacity
;; is Integer.MAX_VALUE. take and the timed poll wait as ArrayBlockingQueue's do
;; (concurrency.ss abq-take-wait): through jolt-cv-wait-interruptibly, so a
;; fiber parks rather than pinning its carrier, and an interrupt ends the wait
;; with InterruptedException. The comparator runs under the mutex, as it runs
;; under the JDK's lock.
;;
;; iterator, toArray, toString and seq walk a snapshot copied under the mutex,
;; as the JDK's iterator walks a copy of the array. Its remove takes the element
;; it last returned out of the queue by identity, as the JDK's removeEq does.

(define (pbq-mu q) (vector-ref (jhost-state q) 5))
(define (pbq-cv q) (vector-ref (jhost-state q) 6))
(define-jhost-tag-pred (pbq? t) (string=? t "jx-pbq"))
(define pbq-capacity 2147483647)   ; Integer.MAX_VALUE: remainingCapacity's answer

(define (make-jx-pbq cmp-obj cap)
  (make-jhost "jx-pbq"
              (vector (make-vector (fxmax cap 1) jolt-nil) 0 cmp-obj
                      (if (jolt-nil? cmp-obj) tm-natural-compare (tm-comparator->cmpf cmp-obj)) 0
                      (make-mutex) (jolt-make-cv))))

(define (pbq-snapshot q) (jolt-with-mutex (pbq-mu q) (pq-list q)))
(define (pbq-offer! q x)
  (jolt-with-mutex (pbq-mu q)
    (pq-offer! q x)
    (jolt-cv-wake! (pbq-cv q))
    #t))
(define (pbq-poll-now q) (jolt-with-mutex (pbq-mu q) (pq-poll! q)))
;; take, or poll with a (timeout unit) argument list: (v . #t), or #f when the
;; wait timed out. The first try takes no wait at all, and stands aside for a
;; set interrupt flag so the wait, which checks it first, throws and clears it.
(define (pbq-take-wait q timeout)
  (let ((mu (pbq-mu q)))
    (or (and (not (unbox (current-interrupt-box)))
             (jolt-with-mutex mu
               (and (fx>? (pq-n q) 0) (cons (pq-poll! q) #t))))
        (jolt-cv-wait-interruptibly "BlockingQueue.take" mu (pbq-cv q)
                                    (and timeout (ms->timeout (tu-args->ms timeout)))
          (lambda (timed-out?)
            (cond ((fx>? (pq-n q) 0) (cons (pq-poll! q) #t))
                  (timed-out? #f)
                  (else jolt-cv-again)))))))
(define (pbq-peek q)
  (jolt-with-mutex (pbq-mu q)
    (if (fx=? 0 (pq-n q)) jolt-nil (vector-ref (pq-q q) 0))))
(define (pbq-remove-matching! q x eq)
  (jolt-with-mutex (pbq-mu q)
    (let ((i (pq-index-of q x eq)))
      (if (fx<? i 0) #f (begin (pq-remove-at! q i) #t)))))
;; drainTo: the elements leave under the mutex, head first, and are added to
;; the target outside it, so a target with its own lock cannot deadlock with
;; this one.
(define (pbq-drain! q c max)
  (when (jolt-nil? c) (jx-npe))
  (when (eq? c q) (throw-jvm 'IllegalArgumentException jolt-nil))
  (if (<= max 0)
      0
      (let ((xs (jolt-with-mutex (pbq-mu q)
                  (let loop ((k 0) (acc '()))
                    (if (and (< k max) (fx>? (pq-n q) 0))
                        (loop (+ k 1) (cons (pq-poll! q) acc))
                        (reverse acc))))))
        (for-each (lambda (x) (cd-call c "add" x)) xs)
        (length xs))))
(define (pbq-bulk-remove! q doomed?)
  (jolt-with-mutex (pbq-mu q) (pq-bulk-remove! q doomed?)))

;; the iterator: #(queue snapshot-remaining last-returned has-last?)
(define (pbqi-ref it i) (vector-ref (jhost-state it) i))
(define (pbqi-set! it i x) (vector-set! (jhost-state it) i x))
(define (make-pbq-itr q) (make-jhost "jx-pbq-itr" (vector q (pbq-snapshot q) jolt-nil #f)))
(define (pbqi-next! it)
  (let ((xs (pbqi-ref it 1)))
    (when (null? xs) (throw-jvm 'NoSuchElementException jolt-nil))
    (pbqi-set! it 1 (cdr xs))
    (pbqi-set! it 2 (car xs))
    (pbqi-set! it 3 #t)
    (car xs)))
(jx-class! "jx-pbq-itr" "java.util.concurrent.PriorityBlockingQueue$Itr" '("java.util.Iterator"))
(jx-register! "jx-pbq-itr" 'iter (lambda (it) (pbqi-ref it 1)) #f #f #f)
(register-host-methods! "jx-pbq-itr"
  (list (cons "hasNext" (lambda (self) (pair? (pbqi-ref self 1))))
        (cons "next" pbqi-next!)
        (cons "remove" (lambda (self)
                         (unless (pbqi-ref self 3) (throw-jvm 'IllegalStateException jolt-nil))
                         (pbqi-set! self 3 #f)
                         (pbq-remove-matching! (pbqi-ref self 0) (pbqi-ref self 2) eq?)
                         jolt-nil))
        (cons "forEachRemaining" (lambda (self f)
                                   (let loop ()
                                     (when (pair? (pbqi-ref self 1))
                                       (jolt-fi-call f "accept" (pbqi-next! self))
                                       (loop)))
                                   jolt-nil))))

(define priority-blocking-queue-methods
  (list
    (cons "add" (lambda (self x) (pbq-offer! self x)))
    ;; offer(e, timeout, unit): the queue is never full, so it never waits
    (cons "offer" (lambda (self x . _) (pbq-offer! self x)))
    (cons "put" (lambda (self x) (pbq-offer! self x) jolt-nil))
    (cons "take" (lambda (self) (car (pbq-take-wait self #f))))
    (cons "poll" (lambda (self . args)
                   (if (null? args)
                       (pbq-poll-now self)
                       (let ((r (pbq-take-wait self args))) (if r (car r) jolt-nil)))))
    (cons "peek" pbq-peek)
    (cons "element" (lambda (self)
                      (let ((x (pbq-peek self)))
                        (if (jolt-nil? x) (throw-jvm 'NoSuchElementException jolt-nil) x))))
    (cons "remove" (case-lambda
                     ((self) (let ((x (pbq-poll-now self)))
                               (if (jolt-nil? x) (throw-jvm 'NoSuchElementException jolt-nil) x)))
                     ((self x) (and (not (jolt-nil? x)) (pbq-remove-matching! self x objects-equals?)))))
    (cons "size" (lambda (self) (->num (pq-n self))))
    (cons "isEmpty" (lambda (self) (fx=? 0 (pq-n self))))
    (cons "remainingCapacity" (lambda (self) pbq-capacity))
    (cons "clear" (lambda (self)
                    (jolt-with-mutex (pbq-mu self)
                      (pq-mod! self) (vector-fill! (pq-q self) jolt-nil) (pq-n! self 0))
                    jolt-nil))
    (cons "contains" (lambda (self x)
                       (and (not (jolt-nil? x))
                            (jolt-with-mutex (pbq-mu self) (fx>=? (pq-index-of self x objects-equals?) 0)))))
    (cons "comparator" (lambda (self) (pq-cmp-obj self)))
    (cons "drainTo" (case-lambda
                      ((self c) (pbq-drain! self c pbq-capacity))
                      ((self c n) (pbq-drain! self c (jnum->exact n)))))
    (cons "toArray" (jxc-to-array pbq-snapshot))
    (cons "iterator" make-pbq-itr)
    (cons "toString" (lambda (self) (host-elems-tostring self (pbq-snapshot self))))
    (cons "addAll" (lambda (self c)
                     (when (jolt-nil? c) (jx-npe))
                     (when (eq? c self) (throw-jvm 'IllegalArgumentException jolt-nil))
                     (fold-left (lambda (ch x) (pbq-offer! self x) #t) #f (jxc-elems c))))
    (cons "forEach" (lambda (self f)
                      (when (jolt-nil? f) (jx-npe))
                      (for-each (lambda (x) (jolt-fi-call f "accept" x)) (pbq-snapshot self))
                      jolt-nil))
    (cons "removeIf" (lambda (self f)
                       (when (jolt-nil? f) (jx-npe))
                       (pbq-bulk-remove! self (lambda (x) (jolt-fi-call f "test" x)))))
    (cons "removeAll" (lambda (self c)
                        (when (jolt-nil? c) (jx-npe))
                        (pbq-bulk-remove! self (lambda (x) (cd-truthy? (cd-call c "contains" x))))))
    (cons "retainAll" (lambda (self c)
                        (when (jolt-nil? c) (jx-npe))
                        (pbq-bulk-remove! self (lambda (x) (not (cd-truthy? (cd-call c "contains" x)))))))))

(jx-class! "jx-pbq" "java.util.concurrent.PriorityBlockingQueue"
           '("java.util.AbstractQueue" "java.util.concurrent.BlockingQueue" "java.io.Serializable"))
(register-host-methods! "jx-pbq" priority-blocking-queue-methods)
;; seq, count, reduce, str and the image see the snapshot (jutil-views.ss)
(jx-register! "jx-pbq" 'coll pbq-snapshot (lambda (q) (pq-n q)) #f #f)

;; (), (initialCapacity), (initialCapacity comparator), (Collection). A capacity
;; below 1 is IllegalArgumentException; a nil comparator is natural ordering.
;; From a SortedSet or another PriorityBlockingQueue the comparator carries over
;; (the JDK's rule: a plain PriorityQueue is any other collection).
(define (pbq-ctor . args)
  (define (cap! c) (let ((c (jnum->exact c))) (when (< c 1) (throw-jvm 'IllegalArgumentException jolt-nil)) c))
  (cond ((null? args) (make-jx-pbq jolt-nil 11))
        ((and (null? (cdr args)) (number? (car args))) (make-jx-pbq jolt-nil (cap! (car args))))
        ((null? (cdr args))
         (let ((x (car args)))
           (when (jolt-nil? x) (jx-npe))
           (cond ((pbq? x)
                  (let ((p (make-jx-pbq (pq-cmp-obj x) 1))) (pq-fill! p (pbq-snapshot x)) p))
                 ((jx-isa? x "java.util.SortedSet")
                  (let ((p (make-jx-pbq (jx-call x "comparator" '()) 1))) (pq-fill! p (jxc-elems x)) p))
                 (else (let ((p (make-jx-pbq jolt-nil 1)))
                         (pq-fill! p (jxc-elems x))
                         (pq-heapify! p)
                         p)))))
        (else (make-jx-pbq (cadr args) (cap! (car args))))))
(register-class-ctor! "java.util.concurrent.PriorityBlockingQueue"
  (case-lambda (() (pbq-ctor)) ((a) (pbq-ctor a)) ((a b) (pbq-ctor a b))))
(register-class-ctor! "PriorityBlockingQueue"
  (lookup-class class-ctors-tbl "java.util.concurrent.PriorityBlockingQueue"))

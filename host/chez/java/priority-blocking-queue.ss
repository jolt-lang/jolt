;; java.util.concurrent.PriorityBlockingQueue — an unbounded, thread-safe
;; PriorityQueue whose take waits for an element.
;;
;; The heap is PriorityQueue's (jutil-concurrent.ss): the state vector starts
;; with the same five slots, #(array size comparator-object cmpf modcount), so
;; pq-offer!, pq-poll!, pq-remove-at! and the rest run on it as they are, and
;; iteration and toString come out in the heap order the JDK's do. One slot
;; follows: the monitor every operation holds, whose wait set is the JDK's
;; notEmpty condition. After it, the wake procedures of the thread pools built
;; over the queue (concurrency.ss executor-own-queue): an idle worker waits on its
;; pool's condition and not in take, so an offer tells the pool.
;;
;; A MONITOR, and not the mutex and condition ArrayBlockingQueue has
;; (concurrency.ss), because what runs under it is user code: the comparator, an
;; element's equals, a removeIf predicate, the collection drainTo fills. That
;; code may park a fiber, which a held mutex refuses (locks.ss), and it may call
;; the queue again, which the JDK's reentrant lock allows.
;;
;; The queue is unbounded: add, offer and put never wait, and remainingCapacity
;; is Integer.MAX_VALUE. take and the timed poll wait on the monitor, so a fiber
;; parks rather than pinning its carrier, and an interrupt ends the wait with
;; InterruptedException. An offer notifies one waiter, as the JDK signals one,
;; and a waiter interrupted after its notify hands it on (monitor-wait-exit!).
;;
;; iterator, toArray, toString and seq walk a snapshot copied under the monitor,
;; as the JDK's iterator walks a copy of the array. Its remove takes the element
;; it last returned out of the queue by identity, as the JDK's removeEq does.

(define (pbq-mon q) (vector-ref (jhost-state q) 5))
(define-syntax with-pbq
  (syntax-rules () ((_ q e ...) (jolt-call-with-monitor (pbq-mon q) (lambda () e ...)))))
(define-jhost-tag-pred (pbq? t) (string=? t "jx-pbq"))
(define pbq-capacity 2147483647)   ; Integer.MAX_VALUE: remainingCapacity's answer

(define (make-jx-pbq cmp-obj cap)
  (make-jhost "jx-pbq"
              (vector (make-vector (fxmax cap 1) jolt-nil) 0 cmp-obj
                      (if (jolt-nil? cmp-obj) tm-natural-compare (tm-comparator->cmpf cmp-obj)) 0
                      (make-monitor) '())))

(define (pbq-snapshot q) (with-pbq q (pq-list q)))
(define (pbq-offer! q x)
  (with-pbq q
    (pq-offer! q x)
    (monitor-notify! (pbq-mon q) #f))
  (for-each (lambda (wake!) (wake!)) (vector-ref (jhost-state q) 6))   ; the lock released
  #t)
;; take (MS #f), or poll with a timeout: (v . #t), or #f when the wait timed out.
;; A set interrupt flag throws even when an element is ready, as the JDK's
;; lockInterruptibly does. The clock is read only once there is a wait to make.
(define (pbq-take! q ms)
  (jolt-interrupt-poll-check! "BlockingQueue.take")
  (with-pbq q
    (let loop ((deadline #f))
      (cond ((fx>? (pq-n q) 0) (cons (pq-poll! q) #t))
            ((not ms)
             (jolt-managed-wait (lambda () (monitor-wait-until! (pbq-mon q) #f)))
             (loop #f))
            (else
             (let ((deadline (or deadline (mono-deadline ms))))
               (if (mono-due? deadline)
                   #f
                   (begin (monitor-wait-until! (pbq-mon q) deadline) (loop deadline)))))))))
;; drainTo: an element is added to the target before it leaves the queue, as in
;; the JDK, so one the target refuses stays queued.
(define (pbq-drain! q c max)
  (when (jolt-nil? c) (jx-npe))
  (when (eq? c q) (throw-jvm 'IllegalArgumentException jolt-nil))
  (with-pbq q
    (let ((n (min max (pq-n q))))
      (let loop ((k 0))
        (if (and (< k n) (fx>? (pq-n q) 0))
            (begin (cd-call c "add" (vector-ref (pq-q q) 0))
                   (pq-poll! q)
                   (loop (+ k 1)))
            k)))))

;; what the iterator (concurrency.ss make-bq-itr, the other blocking queues' too)
;; removes with
(define (pbq-remove-eq! q x)
  (with-pbq q
    (let ((i (pq-index-of q x eq?)))
      (when (fx>=? i 0) (pq-remove-at! q i)))))

;; the PriorityQueue members this queue answers as they are, under its lock
(define pbq-plain
  '(("peek" 0) ("element" 0) ("remove" 0 1) ("size" 0) ("isEmpty" 0) ("clear" 0)
    ("contains" 1) ("removeIf" 1) ("removeAll" 1) ("retainAll" 1)))
(define (pbq-locked name+arities)
  (let ((m (cdr (assoc (car name+arities) priority-queue-methods))))
    (cons (car name+arities)
          (host-arity-of (cdr name+arities) #t
            (lambda (self . args) (with-pbq self (apply m self args)))))))
(define priority-blocking-queue-methods
  (append
    (map pbq-locked pbq-plain)
    (list
      (cons "add" (lambda (self x) (pbq-offer! self x)))
      ;; offer(e, timeout, unit): the queue is never full, so it never waits
      (cons "offer" (lambda (self x . _) (pbq-offer! self x)))
      (cons "put" (lambda (self x) (pbq-offer! self x) jolt-nil))
      (cons "take" (lambda (self) (car (pbq-take! self #f))))
      (cons "poll" (lambda (self . args)
                     (if (null? args)
                         (with-pbq self (pq-poll! self))
                         (let ((r (pbq-take! self (tu-args->ms args)))) (if r (car r) jolt-nil)))))
      (cons "remainingCapacity" (lambda (self) pbq-capacity))
      (cons "comparator" (lambda (self) (pq-cmp-obj self)))
      (cons "drainTo" (case-lambda
                        ((self c) (pbq-drain! self c pbq-capacity))
                        ((self c n) (pbq-drain! self c (jnum->exact n)))))
      (cons "toArray" (jxc-to-array pbq-snapshot))
      (cons "iterator" (lambda (self) (make-bq-itr "jx-pbq-itr" self (pbq-snapshot self) pbq-remove-eq!)))
      ;; a snapshot taken at first use, as the JDK's copies the array then
      (cons "spliterator" (lambda (self)
                            (make-spl "java.util.concurrent.PriorityBlockingQueue$PBQSpliterator" 'lazy
                                      (lambda () (pbq-snapshot self)) 0 0
                                      (fxior spl-SIZED spl-SUBSIZED spl-NONNULL) jolt-nil)))
      (cons "toString" (lambda (self) (host-elems-tostring self (pbq-snapshot self))))
      (cons "addAll" (lambda (self c)
                       (jutil-need-coll c)
                       (when (eq? c self) (throw-jvm 'IllegalArgumentException jolt-nil))
                       (fold-left (lambda (ch x) (pbq-offer! self x)) #f (jxc-elems c))))
      (cons "forEach" (lambda (self f)
                        (when (jolt-nil? f) (jx-npe))
                        (for-each (lambda (x) (jolt-fi-call f "accept" x)) (pbq-snapshot self))
                        jolt-nil)))))

(jx-class! "jx-pbq" "java.util.concurrent.PriorityBlockingQueue"
           '("java.util.AbstractQueue" "java.util.concurrent.BlockingQueue" "java.io.Serializable"))
(register-host-methods! "jx-pbq" priority-blocking-queue-methods)
(register-bq-itr! "jx-pbq-itr" "java.util.concurrent.PriorityBlockingQueue$Itr")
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
           (when (jolt-nil? x) (tm-ctor-npe "java.util.Collection.toArray()" "c"))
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

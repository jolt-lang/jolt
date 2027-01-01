;; streams.ss — java.util.stream for the Chez host.
;;
;; Clojure 1.12 reads a Stream through stream-seq! / stream-reduce! /
;; stream-transduce! / stream-into! (all over its .iterator), and Java APIs hand
;; streams back, so a Stream here is a real value: a one-shot pipeline over a
;; lazy jolt seq. An intermediate op (map, filter, limit, …) consumes its stream
;; and answers a new one over the transformed seq; a terminal op (forEach,
;; collect, reduce, iterator, …) consumes it and answers a value. A second use of
;; a consumed stream raises the JVM's IllegalStateException.
;;
;; The function argument of every op is a java.util.function interface, so it
;; goes through jolt-fi-call (records-dispatch.ss): a Clojure fn is invoked, and a
;; reify of the interface has its method called by name. The method name depends
;; on the stream's element kind — an IntStream's map takes an IntUnaryOperator,
;; whose method is applyAsInt — which is why the kind rides on the tag.
;;
;; Loaded after host-static-classes.ss (Optional, the ArrayList/HashSet shims,
;; jcoll-*), natives-array.ss (arrays) and lazy-bridge.ss (jolt-make-lazy-seq).

;; tag -> element kind. The tag is also the class model's handle (class-hierarchy.ss
;; jhost-tag->fqn): a Stream is a ReferencePipeline, an IntStream an IntPipeline.
(define stream-tags '(("stream" . ref) ("int-stream" . int) ("long-stream" . long)
                      ("double-stream" . double)))
(define-jhost-tag-pred (stream? t) (and (assoc t stream-tags) #t))
;; a stream made here has the very string of its row for a tag
(define (stream-kind s)
  (let ((t (jhost-tag s)))
    (cdr (or (assq t stream-tags) (assoc t stream-tags)))))
(define (kind-tag k) (car (find (lambda (p) (eq? (cdr p) k)) stream-tags)))
;; state: #(seq consumed? close-handlers source origin ops): close-handlers is the
;; head stream's list, newest first, and the head itself in a stream derived from
;; it, for closing any stage of a pipeline runs them all, once. source is the
;; collection a Collection.stream() came from, whose own spliterator a head
;; stream hands back. origin and ops describe the pipeline for count and for
;; Stream.spliterator (jutil-coll-views.ss): origin is what the head was made from —
;; (coll . c), (array . n), (range . n), (iterate), (generate), (concat a . b) with
;; an (origin . ops) for both, or #f — and ops the intermediate operations since,
;; newest first, each a symbol or (op . arg). A flatMap's arg is a box with the stream
;; it is reading, or #f.
(define (make-stream kind seq) (make-jhost (kind-tag kind) (vector seq #f '() #f #f '())))
(define (make-stream-from kind seq origin)
  (let ((s (make-stream kind seq))) (vector-set! (jhost-state s) 4 origin) s))
(define (stream-source s) (vector-ref (jhost-state s) 3))
(define (stream-origin s)
  (or (vector-ref (jhost-state s) 4) (and (stream-source s) (cons 'coll (stream-source s)))))
(define (stream-ops s) (vector-ref (jhost-state s) 5))

;; Take a stream's elements, marking it used: every op, intermediate or
;; terminal, links or consumes the stream it is called on exactly once. The stream
;; lets go of them, so one that a program still holds, to close it, keeps none.
(define (stream-take! s)
  (stream-need-unused s)
  (let* ((st (jhost-state s)) (xs (vector-ref st 0)))
    (vector-set! st 0 jolt-nil)
    (vector-set! st 1 #t)
    xs))
(define (stream-need-unused s)
  (when (vector-ref (jhost-state s) 1)
    (throw-jvm 'IllegalStateException "stream has already been operated upon or closed")))
(define (stream-head s)
  (let ((h (vector-ref (jhost-state s) 2))) (if (jhost? h) h s)))
;; An intermediate op: a new stream of KIND over (f seq).
(define (stream-derive s kind f . op)
  ;; OP names the operation for the pipeline description (none: it changes
  ;; nothing a spliterator reports)
  (let* ((n (make-stream kind (f (stream-take! s)))) (nst (jhost-state n)))
    (vector-set! nst 2 (stream-head s))
    (vector-set! nst 4 (stream-origin s))
    (vector-set! nst 5 (cons (if (pair? op) (car op) 'same) (stream-ops s)))
    n))

;; ---- closing --------------------------------------------------------------------
;; The close handlers HS, newest first: each runs whatever an older one did, and the
;; first error gets out with the others' suppressed.
(define (run-close-handlers! hs)
  (unless (null? hs)
    (body-then-close (lambda () (run-close-handlers! (cdr hs)))
                     (lambda () (jolt-fi-call (car hs) "run")))))
(define (stream-close! s)
  (vector-set! (jhost-state s) 0 jolt-nil)
  (vector-set! (jhost-state s) 1 #t)
  (body-then-close
    (lambda () (for-each stream-close-flat! (stream-flats s)))
    (lambda ()
      (let* ((st (jhost-state (stream-head s))) (hs (vector-ref st 2)))
        (vector-set! st 2 '())
        (run-close-handlers! hs)))))
(define (stream-on-close! s h)
  (stream-need-unused s)
  (jutil-need-arg h)
  (let ((st (jhost-state (stream-head s))))
    (vector-set! st 2 (cons h (vector-ref st 2)))
    s))
;; A flatMap closes each stream its function gave once that one's elements are through.
;; FLAT is the box in the operation's description.
(define (stream-close-flat! flat)
  (let ((inner (unbox flat)))
    (when inner
      (set-box! flat #f)
      (stream-close! inner))))
(define (stream-flats s)
  (let loop ((ops (stream-ops s)))
    (cond ((null? ops) '())
          ((and (pair? (car ops)) (eq? (caar ops) 'flat)) (cons (cdar ops) (loop (cdr ops))))
          (else (loop (cdr ops))))))
;; A terminal operation: (WALK xs) over the elements. One that stops early or fails
;; leaves a flatMap in the middle of a stream, which is closed too.
(define (stream-run s walk)
  (let ((xs (stream-take! s)) (flats (stream-flats s)))
    (if (null? flats)
        (walk xs)
        (let ((answer jolt-nil))
          (body-then-close (lambda () (set! answer (walk xs)))
                           (lambda () (for-each stream-close-flat! flats)))
          answer))))

;; ---- the pipeline: one element at a time ----------------------------------------
;; A JDK stream pulls each element through every stage before the next one, and
;; a short-circuiting terminal (anyMatch, findFirst, limit) stops pulling. The
;; stages here are lazy seqs that realize ONE element per cell, whatever the
;; source's chunking: map/filter over a vector would otherwise run a whole
;; 32-element chunk through one stage before the next saw any of it.
(define (st-lazy thunk) (jolt-make-lazy-seq thunk))
(define (st-cell x rest) (make-cseq x rest sk-cons jolt-nil))
;; The rest of a cell WITHOUT realizing it: a stage's cell holds its rest as a
;; lazy seq, and pulling that is the next element's work, not this one's.
(define (st-rest q)
  (if (cseq? q)
      (let ((t (cseq-tail q))) (if (jolt-lazyseq? t) t (jolt-rest q)))
      (jolt-rest q)))
(define (st-map f xs)
  (st-lazy (lambda ()
             (let ((q (jolt-seq xs)))
               (if (jolt-nil? q) jolt-nil
                   (st-cell (f (jolt-first q)) (st-map f (st-rest q))))))))
(define (st-filter keep? xs)
  (st-lazy (lambda ()
             (let loop ((q (jolt-seq xs)))
               (cond ((jolt-nil? q) jolt-nil)
                     ((keep? (jolt-first q)) (st-cell (jolt-first q) (st-filter keep? (st-rest q))))
                     (else (loop (jolt-seq (st-rest q)))))))))
;; limit(n): after the n-th element nothing more is pulled
(define (st-take n xs)
  (if (<= n 0)
      jolt-nil
      (st-lazy (lambda ()
                 (let ((q (jolt-seq xs)))
                   (if (jolt-nil? q) jolt-nil
                       (st-cell (jolt-first q) (st-take (- n 1) (st-rest q)))))))))
(define (st-drop n xs)
  (st-lazy (lambda ()
             (let loop ((n n) (q (jolt-seq xs)))
               (if (or (<= n 0) (jolt-nil? q)) q (loop (- n 1) (jolt-seq (st-rest q))))))))
(define (st-take-while keep? xs)
  (st-lazy (lambda ()
             (let ((q (jolt-seq xs)))
               (if (or (jolt-nil? q) (not (keep? (jolt-first q)))) jolt-nil
                   (st-cell (jolt-first q) (st-take-while keep? (st-rest q))))))))
(define (st-drop-while drop? xs)
  (st-lazy (lambda ()
             (let loop ((q (jolt-seq xs)))
               (if (and (not (jolt-nil? q)) (drop? (jolt-first q))) (loop (jolt-seq (st-rest q))) q)))))
;; flatMap: each element's seqable in turn, and (DONE!) when one has ended
(define (st-append inner done! rest)
  (st-lazy (lambda ()
             (let ((q (jolt-seq inner)))
               (cond ((jolt-nil? q) (done!) (jolt-seq rest))
                     (else (st-cell (jolt-first q) (st-append (st-rest q) done! rest))))))))
(define (st-flat-map f done! xs)
  (st-lazy (lambda ()
             (let loop ((q (jolt-seq xs)))
               (if (jolt-nil? q) jolt-nil
                   (let ((inner (jolt-seq (f (jolt-first q)))))
                     (cond ((jolt-nil? inner) (done!) (loop (jolt-seq (st-rest q))))
                           (else (jolt-seq (st-append inner done! (st-flat-map f done! (st-rest q))))))))))))
(define (st-distinct xs)
  (let ((seen (make-hashtable hm-hash hm-key=?)))
    (let walk ((xs xs))
      (st-lazy (lambda ()
                 (let loop ((q (jolt-seq xs)))
                   (cond ((jolt-nil? q) jolt-nil)
                         ((hashtable-contains? seen (jolt-first q)) (loop (jolt-seq (st-rest q))))
                         (else (hashtable-set! seen (jolt-first q) #t)
                               (st-cell (jolt-first q) (walk (st-rest q)))))))))))

;; Terminal walks. stream-fold pulls every element in order, so the stages'
;; side effects interleave per element as the JDK's do; stream-find stops at the
;; first element PRED accepts and answers it boxed in a list, or #f.
(define (stream-fold s acc f)
  (stream-run s
    (lambda (xs)
      (let loop ((q (jolt-seq xs)) (acc acc))
        (if (jolt-nil? q) acc (loop (jolt-next q) (f acc (jolt-first q))))))))
(define (stream-list! s) (reverse (stream-fold s '() (lambda (acc x) (cons x acc)))))
(define (stream-find s pred)
  (stream-run s
    (lambda (xs)
      (let loop ((q (jolt-seq xs)))
        (cond ((jolt-nil? q) #f)
              ((pred (jolt-first q)) (list (jolt-first q)))
              (else (loop (jolt-next q))))))))
;; The Optional of what a walk found: #f, or a value in a list. Optional.of refuses a nil.
(define (stream-optional r)
  (cond (r (jutil-need-arg (car r)) (jt-optional #t (car r)))
        (else jt-optional-empty)))
;; A stream whose size its source and operations tell is counted without pulling an
;; element, so nothing a program put in the pipeline runs.
(define (stream-count s)
  (stream-need-unused s)
  (let* ((ops (stream-ops s)) (c (stream-source s))
         (size (cond ((exists spl-unsizes? ops) #f)
                     ;; a java collection's own stream: there is nothing to run
                     ((and c (null? ops) (jutil-coll-kind c)) (jutil-size c))
                     (else (let ((shape (stream-shape s)))
                             (and (spl-sized-flags? (car shape)) (cdr shape)))))))
    (cond (size (stream-take! s) size)
          (else (stream-fold s 0 (lambda (n _) (+ n 1)))))))

;; The functional-interface method names per kind, for the ops whose argument
;; type follows the stream's element type.
(define (kind-unary-method k)
  (case k ((int) "applyAsInt") ((long) "applyAsLong") ((double) "applyAsDouble") (else "apply")))
(define (kind-binary-method k) (kind-unary-method k))
(define (kind-supplier-method k)
  (case k ((int) "getAsInt") ((long) "getAsLong") ((double) "getAsDouble") (else "get")))
;; What a function gave a primitive stream, as the JVM's applyAsInt, applyAsLong
;; or applyAsDouble returns it: RT.intCast, longCast or doubleCast of the value,
;; so a Float is a number and a nil or a keyword is refused there and then.
(define (kind-coerce k v)
  (case k
    ((int) (jolt-int-cast v))
    ((long) (jolt-long-cast v))
    ((double) (jolt-unbox-double v))
    (else v)))
(define (clj f) (var-deref "clojure.core" f))

(define (stream-map s method kind)
  (lambda (f)
    (stream-derive s kind
      (lambda (xs) (st-map (lambda (x) (kind-coerce kind (jolt-fi-call f method x))) xs))
      'map)))

;; ---- sums and extremes ----------------------------------------------------------
;; A primitive stream's running total, as sum, average and summaryStatistics keep
;; it. Integers total in a long, which wraps; IntStream.sum, whose answer is an
;; int, wraps that again. Doubles total as the JDK's Collectors.sumWithCompensation
;; does, in #vfl(sum, compensation, plain sum): Kahan's sum, whose error does not
;; grow with the count. It starts at 0.0, so nothing and -0.0 both total 0.0.
(define (make-total k) (if (eq? k 'double) (flvector 0.0 0.0 0.0) (box 0)))
(define (total-add! t x)
  (if (box? t)
      (set-box! t (+ (unbox t) x))
      (let* ((sum (flvector-ref t 0)) (y (fl- x (flvector-ref t 1))) (v (fl+ sum y)))
        (flvector-set! t 1 (fl- (fl- v sum) y))
        (flvector-set! t 0 v)
        (flvector-set! t 2 (fl+ (flvector-ref t 2) x)))))
;; computeFinalSum: the plain sum answers where compensating an infinity gave NaN
(define (total-value t)
  (if (box? t)
      (jolt-wrap64 (unbox t))
      (let ((v (fl- (flvector-ref t 0) (flvector-ref t 1))) (plain (flvector-ref t 2)))
        (if (and (nan? v) (infinite? plain)) plain v))))
(define (total-average t n) (fl/ (inexact (total-value t)) (fixnum->flonum n)))

(define (stream-sum s)
  (case (stream-kind s)
    ((double) (let ((t (make-total 'double)))
                (stream-fold s jolt-nil (lambda (_ x) (total-add! t x) jolt-nil))
                (total-value t)))
    ((int) (let ((n (stream-fold s 0 +))) (if (unc-int-fx? n) n (jvm-wrap n 32))))
    (else (jolt-wrap64 (stream-fold s 0 +)))))
(define (stream-average s)
  (let* ((t (make-total (stream-kind s)))
         (n (stream-fold s 0 (lambda (n x) (total-add! t x) (fx+ n 1)))))
    (if (fx=? n 0) jt-optional-empty (jt-optional #t (total-average t n)))))

(define (stream-reduce s args)
  (let ((k (stream-kind s)))
    (cond
      ;; reduce(BinaryOperator) -> Optional
      ((null? (cdr args))
       (let ((r (stream-fold s #f (lambda (acc x)
                                    (if acc
                                        (list (kind-coerce k (jolt-fi-call (car args) (kind-binary-method k) (car acc) x)))
                                        (list x))))))
         (stream-optional r)))
      ;; reduce(identity, accumulator [, combiner]) — sequential, so the
      ;; combiner never runs
      (else
       (stream-fold s (kind-coerce k (car args))
         (lambda (a x) (kind-coerce k (jolt-fi-call (cadr args) (kind-binary-method k) a x))))))))

;; ---- Collectors ---------------------------------------------------------------
;; A Collector is a finisher over the element list; collect(Collector) applies it.
;; groupingBy / partitioningBy hand each group's list to their downstream
;; collector's finisher, which is the JDK's composition.
(define (make-collector f) (make-jhost "stream-collector" f))
(define (collector? x) (and (jhost? x) (string=? (jhost-tag x) "stream-collector")))
(define (collector-finish c xs) ((jhost-state c) xs))
(define (joining . args)
  (let ((sep (if (pair? args) (jolt-str-piece (car args)) ""))
        (pre (if (and (pair? args) (pair? (cdr args))) (jolt-str-piece (cadr args)) ""))
        (suf (if (and (pair? args) (pair? (cdr args))) (jolt-str-piece (caddr args)) ""))
        ;; a nil among the elements reads "null", as String.valueOf has it
        (piece (lambda (x)
                 (cond ((string? x) x)
                       ((jolt-nil? x) "null")
                       (else (jolt-checkcast "java.lang.CharSequence" x) (jolt-str-piece x))))))
    (make-collector
     (lambda (xs)
       (string-append pre (jolt-str-join-sep (map-flat piece xs) sep) suf)))))
(define (collector-to-list) (make-collector (lambda (xs) (make-arraylist xs))))
(define (st-put! m k v) (record-method-dispatch m "put" (list->cseq (list k v))))
;; Group XS by (classify x) in encounter order: an alist of (key . reversed-members).
(define (st-group classify xs)
  (let ((tbl (make-hashtable hm-hash hm-key=?)) (order '()))
    (for-each (lambda (x)
                (let ((k (classify x)))
                  (when (jolt-nil? k) (throw-jvm 'NullPointerException "element cannot be mapped to a null key"))
                  (unless (hashtable-contains? tbl k) (set! order (cons k order)))
                  (hashtable-update! tbl k (lambda (l) (cons x l)) '())))
              xs)
    (map (lambda (k) (cons k (reverse (hashtable-ref tbl k '())))) (reverse order))))
;; groupingBy(classifier [, mapFactory] [, downstream]): a HashMap of key -> the
;; downstream's result over that key's elements (toList's ArrayList by default).
(define collectors-grouping-by
  (case-lambda
    ((f) (collectors-grouping-by f (collector-to-list)))
    ((f down) (collectors-grouping-by f (lambda () (host-new "java.util.HashMap")) down))
    ((f factory down)
     (make-collector
      (lambda (xs)
        (let ((m (jolt-fi-call factory "get")))
          (for-each (lambda (g) (st-put! m (car g) (collector-finish down (cdr g))))
                    (st-group (lambda (x) (jolt-fi-call f "apply" x)) xs))
          m))))))
;; partitioningBy(predicate [, downstream]): {false …, true …}, both keys always
(define collectors-partitioning-by
  (case-lambda
    ((p) (collectors-partitioning-by p (collector-to-list)))
    ((p down)
     (make-collector
      (lambda (xs)
        (let loop ((xs xs) (no '()) (yes '()))
          (cond ((null? xs)
                 (let ((m (host-new "java.util.HashMap")))
                   (st-put! m #f (collector-finish down (reverse no)))
                   (st-put! m #t (collector-finish down (reverse yes)))
                   m))
                ((jolt-truthy? (jolt-fi-call p "test" (car xs))) (loop (cdr xs) no (cons (car xs) yes)))
                (else (loop (cdr xs) (cons (car xs) no) yes)))))))))
;; toMap(keyMapper, valueMapper [, merge [, mapFactory]]): the map's own putIfAbsent or
;; merge decides; a duplicate key with no merge function is an IllegalStateException.
(define collectors-to-map
  (case-lambda
    ((kf vf) (collectors-to-map kf vf #f (lambda () (host-new "java.util.HashMap"))))
    ((kf vf merge) (collectors-to-map kf vf merge (lambda () (host-new "java.util.HashMap"))))
    ((kf vf merge factory)
     (make-collector
      (lambda (xs)
        (let ((m (jolt-fi-call factory "get")))
          (for-each
           (lambda (x)
             (let* ((k (jolt-fi-call kf "apply" x)) (v (jolt-fi-call vf "apply" x)))
               (jutil-need-arg v)
               (if merge
                   (record-method-dispatch m "merge" (list->cseq (list k v merge)))
                   (let ((old (record-method-dispatch m "putIfAbsent" (list->cseq (list k v)))))
                     (unless (jolt-nil? old)
                       (throw-jvm 'IllegalStateException
                                  (string-append "Duplicate key " (jolt-str-piece k)
                                                 " (attempted merging values "
                                                 (jolt-str-piece old) " and "
                                                 (jolt-str-piece v) ")")))))))
           xs)
          m))))))
(let ((statics
       (list (cons "toList" collector-to-list)
             (cons "toUnmodifiableList" (lambda () (make-collector (lambda (xs) (make-immutable-list xs)))))
             (cons "toSet" (lambda () (make-collector (lambda (xs) (host-new "java.util.HashSet" (list->cseq xs))))))
             (cons "toUnmodifiableSet" (lambda () (make-collector (lambda (xs) (apply jolt-hash-set xs)))))
             (cons "counting" (lambda () (make-collector (lambda (xs) (length xs)))))
             (cons "joining" joining)
             (cons "groupingBy" collectors-grouping-by)
             (cons "partitioningBy" collectors-partitioning-by)
             (cons "toMap" collectors-to-map)
             (cons "summingInt"
                   (lambda (f)
                     (jutil-need-arg f)
                     (make-collector
                       (lambda (xs)
                         (let loop ((xs xs) (sum 0))
                           (if (null? xs)
                               (->num (jolt-box-int sum))
                               (loop (cdr xs) (+ sum (jolt-box-int (jolt-fi-call f "applyAsInt" (car xs)))))))))))
             (cons "summingLong"
                   (lambda (f)
                     (jutil-need-arg f)
                     (make-collector
                       (lambda (xs)
                         (let loop ((xs xs) (sum 0))
                           (if (null? xs)
                               (->num (jolt-box-long sum))
                               (loop (cdr xs) (+ sum (jolt-box-long (jolt-fi-call f "applyAsLong" (car xs)))))))))))
             (cons "summingDouble"
                   (lambda (f)
                     (jutil-need-arg f)
                     (make-collector
                       (lambda (xs)
                         (let loop ((xs xs) (sum 0.0))
                           (if (null? xs)
                               sum
                               (loop (cdr xs) (+ sum (jolt-unbox-double (jolt-fi-call f "applyAsDouble" (car xs))))))))))))))
  (register-class-statics! "Collectors" statics)
  (register-class-statics! "java.util.stream.Collectors" statics))

;; collect(Collector) or collect(supplier, accumulator, combiner)
(define (stream-collect s args)
  (cond
    ((and (pair? args) (null? (cdr args)) (collector? (car args)))
     (collector-finish (car args) (stream-list! s)))
    ((fx=? (length args) 3)
     (let ((acc (jolt-fi-call (car args) "get")))
       (stream-fold s #f (lambda (_ x) (jolt-fi-call (cadr args) "accept" acc x)))
       acc))
    (else (throw-jvm 'IllegalArgumentException "collect expects a Collector or (supplier accumulator combiner)"))))

(define (stream-to-array s args)
  (let ((xs (stream-list! s)) (k (stream-kind s)))
    (if (pair? args)
        ;; toArray(IntFunction<A[]> generator): the generator sizes the array
        (let ((arr (jolt-fi-call (car args) "apply" (length xs))))
          (let loop ((i 0) (xs xs))
            (unless (null? xs) (ja-set! arr i (car xs)) (loop (fx+ i 1) (cdr xs))))
          arr)
        (make-jolt-array (list->vector xs) (case k ((int) 'int) ((long) 'long) ((double) 'double) (else 'object))))))

;; The extreme element by PICK, of two elements the one to keep
(define (stream-best s pick)
  (stream-optional (stream-fold s #f (lambda (best x) (if best (list (pick (car best) x)) (list x))))))

;; ---- IntSummaryStatistics & co ---------------------------------------------------
;; state #(count total min max), total as make-total keeps it; an empty one's
;; min and max are the type's extremes.
(define (summary-tag k)
  (case k ((int) "int-summary-stats") ((long) "long-summary-stats") (else "double-summary-stats")))
(define (summary-of s)
  (let* ((k (stream-kind s))
         (st (case k
               ((int) (vector 0 (make-total k) 2147483647 -2147483648))
               ((long) (vector 0 (make-total k) 9223372036854775807 -9223372036854775808))
               (else (vector 0 (make-total k) +inf.0 -inf.0)))))
    (stream-fold s jolt-nil
      (lambda (_ x)
        (vector-set! st 0 (fx+ 1 (vector-ref st 0)))
        (total-add! (vector-ref st 1) x)
        (vector-set! st 2 (jolt-math-min (vector-ref st 2) x))
        (vector-set! st 3 (jolt-math-max (vector-ref st 3) x))
        jolt-nil))
    (make-jhost (summary-tag k) st)))
(define (summary-sum self) (total-value (vector-ref (jhost-state self) 1)))
(define (summary-average self)
  (let ((st (jhost-state self)))
    (if (fx=? 0 (vector-ref st 0)) 0.0 (total-average (vector-ref st 1) (vector-ref st 0)))))
(define (summary-methods name int?)
  (let ((fmt (lambda (x) (jolt-invoke (clj "format") "%f" (inexact x)))))
    (list (cons "getCount" (lambda (self) (vector-ref (jhost-state self) 0)))
          (cons "getSum" summary-sum)
          (cons "getMin" (lambda (self) (vector-ref (jhost-state self) 2)))
          (cons "getMax" (lambda (self) (vector-ref (jhost-state self) 3)))
          (cons "getAverage" summary-average)
          (cons "toString"
                (lambda (self)
                  (let* ((st (jhost-state self))
                         (num (lambda (x) (if int? (number->string x) (fmt x)))))
                    (string-append name "{count=" (number->string (vector-ref st 0))
                                   ", sum=" (num (summary-sum self))
                                   ", min=" (num (vector-ref st 2))
                                   ", average=" (fmt (summary-average self))
                                   ", max=" (num (vector-ref st 3)) "}")))))))
(register-host-methods! "int-summary-stats" (summary-methods "IntSummaryStatistics" #t))
(register-host-methods! "long-summary-stats" (summary-methods "LongSummaryStatistics" #t))
(register-host-methods! "double-summary-stats" (summary-methods "DoubleSummaryStatistics" #f))
(register-str-render! (lambda (x) (and (jhost? x) (member (jhost-tag x) '("int-summary-stats" "long-summary-stats" "double-summary-stats")) #t))
                      (lambda (x) (record-method-dispatch x "toString" jolt-nil)))

;; mapMulti(BiConsumer<T, Consumer<R>>): the mapper pushes any number of results
;; into the sink it is handed; they follow in order.
(define (make-stream-sink) (make-jhost "stream-sink" (vector '())))
(register-host-methods! "stream-sink"
  (list (cons "accept" (lambda (self x)
                         (vector-set! (jhost-state self) 0 (cons x (vector-ref (jhost-state self) 0)))
                         jolt-nil))))

(define (st-test p) (lambda (x) (jolt-truthy? (jolt-fi-call p "test" x))))
;; sorted reads its elements when the first is asked for
(define (stream-sort s cmp op)
  (stream-derive s (stream-kind s)
    (lambda (xs) (st-lazy (lambda () (list->cseq (jcoll-sorted (seq->list (jolt-seq xs)) cmp)))))
    op))
;; The methods that Stream and its primitive kinds do not share: K's own.
(define (stream-own-methods k)
  (define (mapping name method kind) (cons name (lambda (s f) ((stream-map s method kind) f))))
  ;; a widening keeps every flag (the JDK's asDoubleStream / asLongStream)
  (define as-long (cons "asLongStream" (lambda (s) (stream-derive s 'long (lambda (xs) xs)))))
  (define as-double
    (cons "asDoubleStream" (lambda (s) (stream-derive s 'double (lambda (xs) (st-map inexact xs)) 'same))))
  (define map-to-int (mapping "mapToInt" "applyAsInt" 'int))
  (define map-to-long (mapping "mapToLong" "applyAsLong" 'long))
  (define map-to-double (mapping "mapToDouble" "applyAsDouble" 'double))
  (if (eq? k 'ref)
      (list map-to-int map-to-long map-to-double
            (cons "sorted"
                  (case-lambda
                    ((s) (stream-sort s jolt-nil 'sorted))
                    ((s cmp)
                     (when (jolt-nil? cmp) (throw-jvm 'NullPointerException jolt-nil))
                     (stream-sort s cmp 'sorted-by))))
            ;; Stream.toList is an unmodifiable List (ImmutableCollections$ListN)
            (cons "toList" (lambda (s) (make-immutable-list (stream-list! s))))
            (cons "min" (lambda (s cmp)
                          (let ((less? (cmp->less cmp)))
                            (stream-best s (lambda (best x) (if (less? x best) x best))))))
            (cons "max" (lambda (s cmp)
                          (let ((less? (cmp->less cmp)))
                            (stream-best s (lambda (best x) (if (less? best x) x best)))))))
      (append
        (case k
          ((int) (list map-to-long map-to-double as-long as-double))
          ((long) (list map-to-int map-to-double as-double))
          (else (list map-to-int map-to-long)))
        (list
          (mapping "mapToObj" "apply" 'ref)
          (cons "boxed" (lambda (s) (stream-derive s 'ref (lambda (xs) xs))))
          (cons "sorted" (lambda (s) (stream-sort s jolt-nil 'sorted)))
          (cons "sum" stream-sum)
          (cons "average" stream-average)
          (cons "summaryStatistics" summary-of)
          ;; by Math.min and Math.max: -0.0 is below 0.0, and a NaN wins
          (cons "min" (lambda (s) (stream-best s jolt-math-min)))
          (cons "max" (lambda (s) (stream-best s jolt-math-max)))))))
(define (stream-find-first s) (stream-optional (stream-find s (lambda (x) #t))))
(define (stream-cut s op f n)
  (let ((n (jnum->exact n)))
    (when (< n 0) (throw-jvm 'IllegalArgumentException (number->string n)))
    (stream-derive s (stream-kind s) (lambda (xs) (f n xs)) (cons op n))))
(define (stream-methods)
  (list
   ;; --- intermediate ------------------------------------------------------
   (cons "map" (lambda (s f) ((stream-map s (kind-unary-method (stream-kind s)) (stream-kind s)) f)))
   (cons "filter" (lambda (s p) (stream-derive s (stream-kind s) (lambda (xs) (st-filter (st-test p) xs)) 'filter)))
   (cons "flatMap" (lambda (s f)
                     (let ((flat (box #f)))
                       (stream-derive s (stream-kind s)
                         (lambda (xs)
                           (st-flat-map (lambda (x)
                                          (let ((r (jolt-fi-call f "apply" x)))
                                            (cond ((stream? r) (set-box! flat r) (stream-take! r))
                                                  (else r))))
                                        (lambda () (stream-close-flat! flat))
                                        xs))
                         (cons 'flat flat)))))
   (cons "mapMulti" (lambda (s f)
                      (stream-derive s (stream-kind s)
                        (lambda (xs)
                          (st-flat-map (lambda (x)
                                         (let ((sink (make-stream-sink)))
                                           (jolt-fi-call f "accept" x sink)
                                           (list->cseq (reverse (vector-ref (jhost-state sink) 0)))))
                                       void
                                       xs))
                        'flat)))
   (cons "peek" (lambda (s f)
                  (stream-derive s (stream-kind s)
                    (lambda (xs) (st-map (lambda (x) (jolt-fi-call f "accept" x) x) xs))
                    'same)))
   (cons "limit" (lambda (s n) (stream-cut s 'limit st-take n)))
   (cons "skip" (lambda (s n) (stream-cut s 'skip st-drop n)))
   (cons "distinct" (lambda (s) (stream-derive s (stream-kind s) st-distinct 'distinct)))
   (cons "takeWhile" (lambda (s p) (stream-derive s (stream-kind s) (lambda (xs) (st-take-while (st-test p) xs)) 'filter)))
   (cons "dropWhile" (lambda (s p) (stream-derive s (stream-kind s) (lambda (xs) (st-drop-while (st-test p) xs)) 'filter)))
   ;; sequential execution is all there is, so these are the stream itself
   (cons "sequential" (lambda (s) s)) (cons "parallel" (lambda (s) s))
   (cons "unordered" (lambda (s) (stream-derive s (stream-kind s) (lambda (xs) xs) 'unordered)))
   (cons "isParallel" (lambda (s) #f))
   (cons "onClose" stream-on-close!)
   (cons "close" stream-close!)
   ;; --- terminal ------------------------------------------------------------
   ;; nothing is pulled until hasNext or next asks for it
   (cons "iterator" (lambda (s) (make-jiterator (stream-take! s))))
   (cons "forEach" (lambda (s f) (stream-fold s jolt-nil (lambda (_ x) (jolt-fi-call f "accept" x) jolt-nil))))
   (cons "forEachOrdered" (lambda (s f) (stream-fold s jolt-nil (lambda (_ x) (jolt-fi-call f "accept" x) jolt-nil))))
   (cons "toArray" (lambda (s . gen) (stream-to-array s gen)))
   (cons "collect" (lambda (s . args) (stream-collect s args)))
   (cons "reduce" (lambda (s . args) (stream-reduce s args)))
   (cons "count" stream-count)
   ;; the short-circuiting terminals stop at the first deciding element
   (cons "anyMatch" (lambda (s p) (and (stream-find s (st-test p)) #t)))
   (cons "allMatch" (lambda (s p) (not (stream-find s (lambda (x) (not ((st-test p) x)))))))
   (cons "noneMatch" (lambda (s p) (not (stream-find s (st-test p)))))
   (cons "findFirst" stream-find-first)
   (cons "findAny" stream-find-first)))
(for-each (lambda (p) (register-host-methods! (car p) (append (stream-own-methods (cdr p)) (stream-methods))))
          stream-tags)

;; CharSequence.chars / codePoints: an IntStream of the characters. jolt's
;; strings hold code points, so the two answer the same. String's arms
;; (natives-str.ss) and the builders' both come here.
(define (string->int-stream s)
  (make-stream 'int (list->cseq (map char->integer (string->list s)))))
(define (string->line-stream s) (make-stream 'ref (list->cseq (string-lines s))))
;; BufferedReader.lines: a line is read when the stream is asked for it, as a program may
;; read on where the stream stopped. (HELD rdr) is the next line when the reader has all
;; of it already, else #f (stream-lock.ss stream-held). So only (NEXT rdr), the line or #f
;; at the end, can fail, and an IOException is UncheckedIOException then (nio-file.ss).
(define (reader-line-stream rdr held next)
  (define (more)
    (let ((line (or (stream-held rdr (held rdr))
                    (unchecked-io (lambda () (stream-call rdr #f (next rdr)))))))
      (if line (cseq-lazy line more) jolt-nil)))
  (make-stream 'ref (st-lazy more)))
(for-each (lambda (tag)
            (register-host-methods! tag
              (list (cons "chars" (lambda (self) (string->int-stream (sb-str* self))))
                    (cons "codePoints" (lambda (self) (string->int-stream (sb-str* self)))))))
          '("string-builder" "string-buffer"))
;; a stream seqs and reduces like the iterator it is, so (seq s) / (into [] s)
;; and a reify over it see its elements (consuming it, as any iteration does)
(register-seq-arm! stream? (lambda (s) (jolt-seq (stream-take! s))))

;; The primitive streams' optionals read through getAsInt / getAsLong /
;; getAsDouble (OptionalInt and its siblings), which is what an IntStream's
;; min / max / findFirst / average hand back here.
(let ((get (lambda (o) (if (opt-present? o) (opt-value o) (throw-jvm 'NoSuchElementException "No value present")))))
  (register-host-methods! "optional"
    (list (cons "getAsInt" get) (cons "getAsLong" get) (cons "getAsDouble" get))))

;; ---- sources -----------------------------------------------------------------
;; Stream.of(T... values): one array argument IS the values, as the varargs
;; arrive from Clojure; anything else is the elements spelled out.
(define (stream-of kind)
  (lambda args
    (let ((xs (if (and (pair? args) (null? (cdr args)) (jolt-array? (car args))) (ja->list (car args)) args)))
      (make-stream-from kind (list->cseq xs) (cons 'array (length xs))))))
(define (stream-iterate kind)
  (define (values-from seed f)
    (jolt-iterate (lambda (x) (kind-coerce kind (jolt-fi-call f (kind-unary-method kind) x)))
                  (kind-coerce kind seed)))
  (case-lambda
    ((seed f) (make-stream-from kind (values-from seed f) '(iterate)))
    ;; iterate(seed, hasNext, next) — the for-loop form (JDK 9)
    ((seed has-next f)
     (make-stream-from kind
       (st-take-while (lambda (x) (jolt-truthy? (jolt-fi-call has-next "test" x))) (values-from seed f))
       '(iterate)))))
;; its size is known where both sizes are, and closing it closes both
(define (stream-concat kind)
  (lambda (a b)
    (let* ((made-of (lambda (s) (cons (stream-origin s) (stream-ops s))))
           (s (make-stream-from kind (jolt-concat (stream-take! a) (stream-take! b))
                                (cons 'concat (cons (made-of a) (made-of b))))))
      (stream-on-close! s (lambda () (body-then-close (lambda () (stream-close! a)) (lambda () (stream-close! b))))))))
(define (stream-range closed?)
  (lambda (kind)
    (lambda (from to)
      (let ((from (jnum->exact from)) (to (jnum->exact to)))
        (let ((to (if closed? (+ to 1) to)))
          (make-stream-from kind (jolt-invoke2 (clj "range") from to) (cons 'range (max 0 (- to from)))))))))
;; Stream/IntStream/LongStream/DoubleStream builders.
;; State: #(kind rev-items built?)
(define (stream-builder-tag kind)
  (case kind
    ((int) "int-stream-builder")
    ((long) "long-stream-builder")
    ((double) "double-stream-builder")
    (else "stream-builder")))
(define (make-stream-builder kind)
  (make-jhost (stream-builder-tag kind) (vector kind '() #f)))
(define (stream-builder-add! self x)
  (let ((st (jhost-state self)))
    (when (vector-ref st 2) (throw-jvm 'IllegalStateException jolt-nil))
    (vector-set! st 1 (cons (kind-coerce (vector-ref st 0) x) (vector-ref st 1)))))
(for-each
  (lambda (tag)
    (register-host-methods! tag
      (list (cons "accept" (lambda (self x) (stream-builder-add! self x) jolt-nil))
            (cons "add" (lambda (self x) (stream-builder-add! self x) self))
            (cons "build" (lambda (self)
                            (let ((st (jhost-state self)))
                              (when (vector-ref st 2) (throw-jvm 'IllegalStateException jolt-nil))
                              (vector-set! st 2 #t)
                              (let ((xs (reverse (vector-ref st 1))))
                                (make-stream-from (vector-ref st 0) (list->cseq xs) (cons 'array (length xs))))))))))
  '("stream-builder" "int-stream-builder" "long-stream-builder" "double-stream-builder"))

(define (stream-statics kind)
  (append
   (list (cons "of" (stream-of kind))
         (cons "empty" (lambda () (make-stream-from kind jolt-nil '(empty))))
         (cons "builder" (lambda () (make-stream-builder kind)))
         (cons "iterate" (stream-iterate kind))
         (cons "generate" (lambda (f)
                            (jutil-need-arg f)
                            (make-stream-from kind (jolt-invoke1 (clj "repeatedly")
                                                                 (lambda ()
                                                                   (kind-coerce kind (jolt-fi-call f (kind-supplier-method kind)))))
                                              '(generate))))
         (cons "concat" (stream-concat kind)))
   (if (eq? kind 'ref)
       (list (cons "ofNullable" (lambda (x)
                                  (if (jolt-nil? x)
                                      (make-stream-from 'ref jolt-nil '(empty))
                                      (make-stream-from 'ref (list->cseq (list x)) '(array . 1))))))
       (list (cons "range" ((stream-range #f) kind))
             (cons "rangeClosed" ((stream-range #t) kind))))))
;; One member list per class, registered under both spellings: a fresh closure
;; per spelling re-registers each member with a different value, which the
;; boot's registry-drift check reports.
(for-each
 (lambda (p)
   (let ((members (stream-statics (cdr p))))
     (register-class-statics! (car p) members)
     (register-class-statics! (string-append "java.util.stream." (car p)) members)))
 '(("Stream" . ref) ("IntStream" . int) ("LongStream" . long) ("DoubleStream" . double)))

;; Arrays.stream(array [from to]): an int[]/long[]/double[] is a primitive
;; stream, any other array a Stream.
(register-class-statics! "java.util.Arrays"
  (list (cons "stream"
              (lambda (arr . range)
                (let* ((xs (ja->list arr))
                       (xs (if (pair? range)
                               (let ((from (jnum->exact (car range))) (to (jnum->exact (cadr range))))
                                 ;; Spliterators.checkFromToBounds
                                 (cond ((> from to)
                                        (throw-jvm 'ArrayIndexOutOfBoundsException
                                                   (string-append "origin(" (number->string from) ") > fence("
                                                                  (number->string to) ")")))
                                       ((or (< from 0) (> to (length xs)))
                                        (throw-exc "java.lang.ArrayIndexOutOfBoundsException"
                                                   (if (< from 0) from to))))
                                 (list-head (list-tail xs from) (- to from)))
                               xs)))
                  (make-stream-from (case (jolt-array-kind arr)
                                      ((int) 'int) ((long) 'long) ((double) 'double) (else 'ref))
                                    (list->cseq xs) (cons 'array (length xs))))))))

;; Collection.stream() on every collection that is a java.util.Collection — the
;; persistent vector, set and list and every seq, and the ArrayList / HashSet
;; family. A map is not a Collection (it has no stream method on the JVM), and a
;; string is not either. Lazy: a seq source is streamed without realizing it.
(define (stream-source? x)
  (or (pvec? x) (pset? x) (jolt-seq? x) (jolt-lazyseq? x) (htable-sorted-set? x) (jolt-queue? x) (al-family? x) (hs-hashset? x)
      (jutil-collection? x)))
;; A list that keeps a modCount (ArrayList, LinkedList, Vector) streams live, as
;; its late-binding spliterator does on the JDK: the size and count are taken
;; when the stream first pulls an element, the elements are read as the list
;; stands, and a count that moved by the end of the walk is a
;; ConcurrentModificationException.
(define (stream-live-list l)
  ;; an ArrayList / LinkedList reads its backing directly; a Vector through its
  ;; own size and get. The elements bound at the first pull go out as one chunk
  ;; (the walk reads the list as it stands then), and the count is checked once
  ;; the chunk is used up, before the stream ends.
  (let* ((al? (al-family? l))
         (size (lambda () (if al? (al-cnt l) (jnum->exact (record-method-dispatch l "size" jolt-nil)))))
         (get (lambda (i) (if al? (al-ref l i) (record-method-dispatch l "get" (list->cseq (list (->num i))))))))
    (jolt-make-lazy-seq
      (lambda ()
        (let* ((n (size)) (e (jutil-modcount l))
               (xs (let loop ((i (fx- n 1)) (acc '())) (if (fx<? i 0) acc (loop (fx- i 1) (cons (get i) acc))))))
          ;; realized cells, then one lazy tail that makes the check when the
          ;; walk reaches it
          (let ((end (jolt-make-lazy-seq
                       (lambda () (unless (eqv? e (jutil-modcount l)) (jutil-cme!)) jolt-nil))))
            (fold-right (lambda (x rest) (make-cseq x rest sk-cons jolt-nil)) end xs)))))))
;; Any other collection that keeps a modCount — the hash and tree sets and the
;; map views — streams as its spliterator walks on the JDK: a HashMap's or a
;; TreeMap's binds its elements at the first pull and checks the count once the
;; walk ends; a LinkedHashMap's or LinkedHashSet's (an IteratorSpliterator)
;; walks the collection's fail-fast iterator one element at a time.
(define (stream-list-source? x)
  (or (al-family? x) (cd-sublist? x) (and (jhost? x) (member (jhost-tag x) '("jx-vector" "jx-stack")) #t)))
(define (stream-iterator-seq it)
  (let ((has? (iterator-seq-method it "hasNext")) (next (iterator-seq-method it "next")))
    (let loop ()
      (jolt-make-lazy-seq
        (lambda ()
          (if (jolt-truthy? (has? it))
              (let ((x (next it))) (make-cseq x (loop) sk-cons jolt-nil))
              jolt-nil))))))
(define (stream-live-coll c)
  (jolt-make-lazy-seq
    (lambda ()
      (if (lh-kind c)
          (stream-iterator-seq (record-method-dispatch c "iterator" jolt-nil))
          (let* ((e (jutil-modcount c))
                 (xs (seq->list (jolt-seq c)))
                 (end (jolt-make-lazy-seq
                        (lambda () (unless (eqv? e (jutil-modcount c)) (jutil-cme!)) jolt-nil))))
            (fold-right (lambda (x rest) (make-cseq x rest sk-cons jolt-nil)) end xs))))))
;; any other java.util shim that is a Collection (not a Map)
(define (jutil-collection? x) (and (memq (jutil-coll-kind x) '(set ralist list coll entries)) #t))
(define arm-priority-stream 29)
(register-method-arm! arm-priority-stream
  (lambda (obj name rest)
    (if (and (or (string=? name "stream") (string=? name "parallelStream"))
             (stream-source? obj))
        (if (null? (method-rest-args->list rest))
            (let ((st (make-stream 'ref (if (jutil-modcount obj)
                                            (if (stream-list-source? obj) (stream-live-list obj) (stream-live-coll obj))
                                            (if (or (al-family? obj) (hs-hashset? obj)
                                                    (and (jutil-collection? obj) (not (jx-copies? obj))))
                                            ;; a mutable source is snapshotted, as the JDK's
                                            ;; late-binding spliterator is by the time it runs
                                            (list->cseq (seq->list (jolt-seq obj)))
                                            obj)))))
              (vector-set! (jhost-state st) 3 obj)
              st)
            (dispatch-miss obj name (method-rest-args->list rest)))
        'pass)))

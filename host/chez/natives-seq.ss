;; seq-native shims — native seq fns the overlay assumes are clojure.core
;; natives. Each is a pure fn over the existing seq layer (seq.ss) — collection
;; arities only; the 1-arg transducer arities follow below. Loaded last (after
;; converters.ss for jolt-compare and seq.ss for the reduced record).

;; reduced / reduced? — the box itself is the jolt-reduced record from seq.ss
;; (so the reduce machinery there can see it); these just expose the constructor
;; and predicate. (deref a-reduced) is handled in atoms.ss.
(define (jolt-reduced-new x) (make-jolt-reduced x))
(define (jolt-reduced-pred x) (jolt-reduced? x))
(define (ensure-reduced x) (if (jolt-reduced? x) x (make-jolt-reduced x)))

;; ============================================================================
;; transducers — the 1-arg arity of map/filter/take/... returns a
;; transducer (fn [rf] rf') where rf' is a reducing fn with arities
;; []=init, [acc]=complete, [acc x]=step. rf and the mapping/predicate fns are jolt values, so every
;; call routes through jolt-invoke. A `reduced` step stops the fold — reduce-seq
;; (seq.ss) already short-circuits on a jolt-reduced.
;; ============================================================================
;; Each stage rf is a case-lambda with the exact transducer arities — []=init,
;; [acc]=complete, [acc x]=step — instead of a variadic (lambda a (case (length a)
;; …)). The variadic form allocated a rest-list and walked (length a) on EVERY
;; element, then forwarded through general jolt-invoke; case-lambda dispatches on
;; arity with no rest-list, and the step calls the downstream rf via jolt-invoke2
;; and the mapping/predicate fn via jolt-invoke1 (fixed-arity fast paths). A
;; `reduced` step stops the fold — reduce-seq (seq.ss) short-circuits on it.
;; The map transducer additionally supports multiple inputs ([result input &
;; inputs]) — a multi-collection sequence/transduce, or medley's sequence-padded
;; calling (f acc i1 i2 …) — via a trailing variadic clause, so the single-input
;; hot path stays allocation-free while (rf result (apply f inputs)) still works.
;; A transducer and the reducing fn it makes are the fns the reference's map,
;; filter, ... return, so they carry those fns' JVM class names (Clojure 1.12.6's
;; AOT-compiled clojure.core, where the numbers are fixed): Chez names a closure
;; after the identifier it is bound to, and fn-form-registry.ss maps each name to
;; itself as the class (class (map inc)) reports.
(define-syntax jvm-class-named
  (syntax-rules () ((_ name e) (let ((name e)) name))))
(define (td-map f)
  (jvm-class-named clojure.core$map$fn__5950
    (lambda (rf)
      (jvm-class-named clojure.core$map$fn__5950$fn__5951
        (case-lambda
          (() (jolt-invoke rf))
          ((acc) (jolt-invoke1 rf acc))
          ((acc x) (jolt-invoke2 rf acc (jolt-invoke1 f x)))
          ((acc . xs) (jolt-invoke2 rf acc (apply jolt-invoke f xs))))))))
(define (td-filter pred)
  (jvm-class-named clojure.core$filter$fn__5977
    (lambda (rf)
      (jvm-class-named clojure.core$filter$fn__5977$fn__5978
        (case-lambda
          (() (jolt-invoke rf))
          ((acc) (jolt-invoke1 rf acc))
          ((acc x) (if (jolt-truthy? (jolt-invoke1 pred x))
                       (jolt-invoke2 rf acc x)
                       acc)))))))
(define (td-remove pred) (td-filter (lambda (x) (jolt-not (jolt-invoke1 pred x)))))
;; The count a stateful take or drop steps down from: a Float, a BigDecimal or an
;; AtomicLong by its value. One that is no number is refused at the first element,
;; as the reference's (dec n) is. Both go on while the count is positive, which a NaN
;; never is.
(define (td-count n)
  (cond ((jolt-num-slow? n) (td-count (jolt-need-num (jolt-num-count n))))
        ((and (flonum? n) (nan? n)) 0)
        (else n)))
(define (td-take n)
  (jvm-class-named clojure.core$take$fn__5993
    (lambda (rf)
      (let ((left (td-count n)))
        (jvm-class-named clojure.core$take$fn__5993$fn__5994
          (case-lambda
            (() (jolt-invoke rf))
            ((acc) (jolt-invoke1 rf acc))
            ;; exhausted, as the JVM's: ensure-reduced, so a source that steps
            ;; past a Reduced does not get it wrapped again
            ((acc x) (if (<= left 0)
                         (ensure-reduced acc)
                         (let ((r (jolt-invoke2 rf acc x)))
                           (set! left (- left 1))
                           (if (<= left 0) (ensure-reduced r) r))))))))))
(define (td-drop n)
  (jvm-class-named clojure.core$drop$fn__6009
    (lambda (rf)
      (let ((left (td-count n)))
        (jvm-class-named clojure.core$drop$fn__6009$fn__6010
          (case-lambda
            (() (jolt-invoke rf))
            ((acc) (jolt-invoke1 rf acc))
            ((acc x) (if (> left 0) (begin (set! left (- left 1)) acc)
                         (jolt-invoke2 rf acc x)))))))))
(define (td-take-while pred)
  (jvm-class-named clojure.core$take_while$fn__6001
    (lambda (rf)
      (jvm-class-named clojure.core$take_while$fn__6001$fn__6002
        (case-lambda
          (() (jolt-invoke rf))
          ((acc) (jolt-invoke1 rf acc))
          ((acc x) (if (jolt-truthy? (jolt-invoke1 pred x))
                       (jolt-invoke2 rf acc x)
                       (make-jolt-reduced acc))))))))
(define (td-drop-while pred)
  (jvm-class-named clojure.core$drop_while$fn__6024
    (lambda (rf)
      (let ((dropping #t))
        (jvm-class-named clojure.core$drop_while$fn__6024$fn__6025
          (case-lambda
            (() (jolt-invoke rf))
            ((acc) (jolt-invoke1 rf acc))
            ((acc x) (begin
                       (when (and dropping (not (jolt-truthy? (jolt-invoke1 pred x))))
                         (set! dropping #f))
                       (if dropping acc (jolt-invoke2 rf acc x))))))))))
;; clojure.core's preserving-reduced: rf, but a Reduced it answers comes back
;; wrapped once more. cat reduces each inner coll through it, so the inner reduce
;; stops at the Reduced and answers it unwrapped once, which then ends the outer
;; reduction. The inner coll is walked only that far, so an infinite one is fine.
(define (td-preserving-reduced rf)
  (lambda (acc x)
    (let ((r (jolt-invoke2 rf acc x)))
      (if (jolt-reduced? r) (make-jolt-reduced r) r))))
;; (reduce rrf acc coll) for cat's inner coll. A vector, what a mapcat fn most
;; often returns, goes straight to the vector fold: for a short one, reduce's
;; host-collection hooks and seq cost more than the elements. vec-reduce is a
;; partial fold, so an empty one answers acc untouched, as reduce does.
(define (td-cat-reduce rrf acc coll)
  (if (pvec? coll)
      (reduce-finish (fx=? 0 (pvec-count coll)) acc (vec-reduce rrf acc coll 0))
      (jolt-reduce rrf acc coll)))
;; (mapcat f) transducer: map f, then splice (cat) f's result into rf. The JVM's
;; is (comp (map f) cat), so like map's its step takes several inputs:
;; (sequence (mapcat list) [1 2] [3 4]) is (1 3 2 4) -- and its classes are
;; comp's fn and map's reducing fn.
(define (td-mapcat f)
  (jvm-class-named clojure.core$comp$fn__5895
    (lambda (rf)
      (let ((rrf (td-preserving-reduced rf)))
        (jvm-class-named clojure.core$map$fn__5950$fn__5951
          (case-lambda
            (() (jolt-invoke rf))
            ((acc) (jolt-invoke1 rf acc))
            ((acc x) (td-cat-reduce rrf acc (jolt-invoke1 f x)))
            ((acc x . xs) (td-cat-reduce rrf acc (apply jolt-invoke f x xs)))))))))

;; Canonical Clojure fnil with fixed arities matching JVM clojure.core/fnil:
;; avoids rest-list / jolt-apply on 1..3 args and checks (procedure? f) once at
;; creation. Its variadic arity is registered for jolt-apply (seq.ss
;; jolt-register-variadic-literal!) once per lambda, below, so making an fnil
;; inside a loop takes no lock.
(define fnil-closure
  (case-lambda
    ((f x)
     (if (procedure? f)
         (jvm-class-named clojure.core$fnil$fn__5118
           (case-lambda
             ((a) (f (if (jolt-nil? a) x a)))
             ((a b) (f (if (jolt-nil? a) x a) b))
             ((a b c) (f (if (jolt-nil? a) x a) b c))
             ((a b c . ds) (jolt-apply f (if (jolt-nil? a) x a) b c (jolt-rest-seq ds)))))
         (jvm-class-named clojure.core$fnil$fn__5118
           (case-lambda
             ((a) (jolt-invoke-t1 f (if (jolt-nil? a) x a)))
             ((a b) (jolt-invoke-t2 f (if (jolt-nil? a) x a) b))
             ((a b c) (jolt-invoke-t3 f (if (jolt-nil? a) x a) b c))
             ((a b c . ds) (jolt-apply f (if (jolt-nil? a) x a) b c (jolt-rest-seq ds)))))))
    ((f x y)
     (if (procedure? f)
         (jvm-class-named clojure.core$fnil$fn__5122
           (case-lambda
             ((a b) (f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b)))
             ((a b c) (f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b) c))
             ((a b c . ds) (jolt-apply f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b) c (jolt-rest-seq ds)))))
         (jvm-class-named clojure.core$fnil$fn__5122
           (case-lambda
             ((a b) (jolt-invoke-t2 f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b)))
             ((a b c) (jolt-invoke-t3 f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b) c))
             ((a b c . ds) (jolt-apply f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b) c (jolt-rest-seq ds)))))))
    ((f x y z)
     (if (procedure? f)
         (jvm-class-named clojure.core$fnil$fn__5126
           (case-lambda
             ((a b) (f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b)))
             ((a b c) (f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b) (if (jolt-nil? c) z c)))
             ((a b c . ds) (jolt-apply f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b) (if (jolt-nil? c) z c) (jolt-rest-seq ds)))))
         (jvm-class-named clojure.core$fnil$fn__5126
           (case-lambda
             ((a b) (jolt-invoke-t2 f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b)))
             ((a b c) (jolt-invoke-t3 f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b) (if (jolt-nil? c) z c)))
             ((a b c . ds) (jolt-apply f (if (jolt-nil? a) x a) (if (jolt-nil? b) y b) (if (jolt-nil? c) z c) (jolt-rest-seq ds)))))))))

;; One sample closure of each of fnil-closure's six lambdas registers that
;; lambda. Where a fresh closure is not then found (Gambit answers no code), every
;; closure is registered as it is made, as an emitted variadic fn is.
(define fnil-samples
  (lambda () (list (fnil-closure values 0) (fnil-closure jolt-nil 0)
                   (fnil-closure values 0 0) (fnil-closure jolt-nil 0 0)
                   (fnil-closure values 0 0 0) (fnil-closure jolt-nil 0 0 0))))
(for-each (lambda (p) (jolt-register-variadic-literal! 3 p)) (fnil-samples))
(define jolt-fnil
  (let loop ((ps (fnil-samples)))
    (cond ((null? ps) fnil-closure)
          ((eqv? (variadic-fixed-arity-of (car ps)) 3) (loop (cdr ps)))
          (else (case-lambda
                  ((f x) (jolt-register-variadic! 3 (fnil-closure f x)))
                  ((f x y) (jolt-register-variadic! 3 (fnil-closure f x y)))
                  ((f x y z) (jolt-register-variadic! 3 (fnil-closure f x y z))))))))

;; (into to xform from): transduce `from` through `xform` with conj as the rf.
(define (into-xform to xform from)
  (if (htable-sorted? to) (sorted-into to xform from) (into-xform-conj to xform from)))
(define (into-xform-conj to xform from)
  ;; The JVM's is (transduce xform rf to from) and answers as transduce does.
  ;; Its rf for an editable target conj!s onto a transient and completes with
  ;; persistent! and to's meta, so a value a self-reducing source answers in
  ;; place of the transient (a Reduced included) is persistent!'s
  ;; ClassCastException. Here the fold for an editable target is onto a fun
  ;; transient (seq.ss), which the xform's steps can use as the JVM's, and
  ;; which a resumed step sees as it was, with the same completion. For anything else it is conj, whose completion
  ;; is identity: that folds with into's conj (seq.ss into-conj-step) and
  ;; finishes in the completion. Either way the meta goes on in the
  ;; COMPLETION, so a value that skips it (halt-when's) comes back untouched.
  (let*-values (((editable?) (or (pvec? to) (pmap? to) (pset? to)))
                ((fm) (and editable? (into-fun-mat to)))
                ((step finish)
                 (if editable?
                     (values (fun-step fm into-fun-identity jolt-conj!) jolt-persistent!)
                     (into-conj-step to from)))
                ((conj-rf) (case-lambda ((c) (finish c)) ((c x) (step c x)))))
    (let ((xrf (jolt-invoke xform conj-rf)))
      (jolt-invoke xrf (jolt-reduce xrf (if editable? (make-fun-pending fm) to) from)))))

;; clojure.core's transient folds that call a user fn per element: mapv's
;; one-collection arity and group-by's key pass. The fn can capture a
;; continuation, so they gather onto an immutable list and build the result
;; after the fold, as into does: a resumed fold sees the output as it was.
;; Both are the clojure.core vars' own procedures (00-kernel.clj, 20-coll.clj),
;; with the fold in their own body, not in a tail call: a sample or a trace
;; taken in f reads the frame as clojure.core/mapv (sample-test.clj). Not
;; jolt- names: source-registry.ss drops a jolt-* frame as plumbing.
;; One collection: a source driving its own reduce is handed the accumulator, so
;; it folds onto a fun transient (seq.ss), pushing (f o), and as the JVM's does,
;; (conj! v (f o)), once the reduce has touched it; persistent! finishes. Any other source's fold is jolt's own, which
;; no user code sees, so it is a bare list (transient-test.ss pins mapv's bytes).
;; More collections: (into [] (map f ...)), whose fold is into's.
(define mapv-fun-mat (make-fun-mat fun-items->pvec empty-pvec #f #f))
(define core-mapv
  (case-lambda
    ((f coll)
     (if (self-reducing? coll)
         (fun-fold coll mapv-fun-mat (lambda (x) (jolt-invoke1 f x))
                   (lambda (acc x) (jolt-conj! acc (jolt-invoke1 f x))))
         (newest-first->pvec
          (jolt-reduce (if (procedure? f)
                           (lambda (acc x) (cons (jolt-site-kept (f x)) acc))
                           (lambda (acc x) (cons (jolt-invoke1 f x) acc)))
                       '() coll))))
    ((f c1 c2) (jolt-into empty-pvec (jolt-map f c1 c2)))
    ((f c1 c2 c3) (jolt-into empty-pvec (jolt-map f c1 c2 c3)))
    ((f c1 c2 c3 . colls) (jolt-into empty-pvec (apply jolt-map f c1 c2 c3 colls)))))
(def-var! "jolt.host" "mapv" core-mapv)
;; group-by: the fold gathers each element with its key, (f x) . x, and the
;; map is built after, from what was gathered, running no user code but the
;; keys' own hash and equality. A key's first element is a persistent [x]; a
;; second turns it into a group-bucket, the elements newest first, frozen into
;; a vector at the end. A key not equal to itself (##NaN) misses on every
;; lookup, so each occurrence gets its own [x] entry, as on the JVM, and the
;; freeze misses it too. A source driving its own reduce is handed the
;; accumulator, so it folds onto a fun transient (seq.ss), pushing (f x) . x,
;; and as the JVM's does, (assoc! ret k (conj (get ret k []) x)), once the
;; reduce has touched it; persistent! finishes.
(define-record-type group-bucket (fields (mutable items)) (nongenerative jolt-group-bucket-v1))
(define group-miss (list 'group-miss))
;; TICK is (tick put!) calling (put! k x) for each element, oldest first.
(define (group-by-build tick)
  (let ((t (jolt-transient-new empty-pmap)) (ks '()))
    (tick
      (lambda (k x)
        (let ((b (jolt-get t k group-miss)))
          (cond ((eq? b group-miss) (tmap-put! t k (make-pvec (vector x))) (set! ks (cons k ks)))
                ((group-bucket? b) (group-bucket-items-set! b (cons x (group-bucket-items b))))
                (else (tmap-put! t k (make-group-bucket (list x (pvec-nth-in-range b 0)))))))))
    (for-each (lambda (k)
                (let ((b (jolt-get t k group-miss)))
                  (when (group-bucket? b)
                    (tmap-put! t k (newest-first->pvec (group-bucket-items b))))))
              ks)
    (jolt-persistent! t)))
(define (group-by-pairs runs)
  (group-by-build (lambda (put!) (runs-for-each (lambda (p) (put! (car p) (cdr p))) (reverse runs)))))
(define group-by-fun-mat (make-fun-mat (lambda (base runs) (group-by-pairs runs)) empty-pmap #f #f))
;; A vector's or a chunked seq's keys gather a leaf at a time, each a list as the
;; leaf is walked and then a vector beside the leaf, which holds its elements.
;; A group is #(keys leaf offset), newest first.
(define (group-by-groups groups)
  (group-by-build
    (lambda (put!)
      (for-each (lambda (g)
                  (let* ((ks (vector-ref g 0)) (leaf (vector-ref g 1)) (off (vector-ref g 2)) (n (vector-length ks)))
                    (let loop ((i 0))
                      (when (fx<? i n)
                        (put! (vector-ref ks i) (vector-ref leaf (fx+ off i)))
                        (loop (fx+ i 1))))))
                (reverse groups)))))
(define (group-by-leaves f v i groups)
  (let loop ((i i) (groups groups))
    (if (fx>=? i (pvec-cnt v))
        groups
        (let-values (((leaf off) (pv-leaf-for v i)))
          (let ((n (fxmin (fx- (vector-length leaf) off) (fx- (pvec-cnt v) i))))
            (let keys ((j 0) (ks '()))
              (if (fx<? j n)
                  (keys (fx+ j 1) (cons (jolt-invoke1 f (vector-ref leaf (fx+ off j))) ks))
                  (loop (fx+ i n) (cons (vector (elems->vector ks n) leaf off) groups)))))))))
(define (core-group-by f coll)
  (cond
    ((self-reducing? coll)
     (fun-fold coll group-by-fun-mat (lambda (x) (cons (jolt-invoke1 f x) x))
               (lambda (acc x)
                 (let ((k (jolt-invoke1 f x)))
                   (jolt-assoc! acc k (jolt-conj1 (jolt-get acc k empty-pvec) x))))))
    ((pvec? coll) (group-by-groups (group-by-leaves f coll 0 '())))
    ;; KS and XS are the N unchunked elements since the last group
    ((seq-source? coll)
     (let loop ((s (jolt-seq coll)) (groups '()) (ks '()) (xs '()) (n 0))
       (define (close)
         (if (fx=? n 0) groups (cons (vector (elems->vector ks n) (elems->vector xs n) 0) groups)))
       (cond
         ((jolt-nil? s) (group-by-groups (close)))
         ((and (cseq? s) (cseq-cvec s))
          (let ((groups (group-by-leaves f (cseq-cvec s) (cseq-ci s) (close))) (cr (cseq-crest s)))
            (loop (if cr (jolt-seq cr) jolt-nil) groups '() '() 0)))
         ((fx=? n pv-width) (loop s (close) '() '() 0))
         (else
          (let* ((x (seq-first s)) (k (jolt-invoke1 f x)))
            (loop (seq-step s) groups (cons k ks) (cons x xs) (fx+ n 1)))))))
    (else (group-by-pairs (jolt-reduce (lambda (acc x) (cons (cons (jolt-invoke1 f x) x) acc)) '() coll)))))
(def-var! "jolt.host" "group-by" core-group-by)

;; some: the first logical true (pred x), or nil. Everything but a vector or a
;; string is walked as its seq, as the reference walks it (never by a reduce of its
;; own), the way reduce-seq walks one: a chunk and an array in place, by index, and
;; any other cell a step at a time. A host collection's hook looks through what its seq
;; would hand out, where making that seq would be most of the cost, and answers #f for any
;; other value. It answers #f for every one until a host sets it (java/jutil-views.ss).
(define jolt-some-hook (lambda (pred coll) #f))
(define (core-some pred coll)
  (cond
    ((pvec? coll) (some-in-vec pred coll 0))
    ;; Match str->seq's character order without allocating a cell per character.
    ((string? coll)
     (let ((n (string-length coll)))
       (let loop ((i 0))
         (if (fx=? i n)
             jolt-nil
             (let ((v (jolt-invoke1 pred (string-ref coll i))))
               (if (jolt-truthy? v) v (loop (fx+ i 1))))))))
    ((and (not (cseq? coll)) (jolt-some-hook pred coll)))
    (else
     (let loop ((s (jolt-seq coll)))
       (cond
         ((jolt-nil? s) jolt-nil)
         ((and (cseq? s) (cseq-cvec s))
          (let ((v (some-in-vec pred (cseq-cvec s) (cseq-ci s))))
            (cond ((jolt-truthy? v) v)
                  ((cseq-crest s) => (lambda (more) (loop (jolt-seq more))))
                  (else jolt-nil))))
         ((and (cseq? s) (array-cells-kind? (cseq-kind s)))
          (array-cells-reduce
            (lambda (_ x) (let ((v (jolt-invoke1 pred x))) (if (jolt-truthy? v) (make-jolt-reduced v) jolt-nil)))
            jolt-nil (cseq-head s) (cseqn-cnt s)))
         (else
          (let ((v (jolt-invoke1 pred (if (cseq? s) (cseq-head s) (seq-first s)))))
            (if (jolt-truthy? v) v (loop (seq-step s))))))))))
;; over the vector V from element START, a leaf at a time (seq.ss vec-reduce)
(define (some-in-vec pred v start)
  (let ((n (pvec-cnt v)))
    (let leaves ((i start))
      (if (fx>=? i n)
          jolt-nil
          (let*-values (((leaf off) (pv-leaf-for v i)) ((len) (vector-length leaf)))
            (let elems ((j off))
              (if (fx=? j len)
                  (leaves (fx+ i (fx- len off)))
                  (let ((r (jolt-invoke1 pred (vector-ref leaf j))))
                    (if (jolt-truthy? r) r (elems (fx+ j 1)))))))))))
(def-var! "jolt.host" "some" core-some)
;; update-vals: f's answers gather onto an immutable list, since f can capture a
;; continuation, and the result is built after. A map keeps its own shape with
;; each value replaced, so its order stays and no key is hashed again; a vector
;; is a vector. A SubVector is no IEditableCollection, so it and any other
;; source go into a map, as on the JVM, and a deftype that is one onto itself.
(define (core-update-vals m f)
  (define (vals) (jolt-reduce-kv (lambda (acc k v) (cons (jolt-invoke1 f v) acc)) '() m))
  (jolt-with-meta
    (cond ((pmap? m) (pmap-with-vals m (reverse (vals))))
          ((and (pvec? m) (not (pvec-ent m))) (newest-first->pvec (vals)))
          (else (jolt-reduce-kv (lambda (acc k v) (jolt-assoc acc k (jolt-invoke1 f v)))
                                (if (and (jrec? m) (jrec-cl m "asTransient")) m empty-pmap)
                                m)))
    (jolt-meta m)))
(def-var! "jolt.host" "update-vals" core-update-vals)

;; A native vector (including an RRB slice tagged as a SubVector) has its
;; own logical count and leaves. Only the predicate and mapper call out.
;; Either callback can capture a continuation, so the output so far must stay
;; immutable: resuming one sees it as it was at capture time, even after
;; completion. An immutable list gives that at one cons per kept element, where
;; a persistent pvec-conj per element copied the 32-slot tail every time. The
;; vector is built once, at the end, from the list.
;; Mapper results, even Reduced values, are elements of the output.
(define (vector-filter-map-finish to kept n)
  (if (fxzero? n)
      to
      (let ((buf (make-vector n)))
        (let fill ((k (fx- n 1)) (xs kept))
          (if (pair? xs)
              (begin (vector-set! buf k (car xs)) (fill (fx- k 1) (cdr xs)))))
        (let ((built (make-pvec buf)))
          (if (fxzero? (pvec-cnt to)) built (pvec-catvec to built))))))
(define (jolt-vector-filter-map to pred mapper from)
  (let ((end (pvec-cnt from)))
    (let walk ((i 0) (kept '()) (n 0))
      (if (fx=? i end)
          (meta-carry-conj to (vector-filter-map-finish to kept n))
          (let*-values (((leaf offset) (pv-leaf-for from i))
                        ((stop) (fxmin (vector-length leaf) (fx+ offset (fx- end i)))))
            (let step ((j offset) (kept kept) (n n))
              (if (fx<? j stop)
                  (let ((x (vector-ref leaf j)))
                    (if (jolt-truthy? (jolt-invoke1 pred x))
                        (step (fx+ j 1) (cons (jolt-invoke1 mapper x) kept) (fx+ n 1))
                        (step (fx+ j 1) kept n)))
                  (walk (fx+ i (fx- stop offset)) kept n))))))))

;; mapcat: (mapcat f) -> transducer; (mapcat f coll & colls) -> map f across the
;; colls (stops at shortest), then concat the results.
(define (jolt-mapcat f . colls)
  (if (null? colls)
      (td-mapcat f)
      ;; clojure.core/mapcat is (apply concat (apply map f colls)), and that apply
      ;; realizes the mapped seq four elements in (a chunked source, its first
      ;; chunk) before concat returns — so a bad f or a non-seqable coll throws at
      ;; the call. The rest is concatenated lazily, so an infinite source stays
      ;; lazy; each element's f result is computed once, in the mapped seq.
      (let ((m (apply jolt-map f colls)))
        (let loop ((s (jolt-seq m)) (i 1))
          (when (and (not (jolt-nil? s)) (fx<? i 4))
            (loop (jolt-next s) (fx+ i 1))))
        (jolt-make-lazy-src lz-mapcat-seq m jolt-nil))))

;; take-while / drop-while: 1-arg -> transducer; 2-arg -> a seq over the coll.
(define lz-mapcat
  (register-lazy-src! 'mapcat
    (lambda (f colls) (jolt-seq (lazy-concat-seq (apply jolt-map f colls))))))
;; the source jolt-mapcat builds now: the already-mapped seq. 'mapcat stays
;; registered so an image dumped with one still restores.
(define lz-mapcat-seq
  (register-lazy-src! 'mapcat-seq
    (lambda (m _) (jolt-seq (lazy-concat-seq m)))))
(define lz-take-while-top
  (register-lazy-src! 'take-while-top
    (lambda (pred coll) (jolt-seq (take-while-seq pred (jolt-seq coll))))))
(define lz-drop-while
  (register-lazy-src! 'drop-while
    (lambda (pred coll) (jolt-seq (drop-while-seq pred coll)))))
(define lz-take-while
  (register-lazy-src! 'take-while
    (lambda (pred s) (take-while-seq pred (seq-step s)))))
(define (take-while-seq pred s)
  (if (jolt-nil? s) jolt-empty-list
      (let ((x (seq-first s)))
        (if (jolt-truthy? (jolt-invoke1 pred x))
            (cseq-lazy x (make-lazy-src lz-take-while pred s))
            jolt-empty-list))))
(define jolt-take-while
  (case-lambda
    ((pred) (td-take-while pred))
    ((pred coll) (jolt-make-lazy-src lz-take-while-top pred coll))))
(define (drop-while-seq pred coll)
  (let loop ((s (jolt-seq coll)))
    (if (and (not (jolt-nil? s)) (jolt-truthy? (jolt-invoke1 pred (seq-first s))))
        (loop (seq-step s))
        (if (jolt-nil? s) jolt-empty-list s))))
(define jolt-drop-while
  (case-lambda
    ((pred) (td-drop-while pred))
    ((pred coll) (jolt-make-lazy-src lz-drop-while pred coll))))

;; partition: (partition n coll), (partition n step coll), or
;; (partition n step pad coll). Only complete partitions of size n are kept;
;; with pad, a short final partition is padded from pad (and may be < n if pad
;; runs out). Each partition is a seq; the whole result is a lazy seq of seqs.
(define lz-partition
  (register-lazy-src! 'partition
    (lambda (shape coll)
      (jolt-seq (partition* (car shape) (cadr shape) (caddr shape) (cadddr shape) coll)))))
(define lz-partition-more
  (register-lazy-src! 'partition-next
    (lambda (shape s)
      (partition-walk (car shape) (cadr shape) (caddr shape) (cadddr shape) s))))
;; What an image from 0.8.35 or before names: S is the partition's start, not yet
;; advanced.
(register-lazy-src! 'partition-more
  (lambda (shape s)
    (partition-walk (car shape) (cadr shape) (caddr shape) (cadddr shape)
                    (jolt-seq (advance-by (cadr shape) s)))))
(define jolt-partition
  (case-lambda
    ((n coll) (partition-src n n #f #f coll))
    ((n step coll) (partition-src n step #f #f coll))
    ((n step pad coll) (partition-src n step #t pad coll))))
(define (partition-src n step has-pad pad coll)
  (jolt-make-lazy-src (if (and (fixnum? n) (fixnum? step)) lz-partition lz-partition-any)
                      (list n step has-pad pad) coll))
;; A size or step that is no fixnum is the reference's definition as written:
;; nothing is refused until a partition is asked for, and a partition is full when
;; its count is = to n, which no count is to 2.0 or 1.5.
(define lz-partition-any
  (register-lazy-src! 'partition-any
    (lambda (shape coll)
      (jolt-seq (partition-any-walk (car shape) (cadr shape) (caddr shape) (cadddr shape)
                                    shape (jolt-seq coll))))))
(define (partition-any-walk n step has-pad pad shape s)
  (if (jolt-nil? s) jolt-empty-list
      (let* ((part (seq->list (jolt-seq (jolt-take n s)))) (p (if (null? part) jolt-empty-list (list->cseq part))))
        (cond
          ((jolt=2 n (length part))
           (cseq-lazy p (make-lazy-src lz-partition-any shape (jolt-nthrest s step))))
          (has-pad
           (cseq-lazy (jolt-take n (list->cseq (append part (seq->list (jolt-seq pad)))))
                      (make-lazy-src lz-empty #f #f)))
          (else jolt-empty-list)))))
;; The first n elements of S and what follows them, stepping past the n-th only
;; when PAST? asks for that rest: a step realizes the next element.
(define (take-n n s past?)         ; -> (values list-of-first-n remaining-seq taken-count)
  (let loop ((n n) (s s) (acc '()))
    (if (or (fx<=? n 0) (jolt-nil? s))
        (values (reverse acc) s (length acc))
        (let ((acc (cons (seq-first s) acc)))
          (loop (fx- n 1) (if (or past? (fx>? n 1)) (seq-step s) s) acc)))))
(define (partition* n step has-pad pad coll) (partition-walk n step has-pad pad (jolt-seq coll)))
;; a top-level walk, not a named let, so a cell's tail can name it. The four
;; shape values ride in one slot as a list -- lazy-src carries three.
(define (partition-walk n step has-pad pad s0)
  (let ((shape (list n step has-pad pad)))   ; once per walk, not once per cell
   (let loop ((s s0))
    (if (jolt-nil? s) jolt-empty-list
        (let-values (((part rest taken) (take-n n s (fx>=? step n))))
          (cond
            ;; full partition: emit it, with the seq `step` from its START, which
            ;; the reference's (partition n step (nthrest s step)) realizes with
            ;; the part. A size of 0 makes every partition the empty (take 0 s),
            ;; (), not nil.
            ((fx=? taken n)
             (cseq-lazy (if (null? part) jolt-empty-list (list->cseq part))
                        (make-lazy-src lz-partition-more shape
                                       (if (fx>=? step n) (advance-by (fx- step n) rest) (advance-by step s)))))
            ;; short final partition with pad: top up to n from pad, then stop
            ((and has-pad (fx>? taken 0))
             (let ((padded (append part (take-list (- n taken) (jolt-seq pad)))))
               (cseq-lazy (list->cseq padded) (make-lazy-src lz-empty #f #f))))
            ;; short final partition, no pad: dropped (Clojure keeps only full ones)
            (else jolt-empty-list)))))))
(define (advance-by step s)        ; drop `step` elements from s (seq), returns a seq
  (let loop ((step step) (s s))
    (if (or (fx<=? step 0) (jolt-nil? s)) s
        (loop (fx- step 1) (seq-step s)))))
(define (take-list n s)            ; up to n elements of seq s as a Scheme list
  (let loop ((n n) (s s) (acc '()))
    (if (or (fx<=? n 0) (jolt-nil? s)) (reverse acc)
        (loop (fx- n 1) (seq-step s) (cons (seq-first s) acc)))))

;; A host-shim Comparator object (String/CASE_INSENSITIVE_ORDER,
;; Comparator/reverseOrder) keeps its `compare` in the jhost method table, not
;; the deftype/reify one. The java layer (java/jutil-colls.ss, loaded later on
;; both targets) set!s this to look there.
(define jhost-compare-method? (lambda (x) #f))
;; Is X a java.util.Comparator? A fn is one, through AFunction (a record's class is
;; a procedure too, and no fn); so is a host-shim Comparator, and a deftype,
;; reify, record or proxy whose class is one. A method that is only NAMED compare
;; does not make its type a Comparator, nor does the marker clojure.lang.Fn, nor
;; IFn: a keyword, map, var or multimethod is refused as the JVM's cast refuses it.
;; instance-check lives in java/records-interop.ss (loaded later); resolved at
;; call time.
(define comparator-class-sym (jolt-symbol #f "java.util.Comparator"))
(define (jolt-comparator? x)
  (cond ((procedure? x) (jolt-fn? x))
        ((or (jrec? x) (jreify? x)) (jolt-truthy? (instance-check comparator-class-sym x)))
        (else (jhost-compare-method? x))))
;; A comparator VALUE -> a 2-arg compare procedure: a fn is invoked, and any other
;; Comparator has its `compare` METHOD called. One that writes no compare is an
;; AFunction proxy, whose inherited compare invokes it, or a type that left the
;; method out, which is the AbstractMethodError its call raises. THE seam for
;; comparators, so sort / sort-by / sorted-map-by / sorted-set-by and the Java
;; collections cannot drift apart on which values they accept.
(define (jolt-comparator-fn cmp)
  (cond
    ;; the JVM's collection holds a null Comparator, refused when first called
    ((jolt-nil? cmp)
     (lambda (a b)
       (jolt-throw (jolt-host-throwable "java.lang.NullPointerException"
                     (jolt-null-invoke "java.util.Comparator.compare(Object, Object)" "this.comp")))))
    ((not (jolt-comparator? cmp)) (jolt-cast-throw cmp "java.util.Comparator"))
    ((procedure? cmp) (lambda (a b) (jolt-site-kept (cmp a b))))
    ((and (jolt-fn? cmp) (not (iface-method cmp "compare" #f)))
     (lambda (a b) (jolt-invoke2 cmp a b)))
    (else (lambda (a b) (record-method-dispatch cmp "compare" (jolt-list a b))))))
(def-var! "clojure.core" "__comparator-fn" jolt-comparator-fn)
;; AFunction.compare's reading of an answer that is not a boolean: it casts it
;; to Number, so nil is a NullPointerException and anything else a
;; ClassCastException. A number orders by its sign; the JVM takes its intValue,
;; which reads 2^32 and 0.5 as equal (a documented divergence, #2045). The answer is a
;; number of Chez's: a Float, a BigDecimal, an atomic or a proxy is read as its sign.
(define (cmp-number-order r)
  (cond ((number? r) r)
        ((jolt-num-slow? r)
         (let ((n (jolt-num-unbox r)))
           (cond ((jolt-neg? n) -1) ((jolt-pos? n) 1) (else 0))))
        ((jolt-nil? r)
         (jolt-throw (jolt-host-throwable "java.lang.NullPointerException"
                       "Cannot invoke \"java.lang.Number.intValue()\" because \"n\" is null")))
        (else
         (jolt-throw (jolt-host-throwable "java.lang.ClassCastException"
                       (string-append "class " (guard (e (#t "?")) (jolt-class-label r))
                                      " cannot be cast to class java.lang.Number"))))))
;; A comparator as a 3-way procedure, with AFunction.compare's reading of its
;; answer: a boolean is a less-than predicate (true is -1, else ask the other
;; way round), anything else is cmp-number-order's. What sorted-map-by /
;; sorted-set-by and a java.util.TreeMap hold as their tree's comparator.
(define (jolt-comparator->cmp c)
  (let ((f (jolt-comparator-fn c)))
    (lambda (a b)
      (let ((r (f a b)))
        (cond ((fixnum? r) r)
              ((eq? r #t) -1)
              ((eq? r #f) (if (jolt-truthy? (f b a)) 1 0))
              (else (cmp-number-order r)))))))
(def-var! "jolt.host" "comparator->cmp" jolt-comparator->cmp)

;; Default 3-way compare as a strict less-than predicate for vector-sort!.
(define (jolt-compare-less? a b)
  (let ((r (jolt-compare a b)))
    (if (fixnum? r) (sa-ufx<? r 0) (< r 0))))

;; A comparator's answer as less-than, read as jolt-comparator->cmp reads it.
(define (cmp-result-less? r)
  (cond ((fixnum? r) (sa-ufx<? r 0))
        ((eq? r #f) #f)
        ((eq? r #t) #t)
        (else (< (cmp-number-order r) 0))))

;; sort: (sort coll) uses compare; (sort cmp coll) uses cmp, whose result may be
;; a 3-way number (<0 / 0 / >0) OR a boolean (a Clojure-style less-than pred).
(define (cmp->less cmp)
  (cond
    ((eq? cmp jolt-compare) jolt-compare-less?)
    ((and (procedure? cmp) (jolt-comparator? cmp))
     (lambda (a b) (cmp-result-less? (jolt-site-kept (cmp a b)))))
    (else
     (let ((f (jolt-comparator-fn cmp)))
       (lambda (a b) (cmp-result-less? (f a b)))))))

;; Materialize coll into a fresh mutable Scheme vector, or #f if empty.
;; A pvec copies its trie leaves directly via pvec-v (no intermediate cseq/list).
(define (coll->sort-vec coll)
  (cond
    ((jolt-nil? coll) #f)
    ((pvec? coll)
     (if (fx=? (pvec-cnt coll) 0) #f (pvec-v coll)))
    ;; Array maps already hold their key/value pairs in iteration order.
    ;; Build the sort buffer directly, keeping the map's slots immutable.
    ((and (pmap? coll) (pmap-array? coll))
     (let ((n (pmap-cnt coll)) (a (pmap-root coll)))
       (and (fx>? n 0)
            (let ((v (make-vector n)))
              (do ((i 0 (fx+ i 1))) ((fx=? i n) v)
                (vector-set! v i (pmap-seq-pick 0 a (fx* i 2))))))))
    (else
     (let ((s (jolt-seq coll)))
       (cond ((jolt-nil? s) #f)
             ;; a type's elements are what its to-array gives (records-dispatch.ss)
             ((type->array-list coll) => (lambda (xs) (and (pair? xs) (list->vector xs))))
             (else (list->vector (seq->list s))))))))

;; A reference array is sorted where it stands: RT.sort's to-array hands back
;; an Object[] itself, so the JVM sorts the caller's array in place (a
;; primitive array is copied there too, and is here).
;; Sort COLL with ORDER, which is handed a fresh vector and answers one in
;; order, that or another (and compares nothing for fewer than two elements), and
;; answer the sorted seq. A reference array gets the order written back, from a
;; copy, so a key fn or comparator that throws leaves the array's elements as
;; they were.
(define (jolt-sort-coll coll order)
  (let ((arr (ref-array-backing coll)))
    (if arr
        (let ((n (vector-length arr)))
          (if (fx=? n 0)
              jolt-empty-list
              (let ((v (order (vector-copy arr))))
                (let loop ((i 0))
                  (when (fx<? i n)
                    (vector-set! arr i (vector-ref v i))
                    (loop (fx+ i 1))))
                (sort-vec->result v coll))))
        (let ((v (coll->sort-vec coll)))
          (if (not v)
              jolt-empty-list
              (sort-vec->result (order v) coll))))))

;; clojure.lang.ArraySeq: RT.sort copies into an Object[], sorts it in place and
;; hands back that array's seq, so (class (sort …)) is an ArraySeq on the JVM.
;; Backing it with a pvec-wrapped cseqv keeps O(1) count/first/last/drop and
;; tight vec-reduce without allocating a linked cseq cell per element.
;; The reference gives that seq the collection's metadata.
(define (sort-vec->result v coll)
  (let ((r (cseq-vec (vector-ref v 0) (make-pvec v #f) 0 sk-array-seq))
        (m (jolt-meta coll)))
    (if (jolt-nil? m) r (jolt-with-meta r m))))

(define jolt-sort
  (case-lambda
    ((coll) (jolt-sort jolt-compare coll))
    ;; Arrays.sort reads a null comparator as the natural order. RT.sort answers
    ;; an empty coll before it casts the comparator, so only a coll with an
    ;; element refuses a bad one.
    ((cmp coll)
     (jolt-sort-coll coll
       (lambda (v)
         (let ((less? (if (jolt-nil? cmp) jolt-compare-less? (cmp->less cmp))))
           (when (fx>? (vector-length v) 1) (vector-sort! less? v))
           v))))))

;; Specialize keyfn dispatch once per sort-by call rather than per element.
(define (keyfn->proc keyfn)
  (cond
    ((procedure? keyfn)
     (lambda (x) (jolt-site-kept (keyfn x))))
    ((keyword-t? keyfn)
     (lambda (x)
       (if (pmap? x)
           (pmap-fast-get x keyfn jolt-nil)
           (jolt-site-kept (jolt-get x keyfn)))))
    ((pmap? keyfn)
     (lambda (x) (jolt-site-kept (pmap-fast-get keyfn x jolt-nil))))
    ((pvec? keyfn)
     (lambda (x) (pvec-ref-or keyfn x (jolt-site-kept (jolt-invoke1 keyfn x)))))
    (else
     (lambda (x) (jolt-site-kept (jolt-invoke1 keyfn x))))))

;; Native sort-by: avoids wrapping keyfn+comparator through multiple Clojure/host
;; closure layers, and precomputes keys once per element (Schwartzian decorate-
;; sort-undecorate) so O(n log n) comparisons do not recompute keyfn (or
;; re-allocate key vectors from juxt). For n <= 1, neither keyfn nor cmp is
;; called (matching Clojure).
;; V's elements as (key . x) in a vector of their own. The key fn can capture a
;; continuation, so the pairs gather on an immutable list, and the vector the
;; sort works in is made after: a resumed pass sorts and answers its own.
(define (sort-by-decorate kf v n)
  (let loop ((i 0) (acc '()))
    (if (sa-ufx<? i n)
        (let ((x (sa-uvector-ref v i))) (loop (sa-ufx+ i 1) (cons (cons (kf x) x) acc)))
        (let ((dv (make-vector n)))
          (let fill ((i (fx- n 1)) (ps acc))
            (if (pair? ps) (begin (sa-uvector-set! dv i (car ps)) (fill (fx- i 1) (cdr ps))) dv))))))
(define jolt-sort-by
  (case-lambda
    ((keyfn coll) (jolt-sort-by keyfn jolt-compare coll))
    ((keyfn cmp coll)
     (jolt-sort-coll coll
       (lambda (v)
         (let ((n (vector-length v)))
           (if (fx<=? n 1)
               v
               (let ((less? (cmp->less cmp)))
                 (if (eq? keyfn jolt-identity-fn)
                     (begin (vector-sort! less? v) v)
                     (let* ((dv (sort-by-decorate (keyfn->proc keyfn) v n)))
                       (if (eq? less? jolt-compare-less?)
                           (vector-sort! (lambda (a b) (jolt-compare-less? (car a) (car b))) dv)
                           (vector-sort! (lambda (a b) (less? (car a) (car b))) dv))
                       (let loop ((i 0))
                         (when (sa-ufx<? i n)
                           (sa-uvector-set! dv i (cdr (sa-uvector-ref dv i)))
                           (loop (sa-ufx+ i 1))))
                       dv))))))))))
(def-var! "jolt.host" "sort-by" jolt-sort-by)

;; identical?: reference identity (Clojure ==). eq? gives pointer identity over
;; the value model — interned keywords/fixnums/nil compare equal, distinct
;; collections do not. Must NOT be value equality: a deftype whose .equals calls
;; (identical? this o) to short-circuit (e.g. core.logic's Substitutions) would
;; otherwise recur forever (identical? -> = -> equiv -> .equals -> identical?).
;; Spliced, like the predicates in values.ss (see jolt-nil? there for why). The
;; reference compiler inlines identical? too (:inline -> Util/identical), and a
;; var call here already cost ~100ns per use in cell-less seed code.
(define (jolt-identical?-fn a b) (eq? a b))
(define-syntax jolt-identical?
  (syntax-rules ()
    ((_ a b) (eq? a b))
    ((_ e ...) (jolt-identical?-fn e ...))))

;; Give the seq.ss native procedures their transducer (1-arg) arity — the emitter
;; lowers (map f)/(filter p)/(take n) at the wrong arity to the bare procedure
;; (value-position path), so widening the procedures is what makes the 1-arg form
;; work. Capture the originals (collection arities) first, then redefine.
(define %prev-jolt-map jolt-map)
(set! jolt-map (lambda (f . colls)
                 (if (null? colls) (td-map f) (apply %prev-jolt-map f colls))))
(define %prev-jolt-filter jolt-filter)
(set! jolt-filter (case-lambda ((pred) (td-filter pred))
                               ((pred coll) (%prev-jolt-filter pred coll))))
(define %prev-jolt-remove jolt-remove)
(set! jolt-remove (case-lambda ((pred) (td-remove pred))
                               ((pred coll) (%prev-jolt-remove pred coll))))
(define %prev-jolt-take jolt-take)
(set! jolt-take (case-lambda ((n) (td-take n))
                             ((n coll) (%prev-jolt-take n coll))))
(define %prev-jolt-drop jolt-drop)
(set! jolt-drop (case-lambda ((n) (td-drop n))
                             ((n coll) (%prev-jolt-drop n coll))))
;; into: add the 3-arg (into to xform from). The 2-arg stays the seq.ss fold.
;; (into) is [] and (into to) is to, as on the JVM.
(define %prev-jolt-into jolt-into)
(set! jolt-into (case-lambda (() empty-pvec)
                             ((to) to)
                             ((to from) (%prev-jolt-into to from))
                             ((to xform from) (into-xform to xform from))))

(def-var! "clojure.core" "reduced" jolt-reduced-new)
(def-var! "clojure.core" "reduced?" jolt-reduced-pred)
(def-var! "clojure.core" "mapcat" jolt-mapcat)
(def-var! "clojure.core" "zipmap" jolt-zipmap)
(def-var! "clojure.core" "reduce-kv" jolt-reduce-kv)
(def-var! "clojure.core" "take-while" jolt-take-while)
(def-var! "clojure.core" "drop-while" jolt-drop-while)
(def-var! "clojure.core" "nthrest" jolt-nthrest)
(def-var! "clojure.core" "nthnext" jolt-nthnext)
(def-var! "clojure.core" "partition" jolt-partition)
(def-var! "clojure.core" "sort" jolt-sort)
(def-var! "clojure.core" "identical?" jolt-identical?-fn)
(def-var! "clojure.core" "get-in" jolt-get-in)            ; seq.ss

;; rseq: vectors + sorted colls only (Clojure), the reverse of the ascending seq.
;; Clojure's contract is explicit that this is CONSTANT time ("Returns, in
;; constant time, a seq of the items in rev ... in reverse order") — it hands back
;; a reverse view, APersistentVector$RSeq. jolt materialized the whole collection
;; into a list, reversed it and rebuilt a seq: O(n) time and O(n) garbage for an
;; operation whose whole point is that it is free. Over 200k elements that was
;; 19.8ms against 209ns.
;;
;; A vector walks its indices downward instead, one lazy cell at a time. NOTE the
;; cell is a plain lazy cell and deliberately NOT a cvec-backed one: cvec/ci mean
;; "vector-backed, ASCENDING from ci" and drive the O(1) count/drop and the
;; vec-reduce fast paths, so a descending seq wearing those fields would make all
;; three answer for the wrong direction.
(define lz-vec-rseq
  (register-lazy-src! 'vec-rseq (lambda (v i) (vec->rseq v (fx- i 1)))))
(define (vec->rseq v i)
  (if (fx<? i 0)
      jolt-nil
      ;; counted (cseqn): an RSeq's count() is i+1
      (make-cseqn (pvec-nth-d v i jolt-nil) (make-lazy-src lz-vec-rseq v i) sk-rseq jolt-nil (fx+ i 1))))
(define (jolt-rseq coll)
  (cond
    ((pvec? coll)
     (let ((n (pvec-count coll)))
       (if (fx=? n 0) jolt-nil (vec->rseq coll (fx- n 1)))))
    ;; a sorted coll's descending seq is still a PersistentTreeMap$Seq on the JVM
    ;; (the same class with ascending=false), not an RSeq — that one is the vector's.
    ;; The :rseq op is the lazy walk run right to left (host-table.ss).
    ((htable-sorted? coll) (sc-call coll kw-op-rseq))
    ;; a deftype/record implementing clojure.lang.Reversible (rseq) — e.g.
    ;; data.priority-map — drives rseq through its own method.
    ((and (jrec? coll) (jrec-method coll "rseq"))
     => (lambda (f) (jolt-invoke1 f coll)))
    ((reify-coll-method coll "clojure.lang.Reversible" "rseq") => (lambda (f) (jolt-invoke1 f coll)))
    (else (jolt-cast-throw coll "clojure.lang.Reversible"))))
(def-var! "clojure.core" "rseq" jolt-rseq)

;; clojure.core/abs and unchecked-* — the first one more op over every kind of
;; number, the rest host-defined wrapping (Java long) arithmetic — are seq.ss's,
;; def-var!'d here because def-var! isn't bound when seq.ss loads.
;; The -int variants are INT-width: they wrap at 32 bits, not 64. Aliasing them to
;; the long ops let a value climb past 2^31 and then blow up at the next (int x) —
;; instaparse's hash mixing (unchecked-multiply-int in a loop) is exactly that
;; shape. Each is a fixed-arity helper from seq.ss, which op_registry.clj lowers to.
(let ((d! (lambda (n v) (def-var! "clojure.core" n v))))
  (d! "abs" jolt-abs)
  (d! "unchecked-add" jolt-uncadd2)             (d! "unchecked-add-int" jolt-uncaddi2)
  (d! "unchecked-subtract" jolt-uncsub2)        (d! "unchecked-subtract-int" jolt-uncsubi2)
  (d! "unchecked-multiply" jolt-uncmul2)        (d! "unchecked-multiply-int" jolt-uncmuli2)
  (d! "unchecked-negate" jolt-uncneg)            (d! "unchecked-negate-int" jolt-uncnegi)
  (d! "unchecked-inc" jolt-uncinc)               (d! "unchecked-inc-int" jolt-uncinci)
  (d! "unchecked-dec" jolt-uncdec)               (d! "unchecked-dec-int" jolt-uncdeci)
  (d! "unchecked-divide-int" jolt-uncdivi2)
  (d! "unchecked-remainder-int" jolt-uncremi2))
;; The -int ops cast their operands with RT.intCast's range check, as the JVM
;; compiler does by default. Under *unchecked-math* the analyzer rewrites a call
;; to one of these twins instead, which wrap each operand (uncheckedIntCast).
;; Private, like doseq's __chunk-* walk: the rewrite is their only caller.
(let ((d! (lambda (n v) (def-var! "clojure.core" n v))))
  (d! "__unchecked-add-int" jolt-uncaddi2w)       (d! "__unchecked-subtract-int" jolt-uncsubi2w)
  (d! "__unchecked-multiply-int" jolt-uncmuli2w)  (d! "__unchecked-divide-int" jolt-uncdivi2w)
  (d! "__unchecked-remainder-int" jolt-uncremi2w) (d! "__unchecked-inc-int" jolt-uncinciw)
  (d! "__unchecked-dec-int" jolt-uncdeciw)        (d! "__unchecked-negate-int" jolt-uncnegiw))
(for-each (lambda (n) (set-var-meta! "clojure.core" n (jolt-hash-map (keyword #f "private") #t)))
  '("__unchecked-add-int" "__unchecked-subtract-int" "__unchecked-multiply-int"
    "__unchecked-divide-int" "__unchecked-remainder-int"
    "__unchecked-inc-int" "__unchecked-dec-int" "__unchecked-negate-int"))

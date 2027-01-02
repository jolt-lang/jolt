;; host-static-methods.ss — the `Class/member` static surface: System
;; (properties/env), Thread, the Long/Integer/Double/Character/String static
;; methods, java.text.NumberFormat, and the Class registry. Registers into
;; host-static.ss's class-statics table (loaded just before this); instantiable host
;; object classes (ArrayList, StringBuilder, …) live in host-static-classes.ss.
;; java.lang.Math is math.ss's, beside clojure.math, which shares its impls.

;; ---- java.lang statics ------------------------------------------------------

;; Thread: real OS threads back futures/promises.
;;  - sleep parks the calling thread for `ms` ms (a worker sleeping doesn't block
;;    the parent).
;;  - yield hands the CPU to another runnable thread (libc sched_yield).
;;  - each thread carries an interrupt flag; interrupted (static) reads AND clears
;;    the current thread's flag, matching the JVM. currentThread / .interrupt /
;;    .isInterrupted are wired in io.ss, where the thread handle is built.

;; Per-thread interrupt flag, lazily allocated so each OS thread gets its own box.
;; A thread handle (from currentThread) captures this box, so .interrupt from
;; another thread sets the target thread's flag.
;;
;; A VIRTUAL REGISTER and not a thread parameter, and the reason is the bug this
;; used to carry a workaround for: a Chez thread parameter is INHERITED, so a
;; forked thread started out holding its PARENT's box and interrupting the child
;; set the parent's flag. That was patched by storing (thread-id . box) and
;; comparing the id on every read. A vreg has the property directly — a freshly
;; forked thread starts every slot at fixnum 0 — so the id compare, the pair, and
;; the (get-thread-id) call all go away, and what is left is one register read.
;; That read is on the hot path: every interruptible wait consults it before
;; deciding, including the ones that never wait (a deref of a delivered promise),
;; and so do Thread/interrupted, .isInterrupted, monitor enter/exit and
;; ReentrantLock's owner check.
(define jolt-vreg-interrupt-box 9)      ; rt.ss owns the slot map; 0-8 were taken
;; Every thread's box is also recorded under its thread id, so a Thread object
;; made for a thread by SOMEONE ELSE (getAllStackTraces) carries that thread's
;; real flag: the one it will find itself, and the one waits register under.
;; Whichever of the two asks first creates it; the entry goes when the thread ends
;; (io.ss, jolt-thread-exit-hook).
(define thread-boxes-by-id (make-eqv-hashtable))
(define thread-boxes-mu (make-mutex))
(define (thread-box-for-id! id)
  (jolt-with-mutex thread-boxes-mu
    (or (hashtable-ref thread-boxes-by-id id #f)
        (let ((b (box #f))) (hashtable-set! thread-boxes-by-id id b) b))))
(define (thread-box-forget! id)
  (jolt-with-mutex thread-boxes-mu (hashtable-delete! thread-boxes-by-id id)))
;;
;; ON A FIBER the answer is the FIBER's box, not its carrier's. A fiber is a
;; virtual thread: interrupting it must end its own wait and no other, and
;; Thread/interrupted must read its own flag. The carrier is an implementation
;; detail the fiber's code never sees, as a JVM virtual thread never sees its
;; carrier. Slot 0 is the running fiber, or fixnum 0 on a thread and on a
;; carrier between fibers (fibers.ss), so a thread pays one register read and a
;; fixnum test for the check.
(define (current-interrupt-box)
  (let ((f (virtual-register 0)))
    (if (fixnum? f) (current-os-thread-box) (jolt-fiber-ibox! f))))
;; The OS THREAD's box whatever is mounted on it: the identity of the thread
;; itself, for the few places that mean the thread and not the code running on it
;; (a monitor's record of which thread a fiber took it on, a Thread object made
;; for a thread by id).
(define (current-os-thread-box)
  (let ((b (virtual-register jolt-vreg-interrupt-box)))
    (if (box? b)
        b
        (let ((nb (thread-box-for-id! (get-thread-id))))
          (set-virtual-register! jolt-vreg-interrupt-box nb)
          nb))))
;; Set by io.ss: re-point the Thread object already made for this thread, if any,
;; at the box it adopts, so it and the thread keep one flag.
(define jolt-thread-box-adopted-hook (lambda (id b) (void)))
;; A thread jolt itself forked already HAS a flag — the box its Thread object hands
;; .interrupt — so it must not lazily allocate a second one. The child adopts that
;; box as its own before running the body; without this, .interrupt from outside
;; and (.isInterrupted (Thread/currentThread)) inside were two unrelated flags and
;; the ordinary interruption idiom never reached the worker.
(define (adopt-interrupt-box! b)
  (set-virtual-register! jolt-vreg-interrupt-box b)
  (let ((id (get-thread-id)))
    (jolt-with-mutex thread-boxes-mu (hashtable-set! thread-boxes-by-id id b))
    (jolt-thread-box-adopted-hook id b))
  b)
(define (clear-thread-interrupt!) (set-box! (current-interrupt-box) #f))

;; libc sched_yield, resolved once; fall back to a zero-length park if the symbol
;; isn't available.
(define thread-yield!
  ;; One store for the answer and the mark, so a thread arriving mid-lookup
  ;; resolves too instead of reading the #f a separate flag left behind.
  (let ((fp 'unresolved))
    (lambda ()
      (when (eq? fp 'unresolved)
        (set! fp (jolt-foreign-proc-safe "sched_yield" '() 'int)))
      (if fp (fp) (sleep (make-time 'time-duration 0 0)))
      jolt-nil)))

;; Thread/sleep, and TimeUnit.sleep through the same door (java/concurrency.ss).
;;
;; A THREAD sleeps in an interruptible wait on a private mutex and condition, so
;; .interrupt throws it out with InterruptedException the way the JVM does. The
;; pair is fresh and unreachable from anywhere else, so the only wake it can get is
;; an interrupt; the deadline is what ends the sleep otherwise, read from the clock
;; by decide rather than signalled (jolt-cv-wait, host/chez/locks.ss).
;;
;; A FIBER parks the same way, with the deadline registered on the timer, and gives
;; its carrier to other fibers for the length of the nap: a fiber is a virtual
;; thread, and a JVM virtual thread's sleep unmounts it. Interruptible mid-sleep
;; like a thread's, through the fiber's own flag. It used to sleep the CARRIER,
;; which stopped every other fiber placed on it for the duration and could only
;; honour an interrupt that was already set.
;;
;; ms may be fractional -- Thread.sleep(ms, nanos), a TimeUnit finer than a
;; millisecond -- and the deadline is exact (mono-deadline-exact), so the sleep
;; lasts what was asked, not that rounded up to a millisecond boundary. A sleep
;; of nothing is the JDK's: it throws if the thread is already interrupted and
;; otherwise yields. It used to wait for the next tick of the millisecond clock.
(define (jolt-thread-sleep-ms ms)
  (let ((ms (exact ms)))
    (if (<= ms 0)
        (begin
          (jolt-interrupt-poll-check! "sleep interrupted")
          (unless (jolt-fiber-wait-turn! 0) (thread-yield!))
          jolt-nil)
        (let ((mu (make-mutex)) (cv (jolt-make-cv)))
          (jolt-cv-wait-interruptibly "sleep interrupted" mu cv (mono-deadline-exact ms)
            (lambda (timed-out?) (if timed-out? #t jolt-cv-again)))
          jolt-nil))))

;; Thread.sleep(millis, nanos): the nanos are part of the sleep, not ignored.
;; Both are longs to the JVM (truncated here), and its argument checks come first:
;; a negative millis, or nanos outside 0..999999, is IllegalArgumentException.
(define (thread-sleep-millis-arg ms)
  (let ((ms (jnum->exact ms)))
    (when (negative? ms)
      (throw-jvm (quote IllegalArgumentException) "timeout value is negative"))
    ms))
(define (thread-timeout-ms ms ns)
  (let ((ms (thread-sleep-millis-arg ms)) (ns (jnum->exact ns)))
    (when (or (negative? ns) (> ns 999999))
      (throw-jvm (quote IllegalArgumentException) "nanosecond timeout value out of range"))
    (+ ms (/ ns 1000000))))

;; A java.time.Duration argument in nanoseconds: what TimeUnit.convert(Duration),
;; Thread.sleep and Thread.join read of one. #f for a value that is neither one nor
;; nil, which is the JDK's NullPointerException.
(define (duration-arg-nanos d)
  (cond ((jolt-nil? d)
         (throw-jvm (quote NullPointerException)
                    "Cannot invoke \"java.time.Duration.getSeconds()\" because \"duration\" is null"))
        ((and (not (number? d)) (rd-instance-of? "java.time.Duration" d))
         (+ (* 1000000000 (jnum->exact (record-method-dispatch d "getSeconds" jolt-nil)))
            (jnum->exact (record-method-dispatch d "getNano" jolt-nil))))
        (else #f)))
;; Thread.sleep(Duration) of a negative one does nothing, not even the check for an
;; interrupt that a sleep of no time makes.
(define (jolt-thread-sleep-duration d)
  (let ((ns (duration-arg-nanos d)))
    (cond ((not ns) (throw-jvm (quote IllegalArgumentException) "No matching method sleep found taking 1 args"))
          ((negative? ns) jolt-nil)
          (else (jolt-thread-sleep-ms (/ ns 1000000))))))

(define thread-statics
  (list (cons "MIN_PRIORITY" 1)
        (cons "NORM_PRIORITY" 5)
        (cons "MAX_PRIORITY" 10)
        (cons "sleep" (case-lambda
                        ((ms) (if (number? ms)
                                  (jolt-thread-sleep-ms (thread-sleep-millis-arg ms))
                                  (jolt-thread-sleep-duration ms)))
                        ((ms ns) (jolt-thread-sleep-ms (thread-timeout-ms ms ns)))))
        ;; a fiber yields to the other fibers on its carrier, as a virtual
        ;; thread yields its carrier; not while it holds a counted lock
        (cons "yield" (lambda _ (unless (jolt-fiber-wait-turn! 0) (thread-yield!)) jolt-nil))
        (cons "interrupted" (lambda _ (let* ((b (current-interrupt-box)) (v (unbox b)))
                                        (set-box! b #f) (and v #t))))))
(register-class-statics! "Thread" thread-statics)
(register-class-statics! "java.lang.Thread" thread-statics)

;; clojure.lang.LockingTransaction: jolt refs and their transactions (refs.ss).
;; isRunning -> true when a transaction is active on this thread.
(register-class-statics! "clojure.lang.LockingTransaction" (list (cons "isRunning" (lambda () (and (*txn*) #t)))))

;; clojure.lang.LazilyPersistentVector/createOwning: build a vector from an array
;; (malli's -vmap fills an object-array then hands it over). jolt has no array
;; ownership transfer, so copy the array's elements into a persistent vector.
(define (lpv-create-owning arr)
  (let ((v (ref-array-backing arr)))
    (if v
        (let ((n (vector-length v)))
          (cond ((fxzero? n) empty-pvec)
                ((fx<=? n pv-width) (mk-pvec n pv-bits pv-empty-node (sa-vector-copy v) #f))
                (else (make-pvec v))))
        (jolt-vec arr))))
(register-class-statics! "LazilyPersistentVector" (list (cons "createOwning" lpv-create-owning)))
(register-class-statics! "clojure.lang.LazilyPersistentVector" (list (cons "createOwning" lpv-create-owning)))

;; PersistentArrayMap/createWithCheck gets exactly the slots an array map
;; needs. Snapshot the mutable array once and check each key against the
;; preceding slots. Going through ArraySeq and assoc copied every prefix
;; (about 51 KB allocated for 64 keyword pairs).
(define (pam-duplicate-key k)
  (throw-jvm 'IllegalArgumentException (string-append "Duplicate key: " (jolt-final-str k))))
(define (pam-checked-assoc m k v)
  (if (pmap-contains? m k) (pam-duplicate-key k) (pmap-assoc m k v)))
(define (pam-checked-array slots)
  (let ((n (vector-length slots)))
    ;; Resume ordinary checked assoc at promotion or before equality can
    ;; call user code. The prefix is already a valid array map.
    (define (finish i)
      (let loop ((i i) (m (amap-slots->pmap (sa-subvector slots 0 i))))
        (if (fx=? i n) m
            (loop (fx+ i 2) (pam-checked-assoc m (vector-ref slots i) (vector-ref slots (fx+ i 1)))))))
    (let loop ((i 0))
      (if (fx=? i n)
          (amap-slots->pmap slots)
          (let ((k (sa-uvector-ref slots i)))
            (cond ((not (pmap-array-keep? (fxsra i 1) k)) (finish i))
                  ((not (or (stable-hamt-key? k) (string? k) (symbol-t? k))) (finish i))
                  ((fx>=? (amap-index slots i k) 0) (pam-duplicate-key k))
                  (else (loop (fx+ i 2)))))))))
(define (pam-create-with-check arr)
  (let ((v (ref-array-backing arr)))
    (cond ((and v (fxzero? (vector-length v))) empty-pmap)
          ((and v (fxeven? (vector-length v))) (pam-checked-array (sa-vector-copy v)))
          ;; An earlier duplicate still wins over an unmatched final key.
          (else
           (let loop ((xs (seq->list (jolt-seq arr))) (m empty-pmap))
             (cond ((null? xs) m)
                   ((null? (cdr xs)) (throw-jvm 'IllegalArgumentException "PersistentArrayMap: odd key/value count"))
                   (else (loop (cddr xs) (pam-checked-assoc m (car xs) (cadr xs))))))))))
(register-class-statics! "PersistentArrayMap" (list (cons "createWithCheck" pam-create-with-check)))
(register-class-statics! "clojure.lang.PersistentArrayMap" (list (cons "createWithCheck" pam-create-with-check)))
;; new PersistentArrayMap(Object[]) / new PersistentArrayMap(IPersistentMap, Object[]):
;; build an array-mode persistent map directly from alternating key/value slots
;; without duplicate validation or hash-mode promotion. Snapshot the mutable
;; array so later writes to it cannot mutate the map, and refuse an odd slot
;; count rather than installing a vector that breaks array-mode slot-pair scans.
(define (pam-from-array meta arr)
  (let ((v (ref-array-backing arr)))
    (cond
      ((not v)
       (if (jolt-nil? arr)
           (throw-jvm 'NullPointerException
                      "Cannot read the array length because \"this.array\" is null")
           (jolt-checkcast-fail arr "[Ljava.lang.Object;")))
      ((fxodd? (vector-length v))
       (throw-jvm 'IllegalArgumentException "PersistentArrayMap: odd key/value count"))
      ((fxzero? (vector-length v))
       (%mk-pmap amap-no-slots 0 0 meta))
      (else
       (let ((slots (sa-vector-copy v)))
         (%mk-pmap slots (fxsra (vector-length slots) 1) 0 meta))))))
(define pam-ctor
  (case-lambda
    ((arr) (pam-from-array jolt-nil arr))
    ((meta arr)
     (unless (or (pmap? meta) (jolt-nil? meta) (jolt-truthy? (jolt-map? meta)))
       (jolt-checkcast-fail meta "clojure.lang.IPersistentMap"))
     (pam-from-array meta arr))))
(register-class-ctor! "PersistentArrayMap" pam-ctor)
(register-class-ctor! "clojure.lang.PersistentArrayMap" pam-ctor)
;; clojure.lang.PersistentHashMap/createWithCheck: the same duplicate-checking
;; k/v constructor the JVM reaches for once a map is too big for an array map.
;; sci builds EVERY map literal through one of the two, choosing by size, so
;; without this a map of more than eight pairs holding any non-constant value
;; died with "No dependency provides clojure.lang.PersistentHashMap" — a map
;; that size is ordinary in a sci program.
;;
;; Shares pam-create-with-check's seq path for the ISeq the JVM takes here.
(register-class-statics! "PersistentHashMap" (list (cons "createWithCheck" pam-create-with-check)))
(register-class-statics! "clojure.lang.PersistentHashMap" (list (cons "createWithCheck" pam-create-with-check)))

;; clojure.lang.APersistentMap/mapHash + mapHasheq: what a custom map type
;; (flatland's OrderedMap) delegates to for .hashCode / .hasheq. mapHash is the
;; java.util.Map hashCode — sum over entries of key.hashCode ^ val.hashCode, in a
;; 32-bit int. It iterates the map's ENTRIES (via seq) rather than hashing the map
;; as a whole, so a custom map type whose own .hashCode calls back here doesn't
;; recurse. jolt.host/java-hashcode is a forward ref to dot-forms.ss (element
;; hashCodes; bound by call time). mapHasheq is the Murmur3 hasheq (jolt-hash).
(define (ap-map-hash m)
  (let loop ((s (jolt-seq m)) (h 0))
    (if (jolt-nil? s)
        h
        (let ((e (seq-first s)))
          (loop (seq-step s)
                (i32 (+ h (bitwise-xor (jolt-java-hashcode (jolt-nth e 0))
                                       (jolt-java-hashcode (jolt-nth e 1))))))))))
(define ap-map-statics
  (list (cons "mapHash" ap-map-hash) (cons "mapHasheq" jolt-hash)))
(register-class-statics! "APersistentMap" ap-map-statics)
(register-class-statics! "clojure.lang.APersistentMap" ap-map-statics)

;; clojure.lang.Murmur3 — the hash primitives clojure.core/hash is built on,
;; called directly by libraries that hash a composite value by hand (malli's
;; regex parser combines a function hashCode with a position and a register
;; map). hasheq.ss already holds the port; this only names it for interop.
;; hashOrdered/hashUnordered take any seqable, as the Java Iterable overloads do.
(define murmur3-statics
  (list (cons "hashInt" (lambda (n) (murmur3-hash-int (jolt->fx n))))
        (cons "hashLong" (lambda (n) (murmur3-hash-long (jolt->fx n))))
        (cons "hashUnencodedChars"
              (lambda (s) (murmur3-hash-unencoded-chars (jolt-final-str s))))
        (cons "hashOrdered" (lambda (xs) (hash-ordered (jolt-seq xs))))
        (cons "hashUnordered" (lambda (xs) (hash-unordered (jolt-seq xs))))
        (cons "mixCollHash"
              (lambda (h n) (mix-coll-hash (jolt->fx h) (jolt->fx n))))))
(register-class-statics! "Murmur3" murmur3-statics)
(register-class-statics! "clojure.lang.Murmur3" murmur3-statics)

;; clojure.lang.RT/map: build a map from a [k v k v…] array/seq (RT.map). Small
;; maps keep insertion order (PersistentArrayMap). tools.reader builds map and
;; namespaced-map literals this way.
(define (rt-map arr)
  (let loop ((xs (if (jolt-nil? arr) '() (seq->list (jolt-seq arr)))) (m (jolt-hash-map)))
    (cond ((null? xs) m)
          ((null? (cdr xs)) (throw-jvm (quote IllegalArgumentException) "RT/map: odd key/value count"))
          (else (loop (cddr xs) (jolt-assoc m (car xs) (cadr xs)))))))
(register-class-statics! "RT" (list (cons "map" rt-map)))
(register-class-statics! "clojure.lang.RT" (list (cons "map" rt-map)))

;; clojure.lang.RT/iter: an Iterator over any seqable — the same jiterator
;; (.iterator coll) dispatches to. orchard/inspect.analytics walks collections
;; through it.
;; One procedure for both spellings, like nextID below: the two names share ONE
;; member table (register-class-statics! mirrors the FQN to the short name), so a
;; fresh closure per spelling re-registers the member with a different value and
;; JOLT_DEBUG reports the runtime's own boot as registry drift.
(define (rt-iter coll) (or (iterable-iterator coll) (make-jiterator (jolt-seq coll))))
(register-class-statics! "RT" (list (cons "iter" rt-iter)))
(register-class-statics! "clojure.lang.RT" (list (cons "iter" rt-iter)))

;; clojure.lang.RT/REQUIRE_LOCK — the JVM's `static final Object REQUIRE_LOCK`.
;; Nothing inside require takes it; it is the AGREED lock a caller holds around a
;; require so two threads do not load the same namespace at once, and its whole
;; value is that everyone reaches for the same object. clojure.core/serialized-require
;; locks it, and so does io.github.frenchy64.fully-satisfies.requiring-resolve —
;; which typedclojure's runtime requires, and which read the field REFLECTIVELY
;; ((.getField clojure.lang.RT "REQUIRE_LOCK")) and fell back to locking
;; #'clojure.core/require when it was absent. A plain (Object.), the same value
;; the JVM field holds: locking only needs identity, and every jolt value has a
;; monitor (java/concurrency.ss object-monitor).
(define rt-require-lock (make-jhost "object" (vector)))
(register-class-statics! "RT" (list (cons "REQUIRE_LOCK" rt-require-lock)))
(register-class-statics! "clojure.lang.RT" (list (cons "REQUIRE_LOCK" rt-require-lock)))

;; clojure.lang.PersistentList/create: a list (in order) from a seq; empty -> ().
;; Build it the way clojure.core/list does — list->cseq alone yields plain seq
;; cells, and jolt marks the HEAD cell to record that a chain IS a list, so an
;; unmarked one answers `list?` false while still reporting class PersistentList.
;; clojure.tools.reader reads every list through here, and a consumer that asks
;; `list?` (clojure.tools.namespace's ns-decl?, say) would reject the result.
(define (plist-create x)
  (if (and (pvec? x) (fx>? (pvec-cnt x) 0))
      ;; a vector -- tools.reader's read-list hands over every list it reads as
      ;; one -- becomes the cells jolt-list builds, back to front, without the
      ;; seq, the Scheme list and the apply in between (#1713)
      (let loop ((i (fx- (pvec-cnt x) 1)) (t jolt-nil))
        (if (fx=? i 0)
            (cseq-list (pvec-nth-in-range x 0) t)
            (loop (fx- i 1)
                  (make-cseqn (pvec-nth-in-range x i) t sk-list jolt-nil
                              (if (jolt-nil? t) 1 (fx+ (cseqn-cnt t) 1))))))
      (let ((items (seq->list (jolt-seq x))))
        (if (null? items) jolt-empty-list (apply jolt-list items)))))
(register-class-statics! "PersistentList" (list (cons "create" plist-create)))
(register-class-statics! "clojure.lang.PersistentList" (list (cons "create" plist-create)))

;; clojure.lang.PersistentHashSet/createWithCheck: a set from a seq, throwing on a
;; duplicate element (tools.reader's #{…} reader reports the dup). The throw is
;; the JVM's IllegalArgumentException, as PersistentHashMap's is above — it was
;; an ex-info, which a caller catching the reference's class did not see.
(define (phs-create-with-check x)
  (let loop ((xs (seq->list (jolt-seq x))) (s (jolt-hash-set)))
    (if (null? xs) s
        (let ((e (car xs)))
          (if (jolt-truthy? (jolt-contains? s e))
              (throw-jvm (quote IllegalArgumentException) (string-append "Duplicate key: " (jolt-str-piece e)))
              (loop (cdr xs) (jolt-conj1 s e)))))))
(register-class-statics! "PersistentHashSet" (list (cons "createWithCheck" phs-create-with-check)))
(register-class-statics! "clojure.lang.PersistentHashSet" (list (cons "createWithCheck" phs-create-with-check)))

;; The collection classes' create statics, which a value printed under *print-dup*
;; calls when it is read back: #=(clojure.lang.PersistentArrayMap/create {:a 1})
;; (core_print.clj writes IPersistentMap and IPersistentCollection that way).
;; A map's create takes a map, or a seq of alternating keys and values; the
;; others take what they hold. Each builds the way the JVM's does: an array map
;; by assoc from empty, so past eight entries it is a hash map as there.
;; PersistentTreeSet/create takes any seqable, where the JVM's takes only an
;; ISeq and so cannot read back the [..] print-dup writes for a sorted set
;; (known-divergences.edn).
(define (coll-create-kvs empty x)
  (let ((assoc (lambda (m k v) (jolt-assoc m k v))))
    (if (jolt-truthy? (jolt-invoke (var-deref "clojure.core" "map?") x))
        (let loop ((s (jolt-seq x)) (m empty))
          (if (jolt-nil? s) m
              (let ((e (seq-first s)))
                (loop (seq-step s) (assoc m (jolt-nth e 0) (jolt-nth e 1))))))
        (let loop ((xs (if (jolt-nil? x) '() (seq->list (jolt-seq x)))) (m empty))
          (cond ((null? xs) m)
                ((null? (cdr xs)) (throw-jvm (quote IllegalArgumentException)
                                             (string-append "No value supplied for key: "
                                                            (jolt-str-piece (car xs)))))
                (else (loop (cddr xs) (assoc m (car xs) (cadr xs)))))))))
(define (coll-create-into empty x)
  (jolt-invoke (var-deref "clojure.core" "into") empty x))
(define (sorted-map-empty) (jolt-invoke (var-deref "clojure.core" "sorted-map")))
(define (sorted-set-empty) (jolt-invoke (var-deref "clojure.core" "sorted-set")))
(define coll-create-statics
  (list
    (cons "PersistentArrayMap" (lambda (x) (coll-create-kvs empty-pmap x)))
    (cons "PersistentHashMap" (lambda (x) (coll-create-kvs empty-pmap-hash x)))
    (cons "PersistentTreeMap"
          (case-lambda
            ((x) (coll-create-kvs (sorted-map-empty) x))
            ((cmp x) (coll-create-kvs (jolt-invoke (var-deref "clojure.core" "sorted-map-by") cmp) x))))
    (cons "PersistentHashSet" (lambda (x) (coll-create-into empty-pset x)))
    (cons "PersistentTreeSet"
          (case-lambda
            ((x) (coll-create-into (sorted-set-empty) x))
            ((cmp x) (coll-create-into (jolt-invoke (var-deref "clojure.core" "sorted-set-by") cmp) x))))
    (cons "PersistentVector" (lambda (x) (coll-create-into empty-pvec x)))))
(for-each
  (lambda (p)
    (register-class-statics! (car p) (list (cons "create" (cdr p))))
    (register-class-statics! (string-append "clojure.lang." (car p)) (list (cons "create" (cdr p)))))
  coll-create-statics)

;; java.lang.Character statics. digit(ch, radix) -> the digit value or -1; ch may
;; be a char or an int codepoint (tools.reader passes (int c)), as it may for
;; every predicate below; valueOf boxes a char (identity on jolt).
;; A char or int parameter of a member with one overload, unboxed as the JVM
;; compiler's resolved call does; the right kind passes with one test.
(define-syntax unbox-char-fast
  (syntax-rules () ((_ e) (let ((v e)) (if (char? v) v (jolt-unbox-char v))))))
(define-syntax unbox-int-fast
  (syntax-rules ()
    ((_ e) (let ((v e)) (if (and (fixnum? v) (fx<=? -2147483648 v 2147483647)) v (jolt-unbox-int v))))))
(define (char->cp x)
  (cond ((char? x) (char->integer x)) ((jsurr? x) (jsurr-unit x)) (else (jnum->exact x))))
;; A code unit as the jolt char for it: below the surrogates and above them a
;; char, inside them the surrogate-unit value (values.ss).
(define (unit->jolt-char u)
  (if (and (fx>=? u #xD800) (fx<=? u #xDFFF)) (jolt-surrogate u) (integer->char u)))
;; A jolt char or an int as the unit it is, or #f when it is no 16-bit unit.
(define (unit-of x)
  (let ((u (cond ((char? x) (char->integer x)) ((jsurr? x) (jsurr-unit x))
                 ((number? x) (jnum->exact x)) (else #f))))
    (and (fixnum? u) (fx>=? u 0) (fx<=? u #xFFFF) u)))
(define (high-unit? x) (let ((u (unit-of x))) (and u (fx>=? u #xD800) (fx<=? u #xDBFF))))
(define (low-unit? x) (let ((u (unit-of x))) (and u (fx>=? u #xDC00) (fx<=? u #xDFFF))))
;; A code point's value as a decimal digit (general category Nd), else #f. Unicode
;; lays every Nd digit out in runs of ten from 0 to 9, so the value is the offset
;; from the run's start; adjacent runs (the mathematical digits) stay aligned.
(define (char-nd-value cp)
  (cond
    ((not (fixnum? cp)) #f)
    ((and (fx>=? cp 48) (fx<=? cp 57)) (fx- cp 48))
    ((or (fx<? cp 128) (fx>? cp #x10FFFF) (and (fx>=? cp #xD800) (fx<=? cp #xDFFF))) #f)
    ((eq? (char-jdk-category (integer->char cp)) 'Nd)
     (let loop ((p (fx- cp 1)) (n 1))
       (if (eq? (char-jdk-category (integer->char p)) 'Nd)
           (loop (fx- p 1) (fx+ n 1))
           (fxmodulo (fx- n 1) 10))))
    (else #f)))
;; The ASCII and fullwidth Latin letters as digits 10..35, else #f.
(define (char-latin-value cp)
  (and (fixnum? cp)
       (cond ((and (fx>=? cp 97) (fx<=? cp 122)) (fx+ 10 (fx- cp 97)))        ; a-z
             ((and (fx>=? cp 65) (fx<=? cp 90)) (fx+ 10 (fx- cp 65)))         ; A-Z
             ((and (fx>=? cp #xFF41) (fx<=? cp #xFF5A)) (fx+ 10 (fx- cp #xFF41)))
             ((and (fx>=? cp #xFF21) (fx<=? cp #xFF3A)) (fx+ 10 (fx- cp #xFF21)))
             (else #f))))
;; Character.digit: an Nd digit or a Latin letter whose value is below the radix,
;; else -1; a radix outside 2..36 reads nothing.
(define (char-digit-value cp radix)
  (if (or (not (fixnum? radix)) (fx<? radix 2) (fx>? radix 36))
      -1
      (let ((d (or (char-nd-value cp) (char-latin-value cp))))
        (if (and d (fx<? d radix)) d -1))))
(set-java-other-digit! (lambda (cp radix) (or (char-nd-value cp) (char-latin-value cp))))
;; Character.forDigit: the digit's char in the radix (lower-case past 9), or the
;; NUL char when the radix is outside 2..36 or the digit outside 0..radix-1.
(define (char-for-digit digit radix)
  (if (or (not (fixnum? radix)) (not (fixnum? digit))
          (fx<? radix 2) (fx>? radix 36) (fx<? digit 0) (fx>=? digit radix))
      (integer->char 0)
      (integer->char (if (fx<? digit 10) (fx+ 48 digit) (fx+ 87 digit)))))
;; BEGIN GENERATED char-numeric-runs (tools/gen-char-numeric.clj, JDK 21.0.13.1) — do not edit.
(define char-numeric-runs '#(
  178 179 2 1 185 185 1 0 188 190 -2 0 2548 2552 -2 0
  2553 2553 16 0 2930 2935 -2 0 3056 3056 10 0 3057 3057 100 0
  3058 3058 1000 0 3192 3195 0 1 3196 3198 1 1 3416 3422 -2 0
  3440 3440 10 0 3441 3441 100 0 3442 3442 1000 0 3443 3448 -2 0
  3882 3891 -2 0 4969 4978 1 1 4979 4979 20 0 4980 4980 30 0
  4981 4981 40 0 4982 4982 50 0 4983 4983 60 0 4984 4984 70 0
  4985 4985 80 0 4986 4986 90 0 4987 4987 100 0 4988 4988 10000 0
  5870 5872 17 1 6128 6137 0 1 6618 6618 1 0 8304 8304 0 0
  8308 8313 4 1 8320 8329 0 1 8528 8542 -2 0 8543 8544 1 0
  8545 8555 2 1 8556 8556 50 0 8557 8557 100 0 8558 8558 500 0
  8559 8559 1000 0 8560 8571 1 1 8572 8572 50 0 8573 8573 100 0
  8574 8574 500 0 8575 8576 1000 0 8577 8577 5000 0 8578 8578 10000 0
  8581 8581 6 0 8582 8582 50 0 8583 8583 50000 0 8584 8584 100000 0
  8585 8585 0 0 9312 9331 1 1 9332 9351 1 1 9352 9371 1 1
  9450 9450 0 0 9451 9460 11 1 9461 9470 1 1 9471 9471 0 0
  10102 10111 1 1 10112 10121 1 1 10122 10131 1 1 11517 11517 -2 0
  12295 12295 0 0 12321 12329 1 1 12344 12344 10 0 12345 12345 20 0
  12346 12346 30 0 12690 12693 1 1 12832 12841 1 1 12872 12872 10 0
  12873 12873 20 0 12874 12874 30 0 12875 12875 40 0 12876 12876 50 0
  12877 12877 60 0 12878 12878 70 0 12879 12879 80 0 12881 12895 21 1
  12928 12937 1 1 12977 12991 36 1 42726 42734 1 1 42735 42735 0 0
  43056 43061 -2 0 63851 63851 3 0 63859 63859 10 0 63864 63864 2 0
  63922 63922 0 0 63953 63953 6 0 63955 63955 6 0 63997 63997 10 0
  65799 65808 1 1 65809 65809 20 0 65810 65810 30 0 65811 65811 40 0
  65812 65812 50 0 65813 65813 60 0 65814 65814 70 0 65815 65815 80 0
  65816 65816 90 0 65817 65817 100 0 65818 65818 200 0 65819 65819 300 0
  65820 65820 400 0 65821 65821 500 0 65822 65822 600 0 65823 65823 700 0
  65824 65824 800 0 65825 65825 900 0 65826 65826 1000 0 65827 65827 2000 0
  65828 65828 3000 0 65829 65829 4000 0 65830 65830 5000 0 65831 65831 6000 0
  65832 65832 7000 0 65833 65833 8000 0 65834 65834 9000 0 65835 65835 10000 0
  65836 65836 20000 0 65837 65837 30000 0 65838 65838 40000 0 65839 65839 50000 0
  65840 65840 60000 0 65841 65841 70000 0 65842 65842 80000 0 65843 65843 90000 0
  65856 65857 -2 0 65858 65858 1 0 65859 65859 5 0 65860 65860 50 0
  65861 65861 500 0 65862 65862 5000 0 65863 65863 50000 0 65864 65864 5 0
  65865 65865 10 0 65866 65866 50 0 65867 65867 100 0 65868 65868 500 0
  65869 65869 1000 0 65870 65870 5000 0 65871 65871 5 0 65872 65872 10 0
  65873 65873 50 0 65874 65874 100 0 65875 65875 500 0 65876 65876 1000 0
  65877 65877 10000 0 65878 65878 50000 0 65879 65879 10 0 65880 65882 1 0
  65883 65886 2 0 65887 65887 5 0 65888 65892 10 0 65893 65893 30 0
  65894 65897 50 0 65898 65898 100 0 65899 65899 300 0 65900 65904 500 0
  65905 65905 1000 0 65906 65906 5000 0 65907 65907 5 0 65908 65908 50 0
  65909 65912 -2 0 65930 65930 0 0 65931 65931 -2 0 66273 66282 1 1
  66283 66283 20 0 66284 66284 30 0 66285 66285 40 0 66286 66286 50 0
  66287 66287 60 0 66288 66288 70 0 66289 66289 80 0 66290 66290 90 0
  66291 66291 100 0 66292 66292 200 0 66293 66293 300 0 66294 66294 400 0
  66295 66295 500 0 66296 66296 600 0 66297 66297 700 0 66298 66298 800 0
  66299 66299 900 0 66336 66336 1 0 66337 66337 5 0 66338 66338 10 0
  66339 66339 50 0 66369 66369 90 0 66378 66378 900 0 66513 66514 1 1
  66515 66515 10 0 66516 66516 20 0 66517 66517 100 0 67672 67674 1 1
  67675 67675 10 0 67676 67676 20 0 67677 67677 100 0 67678 67678 1000 0
  67679 67679 10000 0 67705 67709 1 1 67710 67710 10 0 67711 67711 20 0
  67751 67754 1 1 67755 67756 4 1 67757 67757 10 0 67758 67758 20 0
  67759 67759 100 0 67835 67835 1 0 67836 67836 5 0 67837 67837 10 0
  67838 67838 20 0 67839 67839 100 0 67862 67862 1 0 67863 67863 10 0
  67864 67864 20 0 67865 67865 100 0 67866 67867 2 1 68028 68029 -2 0
  68032 68041 1 1 68042 68042 20 0 68043 68043 30 0 68044 68044 40 0
  68045 68045 50 0 68046 68046 60 0 68047 68047 70 0 68050 68050 100 0
  68051 68051 200 0 68052 68052 300 0 68053 68053 400 0 68054 68054 500 0
  68055 68055 600 0 68056 68056 700 0 68057 68057 800 0 68058 68058 900 0
  68059 68059 1000 0 68060 68060 2000 0 68061 68061 3000 0 68062 68062 4000 0
  68063 68063 5000 0 68064 68064 6000 0 68065 68065 7000 0 68066 68066 8000 0
  68067 68067 9000 0 68068 68068 10000 0 68069 68069 20000 0 68070 68070 30000 0
  68071 68071 40000 0 68072 68072 50000 0 68073 68073 60000 0 68074 68074 70000 0
  68075 68075 80000 0 68076 68076 90000 0 68077 68077 100000 0 68078 68078 200000 0
  68079 68079 300000 0 68080 68080 400000 0 68081 68081 500000 0 68082 68082 600000 0
  68083 68083 700000 0 68084 68084 800000 0 68085 68085 900000 0 68086 68095 -2 0
  68160 68163 1 1 68164 68164 10 0 68165 68165 20 0 68166 68166 100 0
  68167 68167 1000 0 68168 68168 -2 0 68221 68221 1 0 68222 68222 50 0
  68253 68253 1 0 68254 68254 10 0 68255 68255 20 0 68331 68331 1 0
  68332 68332 5 0 68333 68333 10 0 68334 68334 20 0 68335 68335 100 0
  68440 68443 1 1 68444 68444 10 0 68445 68445 20 0 68446 68446 100 0
  68447 68447 1000 0 68472 68475 1 1 68476 68476 10 0 68477 68477 20 0
  68478 68478 100 0 68479 68479 1000 0 68521 68524 1 1 68525 68525 10 0
  68526 68526 20 0 68527 68527 100 0 68858 68858 1 0 68859 68859 5 0
  68860 68860 10 0 68861 68861 50 0 68862 68862 100 0 68863 68863 1000 0
  69216 69225 1 1 69226 69226 20 0 69227 69227 30 0 69228 69228 40 0
  69229 69229 50 0 69230 69230 60 0 69231 69231 70 0 69232 69232 80 0
  69233 69233 90 0 69234 69234 100 0 69235 69235 200 0 69236 69236 300 0
  69237 69237 400 0 69238 69238 500 0 69239 69239 600 0 69240 69240 700 0
  69241 69241 800 0 69242 69242 900 0 69243 69246 -2 0 69405 69409 1 1
  69410 69410 10 0 69411 69411 20 0 69412 69412 30 0 69413 69413 100 0
  69414 69414 -2 0 69457 69457 1 0 69458 69458 10 0 69459 69459 20 0
  69460 69460 100 0 69573 69576 1 1 69577 69577 10 0 69578 69578 20 0
  69579 69579 100 0 69714 69723 1 1 69724 69724 20 0 69725 69725 30 0
  69726 69726 40 0 69727 69727 50 0 69728 69728 60 0 69729 69729 70 0
  69730 69730 80 0 69731 69731 90 0 69732 69732 100 0 69733 69733 1000 0
  70113 70122 1 1 70123 70123 20 0 70124 70124 30 0 70125 70125 40 0
  70126 70126 50 0 70127 70127 60 0 70128 70128 70 0 70129 70129 80 0
  70130 70130 90 0 70131 70131 100 0 70132 70132 1000 0 71482 71482 10 0
  71483 71483 20 0 71914 71914 10 0 71915 71915 20 0 71916 71916 30 0
  71917 71917 40 0 71918 71918 50 0 71919 71919 60 0 71920 71920 70 0
  71921 71921 80 0 71922 71922 90 0 72794 72803 1 1 72804 72804 20 0
  72805 72805 30 0 72806 72806 40 0 72807 72807 50 0 72808 72808 60 0
  72809 72809 70 0 72810 72810 80 0 72811 72811 90 0 72812 72812 100 0
  73664 73684 -2 0 74752 74759 2 1 74760 74766 3 1 74767 74772 4 1
  74773 74781 1 1 74782 74786 1 1 74787 74788 2 1 74789 74795 3 1
  74796 74798 1 1 74799 74801 3 1 74802 74802 216000 0 74803 74803 432000 0
  74804 74806 1 1 74807 74809 3 1 74810 74811 3 0 74812 74815 4 0
  74816 74817 6 1 74818 74819 7 0 74820 74821 8 0 74822 74825 9 0
  74826 74830 2 1 74831 74834 1 1 74835 74836 4 1 74837 74837 5 0
  74838 74839 2 1 74840 74841 1 1 74842 74854 -2 0 74855 74855 40 0
  74856 74856 50 0 74857 74862 4 1 93019 93019 10 0 93020 93020 100 0
  93021 93021 10000 0 93022 93022 1000000 0 93023 93023 100000000 0 93024 93025 -2 0
  93824 93843 0 1 93844 93846 1 1 119488 119507 0 1 119520 119539 0 1
  119648 119657 1 1 119658 119658 20 0 119659 119659 30 0 119660 119660 40 0
  119661 119661 50 0 119662 119662 60 0 119663 119663 70 0 119664 119664 80 0
  119665 119665 90 0 119666 119670 1 1 119671 119671 1 0 119672 119672 5 0
  125127 125135 1 1 126065 126074 1 1 126075 126075 20 0 126076 126076 30 0
  126077 126077 40 0 126078 126078 50 0 126079 126079 60 0 126080 126080 70 0
  126081 126081 80 0 126082 126082 90 0 126083 126083 100 0 126084 126084 200 0
  126085 126085 300 0 126086 126086 400 0 126087 126087 500 0 126088 126088 600 0
  126089 126089 700 0 126090 126090 800 0 126091 126091 900 0 126092 126092 1000 0
  126093 126093 2000 0 126094 126094 3000 0 126095 126095 4000 0 126096 126096 5000 0
  126097 126097 6000 0 126098 126098 7000 0 126099 126099 8000 0 126100 126100 9000 0
  126101 126101 10000 0 126102 126102 20000 0 126103 126103 30000 0 126104 126104 40000 0
  126105 126105 50000 0 126106 126106 60000 0 126107 126107 70000 0 126108 126108 80000 0
  126109 126109 90000 0 126110 126110 100000 0 126111 126111 200000 0 126112 126112 100000 0
  126113 126113 10000000 0 126114 126114 20000000 0 126115 126123 1 1 126125 126127 -2 0
  126129 126130 1 1 126131 126131 10000 0 126132 126132 100000 0 126209 126218 1 1
  126219 126219 20 0 126220 126220 30 0 126221 126221 40 0 126222 126222 50 0
  126223 126223 60 0 126224 126224 70 0 126225 126225 80 0 126226 126226 90 0
  126227 126227 100 0 126228 126228 200 0 126229 126229 300 0 126230 126230 400 0
  126231 126231 500 0 126232 126232 600 0 126233 126233 700 0 126234 126234 800 0
  126235 126235 900 0 126236 126236 1000 0 126237 126237 2000 0 126238 126238 3000 0
  126239 126239 4000 0 126240 126240 5000 0 126241 126241 6000 0 126242 126242 7000 0
  126243 126243 8000 0 126244 126244 9000 0 126245 126245 10000 0 126246 126246 20000 0
  126247 126247 30000 0 126248 126248 40000 0 126249 126249 50000 0 126250 126250 60000 0
  126251 126251 70000 0 126252 126252 80000 0 126253 126253 90000 0 126255 126263 2 1
  126264 126264 400 0 126265 126265 600 0 126266 126266 2000 0 126267 126267 10000 0
  126268 126269 -2 0 127232 127233 0 0 127234 127242 1 1 127243 127244 0 0
  194704 194704 9 0))
;; END GENERATED char-numeric-runs
;; Character.getNumericValue: an Nd digit's value; else a listed code point's
;; (char-numeric-runs: start end first-value step, sorted, -2 for a fraction);
;; else a Latin letter's 10..35; else -1.
(define (char-numeric-value cp)
  (or (char-nd-value cp)
      (and (fixnum? cp)
           (let loop ((lo 0) (hi (fx- (fxquotient (vector-length char-numeric-runs) 4) 1)))
             (and (fx<=? lo hi)
                  (let* ((mid (fxquotient (fx+ lo hi) 2)) (b (fx* mid 4))
                         (s (vector-ref char-numeric-runs b))
                         (e (vector-ref char-numeric-runs (fx+ b 1))))
                    (cond ((fx<? cp s) (loop lo (fx- mid 1)))
                          ((fx>? cp e) (loop (fx+ mid 1) hi))
                          (else (fx+ (vector-ref char-numeric-runs (fx+ b 2))
                                     (fx* (vector-ref char-numeric-runs (fx+ b 3))
                                          (fx- cp s)))))))))
      (char-latin-value cp)
      -1))
;; Character's getType/isDigit/isWhitespace/isUpperCase/isLowerCase/TYPE and the
;; category constants are registered in one block further below; these are the
;; codepoint conversion statics.
(register-class-statics! "java.lang.Character"
  (list (cons "digit" (lambda (ch radix) (->num (char-digit-value (char->cp ch) (jnum->exact radix)))))
        (cons "forDigit" (lambda (digit radix) (char-for-digit (unbox-int-fast digit) (unbox-int-fast radix))))
        (cons "getNumericValue" (lambda (ch) (->num (char-numeric-value (char->cp ch)))))
        ;; an astral code point is two chars on the JVM, its surrogate pair
        (cons "toChars" (lambda (cp)
                          (let ((c (jolt-unbox-int cp)))
                            (unless (and (>= c 0) (<= c #x10FFFF))
                              (throw-jvm 'IllegalArgumentException
                                         (string-append "Not a valid Unicode code point: 0x"
                                                        (string-upcase (number->string (int->u32 c) 16)))))
                            (na-char-array
                             (if (>= c #x10000)
                                 (jolt-vector (jolt-surrogate (astral-high-unit c))
                                              (jolt-surrogate (astral-low-unit c)))
                                 (jolt-vector (unit->jolt-char c)))))))
        (cons "valueOf" (lambda (ch) (if (or (char? ch) (jsurr? ch)) ch (jolt-char ch))))
        ;; The UTF-16 surrogate API. A surrogate is a code-unit value here
        ;; (values.ss jsurr), so these answer as the JDK's do (#1455).
        (cons "MIN_HIGH_SURROGATE" (jolt-surrogate #xD800))
        (cons "MAX_HIGH_SURROGATE" (jolt-surrogate #xDBFF))
        (cons "MIN_LOW_SURROGATE" (jolt-surrogate #xDC00))
        (cons "MAX_LOW_SURROGATE" (jolt-surrogate #xDFFF))
        (cons "MIN_SURROGATE" (jolt-surrogate #xD800))
        (cons "MAX_SURROGATE" (jolt-surrogate #xDFFF))
        ;; each takes only a char, so a nil fails unboxing and an int is no char
        (cons "isHighSurrogate" (lambda (c) (high-unit? (unbox-char-fast c))))
        (cons "isLowSurrogate" (lambda (c) (low-unit? (unbox-char-fast c))))
        (cons "isSurrogatePair" (lambda (h l) (let* ((h (unbox-char-fast h)) (l (unbox-char-fast l)))
                                                (and (high-unit? h) (low-unit? l)))))
        ;; the JDK's arithmetic on any int, not only an astral code point: the
        ;; high unit of 0 is U+D7C0, a Hangul syllable
        (cons "highSurrogate" (lambda (cp)
                                (unit->jolt-char
                                 (fxand (+ (bitwise-arithmetic-shift-right (int->u32 (jolt-unbox-int cp)) 10)
                                           #xD7C0)
                                        #xFFFF))))
        (cons "lowSurrogate" (lambda (cp) (jolt-surrogate (fx+ #xDC00 (fxand (jolt-unbox-int cp) #x3FF)))))
        (cons "toCodePoint"
              (lambda (h l)
                (let ((h (unbox-char-fast h)) (l (unbox-char-fast l)))
                  (->num (+ (* (- (char->cp h) #xD800) #x400) (- (char->cp l) #xDC00) #x10000)))))
        (cons "isBmpCodePoint" (lambda (cp) (let ((c (unbox-int-fast cp))) (and (>= c 0) (< c #x10000)))))
        (cons "isSupplementaryCodePoint"
              (lambda (cp) (let ((c (unbox-int-fast cp))) (and (>= c #x10000) (<= c #x10FFFF)))))
        (cons "isValidCodePoint" (lambda (cp) (let ((c (unbox-int-fast cp))) (and (>= c 0) (<= c #x10FFFF)))))))

;; java.util.regex.Pattern statics (compile/quote/MULTILINE) are registered once
;; in host-static-classes.ss — the flags-aware compile there subsumes the plain
;; one-arg form this file used to register.

;; clojure.lang.BigInt / clojure.lang.Numbers: jolt has one exact-integer type
;; (Chez bignums auto-reduce), so BigInt.fromBigInteger and Numbers.reduceBigInt
;; are identity. tools.reader's number parser threads integers through these.
(define identity-num-statics (list (cons "fromBigInteger" (lambda (x) x))))
(register-class-statics! "BigInt" identity-num-statics)
(register-class-statics! "clojure.lang.BigInt" identity-num-statics)
(register-class-statics! "clojure.lang.Numbers"
  (list (cons "reduceBigInt" (lambda (x) x)) (cons "toRatio" (lambda (x) x))
        (cons "inc" jolt-inc) (cons "dec" jolt-dec)
        (cons "unchecked_inc" jolt-uncinc) (cons "unchecked_dec" jolt-uncdec)
        (cons "isZero" jolt-zero?) (cons "isPos" jolt-pos?) (cons "isNeg" jolt-neg?)
        (cons "add" jolt-add2) (cons "minus" jolt-sub2) (cons "multiply" jolt-mul2)
        (cons "unchecked_add" jolt-uncadd2) (cons "unchecked_minus" jolt-uncsub2)
        (cons "unchecked_multiply" jolt-uncmul2) (cons "remainder" jolt-rem)
        (cons "lt" jolt-lt2) (cons "gt" jolt-gt2)
        (cons "lte" jolt-le2) (cons "gte" jolt-ge2)
        (cons "equiv" jolt-num-equiv)
        ;; Numbers.compare(x, y): -1 when x < y, 1 when y < x, else 0, by lt both
        ;; ways as the JVM does, so a NaN on either side answers 0.
        (cons "compare" (lambda (x y) (cond ((jolt-lt2 x y) -1) ((jolt-lt2 y x) 1) (else 0))))))

(define (now-millis)
  (let ((t (current-time 'time-utc)))
    (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))
;; The clock every DEADLINE in the runtime is on: milliseconds from an arbitrary
;; origin, never stepping (System/nanoTime's clock, in millis). now-millis is the
;; wall clock, for dating things; a deadline read off it fires early or holds on
;; for hours when ntp or a user steps the clock mid-wait (#1303).
(define (mono-millis)
  (let ((t (current-time 'time-monotonic)))
    (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))
;; (mono-deadline ms) — the deadline ms from now, the one way to build one. A
;; positive timeout's deadline is EXACT: a rational millisecond off the clock read
;; at full precision, so a wait ends when its time has passed, as the JDK's timed
;; waits (all on System.nanoTime) do. It used to be a whole millisecond rounded up
;; from now -- rounded up so a wait never returned early -- and with the wake
;; latency on top, (deref p 1 nil) took 2ms where the JDK takes 1.1. ms may be
;; fractional (a TimeUnit finer than a millisecond, Thread.sleep's nanos).
;; A timeout of zero or less is due already: a whole millisecond off the truncated
;; now, so mono-due? answers it from the cheap clock.
(define (mono-deadline ms)
  (if (<= ms 0)
      (let ((t (current-time 'time-monotonic)))
        (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000)
           (exact (floor ms))))
      (mono-deadline-exact ms)))

;; A deadline is a number of mono-millis: a fixnum (a due one, or one built from a
;; whole-millisecond clock read by a caller) or an exact rational. The two compare
;; on one clock below.
(define (mono-nanos)
  (let ((t (current-time 'time-monotonic)))
    (+ (* 1000000000 (time-second t)) (time-nanosecond t))))
(define (mono-deadline-exact ms)
  (+ (/ (mono-nanos) 1000000) (exact ms)))
;; (mono-ms-until deadline) — the milliseconds left until a deadline, exact and
;; negative once it has passed, for a poll loop that sizes its naps by it.
(define (mono-ms-until deadline)
  (- deadline (/ (mono-nanos) 1000000)))
;; (mono-due? deadline) — has the deadline passed. For a whole deadline this is
;; exactly (>= (mono-millis) deadline); an exact one is read at full precision.
(define (mono-due? deadline)
  (if (fixnum? deadline)
      (>= (mono-millis) deadline)
      (>= (mono-nanos) (* 1000000 deadline))))
;; (mono-duration-until deadline) — the time-duration from now until a deadline,
;; never negative, for a relative wait. Now is read at full precision: a wait of
;; (- deadline (mono-millis)) ms starts from the truncated millisecond and so
;; overshoots by however far into that millisecond now was.
(define (mono-duration-until deadline)
  (wait-ns->duration (- (exact (ceiling (* 1000000 deadline))) (mono-nanos))))
;; A relative wait of NS nanoseconds (clamped at 0) as a time-duration. Chez on
;; Windows rounds a timed wait to the NEAREST millisecond, so a tail under half
;; a millisecond waited 0 ms and the caller's loop spun until its deadline; there
;; the wait rounds up to whole milliseconds, the platform's own granularity.
(define wait-round-to-ms? (eq? (sa-os-family) 'windows))
(define (wait-ns->duration ns)
  (let* ((ns (max 0 ns))
         (ns (if wait-round-to-ms? (* 1000000 (div (+ ns 999999) 1000000)) ns)))
    (make-time 'time-duration (mod ns 1000000000) (div ns 1000000000))))

;; clojure.core/current-time-ms — epoch milliseconds.
(def-var! "clojure.core" "current-time-ms" (lambda () (->num (now-millis))))
;; clojure.core/current-time-ns — the MONOTONIC nanosecond clock, and what the
;; `time` macro measures with. The JVM's time is (System/nanoTime)-based, and the
;; two properties that buys matter: an interval shorter than a millisecond is
;; visible rather than 0, and no clock adjustment can make an elapsed time come out
;; negative. current-time-ms is the wall clock and has neither. Kept as a core fn
;; rather than having the macro reach for System/nanoTime so the core overlay does
;; not depend on the java class-statics layer.
(def-var! "clojure.core" "current-time-ns" (lambda () (->num (jolt-mono-nanos))))
(register-class-statics! "System"
  (list (cons "currentTimeMillis" (lambda () (->num (now-millis))))
        ;; System/nanoTime is the JVM's MONOTONIC high-resolution timer, not the
        ;; wall clock in finer units — its origin is arbitrary and only differences
        ;; between two readings are meaningful. It was (* 1000000 (now-millis)):
        ;; wall-clock derived, so an ntp step could run it backwards, and
        ;; millisecond-granular, so any interval under a millisecond timed as 0.
        ;; jolt-mono-nanos (rt.ss) is Chez's 'time-monotonic clock, which is both.
        (cons "nanoTime" (lambda () (->num (jolt-mono-nanos))))
        ;; jolt-exit-process (rt.ss), not Chez's exit: this has to end the PROCESS
        ;; from whichever thread called it, the way System.exit does.
        (cons "exit" (lambda args (jolt-exit-process (if (null? args) 0 (jnum->exact (car args))))))
        ;; System/gc -> a full Chez collection (so weak references clear and their
        ;; guardians fire); Runtime.gc() routes here too.
        (cons "gc" (lambda _
                     ;; System.gc is a HINT on the JVM and never throws; Chez's
                     ;; collect refuses when multiple threads are active, so a
                     ;; guarded no-op is the faithful behavior under live threads.
                     (guard (e (#t #f)) (jolt-collect-full!))
                     jolt-nil))
        ;; No finalizers on this host, so running them is genuinely a no-op — which
        ;; is also all the JVM promises (a hint, deprecated for removal since 18).
        ;; criterium calls it alongside System/gc to settle the heap before timing.
        (cons "runFinalization" (lambda _ jolt-nil))
        ;; wrapped in lambdas: the helpers are defined below, resolved at call time.
        (cons "getProperty" (lambda (k . d) (apply sys-get-property k d)))
        (cons "setProperty" (lambda (k v) (sys-set-property k v)))
        (cons "clearProperty" (lambda (k) (sys-clear-property k)))
        (cons "getProperties" (lambda () (sys-properties-map)))
        ;; getenv() is the whole environment, getenv(name) one variable — and
        ;; nothing else: spelled as a rest arg, (System/getenv "HOME" 1) answered
        ;; the variable instead of the JVM's arity miss.
        (cons "getenv" (case-lambda (() (sys-getenv)) ((k) (sys-getenv k))))
        ;; System/console: a java.io.Console when stdin and stdout are both
        ;; terminals, nil otherwise (io-streams.ss system-console), resolved at
        ;; call time.
        (cons "console" (lambda () (system-console)))
        (cons "lineSeparator" (lambda _ "\n"))
        ;; System.mapLibraryName: the platform's shared-library file name, decided
        ;; from the same OS family as os.name. nil is a NullPointerException with
        ;; no message, as the JVM's native throws it.
        (cons "mapLibraryName"
              (lambda (name)
                (if (jolt-nil? name)
                    (throw-jvm 'NullPointerException jolt-nil)
                    (case (sa-os-family)
                      ((macos) (string-append "lib" name ".dylib"))
                      ((windows) (string-append name ".dll"))
                      (else (string-append "lib" name ".so"))))))
        ;; identityHashCode is the object's own hash, not its contents' —
        ;; equal-hash answers one constant for every procedure and hashes a
        ;; collection structurally, so two distinct fns (and two equal vectors)
        ;; came back with the same "identity". jolt-identity-hasheq is the
        ;; per-object id a weak side table hands out, which is also what
        ;; (hash f) reports, exactly as on the JVM.
        ;; nil is the one input with no object to identify, and the JVM answers 0
        ;; for it rather than hashing the reference.
        (cons "identityHashCode"
              (lambda (x) (if (jolt-nil? x) 0 (->num (jolt-identity-hasheq x)))))
        ;; System.arraycopy(src, srcPos, dest, destPos, length). Specified to
        ;; behave as if the source range were copied to a temporary first, so a
        ;; copy that OVERLAPS within one array still reads pre-copy values —
        ;; walking backwards when the ranges overlap forwards is what gives that
        ;; without the temporary.
        (cons "arraycopy" (lambda (src src-pos dst dst-pos len)
                            (sys-arraycopy src src-pos dst dst-pos len)))))

;; HotSpot's own wording and order (typeArrayKlass/objArrayKlass copy_array), which
;; names a reference array "object array" whatever its element type.
(define (arraycopy-label a)
  (let ((k (jolt-array-kind a)))
    (if (na-ref-kind? k) "object array" (symbol->string k))))
(define (arraycopy-store-throw msg)
  (throw-jvm 'ArrayStoreException (string-append "arraycopy: " msg)))
(define (arraycopy-range-throw . parts)
  (jolt-throw (jolt-host-throwable "java.lang.ArrayIndexOutOfBoundsException"
                                   (apply string-append "arraycopy: " parts))))
(define (arraycopy-out-of-bounds what i a)
  (arraycopy-range-throw what " " (number->string i) " out of bounds for "
                         (arraycopy-label a) "[" (number->string (ja-len a)) "]"))
;; an arraycopy out of SRC into a place that has the room, as a buffered stream makes
(define (arraycopy-source-check! src sp n)
  (cond ((jolt-nil? src) (throw-jvm 'NullPointerException jolt-nil))
        ((negative? sp) (arraycopy-out-of-bounds "source index" sp src))
        ((negative? n) (arraycopy-range-throw "length " (number->string n) " is negative"))
        ((> (+ sp n) (ja-len src)) (arraycopy-out-of-bounds "last source index" (+ sp n) src))))
;; The int arguments are cast first, in order, and then the arrays are looked at.
(define-syntax arraycopy-int
  (syntax-rules ()
    ((_ i) (let ((v i)) (if (and (fixnum? v) (fx<=? -2147483648 v 2147483647)) v (arraycopy-cast-int v))))))
(define (arraycopy-cast-int i)
  (let ((n (->idx i))) (index-int-check! n) n))
(define (sys-arraycopy src src-pos dst dst-pos len)
  (let* ((sp (arraycopy-int src-pos)) (dp (arraycopy-int dst-pos)) (n (arraycopy-int len)))
    (when (or (jolt-nil? src) (jolt-nil? dst))
      (throw-jvm 'NullPointerException "arraycopy source or destination is nil"))
    (unless (jolt-array? src)
      (arraycopy-store-throw (string-append "source type " (jolt-class-label src) " is not an array")))
    (unless (jolt-array? dst)
      (arraycopy-store-throw (string-append "destination type " (jolt-class-label dst) " is not an array")))
    (let ((sk (jolt-array-kind src)) (dk (jolt-array-kind dst)) (slen (ja-len src)) (dlen (ja-len dst)))
      ;; A copy between different element kinds is the JVM's ArrayStoreException;
      ;; only reference arrays may differ, and then each element is checked as it is
      ;; stored (arraycopy-checked! below).
      (unless (or (eq? sk dk) (and (na-ref-kind? sk) (na-ref-kind? dk)))
        (arraycopy-store-throw (string-append "type mismatch: can not copy " (arraycopy-label src)
                                              "[] into " (arraycopy-label dst) "[]")))
      (cond ((fx<? sp 0) (arraycopy-out-of-bounds "source index" sp src))
            ((fx<? dp 0) (arraycopy-out-of-bounds "destination index" dp dst))
            ((fx<? n 0) (arraycopy-range-throw "length " (number->string n) " is negative"))
            ((fx>? (fx+ sp n) slen) (arraycopy-out-of-bounds "last source index" (fx+ sp n) src))
            ((fx>? (fx+ dp n) dlen) (arraycopy-out-of-bounds "last destination index" (fx+ dp n) dst)))
      ;; ja-copy-range! (natives-array.ss) owns the move: a block copy between two
      ;; bytevector, flvector or fxvector backings, and the descending walk when the regions overlap
      ;; forwards inside one array — which is what gives the JVM's "as if the source
      ;; were copied to a temporary first" without the temporary.
      ;; Into a typed reference array from one whose component class is not
      ;; known to be assignable to it, every element is checked.
      (if (and (string? dk) (not (arraycopy-kind-assignable? sk dk)))
          (arraycopy-checked! src sp dst dp n sk dk)
          (ja-copy-range! src sp dst dp n)))
    jolt-nil))
;; Is every element of an array of kind SK storable in one of kind DK? Unknown to
;; the class model reads as yes (natives-array.ss na-class-assignable?).
(define (arraycopy-kind-assignable? sk dk)
  (and (string? sk)
       (or (string=? sk dk)
           (na-array-class-assignable? (na-kind-class-name sk) (na-kind-class-name dk)))))
;; HotSpot's objArrayKlass copy: the elements before the first one the
;; destination refuses are copied, then the ArrayStoreException — "type mismatch"
;; when the destination's component is not even a subclass of the source's,
;; "element type mismatch" when it is and one element was not.
(define (arraycopy-checked! src sp dst dp n sk dk)
  (let loop ((i 0))
    (cond ((= i n) (ja-copy-range! src sp dst dp n))
          ((na-ref-storable? dk (ja-ref src (+ sp i))) (loop (+ i 1)))
          (else
           (ja-copy-range! src sp dst dp i)
           (arraycopy-store-throw
            (if (and (string? sk) (not (arraycopy-kind-assignable? dk sk)))
                (string-append "type mismatch: can not copy " sk "[] into " dk "[]")
                (string-append "element type mismatch: can not cast one of the elements of "
                               (na-kind-element-name sk) "[] to the type of the destination array, "
                               dk)))))))

;; java.lang.Long.bitCount: the population count of the value's 64-bit two's-
;; complement (mask to 64 bits so a negative long counts like the JVM, e.g.
;; bitCount(-1) = 64). test.check's splittable PRNG uses it.
(define long-mask64 #xFFFFFFFFFFFFFFFF)
(define long-2^63 (expt 2 63))
(define long-2^64 (expt 2 64))
;; interpret a 64-bit value as a signed long (top bit = sign), like the JVM.
(define (as-signed64 v) (if (>= v long-2^63) (- v long-2^64) v))
;; and back: a negative long as its 64-bit unsigned form, for the unsigned string
;; conversions (Long.toHexString(-1) is "ffffffffffffffff").
(define (long->u64 n) (if (< n 0) (+ n long-2^64) n))
(define (long-nlz n) (- 64 (integer-length (bitwise-and (jnum->exact n) long-mask64))))
(define (long-reverse n)
  (let ((v (bitwise-and (jnum->exact n) long-mask64)))
    (let loop ((i 0) (r 0))
      (if (fx=? i 64) (as-signed64 r)
          (loop (fx+ i 1)
                (bitwise-ior (bitwise-arithmetic-shift-left r 1)
                             (bitwise-and (bitwise-arithmetic-shift-right v i) 1)))))))
;; At most eight decimal digits fit a fixnum even on 32-bit Chez.
;; Let the shared parser handle longer strings and report all failures.
(define (parse-long-decimal s)
  (or (and (string? s)
           (let ((n (string-length s)))
             (and (fx<=? 1 n 8)
                  (let* ((c (string-ref s 0))
                         (negative? (char=? c #\-))
                         (start (if (or negative? (char=? c #\+)) 1 0)))
                    (and (fx<? start n)
                         (let loop ((i start) (acc 0))
                           (if (fx=? i n)
                               (if negative? (fx- 0 acc) acc)
                               (let ((digit (fx- (char->integer (string-ref s i)) 48)))
                                 (and (fx<=? 0 digit 9)
                                      (loop (fx+ i 1) (fx+ (fx* acc 10) digit)))))))))))
      (parse-int-or-throw s 10 "long")))

(register-class-statics! "Long"
  (list (cons "TYPE" "long")
        (cons "MAX_VALUE" (->num 9223372036854775807))
        (cons "MIN_VALUE" (->num -9223372036854775808))
        (cons "bitCount" (lambda (n) (->num (bits-count (jolt-unbox-long n) 64))))
        (cons "numberOfLeadingZeros" (lambda (n) (->num (long-nlz (jolt-unbox-long n)))))
        (cons "numberOfTrailingZeros" (lambda (n) (->num (bits-ntz (jolt-unbox-long n) 64))))
        (cons "highestOneBit" (lambda (n) (->num (bits-highest (jolt-unbox-long n) 64))))
        (cons "lowestOneBit" (lambda (n) (->num (bits-lowest (jolt-unbox-long n) 64))))
        (cons "reverse" (lambda (n) (->num (long-reverse (jolt-unbox-long n)))))
        (cons "reverseBytes" (lambda (n) (->num (bits-reverse-bytes (jolt-unbox-long n) 64))))
        (cons "rotateLeft" (lambda (n d) (->num (bits-rotl (jolt-unbox-long n) (jolt-unbox-int d) 64))))
        (cons "rotateRight" (lambda (n d) (->num (bits-rotl (jolt-unbox-long n) (- (jolt-unbox-int d)) 64))))
        (cons "compress" (lambda (n m) (->num (bits-compress (jolt-unbox-long n) (jolt-unbox-long m) 64))))
        (cons "expand" (lambda (n m) (->num (bits-expand (jolt-unbox-long n) (jolt-unbox-long m) 64))))
        (cons "signum" (lambda (n) (let ((a (jolt-unbox-long n))) (->num (cond ((< a 0) -1) ((> a 0) 1) (else 0))))))
        (cons "sum" (lambda (a b) (->num (bits-s (bits-u (+ (jolt-unbox-long a) (jolt-unbox-long b)) 64) 64))))
        (cons "max" (lambda (a b) (->num (max (jolt-unbox-long a) (jolt-unbox-long b)))))
        (cons "min" (lambda (a b) (->num (min (jolt-unbox-long a) (jolt-unbox-long b)))))
        (cons "hashCode" (lambda (a) (let ((u (bits-u (jolt-unbox-long a) 64)))
                                       (->num (bits-s (bitwise-and (bitwise-xor u (bitwise-arithmetic-shift-right u 32))
                                                                   #xFFFFFFFF)
                                                      32)))))
        (cons "compareUnsigned" (lambda (a b) (unsigned-compare (jolt-unbox-long a) (jolt-unbox-long b) 64)))
        (cons "divideUnsigned" (lambda (a b) (unsigned-divide quotient (jolt-unbox-long a) (jolt-unbox-long b) 64)))
        (cons "remainderUnsigned" (lambda (a b) (unsigned-divide remainder (jolt-unbox-long a) (jolt-unbox-long b) 64)))
        (cons "toUnsignedString" (case-lambda ((a) (unsigned-string (jolt-unbox-long a) '() 64)) ((a r) (unsigned-string (jolt-unbox-long a) (list r) 64))))
        (cons "parseLong" (case-lambda
                            ((s) (parse-long-decimal s))
                            ((s r) (parse-int-or-throw s (jolt-unbox-int r) "long"))
                            ((s b e r) (parse-int-range s b e r "long"))))
        (cons "decode" (lambda (s) (decode-or-throw s "long")))
        (cons "valueOf" (lambda (s . r) (parse-int-or-throw s (parse-radix r) "long")))
        ;; the Reflector's, for a call no overload fits (records-interop.ss)
        (cons "valueOf(reflect)" jolt-reflect-long-value-of)
        (cons "compare" (lambda (x y) (let ((a (jnum->exact x)) (b (jnum->exact y)))
                                        (->num (cond ((< a b) -1) ((> a b) 1) (else 0))))))
        ;; toHexString/toOctalString/toBinaryString are UNSIGNED (the value's 64-bit
        ;; two's complement, lowercase); toString with a radix is signed magnitude.
        ;; Chez's number->string emits uppercase hex digits, so downcase them all —
        ;; Integer/toString had the same slip ((Integer/toString -255 16) was "-FF").
        (cons "toHexString" (lambda (x) (string-downcase (number->string (long->u64 (jnum->exact x)) 16))))
        (cons "toOctalString" (lambda (x) (number->string (long->u64 (jnum->exact x)) 8)))
        (cons "toBinaryString" (lambda (x) (number->string (long->u64 (jnum->exact x)) 2)))
        ;; radix 10 of a fixnum is the digit loop (values.ss jolt-fixnum->string);
        ;; another radix, or a bignum, is Chez's printer
        (cons "toString" (lambda (x . r)
                           (let ((n (jnum->exact x)))
                             (if (and (null? r) (fixnum? n))
                                 (jolt-fixnum->string n)
                                 (string-downcase (number->string n (if (null? r) 10 (java-radix (car r)))))))))))

;; Integer.toString(i, radix) and Long's: a radix outside 2..36 is 10
(define (java-radix r)
  (let ((r (jolt-unbox-int r))) (if (and (>= r 2) (<= r 36)) r 10)))
;; The bit twiddles Integer and Long share, over a W-bit two's-complement value
;; (the argument already unboxed to that width's range), answering it signed.
(define (bits-u x w) (bitwise-and x (- (bitwise-arithmetic-shift-left 1 w) 1)))
(define (bits-s u w) (if (>= u (bitwise-arithmetic-shift-left 1 (- w 1))) (- u (bitwise-arithmetic-shift-left 1 w)) u))
(define (bits-count x w) (bitwise-bit-count (bits-u x w)))
(define (bits-ntz x w) (if (= x 0) w (bitwise-first-bit-set x)))
(define (bits-nlz x w) (- w (integer-length (bits-u x w))))
(define (bits-highest x w)
  (if (= x 0) 0 (bits-s (bitwise-arithmetic-shift-left 1 (- (integer-length (bits-u x w)) 1)) w)))
(define (bits-lowest x w) (bits-s (bitwise-and (bits-u x w) (bits-u (- x) w)) w))
(define (bits-rotl x d w)
  (let ((u (bits-u x w)) (d (modulo d w)))
    (bits-s (bits-u (bitwise-ior (bitwise-arithmetic-shift-left u d)
                                 (bitwise-arithmetic-shift-right u (- w d)))
                    w)
            w)))
(define (bits-reverse x w)
  (let ((u (bits-u x w)))
    (let loop ((i 0) (r 0))
      (if (= i w) (bits-s r w)
          (loop (+ i 1) (bitwise-ior (bitwise-arithmetic-shift-left r 1)
                                     (bitwise-and (bitwise-arithmetic-shift-right u i) 1)))))))
(define (bits-reverse-bytes x w)
  (let ((u (bits-u x w)))
    (let loop ((i 0) (r 0))
      (if (= i w) (bits-s r w)
          (loop (+ i 8) (bitwise-ior (bitwise-arithmetic-shift-left r 8)
                                     (bitwise-and (bitwise-arithmetic-shift-right u i) #xFF)))))))
;; compress gathers the bits of X under MASK into the low end; expand scatters
;; the low bits of X out to MASK's positions
(define (bits-compress x m w)
  (let ((u (bits-u x w)) (m (bits-u m w)))
    (let loop ((i 0) (j 0) (r 0))
      (cond ((= i w) (bits-s r w))
            ((bitwise-bit-set? m i)
             (loop (+ i 1) (+ j 1) (if (bitwise-bit-set? u i) (bitwise-ior r (bitwise-arithmetic-shift-left 1 j)) r)))
            (else (loop (+ i 1) j r))))))
(define (bits-expand x m w)
  (let ((u (bits-u x w)) (m (bits-u m w)))
    (let loop ((i 0) (j 0) (r 0))
      (cond ((= i w) (bits-s r w))
            ((bitwise-bit-set? m i)
             (loop (+ i 1) (+ j 1) (if (bitwise-bit-set? u j) (bitwise-ior r (bitwise-arithmetic-shift-left 1 i)) r)))
            (else (loop (+ i 1) j r))))))
;; Integer.parseInt(CharSequence, begin, end, radix) and Long's: the range is
;; checked against the text first (Objects.checkFromToIndex), then the slice
;; parses at the radix
(define (parse-int-range s b e radix type)
  (when (jolt-nil? s) (throw-jvm 'NullPointerException jolt-nil))
  (let* ((str (jolt-str-piece s))
         (b (jolt-unbox-int b)) (e (jolt-unbox-int e)) (radix (jolt-unbox-int radix))
         (len (string-length str)))
    (unless (and (<= 0 b) (<= b e) (<= e len))
      (throw-jvm 'IndexOutOfBoundsException
                 (string-append "Range [" (number->string b) ", " (number->string e)
                                ") out of bounds for length " (number->string len))))
    (when (or (< radix 2) (> radix 36)) (parse-int-or-throw "0" radix type))
    (let* ((row (assoc type java-int-types))
           (v (java-int-parse-range str b e radix (cadr row) (caddr row))))
      (if (string? v)
          (throw-jvm 'NumberFormatException
                     (if (and (= b e) (string=? type "int")) "For input string: \"\"" v))
          (->num v)))))
;; parseX(String) / parseX(String, radix) / valueOf(String, radix): the radix is
;; an int parameter
(define (parse-radix r) (if (null? r) 10 (jolt-unbox-int (car r))))
;; Integer's and Long's unsigned arithmetic, the operands read as W-bit unsigned
(define (unsigned-compare a b w)
  (let ((x (bits-u a w)) (y (bits-u b w))) (->num (cond ((< x y) -1) ((> x y) 1) (else 0)))))
(define (unsigned-divide op a b w)
  (when (= b 0) (throw-jvm 'ArithmeticException "/ by zero"))
  (->num (bits-s (op (bits-u a w) (bits-u b w)) w)))
(define (unsigned-string a r w)
  (string-downcase (number->string (bits-u a w) (if (null? r) 10 (java-radix (car r))))))
;; Short.compare and Byte's: the difference
(define (small-compare cast) (lambda (a b) (->num (- (cast a) (cast b)))))
(define (small-compare-unsigned cast w)
  (lambda (a b) (->num (- (bits-u (cast a) w) (bits-u (cast b) w)))))
;; a boolean parameter: nil fails unboxing, anything else that is no Boolean the cast
(define (jolt-unbox-boolean x)
  (cond ((boolean? x) x)
        ((jolt-nil? x)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"java.lang.Boolean.booleanValue()\" because \"x\" is null"))
        (else (jolt-checkcast-fail x "java.lang.Boolean"))))

;; JVM Integer.toHexString/etc. treat the int as 32-bit unsigned.
(define (int->u32 n) (if (< n 0) (+ n 4294967296) n))
(register-class-statics! "Integer"
  (list (cons "MAX_VALUE" (->num 2147483647)) (cons "MIN_VALUE" (->num -2147483648))
        ;; the primitive class token (int.class); jolt models a class as its name
        (cons "TYPE" "int")
        (cons "valueOf" (lambda (x . r)
                          (if (number? x) (->num x)
                              (parse-int-or-throw x (if (null? r) 10 (jnum->exact (car r))) "int"))))
        (cons "parseInt" (case-lambda
                           ((x) (parse-int-or-throw x 10 "int"))
                           ((x r) (parse-int-or-throw x (jolt-unbox-int r) "int"))
                           ((x b e r) (parse-int-range x b e r "int"))))
        (cons "bitCount" (lambda (n) (->num (bits-count (jolt-unbox-int n) 32))))
        (cons "numberOfLeadingZeros" (lambda (n) (->num (bits-nlz (jolt-unbox-int n) 32))))
        (cons "numberOfTrailingZeros" (lambda (n) (->num (bits-ntz (jolt-unbox-int n) 32))))
        (cons "highestOneBit" (lambda (n) (->num (bits-highest (jolt-unbox-int n) 32))))
        (cons "lowestOneBit" (lambda (n) (->num (bits-lowest (jolt-unbox-int n) 32))))
        (cons "reverse" (lambda (n) (->num (bits-reverse (jolt-unbox-int n) 32))))
        (cons "reverseBytes" (lambda (n) (->num (bits-reverse-bytes (jolt-unbox-int n) 32))))
        (cons "rotateLeft" (lambda (n d) (->num (bits-rotl (jolt-unbox-int n) (jolt-unbox-int d) 32))))
        (cons "rotateRight" (lambda (n d) (->num (bits-rotl (jolt-unbox-int n) (- (jolt-unbox-int d)) 32))))
        (cons "compress" (lambda (n m) (->num (bits-compress (jolt-unbox-int n) (jolt-unbox-int m) 32))))
        (cons "expand" (lambda (n m) (->num (bits-expand (jolt-unbox-int n) (jolt-unbox-int m) 32))))
        (cons "sum" (lambda (a b) (->num (bits-s (bits-u (+ (jolt-unbox-int a) (jolt-unbox-int b)) 32) 32))))
        (cons "hashCode" (lambda (a) (->num (jolt-unbox-int a))))
        (cons "toUnsignedLong" (lambda (a) (->num (bits-u (jolt-unbox-int a) 32))))
        (cons "compareUnsigned" (lambda (a b) (unsigned-compare (jolt-unbox-int a) (jolt-unbox-int b) 32)))
        (cons "divideUnsigned" (lambda (a b) (unsigned-divide quotient (jolt-unbox-int a) (jolt-unbox-int b) 32)))
        (cons "remainderUnsigned" (lambda (a b) (unsigned-divide remainder (jolt-unbox-int a) (jolt-unbox-int b) 32)))
        (cons "toUnsignedString" (case-lambda ((a) (unsigned-string (jolt-unbox-int a) '() 32)) ((a r) (unsigned-string (jolt-unbox-int a) (list r) 32))))
        (cons "decode" (lambda (x) (decode-or-throw x "int")))
        ;; Integer.compare(int, int): -1/0/1 exactly, not an arbitrary sign value.
        (cons "compare" (lambda (x y) (let ((a (jnum->exact x)) (b (jnum->exact y)))
                                        (->num (cond ((< a b) -1) ((> a b) 1) (else 0))))))
        ;; Integer.signum(int): -1/0/1 as an int. Math/signum is the double-valued
        ;; one and stays separate.
        (cons "signum" (lambda (x) (let ((a (jnum->exact x)))
                                     (->num (cond ((< a 0) -1) ((> a 0) 1) (else 0))))))
        ;; lowercase, like the JVM; a negative int is the 32-bit unsigned form.
        (cons "toHexString" (lambda (x) (string-downcase (number->string (int->u32 (jnum->exact x)) 16))))
        (cons "toOctalString" (lambda (x) (number->string (int->u32 (jnum->exact x)) 8)))
        (cons "toBinaryString" (lambda (x) (number->string (int->u32 (jnum->exact x)) 2)))
        ;; radix 10 of a fixnum is the digit loop (values.ss jolt-fixnum->string);
        ;; another radix, or a bignum, is Chez's printer
        ;; toString(int) and toString(int, radix): the int unboxes, so a long past
        ;; the int range is an overflow
        (cons "toString" (lambda (x . r)
                           (let ((n (jolt-unbox-int x)))
                             (if (null? r)
                                 (jolt-fixnum->string n)
                                 (string-downcase (number->string n (java-radix (car r))))))))
        ;; Integer.max/min (Java 8): plain two-arg integer max/min, not clojure.core's
        ;; variadic ones — orchard calls them.
        (cons "max" (lambda (x y) (->num (max (jnum->exact x) (jnum->exact y)))))
        (cons "min" (lambda (x y) (->num (min (jnum->exact x) (jnum->exact y)))))))

;; Byte / Short bounds (their values are plain integers on jolt; the statics let
;; libraries reference the JVM ranges — clojure.test.check generates over them).
(register-class-statics! "Byte"
  (list (cons "TYPE" "byte")
        (cons "MAX_VALUE" (->num 127)) (cons "MIN_VALUE" (->num -128))
        (cons "valueOf" (lambda (x . r) (->num (if (number? x) x (parse-int-or-throw x (parse-radix r) "byte")))))
        (cons "parseByte" (lambda (x . r) (parse-int-or-throw x (parse-radix r) "byte")))
        (cons "compare" (small-compare jolt-byte-cast))
        (cons "compareUnsigned" (small-compare-unsigned jolt-byte-cast 8))
        (cons "hashCode" (lambda (x) (->num (jolt-byte-cast x))))
        (cons "decode" (lambda (x) (decode-or-throw x "byte")))
        ;; interpret the low 8 bits as unsigned (0..255): a signed byte -1 -> 255.
        (cons "toUnsignedLong" (lambda (x) (->num (bitwise-and (jnum->exact x) #xFF))))
        (cons "toUnsignedInt" (lambda (x) (->num (bitwise-and (jnum->exact x) #xFF))))
        (cons "toString" (lambda (x . r) (number->string (jnum->exact x))))))
(register-class-statics! "Short"
  (list (cons "TYPE" "short")
        (cons "MAX_VALUE" (->num 32767)) (cons "MIN_VALUE" (->num -32768))
        (cons "valueOf" (lambda (x . r) (->num (if (number? x) x (parse-int-or-throw x (parse-radix r) "short")))))
        (cons "parseShort" (lambda (x . r) (parse-int-or-throw x (parse-radix r) "short")))
        (cons "reverseBytes" (lambda (x) (->num (bits-reverse-bytes (jolt-short-cast x) 16))))
        (cons "compare" (small-compare jolt-short-cast))
        (cons "compareUnsigned" (small-compare-unsigned jolt-short-cast 16))
        (cons "hashCode" (lambda (x) (->num (jolt-short-cast x))))
        (cons "toUnsignedInt" (lambda (x) (->num (bits-u (jolt-short-cast x) 16))))
        (cons "toUnsignedLong" (lambda (x) (->num (bits-u (jolt-short-cast x) 16))))
        (cons "decode" (lambda (x) (decode-or-throw x "short")))
        (cons "toString" (lambda (x . r) (number->string (jnum->exact x))))))


;; java.lang.Void has no values — it exists so a caller can NAME the void
;; primitive type, which is the only thing TYPE is for here. sci's prim->class
;; maps every primitive name to its class token and stops at the first one
;; missing, so the whole of sci.core failed to load without it.
(register-class-statics! "Void" (list (cons "TYPE" "void")))
(register-class-statics! "java.lang.Void" (list (cons "TYPE" "void")))

(define (jolt-parse-boolean s)
  (and (string? s) (string=? "true" (ascii-string-down s))))
(register-class-statics! "Boolean"
  (list (cons "TYPE" "boolean")
        ;; null and any text but "true" (in any case) are false
        (cons "parseBoolean" (lambda (s) (jolt-parse-boolean (if (or (string? s) (jolt-nil? s)) s (jolt-str-piece s)))))
        ;; Boolean.valueOf(boolean) and valueOf(String); there is no other overload
        (cons "valueOf" (lambda (x)
                          (cond ((boolean? x) x)
                                ((or (string? x) (jolt-nil? x)) (jolt-parse-boolean x))
                                (else (throw-jvm 'IllegalArgumentException
                                                 "No matching method valueOf found taking 1 args")))))
        ;; Boolean.toString(boolean): nil fails the unboxing, anything else has
        ;; no overload
        (cons "toString" (lambda (b)
                           (cond ((boolean? b) (if b "true" "false"))
                                 ((jolt-nil? b)
                                  (throw-jvm 'NullPointerException
                                             "Cannot invoke \"java.lang.Boolean.booleanValue()\" because \"null\" is null"))
                                 (else (throw-jvm 'IllegalArgumentException
                                                  "No matching method toString found taking 1 args")))))
        (cons "compare" (lambda (a b) (let ((x (jolt-unbox-boolean a)) (y (jolt-unbox-boolean b)))
                                        (->num (cond ((eq? x y) 0) (x 1) (else -1))))))
        (cons "hashCode" (lambda (a) (->num (if (jolt-unbox-boolean a) 1231 1237))))
        (cons "logicalAnd" (lambda (a b) (let ((x (jolt-unbox-boolean a))) (and (jolt-unbox-boolean b) x))))
        (cons "logicalOr" (lambda (a b) (let ((x (jolt-unbox-boolean a))) (or (jolt-unbox-boolean b) x))))
        (cons "logicalXor" (lambda (a b) (not (eq? (jolt-unbox-boolean a) (jolt-unbox-boolean b)))))
        (cons "TRUE" #t) (cons "FALSE" #f)))

;; Integer.parseUnsignedInt and Long.parseUnsignedLong, along JDK 21's own paths
;; so each failure is the one it raises: a string short enough to fit is
;; parseInt's / parseLong's, a longer one parses wider and is range-checked.
(define (unsigned-minus-throw s)
  (throw-jvm 'NumberFormatException
             (string-append "Illegal leading minus sign on unsigned string " s ".")))
(define (unsigned-range-throw s type)
  (throw-jvm 'NumberFormatException
             (string-append "String value " s " exceeds range of unsigned " type ".")))
(define (unsigned-text s)
  (when (jolt-nil? s) (throw-jvm 'NumberFormatException "Cannot parse null string"))
  (string-param s))
;; a String parameter of an overload the compiler resolves: the checkcast's
;; failure, in its words
(define (string-param x) (if (string? x) x (jolt-checkcast-fail x "java.lang.String")))
(define (parse-unsigned-int s radix)
  (let* ((str (unsigned-text s)) (len (string-length str)))
    (cond ((fx=? len 0) (throw-jvm 'NumberFormatException (java-int-input-msg str radix)))
          ((char=? (string-ref str 0) #\-) (unsigned-minus-throw str))
          ((or (fx<=? len 5) (and (eqv? radix 10) (fx<=? len 9))) (parse-int-or-throw str radix "int"))
          (else (let ((ell (parse-int-or-throw str radix "long")))
                  (if (<= 0 ell #xFFFFFFFF) (bits-s ell 32) (unsigned-range-throw str "int")))))))
;; the JDK's last-digit step for a string too long for parseLong: parse all but
;; the last digit, then add it in, past 2^64 - 1 an overflow
(define (parse-unsigned-long-tail str b e radix shown)
  (let* ((first (parse-int-range str b (fx- e 1) radix "long"))
         (second (char-digit-value (char->integer (string-ref str (fx- e 1))) radix)))
    (when (< second 0) (throw-jvm 'NumberFormatException (string-append "Bad digit at end of " shown)))
    (let ((r (+ (* first radix) second)))
      (if (> r #xFFFFFFFFFFFFFFFF) (unsigned-range-throw shown "long") (bits-s r 64)))))
(define (parse-unsigned-long s radix)
  (let* ((str (unsigned-text s)) (len (string-length str)))
    (cond ((fx=? len 0) (throw-jvm 'NumberFormatException (java-int-input-msg str radix)))
          ((char=? (string-ref str 0) #\-) (unsigned-minus-throw str))
          ((or (fx<=? len 12) (and (eqv? radix 10) (fx<=? len 18))) (parse-int-or-throw str radix "long"))
          (else (parse-unsigned-long-tail str 0 len radix str)))))
;; the (CharSequence, begin, end, radix) overloads: the range is checked against
;; the text first, as parseInt's is (parse-int-range)
(define (parse-unsigned-range s b e radix type)
  (unless (jolt-nil? s) (char-seq-cast s ""))
  (let ((b (unbox-int-fast b)) (e (unbox-int-fast e)) (radix (unbox-int-fast radix)))
    (when (jolt-nil? s) (throw-jvm 'NullPointerException jolt-nil))
    (let* ((str (char-seq-cast s "")) (len (fx- e b)))
      (jvm-range-check 'IndexOutOfBoundsException (string-length str) b e)
      (cond ((fx=? len 0)
             (throw-jvm 'NumberFormatException
                        (if (string=? type "int") "" (java-int-input-msg "" radix))))
            ((char=? (string-ref str b) #\-)
             (unsigned-minus-throw (if (string=? type "int") str (substring str b e))))
            ((string=? type "int")
             (if (or (fx<=? len 5) (and (fx=? radix 10) (fx<=? len 9)))
                 (parse-int-range str b e radix "int")
                 (let ((ell (parse-int-range str b e radix "long")))
                   (if (<= 0 ell #xFFFFFFFF) (bits-s ell 32) (unsigned-range-throw str "int")))))
            ((or (fx<=? len 12) (and (fx=? radix 10) (fx<=? len 18)))
             (parse-int-range str b e radix "long"))
            (else (parse-unsigned-long-tail str b e radix (substring str b e)))))))
;; Integer.getInteger, Long.getLong and Boolean.getBoolean: a system property
;; read through decode (parseBoolean), where a missing, empty or nil key, and a
;; value that does not decode, answer the default.
(define (sys-prop-value k)
  (cond ((jolt-nil? k) #f)
        ((string=? (string-param k) "") #f)
        (else (let ((v (sys-get-property k))) (and (string? v) v)))))
(define (sys-prop-decode k type dflt)
  (let ((v (sys-prop-value k)))
    (if v (guard (e (#t dflt)) (decode-or-throw v type)) dflt)))
;; getInteger(String, int) and (String, Integer) at two arguments: a nil default
;; is the Integer one's, a Long the int one's (its intValue)
(define (sys-prop-default d type name)
  (cond ((jolt-nil? d) d)
        ((string=? type "int") (or (reflect-int d) (jolt-reflect-no-method name 2)))
        ((and (number? d) (exact? d) (integer? d) (<= -9223372036854775808 d 9223372036854775807)) d)
        (else (jolt-reflect-no-method name 2))))
(register-class-statics! "Integer"
  (list (cons "parseUnsignedInt"
              (case-lambda
                ((s) (parse-unsigned-int s 10))
                ((s r) (let ((r (begin (unless (jolt-nil? s) (string-param s)) (unbox-int-fast r))))
                         (parse-unsigned-int s r)))
                ((s b e r) (parse-unsigned-range s b e r "int"))))
        (cons "getInteger"
              (case-lambda
                ((k) (sys-prop-decode k "int" jolt-nil))
                ((k d) (let ((d (sys-prop-default d "int" "getInteger")))
                         (unless (or (jolt-nil? k) (string? k)) (jolt-reflect-no-method "getInteger" 2))
                         (sys-prop-decode k "int" d)))))))
(register-class-statics! "Long"
  (list (cons "parseUnsignedLong"
              (case-lambda
                ((s) (parse-unsigned-long s 10))
                ((s r) (let ((r (begin (unless (jolt-nil? s) (string-param s)) (unbox-int-fast r))))
                         (parse-unsigned-long s r)))
                ((s b e r) (parse-unsigned-range s b e r "long"))))
        (cons "getLong"
              (case-lambda
                ((k) (sys-prop-decode k "long" jolt-nil))
                ((k d) (let ((d (sys-prop-default d "long" "getLong")))
                         (unless (or (jolt-nil? k) (string? k)) (jolt-reflect-no-method "getLong" 2))
                         (sys-prop-decode k "long" d)))))))
(register-class-statics! "Boolean"
  (list (cons "getBoolean"
              (lambda (k) (let ((v (sys-prop-value k))) (and v (jvm-string-ci=? v "true") #t))))))

(register-class-ctor! "Float" (lambda (x) (jolt-parse-float x)))
(register-class-statics! "Double"
  (list (cons "TYPE" "double")
        (cons "parseDouble" (lambda (x) (jvm-new-double (parse-double-or-throw x))))
        (cons "valueOf" (lambda (x) (jvm-new-double (->double x))))
        (cons "valueOf(reflect)" jolt-reflect-double-value-of)
        ;; a Float argument widens, as the double parameter takes it:
        ;; (Double/toString (float 0.1)) is "0.10000000149011612"
        (cons "toString" (lambda (x) (jolt-str-piece (jolt-unbox-double x))))
        ;; isNaN(double) and its kin have one overload, which the JVM compiler
        ;; resolves whatever the argument: a Float widens, a long converts, nil
        ;; fails unboxing and a String is no Number
        (cons "isNaN" (lambda (x) (nan? (jolt-unbox-double x))))
        (cons "isInfinite" (lambda (x) (infinite? (jolt-unbox-double x))))
        (cons "isFinite" (lambda (x) (let ((d (jolt-unbox-double x))) (not (or (nan? d) (infinite? d))))))
        (cons "MAX_VALUE" 1.7976931348623157e308) (cons "MIN_VALUE" 4.9e-324)
        (cons "POSITIVE_INFINITY" +inf.0) (cons "NEGATIVE_INFINITY" -inf.0) (cons "NaN" +nan.0)))
;; Float's values, parsing and printing live with the float codecs in math.ss.
(register-class-statics! "Float" (list (cons "TYPE" "float")))

;; Character: the JVM's classification is the Unicode general category, and Chez's
;; char-general-category IS that property (the same table the JVM reads), so
;; getType is a rename of its symbol to the JVM's constant, and the predicates are
;; the JVM's own category rules: isLetter is L*, isDigit is Nd (a vulgar fraction
;; is numeric but not a digit), isUpperCase/isLowerCase are the Uppercase/Lowercase
;; properties (Lu/Ll plus Other_Uppercase/Other_Lowercase, which is exactly what
;; char-upper-case?/char-lower-case? answer: a Roman numeral is upper case, the
;; feminine ordinal is lower case, a titlecase digraph is neither). They used to be
;; ASCII ranges, so \é was not a letter and \É was not upper case.
;;
;; Every one takes a char or an int codepoint. An int that is not a Unicode scalar
;; value (negative, a surrogate, above U+10FFFF) is no char on this host, and the
;; JVM classifies it as nothing: every predicate is false and getType is
;; UNASSIGNED, except that a surrogate is SURROGATE. A signed high byte reaches
;; these — cognitect aws-api's request signer classifies each UTF-8 byte of a URI
;; through isLetterOrDigit — and is negative, so it must not reach integer->char.
(define (scalar-char x)            ; the char for x, or #f when x is not a scalar value
  (cond
    ((char? x) x)
    ((jsurr? x) #f)                 ; a surrogate code unit (values.ss) is no scalar
    (else
      (let ((cp (jnum->exact x)))
        (and (fixnum? cp) (fx>=? cp 0) (fx<=? cp #x10FFFF)
             (not (and (fx>=? cp #xD800) (fx<=? cp #xDFFF)))
             (integer->char cp))))))
(define (char-category-in? x cats)
  (let ((c (scalar-char x)))
    (and c (memq (char-jdk-category c) cats) #t)))
;; the identifier rules the JVM's javadoc states: a start is a letter, a letter
;; number, a currency symbol or a connector; a part adds digits, the two
;; combining marks and the ignorable controls and formats. isJavaLetter and
;; isJavaLetterOrDigit are the same questions under their old names.
(define (char-java-ident-start? c) (char-category-in? c '(Lu Ll Lt Lm Lo Nl Sc Pc)))
(define (char-java-ident-part? c)
  (or (char-category-in? c '(Lu Ll Lt Lm Lo Nl Sc Pc Nd Mn Mc Cf))
      (let ((cp (char->cp c)))
        (or (and (>= cp 0) (<= cp 8)) (and (>= cp #xE) (<= cp #x1B))
            (and (>= cp #x7F) (<= cp #x9F))))))
;; general-category symbol -> java.lang.Character.getType constant. 17 is unused
;; on the JVM as well; Cs is listed for the record, though no char here carries it.
(define char-category-types
  '((Cn . 0) (Lu . 1) (Ll . 2) (Lt . 3) (Lm . 4) (Lo . 5) (Mn . 6) (Me . 7) (Mc . 8)
    (Nd . 9) (Nl . 10) (No . 11) (Zs . 12) (Zl . 13) (Zp . 14) (Cc . 15) (Cf . 16)
    (Co . 18) (Cs . 19) (Pd . 20) (Ps . 21) (Pe . 22) (Pc . 23) (Po . 24)
    (Sm . 25) (Sc . 26) (Sk . 27) (So . 28) (Pi . 29) (Pf . 30)))
(define (char-type x)
  (let ((c (scalar-char x)))
    (if c
        (cdr (assq (char-jdk-category c) char-category-types))
        (let ((cp (char->cp x)))   ; a surrogate unit or a non-scalar int
          (if (and (fixnum? cp) (fx>=? cp #xD800) (fx<=? cp #xDFFF)) 19 0)))))
(register-class-statics! "java.lang.Character"
  (list (cons "TYPE" "char")
        (cons "getType" (lambda (c) (->num (char-type c))))
        (cons "isUpperCase" (lambda (c) (let ((ch (scalar-char c))) (and ch (char-jdk-upper-case? ch)))))
        (cons "isLowerCase" (lambda (c) (let ((ch (scalar-char c))) (and ch (char-jdk-lower-case? ch)))))
        (cons "isDigit" (lambda (c) (char-category-in? c '(Nd))))
        (cons "isLetter" (lambda (c) (char-category-in? c '(Lu Ll Lt Lm Lo))))
        (cons "isLetterOrDigit" (lambda (c) (char-category-in? c '(Lu Ll Lt Lm Lo Nd))))
        ;; The getType constants, in JVM order (17 is skipped there too).
        (cons "UNASSIGNED" (->num 0)) (cons "UPPERCASE_LETTER" (->num 1))
        (cons "LOWERCASE_LETTER" (->num 2)) (cons "TITLECASE_LETTER" (->num 3))
        (cons "MODIFIER_LETTER" (->num 4)) (cons "OTHER_LETTER" (->num 5))
        (cons "NON_SPACING_MARK" (->num 6)) (cons "ENCLOSING_MARK" (->num 7))
        (cons "COMBINING_SPACING_MARK" (->num 8)) (cons "DECIMAL_DIGIT_NUMBER" (->num 9))
        (cons "LETTER_NUMBER" (->num 10)) (cons "OTHER_NUMBER" (->num 11))
        (cons "SPACE_SEPARATOR" (->num 12)) (cons "LINE_SEPARATOR" (->num 13))
        (cons "PARAGRAPH_SEPARATOR" (->num 14)) (cons "CONTROL" (->num 15))
        (cons "FORMAT" (->num 16)) (cons "PRIVATE_USE" (->num 18))
        (cons "SURROGATE" (->num 19)) (cons "DASH_PUNCTUATION" (->num 20))
        (cons "START_PUNCTUATION" (->num 21)) (cons "END_PUNCTUATION" (->num 22))
        (cons "CONNECTOR_PUNCTUATION" (->num 23)) (cons "OTHER_PUNCTUATION" (->num 24))
        (cons "MATH_SYMBOL" (->num 25)) (cons "CURRENCY_SYMBOL" (->num 26))
        (cons "MODIFIER_SYMBOL" (->num 27)) (cons "OTHER_SYMBOL" (->num 28))
        (cons "INITIAL_QUOTE_PUNCTUATION" (->num 29)) (cons "FINAL_QUOTE_PUNCTUATION" (->num 30))
        ;; JVM Character.isWhitespace: java-whitespace? (natives-str.ss), shared with
        ;; clojure.string's trim and blank?.
        ;; A surrogate (a unit, or its int) is no whitespace and no Chez char.
        (cons "isWhitespace" (lambda (c) (if (char? c)
                                             (java-whitespace? c)
                                             (let ((ch (scalar-char c)))
                                               (and ch (java-whitespace? ch))))))
        ;; Codepoint bounds, as plain integers. The UTF-16 surrogate API is in
        ;; the codepoint-conversion block above.
        (cons "MIN_VALUE" (integer->char 0))
        (cons "MAX_VALUE" (integer->char #xFFFF))
        (cons "MIN_CODE_POINT" (->num 0))
        (cons "MAX_CODE_POINT" (->num #x10FFFF))
        (cons "MIN_SUPPLEMENTARY_CODE_POINT" (->num #x10000))
        (cons "charCount" (lambda (cp) (->num (if (>= (unbox-int-fast cp) #x10000) 2 1))))
        ;; codePointAt(seq, index) — the code point at UTF-16 index `index`, which
        ;; is what String.codePointAt answers (natives-str.ss jolt-str-code-point-at):
        ;; a high unit followed by a low one is the pair's code point. The char[]
        ;; overload reads the array's units the same way. yaml-parser (yamlstar)
        ;; classifies each input character through this.
        (cons "codePointAt"
              (lambda (s i)
                (when (jolt-nil? s)
                  (throw-jvm 'NullPointerException
                             "Cannot invoke \"java.lang.CharSequence.charAt(int)\" because \"seq\" is null"))
                (let ((idx (jnum->exact i)))
                  (if (jolt-array? s)
                      (let ((c (ja-ref s idx)))
                        (->num
                         (if (and (jsurr-high? c) (< (+ idx 1) (ja-len s)) (jsurr-low? (ja-ref s (+ idx 1))))
                             (char->integer (surrogates->char (jsurr-unit c) (jsurr-unit (ja-ref s (+ idx 1)))))
                             (char->cp c))))
                      (jolt-str-code-point-at (jolt-str-piece s) idx)))))
        ;; codePointOf, getName and the Unicode properties Chez has no data for
        ;; (directionality, mirroring, emoji, the Unicode identifier rules) are
        ;; char-props.ss and char-names.ss, which load on first reference.
        ;; getNumericValue is above, over a table generated from the JDK.
        ;;
        ;; The case maps are the simple (one-to-one) Unicode mappings, which is
        ;; what char-upcase and its kin answer and what the JVM's char overloads
        ;; are defined by: \ß upper-cases to itself, not to "SS". The int
        ;; overload answers an int, and a value that is no scalar is unchanged.
        (cons "toUpperCase" (lambda (c) (char-case-map c char-upcase)))
        (cons "toLowerCase" (lambda (c) (char-case-map c char-downcase)))
        (cons "toTitleCase" (lambda (c) (char-case-map c char-titlecase)))
        (cons "isTitleCase" (lambda (c) (char-category-in? c '(Lt))))
        ;; a surrogate is defined: its category is Cs (SURROGATE), not Cn
        (cons "isDefined" (lambda (c) (not (fx=? (char-type c) 0))))
        (cons "isAlphabetic" (lambda (c) (let ((ch (scalar-char (unbox-int-fast c)))) (and ch (char-jdk-alphabetic? ch)))))
        (cons "isSpaceChar" (lambda (c) (char-category-in? c '(Zs Zl Zp))))
        (cons "isISOControl" (lambda (c) (let ((cp (char->cp c)))
                                           (or (and (>= cp 0) (<= cp #x1F)) (and (>= cp #x7F) (<= cp #x9F))))))
        (cons "isJavaIdentifierStart" (lambda (c) (char-java-ident-start? c)))
        (cons "isJavaIdentifierPart" (lambda (c) (char-java-ident-part? c)))
        (cons "isSurrogate" (lambda (c) (jsurr? (jolt-need-char c))))
        (cons "compare" (lambda (a b) (->num (- (char-or-unit->integer (jolt-need-char a))
                                                (char-or-unit->integer (jolt-need-char b))))))
        (cons "hashCode" (lambda (c) (->num (char-or-unit->integer (jolt-need-char c)))))
        (cons "toString"
              (lambda (c)
                (cond
                  ((char? c) (string c))
                  ((jsurr? c) jolt-replacement-string)   ; a lone unit as finished text
                  (else
                    (let ((ch (scalar-char c)))
                      (if ch
                          (string ch)
                          (throw-jvm 'IllegalArgumentException
                            (string-append "Not a valid Unicode code point: 0x"
                                           (string-upcase (number->string (int->u32 (jnum->exact c)) 16))))))))))
        ))

;; ---- Character's code point walks, and its one-overload char statics ---------
;; A char[] holds UTF-16 units, so these walk one as the JDK does, pairing a high
;; unit with the low one after it. A CharSequence is text, which jolt indexes by
;; code point (known-divergences.edn, the string model): an index counts code
;; points and each one is whole, as String's own codePointBefore,
;; codePointCount and offsetByCodePoints answer (natives-str.ss).
;;
;; The Reflector's int parameter, for a member with several overloads at the
;; count (only an untyped call reaches the shim unconverted): an Integer, Long,
;; Short or Byte, its intValue (a long wraps); #f for anything else, which fits
;; no overload.
(define (reflect-int x)
  (cond ((and (fixnum? x) (fx>=? x -2147483648) (fx<=? x 2147483647)) x)
        ((and (number? x) (exact? x) (integer? x)
              (<= -9223372036854775808 x 9223372036854775807))
         (jvm-wrap x 32))
        (else #f)))
(define (unit-high? u) (and (fx>=? u #xD800) (fx<=? u #xDBFF)))
(define (unit-low? u) (and (fx>=? u #xDC00) (fx<=? u #xDFFF)))
(define (units->cp h l) (fx+ (fx* (fx- h #xD800) #x400) (fx+ (fx- l #xDC00) #x10000)))
;; element I of char[] A as its unit, the JDK's fault past either end
(define (char-array-unit a i)
  (let ((n (ja-len a)))
    (unless (and (fx>=? i 0) (fx<? i n))
      (throw-jvm 'ArrayIndexOutOfBoundsException
                 (string-append "Index " (number->string i) " out of bounds for length "
                                (number->string n))))
    (char-or-unit->integer (ja-ref a i))))
;; A char[] parameter of an overload the compiler resolves: the checkcast first
;; (a nil passes it), and a nil fails where the JDK first reads the array.
(define (char-array-cast a)
  (unless (or (jolt-nil? a) (char-array-arg? a)) (jolt-checkcast-fail a "[C"))
  a)
(define (char-array-length a)
  (when (jolt-nil? a)
    (throw-jvm 'NullPointerException "Cannot read the array length because \"a\" is null"))
  (ja-len a))
;; A CharSequence argument as its text; NPE, the JDK's message for the first
;; read of a nil; #f for a value that is no CharSequence.
(define (char-seq-text x npe)
  (cond ((string? x) x)
        ((jolt-nil? x) (throw-jvm 'NullPointerException npe))
        ((jch-isa? (jolt-cast-class-name x) "java.lang.CharSequence") (jolt-str-piece x))
        (else #f)))
;; ...and of an overload the compiler resolves, where anything else fails the cast
(define (char-seq-cast x npe)
  (or (char-seq-text x npe) (jolt-checkcast-fail x "java.lang.CharSequence")))
(define (code-point-before-units a index start)
  (let* ((i (fx- index 1)) (c2 (char-array-unit a i)))
    (if (and (unit-low? c2) (fx>? i start))
        (let ((c1 (char-array-unit a (fx- i 1))))
          (if (unit-high? c1) (units->cp c1 c2) c2))
        c2)))
(define (code-point-count-units a off end)
  (let loop ((i off) (n (fx- end off)))
    (if (fx>=? i end)
        n
        (if (and (unit-high? (char-array-unit a i)) (fx<? (fx+ i 1) end)
                 (unit-low? (char-array-unit a (fx+ i 1))))
            (loop (fx+ i 2) (fx- n 1))
            (loop (fx+ i 1) n)))))
(define (offset-by-code-points-units a start count index offset)
  (if (fx>=? offset 0)
      (let ((limit (fx+ start count)))
        (let loop ((x index) (i 0))
          (if (and (fx<? x limit) (fx<? i offset))
              (let ((x2 (fx+ x 1)))
                (loop (if (and (unit-high? (char-array-unit a x)) (fx<? x2 limit)
                               (unit-low? (char-array-unit a x2)))
                          (fx+ x2 1)
                          x2)
                      (fx+ i 1)))
              (if (fx<? i offset) (throw-jvm 'IndexOutOfBoundsException jolt-nil) x))))
      (let loop ((x index) (i offset))
        (if (and (fx>? x start) (fx<? i 0))
            (let ((x2 (fx- x 1)))
              (loop (if (and (unit-low? (char-array-unit a x2)) (fx>? x2 start)
                             (unit-high? (char-array-unit a (fx- x2 1))))
                        (fx- x2 1)
                        x2)
                    (fx+ i 1)))
            (if (fx<? i 0) (throw-jvm 'IndexOutOfBoundsException jolt-nil) x)))))
(define char-seq-length-npe
  "Cannot invoke \"java.lang.CharSequence.length()\" because \"seq\" is null")
(register-class-statics! "java.lang.Character"
  (list
   ;; codePointBefore(char[], int) and (CharSequence, int): a nil sequence is the
   ;; CharSequence one's, as the Reflector picks it
   (cons "codePointBefore"
         (case-lambda
           ((seq index)
            (let ((i (reflect-int index)))
              (cond ((not i) (jolt-reflect-no-method "codePointBefore" 2))
                    ((char-array-arg? seq) (code-point-before-units seq i 0))
                    ((char-seq-text seq "Cannot invoke \"java.lang.CharSequence.charAt(int)\" because \"seq\" is null")
                     => (lambda (s)
                          (let ((j (fx- i 1)) (n (string-length s)))
                            (unless (and (fx>=? j 0) (fx<? j n)) (char-index-oob j n))
                            (char->integer (string-ref s j)))))
                    (else (jolt-reflect-no-method "codePointBefore" 2)))))
           ;; codePointBefore(char[], int, int), the only overload at three
           ((a index start)
            (let* ((a (char-array-cast a)) (index (unbox-int-fast index)) (start (unbox-int-fast start))
                   (n (char-array-length a)))
              (when (or (fx<=? index start) (fx<? start 0) (fx>=? start n))
                (throw-jvm 'IndexOutOfBoundsException jolt-nil))
              (code-point-before-units a index start)))))
   ;; codePointCount(char[], offset, count) and (CharSequence, begin, end)
   (cons "codePointCount"
         (lambda (seq b e)
           (let ((b (reflect-int b)) (e (reflect-int e)))
             (cond ((not (and b e)) (jolt-reflect-no-method "codePointCount" 3))
                   ((char-array-arg? seq)
                    (let ((n (ja-len seq)))
                      (when (or (fx<? b 0) (fx<? e 0) (fx>? e (fx- n b)))
                        (throw-jvm 'IndexOutOfBoundsException
                                   (string-append "Range [" (number->string b) ", " (number->string b)
                                                  " + " (number->string e) ") out of bounds for length "
                                                  (number->string n))))
                      (code-point-count-units seq b (fx+ b e))))
                   ((char-seq-text seq char-seq-length-npe)
                    => (lambda (s)
                         (jvm-range-check 'IndexOutOfBoundsException (string-length s) b e)
                         (fx- e b)))
                   (else (jolt-reflect-no-method "codePointCount" 3))))))
   ;; offsetByCodePoints(CharSequence, index, offset) and (char[], start, count,
   ;; index, offset): one overload at each count, so the compiler resolves it
   (cons "offsetByCodePoints"
         (case-lambda
           ((seq index offset)
            ;; the cast, the ints, then the first read of the sequence
            (unless (jolt-nil? seq) (char-seq-cast seq char-seq-length-npe))
            (let* ((i (unbox-int-fast index)) (d (unbox-int-fast offset))
                   (n (string-length (char-seq-text seq char-seq-length-npe))) (r (+ i d)))
              (when (or (< i 0) (> i n) (< r 0) (> r n)) (throw-jvm 'IndexOutOfBoundsException jolt-nil))
              r))
           ((a start count index offset)
            (let* ((a (char-array-cast a)) (start (unbox-int-fast start)) (count (unbox-int-fast count))
                   (index (unbox-int-fast index)) (offset (unbox-int-fast offset))
                   (n (char-array-length a)))
              (when (or (fx>? count (fx- n start)) (fx<? start 0) (fx<? count 0)
                        (fx<? index start) (fx>? index (fx+ start count)))
                (throw-jvm 'IndexOutOfBoundsException jolt-nil))
              (offset-by-code-points-units a start count index offset)))))
   ;; each takes only a char, so a nil fails unboxing and an int is no char
   (cons "isJavaLetter" (lambda (c) (char-java-ident-start? (unbox-char-fast c))))
   (cons "isJavaLetterOrDigit" (lambda (c) (char-java-ident-part? (unbox-char-fast c))))
   ;; ISO-LATIN-1 white space: space, tab, newline, form feed, return
   (cons "isSpace" (lambda (c) (and (memv (char-or-unit->integer (unbox-char-fast c)) '(9 10 12 13 32)) #t)))
   ;; the swapped unit can be a surrogate, which is a unit value here (values.ss)
   (cons "reverseBytes"
         (lambda (c)
           (let ((u (fxand (char-or-unit->integer (unbox-char-fast c)) #xFFFF)))
             (unit->jolt-char (fxior (fxsll (fxand u #xFF) 8) (fxsrl u 8))))))))

;; A char argument of an overload that takes only a char.
(define (jolt-need-char x) (if (or (char? x) (jsurr? x)) x (jolt-cast-throw x "java.lang.Character")))
;; A Character case map over a char or an int codepoint (see toUpperCase above).
(define (char-case-map x f)
  (cond
    ((char? x) (f x))
    ((jsurr? x) x)                     ; a surrogate unit maps to itself
    (else
     (let ((ch (scalar-char x)))
       (->num (if ch (char->integer (f ch)) (jnum->exact x)))))))

;; String/valueOf(Object): "null" for nil, else jolt's str semantics.
;; String/format(fmt args…) / (locale fmt args…) -> the clojure.core format engine.
;; A locale's decimal and grouping separators. Core carries ROOT ("." and ",") and
;; jolt-lang/time registers the rest — the same split as ::date-names, and
;; :fallback :default for the same reason: the JVM falls back to ROOT for an
;; unknown locale rather than failing, so :default reproduces that mechanism and a
;; locale supplied for a pattern with no numeric directive still gets an answer.
(let ((kw (lambda (n) (keyword #f n))))
  (jolt-register-extension-point! (kw "number-symbols")
    (jolt-hash-map
      (kw "key") (kw "string")
      (kw "root") ""
      (kw "fields") (jolt-hash-map (kw "decimal-sep") (kw "string")
                                   (kw "grouping-sep") (kw "string"))
      (kw "default") (jolt-hash-map (kw "decimal-sep") "." (kw "grouping-sep") ",")
      (kw "fallback") (kw "default")
      (kw "parent") "-"
      (kw "hint") "The jolt-lang/time library carries per-locale number symbols.")))
;; The key a Locale's locale data is registered under: its BCP-47-style id
;; (language-Script-COUNTRY-variant, "en-US", "zh-Hant-TW"), from the Locale's
;; rendering, which prints the JDK's toString (en_US, zh_TW_#Hant, sr__#Latn).
;; Core has no Locale class, so it reads the rendering (RFC 0008); the points
;; narrow a missed key to its language.
(define (jolt-locale-key l)
  (let* ((s (jolt-str-piece l))
         (h (let loop ((i 0)) (cond ((fx>=? (fx+ i 1) (string-length s)) #f)
                                    ((and (char=? (string-ref s i) #\_) (char=? (string-ref s (fx+ i 1)) #\#)) i)
                                    (else (loop (fx+ i 1))))))
         (base (if h (substring s 0 h) s))
         (script (if h (substring s (fx+ h 2) (string-length s)) ""))
         (parts (let split ((cs (string->list base)) (cur '()) (acc '()))
                  (cond ((null? cs) (reverse (cons (list->string (reverse cur)) acc)))
                        ((char=? (car cs) #\_) (split (cdr cs) '() (cons (list->string (reverse cur)) acc)))
                        (else (split (cdr cs) (cons (car cs) cur) acc)))))
         (keyed (append (list (car parts) script) (cdr parts))))
    (let join ((xs (filter (lambda (x) (fx>? (string-length x) 0)) keyed)) (acc ""))
      (cond ((null? xs) acc)
            ((string=? acc "") (join (cdr xs) (car xs)))
            (else (join (cdr xs) (string-append acc "-" (car xs))))))))
(define (number-symbol id name dflt)
  (let* ((data (jolt-extension-value (keyword #f "number-symbols") id))
         (v (jolt-get-dispatch data (keyword #f name) jolt-nil)))
    (if (jolt-nil? v) dflt v)))

;; String.CASE_INSENSITIVE_ORDER uses the same character-wise comparison as
;; String.compareToIgnoreCase. class-hierarchy.ss maps its private nested tag.
(register-host-methods! "string-ci-comparator"
  (list (cons "compare" (lambda (self a b) (jvm-string-ci-compare a b)))))
(define string-ci-comparator (make-jhost "string-ci-comparator" #f))
;; String.valueOf(char[]) is the chars as a string, and valueOf(Object) the value's
;; own toString. By name the value picks the one of the two; a call the compiler
;; resolved takes that one's row (records-interop.ss, the JDK signatures). The
;; three-arg overload is valueOf(char[], offset, count) and nothing else. A
;; case-lambda states the two arities, which is what lets the invocation layer
;; reject any other (host-static.ss host-arity-ok?). copyValueOf is valueOf over
;; the char[] overloads alone.
;; char-array-arg? / char-array-chunk are host-static-classes.ss, loaded after this
;; file and resolved at call time.
(define string-value-of
  (case-lambda
    ((x) (if (char-array-arg? x) (char-array->string x) (java-string-of x)))
    ((x offset count)
     (string-chars-null-check x)
     (unless (char-array-arg? x)
       (throw-jvm (quote ClassCastException)
                  (string-append "class " (jolt-class-label x) " cannot be cast to class [C")))
     (char-array-chunk x (jnum->exact offset) (jnum->exact count)
                       (quote StringIndexOutOfBoundsException)))))
(define (string-chars-null-check x)
  (when (jolt-nil? x)
    (throw-jvm (quote NullPointerException) "Cannot read the array length because \"value\" is null")))
;; String.valueOf(char[]), the overload a nil the compiler types as nil picks
;; (records-interop.ss, the JDK signatures): the JDK reads the array's length.
;; copyValueOf has only char[] overloads, so a nil fails there however it came.
(define (string-value-of-chars x) (string-chars-null-check x) (string-value-of x))
(define string-copy-value-of
  (case-lambda
    ((x) (string-value-of-chars x))
    ((x offset count) (string-value-of x offset count))))
;; String.join takes CharSequences, so a number, keyword or character among the
;; elements is the JDK's ClassCastException. nil is "null".
(define (string-join-element x)
  (cond ((string? x) x)
        ((or (jolt-nil? x) (rd-instance-of? "java.lang.CharSequence" x)) (java-string-of x))
        (else (throw-jvm 'ClassCastException
                         (string-append "class " (jolt-class-name x)
                                        " cannot be cast to class java.lang.CharSequence")))))
(let ((statics (list (cons "compare" (lambda (a b) (jolt-str-compare (rx-charseq->string a) (rx-charseq->string b)))))))
  (register-class-statics! "CharSequence" statics)
  (register-class-statics! "java.lang.CharSequence" statics))
(register-class-statics! "String"
  (list (cons "CASE_INSENSITIVE_ORDER" string-ci-comparator)
        (cons "valueOf" string-value-of)
        (cons "valueOf(Object)" java-string-of)
        (cons "valueOf([C)" string-value-of-chars)
        (cons "copyValueOf" string-copy-value-of)
        ;; String.join(delim, elems) — elems as a collection or spread as varargs,
        ;; the two shapes the JVM overloads on.
        (cons "join" (lambda (delim . parts)
                       (when (or (jolt-nil? delim) (and (fx=? (length parts) 1) (jolt-nil? (car parts))))
                         (throw-jvm (quote NullPointerException) jolt-nil))
                       (let ((items (if (and (fx=? (length parts) 1)
                                             (not (string? (car parts))))
                                        (or (iterable->list (car parts)) (seq->list (jolt-seq (car parts))))
                                        parts)))
                         (str-join-strs (map string-join-element items)
                                        (jolt-str-piece delim)))))
        ;; String.format([Locale] fmt, Object...): jvm-format-string below
        ;; a nil first argument is the format, not a Locale, unless a format
        ;; string follows it
        (cons "format" (lambda (a . rest)
                         (when (and (jolt-nil? a) (not (and (pair? rest) (string? (car rest)))))
                           (throw-jvm (quote NullPointerException) "Cannot invoke \"String.length()\" because \"s\" is null"))
                         (jvm-format-string a rest)))))

;; The text of a JVM format(…) call — String.format, and PrintStream's and
;; PrintWriter's printf/format, which all take ([Locale] String Object...). A
;; lone array argument is the varargs array itself, which is what the JVM's
;; varargs compiles to and what Selmer writes, so it is splatted. The leading
;; argument is a Locale when it is not the format string; testing for the core
;; "locale" jhost tag alone missed the Locale jolt-lang/time installs (a tagged
;; table). The locale only picks the decimal separator: the JVM renders %.3f of
;; 123.04455 as "123,045" under de.
(define (jvm-format-string a rest) (jvm-format-pieces a rest #f))
;; The same, handing SINK each piece java.util.Formatter would append separately
;; (natives-format.ss jolt-format*) — PrintWriter/PrintStream .printf.
(define (jvm-format-pieces a rest sink)
  (let* ((locale? (and (pair? rest) (not (string? a))))
         (fmt (if locale? (car rest) a))
         (args (if locale? (cdr rest) rest))
         ;; jolt-array? / ja->list live in natives-array.ss, loaded after this
         ;; file — resolved at call time.
         (args (if (and (pair? args) (null? (cdr args)) (jolt-array? (car args)))
                   (ja->list (car args))
                   args)))
    (if locale?
        (parameterize ((format-decimal-sep (number-symbol (jolt-locale-key a) "decimal-sep" "."))
                       (format-grouping-sep (number-symbol (jolt-locale-key a) "grouping-sep" ",")))
          (jolt-format* sink fmt args))
        (jolt-format* sink fmt args))))

;; ---- java.text.NumberFormat / java.text.DecimalFormat -----------------------
;; state (13 slots; 4-slot states from earlier images default cleanly):
;;   0: grouping?   1: min-frac   2: max-frac   3: currency-map|#f
;;   4: min-int     5: max-int    6: group-size 7: multiplier
;;   8: pos-prefix  9: pos-suffix 10: neg-prefix 11: neg-suffix
;;   12: pattern|#f
(define (nf-make* grouping? minf maxf cur mini maxi gsize mult pp ps np ns pat)
  (make-jhost "numberformat" (vector grouping? minf maxf cur mini maxi gsize mult pp ps np ns pat)))
(define (nf-make grouping? minf maxf)
  (nf-make* grouping? minf maxf #f 1 309 3 1 "" "" "-" "" #f))
(define (nf-make-currency cur minf maxf)
  (nf-make* #t minf maxf cur 1 309 3 1 "" "" "-" "" #f))
(define (nf-slot self i dflt)
  (let ((st (jhost-state self)))
    (if (fx>? (vector-length st) i) (vector-ref st i) dflt)))
(define (nf-slot-set! self i v)
  (let ((st (jhost-state self)))
    (if (fx>? (vector-length st) i)
        (vector-set! st i v)
        (let ((nst (vector (vector-ref st 0) (vector-ref st 1) (vector-ref st 2) (vector-ref st 3)
                           1 309 3 1 "" "" "-" "" #f)))
          (vector-set! nst i v)
          (jhost-state-set! self nst)))))
(define (nf-currency-of self) (vector-ref (jhost-state self) 3))
(define (group-int-str-n s sep gsize)
  (if (or (<= gsize 0) (<= (string-length s) gsize))
      s
      (let* ((neg (and (> (string-length s) 0) (char=? (string-ref s 0) #\-)))
             (digs (if neg (substring s 1 (string-length s)) s))
             (n (string-length digs)) (out '()))
        (let loop ((i 0))
          (when (< i n)
            (when (and (> i 0) (= 0 (modulo (- n i) gsize)))
              (set! out (cons sep out)))
            (set! out (cons (string (string-ref digs i)) out)) (loop (+ i 1))))
        (apply string-append (if neg "-" "") (reverse out)))))
;; Parse a DecimalFormat pattern into (grouping? minf maxf mini maxi gsize mult pp ps np ns)
(define (df-parse-subpattern pat start end)
  (let ((pp '()) (ps '()) (in-num? #f) (in-frac? #f) (saw-num? #f) (saw-int-digit? #f)
        (min-int 0) (min-frac 0) (max-frac 0) (grouping? #f) (gsize 0)
        (mult 1) (i start))
    (define (add-affix! c)
      (if saw-num? (set! ps (cons c ps)) (set! pp (cons c pp))))
    (let loop ()
      (when (< i end)
        (let ((c (string-ref pat i)))
          (cond
            ((char=? c #\')
             (set! i (+ i 1))
             (if (and (< i end) (char=? (string-ref pat i) #\'))
                 (begin (add-affix! #\') (set! i (+ i 1)))
                 (let qloop ()
                   (when (< i end)
                     (let ((ch (string-ref pat i)))
                       (set! i (+ i 1))
                       (unless (char=? ch #\') (add-affix! ch) (qloop))))))
             (loop))
            ((and (not saw-num?) (or (char=? c #\0) (char=? c #\#) (char=? c #\.) (char=? c #\,)))
             (set! in-num? #t) (set! saw-num? #t)
             (loop))
            ((and in-num? (or (char=? c #\0) (char=? c #\#) (char=? c #\.) (char=? c #\,)))
             (set! i (+ i 1))
             (cond
               ((char=? c #\.) (set! in-frac? #t))
               ((char=? c #\,) (set! grouping? #t) (set! gsize 0))
               (in-frac?
                (set! max-frac (+ max-frac 1))
                (when (char=? c #\0) (set! min-frac (+ min-frac 1))))
               (else
                (set! saw-int-digit? #t)
                (when grouping? (set! gsize (+ gsize 1)))
                (when (char=? c #\0) (set! min-int (+ min-int 1)))))
             (loop))
            (else
             (set! in-num? #f)
             (when (char=? c #\%) (set! mult 100))
             (when (char=? c #\x2030) (set! mult 1000))
             (add-affix! c)
             (set! i (+ i 1))
             (loop))))))
    (when (and (= min-int 0) (= min-frac 0) saw-int-digit?)
      (set! min-int 1))
    (vector grouping? min-frac max-frac min-int 309 (if grouping? gsize 3) mult
            (list->string (reverse pp)) (list->string (reverse ps)))))
(define (df-find-unquoted-semi pat)
  (let ((n (string-length pat)))
    (let loop ((i 0) (q? #f))
      (cond ((>= i n) #f)
            ((char=? (string-ref pat i) #\') (loop (+ i 1) (not q?)))
            ((and (not q?) (char=? (string-ref pat i) #\;)) i)
            (else (loop (+ i 1) q?))))))
(define (df-apply-pattern! self pat)
  (when (jolt-nil? pat) (throw-jvm 'NullPointerException jolt-nil))
  (unless (string? pat) (jolt-cast-throw pat "java.lang.String"))
  (let* ((semi (df-find-unquoted-semi pat))
         (pos (df-parse-subpattern pat 0 (or semi (string-length pat))))
         (neg (and semi (df-parse-subpattern pat (+ semi 1) (string-length pat))))
         (pp (vector-ref pos 7)) (ps (vector-ref pos 8))
         (np (if neg (vector-ref neg 7) (string-append "-" pp)))
         (ns (if neg (vector-ref neg 8) ps)))
    (jhost-state-set! self
      (vector (vector-ref pos 0) (vector-ref pos 1) (vector-ref pos 2) #f
              (vector-ref pos 3) (vector-ref pos 4) (vector-ref pos 5) (vector-ref pos 6)
              pp ps np ns pat))
    jolt-nil))
(define (df-to-pattern self)
  (or (nf-slot self 12 #f)
      (let* ((grp? (vector-ref (jhost-state self) 0))
             (minf (vector-ref (jhost-state self) 1))
             (maxf (vector-ref (jhost-state self) 2))
             (mini (nf-slot self 4 1))
             (gsize (nf-slot self 6 3))
             (pp (nf-slot self 8 "")) (ps (nf-slot self 9 ""))
             (np (nf-slot self 10 "-")) (ns (nf-slot self 11 ""))
             (int-p (if (and grp? (> gsize 0))
                        (let ((z (max 1 mini)))
                          (if (>= z gsize)
                              (string-append "#," (make-string z #\0))
                              (string-append "#," (make-string (- gsize z) #\#) (make-string z #\0))))
                        (if (> mini 0) (make-string mini #\0) "#")))
             (frac-p (if (> maxf 0)
                         (string-append "." (make-string minf #\0) (make-string (max 0 (- maxf minf)) #\#))
                         ""))
             (pos-p (string-append pp int-p frac-p ps)))
        (if (and (string=? np (string-append "-" pp)) (string=? ns ps))
            pos-p
            (string-append pos-p ";" np int-p frac-p ns)))))
(define (nf-format self x)
  (let* ((x (cond ((jbigdec? x) (* (jbigdec-unscaled x) (expt 10 (- (jbigdec-scale x)))))
                  ((jolt-number? x) (jolt-num-unbox x))
                  (else (throw-jvm 'IllegalArgumentException "Cannot format given Object as a Number"))))
         (cur (nf-currency-of self))
         (cfield (lambda (name dflt)
                   (if cur (let ((v (jolt-get-dispatch cur (keyword #f name) jolt-nil)))
                             (if (jolt-nil? v) dflt v))
                       dflt)))
         (grouping? (vector-ref (jhost-state self) 0))
         (minf (vector-ref (jhost-state self) 1)) (maxf (vector-ref (jhost-state self) 2))
         (mini (nf-slot self 4 1)) (maxi (nf-slot self 5 309))
         (gsize (nf-slot self 6 3)) (mult (nf-slot self 7 1))
         (pp (nf-slot self 8 "")) (ps (nf-slot self 9 ""))
         (np (nf-slot self 10 "-")) (ns (nf-slot self 11 ""))
         (dec-sep (cfield "decimal-sep" "."))
         (grp-sep (cfield "grouping-sep" ",")))
    (cond
      ((and (flonum? x) (nan? x)) "\xfffd;")
      ((and (flonum? x) (infinite? x))
       (if (if (< mult 0) (> x 0.0) (< x 0.0))
           (string-append np "\x221e;" ns)
           (string-append pp "\x221e;" ps)))
      (else
       (let* ((neg-x (or (< x 0)
                         (and (flonum? x) (fl=? x 0.0) (fl<? (fl/ 1.0 x) 0.0))))
              (neg (cond ((= mult 0) #f)
                         ((< mult 0) (not neg-x))
                         (else neg-x)))
              (ax (* (let ((a (abs x))) (if (exact? a) a (inexact->exact a))) (abs mult)))
              (scale (expt 10 maxf))
              ;; Chez's round on an exact rational is round-half-to-EVEN, matching JDK DecimalFormat.
              (scaled (exact (round (* ax scale))))
              (ipart (quotient scaled scale)) (fpart (remainder scaled scale))
              (istr0 (if (and (= ipart 0) (= mini 0) (> maxf 0)) "" (number->string ipart)))
              (istr1 (if (< (string-length istr0) mini)
                         (string-append (make-string (- mini (string-length istr0)) #\0) istr0)
                         istr0))
              (istr (if (> (string-length istr1) maxi)
                        (substring istr1 (- (string-length istr1) maxi) (string-length istr1))
                        istr1))
              (fstr0 (if (> maxf 0)
                         (let ((s (number->string fpart)))
                           (string-append (make-string (max 0 (- maxf (string-length s))) #\0) s))
                         ""))
              ;; trim trailing zeros down to minf
              (fstr (let loop ((s fstr0))
                      (if (and (> (string-length s) minf)
                               (char=? (string-ref s (- (string-length s) 1)) #\0))
                          (loop (substring s 0 (- (string-length s) 1)))
                          s)))
              (num (cond
                     ((and (= (string-length istr) 0) (= (string-length fstr) 0))
                      (if (> maxf 0) (string-append dec-sep "0") "0"))
                     (else
                      (string-append (if grouping? (group-int-str-n istr grp-sep gsize) istr)
                                     (if (> (string-length fstr) 0) (string-append dec-sep fstr) ""))))))
         (if cur
             (string-append (if neg "-" "")
                            (let ((sym (cfield "symbol" "")) (sep (cfield "symbol-sep" "")))
                              (if (jolt-truthy? (cfield "symbol-first?" #t))
                                  (string-append sym sep num)
                                  (string-append num sep sym))))
             (if neg
                 (string-append np num ns)
                 (string-append pp num ps))))))))
(define (nf-parse-at self s pos)
  (when (jolt-nil? s) (throw-jvm 'NullPointerException jolt-nil))
  (let* ((start (if pos (jnum->exact (record-method-dispatch pos "getIndex" jolt-nil)) 0))
         (n (string-length s))
         (pp (nf-slot self 8 "")) (ps (nf-slot self 9 ""))
         (np (nf-slot self 10 "-")) (ns (nf-slot self 11 ""))
         (mult (nf-slot self 7 1))
         (match-at? (lambda (affix idx)
                      (let ((an (string-length affix)))
                        (and (<= (+ idx an) n) (string=? (substring s idx (+ idx an)) affix)))))
         (fail (lambda (err-idx)
                 (if pos
                     (begin (record-method-dispatch pos "setErrorIndex" (list->cseq (list (->num err-idx)))) jolt-nil)
                     (let ((e (jolt-host-throwable "java.text.ParseException"
                                                   (string-append "Unparseable number: \"" s "\""))))
                       (jolt-ex-info-record-error-offset-set! e err-idx)
                       (jolt-throw e)))))
         (try-branch (lambda (pfx sfx neg?)
                       (if (or (< start 0) (> start n) (not (match-at? pfx start)))
                           (cons 'no-pfx start)
                           (let ((i (+ start (string-length pfx)))
                                 (saw-dot? #f) (saw-digit? #f) (chars '()))
                             (let loop ()
                               (when (< i n)
                                 (let ((c (string-ref s i)))
                                   (cond ((char<=? #\0 c #\9)
                                          (set! saw-digit? #t) (set! chars (cons c chars)) (set! i (+ i 1)) (loop))
                                         ((char=? c #\,) (set! i (+ i 1)) (loop))
                                         ((and (char=? c #\.) (not saw-dot?))
                                          (set! saw-dot? #t) (set! chars (cons c chars)) (set! i (+ i 1)) (loop))
                                         (else (void))))))
                             (cond ((not saw-digit?) (cons 'no-num i))
                                   ((not (match-at? sfx i)) (cons 'no-sfx i))
                                   (else (list 'ok (+ i (string-length sfx)) neg? (list->string (reverse chars)))))))))
         (r-pos (try-branch pp ps #f))
         (r-neg (try-branch np ns #t))
         (chosen (cond ((and (eq? (car r-pos) 'ok) (eq? (car r-neg) 'ok))
                        (if (> (cadr r-neg) (cadr r-pos)) r-neg r-pos))
                       ((eq? (car r-pos) 'ok) r-pos)
                       ((eq? (car r-neg) 'ok) r-neg)
                       (else #f))))
    (if (not chosen)
        (let ((err-idx (cond ((eq? (car r-neg) 'no-sfx) (cdr r-neg))
                             ((eq? (car r-pos) 'no-sfx) (cdr r-pos))
                             (else start))))
          (fail err-idx))
        (let* ((end (cadr chosen))
               (neg? (caddr chosen))
               (num-str (cadddr chosen))
               ;; Parse as exact rational so 123.0 -> Long 123 and overflow -> Double, matching JDK.
               (raw (let ((dot (let loop ((k 0))
                                 (cond ((>= k (string-length num-str)) #f)
                                       ((char=? (string-ref num-str k) #\.) k)
                                       (else (loop (+ k 1)))))))
                      (if dot
                          (let ((ip (if (> dot 0) (string->number (substring num-str 0 dot)) 0))
                                (fp (substring num-str (+ dot 1) (string-length num-str))))
                            (if (= (string-length fp) 0)
                                ip
                                (+ ip (/ (string->number fp) (expt 10 (string-length fp))))))
                          (string->number num-str))))
               (v (if neg? (- raw) raw))
               (val (cond ((= mult 1) v)
                          ((= mult 0) (cond ((> v 0) +inf.0) ((< v 0) -inf.0) (else +nan.0)))
                          (else (/ v mult))))
               (res (cond
                      ((and neg? (zero? val) (exact? val)) -0.0)
                      ((and (exact? val) (integer? val)
                            (<= -9223372036854775808 val 9223372036854775807))
                       (->num val))
                      (else (exact->inexact val)))))
          (when pos (record-method-dispatch pos "setIndex" (list->cseq (list (->num end)))))
          res))))
(define (df-ctor . args)
  (let ((df (nf-make #t 0 3)))
    (when (pair? args) (df-apply-pattern! df (car args)))
    df))
(register-class-ctor! "DecimalFormat" df-ctor)
(register-class-ctor! "java.text.DecimalFormat" df-ctor)
(register-host-methods! "numberformat"
  (list (cons "format" (lambda (self n) (nf-format self n)))
        (cons "parse" (case-lambda
                        ((self s) (nf-parse-at self s #f))
                        ((self s pos) (nf-parse-at self s pos))))
        (cons "applyPattern" df-apply-pattern!)
        (cons "toPattern" df-to-pattern)
        (cons "getMaximumFractionDigits" (lambda (self) (vector-ref (jhost-state self) 2)))
        (cons "setMaximumFractionDigits"
              (lambda (self d)
                (let ((v (max 0 (jnum->exact d))) (st (jhost-state self)))
                  (vector-set! st 2 v)
                  (when (> (vector-ref st 1) v) (vector-set! st 1 v))
                  (nf-slot-set! self 12 #f))
                jolt-nil))
        (cons "getMinimumFractionDigits" (lambda (self) (vector-ref (jhost-state self) 1)))
        (cons "setMinimumFractionDigits"
              (lambda (self d)
                (let ((v (max 0 (jnum->exact d))) (st (jhost-state self)))
                  (vector-set! st 1 v)
                  (when (< (vector-ref st 2) v) (vector-set! st 2 v))
                  (nf-slot-set! self 12 #f))
                jolt-nil))
        (cons "getMaximumIntegerDigits" (lambda (self) (nf-slot self 5 309)))
        (cons "setMaximumIntegerDigits"
              (lambda (self d)
                (let ((v (max 0 (jnum->exact d))))
                  (nf-slot-set! self 5 v)
                  (when (> (nf-slot self 4 1) v) (nf-slot-set! self 4 v))
                  (nf-slot-set! self 12 #f))
                jolt-nil))
        (cons "getMinimumIntegerDigits" (lambda (self) (nf-slot self 4 1)))
        (cons "setMinimumIntegerDigits"
              (lambda (self d)
                (let ((v (max 0 (jnum->exact d))))
                  (nf-slot-set! self 4 v)
                  (when (< (nf-slot self 5 309) v) (nf-slot-set! self 5 v))
                  (nf-slot-set! self 12 #f))
                jolt-nil))
        (cons "isGroupingUsed" (lambda (self) (vector-ref (jhost-state self) 0)))
        (cons "setGroupingUsed"
              (lambda (self b)
                (vector-set! (jhost-state self) 0 (jolt-truthy? b))
                (nf-slot-set! self 12 #f)
                jolt-nil))
        (cons "getGroupingSize" (lambda (self) (nf-slot self 6 3)))
        (cons "setGroupingSize"
              (lambda (self d)
                (nf-slot-set! self 6 (max 0 (jnum->exact d)))
                (nf-slot-set! self 12 #f)
                jolt-nil))
        (cons "getMultiplier" (lambda (self) (nf-slot self 7 1)))
        (cons "setMultiplier"
              (lambda (self d)
                (nf-slot-set! self 7 (jnum->exact d))
                (nf-slot-set! self 12 #f)
                jolt-nil))
        (cons "getPositivePrefix" (lambda (self) (nf-slot self 8 "")))
        (cons "setPositivePrefix"
              (lambda (self s)
                (nf-slot-set! self 8 (if (jolt-nil? s) "" s))
                (nf-slot-set! self 12 #f)
                jolt-nil))
        (cons "getPositiveSuffix" (lambda (self) (nf-slot self 9 "")))
        (cons "setPositiveSuffix"
              (lambda (self s)
                (nf-slot-set! self 9 (if (jolt-nil? s) "" s))
                (nf-slot-set! self 12 #f)
                jolt-nil))
        (cons "getNegativePrefix" (lambda (self) (nf-slot self 10 "-")))
        (cons "setNegativePrefix"
              (lambda (self s)
                (nf-slot-set! self 10 (if (jolt-nil? s) "" s))
                (nf-slot-set! self 12 #f)
                jolt-nil))
        (cons "getNegativeSuffix" (lambda (self) (nf-slot self 11 "")))
        (cons "setNegativeSuffix"
              (lambda (self s)
                (nf-slot-set! self 11 (if (jolt-nil? s) "" s))
                (nf-slot-set! self 12 #f)
                jolt-nil))
        (cons "clone" (lambda (self) (make-jhost "numberformat" (vector-copy (jhost-state self)))))))
;; A currency instance's symbol, separators and fraction-digit count are per-locale
;; CLDR data core does not carry. Declared as an extension point instead: core
;; answers for the ROOT locale (the java.util.Locale.ROOT formatting the JVM does,
;; ¤ + NBSP + digits) and is :strict beyond it, so an unregistered locale raises
;; naming itself rather than formatting a German amount with root separators.
;; jolt-lang/time owns java.util.Locale and registers the rest (RFC 0008).
;;
;; The key is a locale ID STRING, not a Locale: core has no Locale class, and
;; rendering the argument through jolt-str-piece reaches the library's Locale
;; (registered with a :str yielding its id) without core naming the class.
(let ((kw (lambda (n) (keyword #f n))))
  (jolt-register-extension-point! (kw "currency-data")
    (jolt-hash-map
      (kw "key") (kw "string")
      (kw "root") ""
      (kw "fields") (jolt-hash-map (kw "symbol") (kw "string")
                                   (kw "symbol-sep") (kw "string")
                                   (kw "symbol-first?") (kw "boolean")
                                   (kw "decimal-sep") (kw "string")
                                   (kw "grouping-sep") (kw "string")
                                   (kw "frac-digits") (kw "long"))
      ;; Locale.ROOT: currency sign U+00A4, NBSP, then the amount.
      (kw "default") (jolt-hash-map (kw "symbol") "\xa4;"
                                    (kw "symbol-sep") "\xa0;"
                                    (kw "symbol-first?") #t
                                    (kw "decimal-sep") "."
                                    (kw "grouping-sep") ","
                                    (kw "frac-digits") 2)
      (kw "fallback") (kw "strict")
      (kw "hint") "The jolt-lang/time library carries per-locale currency data.")))

;; (getCurrencyInstance) with no argument is the ROOT locale, not the process
;; default the JVM would use — core has no notion of a default locale. Documented
;; in known-divergences.
(define (nf-currency-instance . args)
  (let* ((key (if (null? args) "" (jolt-locale-key (car args))))
         (data (jolt-extension-value (keyword #f "currency-data") key))
         (frac (let ((f (jolt-get-dispatch data (keyword #f "frac-digits") jolt-nil)))
                 (if (jolt-nil? f) 2 f))))
    (nf-make-currency data frac frac)))

(let ((nf-statics (list (cons "getInstance" (lambda _ (nf-make #t 0 3)))
                        (cons "getNumberInstance" (lambda _ (nf-make #t 0 3)))
                        (cons "getIntegerInstance" (lambda _ (nf-make #t 0 0)))
                        (cons "getPercentInstance" (lambda _ (nf-make* #t 0 0 #f 1 309 3 100 "" "%" "-" "%" "#,##0%")))
                        (cons "getCurrencyInstance" nf-currency-instance))))
  (register-class-statics! "NumberFormat" nf-statics)
  (register-class-statics! "java.text.NumberFormat" nf-statics))

;; Class.forName: an array descriptor ("[C") is its own class token; a class Jolt
;; can back (registered statics/ctor, or a java.*/clojure.* core class) yields a
;; class object; anything else throws a catchable ClassNotFoundException, like the
;; JVM — so the common `(try (Class/forName "optional.Dep") (catch …))` probe a
;; library uses to detect an absent dependency works (e.g. ring's joda-time check).
;; java.* / clojure.* packages jolt models in the class graph are known;
;; optional backends a library feature-probes with (Class/forName …) (e.g.
;; tools.logging's java.util.logging) are absent from the graph and get
;; a definitive ClassNotFoundException.
(define (forname-known? nm)
  ;; exact FQN lookups only — no suffix matching. The JVM throws
  ;; ClassNotFoundException for any unknown FQN even when the last segment
  ;; matches a known class (e.g. "com.acme.String" when "java.lang.String"
  ;; exists). jch-known? does last-segment matching and is NOT used here;
  ;; it lives on for jch-isa?'s suffix matching (round-6 territory).
  ;; And a full name only: the statics table is keyed by the short name as
  ;; well, and jch-known-exact? holds each simple segment (the spelling
  ;; chez-condition-exc-class hands over), where (Class/forName "String") is a
  ;; ClassNotFoundException on the JVM. Every class the graph models answers,
  ;; interfaces included — the set resolve answers for.
  (and (or (forname-qualified? nm)
           ;; a class made in a namespace whose name has no dot: user$reify__12
           (and (jch-fn-class-name? nm) (jch-known-exact? nm)))
       (or (hashtable-ref class-statics-tbl nm #f)
           (hashtable-ref class-ctors-tbl nm #f)
           ;; a class whose host shim loads on first reference: forName is one
           ;; (reflection on the Class reads the registries it fills), and one
           ;; this program does not carry is a ClassNotFoundException
           (lazy-shims-class-for-name! nm)
           ;; a class a stdlib or library provider claims (java.net.Socket is
           ;; jolt.socket's) loads that provider, as a reference to it does: a
           ;; capability probe must not answer ClassNotFoundException for a class
           ;; the program can use (jolt-lang/jolt#1911)
           (and (lib-try-autoload! nm)
                (or (hashtable-ref class-statics-tbl nm #f)
                    (hashtable-ref class-ctors-tbl nm #f)))
           (jch-known-exact? nm))))
(define (forname-qualified? nm)
  (let loop ((i 0))
    (and (< i (string-length nm))
         (or (char=? (string-ref nm i) #\.) (loop (+ i 1))))))
;; A namespace with a hyphen munges to an underscore in the package name, so a
;; record defined in my-app.core is my_app.core.Foo on the JVM. jolt keeps the
;; namespace as written, so a forName of the munged name goes through the class
;; graph's registered-name lookup (class-hierarchy.ss jch-registered-name, the
;; one canonicalizer every name seam shares) — that is the name a library
;; computes from (munge (str *ns*)). The interned token, so the answer is the
;; very token the type's values report.
(define (class-for-name nm . _)
  (cond
    ;; an array class by its JVM name ("[I", "[Ljava.lang.String;") is a Class
    ;; like any other, when its innermost component is one forName knows
    ((and (> (string-length nm) 0) (char=? (string-ref nm 0) #\[))
     (let ((parts (hsc-array-parts nm)))
       (if (and parts (or (member (car parts) jclass-primitive-names)
                          (string=? (car parts) "java.lang.Object")
                          (forname-known? (car parts))
                          (let ((c (jch-registered-name (car parts)))) (and c (forname-known? c)))))
           (jolt-class-for nm)
           (jolt-throw (jolt-host-throwable "java.lang.ClassNotFoundException" nm)))))
    ((forname-known? nm) (jolt-class-for nm))
    ((let ((c (jch-registered-name nm))) (and c (forname-known? c) c)) => jolt-class-for)
    (else (jolt-throw (jolt-host-throwable "java.lang.ClassNotFoundException" nm)))))
(register-class-statics! "Class" (list (cons "forName" class-for-name)))
;; clojure.lang.RT's own class lookups (the analyzer's resolve path): the same
;; answer as Class/forName. Non-loading is a distinction without a difference
;; here — nothing is initialized on lookup.
;; clojure.lang.Util's comparison statics and the empty list, as clojure.core's
;; gvec (vector-of) calls them; SeqIterator over a seq is the iterator arm.
(define util-extra-statics
  (list (cons "compare" (lambda (a b) (jolt-compare a b)))
        (cons "isInteger" (lambda (x) (if (and (number? x) (exact? x) (integer? x)) #t #f)))
        (cons "equals" (lambda (a b) (if (jolt= a b) #t #f)))))
(register-class-statics! "Util" util-extra-statics)
(register-class-statics! "clojure.lang.Util" util-extra-statics)
(register-class-statics! "PersistentList" (list (cons "EMPTY" jolt-empty-list)))
(register-class-statics! "clojure.lang.PersistentList" (list (cons "EMPTY" jolt-empty-list)))
;; The other Persistent*/EMPTY fields, which .cljc libraries use in :clj branches
;; as the seed of a rebuilt collection. Each is the value its literal or
;; constructor gives, so PersistentVector/EMPTY is [] and PersistentArrayMap/EMPTY
;; is {}, and each prints and answers class as on the JVM. The sorted pair waits
;; for the overlay that defines sorted-map (see make-static-deferred).
(for-each
  (lambda (p)
    (register-class-statics! (car p) (list (cons "EMPTY" (cdr p))))
    (register-class-statics! (string-append "clojure.lang." (car p)) (list (cons "EMPTY" (cdr p)))))
  (list (cons "PersistentVector" empty-pvec)
        (cons "PersistentArrayMap" empty-pmap)
        (cons "PersistentHashMap" empty-pmap-hash)
        (cons "PersistentHashSet" empty-pset)
        (cons "PersistentTreeMap"
              (make-static-deferred (lambda () (jolt-invoke (var-deref "clojure.core" "sorted-map")))))
        (cons "PersistentTreeSet"
              (make-static-deferred (lambda () (jolt-invoke (var-deref "clojure.core" "sorted-set")))))))
(register-class-ctor! "SeqIterator" (lambda (s) (make-jiterator (jolt-seq s))))
(register-class-ctor! "clojure.lang.SeqIterator" (lambda (s) (make-jiterator (jolt-seq s))))
;; new Cons(first, more) / new Cons(meta, first, more): always a Cons cell,
;; even over a nil rest (clojure.core/cons makes a PersistentList there). The
;; constructor an ISeq deftype's cons method reaches for, as on the JVM.
(register-class-ctor! "clojure.lang.Cons"
  (case-lambda
    ((x more) (make-cseq x (jolt-seq (cons-more more)) sk-cons jolt-nil))
    ((m x more) (make-cseq x (jolt-seq (cons-more more)) sk-cons m))))
;; the ISeq parameter's cast, which a nil passes
(define cons-iseq-sym (jolt-symbol #f "clojure.lang.ISeq"))
(define (cons-more x)
  (if (or (jolt-nil? x) (cseq? x) (jolt-truthy? (instance-check cons-iseq-sym x)))
      x
      (jolt-checkcast-fail x "clojure.lang.ISeq")))
(register-class-statics! "RT"
  (list (cons "classForName" class-for-name) (cons "classForNameNonLoading" class-for-name)))
(register-class-statics! "clojure.lang.RT"
  (list (cons "classForName" class-for-name) (cons "classForNameNonLoading" class-for-name)))

;; clojure.lang.RT's value statics: what the reference's inlined core fns compile
;; to (count, nth, get, seq, aset, the primitive casts, ...) and so what a
;; library reaches for by name -- SCI's analyzer rewrites a two-argument (get m k)
;; call to RT/get, its aset on a primitive array goes through RT/aset, and its fn
;; adapters cast a return through RT/longCast; (aset ^longs a i v) inside SCI died
;; here. Each is the native the clojure.core fn it stands for is bound to (ns.ss's
;; core table), so the answer is that fn's; the seed-defined ones (find, subvec)
;; go through their var, resolved per call, since the seed loads after this file.
(define (rt-core-var name)
  (lambda args (apply jolt-invoke (var-deref "clojure.core" name) args)))
(define rt-value-statics
  (list (cons "get" jolt-get) (cons "nth" jolt-nth) (cons "count" jolt-count)
        (cons "seq" jolt-seq) (cons "first" jolt-first) (cons "next" jolt-next)
        (cons "more" jolt-rest) (cons "cons" jolt-cons) (cons "conj" jolt-conj)
        (cons "assoc" jolt-assoc) (cons "dissoc" jolt-dissoc)
        (cons "contains" jolt-contains?) (cons "find" (rt-core-var "find"))
        (cons "keys" jolt-keys) (cons "vals" jolt-vals)
        (cons "peek" jolt-peek) (cons "pop" jolt-pop) (cons "subvec" (rt-core-var "subvec"))
        ;; One representation covers the typed overloads. A two-argument aget
        ;; is a single read, without the core var's variadic index walk.
        (cons "aget" (lambda (arr i) (jolt-aget arr i)))
        (cons "aset" (lambda (arr i v) (jolt-aset3 arr i v)))
        (cons "alength" (lambda (arr) (jolt-alength arr)))
        (cons "booleanCast" jolt-boolean) (cons "charCast" jolt-char)
        (cons "byteCast" jolt-byte-cast) (cons "shortCast" jolt-short-cast)
        (cons "intCast" jolt-int-cast) (cons "longCast" jolt-long-cast)
        (cons "floatCast" jolt-float) (cons "doubleCast" jolt-double)
        (cons "uncheckedByteCast" (rt-core-var "unchecked-byte"))
        (cons "uncheckedShortCast" (rt-core-var "unchecked-short"))
        (cons "uncheckedCharCast" (rt-core-var "unchecked-char"))
        (cons "uncheckedIntCast" jolt-unchecked-int) (cons "uncheckedLongCast" jolt-unchecked-long)
        (cons "uncheckedFloatCast" jolt-unchecked-float) (cons "uncheckedDoubleCast" jolt-double)
        (cons "isReduced" jolt-reduced-pred)
        ;; list has fixed-arity overloads, so it takes the elements; vector and
        ;; set are Object... only, an ARRAY to a reflective caller (which is what
        ;; a static call is), like RT/map
        (cons "list" jolt-list)
        (cons "vector" (lambda (arr) (apply jolt-vector (seq->list (jolt-seq arr)))))
        ;; RT.set is PersistentHashSet.createWithCheck: a duplicate element throws
        (cons "set" phs-create-with-check)))
(register-class-statics! "RT" rt-value-statics)
(register-class-statics! "clojure.lang.RT" rt-value-statics)

;; ---- System helpers (defined before use above via top-level order) ----------
;; os.name reflects the actual platform (Chez's machine-type names it): a *osx
;; machine is macOS, otherwise Linux. Code that branches on the OS (socket struct
;; layout, path handling) needs the truth, not a fixed value.
(define sys-os-name
  (case (sa-os-family)
    ((macos) "Mac OS X")
    ((windows) "Windows")
    (else "Linux")))
;; os.arch in the JVM's spelling — libraries parse these exact strings
;; (aarch64/amd64), not Chez's. Off the architectures sa-arch names, the JVM's
;; spelling is the kernel's own (riscv64, ppc64le, loongarch64, s390x), except
;; that every 32-bit ARM is "arm". The host tag answers only where the OS names no
;; machine: it is Chez's word, and a bytecode build's (tpb64l) isn't the machine's.
(define (sys-os-arch-for arch machine tag)
  (case arch
    ((arm64) "aarch64")
    ((x86-64) "amd64")
    ((i386) "x86")
    (else (cond ((not machine) tag)
                ((and (fx>=? (string-length machine) 3)
                      (string=? (substring machine 0 3) "arm")) "arm")
                (else machine)))))
(define sys-os-arch (sys-os-arch-for (sa-arch) (sa-machine-name) (sa-host-tag)))
;; user.home, by the JVM's rule (java_props_md.c on Linux, NSHomeDirectory on
;; macOS): the home directory in the user's passwd entry. HOME is read only when
;; that entry has no usable directory (missing, empty or one character, as "/"
;; is in some containers), and "?" answers when HOME is unset or empty too. So
;; HOME set to some other directory does not move user.home, as on the JVM, and
;; an unset HOME no longer leaves it "" (which made ~/x expand to a relative x).
;; Windows has no passwd entry: the JVM reads the profile folder there, and so
;; does sys-win-profile-dir below.
;;
;; Two platforms read HOME first, because their passwd entry is not the app's
;; home. Android: bionic has no passwd database, and its getpwuid makes up "/" or
;; "/data" for an app's uid, so under Termux the JVM rule would answer /data.
;; Bionic is told apart by __system_property_get, which no other libc exports.
;; An iOS device: every app runs as mobile, whose entry says /var/mobile, where
;; no app may write; HOME is the app's own container, which is also what
;; NSHomeDirectory answers there.
;;
;; getpwuid's struct passwd is read at measured offsets: pw_uid at 16 on both
;; LP64 layouts, pw_dir at 48 on Darwin (pw_change and pw_class come first) and
;; 32 on glibc, musl and bionic. The entry is used only when its pw_uid is the
;; caller's uid and its pw_dir is absolute, so a layout these rows don't
;; describe (a BSD reporting as linux, a 32-bit host) falls back to HOME rather
;; than reading another field.
(define c-getuid (jolt-foreign-proc-safe "getuid" '() 'unsigned-32))
(define c-getpwuid-home (jolt-foreign-proc-safe "getpwuid" '(unsigned-32) 'uptr))
(define (sys-c-string-at addr)
  (let loop ((i 0) (acc '()))
    (let ((b (sa-foreign-ref 'unsigned-8 addr i)))
      (if (fx=? b 0)
          (utf8-bytes->string (u8-list->bytevector (reverse acc)))
          (loop (fx+ i 1) (cons b acc))))))
;; getpwuid answers in libc's static buffer, which another thread's getpw* call
;; (or this one's, twice at once) overwrites, so it is asked once, under a lock,
;; at the first user.home or user.name -- not at image build, which would keep
;; the builder's. The entry does not change while the process runs. The cache
;; holds (dir . name), either #f when the entry has no usable one, or #f for no
;; entry at all.
(define sys-passwd-cache (box 'unset))
(define sys-passwd-mu (make-mutex))
(define (sys-passwd-entry)
  (let ((v (unbox sys-passwd-cache)))
    (if (eq? v 'unset)
        (jolt-with-mutex sys-passwd-mu
          (when (eq? (unbox sys-passwd-cache) 'unset)
            (set-box! sys-passwd-cache (sys-passwd-read)))
          (unbox sys-passwd-cache))
        v)))
(define (sys-passwd-home) (let ((e (sys-passwd-entry))) (and e (car e))))
(define (sys-passwd-name) (let ((e (sys-passwd-entry))) (and e (cdr e))))
;; pw_name is the first field on every LP64 layout these rows describe.
(define (sys-passwd-read)
  (guard (e (#t #f))
    (let ((dir-off (case (sa-os-family) ((macos) 48) ((linux) 32) (else #f))))
      (and dir-off c-getuid c-getpwuid-home
           (= 8 (sa-foreign-sizeof 'void*))
           (let* ((uid (c-getuid)) (pw (c-getpwuid-home uid)))
             (and (not (= 0 pw))
                  (= uid (sa-foreign-ref 'unsigned-32 pw 16))
                  (let ((dp (sa-foreign-ref 'uptr pw dir-off))
                        (np (sa-foreign-ref 'uptr pw 0)))
                    (cons (and (not (= 0 dp))
                               (let ((d (sys-c-string-at dp)))
                                 (and (fx>? (string-length d) 0)
                                      (char=? #\/ (string-ref d 0))
                                      d)))
                          (and (not (= 0 np))
                               (let ((n (sys-c-string-at np)))
                                 (and (fx>? (string-length n) 0) n)))))))))))
;; user.home on Windows: the profile directory, asked of Windows as the JVM asks
;; it (java_props_md.c, SHGetKnownFolderPath with FOLDERID_Profile), so neither
;; HOME nor USERPROFILE moves it. HOME is usually unset in a desktop shell, which
;; made user.home "" and fs/expand-home relative; MSYS2's bash sets it to its own
;; home, which is not the profile. OpenJDK 21 on Windows 11 answers the profile
;; with HOME unset, with HOME and with USERPROFILE pointing elsewhere.
;;
;; Asked once, at the first user.home, as the passwd entry is: the profile does
;; not change while the process runs. Two first callers may both ask, which is
;; harmless -- they get the same answer. #f when Windows cannot say, and then
;; user.home falls back to HOME, as before.
(define sys-folderid-profile   ; {5E6C858F-0E22-4760-9AFE-EA3317B67173}
  (bytevector #x8F #x85 #x6C #x5E #x22 #x0E #x60 #x47
              #x9A #xFE #xEA #x33 #x17 #xB6 #x71 #x73))
(define (sys-wide-string-at addr)
  (let loop ((i 0))
    (if (fx=? 0 (sa-foreign-ref 'unsigned-16 addr (fx* 2 i)))
        (let ((bv (make-bytevector (fx* 2 i))))
          (do ((j 0 (fx+ j 1))) ((fx=? j (fx* 2 i)))
            (bytevector-u8-set! bv j (sa-foreign-ref 'unsigned-8 addr j)))
          (utf16->string bv (endianness little)))
        (loop (fx+ i 1)))))
(define (sys-win-profile-read)
  (guard (e (#t #f))
    (sa-load-shared-object "shell32.dll")
    (sa-load-shared-object "ole32.dll")
    (and (sa-foreign-entry? "SHGetKnownFolderPath")
         (sa-foreign-entry? "CoTaskMemFree")
         (let ((get  (sa-foreign-procedure-runtime "SHGetKnownFolderPath"
                                                   '(u8* unsigned-32 uptr u8*) 'int #f))
               (free (sa-foreign-procedure-runtime "CoTaskMemFree" '(uptr) 'void #f))
               (word (sa-foreign-sizeof 'void*))
               (out  (make-bytevector 8 0)))
           (let* ((hr (get sys-folderid-profile 0 0 out))
                  (p  (bytevector-uint-ref out 0 (native-endianness) word)))
             ;; the buffer is the caller's to free whether the call succeeded or not
             (and (not (= 0 p))
                  (let ((d (and (= 0 hr) (sys-wide-string-at p))))
                    (free p)
                    (and d (fx>? (string-length d) 0) d))))))))
(define sys-win-profile-cache (box 'unset))
(define (sys-win-profile-dir)
  (let ((v (unbox sys-win-profile-cache)))
    (if (eq? v 'unset)
        (let ((d (sys-win-profile-read))) (set-box! sys-win-profile-cache d) d)
        v)))
(define sys-bionic? (and (jolt-foreign-proc-safe "__system_property_get" '(string u8*) 'int) #t))
;; The rule itself takes the platform and its sources as parameters, so the rows
;; for a phone or for Windows are pinned on any host (win-platform-test.ss).
;; PROFILE and PASSWD are thunks answering a directory or #f, asked only where
;; the rule reads them.
(define (sys-user-home-for family home-first? home profile passwd)
  (let ((home (and home (fx>? (string-length home) 0) home)))
    (cond ((eq? family 'windows) (or (profile) home ""))
          ((and home-first? home) home)
          (else
           (let ((d (passwd)))
             (cond ((and d (fx>? (string-length d) 1)) d)
                   (home home)
                   (else "?")))))))
(define (sys-user-home)
  (sys-user-home-for (sa-os-family) (or sys-bionic? (sa-ios-device?))
                     (getenv "HOME") sys-win-profile-dir sys-passwd-home))
;; user.name: as the JVM reports it, the passwd entry's pw_name for the process's
;; uid (java_props_md.c), so neither an unset nor a borrowed USER changes it, and
;; "?" with no entry. Windows has no passwd entry (the JVM asks GetUserName, which
;; USERNAME carries); Android's bionic makes one up for an app's uid, so there the
;; environment comes first, as for user.home.
(define (sys-env-user)
  (let ((ok (lambda (v) (and v (fx>? (string-length v) 0) v))))
    (or (ok (getenv "USER")) (ok (getenv "LOGNAME")) (ok (getenv "USERNAME")))))
(define (sys-user-name)
  (cond ((eq? (sa-os-family) 'windows) (or (sys-env-user) "?"))
        (sys-bionic? (or (sys-env-user) (sys-passwd-name) "?"))
        (else (or (sys-passwd-name) "?"))))
;; os.version, computed once on first read: the macOS PRODUCT version (what
;; the JVM reports there — the kernel release is the wrong number for "which
;; macOS is this"), the kernel release elsewhere, nil where the adapter cannot
;; say (Windows). Read in process (sa-os-release): no program is run for it.
;; A failed probe caches "" so it is not retried.
(define sys-os-version-cache #f)
(define (sys-os-version)
  (cond
    (sys-os-version-cache
     (if (string=? sys-os-version-cache "") jolt-nil sys-os-version-cache))
    (else
     (let ((v (or (sa-os-release) "")))
       (set! sys-os-version-cache v)
       (if (string=? v "") jolt-nil v)))))
;; runtime-settable system properties (System/setProperty). A set value wins over
;; the built-in defaults below; clearProperty removes it.
;; Written at RUN time (System/setProperty) from whatever thread calls it, so the
;; mutations and the whole-table scan take a mutex; the single-key read on the
;; getProperty path stays unlocked (strong general table — see rt.ss's var-table
;; note). read-then-write is one step so the returned previous value is the one
;; this call actually replaced.
(define sys-prop-mu (make-mutex))
(define sys-prop-table (make-hashtable string-hash string=?))
(define (sys-set-property k v)
  (let ((prev (jolt-with-mutex sys-prop-mu
                (let ((prev (hashtable-ref sys-prop-table k jolt-nil)))
                  (hashtable-set! sys-prop-table k (jolt-str-piece v))
                  prev))))
    (sys-props-show! k)
    prev))
(define (sys-clear-property k)
  (let ((prev (jolt-with-mutex sys-prop-mu
                (let ((prev (hashtable-ref sys-prop-table k jolt-nil)))
                  (hashtable-delete! sys-prop-table k) prev))))
    (sys-props-show! k)
    prev))
;; The PATH-LIST separator is not the file separator, and Windows is the reason
;; they must be told apart: ":" is the drive suffix there, so ";" separates list
;; entries. Answering ":" everywhere cut every Windows entry in half —
;; (babashka.fs/split-paths "C:/a;C:/b") came back as ["C" "/a;C" "/b"], so
;; fs/exec-paths was garbage, fs/which never found anything, and
;; babashka.process's Windows resolver threw before a spawn was attempted
;; (jolt-lang/jolt#1074).
;;
;; The FILE separator is "\\" on Windows, and File and Path render with it
;; (java/io.ss path-native), so the property, File/separator and every rendered
;; path agree (jolt-lang/jolt#1110).
;;
;; Parameterized by platform, and defined in this file rather than beside the
;; other path helpers in java/io.ss, because this file loads first (rt.ss) and
;; System/getProperty is the caller closest to the load point.
(define (path-list-separator-for windows?) (if windows? ";" ":"))
(define (path-list-separator) (path-list-separator-for (eq? (sa-os-family) 'windows)))
(define (file-separator-for windows?) (if windows? "\\" "/"))
(define (file-separator) (file-separator-for (eq? (sa-os-family) 'windows)))

;; java.io.tmpdir. TMPDIR is the POSIX spelling and the only one this chain
;; knew, so on Windows — which sets TEMP and TMP and not TMPDIR — it answered
;; "/tmp": a directory on whichever drive the process happened to be on, which
;; is where every File/createTempFile, every jolt.host temp write and every
;; resolver download went (jolt-lang/jolt#1074). TMPDIR still wins everywhere,
;; because a caller that sets it means it and the https-fetch smoke sets it on
;; Windows too.
;;
;; GETENV* is a parameter so the rows a Linux runner cannot reach are still
;; pinned (test/chez/win-platform-test.ss), and one definition serves all three
;; callers — System/getProperty, File/createTempFile (java/io.ss) and
;; Files/createTempFile (java/nio-file.ss) — because two hand-kept copies is how
;; java.io and java.nio.file start disagreeing about a path.
(define (host-temp-dir-for windows? getenv*)
  (define (named k) (let ((v (getenv* k))) (and v (> (string-length v) 0) v)))
  (or (named "TMPDIR")
      (and (not windows?) "/tmp")
      (named "TEMP")
      (named "TMP")
      ;; Nothing named one. SystemRoot is the variable Windows always sets (the
      ;; OS probe in scheme-adapter-runtime.ss keys off it), and <SystemRoot>\Temp
      ;; exists on every install; "C:/Windows/Temp" is the last resort for a
      ;; process started with no environment at all.
      (let ((sr (named "SystemRoot"))) (and sr (string-append sr "/Temp")))
      "C:/Windows/Temp"))
(define (host-temp-dir) (host-temp-dir-for (eq? (sa-os-family) 'windows) getenv))

;; java.class.path — jolt's equivalent of the JVM classpath is the resolved
;; source roots (project :paths + every dependency's roots), which a project
;; command installs with set-source-roots! before it runs anything. Editor
;; tooling ported from the JVM reads this property to find project sources
;; (orchard's namespace/classpath scan, compliment's classpath completion
;; sources, cider-nrepl's classpath op), so answer it from the live roots rather
;; than leaving it unset — an unset value made those return nothing at all.
;; The roots live in the loader, which is layered ABOVE the runtime (the gate
;; harness boots rt.ss without it), so the loader installs the provider and this
;; answers "" until it does.
(define sys-class-path-provider (lambda () '()))
(define (set-class-path-provider! f) (set! sys-class-path-provider f))
(define (sys-class-path)
  (let ((sep (path-list-separator)))
    (let loop ((roots (sys-class-path-provider)) (acc ""))
      (cond ((null? roots) acc)
            ((string=? acc "") (loop (cdr roots) (car roots)))
            (else (loop (cdr roots) (string-append acc sep (car roots))))))))

;; The Java version jolt models: the JDK its JVM oracle certifies against
;; (test/conformance/profile.edn :oracle-jdk). Runtime.version() and
;; JarFile.runtimeVersion() (zip-file.ss) report it, and it picks a
;; multi-release jar's entries. The java.version and java.specification.version
;; PROPERTIES stay nil on purpose (sysprops-test.clj): libraries parse them to
;; switch on JVM-only code paths, and there is no JDK under jolt to switch to.
(define jolt-java-feature-version 21)
(define (sys-get-property k . dflt)
  (let* ((k (jolt-need-string k))
         (set-val (hashtable-ref sys-prop-table k #f)))
    (cond (set-val set-val)
          ((string=? k "os.name") sys-os-name)
          ((string=? k "os.arch") sys-os-arch)
          ((string=? k "os.version") (sys-os-version))
          ((string=? k "user.name") (sys-user-name))
          ((string=? k "jolt.version") (jolt-version-string))
          ((string=? k "line.separator") "\n")
          ((string=? k "file.separator") (file-separator))
          ((string=? k "path.separator") (path-list-separator))
          ((string=? k "java.class.path") (sys-class-path))
          ;; user.dir is the user's cwd (JVM: the process cwd). jolt-user-dir (io.ss)
          ;; owns that chain — JOLT_PWD, then the process's own working directory —
          ;; so the property and every relative path resolve against the same place.
          ((string=? k "user.dir") (jolt-user-dir))
          ((string=? k "user.home") (sys-user-home))
          ((string=? k "java.io.tmpdir") (host-temp-dir))
          ((pair? dflt) (car dflt))
          (else jolt-nil))))
;; System/getProperties: a java.util.Properties holding the same values
;; System/getProperty answers one at a time, one object for the process.
;; system-properties! and sys-props-show! are defined in host-static-classes.ss,
;; which loads after this file — resolved at call time.
(define (sys-properties-map) (system-properties! (sys-properties-pmap)))
(define (sys-properties-pmap)
  (let ((base (jolt-hash-map "os.name" sys-os-name "os.arch" sys-os-arch
                             "line.separator" "\n" "file.separator" (file-separator)
                             "path.separator" (path-list-separator)
                             "java.class.path" (sys-class-path)
                             "jolt.version" (jolt-version-string)
                             "user.dir" (jolt-user-dir) "user.home" (sys-user-home)
                             "java.io.tmpdir" (host-temp-dir))))
    ;; keys whose value can be absent join only when they answer — a JVM
    ;; Properties never holds a nil value
    (let ((v (sys-os-version)))
      (unless (jolt-nil? v) (set! base (jolt-assoc base "os.version" v))))
    (let ((v (sys-user-name)))
      (unless (jolt-nil? v) (set! base (jolt-assoc base "user.name" v))))
    (for-each
      (lambda (kv)
        (set! base (jolt-assoc base (car kv) (cdr kv))))
      (vector->list (jolt-with-mutex sys-prop-mu (hashtable-cells sys-prop-table))))
    base))

;; The full environment as an alist of (name . value), read from the process's
;; own table (sa-environment-pairs) — never by running a program: the `env -0`
;; this used to spawn needed an env program on PATH, and on Windows it is not
;; a command, so (System/getenv) answered an empty map and every ProcessBuilder
;; child started from an empty environment (host/chez/no-external-programs-smoke.sh).
(define (all-env-pairs) (sa-environment-pairs))
;; JOLT_BAKE_ENV_ALLOWLIST: when set, only the listed comma-separated
;; names are served; unset (the normal case) reads are live and unfiltered.
(define (env-allowlist)
  (let ((a (getenv "JOLT_BAKE_ENV_ALLOWLIST")))
    (and a (map str-trim (str-literal-split a ",")))))
(define (sys-getenv . k)
  ;; announced to the AOT cache like a file read (io.ss io-note-env-read!)
  (io-note-env-read! (if (null? k) #f (car k)))
  (if (null? k)
      (apply jolt-hash-map
        (let loop ((ps (env-served-pairs)) (acc '()))
          (if (null? ps)
              (reverse acc)
              (loop (cdr ps) (cons (cdar ps) (cons (caar ps) acc))))))
      (or (env-served (car k)) jolt-nil)))
;; What System/getenv serves, without announcing the read: the AOT cache's key
;; walk asks through these, and a walk inside a compile must not record itself.
(define (env-served-pairs)
  (let ((allow (env-allowlist)))
    (if allow
        (filter (lambda (p) (member (car p) allow)) (all-env-pairs))
        (all-env-pairs))))
(define (env-served name)
  (let ((allow (env-allowlist)))
    (and (or (not allow) (member name allow))
         (getenv name))))

;; (Object.) — a fresh value with distinct identity (libraries use it as a lock
;; or a unique sentinel). Each call returns a new jhost so identical?/= separate.
(register-class-ctor! "Object" (lambda _ (make-jhost "object" (vector))))
;; …and it reports java.lang.Object. Without this arm it fell off the end of
;; jolt-class-name's chain onto jolt-type's internal keyword, so (class (Object.))
;; answered :object — and that keyword was what count's refusal message named.
(register-class-arm! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "object")))
                     (lambda (x) "java.lang.Object"))
;; Object's own methods: identity hashCode (what hash answers for it), identity
;; equals, and toString as str renders it — the default Object.toString,
;; java.lang.Object@<hex identity hash> (host-class.ss jolt-identity-hex).
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "object")))
                      (lambda (x) (string-append "java.lang.Object@" (jolt-identity-hex x))))
(register-host-methods! "object"
  (list (cons "hashCode" (lambda (o) (jolt-hasheq o)))
        (cons "equals" (lambda (o x) (eq? o x)))
        (cons "toString" (lambda (o) (jolt-str-piece o)))))

;; ---- clojure.lang.LispReader$StringReader -----------------------------------
;; The JVM reader's string-literal handler. It is package-private, but a library
;; that wants Clojure's own escape rules without eval reaches for it anyway:
;; instaparse (via test.chuck) instantiates one and applies it to read a grammar's
;; quoted string. On the JVM it is constructed with no args and CALLED as a
;; function — (reader initch) on Clojure <= 1.6, (reader initch opts pending) after
;; — so the ctor here hands back a procedure with that convention rather than an
;; object; nothing ever reads a field or calls a method on it.
;;
;; It consumes the literal's BODY, up to and including the closing quote, a character at
;; a time off the java.io.Reader the caller passes (with-in-str binds *in* to one), and
;; returns the unescaped string. The body is parsed by the helper jolt's own reader uses,
;; so \n, \uXXXX and the octal escapes all agree with the reader proper.
(define (lrsr-read-literal rdr)
  (define (next)
    (let ((c (jnum->exact (record-method-dispatch rdr "read" jolt-nil))))
      (when (< c 0) (throw-jvm 'RuntimeException "EOF while reading string"))
      (integer->char c)))
  (let loop ((acc '()))
    (let ((c (next)))
      (cond ((char=? c #\\) (loop (cons (next) (cons c acc))))
            ((char=? c #\")
             (let ((s (list->string (reverse (cons c acc)))))
               (let-values (((v _) (rdr-read-string-lit s 0 (string-length s)))) v)))
            (else (loop (cons c acc)))))))
(for-each (lambda (nm)
            (register-class-ctor! nm (lambda _ (lambda (rdr . _) (lrsr-read-literal rdr)))))
          '("LispReader$StringReader" "clojure.lang.LispReader$StringReader"))

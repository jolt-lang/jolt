;; test/chez/thread-safety-test.ss — the runtime's shared side-tables under
;; concurrent access. Run: chez --script test/chez/thread-safety-test.ss
;; (wired into `make threadsafety`, which is part of `make ci`).
;;
;; WHY. A Chez hashtable is not thread-safe. Unsynchronized mutation corrupts its
;; internals and the damage surfaces later somewhere that names nothing:
;; `nonrecoverable invalid memory reference` faulting inside the collector, or a
;; hang. test/chez/thread-tables.clj covers the two tables found first (metadata
;; and the variadic fixed-arity registry) through a core.async pipeline sweep;
;; this file covers the ones found by auditing the rest, at host level where the
;; workload can be aimed directly at a single table.
;;
;; Scenario 1 is a REPRODUCER, not a smoke: with the hasheq caches shared instead
;; of per-thread it faults on 2 of 3 runs. Scenarios 2 and 3 assert properties
;; instead of hoping for a crash, because a synthetic hammer is usually vacuous —
;; the note at the top of thread-tables.clj is about two that were thrown away for
;; passing unfixed.

(import (chezscheme))
(load "host/chez/rt.ss")

(define total 0)
(define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred
    (set! fails (+ fails 1))
    (printf "  FAIL: ~a\n" name)))

(define (mono-secs)
  (let ((t (current-time 'time-monotonic)))
    (+ (time-second t) (/ (exact->inexact (time-nanosecond t)) 1e9))))

;; Run THUNK on n threads and wait for all of them, bounded. Returns #t if they
;; all finished — a hang is a failure, never an actual hang of the gate.
(define (run-threads n thunk secs what)
  (let ((done 0) (mu (make-mutex)))
    (let loop ((i 0))
      (when (fx<? i n)
        (fork-thread (lambda () (thunk i) (with-mutex mu (set! done (+ done 1)))))
        (loop (fx+ i 1))))
    (let ((deadline (+ (mono-secs) secs)))
      (let wait ()
        (cond ((= done n) #t)
              ((> (mono-secs) deadline)
               (set! fails (+ fails 1))
               (printf "  FAIL: ~a (~a/~a finished)\n" what done n)
               #f)
              (else (sleep (make-time 'time-duration 50000000 0)) (wait)))))))

(printf "== runtime side-tables under concurrent access ==\n")

;; --- 1. the hasheq caches ----------------------------------------------------
;; string-hasheq / symbol-hasheq cache their result, and write the cache on every
;; MISS from whatever thread is hashing — so a shared table is written
;; concurrently by every thread that puts a string or symbol in a map. The caches
;; are per THREAD (hasheq.ss, virtual register 5); with one shared table this
;; scenario faults inside the collector on most runs.
(printf "\n== 1. concurrent hashing of fresh strings and symbols ==\n")
(define hash-threads 16)
(define hash-per 40000)
(ok "1. every thread finished hashing"
    (run-threads hash-threads
                 (lambda (t)
                   (let loop ((i 0) (acc 0))
                     (if (fx=? i hash-per)
                         acc
                         (let* ((s (string-append "k-" (number->string t) "-" (number->string i)))
                                (sym (jolt-symbol #f (string-append "s-" (number->string t)
                                                                    "-" (number->string i)))))
                           (loop (fx+ i 1)
                                 (fx+ acc (fxand (string-hasheq s) 1)
                                      (fxand (symbol-hasheq sym) 1)))))))
                 120.0 "1. concurrent hashing"))
;; the caches must actually be distinct per thread — the property, not the crash
(define seen-caches '())
(define seen-mu (make-mutex))
(ok "1. each thread got its own cache pair"
    (and (run-threads 4 (lambda (t)
                          (string-hasheq (string-append "distinct" (number->string t)))
                          (with-mutex seen-mu
                            (set! seen-caches (cons (hasheq-caches) seen-caches))))
                      30.0 "1. cache identity")
         (= 4 (length seen-caches))
         ;; four threads, four distinct pairs
         (let loop ((l seen-caches))
           (cond ((null? l) #t)
                 ((memq (car l) (cdr l)) #f)
                 (else (loop (cdr l)))))))

;; --- 2. var interning --------------------------------------------------------
;; jolt-var interns: two threads racing the same NEW name must get the SAME cell,
;; or a def through one would be invisible through the other. The insert is
;; double-checked under a mutex; the hit path takes no lock. This assertion is
;; exact and does not depend on timing.
(printf "\n== 2. concurrent interning of one fresh var name ==\n")
(define intern-cells '())
(define intern-mu (make-mutex))
(ok "2. every thread interned"
    (run-threads 12
                 (lambda (t)
                   ;; hammer distinct names too, so the table resizes while the
                   ;; contended name is being interned
                   (let loop ((i 0))
                     (when (fx<? i 2000)
                       (jolt-var "race.ns" (string-append "filler-" (number->string t)
                                                          "-" (number->string i)))
                       (loop (fx+ i 1))))
                   (let ((c (jolt-var "race.ns" "contended")))
                     (with-mutex intern-mu (set! intern-cells (cons c intern-cells)))))
                 60.0 "2. concurrent interning"))
(ok "2. all twelve threads got the identical cell"
    (and (= 12 (length intern-cells))
         (let ((c0 (car intern-cells)))
           (let loop ((l (cdr intern-cells)))
             (cond ((null? l) #t)
                   ((eq? (car l) c0) (loop (cdr l)))
                   (else #f))))))
(ok "2. and it is the cell a later lookup finds"
    (eq? (car intern-cells) (var-cell-lookup "race.ns" "contended")))

;; --- 3. watches and validators ----------------------------------------------
;; add-watch / set-validator! on a VAR or REF write side-tables (an atom keeps its
;; own in the record), and def-var! reads them on every def. Writes are serialized
;; and the read side has a lock-free empty-table fast path.
(printf "\n== 3. concurrent add-watch while defs run ==\n")
(define watch-hits 0)
(define watch-mu (make-mutex))
(ok "3. watchers and definers all finished"
    (run-threads 8
                 (lambda (t)
                   (let loop ((i 0))
                     (when (fx<? i 400)
                       (let ((c (jolt-var "watch.ns" (string-append "v-" (number->string t)))))
                         (jolt-add-watch c (string-append "key-" (number->string i))
                                         (lambda (k r o n) (with-mutex watch-mu
                                                             (set! watch-hits (+ watch-hits 1)))))
                         (def-var! "watch.ns" (string-append "v-" (number->string t)) i)
                         (jolt-remove-watch c (string-append "key-" (number->string i))))
                       (loop (fx+ i 1)))))
                 60.0 "3. watch churn"))
(ok "3. the watches fired" (> watch-hits 0))

;; --- 4. the reader's weak side-tables ----------------------------------------
;; rdr-map-order records a map literal's SOURCE key order, written on every map
;; literal read and consulted by the analyzer. Two threads reading source at once
;; is ordinary (an nREPL session evaluating while the loader requires), and a
;; weak-eq table is the kind that CANNOT be read unlocked while another thread
;; writes it: Chez's eq adjust! relinks live cells in place with $set-tlc-next!
;; (s/library.ss) and the reader is unsafe primitive code, so a resize concurrent
;; with a lookup hangs or faults. Unguarded this scenario hangs rather than
;; failing, which is why run-threads is bounded.
(printf "\n== 4. concurrent map-literal reads (rdr-map-order) ==\n")
(define rdr-bad 0)
(define rdr-bad-mu (make-mutex))
(ok "4. every reader thread finished"
    (run-threads 12
                 (lambda (t)
                   (let loop ((i 0))
                     (when (fx<? i 3000)
                       ;; a fresh map each time, so every read is a cache MISS and
                       ;; writes the table — the shape that resizes it
                       (let* ((es (list (keyword #f (string-append "k" (number->string t)))
                                        i
                                        (keyword #f (string-append "j" (number->string i)))
                                        t))
                              (m (rdr-make-map es)))
                         (unless (equal? (rdr-map-order-ref m) es)
                           (with-mutex rdr-bad-mu (set! rdr-bad (+ rdr-bad 1)))))
                       (loop (fx+ i 1)))))
                 90.0 "4. concurrent map-literal reads"))
(ok "4. every map kept its own source order" (= rdr-bad 0))

;; --- 5. the retired types ----------------------------------------------------
;; records.ss retired-desc-box: weak-eq, read wherever an instance's type is asked
;; about and written only when a type is REDEFINED. A mutex would sit on dispatch to
;; protect a write that happens a few times in a process, so it is COPY-ON-WRITE
;; instead — the writer copies and swaps the box, and a reader unboxes once and
;; walks a table nobody will mutate again.
;;
;; No hammer that waits for a crash. A rare-writer table cannot be made to fault on
;; demand, and a synthetic one would pass unfixed. What IS exact is the mechanism: a
;; snapshot taken before a write must still be the table it was. Revert the writer to
;; mutating in place and the first two checks fail immediately, with no timing
;; involved.
(printf "\n== 5. the table of retired types is copy-on-write ==\n")
(define (retire! d) (with-mutex rec-tbl-mu (retire-desc! d)))
(define (retired-under? d tag) (string=? (jrdesc-rtag d) tag))
(define desc-a (make-jrdesc "t.A" '()))
(define desc-b (make-jrdesc "t.B" '()))
(define rtag-a (retire! desc-a))
(define retired-snapshot (unbox retired-desc-box))
(define retired-snapshot-size (hashtable-size retired-snapshot))
(define rtag-b (retire! desc-b))
(ok "5. a write swaps the box instead of mutating in place"
    (not (eq? retired-snapshot (unbox retired-desc-box))))
(ok "5. a reader's snapshot is unaffected by the write"
    (and (= retired-snapshot-size (hashtable-size retired-snapshot))
         (not (hashtable-ref retired-snapshot desc-b #f))))
(ok "5. the new table carries both entries"
    (and (retired-under? desc-a rtag-a) (retired-under? desc-b rtag-b)
         (not (string=? rtag-a "t.A")) (not (string=? rtag-a rtag-b))))
;; the copy has to stay WEAK, or every type ever redefined would be pinned
(ok "5. the copy is still a weak table" (hashtable-weak? (unbox retired-desc-box)))
;; and concurrent readers must still see a consistent table while types are redefined
(define retired-bad 0)
(define retired-bad-mu (make-mutex))
(define retired-n 2000)
(define (desc-tag i) (string-append "t.T" (number->string i)))
(define descs
  (let loop ((i 0) (acc '()))
    (if (fx=? i retired-n) (list->vector (reverse acc)) (loop (fx+ i 1) (cons (make-jrdesc (desc-tag i) '()) acc)))))
(define rtags (make-vector retired-n #f))
(define (rtag-of? i got)
  (let ((want (desc-tag i)) (n (string-length got)))
    (and (fx>=? n (string-length want)) (string=? (substring got 0 (string-length want)) want))))
(ok "5. definers and dispatchers all finished"
    (run-threads 9
                 (lambda (t)
                   (if (fx=? t 0)
                       (let loop ((i 0))
                         (when (fx<? i retired-n)
                           (vector-set! rtags i (retire! (vector-ref descs i)))
                           (loop (fx+ i 1))))
                       (let loop ((r 0))
                         (when (fx<? r 80)
                           (let inner ((i 0))
                             (when (fx<? i retired-n)
                               (unless (rtag-of? i (jrdesc-rtag (vector-ref descs i)))
                                 (with-mutex retired-bad-mu (set! retired-bad (+ retired-bad 1))))
                               (inner (fx+ i 1))))
                           (loop (fx+ r 1))))))
                 120.0 "5. redefinition churn"))
(ok "5. no read ever returned another type's tag" (= retired-bad 0))
(ok "5. every descriptor has its own registry tag at the end"
    (let loop ((i 0))
      (cond ((fx=? i retired-n) #t)
            ((retired-under? (vector-ref descs i) (vector-ref rtags i)) (loop (fx+ i 1)))
            (else #f))))

;; --- 6. the multimethod tables ------------------------------------------------
;; defmethod writes the methods table and bumps a global epoch; dispatch reads it
;; and memoizes isa?-resolved values in a per-multifn cache that defmethod
;; invalidates with hashtable-clear!. All of it used to be unlocked. Two
;; properties, both of which failed before: every defmethod is still there at the
;; end (racing inserts drop entries), and the whole-table scan mm-find-isa does
;; never sees a FILL slot.
(printf "\n== 6. concurrent defmethod while dispatching ==\n")
(define mm-n 1500)
(define mm-sym (jolt-symbol "t6" "mm"))
(define mm-mf (jolt-defmulti-setup mm-sym (lambda (x) x)))
(define mm-err 0)
(define mm-err-mu (make-mutex))
;; A sentinel registered BEFORE the threads start, and never in a definer's key
;; range. mm-resolve finds it in the methods table directly and returns without
;; touching mm-find-isa — which matters because this gate loads rt.ss only, so
;; clojure.core's isa? is unbound and the isa? path would raise for reasons that
;; have nothing to do with what is under test. Resolving a key that a definer has
;; not written yet is exactly how that happened.
(define mm-sentinel -1)
(jolt-defmethod-setup mm-mf mm-sentinel (lambda (x) x))
(ok "6. definers and dispatchers all finished"
    (run-threads 8
                 (lambda (t)
                   (if (fx<? t 2)
                       ;; two definers, disjoint key ranges so neither overwrites
                       ;; the other's methods
                       (let loop ((i 0))
                         (when (fx<? i mm-n)
                           (jolt-defmethod-setup mm-mf (+ (* t mm-n) i) (lambda (x) x))
                           (loop (fx+ i 1))))
                       (let loop ((r 0))
                         (when (fx<? r 60)
                           (guard (e (#t (with-mutex mm-err-mu (set! mm-err (+ mm-err 1)))))
                             ;; the whole-table scan, concurrent with the inserts —
                             ;; unlocked this reads FILL slots and jolt-assoc gets
                             ;; a dispatch value of 0. (The isa? path is not driven
                             ;; here: this gate loads rt.ss only, so clojure.core's
                             ;; isa? / global-hierarchy are unbound. run-unit and
                             ;; the corpus cover isa? dispatch with the overlay up.)
                             (jolt-methods-setup mm-mf)
                             (mm-resolve mm-mf mm-sentinel))
                           (loop (fx+ r 1))))))
                 120.0 "6. defmethod churn"))
(ok "6. no dispatch raised" (= mm-err 0))
(ok "6. every defmethod survived"
    (let loop ((i 0) (missing 0))
      (if (fx=? i (* 2 mm-n))
          (= missing 0)
          (loop (fx+ i 1)
                (if (hashtable-ref (jolt-multifn-methods mm-mf) i #f) missing (+ missing 1))))))

;; --- 7. the protocol registry -------------------------------------------------
;; register-protocol-method builds type-registry's nested tables check-then-create
;; and bumps jolt-proto-epoch, and find-method-any-protocol walks
;; (hashtable-keys ti). The race is on a tag's FIRST registration — that is the
;; only moment two threads can both find no inner table and each make one, with
;; the second overwriting the first's protocol out of existence. So both definers
;; walk the SAME fresh tags in lockstep under different protocol names, making
;; every iteration a first registration for both of them. (An earlier version
;; raced two protocols onto one shared tag and passed unfixed: it had exactly two
;; contended instants in 1200 iterations.) Checked against the unfixed code: it
;; loses a protocol on 2 of 3 runs, the same rate scenario 1 reproduces at.
(printf "\n== 7. concurrent extend-type while resolving ==\n")
(define pr-n 1500)
(define pr-err 0)
(define pr-err-mu (make-mutex))
(define (pr-tag i) (string-append "t7.T" (number->string i)))
(ok "7. registrars and resolvers all finished"
    (run-threads 8
                 (lambda (t)
                   (if (fx<? t 2)
                       (let loop ((i 0))
                         (when (fx<? i pr-n)
                           (register-protocol-method (pr-tag i)
                                                     (string-append "P" (number->string t))
                                                     "m" (lambda (x) x))
                           (loop (fx+ i 1))))
                       (let loop ((r 0))
                         (when (fx<? r 400)
                           (guard (e (#t (with-mutex pr-err-mu (set! pr-err (+ pr-err 1)))))
                             ;; the whole-table scan over a type's protocols, while
                             ;; those protocols are being inserted
                             (find-method-any-protocol (pr-tag (fxmod r pr-n)) "m")
                             (find-method-any-protocol-arity (pr-tag (fxmod r pr-n)) "m" 1))
                           (loop (fx+ r 1))))))
                 120.0 "7. extend churn"))
(ok "7. no resolve raised" (= pr-err 0))
(ok "7. neither definer's protocol was lost on any type"
    (let loop ((i 0) (lost 0))
      (if (fx=? i pr-n)
          (= lost 0)
          (loop (fx+ i 1)
                (+ lost
                   (if (find-protocol-method (pr-tag i) "P0" "m") 0 1)
                   (if (find-protocol-method (pr-tag i) "P1" "m") 0 1))))))

;; --- 8. the class graph and its derived caches --------------------------------
;; jch-register-supers! read-modify-writes jvm-class-parents and invalidates two
;; memo caches with hashtable-clear!; jch-known? built its table by publishing an
;; EMPTY one and filling it afterwards, so a concurrent instance? read it mid-fill
;; and got a definitive #f for a class the graph does model.
(printf "\n== 8. concurrent class-graph registration while asking isa? ==\n")
(define jch-n 800)
(define jch-bad 0)
(define jch-bad-mu (make-mutex))
(define (jch-name i) (string-append "t8.C" (number->string i)))
(ok "8. registrars and askers all finished"
    (run-threads 8
                 (lambda (t)
                   (if (fx<? t 2)
                       (let loop ((i 0))
                         (when (fx<? i jch-n)
                           (jch-register-supers! (jch-name i) (list "t8.Base"))
                           (loop (fx+ i 1))))
                       ;; t8.Base is grafted by the very first registration, so
                       ;; once it is known it must STAY known — a half-built
                       ;; jch-known-cache is what made this flip back to #f.
                       ;;
                       ;; LATCHED on the first #t this thread sees, not asserted
                       ;; from a fixed round onward. Nothing makes a registrar
                       ;; have run by round 20: jch-known? builds its table on
                       ;; first call and caches it until a register invalidates
                       ;; it, so an asker that gets there first legitimately
                       ;; reads #f — and then keeps reading it off that cached
                       ;; table every round. That is the CI failure, and it is
                       ;; not the property. Latching still catches the bug this
                       ;; scenario is for, which publishes an EMPTY table over a
                       ;; complete one.
                       (let loop ((r 0) (seen? #f))
                         (when (fx<? r 200)
                           (let ((known? (jch-known? "t8.Base")))
                             (when (and seen? (not known?))
                               (with-mutex jch-bad-mu (set! jch-bad (+ jch-bad 1))))
                             (jch-closure (jch-name (fxmod r jch-n)))
                             (jch-tags (jch-name (fxmod r jch-n)))
                             (loop (fx+ r 1) (or seen? known?)))))))
                 120.0 "8. class-graph churn"))
(ok "8. a known class never read back as unknown" (= jch-bad 0))
(ok "8. every registration survived"
    (let loop ((i 0))
      (cond ((fx=? i jch-n) #t)
            ((member "t8.Base" (jch-direct-supers (jch-name i))) (loop (fx+ i 1)))
            (else #f))))
;; and the ancestry the caches serve is the CURRENT one, not a pre-clear leftover
(ok "8. the cached closure matches the live graph"
    (let loop ((i 0))
      (cond ((fx=? i jch-n) #t)
            ((member "t8.Base" (jch-closure (jch-name i))) (loop (fx+ i 1)))
            (else #f))))

;; --- 8b. the name tables, added to in place ----------------------------------
;; A register adds its names to the published name tables under jch-cache-mutex
;; instead of dropping them for a rebuild, and jch-known-exact?,
;; jch-registered-name and jch-fqn-of-simple probe those tables with no lock. A
;; name registered BEFORE the churn must answer on every probe, through every
;; table growth the registrars cause; and a registrar must read its own name
;; back at once (a miss that overlapped a write is re-read under the mutex,
;; class-hierarchy.ss jch-probe-names).
(printf "\n== 8b. name lookups while registrations grow the name tables ==\n")
(define t8b-pre 300)
(define t8b-n 4000)
(define (t8b-pre-name i) (string-append "t8b.pre-ns.P" (number->string i)))
(define (t8b-pre-jvm i) (string-append "t8b.pre_ns.P" (number->string i)))
(define (t8b-new-name t i)
  (string-append "t8b.new-ns.N" (number->string t) "x" (number->string i)))
(define (t8b-new-jvm t i)
  (string-append "t8b.new_ns.N" (number->string t) "x" (number->string i)))
(define (t8b-named? name jvm simple)
  (and (jch-known-exact? name)
       (equal? (jch-registered-name jvm) name)
       (equal? (jch-fqn-of-simple simple) name)))
(let loop ((i 0))
  (when (fx<? i t8b-pre)
    (jch-register-supers! (t8b-pre-name i) (list "java.lang.Object"))
    (loop (fx+ i 1))))
;; build and publish the three tables before the churn starts
(t8b-named? (t8b-pre-name 0) (t8b-pre-jvm 0) "P0")
(define t8b-bad 0)
(define t8b-bad-mu (make-mutex))
(define (t8b-bad!) (with-mutex t8b-bad-mu (set! t8b-bad (+ t8b-bad 1))))
(ok "8b. registrars and askers all finished"
    (run-threads 8
                 (lambda (t)
                   (if (fx<? t 2)
                       (let loop ((i 0))
                         (when (fx<? i t8b-n)
                           (jch-register-supers! (t8b-new-name t i) (list "java.lang.Object"))
                           (unless (t8b-named? (t8b-new-name t i) (t8b-new-jvm t i)
                                               (string-append "N" (number->string t) "x" (number->string i)))
                             (t8b-bad!))
                           (loop (fx+ i 1))))
                       (let loop ((r 0))
                         (when (fx<? r 20000)
                           (let ((i (fxmod (fx+ r t) t8b-pre)))
                             (unless (t8b-named? (t8b-pre-name i) (t8b-pre-jvm i)
                                                 (string-append "P" (number->string i)))
                               (t8b-bad!)))
                           (loop (fx+ r 1))))))
                 120.0 "8b. name-table churn"))
(ok "8b. a registered name answered on every probe" (= t8b-bad 0))

;; --- 8c. a register keeps the published name tables ----------------------------
;; A register used to drop all three name tables, so the next class-name probe
;; after every defrecord/deftype rebuilt them from the whole graph (the JDK model
;; included): about 3ms a record, paid by any code that names a class after
;; defining one. A register that only ADDS names updates them in place; only a
;; jch-set-supers! that drops a super can make a name unknown, and that one
;; still rebuilds.
(printf "\n== 8c. a register keeps the published name tables ==\n")
(define (t8c-tables)
  (jch-known-exact? "java.lang.Object")
  (jch-registered-name "t8c.x_y.Nope")
  (jch-fqn-of-simple "Object")
  (list jch-known-cache jch-jvm-name-cache jch-simple->fqn-cache))
(define t8c-before (t8c-tables))
(jch-register-supers! "t8c.a-ns.Rec" (list "java.lang.Object" "t8c.a-ns.IThing"))
(jch-register-leaf! "t8c.a-ns.Leaf" (list "java.lang.Object"))
(jch-set-supers! "t8c.a-ns.Rec" (list "java.lang.Object" "t8c.a-ns.IThing" "t8c.a-ns.IMore"))
(ok "8c. registers kept the three tables"
    (and (eq? (car t8c-before) jch-known-cache)
         (eq? (cadr t8c-before) jch-jvm-name-cache)
         (eq? (caddr t8c-before) jch-simple->fqn-cache)))
(ok "8c. the added names answer"
    (and (jch-known-exact? "t8c.a-ns.Rec") (jch-known-exact? "t8c.a-ns.IMore")
         (jch-known-exact? "t8c.a-ns.Leaf") (jch-known? "IThing")
         (equal? (jch-registered-name "t8c.a_ns.Rec") "t8c.a-ns.Rec")
         (equal? (jch-registered-name "t8c.a_ns.Leaf") "t8c.a-ns.Leaf")
         (equal? (jch-fqn-of-simple "IMore") "t8c.a-ns.IMore")))
;; ten classes sharing a simple name, registered in order: the first answers
(do ((i 0 (+ i 1))) ((= i 10))
  (jch-register-supers! (format "t8c.n~a.Dup" i) (list "java.lang.Object")))
;; dropping a super can unmodel a name, so that one rebuilds
(jch-set-supers! "t8c.a-ns.Rec" (list "java.lang.Object"))
(ok "8c. a super that only Rec named is gone after it is dropped"
    (not (jch-known-exact? "t8c.a-ns.IMore")))
;; first registered wins for a simple name, as the table's comment says
(jch-register-supers! "t8c.b-ns.Rec" (list "java.lang.Object"))
(ok "8c. a later class with the same simple name does not take it over"
    (and (equal? (jch-fqn-of-simple "Leaf") "t8c.a-ns.Leaf")
         ;; Rec's winner was picked before the drop above, and survives it
         (equal? (jch-fqn-of-simple "Rec") "t8c.a-ns.Rec")
         (equal? (jch-fqn-of-simple "Dup") "t8c.n0.Dup")))

;; --- 8d. a miss takes the mutex only when a write overlapped it -------------
;; A miss used to be re-read under jch-cache-mutex every time, so threads that
;; asked about names the graph does not model serialized on it (10x slower per
;; thread at four). Now a miss with no write in progress is final with no lock:
;; it answers while another thread holds the mutex. A miss that overlaps a write
;; (jch-name-seq odd) still waits for the mutex and then sees what was written.
(printf "\n== 8d. a miss takes the mutex only when a write overlapped it ==\n")
(t8c-tables)                            ; all three tables built and published
(define t8d-gate-mu (make-mutex))
(define t8d-gate (make-condition))
(define t8d-held? #f)
(define t8d-release? #f)
(fork-thread
 (lambda ()
   (with-mutex jch-cache-mutex
     (with-mutex t8d-gate-mu
       (set! t8d-held? #t)
       (condition-broadcast t8d-gate)
       (let w () (unless t8d-release? (condition-wait t8d-gate t8d-gate-mu) (w)))))))
(with-mutex t8d-gate-mu
  (let w () (unless t8d-held? (condition-wait t8d-gate t8d-gate-mu) (w))))
(define t8d-answers #f)
(ok "8d. misses answer while another thread holds the mutex"
    (run-threads 1
                 (lambda (_)
                   (set! t8d-answers
                         (list (jch-known? "t8d.no.Such") (jch-known-exact? "t8d.no.Such")
                               (jch-registered-name "t8d.no_such.X")
                               (jch-fqn-of-simple "T8dNoSuch"))))
                 10.0 "8d. a miss waited on the held mutex"))
(with-mutex t8d-gate-mu (set! t8d-release? #t) (condition-broadcast t8d-gate))
(ok "8d. and they were misses" (equal? t8d-answers '(#f #f #f "T8dNoSuch")))
(define t8d-late #f)
(ok "8d. a miss overlapping a write waits for it and sees the name"
    (with-mutex jch-cache-mutex
      (set! jch-name-seq (fx+ jch-name-seq 1))  ; a write in progress
      (let ((done #f) (mu (make-mutex)))
        (fork-thread (lambda ()
                       (let ((r (jch-known-exact? "t8d.late.Late")))
                         (with-mutex mu (set! t8d-late r) (set! done #t)))))
        (sleep (make-time 'time-duration 200000000 0))
        (let ((early (with-mutex mu done)))
          (jch-known-add! jch-known-cache "t8d.late.Late" '())
          (set! jch-name-seq (fx+ jch-name-seq 1))
          (not early)))))
(let w ((i 0))                          ; the waiter runs once the mutex is free
  (unless (or t8d-late (fx= i 100))
    (sleep (make-time 'time-duration 50000000 0)) (w (fx+ i 1))))
(ok "8d. the waiter read the name the write added" (eq? t8d-late #t))

;; --- 9. keyword interning ----------------------------------------------------
;; The worst one the audit found, and not because it corrupts anything: these are
;; STRONG hashtables, so the failure is a lost update, not a fault. But keyword
;; equality IS identity (values.ss jolt=2-base answers keywords with eq?, which is
;; what makes (:k m) a pointer compare), so a lost intern means two keyword-t for
;; one name and (= :foo :foo) false between the threads that made them. The hashes
;; still agree, since khash comes from ns/name — so a map lookup finds the right
;; bucket, fails the equality check, and answers nil for a key the map has.
;;
;; Asserted as a property, not as a crash: unfixed, 8 threads over 4000 fresh
;; names split 64 of them and (get {:kw-0 42} :kw-0) came back nil across a split.
(printf "\n== 9. concurrent interning of fresh keywords ==\n")
(define kw-threads 8)
(define kw-n 4000)
(define kw-res (make-vector kw-threads #f))
(ok "9. every thread finished interning"
    (run-threads kw-threads
                 (lambda (t)
                   (let loop ((i 0) (acc '()))
                     (if (fx=? i kw-n)
                         (vector-set! kw-res t (list->vector (reverse acc)))
                         (loop (fx+ i 1)
                               (cons (keyword #f (string-append "ts9-kw-" (number->string i)))
                                     acc)))))
                 60.0 "9. keyword interning"))
(define kw-split 0)
(let loop ((i 0))
  (when (fx<? i kw-n)
    (let ((k0 (vector-ref (vector-ref kw-res 0) i)))
      (let scan ((t 1))
        (cond ((fx=? t kw-threads) #f)
              ((not (eq? k0 (vector-ref (vector-ref kw-res t) i)))
               (set! kw-split (+ kw-split 1)))
              (else (scan (fx+ t 1))))))
    (loop (fx+ i 1))))
(ok "9. one object per keyword name across every thread" (= kw-split 0))
;; the consequence, stated directly: a map keyed by one thread's keyword must
;; answer another thread's keyword of the same name
(ok "9. a map keyed by one thread's keyword answers another thread's"
    (let loop ((i 0))
      (cond ((fx=? i kw-n) #t)
            ((let ((m (jolt-hash-map (vector-ref (vector-ref kw-res 0) i) 42)))
               (eqv? 42 (jolt-get m (vector-ref (vector-ref kw-res (fx- kw-threads 1)) i) jolt-nil)))
             (loop (fx+ i 1)))
            (else #f))))
;; namespaced keywords through the same concurrent race (including table doublings)
(define kw-ns-res (make-vector kw-threads #f))
(ok "9b. every thread finished interning namespaced keywords"
    (run-threads kw-threads
                 (lambda (t)
                   (let loop ((i 0) (acc '()))
                     (if (fx=? i kw-n)
                         (vector-set! kw-ns-res t (list->vector (reverse acc)))
                         (loop (fx+ i 1)
                               (cons (keyword (string-append "ts9-ns-" (number->string (fxmod i 32)))
                                              (string-append "k/" (number->string i)))
                                     acc)))))
                 60.0 "9b. namespaced keyword interning"))
(define kw-ns-split 0)
(let loop ((i 0))
  (when (fx<? i kw-n)
    (let ((k0 (vector-ref (vector-ref kw-ns-res 0) i)))
      (let scan ((t 1))
        (cond ((fx=? t kw-threads) #f)
              ((not (eq? k0 (vector-ref (vector-ref kw-ns-res t) i)))
               (set! kw-ns-split (+ kw-ns-split 1)))
              (else (scan (fx+ t 1))))))
    (loop (fx+ i 1))))
(ok "9b. one object per namespaced keyword across every thread" (= kw-ns-split 0))
(ok "9b. a map keyed by one thread's namespaced keyword answers another thread's"
    (let loop ((i 0))
      (cond ((fx=? i kw-n) #t)
            ((let ((m (jolt-hash-map (vector-ref (vector-ref kw-ns-res 0) i) 99)))
               (eqv? 99 (jolt-get m (vector-ref (vector-ref kw-ns-res (fx- kw-threads 1)) i) jolt-nil)))
             (loop (fx+ i 1)))
            (else #f))))
;; symbol name strings are pooled by the same check-then-set, for JVM-parity
;; string identity ((str sym) is compared by identity in core.logic)
(define sym-res (make-vector kw-threads #f))
(ok "9. every thread finished interning symbol names"
    (run-threads kw-threads
                 (lambda (t)
                   (let loop ((i 0) (acc '()))
                     (if (fx=? i kw-n)
                         (vector-set! sym-res t (list->vector (reverse acc)))
                         (loop (fx+ i 1)
                               (cons (symbol-t-name
                                      (jolt-symbol #f (string-append "ts9-sym-" (number->string i))))
                                     acc)))))
                 60.0 "9. symbol-string interning"))
(ok "9. one name string per symbol name across every thread"
    (let loop ((i 0))
      (cond ((fx=? i kw-n) #t)
            ((let ((s0 (vector-ref (vector-ref sym-res 0) i)))
               (let scan ((t 1))
                 (cond ((fx=? t kw-threads) #t)
                       ((eq? s0 (vector-ref (vector-ref sym-res t) i)) (scan (fx+ t 1)))
                       (else #f))))
             (loop (fx+ i 1)))
            (else #f))))

;; --- 10. the two registrations the BACK END emits ----------------------------
;; jolt-register-callsite! and jolt-register-source! are emitted into every
;; compiled namespace and run at load. That used to be single-threaded; namespaces
;; now load in parallel, so both run concurrently and both were read-modify-write.
;; Strong tables again, so the failure is lost updates: 297 of 48000 callsite
;; entries, and the source registry's 'ambiguous marker missed 3 of 400 times.
(printf "\n== 10. the back end's load-time registrations ==\n")
(define reg-threads 8)
(define reg-n 6000)
(ok "10. every registrar finished"
    (run-threads reg-threads
                 (lambda (t)
                   (let loop ((i 0))
                     (when (fx<? i reg-n)
                       (jolt-register-callsite!
                        (string-append "ts10.ns" (number->string t) "/f") i
                        (string-append "ts10-callee-" (number->string i)) #f)
                       (loop (fx+ i 1)))))
                 120.0 "10. callsite registration"))
(ok "10. no callsite registration was lost"
    (let loop ((t 0))
      (cond ((fx=? t reg-threads) #t)
            ((let inner ((i 0))
               (cond ((fx=? i reg-n) #t)
                     ((jolt-callsite-callees (string-append "ts10.ns" (number->string t) "/f") i)
                      (inner (fx+ i 1)))
                     (else #f)))
             (loop (fx+ t 1)))
            (else #f))))

;; The 'ambiguous marker exists so a trace is never MISATTRIBUTED: two defs whose
;; emitted procname collides must drop the ns/file:line rather than pick one. Both
;; registrars reading #f before either writes defeats exactly that.
(define amb-rounds 400)
(define amb-missed 0)
(let loop ((r 0))
  (when (fx<? r amb-rounds)
    (let ((nm (string-append "ts10-proc-" (number->string r))))
      (run-threads 2
                   (lambda (t)
                     (jolt-register-source! nm (string-append "ts10.ns" (number->string t))
                                            "f" "a.clj" 1))
                   30.0 "10. source registration")
      (unless (eq? (hashtable-ref source-registry nm #f) 'ambiguous)
        (set! amb-missed (+ amb-missed 1))))
    (loop (fx+ r 1))))
(ok "10. a colliding procname is always marked ambiguous" (= amb-missed 0))

;; --- 11. the two read-modify-writes the JVM synchronizes ----------------------
;; Everything above is a shared TABLE. These two are shared SLOTS, and they were
;; missed for that reason: nothing about them looks like a side table.
;;
;; Var.alterRoot and ARef.addWatch are both `synchronized` on the reference, so on
;; the JVM each is one step. jolt's read the slot, compute, and write it back with
;; nothing in between, so concurrent callers lose each other's work — and the comment
;; over jolt-alter-var-root said "atomically" while it did.
;;
;; The read paths are deliberately untouched. jolt-asj records the measurement that
;; rules out locking a var READ (70 -> 95 ns on the probe), and none of this needs it:
;; a lost update is a write racing a write.
(printf "\n== 11. alter-var-root and add-watch on one reference ==\n")

;; A dynamic var, because def-dynvar! is the shortest way to a cell with a root, and
;; the root is the slot under test either way.
(def-dynvar! "ts11" "*counter*" 0)
(define ts11-cell (var-cell-lookup "ts11" "*counter*"))
(define ts11-threads 8)
(define ts11-per 400)
(define (ts11-inc x) (+ x 1))
(ok "11. every alter-var-root thread finished"
    (run-threads ts11-threads
                 (lambda (t)
                   (let loop ((i 0))
                     (when (fx<? i ts11-per)
                       (jolt-alter-var-root ts11-cell ts11-inc)
                       (loop (fx+ i 1)))))
                 120.0 "11. concurrent alter-var-root"))
;; The whole check. Unsynchronized, two threads reading the same root and both writing
;; back read+1 lose one of the two increments.
(ok "11. alter-var-root loses no update"
    (= (var-cell-root ts11-cell) (* ts11-threads ts11-per)))

;; The same shape on an atom's watch list. add-watch conses onto the slot it just
;; read, so two registrations of DIFFERENT keys can leave only one behind — which is
;; the direction that matters: a watch that was installed and then vanished never
;; fires and nothing says so.
(define ts11-atom (jolt-atom-new 0))
(define ts11-keys 200)
(define (ts11-key t i) (keyword #f (string-append "w-" (number->string t) "-" (number->string i))))
(ok "11. every add-watch thread finished"
    (run-threads ts11-threads
                 (lambda (t)
                   (let loop ((i 0))
                     (when (fx<? i ts11-keys)
                       (jolt-add-watch ts11-atom (ts11-key t i) (lambda (k r o n) #f))
                       (loop (fx+ i 1)))))
                 120.0 "11. concurrent add-watch"))
(ok "11. add-watch on an atom keeps every watch"
    (= (length (jolt-atom-watches ts11-atom)) (* ts11-threads ts11-keys)))
;; And remove-watch is the same slot from the other side: every key goes away, and
;; nothing that was not asked for goes away with it.
(ok "11. every remove-watch thread finished"
    (run-threads ts11-threads
                 (lambda (t)
                   (let loop ((i 0))
                     (when (fx<? i ts11-keys)
                       (jolt-remove-watch ts11-atom (ts11-key t i))
                       (loop (fx+ i 1)))))
                 120.0 "11. concurrent remove-watch"))
(ok "11. remove-watch on an atom drains the list exactly"
    (null? (jolt-atom-watches ts11-atom)))

;; What must NOT have changed: a watch still fires, with the right old/new values, and
;; a validator still refuses. The lock is on the slot, not on the notify — Clojure runs
;; watches outside the lock too, and holding one across user code would let a watch
;; deadlock every other registration.
(define ts11-seen '())
(define ts11-w (jolt-atom-new 1))
(jolt-add-watch ts11-w (keyword #f "k") (lambda (k r o n) (set! ts11-seen (cons (cons o n) ts11-seen))))
(jolt-reset! ts11-w 2)
(jolt-swap! ts11-w ts11-inc)
(ok "11. a watch still fires with old and new" (equal? '((1 . 2) (2 . 3)) (reverse ts11-seen)))
(jolt-remove-watch ts11-w (keyword #f "k"))
(jolt-reset! ts11-w 9)
(ok "11. and stops firing once removed" (= 2 (length ts11-seen)))

;; --- 12. forcing a lazy cell: the claim, and what a state image leaves behind --
;; A lazy cell is claimed for forcing by a CAS on its lock field (seq.ss
;; force-claimed!): no mutex per cell, so the collector has nothing extra to
;; visit. Three things the protocol promises, checked with threads racing on the
;; same unforced cells:
;;   - a thunk runs ONCE however many threads reach the cell together;
;;   - a cell whose lock field holds something that is not this process's claim
;;     is still forcible -- a cell restored from an image written by a runtime
;;     that kept a mutex per cell arrives with a fresh mutex there, and one
;;     written mid-force arrives with the writer's token; both are stale;
;;   - the claim is released when the thunk raises, so the next forcer runs it.
(printf "\n== 12. forcing a lazy cell under racing threads ==\n")
(jolt-mark-mt!)
(define (ts12-count-cell counter)
  (cseq-lazy 0 (lambda () (set! counter (+ counter 1)) jolt-nil)))
(define ts12-runs 0)
(define ts12-cell (cseq-lazy 0 (lambda () (set! ts12-runs (+ ts12-runs 1)) (cseq-realized 1 jolt-nil))))
(ok "12. eight racing forcers finished"
    (run-threads 8 (lambda (i) (seq-more ts12-cell)) 30.0 "12. racing seq-more"))
(ok "12. the tail thunk ran exactly once" (= 1 ts12-runs))
(ok "12. and every reader sees the published tail" (= 1 (seq-first (seq-more ts12-cell))))
(ok "12. the claim is released after the run" (not (tail-claim? (cseq-tail ts12-cell))))
;; a claim left in the tail word by another process (a state image): its token is
;; not this process's, so it is put back and the tail runs, once
(define ts12-runs3 0)
(define ts12-foreign
  (make-cseq 0 (make-tail-claim (lambda () (set! ts12-runs3 (+ ts12-runs3 1)) (cseq-realized 3 jolt-nil))
                                'another-owner (list 'forcing))
             sk-cons jolt-nil))
(ok "12. a cell restored with another process's claim in its tail still forces"
    (run-threads 4 (lambda (i) (seq-more ts12-foreign)) 30.0 "12. foreign claim"))
(ok "12. ...once" (and (= 1 ts12-runs3) (= 3 (seq-first (seq-more ts12-foreign)))))
;; a raising thunk releases the claim
(define ts12-raises 0)
(define ts12-bad (cseq-lazy 0 (lambda () (set! ts12-raises (+ ts12-raises 1)) (error 'ts12 "boom"))))
(define (ts12-try) (guard (e (#t 'raised)) (seq-more ts12-bad)))
(ok "12. a raising tail thunk raises to its forcer" (eq? 'raised (ts12-try)))
(ok "12. and leaves no claim behind" (not (tail-claim? (cseq-tail ts12-bad))))
(ok "12. so the next forcer runs it again" (and (eq? 'raised (ts12-try)) (= 2 ts12-raises)))
;; the same for a lazy node
(define ts12-lruns 0)
(define ts12-node (jolt-make-lazy-seq (lambda () (set! ts12-lruns (+ ts12-lruns 1)) (cseq-realized 4 jolt-nil))))
(ok "12. eight racing forcers of a lazy node finished"
    (run-threads 8 (lambda (i) (force-lazyseq ts12-node)) 30.0 "12. racing force-lazyseq"))
(ok "12. its body ran exactly once" (and (= 1 ts12-lruns) (= 4 (seq-first (force-lazyseq ts12-node)))))
(ok "12. and its claim is released" (not (jolt-lazyseq-lock ts12-node)))

;; 13. The reader's mode switches are per-thread. rdr-data-read, which carries the edn
;; mode, rdr-scan-mode and rdr-suppress-pos were plain parameters, which Chez shares
;; across threads: an edn read on one thread put every other thread's reader
;; into edn mode for its duration, and a #$ interpolation dropped the positions
;; off the lists another thread was loading at that moment. The holder thread
;; sits inside its parameterize while this thread reads.
(define (ts13-as-edn thunk)
  (rdr-under (rdr-make-origin #f 0 #f #f #f #f) (lambda (tag form) form)
    (lambda () (parameterize ((rdr-suppress-pos #t) (rdr-scan-mode #t)) (thunk)))))
(define ts13-mu (make-mutex))
(define ts13-cv (make-condition))
(define ts13-state 'start)
(fork-thread
  (lambda ()
    (ts13-as-edn (lambda ()
      (with-mutex ts13-mu
        (set! ts13-state 'held)
        (condition-broadcast ts13-cv)
        (let wait () (unless (eq? ts13-state 'release) (condition-wait ts13-cv ts13-mu) (wait))))))))
(with-mutex ts13-mu
  (let wait () (unless (eq? ts13-state 'held) (condition-wait ts13-cv ts13-mu) (wait))))
(ok "13. another thread's edn-mode read leaves this thread's reader alone"
    (not (or (rdr-edn-mode) (rdr-scan-mode) (rdr-suppress-pos))))
(ok "13. ...so a list read here still carries its position"
    (let-values (((form j) (rdr-read-top "(f x)" 0 5)))
      (not (jolt-nil? (jolt-get (jolt-meta form) (keyword #f "line") jolt-nil)))))
(with-mutex ts13-mu (set! ts13-state 'release) (condition-broadcast ts13-cv))

;; 14. A linked var's root and its jv$ binding are ONE value (rt.ss
;; var-root-set!). The cell is written and then the value handed to the setter;
;; without the two writes being one critical section a writer racing a writer
;; of the same var interleaves into root=f2 / binding=f1 -- direct callers on
;; one fn, var-routed callers on the other, for good. The reader holds
;; var-linked-mu, so it sees a consistent pair when and only when the writers
;; hold it too.
(define ts14-binding 'init)
(define ts14-cell
  (def-var-linked! "thread-safety-test" "ts14" 'jv$thread-safety-test$ts14 'init
                   (lambda (v) (set! ts14-binding v)) #f))
(define ts14-mismatches
  (let* ((writers 3) (iters 30000)
         (done (make-mutex)) (cv (make-condition)) (left writers))
    (do ((t 0 (fx+ t 1))) ((fx=? t writers))
      (fork-thread
        (lambda ()
          (do ((i 0 (fx+ i 1))) ((fx=? i iters))
            (var-root-set! ts14-cell (cons t i)))
          (with-mutex done (set! left (fx- left 1)) (condition-broadcast cv)))))
    (let loop ((i 0) (bad 0))
      (if (fx=? i iters)
          (begin
            (with-mutex done
              (let wait () (unless (fx=? left 0) (condition-wait cv done) (wait))))
            bad)
          (loop (fx+ i 1)
                (if (with-mutex var-linked-mu
                      (eq? (var-cell-root ts14-cell) ts14-binding))
                    bad
                    (fx+ bad 1)))))))
(ok "14. a linked var's root and its binding are one value under concurrent writers"
    (fx=? ts14-mismatches 0))

;; 15. A thread jolt forks starts with nothing of what its creator was in the
;; middle of (scheme-adapter-runtime.ss sa-adopt-thread!): a future that an edn
;; :readers fn started reads in the default modes.
(define ts15-inherited
  (ts13-as-edn
    (lambda ()
      (jolt-future-deref
        (jolt-future-call (lambda () (or (rdr-edn-mode) (rdr-scan-mode))))))))
(ok "15. a thread jolt forks reads in the default modes" (not ts15-inherited))
;; ...and so for every parameter of the runtime that is not declared inherited, by
;; the fork itself (lazy-bridge.ss): each holds a mark while a bare fork-thread
;; runs, and the child must hold none of them.
(define ts15-marked
  (let* ((params (map car (unbox sa-fresh-parameters)))
         (olds (map (lambda (p) (p)) params))
         (mark (list 'creator))
         (mu (make-mutex)) (cv (make-condition)) (got 'unset))
    (with-interrupts-disabled
      (for-each (lambda (p) (p mark)) params)
      (fork-thread (lambda ()
                     (let ((v (length (filter (lambda (p) (eq? (p) mark)) params))))
                       (with-mutex mu (set! got v) (condition-broadcast cv)))))
      (for-each (lambda (p old) (p old)) params olds))
    (with-mutex mu (let wait () (when (eq? got 'unset) (condition-wait cv mu) (wait))))
    (cons got (length params))))
(ok "15. a bare fork-thread holds none of its creator's values"
    (and (eqv? 0 (car ts15-marked)) (fx>? (cdr ts15-marked) 50)))
;; ...nor the box of a fresh cell (sa-make-fresh-cell), where a write by one
;; thread would be seen by the other. All four write before any of them reads again.
(define ts15-cells
  (let ((p (sa-make-fresh-cell 'start)) (mu (make-mutex)) (cv (make-condition))
        (written 0) (got '()))
    (define (wait-for done?)
      (let wait () (unless (done?) (condition-wait cv mu) (wait))))
    (p 'creator)
    (do ((i 0 (fx+ i 1))) ((fx=? i 4))
      (fork-thread
        (lambda ()
          (let ((before (p)))
            (p i)
            (with-mutex mu
              (set! written (fx+ written 1)) (condition-broadcast cv)
              (wait-for (lambda () (fx=? written 4)))
              (set! got (cons (cons before (eqv? i (p))) got)) (condition-broadcast cv))))))
    (with-mutex mu (wait-for (lambda () (fx=? (length got) 4))))
    (cons (p) got)))
(ok "15. the box of a fresh cell is the thread's own"
    (equal? ts15-cells '(creator (start . #t) (start . #t) (start . #t) (start . #t))))

;; --- 16. collection metadata under concurrent with-meta / carry ---------------
;; A collection's meta lives in a slot of its own record (natives-meta.ss):
;; with-meta allocates a copy and a conj that carries meta forward copies the
;; slot, so no thread shares anything with another here. The property that has
;; to hold whatever the mechanism: every thread attaches meta to its own fresh
;; vectors and reads it back through a carry while every other thread does the
;; same, and no carry is ever LOST — a nil where the thread's own map was
;; expected. (This was the side-table's seqlock proof when collections read
;; that table; the side table still serves records, reifies and fns.)
(printf "\n== 16. collection metadata: carries under concurrent with-meta ==\n")
(define ts16-lost 0)
(define ts16-lost-mu (make-mutex))
(define ts16-done
  (run-threads 8
    (lambda (tid)
      (let ((m (jolt-hash-map (keyword #f "t") tid)) (lost 0))
        (let loop ((i 0))
          (when (fx<? i 40000)
            (let* ((v (jolt-with-meta (jolt-vector i tid) m))
                   (c (jolt-conj v i))            ; carries v's meta onto a fresh vector
                   (got (jolt-meta c)))
              (unless (eq? got m) (set! lost (fx+ lost 1))))
            (loop (fx+ i 1))))
        (with-mutex ts16-lost-mu (set! ts16-lost (+ ts16-lost lost)))))
    120 "16. 8 threads x 40k with-meta/conj/meta"))
(ok "16. no carry lost its meta to a racing writer" (and ts16-done (= ts16-lost 0)))
(ok "16. a value with no meta still reads nil after the churn"
    (jolt-nil? (jolt-meta (jolt-vector 1 2 3))))

;; --- 17. the class tables (host-static.ss) -----------------------------------
;; class-statics-tbl and class-ctors-tbl are read lock-free by every class
;; reference that misses a site cache, and written at run time from any thread:
;; a library registering classes, a lazy shim loading, every deftype. They used
;; to be written with no lock at all. Two threads inserting into one Chez
;; hashtable lose entries, so the property is that no registration is lost when
;; four threads register at once while four more resolve, and no lookup answers
;; another class's entry. Unlocked, the survival check fails on 3 of 3 runs.
(printf "\n== 17. the class tables under concurrent registration ==\n")
(class-statics-merge! "t17.pkg.Stat" (list (cons "a" 1)))
(class-statics-merge! "Stat" (list (cons "b" 2)))
(ok "17. the qualified and the short name share one member table"
    (let ((h (hashtable-ref class-statics-tbl "t17.pkg.Stat" #f)))
      (and (eq? h (hashtable-ref class-statics-tbl "Stat" #f))
           (eqv? 1 (hashtable-ref h "a" #f)) (eqv? 2 (hashtable-ref h "b" #f)))))
(define ts17-n 600)
(define ts17-bad 0)
(define ts17-bad-mu (make-mutex))
;; a distinct short name per class too: the statics table merges a class into
;; the table its short name already reaches
(define (ts17-name t i) (string-append "t17.W" (number->string t) "C" (number->string i)))
(ok "17. registering and resolving threads all finished"
    (run-threads 8
      (lambda (t)
        (if (fx<? t 4)
            (let loop ((i 0))
              (when (fx<? i ts17-n)
                (let ((nm (ts17-name t i)))
                  (class-ctor-set! nm (lambda () i))
                  (class-statics-merge! nm (list (cons "v" i))))
                (loop (fx+ i 1))))
            (let loop ((r 0))
              (when (fx<? r 20)
                (let inner ((i 0))
                  (when (fx<? i ts17-n)
                    (let* ((nm (ts17-name (fx- t 4) i))
                           (c (lookup-class class-ctors-tbl nm))
                           (h (lookup-class class-statics-tbl nm)))
                      (when (or (and c (not (eqv? i (c))))
                                (and h (not (eqv? i (hashtable-ref h "v" i)))))
                        (with-mutex ts17-bad-mu (set! ts17-bad (+ ts17-bad 1)))))
                    (inner (fx+ i 1))))
                (loop (fx+ r 1))))))
      120 "17. 4 registering x 4 resolving threads"))
(ok "17. no lookup answered another class's entry" (= ts17-bad 0))
(ok "17. every ctor and every statics registration survived"
    (let loop ((t 0) (i 0))
      (cond ((fx=? t 4) #t)
            ((fx=? i ts17-n) (loop (fx+ t 1) 0))
            ((let ((nm (ts17-name t i)))
               (and (hashtable-ref class-ctors-tbl nm #f)
                    (let ((h (hashtable-ref class-statics-tbl nm #f)))
                      (and h (eqv? i (hashtable-ref h "v" #f))))))
             (loop t (fx+ i 1)))
            (else #f))))
;; A thread an install namespace starts is not that provider registering.
(define ts17-child-mark
  (parameterize ((lib-loading-provider 'ts17-provider))
    (let ((mu (make-mutex)) (cv (make-condition)) (got 'unset))
      (fork-thread (lambda ()
                     (let ((v (lib-loading-provider)))
                       (with-mutex mu (set! got v) (condition-broadcast cv)))))
      (with-mutex mu (let wait () (when (eq? got 'unset) (condition-wait cv mu) (wait))))
      (list (lib-loading-provider) got))))
(ok "17. a forked thread does not inherit the provider mark"
    (equal? ts17-child-mark '(ts17-provider #f)))

;; --- 18. a Scanner's anchored engine (regex.ss regex-anchored-irx) ------------
;; skip tries its pattern at the position alone, with an engine built from the
;; pattern on first use and kept with it. Several threads with Scanners of their
;; own, and a new pattern object each round, fill what keeps the engines at once.
;; In a weak table no lock guards, 3 of 3 runs fail: the collector faults, or
;; threads walk a bucket chain that has become a cycle, no collection can finish
;; while they do, and only the gate's cap (cap.sh) ends the run.
(printf "\n== 18. Scanners skipping on several threads ==\n")
(define ts18-n 20000)
(define ts18-right 0)
(define ts18-mu (make-mutex))
;; one of 56 patterns, in an object of its own each time
(define (ts18-scan t i)
  (let* ((k (fx+ 1 (fxmod i 7)))
         (at (string-append "x" (number->string t)))
         (sc (host-new "Scanner" (string-append (substring "abcabca" 0 k) at " tail"))))
    (record-method-dispatch sc "skip"
      (jolt-list (jolt-regex (string-append "[a-c]{" (number->string k) "}" at))))
    (record-method-dispatch sc "next" jolt-nil)))
(ok "18. every thread finished its rounds"
    (run-threads 8
      (lambda (t)
        (let loop ((i 0) (right 0))
          (if (fx<? i ts18-n)
              (loop (fx+ i 1) (if (equal? "tail" (ts18-scan t i)) (fx+ right 1) right))
              (with-mutex ts18-mu (set! ts18-right (+ ts18-right right))))))
      120 "18. 8 threads x 20000 skips"))
(ok "18. each skip matched by its own pattern" (= ts18-right (* 8 ts18-n)))

;; --- 19. the times of ZipEntry objects (java/zip-entries.ss) ------------------
;; A ZipEntry's access and creation times are kept beside its record, in weak tables
;; every entry shares. Threads that only touch entries of their own still write those
;; tables together: without a lock the same collector fault and the same cycle follow.
(printf "\n== 19. ZipEntry times set on several threads ==\n")
(define ts19-n 40000)
(define ts19-right 0)
(define ts19-mu (make-mutex))
(define (ts19-call x name . args) (record-method-dispatch x name (list->jolt-list args)))
(define (ts19-times-kept? t i)
  (let ((e (host-new "java.util.zip.ZipEntry" "a"))
        (at (make-file-time (+ (* t 1000000) i))))
    (ts19-call e "setLastAccessTime" at)
    (ts19-call e "setCreationTime" at)
    (and (jolt= at (ts19-call e "getLastAccessTime"))
         (jolt= at (ts19-call e "getCreationTime")))))
(ok "19. every thread finished its rounds"
    (run-threads 8
      (lambda (t)
        (let loop ((i 0) (right 0))
          (if (fx<? i ts19-n)
              (loop (fx+ i 1) (if (ts19-times-kept? t i) (fx+ right 1) right))
              (with-mutex ts19-mu (set! ts19-right (+ ts19-right right))))))
      120 "19. 8 threads x 40000 entries"))
(ok "19. each entry kept the times it was given" (= ts19-right (* 8 ts19-n)))

;; --- 20. extend while other threads call -------------------------------------
;; A protocol call caches the implementation it finds under the registry's epoch, so
;; the epoch must move last, after every table it speaks for. Moved first, a call that
;; misses in between files the old implementation under the new epoch and nothing moves
;; it again: that receiver class answers with the old one for good.
(printf "\n== 20. extend while other threads call ==\n")
(define ex-n 20000)
(define ex-stop #f)
(define ex-stale 0)
(define (ex-call) (protocol-dispatch1 "ts20/P" "m" "abc"))
(make-protocol "ts20/P" jolt-nil)
(register-extension! "String" "ts20/P" "m" (lambda (x) -1))
(ok "20. every thread finished its rounds"
    (run-threads 4
      (lambda (t)
        (if (fx=? t 0)
            (let loop ((i 0))
              (cond ((fx=? i ex-n) (set! ex-stop #t))
                    (else
                     (register-extension! "String" "ts20/P" "m" (lambda (x) i))
                     (unless (eqv? (ex-call) i) (set! ex-stale (fx+ ex-stale 1)))
                     (loop (fx+ i 1)))))
            (let loop () (unless ex-stop (ex-call) (loop)))))
      120 "20. one thread extending, three calling"))
(ok "20. a call after an extend finds that extend's method" (fx=? ex-stale 0))

(printf "\nthread-safety-test: ~a checks, ~a failure(s)\n" total fails)
(if (= fails 0)
    (begin (printf "thread-safety-test: PASS — shared side-tables under concurrency\n") (exit 0))
    (exit 1))

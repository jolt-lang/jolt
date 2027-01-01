;; records-interop.ss — JVM-emulation taxonomy split out of records.ss: the
;; ex-info class accessors, the exception supertype hierarchy, and instance-check
;; / case-string (the (instance? Class x) decision table). Loaded right after
;; records.ss; instance-check forward-refs nothing in records.ss at load time.

;; jolt-ex-info-record predicate (defined in rt.ss).
(define (ex-info-map? v)
  (jolt-ex-info-record? v))
(define (ex-info-class v)
  (jolt-ex-info-record-class-name v))
;; Is `wanted` (simple name) `cls` or a supertype of it? The exception hierarchy
;; lives in the one class graph (class-hierarchy.ss) — resolve the simple name to
;; its graph key and ask jch-isa?, so exceptions and every other class share a
;; single source of truth (ExceptionInfo -> IExceptionInfo is a graph edge).
(define (exception-isa? cls wanted)
  (jch-isa? (jch-fqn-of-simple cls) wanted))

;; A raw Chez condition (an arity or type error Chez itself raised) carries no
;; jolt exception class. Operation sites throw typed jolt throwables
;; (ArityException, IllegalArgumentException, ClassCastException, etc.) before
;; Chez can raise; one that still escapes is classified into a typed throwable
;; at the catch boundary (host-faults.ss), so nothing below ever sees a bare
;; condition as a throwable.
;; instance-check: (type-sym val) — type/protocol membership. Host shims loaded
;; later (io, inst-time, natives-array, natives-queue, host-static-classes)
;; register an arm with register-instance-check-arm! instead of set!-wrapping
;; instance-check; an arm returns #t/#f to decide or 'pass to defer to the next.
;; Newest arm is checked first (matches the old outermost-wins set! order).
;; instance-check-base is the JVM taxonomy fallback when no arm decides.
(define instance-check-registry '())
(define (register-instance-check-arm! f)   ; f: (type-sym val) -> #t | #f | 'pass
  (set! instance-arms-epoch (fx+ instance-arms-epoch 1))
  (set! instance-check-registry (cons f instance-check-registry)))
;; Bumped by every instance-check AND class arm registration (host-class.ss): what
;; the arms answer for a value kind can only change when one is added, the class
;; graph moves, or the protocol registry does — instance-kind-epoch below sums the
;; three for the verdict memo.
(define instance-arms-epoch 0)
;; The one arm that runs LIBRARY code (__register-instance-check!, host-static-
;; classes.ss) — the memo below never caches what it says, and asks it live, at
;; its own place in the order. Registered through here so instance-check can find
;; its position.
(define instance-check-user-arm #f)
(define (register-instance-check-user-arm! f)
  (register-instance-check-arm! f)
  (set! instance-check-user-arm f))
;; The fns that arm asks, in registration order. Defined here, beside the memo
;; that reads it, not in the host file that registers the arm: Gambit includes
;; that file (host-vars.ss) after the seed prelude, and an instance? miss while
;; the prelude loads -- clojure.pprint compiling a format with a numeric param
;; -- died on the unbound name and silently dropped the def.
(define user-instance-checks '())
(define (user-instance-checks-empty?) (null? user-instance-checks))

;; Object / java.lang.Object is the root of the type hierarchy: every non-nil
;; value is an instance of Object; nil is not an instance of anything. This is
;; NOT an arm — instance-check decides it BEFORE the registry, so no arm can
;; answer the root type. An arm that models its own values (the java.time
;; value-semantics seam registers one through __register-instance-check!)
;; naturally answers a definitive false for any class its value's set does not
;; list, and the root rule — registered first, hence asked LAST — never got to
;; speak. That made (instance? Object <java.time value>) false and, through it,
;; (.cast Object v) throw: SCI's box-arg casts every interop argument to its
;; reflected parameter type and jolt reports every parameter as Object, so every
;; interpreted call passing such a value died in the cast (#985).
(define (root-object-type? ts)
  (let ((tn (cond ((symbol-t? ts) (symbol-t-name ts))
                  ((string? ts) ts)
                  (else #f))))
    (and tn (or (string=? tn "Object") (string=? tn "java.lang.Object")))))

;; Does a deftype/defrecord tagged TAG name TNAME as its own type or a protocol/
;; interface it implements? The cheap half of the record arm below (no class-graph
;; walk); type-implements-class? is memoized per (tag, name).
(define (jrec-declares-class? tag tname)
  (or (tag-names-class? tag tname)
      ;; a protocol/interface the type implements (defprotocol generates an
      ;; interface; (instance? SomeProtocol record) is true when the record
      ;; implements it — core.match dispatches on instance? IPatternCompile).
      (type-implements-class? tag tname)))
;; Does TNAME name the type tagged TAG itself? In full, or, for a bare name the
;; namespace it was written in maps to no class, by the type's simple name.
(define (tag-names-class? tag tname)
  (or (string=? tag tname)
      (let ((tl (string-length tag)) (nl (string-length tname)))
        (and (fx>? tl nl)
             (char=? (string-ref tag (fx- (fx- tl nl) 1)) #\.)
             (string=? (substring tag (fx- tl nl) tl) tname)
             (not (dotted-name? tname))))))
;; instance?'s no for a value whose class was REDEFINED after it was built: the
;; old class is not the new one (records.ss jrdesc-rtag), whatever the class
;; graph -- whose row for the name is the new definition's -- or an arm keyed
;; by the class name would say. Its own name spelled any way, the JVM's munged
;; one included.
(define (retired-own-class? tname val)
  (cond ((jrec-retired? val)
         (let ((tag (jrec-tag val)))
           (or (tag-names-class? tag tname)
               (string=? (jch-munge-segments tag) tname)
               (string=? (jch-munge-ns-part tag) tname))))
        ;; ...and a reify's protocol redefined after its site was laid out
        ;; (records-dispatch.ss reify-retired-protos)
        ((jreify? val)
         (let ((rs (if (unbox reify-retired-box) (reify-retired-protos val) '())))
           (and (pair? rs) (exists (lambda (p) (proto-class-match? p tname)) rs) #t)))
        (else #f)))

;; A yes that the value's OWN type gives — the record or reify declares the class —
;; is the JVM's answer whatever any arm would add, so instance-check takes it before
;; walking the arms. Every arm is a host shim modeling some other kind of value, and
;; each one ran on every instance? of a record or reify only to pass: core.logic asks
;; (instance? IVar lvar) and (instance? IConstraintId c) of every var and constraint
;; on every propagation step, and 23 arms cost ~500 ns of each ~700 ns question. A
;; proxy is excluded — its answer also consults the delegate (proxy.ss). A no still
;; walks the arms exactly as before, so nothing an arm decides can change.
(define (own-type-declares? tname val)
  (cond ((jrec? val)
         ;; memoized per type in its descriptor cache (retired when the class
         ;; graph or the protocol registry moves), keyed eq? on the name object:
         ;; the name is the interned symbol's string, the same object every call
         (let* ((t (vector-ref (jrdesc-ifc-of val) 8))
                (hit (hashtable-ref t tname 'none)))
           (if (eq? hit 'none)
               (let ((ans (and (jrec-declares-class? (jrec-rtag val) tname) #t)))
                 (jolt-with-mutex jrdesc-ifc-mutex (hashtable-set! t tname ans))
                 ans)
               hit)))
        ((and (jreify? val) (not (jreify-delegate val)))
         (reify-isa? val tname))
        (else #f)))
;; A reify's generated class and its ancestors. Keep both yes and no answers
;; per class name and graph epoch: a failed test can still reach live instance
;; checks, which must run for each value, but the ancestry walk is shared.
(define reify-class-isa-memo (make-weak-eq-hashtable))
(define (reify-class-isa? val tname)
  (let ((c (reify-class-name val)))
    (and c
         (let* ((epoch jch-graph-epoch)
                (inner (hashtable-ref reify-class-isa-memo c #f))
                (entry (and inner (hashtable-ref inner tname #f))))
           (if (and entry (fx= (car entry) epoch))
               (cdr entry)
               (let ((answer (jch-isa? c tname)))
                 (jolt-with-mutex jch-cache-mutex
                   (when (fx= epoch jch-graph-epoch)
                     (let ((t (or (hashtable-ref reify-class-isa-memo c #f)
                                  (let ((t (make-weak-eq-hashtable)))
                                    (memory-order-release)
                                    (hashtable-set! reify-class-isa-memo c t)
                                    t)))
                           (cell (cons epoch answer)))
                       (memory-order-release)
                       (hashtable-set! t tname cell))))
                 answer))))))

(define (instance-check-base type-sym val)
  ;; every arm passed on a type arg that is no class name: a var whose deftype
  ;; failed to load still holds its unbound marker, and the instance? macro sends
  ;; a class name it resolved straight here without jolt-class-arg's cast. Fail
  ;; the way that cast does, not with a record accessor's error.
  (unless (symbol-t? type-sym) (jolt-checkcast-fail type-sym "java.lang.Class"))
  (let ((tname (symbol-t-name type-sym)))
    (cond
      ((jrec? val)
       (let ((rtag (jrec-rtag val)))
         (or (jrec-declares-class? rtag tname)
             ;; the class graph: a declared interface's own ancestry answers too
             ;; (IPersistentMap is an Associative is an IPersistentCollection).
             (jch-isa? rtag tname))))
      ((jreify? val) (reify-isa? val tname))
      ((ex-info-map? val) (exception-isa? (ex-info-class val) tname))
      (else (case-string tname val)))))

;; Does a reify declaring PROTOS answer instance? for class name TNAME? Every
;; Clojure reify implements IObj/IMeta (it carries metadata), which a proxy does
;; not, so the answer for those two is 'reify (reify-isa? tells them apart);
;; otherwise one of its declared protocols/interfaces must name the class. A pure function of the
;; two, memoized per interned protocol list (make-reified-delegating) and then
;; eq? on the name object (the interned symbol's string, the same each call) — each
;; proto-class-match? munges both names, and a reify of seven protocols paid
;; that seven times per question.
(define reify-class-memo (make-weak-eq-hashtable))
(define (reify-declares-class? protos tname)
  (let* ((inner (hashtable-ref reify-class-memo protos #f))
         (hit (if inner (hashtable-ref inner tname 'none) 'none)))
    (if (not (eq? hit 'none))
        hit
        (let ((ans (or (and (memp (lambda (p) (proto-class-match? p tname)) protos) #t)
                       (and (member (jch-simple-name-for tname) '("IObj" "IMeta")) 'reify))))
          (jolt-with-mutex jch-cache-mutex
            (let ((t (or (hashtable-ref reify-class-memo protos #f)
                         (let ((t (make-weak-eq-hashtable)))
                           (hashtable-set! reify-class-memo protos t)
                           t))))
              (hashtable-set! t tname ans)))
          ans))))

;; ---- the verdict memo for the runtime's own value kinds -----------------------
;; A no from instance? walked every arm: ~23 host shims, each asked in turn, two of
;; them (the class-name arm and the value-host-tags arm) costing ~170 ns apiece,
;; then the JVM taxonomy — 500-700 ns to answer (instance? IVar 5), which
;; core.logic asks of every term it walks, and (instance? IConstraintId c) of
;; every constraint that does not implement it.
;;
;; For the runtime's own values the builtin arms' answer is a function of the
;; value's KIND and the class name: every builtin arm decides from type
;; predicates, the class graph and the protocol registry, never from what a value
;; holds, and (class x) for these kinds cannot be claimed by an arm at all
;; (host-class.ss class-arm-reject-fast-type!). The kinds, and the key each is
;; memoized under:
;;   - a record: its descriptor (a redefinition is a new descriptor)
;;   - a plain reify: its site's method layout, shared by every instance of
;;     the site. Different generated classes can declare the same protocol list.
;;   - a scalar, collection or seq: its class name — the fast path's own string
;;     constant for that class, so one object per class
;;   - a reference or deferred value (atom, var, ref, volatile, delay, promise,
;;     future, agent): its class name, from ref-kind-key below. Their classes
;;     come from class arms, not the (class x) fast path, so a library class arm
;;     is refused for these too (host-class.ss ref-kind-probes)
;;   - a transient: its class name, one string per class
;;   - a throwable: its class name, as one string per name (throwable-kind-key)
;; A proxy is excluded: its answer consults the delegate.
;;
;; The LIBRARY arm is never memoized. The chain is split at it: the builtin arms
;; ahead of it, then it (asked live, every time), then the arms after it and the
;; taxonomy — the same order, and so the same answer, as the walk. The verdict is
;; stamped with instance-kind-epoch, read BEFORE it is computed so a racing
;; registration can only understamp.
;; A transient's class, which the class arm answers too (host-static-classes.ss).
(define (transient-class-name x)
  (case (jolt-transient-shape x)
    ((vec) "clojure.lang.PersistentVector$TransientVector")
    ;; a transient over an array-mode map carries its insertion order
    ((map) (if (jolt-transient-array-map? x)
               "clojure.lang.PersistentArrayMap$TransientArrayMap"
               "clojure.lang.PersistentHashMap$TransientHashMap"))
    ((set) "clojure.lang.PersistentHashSet$TransientHashSet")
    (else "clojure.lang.ATransientCollection")))
;; The memo is keyed by eq, and a throwable's class name is nearly always one of
;; a few literals; one built at run time or read back from an image is an equal
;; string of its own. throwable-kind-names holds one string per name, and
;; throwable-kind-keys finds it from the string a throwable carries without
;; hashing the characters. Read unlocked, written under the memo's lock.
(define throwable-kind-names (make-hashtable string-hash string=?))
(define throwable-kind-keys (make-weak-eq-hashtable))
(define (throwable-kind-key val)
  (let ((cn (jolt-ex-info-record-class-name val)))
    (and (string? cn)
         (or (hashtable-ref throwable-kind-keys cn #f)
             (jolt-with-mutex instance-kind-mu
               (let ((key (or (hashtable-ref throwable-kind-names cn #f)
                              ;; a copy: an entry must not hold its own weak key
                              (let ((key (string-copy cn)))
                                (hashtable-set! throwable-kind-names key key)
                                key))))
                 (hashtable-set! throwable-kind-keys cn key)
                 key))))))
(define (instance-kind-key val)
  (cond ((jrec? val) (jrec-desc val))
        ;; Protocol retirement has its own verdict path (retired-own-class?).
        ((jreify? val) (and (not (jreify-delegate val))
                            (or (not (unbox reify-retired-box)) (null? (reify-retired-protos val)))
                            (car (jreify-methods val))))
        ((jolt-transient? val) (transient-class-name val))
        ((class-fast-name val))
        ((jolt-ex-info-record? val) (throwable-kind-key val))
        ((ref-kind-key val))
        (else (instance-kind-extra-key val))))
;; Arrays and a bare (Object.) live in Chez-only files that load after this one,
;; so natives-array.ss keys them through this hook: a primitive array by its
;; element kind (a symbol), a bare Object by one shared key. Every builtin arm
;; decides for them from the kind alone. Without a key each miss walked every
;; arm and the taxonomy, 0.65-0.94 us and 128 B (#2175). A reference array has
;; no key (its component class name is a string, which could be the very object
;; another kind is keyed by) but is still one of the extra kinds no library
;; check is asked about.
(define instance-kind-extra-key (lambda (x) #f))
(define instance-kind-extra? (lambda (x) #f))
(define instance-kind-extra-probes (lambda () '()))
(define (set-instance-kind-extra! key-fn kind? probes)
  (set! instance-kind-extra-probes probes)
  (set! instance-kind-extra-key key-fn)
  (set! instance-kind-extra? kind?))
;; A value no library's instance check is asked about. A library models its
;; classes with tagged tables, records or reifies; none makes a number, a
;; string, a character, a boolean, nil, a persistent collection, a seq, an array
;; or a bare Object an instance of a class it defines, just as no library class
;; arm may claim one (host-class.ss class-fast-value?, register-class-arm-
;; checked!). Asking anyway cost every instance? miss on such a value a call into
;; library code once any library had registered a check (jolt.socket, jolt.time,
;; core.async): ~0.4 us and 32 B where the site cache answers in ~10 ns (#2175).
;; Keywords and symbols still reach the checks: a library may use one as a
;; token of its class, and the seam's contract lets it claim one.
;; A library can also claim an individual transient (smoke.sh). Cache only
;; the builtin verdict for these once a library has registered a check.
(define (library-instance-exempt? val)
  (or (and (class-fast-value? val) (not (keyword? val)) (not (symbol-t? val)))
      (instance-kind-extra? val)))
;; Without a key every (instance? IRef an-atom) walked the arms and the taxonomy,
;; 20-45x a record's check (#1299). future / promise / agent / delay live in
;; java/concurrency.ss, which loads long after this file and is no part of the
;; Gambit host, so it keys its own four through the hook, and hands over a probe
;; of each for host-class.ss ref-kind-probes.
(define ref-kind-extra-hook #f)
(define ref-kind-extra-probes (lambda () '()))
(define (set-ref-kind-extra-hook! key-fn probes)
  (set! ref-kind-extra-probes probes)
  (set! ref-kind-extra-hook key-fn))
(define (ref-kind-key x)
  (cond ((jolt-atom? x) "clojure.lang.Atom")
        ((var-cell? x) "clojure.lang.Var")
        ((jolt-ref? x) "clojure.lang.Ref")
        ((jvol? x) "clojure.lang.Volatile")
        (ref-kind-extra-hook (ref-kind-extra-hook x))
        (else #f)))
(define (instance-kind-epoch)
  (fx+ instance-arms-epoch (fx+ jch-graph-epoch jolt-proto-epoch)))
(define instance-kind-memo (make-weak-eq-hashtable))
(define instance-kind-mu (make-mutex))
;; Walk arms from RS until STOP (exclusive); 'pass when none decided.
(define (instance-arms-until rs stop ts val)
  (let loop ((rs rs))
    (cond ((or (null? rs) (eq? (car rs) stop)) 'pass)
          (else (let ((r ((car rs) ts val)))
                  (if (eq? r 'pass) (loop (cdr rs)) r))))))
;; #(epoch before after): BEFORE is the builtin arms ahead of the library arm
;; (#t/#f, or 'pass); AFTER the rest of the chain and the taxonomy, consulted only
;; when neither BEFORE nor the library arm decided.
(define (instance-kind-verdict ts val)
  (let* ((epoch (let ((e (instance-kind-epoch))) (epoch-read-fence) e))
         (user instance-check-user-arm)
         (before (instance-arms-until instance-check-registry user ts val))
         (after (if (eq? before 'pass)
                    (let ((tail (memq user instance-check-registry)))
                      (let ((r (instance-arms-until (if tail (cdr tail) '()) #f ts val)))
                        (if (eq? r 'pass) (instance-check-base ts val) r)))
                    before)))
    (vector epoch before after)))
(define (instance-kind-entry key tname ts val)
  (let* ((inner (hashtable-ref instance-kind-memo key #f))
         (e (and inner (hashtable-ref inner tname #f))))
    (if (and e (fx= (vector-ref e 0) (instance-kind-epoch)))
        e
        (let ((fresh (instance-kind-verdict ts val)))
          (jolt-with-mutex instance-kind-mu
            (let ((t (or (hashtable-ref instance-kind-memo key #f)
                         (let ((t (make-weak-eq-hashtable)))
                           (hashtable-set! instance-kind-memo key t)
                           t))))
              (hashtable-set! t tname fresh)))
          fresh))))
(define (instance-check-kind key tname ts val)
  (let* ((e (instance-kind-entry key tname ts val))
         (before (vector-ref e 1)))
    (if (not (eq? before 'pass))
        before
        (let ((r (if (and instance-check-user-arm (not (library-instance-exempt? val)))
                     (instance-check-user-arm ts val)
                     'pass)))
          (if (eq? r 'pass) (vector-ref e 2) r)))))

;; ---- the (instance? T x) call site's inline cache -----------------------------
;; The back end gives each 2-argument (instance-check T x) call a site object
;; (backend_scheme.clj emit-invoke). Its state is replaced whole so a racing
;; reader sees one consistent snapshot:
;;   - t: the type argument last seen, compared by identity. For a literal (a
;;     protocol key, a quoted class name) it is the same object every call; for a
;;     deftype it is the type's ctor value, which a redefinition replaces — a new
;;     object, so the site re-normalizes.
;;   - ts/tname: t normalized exactly as instance-check normalizes it.
;;   - kind/answer: the first receiver kind and its answer.
;;   - epoch/others: the current generation and an alist of up to fifteen other
;;     kinds at this site. Edamame tests numbers, symbols, keywords, vectors and
;;     seqs at the same sites in parse-next. A single entry made each kind evict
;;     the previous one, so mixed forms repeatedly rebuilt the cache. Malli
;;     also checks a dozen distinct reify sites against the same protocol.
;; A monomorphic hit still takes two eq?s and a fixnum compare. Once full, the
;; site keeps its entries and answers other kinds via the existing memo without
;; allocating another state. An answer is cached only when the LIBRARY arm cannot
;; have changed it: the value's own type declared the class, or the builtin arms
;; ahead of it decided, or no library arm is registered, or the value is one no
;; library check is asked about (library-instance-exempt?) — and a library arm
;; registering bumps instance-arms-epoch (host-static-classes.ss), retiring an
;; answer cached before it existed. Anything else takes the full path.
(define (instance-type-arg t)
  (let ((t (if (jclass? t) (jclass-name t) t)))
    (if (and (string? t)
             (or (fx= 0 (string-length t)) (not (char=? (string-ref t 0) #\[))))
        (jolt-symbol #f t)
        t)))
(define (jolt-instance-site-make) (vector #f))
;; Is T the type argument the state was built for? A quoted class name may be a
;; fresh symbol per evaluation, but its name and ns are the intern pool's strings,
;; so two spellings of one name compare eq? on both.
(define (instance-site-same-t? t st-t)
  (or (eq? t st-t)
      (and (symbol-t? t) (symbol-t? st-t)
           (eq? (symbol-t-name t) (symbol-t-name st-t))
           (eq? (symbol-t-ns t) (symbol-t-ns st-t)))))
(define (retired-class-arg? t) (and (jclass? t) (jclass-retired? t)))
(define (retired-class-instance? t val)
  (and (jrec-retired? val) (eq? t (jolt-retired-class-token (jrec-desc val)))))
(define (jolt-instance-site site t val)
  (let ((st (vector-ref site 0))
        (k (instance-kind-key val)))
    (if (and st k (instance-site-same-t? t (vector-ref st 0))
             (fx=? (vector-ref st 5) (instance-kind-epoch)))
        (cond ((eq? k (vector-ref st 3)) (vector-ref st 4))
              ((assq k (vector-ref st 6)) => cdr)
              (else (instance-site-miss site st t val k)))
        (instance-site-miss site st t val k))))
(define (instance-site-miss site st t val k)
  (let* ((same-t (and st (instance-site-same-t? t (vector-ref st 0))))
         (ts (if same-t (vector-ref st 1) (instance-type-arg t)))
         (tname (if same-t (vector-ref st 2) (and (symbol-t? ts) (symbol-t-name ts))))
         (epoch (let ((e (instance-kind-epoch))) (epoch-read-fence) e))
         ;; a retired class's answer is a function of the token and the
         ;; receiver's descriptor alone, so it caches like any other
         (ans (cond ((and k (retired-class-arg? t)) (retired-class-instance? t val))
                    ((or (not k) (not tname)) 'uncached)
                    ;; everything but nil is an Object, ahead of every arm, as
                    ;; instance-check answers it: a function of the kind alone
                    ((root-object-type? ts) (not (jolt-nil? val)))
                    ((retired-own-class? tname val) #f)
                    ((own-type-declares? tname val) #t)
                    (else
                     (let* ((e (instance-kind-entry k tname ts val))
                            (before (vector-ref e 1)))
                       (cond ((not (eq? before 'pass)) (if before #t #f))
                             ((or (user-instance-checks-empty?) (library-instance-exempt? val))
                              (if (vector-ref e 2) #t #f))
                             (else 'uncached)))))))
    ;; each entry is published behind a release: on a weakly ordered machine
    ;; (ARM64) another thread could otherwise see the new entry before its slots
    (if (eq? ans 'uncached)
        (begin
          (unless same-t (memory-order-release) (vector-set! site 0 (vector t ts tname #f #f -1 '())))
          (if (instance-check ts val) #t #f))
        (begin
          (if (and same-t (fx=? epoch (vector-ref st 5)))
              (let ((others (vector-ref st 6)))
                (when (fx<? (length others) 15)
                  (let ((next (vector t ts tname (vector-ref st 3) (vector-ref st 4)
                                      epoch (cons (cons k ans) others))))
                    (memory-order-release)
                    (vector-set! site 0 next))))
              (let ((next (vector t ts tname k ans epoch '())))
                (memory-order-release)
                (vector-set! site 0 next)))
          ans))))

;; The plain walk, which the memo must always agree with (the dispatch-caches
;; unit rows compare the two).
(define (instance-check-walk ts val)
  (let loop ((rs instance-check-registry))
    (if (or (null? rs) (and (symbol-t? ts) (retired-own-class? (symbol-t-name ts) val)))
        (instance-check-base ts val)
        (let ((r ((car rs) ts val)))
          (if (eq? r 'pass) (loop (cdr rs)) r)))))

(define (instance-check type-sym0 val)
  ;; a Class value as the type arg (instance? (class x) y) -> use its name string
  (let ((ts (instance-type-arg type-sym0)))
    (cond
      ;; a redefined type's OLD class (class-model.ss jolt-retired-class-token)
      ;; holds exactly the instances built before the redefinition
      ((retired-class-arg? type-sym0) (retired-class-instance? type-sym0 val))
      ((root-object-type? ts) (not (jolt-nil? val)))
      ((and (symbol-t? ts) (retired-own-class? (symbol-t-name ts) val)) #f)
      ((and (symbol-t? ts) (own-type-declares? (symbol-t-name ts) val)) #t)
      ((and (symbol-t? ts) (instance-kind-key val))
       => (lambda (key) (instance-check-kind key (symbol-t-name ts) ts val)))
      ;; What is left is a host object, and no deftype's: that is a final class, whose
      ;; instances are records and had a key. Every arm would be asked to say so.
      ((and (symbol-t? ts) (deftype-tag-of-name (symbol-t-name ts))) #f)
      (else (instance-check-walk ts val)))))
(define (case-string tname val)
  (cond
    ((member tname '("Number" "java.lang.Number")) (or (number? val) (jfloat? val)))
    ;; long-range only (the printer's N-suffix boundary, not the 61-bit fixnum
    ;; range — Long/MAX_VALUE is a Chez bignum but a JVM Long): beyond it a
    ;; value is the JVM's BigInt, which is not a Long (issue #627) and answers
    ;; through its BigInt/BigInteger tags instead.
    ((member tname '("Long" "java.lang.Long" "Integer" "java.lang.Integer"))
     (and (number? val) (exact? val) (integer? val) (not (jolt-bigint-print? val))))
    ((member tname '("Double" "java.lang.Double")) (flonum? val))
    ((member tname '("Float" "java.lang.Float")) (jfloat? val))
    ((member tname '("Ratio" "clojure.lang.Ratio")) (and (number? val) (exact? val) (rational? val) (not (integer? val))))
    ((member tname '("String" "java.lang.String" "CharSequence" "java.lang.CharSequence")) (string? val))
    ((member tname '("Boolean" "java.lang.Boolean")) (boolean? val))
    ((member tname '("Character" "java.lang.Character")) (or (char? val) (jsurr? val)))
    ((member tname '("Keyword" "clojure.lang.Keyword")) (keyword? val))
    ((member tname '("Symbol" "clojure.lang.Symbol")) (jolt-symbol? val))
    ((member tname '("Atom" "clojure.lang.Atom")) (jolt-atom? val))
    ((member tname '("IFn" "clojure.lang.IFn" "Fn" "clojure.lang.Fn")) (procedure? val))
    ((member tname '("Pattern" "java.util.regex.Pattern")) (regex-t? val))
    ((member tname '("Matcher" "java.util.regex.Matcher"
                     "MatchResult" "java.util.regex.MatchResult"))
     (matcher-t? val))
    ((member tname '("URI" "java.net.URI"))
     (and (jhost? val) (string=? (jhost-tag val) "uri")))
    ((member tname '("File" "java.io.File")) (jfile? val))
    ((member tname '("UUID" "java.util.UUID")) (juuid? val))
    (else #f)))

;; str of a record uses a custom (Object toString) impl if the type defines one
;; (deftype with no default toString relies on this); otherwise the map form
;; without the leading # (Clojure's record .toString). converters.ss loads before
;; records.ss, so this set! sees the registry — forward refs resolve at call time.

(def-var! "clojure.core" "instance-check" instance-check)

;; instance? is Class.isInstance on the JVM: its type argument is cast to Class
;; first, so anything else -- a protocol's map, a keyword, a string, a quoted
;; symbol -- is the JDK's ClassCastException, and nil the NullPointerException of
;; calling isInstance on it, whatever the value. The instance? macro hands every
;; type argument it does not know to be a class through here (a class name it
;; resolved itself goes straight to instance-check). jolt's own class values: a
;; Class token, and a deftype/defrecord's type token.
(define (jolt-class-arg t)
  (cond ((jclass? t) t)
        ((jolt-nil? t)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"java.lang.Class.isInstance(Object)\" because \"c\" is null"))
        (else (jolt-checkcast-fail t "java.lang.Class"))))
(def-var! "jolt.host" "class-arg" jolt-class-arg)
;; instance? taken as a value ((partial instance? C)) or called through its var
;; (post-prelude.ss): the same cast, then the test
(define (jolt-instance-of t x) (instance-check (jolt-class-arg t) x))
(def-var! "jolt.host" "instance-of" jolt-instance-of)

;; ---- argument casts: the two ClassCastException wordings ---------------------
;; A host method's parameter refuses an argument of another class in one of two
;; wordings on the JVM, and the COMPILER picks which, not the method. A call it
;; resolved (it knew the receiver's class) casts each argument with a checkcast,
;; whose message names both classes and their modules; a call it could not
;; resolve goes through the Reflector, whose Class.cast says "Cannot cast X to
;; Y". jolt splits the same way: for a resolved call the back end emits
;; jolt-checkcast on each argument whose parameter is registered below
;; (backend_scheme/interop.clj cast-args), so a method's own argument check is
;; reached only by an unresolved call and fails with jolt-reflect-cast-fail. A
;; method that casts INSIDE its body (Keyword.compareTo(Object)) raises the
;; checkcast wording whatever the call, with jolt-checkcast-fail.
;; The module and loader a JDK class lives in (JDK 21), by package: most of
;; java.* and javax.crypto/net/security are java.base, the rest name their own
;; module, and java.sql and java.net.http load through the platform loader. A
;; class outside the JDK is in the unnamed module of the app loader.
(define jvm-package-modules
  '(("java.sql." "java.sql" . "platform") ("javax.sql." "java.sql" . "platform")
    ("java.net.http." "java.net.http" . "platform")
    ("java.util.logging." "java.logging" . "bootstrap")
    ("java.util.prefs." "java.prefs" . "bootstrap")
    ("java.lang.management." "java.management" . "bootstrap")
    ("java.awt." "java.desktop" . "bootstrap") ("java.beans." "java.desktop" . "bootstrap")
    ("javax.swing." "java.desktop" . "bootstrap")
    ("java.rmi." "java.rmi" . "bootstrap") ("javax.naming." "java.naming" . "bootstrap")
    ("javax.xml." "java.xml" . "bootstrap")
    ("javax.crypto." "java.base" . "bootstrap") ("javax.net." "java.base" . "bootstrap")
    ("javax.security." "java.base" . "bootstrap")
    ("java." "java.base" . "bootstrap") ("[" "java.base" . "bootstrap")))
(define (jvm-class-module n)
  (let loop ((ms jvm-package-modules))
    (cond ((null? ms) "unnamed module of loader 'app'")
          ((let ((p (caar ms)))
             (and (fx>? (string-length n) (string-length p))
                  (string=? (substring n 0 (string-length p)) p)))
           (string-append "module " (cadar ms) " of loader '" (cddar ms) "'"))
          (else (loop (cdr ms))))))
(define (jvm-checkcast-message from to)
  (let ((fm (jvm-class-module from)) (tm (jvm-class-module to)))
    (string-append
     "class " from " cannot be cast to class " to " ("
     (if (string=? fm tm)
         (string-append from " and " to " are in " fm)
         (string-append from " is in " fm "; " to " is in " tm))
     ")")))
(define (jolt-cast-class-name x)
  (let ((n (guard (e (#t #f)) (jolt-class-name x)))) (if (string? n) n "java.lang.Object")))
(define (jolt-cast-class-label x) ; as a message spells it (jolt-class-label)
  (let ((n (guard (e (#t #f)) (jolt-class-label x)))) (if (string? n) n "java.lang.Object")))
(define (jvm-cast-fail-named from to)
  (throw-jvm 'ClassCastException (jvm-checkcast-message from to)))
(define (throw-no-ctor fqn)
  (throw-jvm 'IllegalArgumentException (string-append "No matching ctor found for class " fqn)))
(define (jolt-checkcast-fail x to)
  (throw-jvm 'ClassCastException (jvm-checkcast-message (jolt-cast-class-label x) to)))
(define (jolt-reflect-cast-fail x to . npe)
  (if (and (pair? npe) (jolt-nil? x))
      (throw-jvm 'NullPointerException (car npe))
      (throw-jvm 'ClassCastException
                 (string-append "Cannot cast " (jolt-cast-class-label x) " to " to))))
;; ...and the NullPointerException a nil argument gets instead: Class.cast lets
;; nil through, so it is the method body that fails, in the JDK's helpful-NPE
;; words (JDK 21). The compareTo of each Comparable here reads a field of its
;; argument, or calls a method on it, under the parameter's name.
(define (jolt-compare-to-npe to)
  (cond ((string=? to "java.lang.Long") "Cannot read field \"value\" because \"anotherLong\" is null")
        ((string=? to "java.lang.Double") "Cannot read field \"value\" because \"anotherDouble\" is null")
        ((string=? to "java.lang.Float") "Cannot read field \"value\" because \"anotherFloat\" is null")
        ((string=? to "java.lang.String") "Cannot read field \"value\" because \"anotherString\" is null")
        ((string=? to "java.lang.Character") "Cannot read field \"value\" because \"anotherCharacter\" is null")
        ((string=? to "java.lang.Boolean") "Cannot read field \"value\" because \"b\" is null")
        ((string=? to "java.util.UUID") "Cannot read field \"mostSigBits\" because \"val\" is null")
        ((string=? to "java.io.File") "Cannot invoke \"java.io.File.getPath()\" because \"f2\" is null")
        ((string=? to "java.net.URI") "Cannot read field \"scheme\" because \"that\" is null")
        (else jolt-nil)))
;; compareTo's refusal of an argument of another class, or of nil
(define (jolt-compare-to-fail x to)
  (jolt-reflect-cast-fail x to (jolt-compare-to-npe to)))
;; The cast to an array parameter of primitives or of Object, emitted with the element KIND
;; (backend_scheme/interop.clj). natives-array.ss puts one here that asks the array its kind,
;; which answers before the class name is built; a host with no arrays keeps this one.
(define jolt-checkcast-kind (lambda (kind to x) (jolt-checkcast to x)))
(define (jolt-checkcast to x)
  (if (or (jolt-nil? x)
          (if (and (fx>? (string-length to) 0) (char=? (string-ref to 0) #\[))
              (jvm-array-assignable? (jolt-cast-class-name x) to)
              (instance-check to x))
          ;; Clojure 1.12 adapts an IFn argument to a functional-interface
          ;; parameter at a resolved call (records-dispatch.ss rd-ifn?)
          (and (sig-fi-interface? to) (rd-ifn? x)))
      x
      (jolt-checkcast-fail x to)))
;; A functional interface a fn argument fits, as Clojure 1.12's compiler and
;; Reflector adapt one: jolt models the java.util.function family.
(define (sig-fi-interface? p)
  (and (fx>? (string-length p) 19) (string=? (substring p 0 19) "java.util.function.")))
;; Array covariance, as checkcast has it: a String[] is a CharSequence[] and an
;; Object[], a String[][] an Object[][] and an Object[]; a primitive array is
;; only its own class. FROM and TO are JVM array class names ("[Ljava.lang.String;").
(define (jvm-array-assignable? from to)
  (or (string=? from to)
      (let ((fl (string-length from)) (tl (string-length to)))
        (and (fx>? fl 1) (fx>? tl 1)
             (char=? (string-ref from 0) #\[) (char=? (string-ref to 0) #\[)
             (let ((f (substring from 1 fl)) (t (substring to 1 tl)))
               (cond ((char=? (string-ref t 0) #\[)
                      (and (char=? (string-ref f 0) #\[) (jvm-array-assignable? f t)))
                     ((not (char=? (string-ref t 0) #\L)) #f)
                     ;; an Object[] holds any reference component, arrays included
                     ((string=? t "Ljava.lang.Object;")
                      (or (char=? (string-ref f 0) #\L) (char=? (string-ref f 0) #\[)))
                     ((char=? (string-ref f 0) #\L)
                      (jch-isa? (substring f 1 (fx- (string-length f) 1))
                                (substring t 1 (fx- (string-length t) 1))))
                     (else #f)))))))

;; A primitive parameter's argument, both ways. A resolved call unboxes it as the
;; compiler does (HostExpr.emitUnboxArg: a checkcast to Number, then RT.intCast
;; or RT.longCast, which check the range); the back end emits jolt-unbox-int /
;; jolt-unbox-long for it. An unresolved one goes through Reflector.boxArg, which
;; takes any Number's intValue/longValue (a double saturates, a long wraps) and
;; refuses anything else by name; the method's own code calls jolt-box-int /
;; jolt-box-long, since only an unresolved call reaches it unconverted.
(define (jolt-unbox-int x)
  (cond ((and (fixnum? x) (fx>=? x -2147483648) (fx<=? x 2147483647)) x)
        ((jolt-nil? x)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"java.lang.Character.charValue()\" because \"x\" is null"))
        ((flonum? x)
         (cond ((nan? x) 0)
               ((infinite? x)
                (throw-jvm 'IllegalArgumentException
                           (if (> x 0)
                               "Value out of range for long: Infinity"
                               "Value out of range for long: -Infinity")))
               (else
                (let ((n (exact (truncate x))))
                  (cond ((<= -2147483648 n 2147483647) n)
                        ((and (>= n -9223372036854775808) (< n 9223372036854775808))
                         (jolt-int-overflow-throw))
                        (else (throw-jvm 'IllegalArgumentException
                                         (string-append "Value out of range for long: "
                                                        (jolt-str-piece x)))))))))
        ((or (number? x) (jolt-num-slow? x)) (jolt-int-cast x))
        (else (jolt-checkcast-fail x "java.lang.Number"))))
(define (jolt-unbox-char x)
  (cond ((or (char? x) (jsurr? x)) x)
        ((jolt-nil? x)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"java.lang.Character.charValue()\" because \"null\" is null"))
        (else (jolt-checkcast-fail x "java.lang.Character"))))
(define (jolt-unbox-long x)
  (cond ((fixnum? x) x)
        ((jolt-nil? x)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"java.lang.Number.doubleValue()\" because \"x\" is null"))
        ((jfloat? x) (jolt-long-cast (jfloat-fl x)))
        ((or (number? x) (jolt-num-slow? x)) (jolt-long-cast x))
        (else (jolt-checkcast-fail x "java.lang.Number"))))
(define (jvm-wrap n bits)
  (let* ((m (bitwise-arithmetic-shift-left 1 bits))
         (u (modulo n m)))
    (if (>= u (bitwise-arithmetic-shift-right m 1)) (- u m) u)))
;; Number.intValue / longValue: an integer wraps, a double saturates (NaN is
;; 0), a Ratio truncates (intValue through its double, longValue through its
;; BigInteger), a BigDecimal wraps its integer part, an AtomicLong its long.
(define (jvm-number-value x bits)
  (let ((d (cond ((flonum? x) x) ((jfloat? x) (jfloat-fl x)) (else #f))))
    (cond (d (cond ((nan? d) 0)
                   ((fl>= d (inexact (- (expt 2 (- bits 1)) 1))) (- (expt 2 (- bits 1)) 1))
                   ((fl<= d (inexact (- (expt 2 (- bits 1))))) (- (expt 2 (- bits 1))))
                   (else (exact (truncate d)))))
          ((jolt-num-slow? x) (jvm-wrap (jolt-integral-value-slow x bits) bits))
          ((and (exact? x) (not (integer? x)))
           (if (= bits 32) (jvm-number-value (inexact x) 32) (jvm-wrap (truncate x) bits)))
          (else (jvm-wrap x bits)))))
(define (jolt-box-arg x kind bits)
  (cond ((and (fixnum? x) (or (fx=? bits 64) (and (fx>=? x -2147483648) (fx<=? x 2147483647)))) x)
        ((jolt-nil? x)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"Object.getClass()\" because \"arg\" is null"))
        ((or (number? x) (jolt-num-slow? x)) (jvm-number-value x bits))
        (else (throw-jvm 'IllegalArgumentException
                         (string-append "Unexpected param type, expected: " kind
                                        ", given: " (jolt-cast-class-label x))))))
(define (jolt-box-int x) (jolt-box-arg x "int" 32))
(define (jolt-box-long x) (jolt-box-arg x "long" 64))

;; The signatures of host methods, for the casts above and for the class a
;; call's result has: by method name, a list of #(declaring-class static?
;; parameter-classes return-class). A parameter class is a JVM name, "long"
;; and the like for a primitive; the return class is #f for a void or primitive
;; result, which the JVM compiler does not type as a class. Filled at load,
;; before any thread can read it.
(define method-sigs-tbl (make-hashtable string-hash string=?))
;; Until method-sigs-frozen? (the end of this file), registration is the boot's,
;; before any other thread runs, and writes the table in place. After it, a
;; shim that loads on first reference (zip-gzip.ss) registers while another
;; thread may be compiling and reading the table without a lock, and a Chez
;; hashtable read during a write that grows it can fault, so a later
;; registration writes a copy and publishes it whole.
(define method-sigs-frozen? #f)
(define method-sigs-mu (make-mutex))
(define (register-method-sig! cls method static? params ret)
  (let ((add! (lambda (t)
                (hashtable-set! t method
                                (cons (vector cls static? params ret) (hashtable-ref t method '()))))))
    (if method-sigs-frozen?
        (jolt-with-mutex method-sigs-mu
          (let ((t (hashtable-copy method-sigs-tbl #t)))
            (add! t)
            (memory-order-release)
            (set! method-sigs-tbl t)))
        (add! method-sigs-tbl))))
;; An instance method, and optionally the class it returns.
(define (register-method-params! cls method params . ret)
  (register-method-sig! cls method #f params (if (pair? ret) (car ret) #f)))
(define (register-static-method! cls method params ret . entry)
  (register-method-sig! cls method #t params ret)
  (when (pair? entry) (register-overload-entry! cls method params (car entry))))
;; A constructor, as the static method "<init>" of its class. One with an ENTRY
;; is called through the static member ctor-member names, which the class's shim
;; registers; the class's constructor function serves every other call.
(define (register-ctor-sig! cls params entry?)
  (if entry?
      (register-static-method! cls "<init>" params cls (ctor-member params))
      (register-static-method! cls "<init>" params cls)))
(define (ctor-member params)
  (string-append "<init>(" (apply string-append (map (lambda (p) (string-append p ";")) params)) ")"))
;; A static overload that behaves differently from the shim its name reaches
;; (String.valueOf(char[]) refusing nil) registers its own member; a call the
;; compiler resolves to that overload calls it (analyzer hints.clj).
(define method-overload-entries (make-hashtable string-hash string=?))
(define (sig-entry-key cls method params)
  (apply string-append cls "/" method (map (lambda (p) (string-append " " p)) params)))
;; By method name, the argument counts at which one such overload takes an Object, and
;; so whatever another of them takes.
(define object-overload-arities (make-hashtable string-hash string=?))
(define (register-overload-entry! cls method params entry)
  (hashtable-set! method-overload-entries (sig-entry-key cls method params) entry)
  (when (member "java.lang.Object" params)
    (hashtable-set! object-overload-arities method
                    (cons (length params) (hashtable-ref object-overload-arities method '())))))
;; ...and of an instance call whose receiver class the compiler knows, or nil: the
;; receiver's own row for the overload, remove(int) (host-static.ss
;; host-overload-name), or the jolt.host procedure the call goes through, receiver
;; first (Map.forEach on a jolt map, which would otherwise take Iterable's by name).
(define (method-instance-overload-entry cls method arg-types)
  (let* ((as (sig-entry-args cls method #f arg-types))
         (m (and as (method-sig-pick cls method #f as))))
    (if (vector? m)
        (hashtable-ref method-overload-entries
                       (sig-entry-key (vector-ref m 0) method (vector-ref m 2)) jolt-nil)
        jolt-nil)))
(def-var! "jolt.host" "method-instance-overload-entry" method-instance-overload-entry)
;; The arguments' classes to pick an entry by. An argument jolt cannot type, a
;; keyword, is an Object where the method has one overload; where it has several it
;; may be what decides, and the call keeps the method by name, #f here.
(define (sig-entry-args cls method static? arg-types)
  (let ((as (seq->list (jolt-seq arg-types))))
    (cond ((not (exists keyword? as)) arg-types)
          ((let ((cs (method-sig-candidates cls method static? (length as))))
             (and (pair? cs) (null? (cdr cs))))
           (apply jolt-vector (map (lambda (a) (if (keyword? a) jolt-nil a)) as)))
          (else #f))))
;; A call jolt cannot type may be one the JVM compiler resolves to an overload with
;; a row of its own, List.remove(int). When jolt cannot rule that out, the call
;; takes the row for an integer, which the JVM may have typed a primitive, and the
;; method by name for any other value. By method: a list of #(declaring-class
;; parameter-classes entry).
(define undecided-entries (make-hashtable string-hash string=?))
(define (register-undecided-entry! cls method params entry)
  (hashtable-set! undecided-entries method
                  (cons (vector cls params entry) (hashtable-ref undecided-entries method '()))))
;; Whether the compiler has to ask, before it types anything.
(define (method-undecided? method argc)
  (let loop ((rows (hashtable-ref undecided-entries method '())))
    (and (pair? rows)
         (or (fx=? argc (length (vector-ref (car rows) 1))) (loop (cdr rows))))))
(def-var! "jolt.host" "method-undecided?" method-undecided?)
;; Whether the values of a call do not say which overload the compiler gives it.
(define (method-picked-by-type? method argc)
  (or (method-undecided? method argc)
      (and (memv argc (hashtable-ref object-overload-arities method '())) #t)))
;; CLS is the target's class, nil for one certain to be an Object, a keyword for
;; one jolt cannot type; ARG-TYPES are the arguments' the same way, a primitive
;; by its name. A boxed argument is left to the method by name: getMatchingParams
;; prefers a class parameter to a primitive one.
(define (method-undecided-entry cls method arg-types)
  (let ((as (seq->list (jolt-seq arg-types))))
    (define (possible? row)
      (and (or (keyword? cls) (and (string? cls) (jch-isa? cls (vector-ref row 0))))
           (let loop ((ps (vector-ref row 1)) (as as))
             (if (or (null? ps) (null? as))
                 (and (null? ps) (null? as))
                 (and (or (keyword? (car as))
                          (and (string? (car as)) (not (sig-ref-class? (car as)))
                               (sig-arg-fits? (car ps) (car as))))
                      (loop (cdr ps) (cdr as)))))))
    (let loop ((rows (if (or (keyword? cls) (exists keyword? as))
                         (hashtable-ref undecided-entries method '())
                         '())))
      (cond ((null? rows) jolt-nil)
            ((possible? (car rows)) (vector-ref (car rows) 2))
            (else (loop (cdr rows)))))))
(def-var! "jolt.host" "method-undecided-entry" method-undecided-entry)
(define (method-overload-entry cls method arg-types)
  (let* ((arg-classes (sig-entry-args cls method #t arg-types))
         (m (and arg-classes (method-sig-pick cls method #t arg-classes))))
    (cond ((not arg-classes) jolt-nil)
          ((vector? m)
           (let ((key (sig-entry-key cls method (vector-ref m 2)))
                 (d2f (sig-d2f-suffix (vector-ref m 2) (seq->list (jolt-seq arg-classes)))))
             (or (and d2f (hashtable-ref method-overload-entries (string-append key d2f) #f))
                 (hashtable-ref method-overload-entries key jolt-nil))))
          ((and (not m) (sig-all-ref-classes? arg-classes))
           (hashtable-ref method-overload-entries
                          (sig-reflect-key cls method (length (seq->list (jolt-seq arg-classes))))
                          jolt-nil))
          (else jolt-nil))))
;; A float parameter the compiler hands a primitive double narrows it unchecked
;; (d2f), where any other argument is boxed and range-checked (RT.floatCast,
;; math.ss jolt-unbox-float). The suffix names the positions of such parameters,
;; " d2f01" for both of compare's, and a sig registers an entry under it for each
;; set it answers (float-d2f-entries); #f when no float parameter gets a double.
(define (sig-d2f-suffix ps as)
  (let loop ((ps ps) (as as) (i 0) (acc '()))
    (cond ((or (null? ps) (null? as))
           (and (pair? acc)
                (apply string-append " d2f" (map number->string (reverse acc)))))
          ((and (string=? (car ps) "float") (equal? (car as) "double"))
           (loop (cdr ps) (cdr as) (+ i 1) (cons i acc)))
          (else (loop (cdr ps) (cdr as) (+ i 1) acc)))))
;; Each float-parameter static of cls: its signature, and the "(d2f<positions>)"
;; member for each set of float parameters a primitive double can fill
(define (float-d2f-entries cls short rows)
  (for-each
   (lambda (row)
     (let* ((name (car row)) (member (cadr row)) (ret (caddr row)) (ps (cadddr row))
            (fpos (let loop ((ps ps) (i 0) (acc '()))
                    (cond ((null? ps) (reverse acc))
                          ((string=? (car ps) "float") (loop (cdr ps) (+ i 1) (cons i acc)))
                          (else (loop (cdr ps) (+ i 1) acc)))))
            (key (sig-entry-key cls name ps)))
       (register-static-method! cls name ps ret)
       (unless (string=? member name) (hashtable-set! method-overload-entries key member))
       (for-each
        (lambda (set)
          (let ((digits (apply string-append (map number->string set))))
            (hashtable-set! method-overload-entries (string-append key " d2f" digits)
                            (string-append member "(d2f" digits ")"))))
        ;; the nonempty subsets of the float positions, in order
        (let subsets ((xs fpos))
          (if (null? xs)
              '()
              (let ((rest (subsets (cdr xs))))
                (append (list (list (car xs)))
                        (map (lambda (r) (cons (car xs) r)) rest)
                        rest)))))))
   rows))
;; A static call no overload fits goes through the Reflector, which picks by the
;; arguments' runtime classes (after widening an Integer to a Long and a Float to
;; a Double) and refuses the rest. When every argument has a class the compiler
;; knows, the runtime classes are those too, so the call can take a member that
;; refuses as the Reflector does: (Float/valueOf (Double/valueOf "1")). With an
;; untyped argument it stays on the shim, which takes what the JVM compiler might
;; have resolved from a primitive jolt does not type.
(define (sig-reflect-key cls method argc)
  (string-append cls "/" method " reflect " (number->string argc)))
(define (register-reflect-entry! cls method argc entry)
  (hashtable-set! method-overload-entries (sig-reflect-key cls method argc) entry))
(define (sig-all-ref-classes? arg-classes)
  (let loop ((as (seq->list (jolt-seq arg-classes))))
    (or (null? as)
        (and (string? (car as)) (sig-ref-class? (car as)) (loop (cdr as))))))
(define (jolt-reflect-no-method name argc)
  (throw-jvm 'IllegalArgumentException
             (string-append "No matching method " name " found taking " (number->string argc) " args")))
;; The Reflector's Long.valueOf and Double.valueOf at one argument: the String
;; overload (nil included), else the primitive one for the box it takes.
(define (jolt-reflect-long-value-of x)
  (cond ((or (string? x) (jolt-nil? x)) (parse-int-or-throw x 10 "long"))
        ((and (number? x) (exact? x) (integer? x)
              (<= -9223372036854775808 x 9223372036854775807))
         x)
        (else (jolt-reflect-no-method "valueOf" 1))))
(define (jolt-reflect-double-value-of x)
  (cond ((or (string? x) (jolt-nil? x)) (jvm-new-double (->double x)))
        ((flonum? x) (jvm-new-double x))
        ((jfloat? x) (jfloat-fl x))
        (else (jolt-reflect-no-method "valueOf" 1))))
(def-var! "jolt.host" "method-overload-entry" method-overload-entry)
;; The Reflector's member for any static whose overloads its arguments' runtime
;; classes choose among, as Reflector.invokeMatchingMethod picks: the overloads
;; whose parameters fit the arguments' classes (paramArgTypeMatch: a double
;; parameter takes a Double, a float one a Float, a long or int one a Long, a
;; class parameter an instance or nil), a later one replacing the pick only when
;; it subsumes it, so of two that fit alike the first in getMethods order wins;
;; none fitting, the same again over the arguments widened (a Float to a
;; Double); none then is its IllegalArgumentException. The pick's arguments are
;; boxArg's (an int parameter takes a Long's intValue), and its own member is
;; called when the runtime registers one for it, else the shim under SHORT.
(define (sig-runtime-fits? p x)
  (cond ((string=? p "double") (flonum? x))
        ((string=? p "float") (jfloat? x))
        ((member p '("long" "int" "short" "byte"))
         (and (number? x) (exact? x) (integer? x)
              (<= -9223372036854775808 x 9223372036854775807)))
        ((string=? p "char") (or (char? x) (jsurr? x)))
        ((string=? p "boolean") (boolean? x))
        (else (or (jolt-nil? x) (instance-check p x)))))
(define (sig-reflector-pick pss args)
  (let loop ((pss pss) (found #f))
    (cond ((null? pss) found)
          ((and (let fit ((ps (car pss)) (as args))
                  (or (null? ps) (and (sig-runtime-fits? (car ps) (car as)) (fit (cdr ps) (cdr as)))))
                (or (not found) (sig-subsumes? (car pss) found)))
           (loop (cdr pss) (car pss)))
          (else (loop (cdr pss) found)))))
(define (sig-box-arg p x)
  (cond ((string=? p "int") (jvm-wrap x 32))
        ((string=? p "short") (jvm-wrap x 16))
        ((string=? p "byte") (jvm-wrap x 8))
        (else x)))
(define (make-reflect-member cls short name argc)
  (let ((pss #f) (procs '()))
    (define (proc-for ps)
      (cond ((assoc ps procs) => cdr)
            (else
             (let* ((entry (hashtable-ref method-overload-entries (sig-entry-key cls name ps) #f))
                    (p (host-static-ref short (if (string? entry) entry name))))
               (set! procs (cons (cons ps p) procs))
               p))))
    (define (call args)
      (unless pss
        (set! pss (reverse (map (lambda (e) (vector-ref e 2)) (method-sig-candidates cls name #t argc)))))
      (let* ((ps (sig-reflector-pick pss args))
             (args (if ps args (map (lambda (x) (if (jfloat? x) (jfloat-fl x) x)) args)))
             (ps (or ps (sig-reflector-pick pss args))))
        (if ps
            (apply (proc-for ps) (map sig-box-arg ps args))
            (jolt-reflect-no-method name (length args)))))
;; fixed at the method's argument count, so the member answers its arity
    (case argc
      ((1) (lambda (a) (call (list a))))
      ((2) (lambda (a b) (call (list a b))))
      ((3) (lambda (a b c) (call (list a b c))))
      (else (lambda args (call args))))))
(define (register-reflect-member! cls short name argc)
  (let ((entry (string-append name "(reflect)")))
    (register-reflect-entry! cls name argc entry)
    (register-class-statics! short (list (cons entry (make-reflect-member cls short name argc))))))
;; A resolved call's double parameter: RT.doubleCast, a Number's doubleValue
(define (jolt-unbox-double x)
  (cond ((flonum? x) x)
        ((jfloat? x) (jfloat-fl x))
        ((number? x) (exact->inexact x))
        ((jolt-num-slow? x) (jolt-double x))
        ((jolt-nil? x)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"java.lang.Number.doubleValue()\" because \"x\" is null"))
        (else (jolt-checkcast-fail x "java.lang.Number"))))
;; The methods cls has under that name and arity. A static method belongs to
;; the class it is called on; an instance method is found through the class's
;; supers.
;; filter, spelled out: this file is shared with the Gambit host
(define (sig-keep keep? xs)
  (let loop ((xs xs) (acc '()))
    (cond ((null? xs) (reverse acc))
          ((keep? (car xs)) (loop (cdr xs) (cons (car xs) acc)))
          (else (loop (cdr xs) acc)))))
;; Loads the shim that registers CLS when it is one that loads on first
;; reference, so its signatures are there before the compiler asks; the Chez
;; host sets it (lazy-shims.ss), the Gambit host has no such shims.
(define method-sigs-load-class! (lambda (cls) #f))
(define (method-sig-candidates cls method static? argc)
  ;; a constructor's rows are all in this file: asking for one, which every
  ;; (Class. ...) does, loads nothing
  (unless (string=? method "<init>") (method-sigs-load-class! cls))
  (sig-collapse-overrides
   (sig-keep (lambda (e)
             (and (eq? static? (vector-ref e 1))
                  (fx=? argc (length (vector-ref e 2)))
                  (if static? (string=? cls (vector-ref e 0)) (jch-isa? cls (vector-ref e 0)))))
           (hashtable-ref method-sigs-tbl method '()))))
;; An override declares the same parameters again; it is one method, and its
;; return class (which may be narrower) is the most derived declarer's.
(define (sig-collapse-overrides es)
  (let loop ((es es) (out '()))
    (if (null? es)
        (reverse out)
        (let* ((e (car es))
               (same (let find ((os out))
                       (cond ((null? os) #f)
                             ((equal? (vector-ref (car os) 2) (vector-ref e 2)) (car os))
                             (else (find (cdr os)))))))
          (cond ((not same) (loop (cdr es) (cons e out)))
                ((jch-isa? (vector-ref e 0) (vector-ref same 0))
                 (loop (cdr es) (cons e (sig-keep (lambda (o) (not (eq? o same))) out))))
                (else (loop (cdr es) out)))))))
;; The compiler's argument-cast question: the parameter classes (cls).method
;; takes at argc arguments, as a vector of class names, or nil unless exactly
;; one registered method fits — with an overload the JVM compiler cannot pick a
;; method from the receiver alone and reflects.
;; #t when the arguments fit several overloads and none is the most specific,
;; which the JVM compiler refuses: "More than one matching method found".
(define (method-param-classes cls method arg-classes . static?)
  (let ((m (method-sig-pick cls method (and (pair? static?) (jolt-truthy? (car static?))) arg-classes)))
    (cond ((eq? m 'tie) #t)
          (m (apply jolt-vector (vector-ref m 2)))
          (else jolt-nil))))
(def-var! "jolt.host" "method-param-classes" method-param-classes)
;; Whether the table has (cls).method at argc arguments at all: a call none of
;; them fits is reflective, where a method it does not have is one it cannot
;; type (hints.clj method-jtype).
(define (method-sig-registered? cls method static? argc)
  (pair? (method-sig-candidates cls method (jolt-truthy? static?) argc)))
(def-var! "jolt.host" "method-sig-registered?" method-sig-registered?)
;; Does an argument the compiler types as A (a JVM class name, "long"/"double"
;; for a numeric literal, "null" for nil, nil when it has no type and so is an
;; Object) fit parameter P? Clojure's Reflector.paramArgTypeMatch, which the
;; compiler asks too: a primitive parameter takes its own box and a few
;; primitives, never another box (a float parameter refuses a Double).
(define (sig-arg-fits? p a)
  (let ((a (if (jolt-nil? a) "java.lang.Object" a)))
    (cond ((string=? p a) #t)
          ((string=? p "int") (and (member a '("java.lang.Integer" "long" "java.lang.Long" "short" "byte")) #t))
          ((string=? p "long") (and (member a '("java.lang.Long" "int" "short" "byte")) #t))
          ((string=? p "float") (and (member a '("java.lang.Float" "double")) #t))
          ((string=? p "double") (and (member a '("java.lang.Double" "float")) #t))
          ((string=? p "char") (string=? a "java.lang.Character"))
          ((string=? p "short") (string=? a "java.lang.Short"))
          ((string=? p "byte") (string=? a "java.lang.Byte"))
          ((string=? p "boolean") (string=? a "java.lang.Boolean"))
          ((string=? a "null") #t)
          ((member a '("long" "int" "double" "float" "short" "byte" "char" "boolean")) #f)
          (else (or (string=? p "java.lang.Object") (sig-class-under? a p)
                    ;; an IFn fits a functional interface (1.12's adaptation)
                    (and (sig-fi-interface? p) (jch-isa? a "clojure.lang.IFn")))))))
;; Is class A, one of the compiler's, P or under it?
(define (sig-class-under? a p) (or (jch-isa? a p) (jvm-array-assignable? a p)))
;; The compiler's result-class question: the class (cls).method (or the static
;; cls/method) returns, given the compiler's classes for the arguments, or nil.
;; One method of that arity is the one the JVM compiles against whatever the
;; arguments; among overloads, the ones the arguments fit decide, and only when
;; they agree on what they return.
;; The methods a call compiles against: the one method of its arity, whatever
;; the arguments; among overloads, the ones the arguments' classes fit.
(define (method-sig-fit cls method static? arg-classes)
  (let* ((args (seq->list (jolt-seq arg-classes)))
         (cs (method-sig-candidates cls method static? (length args))))
    (if (and (pair? cs) (null? (cdr cs)))
        cs
        (sig-keep (lambda (e) (let loop ((ps (vector-ref e 2)) (as args))
                              (or (null? ps)
                                  (and (sig-arg-fits? (car ps) (car as))
                                       (loop (cdr ps) (cdr as))))))
                cs))))
(define (sig-ref-class? c) (or (memv #\. (string->list c)) (char=? (string-ref c 0) #\[)))
;; Compiler.subsumes: every parameter of P is Q's or more specific (a class
;; under Q's, or any class where Q has a primitive), and one differs.
(define (sig-subsumes? ps qs)
  (let loop ((ps ps) (qs qs) (better #f))
    (cond ((null? ps) better)
          ((string=? (car ps) (car qs)) (loop (cdr ps) (cdr qs) better))
          ((or (and (sig-ref-class? (car ps)) (not (sig-ref-class? (car qs))))
               (and (sig-ref-class? (car ps)) (sig-ref-class? (car qs)) (sig-class-under? (car ps) (car qs))))
           (loop (cdr ps) (cdr qs) #t))
          (else #f))))
;; The one method a call compiles against, Compiler.getMatchingParams' way: of
;; the overloads the arguments fit, the most specific; 'tie when two fit and
;; neither is; #f when none does.
(define (method-sig-pick cls method static? arg-classes)
  (let* ((fit (method-sig-fit cls method static? arg-classes))
         (args (seq->list (jolt-seq arg-classes)))
         ;; an overload whose every parameter IS its argument's class wins
         ;; outright, ahead of the subsumption contest
         (exact (let find ((es fit))
                  (cond ((null? es) #f)
                        ((sig-exact? (vector-ref (car es) 2) args) (car es))
                        (else (find (cdr es)))))))
    (cond
      (exact exact)
      ((null? fit) #f)
      (else
        (let loop ((es (cdr fit)) (m (car fit)) (tied #f))
          (cond ((null? es) (if tied 'tie m))
                ((sig-subsumes? (vector-ref (car es) 2) (vector-ref m 2)) (loop (cdr es) (car es) #f))
                ((sig-subsumes? (vector-ref m 2) (vector-ref (car es) 2)) (loop (cdr es) m tied))
                (else (loop (cdr es) m #t))))))))
(define (sig-exact? ps as)
  (let loop ((ps ps) (as as))
    (or (null? ps)
        (and (string? (car as)) (string=? (car ps) (car as)) (loop (cdr ps) (cdr as))))))
(define (method-return-class cls method static? arg-classes)
  (let ((m (method-sig-pick cls method (jolt-truthy? static?) arg-classes)))
    (if (and (vector? m) (vector-ref m 3)) (vector-ref m 3) jolt-nil)))
(def-var! "jolt.host" "method-return-class" method-return-class)
;; The class a call returns where the table above does not have the method, so
;; its arguments are neither matched nor cast: only what encloses the call asks,
;; to pick an overload of its own ((.remove l (.get m k)) removes the value, a
;; subList is a List). By method: a list of #(declaring-class static? argument-count
;; return-class), a count of #f for any. A method with a primitive result has no
;; row and stays unknown.
(define call-class-rows (make-hashtable string-hash string=?))
(define (register-call-class! cls method static? argc ret)
  (hashtable-set! call-class-rows method
                  (append (hashtable-ref call-class-rows method '())
                          (list (vector cls static? argc ret)))))
;; nil when there is no row; the first one that covers CLS wins, so a class that
;; narrows its interface's result is registered ahead of it
(define (method-call-class cls method static? argc)
  (let ((static? (jolt-truthy? static?)))
    (let loop ((rows (hashtable-ref call-class-rows method '())))
      (cond ((null? rows) jolt-nil)
            ((let ((row (car rows)))
               (and (eq? static? (vector-ref row 1))
                    (or (not (vector-ref row 2)) (fx=? argc (vector-ref row 2)))
                    (if static? (string=? cls (vector-ref row 0)) (jch-isa? cls (vector-ref row 0)))))
             (vector-ref (car rows) 3))
            (else (loop (cdr rows)))))))
(def-var! "jolt.host" "method-call-class" method-call-class)
;; The universal Object surface, including the monitor overloads. The inventory
;; adapter reads this table rather than treating Object methods as class-specific
;; native registrations.
(define object-method-arities
  '(("getClass" 0) ("equals" 1) ("hashCode" 0) ("notify" 0) ("notifyAll" 0)
    ("toString" 0) ("wait" 0 1 2)))
;; The public no-arg methods every class has, whether or not the signature table
;; lists them.
(define object-nullary-methods
  (map car (filter (lambda (row) (memv 0 (cdr row))) object-method-arities)))
(define (class-nullary-method? cls nm)
  (or (and (member nm object-nullary-methods) #t)
      (method-sig-registered? cls nm #f 0)
      (and (hashtable-ref chez-record-type-tbl cls #f) (record-class-method nm 0) #t)
      (tag-abstract-method? cls nm 0)))
;; The field of a deftype or defrecord that (.f x) or (.-f x) reads, as its
;; chez-type-fields-tbl entry, or #f. A no-arg method the class has wins over the
;; field in (.f x): one it inherits (Object.toString), and one it declares and does
;; not define, which is an AbstractMethodError to call.
(define (class-field-read cls member)
  (let* ((cls (or (deftype-tag-of-name cls) cls)) ; my_ns.T, as the JVM spells it
         (e (chez-field-read cls member)))
    (and e
         (or (char=? (string-ref member 0) #\-)
             (not (class-nullary-method? cls member)))
         e)))
(define (field-read? cls member) (and (class-field-read cls member) #t))
(def-var! "jolt.host" "field-read?" field-read?)
;; The primitive such a read is typed as, or nil.
(define (field-read-prim cls member)
  (let ((e (class-field-read cls member)))
    (or (and e (cadr e)) jolt-nil)))
(def-var! "jolt.host" "field-read-prim" field-read-prim)
;; Is MEMBER a field of CLS that set! refuses?
(define (final-field? cls member)
  (chez-final-field? (or (deftype-tag-of-name cls) cls) member))
(def-var! "jolt.host" "final-field?" final-field?)
(def-var! "jolt.host" "declare-type-fields!"
  (lambda (tag kws tags muts methods)
    (declare-type-fields! tag (seq->list kws) (seq->list tags) (seq->list muts) (seq->list methods))
    jolt-nil))

;; Comparable.compareTo on a number: -1/0/1, a double by Double.compare (NaN
;; above everything, -0.0 below 0.0). Long, Double and Float compare only to
;; their own class: a resolved call casts the argument before it gets here (the
;; JDK signatures below), so this check is the reflector's cast. A Ratio takes
;; any number (Numbers.compare) and casts to Number inside the method, so its
;; refusal is the checkcast's whatever the call. jolt's one integer answers for a
;; Long. Both hosts' number methods call it.
(define (jolt-num-compare-to n o)
  (let ((ratio? (and (number? n) (exact? n) (not (integer? n))))
        (flo (lambda (x) (cond ((jfloat? x) (jfloat-fl x)) ((flonum? x) x) (else #f)))))
    (when (and ratio? (not (or (number? o) (jfloat? o))))
      ;; Numbers.compare asks the nil for its class first
      (if (jolt-nil? o)
          (throw-jvm 'NullPointerException "Cannot invoke \"Object.getClass()\" because \"x\" is null")
          (jolt-checkcast-fail o "java.lang.Number")))
    (unless (or ratio?
                (cond ((jfloat? n) (jfloat? o))
                      ((flonum? n) (flonum? o))
                      (else (and (number? o) (exact? o) (integer? o)))))
      (jolt-compare-to-fail o (cond ((jfloat? n) "java.lang.Float")
                                      ((flonum? n) "java.lang.Double")
                                      (else "java.lang.Long"))))
    (let ((a (or (flo n) n)) (b (or (flo o) (jolt-need-num o))))
      (if (or (flonum? a) (flonum? b))
          (let ((x (inexact a)) (y (inexact b)))
            (cond ((nan? x) (if (nan? y) 0 1))
                  ((nan? y) -1)
                  ((fl< x y) -1) ((fl> x y) 1)
                  ;; equal, so only the sign of a zero tells them apart
                  ((and (fl= x 0.0) (not (eqv? x y))) (if (eqv? x -0.0) -1 1))
                  (else 0)))
          (cond ((< a b) -1) ((> a b) 1) (else 0))))))

;; --- the constructors of a throwable class ------------------------------------
;; (E. …) -> a typed host throwable carrying the canonical class name (so class /
;; instance? / getMessage / ex-message reflect the real type) and its message.
;; A maker is given the class's name and answers its constructor, a procedure that
;; takes the argument counts the JDK's public constructors take and no other, so
;; its arity says what the class has. Most classes have (), (String),
;; (String, Throwable) and (Throwable), which is exc-ctor-full; one with others is
;; registered below, and #f is one with no public constructor. A host's own throw
;; of a class that makes its message of its arguments ("Input length = 3", the
;; format exceptions) goes through exc-new, so the wording is here alone.
(define exc-ctor-tbl (make-hashtable string-hash string=?))
(define (register-exc-ctor! maker . classes)
  (for-each (lambda (c) (hashtable-set! exc-ctor-tbl c maker)) classes))
(define (make-exc-ctor canonical)
  (let ((maker (hashtable-ref exc-ctor-tbl canonical exc-ctor-full)))
    (and maker (maker canonical))))
(define (exc-new canonical . args) (apply (make-exc-ctor canonical) args))
(define (throw-exc canonical . args) (jolt-throw (apply exc-new canonical args)))

;; A throwable a constructor was handed CAUSE for: a nil one is still a cause
;; given (rt.ss jolt-cause-given-nil).
(define (throwable-given canonical msg cause)
  (if (jolt-nil? cause)
      (jolt-host-throwable/nil-cause canonical msg)
      (jolt-host-throwable canonical msg cause)))
;; ...and one with the values its accessors read (throwable-detail-accessors),
;; which take the field that would say a nil cause was given.
(define (throwable-given/detail canonical msg cause detail)
  (let ((t (jolt-host-throwable canonical msg cause)))
    (when (jolt-nil? cause)
      (jolt-with-mutex throwable-suppressed-mu
        (hashtable-set! throwable-cause-tbl t (list jolt-nil))))
    (jolt-ex-info-record-error-offset-set! t detail)
    t))
;; One that is an IExceptionInfo of its own class.
(define (throwable-with-data canonical msg cause data)
  (jolt-capture-throwable! (make-jolt-ex-info-record canonical msg cause data 0)))

;; The parameters' casts: the value, nil included, or the ClassCastException that
;; names the parameter's class.
(define exc-throwable-sym (jolt-symbol #f "java.lang.Throwable"))
(define (exc-throwable? x)
  (or (ex-info-map? x) (jolt-truthy? (instance-check exc-throwable-sym x))))
;; The class name of a throwable, nil for anything else. Public, for Scheme code
;; outside the runtime: the record's accessors are not bound there, and its uid
;; and fields change with its layout (rt.ss).
(def-var! "jolt.host" "throwable-class-name"
  (lambda (x)
    (cond ((ex-info-map? x) (ex-info-class x))
          ((exc-throwable? x) (jolt-class-label x))
          (else jolt-nil))))
(define (exc-cause x)
  (if (or (jolt-nil? x) (exc-throwable? x)) x (jolt-checkcast-fail x "java.lang.Throwable")))
(define (exc-string x)
  (if (or (string? x) (jolt-nil? x)) x (jolt-checkcast-fail x "java.lang.String")))
(define exc-data-sym (jolt-symbol #f "clojure.lang.IPersistentMap"))
(define (exc-data x)
  (if (or (jolt-nil? x) (pmap? x) (jolt-truthy? (instance-check exc-data-sym x)))
      x
      (jolt-checkcast-fail x "clojure.lang.IPersistentMap")))
;; Objects.requireNonNull, whose NullPointerException has no message.
(define (exc-required x)
  (if (jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil) x))

;; What each of the four usual constructors builds. (Throwable) takes its cause's
;; toString as the message, as Throwable(Throwable) sets it. exc-1 is a lone
;; argument where a class has both (String) and (Throwable).
(define (exc-0 c) (jolt-host-throwable c jolt-nil))
(define (exc-message c m) (jolt-host-throwable c (exc-string m)))
(define (exc-of-cause c cause)
  (let ((cause (exc-cause cause)))
    (throwable-given c (if (jolt-nil? cause) jolt-nil (jolt-str-piece cause)) cause)))
(define (exc-message-cause c m cause)
  (let* ((m (exc-string m)) (cause (exc-cause cause)))
    (throwable-given c m cause)))
(define (exc-1 c x)
  (cond ((or (string? x) (jolt-nil? x)) (jolt-host-throwable c x))
        ((exc-throwable? x) (exc-of-cause c x))
        (else (throw-no-ctor c))))

(define (exc-ctor-full c)
  (case-lambda (() (exc-0 c)) ((x) (exc-1 c x)) ((m cause) (exc-message-cause c m cause))))
(register-exc-ctor!
  (lambda (c) (lambda () (exc-0 c)))
  "java.lang.ThreadDeath" "java.nio.BufferOverflowException" "java.nio.BufferUnderflowException"
  "java.nio.InvalidMarkException" "java.nio.ReadOnlyBufferException"
  "java.nio.channels.AlreadyBoundException" "java.nio.channels.AlreadyConnectedException"
  "java.nio.channels.AsynchronousCloseException" "java.nio.channels.ClosedByInterruptException"
  "java.nio.channels.ClosedChannelException" "java.nio.channels.FileLockInterruptionException"
  "java.nio.channels.IllegalBlockingModeException" "java.nio.channels.NonReadableChannelException"
  "java.nio.channels.NonWritableChannelException" "java.nio.channels.NotYetBoundException"
  "java.nio.channels.NotYetConnectedException" "java.nio.channels.OverlappingFileLockException"
  "java.nio.channels.UnresolvedAddressException"
  "java.nio.channels.UnsupportedAddressTypeException" "java.nio.charset.CharacterCodingException"
  "java.nio.file.ClosedFileSystemException" "java.nio.file.ClosedWatchServiceException"
  "java.nio.file.ReadOnlyFileSystemException" "java.util.EmptyStackException")
(register-exc-ctor!
  (lambda (c) (case-lambda (() (exc-0 c)) ((m) (exc-message c m))))
  "java.io.CharConversionException" "java.io.EOFException" "java.io.FileNotFoundException"
  "java.io.InterruptedIOException" "java.io.UTFDataFormatException"
  "java.io.UnsupportedEncodingException" "java.lang.AbstractMethodError"
  "java.lang.ArithmeticException" "java.lang.ArrayStoreException" "java.lang.ClassCastException"
  "java.lang.ClassCircularityError" "java.lang.ClassFormatError"
  "java.lang.CloneNotSupportedException" "java.lang.IllegalAccessError"
  "java.lang.IllegalAccessException" "java.lang.IllegalMonitorStateException"
  "java.lang.IllegalThreadStateException" "java.lang.IncompatibleClassChangeError"
  "java.lang.InstantiationError" "java.lang.InstantiationException"
  "java.lang.InterruptedException" "java.lang.NegativeArraySizeException"
  "java.lang.NoClassDefFoundError" "java.lang.NoSuchFieldError" "java.lang.NoSuchFieldException"
  "java.lang.NoSuchMethodError" "java.lang.NoSuchMethodException" "java.lang.NullPointerException"
  "java.lang.NumberFormatException" "java.lang.OutOfMemoryError" "java.lang.StackOverflowError"
  "java.lang.UnknownError" "java.lang.UnsatisfiedLinkError"
  "java.lang.UnsupportedClassVersionError" "java.lang.VerifyError" "java.net.BindException"
  "java.net.ConnectException" "java.net.MalformedURLException" "java.net.NoRouteToHostException"
  "java.net.PortUnreachableException" "java.net.ProtocolException"
  "java.net.SocketTimeoutException" "java.net.UnknownHostException"
  "java.nio.file.FileSystemAlreadyExistsException" "java.nio.file.FileSystemNotFoundException"
  "java.nio.file.ProviderMismatchException" "java.nio.file.ProviderNotFoundException"
  "java.security.NoSuchProviderException"
  "java.util.InputMismatchException" "java.util.concurrent.BrokenBarrierException"
  "java.util.concurrent.CancellationException" "java.util.concurrent.TimeoutException"
  "java.util.zip.DataFormatException" "java.util.zip.ZipException")
(register-exc-ctor!
  (lambda (c) (lambda (m) (exc-message c m)))
  "java.net.http.HttpTimeoutException" "java.net.http.HttpConnectTimeoutException")
(register-exc-ctor!
  (lambda (c) (case-lambda ((m) (exc-message c m)) ((m cause) (exc-message-cause c m cause))))
  "java.time.DateTimeException" "java.time.temporal.UnsupportedTemporalTypeException"
  "java.time.zone.ZoneRulesException")
(register-exc-ctor!
  (lambda (c) (case-lambda ((x) (exc-1 c x)) ((m cause) (exc-message-cause c m cause))))
  "javax.net.ssl.SSLException")
(register-exc-ctor!
  (lambda (c) (case-lambda ((cause) (exc-of-cause c cause)) ((m cause) (exc-message-cause c m cause))))
  "java.util.concurrent.CompletionException" "java.util.concurrent.ExecutionException")
(register-exc-ctor! (lambda (c) (lambda (cause) (exc-of-cause c cause))) "java.io.IOError")
(register-exc-ctor!
  (lambda (c)
    (case-lambda (() (exc-0 c)) ((m) (exc-message c m)) ((m cause) (exc-message-cause c m cause))))
  "java.lang.LinkageError")
;; Both hand their superclass a null cause, so initCause has nothing left to set.
(register-exc-ctor!
  (lambda (c)
    (case-lambda (() (throwable-given c jolt-nil jolt-nil))
                 ((m) (throwable-given c (exc-string m) jolt-nil))
                 ((m cause) (exc-message-cause c m cause))))
  "java.lang.ClassNotFoundException")
(register-exc-ctor!
  (lambda (c)
    (case-lambda (() (throwable-given c jolt-nil jolt-nil))
                 ((x) (cond ((or (string? x) (jolt-nil? x)) (throwable-given c x jolt-nil))
                            ((exc-throwable? x) (throwable-given c jolt-nil x))
                            (else (throw-no-ctor c))))))
  "java.lang.ExceptionInInitializerError")
(register-exc-ctor! #f
  "java.lang.VirtualMachineError" "java.util.IllegalFormatException"
  "java.util.IllegalFormatArgumentIndexException" "clojure.lang.LockingTransaction$RetryEx")
;; (Object) and the primitives' own; a Throwable is the cause as well
(register-exc-ctor!
  (lambda (c)
    (case-lambda (() (exc-0 c))
                 ((x) (if (exc-throwable? x)
                          (exc-of-cause c x)
                          (jolt-host-throwable c (java-string-of x))))
                 ((m cause) (exc-message-cause c m cause))))
  "java.lang.AssertionError")
;; (), (String), (int) and, for the first, (long)
(define (exc-ctor-index what bits)
  (lambda (c)
    (case-lambda
      (() (exc-0 c))
      ((x) (cond ((or (string? x) (jolt-nil? x)) (jolt-host-throwable c x))
                 ((and (integer? x) (exact? x) (= x (jvm-wrap x 64)))
                  (jolt-host-throwable
                    c (string-append what " out of range: " (number->string (jvm-wrap x bits)))))
                 (else (throw-no-ctor c)))))))
(register-exc-ctor! (exc-ctor-index "Index" 64) "java.lang.IndexOutOfBoundsException")
(register-exc-ctor! (exc-ctor-index "Array index" 32) "java.lang.ArrayIndexOutOfBoundsException")
(register-exc-ctor! (exc-ctor-index "String index" 32) "java.lang.StringIndexOutOfBoundsException")
;; (IOException) and (String, IOException), neither of them null
(define (exc-io-cause x) (exc-required (jolt-checkcast "java.io.IOException" x)))
(register-exc-ctor!
  (lambda (c)
    (case-lambda ((cause) (exc-of-cause c (exc-io-cause cause)))
                 ((m cause) (exc-message-cause c (exc-string m) (exc-io-cause cause)))))
  "java.io.UncheckedIOException")
(register-exc-ctor!
  (lambda (c) (lambda (cause) (exc-of-cause c (exc-io-cause cause))))
  "java.nio.file.DirectoryIteratorException")
(register-exc-ctor!
  (lambda (c)
    (lambda (name cause)
      (let ((name (exc-string name)))
        (throwable-given/detail c (string-append "Type " (java-string-of name) " not present")
                                (exc-cause cause) (vector name)))))
  "java.lang.TypeNotPresentException")
;; as Class.getName spells it
(define (exc-class-name x) (jch-jvm-spelling (class-key (jolt-checkcast "java.lang.Class" x))))
(register-exc-ctor!
  (lambda (c)
    (lambda (type name)
      (let ((name (exc-string name)))
        (jolt-host-throwable/detail
          c
          (string-append
            (if (jolt-nil? type)
                (throw-jvm 'NullPointerException
                           "Cannot invoke \"java.lang.Class.getName()\" because \"enumType\" is null")
                (exc-class-name type))
            "." (java-string-of name))
          (vector type name)))))
  "java.lang.EnumConstantNotPresentException")
;; (int), which the message ends with
(define (exc-ctor-int before radix)
  (lambda (c)
    (lambda (n)
      (let ((n (jolt-unbox-int n)))
        (jolt-host-throwable/detail
          c (string-append before
                           (if (eqv? radix 16)
                               (string-downcase (number->string (bitwise-and n #xffffffff) 16))
                               (number->string n)))
          (vector n))))))
(register-exc-ctor! (exc-ctor-int "Input length = " 10)
  "java.nio.charset.MalformedInputException" "java.nio.charset.UnmappableCharacterException")
(register-exc-ctor! (exc-ctor-int "" 10)
  "java.util.IllegalFormatPrecisionException" "java.util.IllegalFormatWidthException")
(register-exc-ctor! (exc-ctor-int "Code point = 0x" 16) "java.util.IllegalFormatCodePointException")
;; (String), not null, which the message quotes
(define (exc-ctor-quoting before after)
  (lambda (c)
    (lambda (s)
      (let ((s (exc-required (exc-string s))))
        (jolt-host-throwable/detail c (string-append before s after) (vector s))))))
(register-exc-ctor! (exc-ctor-quoting "Conversion = '" "'") "java.util.UnknownFormatConversionException")
(register-exc-ctor! (exc-ctor-quoting "Format specifier '" "'") "java.util.MissingFormatArgumentException")
(register-exc-ctor! (exc-ctor-quoting "" "") "java.util.MissingFormatWidthException")
(register-exc-ctor! (exc-ctor-quoting "Flags = '" "'")
  "java.util.IllegalFormatFlagsException" "java.util.DuplicateFormatFlagsException")
(register-exc-ctor!
  (lambda (c)
    (lambda (name)
      (let ((name (exc-string name)))
        (jolt-host-throwable/detail c (java-string-of name) (vector name)))))
  "java.nio.charset.IllegalCharsetNameException" "java.nio.charset.UnsupportedCharsetException")
(register-exc-ctor!
  (lambda (c)
    (lambda (conversion type)
      (let ((conversion (jolt-unbox-char conversion)))
        (jolt-host-throwable/detail
          c (string-append (jolt-str-piece conversion) " != " (exc-class-name (exc-required type)))
          (vector conversion type)))))
  "java.util.IllegalFormatConversionException")
(register-exc-ctor!
  (lambda (c)
    (lambda (flags conversion)
      (let* ((flags (exc-string flags)) (conversion (jolt-unbox-char conversion))
             (flags (exc-required flags)))
        (jolt-host-throwable/detail
          c (string-append "Conversion = " (jolt-str-piece conversion) ", Flags = " flags)
          (vector flags conversion)))))
  "java.util.FormatFlagsConversionMismatchException")
;; (input, reason) and (input, reason, index), where -1 is no index
(define (exc-rejected-input c input reason index)
  (let* ((input (exc-string input)) (reason (exc-string reason)) (index (jolt-unbox-int index)))
    (exc-required input)
    (exc-required reason)
    (when (< index -1) (throw-jvm 'IllegalArgumentException jolt-nil))
    (jolt-host-throwable/detail
      c
      (string-append reason (if (= index -1) "" (string-append " at index " (number->string index)))
                     ": " input)
      (vector input reason index))))
(register-exc-ctor!
  (lambda (c)
    (case-lambda ((input reason) (exc-rejected-input c input reason -1))
                 ((input reason index) (exc-rejected-input c input reason index))))
  "java.net.URISyntaxException" "java.nio.file.InvalidPathException")
(register-exc-ctor!
  (lambda (c)
    (lambda (desc regex index)
      (let ((desc (exc-string desc)) (regex (exc-string regex)) (index (jolt-unbox-int index)))
        (jolt-host-throwable/detail
          c (pattern-syntax-message (java-string-of desc) index (java-string-of regex))
          (vector desc index regex)))))
  "java.util.regex.PatternSyntaxException")
;; (message, text, index) and a cause after them
(define (exc-parsed-text x)
  (if (jolt-nil? x)
      (throw-jvm 'NullPointerException
                 "Cannot invoke \"java.lang.CharSequence.toString()\" because \"parsedData\" is null")
      (jolt-str-piece x)))
(register-exc-ctor!
  (lambda (c)
    (case-lambda
      ((m text index)
       (let* ((m (exc-string m)) (text (jolt-checkcast "java.lang.CharSequence" text)) (index (jolt-unbox-int index)))
         (jolt-host-throwable/detail c m (vector (exc-parsed-text text) index))))
      ((m text index cause)
       (let* ((m (exc-string m)) (text (jolt-checkcast "java.lang.CharSequence" text)) (index (jolt-unbox-int index))
              (cause (exc-cause cause)))
         (throwable-given/detail c m cause (vector (exc-parsed-text text) index))))))
  "java.time.format.DateTimeParseException")
;; getErrorOffset reads the int itself (throwable-method)
(register-exc-ctor!
  (lambda (c)
    (lambda (m offset)
      (let ((m (exc-string m)) (offset (jolt-unbox-int offset)))
        (jolt-host-throwable/detail c m offset))))
  "java.text.ParseException")
;; ArityException(int actual, String name[, Throwable cause]) words the message,
;; the name read back from a class's
(define (exc-arity-message actual name)
  (jolt-arity-message
    (compiler-demunge
      (if (jolt-nil? name)
          (throw-jvm 'NullPointerException
                     "Cannot invoke \"java.lang.CharSequence.length()\" because \"this.text\" is null")
          name))
    actual))
(register-exc-ctor!
  (lambda (c)
    (case-lambda
      ((actual name)
       (let ((actual (jolt-unbox-int actual)) (name (exc-string name)))
         (jolt-host-throwable/detail c (exc-arity-message actual name) (vector actual name))))
      ((actual name cause)
       (let ((actual (jolt-unbox-int actual)) (name (exc-string name)) (cause (exc-cause cause)))
         (throwable-given/detail c (exc-arity-message actual name) cause (vector actual name))))))
  "clojure.lang.ArityException")
;; The two readers' (int line, int column, Throwable cause): only LispReader's is
;; an IExceptionInfo.
(define exc-kw-phase (keyword "clojure.error" "phase"))
(define exc-kw-line (keyword "clojure.error" "line"))
(define exc-kw-column (keyword "clojure.error" "column"))
(define exc-kw-source (keyword "clojure.error" "source"))
(define exc-kw-symbol (keyword "clojure.error" "symbol"))
(define (exc-ctor-reader data)
  (lambda (c)
    (lambda (line column cause)
      (let ((line (jolt-unbox-int line)) (column (jolt-unbox-int column)) (cause (exc-cause cause)))
        (throwable-with-data c (if (jolt-nil? cause) jolt-nil (jolt-str-piece cause)) cause
                             (data line column))))))
(register-exc-ctor!
  (exc-ctor-reader (lambda (line column) (jolt-hash-map exc-kw-line line exc-kw-column column)))
  "clojure.lang.LispReader$ReaderException")
(register-exc-ctor! (exc-ctor-reader (lambda (line column) jolt-nil))
  "clojure.lang.EdnReader$ReaderException")
;; CompilerException(source, line, column[, sym[, phase]], cause)
(define compiler-exception-class "clojure.lang.Compiler$CompilerException")
(define exc-kw-compile-syntax-check (keyword #f "compile-syntax-check"))
(define (exc-compiler source line column sym phase cause)
  (let* ((source (exc-string source)) (line (jolt-unbox-int line)) (column (jolt-unbox-int column))
         (sym (jolt-checkcast "clojure.lang.Symbol" sym))
         (phase (jolt-checkcast "clojure.lang.Keyword" phase)))
    (compiler-exception source line column sym phase (exc-cause cause))))
(define (compiler-exception source line column sym phase cause)
  (let* ((phase-name (if (keyword? phase) (keyword-t-name phase) ""))
         (data (jolt-hash-map exc-kw-phase phase exc-kw-line line exc-kw-column column))
         (data (if (jolt-nil? source) data (jolt-assoc data exc-kw-source source)))
         (data (if (jolt-nil? sym) data (jolt-assoc data exc-kw-symbol sym))))
    (throwable-with-data
      compiler-exception-class
      (string-append
        (if (string=? phase-name "macroexpansion") "Unexpected error " "Syntax error ")
        (cond ((string=? phase-name "read-source") "reading source")
              ((member phase-name '("compile-syntax-check" "compilation")) "compiling")
              (else "macroexpanding"))
        " " (if (jolt-nil? sym) "" (string-append (jolt-str-piece sym) " ")) "at ("
        (if (or (jolt-nil? source) (string=? source "NO_SOURCE_PATH")) "" (string-append source ":"))
        (number->string line) ":" (number->string column) ").")
      cause data)))
(register-exc-ctor!
  (lambda (c)
    (case-lambda
      ((source line column cause)
       (exc-compiler source line column jolt-nil exc-kw-compile-syntax-check cause))
      ((source line column sym cause)
       (exc-compiler source line column sym exc-kw-compile-syntax-check cause))
      ((source line column sym phase cause) (exc-compiler source line column sym phase cause))))
  compiler-exception-class)
;; ExceptionInfo(String, IPersistentMap[, Throwable])
(register-exc-ctor!
  (lambda (c)
    (case-lambda ((m data) (jolt-ex-info (exc-string m) (exc-data data)))
                 ((m data cause) (jolt-ex-info (exc-string m) (exc-data data) (exc-cause cause)))))
  "clojure.lang.ExceptionInfo")
;; InvocationTargetException() / (Throwable target) / (Throwable target, String s)
(register-exc-ctor!
  (lambda (c)
    (case-lambda
      (() (jolt-host-throwable c jolt-nil))
      ((target) (exc-message-cause c jolt-nil target))
      ((target s) (exc-message-cause c s target))))
  "java.lang.reflect.InvocationTargetException")
;; UndeclaredThrowableException(Throwable) / (Throwable, String)
(register-exc-ctor!
  (lambda (c)
    (case-lambda
      ((target) (exc-message-cause c jolt-nil target))
      ((target s) (exc-message-cause c s target))))
  "java.lang.reflect.UndeclaredThrowableException")
;; MissingResourceException(String s, String className, String key)
(register-exc-ctor!
  (lambda (c)
    (lambda (s class-name key)
      (throwable-given/detail c (exc-string s) jolt-nil (vector (exc-string class-name) (exc-string key)))))
  "java.util.MissingResourceException")

;; What only a subclass may call, so a proxy: the constructors of an abstract
;; class, the protected (String) and () of two, and the protected (String,
;; Throwable, boolean enableSuppression, boolean writableStackTrace), whose
;; enableSuppression false makes addSuppressed record nothing. #f when C has none
;; for ARGC arguments beyond its public ones.
(define (exc-subclass-ctor c argc)
  (cond
    ((member c '("java.lang.VirtualMachineError" "java.util.concurrent.CompletionException"
                 "java.util.concurrent.ExecutionException"))
     (exc-ctor-full c))
    ((and (fx=? argc 4)
          (member c '("java.lang.Throwable" "java.lang.Exception" "java.lang.RuntimeException" "java.lang.Error")))
     (lambda (m cause suppression? writable?)
       (let ((t (exc-message-cause c m cause)))
         (unless (jolt-truthy? suppression?) (throwable-disable-suppression! t))
         t)))
    (else #f)))

;; toString (str/print) for throwable records: Throwable's "ClassName: message",
;; the ": message" dropped when there is none. Only ExceptionInfo's own toString
;; writes a nil message, as "null", and appends its data. A throwable of another
;; class can carry data here too — a read error keeps its diagnostic position on
;; its RuntimeException — and
;; printing that into its toString broke the text a caller builds from it, the
;; ReaderException's message first among them.
;; A CompilerException's toString is its message alone, then its cause's message
;; on a line of its own when the cause is an IExceptionInfo.
(register-str-render! jolt-ex-info-record?
  (lambda (x)
    (let* ((class-name (jolt-ex-info-record-class-name x))
           (msg (jolt-ex-info-record-message x))
           (data (jolt-ex-info-record-data x)))
      (if (equal? class-name compiler-exception-class)
          (let ((c (jolt-ex-info-record-cause x)))
            (string-append (if (jolt-nil? msg) "" (jolt-str-piece msg))
                           (if (and (jolt-ex-info-record? c)
                                    (member (jolt-ex-info-record-class-name c)
                                            '("clojure.lang.ExceptionInfo" "clojure.lang.Compiler$CompilerException")))
                               (string-append "\n" (let ((m (jolt-ex-info-record-message c)))
                                                      (java-string-of m)))
                               "")))
      (if (equal? class-name "clojure.lang.ExceptionInfo")
          (string-append class-name ": " (java-string-of msg)
                         (if (jolt-nil? data) "" (string-append " " (jolt-str-piece data))))
          (string-append class-name
                         (if (jolt-nil? msg) "" (string-append ": " (jolt-str-piece msg)))))))))

;; ---- java.lang.Throwable: the surface EVERY throwable inherits ---------------
;; On the JVM these are declared on Throwable itself, so every exception class has
;; them by inheritance and no shim ever needs to restate them. jolt had no such
;; place: the method bodies were duplicated across the `condition?` arm in
;; records.ss and dot-object-method in dot-forms.ss, which is exactly how the two
;; drifted — .printStackTrace existed on a raw Chez condition and was missing on
;; every ex-info / (Exception. …) / typed host throwable, and .getLocalizedMessage
;; the other way round. This is the single table both paths call.
;;
;; jolt models a throwable two ways: a jolt-ex-info-record (ex-info, and every
;; typed host throwable via jolt-host-throwable) or a raw Chez condition (an error
;; the host itself raised). Both answer here.
;;
;; jolt-throwable-method returns a BOXED result (a one-element list) or #f for
;; "not a Throwable method", matching dot-object-method — a legitimate nil/#f
;; result has to stay distinguishable from "no such method".
(define (jolt-throwable-message v)
  (cond ((jolt-ex-info-record? v) (jolt-ex-info-record-message v))
        ((condition? v) (condition->message-string v))
        (else jolt-nil)))

;; "class: message", the JVM Throwable.toString. jolt-str-piece already
;; renders an ex-info record that way (source-registry.ss); a raw condition has no
;; class of its own, so its message stands alone.
(define (jolt-throwable-tostring v)
  (if (condition? v) (condition->message-string v) (jolt-str-piece v)))

;; Suppressed throwables live beside the throwable, not in it: a table from the
;; throwable to its list, newest first. The record has no slot for them, and a
;; new field changes the record's uid, which means a re-mint and a state-image
;; layout bump. The same table also covers a raw Chez condition, which has no
;; fields to extend. Several threads can add to one throwable, so every access
;; takes the mutex. The table is an ephemeron one, so a throwable's list goes
;; with it: a weak table holds its values strongly, so a list that reaches back
;; to its own key (a suppresses o, o suppresses a) would never go.
(define throwable-suppressed-tbl (make-ephemeron-eq-hashtable))
(define throwable-suppressed-mu (make-mutex))
(define (throwable-suppressed-list v)
  (reverse (jolt-with-mutex throwable-suppressed-mu
             (hashtable-ref throwable-suppressed-tbl (throwable-identity v) '()))))
;; Throwable.addSuppressed: the self check comes first, as in the JDK, and its
;; IllegalArgumentException carries the throwable as its cause. A non-throwable
;; argument gets here only from a call the compiler did not resolve (a resolved
;; one casts it first, jolt-checkcast above), so it is Class.cast's refusal.

;; A proxy over a throwable class is a reify whose delegate is the base
;; throwable; which of the two a call hands over depends on the route it took,
;; so identity checks compare the throwable underneath.
(define (throwable-identity x)
  (if (and (jreify? x) (jreify-delegate x)) (jreify-delegate x) x))
;; Throwables built with enableSuppression false (the protected 4-argument
;; constructor, which a proxy reaches): addSuppressed still checks its argument
;; and then records nothing. A side table, like the suppressed lists.
(define throwable-no-suppression-tbl (make-ephemeron-eq-hashtable))
(define (throwable-disable-suppression! v)
  (jolt-with-mutex throwable-suppressed-mu
    (hashtable-set! throwable-no-suppression-tbl (throwable-identity v) #t)))
;; A throwable's cause, the JVM way: unset until a constructor or initCause
;; sets it, and settable once. The cause is the record's field (mutable for
;; initCause); a cause set to nil leaves the field nil and marks the error-offset
;; slot with jolt-cause-given-nil (rt.ss); an ExceptionInfo's every constructor
;; passes one. A throwable whose error-offset already holds a ParseException's
;; offset or a detail vector has no room for the mark, so an initCause(nil) on
;; one is remembered in a table, read only by initCause. A raw Chez condition
;; has no fields at all, and its initCause lives in the same table.
(define throwable-cause-tbl (make-ephemeron-eq-hashtable))
;; What R, a throwable record, says of its cause: 'unset, or the cause.
(define (throwable-field-cause r)
  (let ((c (jolt-ex-info-record-cause r)))
    (cond ((not (jolt-nil? c)) c)
          ((eq? (jolt-ex-info-record-error-offset r) jolt-cause-given-nil) jolt-nil)
          ;; eq? for every ex-info this process made; a name read back from
          ;; an image is an equal string
          ((let ((n (jolt-ex-info-record-class-name r)))
             (or (eq? n jolt-ex-info-class-name)
                 (and (string? n) (fx=? (string-length n) 26) (string=? n jolt-ex-info-class-name))))
           jolt-nil)
          (else 'unset))))
(define (throwable-cause v)
  (let ((r (throwable-identity v)))
    (cond ((jolt-ex-info-record? r) (jolt-ex-info-record-cause r))
          ((condition? r)
           (let ((e (jolt-with-mutex throwable-suppressed-mu (hashtable-ref throwable-cause-tbl r #f))))
             (if e (car e) jolt-nil)))
          (else jolt-nil))))
;; Throwable.initCause: the cast of the argument, then the JDK's two checks, in
;; its order, each refusal carrying the throwable as its cause. The check and
;; the write are one step under the mutex, so of two threads only one sets it.
(define (throwable-init-cause! v c)
  (unless (or (jolt-nil? c) (instance-check throwable-type-sym c))
    (jolt-reflect-cast-fail c "java.lang.Throwable"))
  (let* ((k (throwable-identity v))
         (rec? (jolt-ex-info-record? k))
         (outcome
          (jolt-with-mutex throwable-suppressed-mu
            (cond ((or (and rec? (not (eq? (throwable-field-cause k) 'unset)))
                       (hashtable-ref throwable-cause-tbl k #f))
                   'set)
                  ((eq? (throwable-identity c) k) 'self)
                  ((not rec?) (hashtable-set! throwable-cause-tbl k (list c)) 'ok)
                  ((not (jolt-nil? c)) (jolt-ex-info-record-cause-set! k c) 'ok)
                  ((eqv? (jolt-ex-info-record-error-offset k) 0)
                   (jolt-ex-info-record-error-offset-set! k jolt-cause-given-nil) 'ok)
                  (else (hashtable-set! throwable-cause-tbl k (list c)) 'ok)))))
    (case outcome
      ((ok) v)
      ((set) (jolt-throw (jolt-host-throwable "java.lang.IllegalStateException"
                                              (string-append "Can't overwrite cause with "
                                                             (if (jolt-nil? c) "a null" (jolt-throwable-tostring c)))
                                              v)))
      (else (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                             "Self-causation not permitted" v))))))

(define (throwable-add-suppressed! v other)
  (cond
    ((not (or (jolt-nil? other) (instance-check throwable-type-sym other)))
     (jolt-reflect-cast-fail other "java.lang.Throwable"))
    ((eq? (throwable-identity other) (throwable-identity v))
     (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                      "Self-suppression not permitted" other)))
    ((jolt-nil? other)
     (throw-jvm 'NullPointerException "Cannot suppress a null exception."))
    ((jolt-with-mutex throwable-suppressed-mu
       (hashtable-ref throwable-no-suppression-tbl (throwable-identity v) #f))
     (void))
    (else
     (jolt-with-mutex throwable-suppressed-mu
       (let ((k (throwable-identity v)))
         (hashtable-set! throwable-suppressed-tbl k
                         (cons other (hashtable-ref throwable-suppressed-tbl k '())))))))
  jolt-nil)

;; Throwable.printStackTrace: the header line, then the same Clojure backtrace the
;; uncaught reporter prints, then each suppressed throwable laid out as the JDK
;; does: "Suppressed: <toString>" one tab in, its frames and its own suppressed
;; one tab further. jolt prints no "Caused by" chain and elides no common frames,
;; so neither appears here. A throwable already printed anywhere in the walk, a
;; cycle or a second branch, ends in the JDK's CIRCULAR REFERENCE line.
;; Called from a catch clause the throw's captured
;; continuation is still live (the emitted catch runs jolt-catch-complete! only
;; AFTER the body), so the trace is the one that led to this throwable.
;; jolt-backtrace-string lives in source-registry.ss, which loads after this file —
;; a top-level forward reference, resolved at call time.
(define (jolt-throwable-print-stack-trace v port)
  ;; SEEN is one set for the whole walk, as the JDK's dejaVu is: a throwable
  ;; printed on one branch is a circular reference on every later one.
  (jolt-throwable-print-enclosed v port "" "" (box (list (throwable-identity v))))
  jolt-nil)
(define (jolt-throwable-print-enclosed v port prefix caption seen)
  (display prefix port) (display caption port)
  (display (jolt-throwable-tostring v) port)
  (newline port)
  (let ((bt (guard (e (#t #f)) (jolt-throwable-backtrace-string v))))
    (when bt
      (let loop ((i 0) (start 0))
        (cond ((= i (string-length bt))
               (when (< start i) (display prefix port) (display (substring bt start i) port)))
              ((char=? (string-ref bt i) #\newline)
               (display prefix port) (display (substring bt start (+ i 1)) port)
               (loop (+ i 1) (+ i 1)))
              (else (loop (+ i 1) start))))))
  (let ((p (string-append prefix "\t")))
    (for-each
      (lambda (x)
        (if (memq (throwable-identity x) (unbox seen))
            (begin (display p port) (display "Suppressed: [CIRCULAR REFERENCE: " port)
                   (display (jolt-throwable-tostring x) port) (display "]" port) (newline port))
            (begin (set-box! seen (cons (throwable-identity x) (unbox seen)))
                   (jolt-throwable-print-enclosed x port p "Suppressed: " seen))))
      (throwable-suppressed-list v))))

;; The target of a 1-arg .printStackTrace — a PrintStream / PrintWriter shim. Route
;; through the target's own .write, so any writer (io.ss's, a library's) works.
;; rest-args is a JOLT seq, not a Scheme list: passing a raw list made every
;; dispatch miss. A target with no .write raises from there, which is the right
;; report — swallowing it and quietly printing to stderr instead is what hid this.
(define (jolt-throwable-print-to v target)
  (let ((s (let ((p (open-output-string)))
             (jolt-throwable-print-stack-trace v p)
             (get-output-string p))))
    (record-method-dispatch target "write" (jolt-list s))
    jolt-nil))

;; The accessors of the classes that keep values apart from their message: the
;; slot of the detail vector each one reads, or a procedure of the throwable. A
;; name with a leading dot is a public field's, which (.-name e) and (.name e)
;; both read. A FileSystemException thrown without a vector was built from a
;; message alone, which is its file, as its one-argument constructor has it.
(define (exc-data-reader k)
  (lambda (t) (jolt-get (jolt-ex-info-record-data t) k jolt-nil)))
(define throwable-detail-accessors
  `(("FileSystemException" ("getFile" . 0) ("getOtherFile" . 1) ("getReason" . 2))
    ("URISyntaxException" ("getInput" . 0) ("getReason" . 1) ("getIndex" . 2))
    ("java.nio.file.InvalidPathException" ("getInput" . 0) ("getReason" . 1) ("getIndex" . 2))
    ("PatternSyntaxException" ("getDescription" . 0) ("getIndex" . 1) ("getPattern" . 2))
    ("java.sql.BatchUpdateException" ("getUpdateCounts" . 2) ("getLargeUpdateCounts" . 2))
    ("java.sql.SQLException" ("getSQLState" . 0) ("getErrorCode" . 1))
    ("java.time.format.DateTimeParseException" ("getParsedString" . 0) ("getErrorIndex" . 1))
    ("java.nio.charset.MalformedInputException" ("getInputLength" . 0))
    ("java.nio.charset.UnmappableCharacterException" ("getInputLength" . 0))
    ("java.nio.charset.IllegalCharsetNameException" ("getCharsetName" . 0))
    ("java.nio.charset.UnsupportedCharsetException" ("getCharsetName" . 0))
    ("java.util.IllegalFormatConversionException" ("getConversion" . 0) ("getArgumentClass" . 1))
    ("java.util.FormatFlagsConversionMismatchException" ("getFlags" . 0) ("getConversion" . 1))
    ("java.util.IllegalFormatFlagsException" ("getFlags" . 0))
    ("java.util.DuplicateFormatFlagsException" ("getFlags" . 0))
    ("java.util.IllegalFormatPrecisionException" ("getPrecision" . 0))
    ("java.util.IllegalFormatWidthException" ("getWidth" . 0))
    ("java.util.IllegalFormatCodePointException" ("getCodePoint" . 0))
    ("java.util.MissingFormatArgumentException" ("getFormatSpecifier" . 0))
    ("java.util.MissingFormatWidthException" ("getFormatSpecifier" . 0))
    ("java.util.UnknownFormatConversionException" ("getConversion" . 0))
    ("java.lang.TypeNotPresentException" ("typeName" . 0))
    ("java.lang.EnumConstantNotPresentException" ("enumType" . 0) ("constantName" . 1))
    ("java.lang.ExceptionInInitializerError" ("getException" . ,(lambda (t) (throwable-cause t))))
    ("java.lang.reflect.InvocationTargetException" ("getTargetException" . ,(lambda (t) (throwable-cause t))))
    ("java.lang.reflect.UndeclaredThrowableException" ("getUndeclaredThrowable" . ,(lambda (t) (throwable-cause t))))
    ("java.util.MissingResourceException" ("getClassName" . 0) ("getKey" . 1))
    ("clojure.lang.ArityException" (".actual" . 0) (".name" . 1))
    ("clojure.lang.LispReader$ReaderException" (".line" . ,(exc-data-reader exc-kw-line))
     (".column" . ,(exc-data-reader exc-kw-column)) (".data" . ,(lambda (t) (jolt-ex-info-record-data t))))
    ("clojure.lang.Compiler$CompilerException" (".source" . ,(exc-data-reader exc-kw-source))
     (".line" . ,(exc-data-reader exc-kw-line)) (".data" . ,(lambda (t) (jolt-ex-info-record-data t))))))
(define (throwable-detail-field? name) (char=? (string-ref name 0) #\.))
;; the spelling a call uses -> ((class . slot or procedure) ...)
(define throwable-detail-tbl
  (let ((t (make-hashtable string-hash string=?)))
    (define (add! name class slot)
      (hashtable-set! t name (append (hashtable-ref t name '()) (list (cons class slot)))))
    (for-each
      (lambda (row)
        (for-each
          (lambda (a)
            (if (throwable-detail-field? (car a))
                (let ((bare (substring (car a) 1 (string-length (car a)))))
                  (add! bare (car row) (cdr a))
                  (add! (string-append "-" bare) (car row) (cdr a)))
                (add! (car a) (car row) (cdr a))))
          (cdr row)))
      throwable-detail-accessors)
    t))
;; What an accessor answers for a throwable built without a detail vector (one
;; raised through jolt.host/throwable with just a message).
(define (throwable-detail-default name obj)
  (cond ((string=? name "getFile") (jolt-ex-info-record-message obj))
        ((string=? name "getErrorCode") 0)
        (else jolt-nil)))
;; The value an accessor hands out of a slot. A stored array is copied per call
;; (getUpdateCounts copies on the JVM); the arrays are a later file's, so
;; host-static-classes.ss installs the copy alongside the ctor that stores them.
(define throwable-detail-value (lambda (name v) v))
(define (throwable-detail-method obj name)
  (and (jolt-ex-info-record? obj)
       (let loop ((cs (hashtable-ref throwable-detail-tbl name '())))
         (cond
           ((null? cs) #f)
           ((exception-isa? (jolt-ex-info-record-class-name obj) (caar cs))
            (let ((slot (cdar cs)) (d (jolt-ex-info-record-error-offset obj)))
              (list
               (cond ((procedure? slot) (slot obj))
                     ((vector? d) (throwable-detail-value name (or (vector-ref d slot) jolt-nil)))
                     (else (throwable-detail-default name obj))))))
           (else (loop (cdr cs)))))))

;; SQLException.getNextException: the detail vector's fourth slot, nil when
;; nothing was chained (or the exception has no detail vector).
(define (sql-exception-next obj)
  (let ((d (and (jolt-ex-info-record? obj) (jolt-ex-info-record-error-offset obj))))
    (if (and (vector? d) (fx>= (vector-length d) 4) (vector-ref d 3))
        (vector-ref d 3)
        jolt-nil)))
;; SQLException.setNextException adds ex at the end of the chain, as the JDK
;; does, after Class.cast's check of its argument (nil passes and chains
;; nothing). An exception raised without a detail vector gets one, with the
;; defaults its accessors answered (no SQLState, vendor code 0); an
;; initCause(nil) mark the slot held moves to throwable-cause-tbl, where
;; initCause looks for a cause set on a throwable with no room for the mark.
(define (sql-exception? x)
  (and (jolt-ex-info-record? x)
       (exception-isa? (jolt-ex-info-record-class-name x) "java.sql.SQLException")))
(define (sql-exception-append-next! obj ex)
  (unless (or (jolt-nil? ex) (sql-exception? ex))
    (jolt-reflect-cast-fail ex "java.sql.SQLException"))
  (let loop ((cur obj))
    (let ((n (sql-exception-next cur)))
      (if (jolt-nil? n)
          (let ((d (jolt-ex-info-record-error-offset cur)))
            (cond ((and (vector? d) (fx>= (vector-length d) 4)) (vector-set! d 3 ex))
                  ((vector? d)
                   (let ((v (make-vector 4 jolt-nil)))
                     (do ((i 0 (fx+ i 1))) ((fx= i (vector-length d))) (vector-set! v i (vector-ref d i)))
                     (vector-set! v 3 ex)
                     (jolt-ex-info-record-error-offset-set! cur v)))
                  (else
                   (when (eq? d jolt-cause-given-nil)
                     (jolt-with-mutex throwable-suppressed-mu
                       (hashtable-set! throwable-cause-tbl cur (list jolt-nil))))
                   (jolt-ex-info-record-error-offset-set! cur (vector jolt-nil 0 jolt-nil ex)))))
          (loop n)))))

;; SQLException is Iterable: each exception of the next chain, followed by the
;; causes under it.
(define (sql-exception-throwables obj)
  (let loop ((e obj) (acc '()))
    (if (jolt-nil? e)
        (reverse acc)
        (loop (sql-exception-next e)
              (let causes ((c (throwable-cause e)) (acc (cons e acc)))
                (if (jolt-nil? c) acc (causes (throwable-cause c) (cons c acc))))))))
(register-seq-arm-last! sql-exception? (lambda (x) (list->cseq (sql-exception-throwables x))))

(define throwable-method-arities
  '(("getMessage" 0) ("getLocalizedMessage" 0) ("toString" 0) ("getCause" 0)
    ("initCause" 1) ("getStackTrace" 0) ("setStackTrace" 1) ("getSuppressed" 0)
    ("addSuppressed" 1) ("fillInStackTrace" 0) ("printStackTrace" 0 1)))

(define (throwable-method obj name args)
  (let ((row (assoc name throwable-method-arities)))
    (and (or (not row) (memv (length args) (cdr row))) (throwable-method/args obj name args))))
(define (throwable-method/args obj name args)
  (cond
    ((or (string=? name "getMessage") (string=? name "getLocalizedMessage"))
     (list (jolt-throwable-message obj)))
    ((string=? name "toString") (list (jolt-throwable-tostring obj)))
    ((string=? name "getCause") (list (throwable-cause obj)))
    ;; IExceptionInfo.getData: what ex-data reads, on the classes that have it
    ((and (string=? name "getData") (null? args) (jolt-ex-info-record? obj)
          (exception-isa? (jolt-ex-info-record-class-name obj) "clojure.lang.IExceptionInfo"))
     (list (jolt-ex-info-record-data obj)))
    ((and (string=? name "initCause") (pair? args) (null? (cdr args)))
     (list (throwable-init-cause! obj (car args))))
    ;; java.sql.SQLException chaining: the next exception is the detail
    ;; vector's fourth slot (host-static-classes.ss make-sql-exc-ctor).
    ((string=? name "getNextException") (list (sql-exception-next obj)))
    ((and (string=? name "setNextException") (pair? args) (null? (cdr args)) (sql-exception? obj))
     (sql-exception-append-next! obj (car args))
     (list jolt-nil))
    ;; java.text.ParseException.getErrorOffset — the int its ctor stashed.
    ((string=? name "getErrorOffset")
     (list (if (and (jolt-ex-info-record? obj) (fixnum? (jolt-ex-info-record-error-offset obj)))
               (jolt-ex-info-record-error-offset obj)
               0)))
    ;; The frames printStackTrace renders, as elements: the ones that map to
    ;; Clojure source, from the continuation the throwable was thrown with
    ;; (source-registry.ss). A tail call leaves no frame to report, so a caller
    ;; erased by one is missing, as it is from Thread.getStackTrace.
    ;; A StackTraceElement[], as the JVM's is (jolt-ref-array).
    ((string=? name "getStackTrace")
     (list (jolt-ref-array (jolt-throwable-stack-trace obj) "java.lang.StackTraceElement")))
    ;; Throwable.setStackTrace: the elements getStackTrace answers from now on,
    ;; a rethrow included (the capture slot keeps its first value). A copy of
    ;; the array, as the JVM's is; a null array is its NullPointerException.
    ;; slingshot's wrap sets an ex-info's trace to the thrown object's.
    ((and (string=? name "setStackTrace") (pair? args) (null? (cdr args))
          (jolt-ex-info-record? obj))
     (when (jolt-nil? (car args))
       (throw-jvm 'NullPointerException "stackTrace"))
     (jolt-ex-info-record-capture-set!
      obj (cons 'elements (apply jolt-vector (seq->list (jolt-seq (car args))))))
     (list jolt-nil))
    ((string=? name "getSuppressed")
     (list (jolt-ref-array (throwable-suppressed-list obj) "java.lang.Throwable")))
    ((and (string=? name "addSuppressed") (pair? args))
     (list (throwable-add-suppressed! obj (car args))))
    ;; JVM contract is "returns this"; jolt has no stack to refill.
    ((string=? name "fillInStackTrace") (list obj))
    ((string=? name "printStackTrace")
     (list (if (pair? args)
               (jolt-throwable-print-to obj (car args))
               (jolt-throwable-print-stack-trace obj (current-error-port)))))
    (else (throwable-detail-method obj name))))

;; Broad-catch fallback for catch-clause dispatch (analyze-try desugars
;; (catch C e …) to (or (instance? C e) (__catch-broad? "C" e))). A raised value
;; that is no throwable at all (a throw of a keyword or a string) carries no
;; exception class, so instance? can't place it; a Clojure (catch C e) over such
;; a value matches when C is RuntimeException (or a subclass) / Exception /
;; Throwable. Typed throwables (ex-info records, (SomeException. …), and every
;; host fault by the time a catch binds it — host-faults.ss) are recognized by
;; instance? as Throwable, so untyped? is false and they dispatch precisely
;; through the instance? arm instead.
(define throwable-type-sym (jolt-symbol #f "Throwable"))
(define (simple-class-name nm)
  (let loop ((i (- (string-length nm) 1)))
    (cond ((< i 0) nm)
          ((char=? (string-ref nm i) #\.) (substring nm (+ i 1) (string-length nm)))
          (else (loop (- i 1))))))
(define (jolt-catch-broad? nm v)
  (and (not (instance-check throwable-type-sym v))
       (let ((s (simple-class-name nm)))
         (or (exception-isa? s "RuntimeException")
             (string=? s "Exception")
             (string=? s "Throwable")))))
(def-var! "clojure.core" "__catch-broad?"
  (lambda (nm v) (if (jolt-catch-broad? nm v) #t #f)))

;; atoms.ss's ARef.validate wraps a checked exception: an Exception that is not
;; a RuntimeException, by the same instance? a catch clause dispatches on.
(define exception-type-sym (jolt-symbol #f "java.lang.Exception"))
(define runtime-exception-type-sym (jolt-symbol #f "java.lang.RuntimeException"))
(set! jolt-checked-exception?
  (lambda (v)
    (and (instance-check exception-type-sym v)
         (not (instance-check runtime-exception-type-sym v)))))

;; ---- the JDK signatures jolt models ------------------------------------------
;; What the JVM compiler knows of a method from its class file: the parameter
;; classes a resolved call casts its arguments to (register-method-params!), and
;; the class a call's result has (a return class, or a static method's), which
;; is what lets a call on that result resolve in turn. The shims stay where they
;; are; this is only the part the compiler reads, in the one file both hosts
;; load. A method appears only with its whole overload set at an arity, since
;; one missing overload would make a reflective call look resolved.
;; Throwable
(register-method-params! "java.lang.Throwable" "addSuppressed" '("java.lang.Throwable"))
(register-method-params! "java.lang.Throwable" "initCause" '("java.lang.Throwable") "java.lang.Throwable")
(register-method-params! "java.lang.Object" "toString" '() "java.lang.String")
;; SQLException
(register-method-params! "java.sql.SQLException" "setNextException" '("java.sql.SQLException"))
(register-method-params! "java.sql.SQLException" "getNextException" '() "java.sql.SQLException")
;; StringBuilder/StringBuffer append, every overload JDK 21 has, so a call the
;; JVM compiler finds ambiguous ((.append sb (byte 97)) fits int and long) is
;; refused here too
(for-each
 (lambda (cls)
   (for-each (lambda (ps) (register-method-params! cls "append" ps cls))
             '(("java.lang.Object") ("java.lang.String") ("java.lang.StringBuffer")
               ("java.lang.CharSequence") ("java.lang.CharSequence" "int" "int") ("[C")
               ("[C" "int" "int") ("boolean") ("char") ("int") ("long") ("float") ("double"))))
 '("java.lang.StringBuilder" "java.lang.StringBuffer"))
;; The members with an Object overload and a char[] one: an array the compiler types
;; as an Object is its toString, one it types as a char[] is its characters, and a
;; nil there is refused. Each of the two has a row, NAME(Object) and NAME([C); by
;; NAME the value decides, as it does for the Reflector.
(define (register-object-and-chars-entries! cls method before)
  (register-overload-entry! cls method (append before '("java.lang.Object")) (string-append method "(Object)"))
  (register-overload-entry! cls method (append before '("[C")) (string-append method "([C)")))
(for-each
 (lambda (cls)
   (register-object-and-chars-entries! cls "append" '())
   (register-overload-entry! cls "append" '("[C" "int" "int") "append([C)")
   (register-object-and-chars-entries! cls "insert" '("int"))
   (register-overload-entry! cls "insert" '("int" "[C" "int" "int") "insert([C)")
   (for-each (lambda (ps) (register-method-params! cls "insert" (cons "int" ps) cls))
             '(("java.lang.Object") ("java.lang.String") ("java.lang.CharSequence")
               ("java.lang.CharSequence" "int" "int") ("[C") ("[C" "int" "int")
               ("boolean") ("char") ("int") ("long") ("float") ("double"))))
 '("java.lang.StringBuilder" "java.lang.StringBuffer"))
(register-object-and-chars-entries! "java.lang.String" "valueOf" '())
(for-each
 (lambda (cls)
   (register-method-params! cls "println" '())
   (for-each (lambda (m)
               (register-object-and-chars-entries! cls m '())
               (for-each (lambda (p) (register-method-params! cls m (list p)))
                         '("java.lang.Object" "java.lang.String" "[C" "boolean" "char" "int"
                           "long" "float" "double")))
             '("print" "println")))
 '("java.io.PrintStream" "java.io.PrintWriter"))
;; compareTo on the Comparables whose parameter is their own class
(for-each (lambda (c) (register-method-params! c "compareTo" (list c)))
          '("java.lang.Long" "java.lang.Double" "java.lang.Float" "java.lang.String"
            "java.lang.Character" "java.io.File" "java.util.UUID" "java.net.URI"
            "java.math.BigDecimal"))
;; BigDecimal
(register-method-params! "java.math.BigDecimal" "min" '("java.math.BigDecimal") "java.math.BigDecimal")
(register-method-params! "java.math.BigDecimal" "max" '("java.math.BigDecimal") "java.math.BigDecimal")
;; the members whose only overload at an arity takes a BigDecimal (and a
;; MathContext): a call on a known BigDecimal casts its operand, as javac's
;; checkcast does
(for-each (lambda (m)
            (register-method-params! "java.math.BigDecimal" m '("java.math.BigDecimal") "java.math.BigDecimal"))
          '("add" "subtract" "multiply" "divide" "remainder" "divideToIntegralValue"))
(register-method-params! "java.math.BigDecimal" "divideAndRemainder" '("java.math.BigDecimal") "[Ljava.math.BigDecimal;")
(for-each (lambda (m)
            (register-method-params! "java.math.BigDecimal" m '("java.math.BigDecimal" "java.math.MathContext")
                                     "java.math.BigDecimal"))
          '("add" "subtract" "multiply" "remainder" "divideToIntegralValue"))
(register-method-params! "java.math.BigDecimal" "divideAndRemainder" '("java.math.BigDecimal" "java.math.MathContext")
                         "[Ljava.math.BigDecimal;")
;; the one-argument members whose only overload takes a MathContext
(for-each (lambda (m) (register-method-params! "java.math.BigDecimal" m '("java.math.MathContext") "java.math.BigDecimal"))
          '("round" "sqrt" "plus" "abs" "negate"))
(register-static-method! "java.math.BigDecimal" "valueOf" '("long") "java.math.BigDecimal")
(register-static-method! "java.math.BigDecimal" "valueOf" '("double") "java.math.BigDecimal")
(register-static-method! "java.math.BigDecimal" "valueOf" '("long" "int") "java.math.BigDecimal")
;; String
(for-each (lambda (m) (register-method-params! "java.lang.String" m '() "java.lang.String"))
          '("toUpperCase" "toLowerCase" "trim" "strip" "stripLeading" "stripTrailing" "intern"))
(register-method-params! "java.lang.String" "concat" '("java.lang.String") "java.lang.String")
;; the no-argument ones with a primitive result, which the JVM compiles as
;; primitive: (let [^long n (.length s)] ...) is a primitive initializer
;; (analyzer hints.clj prim-init-cast-kind)
(register-method-params! "java.lang.String" "length" '() "int")
(register-method-params! "java.lang.String" "isEmpty" '() "boolean")
(register-method-params! "java.lang.String" "isBlank" '() "boolean")
(register-method-params! "java.lang.Object" "hashCode" '() "int")
(for-each (lambda (p) (register-static-method! "java.lang.String" "valueOf" (list p) "java.lang.String"))
          '("java.lang.Object" "boolean" "char" "int" "long" "float" "double"))
(register-static-method! "java.lang.String" "valueOf" '("[C") "java.lang.String")
(register-static-method! "java.lang.String" "copyValueOf" '("[C") "java.lang.String")
(register-static-method! "java.lang.String" "copyValueOf" '("[C" "int" "int") "java.lang.String")
(register-static-method! "java.lang.String" "valueOf" '("[C" "int" "int") "java.lang.String")
(register-static-method! "java.lang.String" "join" '("java.lang.CharSequence" "[Ljava.lang.CharSequence;") "java.lang.String")
(register-static-method! "java.lang.String" "join" '("java.lang.CharSequence" "java.lang.Iterable") "java.lang.String")
;; Arrays.copyOf and copyOfRange answer an array of the class of the one they are given; of
;; one the compiler has no class for, an Object.
(for-each (lambda (c)
            (register-static-method! "java.util.Arrays" "copyOf" (list c "int") c)
            (register-static-method! "java.util.Arrays" "copyOfRange" (list c "int" "int") c))
          '("[C" "[B" "[S" "[I" "[J" "[F" "[D" "[Z" "[Ljava.lang.Object;"))
;; String/format is not here: jolt takes a varargs member's trailing arguments
;; loose as well as in an array (host-static.ss varargs rows, a documented
;; permissive divergence), and resolving it to one of the JDK's two overloads
;; would cast a loose argument as that overload's Locale or Object[].
;; the boxed numbers and Character
(for-each (lambda (c p)
            (register-static-method! c "valueOf" (list p) c)
            (register-static-method! c "valueOf" '("java.lang.String") c))
          '("java.lang.Long" "java.lang.Double" "java.lang.Float")
          '("long" "double" "float"))
(register-static-method! "java.lang.Long" "valueOf" '("java.lang.String" "int") "java.lang.Long")
(for-each (lambda (c) (register-reflect-entry! c "valueOf" 1 "valueOf(reflect)"))
          '("java.lang.Long" "java.lang.Double" "java.lang.Float"))
(register-static-method! "java.lang.Long" "decode" '("java.lang.String") "java.lang.Long")
;; Statics registered a row at a time: a method and its overloads, each a
;; string of class letters, return class first: D double, F float, J long,
;; I int, C char, Z boolean, O Object, N Number, B BigInteger, S String, A char[].
;; A return class may be a primitive, which the analyzer types an argument by
;; (hints.clj jvm-type).
(define (register-static-rows! cls rows)
  (let ((letter (lambda (ch)
                  (case ch
                    ((#\D) "double") ((#\F) "float") ((#\J) "long") ((#\I) "int")
                    ((#\C) "char") ((#\Z) "boolean") ((#\A) "[C")
                    ((#\O) "java.lang.Object") ((#\N) "java.lang.Number")
                    ((#\S) "java.lang.String") (else "java.math.BigInteger")))))
    (for-each
     (lambda (row)
       (for-each (lambda (sig)
                   (let ((cs (map letter (string->list sig))))
                     (register-static-method! cls (car row) (cdr cs) (car cs))))
                 (cdr row)))
     rows)))
;; clojure.lang.Numbers, the statics clojure.core's arithmetic inlines to on the
;; JVM ((* x 2.0) is Numbers.multiply(Object, double)), so the analyzer types
;; such a call's result as the JVM compiler does.
(register-static-rows! "clojure.lang.Numbers"
 '(("add" "DDD" "DDJ" "DDO" "DJD" "DOD" "JJJ" "NJO" "NOJ" "NOO")
   ("addP" "DDD" "DDJ" "DDO" "DJD" "DOD" "NJJ" "NJO" "NOJ" "NOO")
   ("minus" "DD" "DDD" "DDJ" "DDO" "DJD" "DOD" "JJ" "JJJ" "NJO" "NO" "NOJ" "NOO")
   ("minusP" "DD" "DDD" "DDJ" "DDO" "DJD" "DOD" "NJ" "NJJ" "NJO" "NO" "NOJ" "NOO")
   ("multiply" "DDD" "DDJ" "DDO" "DJD" "DOD" "JJJ" "NJO" "NOJ" "NOO")
   ("multiplyP" "DDD" "DDJ" "DDO" "DJD" "DOD" "NJJ" "NJO" "NOJ" "NOO")
   ("divide" "DDD" "DDJ" "DDO" "DJD" "DOD" "NBB" "NJJ" "NJO" "NOJ" "NOO")
   ("inc" "DD" "JJ" "NO") ("incP" "DD" "NJ" "NO")
   ("dec" "DD" "JJ" "NO") ("decP" "DD" "NJ" "NO")
   ("max" "DDD" "JJJ" "ODJ" "ODO" "OJD" "OJO" "OOD" "OOJ" "OOO")
   ("min" "DDD" "JJJ" "ODJ" "ODO" "OJD" "OJO" "OOD" "OOJ" "OOO")
   ("abs" "DD" "JJ" "NO")
   ("quotient" "DDD" "DDJ" "DJD" "JJJ" "NDO" "NJO" "NOD" "NOJ" "NOO")
   ("remainder" "DDD" "DDJ" "DJD" "JJJ" "NDO" "NJO" "NOD" "NOJ" "NOO")
   ("unchecked_add" "DDD" "DDJ" "DDO" "DJD" "DOD" "JJJ" "NJO" "NOJ" "NOO")
   ("unchecked_minus" "DD" "DDD" "DDJ" "DDO" "DJD" "DOD" "JJ" "JJJ" "NJO" "NO" "NOJ" "NOO")
   ("unchecked_multiply" "DDD" "DDJ" "DDO" "DJD" "DOD" "JJJ" "NJO" "NOJ" "NOO")
   ("unchecked_inc" "DD" "JJ" "NO") ("unchecked_dec" "DD" "JJ" "NO")))
;; java.lang.Math and StrictMath, every public static JDK 21 has (PI, E and TAU
;; as no-argument ones, which is how the analyzer asks for a field's class),
;; each name's overloads in the order JDK 21's Class.getMethods lists them: the
;; Reflector keeps the first of two that fit equally well, so the order is
;; its tie-break (an untyped Long to Math/floorMod takes the int overload).
(register-static-rows! "java.lang.Math"
 '(("abs" "DD" "FF" "JJ" "II") ("absExact" "JJ" "II") ("acos" "DD")
   ("addExact" "JJJ" "III") ("asin" "DD") ("atan" "DD") ("atan2" "DDD")
   ("cbrt" "DD") ("ceil" "DD") ("ceilDiv" "JJJ" "JJI" "III")
   ("ceilDivExact" "JJJ" "III") ("ceilMod" "JJJ" "IJI" "III")
   ("clamp" "FFFF" "JJJJ" "DDDD" "IJII") ("copySign" "DDD" "FFF") ("cos" "DD")
   ("cosh" "DD") ("decrementExact" "II" "JJ") ("divideExact" "III" "JJJ")
   ("exp" "DD") ("expm1" "DD") ("floor" "DD") ("floorDiv" "JJJ" "JJI" "III")
   ("floorDivExact" "JJJ" "III") ("floorMod" "III" "IJI" "JJJ")
   ("fma" "DDDD" "FFFF") ("getExponent" "ID" "IF") ("hypot" "DDD")
   ("IEEEremainder" "DDD") ("incrementExact" "JJ" "II") ("log" "DD")
   ("log10" "DD") ("log1p" "DD") ("max" "DDD" "FFF" "JJJ" "III")
   ("min" "DDD" "FFF" "JJJ" "III") ("multiplyExact" "JJJ" "JJI" "III")
   ("multiplyFull" "JII") ("multiplyHigh" "JJJ") ("negateExact" "II" "JJ")
   ("nextAfter" "FFD" "DDD") ("nextDown" "DD" "FF") ("nextUp" "DD" "FF")
   ("pow" "DDD") ("random" "D") ("rint" "DD") ("round" "IF" "JD")
   ("scalb" "FFI" "DDI") ("signum" "DD" "FF") ("sin" "DD") ("sinh" "DD")
   ("sqrt" "DD") ("subtractExact" "JJJ" "III") ("tan" "DD") ("tanh" "DD")
   ("toDegrees" "DD") ("toIntExact" "IJ") ("toRadians" "DD") ("ulp" "DD" "FF")
   ("unsignedMultiplyHigh" "JJJ") ("PI" "D") ("E" "D") ("TAU" "D")))
(register-static-rows! "java.lang.StrictMath"
 '(("abs" "DD" "FF" "JJ" "II") ("absExact" "JJ" "II") ("acos" "DD")
   ("addExact" "JJJ" "III") ("asin" "DD") ("atan" "DD") ("atan2" "DDD")
   ("cbrt" "DD") ("ceil" "DD") ("ceilDiv" "JJJ" "JJI" "III")
   ("ceilDivExact" "JJJ" "III") ("ceilMod" "JJJ" "IJI" "III")
   ("clamp" "FFFF" "DDDD" "JJJJ" "IJII") ("copySign" "DDD" "FFF") ("cos" "DD")
   ("cosh" "DD") ("decrementExact" "II" "JJ") ("divideExact" "III" "JJJ")
   ("exp" "DD") ("expm1" "DD") ("floor" "DD") ("floorDiv" "III" "JJJ" "JJI")
   ("floorDivExact" "III" "JJJ") ("floorMod" "IJI" "III" "JJJ")
   ("fma" "DDDD" "FFFF") ("getExponent" "IF" "ID") ("hypot" "DDD")
   ("IEEEremainder" "DDD") ("incrementExact" "JJ" "II") ("log" "DD")
   ("log10" "DD") ("log1p" "DD") ("max" "FFF" "III" "DDD" "JJJ")
   ("min" "FFF" "III" "DDD" "JJJ") ("multiplyExact" "JJJ" "JJI" "III")
   ("multiplyFull" "JII") ("multiplyHigh" "JJJ") ("negateExact" "II" "JJ")
   ("nextAfter" "FFD" "DDD") ("nextDown" "FF" "DD") ("nextUp" "DD" "FF")
   ("pow" "DDD") ("random" "D") ("rint" "DD") ("round" "IF" "JD")
   ("scalb" "FFI" "DDI") ("signum" "FF" "DD") ("sin" "DD") ("sinh" "DD")
   ("sqrt" "DD") ("subtractExact" "III" "JJJ") ("tan" "DD") ("tanh" "DD")
   ("toDegrees" "DD") ("toIntExact" "IJ") ("toRadians" "DD") ("ulp" "DD" "FF")
   ("unsignedMultiplyHigh" "JJJ") ("PI" "D") ("E" "D") ("TAU" "D")))
;; the int overloads whose answer is not the long one's: an int result wraps or
;; overflows at 32 bits. A call resolved to one, or reflected to one, calls its
;; own member (math.ss).
(for-each
 (lambda (cls)
   (for-each
    (lambda (m)
      (register-overload-entry! cls (car m) (cadr m) (string-append (car m) "(int)")))
    '(("abs" ("int")) ("absExact" ("int")) ("addExact" ("int" "int"))
      ("subtractExact" ("int" "int")) ("multiplyExact" ("int" "int"))
      ("incrementExact" ("int")) ("decrementExact" ("int")) ("negateExact" ("int"))
      ("divideExact" ("int" "int")) ("floorDivExact" ("int" "int"))
      ("ceilDivExact" ("int" "int")) ("floorDiv" ("int" "int")) ("ceilDiv" ("int" "int")))))
 '("java.lang.Math" "java.lang.StrictMath"))
;; System's clocks are primitive longs: (Math/round (System/currentTimeMillis))
;; fits no overload, as on the JVM
(register-static-rows! "java.lang.System" '(("currentTimeMillis" "J") ("nanoTime" "J")))
;; the boxed numbers' parsers, and Integer/valueOf
(register-static-rows! "java.lang.Integer" '(("parseInt" "IS" "ISI")))
(register-static-rows! "java.lang.Long" '(("parseLong" "JS" "JSI")))
(register-static-rows! "java.lang.Double"
 '(("parseDouble" "DS") ("sum" "DDD") ("max" "DDD") ("min" "DDD") ("longBitsToDouble" "DJ")))
;; Number's primitive accessors, which every boxed number and BigDecimal, Ratio
;; and BigInt inherit: a receiver of a known class types (.doubleValue x) a
;; primitive double, as the JVM compiler resolves it.
(for-each (lambda (m r) (register-method-params! "java.lang.Number" m '() r))
          '("doubleValue" "floatValue" "longValue" "intValue" "shortValue" "byteValue")
          '("double" "float" "long" "int" "short" "byte"))
(register-static-rows! "java.lang.Float" '(("parseFloat" "FS")))
;; Float's statics over float parameters (math.ss float-member): (name member
;; return params). valueOf(float) has its own member, since the shim named
;; valueOf is the Reflector's.
(float-d2f-entries "java.lang.Float" "Float"
 '(("isNaN" "isNaN" "boolean" ("float")) ("isInfinite" "isInfinite" "boolean" ("float"))
   ("isFinite" "isFinite" "boolean" ("float")) ("toString" "toString" "java.lang.String" ("float"))
   ("compare" "compare" "int" ("float" "float")) ("floatToIntBits" "floatToIntBits" "int" ("float"))
   ("floatToRawIntBits" "floatToRawIntBits" "int" ("float"))
   ("sum" "sum" "float" ("float" "float")) ("max" "max" "float" ("float" "float"))
   ("min" "min" "float" ("float" "float")) ("hashCode" "hashCode" "int" ("float"))
   ("valueOf" "valueOf(float)" "java.lang.Float" ("float"))
   ("toHexString" "toHexString" "java.lang.String" ("float"))
   ("floatToFloat16" "floatToFloat16" "short" ("float"))))
(for-each (lambda (p) (register-static-method! "java.lang.Integer" "valueOf" p "java.lang.Integer"))
          '(("java.lang.String") ("int") ("java.lang.String" "int")))
(register-static-method! "java.lang.Character" "valueOf" '("char") "java.lang.Character")
;; Character's statics over chars and ints, every overload JDK 21 has of the
;; members jolt registers, in Class.getMethods order. A call the compiler resolves
;; from its arguments' classes unboxes them as the JVM's does: a ^Character nil
;; to isDigit is isDigit(char) and fails unboxing, a NullPointerException, where
;; an untyped one is the Reflector's "No matching method" (host-static.ss
;; nil-prim rows). A member with one overload is left out: the JVM compiler
;; resolves it whatever the argument, and its shim unboxes the way that call
;; does ((Character/isAlphabetic \a) is a ClassCastException), at no cost to a
;; call that passes the right kind.
(register-static-rows! "java.lang.Character"
 '(("isJavaIdentifierStart" "ZI" "ZC") ("isJavaIdentifierPart" "ZI" "ZC") ("toString" "SI" "SC")
   ("isDigit" "ZC" "ZI") ("isLowerCase" "ZC" "ZI") ("isUpperCase" "ZI" "ZC")
   ("isWhitespace" "ZC" "ZI") ("toLowerCase" "II" "CC") ("toUpperCase" "II" "CC")
   ("getType" "IC" "II") ("isLetter" "ZC" "ZI") ("isLetterOrDigit" "ZI" "ZC")
   ("isTitleCase" "ZI" "ZC") ("isDefined" "ZC" "ZI") ("toTitleCase" "CC" "II")
   ("digit" "ICI" "III") ("getNumericValue" "II" "IC") ("isSpaceChar" "ZC" "ZI")
   ("isISOControl" "ZI" "ZC")))
;; and the members with several overloads at one count that char-props.ss and
;; host-static-methods.ss add, with the rest of their overloads
(for-each
 (lambda (row) (register-static-method! "java.lang.Character" (car row) (cadr row) (caddr row)))
 '(("getDirectionality" ("char") "byte") ("getDirectionality" ("int") "byte")
   ("isMirrored" ("char") "boolean") ("isMirrored" ("int") "boolean")
   ("isUnicodeIdentifierStart" ("char") "boolean") ("isUnicodeIdentifierStart" ("int") "boolean")
   ("isUnicodeIdentifierPart" ("char") "boolean") ("isUnicodeIdentifierPart" ("int") "boolean")
   ("isIdentifierIgnorable" ("char") "boolean") ("isIdentifierIgnorable" ("int") "boolean")
   ("codePointBefore" ("[C" "int") "int") ("codePointBefore" ("java.lang.CharSequence" "int") "int")
   ("codePointBefore" ("[C" "int" "int") "int")
   ("codePointCount" ("[C" "int" "int") "int") ("codePointCount" ("java.lang.CharSequence" "int" "int") "int")
   ("offsetByCodePoints" ("java.lang.CharSequence" "int" "int") "int")
   ("offsetByCodePoints" ("[C" "int" "int" "int" "int") "int")))
;; the unsigned parsers and the system-property reads, every overload
(for-each
 (lambda (row) (register-static-method! (car row) (cadr row) (caddr row) (cadddr row)))
 '(("java.lang.Integer" "parseUnsignedInt" ("java.lang.String") "int")
   ("java.lang.Integer" "parseUnsignedInt" ("java.lang.String" "int") "int")
   ("java.lang.Integer" "parseUnsignedInt" ("java.lang.CharSequence" "int" "int" "int") "int")
   ("java.lang.Long" "parseUnsignedLong" ("java.lang.String") "long")
   ("java.lang.Long" "parseUnsignedLong" ("java.lang.String" "int") "long")
   ("java.lang.Long" "parseUnsignedLong" ("java.lang.CharSequence" "int" "int" "int") "long")
   ("java.lang.Integer" "getInteger" ("java.lang.String") "java.lang.Integer")
   ("java.lang.Integer" "getInteger" ("java.lang.String" "int") "java.lang.Integer")
   ("java.lang.Integer" "getInteger" ("java.lang.String" "java.lang.Integer") "java.lang.Integer")
   ("java.lang.Long" "getLong" ("java.lang.String") "java.lang.Long")
   ("java.lang.Long" "getLong" ("java.lang.String" "java.lang.Long") "java.lang.Long")
   ("java.lang.Long" "getLong" ("java.lang.String" "long") "java.lang.Long")
   ("java.lang.Boolean" "getBoolean" ("java.lang.String") "boolean")))
;; The overloads that one-argument calls on jolt's collections pick among by
;; the receiver's static class. A map is an Iterable and a java.util.Map, so a
;; map literal's (.forEach m f) fits both forEach and is a compile error, while
;; a ^java.util.Map receiver resolves to Map.forEach, called through
;; jolt.host/map-for-each (records-dispatch.ss). A Collection's toArray takes an
;; Object[] or an IntFunction, so a nil to one whose class is known fits both.
(register-method-sig! "java.lang.Iterable" "forEach" #f '("java.util.function.Consumer") #f)
(register-method-sig! "java.util.Map" "forEach" #f '("java.util.function.BiConsumer") #f)
(register-overload-entry! "java.util.Map" "forEach" '("java.util.function.BiConsumer") "map-for-each")
(register-method-sig! "java.util.Collection" "toArray" #f '() "[Ljava.lang.Object;")
(register-method-sig! "java.util.Collection" "toArray" #f '("[Ljava.lang.Object;") "[Ljava.lang.Object;")
(register-method-sig! "java.util.Collection" "toArray" #f '("java.util.function.IntFunction") "[Ljava.lang.Object;")
(register-overload-entry! "java.util.Collection" "toArray" '("java.util.function.IntFunction") "collection-to-array")
;; List.remove(int) takes the element at an index out, and Collection.remove(Object),
;; which a List has too, the first equal element. "remove" by name is the second,
;; the one the Reflector picks for a boxed number and for a target the compiler
;; cannot type; a call whose target is a List and whose argument is a primitive
;; integer takes the list's "remove(int)".
(register-method-sig! "java.util.Collection" "size" #f '() "int")
(register-method-sig! "java.util.List" "remove" #f '("int") "java.lang.Object")
(register-method-sig! "java.util.Collection" "remove" #f '("java.lang.Object") "boolean")
(register-method-sig! "java.util.List" "indexOf" #f '("java.lang.Object") "int")
(register-method-sig! "java.util.List" "lastIndexOf" #f '("java.lang.Object") "int")
(register-overload-entry! "java.util.List" "remove" '("int") "remove(int)")
(register-undecided-entry! "java.util.List" "remove" '("int") "remove(int)")
;; Comparator.thenComparing takes a Comparator or a key Function. By name an fn is the
;; first, which the Reflector picks for it; an argument typed a Function is the second.
(for-each
 (lambda (ps) (register-method-sig! "java.util.Comparator" "thenComparing" #f ps "java.util.Comparator"))
 '(("java.util.Comparator") ("java.util.function.Function") ("java.util.function.Function" "java.util.Comparator")))
(register-overload-entry! "java.util.Comparator" "thenComparing" '("java.util.function.Function") "comparator-then-by-key")
;; What the methods a list or its element usually comes from return, a type variable
;; as its erasure: (declaring-class return-class (method argument-count ...) ...).
;; A call missing here stays unknown, which leaves an integer to the index overload.
(define (register-call-classes! static? rows)
  (for-each
   (lambda (row)
     (for-each
      (lambda (m)
        (for-each (lambda (argc) (register-call-class! (car row) (car m) static? argc (cadr row)))
                  (cdr m)))
      (cddr row)))
   rows))
(register-call-classes! #f
 '(("java.util.LinkedList" "java.util.LinkedList" ("reversed" 0))
   ("java.util.List" "java.util.List" ("subList" 2) ("reversed" 0))
   ("java.util.List" "java.util.ListIterator" ("listIterator" 0 1))
   ("java.util.List" "java.lang.Object" ("get" 1) ("set" 2) ("getFirst" 0) ("getLast" 0)
    ("removeFirst" 0) ("removeLast" 0))
   ("java.util.Deque" "java.util.Deque" ("reversed" 0))
   ("java.lang.String" "[C" ("toCharArray" 0))
   ("java.util.Deque" "java.util.Iterator" ("descendingIterator" 0))
   ("java.util.Deque" "java.lang.Object" ("getFirst" 0) ("getLast" 0) ("removeFirst" 0)
    ("removeLast" 0) ("pollFirst" 0) ("pollLast" 0) ("peekFirst" 0) ("peekLast" 0) ("pop" 0))
   ("java.util.Queue" "java.lang.Object" ("poll" 0) ("peek" 0) ("element" 0) ("remove" 0))
   ("java.util.concurrent.BlockingQueue" "java.lang.Object" ("take" 0) ("poll" 2))
   ("java.util.Stack" "java.lang.Object" ("push" 1) ("pop" 0) ("peek" 0))
   ("java.util.Vector" "java.lang.Object" ("elementAt" 1) ("firstElement" 0) ("lastElement" 0))
   ("java.util.Collection" "java.util.Iterator" ("iterator" 0))
   ("java.util.Collection" "java.util.stream.Stream" ("stream" 0))
   ("java.util.Iterator" "java.lang.Object" ("next" 0))
   ("java.util.ListIterator" "java.lang.Object" ("previous" 0))
   ("java.util.Enumeration" "java.lang.Object" ("nextElement" 0))
   ("java.util.SortedSet" "java.lang.Object" ("first" 0) ("last" 0))
   ("java.util.NavigableSet" "java.lang.Object" ("lower" 1) ("floor" 1) ("ceiling" 1) ("higher" 1)
    ("pollFirst" 0) ("pollLast" 0))
   ("java.util.SortedMap" "java.lang.Object" ("firstKey" 0) ("lastKey" 0))
   ("java.util.NavigableMap" "java.lang.Object" ("lowerKey" 1) ("floorKey" 1) ("ceilingKey" 1)
    ("higherKey" 1))
   ("java.util.Map" "java.util.Set" ("keySet" 0) ("entrySet" 0))
   ("java.util.Map" "java.util.Collection" ("values" 0))
   ("java.util.Map" "java.lang.Object" ("get" 1) ("getOrDefault" 2) ("put" 2) ("putIfAbsent" 2)
    ("remove" 1) ("replace" 2) ("computeIfAbsent" 2) ("computeIfPresent" 2) ("compute" 2) ("merge" 3))
   ("java.util.Map$Entry" "java.lang.Object" ("getKey" 0) ("getValue" 0) ("setValue" 1))
   ("java.util.concurrent.atomic.AtomicReference" "java.lang.Object" ("get" 0) ("getAndSet" 1)
    ("getPlain" 0) ("getOpaque" 0) ("getAcquire" 0) ("compareAndExchange" 2)
    ("compareAndExchangeAcquire" 2) ("compareAndExchangeRelease" 2)
    ("getAndUpdate" 1) ("updateAndGet" 1) ("getAndAccumulate" 2) ("accumulateAndGet" 2))
   ("java.lang.ref.Reference" "java.lang.Object" ("get" 0))
   ("java.lang.ThreadLocal" "java.lang.Object" ("get" 0))
   ("java.util.Optional" "java.lang.Object" ("get" 0) ("orElse" 1) ("orElseGet" 1) ("orElseThrow" 0 1))
   ("java.util.concurrent.Future" "java.lang.Object" ("get" 0 2) ("resultNow" 0))
   ("java.util.concurrent.CompletableFuture" "java.lang.Object" ("join" 0) ("getNow" 1))
   ("java.util.concurrent.Callable" "java.lang.Object" ("call" 0))
   ("java.util.function.Supplier" "java.lang.Object" ("get" 0))
   ("java.util.function.Function" "java.lang.Object" ("apply" 1))
   ("java.util.function.BiFunction" "java.lang.Object" ("apply" 2))
   ("java.util.stream.Stream" "java.util.stream.Stream" ("map" 1) ("filter" 1) ("sorted" 0 1)
    ("distinct" 0) ("limit" 1) ("skip" 1))
   ("java.util.stream.Stream" "java.util.Optional" ("findFirst" 0) ("findAny" 0) ("reduce" 1))
   ("java.util.stream.Stream" "java.lang.Object" ("collect" 1 3) ("reduce" 2 3))
   ("java.util.ArrayList" "java.lang.Object" ("clone" 0))
   ("clojure.lang.IFn" "java.lang.Object" ("invoke" #f) ("applyTo" 1))
   ("clojure.lang.ISeq" "java.lang.Object" ("first" 0))
   ("clojure.lang.IPersistentStack" "java.lang.Object" ("peek" 0))
   ("clojure.lang.ILookup" "java.lang.Object" ("valAt" 1 2))
   ("clojure.lang.Indexed" "java.lang.Object" ("nth" 1 2))
   ("clojure.lang.IDeref" "java.lang.Object" ("deref" 0))))
(register-call-classes! #t
 '(("java.lang.System" "java.io.PrintStream" ("out" 0) ("err" 0))
   ("java.lang.System" "java.io.InputStream" ("in" 0))
   ("java.lang.Character" "[C" ("toChars" 1))
   ("java.util.Collections" "java.util.List" ("synchronizedList" 1) ("unmodifiableList" 1)
    ("checkedList" 2) ("singletonList" 1) ("nCopies" 2) ("emptyList" 0))
   ("java.util.Collections" "java.util.Collection" ("synchronizedCollection" 1)
    ("unmodifiableCollection" 1) ("checkedCollection" 2))
   ("java.util.Collections" "java.util.ArrayList" ("list" 1))
   ("java.util.Collections" "java.lang.Object" ("max" 1 2) ("min" 1 2))
   ("java.util.Objects" "java.lang.Object" ("requireNonNull" 1 2) ("requireNonNullElse" 2)
    ("requireNonNullElseGet" 2))
   ("java.util.Optional" "java.util.Optional" ("of" 1) ("ofNullable" 1))
   ("java.util.concurrent.CompletableFuture" "java.util.concurrent.CompletableFuture"
    ("completedFuture" 1) ("supplyAsync" 1 2))
   ("java.lang.ThreadLocal" "java.lang.ThreadLocal" ("withInitial" 1))
   ("java.util.Arrays" "java.util.List" ("asList" #f))
   ("java.util.List" "java.util.List" ("of" #f) ("copyOf" 1))
   ("java.nio.file.Files" "java.util.List" ("readAllLines" 1 2))))
;; Objects.checkIndex, checkFromToIndex and checkFromIndexSize: the long
;; overloads behave differently (no wrap), so a call resolved to one takes its
;; own member
(register-static-method! "java.util.Objects" "checkIndex" '("int" "int") "int")
(register-static-method! "java.util.Objects" "checkIndex" '("long" "long") "long" "checkIndex(long)")
(register-static-method! "java.util.Objects" "checkFromToIndex" '("int" "int" "int") "int")
(register-static-method! "java.util.Objects" "checkFromToIndex" '("long" "long" "long") "long" "checkFromToIndex(long)")
(register-static-method! "java.util.Objects" "checkFromIndexSize" '("int" "int" "int") "int")
(register-static-method! "java.util.Objects" "checkFromIndexSize" '("long" "long" "long") "long" "checkFromIndexSize(long)")
;; UUID, URI, File
(register-static-method! "java.util.UUID" "randomUUID" '() "java.util.UUID")
(register-static-method! "java.util.UUID" "fromString" '("java.lang.String") "java.util.UUID")
(register-static-method! "java.util.UUID" "nameUUIDFromBytes" '("[B") "java.util.UUID")
(register-static-method! "java.net.URI" "create" '("java.lang.String") "java.net.URI")
(for-each (lambda (m) (register-method-params! "java.io.File" m '() "java.io.File"))
          '("getAbsoluteFile" "getCanonicalFile" "getParentFile"))
(register-static-method! "java.io.File" "createTempFile" '("java.lang.String" "java.lang.String") "java.io.File")
(register-static-method! "java.io.File" "createTempFile" '("java.lang.String" "java.lang.String" "java.io.File") "java.io.File")
;; The constructors that take a comparator, a sorted collection or any other: which
;; of them a nil goes to, and whether a sorted argument's comparator is kept, is
;; the argument's type to say.
(for-each
 (lambda (row)
   (for-each (lambda (p) (register-ctor-sig! (car row) (list p) #t)) (cdr row)))
 '(("java.util.TreeMap" "java.util.Comparator" "java.util.Map" "java.util.SortedMap")
   ("java.util.TreeSet" "java.util.Comparator" "java.util.Collection" "java.util.SortedSet")
   ("java.util.concurrent.ConcurrentSkipListMap" "java.util.Comparator" "java.util.Map" "java.util.SortedMap")
   ("java.util.concurrent.ConcurrentSkipListSet" "java.util.Comparator" "java.util.Collection" "java.util.SortedSet")
   ("java.util.PriorityQueue" "java.util.Comparator" "java.util.Collection" "java.util.PriorityQueue"
                              "java.util.SortedSet")))
(register-ctor-sig! "java.util.PriorityQueue" '("int") #f)
;; java.util.zip and the java.io stream bases, every public method each class
;; answers (its inherited ones included, Object's left out), as JDK 21's
;; reflection lists them. A stream class not listed gets the complete sets of
;; the bases it extends; method-sig-candidates collapses the repeats. The GZIP
;; streams' rows are in zip-gzip.ss, a shim that loads on first reference, which
;; a lookup on its class triggers (method-sigs-load-class!).
(register-method-sig! "java.util.zip.Adler32" "getValue" #f '() #f)
(register-method-sig! "java.util.zip.Adler32" "reset" #f '() #f)
(register-method-sig! "java.util.zip.Adler32" "update" #f '("int") #f)
(register-method-sig! "java.util.zip.Adler32" "update" #f '("java.nio.ByteBuffer") #f)
(register-method-sig! "java.util.zip.Adler32" "update" #f '("[B") #f)
(register-method-sig! "java.util.zip.Adler32" "update" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.CRC32" "getValue" #f '() #f)
(register-method-sig! "java.util.zip.CRC32" "reset" #f '() #f)
(register-method-sig! "java.util.zip.CRC32" "update" #f '("int") #f)
(register-method-sig! "java.util.zip.CRC32" "update" #f '("java.nio.ByteBuffer") #f)
(register-method-sig! "java.util.zip.CRC32" "update" #f '("[B") #f)
(register-method-sig! "java.util.zip.CRC32" "update" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.Deflater" "deflate" #f '("java.nio.ByteBuffer") #f)
(register-method-sig! "java.util.zip.Deflater" "deflate" #f '("[B") #f)
(register-method-sig! "java.util.zip.Deflater" "deflate" #f '("java.nio.ByteBuffer" "int") #f)
(register-method-sig! "java.util.zip.Deflater" "deflate" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.Deflater" "deflate" #f '("[B" "int" "int" "int") #f)
(register-method-sig! "java.util.zip.Deflater" "end" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "finish" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "finished" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "getAdler" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "getBytesRead" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "getBytesWritten" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "getTotalIn" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "getTotalOut" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "needsInput" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "reset" #f '() #f)
(register-method-sig! "java.util.zip.Deflater" "setDictionary" #f '("[B") #f)
(register-method-sig! "java.util.zip.Deflater" "setDictionary" #f '("java.nio.ByteBuffer") #f)
(register-method-sig! "java.util.zip.Deflater" "setDictionary" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.Deflater" "setInput" #f '("java.nio.ByteBuffer") #f)
(register-method-sig! "java.util.zip.Deflater" "setInput" #f '("[B") #f)
(register-method-sig! "java.util.zip.Deflater" "setInput" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.Deflater" "setLevel" #f '("int") #f)
(register-method-sig! "java.util.zip.Deflater" "setStrategy" #f '("int") #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "available" #f '() #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "close" #f '() #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "mark" #f '("int") #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "markSupported" #f '() #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "read" #f '() #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "read" #f '("[B") #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "read" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "readAllBytes" #f '() "[B")
(register-method-sig! "java.util.zip.DeflaterInputStream" "readNBytes" #f '("int") "[B")
(register-method-sig! "java.util.zip.DeflaterInputStream" "readNBytes" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "reset" #f '() #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "skip" #f '("long") #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "skipNBytes" #f '("long") #f)
(register-method-sig! "java.util.zip.DeflaterInputStream" "transferTo" #f '("java.io.OutputStream") #f)
(register-method-sig! "java.util.zip.DeflaterOutputStream" "close" #f '() #f)
(register-method-sig! "java.util.zip.DeflaterOutputStream" "finish" #f '() #f)
(register-method-sig! "java.util.zip.DeflaterOutputStream" "flush" #f '() #f)
(register-method-sig! "java.util.zip.DeflaterOutputStream" "write" #f '("int") #f)
(register-method-sig! "java.util.zip.DeflaterOutputStream" "write" #f '("[B") #f)
(register-method-sig! "java.util.zip.DeflaterOutputStream" "write" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.Inflater" "end" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "finished" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "getAdler" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "getBytesRead" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "getBytesWritten" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "getRemaining" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "getTotalIn" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "getTotalOut" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "inflate" #f '("[B") #f)
(register-method-sig! "java.util.zip.Inflater" "inflate" #f '("java.nio.ByteBuffer") #f)
(register-method-sig! "java.util.zip.Inflater" "inflate" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.Inflater" "needsDictionary" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "needsInput" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "reset" #f '() #f)
(register-method-sig! "java.util.zip.Inflater" "setDictionary" #f '("java.nio.ByteBuffer") #f)
(register-method-sig! "java.util.zip.Inflater" "setDictionary" #f '("[B") #f)
(register-method-sig! "java.util.zip.Inflater" "setDictionary" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.Inflater" "setInput" #f '("[B") #f)
(register-method-sig! "java.util.zip.Inflater" "setInput" #f '("java.nio.ByteBuffer") #f)
(register-method-sig! "java.util.zip.Inflater" "setInput" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "available" #f '() #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "close" #f '() #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "mark" #f '("int") #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "markSupported" #f '() #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "read" #f '() #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "read" #f '("[B") #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "read" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "readAllBytes" #f '() "[B")
(register-method-sig! "java.util.zip.InflaterInputStream" "readNBytes" #f '("int") "[B")
(register-method-sig! "java.util.zip.InflaterInputStream" "readNBytes" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "reset" #f '() #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "skip" #f '("long") #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "skipNBytes" #f '("long") #f)
(register-method-sig! "java.util.zip.InflaterInputStream" "transferTo" #f '("java.io.OutputStream") #f)
(register-method-sig! "java.util.zip.ZipEntry" "clone" #f '() "java.lang.Object")
(register-method-sig! "java.util.zip.ZipEntry" "getComment" #f '() "java.lang.String")
(register-method-sig! "java.util.zip.ZipEntry" "getCompressedSize" #f '() #f)
(register-method-sig! "java.util.zip.ZipEntry" "getCrc" #f '() #f)
(register-method-sig! "java.util.zip.ZipEntry" "getCreationTime" #f '() "java.nio.file.attribute.FileTime")
(register-method-sig! "java.util.zip.ZipEntry" "getExtra" #f '() "[B")
(register-method-sig! "java.util.zip.ZipEntry" "getLastAccessTime" #f '() "java.nio.file.attribute.FileTime")
(register-method-sig! "java.util.zip.ZipEntry" "getLastModifiedTime" #f '() "java.nio.file.attribute.FileTime")
(register-method-sig! "java.util.zip.ZipEntry" "getMethod" #f '() #f)
(register-method-sig! "java.util.zip.ZipEntry" "getName" #f '() "java.lang.String")
(register-method-sig! "java.util.zip.ZipEntry" "getSize" #f '() #f)
(register-method-sig! "java.util.zip.ZipEntry" "getTime" #f '() #f)
(register-method-sig! "java.util.zip.ZipEntry" "getTimeLocal" #f '() "java.time.LocalDateTime")
(register-method-sig! "java.util.zip.ZipEntry" "hashCode" #f '() #f)
(register-method-sig! "java.util.zip.ZipEntry" "isDirectory" #f '() #f)
(register-method-sig! "java.util.zip.ZipEntry" "setComment" #f '("java.lang.String") #f)
(register-method-sig! "java.util.zip.ZipEntry" "setCompressedSize" #f '("long") #f)
(register-method-sig! "java.util.zip.ZipEntry" "setCrc" #f '("long") #f)
(register-method-sig! "java.util.zip.ZipEntry" "setCreationTime" #f '("java.nio.file.attribute.FileTime") "java.util.zip.ZipEntry")
(register-method-sig! "java.util.zip.ZipEntry" "setExtra" #f '("[B") #f)
(register-method-sig! "java.util.zip.ZipEntry" "setLastAccessTime" #f '("java.nio.file.attribute.FileTime") "java.util.zip.ZipEntry")
(register-method-sig! "java.util.zip.ZipEntry" "setLastModifiedTime" #f '("java.nio.file.attribute.FileTime") "java.util.zip.ZipEntry")
(register-method-sig! "java.util.zip.ZipEntry" "setMethod" #f '("int") #f)
(register-method-sig! "java.util.zip.ZipEntry" "setSize" #f '("long") #f)
(register-method-sig! "java.util.zip.ZipEntry" "setTime" #f '("long") #f)
(register-method-sig! "java.util.zip.ZipEntry" "setTimeLocal" #f '("java.time.LocalDateTime") #f)
(register-method-sig! "java.util.zip.ZipEntry" "toString" #f '() "java.lang.String")
(register-method-sig! "java.util.zip.ZipFile" "close" #f '() #f)
(register-method-sig! "java.util.zip.ZipFile" "entries" #f '() "java.util.Enumeration")
(register-method-sig! "java.util.zip.ZipFile" "getComment" #f '() "java.lang.String")
(register-method-sig! "java.util.zip.ZipFile" "getEntry" #f '("java.lang.String") "java.util.zip.ZipEntry")
(register-method-sig! "java.util.zip.ZipFile" "getInputStream" #f '("java.util.zip.ZipEntry") "java.io.InputStream")
(register-method-sig! "java.util.zip.ZipFile" "getName" #f '() "java.lang.String")
(register-method-sig! "java.util.zip.ZipFile" "size" #f '() #f)
(register-method-sig! "java.util.zip.ZipFile" "stream" #f '() "java.util.stream.Stream")
(register-method-sig! "java.util.zip.ZipInputStream" "available" #f '() #f)
(register-method-sig! "java.util.zip.ZipInputStream" "close" #f '() #f)
(register-method-sig! "java.util.zip.ZipInputStream" "closeEntry" #f '() #f)
(register-method-sig! "java.util.zip.ZipInputStream" "getNextEntry" #f '() "java.util.zip.ZipEntry")
(register-method-sig! "java.util.zip.ZipInputStream" "mark" #f '("int") #f)
(register-method-sig! "java.util.zip.ZipInputStream" "markSupported" #f '() #f)
(register-method-sig! "java.util.zip.ZipInputStream" "read" #f '() #f)
(register-method-sig! "java.util.zip.ZipInputStream" "read" #f '("[B") #f)
(register-method-sig! "java.util.zip.ZipInputStream" "read" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.ZipInputStream" "readAllBytes" #f '() "[B")
(register-method-sig! "java.util.zip.ZipInputStream" "readNBytes" #f '("int") "[B")
(register-method-sig! "java.util.zip.ZipInputStream" "readNBytes" #f '("[B" "int" "int") #f)
(register-method-sig! "java.util.zip.ZipInputStream" "reset" #f '() #f)
(register-method-sig! "java.util.zip.ZipInputStream" "skip" #f '("long") #f)
(register-method-sig! "java.util.zip.ZipInputStream" "skipNBytes" #f '("long") #f)
(register-method-sig! "java.util.zip.ZipInputStream" "transferTo" #f '("java.io.OutputStream") #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "close" #f '() #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "closeEntry" #f '() #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "finish" #f '() #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "flush" #f '() #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "putNextEntry" #f '("java.util.zip.ZipEntry") #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "setComment" #f '("java.lang.String") #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "setLevel" #f '("int") #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "setMethod" #f '("int") #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "write" #f '("int") #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "write" #f '("[B") #f)
(register-method-sig! "java.util.zip.ZipOutputStream" "write" #f '("[B" "int" "int") #f)
(register-method-sig! "java.io.InputStream" "available" #f '() #f)
(register-method-sig! "java.io.InputStream" "close" #f '() #f)
(register-method-sig! "java.io.InputStream" "mark" #f '("int") #f)
(register-method-sig! "java.io.InputStream" "markSupported" #f '() #f)
(register-method-sig! "java.io.InputStream" "nullInputStream" #t '() "java.io.InputStream")
(register-method-sig! "java.io.InputStream" "read" #f '() #f)
(register-method-sig! "java.io.InputStream" "read" #f '("[B") #f)
(register-method-sig! "java.io.InputStream" "read" #f '("[B" "int" "int") #f)
(register-method-sig! "java.io.InputStream" "readAllBytes" #f '() "[B")
(register-method-sig! "java.io.InputStream" "readNBytes" #f '("int") "[B")
(register-method-sig! "java.io.InputStream" "readNBytes" #f '("[B" "int" "int") #f)
(register-method-sig! "java.io.InputStream" "reset" #f '() #f)
(register-method-sig! "java.io.InputStream" "skip" #f '("long") #f)
(register-method-sig! "java.io.InputStream" "skipNBytes" #f '("long") #f)
(register-method-sig! "java.io.InputStream" "transferTo" #f '("java.io.OutputStream") #f)
(register-method-sig! "java.io.FilterInputStream" "available" #f '() #f)
(register-method-sig! "java.io.FilterInputStream" "close" #f '() #f)
(register-method-sig! "java.io.FilterInputStream" "mark" #f '("int") #f)
(register-method-sig! "java.io.FilterInputStream" "markSupported" #f '() #f)
(register-method-sig! "java.io.FilterInputStream" "read" #f '() #f)
(register-method-sig! "java.io.FilterInputStream" "read" #f '("[B") #f)
(register-method-sig! "java.io.FilterInputStream" "read" #f '("[B" "int" "int") #f)
(register-method-sig! "java.io.FilterInputStream" "readAllBytes" #f '() "[B")
(register-method-sig! "java.io.FilterInputStream" "readNBytes" #f '("int") "[B")
(register-method-sig! "java.io.FilterInputStream" "readNBytes" #f '("[B" "int" "int") #f)
(register-method-sig! "java.io.FilterInputStream" "reset" #f '() #f)
(register-method-sig! "java.io.FilterInputStream" "skip" #f '("long") #f)
(register-method-sig! "java.io.FilterInputStream" "skipNBytes" #f '("long") #f)
(register-method-sig! "java.io.FilterInputStream" "transferTo" #f '("java.io.OutputStream") #f)
(register-method-sig! "java.io.OutputStream" "close" #f '() #f)
(register-method-sig! "java.io.OutputStream" "flush" #f '() #f)
(register-method-sig! "java.io.OutputStream" "nullOutputStream" #t '() "java.io.OutputStream")
(register-method-sig! "java.io.OutputStream" "write" #f '("[B") #f)
(register-method-sig! "java.io.OutputStream" "write" #f '("int") #f)
(register-method-sig! "java.io.OutputStream" "write" #f '("[B" "int" "int") #f)
(register-method-sig! "java.io.FilterOutputStream" "close" #f '() #f)
(register-method-sig! "java.io.FilterOutputStream" "flush" #f '() #f)
(register-method-sig! "java.io.FilterOutputStream" "write" #f '("[B") #f)
(register-method-sig! "java.io.FilterOutputStream" "write" #f '("int") #f)
(register-method-sig! "java.io.FilterOutputStream" "write" #f '("[B" "int" "int") #f)
;; java.io.Reader and Writer: what every one answers to read and write
(register-method-sig! "java.io.Reader" "read" #f '() #f)
(register-method-sig! "java.io.Reader" "read" #f '("[C") #f)
(register-method-sig! "java.io.Reader" "read" #f '("java.nio.CharBuffer") #f)
(register-method-sig! "java.io.Reader" "read" #f '("[C" "int" "int") #f)
(register-method-sig! "java.io.Writer" "write" #f '("int") #f)
(register-method-sig! "java.io.Writer" "write" #f '("[C") #f)
(register-method-sig! "java.io.Writer" "write" #f '("java.lang.String") #f)
(register-method-sig! "java.io.Writer" "write" #f '("[C" "int" "int") #f)
(register-method-sig! "java.io.Writer" "write" #f '("java.lang.String" "int" "int") #f)
;; StringWriter writes a nil String as "null" and refuses a nil char[]; the other
;; writers refuse both, and have no such rows
(register-overload-entry! "java.io.Writer" "write" '("[C") "write([C)")
(register-overload-entry! "java.io.Writer" "write" '("[C" "int" "int") "write([C)")
(register-overload-entry! "java.io.Writer" "write" '("java.lang.String" "int" "int") "write(String)")
;; the boot's registrations are done (register-method-sig!)
(set! method-sigs-frozen? #t)

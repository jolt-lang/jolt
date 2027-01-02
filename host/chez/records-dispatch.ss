;; records-dispatch.ss — the .method interop dispatcher: record-method-dispatch
;; with its priority arm registry, the base surface (deftype/record methods,
;; MultiFn / Keyword / Symbol / Namespace / Var / Throwable / Character interop,
;; the universal Object methods), jreify (reify/proxy instances) + the iterator
;; seq arms, satisfies? / extenders, and the def-var! surface for the records
;; subsystem.
;;
;; Loaded after protocols.ss, last of the four records files.

;; dot-dispatch fallback used by emit for (.method record args): find the method
;; in ANY protocol the record's type implements.
;; java.util.Iterator over a jolt seqable: (.iterator coll) returns a jiterator
;; holding a mutable cursor; (.hasNext it)/(.next it) walk it. Persistent vectors
;; including subvecs use a (index . pvec) pair cursor to index directly via pvec-nth-in-range
;; without allocating seq cells (a pair rather than a vector so it never collides
;; with Gambit's vector-backed records); other seqables hold a seq cursor.
;; hiccup/compiler's run! loop iterates collections this way.
(define-record-type jiterator (fields (mutable cur)) (nongenerative jolt-iterator-v1))
(define (rd-collection-iterator obj)
  (if (pvec? obj)
      (let ((n (pvec-cnt obj)))
        (if (fx> n 0)
            (make-jiterator (cons 0 obj))
            (make-jiterator jolt-nil)))
      (make-jiterator (jolt-seq obj))))
;; (seq an-iterator) / (iterator-seq it): materialize the remaining elements
;; without advancing the iterator cursor — clojure.test's (iterator-seq (.iterator coll)).
(define (jiterator-as-seq obj)
  (let ((c (jiterator-cur obj)))
    (if (pair? c)
        (let ((i (car c)) (v (cdr c)))
          (if (fx< i (pvec-cnt v))
              (cseq-vec (pvec-nth-in-range v i) v i sk-chunked-seq)
              jolt-nil))
        (jolt-seq c))))
(register-seq-arm! jiterator? jiterator-as-seq)

;; iterator-seq is RT.chunkIteratorSeq: hasNext is asked when the seq is made,
;; and each realization pulls up to 32 through next() — hasNext before the
;; count, as the JDK loop reads them — then asks hasNext again for the rest. So
;; a fail-fast iterator throws when the seq is walked after a change, not when
;; it is made. Its two methods are looked up once per seq, where they are its own;
;; any other goes through the dispatcher. A SeqIterator walks an immutable seq, so
;; it hands that seq over as it stands: the same elements, no copy.
;;
;; A host iterator whose hasNext / next run no code of the caller's can fill a
;; chunk in one step (register-iterator-seq-fill!): (fill it buf) does what up
;; to 32 rounds of the loop would, answering the count, or #f when its state is
;; one only the loop itself answers right (a change under it, a cursor past the
;; end), and the loop runs instead. NEXT is the next method the fill stands for:
;; a tag whose next is some other method by now (a subclass's) gets the loop.
(define iterator-seq-fills '())
(define (register-iterator-seq-fill! tags fill next)
  (for-each (lambda (t) (set! iterator-seq-fills (cons (list t fill next) iterator-seq-fills))) tags))
(define (iterator-seq-method it name)
  (or (cond ((jhost? it) (host-method-ref (jhost-tag it) name))
            ((fx=? (caar method-dispatch-arms) arm-priority-user-override) #f)
            ((jreify? it) (let ((m (reify-method-ref it name))) (and (proc-accepts? m 1) m)))
            (else (and (jrec? it) (jrec-method-arity it name 1))))
      (lambda (self) (record-method-dispatch self name (jolt-vector)))))
;; A chunk's cells, each already linked to the next as list->cseq's are: the
;; elements are in hand, so a walk has nothing to compute until the chunk ends,
;; where the last cell's tail follows from its fields into MORE.
(define (iterator-seq-chunk v more)
  (let ((chunk (make-pvec v)))
    (let loop ((i (fx- (vector-length v) 1)) (next #f))
      (let ((c (make-cseqv (vector-ref v i) next sk-chunked-cons jolt-nil chunk i more)))
        (if (fx=? i 0) c (loop (fx- i 1) c))))))
(define (jolt-iterator-seq it)
  (cond
    ((jiterator? it) (jiterator-as-seq it))
    ;; anything that cannot be an Iterator — a jolt collection, nil — seqs as
    ;; itself: the documented superset (the JVM raises ClassCastException)
    ((not (or (jhost? it) (jreify? it) (jrec? it))) (jolt-seq it))
    (else
      (let* ((has-next? (iterator-seq-method it "hasNext"))
             (next (iterator-seq-method it "next"))
            (fill (let ((e (and (jhost? it) (assoc (jhost-tag it) iterator-seq-fills))))
                    (and e (eq? (caddr e) next) (cadr e)))))
        (let chunks ()
          (if (jolt-truthy? (has-next? it))
              (jolt-make-lazy-seq
                (lambda ()
                  (let* ((buf (make-vector 32))
                         (n (or (and fill (fill it buf))
                                (let loop ((n 0))
                                  (if (and (jolt-truthy? (has-next? it)) (fx<? n 32))
                                      (begin (vector-set! buf n (next it)) (loop (fx+ n 1)))
                                      n))))
                         (more (chunks)))
                    (if (fx=? n 0)
                        more
                        (iterator-seq-chunk (if (fx=? n 32) buf (sa-subvector buf 0 n)) more)))))
              jolt-nil))))))
(def-var! "clojure.core" "iterator-seq" jolt-iterator-seq)

;; A Chez condition's message: "who: text", where text is the &message template
;; with each ~s / ~a directive filled by the matching irritant printed as a jolt
;; value — "string-append: nil is not a string", not "#[jolt-nil-v1] is not a
;; string". This is Throwable .getMessage on a raw condition, jolt.host/
;; condition-message, and the message of the throwable a fault becomes at the
;; catch boundary (java/host-faults.ss). A template with any other directive
;; (open-input-file's "failed for ~a: ~(~a~)") is left to Chez's format, its
;; irritants appended when format rejects it; a message with no directive gets
;; its irritants appended. A condition with no message at all renders through
;; display-condition.
(define (condition->message-string c)
  (if (message-condition? c)
      (let* ((m (condition-message c))
             (irr (if (irritants-condition? c) (condition-irritants c) '()))
             (irr (if (list? irr) irr '()))
             (who (and (who-condition? c) (condition-who c)))
             (text (if (string? m)
                       (condition-template-fill m irr)
                       (with-output-to-string (lambda () (display m))))))
        (cond ((symbol? who) (string-append (symbol->string who) ": " text))
              ((string? who) (string-append who ": " text))
              (else text)))
      (with-output-to-string (lambda () (display-condition c)))))
;; The directive at position i of template m: (next-index . kind) — kind is
;; #\s / #\a for a plain (or ~:s) print directive, #\~ for a literal tilde, #f
;; for anything else. i indexes the ~ itself.
(define (condition-directive m i)
  (let* ((n (string-length m))
         (j (if (and (fx<? (fx+ i 1) n) (char=? (string-ref m (fx+ i 1)) #\:)) (fx+ i 2) (fx+ i 1)))
         (d (and (fx<? j n) (char-downcase (string-ref m j)))))
    (cond ((memv d '(#\s #\a)) (cons (fx+ j 1) d))
          ((eqv? d #\~) (cons (fx+ j 1) #\~))
          (else (cons (fx+ j 1) #f)))))
(define (condition-append-irritants s irr)
  (let loop ((xs irr) (acc s))
    (if (null? xs) acc
        (loop (cdr xs) (string-append acc " " (condition-irritant-string (car xs) #t))))))
(define (condition-template-fill m irr)
  (let ((n (string-length m)))
    (let scan ((i 0) (simple? #t))
      (cond
        ((fx>=? i n)
         (if simple?
             (condition-fill-simple m irr)
             (guard (e (#t (condition-append-irritants m irr)))
               (apply format m irr))))
        ((char=? (string-ref m i) #\~)
         (let ((d (condition-directive m i)))
           (scan (car d) (and simple? (cdr d) #t))))
        (else (scan (fx+ i 1) simple?))))))
;; An irritant as text: ~s prints it readably (a string keeps its quotes), ~a
;; displays it. A host value jolt's printer has no class for (a Chez flvector
;; behind a ^doubles array) would print as #object[:object]; Chez's own writer
;; names it instead.
(define (condition-irritant-string x readable?)
  (let ((s (if readable? (jolt-pr-readable x) (jolt-str-render-one x))))
    (if (string=? s "#object[:object]")
        (with-output-to-string (lambda () (write x)))
        s)))
;; Every directive is ~s / ~a: substitute in order and append any left over.
(define (condition-fill-simple m irr)
  (let ((n (string-length m)))
    (let loop ((i 0) (start 0) (irr irr) (acc '()))
      (cond
        ((fx>=? i n)
         (condition-append-irritants
           (apply string-append (reverse (cons (substring m start n) acc)))
           irr))
        ((char=? (string-ref m i) #\~)
         (let* ((d (condition-directive m i))
                (next (car d)) (kind (cdr d))
                (acc (cons (substring m start i) acc)))
           (cond ((eqv? kind #\~) (loop next next irr (cons "~" acc)))
                 ((null? irr) (loop next next irr acc))
                 (else (loop next next (cdr irr)
                             (cons (condition-irritant-string (car irr) (not (eqv? kind #\a)))
                                   acc))))))
        (else (loop (fx+ i 1) start irr acc))))))
;; expose a Chez condition's message to Clojure (ex-message returns nil for raw
;; host conditions): the nREPL eval handler surfaces it instead of an opaque
;; "#<compound condition>".
(def-var! "jolt.host" "condition-message"
  (lambda (c) (if (condition? c) (condition->message-string c) jolt-nil)))

;; jolt's own immutable collections that are a java.util.List / Set on the JVM:
;; the receivers of the SequencedCollection accessors and the mutator refusal in
;; the base below. A map is not here — its `.name` reads stay the documented
;; map-as-object superset — and neither is a deftype.
;;
;; List and Set are kept APART, because the two carry different methods and a
;; single predicate for both answered List's on a set: (.getFirst #{1 2}) read 1
;; and (.reversed #{1 2}) a reversed seq, where the JVM has neither — a
;; PersistentHashSet is a java.util.Set, which is not a SequencedCollection, so
;; both are "No matching method" there. A SORTED set is the same answer for a
;; different reason: it is a PersistentTreeSet, which is not a SequencedSet
;; either. It is an htable rather than a pset in jolt, which is why it needs
;; naming here at all — without it every Collection mutator on a sorted set fell
;; through to a miss instead of being refused.
(define (rd-persistent-list? obj)
  (or (pvec? obj) (cseq? obj) (empty-list-t? obj) (jolt-lazyseq? obj)))
(define (rd-persistent-set? obj)
  (or (pset? obj) (htable-sorted-set? obj)))
(define (rd-persistent-coll? obj)
  (or (rd-persistent-list? obj) (rd-persistent-set? obj)))
(define (rd-coll-last obj)
  (if (pvec? obj)
      (jolt-nth obj (fx- (jolt-count obj) 1))
      (let loop ((s (jolt-seq obj)))
        (let ((n (seq-step s)))
          (if (jolt-nil? n) (seq-first s) (loop n))))))
;; The java.util mutators an immutable collection refuses, keyed by name AND
;; ARITY — because a name on its own is not a method. java.util.List/set is
;; set(int,E), so a one-argument (.set [1] 2) matches nothing on the JVM and is
;; its IllegalArgumentException "No matching method set found taking 1 args".
;; Refusing it with UnsupportedOperationException, as a bare list of names did,
;; both named a method the class does not have and put the call out of reach of
;; the (catch IllegalArgumentException …) a caller writes; a no-argument .add and
;; a one-argument .clear were the same mistake (jolt-8oa).
;;
;; Two surfaces, because a set carries fewer of them. A vector / list / seq is a
;; java.util.List AND, on JDK 21, a SequencedCollection: it has the positional
;; overloads (add/2, addAll/2, set/2), the four ends (addFirst, addLast,
;; removeFirst, removeLast) and List's bulk ops (replaceAll, sort). jolt's set is
;; a plain java.util.Set — a SORTED set too, which is PersistentTreeSet and not a
;; SequencedSet on the JVM, checked — so it has Collection's surface and nothing
;; more, and every List-only name above is "No matching method" on one rather
;; than a refusal.
(define rd-collection-mutators
  '(("add" 1) ("addAll" 1) ("clear" 0) ("remove" 1) ("removeAll" 1)
    ("removeIf" 1) ("retainAll" 1)))
(define rd-list-mutators
  '(("add" 2) ("addAll" 2) ("set" 2) ("addFirst" 1) ("addLast" 1)
    ("removeFirst" 0) ("removeLast" 0) ("replaceAll" 1) ("sort" 1)))
(define (rd-mutator-in? table name argc)
  (let loop ((t table))
    (cond ((null? t) #f)
          ((and (string=? (caar t) name) (fx=? (cadar t) argc)) #t)
          (else (loop (cdr t))))))
(define (rd-coll-mutator? obj name argc)
  (or (and (or (rd-persistent-coll? obj) (eq? (dot-coll-kind obj) 'queue))
           (rd-mutator-in? rd-collection-mutators name argc))
      (and (rd-persistent-list? obj) (rd-mutator-in? rd-list-mutators name argc))))

;; clojure.lang.Var meta reads for the instance arm below. A cell's meta is a
;; pmap, or #f / nil before anything attached one (state-image rebuilds a cell with
;; #f), so both empty shapes read as "no such key".
(define (rd-var-meta obj)
  (let ((m (var-cell-meta obj))) (and m (not (jolt-nil? m)) m)))
(define (rd-var-meta-get obj key)
  (let ((m (rd-var-meta obj))) (if m (jolt-get m (keyword #f key) jolt-nil) jolt-nil)))
(define (rd-var-meta-flag? obj key) (jolt-truthy? (rd-var-meta-get obj key)))
(define (rd-args->list x) (let ((s (jolt-seq x))) (if (jolt-nil? s) '() (seq->list s))))

;; clojure.lang.ARef's watch and validator methods, for the base's reference arm
;; below. Keyed by name AND arity so a wrong-arity call falls through to
;; dispatch-miss and reports the JVM's "No matching method" instead of faulting
;; inside the native on a short `rest`. Each body is the same procedure the
;; clojure.core fn of that name is def-var!'d to (atoms.ss), so a watch
;; registered through interop and one registered through add-watch are one list.
(define (rd-iref-method name argc)
  (cond ((string=? name "addWatch")      (and (fx=? argc 2) jolt-add-watch))
        ((string=? name "removeWatch")   (and (fx=? argc 1) jolt-remove-watch))
        ((string=? name "getWatches")    (and (fx=? argc 0) jolt-get-watches))
        ((string=? name "notifyWatches") (and (fx=? argc 2) jolt-notify-watches))
        ((string=? name "setValidator")  (and (fx=? argc 1) jolt-set-validator!))
        ((string=? name "getValidator")  (and (fx=? argc 0) jolt-get-validator))
        (else #f)))

;; clojure.lang.IReference, which a namespace has too though nothing watches it:
;; the methods alter-meta! and reset-meta! are on the JVM, over the same natives.
;; alterMeta takes its extra arguments as one seq.
(define (rd-ireference-method name argc)
  (cond ((string=? name "alterMeta") (and (fx=? argc 2) rd-alter-meta))
        ((string=? name "resetMeta") (and (fx=? argc 1) jolt-reset-meta!))
        (else #f)))
(define (rd-alter-meta obj f args) (apply jolt-alter-meta! obj f (rd-args->list args)))

;; clojure.lang.IDeref, the root every reference shares. On the JVM it is one
;; real method plus five DEFAULT ones: get() is deref(), and getAsBoolean /
;; getAsInt / getAsLong / getAsDouble are the java.util.function bridges, each
;; the matching RT cast of deref(). The casts here are the same natives
;; clojure.core/boolean, int, long and double are bound to, so (.getAsInt (atom
;; 3.9)) truncates to 3 exactly as (int 3.9) does.
;;
;; The two-argument deref is IBlockingDeref's (ms, timeout-val), and only a
;; promise and a future declare it. That arity has to be screened HERE rather than
;; left to jolt-deref, which refuses it with the ClassCastException @ raises: the
;; JVM never gets that far, because there is no two-argument deref on a Delay to
;; reflect onto in the first place, so (.deref (delay 1) 50 :to) is "No matching
;; method deref found taking 2 args" there. Hence a KIND rather than a predicate.
;;
;; rd-deref-kind knows the deref-able types THIS file can see. future / promise /
;; agent / delay live in java/concurrency.ss, which loads long after this file and
;; is no part of the Gambit host at all, so it classifies its own four through the
;; hook. A var is deliberately
;; absent: the Var arm below answers deref/get off var-cell-deref, which hands
;; back the Unbound object where jolt-deref would throw, and it keeps that.
(define rd-extra-deref-hook #f)
(define (set-rd-extra-deref-hook! f) (set! rd-extra-deref-hook f))
(define (rd-deref-kind x)
  (cond ((or (jolt-atom? x) (jolt-ref? x) (jvol? x) (jolt-reduced? x)) (quote ideref))
        (rd-extra-deref-hook (rd-extra-deref-hook x))
        (else #f)))
(define (rd-derefable? x) (and (rd-deref-kind x) #t))
;; clojure.lang.IPending's isRealized, boxed, or #f for what is none. realized? asks the
;; same question (post-prelude.ss), and tells this file how.
(define rd-realized-hook #f)
(define (set-rd-realized-hook! f) (set! rd-realized-hook f))
(define (rd-realized x)
  (and rd-realized-hook
       (let ((r (rd-realized-hook x))) (and (boolean? r) (list r)))))
(define (rd-blocking-derefable? x) (eq? (quote iblocking) (rd-deref-kind x)))
(define (rd-ideref-method x name argc)
  (cond ((string=? name "deref")
         (and (or (fx=? argc 0)
                  (and (fx=? argc 2) (rd-blocking-derefable? x)))
              jolt-deref))
        ((string=? name "get")          (and (fx=? argc 0) jolt-deref))
        ((string=? name "getAsBoolean") (and (fx=? argc 0) rd-deref-as-boolean))
        ((string=? name "getAsInt")     (and (fx=? argc 0) rd-deref-as-int))
        ((string=? name "getAsLong")    (and (fx=? argc 0) rd-deref-as-long))
        ((string=? name "getAsDouble")  (and (fx=? argc 0) rd-deref-as-double))
        (else #f)))
(define (rd-deref-as-boolean x) (jolt-boolean (jolt-deref x)))
(define (rd-deref-as-int x) (jolt-int-cast (jolt-deref x)))
(define (rd-deref-as-long x) (jolt-long-cast (jolt-deref x)))
(define (rd-deref-as-double x) (jolt-double (jolt-deref x)))
;; The deref a deftype, a record or a reify defines for itself, called with ARGC
;; arguments counting the receiver: 1 is IDeref's, 3 IBlockingDeref's timed one. #f
;; when it has none there, though it may have the other: the lookups answer a method
;; of the name at any arity.
(define (own-deref-method x argc)
  (let ((m (iface-method x "deref" argc)))
    (and m
         (or (not (procedure? m)) (bitwise-bit-set? (procedure-arity-mask m) argc))
         m)))

;; clojure.lang.IAtom / IAtom2 — the five mutators, each the native the
;; clojure.core fn of the same meaning is bound to, so the CAS retry, the
;; validator and the watch notification are the ones swap!/reset! already do.
;;
;; swap and swapVals have a fourth arity that is the JVM's (f, x, y, ISeq args)
;; spread form — RT.listStar there, the trailing seq spliced onto the tail here.
;; Every shorter arity is already flat, which is why the spread only fires at 4.
(define (rd-atom-method name argc)
  (cond ((string=? name "swap")          (and (memv argc (quote (1 2 3 4))) rd-atom-swap))
        ((string=? name "swapVals")      (and (memv argc (quote (1 2 3 4))) rd-atom-swap-vals))
        ((string=? name "reset")         (and (fx=? argc 1) jolt-reset!))
        ((string=? name "resetVals")     (and (fx=? argc 1) jolt-reset-vals!))
        ((string=? name "compareAndSet") (and (fx=? argc 2) jolt-compare-and-set!))
        (else #f)))
(define (rd-spread-tail args)
  (if (fx=? (length args) 4)
      (cons (car args) (cons (cadr args) (cons (caddr args) (rd-args->list (cadddr args)))))
      args))
(define (rd-atom-swap a . args) (apply jolt-swap! a (rd-spread-tail args)))
(define (rd-atom-swap-vals a . args) (apply jolt-swap-vals! a (rd-spread-tail args)))

;; clojure.lang.Ref. set / alter / commute are the transaction mutators, and the
;; natives raise IllegalStateException off a transaction exactly as Ref does;
;; alter and commute take the JVM's (fn, ISeq args) rather than a spread arglist.
;; touch is what clojure.core/ensure calls and is VOID there, so the value ensure
;; answers is dropped. jolt keeps no ref history — ref-history-count is 0 by
;; construction — so getHistoryCount answers 0 and trimHistory is the no-op it
;; already is, while the min/max knobs are the same side tables ref-min-history
;; and ref-max-history read (each native is getter and setter by arity, and the
;; setter answers the ref, as Ref.setMinHistory does). deref is not here: a ref
;; is rd-derefable?, so the IDeref table above claims it.
(define (rd-ref-method name argc)
  (cond ((string=? name "set")             (and (fx=? argc 1) jolt-ref-set))
        ((string=? name "compareTo")       (and (fx=? argc 1) rd-ref-compare-to))
        ((string=? name "invoke")          rd-ref-invoke)
        ((or (string=? name "call") (string=? name "run")) (and (fx=? argc 0) rd-ref-invoke))
        ((string=? name "alter")           (and (fx=? argc 2) rd-ref-alter))
        ((string=? name "commute")         (and (fx=? argc 2) rd-ref-commute))
        ((string=? name "touch")           (and (fx=? argc 0) rd-ref-touch))
        ((string=? name "getMinHistory")   (and (fx=? argc 0) jolt-ref-min-history))
        ((string=? name "setMinHistory")   (and (fx=? argc 1) jolt-ref-min-history))
        ((string=? name "getMaxHistory")   (and (fx=? argc 0) jolt-ref-max-history))
        ((string=? name "setMaxHistory")   (and (fx=? argc 1) jolt-ref-max-history))
        ((string=? name "getHistoryCount") (and (fx=? argc 0) jolt-ref-history-count))
        ((string=? name "trimHistory")     (and (fx=? argc 0) rd-ref-trim-history))
        (else #f)))
(define (rd-ref-alter r f args) (apply jolt-alter r f (rd-args->list args)))
(define (rd-ref-commute r f args) (apply jolt-commute r f (rd-args->list args)))
(define (rd-ref-invoke r . args) (apply jolt-invoke r args))
;; compareTo casts its argument to Ref, and then reads a field of it
(define (rd-ref-compare-to r x)
  (cond ((jolt-ref? x) (jolt-ref-compare r x))
        ((jolt-nil? x) (jolt-throw (jolt-host-throwable "java.lang.NullPointerException" jolt-nil)))
        (else (jolt-cast-throw x "clojure.lang.Ref"))))
(define (rd-ref-touch r) (jolt-ensure r) jolt-nil)
(define (rd-ref-trim-history r) jolt-nil)

;; clojure.lang.MultiFn interop on a defmulti value.
(define (rd-multifn-method obj method-name rest)
  (cond
    ;; these mutate the same table defmethod does, so they take the same
    ;; mutex AND bump the same epoch. The bump was missing outright: a
    ;; .addMethod left every multifn's dispatch cache stamped current, so a
    ;; value already resolved through isa? kept its old method for good.
    ((string=? method-name "addMethod")
     (jolt-with-mutex mm-tbl-mu
       (hashtable-set! (jolt-multifn-methods obj) (car rest) (cadr rest))
       (mm-epoch-bump!))
     obj)
    ((string=? method-name "removeMethod")
     (jolt-with-mutex mm-tbl-mu
       (hashtable-delete! (jolt-multifn-methods obj) (car rest))
       (mm-epoch-bump!))
     obj)
    ((string=? method-name "getMethod")
     (or (hashtable-ref (jolt-multifn-methods obj) (car rest) #f) jolt-nil))
    ;; keys AND values in one critical section, like jolt-methods-setup —
    ;; snapshotting only the keys and reffing each one afterwards let a
    ;; remove-method landing in between answer #f, and that raw Scheme false
    ;; went into the returned map as the value for a dispatch value that no
    ;; longer has a method.
    ((and (null? rest) (string=? method-name "getMethodTable"))
     (let* ((tbl (jolt-multifn-methods obj))
            (kv (jolt-with-mutex mm-tbl-mu
                  (let-values (((ks vs) (hashtable-entries tbl))) (cons ks vs))))
            (ks (car kv)) (vs (cdr kv)))
       (let loop ((i 0) (m (jolt-hash-map)))
         (if (fx>=? i (vector-length ks))
             m
             (loop (fx+ i 1) (jolt-assoc1 m (vector-ref ks i) (vector-ref vs i)))))))
    ((and (null? rest) (string=? method-name "toString")) (jolt-str-render-one obj))
    (else (dispatch-miss obj method-name rest))))

;; The methods a defrecord's class has beside those its body writes: IPersistentMap's,
;; java.util.Map's, IObj's and hasheq, by name and argument count. They answer as the
;; reference's own bodies do: containsValue is (some #{v} (vals r)), which finds no nil and
;; no false, and values is a seq, nil for a record with no fields. A map's other methods
;; (nth, peek, invoke) a record has not, and assocEx its class leaves abstract. What Object
;; declares is rd-jrec-method's.
(define record-class-methods (make-hashtable string-hash string=?))
(for-each
  (lambda (e)
    (hashtable-set! record-class-methods (car e)
                    (cons (cdr e) (hashtable-ref record-class-methods (car e) '()))))
  (let ((value-at (lambda (r k) (jolt-get r k jolt-nil)))
        (count (lambda (r) (jolt-count r)))
        (refuse (lambda (r . _) (throw-jvm 'UnsupportedOperationException jolt-nil))))
    (list (cons* "valAt" 1 value-at)
          (cons* "valAt" 2 (lambda (r k d) (jolt-get r k d)))
          (cons* "assoc" 2 (lambda (r k v) (jolt-assoc1 r k v)))
          (cons* "without" 1 (lambda (r k) (jolt-dissoc r k)))
          (cons* "containsKey" 1 (lambda (r k) (jolt-truthy? (jolt-contains? r k))))
          (cons* "entryAt" 1 (lambda (r k)
                               (if (jolt-truthy? (jolt-contains? r k)) (make-map-entry k (value-at r k)) jolt-nil)))
          (cons* "cons" 1 (lambda (r x) (jolt-conj1 r x)))
          (cons* "equiv" 1 (lambda (r x) (jolt= r x)))
          (cons* "count" 0 count)
          (cons* "seq" 0 (lambda (r) (jolt-seq r)))
          (cons* "empty" 0 (lambda (r)
                             (throw-jvm 'UnsupportedOperationException
                                        (string-append "Can't create empty: " (jolt-class-label r)))))
          (cons* "iterator" 0 (lambda (r) (rd-collection-iterator r)))
          (cons* "hasheq" 0 (lambda (r) (jolt-hasheq r)))
          (cons* "meta" 0 (lambda (r) (jolt-meta r)))
          (cons* "withMeta" 1 (lambda (r m) (jolt-with-meta r m)))
          (cons* "size" 0 count)
          (cons* "isEmpty" 0 (lambda (r) (eqv? 0 (jolt-count r))))
          (cons* "get" 1 value-at)
          (cons* "containsValue" 1 (lambda (r v)
                                     (and (jolt-truthy? v)
                                          (exists (lambda (x) (jolt= v x)) (seq->list (jolt-vals r))))))
          (cons* "keySet" 0 (lambda (r) (apply jolt-hash-set (seq->list (jolt-keys r)))))
          (cons* "values" 0 (lambda (r) (jolt-vals r)))
          ;; (set this), in hash order. Jackson walks a record through it, so jsonista
          ;; writes a record's fields in this order.
          (cons* "entrySet" 0 (lambda (r) (apply jolt-hash-set (seq->list (jolt-seq r)))))
          ;; no thunk: a keyword callsite reads the field the plain way
          (cons* "getLookupThunk" 1 (lambda (r k) jolt-nil))
          (cons* "put" 2 refuse) (cons* "remove" 1 refuse) (cons* "putAll" 1 refuse) (cons* "clear" 0 refuse))))
(define (record-class-method name argc)
  (cond ((assv argc (hashtable-ref record-class-methods name '())) => cdr) (else #f)))
;; The method a dot call (.NAME x args) finds in the class of X, a type of the program's,
;; NARGS counting the receiver: one the type defines or an interface has a body for
;; (jrec-method-arity), or one a defrecord brings. A call site keeps it.
(define (jrec-dot-method x name nargs)
  (or (jrec-method-arity x name nargs)
      (and (jrec-record? x) (record-class-method name (fx- nargs 1)))))
(define (rd-jrec-method obj name rest)
  (let ((nargs (fx+ 1 (length rest))))
    (cond
      ((jrec-dot-method obj name nargs) => (lambda (f) (invoke-declared-method f obj name rest)))
      ((and (null? rest) (jrec-bare-field obj name)) => (lambda (k) (jrec-lookup obj k jolt-nil)))
      ;; Object's, which the class overrides none of
      ((and (null? rest) (string=? name "toString")) (jolt-str-one obj))
      ((and (null? rest) (string=? name "hashCode")) (jolt-java-hashcode obj))
      ((and (fx=? nargs 2) (string=? name "equals"))
       (if (jrec-record? obj) (jolt-dot-equals obj (car rest)) (eq? obj (car rest))))
      ((dropped-method (jrec-desc obj) name nargs) => (lambda (f) (apply jolt-invoke f obj rest)))
      (else (dispatch-miss obj name rest)))))

;; Has a proxy's class a method NAME of ARGC arguments? The proxy's fn of the name answers
;; every one of them, whatever it takes. A class jolt has no table of may have it.
(define (proxy-class-method? obj name argc)
  (or (jreify-delegate obj)
      (let ((name (class-munge-name name)))
        (exists (lambda (key)
                  (let ((counts (key-method-counts key name)))
                    (or (not counts) (memv argc (car counts)) (memv argc (cdr counts)))))
                (jreify-protos obj)))))
;; A reify or proxy: its own method, then a proxy's delegate, then an abstract
;; class's concrete method.
(define (rd-reify-method obj method-name rest rest-args)
  (let ((f (reify-method-ref obj method-name))
        (d (jreify-delegate obj))
        (proxy? (jreify-proxy? obj)))
    (cond
      ;; one written for other argument counts is another method
      ((and f (or (proc-accepts? f (fx+ 1 (length rest)))
                  (and proxy? (proxy-class-method? obj method-name (length rest)))))
       (invoke-declared-method f obj method-name rest))
      ;; IObj's, which every reify is
      ((and (not proxy?) (null? rest) (string=? method-name "meta")) (jolt-meta obj))
      ((and (not proxy?) (pair? rest) (null? (cdr rest)) (string=? method-name "withMeta"))
       (jolt-with-meta obj (car rest)))
      ;; toString the proxy does not override is the base's when the base has
      ;; one of its own, and otherwise Object.toString of the PROXY: its class
      ;; and hash, not the hidden base instance's ("java.lang.Object@…"). str
      ;; answers the same (host-class.ss), as it must on the JVM.
      ((and d (null? rest) (string=? method-name "toString"))
       (let* ((s (record-method-dispatch d method-name rest-args))
              (cn (jolt-class-label d))
              ;; no class name (the Gambit host has none): forward as is
              (generic (and (string? cn) (string-append cn "@"))))
         (if (and generic (string? s)
                  (>= (string-length s) (string-length generic))
                  (string=? (substring s 0 (string-length generic)) generic))
             (string-append (jolt-class-label obj) "@" (jolt-identity-hex obj))
             s)))
      ;; a proxy forwards what it does not override to the base
      ;; instance, through the full dispatcher so the delegate gets
      ;; whatever method resolution its own kind of value has.
      ;; rest-args, not rest: the dispatcher takes a jolt seq
      (d (record-method-dispatch d method-name rest-args))
      ;; a concrete method of an abstract class the reify declares —
      ;; (proxy [java.io.InputStream] …) inheriting readAllBytes — runs
      ;; against the reify itself, so its calls back into the
      ;; abstract method reach the override (the hook below).
      ((and abstract-class-method-hook (abstract-class-method-hook obj method-name))
       => (lambda (m) (apply m obj rest)))
      (else (dispatch-miss obj method-name rest)))))

;; java.util.Iterator over a jolt seq or vector cursor.
(define (rd-iterator-has-next? obj)
  (let ((c (jiterator-cur obj)))
    (cond
      ((pair? c) (fx< (car c) (pvec-cnt (cdr c))))
      ((cseq? c) #t)
      ((or (jolt-nil? c) (empty-list-t? c)) #f)
      (else (let ((s (jolt-seq c)))
              (jiterator-cur-set! obj s)
              (not (jolt-nil? s)))))))
(define (rd-iterator-next obj)
  (let ((c (jiterator-cur obj)))
    (cond
      ((pair? c)
       (let ((i (car c)) (v (cdr c)))
         (if (fx< i (pvec-cnt v))
             (let ((el (pvec-nth-in-range v i)))
               (set-car! c (fx+ i 1))
               el)
             (throw-jvm (quote NoSuchElementException) jolt-nil))))
      ((cseq? c)
       (let ((v (cseq-first c))
             (t (cseq-tail c)))
         ;; Advance lazily: realized tails and lazyseq tails are read directly
         ;; without forcing; vector/chunked cells use force?=#f so crossing a
         ;; chunk boundary never realizes the next lazy chunk ahead of hasNext.
         (jiterator-cur-set! obj
           (cond
             ((cseq? t) t)
             ((jolt-nil? t) jolt-nil)
             ((jolt-lazyseq? t) t)
             ((empty-list-t? t) jolt-nil)
             ((cseq-cvec c) (cseq-cvec-more c #f))
             (else (jolt-rest c))))
         v))
      ((or (jolt-nil? c) (empty-list-t? c))
       (throw-jvm (quote NoSuchElementException) jolt-nil))
      (else
       (let ((s (jolt-seq c)))
         (if (jolt-nil? s)
             (begin (jiterator-cur-set! obj jolt-nil)
                    (throw-jvm (quote NoSuchElementException) jolt-nil))
             (let ((v (jolt-first s)))
               (jiterator-cur-set! obj (jolt-rest s))
               v)))))))
(define (rd-iterator-method obj method-name rest)
  (cond ((string=? method-name "hasNext") (rd-iterator-has-next? obj))
        ((string=? method-name "next") (rd-iterator-next obj))
        ;; no iterator over a persistent collection removes
        ((and (string=? method-name "remove") (null? rest))
         (throw-jvm 'UnsupportedOperationException jolt-nil))
        ;; Iterator.forEachRemaining(Consumer): drains what is left
        ((and (string=? method-name "forEachRemaining") (pair? rest))
         (let ((f (car rest)))
           (let loop ()
             (if (rd-iterator-has-next? obj)
                 (begin (jolt-fi-call f "accept" (rd-iterator-next obj))
                        (loop))
                 jolt-nil))))
        (else (dispatch-miss obj method-name rest))))

;; clojure.lang.Keyword interop.
(define (rd-keyword-method obj method-name rest)
  (cond ((and (null? rest) (or (string=? method-name "sym") (string=? method-name "-sym")))
         (jolt-symbol (keyword-t-ns obj) (keyword-t-name obj)))
        ((and (null? rest) (string=? method-name "getName")) (keyword-t-name obj))
        ((and (null? rest) (string=? method-name "getNamespace")) (or (keyword-t-ns obj) jolt-nil))
        ((and (null? rest) (string=? method-name "toString"))
         (string-append ":" (if (keyword-t-ns obj) (string-append (keyword-t-ns obj) "/") "")
                        (keyword-t-name obj)))
        ((and (null? rest) (string=? method-name "hashCode")) (java-keyword-hash obj))
        ((and (pair? rest) (null? (cdr rest)) (string=? method-name "equals"))
         (eq? obj (car rest)))
        ;; Keyword.compareTo(Object) casts its argument to Keyword inside the
        ;; method, so the refusal is the checkcast's however the call was made
        ((and (string=? method-name "compareTo") (pair? rest) (null? (cdr rest)))
         (rd-own-kind-compare obj (car rest) keyword-t? "clojure.lang.Keyword"))
        ;; Keyword is an IFn: (.invoke :a m) is (:a m), as the dot-form arm
        ;; answers it for fns and collections; applyTo likewise.
        ((string=? method-name "invoke") (apply jolt-invoke obj rest))
        ((and (string=? method-name "applyTo") (pair? rest) (null? (cdr rest)))
         (apply jolt-invoke obj (seq->list (jolt-seq (car rest)))))
        (else (dispatch-miss obj method-name rest))))

;; X is not the CLS a method is called on or compares with: the cast to CLS fails
;; (records-interop.ss jolt-checkcast-fail), or, since nil passes a cast, the
;; method's own NullPointerException.
(define (jolt-receiver-cast-fail x cls)
  (if (jolt-nil? x)
      (throw-jvm 'NullPointerException jolt-nil)
      (jolt-checkcast-fail x cls)))
;; compareTo on a class whose method casts its Object argument to its own class;
;; the order is compare's.
(define (rd-own-kind-compare obj o own? cls)
  (if (own? o) (jolt-compare obj o) (jolt-receiver-cast-fail o cls)))

;; clojure.lang.Symbol interop.
(define (rd-symbol-method obj method-name rest)
  (cond ((and (null? rest) (string=? method-name "getName")) (symbol-t-name obj))
        ((and (null? rest) (string=? method-name "getNamespace")) (or (symbol-t-ns obj) jolt-nil))
        ((and (null? rest) (string=? method-name "toString"))
         (string-append (if (symbol-t-ns obj) (string-append (symbol-t-ns obj) "/") "")
                        (symbol-t-name obj)))
        ((and (pair? rest) (null? (cdr rest)) (string=? method-name "equals"))
         (jolt=2 obj (car rest)))
        ((and (null? rest) (string=? method-name "hashCode"))
         (java-symbol-hash (symbol-t-name obj) (symbol-t-ns obj)))
        ;; Symbol.compareTo(Object): the same cast inside the method as Keyword's
        ((and (string=? method-name "compareTo") (pair? rest) (null? (cdr rest)))
         (rd-own-kind-compare obj (car rest) symbol-t? "clojure.lang.Symbol"))
        ((string=? method-name "invoke") (apply jolt-invoke obj rest))
        ((and (string=? method-name "applyTo") (pair? rest) (null? (cdr rest)))
         (apply jolt-invoke obj (seq->list (jolt-seq (car rest)))))
        (else (dispatch-miss obj method-name rest))))

;; clojure.lang.Namespace interop.
(define (rd-namespace-method obj method-name rest)
  (cond ((and (null? rest) (member method-name '("name" "-name" "getName")))
         (jolt-symbol #f (jns-name obj)))
        ((and (null? rest) (string=? method-name "toString")) (jns-name obj))
        ;; findInternedVar(Symbol): the var this namespace interns under the
        ;; symbol (a declared one too), else nil — a referred var, a class
        ;; mapping and a qualified symbol are not interns here.
        ((and (string=? method-name "findInternedVar") (pair? rest) (null? (cdr rest)))
         (let* ((sym (car rest))
                (c (and (symbol-t? sym) (not (symbol-t-ns sym))
                        (var-cell-lookup (jns-name obj) (symbol-t-name sym)))))
           (if (and c (var-cell-defined? c) (not (ns-cell-class-mapping? c))) c jolt-nil)))
        (else (dispatch-miss obj method-name rest))))

;; clojure.lang.Var interop.
(define (rd-var-method obj method-name rest)
  (cond ((and (null? rest) (or (string=? method-name "ns") (string=? method-name "-ns")))
         (intern-ns! (var-cell-ns obj)))
        ((and (null? rest) (or (string=? method-name "sym") (string=? method-name "-sym")))
         (jolt-symbol #f (var-cell-name obj)))
        ;; toSymbol is Var's own qualified name — Symbol.intern of ns.name
        ;; and sym.name. SCI's IVar protocol names it, so an embedder
        ;; extending IVar to clojure.lang.Var (the extension SCI expects a
        ;; host to supply, on jolt exactly as on the JVM) can spell it the
        ;; way it does there.
        ((and (null? rest) (string=? method-name "toSymbol"))
         (jolt-symbol (var-cell-ns obj) (var-cell-name obj)))
        ((and (null? rest) (string=? method-name "toString")) (string-append "#'" (var-cell-ns obj) "/" (var-cell-name obj)))
        ;; Everything below reads the var's root, bound state, or metadata, so a
        ;; lazy var-cell must force its namespace unit first.
        ((begin (when (eq? (var-cell-dyn-bound? obj) 'lazy)
                  (jolt-force-lazy-cell! obj))
                #f) #f)
        ;; getRawRoot is the ROOT value, past any thread binding — how
        ;; fully-satisfies' requiring-resolve reads the global
        ;; clojure.core/*loaded-libs* rather than whatever a load has bound
        ;; over it. deref would answer the binding.
        ((and (null? rest) (string=? method-name "getRawRoot")) (var-cell-root obj))
        ;; Var is an IFn that calls its value.
        ((string=? method-name "invoke") (apply jolt-invoke obj rest))
        ((and (string=? method-name "applyTo") (pair? rest) (null? (cdr rest)))
         (apply jolt-invoke obj (seq->list (jolt-seq (car rest)))))
        ;; The rest of Var's surface, each reading the state the clojure.core
        ;; fn of the same meaning reads: isMacro the cell's macro flag (which
        ;; alter-meta! keeps in step with meta :macro), isBound hasRoot OR a
        ;; thread binding (bound?), hasRoot the root alone, isDynamic /
        ;; isPublic / getTag the meta, deref / get the thread binding then
        ;; the root — an unbound root answers its Unbound object rather than
        ;; throwing, as Var.deref does. These used to fall to "No matching
        ;; field", and typedclojure reads (.isMacro v) at every def it checks.
        ((and (null? rest) (string=? method-name "isMacro")) (var-cell-macro? obj))
        ((and (null? rest) (string=? method-name "isBound")) (jolt-var-bound-one? obj))
        ((and (null? rest) (string=? method-name "hasRoot")) (not (jolt-var-unbound? (var-cell-root obj))))
        ((and (null? rest) (string=? method-name "isDynamic")) (var-cell-dynamic? obj))
        ((and (null? rest) (string=? method-name "isPublic")) (not (rd-var-meta-flag? obj "private")))
        ((and (null? rest) (string=? method-name "getTag")) (rd-var-meta-get obj "tag"))
        ((and (null? rest) (or (string=? method-name "deref") (string=? method-name "get"))) (var-cell-deref obj))
        ;; getThreadBinding is the box the innermost thread binding lives in,
        ;; or nil with none in place — the read deref does before falling
        ;; back to the root. The box is opaque on the JVM (Var$TBox's thread
        ;; and val fields are package-private, so .val / .-val raise there
        ;; too), which leaves nil-vs-not, its class, and the fact that two
        ;; reads of ONE binding are identical?. vars.ss owns the type,
        ;; dyn-binding.ss the interning that gives it that identity.
        ((and (string=? method-name "getThreadBinding") (null? rest))
         (jolt-var-thread-binding obj))
        ;; setMacro sets the flag AND meta :macro, the pair alter-meta! keeps
        ;; together; that and bindRoot's dissoc go through it so they hold the
        ;; var's monitor, as the JVM's alterMeta does. bindRoot / alterRoot go
        ;; through alter-var-root so the validator and watches see the change;
        ;; bindRoot also clears the macro flag, as Var.bindRoot does (a def over
        ;; a macro un-macros it).
        ;; setDynamic writes the FLAG and leaves the metadata alone, as the
        ;; JVM does — the two are separate there, and (:dynamic (meta v))
        ;; after a bare .setDynamic is nil on both now. It answers the var,
        ;; and the boolean overload turns the flag off.
        ((and (string=? method-name "setDynamic") (or (null? rest) (null? (cdr rest))))
         (var-cell-dynamic?-set! obj (if (pair? rest) (jolt-truthy? (car rest)) #t))
         obj)
        ((and (null? rest) (string=? method-name "setMacro"))
         (jolt-alter-meta! obj jolt-assoc jolt-kw-var-macro #t)
         jolt-nil)
        ((and (string=? method-name "bindRoot") (pair? rest) (null? (cdr rest)))
         (jolt-alter-var-root obj (lambda (_) (car rest)))
         (var-cell-macro-flag! obj #f)
         (when (rd-var-meta obj) (jolt-alter-meta! obj jolt-dissoc2 jolt-kw-var-macro))
         jolt-nil)
        ((and (string=? method-name "alterRoot") (fx=? (length rest) 2))
         (apply jolt-alter-var-root obj (car rest) (rd-args->list (cadr rest))))
        ;; unbindRoot puts the root back to the var's Unbound marker — the
        ;; state a bare (def x) leaves. hasRoot goes false and the root reads
        ;; back as clojure.lang.Var$Unbound, which is what ns-unmap already
        ;; writes through the same pair of calls.
        ((and (string=? method-name "unbindRoot") (null? rest))
         (var-root-set! obj (make-jolt-var-unbound (var-cell-ns obj) (var-cell-name obj)))
         jolt-nil)
        ;; set is Var.set: the innermost THREAD binding and never the root.
        ;; jolt-set-var! is the one write path already behind the set!
        ;; special form and var-set — validator first, then the binding
        ;; lookup — so with no binding in place this throws "Can't
        ;; change/establish root binding of: x with set", as Var.set does.
        ((and (string=? method-name "set") (pair? rest) (null? (cdr rest)))
         (jolt-set-var! obj (car rest)))
        ;; fn is (IFn) deref(). IFn is what clojure.core/ifn? answers — a
        ;; fn, a keyword, a symbol, a map, a set, a vector, a var, a
        ;; callable host object, a deftype with invoke — so a var holding
        ;; a keyword hands the keyword back, as on the JVM (fn? alone
        ;; refused it). The cast is the observable half: anything else
        ;; reports a ClassCastException naming the value's class rather
        ;; than handing back a value the caller then fails to invoke.
        ((and (string=? method-name "fn") (null? rest))
         (let ((v (var-cell-deref obj)))
           (if (jolt-ifn-value? v)
               v
               (jolt-throw
                (jolt-host-throwable
                 "java.lang.ClassCastException"
                 (string-append "class " (guard (c (#t "?")) (jolt-class-label v))
                                " cannot be cast to class clojure.lang.IFn"))))))
        (else (dispatch-miss obj method-name rest))))

;; java.lang.Character interop.
(define (rd-char-method obj method-name rest)
  (cond ((and (null? rest) (string=? method-name "toString")) (string obj))
        ((and (null? rest) (string=? method-name "charValue")) obj)
        ((and (null? rest) (string=? method-name "hashCode")) (char->integer obj))
        ((and (pair? rest) (null? (cdr rest)) (string=? method-name "equals"))
         (and (char? (car rest)) (char=? obj (car rest))))
        ;; Character.compareTo(Character) is the difference of the two code
        ;; units. A resolved call casts the argument first (records-interop.ss
        ;; jolt-checkcast), so another class here is the reflector's cast.
        ((and (string=? method-name "compareTo") (pair? rest) (null? (cdr rest)))
         (let ((o (car rest)))
           (cond ((or (char? o) (jsurr? o)) (- (char->integer obj) (char-or-unit->integer o)))
                 (else (jolt-compare-to-fail o "java.lang.Character")))))
        (else (dispatch-miss obj method-name rest))))

;; java.lang.Boolean interop
(define (rd-boolean-method obj method-name rest)
  (cond ((and (string=? method-name "booleanValue") (null? rest)) obj)
        ((and (null? rest) (string=? method-name "toString")) (jolt-str-one obj))
        ((and (null? rest) (string=? method-name "hashCode")) (jolt-hash obj))
        ((and (pair? rest) (null? (cdr rest)) (string=? method-name "equals"))
         (eq? obj (car rest)))
        ((and (string=? method-name "compareTo") (pair? rest) (null? (cdr rest)))
         (if (boolean? (car rest))
             (jolt-compare obj (car rest))
             (jolt-compare-to-fail (car rest) "java.lang.Boolean")))
        (else (dispatch-miss obj method-name rest))))
;; APersistentVector.compareTo(Object) casts its argument inside the method.
(define (rd-vector-compare-to v o)
  (cond ((pvec? o) (jolt-compare v o))
        ((user-vector? o) (pvec-compare-to v o))
        ((jolt-nil? o)
         (throw-jvm 'NullPointerException
                    (jolt-null-invoke "clojure.lang.IPersistentVector.count()" "v")))
        (else (jolt-cast-throw o "clojure.lang.IPersistentVector"))))

;; A java.util collection mutator on an immutable collection (see the arm in
;; record-method-dispatch-base).
(define (rd-coll-mutator-call obj method-name rest)
  (jutil-check-bulk-arg! method-name rest)
  (let ((empty? (jolt-nil? (jolt-seq obj))))
    (cond
      ((string=? method-name "removeIf")
       (jutil-need-arg (car rest))
       (if (and (not empty?)
                (let loop ((s (jolt-seq obj)))
                  (and (not (jolt-nil? s))
                       (or (jolt-truthy? (jolt-fi-call (car rest) "test" (seq-first s)))
                           (loop (seq-step s))))))
           (throw-jvm 'UnsupportedOperationException jolt-nil)
           #f))
      ((string=? method-name "replaceAll")
       (jutil-need-arg (car rest))
       (if empty? jolt-nil (throw-jvm 'UnsupportedOperationException jolt-nil)))
      ((not empty?) (throw-jvm 'UnsupportedOperationException jolt-nil))
      ((or (string=? method-name "removeFirst") (string=? method-name "removeLast"))
       (throw-jvm 'NoSuchElementException jolt-nil))
      ((string=? method-name "sort") jolt-nil)
      (else (throw-jvm 'UnsupportedOperationException jolt-nil)))))

;; x.equals(o) for a value with no equals of its own: the JVM's equals for a
;; Clojure collection, which is not =. Its elements are compared by Util.equals,
;; k1 == k2 || k1.equals(k2): by identity first, then Object.equals, under which a
;; Double equals another by bits (NaN equals NaN, 0.0 does not equal -0.0). So
;; (.equals [x] [x]) holds for a NaN x where (= [x] [x]) does not.
;;  - a vector, seq or list (Sequential), or a java.util list such as an
;;    ArrayList, equals any Sequential or java.util.List with Util.equals
;;    elements, in order (APersistentVector.doEquals, ASeq.equals,
;;    AbstractList.equals); a queue, any Sequential
;;  - a map, a defrecord or a java.util map equals any java.util.Map with the
;;    same keys whose values are Util.equals (APersistentMap.mapEquals,
;;    AbstractMap.equals); a record's type is not compared, where ='s is
;;  - a set, or a java.util set, equals any java.util.Set of its size all of
;;    whose members it holds (APersistentSet.setEquals, AbstractSet.equals)
;; Anything else is =. A sorted map or set takes a key its comparator refuses for one it
;; does not have.
(define (rd-util-equals? a b) (or (eq? a b) (objects-equals? a b)))
(define (rd-java-sequential? x)
  (or (pvec? x) (cseq? x) (empty-list-t? x) (jolt-lazyseq? x)
      (rd-instance-of? "clojure.lang.Sequential" x)))
(define (rd-java-list? x)
  (or (jutil-list? x) (rd-java-sequential? x) (rd-java-kind? x '(ralist list) "java.util.List")))
;; Is X a java.util CNAME? A host value is one when its tag is registered as one of KINDS
;; (jutil-colls.ss), which host-registry-test.ss checks against the class graph; asking
;; the graph walks every class arm.
(define (rd-java-kind? x kinds cname)
  (if (jhost? x) (and (memq (jutil-any-kind x) kinds) #t) (rd-instance-of? cname x)))
;; APersistentVector.doEquals compares the hash codes of a List that is no vector first: a
;; type of the program's that is one and writes no hashCode has its identity's.
(define (jolt-dot-equals obj o)
  (cond ((htable-sorted? obj) (sc-cce-false (lambda () (rd-coll-equals? obj o))))
        ((and (pvec? obj) (or (jrec? o) (jreify? o)) (not (user-vector? o)) (rd-instance-of? "java.util.List" o))
         (and (eqv? (jolt-java-hashcode o) (jolt-java-hashcode obj)) (rd-coll-equals? obj o)))
        (else (rd-coll-equals? obj o))))
;; AbstractMap.equals and AbstractSet.equals: the map looks its keys up in the other one
;; and the set the other one's members in itself, and either takes a key that is refused,
;; for its class or as null, for a missing one. A hash map or set of jolt's refuses none.
(define (abstract-coll-equals? obj o)
  (let* ((map? (rd-java-map? obj)) (asked (if map? o obj)))
    (define (same?)
      ;; Two sorted ones list equal keys alike, so they are compared in step first, as
      ;; ConcurrentSkipListMap.equals does: a lookup calls the comparator at every level.
      (or (and (jutil-sorted? obj) (jutil-sorted? o) (jutil-listed-alike? obj o))
          (if map? (rd-same-entries? obj o rd-util-equals?) (rd-same-members? obj o))))
    (and (if map? (rd-java-map? o) (rd-java-set? o))
         (let ((n (jutil-size obj)))
           (and (= n (jutil-size o))
                (or (eqv? n 0)
                    (if (or (pmap? asked) (pset? asked))
                        (same?)
                        (false-on-throw '("java.lang.ClassCastException" "java.lang.NullPointerException") same?))))))))
;; AbstractList.equals, V being the list's elements as a vector: a List equals only a
;; List, which a Sequential need not be (PersistentQueue is none).
(define (abstract-list-equals? v o)
  (and (or (pvec? o) (rd-java-kind? o '(ralist list) "java.util.List")) (rd-coll-equals? v o)))
(define (rd-coll-equals? obj o)
  (cond ((or (jrec-record? obj) (pmap? obj) (htable-sorted-map? obj)
             (and (jhost? obj) (rd-java-map? obj)))
         (and (rd-java-map? o) (= (jolt-count obj) (jolt-count o)) (rd-same-entries? obj o rd-util-equals?)))
        ((or (pset? obj) (htable-sorted-set? obj) (and (jhost? obj) (rd-java-set? obj)))
         (and (rd-java-set? o) (= (jolt-count obj) (jolt-count o)) (rd-same-members? obj o)))
        ;; two vectors by index, without a seq over either
        ((and (pvec? obj) (pvec? o))
         (let ((n (jolt-count obj)))
           (and (= n (jolt-count o))
                (let loop ((i 0))
                  (or (= i n)
                      (and (rd-util-equals? (jolt-nth obj i) (jolt-nth o i))
                           (loop (+ i 1))))))))
        ((or (pvec? obj) (cseq? obj) (empty-list-t? obj) (jolt-lazyseq? obj)
             (jolt-queue? obj) (and (jhost? obj) (rd-java-kind? obj '(ralist list) "java.util.List")))
         (and (if (jolt-queue? obj) (rd-java-sequential? o) (rd-java-list? o))
              (let loop ((a (jolt-seq obj)) (b (jolt-seq o)))
                (cond ((jolt-nil? a) (jolt-nil? b))
                      ((jolt-nil? b) #f)
                      (else (and (rd-util-equals? (jolt-first a) (jolt-first b))
                                 (loop (jolt-next a) (jolt-next b))))))))
        (else (if (jolt= obj o) #t #f))))
(define (rd-java-map? x)
  (or (pmap? x) (htable-sorted-map? x) (rd-java-kind? x '(map) "java.util.Map")))
(define (rd-java-set? x)
  (or (pset? x) (htable-sorted-set? x) (rd-java-kind? x '(set entries) "java.util.Set")))
;; Set.contains as a persistent set answers it: Util.equiv, identity first, so a
;; NaN member is found by itself (contains? tests = alone). A NaN is the one
;; value = calls unequal to itself, so only a NaN probe that = missed pays the
;; walk. HAS? is jolt-contains?, or what it does for SET.
(define (rd-set-has? set x) (rd-set-holds? jolt-contains? set x))
(define (rd-set-holds? has? set x)
  (or (jolt-truthy? (has? set x))
      (and (flonum? x) (not (= x x))
           (let loop ((s (jolt-seq set)))
             (and (not (jolt-nil? s)) (or (eq? (jolt-first s) x) (loop (jolt-next s))))))))
;; the members of two sets of one size, and the entries of two maps of one size, whose
;; values SAME? compares
(define (rd-same-members? set o)
  (let ((has? (rd-op-for set jolt-contains-arms jolt-contains?)))
    (rd-every? (lambda (x) (rd-set-holds? has? set x)) o)))
(define (rd-same-entries? m o same?)
  (let ((ref (rd-op-for o jolt-get-arms jolt-get)))
    (rd-every? (lambda (e) (rd-maps-to? ref o (jolt-nth e 0 jolt-nil) (jolt-nth e 1 jolt-nil) same?)) m)))
;; what OP does for COLL: a host value's arm, found once for all the keys
(define (rd-op-for coll arms op)
  (let ((arm (and (jhost? coll) (find (lambda (arm) ((car arm) coll)) arms))))
    (if arm (cdr arm) op)))
;; Does PRED hold for all of C? A java.util shim lists its elements (jutil-colls.ss) for
;; less than the seq over its live entries costs.
(define (rd-every? pred c)
  (if (jutil-any-kind c)
      (for-all pred (jutil-coll-elems c))
      (let loop ((s (jolt-seq c)))
        (or (jolt-nil? s) (and (pred (jolt-first s)) (loop (jolt-next s)))))))
;; Has the map O, which REF reads, the key K with a value SAME? as V? Looked up once, but
;; for a type of a program's own, which is asked containsKey and then get.
(define rd-no-value (list 'no-value))
(define (rd-maps-to? ref o k v same?)
  (if (or (jrec? o) (jreify? o))
      (and (jolt-truthy? (jolt-contains? o k)) (same? v (jolt-get o k jolt-nil)))
      (let ((w (ref o k rd-no-value)))
        (and (not (eq? w rd-no-value)) (same? v w)))))
;; The declared field (.NAME obj) with no arguments reads when the type declares no
;; such method, as its keyword, or #f. Declared slots only, under either spelling
;; (jrec-member-field): a key assoc'd onto a record is in its extension map, not a
;; field of its class. A no-arg method the class inherits, as Object.toString, is
;; what the JVM calls, whatever the field; the compiler asks the same of a hinted
;; read (java/records-interop.ss class-field-read, where class-nullary-method? is).
(define (jrec-bare-field obj name)
  (let ((k (jrec-member-field obj (keyword #f name))))
    (and k (not (class-nullary-method? (jrec-rtag obj) name)) k)))
(define (record-method-dispatch-base obj method-name rest-args)
  (let ((rest (method-rest-args->list rest-args)))
    (cond
      ;; clojure.lang.MultiFn interop on a defmulti value: addMethod/removeMethod/
      ;; getMethod/getMethodTable, the same table (defmethod) fills — schema's
      ;; abstract-map registers dispatch methods by calling .addMethod directly.
      ((jolt-multifn? obj)
       (rd-multifn-method obj method-name rest))
      ((jrec? obj) (rd-jrec-method obj method-name rest))
      ((jreify? obj)
       => (lambda (_)
            (rd-reify-method obj method-name rest rest-args)))
      ;; java.lang.String interop: defined in natives-str.ss, loaded
      ;; after this file (free reference, resolved at call time).
      ((string? obj) (jolt-string-method method-name obj rest))
      ((jiterator? obj)
       (rd-iterator-method obj method-name rest))
      ((and (null? rest) (string=? method-name "iterator")) (rd-collection-iterator obj))
      ;; clojure.lang.Keyword interop: a Keyword carries an interned `sym` field
      ;; (the symbol form, ns + name) plus the Named methods. honeysql/reitit read
      ;; (.sym k) on their :clj branch to recover the symbol without the colon.
      ((keyword-t? obj)
       (rd-keyword-method obj method-name rest))
      ;; clojure.lang.Symbol interop: the Named methods + getName/getNamespace.
      ((symbol-t? obj)
       (rd-symbol-method obj method-name rest))
      ;; clojure.lang.IReference's two methods, for all five of its kinds at once.
      ;; Above the Namespace and Var arms, which answer for their whole class.
      ((and (or (var-cell? obj) (jolt-builtin-ireference? obj))
            (rd-ireference-method method-name (length rest)))
       => (lambda (f) (apply f obj rest)))
      ;; clojure.lang.Namespace: name/getName yield the ns name as a Symbol (JVM:
      ;; Namespace.name is a Symbol). clojure.spec.alpha reads (.name *ns*).
      ((jns? obj)
       (rd-namespace-method obj method-name rest))
      ;; clojure.lang.ARef's watch/validator surface, answered for all four
      ;; watchable reference types at once — atom, var, ref, agent. Each already
      ;; IS an IRef by class ((instance? clojure.lang.IRef a) is true and
      ;; (supers clojure.lang.Atom) lists ARef), but the METHODS were missing, so
      ;; a library reaching the seam through interop rather than
      ;; clojure.core/add-watch got "No matching method addWatch found taking 2
      ;; args for class clojure.lang.Atom".
      ;;
      ;; It sits above the Var arm because a Var answers these too, and the
      ;; receiver guard runs FIRST: a deftype spelling a method the same way is
      ;; not watchable, so it never gets here (its own methods answered in the
      ;; dot-form arm anyway), and a plain value falls through to dispatch-miss.
      ((and (jolt-iref-watchable? obj) (rd-iref-method method-name (length rest)))
       => (lambda (f) (apply f obj rest)))
      ;; ...and the interface each reference type declares BELOW ARef: IDeref for
      ;; every one of them, IAtom/IAtom2 for an atom, Ref's transaction and
      ;; history surface for a ref. Agent's own half is a registered arm in
      ;; java/concurrency.ss, where its natives live. Same shape as the watch arm
      ;; above — receiver first, then name and arity — so a wrong arity or a
      ;; receiver of the wrong kind falls through to dispatch-miss and reports the
      ;; JVM's "No matching method" rather than faulting inside a native.
      ((and (jolt-atom? obj) (rd-atom-method method-name (length rest)))
       => (lambda (f) (apply f obj rest)))
      ((and (jolt-ref? obj) (rd-ref-method method-name (length rest)))
       => (lambda (f) (apply f obj rest)))
      ;; clojure.lang.Volatile declares reset beside deref, and answers the new
      ;; value as vreset! does. yaml-parser's :clj macros write through it.
      ((and (jvol? obj) (string=? method-name "reset") (fx=? (length rest) 1))
       (jolt-vreset! obj (car rest)))
      ((and (rd-derefable? obj) (rd-ideref-method obj method-name (length rest)))
       => (lambda (f) (apply f obj rest)))
      ;; clojure.lang.Var: ns -> its Namespace, sym -> the simple-name Symbol.
      ;; clojure.spec.alpha's ->sym reads (.name (.ns v)) and (.sym v).
      ((var-cell? obj)
       ;; ns and sym are public final FIELDS of clojure.lang.Var, so the JVM reads
       ;; each under BOTH spellings: (.ns v) through the Reflector's
       ;; method-then-field fallback for a no-arg member, (.-ns v) as the field
       ;; itself. Only these two take the dash — (.-getRawRoot v) is a field miss
       ;; on the JVM, so every arm below stays bare-name only and a dashed
       ;; spelling of one falls through to "No matching field found".
       ;;
       ;; `name` and `getName` are deliberately NOT here. They were jolt-only
       ;; aliases for sym and toSymbol, and Clojure 1.12.5 answers neither —
       ;; (.name v) and (.getName v) both raise "No matching field found", since
       ;; Var is not Named and has no getName. Answering where the JVM refuses is
       ;; the worse half of an interop gap: code written against jolt reads them
       ;; and then breaks on the JVM, with nothing here to warn it. Both now fall
       ;; through to dispatch-miss. Nothing reads them — each alias was made to
       ;; log its receiver and every gate run over it, jolt and clojure.core and
       ;; the corpus and the lib-conformance suites and the self-host, with no
       ;; hit (jolt-ggd).
       (rd-var-method obj method-name rest))
      ;; java.lang.Throwable interop over a Chez condition. A jolt host error
      ;; (`error`/`assertion-violationf`) raises a Chez condition; Clojure code
      ;; that catches it as a Throwable reads (.getMessage e) / (.toString e).
      ;; The surface itself is the ONE shared Throwable table (throwable-method,
      ;; records-interop.ss), so a raw condition and an ex-info answer exactly the
      ;; same set of methods — restating them here is what let the two drift.
      ((condition? obj)
       (cond ((throwable-method obj method-name rest) => car)
             (else (dispatch-miss obj method-name rest))))
      ;; java.lang.Character interop: (.toString \+) -> "+", etc.
      ((char? obj)
       (rd-char-method obj method-name rest))
      ((boolean? obj)
       (rd-boolean-method obj method-name rest))
      ;; java.util.SequencedCollection (JDK 21) over jolt's own persistent
      ;; collections — a vector / list / seq is a java.util.List, which is one.
      ;; A SET is not, sorted or otherwise (see rd-persistent-list? above), so these
      ;; three stay off it. getFirst / getLast raise NoSuchElementException on an
      ;; empty one; reversed() is a reverse-order VIEW there, and for an
      ;; immutable collection a copy is that view.
      ((and (string=? method-name "getFirst") (rd-persistent-list? obj))
       (let ((s (jolt-seq obj)))
         (if (jolt-nil? s) (throw-jvm 'NoSuchElementException jolt-nil) (seq-first s))))
      ((and (string=? method-name "getLast") (rd-persistent-list? obj))
       (if (jolt-nil? (jolt-seq obj)) (throw-jvm 'NoSuchElementException jolt-nil) (rd-coll-last obj)))
      ((and (string=? method-name "reversed") (rd-persistent-list? obj))
       (let ((items (reverse (seq->list (jolt-seq obj)))))
         (cond ((pvec? obj) (apply jolt-vector items))
               ((null? items) jolt-empty-list)
               (else (list->cseq items)))))
      ;; The java.util.Collection / List / Set mutators: an immutable collection
      ;; refuses every one it HAS with UnsupportedOperationException, as on the
      ;; JVM — these used to fall to dispatch-miss, an IllegalArgumentException
      ;; "no matching method" that a (catch UnsupportedOperationException …) does
      ;; not see. Which ones it has is rd-coll-mutator? above; one it merely
      ;; SPELLS goes back to being that miss. A deftype is not a persistent
      ;; collection here: its own methods answered above, and an interface method
      ;; it does not declare stays its own miss.
      ;;
      ;; On an EMPTY collection three of them never reach a mutation to refuse,
      ;; because they are DEFAULT methods that walk the elements first and so the
      ;; JVM has answered before it can throw: removeFirst / removeLast raise
      ;; NoSuchElementException (the same empty check getFirst / getLast make
      ;; above), removeIf answers false — it removed nothing — and replaceAll and
      ;; sort are void and do nothing at all. removeIf's default walks the
      ;; elements and calls remove() only for one the predicate MATCHES, so on a
      ;; non-empty collection it is the predicate that decides: no match is
      ;; false, a match is the refusal. (replaceAll and sort call set() for
      ;; every element and refuse on any non-empty one.)
      ((rd-coll-mutator? obj method-name (length rest))
       (rd-coll-mutator-call obj method-name rest))
      ;; universal Object methods on any remaining value (boolean, etc.).
      ((and (null? rest) (string=? method-name "toString")) (jolt-str-one obj))
      ;; a seq or list is a java.util.List: List.hashCode (31*h + e.hashCode),
      ;; which an infinite one refuses (CLJ-2839) — not its hasheq
      ((and (null? rest) (string=? method-name "hashCode"))
       (if (or (cseq? obj) (empty-list-t? obj) (jolt-lazyseq? obj))
           (jolt-java-hashcode obj)
           (jolt-hash obj)))
      ((and (pair? rest) (null? (cdr rest)) (string=? method-name "equals")) (jolt-dot-equals obj (car rest)))
      ((and (null? rest) (string=? method-name "isRealized") (rd-realized obj)) => car)
      ;; __methodImplCache is the JVM's per-fn protocol-method cache. jolt does not
      ;; cache protocol dispatch, so a read is nil (and the paired set! is a no-op):
      ;; libraries that wrap protocol methods sync this cache (schema's fn
      ;; instrumentation) and a consistent nil makes that a safe no-op.
      ((string=? method-name "__methodImplCache") jolt-nil)
      (else (dispatch-miss obj method-name rest)))))

;; The end of the .method dispatch chain: the library extension tier, then the
;; throw. EVERY "this receiver has no such method" path routes here — the
;; per-type arms and the base's per-type conds each used to raise their own
;; throw-jvm with their own wording, which split the error surface (a File said
;; "No matching method for File: x" while a String said "No matching field
;; found: x for class java.lang.String", and neither applied the nil -> NPE
;; rule) and, more to the point, put those receivers out of reach of the
;; extension tier below.
;;
;; class-extensions.ss sets the hook the first time a library registers a
;; non-override extension; it is #f until then, so a process that never uses the
;; seam pays nothing and misses throw exactly as before. The hook answers
;; (obj method-name) -> proc | #f.
(define class-ext-fallback-hook #f)
(define (set-class-ext-fallback-hook! f) (set! class-ext-fallback-hook f))

;; The concrete methods of an abstract host class, for a reify that declares the
;; class and did not write the method: (obj method-name) -> proc | #f, the proc
;; taking the reify as its first argument. host-static.ss installs it over its
;; per-class tables (register-abstract-methods!); until then a reify's method
;; miss is a miss, as it was.
(define abstract-class-method-hook #f)
(define (set-abstract-class-method-hook! f) (set! abstract-class-method-hook f))
;; An interface's DEFAULT methods (Predicate.negate, Function.andThen, …) answer
;; for any value that implements the interface and has no method of that name
;; itself — a reify, a deftype, or a functional-interface value jolt built —
;; as the JVM's interface dispatch does. java/fi-defaults.ss installs the lookup;
;; it answers a procedure of (self arg ...) or #f.
(define iface-default-hook #f)
(define (set-iface-default-hook! f) (set! iface-default-hook f))
;; java.lang.Enum's instance methods for an enum constant whose own dispatch has
;; no such method (java/enums.ss installs it): (obj method-name argc) -> proc | #f.
(define enum-method-hook #f)
(define (set-enum-method-hook! f) (set! enum-method-hook f))
;; Every value is a java.lang.Object, so the methods every class inherits from
;; it answer for a value no tier claimed, last of all: hashCode and
;; equals by identity, toString as Class@hash, getClass. Without this a host
;; value with no method table of its own -- a java.util.regex.Pattern -- refused
;; (.hashCode p) with "No matching field found", and so did the str of a record
;; holding one, whose hash asks each field for its hashCode. A value whose class
;; overrides one of these answers through its own table before this is reached.
(define (object-method-fallback method-name)
  ;; A rest lambda rather than a case-lambda: Gambit's expander drops the rest
  ;; parameter of a (o) / (o . r) pair (gambitunbound).
  (define (of-arity argc f)
    (lambda (o . args)
      (if (fx=? (length args) argc)
          (apply f o args)
          (no-method-throw method-name o (length args)))))
  (cond ((string=? method-name "hashCode")
         (of-arity 0 (lambda (o) (->num (jolt-identity-hasheq o)))))
        ((string=? method-name "equals")
         (of-arity 1 (lambda (o x) (eq? o x))))
        ((string=? method-name "toString")
         (of-arity 0 (lambda (o) (string-append (jolt-class-label o) "@" (jolt-identity-hex o)))))
        ((string=? method-name "getClass")
         (of-arity 0 (lambda (o) (jolt-class o))))
        (else #f)))
;; A class's method has the munged name, th_foo for (th-foo [this]), and jolt files a
;; type's as written. The method of OBJ's type that takes NARGS arguments and has NAME
;; in another spelling, or #f.
(define (respelled-method obj name nargs)
  (let* ((munged (class-munge-name name))
         (nm (find (lambda (n) (and (not (string=? n name)) (string=? (class-munge-name n) munged)))
                   (cond ((jrec? obj) (type-method-names (jrec-rtag obj)))
                         ((jreify? obj) (reify-method-names obj))
                         (else '()))))
         (f (and nm (if (jrec? obj)
                        (find-method-any-protocol-arity (jrec-rtag obj) nm (fx+ nargs 1))
                        (reify-method-ref obj nm)))))
    (and f (proc-accepts? f (fx+ nargs 1)) f)))
;; What some interfaces and AFn give a runtime value whose class has them:
;; (name argument-count class procedure). A collection's own table and a program's type's
;; methods are asked before.
(define value-class-methods
  (list (list "meta" 0 "clojure.lang.IMeta" (lambda (o) (jolt-meta o)))
        (list "withMeta" 1 "clojure.lang.IObj" (lambda (o m) (jolt-with-meta o m)))
        (list "alterMeta" 2 "clojure.lang.IReference"
              (lambda (o f args) (apply jolt-alter-meta! o f (rd-args->list args))))
        (list "resetMeta" 1 "clojure.lang.IReference" (lambda (o m) (jolt-reset-meta! o m)))
        (list "hasheq" 0 "clojure.lang.IHashEq" (lambda (o) (jolt-hasheq o)))
        (list "drop" 1 "clojure.lang.IDrop" (lambda (o n) (jolt-nthnext o n)))
        (list "keyIterator" 0 "clojure.lang.IMapIterable" (lambda (o) (rd-collection-iterator (jolt-keys o))))
        (list "valIterator" 0 "clojure.lang.IMapIterable" (lambda (o) (rd-collection-iterator (jolt-vals o))))
        (list "call" 0 "clojure.lang.AFn" (lambda (o) (jolt-invoke o)))
        (list "run" 0 "clojure.lang.AFn" (lambda (o) (jolt-invoke o) jolt-nil))))
(define (value-class-method obj name argc)
  (let ((row (assoc name value-class-methods)))
    (and row (fx=? argc (cadr row)) (not (jrec? obj)) (not (jreify? obj))
         (jolt-truthy? (instance-check (caddr row) obj))
         (cadddr row))))
(define (dispatch-miss obj method-name args)
  (let ((d (or (and enum-method-hook (enum-method-hook obj method-name (length args)))
               (and iface-default-hook (iface-default-hook obj method-name (length args))))))
    (if d
        (apply d obj args)
        (let ((f (and class-ext-fallback-hook (class-ext-fallback-hook obj method-name))))
          (cond
            (f (apply jolt-invoke f obj args))
            ;; a method a host shim that loads on first reference adds to a class
            ;; already here (lazy-shims.ss): load it and dispatch again
            ((lazy-shims-method! method-name)
             (record-method-dispatch obj method-name (apply jolt-vector args)))
            ;; one a library adds to a runtime class, :jolt/provides
            ;; "java.util.TimeZone#getDisplayName" (host-static.ss)
            ((lib-method-autoload-key obj method-name)
             => (lambda (key)
                  (parameterize ((lib-member-retrying key))
                    (record-method-dispatch obj method-name (apply jolt-vector args)))))
            ((value-class-method obj method-name (length args)) => (lambda (m) (apply m obj args)))
            ((and (not (jolt-nil? obj)) (object-method-fallback method-name))
             => (lambda (m) (apply m obj args)))
            ((respelled-method obj method-name (length args)) => (lambda (m) (apply jolt-invoke m obj args)))
            ((abstract-method? obj method-name (length args)) (abstract-method-throw obj method-name))
            (else (no-method-throw method-name obj (length args))))))))

;; The end of the dispatch chain. A method call on nil is the JVM's
;; NullPointerException; anything else is its IllegalArgumentException ("No
;; matching method"). Raising a raw host error here left the value classless, so
;; a catch clause could not select it and (class e) read :object.
;;
;; Which of the two it is follows the JVM's reflector. A no-arg member read tries
;; the method and then the FIELD, so (.-x obj) and a missed 0-arg (.x obj) both
;; end as "No matching field found" — getting here with a dash and no arguments
;; means no arm claimed it, since dot-forms.ss answers a field read only for a
;; declared deftype/defrecord slot. A miss with arguments can only have been a
;; method, dash or no dash: (.-name x arg) is a call of the member named "-name",
;; and the dash is part of what the JVM looked for (it munges it to _name), so
;; only the field wording reads it back off. It used to word every dashed miss as
;; a field, arguments and all.
;;
;; Either wording names the member as the JVM's compiler munged it before the
;; reflector looked — nope? is nope_QMARK_, what-now is what_now, -go is _go —
;; which is the spelling a caller sees on the JVM and greps for. class-munge-name
;; (java/host-class.ss) loads after this file, like jolt-class-name below; both
;; are resolved at call time.
(define (no-method-throw method-name obj . maybe-argc)
  (let* ((argc (if (null? maybe-argc) 0 (car maybe-argc)))
         (dashed? (and (> (string-length method-name) 1)
                       (char=? (string-ref method-name 0) #\-)))
         (bare (if dashed? (substring method-name 1 (string-length method-name)) method-name)))
    (cond
      ((jolt-nil? obj)
       (throw-jvm (quote NullPointerException)
                  (string-append (if (and dashed? (fx=? argc 0)) "Cannot read field \"" "Cannot invoke \"")
                                 (if (fx=? argc 0) bare method-name) "\" because the target is null")))
      ((fx=? argc 0)
       (throw-jvm (quote IllegalArgumentException)
                  (string-append "No matching field found: " (class-munge-name bare) " for class "
                                 (guard (e (#t "?")) (jolt-class-label obj)))))
      (else
       (throw-jvm (quote IllegalArgumentException)
                  (string-append "No matching method " (class-munge-name method-name) " found taking "
                                 (number->string argc) " args for class "
                                 (guard (e (#t "?")) (jolt-class-label obj))))))))

;; (jolt-fi-call f method arg ...) — call the java.util.function argument of a
;; host method: a Clojure fn (or any invokable, a keyword or a map) is invoked,
;; and a reify / deftype implementing the interface has its one method called by
;; name. Clojure 1.12 coerces a fn to the interface at the call site, so both
;; shapes reach a JVM method; jolt has no coercion, so a shim that only
;; jolt-invokes its argument refused the reify with "cannot be cast to
;; clojure.lang.IFn" — (.computeIfAbsent m k (reify Function (apply [_ k] …)))
;; failed that way while the comment below said it worked.
;; A functional-interface value jolt builds itself — what Predicate.negate or
;; Function.andThen answers (java/fi-defaults.ss) — is a jhost tagged
;; "fi-lambda:<interface>" whose state is #(proc): it is called through proc.
;; The fixed arities keep a plain fn's call free of the rest list and apply.
(define (fi-lambda? f)
  (and (jhost? f)
       (let ((t (jhost-tag f)))
         (and (string? t) (fx>? (string-length t) 10)
              (char=? (string-ref t 0) #\f) (char=? (string-ref t 2) #\-)
              (char=? (string-ref t 9) #\:)
              (string=? (substring t 0 10) "fi-lambda:")))))
(define (fi-lambda-proc f) (vector-ref (jhost-state f) 0))
(define jolt-fi-call
  (case-lambda
    ((f method)
     (cond ((procedure? f) (jolt-invoke f))
           ((iface-method f method 1) (record-method-dispatch f method jolt-nil))
           ((fi-lambda? f) ((fi-lambda-proc f)))
           (else (jolt-invoke f))))
    ((f method a)
     (cond ((procedure? f) (jolt-invoke1 f a))
           ((iface-method f method 2) (record-method-dispatch f method (list->cseq (list a))))
           ((fi-lambda? f) ((fi-lambda-proc f) a))
           (else (jolt-invoke1 f a))))
    ((f method a b)
     (cond ((procedure? f) (jolt-invoke2 f a b))
           ((iface-method f method 3) (record-method-dispatch f method (list->cseq (list a b))))
           ((fi-lambda? f) ((fi-lambda-proc f) a b))
           (else (jolt-invoke2 f a b))))
    ((f method . args)
     (cond ((procedure? f) (apply jolt-invoke f args))
           ((iface-method f method (fx+ 1 (length args)))
            (record-method-dispatch f method (if (null? args) jolt-nil (list->cseq args))))
           ((fi-lambda? f) (apply (fi-lambda-proc f) args))
           (else (apply jolt-invoke f args))))))
;; Is x an instance of the named class (a reify or deftype declaring it)?
(define (rd-instance-of? cname x)
  (and (not (procedure? x)) (jolt-truthy? (instance-check cname x))))

;; The two forEach walks, and whether F is what Iterable.forEach's Consumer
;; parameter takes: a Consumer, or anything that is a clojure.lang.IFn, which
;; Clojure 1.12 adapts to the interface.
(define (rd-ifn? f)
  (or (procedure? f) (keyword? f) (jolt-map? f) (jolt-set? f) (jolt-vector? f)
      (and (not (jolt-nil? f)) (jch-isa? (jolt-cast-class-name f) "clojure.lang.IFn"))))
(define (rd-consumer-arg? f)
  (or (procedure? f) (rd-instance-of? "java.util.function.Consumer" f) (rd-ifn? f)))
(define (rd-for-each-elements obj f)
  (let loop ((s (jolt-seq obj)))
    (if (jolt-nil? s)
        (list jolt-nil)
        (begin (jolt-fi-call f "accept" (seq-first s))
               (loop (seq-step s))))))
(define (rd-for-each-entries obj f)
  (let loop ((s (jolt-seq obj)))
    (if (jolt-nil? s)
        (list jolt-nil)
        (let ((e (seq-first s)))
          (jolt-fi-call f "accept" (jolt-nth e 0) (jolt-nth e 1))
          (loop (seq-step s))))))
;; Map.forEach(BiConsumer), the overload a call whose receiver the compiler types
;; a java.util.Map resolves to (records-interop.ss registers it as that
;; signature's entry; the analyzer calls this). The argument is cast first, as
;; the resolved call's checkcast does, adapting an IFn. A jolt map is also an
;; Iterable and would take Iterable's overload by name, so it walks here; any
;; other Map has the one forEach, which its own dispatch answers.
(define (jolt-map-for-each m f)
  (unless (or (jolt-nil? f) (rd-ifn? f) (rd-instance-of? "java.util.function.BiConsumer" f))
    (jolt-checkcast-fail f "java.util.function.BiConsumer"))
  (cond ((and (jolt-map? m) (not (jolt-nil? m)))
         (when (jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
         (car (rd-for-each-entries m f)))
        (else (record-method-dispatch m "forEach" (list->cseq (list f))))))
;; The java.util.Map mutators an immutable map refuses (APersistentMap), and the
;; Map methods it inherits (the defaults, containsValue), which refuse only when
;; they come to call one of them
;; (coll-defaults.ss cd-map-defaults, over this map's get / containsKey / put /
;; remove): (.putIfAbsent {:a 1} :a 2) answers 1, (.remove {:a 1} :b 1) false.
(define rd-map-mutators '(("put" 2) ("putAll" 1) ("clear" 0) ("remove" 1)))
(define rd-map-default-names
  '(("getOrDefault" 2) ("containsValue" 1)
    ("remove" 2) ("putIfAbsent" 2) ("replace" 2) ("replace" 3) ("replaceAll" 1)
    ("compute" 2) ("computeIfAbsent" 2) ("computeIfPresent" 2) ("merge" 3)))
;; Collection.toArray(T[]) and toArray(IntFunction), and the Map defaults an
;; immutable map inherits, need the array and java.util shims, which only the
;; Chez host loads (coll-defaults.ss sets them), as List.listIterator and a seq's
;; subList do. Unset, toArray ignores its argument, that subList is a vector's and
;; the others fall through.
(define rd-to-array-into-hook #f)
(define rd-map-default-hook #f)
(define rd-list-iterator-hook #f)
(define rd-sub-list-hook #f)
(define (set-rd-coll-hooks! to-array map-default list-iterator sub-list)
  (set! rd-list-iterator-hook list-iterator)
  (set! rd-sub-list-hook sub-list)
  (set! rd-to-array-into-hook to-array)
  (set! rd-map-default-hook map-default))
(def-var! "jolt.host" "map-for-each" jolt-map-for-each)

;; --- the java.util collection surface of a jolt collection --------------------
;; count/seq/nth/get/containsKey/contains/size/isEmpty/hashCode, the
;; IPersistent* mutators, the java.util.Map views and .iterator/.reduce, as
;; dot-forms.ss dispatches them for a (. coll member) on a vector/map/set. Here
;; rather than in java/dot-forms.ss because this file is shared with the Gambit
;; boot while the java/ tree is not.
;;
;; Which JVM class a builtin collection is decides which of these methods it
;; has at all: a seq is an ISeq and a java.util.List but not Associative, a set
;; has no valAt, a map is no Collection. dot-coll-kind names the class family,
;; and a method only some families have checks it (dot-coll-has!), raising the
;; JVM's own "No matching method" for the rest -- where answering anyway was
;; jolt saying yes to a call the JVM rejects. #f is a value whose methods are
;; its own business (a type of the program's, which rd-jrec-method answers, or a
;; proxy that is a map), so nothing is gated.
;; A host collection outside this file (the queue) registers its family.
(define dot-coll-kind-arms '())
(define (register-dot-coll-kind! pred kind)
  (set! dot-coll-kind-arms (cons (cons pred kind) dot-coll-kind-arms)))
(define (dot-coll-kind obj)
  (cond ((jrec? obj) #f)
        ((jolt-vector? obj) 'vec)
        ((pmap? obj) 'map)
        ((pset? obj) 'set)
        ((empty-list-t? obj) 'empty-list)
        ((cseq? obj) (if (cseq-list? obj) 'list 'seq))
        ((jolt-lazyseq? obj) 'lazy)
        ((htable-sorted-map? obj) 'smap)
        ((htable-sorted-set? obj) 'sset)
        (else (let loop ((as dot-coll-kind-arms))
                (cond ((null? as) #f)
                      (((caar as) obj) (cdar as))
                      (else (loop (cdr as))))))))
;; the families, by the interface that brings the methods
(define dck-seq '(list empty-list seq lazy))                     ; ISeq
(define dck-list '(vec list empty-list seq lazy))                ; java.util.List
(define dck-stack '(vec list empty-list queue))                  ; IPersistentStack
(define dck-assoc '(vec map smap))                               ; Associative
(define dck-coll '(vec set sset list empty-list seq lazy queue)) ; java.util.Collection
(define dck-all (cons* 'map 'smap dck-coll))
;; Inline, with the three common records tested first: this runs on every gated
;; interop call, and a call out to the full classifier was a measured 15-40 ns
;; on (.peek v).
(define-syntax dot-coll-kind-fast
  (syntax-rules ()
    ((_ obj) (cond ((pvec? obj) 'vec) ((pmap? obj) 'map) ((pset? obj) 'set) (else (dot-coll-kind obj))))))
(define-syntax dot-coll-has!
  (syntax-rules ()
    ((_ obj name args kinds)
     (let ((k (dot-coll-kind-fast obj)))
       (when (and k (not (memq k kinds))) (no-method-throw name obj (length args)))))))
;; the same check for a method only builtins answer here: #f for anything else, which
;; gets the dispatcher's own miss, as on the JVM
(define-syntax dot-coll-builtin!
  (syntax-rules ()
    ((_ obj name args kinds)
     (let ((k (dot-coll-kind-fast obj)))
       (cond ((not k) #f)
             ((memq k kinds) #t)
             (else (no-method-throw name obj (length args))))))))
(define (dot-coll-core name . args) (apply jolt-invoke (var-deref "clojure.core" name) args))

;; Is the call one of the method S at one of the argument counts C? At another count it
;; is another method, which the collection has not. The count is asked first: it rules out
;; most of a table without a string comparison.
(define-syntax dot-is?
  (syntax-rules () ((_ name n s c ...) (and (or (fx=? n c) ...) (string=? name s)))))

;; Mirror coll-interop: return a one-element list boxing the result (so a jolt-nil
;; result is still distinguishable from "not a collection method"), or #f.
(define (dot-coll-method obj name args) (dot-coll-method/n obj name args (length args)))
(define (dot-coll-method/n obj name args n)
  (cond
    ((dot-is? name n "count" 0) (list (jolt-count obj)))
    ;; Seqable.seq takes no argument; (.seq sorted ascending?) is clojure.lang.Sorted's,
    ;; answered past this table (dot-forms.ss sorted-iface-dispatch)
    ((dot-is? name n "seq" 0) (list (jolt-seq obj)))
    ;; (.iterator coll): a java.util.Iterator over the seq — for a map this is the
    ;; entry iterator. Without this a map's .iterator falls into the map-as-object
    ;; branch and is mis-read as a missing :iterator key (nil); libraries such as
    ;; malli's -vmap iterate maps this way. Placed early because hot loops (e.g.
    ;; hiccup.compiler/iterate!) call .iterator on every collection node.
    ((dot-is? name n "iterator" 0) (list (rd-collection-iterator obj)))
    ((dot-is? name n "nth" 1 2)   (dot-coll-has! obj name args '(vec)) (list (apply jolt-nth obj args)))
    ;; List.get(int) indexes — a vector's too (APersistentVector.get is nth: an
    ;; index past the end throws, a double index is cast); a set's or map's get
    ;; looks up
    ((dot-is? name n "get" 1)
     (let ((k (dot-coll-kind-fast obj)))
       (cond ((eq? k 'queue) (no-method-throw name obj (length args)))
             ((memq k dck-list) (list (jolt-nth obj (car args))))
             (else (list (apply jolt-get obj args))))))
    ((dot-is? name n "valAt" 1 2) (dot-coll-has! obj name args dck-assoc) (list (apply jolt-get obj args)))
    ((dot-is? name n "containsKey" 1) (dot-coll-has! obj name args dck-assoc) (list (jolt-contains? obj (car args))))
    ;; java.util.Collection.contains(o): VALUE membership (a set is O(1) via
    ;; contains?; a list/vector/seq is a linear scan — contains? on a vector tests
    ;; an index, so it is wrong here). Both are Util.equiv, identity first, so a
    ;; NaN is found by itself (rd-set-has?, dot-coll-index-of).
    ((dot-is? name n "contains" 1)
     (dot-coll-has! obj name args dck-coll)
     (list (cond ((pset? obj) (rd-set-has? obj (car args)))
                 ((htable-sorted-set? obj) (jolt-contains? obj (car args)))
                 (else (if (dot-coll-index-of obj (car args) #f) #t #f)))))
    ((dot-is? name n "size" 0)    (list (jolt-count obj)))
    ((dot-is? name n "isEmpty" 0) (list (jolt-empty? obj)))
    ;; Iterable.forEach(Consumer): every element in seq order. A map is both an
    ;; Iterable and a java.util.Map, so it has a second one-argument forEach,
    ;; Map.forEach(BiConsumer). Which one a call reaches is the JVM compiler's
    ;; choice by the receiver's static class: a map literal fits both and is a
    ;; compile error, a ^java.util.Map receiver resolves to Map.forEach (the
    ;; analyzer sends it to jolt-map-for-each below). An untyped call, the one
    ;; that arrives here, is the Reflector's: it takes the first overload the
    ;; argument fits, Iterable's, for a fn as for a Consumer, and Map's only for
    ;; something that is a BiConsumer and nothing else.
    ((dot-is? name n "forEach" 1)
     (let ((f (car args)))
       (cond
         ((jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
         ((rd-consumer-arg? f) (rd-for-each-elements obj f))
         ((and (jolt-map? obj) (rd-instance-of? "java.util.function.BiConsumer" f))
          (rd-for-each-entries obj f))
         ;; a map has two overloads and this fits neither; anything else has
         ;; one, which the Reflector casts to
         ((jolt-map? obj) (no-method-throw name obj 1))
         (else (jolt-reflect-cast-fail f "java.util.function.Consumer")))))

    ;; java.util.{Map,Set,List}.hashCode — the Java collection hashCode, so a
    ;; jolt builtin matches a library's own type computing the same (flatland).
    ((dot-is? name n "hashCode" 0) (list (jolt-java-hashcode obj)))
    ;; IPersistentCollection / Associative / IPersistentVector / IPersistentMap /
    ;; IPersistentSet mutators — a deftype built on the clojure.lang interfaces
    ;; (e.g. flatland.ordered) calls these directly on its native backing
    ;; map/vector/set. Each maps to the persistent op of the same meaning.
    ((dot-is? name n "cons" 1)    (list (jolt-conj obj (car args))))
    ((or (dot-is? name n "assoc" 2) (dot-is? name n "assocN" 2))
     (dot-coll-has! obj name args (if (string=? name "assoc") dck-assoc '(vec)))
     (list (jolt-assoc obj (car args) (cadr args))))
    ((dot-is? name n "assocEx" 2)
     (dot-coll-has! obj name args '(map smap))
     (if (jolt-truthy? (jolt-contains? obj (car args)))
         (throw-jvm 'RuntimeException "Key already present")
         (list (jolt-assoc obj (car args) (cadr args)))))
    ((dot-is? name n "without" 1) (dot-coll-has! obj name args '(map smap)) (list (jolt-dissoc obj (car args))))
    ((dot-is? name n "disjoin" 1) (dot-coll-has! obj name args '(set sset)) (list (jolt-disj obj (car args))))
    ((dot-is? name n "pop" 0)     (dot-coll-has! obj name args dck-stack) (list (jolt-pop obj)))
    ((dot-is? name n "peek" 0)    (dot-coll-has! obj name args dck-stack) (list (jolt-peek obj)))
    ((dot-is? name n "equiv" 1)   (list (if (jolt= obj (car args)) #t #f)))
    ;; IEditableCollection.asTransient — hand back a transient over this coll.
    ((dot-is? name n "asTransient" 0) (dot-coll-has! obj name args '(vec map set)) (list (jolt-transient-new obj)))
    ;; IObj — meta / withMeta thread metadata through the backing coll.
    ((dot-is? name n "meta" 0)    (list (jolt-meta obj)))
    ((dot-is? name n "withMeta" 1) (list (jolt-with-meta obj (car args))))
    ;; MapEntry.key/val/getKey/getValue on a 2-elem entry (a flagged pvec).
    ((and (fx=? n 0) (jolt-map-entry? obj) (or (string=? name "key") (string=? name "getKey")))
     (list (jolt-nth obj 0)))
    ((and (fx=? n 0) (jolt-map-entry? obj) (or (string=? name "val") (string=? name "getValue")))
     (list (jolt-nth obj 1)))
    ;; java.util.Map's views; a record has its own (record-class-methods)
    ((and (jolt-map? obj) (or (dot-is? name n "keySet" 0) (dot-is? name n "values" 0) (dot-is? name n "entrySet" 0)))
     (list (persistent-map-view obj name)))
    ;; (.spliterator coll): the host builds it (jutil-coll-views.ss on Chez)
    ((and (dot-is? name n "spliterator" 0) persistent-spliterator-hook) (list (persistent-spliterator-hook obj)))
    ;; (.reduce coll f) is clojure.lang.IReduce's, (.reduce coll f init)
    ;; IReduceInit's, and which builtins have them is their class's answer
    ;; (class-hierarchy.ss): a PersistentVector and its ChunkedSeq, a list, an
    ;; array's or an array map's seq, the ranges, iterate, cycle and repeat. A
    ;; StringSeq has only the init arity; a set, a map, a sorted coll's seq, a
    ;; map's keys or vals, a ChunkedCons, a subvec or () has neither.
    ((dot-is? name n "reduce" 1 2)
     (unless (rd-instance-of? (if (pair? (cdr args)) "clojure.lang.IReduceInit" "clojure.lang.IReduce") obj)
       (no-method-throw name obj n))
     (list (if (pair? (cdr args))
               (jolt-reduce (car args) (cadr args) obj)
               (jolt-reduce (car args) obj))))
    ;; methods jolt had no interop for, after every older clause so this
    ;; string=? chain costs the earlier methods what it always did
    ((dot-is? name n "entryAt" 1) (dot-coll-has! obj name args dck-assoc) (list (dot-coll-core "find" obj (car args))))
    ((and (dot-is? name n "setValue" 1) (jolt-map-entry? obj)) (throw-jvm (quote UnsupportedOperationException) jolt-nil))
    ((or (dot-is? name n "indexOf" 1) (dot-is? name n "lastIndexOf" 1))
     (and (dot-coll-builtin! obj name args dck-list)
          (list (or (dot-coll-index-of obj (car args) (string=? name "lastIndexOf")) -1))))
    ;; List.subList: a vector's is RT.subvec, a seq's a window onto a copy
    ((dot-is? name n "subList" 2)
     (and (dot-coll-builtin! obj name args dck-list)
          (list (if (and rd-sub-list-hook (not (pvec? obj)))
                    (rd-sub-list-hook obj (jolt-lazyseq? obj) (car args) (cadr args))
                    (dot-coll-core "subvec" (if (pvec? obj) obj (dot-coll-core "vec" obj)) (car args) (cadr args))))))
    ((dot-is? name n "toArray" 0 1)
     (and (dot-coll-builtin! obj name args dck-coll)
          (list (if (or (null? args) (not rd-to-array-into-hook))
                    (dot-coll-core "to-array" obj)
                    (rd-to-array-into-hook obj (car args))))))
    ;; an immutable map refuses the Map mutators, and its Map defaults refuse when
    ;; they would mutate
    ((and (jolt-map? obj) (rd-mutator-in? rd-map-mutators name n))
     (throw-jvm 'UnsupportedOperationException jolt-nil))
    ((and rd-map-default-hook (jolt-map? obj) (rd-mutator-in? rd-map-default-names name n))
     (list (apply (rd-map-default-hook name n) obj args)))
    ((dot-is? name n "empty" 0)   (and (dot-coll-builtin! obj name args dck-all) (list (dot-coll-core "empty" obj))))
    ((dot-is? name n "hasheq" 0)  (list (jolt-hasheq obj)))
    ;; IKVReduce: maps and vectors, (.kvreduce coll f init)
    ((dot-is? name n "kvreduce" 2)
     (and (dot-coll-builtin! obj name args dck-assoc) (list (jolt-reduce-kv (car args) (cadr args) obj))))
    ((dot-is? name n "first" 0)   (and (dot-coll-builtin! obj name args dck-seq) (list (jolt-first obj))))
    ((dot-is? name n "next" 0)    (and (dot-coll-builtin! obj name args dck-seq) (list (jolt-next obj))))
    ((dot-is? name n "more" 0)    (and (dot-coll-builtin! obj name args dck-seq) (list (jolt-rest obj))))
    ((dot-is? name n "rseq" 0)    (and (dot-coll-builtin! obj name args '(vec sset smap)) (list (jolt-rseq obj))))
    ((dot-is? name n "containsAll" 1)
     (and (dot-coll-builtin! obj name args dck-coll) (list (dot-coll-contains-all? obj (car args)))))
    ((and (dot-is? name n "listIterator" 0 1) rd-list-iterator-hook)
     (and (dot-coll-builtin! obj name args dck-list)
          (list (rd-list-iterator-hook obj (dot-coll-kind-fast obj) args))))
    ((dot-is? name n "compareTo" 1)
     (and (dot-coll-builtin! obj name args '(vec)) (list (rd-vector-compare-to obj (car args)))))
    (else #f)))
;; index of the first (or, last?, the last) element Util.equiv to x in coll's
;; seq order, or #f: identity first, then =, as APersistentVector.indexOf and
;; ASeq.contains test, so a NaN is found by itself.
(define (dot-coll-index-of coll x last?)
  (let loop ((s (jolt-seq coll)) (i 0) (found #f))
    (cond ((jolt-nil? s) found)
          ((let ((e (seq-first s))) (or (eq? e x) (jolt=2 e x)))
           (if last? (loop (seq-step s) (fx+ i 1) i) i))
          (else (loop (seq-step s) (fx+ i 1) found)))))

;; Collection.containsAll. PersistentQueue's own answers whether it holds ANY of
;; them, so false for none (it returns true at the first it finds).
(define (dot-coll-contains-all? coll c)
  (jutil-need-coll c)
  (let ((queue? (eq? (dot-coll-kind-fast coll) 'queue)))
    (define (has? x)
      (cond ((pset? coll) (rd-set-has? coll x))
            ((htable-sorted-set? coll) (jolt-truthy? (jolt-contains? coll x)))
            (else (dot-coll-index-of coll x #f))))
    (let loop ((s (jolt-seq c)))
      (cond ((jolt-nil? s) (not queue?))
            ((has? (seq-first s)) (or queue? (loop (seq-step s))))
            (else (and queue? (loop (seq-step s))))))))

;; ---- method-dispatch arm registry ------------------------------------------
;; A .method call (record-method-dispatch) is resolved by an ordered list of arms
;; (ascending priority), each (obj method-name rest-args) -> result | 'pass.
;; This replaces a stack of (set! record-method-dispatch ...) rebindings across
;; six files whose precedence was implicit in load order — priority is now
;; explicit data. record-method-dispatch-base is the final fallback (the
;; string/keyword/symbol/Object-method surface). A host shim / library registers
;; an arm with register-method-arm! instead of set!-wrapping the dispatcher.
(define method-dispatch-arms '())   ; list of (priority . arm), ascending priority
(define (register-method-arm! priority arm)
  (set! method-dispatch-arms
    (let ins ((as method-dispatch-arms))
      (cond ((null? as) (list (cons priority arm)))
            ((< priority (caar as)) (cons (cons priority arm) as))
            (else (cons (car as) (ins (cdr as))))))))
;; Named priorities for register-method-arm!, in ascending dispatch order
;; (lowest is tried first — see record-method-dispatch). Each name mirrors its
;; arm's role; two disjoint-type arms may share a tier (nio-path sits just
;; above jfile at 42).
;; Library overrides sit above every built-in arm: the whole point of the tier is
;; that jolt's own method for the class does not get a say. Registered lazily by
;; java/class-extensions.ss, so a process that never calls jolt.host/extend-class!
;; has no such arm in the chain at all.
(define arm-priority-user-override 1)
(define arm-priority-getclass 5)      ; .getClass — universal Object method, first
;; .wait / .notify / .notifyAll — final methods on java.lang.Object, so no type may
;; define one and no type arm may shadow one. Same universal tier as .getClass, and
;; registered by java/concurrency.ss, which owns the object monitors and loads long
;; after this file (the Gambit host has no monitors and no such arm).
(define arm-priority-monitor 5)       ; Object.wait/.notify/.notifyAll — universal too
(define arm-priority-string 6)       ; string receivers — the base's string? case hoisted
;; Pattern and Matcher, hoisted the way strings were: a tokenizer calls
;; .region/.lookingAt/.group per token, and at 42 each call first walked the
;; stream, dotform, date and file arms, every one of which passes on a regex-t or
;; matcher-t (the dotform arm's field read too: it answers only records and maps,
;; so a dashed name on a Matcher reached the regex arm either way). ~220 ns of
;; dispatch per Matcher call, against ~9 for a StringBuilder method.
(define arm-priority-regex 7)        ; regex-t (Pattern) / matcher-t (Matcher) surface
(define arm-priority-dotform 30)      ; -field accessor + dot-form method dispatch
(define arm-priority-date 40)         ; java.util.Date (jinst) method surface
(define arm-priority-file 41)         ; java.io.File (jfile) methods
(define arm-priority-htable 43)       ; tagged htable method registry
(define arm-priority-host-type 44)    ; jhost/number/string per-type dispatch
;; java/concurrency.ss registers clojure.lang.Agent's own methods here rather
;; than in the base above: the agent natives are in that file, it loads long
;; after this one, and the Gambit host does not include it at all. Nothing else
;; claims those names, so the tier is only about where the code can live.
(define arm-priority-agent 45)      ; clojure.lang.Agent's own method surface
;; java/bigdec.ss registers java.math.BigDecimal's instance members here. A
;; jbigdec is a record of its own, not a jhost, so the host-type tier above does
;; not see it and the members need a tier; the file that owns the value model
;; owns them, and it loads long after this one.
(define arm-priority-bigdec 46)     ; java.math.BigDecimal's instance members
;; float.ss registers java.lang.Float's instance members here, for the same
;; reason: a jfloat is a record of its own, not a number the host-type tier sees.
(define arm-priority-float 47)      ; java.lang.Float's instance members
;; A nil receiver is a NullPointerException before any arm looks: the JVM
;; cannot invoke anything on null. (.toString nil) used to answer "" and
;; (.equals nil 1) false through the universal Object arm.
;;
;; A (.-name x) read of a declared deftype/defrecord slot answers before the walk,
;; from the type's per-name cache (records-coll.ss jrec-dash-field-index): the
;; walk reached the dot-form arm third, and a deftype equals reading the other
;; instance's field paid it per compare. Only the ahead-of-it arms matter, and
;; getClass / wait / notify / a string receiver never name a dashed field of a
;; jrec — the one arm that could, a library's override (jolt.host/
;; extend-class!), turns the shortcut off by existing at the head of the list.
(define (record-method-dispatch obj method-name rest-args)
  (when (jolt-nil? obj)
    (no-method-throw method-name obj (if (jolt-nil? rest-args) 0 (jolt-count rest-args))))
  (cond
    ((and (jrec? obj)
          (not (fx=? (caar method-dispatch-arms) arm-priority-user-override))
          (method-rest-args-empty? rest-args)
          (jrec-dash-field-index obj method-name))
     => (lambda (slot) (jrec-field-ref obj slot)))
    (else
     (let loop ((as method-dispatch-arms))
       (if (null? as)
           (record-method-dispatch-base obj method-name rest-args)
           (let ((r ((cdar as) obj method-name rest-args)))
             (if (eq? r 'pass) (loop (cdr as)) r)))))))

;; A (.-name x) call site with no arguments keeps a per-site cache of the last
;; record type it read and that type's slot for NAME: the box holds one
;; immutable (desc . slot) pair, replaced whole so a racing reader never sees a
;; desc paired with another type's slot. A hit is a type test, an eq? and the
;; slot read; record-method-dispatch's shortcut paid a weak-table lookup per
;; read (~39 ns), and a deftype equals reading the other instance's field paid
;; it per key a map probe compared. Anything else — not a record, a name that
;; is not a declared field, an extend-class! override at the head of the arms —
;; takes record-method-dispatch exactly as the site did before.
(define (jrec-field-site-make) (box #f))
;; (__deftype-field this :f) with a per-site cache: the slot jrec-field found,
;; keyed on the descriptor. A descriptor's field keys never change, so the slot
;; holds while the receiver has that descriptor. Any other receiver takes
;; jrec-field, which also answers :jolt/deftype and extension-map keys.
(define (jrec-own-field site obj k)
  (let ((c (unbox site)))
    (if (and c (jrec? obj) (eq? (jrec-desc obj) (car c)))
        (jrec-field-ref obj (cdr c))
        (let ((slot (and (jrec? obj) (not (eq? k jolt-deftype-kw)) (jrec-field-index obj k))))
          (if slot
              (begin (set-box! site (cons (jrec-desc obj) slot))
                     (jrec-field-ref obj slot))
              (jrec-field obj k))))))
;; A deftype method's field read and write, with the field's place in the type
;; known: a read is (__deftype-slot this :f I N) (or __deftype-mutable-slot, for a
;; mutable field) and a set! (__deftype-slot-set! this :f I N v), I the field's index
;; and N the type's field count, so the back end can open-code the read as the per-arity slot
;; accessor (jrecN-fI) -- the getfield the reference compiles a field reference
;; to -- behind one test: that the receiver's descriptor is the one the site
;; cached. These are the misses. A site caches a descriptor only after checking
;; that its layout really is (I, N): the receiver of a method is the method's own
;; type except across a redefinition, where an instance of the older type can
;; reach the newer type's methods by tag, and its field K may sit elsewhere. Any
;; such receiver reads and writes by name, exactly as before.
(define (jrec-own-slot-layout? obj k i n)
  (and (jrec? obj)
       (not (eq? k jolt-deftype-kw))
       (fx=? (jrdesc-nfields (jrec-desc obj)) n)
       (eqv? (jrec-field-index obj k) i)))
;; A deftype method's one receiver test (lambda.clj self-receiver, #1713): OBJ
;; is a record whose layout puts each field the method reads -- LAYOUT is
;; #(k i n ...) -- where the method reads it. A descriptor that passes is kept in
;; SITE, so the next call's test is one eq?. #f sends every read to jrec-field.
(define (jrec-self-site-fill! site obj layout)
  (let ((len (vector-length layout)))
    (let loop ((j 0))
      (cond
        ((fx=? j len) (set-box! site (jrec-desc obj)) #t)
        ((jrec-own-slot-layout? obj (vector-ref layout j) (vector-ref layout (fx+ j 1))
                                (vector-ref layout (fx+ j 2)))
         (loop (fx+ j 3)))
        (else #f)))))
(define (jrec-own-slot-miss site obj k i n)
  (if (jrec-own-slot-layout? obj k i n)
      (begin (set-box! site (jrec-desc obj)) (jrec-field-ref obj i))
      (jrec-field obj k)))
;; The write's site holds the bare descriptor only for a field no hint casts. A
;; ^double or ^long field stays one across set! (jolt-set-field!'s coercion),
;; which the open-coded store does not do, so its site holds (desc . kind)
;; instead -- never eq? to a descriptor -- and every write lands here and is
;; coerced and stored by slot.
(define (jrec-own-slot-set-miss! site obj k i n v)
  (let ((c (unbox site)))
    (cond
      ((and (pair? c) (jrec? obj) (eq? (jrec-desc obj) (car c)))
       (jrec-own-slot-store! obj i (cdr c) v))
      ((jrec-own-slot-layout? obj k i n)
       (let* ((flags (vector-ref (jrdesc-ifc-of obj) 15))
              (kind (and flags (fx< i (vector-length flags)) (vector-ref flags i))))
         (set-box! site (if kind (cons (jrec-desc obj) kind) (jrec-desc obj)))
         (jrec-own-slot-store! obj i kind v)))
      (else (jolt-set-field! obj k v)))))
(define (jrec-own-slot-store! obj i kind v)
  (let ((v2 (jrec-prim-coerce kind v)))
    (jrec-field-set! obj i v2)
    v2))
;; What clojure.core/__deftype-slot, __deftype-mutable-slot and
;; __deftype-slot-set! are as values, and
;; what a call that is not open-coded runs (the seed mint; a back end with no
;; site caches). The place is only a hint there: the field is found by name.
(define (jrec-slot-read obj k i n) (jrec-field obj k))
(define (jrec-slot-write! obj k i n v) (jolt-set-field! obj k v))
(def-var! "clojure.core" "__deftype-slot" jrec-slot-read)
(def-var! "clojure.core" "__deftype-mutable-slot" jrec-slot-read)
(def-var! "clojure.core" "__deftype-slot-set!" jrec-slot-write!)
;; The box holds (desc . place): the receiver's descriptor and where the field
;; sits in a record of it -- the record slot (4 + I, after the base's desc ext
;; hasheq meta) for a type whose fields are inline (every width on Chez, up to
;; jrec-inline-max on Gambit), or -1 - I into a Gambit jrec*'s value vector. A
;; descriptor fixes its type's field count, so the place holds while the
;; receiver has that descriptor. Chez's emitted code reads the hit itself, as an
;; unchecked load (rt.ss jrec-field-site-ref/i); this file is shared with the
;; Gambit runtime, so the read here goes through the field's index.
(define (jrec-field-place obj i)
  (if (fx<=? (jrdesc-nfields (jrec-desc obj)) jrec-inline-max) (fx+ 4 i) (fx- -1 i)))
(define (jrec-place-ref o p)
  (jrec-field-ref o (if (fx<? p 0) (fx- -1 p) (fx- p 4))))
(define (jrec-field-site-ref site obj method-name)
  (let ((c (unbox site)))
    (if (and c (jrec? obj) (eq? (jrec-desc obj) (car c))
             (not (fx=? (caar method-dispatch-arms) arm-priority-user-override)))
        (jrec-place-ref obj (cdr c))
        (let ((slot (and (jrec? obj)
                         (not (fx=? (caar method-dispatch-arms) arm-priority-user-override))
                         (jrec-dash-field-index obj method-name))))
          (if slot
              (begin (set-box! site (cons (jrec-desc obj) (jrec-field-place obj slot)))
                     (jrec-field-ref obj slot))
              (record-method-dispatch obj method-name (jolt-vector)))))))

;; Strings are the most common interop receiver in library code (honeysql's
;; format path alone is .charAt/.length/.indexOf/.toString per entity), and the
;; base's string? case sat BELOW every arm — each call walked getclass, dotform
;; (whose let* seq->list-converts the rest args even to pass), date/file/regex/
;; nio/htable/host-type before reaching it. Claim string receivers right after
;; getClass so they pay one type test instead. Same handler as the base case —
;; jolt-string-method — so an unknown method throws the identical error, and a
;; non-string still 'passes on unchanged.
;; The rest args arrive as a jolt-vector the call site built, never wider than
;; a method's arity, so it is all tail: read the tail vector straight into a
;; list instead of seq->list, which allocated a seq cell per argument plus the
;; vec->seq dispatch (about half of a 116 ns unhinted .charAt).
(define (method-rest-args->list rest-args)
  (cond ((jolt-nil? rest-args) '())
        ((and (pvec? rest-args)
              (fx=? (pvec-cnt rest-args) (vector-length (pvec-tail rest-args))))
         (vector->list (pvec-tail rest-args)))
        (else (seq->list rest-args))))
;; Were there no rest args at all? Answered off the vector's count, so an arm
;; that only needs to know whether a call carried arguments (a field read takes
;; none) can ask before it pays for the list.
(define (method-rest-args-empty? rest-args)
  (cond ((jolt-nil? rest-args) #t)
        ((pvec? rest-args) (fx=? 0 (pvec-cnt rest-args)))
        (else (jolt-nil? (jolt-seq rest-args)))))
(register-method-arm! arm-priority-string
  (lambda (obj method-name rest-args)
    (if (string? obj)
        (jolt-string-method method-name obj (method-rest-args->list rest-args))
        'pass)))


;; (.getClass x): a universal Object method reached by EVERY value before any
;; per-type arm — the class token for the value (jolt has no Class objects; the
;; token is the canonical name string, on which .getName/.getSimpleName work).
;; One arm, so a type arm that only whitelists its own methods can't steal it.
(register-method-arm! arm-priority-getclass
  (lambda (obj method-name rest-args)
    (if (and (string=? method-name "getClass") (method-rest-args-empty? rest-args)) (jolt-class obj) 'pass)))

;; A deftype's or reify's own method, called with self. hashCode / hasheq go
;; through call-declared-hash (hasheq.ss): the JVM narrows their result to int.
(define (declared-hash-method? name)
  (or (string=? name "hashCode") (string=? name "hasheq")))
(define (invoke-declared-method f obj name rest)
  (if (and (null? rest) (declared-hash-method? name))
      (call-declared-hash f obj)
      (apply jolt-invoke f obj rest)))

;; str gives a declared toString priority over collection rendering. For a
;; record receiver this is the zero-argument method dot dispatch would pick
;; (one argument including self). Only a user override can precede it.
(set-str-tostring-hook!
  (lambda (v)
    (cond
      ((and (jrec? v) (methods-tostring (jrec-methods v)))
       => (lambda (f)
            (if (fx=? (caar method-dispatch-arms) arm-priority-user-override)
                (record-method-dispatch v "toString" jolt-nil)
                (f v))))
      (else #f))))

;; A reify's methods are a LAYOUT and a vector of fns: (slots . fns), where SLOTS
;; maps a method name to its index in FNS. The layout is the reify SITE's — every
;; instance of (reify P (m [_] …) Q (n [_] …)) names the same methods — so one
;; table is shared by all of them and only the closures are per instance. Building
;; a string-keyed hashtable per instance, from a {kw fn} map built per instance,
;; made (reify …) ~310 ns against the JVM's ~25; core.logic builds one per
;; constraint per propagation step. reify-method-ref is the one way in.
;; A compiled site pairs its string table with a weak memo for the name
;; objects seen at calls. Hashing the method spelling on every call dominated
;; dispatch during decoder construction. Cache the slot (including misses),
;; then read the closure from this instance.
;; The memo is keyed eq? on the name object, which is the same literal at a
;; compiled call. A caller that builds the name per call (a reflective invoke)
;; would add one entry per call, so past a few dozen names the memo stops
;; growing and those lookups hash the spelling instead.
;; A site's slots are #(string table, memo, core memo). A proxy has the string table
;; there, which tells it from a reify, and the slots in its env.
(define reify-method-slot-memo-cap 32)
(define (reify-method-slot-miss slots name)
  (let ((i (hashtable-ref (vector-ref slots 0) name #f)) (memo (vector-ref slots 1)))
    (jolt-with-mutex reify-shape-mu
      (when (fx<? (hashtable-size memo) reify-method-slot-memo-cap)
        (hashtable-set! memo name i)))
    i))
(define (reify-method-ref obj name)
  (and (jreify? obj)
       (let* ((m (jreify-methods obj))
              (site? (vector? (car m)))
              (slots (if site? (car m) (jreify-env obj)))
              (i (hashtable-ref (vector-ref slots 1) name 'uncached))
              (i (if (eq? i 'uncached) (reify-method-slot-miss slots name) i)))
         (cond (i (vector-ref (cdr m) i))
               ;; only a proxy extends a class
               (site? #f)
               (else (reify-inherited-hook obj name))))))
(define (reify-method-names obj)
  (let ((slots (car (jreify-methods obj))))
    (vector->list (hashtable-keys (if (vector? slots) (vector-ref slots 0) slots)))))
;; What a core fn finds on a reify or proxy under NAME, or #f: the method above when X
;; implements an interface core fns call the name through (records-coll.ss
;; core-method-ifaces). A protocol of the program's with a method called count makes X
;; no Counted. Kept per site in the core memo, (class graph epoch . table), which is
;; replaced whole when the graph has changed; a proxy's answers are kept for its supers.
(define (reify-core-method x name)
  (let* ((m (jreify-methods x))
         (slots (if (vector? (car m)) (car m) (jreify-env x)))
         (memo (vector-ref slots 2))
         (i (if (eqv? (car memo) jch-graph-epoch) (hashtable-ref (cdr memo) name 'uncached) 'uncached))
         (i (if (eq? i 'uncached) (reify-core-slot-miss x slots name) i)))
    (cond ((fixnum? i) (vector-ref (cdr m) i))
          ((eq? i 'inherited) (reify-inherited-hook x name))
          (else i))))
;; The slot of the method, #f, or what raises for one the reify leaves out of an
;; interface it implements; 'inherited for one a proxy leaves out.
(define (reify-core-slot-miss x slots name)
  (let* ((epoch (jch-epoch))
         (i (hashtable-ref (vector-ref slots 0) name #f))
         (i (cond ((or i (not (vector? (car (jreify-methods x)))))
                   (and (reify-implements-core? x name) (or i 'inherited)))
                  (else (abstract-core-method name #f (lambda (i) (reify-isa? x i)))))))
    (jolt-with-mutex reify-shape-mu
      (when (not (eqv? (car (vector-ref slots 2)) epoch))
        (let ((fresh (cons epoch (make-weak-eq-hashtable))))
          (memory-order-release)
          (vector-set! slots 2 fresh)))
      (let ((memo (cdr (vector-ref slots 2))))
        (when (fx<? (hashtable-size memo) reify-method-slot-memo-cap)
          (hashtable-set! memo name i))))
    i))
;; An interface jolt has no model of could be any: X keeps the method.
(define (reify-implements-core? x name)
  (let ((ifaces (hashtable-ref core-method-ifaces name #f)))
    (or (not ifaces)
        (exists (lambda (i) (reify-isa? x i)) ifaces)
        (exists (lambda (p) (and (not (proto-key-qualified? p)) (not (jch-known? p)))) (jreify-protos x)))))
;; What a proxy inherits under NAME from an abstract class of clojure.lang, or #f
;; (java/apersistent-coll.ss; a host that models none answers #f).
(define reify-inherited-hook (lambda (obj name) #f))
(define (set-reify-inherited-hook! f) (set! reify-inherited-hook f))
;; Is reify or proxy X an instance of IFACE: by what it declares, or by what those
;; extend.
(define (reify-isa? x iface)
  (let ((d (reify-declares-class? (jreify-protos x) iface)))
    (cond ((eq? d #t) #t)
          ((and d (not (jreify-proxy? x))) #t)
          (else (reify-class-isa? x iface)))))
(define (reify-delegate obj) (and (jreify? obj) (jreify-delegate obj)))
;; Is X a proxy? One over a class jolt constructs has the base as its delegate;
;; one over interfaces alone is known by its class (java/proxy.ss). A reify
;; form's methods are a site's layout, so the common case is one test.
(define (jreify-proxy? x)
  (and (jreify? x)
       (or (and (jreify-delegate x) #t)
           (and (not (vector? (car (jreify-methods x))))
                (reify-class-isa? x "clojure.lang.IProxy")))))
;; A reify's declared hasheq / hashCode is its hash, as a deftype's is, ahead of
;; the identity hash the hasheq fallback gives a record. Registered here, where
;; jreify? is defined: hasheq.ss loads first and may not name a record op.
(define (reify-declared-hash x)
  (or (reify-core-method x "hasheq") (reify-method-ref x "hashCode")))
(register-hash-arm! (lambda (x) (and (jreify? x) (reify-declared-hash x) #t))
                    (lambda (x) (call-declared-hash (reify-declared-hash x) x)))
;; = on a reify or proxy follows Util.equiv(Object, Object): nil on the left is
;; = only to nil; then if EITHER operand is an IPersistentCollection, pcequiv
;; asks the left one's equiv when it is one, else the right one's; only when
;; neither is does the LEFT operand's equals decide, else identity. So
;; (= r [1]) is the vector's answer, false, whatever r's equals says, while
;; (= r (java.util.ArrayList.)) is r's equals. A jolt vector or seq compares
;; element by element with a reify that is Sequential or a List, as APersistentVector.equiv
;; and ASeq.equiv do; any other jolt collection compares false against a reify. A
;; record or deftype answers through its own arm's rules (records-coll.ss
;; jrec-equiv=?). (= 1 r) is Long.equals, false.
(define (eq-ipc? x)
  (jolt-truthy? (jolt-invoke1 (var-deref "clojure.core" "coll?") x)))
(define (coll-equiv-reify=? c r)
  (if (jrec? c)
      (jrec-equiv=? c r)
      (if (reify-in-order? r)
          (and (or (jolt-sequential? c) (jolt-lazyseq? c)) (seq=? c r))
          (reify-has-elements? c r))))
;; A Sequential or a java.util.List.
(define (reify-in-order? x) (or (self-sequential? x) (reify-isa? x "java.util.List")))
;; APersistentSet.equiv and APersistentMap.equiv ask a java.util.Set or Map for its
;; size and each of their own elements; a map takes an IPersistentMap only when it
;; is a MapEquivalence.
(define (reify-has-elements? c r)
  (let ((isa? (lambda (iface) (reify-isa? r iface)))
        ;; R's own method, else what the class it extends has, else the answer of
        ;; the collection a proxy extends
        (ask (lambda (m of-base . args)
               (let ((f (or (reify-method-ref r m)
                            (and abstract-class-method-hook (abstract-class-method-hook r m)))))
                 (cond (f (apply jolt-invoke f r args))
                       ((reify-delegate r) => (lambda (d) (apply of-base d args)))
                       (else (throw-jvm 'AbstractMethodError m)))))))
    (and (cond ((jolt-set? c) (isa? "java.util.Set"))
               ((jolt-map? c) (and (isa? "java.util.Map")
                                   (or (not (isa? "clojure.lang.IPersistentMap")) (isa? "clojure.lang.MapEquivalence"))))
               (else #f))
         (eqv? (jnum->exact (ask "size" jolt-count)) (jolt-count c))
         (for-all (if (jolt-set? c)
                      (lambda (x) (jolt-truthy? (ask "contains" jolt-contains? x)))
                      (lambda (e) (and (jolt-truthy? (ask "containsKey" jolt-contains? (jolt-nth e 0)))
                                       (jolt=2 (jolt-nth e 1) (ask "get" jolt-get (jolt-nth e 0))))))
                  (seq->list (jolt-seq c))))))
;; The equiv of a reify or proxy that is an IPersistentCollection.
(define (own-equiv x) (and (jreify? x) (reify-core-method x "equiv")))
(define (reify-equiv=? a b)
  (cond ((eq? a b) #t)
        ((jolt-nil? a) #f)
        ((own-equiv a) => (lambda (ea) (jolt-truthy? (jolt-invoke ea a b))))
        ((and (not (jreify? a)) (eq-ipc? a)) (coll-equiv-reify=? a b))
        ((own-equiv b) => (lambda (eb) (jolt-truthy? (jolt-invoke eb b a))))
        ((and (not (jreify? b)) (eq-ipc? b)) (coll-equiv-reify=? b a))
        ((reify-method-ref a "equals") => (lambda (m) (jolt-truthy? (jolt-invoke m a b))))
        ((jrec? a) (jrec-equiv=? a b))
        ;; a proxy of an abstract class has that one's
        ((and (jreify? a) abstract-class-method-hook (abstract-class-method-hook a "equals"))
         => (lambda (m) (jolt-truthy? (jolt-invoke m a b))))
        (else #f)))
;; Claimed only when a side declares something that can answer: a reify that
;; overrides neither, and is no Sequential, java.util.Set or Map, is = only to itself, and leaving it unclaimed keeps it on
;; the identity hash (jolt-identity-hashed?) instead of the record catch-all.
(define (reify-declares-eq? x)
  (and (jreify? x) (or (reify-method-ref x "equals") (own-equiv x) (reify-in-order? x)
                        (reify-isa? x "java.util.Set") (reify-isa? x "java.util.Map"))
       #t))
(register-eq-arm! (lambda (a b) (or (reify-declares-eq? a) (reify-declares-eq? b))) reify-equiv=?)
;; Is it a reify's own rule that answers A and B, whatever arm claims the other one's
;; type? One that declares its equality, on the left; on the right against a jrec, whose
;; rules reify-equiv=? knows, or when it has an equiv and the left side is no collection.
(define (reify-decides-eq? a b)
  (or (reify-declares-eq? a)
      (and (reify-declares-eq? b)
           (or (jrec? a) (and (own-equiv b) (not (eq-ipc? a)))))))

;; compare of a vector and a deftype or reify that declares IPersistentVector
;; (records-coll.ss pvec-compare-to).
(define (user-vector? x)
  (or (and (jrec? x) (jrec-type-isa? x "clojure.lang.IPersistentVector"))
      (and (jreify? x) (reify-isa? x "clojure.lang.IPersistentVector"))))
(register-compare-arm! (lambda (a b) (and (pvec? a) (user-vector? b))) pvec-compare-to)

;; (get reify k) / (:k reify) routes to a reify's ILookup valAt — clojure.spec.alpha
;; reifies fspec/regex specs as clojure.lang.ILookup and reads (:args spec) off them.
(register-get-arm! jreify?
  (lambda (coll k d)
    (cond ((reify-core-method coll "valAt")
           ;; RT.get calls valAt(k) for (get x k): a nil default takes the
           ;; 2-arity when there is one (records.ss jrec-call-valat, same rule)
           => (lambda (m) (if (and (jolt-nil? d) (proc-accepts? m 2)) (jolt-invoke m coll k) (jolt-invoke m coll k d))))
          ((reify-lookup coll) => (lambda (f) (f coll k d)))
          ((declares-iface? coll "clojure.lang.ILookup") (abstract-method-throw coll "valAt"))
          (else d))))
;; ...or to its get, as a java.util.Map or a set (records-coll.ss lookup-from), which a
;; proxy may have from an abstract class it extends.
(define (reify-lookup x)
  (define (own name argc)
    (or (reify-method-ref x name)
        (and abstract-class-method-hook (abstract-class-method-hook x name))))
  (and (or (not (jreify-proxy? x)) (own "get" 2))
       (lookup-from (lambda (iface) (reify-isa? x iface)) own)))
;; (get x k nil) is valAt(k, nil), where (get x k) is valAt(k). A get arm is
;; handed nil for both, so jolt-get asks here for the explicit one.
;; (:k x nil), from its site (collections.ss jolt-kw-get-site)
(define (jolt-kw-get-nil-default m k site)
  (if (or (jreify? m) (and (jrec? m) (not (jrec-record? m))))
      (jolt-get-nil-default m k)
      (jolt-kw-get-site* m k site jolt-nil)))
(define (jolt-get-nil-default coll k)
  (let ((m (cond ((jrec? coll)
                  (let* ((ifc (jrdesc-ifc-of coll)) (va (vector-ref ifc 6)))
                    ;; a defrecord's fields come before a valAt it declares
                    (and (pair? va) (not (vector-ref ifc 3)) (car va))))
                 ((jreify? coll) (let ((m (reify-core-method coll "valAt"))) (and m (proc-accepts? m 3) m)))
                 (else #f))))
    (if m (jolt-invoke m coll k jolt-nil) (jolt-get-dispatch coll k jolt-nil))))
(define (reify-proto-names proto-names)
  (intern-reify-protos
   (map (lambda (p) (if (symbol-t? p) (symbol-t-name p) p))
        (if (and (pair? proto-names) (null? (cdr proto-names)) (jolt-coll-pred? (car proto-names)))
            (seq->list (car proto-names))
            proto-names))))
;; The general entry: a proxy, and any caller holding a {name fn} map.
(define (make-reified-delegating methods-map delegate proto-names)
  (make-reified-delegating/protos methods-map delegate (reify-proto-names proto-names)))
;; …with PROTOS already interned (a proxy site interns its supers once)
(define (make-reified-delegating/protos methods-map delegate protos)
  (let* ((ks (seq->list (jolt-keys methods-map)))
         (slots (proxy-slots protos ks))
         (named (vector-ref slots 0)))
    ;; a delegate can affect str, whose arms are kept by the string table (host-static.ss
    ;; set-print-arms-for!): one that has a delegate has a table of its own
    (make-jreify (cons (if delegate (hashtable-copy named) named)
                       (list->vector (map (lambda (k) (jolt-get methods-map k jolt-nil)) ks)))
                 protos delegate #f jolt-nil #f slots)))
;; The slots of a proxy of PROTOS whose methods are named by KS, one for all that have the
;; same: interned supers -> ((keys . slots) ...), the first few kept.
(define proxy-slots-memo (make-weak-eq-hashtable))
(define proxy-slots-memo-cap 8)
(define (proxy-slots protos ks)
  (define (same? as bs)
    (cond ((null? as) (null? bs))
          ((null? bs) #f)
          (else (and (or (eq? (car as) (car bs)) (equal? (car as) (car bs))) (same? (cdr as) (cdr bs))))))
  (let loop ((es (hashtable-ref proxy-slots-memo protos '())))
    (cond ((null? es)
           (let ((slots (make-reify-slots (map (lambda (k) (if (keyword? k) (keyword-t-name k) k)) ks))))
             (jolt-with-mutex reify-shape-mu
               (let ((es (hashtable-ref proxy-slots-memo protos '())))
                 (when (fx<? (length es) proxy-slots-memo-cap)
                   (hashtable-set! proxy-slots-memo protos (cons (cons ks slots) es)))))
             slots))
          ((same? (caar es) ks) (cdar es))
          (else (loop (cdr es))))))
;; #(string table name -> index, memo, core memo) for methods named NAMES, in order
(define (make-reify-slots names)
  (let ((named (make-hashtable string-hash string=?)))
    (let loop ((ns names) (i 0))
      (unless (null? ns)
        (hashtable-set! named (car ns) i)
        (loop (cdr ns) (fx+ i 1))))
    (vector named (make-weak-eq-hashtable) (cons #f #f))))
;; The reify macro's entry: SHAPE is the site's literal [[method-name …]
;; [protocol …]], a constant the site's pool binds once, so it is the same object
;; for every instance the site builds and its layout is computed once, keyed eq?
;; on it. FNS follow in the order the names list them.
(define reify-shape-memo (make-weak-eq-hashtable))
(define reify-shape-mu (make-mutex))
(define (reify-shape-layout shape)
  (or (hashtable-ref reify-shape-memo shape #f)
      (let* ((names (seq->list (jolt-nth shape 0)))
             (slots (make-reify-slots names))
             (protos (reify-proto-names (seq->list (jolt-nth shape 1))))
             ;; #(slots protos class-name impls-noted? method-names)
             (layout (vector slots protos (and (fx>? (jolt-count shape) 2) (jolt-nth shape 2)) #f names)))
        ;; a site compiled with its class name (the macro's third element) hands
        ;; it to every instance; code compiled before that reports the shared
        ;; placeholder
        (when (vector-ref layout 2) (reify-class-graph-hook (vector-ref layout 2) protos))
        (jolt-with-mutex reify-shape-mu
          (hashtable-set! reify-shape-memo shape layout)
          (hashtable-set! reify-site-protos slots protos))
        layout)))
;; A reify site's shape, laid out as the code holding the site LOADS (the reify
;; macro wraps it in load-time-value): that is when the JVM compiles the reify's
;; class against the protocol interfaces of the moment, so a protocol redefined
;; after it is one the site does not implement, whenever its first instance is
;; built (forget-reify-protocol! finds the layout).
;; It answers the LAYOUT, which the site then hands make-reified-at in place of
;; the shape, so building an instance skips the shape memo's lookup.
(def-var! "jolt.host" "reify-site-shape" (lambda (shape) (reify-shape-layout shape)))
;; Every reify site's slots -> its protocols, held as long as an instance
;; the site built is (each holds the slots), whether or not the site's shape
;; literal still is: what a protocol redefinition walks
;; (forget-reify-protocol!).
(define reify-site-protos (make-weak-eq-hashtable))
;; Closed reify sites (shared closed methods + per-instance env): slots -> clayout,
;; so forget-reify-protocol! clears their vtables when a protocol is redefined.
(define reify-site-layouts (make-ephemeron-eq-hashtable))
;; A protocol REDEFINED after a reify site was laid out: the site's class was
;; compiled against the old protocol interface, so its instances -- those built
;; before and those it builds after -- no longer implement the protocol
;; (protocols.ss forget-protocol-declarations!). Recorded per site, by the
;; site's slots, which every instance it builds shares (the car of its
;; methods); a reify form evaluated again is a new site and implements the new
;; protocol. Copy-on-write like the retired descriptors (records.ss): written
;; only by a redefinition, #f until the first.
(define reify-retired-box (box #f))
;; Entries are (proto . gen): the generation the site implemented.
(define (reify-retired-entries obj)
  (let ((t (unbox reify-retired-box)))
    (if (and t (jreify? obj)) (hashtable-ref t (car (jreify-methods obj)) '()) '())))
(define (reify-retired-protos obj) (map car (reify-retired-entries obj)))
(define (reify-proto-retired-at? obj proto gen)
  (and (member (cons proto gen) (reify-retired-entries obj)) #t))
(define (reify-proto-retired? obj proto)
  (and (unbox reify-retired-box) (member proto (reify-retired-protos obj)) #t))
(define (forget-reify-protocol! proto gen)
  (jolt-with-mutex reify-shape-mu
    (let-values (((sites protos) (hashtable-entries reify-site-protos)))
      (let ((t #f))
        (do ((i 0 (fx+ i 1))) ((fx=? i (vector-length sites)))
          (let ((slots (vector-ref sites i)) (ps (vector-ref protos i)))
            (when (member proto ps)
              (unless t
                (set! t (if (unbox reify-retired-box)
                            (hashtable-copy (unbox reify-retired-box) #t)
                            (make-weak-eq-hashtable))))
              (let ((cur (hashtable-ref t slots '())))
                (unless (assoc proto cur) (hashtable-set! t slots (cons (cons proto gen) cur))))
              (let ((cl (hashtable-ref reify-site-layouts slots #f)))
                (when cl
                  (when jolt-mt? (memory-order-release))
                  (vector-set! cl 6 #f))))))
        (when t (set-box! reify-retired-box t))))))

;; A reify form's or a proxy's generated class name, or #f. A proxy's is worked
;; out on first ask by the host (proxy-class-name-hook, java/proxy.ss on Chez).
(define proxy-class-name-hook (lambda (x) #f))
(define (reify-class-name x)
  (and (jreify? x)
       (let ((c (jreify-cname x)))
         (cond ((string? c) c) ((vector? c) (proxy-class-name-hook x)) (else #f)))))
;; A persistent collection's java.util.Spliterator, or #f on a host that models none.
(define persistent-spliterator-hook #f)
;; A persistent map's keySet, values and entrySet are views over it
;; (java/apersistent-map.ss on Chez); on a host without them, collections of the same
;; elements in the map's own order.
(define persistent-map-view
  (lambda (m name)
    (cond ((string=? name "keySet") (apply jolt-hash-set (seq->list (jolt-keys m))))
          ((string=? name "values") (apply jolt-vector (seq->list (jolt-vals m))))
          ((jolt-nil? (jolt-seq m)) jolt-empty-list)
          (else (jolt-seq m)))))
;; Placing a reify form's class in the class graph is the host's (the Chez half
;; installs it with the graph, proxy.ss); a host without one keeps just the name.
(define reify-class-graph-hook (lambda (name ifaces) #f))
;; SHAPE is the site's layout itself when the site laid it out as it loaded
;; (reify-site-shape), else the shape literal of code compiled before that.
(define (make-reified-at shape . fns)
  (let ((layout (if (vector? shape) shape (reify-shape-layout shape))))
    ;; every instance from a site runs the same method code, so the first one
    ;; tells protocol-impl-hook (protocols.ss) and the rest pay one slot read.
    ;; Serialized on reify-shape-mu with double-check; the flag goes up last
    ;; behind a release fence so a racing thread never reduces an instance
    ;; before its type is noted.
    (unless (vector-ref layout 3)
      (jolt-with-mutex reify-shape-mu
        (unless (vector-ref layout 3)
          (for-each (lambda (m fn)
                      (for-each (lambda (p) (protocol-impl-hook p m fn) (note-reduce-impl! #f p fn)) (vector-ref layout 1)))
                    (vector-ref layout 4) fns)
          (memory-order-release)
          (vector-set! layout 3 #t))))
    (make-jreify (cons (vector-ref layout 0) (list->vector fns)) (vector-ref layout 1) #f (vector-ref layout 2) jolt-nil #f #f)))

;; Closed-method reify site: methods are compiled once at load time (reading
;; captured outer locals from `(jreify-env this)`) and shared across every
;; instance via layout slot 5 `(slots . shared-fns)`. Slot 6 holds the per-site
;; protocol dispatch vtable (indexed by pm-key), cleared by forget-reify-protocol!.
(define (reify-site-layout-closed shape shared-fns)
  (let* ((base (if (vector? shape) shape (reify-shape-layout shape)))
         (slots (vector-ref base 0))
         (protos (vector-ref base 1))
         (cname (vector-ref base 2))
         (names (vector-ref base 4))
         (clayout (vector slots protos cname #f names (cons slots shared-fns) #f)))
    (jolt-with-mutex reify-shape-mu
      (hashtable-set! reify-site-layouts slots clayout))
    clayout))

(define (reify-note-impls! layout)
  (jolt-with-mutex reify-shape-mu
    (unless (vector-ref layout 3)
      (let ((fns (cdr (vector-ref layout 5)))
            (protos (vector-ref layout 1)))
        (let loop ((ns (vector-ref layout 4)) (i 0))
          (unless (null? ns)
            (let ((m (car ns)) (fn (vector-ref fns i)))
              (for-each (lambda (p) (protocol-impl-hook p m fn) (note-reduce-impl! #f p fn)) protos))
            (loop (cdr ns) (fx+ i 1)))))
      ;; last, as in make-reified-at
      (memory-order-release)
      (vector-set! layout 3 #t))))

(define (make-reified-closed layout env)
  (unless (vector-ref layout 3) (reify-note-impls! layout))
  (make-jreify (vector-ref layout 5) (vector-ref layout 1) #f (vector-ref layout 2) jolt-nil layout env))

(define (reify-vtable-set! layout pm-key f)
  (jolt-with-mutex reify-shape-mu
    (let ((slots (vector-ref layout 0))
          (t (unbox reify-retired-box)))
      (unless (or (and t (pair? (hashtable-ref t slots '())))
                  (let ((vt (vector-ref layout 6)))
                    (and vt (fx<? pm-key (vector-length vt)) (eq? (vector-ref vt pm-key) f))))
        (let* ((old (or (vector-ref layout 6) '#()))
               (olen (vector-length old))
               (new (if (fx<? pm-key olen)
                        (sa-vector-copy old)
                        (let ((v (make-vector (fxmax (fx+ pm-key 1) (fx+ olen olen)) #f)))
                          (let loop ((i 0))
                            (when (fx<? i olen)
                              (vector-set! v i (vector-ref old i))
                              (loop (fx+ i 1))))
                          v))))
          (vector-set! new pm-key f)
          (when jolt-mt? (memory-order-release))
          (vector-set! layout 6 new))))))
;; Every reify from one site declares the same protocols, but the names arrive
;; as rest args, so each instance got its own fresh list. The questions asked of
;; that list — its dispatch tags (jreify-host-tags), instance? against a class
;; name (reify-declares-class?) — are pure functions of it, and answering them
;; from scratch munged every protocol name per call: (instance? P r) on a reify
;; of seven protocols was ~3.5 us against the JVM's ~14 ns, and core.logic asks
;; it of every constraint on every propagation step (protocols/id). Interning
;; gives equal lists one identity, so those answers are memoized by eq on the
;; list. The table is strong: it holds one list per distinct protocol set, which
;; the reify sites in the program bound. Read unlocked, written under
;; jch-cache-mutex (the jch-tags pattern).
(define reify-protos-table (make-hashtable equal-hash equal?))
(define (intern-reify-protos ps)
  (or (hashtable-ref reify-protos-table ps #f)
      (jolt-with-mutex jch-cache-mutex
        (or (hashtable-ref reify-protos-table ps #f)
            (begin (hashtable-set! reify-protos-table ps ps) ps)))))
(define (make-reified methods-map . proto-names)
  (make-reified-delegating methods-map #f proto-names))
;; A deftype or reify that DECLARES java.lang.Iterable or java.util.Iterator is
;; seqable, as on the JVM: seq of an Iterable walks its iterator, and seq of an
;; Iterator walks what it has left. ring's multipart middleware hands its item
;; iterator to `sequence` wrapped in (reify Iterable (iterator [_] ...)), which
;; used to fail "Don't know how to create ISeq from: ...$reify__0".
;;
;; The walk is LAZY, one element per forced cell: an iterator is a cursor over
;; something being produced, and realizing it eagerly would both change when the
;; producer runs and defeat any caller that stops early.
;; Seqable wins over Iterable, as in RT.seqFrom: a type declaring both is seqed
;; through its own seq method, not its iterator. Arms are consulted newest-first
;; and these are registered last, so without the check they would shadow the
;; coll-interface arm above for every deftype that declares both.
(define (iface-prefers-seq? v)
  (or (jrec-declares-coll-iface? v) (and (iface-method v "seq" #f) #t)))
(define (iface-iterator-obj v)
  (and (or (jrec? v) (jreify? v)) (not (iface-prefers-seq? v)) (iface-method v "iterator" #f)))
(define (iface-iterator-cursor v)
  (and (or (jrec? v) (jreify? v)) (not (iface-prefers-seq? v)) (iface-method v "hasNext" #f)))
(define (iterator-cursor->seq it)
  (jolt-make-lazy-seq
   (lambda ()
     (if (jolt-truthy? (record-method-dispatch it "hasNext" jolt-nil))
         (let ((v (record-method-dispatch it "next" jolt-nil)))
           (jolt-cons v (iterator-cursor->seq it)))
         jolt-nil))))
;; RT.seqFrom asks a Seqable for its seq whatever made it, a reify included
;; (records-coll.ss self-seq-arm walks one that answers itself, an ISeq)
(register-seq-arm! (lambda (x) (and (jreify? x) (reify-core-method x "seq") #t)) self-seq-arm)
;; A reify that IS a seq, vector, set or map prints as one through its own seq,
;; as print-method does on the JVM, in its order of preference (records-coll.ss
;; coll-print-shape); str still routes through its own arm.
(define (reify-print-shape x)
  (and (jreify? x) (coll-print-shape (lambda (iface) (reify-isa? x iface)))))
(register-pr-str-arm! reify-print-shape (lambda (x) (jrec-coll-pr x (reify-print-shape x) #f)))
(register-pr-readable-arm! reify-print-shape (lambda (x) (jrec-coll-pr x (reify-print-shape x) #t)))
(register-pr-stream-arm! reify-print-shape
  (lambda (p x) (jrec-coll-pr-to! p x (reify-print-shape x) (jolt-pr-readable?))))
;; RT.count asks a Counted for its count, and a reify or proxy that is one answers
;; for itself, as a deftype does through jolt-count-base. post-prelude.ss's last arm
;; counts any other IPersistentCollection by walking its seq.
(register-count-arm! (lambda (x) (and (jreify? x) (reify-core-method x "count") #t))
                     (lambda (x) (jnum->exact (jolt-invoke (reify-core-method x "count") x))))
(register-seq-arm! iface-iterator-cursor
                   (lambda (x) (jolt-seq (iterator-cursor->seq x))))
(register-seq-arm! (lambda (x) (and (iface-iterator-obj x) (not (iface-iterator-cursor x))))
                   (lambda (x) (jolt-seq (record-method-dispatch x "iterator" jolt-nil))))
;; RT.seqFrom's last arm: a java.util.Map that is neither is the seq of its entries
(define (declared-type-isa? x c) (if (jrec? x) (jrec-type-isa? x c) (reify-isa? x c)))
(define (iface-map-entries? v)
  (and (or (jrec? v) (jreify? v))
       (not (iface-prefers-seq? v)) (not (iface-method v "iterator" #f))
       (iface-method v "entrySet" #f)
       (declared-type-isa? v "java.util.Map")))
(register-seq-arm! iface-map-entries?
                   (lambda (x) (jolt-seq (record-method-dispatch x "entrySet" jolt-nil))))

;; An Iterable is WALKED by its iterator, even where it is Seqable too and seq
;; asks its seq method: CollReduce's Iterable arm (reduce, and all that folds
;; with it), RT.iter (sequence with a transducer) and RT.toArray (vec, sort,
;; to-array). Is X a deftype, reify or proxy that is an Iterable? A record's
;; iterator is its entries', which it cannot replace.
(define iterable-class-name "java.lang.Iterable")
(define (iterable-type? x)
  (cond ((jrec? x) (and (not (jrec-record? x)) (iface-method x "iterator" 1)
                        (jrec-type-isa? x iterable-class-name)))
        ((jreify? x) (and (iface-method x "iterator" 1) (reify-isa? x iterable-class-name)))
        (else #f)))
;; ...and its iterator, or #f for any other value.
(define (iterable-iterator x)
  (and (iterable-type? x) (record-method-dispatch x "iterator" jolt-nil)))
;; RT.iter's walk of COLL, as a seq, pulling an element at a time.
(define (iter-seq coll)
  (let ((it (iterable-iterator coll)))
    (cond ((not it) (jolt-seq coll))
          ((jiterator? it) (jiterator-as-seq it))
          (else (jolt-seq (iterator-cursor->seq it))))))
(def-var! "jolt.host" "iter-seq" iter-seq)
;; Its elements a step at a time, as seq.ss jolt-reduce-iter-hook asks: hasNext
;; then next per element, or reduce-iter-done.
(define (iterable-stepper x)
  (let ((it (iterable-iterator x)))
    (cond ((not it) #f)
          ((jiterator? it)
           (lambda () (if (rd-iterator-has-next? it) (rd-iterator-next it) reduce-iter-done)))
          (else
           (let ((has? (iterator-seq-method it "hasNext")) (next (iterator-seq-method it "next")))
             (lambda () (if (jolt-truthy? (has? it)) (next it) reduce-iter-done)))))))
(set! jolt-reduce-iter-hook iterable-stepper)
;; ...and all of them: a list, or #f for a value that is no such Iterable.
(define (iterable->list x)
  (let ((step (iterable-stepper x)))
    (and step
         (let loop ((acc '()))
           (let ((v (step)))
             (if (eq? v reduce-iter-done) (reverse acc) (loop (cons v acc))))))))
;; RT.toArray of a deftype, reify or proxy: a Collection's own toArray, an Iterable's
;; iterator, a Map's entrySet, and any other is refused, seq or no seq. A list, or #f
;; for any other value and for a record, whose entries are its elements.
(define (type->array-list x)
  (and (or (and (jrec? x) (not (jrec-record? x))) (jreify? x))
       (cond ((declared-type-isa? x "java.util.Collection")
              (seq->list (jolt-seq (record-method-dispatch x "toArray" jolt-nil))))
             ((iterable->list x))
             ((declared-type-isa? x "java.util.Map")
              (seq->list (jolt-seq (record-method-dispatch x "entrySet" jolt-nil))))
             (else (to-array-refuse x)))))
;; What reads a collection by its seq on the JVM, and folds here, folds this: the
;; seq of a type that reduces some other way (its own reduce, a CollReduce impl,
;; its iterator), and any other COLL as it is.
(define (seq-walk-source coll)
  (cond ((and (pvec? coll) (not jolt-reduce-ext)) coll)     ; the usual one, told by one test
        ((or (jrec? coll) (jreify? coll) (user-coll-reduce coll)) (jolt-seq coll))
        (else coll)))
(def-var! "jolt.host" "seq-walk-source" seq-walk-source)
;; set's: the reference's set runs an IReduceInit's own reduce, and else walks
;; the seq (reduce1).
(def-var! "jolt.host" "set-source"
  (lambda (coll) (if (iface-method coll "reduce" 3) coll (seq-walk-source coll))))

;; ...and the PREDICATE half of seq's question, which has to answer for
;; exactly the values the arms above accept. seqable? on the JVM is an instance?
;; test over Seqable / ISeq / Iterable (plus arrays, CharSequence and Map, which
;; jhost-seqable-shim? covers), so a bare deftype or reify declaring one is
;; seqable even though it is not coll?. jolt's seqable? is built out of coll?,
;; so it said false for every such value while `seq` worked on it — including
;; clojure.core.Eduction, the one in core: malli's :every schema tests
;; seqability before it walks, so (m/validate [:every :int] (eduction …)) was
;; false. Reading the same iface-method probes the arms read is what keeps the
;; two answers from drifting apart again.
;; The probe is per METHOD, not jrec-declares-coll-iface?: that name list is the
;; collection-behaviour set (ILookup, Counted, Associative are in it) and none of
;; those is Seqable on the JVM — an ILookup-only deftype is not seqable there.
;; A type declaring Seqable or ISeq has a `seq` method by construction, and a
;; type that is coll? here is already seqable through the predicate this wraps.
;; A bare Iterator (hasNext/next, no iterator method) is NOT in the JVM's set --
;; RT.canSeq names Iterable, never Iterator -- so it stays out here too, even
;; though the cursor arm above lets `seq` walk one; that arm is a jolt superset,
;; and the predicate answers the JVM's question.
(define (iface-seqable? v)
  (and (or (jrec? v) (jreify? v))
       (or (own-charseq? v)
           (and (iface-method v "seq" #f) #t)
           (and (iface-method v "iterator" #f) #t)
           (iface-map-entries? v))))


;; satisfies?: does obj's type implement the protocol? proto is a defprotocol
;; value (a map with a :name). A host Class or interface answers instance?:
;; ported code asks (satisfies? clojure.lang.IObj x) where the shape it means is
;; instance? — the JVM raises on the class form, so jolt answers the question the
;; code means rather than the error. Any other non-protocol throws, with a
;; message naming what was passed.
(define (jolt-satisfies? proto obj)
  (if (and (jrec? obj) (pmap? proto))
      ;; a record against a protocol value (#1713): the type's satisfies? table
      ;; (slot 10, jrec-satisfies? below) also keeps the answer under the
      ;; protocol MAP itself, eq?, so a repeat skips reading :name out of it.
      ;; A protocol map is immutable, so its name and the answer stay the ones
      ;; the name key holds, and the table retires with the rest of the vector.
      (let* ((t (vector-ref (jrdesc-ifc-of obj) 10))
             (hit (hashtable-ref t proto 'none)))
        (if (eq? hit 'none)
            (let ((ans (jolt-satisfies-protocol? proto obj)))
              (jolt-with-mutex jrdesc-ifc-mutex (hashtable-set! t proto ans))
              ans)
            hit))
      (if (jclass? proto)
          (if (instance-check proto obj) #t #f)
          (jolt-satisfies-protocol? proto obj))))
(define kw-proto-name (keyword #f "name"))
(define (jolt-satisfies-protocol? proto obj)
  (let* ((pn (jolt-get proto kw-proto-name jolt-nil))
         (pn-str (if (symbol-t? pn) (symbol-t-name pn) pn)))
    (unless (string? pn-str)
      (throw-jvm (quote IllegalArgumentException)
        (string-append "satisfies? expects a protocol, got: "
          (cond ((jclass? proto) (jclass-name proto))
                ((jolt-nil? proto) "nil")
                (else (jolt-final-str proto))))))
    (cond ((and (jreify? obj) (not (jreify-delegate obj))) (reify-satisfies? obj pn-str))
          ((jrec? obj) (jrec-satisfies? obj pn-str))
          (else (jolt-satisfies-walk obj pn-str)))))
;; ...and a record's, per type, in its descriptor cache (slot 10), which retires
;; with the registry and graph epochs. The walk re-hashed the tag and the name for
;; the direct answer and, on a miss, consed the record's tag list afresh and walked
;; it through the registry (~320 ns, three times what the reify hit costs).
(define (jrec-satisfies? obj pn-str)
  (let* ((t (vector-ref (jrdesc-ifc-of obj) 10))
         (hit (hashtable-ref t pn-str 'none)))
    (if (eq? hit 'none)
        (let ((ans (and (jolt-satisfies-walk obj pn-str) #t)))
          (jolt-with-mutex jrdesc-ifc-mutex (hashtable-set! t pn-str ans))
          ans)
        hit)))
;; A plain reify's answer is a function of its interned protocol list, the
;; protocol, the registry and the class graph — memoized on exactly those, eq? on
;; the list and on the name (the protocol value's interned name string). Without
;; it a hit re-munged every declared name ahead of the match (~0.9 us for the
;; sixth of six, against the JVM's ~45 ns) and a miss walked the reify's tags
;; through the registry. A proxy consults its delegate, so it walks.
(define reify-satisfies-memo (make-weak-eq-hashtable))
(define reify-satisfies-mu (make-mutex))
(define (reify-satisfies? obj pn-str)
  (let* ((protos (jreify-protos obj))
         (epoch (fx+ jolt-proto-epoch jch-graph-epoch))
         (inner (hashtable-ref reify-satisfies-memo protos #f))
         (e (and inner (hashtable-ref inner pn-str #f))))
    (cond
      ;; a site whose protocol was redefined answers apart from the sites that
      ;; share its protocol list, which is what the memo is keyed by. The box is
      ;; #f until a protocol is first redefined, so a hit pays one unbox for
      ;; this and no call (fastpathratio satisfies-reify).
      ((and (unbox reify-retired-box) (pair? (reify-retired-entries obj)))
       (and (jolt-satisfies-walk obj pn-str) #t))
      ((and e (fx= (car e) epoch))
        (cdr e))
      (else
        (epoch-read-fence)
        (let ((ans (and (jolt-satisfies-walk obj pn-str) #t)))
          (jolt-with-mutex reify-satisfies-mu
            (let ((t (or (hashtable-ref reify-satisfies-memo protos #f)
                         (let ((t (make-weak-eq-hashtable)))
                           (memory-order-release)
                           (hashtable-set! reify-satisfies-memo protos t)
                           t)))
                  (cell (cons epoch ans)))
              (memory-order-release)
              (hashtable-set! t pn-str cell)))
          ans)))))
(define (jolt-satisfies-walk obj pn-str)
    (or
      ;; direct: a record type's own registry, a reify's declared list.
      (cond
        ((jrec? obj) (and (type-satisfies? (jrec-rtag obj) pn-str) #t))
        ((jreify? obj)
         (and (memp (lambda (p) (or (string=? p pn-str) (proto-class-match? p pn-str)))
                    (jreify-protos obj))
              (not (reify-proto-retired? obj pn-str))
              #t))
        (else #f))
      ;; extended: the protocol may be extended to an interface or class the
      ;; value reports — value-host-tags includes a deftype/reify's declared
      ;; interfaces — the same walk dispatch takes. On the JVM one instanceof
      ;; answers both the direct and the extended case. The walk's answer is a
      ;; function of the tag LIST, memoized below by the list object itself.
      (let* ((tags (value-host-tags obj))
             (memo (satisfies-memo-ref pn-str tags)))
        (if memo
            (vector-ref memo 2)
            (let* ((ge jch-graph-epoch)
                   (pe (registry-epoch))
                   (ans (let loop ((tags tags))
                          (cond ((null? tags) #f)
                                ((type-satisfies? (car tags) pn-str) #t)
                                (else (loop (cdr tags)))))))
              (satisfies-memo-set! pn-str tags pe ge ans)
              ans)))))
;; satisfies?'s memo: the extended walk's answer per (protocol, tag list),
;; stamped with the two epochs it depends on — the protocol registry's
;; (jolt-proto-epoch, bumped by every registration, prune and inline marker) and
;; the class graph's (jch-graph-epoch, which changes what a tag list holds).
;; Keyed by the tag list OBJECT (eq?): the lists the class graph hands out are
;; its cached ones, one per class, so a value of a class seen before finds its
;; answer without hashing a string. Only such a list is ever STORED — a list
;; built per call (a record's or deftype's cons onto its ancestry, a reify's) could
;; never hit again and never answer for another value, and storing one per call
;; was worse than the walk it saved: an entry the collector scans and a table
;; that grows between collections (a record miss went 1921 ns with those
;; entries against 1716 ns without them, a Long miss 763 against 584 —
;; main's walk is 1777 / 570). graph-owned-tags? (protocols.ss) is the test,
;; and jch-tags-plus caching its splice is what makes a number's list owned,
;; so a Long or Double miss is a memo hit too. Read unlocked, written under
;; jch-cache-mutex with both epochs re-checked: the jch-tags pattern
;; (class-hierarchy.ss). Without the memo every satisfies? walked every tag of
;; the value's class through the registry, twenty string lookups for a map:
;; 1243 ns on a map, 368 with the memo (a string 382 -> 332, a record whose
;; type inlines the protocol 299 -> 281). inst? is one such walk now that Inst
;; is a protocol.
(define satisfies-memo (make-hashtable string-hash string=?))
(define (satisfies-memo-ref pn tags)
  (let ((inner (hashtable-ref satisfies-memo pn #f)))
    (and inner
         (let ((e (hashtable-ref inner tags #f)))
           (and e
                (fx= (vector-ref e 0) jolt-proto-epoch)
                (fx= (vector-ref e 1) jch-graph-epoch)
                e)))))
(define (satisfies-memo-set! pn tags pe ge ans)
  (when (graph-owned-tags? tags)
    (jolt-with-mutex jch-cache-mutex
      (when (and (fx= pe jolt-proto-epoch) (fx= ge jch-graph-epoch))
        (let ((inner (or (hashtable-ref satisfies-memo pn #f)
                         (let ((t (make-weak-eq-hashtable)))
                           (hashtable-set! satisfies-memo pn t)
                           t))))
          (hashtable-set! inner tags (vector pe ge ans)))))))
(define (last-dot s)
  (let loop ((i (- (string-length s) 1)))
    (cond ((< i 0) s) ((char=? (string-ref s i) #\.) (substring s (+ i 1) (string-length s))) (else (loop (- i 1))))))
(define (memp pred lst) (cond ((null? lst) #f) ((pred (car lst)) lst) (else (memp pred (cdr lst)))))

;; extenders: the classes that extend a protocol via extend/extend-type/extend-
;; protocol, nil for nil (extends? reads this). Inline deftype/defrecord impls are
;; excluded — only tags carrying the extend mark count, matching the JVM.
;; A redefined type's OLD class that was extended answers as that class (its
;; retired class token, class-model.ss), named as the JVM names it; extends?
;; compares it by identity.
(define (extenders proto)
  (let* ((pn (jolt-get proto kw-proto-name jolt-nil))
         (pn-str (if (symbol-t? pn) (symbol-t-name pn) pn))
         (retired (retired-descs))
         (out '()))
    (vector-for-each
      (lambda (tag)
        (let ((ti (hashtable-ref type-registry tag #f)))
          (when (and ti (string? pn-str)) (let ((pi (hashtable-ref ti pn-str #f)))
                     (when (and pi (hashtable-ref pi extend-mark #f))
                       (let ((r (let loop ((rs retired))
                                  (cond ((null? rs) #f)
                                        ((string=? (cdar rs) tag) (caar rs))
                                        (else (loop (cdr rs)))))))
                         (set! out (cons (cond (r (jolt-retired-class-token r))
                                               ((string=? tag "nil") jolt-nil)
                                               (else (jolt-class-for (proto-iface-name tag))))
                                         out))))))))
      (jolt-with-mutex rec-tbl-mu (hashtable-keys type-registry)))
    (if (null? out) jolt-nil (list->cseq out))))

;; jolt exception values (ex-info + host-constructed throwables) are ex-info-shaped
;; maps tagged :jolt/type :jolt/ex-info; (class …)/instance? read the JVM class off
;; the optional :jolt/class key, defaulting to clojure.lang.ExceptionInfo.
;; str of a jrec with no toString of its own is Object.toString, as on the JVM:
;; the class name, @, and the hex of its hashCode — a record's is its map hash,
;; a deftype's its declared hashCode or else its identity hash (jolt-jon4). It
;; used to be the record's print form with the # dropped.
(register-str-render! jrec?
  (lambda (v)
    (let ((f (methods-tostring (jrec-methods v))))
      (if f
          (f v)
          (string-append (jolt-class-label v) "@" (jolt-hex32 (jolt-java-hashcode v)))))))

;; a reify with a toString method renders through it, like the JVM.
(register-str-render! (lambda (v) (and (reify-method-ref v "toString") #t))
  (lambda (v) (jolt-invoke (reify-method-ref v "toString") v)))

;; `type` lives in natives-meta.ss: it needs jolt-meta for the :type
;; override and a total value->taxonomy mapping, so it sits with meta — a record
;; yields (jolt-symbol #f (jrec-tag x)), the ns.Name class-name symbol.

(def-var! "clojure.core" "make-deftype-ctor" make-deftype-ctor)
(def-var! "clojure.core" "make-deftype-class" make-deftype-class)
(def-var! "clojure.core" "deftype-factory" deftype-factory)

;; defrecord marks its type a record (deftype does not), keyed by the same
;; "ns.Name" tag make-deftype-ctor bakes — so jrec-record? distinguishes the two.
;; The tag-keyed half, which an image restore also calls for a record type whose
;; defrecord never ran in this process (state-image.ss image-register-types!).
(define (register-record-tag! tag)
  (jolt-with-mutex rec-tbl-mu
    (hashtable-set! chez-record-type-tbl tag #t)
    (let ((fks (hashtable-ref chez-record-fields-tbl tag #f)))
      (when fks (chez-record-field-kws-add! fks))))
  ;; the shapes map's :record flag reads this table, so the inference-registry
  ;; cache has to rebuild after it changes
  (chez-infer-registry-bump!)
  ;; a defrecord's class ancestry: the record interfaces (their closure supplies
  ;; Associative/Seqable/ILookup/…) in place of the deftype's IType, beside any
  ;; protocol interfaces the inline registrations grafted on since the deftype
  (jch-set-supers! tag (append (filter (lambda (s) (not (string=? s "clojure.lang.IType")))
                                       (jch-direct-supers tag))
                               '("clojure.lang.IRecord" "clojure.lang.IObj"
                                 "clojure.lang.IPersistentMap" "java.util.Map"
                                 "clojure.lang.IHashEq" "clojure.lang.IKeywordLookup"
                                 "java.io.Serializable"))))
(define (register-record-type! name-sym)
  (let ((tag (string-append (chez-current-ns) "." (symbol-t-name name-sym))))
    (register-record-tag! tag)
    ;; every defrecord gets a static create(map) on the JVM — it is what the
    ;; #ns.Rec{…} literal is read through, positionally or by key.
    ;;
    ;; user-type-statics-merge! and not register-class-statics!: this runs when
    ;; USER code defines a record, not at boot, and register-class-statics! also
    ;; records the class in host-class-statics-tbl — "the runtime provides this
    ;; class", the table runtime-provides-class? answers from. A record's tag is
    ;; not the runtime's: register-class-provider! runs at deps time, before any
    ;; defrecord exists, so it would happily accept a :jolt/provides claim on
    ;; that name, and the predicate has to agree. Both spellings would be marked
    ;; too, so a bare `Widget` record shadowed every com.acme.Widget.
    (when (hashtable-ref class-ctors-tbl tag #f)
      (let ((make (record-map-maker tag)))
        (user-type-statics-merge! tag
          (list (cons "create"
                      (lambda (m)
                        (unless (pmap? m)
                          (jolt-checkcast "clojure.lang.IPersistentMap" m)
                          (when (jolt-nil? m)
                            (throw-jvm 'NullPointerException
                                       "Cannot invoke \"clojure.lang.IPersistentMap.valAt(Object, Object)\" because \"<parameter1>\" is null")))
                        (make m))))))))
  jolt-nil)
;; REC, the record of the FOUND fields the map M has, with what else M holds kept on it.
(define (record-with-rest rec m found)
  (if (eqv? found (jolt-count m))
      rec
      (let* ((keep (lambda (k v ext)
                     (if (and (keyword-t? k) (jrec-field-index rec k)) ext (jolt-assoc ext k v))))
             (ext (if (pmap? m)
                      (pmap-fold-fwd m keep empty-pmap)
                      (fold-left (lambda (ext k) (keep k (jolt-get m k) ext)) empty-pmap
                                 (seq->list (jolt-seq (jolt-keys m)))))))
        (if (eqv? 0 (jolt-count ext)) rec (make-jrec-from-existing rec #f #f ext)))))
;; What makes a record of the type TAG from a map: its value for each field, nil for one
;; it lacks, and the rest of it on the record.
(define-syntax record-of-map
  (syntax-rules ()
    ((_ ctor kws (v i) ...)
     (lambda (m)
       (let* ((v (jolt-get m (vector-ref kws i) jrec-absent)) ...)
         (record-with-rest (ctor (if (eq? v jrec-absent) jolt-nil v) ...) m
                           (fx+ (if (eq? v jrec-absent) 0 1) ...)))))))
(define (record-map-maker tag)
  (let* ((ctor (hashtable-ref class-ctors-tbl tag #f))
         (kws (list->vector (hashtable-ref chez-record-fields-tbl tag '())))
         (n (vector-length kws)))
    (case n
      ((1) (record-of-map ctor kws (a 0)))
      ((2) (record-of-map ctor kws (a 0) (b 1)))
      ((3) (record-of-map ctor kws (a 0) (b 1) (c 2)))
      ((4) (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3)))
      ((5) (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3) (e 4)))
      ((6) (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3) (e 4) (f 5)))
      ((7) (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3) (e 4) (f 5) (g 6)))
      ((8) (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3) (e 4) (f 5) (g 6) (h 7)))
      (else
       (lambda (m)
         (let loop ((i 0) (vals '()) (found 0))
           (if (fx<? i n)
               (let ((v (jolt-get m (vector-ref kws i) jrec-absent)))
                 (if (eq? v jrec-absent)
                     (loop (fx+ i 1) (cons jolt-nil vals) found)
                     (loop (fx+ i 1) (cons v vals) (fx+ found 1))))
               (record-with-rest (apply ctor (reverse vals)) m found))))))))
;; map->Name of the record whose class is C. Anything but a map is poured into one, as
;; (into {} m) does.
(define (record-map-factory c)
  (let* ((tag (jclass-name c)) (make (record-map-maker tag)))
    (case-lambda
      ((m) (make (if (or (pmap? m) (jolt-map? m)) m (jolt-invoke2 (var-deref "clojure.core" "into") empty-pmap m))))
      (args (type-factory-arity-error tag "map->" args)))))
(def-var! "clojure.core" "record-map-factory" record-map-factory)
(def-var! "clojure.core" "register-record-type!" register-record-type!)
(def-var! "clojure.core" "make-protocol" make-protocol)
(def-var! "clojure.core" "register-protocol-methods!" register-protocol-methods!)
(def-var! "clojure.core" "protocol-fresh-def!" protocol-fresh-def!)
(def-var! "clojure.core" "register-protocol-fn!" register-protocol-fn!)
(def-var! "clojure.core" "register-method" register-method)
(def-var! "clojure.core" "register-extension!" register-extension!)
(def-var! "clojure.core" "drop-extension!" drop-extension!)
(def-var! "clojure.core" "register-inline-method" register-inline-method)
(def-var! "clojure.core" "register-inline-protocol!" register-inline-protocol!)
(def-var! "jolt.host" "set-field!" jolt-set-field!)
(def-var! "clojure.core" "protocol-dispatch" (lambda (pn mn obj rest) (protocol-dispatch pn mn obj rest)))
(def-var! "clojure.core" "protocol-dispatch1" (lambda (pn mn obj) (protocol-dispatch1 pn mn obj)))
(def-var! "clojure.core" "protocol-dispatch2" (lambda (pn mn obj a) (protocol-dispatch2 pn mn obj a)))
(def-var! "clojure.core" "protocol-dispatch3" (lambda (pn mn obj a b) (protocol-dispatch3 pn mn obj a b)))
(def-var! "clojure.core" "protocol-dispatch4" (lambda (pn mn obj a b c) (protocol-dispatch4 pn mn obj a b c)))
(def-var! "clojure.core" "protocol-dispatch5" (lambda (pn mn obj a b c d) (protocol-dispatch5 pn mn obj a b c d)))
(def-var! "clojure.core" "protocol-resolve-meta" (lambda (pn mn msym obj) (protocol-resolve-meta pn mn msym obj)))
(def-var! "clojure.core" "satisfies?" jolt-satisfies?)
(def-var! "clojure.core" "extenders" extenders)
;; extends?'s question of the class NAME: an extension to exactly that class, or
;; the protocol's interface among its ancestors. It asks with the name a class token
;; PRESENTS (.getName: the JVM spelling, my_app.core.Foo), and the registry is
;; keyed by the tag (my-app.core.Foo). Map it back here, at the jolt-visible entry
;; only — the Scheme callers above hand over tags already, and this keeps the
;; satisfies? path at its measured cost.
(def-var! "jolt.host" "type-satisfies?"
  (lambda (name proto)
    (let ((tag (or (class-tag-in (chez-current-ns) name) name)))
      (or (type-satisfies? tag proto)
          (jch-isa? tag (proto-iface-name proto))))))
;; The test the optimizing passes put around a body whose param carries a
;; ^Record hint the program wrote (jolt.passes.types guard-declared-records):
;; args are value/record-tag pairs, true when every value is a record of that
;; type. The Chez back end open-codes it as a cached descriptor eq?; this is the
;; same answer by tag for anything that calls it as a function.
(def-var! "jolt.host" "rec-type?"
  (lambda args
    (let loop ((as args))
      (or (null? as)
          (let ((d (jrec-pic-desc (car as))))
            (and d (string=? (jrdesc-rtag d) (cadr as)) (loop (cddr as))))))))
;; The dispatch key for the protocol SYM names — resolved the way any other
;; reference resolves, through :refer and :as, or by the name of the protocol's
;; interface — or nil when the symbol names no protocol.
(define (protocol-key-of sym)
  (or (and (symbol-t? sym)
           (or (let ((v (jolt-resolve sym)))
                 (and (var-cell? v)
                      (let ((r (var-cell-root v)))
                        (or (protocol-value-key r)
                            (let ((cn (class-value-name r)))
                              (and cn (protocol-key-of-iface cn)))))))
               ;; mulog's ConsolePublisher implements
               ;; com.brunobonacci.mulog.publisher.PPublisher
               (and (not (symbol-t-ns sym))
                    (dotted-name? (symbol-t-name sym))
                    (protocol-key-of-iface (symbol-t-name sym)))))
      jolt-nil))
(def-var! "jolt.host" "protocol-key-of" protocol-key-of)
;; The registry tag of the class SYM names where it is written (protocols.ss
;; class-tag-in): what extend-type files a type's impls under. deftype, defrecord,
;; reify and extend-type ask as they expand, so a form that runs later, called
;; from another namespace, still means the class its own namespace mapped the name
;; to. A name nothing knows yet is answered as written, and read again when the
;; form runs (extend-tag, impl-head-key).
(define (class-tag-of sym)
  (or (if (symbol-t-ns sym)
          ;; lib/Rec: the class a type's var holds
          (let* ((v (jolt-resolve sym))
                 (c (and (var-cell? v) (class-value-name (var-cell-root v)))))
            (and c (canonical-host-tag c)))
          (class-tag-in (chez-current-ns) (symbol-t-name sym)))
      (symbol-t-name sym)))
(def-var! "jolt.host" "class-tag-of" class-tag-of)
;; definterface: the interface NM of the current namespace, ROW its methods as the
;; interface tables have them (protocols.ss row-index) and CLASSES what they take and
;; answer (declare-iface-methods!). The name holds the class, as an import's does.
(define (make-interface-class nm row classes)
  (let ((iface (string-append (jch-munge-segments (chez-current-ns)) "." nm)))
    (jch-register-program-iface! iface)
    (declare-iface-methods! iface row classes)
    (let ((c (jolt-class-for iface)))
      (def-var! (chez-current-ns) nm c)
      c)))
(def-var! "clojure.core" "make-interface-class" make-interface-class)
(def-var! "clojure.core" "make-reified" (lambda (mm . rest) (apply make-reified mm rest)))
(def-var! "clojure.core" "make-reified-at" make-reified-at)
(def-var! "clojure.core" "record-method-dispatch" (lambda (obj m rest) (record-method-dispatch obj m rest)))

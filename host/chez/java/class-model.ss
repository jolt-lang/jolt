;; class-model.ss — java.lang.Class as a value, and the class model core reads
;; off it. Shared by every target: it reads only the class graph
;; (class-hierarchy.ss), the jhost record and the token lists (host-class.ss,
;; ns.ss), so the Chez and Gambit boots load this one file instead of each
;; keeping a copy.
;;
;; What lives here: the jclass value ((class x) returns one, a class token
;; evaluates to one — interned per name by jolt-class-for, so identity, = and
;; defmethod keys are stable), its three JVM spellings and the Class methods
;; over the graph, and the answers clojure.core's isa? / class? / supers / bases
;; / instance? read through jolt.host (class-isa?, class-value?, class-object?,
;; class-supers, class-ancestors, class-bases). Last, the class tokens
;; themselves as clojure.core vars — the short names, the FQN value classes and
;; the java.lang auto-imports.
;;
;; Ordering. After host-class.ss (class-token-alist, class-munge-name), ns.ss
;; (jolt-default-import-names), records-interop.ss (instance-check) and the
;; jhost record with its method registry (host-static.ss on Chez,
;; host-statics.ss on Gambit); after host-static-methods.ss on Chez, whose
;; Long/TYPE and siblings the promotion loop below reads. Before the prelude on
;; Gambit: clojure.core's own (import …) interns through jolt-class-for. The
;; Class methods that answer with an array (getConstructors, the annotations)
;; are host-static-classes.ss's, joined to the same table there.

;; hsc-mu covers the two global registries written after boot: jolt-class-for-tbl's
;; intern below, and the tagged-methods registry in host-static-classes.ss
;; (reachable from Clojure as clojure.core/__register-class-methods!, so from a
;; namespace load, which is now parallel). Single-key reads of both stay
;; unlocked — strong hashtables, per var-table.
(define hsc-mu (make-mutex))

;; (instance? clojure.lang.IFoo x) for the core clojure.lang interfaces libraries
;; branch on — jolt's value model satisfies them, so report it. Matched by the
;; interface's last dotted segment, so "clojure.lang.IObj" and "IObj" both hit.
(define (hsc-last-segment s)
  (let loop ((i (- (string-length s) 1)))
    (cond ((< i 0) s)
          ((char=? (string-ref s i) #\.) (substring s (+ i 1) (string-length s)))
          (else (loop (- i 1))))))
;; Where a class name's nesting boundary is, or #f if it names a top-level class.
;; The JVM reads nesting off the class file's enclosing-class attribute, never off
;; the name, so a `$` does not by itself mean nested: java.util.Map$Entry is Map's
;; member class, while clojure.core$inc is a TOP-LEVEL class whose name merely
;; contains one — which is why the JVM answers "Entry" for the first and
;; "core$inc", not "inc", for the second. Derive that from the class model: a `$`
;; is a nesting boundary only when the name before it is itself a class jolt
;; knows, or the whole is one of the JDK's or clojure.lang's that jolt does: their
;; names have no other `$`, and many an enclosing class (java.util.Arrays) has no
;; use here but the name. Scanning stops at the last dot, since a `$` can only
;; appear in the final segment.
(define (hsc-java-nested? cn)
  (define (prefix? p)
    (let ((n (string-length p)))
      (and (fx>? (string-length cn) n) (string=? (substring cn 0 n) p))))
  (and (or (prefix? "clojure.lang.") (prefix? "java.") (prefix? "sun."))
       (jch-known-exact? cn)))
(define (hsc-nesting-dollar cn)
  (let loop ((i (- (string-length cn) 1)))
    (cond ((fx<? i 0) #f)
          ((char=? (string-ref cn i) #\.) #f)
          ;; the enclosing class must be one the graph has (exactly, when it is
          ;; dotted: a proxy's user.proxy$java.lang.Object$Runnable is not nested
          ;; in a class whose last segment is Runnable)
          ((and (char=? (string-ref cn i) #\$)
                (let ((outer (substring cn 0 i)))
                  (or (hsc-java-nested? cn)
                      (if (dotted-name? outer) (jch-known-exact? outer) (jch-known? outer)))))
           i)
          (else (loop (fx- i 1))))))
;; Class.getSimpleName drops the package and, for a nested class, the enclosing
;; class too. Class.getCanonicalName spells nesting with a dot instead of a `$`.
;;
;; An array class has neither of its own: the JVM spells both as the component's
;; followed by one "[]" per dimension (String[], int[][]).
;; A nested segment that starts with a digit is an anonymous class (Collections$1),
;; whose simple name is "", or a local one ($1Local), whose simple name is what
;; follows the digits. Neither has a canonical name, nor has a class nested in one.
(define (hsc-digit-at? s i)
  (and (fx<? i (string-length s)) (char<=? #\0 (string-ref s i) #\9)))
(define (hsc-simple-name cn)
  (let ((arr (hsc-array-parts cn)))
    (if arr
        (hsc-array-spelling (hsc-simple-name (car arr)) (cdr arr))
        (let ((i (hsc-nesting-dollar cn)))
          (if i
              (let loop ((j (fx+ i 1)))
                (if (hsc-digit-at? cn j) (loop (fx+ j 1)) (substring cn j (string-length cn))))
              (hsc-last-segment cn))))))
(define (hsc-canonical-name cn)
  (let ((arr (hsc-array-parts cn)))
    (if arr
        (let ((base (hsc-canonical-name (car arr))))
          (if (jolt-nil? base) base (hsc-array-spelling base (cdr arr))))
        (let ((i (hsc-nesting-dollar cn)))
          (cond ((not i) cn)
                ((hsc-digit-at? cn (fx+ i 1)) jolt-nil)
                (else
                 (let ((outer (hsc-canonical-name (substring cn 0 i))))
                   (if (jolt-nil? outer)
                       outer
                       (string-append outer "." (substring cn (fx+ i 1) (string-length cn)))))))))))
(define (hsc-array-spelling base dims)
  (if (fx=? dims 0) base (hsc-array-spelling (string-append base "[]") (fx- dims 1))))

;; An array class's JVM name ("[[I", "[Ljava.lang.String;") taken apart into its
;; innermost component class's name and its dimension count — ("int" . 2),
;; ("java.lang.String" . 1) — or #f for a name that is no array class.
(define hsc-array-prim-letters
  '((#\B . "byte") (#\C . "char") (#\D . "double") (#\F . "float")
    (#\I . "int") (#\J . "long") (#\S . "short") (#\Z . "boolean")))
(define (hsc-array-parts cn)
  (let ((n (string-length cn)))
    (let loop ((i 0))
      (cond ((fx>=? i n) #f)
            ((char=? (string-ref cn i) #\[) (loop (fx+ i 1)))
            ((fx=? i 0) #f)
            ((and (fx=? i (fx- n 1)) (assv (string-ref cn i) hsc-array-prim-letters))
             => (lambda (p) (cons (cdr p) i)))
            ((and (char=? (string-ref cn i) #\L) (fx>? n (fx+ i 2))
                  (char=? (string-ref cn (fx- n 1)) #\;))
             (cons (substring cn (fx+ i 1) (fx- n 1)) i))
            (else #f)))))
;; Class.getComponentType's NAME: one dimension off — "[[I" -> "[I",
;; "[Ljava.lang.String;" -> "java.lang.String", "[I" -> "int". #f for a non-array.
(define (hsc-component-name cn)
  (let ((arr (hsc-array-parts cn)))
    (and arr
         (if (fx>? (cdr arr) 1)
             (substring cn 1 (string-length cn))
             (car arr)))))
;; How Clojure 1.12 PRINTS an array class (Util.arrayTypeToSymbol): the innermost
;; component's name, a slash, and the dimension count — java.lang.String/1, int/2
;; — the same spelling the reader takes as an array class symbol. Past nine
;; dimensions it falls back to the JVM name, as the reference does.
(define (hsc-array-print-name cn)
  (let ((arr (hsc-array-parts cn)))
    (if (and arr (fx<=? (cdr arr) 9))
        (string-append (car arr) "/" (number->string (cdr arr)))
        cn)))

;; java.lang.Class value: (class x) / (.getClass x) return one. It renders like
;; the JVM — str/.toString -> "class <name>", pr -> "<name>", .getName -> "<name>".
;; A class token (java.util.Date) now evaluates to a Class object (not a name
;; string), so (= (class x) java.util.Date) works by jclass identity.
(define (make-class-obj name) (make-jhost "class" (vector name)))
(define-jhost-tag-pred (jclass? t) (string=? t "class"))
(define (jclass-name x) (vector-ref (jhost-state x) 0))
;; The name a class token PRESENTS — .getName, toString, print: the JVM spelling.
;; A deftype's registered name is its namespace as written (rf.def-two.R3); the
;; JVM munges the dash (rf.def_two.R3), and that is the spelling a record literal
;; must print in for the JVM's reader to find the class. Every other name is
;; already its JVM spelling (jch-munge-segments is the identity on it). Lookups
;; keep asking jclass-name: the registered name is the identity.
(define (jclass-jvm-name x) (jch-jvm-spelling (jclass-name x)))

;; Global interner: class tokens resolve to the same eq? object per name, so
;; identity, =, and defmethod table keys are stable. Called by the analyzer for
;; every class-name symbol (java.util.Date, clojure.lang.Atom) at evaluation time.
(define jolt-class-for-tbl (make-hashtable string-hash string=?))
;; Double-checked, like every other interner in the runtime. The hit path — every
;; class name after the first — is the bare hashtable-ref it always was, which
;; matters because the analyzer calls this per class-name symbol, and only a
;; first-ever intern takes the lock. The blast radius of a lost intern is smaller
;; here than for keywords: the eq-arm below compares jclass by NAME and the hash
;; arm hashes the name, so a duplicate still answers = and still keys a defmethod
;; table (new-mm-table is keyed by jolt=). It is the eq?-identity this comment
;; promises that a race would take away.
;; Canonical unmunged tag names for lazy compiled defrecord/deftype classes in
;; hyphenated namespaces (build.ss bld-emit-lazy-providers!), so an :import of
;; my_ns.types.Box at boot interns the exact same jclass token that (class b)
;; returns once my-ns.types loads, without marking the class loaded early.
(define lazy-class-canon-tbl (make-hashtable string-hash string=?))
(define (register-lazy-type-alias! munged canon)
  (jolt-with-mutex hsc-mu
    (hashtable-set! lazy-class-canon-tbl munged canon)))

(define (jolt-class-for name)
  (or (hashtable-ref jolt-class-for-tbl name #f)
      (jolt-with-mutex hsc-mu
        (or (hashtable-ref jolt-class-for-tbl name #f)
            ;; First sight of a name asks the class graph for its registered
            ;; spelling, so the JVM spelling of a deftype in a dashed namespace
            ;; (rf.def_two.R3 for rf.def-two.R3 — what resolve, :import, a class
            ;; symbol in code and Class/forName all arrive with) interns to the
            ;; ONE token the type's values report; = on tokens compares names.
            ;; A name the graph does not know is its own token: the syntactic
            ;; class model, unchanged.
            (let* ((reg (or (jch-registered-name name)
                            (hashtable-ref lazy-class-canon-tbl name #f)))
                   (canon (if (and reg (not (string=? reg name))) reg name))
                   (obj (or (hashtable-ref jolt-class-for-tbl canon #f)
                            (let ((o (make-class-obj canon)))
                              (hashtable-set! jolt-class-for-tbl canon o)
                              o))))
              (hashtable-set! jolt-class-for-tbl name obj)
              obj)))))
(def-var! "jolt.host" "jolt-class-for" jolt-class-for)

;; The class of an instance built before its type was REDEFINED (records.ss
;; jrdesc-rtag): the old class, which on the JVM is another Class object than the
;; new definition's although it has the same name. One token per retired
;; descriptor, never interned by name -- the name now belongs to the new class --
;; and marked in its state so = tells it from every other token of that name.
(define retired-class-tokens (make-weak-eq-hashtable))
(define (jolt-retired-class-token d)
  (jolt-with-mutex hsc-mu
    (or (hashtable-ref retired-class-tokens d #f)
        (let ((o (make-jhost "class" (vector (jrdesc-tag d) 'retired))))
          (hashtable-set! retired-class-tokens d o)
          o))))
(define (jclass-retired? x)
  (let ((st (jhost-state x)))
    (and (fx>? (vector-length st) 1) (eq? (vector-ref st 1) 'retired))))
;; A redefinition makes the token the name interned to so far the OLD class's,
;; as on the JVM, where a Class held before -- (def c (class x)), a defmethod
;; key -- keeps naming the class it was, and the type's name now names a new
;; one: the token is marked retired in place and filed as the old descriptor's,
;; and every name it was interned under (the tag and its JVM spelling) is dropped
;; so the next lookup mints the new class's token. The drop epoch retires the
;; per-site and (class x) caches that held it.
(set! retire-class-token-hook
  (lambda (tag old-desc)
    (jolt-with-mutex hsc-mu
      (let ((tok (hashtable-ref jolt-class-for-tbl tag #f)))
        (when (and tok (not (jclass-retired? tok))
                   (not (hashtable-ref retired-class-tokens old-desc #f)))
          (jhost-state-set! tok (vector (jrdesc-tag old-desc) 'retired))
          (hashtable-set! retired-class-tokens old-desc tok)
          (vector-for-each
            (lambda (k) (when (eq? tok (hashtable-ref jolt-class-for-tbl k #f))
                          (hashtable-delete! jolt-class-for-tbl k)))
            (hashtable-keys jolt-class-for-tbl))
          (set! jolt-class-for-drop-epoch (fx+ jolt-class-for-drop-epoch 1)))))))
;; extends? asks it of its type argument: such a class is matched by identity
;; alone, its name being the new class's
(def-var! "jolt.host" "retired-class?" (lambda (x) (and (jclass? x) (jclass-retired? x))))

;; Per-site cache for a class-name symbol: the token jolt-class-for answered,
;; with the drop epoch it answered in. The hook below bumps the epoch whenever it
;; drops a token, so the cached one is current while the epochs match. The epoch
;; is read BEFORE the lookup so a racing drop leaves an already-stale entry; the
;; pair is published whole behind a release, as jolt-instance-site does.
(define jolt-class-for-drop-epoch 0)
(define (jolt-class-for-site-make) (box #f))
(define (jolt-class-for-site site name)
  (let ((c (unbox site)))
    (if (and c (fx= (car c) jolt-class-for-drop-epoch))
        (cdr c)
        (let* ((epoch jolt-class-for-drop-epoch)
               (tok (jolt-class-for name)))
          (memory-order-release)
          (set-box! site (cons epoch tok))
          tok))))

;; (class x)'s interner: jolt-class-for keyed by the IDENTITY of the name string,
;; in front of its string-keyed table. The class-name walk answers each type
;; with the same string object every time (a literal, or a tag held by the
;; type's descriptor), so an eq? probe finds it without hashing and comparing
;; the characters -- that hash was most of what (class x) cost: 100 ns for a
;; java.io.File or a Long, 40 with this. Only (class x) asks it: the analyzer
;; and resolve hand jolt-class-for names they just built, which would only
;; churn this table. An entry carries the drop epoch it was made in, so a token
;; the hook below drops is never served from here. Ephemeron-keyed: a name's
;; own token may hold that string as its canonical name. Reads are lock-free
;; like every runtime table; inserts take their own mutex.
(define jolt-class-for-eq-tbl (make-ephemeron-eq-hashtable))
(define jolt-class-for-eq-mu (make-mutex))
(define (jolt-class-for/eq name)
  (let ((e (hashtable-ref jolt-class-for-eq-tbl name #f)))
    (if (and e (fx= (car e) jolt-class-for-drop-epoch))
        (cdr e)
        (let* ((epoch jolt-class-for-drop-epoch)
               (tok (jolt-class-for name)))
          (jolt-with-mutex jolt-class-for-eq-mu
            (hashtable-set! jolt-class-for-eq-tbl name (cons epoch tok)))
          tok))))

;; Long/TYPE and its eight siblings are the primitive CLASSES, not their names.
;; They are declared beside the rest of each wrapper's statics
;; (host-static-methods.ss), which loads before the interner exists, so they are
;; registered as the primitive's name and promoted here in one pass — one
;; declaration site, one place that knows the interner is now available.
;; Promoting them is what lets a Class method reach them at all: .isPrimitive on
;; a bare string is a field miss, and typedclojure's symbol->Class asserts its
;; result is a class?.
(for-each
  (lambda (cls)
    (let ((h (hashtable-ref class-statics-tbl cls #f)))
      (when h
        (let ((v (hashtable-ref h "TYPE" #f)))
          (when (string? v) (class-statics-replace! cls (list (cons "TYPE" (jolt-class-for v)))))))))
  '("Long" "Integer" "Short" "Byte" "Character" "Boolean" "Double" "Float" "Void"))
;; jclass-name-assignable? of two class tokens, CC and PP their names, kept by the tokens:
;; finding an answer by name hashes both names, which was most of what isa? cost, and a
;; multimethod on class asks it of every method it has. A child's row is (epoch . table by
;; parent), good while the graph's epoch is the one it was made in. Reads take no lock.
(define class-isa-rows (make-ephemeron-eq-hashtable))
(define class-isa-mu (make-mutex))
(define (class-token-isa? child parent cc pp)
  (let* ((e (hashtable-ref class-isa-rows child #f))
         (known (if (and e (fx= (car e) jch-graph-epoch)) (hashtable-ref (cdr e) parent 'ask) 'ask)))
    (if (boolean? known)
        known
        (let* ((epoch (jch-epoch))          ; read BEFORE the walk — see jch-graph-epoch
               (answer (jclass-name-assignable? pp cc)))
          (jolt-with-mutex class-isa-mu
            (let ((e (hashtable-ref class-isa-rows child #f)))
              (if (and e (fx= (car e) epoch))
                  (hashtable-set! (cdr e) parent answer)
                  (let ((row (make-ephemeron-eq-hashtable)))
                    (hashtable-set! row parent answer)
                    (hashtable-set! class-isa-rows child (cons epoch row))))))
          answer))))
;; NAME joined the graph without a new epoch (jch-register-leaf!): what its token's row
;; says was found while the graph had no such class. A row of no epoch goes in its place.
;; Reads take no lock, and an entry deleted from an eq table loses its link to the next
;; one in the bucket, which a reader may be about to follow.
(define (class-isa-forget! name)
  (let ((tok (hashtable-ref jolt-class-for-tbl name #f)))
    (when tok
      (jolt-with-mutex class-isa-mu
        (when (hashtable-ref class-isa-rows tok #f)
          (hashtable-set! class-isa-rows tok (cons -1 #f)))))))
;; A deftype registered AFTER its JVM spelling was interned — through resolve, an
;; :import, or a direct jolt-class-for call — left a token under that spelling
;; that is not the type's. Drop it, so the next lookup re-interns through the
;; graph. Runs outside the graph's mutex (class-hierarchy.ss), so the
;; hsc-mu -> jch-cache-mutex order jolt-class-for takes is never inverted.
(set! jch-class-registered-hook
  ;; both spellings the JVM-name table maps back to NAME (jch-jvm-name-add!)
  (lambda (name)
    (class-isa-forget! name)
    (for-each
     (lambda (m)
       (unless (string=? m name)
         (jolt-with-mutex hsc-mu
           (let ((tok (hashtable-ref jolt-class-for-tbl m #f)))
             (when (and tok (not (string=? (jclass-name tok) name)))
               (hashtable-delete! jolt-class-for-tbl m)
               (set! jolt-class-for-drop-epoch (fx+ jolt-class-for-drop-epoch 1)))))))
     (list (jch-munge-segments name) (jch-munge-ns-part name)))))

(define (class-key x)
  (cond ((jclass? x) (jclass-name x))
        ((string? x) x)
        (else #f)))
;; = compares jclass values by name (stable interning makes this eq?-level);
;; strings are no longer = to a jclass — class-key survives for internal
;; dispatch boundaries only (multimethod tables, catch dispatch, isa?).
;;
;; Two classes, and a class's hash, are answered by jolt=2, jolt-hash and
;; jolt-hasheq ahead of their arm walks, through these two. Before, a class
;; reached its own arm only after ~28 others: (= Long Double) cost 373 ns against the JVM's
;; 9, and (get m SomeClass) 361 ns against 18, because every library that loads
;; adds arms ahead of it. Fressian's writer looks its handler up by class for
;; every value it writes, which made class compares 70% of a datahike commit's
;; CPU.
;; Both are classes, so class-key's answer is the name: read it directly. Two
;; tokens of one name can coexist (a dropped spelling re-interned, above), so
;; the name compare stays; eq? settles the common case first.
(define (jclass-equiv=? a b)
  (or (eq? a b)
      (let ((sa (jhost-state a)) (sb (jhost-state b)))
        (and (fx=? (vector-length sa) 1) (fx=? (vector-length sb) 1)   ; neither retired
             (string=? (vector-ref sa 0) (vector-ref sb 0))))))
(register-eq-arm! (lambda (a b) (and (jclass? a) (jclass? b))) jclass-equiv=?)
;; A class hashes as its name, a retired one too: a set or map made before the type
;; was redefined has it under that hash.
(define (jclass-hash x) (string-hasheq (jclass-name x)))
(register-hash-arm! jclass? jclass-hash)
;; (jclass-compare c x) — c a class, x anything not eq? to it: what the eq arm
;; above answers for the pair, or 'walk when it does not claim it and the walk
;; must decide. A class equals another class by jclass-equiv=?, and a base scalar
;; or a procedure never. jolt=2 calls this ahead of its walk for
;; a pair with a class on either side. Fressian's handler table scans keys AND
;; handler fns with =, so class-vs-fn is its hottest pair.
(define (jclass-compare c x)
  (cond ((jclass? x) (jclass-equiv=? c x))
        ((or (procedure? x) (base-scalar? x)) #f)
        (else 'walk)))
;; The arms above stay registered, so every walk still finds them (Gambit's
;; jolt-hasheq, jolt-identity-hashed?, the image writer); jolt=2, jolt-hash and
;; jolt-hasheq just answer a class first, with the same values. Installed AFTER
;; the registrations, because from here on eq-fast-probes and hash-fast-probes
;; hold class probes, and they would refuse the very arms that define class
;; equality. Every arm registered later is checked against them.
(jolt-class-value-install! jclass? jclass-compare (make-class-obj "java.lang.Long") (make-class-obj "java.lang.String"))
;; The nine primitive classes. jolt names them exactly as the JVM does — the
;; class `long` is spelled "long" — and they are in no class graph row, so this
;; literal set is what tells them from a reference class.
(define jclass-primitive-names
  '("boolean" "byte" "char" "short" "int" "long" "float" "double" "void"))
(define (jclass-primitive? x)
  (and (member (jclass-name x) jclass-primitive-names) #t))

;; Class.isAssignableFrom over two class NAMES: can a value of class CNAME be
;; used where TNAME is wanted? A primitive class is assignable only from itself
;; (Object.isAssignableFrom(long.class) is false: the graph's isa? roots every
;; name at Object, and a primitive is no Object). Arrays are covariant, as on the
;; JVM — a String[] is an Object[] and a CharSequence[], an int[][] is an
;; Object[] and an Object — while a primitive array is only its own class.
(define (jclass-name-assignable? tname cname)
  (let ((tl (string-length tname)) (cl (string-length cname)))
    (cond ((string=? tname cname) #t)
          ((or (member tname jclass-primitive-names) (member cname jclass-primitive-names)) #f)
          ((and (fx>? cl 1) (char=? (string-ref cname 0) #\[))
           (cond ((or (string=? tname "java.lang.Object") (string=? tname "Object")
                      (string=? tname "java.lang.Cloneable") (string=? tname "java.io.Serializable"))
                  #t)
                 ((not (and (fx>? tl 1) (char=? (string-ref tname 0) #\[))) #f)
                 ;; Object[] takes every reference array: one of objects, or of arrays
                 ((string=? tname "[Ljava.lang.Object;")
                  (or (char=? (string-ref cname 1) #\L) (char=? (string-ref cname 1) #\[)))
                 ((and (char=? (string-ref tname 1) #\L) (char=? (string-ref cname 1) #\L))
                  (jch-isa? (substring cname 2 (fx- cl 1)) (substring tname 2 (fx- tl 1))))
                 ((and (char=? (string-ref tname 1) #\[) (char=? (string-ref cname 1) #\[))
                  (jclass-name-assignable? (substring tname 1 tl) (substring cname 1 cl)))
                 (else #f)))
          ((and (fx>? tl 1) (char=? (string-ref tname 0) #\[)) #f)
          (else (jch-isa? cname tname)))))

;; Class.toString says which kind it is: "interface java.util.List",
;; "class java.lang.String" — and a primitive, alone, is just its own name
;; ("long"). ONE renderer, so (str c) and (.toString c) cannot drift: they used
;; to, with str reading the graph for the interface case and the method always
;; saying "class".
(define (jclass-tostring x)
  (cond ((jclass-primitive? x) (jclass-jvm-name x))
        ((jch-interface? (jclass-name x)) (string-append "interface " (jclass-jvm-name x)))
        (else (string-append "class " (jclass-jvm-name x)))))
(register-str-render! jclass? jclass-tostring)
;; pr of an array class is its 1.12 symbol spelling (hsc-array-print-name).
(define (jclass-print-name x) (hsc-array-print-name (jclass-jvm-name x)))
(register-pr-arm! jclass? jclass-print-name)
;; print/println of a Class prints the bare name (getName), like pr — the JVM's
;; print-method for Class ignores *print-readably*. Only str is "class <name>".
(let ((prev (var-deref "clojure.core" "__print1")))
  (def-var! "clojure.core" "__print1"
    (lambda (x)
      (cond ((jclass? x) (jclass-print-name x))
            (else (jolt-invoke1 prev x))))))
;; A name split at its last $, ("java.util.Map" . "Entry"), or #f.
(define (dollar-split n)
  (let loop ((i (fx- (string-length n) 2)))
    (cond ((fx<? i 1) #f)
          ((char=? (string-ref n i) #\$) (cons (substring n 0 i) (substring n (fx+ i 1) (string-length n))))
          (else (loop (fx- i 1))))))
;; The class of a lambda, I$$Lambda (java/fi-defaults.ss), which the JVM hides.
(define (jclass-lambda? x)
  (let ((s (dollar-split (jclass-name x))))
    (and s (char=? (string-ref (car s) (fx- (string-length (car s)) 1)) #\$))))
;; The class a nested one is written in and its own name there, a number for an anonymous
;; class; #f for any other, and for what Clojure compiles: a type named A$B, a fn and a
;; reify are in no class.
(define (jclass-nesting x)
  (let ((n (jclass-jvm-name x)))
    (and (not (jch-array-class-name? n)) (not (jch-fn-class-name? n)) (not (jclass-lambda? x)) (dollar-split n))))
(define (jclass-anonymous? nesting) (and nesting (char-numeric? (string-ref (cdr nesting) 0))))
(define (jclass-package-name x)
  (let* ((n (jclass-jvm-name x)) (parts (hsc-array-parts n)) (c (if parts (car parts) n)))
    (if (member c jclass-primitive-names)
        "java.lang"
        (let loop ((i (fx- (string-length c) 1)))
          (cond ((fx<? i 0) "") ((char=? (string-ref c i) #\.) (substring c 0 i)) (else (loop (fx- i 1))))))))
(define (jclass-type-name x)
  (let* ((n (jclass-jvm-name x)) (parts (hsc-array-parts n)))
    (if parts
        (let loop ((s (car parts)) (k (cdr parts))) (if (fx=? k 0) s (loop (string-append s "[]") (fx- k 1))))
        n)))
(define (jclass-extends? x super) (and (member super (jch-direct-supers (jclass-name x))) #t))
(register-host-methods! "class"
  (list (cons "getName" (lambda (self) (jclass-jvm-name self)))
        (cons "getCanonicalName" (lambda (self) (hsc-canonical-name (jclass-jvm-name self))))
        (cons "getSimpleName" (lambda (self) (hsc-simple-name (jclass-jvm-name self))))
        (cons "getTypeName" jclass-type-name)
        (cons "getPackageName" jclass-package-name)
        (cons "getEnclosingClass" (lambda (self) (let ((in (jclass-nesting self))) (if in (jolt-class-for (car in)) jolt-nil))))
        (cons "getDeclaringClass"
              (lambda (self)
                (let ((in (jclass-nesting self)))
                  (if (and in (not (jclass-anonymous? in))) (jolt-class-for (car in)) jolt-nil))))
        (cons "isMemberClass" (lambda (self) (let ((in (jclass-nesting self))) (and in (not (jclass-anonymous? in))))))
        (cons "isAnonymousClass" (lambda (self) (jclass-anonymous? (jclass-nesting self))))
        ;; no class jolt models is one
        (cons "isLocalClass" (lambda (self) #f))
        (cons "isSynthetic" jclass-lambda?)
        (cons "isHidden" jclass-lambda?)
        (cons "isAnnotation" (lambda (self) (jclass-extends? self "java.lang.annotation.Annotation")))
        (cons "isRecord" (lambda (self) (jclass-extends? self "java.lang.Record")))
        (cons "toString" jclass-tostring)
        (cons "isArray" (lambda (self) (let ((n (jclass-name self)))
                                         (and (fx>? (string-length n) 0) (char=? (string-ref n 0) #\[)))))
        ;; Class.getComponentType: for an array class the element class — itself
        ;; an array class for a multi-dimensional one ([[I -> [I); nil otherwise.
        (cons "getComponentType" (lambda (self)
                                   (let ((c (hsc-component-name (jclass-name self))))
                                     (if c (jolt-class-for c) jolt-nil))))
        ;; Class.isInstance(o) == (instance? class o); core.logic's deftype .equals
        ;; uses (.. this getClass (isInstance o)).
        (cons "isInstance" (lambda (self o) (if (instance-check self o) #t #f)))
        ;; --- reflection over the jch graph (epic jolt-of08.3) -----------------
        ;; getSuperclass: the graph's class edge — nil for Object, for an
        ;; interface (the JVM's null), and for a name jolt knows nothing about.
        (cons "getSuperclass" (lambda (self)
                                (let ((name (jclass-name self)))
                                  (if (jch-array-class-name? name)
                                      (array-class-fact 2)
                                      (let ((s (jch-superclass name)))
                                        (if s (jolt-class-for s) jolt-nil))))))
        ;; getInterfaces: the DIRECT super-interfaces, as a Class[] (a fresh one
        ;; per call, as the JVM's is a copy).
        (cons "getInterfaces" (lambda (self)
                                (let ((name (jclass-name self)))
                                  (jolt-ref-array
                                   (if (jch-array-class-name? name)
                                       (array-class-fact 1)
                                       (map jolt-class-for
                                            (filter jch-interface? (jch-direct-supers name))))
                                   "java.lang.Class"))))
        (cons "isInterface" (lambda (self) (if (jch-interface? (jclass-name self)) #t #f)))
        (cons "isPrimitive" (lambda (self) (jclass-primitive? self)))
        ;; isAssignableFrom: the graph's isa?, JVM argument order — self is the
        ;; wanted supertype. class-key so a deftype ctor or a name string on
        ;; either side answers too.
        (cons "isAssignableFrom" (lambda (self other)
                                   (let ((ka (class-key self)) (kb (class-key other)))
                                     (if (and ka kb (jclass-name-assignable? ka kb)) #t #f))))
        ;; Class.cast: the JVM's checked narrowing — the value back when it is
        ;; already an instance, a ClassCastException otherwise. A reflective
        ;; interpreter casts every argument to its parameter type before the
        ;; call (SCI's box-arg does), and jolt reports every parameter as
        ;; Object, where the cast IS the identity. Without an arm the lookup fell
        ;; through to resolving the class by name, which raised for a name no
        ;; provider supplies (java.lang.Object) — every interpreted call failed
        ;; there before reaching the method.
        ;; null casts to anything: Class.cast(null) is null for every target
        ;; class on the JVM, and instance-check answers false for nil, so the
        ;; nil arm comes first — the failure branch would otherwise ask
        ;; (jolt-class nil) for a jhost it is not and die on the accessor.
        (cons "cast" (lambda (self o)
                       (if (or (jolt-nil? o) (instance-check self o))
                           o
                           (jolt-reflect-cast-fail o (jclass-jvm-name self)))))
        ;; getModifiers: the JVM bitmask, derived from the class graph (jolt has
        ;; no bytecode to read one out of). Modifier's predicates read it.
        (cons "getModifiers" (lambda (self) (->num (jch-modifiers (jclass-name self)))))
        ;; ---- annotations ----------------------------------------------------
        ;; jolt models no annotations: the class graph records supertypes and
        ;; modifiers, and nothing anywhere carries an annotation to report. So the
        ;; whole surface answers "none" — which is a real answer, not a gap, and
        ;; the JVM's own answer for every class that carries no annotation.
        ;;
        ;; It has to be answered HERE rather than left to the miss path, because a
        ;; Class value that does not recognise a member falls through to the
        ;; STATICS of the class it names (host-static.ss, the imported-token arm):
        ;; (.isAnnotationPresent c FunctionalInterface) became a lookup for a
        ;; static named isAnnotationPresent on java.lang.StringBuilder, which
        ;; reported "No dependency provides java.lang.StringBuilder" for a class
        ;; jolt fully supplies. SCI asks exactly this of every ^Hint it resolves —
        ;; sci.impl.reflector/maybe-fi-method, on the way to deciding whether the
        ;; hinted target is a functional interface to adapt — so a hinted instance
        ;; call inside SCI could not analyze at all (jolt#983).
        (cons "isAnnotationPresent" (lambda (self ann) #f))
        (cons "getAnnotation" (lambda (self ann) jolt-nil))
        ;; interned like every other Class token, so (identical? (.getClass String) Class)
        (cons "getClass" (lambda (self) (jolt-class-for "java.lang.Class")))))


;; What every array is besides an array, by either spelling (natives-array.ss instance?).
(define array-super-names
  '("java.io.Serializable" "Serializable" "java.lang.Cloneable" "Cloneable"
    "java.lang.Object" "Object"))
;; JVM class assignability for isa? (20-coll): true when child and parent are both
;; class values and parent.isAssignableFrom(child).
;; nil for non-class args, so isa? falls through to its hierarchy/vector logic.
(def-var! "jolt.host" "class-isa?"
  (lambda (child parent)
    (let ((cc (class-key child)) (pp (class-key parent)))
      (cond
        ;; a redefined type's old class (jolt-retired-class-token) is neither the
        ;; new class nor below it; its supers still answer
        ((and (jclass? parent) (jclass-retired? parent)) jolt-nil)
        ((and cc pp (jclass? child) (jclass-retired? child)
              (or (string=? cc pp) (string=? (hsc-last-segment cc) (hsc-last-segment pp))))
         jolt-nil)
        ((and cc pp (if (and (jclass? child) (jclass? parent))
                        (class-token-isa? child parent cc pp)
                        (jclass-name-assignable? pp cc)))
         #t)
        (else jolt-nil)))))

;; is NAME a class the host models (registered in the class graph, or a fn class)?
;; Object itself is modeled.
(define (hsc-class-known? name)
  (or (string=? name "java.lang.Object")
      (jch-known? name)
      (str-has-dollar? name)))

;; (jolt.host/class-supers name) / (jolt.host/class-ancestors name) — a jolt seq of
;; super / ancestor class-name strings (transitive, Object-rooted), or nil when
;; jolt models no hierarchy for it. class-bases is the DIRECT supers (clojure.core
;; `bases` / the class arm of `parents`). Each result element is an interned jclass
;; so (= (first (parents Long)) Number) and contains? work against class tokens.
(def-var! "jolt.host" "class-supers"
  (lambda (x)
    (let ((name (class-key x)))
      (cond ((not name) (class-arg-check x) jolt-nil)
            ((jch-array-class-name? name) (array-class-fact 0))
            (else
             (let ((as (jch-ancestors-rooted name)))
               (if (null? as) jolt-nil (list->cseq (map jolt-class-for as)))))))))
;; Every array class has the same supers (Cloneable, Serializable, Object;
;; class-hierarchy.ss jch-array-supers), so its supers seq, interface list and
;; superclass are worked out once, not per call: #(epoch supers interfaces
;; superclass), rebuilt only when the class graph has changed since.
(define array-class-facts #f)
(define (array-class-fact i)
  (let ((f array-class-facts))
    (if (and f (fx= (vector-ref f 0) jch-graph-epoch))
        (vector-ref f (fx+ i 1))
        (let* ((epoch jch-graph-epoch)
               (as (jch-ancestors-rooted "[Ljava.lang.Object;"))
               (f (vector epoch
                          (if (null? as) jolt-nil (list->cseq (map jolt-class-for as)))
                          (map jolt-class-for (filter jch-interface? jch-array-supers))
                          (jolt-class-for "java.lang.Object"))))
          (set! array-class-facts f)
          (vector-ref f (fx+ i 1))))))
(def-var! "jolt.host" "class-ancestors"
  (lambda (x)
    (let ((name (class-key x)))
      (if name
          (let ((as (jch-ancestors-rooted name)))
            (if (null? as) jolt-nil (list->cseq (map jolt-class-for as))))
          jolt-nil))))
;; The direct bases of a class as Class objects, superclass first the way the
;; JVM's `bases` orders them: a concrete class whose row names no concrete super
;; extends Object, so Object leads its list (interfaces have no superclass and
;; Object itself none at all). This is clojure.core/bases too — it answered name
;; STRINGS where supers answered Class objects, so (.getName (first (bases c)))
;; failed on every class, and typed.clojure's RClass ancestry (Class->symbol
;; over (bases cls)) with it.
(define (jolt-class-bases x)
  (let ((name (class-key x)))
    (if name
        (let* ((ds (jch-direct-supers name))
               ;; jch-superclass is "java.lang.Object" exactly for a known
               ;; concrete class with no modeled concrete super; #f for Object,
               ;; an interface, or a name jolt knows nothing about (a fn class
               ;; keeps its AFunction row and nothing else, as on the JVM).
               (ds (if (and (equal? (jch-superclass name) "java.lang.Object")
                            (not (member "java.lang.Object" ds)))
                       (cons "java.lang.Object" ds)
                       ds)))
          (if (null? ds) jolt-nil (list->cseq (map jolt-class-for ds))))
        (begin (class-arg-check x) jolt-nil))))
;; bases and supers hint their argument ^Class; nil is nil
(define (class-arg-check x)
  (unless (or (jolt-nil? x) (jclass? x) (procedure? x)) (jolt-cast-throw x "java.lang.Class")))
(def-var! "jolt.host" "class-bases" jolt-class-bases)
(def-var! "clojure.core" "bases"
  (lambda (c)
    (when (string? c) (class-arg-check c))
    (jolt-class-bases c)))
;; is X a class value — a jclass, a deftype ctor, or a name string the host
;; graph models?
(def-var! "jolt.host" "class-value?"
  (lambda (x)
    (if (jclass? x)
        #t
        (let ((n (class-key x)))
          (if (and n (hsc-class-known? n)) #t jolt-nil)))))

;; a Class OBJECT specifically ((class x) result) — narrower than class-value?,
;; which also admits modeled name strings: class?.
(def-var! "jolt.host" "class-object?" jclass?)

;; --- class-token def-vars as Class objects -----------------------------------
;; Short names (String, Long, HashMap) and FQN value-class names (java.lang.Long,
;; clojure.lang.Atom) evaluate to interned Class objects via the global interner
;; (jolt-class-for), so (= (class x) String) and (instance? Long x) work without
;; a string=class bridge. class-token-alist and class-fqn-list come from
;; host-class.ss (loaded earlier).
(for-each
  (lambda (pair) (def-var! "clojure.core" (car pair) (jolt-class-for (cdr pair))))
  class-token-alist)
(for-each
  (lambda (nm) (def-var! "clojure.core" nm (jolt-class-for nm)))
  class-fqn-list)
;; ...and the 96 auto-imports get theirs pinned to the canonical name, last, so
;; the mapping every namespace has cannot be decided by which class the graph
;; happened to enumerate first: class-token-alist is first-simple-name-wins over
;; an unordered hashtable walk, so a same-named class anywhere else in the graph
;; could otherwise take `Process` or `Package` from java.lang.
(for-each
  (lambda (n)
    (let ((fqn (jolt-default-import-canonical n)))
      (when (jch-known? fqn) (def-var! "clojure.core" n (jolt-class-for fqn)))))
  jolt-default-import-names)

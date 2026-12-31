;; lazy-shims.ss — host shims that load on first reference (#1517).
;;
;; Most of the java.util / java.lang shims under host/chez/java are part of every
;; boot: their code is placed into the heap and their top level runs, class
;; registrations and all, before the program's first form. For a class most
;; programs never name — Vector, ConcurrentSkipListMap, ProcessBuilder — that is
;; startup paid for nothing. Boot cost tracks the code the image carries (about
;; 10ms per MB of runtime source on x86_64 Linux), and the 0.8.24 window grew it
;; by 1.3MB.
;;
;; So rt.ss names such a file with (lazy-load "PATH") instead of (load "PATH").
;; In a boot that leaves the file out, what it would have registered is known
;; ahead of time — lazy-shims-index.ss, generated from the file itself by
;; tools/lazy-shims-gen.ss and held to it by `make lazyshims` — and the first reference
;; to any of it loads the file:
;;
;;   - a class it registers (a constructor, statics, an enum): lib-try-autoload!,
;;     the miss every class lookup already takes for a library provider;
;;   - a static member it adds to a class some other file registers
;;     (Runtime/getRuntime, whose Runtime is zip-file.ss's): host-static-ref's
;;     member miss;
;;   - an instance method it adds to a tag some other file owns: dispatch-miss
;;     (records-dispatch.ss), the end of every method dispatch;
;;   - a var it defines (jolt.host/json-parse-string): rt.ss var-table-miss!,
;;     which every lookup or intern of a var with no cell or only an unbound
;;     declaration takes, and which ns-cells-list asks for every listing of the
;;     var's namespace (refer, ns-publics).
;;
;; Its class-hierarchy rows (jch-register-supers!) are registered where the
;; (lazy-load …) form stands, so instance?, isa?, ancestors and Class/forName see
;; the class from the start, exactly as when the file was part of the boot.
;;
;; WHAT A LAZY FILE MAY DO is narrower than what a file in the boot may do, and
;; tools/lazy-shims-gen.ss checks it: it may not replace a member some other file
;; registered (a boot that has not loaded it would answer the old member, one that
;; has the new — behavior that depends on what ran earlier), nothing outside it
;; may name its definitions except in code that only runs once it has loaded, and
;; no other file may use its macros. A file that cannot meet that stays (load …).
;;
;; WHERE THE CODE COMES FROM when it loads:
;;   - the jolt binary: a fasl build-jolt.ss compiled from the file, in the same
;;     embedded blob as the stdlib namespaces (entry "lazy:PATH");
;;   - a source checkout (bin/jolt, the gates, build-boot): the file on disk,
;;     relative to the directory the boot ran in;
;;   - a `jolt build` program: the file inlined where the (lazy-load …) form stands
;;     when the program names something it provides (build.ss
;;     bld-lazy-shims-for-app), and nothing otherwise — a reference the build could
;;     not see then reports the class as left out, with the way to bring it in.
;;
;; JOLT_LAZY_SHIMS=eager loads each file where its form stands, as (load …) would.
;; It is how tools/lazy-shims-gen.ss reads what a file registers, and the way to rule
;; laziness out when chasing a problem in a source checkout.

;; path -> #(status deps abs-path bit) — status: pending, loading or loaded; abs-path
;; is where a source boot reads the file, #f in a built binary; bit is the unit's
;; place in lazy-shims-seen
(define lazy-shim-units (make-hashtable string-hash string=?))
(define lazy-shim-class-tbl  (make-hashtable string-hash string=?))  ; class name -> path
(define lazy-shim-static-tbl (make-hashtable string-hash string=?))  ; "Class#member" -> path
(define lazy-shim-method-tbl (make-hashtable string-hash string=?))  ; method name -> (path ...)
(define lazy-shim-tag-tbl    (make-hashtable string-hash string=?))  ; host tag -> path
(define lazy-shim-var-tbl    (make-hashtable string-hash string=?))  ; "ns/name" -> path
(define lazy-shim-var-ns-tbl (make-hashtable string-hash string=?))  ; ns -> (path ...)
(define lazy-shim-index-tbl  (make-hashtable string-hash string=?))  ; path -> its index row
;; How many declared units have not loaded, for lazy-shims-status's readers. The
;; triggers do not go by it: see lazy-shims-seen.
(define lazy-shims-pending 0)
(define lazy-shims-mu (make-mutex))

;; WHICH UNITS THIS THREAD HAS SEEN LOADED, one bit each. A trigger runs after the
;; caller's lookup missed, and the lookup took no lock: another thread's load can
;; land between the two (or, on arm64, have landed without its registry writes yet
;; being visible here). So a unit found loaded is not proof the miss was real. The
;; first time a thread finds one loaded, the trigger fences (acquire, against the
;; release before the status store) and answers "look again"; from then on this
;; thread's lookups see everything the load wrote, so a later miss is a real one
;; and the trigger answers #f. Bits only accumulate, and a thread forked later
;; inherits its parent's, which is sound: the fork orders the parent's reads before
;; the child's. When every declared unit's bit is set, a miss costs one compare.
(define lazy-shims-seen (make-thread-parameter 0))
(define lazy-shims-all 0)      ; the bits of every declared unit
(define lazy-shims-next-bit 0)
(define (lazy-shim-new-unit! status deps abs)
  (let ((b (ash 1 lazy-shims-next-bit)))
    (set! lazy-shims-next-bit (+ lazy-shims-next-bit 1))
    (set! lazy-shims-all (logior lazy-shims-all b))
    (vector status deps abs b)))
(define (lazy-shims-all-seen?) (= (lazy-shims-seen) lazy-shims-all))
;; #t the first time this thread sees U loaded, #f after
(define (lazy-shim-first-sight! u)
  (let ((b (vector-ref u 3)) (seen (lazy-shims-seen)))
    (and (zero? (logand seen b))
         (begin (lazy-shims-seen (logior seen b)) #t))))

(define (lazy-shims-eager?)
  (let ((v (getenv "JOLT_LAZY_SHIMS"))) (and v (string=? v "eager"))))

(define lazy-shim-order '())   ; declared paths, newest first
;; The index rows, one per file: (PATH (deps P ...) (classes C ...)
;; (statics (C M) ...) (methods M ...) (tags T ...) (supers (C S ...) ...)). Applied before
;; the first (lazy-load …); a row for a file no form declares is inert.
(define (lazy-shims-index! rows)
  (for-each
    (lambda (row)
      (let ((path (car row)))
        (hashtable-set! lazy-shim-index-tbl path row)
        (for-each (lambda (c) (hashtable-set! lazy-shim-class-tbl c path))
                  (lazy-shim-row-field row 'classes))
        (for-each (lambda (cm) (hashtable-set! lazy-shim-static-tbl (string-append (car cm) "#" (cadr cm)) path))
                  (lazy-shim-row-field row 'statics))
        (for-each (lambda (m)
                    (hashtable-update! lazy-shim-method-tbl m (lambda (ps) (append ps (list path))) '()))
                  (lazy-shim-row-field row 'methods))
        (for-each (lambda (t) (hashtable-set! lazy-shim-tag-tbl t path))
                  (lazy-shim-row-field row 'tags))
        (for-each (lambda (v)
                    (hashtable-set! lazy-shim-var-tbl v path)
                    (hashtable-update! lazy-shim-var-ns-tbl (lazy-shim-var-ns v)
                                       (lambda (ps) (if (member path ps) ps (append ps (list path))))
                                       '()))
                  (lazy-shim-row-field row 'vars))))
    rows)
  (when (and (fx> (hashtable-size lazy-shim-var-tbl) 0) (not lazy-shims-var-hooked?))
    (set! lazy-shims-var-hooked? #t)
    (add-var-table-miss-hook!
      (lambda (ns k)
        (and (var-table-lazy-shim-autoload?)
             (if k (lazy-shims-var! k) (begin (lazy-shims-ns! ns) #f)))))
    (add-var-table-unbound-miss-hook!
      (lambda (ns k)
        (and (var-table-lazy-shim-autoload?) k (lazy-shims-var! k))))))
;; "ns/name" -> "ns": a namespace name has no slash, a var name may ("clojure.core//")
(define (lazy-shim-var-ns k)
  (let loop ((i 0))
    (cond ((= i (string-length k)) k)
          ((char=? (string-ref k i) #\/) (substring k 0 i))
          (else (loop (+ i 1))))))
(define lazy-shims-var-hooked? #f)
(define (lazy-shim-row-field row key)
  (let ((f (assq key (cdr row)))) (if f (cdr f) '())))

;; (lazy-load PATH): rt.ss's form for a file that loads on first reference.
;; (lazy-load PATH 'built): the same in a built binary (build.ss
;; bld-emit-lazy-load!), which reads the file from its embedded fasls or not at
;; all — never from a directory that happens to hold a jolt checkout.
(define (lazy-load path . built)
  (let ((row (hashtable-ref lazy-shim-index-tbl path #f)))
    (cond
      ((and (lazy-shims-eager?) (null? built))
       (load path)
       (set! lazy-shim-order (cons path lazy-shim-order))
       (hashtable-set! lazy-shim-units path (lazy-shim-new-unit! 'loaded '() path)))
      ((not row)
       ;; declared lazy but missing from the index: the index is stale, and a file
       ;; nothing can trigger would simply never load. Load it here instead, and
       ;; say so — `make lazyshims` is the fix.
       (fprintf (current-error-port)
                "jolt: ~a is declared lazy-load but is not in lazy-shims-index.ss; ~a (regenerate it: chez --script tools/lazy-shims-gen.ss)\n"
                path (if (null? built) "loading it at boot" "nothing can load it"))
       (when (null? built) (load path))
       (hashtable-set! lazy-shim-units path (lazy-shim-new-unit! 'loaded '() path)))
      (else
       ;; its place in the class graph, now, as when it was part of the boot
       (for-each (lambda (r) (jch-register-supers! (car r) (cdr r)))
                 (lazy-shim-row-field row 'supers))
       (unless (hashtable-ref lazy-shim-units path #f)
         (set! lazy-shim-order (cons path lazy-shim-order))
         (hashtable-set! lazy-shim-units path
                         (lazy-shim-new-unit! 'pending (lazy-shim-row-field row 'deps)
                                              (and (null? built) (string-append (current-directory) "/" path))))
         (set! lazy-shims-pending (fx+ lazy-shims-pending 1)))))))

;; A `jolt build` program carries a file it needs inlined where its form stood;
;; the build follows the inlined text with this.
(define (lazy-shim-inlined! path)
  (let ((u (hashtable-ref lazy-shim-units path #f)))
    (cond
      ((not u) (hashtable-set! lazy-shim-units path (lazy-shim-new-unit! 'loaded '() path)))
      ((eq? (vector-ref u 0) 'pending)
       (vector-set! u 0 'loaded)
       (set! lazy-shims-pending (fx- lazy-shims-pending 1))))))

;; Load PATH's unit (its deps first). #t when the caller should look again: the
;; unit was not loaded when asked and is now — by this call, or by another thread
;; this one waited for — or this is the thread's first sight of it loaded (see
;; lazy-shims-seen). #f when this thread has seen it loaded before (a second miss
;; is a real one), it is loading on this thread (a trigger from inside its own top
;; level), or it is not a unit at all. A unit whose code this binary does not carry
;; raises, naming what wanted it: NoClassDefFoundError, or with KIND 'forname the
;; ClassNotFoundException the JVM's reflective lookups raise for a missing class.
(define (lazy-shim-load! path wanted . kind)
  (let ((u (hashtable-ref lazy-shim-units path #f)))
    (and u
         (if (eq? (vector-ref u 0) 'loaded)
             ;; read without the lock: the fence orders the status read before
             ;; the caller's next lookup, pairing with the release before the store
             (begin (memory-order-acquire) (lazy-shim-first-sight! u))
             ;; pending, or loading: another thread's load holds the mutex until it
             ;; is done, so taking it waits for that load; this thread's own (a
             ;; trigger from inside the file's top level) re-enters the recursive
             ;; mutex and finds it still loading
             (jolt-with-mutex lazy-shims-mu
               (when (eq? (vector-ref u 0) 'pending)
                 (vector-set! u 0 'loading)
                 (for-each (lambda (d) (apply lazy-shim-load! d wanted kind)) (vector-ref u 1))
                 (let ((ok #f))
                   (dynamic-wind
                     (lambda () #f)
                     (lambda ()
                       (unless (eq? (lazy-shim-load-code! path (vector-ref u 2) wanted kind) 'absent)
                         (set! ok #t)))
                     (lambda ()
                       (if ok
                           (begin
                             ;; everything the file registered, visible before the
                             ;; status a lock-free reader goes by
                             (memory-order-release)
                             (vector-set! u 0 'loaded)
                             (set! lazy-shims-pending (fx- lazy-shims-pending 1)))
                           ;; a load that raised, or an 'optional one of a file the
                           ;; program does not carry, leaves it pending: the next
                           ;; reference tries again and reports the same way
                           (vector-set! u 0 'pending))))))
               (and (eq? (vector-ref u 0) 'loaded)
                    (begin (lazy-shim-first-sight! u) #t)))))))

;; DEFINITIONS FIRST. A load publishes as it goes: each registration a file's top
;; level makes (a constructor, a method table, statics) is visible to every
;; thread the moment it is made, and a thread that HITS it takes no trigger --
;; only a miss waits for the loading thread (lazy-shim-load!). So a registered
;; closure must never name a definition the file has not reached yet: four
;; threads spawning at once found ProcessBuilder's "start" registered while
;; another was still loading process.ss, and called proc-pb-start before its
;; define had run ("variable proc-pb-start is not bound", burinc/jolt#24). The
;; files keep their definitions next to what registers them; every load runs the
;; definition forms first, in order, then everything else, in order. That is
;; sound because no definition's value depends on a registration made above it,
;; which test/chez/lazy-hoist-test.ss (make lazyshims) checks of every lazy file.
(define lazy-shim-definition-heads
  '(define define-syntax define-record-type define-values define-ftype
    define-condition-type define-enumeration))
(define (lazy-shim-definition? f)
  (and (pair? f) (memq (car f) lazy-shim-definition-heads) #t))
(define (lazy-shim-hoist forms)
  (append (filter lazy-shim-definition? forms)
          (filter (lambda (f) (not (lazy-shim-definition? f))) forms)))
(define (lazy-shim-read-forms path)
  (call-with-input-file path
    (lambda (p)
      (let loop ((acc '()))
        (let ((f (read p)))
          (if (eof-object? f) (reverse acc) (loop (cons f acc))))))))
(define (lazy-shim-hoisted-forms path) (lazy-shim-hoist (lazy-shim-read-forms path)))

(define (lazy-shim-load-code! path abs wanted kind)
  ;; io.ss's reader of the embedded fasl blob, resolved at the call: this file
  ;; loads before io.ss does. The embedded fasl was compiled from the hoisted
  ;; forms (build-jolt.ss); a source file is hoisted here.
  (let ((bv (let ((fetch (sa-baked-global 'jolt-embedded-fasl)))
              (and fetch (fetch (string-append "lazy:" path))))))
    (cond
      (bv (load-compiled-from-port (open-bytevector-input-port bv)))
      ((and abs (file-exists? abs))
       (for-each (lambda (f) (eval f)) (lazy-shim-hoisted-forms abs)))
      (else (lazy-shim-absent! path wanted kind)))))

;; A class the JVM cannot find at run time raises NoClassDefFoundError where code
;; was compiled against it (a constructor, a static call) and ClassNotFoundException
;; where it was looked up by name (Class/forName) — an Exception, which is what
;; feature detection's (catch Exception _ fallback) expects. KIND 'optional (a
;; namespace listing) answers 'absent instead: the program lists what it carries.
(define (lazy-shim-absent! path wanted kind)
  (if (memq 'optional kind) 'absent (lazy-shim-absent-raise! path wanted kind)))
(define (lazy-shim-absent-raise! path wanted kind)
  (throw-jvm (if (memq 'forname kind) 'ClassNotFoundException 'NoClassDefFoundError)
    (string-append
      (if wanted (string-append wanted ": ") "")
      "its host shim " path " is not in this program. jolt build links a host shim "
      "only when the program's source names one of its classes or members; one named "
      "only at run time (a computed Class/forName, a method found by reflection) needs "
      "a reference the build can see, such as an :import of the class.")))

;; ---- the triggers ----------------------------------------------------------------
;; Each answers #t when it loaded something, so the caller looks again.

;; A class name, resolved the way the registries resolve one (lookup-class): as
;; given, then by its simple name where that is this class's.
(define (lazy-shim-class-path name)
  (and (string? name)
       (or (hashtable-ref lazy-shim-class-tbl name #f)
           (let ((short (lazy-shim-short-name name)))
             (and short (hashtable-ref lazy-shim-class-tbl short #f))))))
(define (lazy-shim-short-name name)
  (let ((short (short-class-name name)))
    (and (not (string=? short name)) (short-name-stands-for? short name) short)))
(define (lazy-shims-class! name)
  (and (not (lazy-shims-all-seen?))
       (let ((p (lazy-shim-class-path name)))
         (and p (lazy-shim-load! p name)))))
;; The same for a lookup by name (Class/forName, RT/classForName): a class whose
;; shim this program does not carry is a ClassNotFoundException.
(define (lazy-shims-class-for-name! name)
  (and (not (lazy-shims-all-seen?))
       (let ((p (lazy-shim-class-path name)))
         (and p (lazy-shim-load! p name 'forname)))))

;; Class/member, for a member a lazy file adds to a class it does not register.
(define (lazy-shims-static! class member)
  (and (not (lazy-shims-all-seen?))
       (or (lazy-shims-class! class)
           (let ((p (or (hashtable-ref lazy-shim-static-tbl (string-append class "#" member) #f)
                        (let ((short (lazy-shim-short-name class)))
                          (and short
                               (hashtable-ref lazy-shim-static-tbl (string-append short "#" member) #f))))))
             (and p (lazy-shim-load! p (string-append class "/" member)))))))

;; Every static that lazy files add to CLASS, for reflection, which lists them all.
(define (lazy-shims-statics! class)
  (unless (lazy-shims-all-seen?)
    (let ((names (list class (or (lazy-shim-short-name class) class))))
      (vector-for-each
        (lambda (path)
          (when (exists (lambda (cm) (member (car cm) names))
                        (lazy-shim-row-field (hashtable-ref lazy-shim-index-tbl path #f) 'statics))
            (lazy-shim-load! path class)))
        (hashtable-keys lazy-shim-index-tbl)))))

;; An instance method a lazy file adds to a tag another file owns. Every unit
;; that adds a member of that name loads: the miss does not say which tag asked.
(define (lazy-shims-method! name)
  (and (not (lazy-shims-all-seen?))
       (let loop ((ps (hashtable-ref lazy-shim-method-tbl name '())) (any #f))
         (if (null? ps)
             any
             (loop (cdr ps) (or (lazy-shim-load! (car ps) (string-append "." name)) any))))))

;; A host object of a tag only a lazy file makes, arriving some other way than
;; through that file: an image read (state-image.ss), whose objects are rebuilt
;; from their tag and state with no constructor run. The file's read checks and
;; methods must be there before the object is.
(define (lazy-shims-var! k)
  (and (not (lazy-shims-all-seen?))
       (let ((p (hashtable-ref lazy-shim-var-tbl k #f)))
         (and p (lazy-shim-load! p k)))))
;; A listing of NS's vars (rt.ss ns-cells-list: refer, ns-publics, ns-interns)
;; loads every lazy file that defines one there.
(define (lazy-shims-ns! ns)
  (unless (lazy-shims-all-seen?)
    ;; 'optional: a file a built program left out holds no var it can list
    (for-each (lambda (p) (lazy-shim-load! p ns 'optional))
              (hashtable-ref lazy-shim-var-ns-tbl ns '()))))

(define (lazy-shims-tag! tag)
  (and (not (lazy-shims-all-seen?))
       (let ((p (hashtable-ref lazy-shim-tag-tbl tag #f)))
         (and p (lazy-shim-load! p tag)))))

;; Does a lazy file provide NAME, spelled exactly so? Asked where the answer
;; matters before anything is loaded: runtime-provides-class? (a library's claim on a class the runtime
;; provides is dropped) and host-class-registered? (the analyzer's "is this a
;; class"). A loaded file's classes are in the registries themselves.
(define (lazy-shims-provides? name)
  (and (string? name) (hashtable-ref lazy-shim-class-tbl name #f) #t))

;; For tests and tools: the declared units and their status.
(define (lazy-shims-status)
  (let-values (((ks vs) (hashtable-entries lazy-shim-units)))
    (list-sort (lambda (a b) (string<? (car a) (car b)))
               (map (lambda (k v) (cons k (vector-ref v 0))) (vector->list ks) (vector->list vs)))))
(define (lazy-shims-load-all!)
  (for-each (lambda (p) (lazy-shim-load! p #f)) (reverse lazy-shim-order)))

;; The compiler's signature lookup (records-interop.ss) loads the shim a class
;; it asks about comes from, as any other first reference to the class does.
(set! method-sigs-load-class! (lambda (cls) (lazy-shims-class! cls)))

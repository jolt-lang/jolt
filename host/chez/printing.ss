;; readable printer + output seams — the __pr-str1 / __write / __with-out-str
;; host seams the overlay's pr-str/pr/prn/print/println/*-str family is built on
;; (jolt-core/clojure/core/20-coll.clj).
;;
;; jolt-pr-str (rt.ss) is STR-style: strings render raw. pr-str needs READABLE
;; (pr) style: strings quoted+escaped at every nesting level. This adds the
;; readable renderer; it mirrors jolt-pr-str but quotes strings and recurses into
;; itself, delegating scalars (nil/bool/number/keyword/symbol/char/regex) to
;; jolt-pr-str (already readable for those). The canonical ORDERED printer is
;; still future work — unordered colls render in HAMT order, compared via `=`.

;; inner string escape (no surrounding quotes): " \ newline tab return backspace formfeed.
(define (jolt-str-escape s)
  ;; most strings need nothing escaped: answer them as they are after one scan,
  ;; and build a copy only from the first character that does
  (let ((n (string-length s)))
    (let scan ((i 0))
      (cond ((fx=? i n) s)
            ((str-escape-for (string-ref s i)) (str-escape-from s i n))
            (else (scan (fx+ i 1)))))))
(define (str-escape-for c)
  (case c
    ((#\") "\\\"") ((#\\) "\\\\") ((#\newline) "\\n") ((#\tab) "\\t")
    ((#\return) "\\r") ((#\backspace) "\\b") ((#\page) "\\f")
    (else #f)))
(define (str-escape-from s start n)
  (let ((p (open-output-string)))
    (put-string p (substring s 0 start))
    (let loop ((i start))
      (if (fx=? i n)
          (get-output-string p)
          (let* ((c (string-ref s i)) (e (str-escape-for c)))
            (if e (put-string p e) (write-char c p))
            (loop (fx+ i 1)))))))

;; A host shim registers a type's readable rendering via register-pr-readable-arm!,
;; or register-pr-arm! for types whose str and readable forms match (most host types:
;; inst, uuid, record, var, …). Disjoint types, checked before the base cases.
(define jolt-pr-readable-arms '())
(define (register-pr-readable-arm! pred render)
  (pr-arm-reject-fast-type! 'register-pr-readable-arm! pred)
  (set! jolt-pr-readable-arms (cons (cons pred render) jolt-pr-readable-arms)))
(define (register-pr-arm! pred render)
  (register-pr-str-arm! pred render)
  (register-pr-readable-arm! pred render))
;; An arm can also say how to WRITE its value to a port (pr-to!, below): pred ->
;; (lambda (port x) ...), used in place of the arm's string renderer when the arm
;; walk lands on pred, so the contents of a lazy seq or an atom stream like any
;; collection's instead of being built into a string first.
(define pr-stream-arms '())
(define (register-pr-stream-arm! pred write!)
  (set! pr-stream-arms (cons (cons pred write!) pr-stream-arms)))

;; An IDeref value prints as the JVM's print-tagged-object over deref-as-map:
;; #object[cls 0xHASH {:status :ready, :val v}], the value printed the way the
;; enclosing pr or print prints. state answers (status . val), status one of
;; "ready", "pending" or "failed".
;;
;; One port takes the whole of a chain of them (an atom holding an atom …): each
;; level writes its prefix, the next level, then its suffix, so the text is built
;; once rather than copied at every level.
;;
;; A value that holds itself, directly or through collections and other IDeref
;; values, recurses forever, and the JVM raises StackOverflowError for it. Here
;; the stack limit is sized from the heap, so the heap would fill first; instead
;; the nesting is checked for a cycle as it goes, with Brent's method: vreg 14
;; holds #(saved depth power) for this thread's innermost IDeref being printed.
;; Each level compares itself with saved, and when its depth reaches power it
;; becomes saved and power doubles. Printing walks one path at a time and takes
;; the same step from the same value, so a cycle on that path repeats and meets
;; saved within about twice its length; a value seen again by eq? is the only
;; trigger, so a deep chain without a cycle never raises, and the check is one
;; comparison and three words a level. The state is restored in a masked
;; winder, so a throw or an interrupt cannot leave a stale saved value behind.
(define jolt-vreg-deref-printing 14)   ; #(saved depth power), or 0 outside a print
(define deref-print-arms '())
(define (deref-print-state x)
  (let loop ((as deref-print-arms))
    (cond ((null? as) #f)
          (((caar as) x) (cdar as))
          (else (loop (cdr as))))))
(define (display-to port s) (display s port))
(define (deref-print-to! port x state readable?)
  (let* ((st (virtual-register jolt-vreg-deref-printing))
         (saved (if (vector? st) (vector-ref st 0) #f))
         (depth (if (vector? st) (fx+ (vector-ref st 1) 1) 1))
         (power (if (vector? st) (vector-ref st 2) 1))
         (next (if (fx=? depth power)
                   (vector x depth (fx* power 2))
                   (vector saved depth power)))
         (lv (jolt-locks-held)))
    (when (eq? x saved)
      (jolt-throw (jolt-host-throwable "java.lang.StackOverflowError" jolt-nil)))
    (jolt-locks-enter!)
    (dynamic-wind
      (lambda () (set-virtual-register! jolt-vreg-deref-printing next))
      (jolt-masked-body (lambda () (deref-print-body! port x state readable?)))
      (jolt-masked-after lv (set-virtual-register! jolt-vreg-deref-printing st)))))
;; The {:status … :val …} part is a map print-method prints, so it is one more
;; *print-level* (# past the level, the value one deeper) and takes
;; *print-length* over its two entries.
(define (deref-print-body! port x state readable?)
  (let ((sv (state x)))
    (display-to port "#object[")
    (display-to port (jolt-class-label x))
    (display-to port " 0x")
    (display-to port (jolt-identity-hex x))
    (display-to port " ")
    (if (jolt-print-hash?)
        (display-to port "#")
        (with-deeper-print
          (let ((lim (jolt-print-length)))
            (display-to port "{")
            (if (and lim (<= lim 0))
                (display-to port "...")
                (begin
                  (display-to port ":status")
                  (display-to port " ")
                  (display-to port (string-append ":" (car sv)))
                  (display-to port ", ")
                  (if (and lim (<= lim 1))
                      (display-to port "...")
                      (begin
                        (display-to port ":val")
                        (display-to port " ")
                        (let* ((v (cdr sv))
                               (user (and readable? pr-user-method-write (pr-user-method-write v port)))
                               (inner (and (not user) (deref-print-state v))))
                          (cond (user)
                                (inner (deref-print-to! port v inner readable?))
                                (readable? (pr-to! port v))
                                (else (display-to port (jolt-pr-str v)))))))))
            (display-to port "}"))))
    (display-to port "]")))
(define (register-deref-print! pred state)
  (define (form readable?)
    (lambda (x)
      (let ((port (open-output-string)))
        (deref-print-to! port x state readable?)
        (get-output-string port))))
  (set! deref-print-arms (cons (cons pred state) deref-print-arms))
  (register-pr-str-arm! pred (form #f))
  (register-pr-readable-arm! pred (form #t))
  (register-pr-stream-arm! pred (lambda (port x) (deref-print-to! port x state #t)))
  ;; str is toString, which an IDeref does not override: Class@hash, the value
  ;; never visited
  (register-str-render! pred
    (lambda (x) (string-append (jolt-class-label x) "@" (jolt-identity-hex x)))))
(register-deref-print! jolt-atom? (lambda (a) (cons "ready" (jolt-atom-val a))))
;; inside a transaction a ref prints its in-transaction value
(register-deref-print! jolt-ref? (lambda (r) (cons "ready" (txn-read r))))
;; reduced's box is a clojure.lang.Reduced, an IDeref like the rest
(register-deref-print! jolt-reduced? (lambda (r) (cons "ready" (jolt-reduced-val r))))

;; A user's (defmethod print-method T …) IS the printer for T, as on the JVM — it
;; outranks every built-in rendering, including an arm a library registered for
;; its own host class. So the user method is consulted BEFORE the arm list rather
;; than being one more entry in it (where whichever arm was registered last won).
;; The java layer installs this: resolving the method needs (class x), which is
;; its concern. It returns the rendered string, or #f when there is no method.
(define pr-user-method-render #f)
(define (set-pr-user-method-render! f) (set! pr-user-method-render f))

;; *print-namespace-maps* shared-ns detector: returns the namespace string when
;; the map is non-empty, the var is true, every key is a namespace-qualified
;; keyword, and they all share the same (non-nil) namespace. Otherwise #f.
;; resolved once — see pr-readably-cell (rt.ss) for why the cached cell is safe
(define ns-maps-cell #f)
;; the namespace of a qualified ident -- keyword OR symbol -- else #f
(define (pr-ident-ns k)
  (let ((n (cond ((keyword? k) (keyword-t-ns k))
                 ((symbol-t? k) (symbol-t-ns k))
                 (else #f))))
    (and (string? n) (not (string=? n "")) n)))
(define (pr-ns-maps?)
  (unless ns-maps-cell
    (set! ns-maps-cell (jolt-var "clojure.core" "*print-namespace-maps*")))
  (jolt-truthy? (jolt-var-get ns-maps-cell)))
(define (pr-ns-maps-shared-ns pairs)
  ;; clojure.core/lift-ns: every key a qualified ident of one namespace
  (and (pair? pairs)
       (pr-ns-maps?)
       (let ((ns (pr-ident-ns (caar pairs))))
         (and ns
              (let all-ns? ((rest (cdr pairs)))
                (if (null? rest)
                    ns   ;; all keys checked → return the shared namespace
                    (let ((n (pr-ident-ns (caar rest))))
                      (and n (string=? n ns) (all-ns? (cdr rest))))))))))
;; lift-ns over a seq of entries: as clojure.core's, it walks nothing unless
;; *print-namespace-maps* is on and stops at the first key that cannot share a
;; namespace, so an infinite seq of unqualified keys still prints to
;; *print-length*
(define (pr-seq-shared-ns s)
  (and (not (jolt-nil? s))
       (pr-ns-maps?)
       (let ((ns (pr-ident-ns (jolt-nth (seq-first s) 0))))
         (and ns
              (let all-ns? ((s (seq-step s)))
                (if (jolt-nil? s)
                    ns
                    (let ((n (pr-ident-ns (jolt-nth (seq-first s) 0))))
                      (and n (string=? n ns) (all-ns? (seq-step s))))))))))
;; lift-ns's strip-ns: the key without its namespace, keeping its kind
(define (pr-strip-ns k)
  (if (keyword? k) (keyword #f (keyword-t-name k)) (jolt-symbol #f (symbol-t-name k))))

(define (jolt-pr-readable-base x)
  (cond
    ;; *print-readably* nil makes pr print a string like print does — bare, no
    ;; quotes or escapes — at every nesting level. Chars already honored it
    ;; (jolt-char->string); strings were escaping unconditionally. The print
    ;; family's override (jolt-pr-readable?, rt.ss) is checked before the var,
    ;; so its per-value path skips this lookup entirely.
    ((string? x)
     (if (jolt-pr-readable?)
         (string-append "\"" (jolt-str-escape x) "\"")
         x))
    ;; pr renders the infinities / NaN in READABLE form (##Inf reads back), unlike
    ;; str's "Infinity"/"-Infinity"/"NaN". Applies at every nesting level.
    ((and (flonum? x) (fl= x +inf.0)) "##Inf")
    ((and (flonum? x) (fl= x -inf.0)) "##-Inf")
    ((and (flonum? x) (not (fl= x x))) "##NaN")
    ;; pr of an exact integer outside long range carries the BigInt N suffix
    ;; ((pr-str 12345678901234567890) => "12345678901234567890N"); str doesn't.
    ((jolt-bigint-print? x) (string-append (number->string x) "N"))
    ;; transients print as a cold tagged type (print-method routes this through a
    ;; multimethod; the readable fallback renders it directly).
    ;; forward refs to transients.ss (loaded later) — resolved at call time.
    ((jolt-transient? x)
     (case (jolt-transient-shape x)
       ((vec) "#<transient vector>") ((set) "#<transient set>") (else "#<transient map>")))
    ((pvec? x) (if (jolt-print-hash?) "#"
                   (with-deeper-print
                     (string-append "[" (jolt-str-join (jolt-limited-vec-strs x jolt-pr-readable)) "]"))))
    ((pset? x) (if (jolt-print-hash?) "#"
                   (with-deeper-print
                     (string-append "#{" (jolt-str-join (jolt-limited-list-strs
                       (pset-fold x (lambda (e a) (cons (jolt-pr-readable e) a)) '()))) "}"))))
    ((pmap? x)
     (if (jolt-print-hash?) "#"
         (with-deeper-print
           (let* ((pairs (pmap-fold x (lambda (k v a) (cons (cons k v) a)) '()))
                  (ns (pr-ns-maps-shared-ns pairs)))
             (if ns
                 ;; #:ns{:key val, …} — emit name-only keys in sorted order
                 (string-append "#:" ns "{"
                                (jolt-str-join-comma
                                 (jolt-limited-list-strs
                                  (map (lambda (pr)
                                         (string-append (jolt-pr-readable (pr-strip-ns (car pr)))
                                                        " " (jolt-pr-readable (cdr pr))))
                                       pairs)))
                                "}")
                 ;; standard {k v, …}
                 (string-append "{"
                                (jolt-str-join-comma
                                 (jolt-limited-list-strs
                                  (map (lambda (pr)
                                         (string-append (jolt-pr-readable (car pr)) " "
                                                        (jolt-pr-readable (cdr pr))))
                                       pairs)))
                                "}"))))))
    ((empty-list-t? x) (if (jolt-print-hash?) "#" "()"))
    ((cseq? x) (if (jolt-print-hash?) "#"
                   (with-deeper-print
                     (string-append "(" (jolt-str-join (jolt-limited-seq-strs x jolt-pr-readable)) ")"))))
    ;; Defer to the str-side printer, whose arms and base cases these share —
    ;; passing readable? so that if it reaches the #object[…] fallback the content
    ;; is QUOTED, which is the (pr x) vs (print x) difference on the JVM.
    (else (jolt-pr-str/readable x #t))))
;; A user print-method still outranks everything, including for a fast-path type —
;; (defmethod print-method String …) is legal on the JVM — so the fast path skips
;; only the arm walk, never the user-method check.
(define (jolt-pr-readable-dispatch x)
  (or (and pr-user-method-render (pr-user-method-render x))
      (if (pr-fast-type? x)
          (jolt-pr-readable-base x)
          (pr-own-string x))))
;; pr-own-to!'s text as a string. A value whose arm renders a string -- a host
;; object's #object form, a File, a UUID -- hands that string back as it is; only
;; a collection, or an arm that streams, is written through a port. Opening a port
;; and copying out of it cost a host object about 0.1 us, a quarter of its print.
(define (pr-own-string x)
  (let loop ((as (print-arms-for 1 jolt-pr-readable-arms x)))
    (cond ((null? as)
           (cond ((or (pvec? x) (pmap? x) (pset? x) (cseq? x)) (pr-to-string pr-base-to! x))
                 ;; what jolt-pr-readable-base's own cond ends in for a host
                 ;; object or a record, without walking it
                 ((or (number? x) (string? x) (jolt-transient? x) (empty-list-t? x))
                  (jolt-pr-readable-base x))
                 (else (jolt-pr-str/readable x #t))))
          (((caar as) x)
           (let ((s (assq (caar as) pr-stream-arms)))
             (if s (pr-to-string (cdr s) x) ((cdar as) x))))
          (else (loop (cdr as))))))
(define (pr-to-string write! x)
  (let ((p (open-output-string)))
    (write! p x)
    (get-output-string p)))

;; --- the streaming readable printer --------------------------------------------
;; pr writes as it walks, the way core_print.clj does: print-method writes each
;; piece to the Writer it is handed, and pr-str is pr over a StringWriter. So a
;; value printed to a file or a socket never exists whole as a string -- what is
;; held is the path from the root to the value being written -- and pr-str is one
;; string port filled once instead of every level's text copied into its parent's.
;;
;; pr-to! is jolt-pr-readable written to the textual port p, piece for piece the
;; same text: *print-meta*, a user print-method (handed the Writer behind p, mid
;; stream, as on the JVM), then jolt's own rendering. The collections stream here;
;; a value a host arm renders is written as the arm's string, except the arms
;; that register a streaming form (a lazy seq, an atom), whose contents stream.
;;
;; pr-user-method-write is the java layer's hook (io-streams.ss): it prints x to p
;; through x's user print-method and answers #t, or answers #f when x has none.
(define pr-user-method-write #f)
(define (set-pr-user-method-write! f) (set! pr-user-method-write f))

;; *print-meta* is written by the built-in printers (core_print's print-meta
;; call in each IMeta method), so a user print-method that takes x over writes
;; no ^meta: it replaced the method that would have.
;;
;; Under *print-dup* every value goes through the print-dup multimethod instead,
;; as pr-on sends it on the JVM: pr-dup-write is the java layer's hook that hands
;; x to print-dup with the Writer behind p (io-streams.ss), and the thread's
;; print-dup slot says a print is under way. A print-dup method that hands its
;; value to print-method lands back here for the elements.
(define pr-dup-write #f)
(define (set-pr-dup-write! f) (set! pr-dup-write f))
(define-syntax pr-dup-mode?
  (syntax-rules () ((_) (eq? (virtual-register jolt-vreg-print-dup) #t))))
(define (pr-to! p x)
  (cond ((pr-dup-mode?) (pr-dup-write x p))
        ((and pr-user-method-write (pr-user-method-write x p)))
        (else (pr-builtin-to! p x))))
;; x's print-method: the user's, else the built-in. print-method's :default
;; prints its own value through this, never back to print-dup.
(define (pr-plain-to! p x)
  (unless (and pr-user-method-write (pr-user-method-write x p))
    (pr-builtin-to! p x)))
(define (pr-dispatch-to! p x)
  (cond ((pr-dup-mode?) (pr-dup-write x p))
        ((and pr-user-method-write (pr-user-method-write x p)))
        (else (pr-own-to! p x))))

;; Run thunk with the thread's print-dup slot set to on (#t or #f), restored
;; after. Under print-dup a string or a char prints readably whatever
;; *print-readably* says (core_print.clj's (or *print-dup* *print-readably*)), so
;; the readably override (rt.ss) is set with it, and unset again when a print
;; inside leaves print-dup. Both restores are masked at their far edge
;; (locks.ss), so an interrupt cannot leave the thread in either mode.
(define (call-in-print-dup-mode on thunk)
  (let ((prev (virtual-register jolt-vreg-print-dup))
        (prev-readably (virtual-register jolt-vreg-print-readably))
        (lv (jolt-locks-held)))
    (jolt-locks-enter!)
    (dynamic-wind
      (lambda ()
        (set-virtual-register! jolt-vreg-print-dup on)
        (set-virtual-register! jolt-vreg-print-readably (if on #t 0)))
      (jolt-masked-body thunk)
      (jolt-masked-after lv
        (begin (set-virtual-register! jolt-vreg-print-dup prev)
               (set-virtual-register! jolt-vreg-print-readably prev-readably))))))
;; body with the slot matching on, the usual case (no print-dup anywhere) costing
;; one comparison and no closure
(define-syntax with-print-dup-mode
  (syntax-rules ()
    ((_ on body ...)
     (let ((on? on))
       (if (eq? on? (pr-dup-mode?))
           (begin body ...)
           (call-in-print-dup-mode on? (lambda () body ...)))))))
;; jolt's own rendering of x to p, the user method for x itself not consulted
;; (the values inside x still go through pr-to! and so still reach theirs)
(define (pr-own-to! p x)
  (if (pr-fast-type? x)
      (pr-scalar-to! p x)
      (let loop ((as (print-arms-for 1 jolt-pr-readable-arms x)))
        (cond ((null? as) (pr-base-to! p x))
              (((caar as) x)
               (let ((s (assq (caar as) pr-stream-arms)))
                 (if s ((cdr s) p x) (put-string p ((cdar as) x)))))
              (else (loop (cdr as)))))))
(define (pr-scalar-to! p x)
  (if (string? x)
      (if (jolt-pr-readable?)
          (begin (put-string p "\"") (put-string p (jolt-str-escape x)) (put-string p "\""))
          (put-string p x))
      (put-string p (jolt-pr-readable-base x))))
;; *print-length*: the element count written so far is past the limit
(define-syntax pr-past-limit?
  (syntax-rules () ((_ lim i) (and lim (fx>=? i lim)))))
(define (pr-base-to! p x)
  (cond
    ((pvec? x)
     (if (jolt-print-hash?)
         (put-string p "#")
         (with-deeper-print
           (put-string p "[")
           (let ((len (pvec-count x)) (lim (jolt-print-length)))
             (let loop ((i 0))
               (cond ((fx>=? i len))
                     ((pr-past-limit? lim i)
                      (unless (fx=? i 0) (put-string p " "))
                      (put-string p "..."))
                     (else (unless (fx=? i 0) (put-string p " "))
                           (pr-to! p (pvec-nth-d x i jolt-nil))
                           (loop (fx+ i 1))))))
           (put-string p "]"))))
    ((pset? x)
     (if (jolt-print-hash?)
         (put-string p "#")
         (with-deeper-print
           (put-string p "#{")
           (let ((lim (jolt-print-length)) (i 0))
             (pr-pmap-for-each (pset-m x)
               (lambda (k v)
                 (cond ((not i))
                       ((pr-past-limit? lim i)
                        (unless (fx=? i 0) (put-string p " "))
                        (put-string p "...")
                        (set! i #f))
                       (else (unless (fx=? i 0) (put-string p " "))
                             (pr-to! p k)
                             (set! i (fx+ i 1)))))))
           (put-string p "}"))))
    ((pmap? x)
     (if (jolt-print-hash?)
         (put-string p "#")
         (with-deeper-print
           (let ((ns (pr-ns-maps-shared-ns-of x))
                 (lim (jolt-print-length))
                 (i 0))
             (put-string p (if ns (string-append "#:" ns "{") "{"))
             (pr-pmap-for-each x
               (lambda (k v)
                 (cond ((not i))
                       ((pr-past-limit? lim i)
                        (unless (fx=? i 0) (put-string p ", "))
                        (put-string p "...")
                        (set! i #f))
                       (else (unless (fx=? i 0) (put-string p ", "))
                             (pr-to! p (if ns (pr-strip-ns k) k))
                             (put-string p " ")
                             (pr-to! p v)
                             (set! i (fx+ i 1))))))
             (put-string p "}")))))
    ((empty-list-t? x)
     (if (jolt-print-hash?)
         (put-string p "#")
         (begin (put-string p "(") (put-string p ")"))))
    ((cseq? x)
     (if (jolt-print-hash?)
         (put-string p "#")
         (with-deeper-print
           (put-string p "(")
           (pr-seq-body-to! p x)
           (put-string p ")"))))
    (else (put-string p (jolt-pr-readable-base x)))))
;; A map's entries in iteration order -- the order pmap-fold's cons-accumulation
;; reconstructs (collections.ss): an array map front to back, a hash map's trie
;; ascending with a collision bucket's list in order.
(define (pr-pmap-for-each m proc)
  (let ((root (pmap-root m)))
    (if (hnode? root)
        (pr-node-for-each root proc)
        (let ((n (vector-length root)))
          (let loop ((i 0))
            (when (fx<? i n)
              (proc (vector-ref root i) (vector-ref root (fx+ i 1)))
              (loop (fx+ i 2))))))))
(define (pr-node-for-each node proc)
  (node-fold-fwd node (lambda (k v acc) (proc k v) acc) #f))
;; pr-ns-maps-shared-ns over the map itself, without collecting its entries
(define (pr-ns-maps-shared-ns-of m)
  (and (fx>? (pmap-cnt m) 0)
       (pr-ns-maps?)
       (let ((ns (pmap-fold m
                   (lambda (k v a)
                     (and a
                          (let ((n (cond ((keyword? k) (keyword-t-ns k))
                                         ((symbol-t? k) (symbol-t-ns k))
                                         (else #f))))
                            (and (string? n) (not (string=? n ""))
                                 (or (eq? a #t) (string=? a n))
                                 n))))
                   #t)))
         (and (string? ns) ns))))

;; *print-meta* support. The var is def'd after this file loads, so capture its
;; cell lazily; jolt-var-get (patched by dyn-binding.ss) honors a `binding`.
(define pr-meta-cell #f)
;; core_print.clj's print-meta writes metadata under *print-meta* only while
;; printing readably: print, println and str leave it out.
(define (pr-print-meta?)
  (unless pr-meta-cell (set! pr-meta-cell (jolt-var "clojure.core" "*print-meta*")))
  (and (jolt-truthy? (jolt-var-get pr-meta-cell))
       (jolt-pr-readable?)))
;; asked first: most of what a collection holds takes no metadata, and *print-meta*
;; is a bound var in every program (dyn-binding.ss jolt-with-entry-vars)
(define (pr-metaless? x)
  (or (fixnum? x) (string? x) (keyword? x) (flonum? x) (boolean? x) (char? x) (jolt-nil? x)))
;; The streaming printer's: print-meta writes metadata under *print-dup* too. A
;; print under *print-dup* only ever streams (io-streams.ss), so the string
;; renderer above keeps the one test.
(define (pr-stream-meta? x)
  (and (not (pr-metaless? x)) (or (pr-dup-mode?) (pr-print-meta?))))
;; print-meta's text for m: a lone truthy :tag prints as the tag (^String x),
;; anything else as the map
(define pr-tag-kw (keyword #f "tag"))
(define (pr-meta-shown m)
  (if (fx=? (jolt-count m) 1)
      (let ((t (jolt-get m pr-tag-kw jolt-nil)))
        (if (jolt-truthy? t) t m))
      m))
(define (pr-meta-to! p m)
  (put-string p "^") (pr-dispatch-to! p (pr-meta-shown m)) (put-string p " "))
;; The metadata to print before x, or jolt-nil. A var prints as #'ns/name (its
;; {:ns :name} is derived, not user metadata) and a procedure is opaque — skip both.
;; Empty metadata prints nothing, as print-meta's (pos? (count m)) has it.
(define (pr-user-meta x)
  (if (or (var-cell? x) (procedure? x))
      jolt-nil
      (let ((m (jolt-meta x)))
        (if (or (jolt-nil? m) (fx=? 0 (jolt-count m))) jolt-nil m))))

;; ^meta only on the built-in path, as pr-to! above
(define (jolt-pr-readable x)
  (cond ((and (not (pr-metaless? x)) (pr-print-meta?))
         (let ((m (pr-user-meta x)))
           (if (jolt-nil? m)
               (jolt-pr-readable-dispatch x)
               (or (and pr-user-method-render (pr-user-method-render x))
                   (string-append "^" (jolt-pr-readable-dispatch (pr-meta-shown m)) " "
                                  (if (pr-fast-type? x) (jolt-pr-readable-base x) (pr-own-string x)))))))
        ;; a collection is written into one port rather than built level by
        ;; level; a scalar's or a host object's text is one string already
        (else (jolt-pr-readable-dispatch x))))

;; What the JVM's built-in print-method for x's type writes: its metadata under
;; *print-meta*, then x rendered by jolt's own printer. The built-in methods
;; (methods print-method) hands out write through this, so a user method that
;; borrows one for its own type -- (defmethod print-method IPersistentMap ...)
;; calling the saved original -- does not come back to itself.
(define (pr-builtin-to! p x)
  (if (pr-stream-meta? x)
      (let ((m (pr-user-meta x)))
        (unless (jolt-nil? m) (pr-meta-to! p m))
        (pr-own-to! p x))
      (pr-own-to! p x)))

;; What the JVM's built-in collection methods write: each prints the value in its
;; KEY's shape, over (seq x), whatever x is. IPersistentVector's writes a queue or
;; a list as [...], ISeq's writes a vector as (...), IPersistentMap's writes a
;; record's entries as {...}. shape is one of 'vec 'seq 'set 'map. A value already
;; of that shape prints through pr-builtin-to!, the same text by jolt's own
;; printer; anything else is walked here as core_print.clj's print-sequential and
;; print-map walk it, *print-length*, *print-level* and lift-ns included.
(define (pr-shape-native? shape x)
  (case shape
    ((vec) (pvec? x))
    ((seq) (or (cseq? x) (empty-list-t? x) (jolt-lazyseq? x)))
    ((set) (pset? x))
    (else (pmap? x))))
(define (pr-shape-to! shape p x)
  (if (pr-shape-native? shape x)
      (pr-builtin-to! p x)
      (begin
        (when (pr-stream-meta? x)
          (let ((m (pr-user-meta x)))
            (unless (jolt-nil? m) (pr-meta-to! p m))))
        (if (jolt-print-hash?)
            (put-string p "#")
            (with-deeper-print
              (if (eq? shape 'map)
                  (pr-entries-to! p (jolt-seq x))
                  (pr-elements-to! p (jolt-seq x)
                                   (case shape ((vec) "[") ((seq) "(") (else "#{"))
                                   (case shape ((vec) "]") ((seq) ")") (else "}")))))))))
(define (pr-seq-body-to! p s)
  (let ((lim (jolt-print-length)))
    (let loop ((s s) (i 0))
      (cond ((jolt-nil? s))
            ((pr-past-limit? lim i)
             (unless (fx=? i 0) (put-string p " "))
             (put-string p "..."))
            (else (unless (fx=? i 0) (put-string p " "))
                  (pr-to! p (seq-first s))
                  (loop (seq-step s) (fx+ i 1)))))))
(define (pr-elements-to! p s open close)
  (put-string p open)
  (pr-seq-body-to! p s)
  (put-string p close))
;; print-map over a seq of entries (or [k v] pairs). lift-ns has to see every
;; key before the opening brace when it can lift, so the seq is walked twice;
;; neither walk outruns what the JVM's would.
(define (pr-entries-to!* p s lift-ns?)
  (let ((ns (and lift-ns? (pr-seq-shared-ns s)))
        (lim (jolt-print-length)))
    (put-string p (if ns (string-append "#:" ns "{") "{"))
    (let loop ((s s) (i 0))
      (cond ((jolt-nil? s))
            ((pr-past-limit? lim i)
             (unless (fx=? i 0) (put-string p ", "))
             (put-string p "..."))
            (else (let ((e (seq-first s)))
                    (unless (fx=? i 0) (put-string p ", "))
                    (let ((k (jolt-nth e 0)))
                      (pr-to! p (if ns (pr-strip-ns k) k)))
                    (put-string p " ")
                    (pr-to! p (jolt-nth e 1))
                    (loop (seq-step s) (fx+ i 1))))))
    (put-string p "}")))
(define (pr-entries-to! p s) (pr-entries-to!* p s #t))
;; Stream a Scheme list of elements or entries with *print-length*.
(define (pr-list-elements-to! p xs open close)
  (put-string p open)
  (let ((lim (jolt-print-length)))
    (let loop ((xs xs) (i 0))
      (cond ((null? xs))
            ((pr-past-limit? lim i)
             (unless (fx=? i 0) (put-string p " "))
             (put-string p "..."))
            (else (unless (fx=? i 0) (put-string p " "))
                  (pr-to! p (car xs))
                  (loop (cdr xs) (fx+ i 1))))))
  (put-string p close))
(define (pr-list-entries-to! p xs key-of val-of)
  (put-string p "{")
  (let ((lim (jolt-print-length)))
    (let loop ((xs xs) (i 0))
      (cond ((null? xs))
            ((pr-past-limit? lim i)
             (unless (fx=? i 0) (put-string p ", "))
             (put-string p "..."))
            (else (unless (fx=? i 0) (put-string p ", "))
                  (pr-to! p (key-of (car xs)))
                  (put-string p " ")
                  (pr-to! p (val-of (car xs)))
                  (loop (cdr xs) (fx+ i 1))))))
  (put-string p "}"))

;; __pr-str1: render ONE value readably (the overlay's pr-str joins these).
(define (jolt-pr-str1 x) (jolt-pr-readable x))

;; The value `jolt -e` echoes, and what the unit gate compares against. READABLE,
;; like Clojure's REPL, which prints with pr: a result reads back as the value it
;; names, so a nested string keeps its quotes, a char keeps its \c syntax, and a
;; host object prints #object[cls "content"]. This used to go through
;; jolt-final-str, the str-style renderer, which printed ["hi" \c 1] as [hi \c 1].
;; nil still renders as the empty string, so `-e` of a side-effecting form prints
;; nothing — which is what `clojure -M -e nil` does too.
(define (jolt-repl-str x) (if (jolt-nil? x) "" (jolt-pr-readable x)))

;; __write: push a string to output. Normally this goes to the current Chez port
;; (so __with-out-str's redirect captures it). When clojure.pprint is active it
;; installs __pprint-write-hook; jolt-write then offers each string to the hook,
;; which routes it column-aware into a clojure.pprint pretty-writer if *out* is
;; bound to one (returns truthy) and otherwise declines (returns nil) so the
;; string falls through to the port. This is the JVM behaviour where core print
;; honours *out*; jolt only needs it for the pretty-printer.
(define jolt-pprint-write-hook jolt-nil)
;; suppressed while __with-out-str captures output to a string port: there the
;; redirect, not *out*, defines where text goes (pr-str / print-str rely on it).
(define jolt-pprint-hook-suppressed (make-thread-parameter #f))
(define out-cell #f)
;; What a write to the plain output port puts out. A surrogate unit (values.ss
;; jsurr) printed on its own is half a character ((print (char 0xD83D)), or
;; print over the elements of a char[] of units). The port has nowhere to hold
;; it, so a host with a pairing sink installs one here (host-static-classes.ss
;; sink-text, keyed by the port as (.write *out* ...) is) that waits for the low
;; half. Without one, a unit is U+FFFD, what finished jolt text holds for it.
(define jolt-port-text (lambda (key p) (if (jsurr? p) jolt-replacement-string p)))
(define (set-jolt-port-text! f) (set! jolt-port-text f))
;; How many sinks hold a high unit waiting for its low one (the pairing sink
;; keeps it, host-static-classes.ss). 0 is the "nothing waits anywhere" test, so
;; a plain string write is a fixnum compare and the port, nothing more.
(define sink-pending-live 0)
(define-syntax port-text
  (syntax-rules ()
    ((_ s*) (let ((s s*))
              (if (and (string? s) (fx=? sink-pending-live 0))
                  s
                  (jolt-port-text (current-output-port) s))))))
;; A with-out-str capture is a port-writer whose state is #(port cap): PORT is the
;; capture's string port, the current Chez port of the thread that opened it, and
;; CAP is #(remote-box pending-box port). Only that thread ever puts into the
;; string port. Another thread the *out* binding was conveyed to (a future, an agent, a
;; pmap or executor worker, a fiber on another carrier) cannot share it — a Chez
;; string port is not thread-safe, and concurrent puts corrupt it — so it writes
;; through the REMOTE port instead: unbuffered, each put pushed onto PENDING with
;; a CAS. The owner moves pending text into the string port before its own next
;; write and before the capture is read, so a write that happened before (a
;; deref'd future's print) comes out before what the owner prints after it, and
;; the owner's own writes stay a plain string-port put.
(define (make-capture port) (vector (box #f) (box '()) port))
(define (capture-push! cap s)
  (let ((b (vector-ref cap 1)))
    (let loop ()
      (let ((old (unbox b)))
        (unless (sa-box-cas! b old (cons s old)) (loop))))))
(define (capture-drain! cap port)
  (let ((b (vector-ref cap 1)))
    (let loop ()
      (let ((old (unbox b)))
        (cond ((null? old) (void))
              ((sa-box-cas! b old '())
               (for-each (lambda (s) (display s port)) (reverse old)))
              (else (loop)))))))
(define (capture-remote-port cap)
  (let ((b (vector-ref cap 0)))
    (or (unbox b)
        (let ((p (or (sa-make-output-port "with-out-str"
                       (lambda (c) (capture-push! cap (string c)))
                       (lambda (s start count) (capture-push! cap (substring s start (fx+ start count))) count)
                       void void void)
                     ;; a host with no handler ports (CONTRACT.txt) shares the
                     ;; string port itself: sequential writes still land, only
                     ;; truly concurrent ones are unprotected there
                     (vector-ref cap 2))))
          ;; two threads racing here make one port each; the first CAS wins and
          ;; both use that one
          (if (sa-box-cas! b #f p) p (unbox b))))))
;; The port a port-writer's state resolves to on THIS thread (host-static-classes.ss
;; port-writer-port handles the symbolic ones): a capture's string port on its own
;; thread, with pending text moved in first, its remote port anywhere else.
(define (capture-writer-port st)
  (let ((p (vector-ref st 0)) (cap (vector-ref st 1)))
    (if (eq? p (current-output-port))
        (begin (capture-drain! cap p) p)
        (capture-remote-port cap))))
;; A port-writer whose text goes to this thread's current Chez port, so `display`
;; reaches it directly: the root *out* ('out, resolved live) and a capture on the
;; thread that opened it. A capture seen from any other thread goes through the
;; writer's own write, which resolves the remote port.
(define-syntax out-port-writer?
  (syntax-rules ()
    ((_ w*) (let ((w w*))
              (and (string=? (jhost-tag w) "port-writer")
                   (let* ((st (jhost-state w)) (p (vector-ref st 0)))
                     (or (eq? p 'out)
                         (and (eq? p (current-output-port))
                              (fx> (vector-length st) 1)
                              (begin (capture-drain! (vector-ref st 1) p) #t)))))))))
(define (jolt-write s)
  (cond ((and (not (jolt-nil? jolt-pprint-write-hook))
              (not (jolt-pprint-hook-suppressed))
              (jolt-truthy? (jolt-invoke jolt-pprint-write-hook s)))
         jolt-nil)
        ;; *out* rebound to a real writer: write through it, like the JVM's
        ;; (.write *out* s). Any value that carries a write method qualifies — a
        ;; host writer (StringWriter, PrintWriter) OR a deftype/reify/proxy one,
        ;; which is why this tests for a write METHOD rather than for jhost:
        ;; keying on the representation silently skipped every reify Writer.
        ;; The default port-writer over stdout keeps the fast port path below.
        ;; resolved once — see pr-readably-cell (rt.ss). var-cell-deref, NOT
        ;; var-cell-root: *out* is what with-out-str rebinds, so the read has to
        ;; stay on the binding stack.
        ((let ((w (begin
                    (unless out-cell
                      (set! out-cell (jolt-var "clojure.core" "*out*")))
                    (var-cell-deref out-cell))))
           (and (or (iface-method w "write" #f)
                    (and (jhost? w) (not (out-port-writer? w))))
                w))
         => (lambda (w) (record-method-dispatch w "write" (jolt-list s)) jolt-nil))
        (else (display (port-text s)) jolt-nil)))
;; (.append *out* x) — what the reference's print family uses for the space
;; between arguments, the newline, and a printed character, so a Writer under
;; *out* sees those as appends, separately from each value's write. X is a char or
;; a string. Routed exactly like jolt-write; a writer with no append method of
;; its own gets write, which is what java.io.Writer.append's default does.
;; A surrogate unit ((char 0xD83D)) goes to a host writer as itself, for
;; it to pair with its partner, and to the port through jolt-port-text. A port's
;; waiting half is keyed by the port itself (what (.write *out* ...) keys by too),
;; so the capture of a with-out-str and stdout never pair with each other.
(define (jolt-append x)
  (let ((s (if (char? x) (string x) x)))
    (cond ((and (not (jolt-nil? jolt-pprint-write-hook))
                (not (jolt-pprint-hook-suppressed))
                (jolt-truthy? (jolt-invoke jolt-pprint-write-hook
                                           (if (jsurr? s) jolt-replacement-string s))))
           jolt-nil)
          ((let ((w (begin
                      (unless out-cell
                        (set! out-cell (jolt-var "clojure.core" "*out*")))
                      (var-cell-deref out-cell))))
             (and (or (iface-method w "write" #f)
                      (and (jhost? w) (not (out-port-writer? w))))
                  w))
           => (lambda (w)
                (if (if (jhost? w)
                        (host-method-ref (jhost-tag w) "append")
                        (iface-method w "append" #f))
                    (record-method-dispatch w "append" (jolt-list x))
                    (record-method-dispatch w "write"
                                            (jolt-list (if (and (jsurr? s) (not (jhost? w)))
                                                           jolt-replacement-string
                                                           s))))
                jolt-nil))
          (else (display (port-text s)) jolt-nil))))
(def-var! "clojure.core" "__set-pprint-write-hook!"
  (lambda (f) (set! jolt-pprint-write-hook f) jolt-nil))
;; clojure.pprint wraps its writing in this so core print routes into the active
;; pretty-writer even under an outer with-out-str (which sets suppressed). A
;; pr-str/print-str nested inside then re-suppresses, so its capture still works.
(def-var! "clojure.core" "__with-pprint-routing"
  (lambda (thunk)
    (parameterize ((jolt-pprint-hook-suppressed #f)) (jolt-invoke thunk))))

;; __with-out-str: run a jolt thunk with output captured to a string, and return
;; the captured text.
;;
;; Two redirects have to agree here. with-output-to-string moves the CHEZ port,
;; which catches everything that reaches `display`; jolt-write separately honours
;; *out* when it holds a real writer. Redirecting only the port leaves an OUTER
;; (binding [*out* some-writer] …) in force, and jolt-write then sends the text to
;; that writer instead of the capture:
;;   (binding [*out* sw] (with-out-str (print "x")))  ; JVM: "x", sw empty
;; So push a *out* binding of our own: a port-writer over the capture port
;; itself. Both mechanisms then point at the capture.
;;
;; The binding names the PORT, not 'out (the root's live (current-output-port)):
;; binding conveyance carries *out* to a future, agent, pmap or executor task, and
;; (current-output-port) there is that worker thread's own port — stdout, or for a
;; pool thread forked inside an earlier capture, that capture's dead port.
;;   (with-out-str @(future (print "X")))  ; JVM: "X" every time, not just once
;;
;; Pushing a real binding rather than suppressing the *out* branch outright is
;; what keeps an INNER rebinding working: (with-out-str (binding [*out* sw] …))
;; pushes over this frame and still wins, exactly as on the JVM. The binding stack
;; lives in dyn-binding.ss, loaded after this file — resolved at call time.
(define (jolt-with-out-str thunk)
  (with-output-to-string
    (lambda ()
      (let ((cell (var-cell-lookup "clojure.core" "*out*"))
            (cap (make-capture (current-output-port))))
        ;; masked at its edges (jolt-wind*, locks.ss): an interrupt's escape
        ;; before the pop left *out* bound to this dead string port.
        ;; The push is the SETUP, run once, as `binding` does (dyn-binding.ss).
        ;; As the before-thunk it ran again every time a preempted or parked
        ;; fiber re-entered this extent, stacking a second capture frame over
        ;; whatever the body had bound: a (binding [*out* w] ...) inside the
        ;; capture lost w at the fiber's next quantum, and cl-format's ~S, which
        ;; prints under a binding of its own, wrote into the outer capture.
        (jolt-wind*
          (lambda () #f)
          (when cell
            (jolt-push-thread-bindings
              (jolt-hash-map cell (make-jhost "port-writer"
                                              (vector (current-output-port) cap)))))
          (lambda () (parameterize ((jolt-pprint-hook-suppressed #t)) (jolt-invoke thunk)))
          ;; a high unit still waiting for its low one ends the capture as the
          ;; lone half it is (U+FFFD) rather than staying pending for a port
          ;; that is gone, whichever way the body leaves
          ;; what other threads wrote and the owner has not moved in yet goes in
          ;; before the capture is read
          (begin (capture-drain! cap (current-output-port))
                 (unless (fx=? sink-pending-live 0)
                   (display (jolt-port-text (current-output-port) "")))
                 (when cell (jolt-pop-thread-bindings))))))))

;; __eprint / __eprintf: stderr seams. Flush each write — like the JVM's
;; auto-flushing System.err — so a long-running process (a server that never
;; returns from -main) shows its log lines instead of leaving them in a buffer
;; that only drains at exit.
(define (jolt-eprint s)
  (display s (current-error-port))
  (flush-output-port (current-error-port))
  jolt-nil)
(define (jolt-eprintf fmt . args)
  (apply fprintf (current-error-port) fmt args)
  (flush-output-port (current-error-port))
  jolt-nil)

;; pr / print / print-method's write of ONE value: to *out* (pr, print) or to
;; a Writer (print-method's :default). This is the portable form, the value
;; rendered and written as one string; the java layer replaces all three with
;; ones that print straight into the Writer (io-streams.ss).
(def-var! "clojure.core" "__pr-out" (lambda (x) (jolt-write (jolt-pr-str1 x))))
(def-var! "clojure.core" "__print-out" (lambda (x) (jolt-write (jolt-print-one x))))
(def-var! "clojure.core" "__pr-to"
  (lambda (x w) (record-method-dispatch w "write" (jolt-list (jolt-pr-str1 x))) jolt-nil))
(def-var! "clojure.core" "__pr-str1" jolt-pr-str1)
(def-var! "clojure.core" "__write" jolt-write)
(def-var! "clojure.core" "__append" jolt-append)
(def-var! "clojure.core" "__with-out-str" jolt-with-out-str)
(def-var! "clojure.core" "__eprint" jolt-eprint)
(def-var! "clojure.core" "__eprintf" jolt-eprintf)

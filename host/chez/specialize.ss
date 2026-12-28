;; specialize.ss -- runtime specialization of hot protocol call sites (#1861).
;;
;; A protocol call on a record goes through its receiver's dispatch vector
;; (protocols.ss, rt.ss jrdesc-vtable-ref) and then calls the impl it finds. The
;; JVM inlines a monomorphic interface call behind a class check; jolt pays for
;; the call, and the impl checks its receiver again. tools.reader reads each
;; char through three of these in a row.
;;
;; So `jolt run` code counts calls instead. The back end numbers every protocol
;; site of a top-level fn literal (jolt.passes.inline number-psites) and gives
;; it a counter box (backend_scheme psite-ticked); every 1024th call through the
;; dispatch vector samples the impl and the receiver's descriptor here, against
;; the literal that holds the site -- its OWNER, named by its fn registry name
;; (fn-form-registry.ss). Once a site's last samples agree, the owner is
;; recompiled from its registered source with that impl's body copied into the
;; site behind a guard (jolt.passes.inline specialize-sites; the compile is in
;; compile-eval.ss), and the new procedure replaces the owner's in each dispatch
;; vector that held it.
;;
;; The guard is the dispatch the site makes anyway: the var still holds the
;; protocol fn, the receiver's descriptor is the one sampled, and its dispatch
;; vector still holds the sampled impl. Each holds or the site makes its call,
;; so a redefined type (a new descriptor), method (a new impl in the vector) or
;; var (another fn) takes the call. The recompiled owner is equivalent to the
;; one it replaces, so it goes where that one was and nowhere else; a vector
;; that no longer holds the old one (the method was redefined meanwhile) keeps
;; what it has.
;;
;; The specialized code counts too, under the same owner, so a site inside a
;; copied body ("2/0") can be inlined by the next recompile, and a guard that
;; keeps failing is sampled at its fallback call. An owner is recompiled at most
;; spec-max-gens times. JOLT_SPECIALIZE=0 turns the sampling off;
;; JOLT_SPEC_DEBUG=1 reports what is specialized and why one is not.
;;
;; Chez only, like the fn registry it reads: Gambit, which shares
;; compile-eval.ss, never loads this file, so the recompile lives here too and
;; reaches the compiler (compile-eval.ss, host-contract.ss, both loaded after
;; this) only when it runs.

(define spec-on (not (equal? (getenv "JOLT_SPECIALIZE") "0")))
(define spec-debug? (equal? (getenv "JOLT_SPEC_DEBUG") "1"))
(define (set-specialize-flag! on) (set! spec-on on))
;; samples that must agree before a site is specialized, and how many each site
;; keeps
(define spec-samples-to-trip 4)
(define spec-samples-kept 8)
(define spec-max-gens 4)
;; samples one site's box takes before it retires: a site its owner's
;; recompiles have not specialized by then is polymorphic, or its owner cannot
;; be recompiled, and counting on would only cost every call
(define spec-site-max-samples 64)

;; The per-call half, inlined at each site: count down, and sample on every
;; 1024th call. The box is the site's alone; a lost update between threads only
;; moves a sample. A retired site's box holds #f and the site only reads it:
;; once a site has had its chances (spec-site-max-samples), or the
;; specializer is off, it stops writing a line every thread calling it shares.
(define-syntax jolt-psite-tick!
  (syntax-rules ()
    ((_ b0 f d)
     (let* ((b b0) (n0 (unbox b)))
       (when n0
         (let ((n (sa-ufx- n0 1)))
           (set-box! b n)
           (when (sa-ufx=? 0 (sa-ufxand n 1023)) (jolt-psite-sample! b f d))))))))

;; box -> #(owner path samples). Weak: a box lives as long as the code holding it.
;; Under a lock of its own, never held across anything else: code loading on
;; one thread makes boxes while another may be in a recompile.
(define psite-info (make-weak-eq-hashtable))
(define psite-mu (make-mutex))
;; owner name -> spec-owner
(define spec-owners (make-hashtable string-hash string=?))
;; One specialization at a time, and never one inside another: the compile runs
;; user macros, which can reach a sampling site.
(define spec-mu (make-mutex))
(define spec-busy #f)

(define-record-type spec-owner
  (fields
    ;; path -> list of (impl . desc), newest first
    (immutable profile)
    ;; recompiles installed so far
    (mutable gens)
    ;; the procedure the dispatch vectors hold for it now, #f until the first
    (mutable current)
    ;; 'open, or 'done once it cannot or need not be recompiled again
    (mutable state)
    ;; path -> (impl . desc) the installed code inlined there
    (mutable spliced)
    ;; samples taken since that code was installed. A site it inlined samples
    ;; only from its fallback, so this stays 0 while every guard holds.
    (mutable since))
  (nongenerative jolt-spec-owner-v1))

(define (spec-owner-of owner)
  (or (hashtable-ref spec-owners owner #f)
      (let ((o (make-spec-owner (make-hashtable string-hash string=?) 0 #f 'open
                                (make-hashtable string-hash string=?) 0)))
        (hashtable-set! spec-owners owner o)
        o)))

(define (jolt-psite-make owner path)
  (let ((b (box 0)))
    (jolt-with-mutex psite-mu (hashtable-set! psite-info b (vector owner path 0)))
    b))

;; The specializer's constants -- a sampled descriptor, an impl -- by index, for
;; the guards a recompile emits ((jolt-spec-const N), hoisted into the owner's
;; pool when it loads).
(define spec-consts (make-vector 64 #f))
(define spec-const-count 0)
(define spec-const-index (make-eq-hashtable))
(define (spec-const-id! x)
  (or (hashtable-ref spec-const-index x #f)
      (let ((i spec-const-count))
        (when (fx= i (vector-length spec-consts))
          (let ((v (make-vector (fx* 2 i) #f)))
            (do ((j 0 (fx+ j 1))) ((fx= j i)) (vector-set! v j (vector-ref spec-consts j)))
            (set! spec-consts v)))
        (vector-set! spec-consts i x)
        (set! spec-const-count (fx+ i 1))
        (hashtable-set! spec-const-index x i)
        i)))
(define (jolt-spec-const i) (vector-ref spec-consts i))

;; A recompiled procedure -> the owner it was compiled for, so a caller that
;; samples it inlines its owner's source.
(define spec-proc-owner (make-weak-eq-hashtable))
(define (spec-impl-owner f)
  (or (hashtable-ref spec-proc-owner f #f) (jolt-proc-registry-name f)))
;; The version of impl F the dispatch vectors hold now: a sample may predate the
;; recompile of F's owner, which replaced F where it was installed.
(define (spec-current-impl f)
  (let* ((y (spec-impl-owner f))
         (o (and y (hashtable-ref spec-owners y #f))))
    (or (and o (spec-owner-current o)) f)))

(define (spec-log fmt . args)
  (when spec-debug?
    (apply fprintf (current-error-port) (string-append "spec: " fmt "\n") args)))

(define (spec-take l n)
  (if (or (null? l) (fx= n 0)) '() (cons (car l) (spec-take (cdr l) (fx- n 1)))))

;; The (impl . desc) a site's samples agree on, newest MIN of them, else #f.
(define (spec-agreed samples min)
  (and (fx>= (length samples) min)
       (let ((s (car samples)))
         (and (let loop ((l (cdr (spec-take samples min))))
                (or (null? l)
                    (and (eq? (caar l) (car s)) (eq? (cdar l) (cdr s)) (loop (cdr l)))))
              s))))

(define (jolt-psite-sample! b f d)
  (if (not spec-on)
      (set-box! b #f)
      (when (and (not spec-busy) (jolt-lock! spec-mu #f))
        (dynamic-wind
          void
          (lambda () (unless spec-busy (spec-sample! b f d)))
          (lambda () (jolt-unlock! spec-mu))))))

;; Under spec-mu.
(define (spec-sample! b f d)
          (let ((info (jolt-with-mutex psite-mu (hashtable-ref psite-info b #f))))
            (when info
              (let ((owner (vector-ref info 0)) (path (vector-ref info 1))
                    (k (fx+ 1 (vector-ref info 2))))
                (vector-set! info 2 k)
                (let ((o (spec-owner-of owner)))
                  (when (or (fx>= k spec-site-max-samples) (not (eq? (spec-owner-state o) 'open)))
                    (set-box! b #f))
                  (when (eq? (spec-owner-state o) 'open)
                    (let ((l (cons (cons f d)
                                   (spec-take (hashtable-ref (spec-owner-profile o) path '())
                                              (fx- spec-samples-kept 1)))))
                      (hashtable-set! (spec-owner-profile o) path l)
                      (spec-owner-since-set! o (fx+ 1 (spec-owner-since o)))
                      (let ((s (spec-agreed l spec-samples-to-trip))
                            (done (hashtable-ref (spec-owner-spliced o) path #f)))
                        (when (and s (not (and done (eq? (car done) (car s)) (eq? (cdr done) (cdr s)))))
                          (set! spec-busy #t)
                          (dynamic-wind
                            void
                            (lambda () (spec-run! owner o))
                            (lambda () (set! spec-busy #f))))))))))))

;; Where the owner's procedure is installed: each (tag proto method) whose
;; registered impl is the owner's literal.
(define (spec-install-targets owner)
  (jolt-with-mutex rec-tbl-mu
    (let ((acc '()))
      (let-values (((tags tis) (hashtable-entries type-registry)))
        (vector-for-each
          (lambda (tag ti)
            (let-values (((protos pis) (hashtable-entries ti)))
              (vector-for-each
                (lambda (proto pi)
                  (let-values (((ms fs) (hashtable-entries pi)))
                    (vector-for-each
                      (lambda (m f)
                        (when (and (procedure? f) (equal? (jolt-proc-registry-name f) owner))
                          (set! acc (cons (list tag proto m f) acc))))
                      ms fs)))
                protos pis)))
          tags tis))
      acc)))

;; Swap P in for the owner's procedure in each dispatch vector still holding it.
(define (spec-install! owner o p targets)
  (let ((cur (spec-owner-current o)) (n 0))
    (for-each
      (lambda (t)
        (let ((desc (hashtable-ref chez-tag-desc (car t) #f))
              (k (intern-pm-key (cadr t) (caddr t))))
          (when (and desc
                     (jolt-with-mutex rec-tbl-mu
                       (let ((pt (jrdesc-ptable desc)))
                         (and (vector? pt) (fx< k (vector-length pt))
                              (let ((x (vector-ref pt k))) (or (eq? x (cadddr t)) (and cur (eq? x cur))))
                              (let ((new (vector-copy pt)))
                                (vector-set! new k p)
                                (when jolt-mt? (memory-order-release))
                                (jrdesc-ptable-set! desc new)
                                #t)))))
            ;; only where it went: a vector that kept what it had keeps its name
            (set! n (fx+ n 1))
            (protocol-impl-hook (cadr t) (caddr t) p))))
      targets)
    (hashtable-set! spec-proc-owner p owner)
    (spec-owner-current-set! o p)
    n))


(define (spec-run! owner o) (spec-run/callees! owner o '()))

;; Callees first. An owner's hot site usually calls another owner whose own
;; sites are as hot -- each layer of a reader chain is one -- and recompiling
;; the caller first would inline the callee's procedure of the moment, which the
;; callee's own recompile then replaces, failing the caller's guard until it is
;; recompiled again. So a callee with samples of its own is recompiled first,
;; and the caller inlines that.
(define (spec-run/callees! owner o seen)
  (let ((seen (cons owner seen)))
    (when (fx< (length seen) 4)
      (let-values (((paths ls) (hashtable-entries (spec-owner-profile o))))
        (vector-for-each
          (lambda (l)
            (let* ((s (spec-agreed l (fxmin (length l) spec-samples-to-trip)))
                   (y (and s (spec-impl-owner (car s))))
                   (yo (and y (not (member y seen)) (hashtable-ref spec-owners y #f))))
              (when (and yo (eq? (spec-owner-state yo) 'open) (fx= 0 (spec-owner-gens yo))
                         (fx> (hashtable-size (spec-owner-profile yo)) 0))
                (spec-run/callees! y yo seen))))
          ls)))
    (spec-run1! owner o)))

(define (spec-run1! owner o)
  (guard (e (#t (spec-log "~a: not specialized: ~a" owner
                          (if (condition? e)
                              (with-output-to-string (lambda () (display-condition e)))
                              e))
                (spec-owner-state-set! o 'done)))
    (let ((targets (spec-install-targets owner)))
      (cond
        ((null? targets)
         (spec-log "~a: no dispatch vector holds it" owner)
         (spec-owner-state-set! o 'done))
        ((fx>= (spec-owner-gens o) spec-max-gens)
         (spec-log "~a: recompiled ~a times already" owner spec-max-gens)
         (spec-owner-state-set! o 'done))
        (else
         (let ((r (spec-compile-owner owner o)))
           (if (not r)
               (spec-owner-state-set! o 'done)
               (let ((n (spec-install! owner o (car r) targets)))
                 (spec-owner-gens-set! o (fx+ 1 (spec-owner-gens o)))
                 (spec-owner-spliced-set! o (cdr r))
                 (spec-owner-since-set! o 0)
                 (spec-log "~a: generation ~a, ~a site(s) inlined, installed in ~a vector(s)"
                           owner (spec-owner-gens o) (hashtable-size (cdr r)) n)))))))))

;; --- the recompile ------------------------------------------------------------
;; Recompile a sampled owner -- a top-level
;; fn literal, by its fn registry name -- from its registered source, with each
;; site whose samples agree inlining the impl they saw. The source is read,
;; analyzed and run through the passes as the spine compiles any form, in the
;; literal's own namespace, so its sites number as the loaded code's did
;; (jolt.passes.inline number-psites); jolt.passes.inline specialize-sites
;; copies the impls in, and the result is emitted and evaluated like any other
;; form, outside any AOT capture: the recompile is this process's, never cached.
;; Looked up when a recompile runs: this file loads ahead of the compiler image.
(define (spec-specialize-sites ir owner lookup)
  ((var-deref "jolt.passes.inline" "specialize-sites") ir owner lookup))
(define spec-kw-fn (keyword #f "fn"))
(define spec-kw-ns (keyword #f "ns"))
(define spec-kw-desc (keyword #f "desc"))
(define spec-kw-k (keyword #f "k"))
(define spec-kw-fields (keyword #f "fields"))
(define spec-kw-casts (keyword #f "casts"))
(define spec-kw-fqn (keyword #f "fqn"))

;; The name a backtrace gives a method the specializer recompiled or inlined:
;; ns/Type.method, at the line its source starts, registered (source-registry.ss
;; jolt-register-source!) under PROCNAME -- the frame of the method itself, or of
;; its recompile -- and by that fqn, which is what an inlined copy's stamps name
;; (jolt.passes.inline spec-splice). The fqn, or #f for a literal no dispatch
;; vector holds under one name.
(define (spec-frame-name! owner procname)
  (let ((reg (fn-form-ref owner))
        (targets (spec-install-targets owner)))
    (and reg (pair? targets)
         (let* ((t (car targets))
                (tag (car t))
                (simple (let loop ((i (fx- (string-length tag) 1)))
                          (cond ((fx< i 0) tag)
                                ((char=? (string-ref tag i) #\.) (substring tag (fx+ i 1) (string-length tag)))
                                (else (loop (fx- i 1))))))
                (nm (string-append simple "." (caddr t)))
                (ns (vector-ref reg 1))
                (pos (fn-pos-lookup owner))
                (file (if pos (car pos) #f))
                ;; the first list the reader positioned: the outer ones are the
                ;; deftype macro's own
                (line (or (and pos (let ((t (cdr pos)))
                                     (let loop ((i 0))
                                       (cond ((fx= i (vector-length t)) #f)
                                             ((fx> (car (vector-ref t i)) 0) (car (vector-ref t i)))
                                             (else (loop (fx+ i 1)))))))
                          0)))
           (jolt-register-source! owner ns nm (or file jolt-nil) line)
           (unless (string=? procname owner)
             (jolt-register-source! procname ns nm (or file jolt-nil) line))
           (string-append ns "/" nm)))))

;; The sampled type's field keys in slot order, and which a hint casts -- the
;; layout an inlined body's field reads and writes are checked against, once,
;; here: past the guard the receiver is of exactly this type, so a read or write
;; the layout puts where the body puts it needs no test (backend_scheme
;; emit-specialized-then). The flags only for the type's current
;; descriptor, whose registration they are; nil leaves every write checked.
(define (spec-desc-fields d) (apply jolt-vector (vector->list (jrdesc-fkeys d))))
(define (spec-desc-casts d)
  (let* ((tag (jrdesc-tag d))
         (flags (and (eq? (hashtable-ref chez-tag-desc tag #f) d)
                     (hashtable-ref chez-record-prim-tbl tag #f))))
    (if (and (vector? flags) (fx= (vector-length flags) (vector-length (jrdesc-fkeys d))))
        (apply jolt-vector (map (lambda (k) (and k #t)) (vector->list flags)))
        jolt-nil)))

;; FORM rebuilt with each list form's reader position from POS ((file . table),
;; fn-form-registry.ss fn-pos-lookup), by the walk that recorded them (fnsrc.clj
;; fnsrc-pos-table): list forms in prefix order, through lists and vectors. FORM
;; unchanged when the walk and the table disagree.
(define (spec-form-with-pos form pos)
  (let ((file (car pos)) (table (cdr pos)) (i 0))
    (call/cc
      (lambda (k)
        (let ((r (let walk ((x form))
                   (cond
                     ((hc-list? x)
                      (when (fx>= i (vector-length table)) (k form))
                      (let* ((lc (vector-ref table i))
                             (_ (set! i (fx+ i 1)))
                             (kids (map walk (seq->list x))))
                        (if (null? kids)
                            x
                            (let ((l (apply jolt-list kids)) (m (jolt-meta x)))
                              (if (fx> (car lc) 0)
                                  (jolt-with-meta l
                                    (let ((m (if (pmap? m) m (jolt-hash-map))))
                                      (let ((m (jolt-assoc1 (jolt-assoc1 m hc-kw-line (car lc)) hc-kw-column (cdr lc))))
                                        (if file (jolt-assoc1 m hc-kw-file file) m))))
                                  (if (pmap? m) (jolt-with-meta l m) l))))))
                     ((hc-vec? x)
                      (let ((v (apply jolt-vector (map walk (seq->list x)))) (m (jolt-meta x)))
                        (if (pmap? m) (jolt-with-meta v m) v)))
                     (else x)))))
          (if (fx= i (vector-length table)) r form))))))

;; registration vector -> its analyzed, numbered IR. Keyed on the vector, which
;; a re-registration (the form loaded again) replaces.
(define spec-ir-cache (make-weak-eq-hashtable))
;; THUNK under what the loader bound where literal NAME of namespace NS was
;; compiled: *ns*, which macros read as they expand, and *unchecked-math* and
;; *assert*, which the file may have set (fn-form-registry.ss fn-flags-of).
(define (spec-with-context name ns thunk)
  (let ((fl (fn-flags-of name)) (cs (fn-flag-cells!)))
    (dyn-with-frame
      (append (if star-ns-cell (list (cons star-ns-cell (intern-ns! ns))) '())
              (if cs (list (cons (car cs) (car fl)) (cons (cdr cs) (cdr fl))) '()))
      thunk)))
(define (spec-analyze form ns)
  (let* ((ctx (make-analyze-ctx ns))
         (node (parameterize ((hc-compiling-to-run #t)) (jolt-ce-analyze ctx form))))
    (parameterize ((hc-form-guarded #t))
      (jolt-ce-run-passes node ctx (jolt-ce-current-unit)))))
;; The owner's registration and IR, or #f: it must close over nothing, since
;; the source is all the recompile has, and its name must have been registered
;; once, or the source may not be the one the procedure was compiled from
;; (fn-form-registry.ss fn-name-reused). Nor may a macro it could expand or a
;; name it could resolve have changed since it was registered: the JVM expands
;; a method once, and a recompile would pick up the new expansion (rt.ss
;; jolt-resolve-epoch).
(define (spec-owner-reg name)
  (let ((reg (and (not (fn-name-reused? name)) (image-fn-form-lookup name))))
    (and reg
         (fn-form-resolves-as-loaded? reg)
         (let ((fr (vector-ref reg 2)))
           (or (null? fr) (jolt-nil? fr) (fx= 0 (jolt-count fr))))
         reg)))
(define (spec-owner-ir name reg)
  (or (hashtable-ref spec-ir-cache reg #f)
      (let* ((pos (fn-pos-lookup name))
             (form (if pos (spec-form-with-pos (vector-ref reg 0) pos) (vector-ref reg 0)))
             (ir (spec-with-context name (vector-ref reg 1)
                   (lambda () (spec-analyze form (vector-ref reg 1))))))
        (hashtable-set! spec-ir-cache reg ir)
        ir)))

;; The (impl . desc) a path's samples agree on: its newest few, up to the
;; number that trips a site.
(define (spec-path-sample prof path)
  (let ((l (hashtable-ref prof path '())))
    (and (pair? l) (spec-agreed l (fxmin (length l) spec-samples-to-trip)))))
;; A path no sample of the owner names may be a site inside an inlined body:
;; "2/0" is site 0 of the impl inlined at site 2, whose own code may have
;; sampled it as "0".
(define (spec-inherited via path)
  (let loop ((i (fx- (string-length path) 1)))
    (cond
      ((fx< i 0) #f)
      ((char=? (string-ref path i) #\/)
       (let ((y (hashtable-ref via (substring path 0 i) #f)))
         (if y
             (spec-path-sample (spec-owner-profile (spec-owner-of y))
                               (substring path (fx+ i 1) (string-length path)))
             (loop (fx- i 1)))))
      (else (loop (fx- i 1))))))

(define (spec-make-lookup o spliced)
  (let ((via (make-hashtable string-hash string=?)))
    (lambda (path nargs)
      (let* ((s0 (or (spec-path-sample (spec-owner-profile o) path) (spec-inherited via path)))
             (s (and s0 (cons (spec-current-impl (car s0)) (cdr s0))))
             (y (and s (spec-impl-owner (car s))))
             (reg (and y (spec-owner-reg y)))
             (ir (and reg (spec-owner-ir y reg))))
        (if (not ir)
            jolt-nil
            (begin
              (hashtable-set! via path y)
              (hashtable-set! spliced path s)
              (jolt-hash-map spec-kw-fqn (or (spec-frame-name! y y) jolt-nil)
                             spec-kw-fn ir spec-kw-ns (vector-ref reg 1)
                             spec-kw-desc (spec-const-id! (cdr s))
                             spec-kw-k (spec-const-id! (car s))
                             spec-kw-fields (spec-desc-fields (cdr s))
                             spec-kw-casts (spec-desc-casts (cdr s)))))))))

;; Each recompile's literals are named under a def of their own
;; (jfn$<ns>/jolt$spec<N>$<i>), never off the namespace's counter: a namespace
;; loaded from the AOT cache never advanced that counter in this process, so a
;; literal named off it took the registry name of one already loaded, and the
;; next lookup of that name found this source instead of its own.
(define spec-compile-count 0)
;; a recompile can start under another form's compile (a sampled protocol call in
;; a macro helper), so it gets compile state of its own (compile-eval.ss, #2193)
(define (spec-compile-owner owner o)
  (ce-with-fresh-emit-state (lambda () (spec-compile-owner/fresh owner o))))
(define (spec-compile-owner/fresh owner o)
  (let ((reg (spec-owner-reg owner)))
    (if (not reg)
        (begin (spec-log "~a: no closed registered source" owner) #f)
        (let* ((spliced (make-hashtable string-hash string=?))
               (sir (spec-specialize-sites (spec-owner-ir owner reg) owner (spec-make-lookup o spliced))))
          (if (fx= 0 (hashtable-size spliced))
              (begin (spec-log "~a: no sampled impl has source to inline" owner) #f)
              (let ((p (spec-with-context owner (vector-ref reg 1) (lambda () (parameterize ((hc-form-guarded #t) (jolt-aot-capture #f))
                         (let ((scm (begin
                                      (set! spec-compile-count (fx+ spec-compile-count 1))
                                      (jolt-ce-emit sir (string-append "jolt$spec"
                                                                       (number->string spec-compile-count))))))
                           (when (equal? (getenv "JOLT_SPEC_DEBUG") "2")
                             (fprintf (current-error-port) "spec: ~a =>\n~a\n" owner scm))
                           ;; compiled in memory, so its literals last as long as
                           ;; its code, like an eval's (fn-form-registry.ss)
                           (jolt-with-fn-forms-transient #t
                             ;; hot code: worth both inline passes
                             (lambda ()
                               (sa-call-with-compile-settings '((inline-passes . 2))
                                 (lambda () (jolt-eval-top-form (jolt-ce-scm-datum scm #f #f))))))))))))
                (and (procedure? p)
                     (let ((cn (sa-procedure-code-name p)))
                       (when cn (spec-frame-name! owner cn))
                       (cons p spliced)))))))))

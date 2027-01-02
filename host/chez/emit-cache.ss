;; emit-cache.ss — a namespace's emission, taken from the build cache (#2401).
;;
;; `jolt build` emits an app namespace in two steps (emit-image.ss
;; ei-emit-ns-records): it analyzes the forms, then runs the passes and the back
;; end over the nodes. The first step always runs, so the reader, the macros and
;; whatever they call, name resolution and the warnings are never cached. The
;; second is the expensive one, and its result is what an entry holds.
;;
;; INVARIANT: the second step is a function of what ec-key digests:
;;   - the namespace's nodes (names minted by the analyzer, positions and all)
;;   - what the host and the build's unit answer about each var the nodes name,
;;     and each var a body spliced into them names in turn (ec-row!)
;;   - everything else on the unit, the host's record and protocol tables, the
;;     seed's vars, the mode flags and the environment (ec-base!)
;; A pass or back-end function that starts to read something else has to add it
;; here. A key new-unit gains is digested whole until it is sorted into
;; ec-unit-scratch or ec-unit-rows. A value the digest does not know makes the
;; namespace a miss (ec-unkeyed).
;;
;; What the second step leaves for the namespaces after it is replayed on a hit
;; (ec-replay!): stashed bodies from the nodes, the direct-linked names and the
;; spliced callees from the entry.
;;
;; JOLT_BUILD_CACHE_VERIFY=1 emits on a hit as well and fails the build if the
;; entry differs.

(define ec-prepare-and-stash! (var-deref "jolt.passes" "prepare-and-stash!"))
(define ec-splice-view (var-deref "jolt.passes.inline" "splice-view"))
(define ec-debug-env '("JOLT_IR_VALIDATE" "JOLT_PASS_TRACE" "JOLT_WP_TRACE"))
(define ec-read-env '("JOLT_INLINE_GROWTH" "JOLT_NO_WP_MEMO"))

;; new-unit keys no emission reads from an earlier form: counters a build seeds
;; per namespace, scratch, and what only inference or the checker reads.
(define ec-unit-scratch
  '("gensym-counter" "fresh-counter" "dirty" "body-facts" "escapes"))
;; flags that can vary per namespace inside one build (e.g. lazy vs eager units)
(define ec-unit-per-ns '("direct-link?" "source-reg?" "emit-unlinked-defs?"))
;; keyed by var, so read into that var's row
(define ec-unit-rows '("fn-summaries" "wp-seeds" "wp-num-seeds"))
(define ec-unit-names '("direct-link-defined" "direct-link-fns"))
(define ec-config-rows '("rtenv" "vtypes"))

;; --- the digest ---------------------------------------------------------------
;; Two 36-bit lanes. Both multipliers stay under 2^24 so a product is a fixnum on
;; every 64-bit target (as bld-text-key's). A digest also collects the vars its
;; nodes name (REFS) and the reader forms they quote (ROOTS), newest first; DATA
;; memoizes the digest of a list inside a form, which nested fn literals repeat.
(define-record-type ec-digest
  (fields (mutable a) (mutable b) (mutable refs) (mutable roots) seen data)
  (nongenerative jolt-ec-digest-v1))
;; Two tables a digest needs only while it is made, and an eq table costs every
;; collection it lives through: a digest that is kept goes without.
(define (ec-kept d)
  (make-ec-digest (ec-digest-a d) (ec-digest-b d) (ec-digest-refs d) (ec-digest-roots d) #f #f))
(define (ec-new-digest)
  (make-ec-digest 2166136261 1540483477 '() '() (make-hashtable string-hash string=?)
                  (make-eq-hashtable)))
(define-syntax ec-mix-a (syntax-rules () ((_ a v) (fxlogand (fx* (fxlogxor a (fxsrl a 19) v) 16777213) #xFFFFFFFFF))))
(define-syntax ec-mix-b (syntax-rules () ((_ b v) (fxlogand (fx+ (fx* (fxlogxor b (fxsrl b 15)) #x5bd1e9) v) #xFFFFFFFFF))))
(define (ec-mix! d v)                    ; 0 <= v < 2^36
  (let ((a (ec-digest-a d)) (b (ec-digest-b d)))
    (ec-digest-a-set! d (ec-mix-a a v))
    (ec-digest-b-set! d (ec-mix-b b v))))
(define (ec-mix-lanes! d a b) (ec-mix! d a) (ec-mix! d b))
(define (ec-string! d s)
  (let ((n (string-length s)))
    (ec-mix! d 1)
    (ec-mix! d n)
    ;; the lanes stay out of the record for the length of the string, and take
    ;; its characters, 21 bits at most, one at a time
    (let loop ((i 0) (a (ec-digest-a d)) (b (ec-digest-b d)))
      (if (fx=? i n)
          (begin (ec-digest-a-set! d a) (ec-digest-b-set! d b))
          (let ((c (char->integer (string-ref s i))))
            (loop (fx+ i 1) (ec-mix-a a c) (ec-mix-b b c)))))))
;; A keyword's digest, kept: a build's IR has a few dozen of them, over and over.
(define ec-keywords (make-weak-eq-hashtable))
(define (ec-keyword! d k)
  (let ((h (or (eq-hashtable-ref ec-keywords k #f)
               (let ((sub (make-ec-digest 2166136261 1540483477 '() '() #f #f)))
                 (ec-named! sub 7 (keyword-t-ns k) (keyword-t-name k))
                 (let ((h (cons (ec-digest-a sub) (ec-digest-b sub))))
                   (eq-hashtable-set! ec-keywords k h)
                   h)))))
    (ec-mix-lanes! d (car h) (cdr h))))
(define (ec-string-or-none! d s) (if (string? s) (ec-string! d s) (ec-mix! d 0)))
(define (ec-flag! d x) (ec-mix! d (if x 3 2)))
(define (ec-hex d)
  (string-append (number->string (ec-digest-a d) 16) "-" (number->string (ec-digest-b d) 16)))

;; A value the digest has no arm for.
(define ec-unkeyed-token (list 'ec-unkeyed))
(define (ec-unkeyed) (raise ec-unkeyed-token))

(define (ec-number! d n)
  (cond ((and (fixnum? n) (fx<=? 0 n #x7FFFFFFFF)) (ec-mix! d 4) (ec-mix! d n))
        (else (ec-mix! d (if (flonum? n) 5 6)) (ec-string! d (number->string n)))))
(define (ec-named! d tag . names)
  (ec-mix! d tag)
  (for-each (lambda (s) (ec-string-or-none! d s)) names))
;; Digest X if it is no collection; #f if it is one.
(define (ec-scalar! d x)
  (cond ((keyword? x) (ec-keyword! d x) #t)
        ((string? x) (ec-string! d x) #t)
        ((boolean? x) (ec-flag! d x) #t)
        ((jolt-nil? x) (ec-mix! d 8) #t)
        ((number? x) (ec-number! d x) #t)
        ((char? x) (ec-mix! d 9) (ec-mix! d (char->integer x)) #t)
        (else #f)))
;; Host values a macro can leave in a form, by the text they are rebuilt from.
(define (ec-host-value! d x)
  (cond ((regex-t? x) (ec-named! d 10 (regex-t-source x)))
        ((jfloat? x) (ec-named! d 11 (number->string (jfloat-fl x))))
        ((jbigdec? x) (ec-named! d 12 (jbigdec->string x)))
        ((jsurr? x) (ec-mix! d 13) (ec-mix! d (jsurr-unit x)))
        ((jclass? x) (ec-named! d 14 (jclass-name x)))
        ((jns? x) (ec-named! d 15 (jns-name x)))
        ((var-cell? x) (ec-named! d 16 (var-cell-ns x) (var-cell-name x)))
        (else (ec-unkeyed))))

(define (ec-each-of-seq s f)
  (let loop ((s (jolt-seq s)))
    (unless (jolt-nil? s) (f (seq-first s)) (loop (seq-step s)))))
(define (ec-each-of-vec v f)
  (let ((n (pvec-count v)))
    (do ((i 0 (fx+ i 1))) ((fx=? i n)) (f (pvec-nth-d v i jolt-nil)))))
(define (ec-each-of-map m f)             ; (f k v), in iteration order
  (pmap-fold-fwd m (lambda (k v acc) (f k v) acc) #f))
;; Call F on each part of the collection X, its metadata last.
(define (ec-each-part x f)
  (cond ((pmap? x) (ec-each-of-map x (lambda (k v) (f k) (f v))))
        ((pvec? x) (ec-each-of-vec x f))
        ((pset? x) (ec-each-of-map (pset-m x) (lambda (k v) (f k) (f v))))
        ((or (cseq? x) (jolt-lazyseq? x)) (ec-each-of-seq x f)))
  (let ((m (jolt-meta x))) (unless (jolt-nil? m) (f m))))
;; What tells two collections of the same parts apart: the kind, a map's or
;; vector's representation, the size where it is known.
(define (ec-coll-head! d x)
  (cond ((pmap? x) (ec-mix! d (if (vector? (pmap-root x)) 20 21)) (ec-mix! d (pmap-cnt x)))
        ((pvec? x) (ec-mix! d 22) (ec-flag! d (eq? (pvec-ent x) #t)) (ec-mix! d (pvec-count x)))
        ((cseq? x) (ec-mix! d 23) (ec-number! d (cseq-kind x)))
        ((jolt-lazyseq? x) (ec-mix! d 24))
        ((empty-list-t? x) (ec-mix! d 25))
        ((pset? x) (ec-mix! d 26) (ec-mix! d (pset-count x)))
        ((symbol-t? x) (ec-named! d 27 (symbol-t-ns x) (symbol-t-name x)))
        (else (ec-host-value! d x))))
(define ec-coll-end 28)

;; Data: a reader form, a type, a constant.
(define (ec-datum! d x)
  (or (ec-scalar! d x)
      (ec-reader-value! d x)
      (if (cseq? x)
          (let* ((memo (ec-digest-data d))
                 (h (or (hashtable-ref memo x #f)
                        (let ((sub (make-ec-digest 2166136261 1540483477 '() '() #f memo)))
                          (ec-compound! sub x)
                          (let ((h (cons (ec-digest-a sub) (ec-digest-b sub))))
                            (hashtable-set! memo x h)
                            h)))))
            (ec-mix-lanes! d (car h) (cdr h)))
          (ec-compound! d x))))
;; A value a data reader made is emitted as the call that makes it, which is what
;; counts here, not the value. #f if X is none.
(define (ec-reader-value! d x)
  (let ((call (hc-reader-value-call x)))
    (and (pvec? call)
         (begin (ec-mix! d 17) (ec-datum! d call) #t))))
(define (ec-compound! d x)
  (ec-coll-head! d x)
  (ec-each-part x (lambda (p) (ec-datum! d p)))
  (ec-mix! d ec-coll-end))

;; An IR node, or a vector or map of them. A map with a string :ns and :name names
;; a var; what is under :form and :src-form is a reader form.
(define ec-kw-ns (keyword #f "ns"))
(define ec-kw-name (keyword #f "name"))
(define ec-kw-form (keyword #f "form"))
(define ec-kw-src-form (keyword #f "src-form"))
(define (ec-node! d x)
  (cond ((pmap? x) (ec-node-map! d x))
        ((pvec? x)
         (ec-coll-head! d x)
         (ec-each-part x (lambda (p) (ec-node! d p)))
         (ec-mix! d ec-coll-end))
        (else (ec-datum! d x))))
(define (ec-node-map! d m)
  (let ((ns #f) (nm #f))
    (ec-coll-head! d m)
    (ec-each-of-map m
      (lambda (k v)
        (ec-datum! d k)
        (cond ((or (eq? k ec-kw-form) (eq? k ec-kw-src-form)) (ec-root! d v))
              (else
               (cond ((eq? k ec-kw-ns) (set! ns v)) ((eq? k ec-kw-name) (set! nm v)))
               (ec-node! d v)))))
    (ec-datum! d (jolt-meta m))
    (when (and (string? ns) (string? nm)) (ec-ref! d ns nm))))
(define (ec-ref! d ns nm)
  (let ((fqn (string-append ns "/" nm)) (seen (ec-digest-seen d)))
    (unless (hashtable-contains? seen fqn)
      (hashtable-set! seen fqn #t)
      (ec-digest-refs-set! d (cons (vector fqn ns nm) (ec-digest-refs d))))))
(define (ec-root! d x)
  (ec-datum! d x)
  (unless (hc-literal? x) (ec-digest-roots-set! d (cons x (ec-digest-roots d)))))

;; Quoted forms are pooled by identity (backend_scheme hoist-const-for,
;; q-shared-name): one object is one constant wherever it is quoted, and a fn
;; literal's source inside its parent's is emitted once. So the digest says which
;; ROOTS are the same object, and where one turns up inside another.
(define (ec-sharing! d roots)
  (let ((labels (make-eq-hashtable)))
    (for-each
      (lambda (r)
        (let ((n (hashtable-ref labels r #f)))
          (ec-mix! d (or n (hashtable-size labels)))
          (unless n (hashtable-set! labels r (hashtable-size labels)))))
      roots)
    (let ((walked (make-eq-hashtable)))
      (for-each
        (lambda (r)
          (unless (hashtable-contains? walked r)
            (hashtable-set! walked r #t)
            (ec-shared-parts! d r labels)))
        roots))))
(define (ec-shared-parts! d root labels)
  (let ((at 0))
    (let walk ((x root))
      (ec-each-part x
        (lambda (p)
          (unless (hc-literal? p)
            (set! at (fx+ at 1))
            (let ((n (hashtable-ref labels p #f)))
              (if n (begin (ec-mix! d at) (ec-mix! d n)) (walk p)))))))
    (ec-mix! d ec-coll-end)))

;; --- one build's session --------------------------------------------------------
;; UNIT the build's compilation unit; BASE the digest every key starts from, made
;; at the first key, when the unit is set up; PENDING the app namespaces not
;; emitted yet; ROWS the rows that cannot change any more; AHEAD the pending
;; namespaces an emitted body calls into; OUTSIDE the vars some namespace defined
;; in another one; STASHES a stashed body's digest.
(define-record-type ec-session
  (fields unit (mutable base) pending rows ahead outside stashes
          (mutable reused) (mutable emitted) (mutable unkeyed))
  (nongenerative jolt-ec-session-v1))
(define (ec-string-set names)
  (let ((t (make-hashtable string-hash string=?)))
    (for-each (lambda (n) (hashtable-set! t n #t)) names)
    t))
;; The session for a build of NAMESPACES over UNIT, or #f to emit without one:
;; the cache is off, or a debugging variable wants every pass to run.
(define (ec-open namespaces unit)
  (and (bld-build-cache-enabled?)
       (not (exists getenv ec-debug-env))
       (not (or (jolt-emit-line-base) (jolt-name-frame) (hc-form-direct-link) (hc-form-guarded)))
       (make-ec-session unit #f (ec-string-set namespaces)
                        (ec-string-set '()) (ec-string-set '()) (ec-string-set '())
                        (make-eq-hashtable) 0 '() '())))
(define (ec-verify?)
  (let ((v (getenv "JOLT_BUILD_CACHE_VERIFY"))) (and v (not (bld-env-off? "JOLT_BUILD_CACHE_VERIFY")))))

(define (ec-unit-atom s name) (jolt-get (ec-session-unit s) (keyword #f name) jolt-nil))
(define (ec-unit-ref s name) (jolt-atom-val (ec-unit-atom s name)))

;; What every namespace of this build has in common.
(define (ec-base s)
  (or (ec-session-base s)
      (let ((d (ec-new-digest)))
        (ec-base! d s)
        (ec-session-base-set! s (cons (ec-digest-a d) (ec-digest-b d)))
        (ec-session-base s))))
(define (ec-base! d s)
  (for-each (lambda (x) (ec-string-or-none! d x))
            (append (list (scheme-version) (sa-host-tag) (bld-eff-machine)
                          (aot-runtime-fingerprint))
                    (map getenv ec-read-env)))
  (for-each (lambda (on) (ec-flag! d on)) (list hc-optimize? hc-guarded-inline-on))
  (ec-unit! d (ec-session-unit s))
  (ec-datum! d (chez-record-shapes-map))
  (ec-datum! d (chez-protocol-methods-map))
  (ec-field-names! d)
  (ec-seed-vars! d s))
(define (ec-unit! d unit)
  (ec-each-of-map unit
    (lambda (k a)
      (let ((name (keyword-t-name k)) (v (jolt-atom-val a)))
        (cond ((or (member name ec-unit-scratch) (member name ec-unit-per-ns)
                   (member name ec-unit-rows) (member name ec-unit-names)))
              ((string=? name "config")
               (ec-each-of-map v
                 (lambda (k v)
                   (unless (member (keyword-t-name k) ec-config-rows)
                     (ec-datum! d k) (ec-datum! d v)))))
              (else (ec-datum! d k) (ec-datum! d v)))))))
(define (ec-field-names! d)
  (for-each (lambda (s) (ec-string! d s))
            (sort string<? (map (lambda (k) (string-append (if (string? (keyword-t-ns k)) (keyword-t-ns k) "")
                                                           "/" (keyword-t-name k)))
                                (vector->list (hashtable-keys chez-record-field-kw-tbl))))))
;; The passes and the back end add calls to core fns of their own, so the seed's
;; vars count whether a node names them or not. An app can have changed one.
(define (ec-seed-vars! d s)
  (for-each (lambda (c) (ec-row! d s (var-cell-ns c) (var-cell-name c)))
            (sort (lambda (x y) (string<? (ec-cell-fqn x) (ec-cell-fqn y)))
                  (filter (lambda (c) (and (var-cell-defined? c) (hc-seed-ns? (var-cell-ns c))))
                          (vector->list (var-table-cells))))))
(define (ec-cell-fqn c) (string-append (var-cell-ns c) "/" (var-cell-name c)))

;; --- what an emission can learn about a var ---------------------------------------
;; Every jolt.host function the passes and the back end ask about a var by name
;; reads only what is here, and so does every unit table keyed by var.
(define (ec-row! d s ns nm)
  (let ((c (var-cell-lookup ns nm)) (fqn (string-append ns "/" nm)))
    (ec-string! d fqn)
    (ec-flag! d c)
    (when c (ec-cell! d c))
    (ec-flag! d (hc-seed-ns? ns))
    (ec-flag! d (jolt-truthy? (hc-var-redefined? #f ns nm)))
    (ec-datum! d (hc-protocol-method-var? #f ns nm))
    (ec-datum! d (hc-type-factory? #f ns nm))
    (ec-datum! d (hc-protocol-call-key #f ns nm 1))
    (for-each (lambda (t) (ec-datum! d (jolt-get (ec-unit-ref s t) fqn jolt-nil))) ec-unit-rows)
    (let ((config (ec-unit-ref s "config")))
      (for-each (lambda (t) (ec-datum! d (jolt-get (jolt-get config (keyword #f t) jolt-nil) fqn jolt-nil)))
                ec-config-rows))
    (for-each (lambda (t) (ec-flag! d (pset-contains? (ec-unit-ref s t) fqn))) ec-unit-names)
    (ec-stash! d s ns nm)))
(define (ec-cell! d c)
  (let ((root (var-cell-root c)) (link (var-linked-symbol c)))
    (ec-flag! d (var-cell-defined? c))
    (ec-flag! d (var-cell-dynamic? c))
    (ec-flag! d (hc-var-opted-out? c))
    (ec-string-or-none! d (and link (symbol->string link)))
    (ec-number! d (if (procedure? root) (procedure-arity-mask root) 0))
    ;; the back end renders some literals with pr-str, which reads the print vars
    (when (and (var-cell-dynamic? c) (or (boolean? root) (jolt-nil? root)))
      (ec-datum! d root))))
;; The body a call can splice (jolt.passes.inline splice-view); a body too large,
;; or in a cycle, is as good as none.
(define (ec-stash! d s ns nm)
  (let ((stash (ec-splice-view jolt-nil ns nm)))
    (ec-flag! d (not (jolt-nil? stash)))
    (unless (jolt-nil? stash)
      (let ((sub (or (hashtable-ref (ec-session-stashes s) stash #f)
                     (let ((sub (ec-new-digest)))
                       (ec-node! sub stash)
                       (let ((sub (ec-kept sub)))
                         (hashtable-set! (ec-session-stashes s) stash sub)
                         sub)))))
        (ec-include! d sub)))))
;; SUB's digest, and the vars and forms it met, into D
(define (ec-include! d sub)
  (ec-mix-lanes! d (ec-digest-a sub) (ec-digest-b sub))
  (for-each (lambda (r) (ec-ref! d (vector-ref r 1) (vector-ref r 2))) (reverse (ec-digest-refs sub)))
  (ec-digest-roots-set! d (append (ec-digest-roots sub) (ec-digest-roots d))))

;; A row as a digest of its own. It is kept once nothing left to emit can change
;; it: its namespace is emitted, and so (ec-settle!) is every one its cycle check
;; walked through.
(define (ec-row s ns nm)
  (let* ((fqn (string-append ns "/" nm)) (kept (hashtable-ref (ec-session-rows s) fqn #f)))
    (or kept
        (let ((d (ec-new-digest)))
          (ec-row! d s ns nm)
          (unless (or (hashtable-contains? (ec-session-pending s) ns)
                      (hashtable-contains? (ec-session-outside s) fqn))
            (hashtable-set! (ec-session-rows s) fqn (ec-kept d)))
          d))))
(define (ec-in-base? s ref)
  (and (hc-seed-ns? (vector-ref ref 1))
       (not (hashtable-contains? (ec-session-outside s) (vector-ref ref 0)))))
;; The rows of the vars D names, and of those their spliced bodies name.
(define (ec-rows! d s)
  (let loop ()
    (let ((refs (reverse (ec-digest-refs d))))
      (ec-digest-refs-set! d '())
      (unless (null? refs)
        (for-each (lambda (r)
                    (unless (ec-in-base? s r)
                      (ec-include! d (ec-row s (vector-ref r 1) (vector-ref r 2)))))
                  refs)
        (loop)))))

;; What the emission of NS's analyzed FORMS depends on, as a digest whose ec-hex is
;; the key; #f if there is none.
(define (ec-key s ns forms)
  (jolt-catch-when (e ((eq? e ec-unkeyed-token)
                       (ec-session-unkeyed-set! s (cons ns (ec-session-unkeyed s)))
                       #f))
    (let ((d (ec-new-digest)) (base (ec-base s)))
      (ec-mix-lanes! d (car base) (cdr base))
      (ec-flag! d hc-direct-link?)
      (for-each (lambda (t) (ec-datum! d (ec-unit-ref s t))) ec-unit-per-ns)
      (ec-string! d ns)
      (ec-number! d (bld-gensym-slot ns))
      (for-each
        (lambda (f)
          (ec-string-or-none! d (ei-form-macro f))
          (ec-node! d (ei-form-node f))
          (ec-root! d (or (ei-form-meta f) jolt-nil)))
        forms)
      (ec-rows! d s)
      (ec-sharing! d (reverse (ec-digest-roots d)))
      d)))

;; --- what an emission leaves behind ---------------------------------------------
;; An emission as an entry holds it: #(RECORDS DEFINED FNS SPLICED), the DCE
;; records, the names added to the unit's direct-link sets and the callees whose
;; bodies were spliced.
;; What AFTER has that BEFORE does not. The names an emission adds are among NAMED,
;; those its digest met; if they do not account for them all, look at the whole set.
(define (ec-names-added before after named)
  (let* ((new? (lambda (x) (and (pset-contains? after x) (not (pset-contains? before x)))))
         (found (filter new? named)))
    (sort string<?
          (if (fx=? (length found) (fx- (pset-count after) (pset-count before)))
              found
              (pset-fold after (lambda (x acc) (if (new? x) (cons x acc) acc)) '())))))
;; Run EMIT, watching what it adds; D is the namespace's digest or #f.
;; inline-spliced-set is emptied for the length of it, so that a callee an earlier
;; namespace spliced too is still seen.
(define (ec-watch s d emit)
  (let* ((names (lambda () (map (lambda (t) (ec-unit-ref s t)) ec-unit-names)))
         (before (names)) (spliced (inline-spliced-fqns)))
    (ec-spliced-reset!)
    (let* ((records (emit)) (after (names))
           (new (sort string<? (inline-spliced-fqns)))
           (named (if d (vector->list (hashtable-keys (ec-digest-seen d))) '())))
      (ec-mark-spliced! spliced)
      (vector records (ec-names-added (car before) (car after) named)
              (ec-names-added (cadr before) (cadr after) named) new))))
(define (ec-spliced-reset!)
  (jolt-with-mutex inline-stash-mu (hashtable-clear! inline-spliced-set)))
(define (ec-mark-spliced! fqns)
  (jolt-with-mutex inline-stash-mu
    (for-each (lambda (f) (hashtable-set! inline-spliced-set f #t)) fqns)))
;; Leave what emitting FORMS would have, from the entry MADE.
(define (ec-replay! s forms made)
  (for-each (lambda (f) (ec-prepare-and-stash! (ei-form-node f) (ei-form-ctx f))) forms)
  (for-each (lambda (t fqns)
              (let ((a (ec-unit-atom s t)))
                (jolt-atom-val-set! a (fold-left pset-conj (jolt-atom-val a) fqns))))
            ec-unit-names (list (vector-ref made 1) (vector-ref made 2)))
  (ec-mark-spliced! (vector-ref made 3)))
;; NS is emitted: rows about its vars are final, unless a kept row's cycle check
;; walked into it before it had bodies to walk through.
(define (ec-settle! s ns forms made)
  (hashtable-delete! (ec-session-pending s) ns)
  (when (hashtable-contains? (ec-session-ahead s) ns) (hashtable-clear! (ec-session-rows s)))
  (for-each (lambda (f) (ec-note-def! s ns (ei-form-node f))) forms)
  (for-each (lambda (fqn) (ec-note-outside! s ns fqn)) (vector-ref made 1)))
(define (ec-note-outside! s ns fqn)
  (unless (bld-prefix? fqn (string-append ns "/"))
    (hashtable-set! (ec-session-outside s) fqn #t)
    (hashtable-clear! (ec-session-rows s))))
(define ec-kw-calls (keyword #f "calls"))
(define (ec-note-def! s ns node)
  (let ((fqn (dce-def-fqn node)))
    (when fqn
      (ec-note-outside! s ns fqn)
      (let ((stash (hashtable-ref inline-stash-table fqn #f)))
        (when (pmap? stash)
          (ec-each-of-seq (jolt-get stash ec-kw-calls jolt-nil)
            (lambda (call)
              (let ((to (pvec-nth-d call 0 jolt-nil)))
                (when (hashtable-contains? (ec-session-pending s) to)
                  (hashtable-set! (ec-session-ahead s) to #t))))))))))

;; --- entries --------------------------------------------------------------------
;; <key>.emit in the build cache: a digest of the rest, a newline, and the
;; emission as fasl. An entry that does not match its digest is a miss.
(define (ec-path key) (string-append (bld-build-cache-dir) "/" key ".emit"))
;; The records' text goes in as UTF-8, which fasl copies; a string it writes a
;; character at a time.
(define (ec-with-text made f)
  (let ((v (vector-copy made)))
    (vector-set! v 0
      (map (lambda (r) (let ((r (vector-copy r))) (vector-set! r 3 (f (vector-ref r 3))) r))
           (vector-ref made 0)))
    v))
(define (ec-entry-bytes made)
  (let-values (((p get) (open-bytevector-output-port)))
    (sa-fasl-write (ec-with-text made string->utf8) p)
    (let* ((body (get)) (head (string->utf8 (string-append (bld-bytes-key body) "\n"))))
      (let-values (((p get) (open-bytevector-output-port)))
        (put-bytevector p head)
        (put-bytevector p body)
        (get)))))
(define (ec-bytes-entry bv)
  (guard (e (#t #f))
    (let* ((p (open-bytevector-input-port bv))
           (head (let loop ((acc '()))
                   (let ((b (get-u8 p)))
                     (cond ((eof-object? b) #f)
                           ((fx=? b 10) (list->string (reverse acc)))
                           (else (loop (cons (integer->char b) acc)))))))
           (body (and head (get-bytevector-all p))))
      (and (bytevector? body) (string=? head (bld-bytes-key body))
           (let ((made (sa-fasl-read (open-bytevector-input-port body))))
             (ec-with-text made utf8->string))))))
(define (ec-fetch key)
  (let ((bv (bld-cache-read (ec-path key)))) (and bv (ec-bytes-entry bv))))
(define (ec-store! key made)
  (guard (e (#t #f))                     ; an unwritable cache must not fail the build
    (bld-mkdir-p (bld-build-cache-dir))
    (bld-cache-write! (ec-path key)
      (lambda (tmp) (bld-write-bytes! tmp (ec-entry-bytes made))))))

;; --- the seam -------------------------------------------------------------------
;; NS's records: from the cache, or by EMIT over its analyzed FORMS
;; (emit-image.ss ei-emit-cache).
(define (ec-emit s ns forms emit)
  (let* ((d (ei-timed "emit: cache key" (lambda () (ec-key s ns forms))))
         (key (and d (ec-hex d)))
         (entry (and key (ei-timed "emit: cache read" (lambda () (ec-fetch key)))))
         (made (cond ((and entry (not (ec-verify?)))
                      (ei-timed "emit: replay" (lambda () (ec-replay! s forms entry)))
                      entry)
                     (else (ec-watch s d emit)))))
    (cond (entry
           (unless (equal? entry made)
             (error 'jolt-build (string-append "the cached emission of " ns " differs from a fresh one (" key ")")))
           (ec-session-reused-set! s (fx+ 1 (ec-session-reused s))))
          (else
           (when key (ei-timed "emit: cache write" (lambda () (ec-store! key made))))
           (ec-session-emitted-set! s (cons ns (ec-session-emitted s)))))
    (ec-settle! s ns forms made)
    (vector-ref made 0)))

(define (ec-join names)
  (if (null? names) "" (fold-left (lambda (acc n) (string-append acc " " n)) (car names) (cdr names))))
(define (ec-report! s)
  (when ei-profile?
    (unless (null? (ec-session-unkeyed s))
      (display (string-append "jolt build: [profile] emit cache: no key for "
                              (ec-join (reverse (ec-session-unkeyed s))) "\n")
               (current-error-port)))
    (display (string-append "jolt build: [profile] emit cache: " (number->string (ec-session-reused s))
                            " reused, " (number->string (length (ec-session-emitted s)))
                            " emitted (" (ec-join (reverse (ec-session-emitted s))) ")\n")
             (current-error-port))))
;; Run THUNK, which emits NAMESPACES into UNIT, with the cache in place.
(define (ec-call-with-session namespaces unit thunk)
  (let ((s (ec-open namespaces unit)))
    (if s
        (let ((r (parameterize ((ei-emit-cache (lambda (ns forms emit) (ec-emit s ns forms emit))))
                   (thunk))))
          (ec-report! s)
          r)
        (thunk))))

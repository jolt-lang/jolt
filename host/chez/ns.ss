;; namespaces — the namespace value model.
;;
;; The namespace ops (find-ns/resolve/in-ns/…) work over the rt.ss var-table
;; (cells carry ns + name + defined?) and the multimethods.ss chez-current-ns
;; box. A namespace VALUE is a `jns` record carrying its name string — distinct
;; from a map/record so (map? ns) is #f, but the overlay's `ns-name` reads
;; (get ns :name); that's overridden natively in post-prelude.ss (loads after
;; the overlay clobbers it).
;;
;; Loaded LAST from rt.ss. The analyzer bakes a def's target ns at compile time,
;; so a runtime in-ns redirects only *ns* / str-of-ns, not later defs in the
;; same program.

(define-record-type jns (fields name) (nongenerative chez-jns-v1))

;; registry: name-string -> jns. Seeded with the two always-present namespaces;
;; grown by in-ns / create-ns. find-ns ALSO derives existence from the var-table
;; (any cell with that ns), so a namespace that only ever had vars def'd into it
;; is still found.
(define ns-registry (make-hashtable string-hash string=?))
;; ns-registry-mu covers every MUTATION of ns-registry and every WHOLE-TABLE scan
;; of it, on the same split rt.ss spells out for var-table: a strong general
;; hashtable is safe to probe for one key unlocked (a resize publishes a complete
;; new bucket vector and never rewrites the old one, so the worst an unlocked
;; reader sees is a stale miss), but hashtable-keys is not — it reads ht-size,
;; allocates a vector of that length and walks the buckets bounded by both, so a
;; concurrent intern truncates the result and a concurrent remove-ns leaves
;; trailing FILL slots that the caller then hands to string-hash.
;;
;; Interning is double-checked for the same reason jolt-var is: two threads
;; racing (create-ns 'foo) on a name that does not exist yet would otherwise each
;; build their own jns, and find-ns would hand out two objects for one namespace.
(define ns-registry-mu (make-mutex))
(define (intern-ns! name)
  (or (hashtable-ref ns-registry name #f)
      (jolt-with-mutex ns-registry-mu
        (or (hashtable-ref ns-registry name #f)
            (let ((n (make-jns name))) (hashtable-set! ns-registry name n) n)))))

;; --- partly-seeded namespaces ------------------------------------------------
;; A namespace the RUNTIME pre-seeds with native vars while its Clojure overlay
;; is still waiting on a require. clojure.core.async is the one: java/async.ss,
;; java/fibers-async.ss and java/sm.ss def-var! the channel primitives into it at
;; boot (chan, <!, >!, go, thread, the buffers -- 34 vars), and
;; stdlib/clojure/core/async.clj interns the other ~96 (alts!, mult, mix,
;; pub/sub, pipeline, the sequence operators) when a require pulls it off the
;; source roots. Those 34 vars alone satisfy the var-derived existence rule
;; below, so find-ns and all-ns reported the namespace from the first instant,
;; three-quarters empty.
;;
;; Reporting it that way is worse than not reporting it. A caller that SNAPSHOTS
;; namespaces out of all-ns -- an SCI context built by copying ns-interns, a
;; completion or doc index -- captures the bootstrap subset and then stands in
;; for the real namespace with it, while the same program's own (require
;; '[clojure.core.async :as async]) resolves perfectly well; the mismatch
;; surfaces later as "Unable to resolve symbol: async/alts!!". Every other
;; vendored built-in (babashka.fs, babashka.process, clojure.core.rrb-vector) is
;; simply absent from find-ns until it is required, and this joins them: the
;; namespace appears when its overlay loads, complete.
;;
;; Only the two ENUMERATING/lookup entry points consult this. ns-has-vars? and
;; chez-ns-exists? keep answering from the var table, so the loader's
;; already-in-memory arm and the analyzer's "No such namespace" guard are
;; unchanged and a bare clojure.core.async/chan still compiles.
(define ns-deferred (make-hashtable string-hash string=?))
(hashtable-set! ns-deferred "clojure.core.async" #t)
(define (ns-deferred? nm) (hashtable-ref ns-deferred nm #f))
;; What ENDS the deferral: the namespace being declared or loaded, which is
;; ldr-mark-loaded! (loader.ss), in-ns and create-ns. Deliberately NOT
;; intern-ns!, which only materializes the jns OBJECT for a name and is reached
;; by things that are merely describing a var rather than declaring a namespace:
;; (.ns #'clojure.core.async/chan) and a var's :ns metadata both go through it,
;; and printing a var goes through THEM -- so
;; (pr-str (resolve 'clojure.core.async/chan)) used to publish the
;; three-quarters-empty namespace into all-ns, which is exactly the snapshot
;; this is meant to prevent. Materializing the object is not a declaration.
(define (ns-undefer! nm)
  (when (ns-deferred? nm) (jolt-with-mutex ns-registry-mu (hashtable-delete! ns-deferred nm))))
;; The lock covers only the snapshot; callers walk the returned vector outside it.
(define (ns-registry-names)
  (jolt-with-mutex ns-registry-mu (hashtable-keys ns-registry)))
(intern-ns! "user")
(intern-ns! "clojure.core")

;; --- namespace aliases ------------------------------------------------------
;; (require '[ns :as a]) registers a -> ns so the analyzer can resolve a/foo to
;; ns/foo. Keyed by (compile-ns . alias). The requires are pre-registered at
;; analyze time (compile-eval.ss) — analysis precedes eval, so a runtime require
;; no-op is fine. Also drives jolt-ns-aliases below.
;; ns-map-mu covers every MUTATION of the alias / refer / refer-all / exclude
;; tables below and every WHOLE-TABLE scan of them. The single-key READS stay
;; unlocked and that is the whole design: chez-resolve-alias and
;; chez-resolve-refer sit on the analyzer's symbol-resolution path, which runs
;; per symbol per form, and a mutex there would be felt on every compile. It is
;; sound for the same reason var-table's probe is (rt.ss): these are strong
;; general hashtables, so a resize publishes a complete new bucket vector and an
;; unlocked reader's worst case is a stale miss.
;;
;; The writers are require / use / ns-unalias, which run from whatever thread
;; loads a namespace — an nREPL session and the main program at once, say — and
;; unsynchronized inserts into one of these drop mappings, which surfaces as a
;; symbol that will not resolve in a namespace that plainly refers it.
(define ns-map-mu (make-mutex))
;; The alias and refer tables are two levels, cns -> (name -> value), so one
;; namespace's mappings are found without walking every other namespace's:
;; keyed by a (cns . name) pair, ns-aliases, ns-refers and the AOT cache's refer
;; probe each scanned the whole program per call, which made a load that asks
;; once per namespace quadratic in the namespace count (test/ns_scaling_test.clj).
;; A namespace's inner table is made and published under ns-map-mu; readers
;; probe both levels with no lock, by the rule above.
(define (ns-sub-table/locked outer cns)
  (or (hashtable-ref outer cns #f)
      (let ((t (make-hashtable string-hash string=?)))
        (hashtable-set! outer cns t)
        t)))
(define (ns-sub-ref outer cns name)
  (let ((t (hashtable-ref outer cns #f)))
    (and t (hashtable-ref t name #f))))
;; cns's inner table as (keys . vals) vectors read under the lock, or #f
(define (ns-sub-entries outer cns)
  (jolt-with-mutex ns-map-mu
    (let ((t (hashtable-ref outer cns #f)))
      (and t (let-values (((ks vs) (hashtable-entries t))) (cons ks vs))))))
(define ns-alias-table (make-hashtable string-hash string=?))
(define (chez-register-alias! cns alias target)
  (jolt-with-mutex ns-map-mu
    (hashtable-set! (ns-sub-table/locked ns-alias-table cns) alias target)))
(define (chez-resolve-alias cns alias)
  (ns-sub-ref ns-alias-table cns alias))
;; :refer brings an UNQUALIFIED name into cns.  The table value records both
;; the target namespace and the source name so :rename can map local-name to
;; target-ns/source-name; an ns-unmap leaves the tombstone 'unmapped.
(define ns-refer-table (make-hashtable string-hash string=?))
(define (chez-refer-raw cns name) (ns-sub-ref ns-refer-table cns name))
(define (chez-refer-unmapped? cns name) (eq? (chez-refer-raw cns name) 'unmapped))
;; What NAME means in CNS before a refer replaces it: the ns's own var, a refer,
;; or clojure.core's -- the one the compiler falls back on (CORE), or only one
;; the namespace map holds, as the JVM reports replacements (ns-core-mapped-cell).
;; #f if nothing.
;; What NAME means in CNS now, as the compiler would resolve it: during the
;; seed mint a var the walk has not reached is invisible (host-contract.ss
;; hc-mint-visible), so a previous seed's interned var that the new source
;; moved to another namespace and refers is no prior to refuse the refer over.
(define (refer-prior-cell cns name core)
  (let ((own (hc-mint-visible (var-cell-lookup cns name))))
    (if (and own (var-cell-defined? own))
        own
        (let ((r (chez-resolve-refer cns name)))
          (hc-mint-visible
            (if r
                (var-cell-lookup (car r) (cdr r))
                (core cns name)))))))
(define (var-cell-display c) (string-append "#'" (var-cell-ns c) "/" (var-cell-name c)))
;; Namespace.checkReplacement's report, for a refer of NEW over PRIOR: an interned
;; var is kept (REJECTED, silently when the newcomer is clojure.core's), anything
;; else is replaced with a WARNING. Answers whether the refer goes ahead.
(define (refer-replacement-ok? cns name prior new quiet?)
  (cond
    ((or (not prior) (not new) (eq? prior new)) #t)
    ((string=? (var-cell-ns prior) cns)
     (unless (or quiet? (string=? (var-cell-ns new) "clojure.core"))
       (ns-err-println (string-append "REJECTED: attempt to replace interned var "
                                      (var-cell-display prior) " with " (var-cell-display new)
                                      " in " cns ", you must ns-unmap first")))
     #f)
    (else
     (unless quiet?
       (ns-err-println (string-append "WARNING: " name " already refers to: " (var-cell-display prior)
                                      " in namespace: " cns ", being replaced by: "
                                      (var-cell-display new))))
     #t)))
(define (refer-replacement-ok-by-name? cns name prior target src quiet?)
  (cond
    ((not prior) #t)
    ((and (string=? (var-cell-ns prior) target) (string=? (var-cell-name prior) src)) #t)
    ((string=? (var-cell-ns prior) cns)
     (unless (or quiet? (string=? target "clojure.core"))
       (ns-err-println (string-append "REJECTED: attempt to replace interned var "
                                      (var-cell-display prior) " with #'" target "/" src
                                      " in " cns ", you must ns-unmap first")))
     #f)
    (else
     (unless quiet?
       (ns-err-println (string-append "WARNING: " name " already refers to: " (var-cell-display prior)
                                      " in namespace: " cns ", being replaced by: #'"
                                      target "/" src)))
     #t)))
;; (chez-register-refer! cns name target [source-name [quiet?]]). QUIET? for the
;; speculative pre-analysis scan (chez-register-spec!), which the form's own
;; require repeats. A refer that changes what NAME means in CNS moves CNS's
;; resolve epoch (rt.ss jolt-resolve-epoch-in): code compiled against the old
;; var keeps it.
(define (chez-register-refer! cns name target . more)
  (let* ((src (if (pair? more) (car more) name))
         (quiet? (and (pair? more) (pair? (cdr more)) (cadr more)))
         ;; Do not force a pending lazy namespace just to register a build-time
         ;; or pre-analysis :refer mapping; the target loads on first actual use.
         (target-lazy? (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? target)))
         (new-cell (if target-lazy? #f (var-cell-lookup target src)))
         (prior (refer-prior-cell cns name chez-core-refer-cell)))
    (when (if target-lazy?
              (refer-replacement-ok-by-name? cns name (refer-prior-cell cns name ns-core-mapped-cell) target src quiet?)
              (refer-replacement-ok? cns name (refer-prior-cell cns name ns-core-mapped-cell) new-cell quiet?))
      (jolt-with-mutex ns-map-mu
        (hashtable-set! (ns-sub-table/locked ns-refer-table cns) name (cons target src)))
      (when (and prior
                 (if target-lazy?
                     (not (and (string=? (var-cell-ns prior) target) (string=? (var-cell-name prior) src)))
                     (not (eq? prior new-cell))))
        (jolt-ns-resolve-bump! cns)))))
;; refer-all (a bare `use`): cns -> list of fully-referred target ns names. A name
;; not found per-name resolves to the first refer-all target that defines it.
(define ns-refer-all-table (make-hashtable string-hash string=?))
;; A refer-all as require :refer :all and use make it: TARGET's publics, minus
;; EXCL. The runtime require (QUIET? #f) runs after TARGET has loaded and does
;; what the JVM's refer does: it copies the publics TARGET has NOW, one refer
;; per name, so a var TARGET defines later is not referred. Each is reported
;; and moves the resolve epoch as a refer does.
;;
;; The pre-analysis scan (QUIET? #t) runs before TARGET loads, so it can only
;; record "every public of TARGET", looked up when a name resolves; that lets
;; the rest of the form analyze. The runtime require that follows drops that
;; record for its copy.
(define (chez-refer-all! cns target excl quiet?)
  (if quiet?
      (chez-refer-all-live! cns target excl quiet?)
      (begin
        (chez-unregister-refer-all! cns target)
        (for-each (lambda (c)
                    (let ((nm (var-cell-name c)))
                      (when (and (var-cell-defined? c) (not (var-private? c)) (not (member nm excl)))
                        (chez-register-refer! cns nm target nm #f))))
                  (ns-cells-list target)))))
;; Drop TARGET from CNS's live refer-all set, with its excludes. Names it
;; answered may change meaning, so CNS's resolve epoch moves.
(define (chez-unregister-refer-all! cns target)
  (when (jolt-with-mutex ns-map-mu
          (let ((cur (hashtable-ref ns-refer-all-table cns '())))
            (and (member target cur)
                 (begin
                   (hashtable-set! ns-refer-all-table cns (remove target cur))
                   (hashtable-delete! ns-refer-all-exclude-table (cons cns target))
                   #t))))
    (jolt-ns-resolve-bump! cns)))
(define (chez-refer-all-live! cns target excl quiet?)
  (let ((taken (filter (lambda (c)
                         (and (var-cell-defined? c) (not (var-private? c))
                              (not (member (var-cell-name c) excl))
                              (let ((p (refer-prior-cell cns (var-cell-name c) chez-core-refer-cell)))
                                (and p (not (eq? p c))))))
                       (ns-cells-list target))))
    (for-each (lambda (c)
                (let ((nm (var-cell-name c)))
                  (unless (refer-replacement-ok? cns nm (refer-prior-cell cns nm ns-core-mapped-cell) c quiet?)
                    ;; an interned var keeps its name: out of the refer-all
                    (set! excl (cons nm excl)))))
              taken)
    (chez-register-refer-all! cns target)
    (chez-register-refer-all-excludes! cns target excl)
    (unless (null? taken) (jolt-ns-resolve-bump! cns))))
(define (chez-register-refer-all! cns target)
  ;; read-modify-write of a list, so it is one step: two threads `use`-ing
  ;; different namespaces into one cns would otherwise each cons onto the value
  ;; they read and the second write would drop the first's target.
  (jolt-with-mutex ns-map-mu
    (let ((cur (hashtable-ref ns-refer-all-table cns '())))
      (unless (member target cur)
        (hashtable-set! ns-refer-all-table cns (cons target cur))))))
;; :use with :exclude drops names from the refer-all set: (cns . target) ->
;; (name -> #t). An excluded name is skipped for that target in the refer-all
;; walk, so resolution falls through to an earlier refer-all target (or fails)
;; exactly as load-lib's filtered refer leaves the prior mapping in place.
(define ns-refer-all-exclude-table (make-hashtable equal-hash equal?))
(define (chez-register-refer-all-excludes! cns target names)
  (when (pair? names)
    (jolt-with-mutex ns-map-mu
      (let ((h (or (hashtable-ref ns-refer-all-exclude-table (cons cns target) #f)
                   (let ((h (make-hashtable string-hash string=?)))
                     (hashtable-set! ns-refer-all-exclude-table (cons cns target) h)
                     h))))
        (for-each (lambda (n) (hashtable-set! h n #t)) names)))))
(define (chez-refer-all-excluded? cns target name)
  (let ((h (hashtable-ref ns-refer-all-exclude-table (cons cns target) #f)))
    (and h (hashtable-ref h name #f) #t)))
(define (chez-resolve-refer cns name)
  (let ((r (chez-refer-raw cns name)))
    (cond
     ((eq? r 'unmapped) #f)
     (r r)
     (else
      (let loop ((ts (hashtable-ref ns-refer-all-table cns '())))
        (cond ((null? ts) #f)
              ((and (not (chez-refer-all-excluded? cns (car ts) name))
                    (let ((c (var-cell-lookup (car ts) name))) (and c (var-cell-defined? c))))
               (cons (car ts) name))
              (else (loop (cdr ts)))))))))
;; --- libspec parsing (shared by the loader + compile-eval) ------------------
;; A libspec is one of: a bare symbol `foo`; a vector `[foo :as f :refer [x]]`;
;; or a LIST with keyword options `(foo :only [x])` (jolt superset — see below).
;; parse-libspec returns (target-name . opts) where opts is an alist of
;; (keyword-name-string . value-form), or #f if `spec` isn't a recognizable
;; libspec. This is the single spec->target+opts parser routed through by
;; ns-load+register (the one require/use body below), chez-register-spec!, and —
;; via it — ce-scan-requires! (compile-eval.ss).
;;
;; JOLT SUPERSET: a bare LIST libspec — (ns :only [x]) or (ns :as a) — is
;; accepted here. On reference Clojure this shape is FATAL: the list is treated
;; as a prefix list whose second element must be a lib, so a keyword there throws
;; "Don't know how to create ISeq from: clojure.lang.Keyword". Accepting it is a
;; safe superset — no JVM-valid program changes meaning — and keeps the loader's
;; expand-spec consistent with this parser (both treat a list with a keyword
;; second element as one libspec). A list whose second element is NOT a keyword
;; stays a PREFIX list (JVM parity): (clojure [string :as str]).
(define (spec-items spec)
  (cond ((pvec? spec) (seq->list spec))
        ((or (cseq? spec) (empty-list-t? spec)) (seq->list spec))
        ((symbol-t? spec) (list spec))
        (else '())))

(define (parse-libspec spec)
  (let ((items (spec-items spec)))
    (and (pair? items) (symbol-t? (car items))
         (let loop ((xs (cdr items)) (opts '()))
           (cond ((or (null? xs) (null? (cdr xs))) (cons (symbol-t-name (car items)) (reverse opts)))
                 ((keyword? (car xs))
                  (loop (cddr xs) (cons (cons (keyword-t-name (car xs)) (cadr xs)) opts)))
                 (else (cons (symbol-t-name (car items)) (reverse opts))))))))

;; A LIST-shaped spec is a PREFIX list (not a single libspec) iff its second
;; element is NOT a keyword — the JVM (clojure [string :as str]) form. A list
;; whose second element IS a keyword is the list-libspec superset above.
(define (prefix-list-items? items)
  (and (pair? items) (symbol-t? (car items))
       (pair? (cdr items))
       (not (keyword? (cadr items)))))

;; A libspec under a prefix joins onto it: a bare symbol `string` ->
;; `prefix.string`, a vector `[string :as s]` -> `[prefix.string :as s]`.
(define (prefix-join prefix lib)
  (cond
    ((symbol-t? lib) (jolt-symbol #f (string-append prefix "." (symbol-t-name lib))))
    ((pvec? lib)
     (let ((items (seq->list lib)))
       (if (and (pair? items) (symbol-t? (car items)))
           (apply jolt-vector (jolt-symbol #f (string-append prefix "." (symbol-t-name (car items)))) (cdr items))
           lib)))
    (else lib)))

;; A require/use spec -> the list of single libspecs it stands for. A prefix
;; list expands to one spec per sub-lib; both the LIST spelling
;; (clojure [string :as str]) and the VECTOR spelling
;; [clj-uuid [bitmop :as bitmop] …] are prefix lists on the JVM — a vector is a
;; single libspec only when its second element is a keyword or absent. The old
;; single-libspec read of the vector form required the PREFIX itself — for
;; clj-uuid, a silent self-require mid-load — and dropped every sub-spec.
;; Shared by ns-load+register, the build driver's expand-spec (loader.ss) and the
;; compile-env alias pre-scan.
(define (expand-libspec s)
  (cond
    ((or (cseq? s) (empty-list-t? s) (pvec? s))
     (let ((items (seq->list s)))
       (if (prefix-list-items? items)
           (map (lambda (lib) (prefix-join (symbol-t-name (car items)) lib)) (cdr items))
           (list s))))
    (else (list s))))

;; An alias may be registered twice for the SAME target (a namespace re-loaded,
;; two specs agreeing); pointing an existing alias at a different namespace is
;; the JVM's Namespace.addAlias IllegalStateException. One check for `alias` and
;; for a libspec's :as / :as-alias, which load-lib routes through `alias` too.
(define (ns-alias-check! cns alias target)
  (let ((existing (chez-resolve-alias cns alias)))
    (when (and existing (not (string=? existing target)))
      (throw-jvm (quote IllegalStateException)
                 (string-append "Alias " alias " already exists in namespace " cns
                                ", aliasing " existing)))))
;; The symbol names of a libspec option's name list, or '() when it is not one.
(define (libspec-names v)
  (if (or (pvec? v) (cseq? v) (empty-list-t? v))
      (map symbol-t-name (filter symbol-t? (seq->list v)))
      '()))
;; clojure.core/refer's check on each name it is asked to refer by name (:only,
;; :refer [..]): the target must hold a PUBLIC var by that name, else
;; IllegalAccessError "x is not public" / "x does not exist" — raised before
;; anything is mapped for that name, as the JVM's refer does (jolt#1095).
(define (refer-name-check! target nm)
  (let ((c (var-cell-lookup target nm)))
    (cond
      ((not (and c (var-cell-defined? c)))
       (jolt-throw (jolt-host-throwable "java.lang.IllegalAccessError"
                                        (string-append nm " does not exist"))))
      ((var-private? c)
       (jolt-throw (jolt-host-throwable "java.lang.IllegalAccessError"
                                        (string-append nm " is not public")))))))
;; Register a parsed libspec's :as alias + :refer/:only names under `cns`, with
;; the :exclude and :rename that qualify them: load-lib hands refer every one of
;; :only/:exclude/:rename, so (require '[a.b :refer [x] :rename {x y}]) binds y
;; and not x, and (require '[a.b :refer :all :exclude [x]]) leaves x out. Both
;; used to be dropped here — :rename was honoured only by a bare (refer …), and
;; :exclude only by a `use` that spelled no :refer key at all.
;; check-alias? is #f for compile-eval.ss's pre-analysis scan, which registers
;; a form's aliases speculatively before the form runs; the collision is the
;; runtime require's to raise, where the JVM raises it and a catch can see it.
(define (chez-register-spec! cns spec . more)
  (let ((parsed (parse-libspec spec))
        (check-alias? (or (null? more) (car more))))
    (when parsed
      (let* ((target (car parsed))
             (opts (cdr parsed))
             (excl (let ((e (assoc "exclude" opts))) (if e (libspec-names (cdr e)) '())))
             (rename (let ((r (assoc "rename" opts))) (and r (pmap? (cdr r)) (cdr r))))
             ;; the local name a source name is referred under
             (local (lambda (nm)
                      (let ((renamed (and rename (jolt-get rename (jolt-symbol #f nm)))))
                        (if (symbol-t? renamed) (symbol-t-name renamed) nm)))))
        (for-each
          (lambda (opt)
            (let ((k (car opt)) (v (cdr opt)))
              (cond
                ;; :as-alias aliases exactly like :as (clojure.core load-lib does
                ;; the same `alias` call for both); what differs is that it does not
                ;; load the target — see ns-load+register.
                ((or (string=? k "as") (string=? k "as-alias"))
                 (when (symbol-t? v)
                   (when check-alias? (ns-alias-check! cns (symbol-t-name v) target))
                   (chez-register-alias! cns (symbol-t-name v) target)))
                ;; :refer (require) and :only (use) both bring unqualified names
                ;; into cns resolving to target/name.
                ((or (string=? k "refer") (string=? k "only"))
                 (cond
                   ;; :refer :all — every public var, minus :exclude; a :rename'd
                   ;; name is excluded from the walk and referred per-name under
                   ;; its local name, since the per-name table is consulted first.
                   ((and (keyword? v) (string=? (keyword-t-name v) "all"))
                    (let ((renamed (if rename
                                       (map symbol-t-name
                                            (filter symbol-t? (seq->list (jolt-keys rename))))
                                       '())))
                      (chez-refer-all! cns target (append excl renamed) (not check-alias?))
                      (for-each (lambda (nm) (chez-register-refer! cns (local nm) target nm (not check-alias?)))
                                renamed)))
                   ;; A set, map, string or other keyword is clojure.core/refer's
                   ;; refusal, raised before anything is referred: :refer #{a}
                   ;; reads like a list of names but is not Sequential.
                   ((not (or (jolt-nil? v) (jolt-sequential? v)))
                    (throw-jvm (quote Exception)
                               ":only/:refer value must be a sequential collection of symbols"))
                   ;; :refer [a b] or :refer (a b) — both forms list names to bring in.
                   ((or (pvec? v) (cseq? v) (empty-list-t? v))
                    (let ((lazy-pending? (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? target))))
                      (for-each (lambda (nm)
                                  (unless (member nm excl)
                                    ;; not in the speculative pre-analysis scan, nor
                                    ;; when target was deferred as a pending lazy AOT ns
                                    ;; (whose refers were already validated at compile time)
                                    (when (and check-alias? (not lazy-pending?))
                                      (refer-name-check! target nm))
                                    (chez-register-refer! cns (local nm) target nm
                                                          (not check-alias?))))
                                (libspec-names v)))))))))
          opts)))))

;; --- require / use ----------------------------------------------------------
;; ONE implementation, here, beside the spec parser it shares. Loading a target
;; is a SEAM rather than a second copy of require, because not every runtime
;; with namespaces has a loader: the seed mint (bootstrap.ss), the gambit seed
;; generator and the .ss unit harnesses load rt.ss without loader.ss, and there
;; `require` registers the specs and loads nothing. loader.ss installs the load
;; step, and the same body then loads. Either way `require` means one thing.
;;
;; Two install-once seams:
;;   ns-load-target!   (target force-named?)  read + initialize the namespace
;;   ns-with-load-opts (flags k)              bind the loader's :reload /
;;                                            :reload-all / :verbose options
;;                                            around the whole call, then
;;                                            (k force-named?)
(define ns-load-target! #f)
(define (set-ns-load-target! f) (set! ns-load-target! f))
(define ns-with-load-opts #f)
(define (set-ns-with-load-opts! f) (set! ns-with-load-opts f))
;;   ns-verbose-libspec (target opts use?)     :verbose's report of what a
;;                                            libspec does after its load: the
;;                                            in-ns / alias / refer lines
;;                                            clojure.core's load-lib prints
(define ns-verbose-libspec #f)
(define (set-ns-verbose-libspec! f) (set! ns-verbose-libspec f))

;; The keyword flags clojure.core's load-libs collects out of the arg list before
;; the libspecs. Their meaning belongs to the load step, so the names travel to
;; ns-with-load-opts rather than being interpreted here.
(define (ns-flag-names specs)
  (let loop ((xs specs) (acc '()))
    (cond ((null? xs) (reverse acc))
          ((keyword? (car xs)) (loop (cdr xs) (cons (keyword-t-name (car xs)) acc)))
          (else (loop (cdr xs) acc)))))

;; Load each expanded libspec's target (no-op if baked, already loaded, or there
;; is no loader), register its :as/:refer under the caller ns, and — for `use`
;; (use? #t) — refer every public var when the spec has no :only/:refer filter.
;; Target + opts both come from parse-libspec above, the single spec->target+opts
;; parser this, chez-register-spec! and ce-scan-requires! (compile-eval.ss) all
;; route through.
(define (ns-load+register specs force-named? use?)
  (for-each
    (lambda (s0)
      (for-each
        (lambda (s)
          (let* ((parsed (parse-libspec s))
                 (target (and parsed (car parsed)))
                 (opt-names (if parsed (map car (cdr parsed)) '()))
                 ;; :as-alias establishes the alias WITHOUT loading the target — for
                 ;; a namespace that may not exist yet, or exists only to qualify
                 ;; keywords. clojure.core's load-lib picks the loader with
                 ;; `need-ns (or as use)`, falling to (create-ns lib) when the spec
                 ;; is :as-alias and neither — so a spec that also carries :as, or
                 ;; that arrives through `use`, still loads.
                 (alias-only? (and target
                                   (member "as-alias" opt-names)
                                   (not (member "as" opt-names))
                                   (not use?))))
            (cond
              ((not target) #f)
              (alias-only? (intern-ns! target))   ; create-ns, without loading
              ((not ns-load-target!) #f)          ; no loader here — aliases only
              (else (ns-load-target! target force-named?)))
            (when (and target ns-verbose-libspec)
              (ns-verbose-libspec target (cdr parsed) use?))
            (chez-register-spec! (chez-current-ns) s)
            (when (and use? target
                       (not (or (member "only" opt-names) (member "refer" opt-names))))
              ;; [ns :exclude [names]] — the excluded names stay OUT of the
              ;; refer-all set (load-lib applies the same filter to its refer).
              (let ((excl (assoc "exclude" (cdr parsed))))
                (chez-refer-all! (chez-current-ns) target
                                 (if excl (map symbol-t-name (filter symbol-t? (seq->list (cdr excl)))) '())
                                 #f)))))
        (expand-libspec s0)))
    specs))

(define (ns-require+use specs use?)
  (let* ((flags (ns-flag-names specs))
         (real (filter (lambda (s) (not (keyword? s))) specs))
         (k (lambda (force-named?) (ns-load+register real force-named? use?))))
    (if ns-with-load-opts (ns-with-load-opts flags k) (k #f)))
  jolt-nil)

(define (jolt-require . specs) (ns-require+use specs #f))
;; use = require + refer ALL of the target's public vars, unless an explicit
;; :only/:refer filter is given (which chez-register-spec! handles per-name).
(define (jolt-use . specs) (ns-require+use specs #t))

;; a namespace designator -> its name string (a jns or a symbol; the corpus never
;; passes a bare string). Anything else is refused HERE, with the throw the JVM
;; makes for it: nil is its NullPointerException (Namespace.find hashes the key),
;; and any other value is the failed cast to Symbol. Without these two arms a bad
;; designator reached symbol-t-name — a bare Chez record accessor — and escaped as
;; a condition with no jolt class and no message at all, printing as
;; #object[:object]. (ns-name nil) is a plausible slip in any macro that reads a
;; :ns out of metadata, and it said nothing whatsoever about what went wrong.
;; A namespace is found by the whole symbol, so 'x/user names one called x/user and
;; never user.
(define (ns-desig->name d)
  (cond ((jns? d) (jns-name d))
        ((symbol-t? d)
         (let ((ns (jolt-namespace d)))
           (if (jolt-nil? ns) (symbol-t-name d) (string-append ns "/" (symbol-t-name d)))))
        ((jolt-nil? d)
         (jolt-throw (jolt-host-throwable "java.lang.NullPointerException"
                                          (jolt-null-invoke "Object.hashCode()" "key"))))
        (else
         (jolt-throw (jolt-host-throwable
                      "java.lang.ClassCastException"
                      (string-append "class " (jolt-class-label d)
                                     " cannot be cast to class clojure.lang.Symbol"))))))

;; --- namespaces whose code loads on demand (#2196) --------------------------
;; The jolt binary loads clojure.pprint, clojure.repl and clojure.main together
;; on first use (unit "prelude-tools"). Each unit is the fasl
;; "lazy:NAME" in the embedded blob, registered by the build at the point in the
;; boot where its forms used to run (build.ss bld-emit-seed-split!). Its code
;; loads the first time anything reaches one of its namespaces: a require
;; (loader.ss load-namespace**), a namespace lookup (ns-has-vars? below), a var
;; looked up or interned in it, its vars read (rt.ss var-table-miss-hook,
;; ns-cells-list). A runtime with no units --
;; a source boot, an app build, Gambit -- registers none, and a var-table miss
;; pays one test of a #f hook.
;;
;; A unit: #(name state namespaces ns deps). STATE is pending, loading or loaded.
;; NS is the namespace current where the unit was registered, which its forms
;; ran in when they were part of the boot (a defmulti interns into it).
;; DEPS is a list of namespace names whose own lazy units must load before U's
;; fasl executes (empty for seed units, populated for app lazy units).
(define lazy-ns-unit-mu (make-mutex))
(define lazy-ns-unit-by-ns (make-hashtable string-hash string=?))
(define lazy-ns-units '())
(define (lazy-ns-unit-namespaces u) (vector-ref u 2))
(define (lazy-ns-unit-deps u) (if (fx>? (vector-length u) 4) (vector-ref u 4) '()))
;; Optional hooks installed by host-static.ss (lib-with-install-ns-mark) and
;; loader.ss (ldr-mark-loaded!) once they load.
(define lazy-ns-unit-load-wrapper (lambda (ns thunk) (thunk)))
(define (set-lazy-ns-unit-load-wrapper! f) (set! lazy-ns-unit-load-wrapper f))
(define lazy-ns-unit-on-loaded! (lambda (ns) #f))
(define (set-lazy-ns-unit-on-loaded! f) (set! lazy-ns-unit-on-loaded! f))
(define (ns-lazy-unit-pending? nm)
  (let ((u (hashtable-ref lazy-ns-unit-by-ns nm #f)))
    (and u (not (lazy-ns-unit-loaded? u)))))
(define (ns-lazy-unit-known? nm)
  (and (hashtable-ref lazy-ns-unit-by-ns nm #f) #t))
(define (register-lazy-ns-unit! name namespaces . more)
  (let* ((deps (if (pair? more) (car more) '()))
         (u (vector name 'pending namespaces (chez-current-ns) deps)))
    (set! lazy-ns-units (cons u lazy-ns-units))
    (for-each (lambda (nm) (hashtable-set! lazy-ns-unit-by-ns nm u)) namespaces)
    (when (null? (cdr lazy-ns-units))
      (add-var-table-miss-hook! (lambda (ns k) (ns-lazy-unit-hook ns)))
      (add-lazy-ns-hooks! ns-lazy-unit-pending? ns-lazy-unit-hook))
    ;; Any var-cells already interned for these namespaces before registration
    ;; (e.g. from boot prologue literals or data readers) must be marked 'lazy
    ;; so first deref/invoke forces the unit instead of reading unbound.
    (for-each jolt-mark-lazy-ns-cells! namespaces)))
(define (lazy-ns-units-namespaces)
  (jolt-with-mutex lazy-ns-unit-mu
    (vector->list (hashtable-keys lazy-ns-unit-by-ns))))
;; #f only for a registered unit whose code is not in yet.
(define (lazy-ns-unit-loaded? u)
  (or (not u)
      (and (eq? (vector-ref u 1) 'loaded) (begin (memory-order-acquire) #t))))
;; Chez's fasl loader and io.ss's blob reader, found by name: Gambit shares
;; this file and registers no units.
(define (lazy-ns-unit-load-code! u)
  (let* ((name (vector-ref u 0))
         (fetch (sa-baked-global 'jolt-embedded-fasl))
         (bv (and (procedure? fetch) (fetch (string-append "lazy:" name))))
         (dbg (getenv "JOLT_DEBUG_LAZY_UNITS")))
    (unless bv
      (error 'jolt (string-append "the lazy unit lazy:" name " is not in this binary")))
    (when dbg
      (display (string-append "jolt: loading lazy unit " name "\n") (current-error-port))
      ;; =trace names who asked: the frames, innermost first
      (when (equal? dbg "trace")
        (let ((frames (sa-baked-global 'sa-continuation-frame-names)))
          (when (procedure? frames)
            (for-each (lambda (n)
                        (display "  " (current-error-port))
                        (display n (current-error-port))
                        (newline (current-error-port)))
                      (frames))))))
    (let ((primary (and (pair? (lazy-ns-unit-namespaces u)) (car (lazy-ns-unit-namespaces u)))))
      (jolt-with-ns-bound
        (lambda ()
          (set-chez-ns! (vector-ref u 3))
          ;; compiled code: its literals register strongly (fn-form-registry.ss)
          (let ((run (lambda ()
                       (jolt-with-fn-forms-transient #f
                         (lambda () ((sa-baked-global 'load-compiled-from-port) (open-bytevector-input-port bv)))))))
            (if primary (lazy-ns-unit-load-wrapper primary run) (run))))))))
;; Load U's code if it is not in. Another thread's load holds the mutex until it
;; is done, so taking it waits for that load; this thread's own (a trigger from
;; inside the unit's top level) re-enters the recursive mutex, finds it loading
;; and returns. Answers #t when this call loaded U.
(define (ensure-lazy-ns-unit! u)
  (and
    (not (lazy-ns-unit-loaded? u))
    (jolt-with-mutex lazy-ns-unit-mu
      ;; loading on this thread (a trigger from inside the unit) or loaded by
      ;; the thread this one waited for: nothing to do here
      (and
        (eq? (vector-ref u 1) 'pending)
        (begin
        (vector-set! u 1 'loading)
        (let ((ok #f))
          (dynamic-wind
            jolt-finally-in
            (lambda ()
              ;; Load declared dependency lazy units first so top-level code in
              ;; this unit sees all required namespaces initialized in order.
              (for-each ns-lazy-unit-hook (lazy-ns-unit-deps u))
              ;; no collection mid-load (sa-call-deferring-collections): the
              ;; load is a 12-27MB burst made while the program is paused
              ;; wherever it asked, and collections inside it age the
              ;; program's live objects, not the load's
              (sa-call-deferring-collections (* 64 1024 1024)
                (lambda () (lazy-ns-unit-load-code! u)))
              (for-each lazy-ns-unit-on-loaded! (lazy-ns-unit-namespaces u))
              (for-each jolt-clear-lazy-ns-cells! (lazy-ns-unit-namespaces u))
              (set! ok #t))
            (lambda ()
              (if ok
                  (begin (memory-order-release) (vector-set! u 1 'loaded))
                  ;; a load that raised stays pending: the next use tries again
                  (vector-set! u 1 'pending))))
          ok))))))
;; NM's unit, loaded if it is pending: #t when that made NM's code available.
;; Only a miss pays for it, so a namespace that exists never reaches it.
(define (ns-lazy-unit-hook nm)
  (let ((u (hashtable-ref lazy-ns-unit-by-ns nm #f)))
    (and u
         (not (lazy-ns-unit-loaded? u))
         (begin (ensure-lazy-ns-unit! u) (lazy-ns-unit-loaded? u)))))
(define (ns-has-vars? nm)
  (or (hashtable-ref ns-has-vars-set nm #f)
      (and (ns-lazy-unit-hook nm)
           (hashtable-ref ns-has-vars-set nm #f))))

;; Does this NAME string denote a live namespace? Same rule find-ns uses (the
;; registry, or any var interned under the name), without the designator
;; conversion — callers that already hold a name string.
(define (chez-ns-exists? nm)
  (and (string? nm)
       (or (and (hashtable-ref ns-registry nm #f) #t)
           (ns-has-vars? nm)
           (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? nm) #t)
           #f)))

;; The ONE namespace lookup by name string: the jns for NM, or #f. Image (and
;; seed) namespaces are registered lazily -- their vars are in the var table from
;; boot, but no jns sits in ns-registry until something asks for one -- so a
;; lookup that probes ns-registry alone misses a namespace that is plainly loaded:
;; (require 'clojure.set) (intern 'clojure.set 'zz 1) said "No namespace:
;; clojure.set found" until a find-ns happened to materialize it. Every "does this
;; namespace exist" check that wants the jns goes through here.
(define (ns-lookup nm)
  ;; the deferral answers BEFORE the registry, not after it: a jns object for
  ;; the name may already exist because something described one of its vars
  ;; (see ns-undefer!), and that is not the namespace being there.
  (and (not (ns-deferred? nm))
       (or (hashtable-ref ns-registry nm #f)
           (and (ns-has-vars? nm) (intern-ns! nm))
           (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? nm) (intern-ns! nm)))))

;; find-ns, create-ns, in-ns and remove-ns take a Symbol, and a Namespace is none.
(define (ns-symbol->name d)
  (if (jns? d)
      (throw-jvm (quote ClassCastException)
                 "class clojure.lang.Namespace cannot be cast to class clojure.lang.Symbol")
      (ns-desig->name d)))
(define (jolt-find-ns desig)
  (or (ns-lookup (ns-symbol->name desig)) jolt-nil))

(define (jolt-the-ns desig)
  (if (jns? desig) desig
      (let ((n (jolt-find-ns desig)))
        (if (jns? n) n (throw-jvm (quote Exception) (string-append "No namespace: " (jolt-final-str desig) " found"))))))

;; create-ns / in-ns DECLARE the namespace, so both end a deferral (above).
(define (jolt-create-ns desig)
  (let ((nm (ns-symbol->name desig))) (ns-undefer! nm) (intern-ns! nm)))

;; in-ns: register + switch the current ns + re-bind *ns* + return the jns. This
;; updates only the RUNTIME current ns — subsequent defs in the same program were
;; already ns-baked by the analyzer, so it does not redirect them. It is enough
;; for *ns* / str-of-ns to track the switch.
;; ns-entered-hook: called by in-ns with the namespace's name. The loader
;; (loader.ss) installs one that records which file a namespace was loaded from,
;; so a :reload that cannot find it on the source roots can say so; ns.ss is also
;; loaded by runtimes with no loader, where it stays a no-op.
(define ns-entered-hook (lambda (nm) #f))
(define (set-ns-entered-hook! f) (set! ns-entered-hook f))

(define (jolt-in-ns desig)
  (let* ((nm (ns-symbol->name desig)) (_ (ns-undefer! nm)) (n (intern-ns! nm)))
    (jolt-force-lazy-ns! nm)
    ;; set the THREAD-LOCAL current ns; *ns* reads derive from it (dyn-binding.ss),
    ;; so this is per-thread — concurrent nREPL sessions don't clobber each other.
    ;; A binding conveyed from another thread is that thread's own, and in-ns is a
    ;; set! of it.
    (let ((f (and star-ns-cell (dyn-find-binding-frame star-ns-cell))))
      (when f (dyn-check-owner f star-ns-cell)))
    (set-chez-ns! nm)
    (ns-entered-hook nm)
    n))

;; ns-name: a namespace's name as a (no-ns) symbol. Overrides the overlay (which
;; reads (get ns :name) = nil on a jns record) — wired in via post-prelude.ss.
(define (jolt-ns-name desig)
  (jolt-symbol #f (jns-name (jolt-the-ns desig))))

(define ns-lazy-extra-names-hook (lambda () '()))
(define (set-ns-lazy-extra-names-hook! f) (set! ns-lazy-extra-names-hook f))

(define (jolt-all-ns)
  (let ((seen (make-hashtable string-hash string=?)))
    (vector-for-each (lambda (k) (unless (ns-deferred? k) (hashtable-set! seen k #t)))
                     (ns-registry-names))
    ;; the ns-cells index's keys ARE the namespaces with interned vars — the
    ;; whole-table cell scan this replaces cost O(total vars) per all-ns call.
    ;; A deferred namespace is held back until its overlay interns it (above).
    (vector-for-each (lambda (k) (unless (ns-deferred? k) (hashtable-set! seen k #t)))
                     (ns-index-names))
    ;; and the namespaces of lazy units and lazy AOT namespaces: listed without
    ;; loading their code, which reading one's vars does (rt.ss ns-cells-list)
    (for-each (lambda (k) (hashtable-set! seen k #t)) (lazy-ns-units-namespaces))
    (for-each (lambda (k) (hashtable-set! seen k #t)) (ns-lazy-extra-names-hook))
    (list->cseq (map intern-ns! (vector->list (hashtable-keys seen))))))

;; ns-publics / ns-map / ns-interns: a {sym -> var-cell} jolt map built by scanning
;; the var-table for defined cells in the namespace. ns-interns/ns-map keep every
;; var; ns-publics drops the ones marked ^:private (defn-/def ^:private), like the
;; JVM. ns-aliases is an empty map (map? is true).
(define kw-private (keyword #f "private"))
(define (var-private? c)
  (let ((m (var-cell-meta c)))
    (and m (jolt-truthy? (jolt-get m kw-private)))))
;; A namespace maps class names as well as vars, and the JVM keeps the two apart:
;; a class mapping is an IMPORT, never an intern, so ns-interns / ns-publics /
;; ns-map's intern layer must skip it. jolt holds a class mapping as a cell —
;; (:import ...) binds the short name, deftype/defrecord binds its own name, and
;; the class model registers a token for every class it knows in clojure.core —
;; so without this the tokens leak into every namespace as refers and shadow
;; ns-imports' entry for the same name. That model is not loaded where this file
;; is, so it starts as "no cell is one" and host-static-classes.ss replaces it.
(define ns-cell-class-mapping? (lambda (c) #f))
(define (ns-vars-pmap-when nm keep?)
  ;; the namespace's own bucket (rt.ss ns-cells-index): O(vars in nm), where a
  ;; var-table-cells scan cost O(every var in the image) per call
  ;;
  ;; The order is the JVM's. Its ns-interns / ns-publics are filter-key over the
  ;; namespace's mapping table, a PersistentHashMap, reduced into {}: the keys
  ;; come out in hash order, and a result of 8 or fewer is an array map holding
  ;; them in that order. clojure.test's test-all-vars runs tests in exactly this
  ;; order, so definition order here reordered a namespace's test output.
  (let ((h empty-pmap-hash))
    (for-each
      (lambda (c)
        (when (and (var-cell-defined? c) (keep? c) (not (ns-cell-class-mapping? c)))
          (set! h (pmap-put-hash h (jolt-symbol #f (var-cell-name c)) c))))
      (ns-cells-list nm))
    (if (fx>? (pmap-cnt h) 8)
        h
        (pmap-fold-fwd h (lambda (k v acc) (jolt-assoc acc k v)) (jolt-hash-map)))))
(define (ns-vars-pmap nm) (ns-vars-pmap-when nm (lambda (c) #t)))
;; The name of a namespace that exists. ns-publics, ns-interns, ns-map,
;; ns-refers, ns-aliases and ns-imports all go through the-ns on the JVM, so a
;; missing one throws "No namespace: x found" there. Reading its name straight
;; off the designator answered {} instead (ns-map and ns-refers: clojure.core's
;; whole table), and clojure.test's test-ns, built on ns-interns, then reported a
;; namespace that never loaded as one with no tests.
(define (ns-existing-name desig) (jns-name (jolt-the-ns desig)))
(define (jolt-ns-publics desig) (ns-vars-pmap-when (ns-existing-name desig) (lambda (c) (not (var-private? c)))))
(define (jolt-ns-interns desig) (ns-vars-pmap (ns-existing-name desig)))

;; ns-aliases: the {alias-sym -> ns-value} registered under `desig`
;; (default the current ns) via require :as / alias. Reads ns-alias-table.
(define (jolt-ns-aliases . desig)
  (let ((cns (if (pair? desig) (ns-existing-name (car desig)) (chez-current-ns)))
        (m (jolt-hash-map)))
    (jolt-force-lazy-ns! cns)
    (let ((es (ns-sub-entries ns-alias-table cns)))
      (when es
        (vector-for-each
          (lambda (alias target)
            (set! m (jolt-assoc m (jolt-symbol #f alias) (intern-ns! target))))
          (car es) (cdr es))))
    m))

;; ns-refers: the {sym -> var} referred into `desig` via refer/use, plus the
;; implicit refer-clojure every namespace gets — clojure.core's publics are
;; visible everywhere, minus names the ns interns itself (an intern replaces
;; the mapping in the JVM's namespace table).
(define (jolt-ns-refers desig)
  (let* ((cns (ns-existing-name desig))
         (_ (jolt-force-lazy-ns! cns))
         (m (if (string=? cns "clojure.core")
                (jolt-hash-map)
                (pmap-fold (ns-vars-pmap-when "clojure.core"
                                              (lambda (c) (not (var-private? c))))
                           (lambda (k v acc)
                             (let ((local (var-cell-lookup cns (symbol-t-name k))))
                               (if (or (and local (var-cell-defined? local))
                                       (not (chez-core-visible? cns (symbol-t-name k))))
                                   acc
                                   (jolt-assoc acc k v))))
                           (jolt-hash-map)))))
     (let ((es (ns-sub-entries ns-refer-table cns)))
       (when es
         (vector-for-each
           (lambda (name ref)
             (let ((c (and (pair? ref) (var-cell-lookup (car ref) (cdr ref)))))
               (when c (set! m (jolt-assoc m (jolt-symbol #f name) c)))))
           (car es) (cdr es))))
     ;; refer-all: merge all public vars from :refer :all namespaces
     (let ((all-refs (hashtable-ref ns-refer-all-table cns #f)))
       (when all-refs
         (set! m
               (fold-left
                (lambda (acc target-ns)
                  (let ((publics (ns-vars-pmap-when target-ns
                                                   (lambda (c) (not (var-private? c))))))
                     (pmap-fold
                      publics
                      (lambda (k v acc)
                        (let ((nm (symbol-t-name k)))
                          (if (or (jolt-contains? acc (jolt-symbol #f nm))
                                  (chez-refer-all-excluded? cns target-ns nm))
                              acc
                              (jolt-assoc acc (jolt-symbol #f nm) v))))
                      acc)))
                m
                all-refs))))
     m))

;; ns-imports: clojure.core auto-imports the 96 public java.lang classes into
;; every ns. jolt has no classloader, but returns that map (short symbol ->
;; canonical class-name token) so (count (ns-imports 'user)) = 96 like the JVM.
(define jolt-default-import-names
  '("AbstractMethodError" "Appendable" "ArithmeticException" "ArrayIndexOutOfBoundsException"
    "ArrayStoreException" "AssertionError" "BigDecimal" "BigInteger" "Boolean" "Byte"
    "Callable" "CharSequence" "Character" "Class" "ClassCastException" "ClassCircularityError"
    "ClassFormatError" "ClassLoader" "ClassNotFoundException" "CloneNotSupportedException"
    "Cloneable" "Comparable" "Compiler" "Deprecated" "Double" "Enum"
    "EnumConstantNotPresentException" "Error" "Exception" "ExceptionInInitializerError" "Float"
    "IllegalAccessError" "IllegalAccessException" "IllegalArgumentException"
    "IllegalMonitorStateException" "IllegalStateException" "IllegalThreadStateException"
    "IncompatibleClassChangeError" "IndexOutOfBoundsException" "InheritableThreadLocal"
    "InstantiationError" "InstantiationException" "Integer" "InternalError" "InterruptedException"
    "Iterable" "LinkageError" "Long" "Math" "NegativeArraySizeException" "NoClassDefFoundError"
    "NoSuchFieldError" "NoSuchFieldException" "NoSuchMethodError" "NoSuchMethodException"
    "NullPointerException" "Number" "NumberFormatException" "Object" "OutOfMemoryError" "Override"
    "Package" "Process" "ProcessBuilder" "Readable" "Runnable" "Runtime" "RuntimeException"
    "RuntimePermission" "SecurityException" "SecurityManager" "Short" "StackOverflowError"
    "StackTraceElement" "StrictMath" "String" "StringBuffer" "StringBuilder"
    "StringIndexOutOfBoundsException" "SuppressWarnings" "System" "Thread" "Thread$State"
    "Thread$UncaughtExceptionHandler" "ThreadDeath" "ThreadGroup" "ThreadLocal" "Throwable"
    "TypeNotPresentException" "UnknownError" "UnsatisfiedLinkError" "UnsupportedClassVersionError"
    "UnsupportedOperationException" "VerifyError" "VirtualMachineError" "Void"))
;; Four of the 96 are not java.lang, so the canonical name is not derivable from
;; the short one for all of them.
(define jolt-default-import-overrides
  '(("BigDecimal" . "java.math.BigDecimal")
    ("BigInteger" . "java.math.BigInteger")
    ("Callable"   . "java.util.concurrent.Callable")
    ("Compiler"   . "clojure.lang.Compiler")))
(define (jolt-default-import-canonical n)
  (let ((o (assoc n jolt-default-import-overrides)))
    (if o (cdr o) (string-append "java.lang." n))))
(define jolt-default-imports
  (let loop ((ns jolt-default-import-names) (m (jolt-hash-map)))
    (if (null? ns) m
        (loop (cdr ns)
              (jolt-assoc m (jolt-symbol #f (car ns))
                          (jolt-default-import-canonical (car ns)))))))
;; The same set as a name lookup. A bare class name is a namespace MAPPING, not a
;; global fact — (:import ...) and deftype map one into a single namespace, and
;; these are the only ones mapped everywhere — so resolve asks this before it
;; answers a bare capitalized symbol (host-static-classes.ss rsv-mapping-visible?).
(define jolt-default-import-tbl
  (let ((t (make-hashtable string-hash string=?)))
    (for-each (lambda (n) (hashtable-set! t n (jolt-default-import-canonical n)))
              jolt-default-import-names)
    t))
(define (jolt-default-import-fqn nm) (hashtable-ref jolt-default-import-tbl nm #f))

;; import: bring a deftype/defrecord from another ns into the current one. A spec
;; [from-ns Type ...] binds each Type's ctor closure under the current ns, so its
;; (Type. ...) constructor (host-new resolves it as a var) works after :import.
;; A bare fully-qualified symbol spec — (import 'java.util.Date), or java.util.Date
;; in an ns :import clause — is the (java.util Date) list it abbreviates. A name
;; with no package (a default-package class the JVM would look up) binds nothing.
(define (import-spec-of-fqn nm)
  (let ((i (let loop ((i (fx- (string-length nm) 1)))
             (cond ((fx<? i 0) #f)
                   ((char=? (string-ref nm i) #\.) i)
                   (else (loop (fx- i 1)))))))
    (if i
        (list (jolt-symbol #f (substring nm 0 i))
              (jolt-symbol #f (substring nm (fx+ i 1) (string-length nm))))
        '())))
;; Answers the class it bound last, nil for none.
(define (chez-runtime-import . specs)
  (let ((bound jolt-nil))
    (for-each
      (lambda (spec)
        (let ((items (cond ((pvec? spec) (seq->list spec))
                           ((or (cseq? spec) (empty-list-t? spec)) (seq->list spec))
                           ((symbol-t? spec) (import-spec-of-fqn (symbol-t-name spec)))
                           (else '()))))
          (when (and (pair? items) (symbol-t? (car items)))
            (let ((from (symbol-t-name (car items))))
              (for-each
                (lambda (tn)
                  (when (symbol-t? tn)
                    ;; bind the short name to the interned CLASS value (java.lang.Class
                    ;; token) for its fully-qualified name — the same self-evaluating
                    ;; pattern the core Long/Integer/String tokens use. For a deftype/
                    ;; defrecord this is its "ns.Name" class, equal to (type inst) /
                    ;; (class inst), so (= SomeType (type inst)) and (instance? SomeType
                    ;; x) work; (SomeType. …) construction resolves through the ctor
                    ;; registry (host-new), not this binding.
                    (set! bound (jolt-class-for (string-append from "." (symbol-t-name tn))))
                    (def-var! (chez-current-ns) (symbol-t-name tn) bound)))
                (cdr items))))))
      specs)
    bound))
;; clojure.core/import is a macro (00-syntax.clj) expanding to this runtime fn.
(def-var! "clojure.core" "__import" chez-runtime-import)
;; The base is the auto-imports alone; host-static-classes.ss extends it with the
;; namespace's OWN class mappings (its :imports and deftypes) once the class model
;; it reads them out of exists. jolt-ns-map below goes through this variable, so
;; that extension reaches ns-map too.
(define (jolt-ns-imports . desig)
  (when (pair? desig)
    (jolt-force-lazy-ns! (jns-name (jolt-the-ns (car desig)))))
  jolt-default-imports)

;; ns-map: every mapping visible in the ns — the java.lang imports, the refers
;; (including the implicit clojure.core publics), and the ns's own interns,
;; later groups replacing earlier ones like the JVM's single mapping table.
(define (jolt-ns-map desig)
  (let* ((m (jolt-ns-imports desig))
         (m (pmap-fold (jolt-ns-refers desig)
                       (lambda (k v acc) (jolt-assoc acc k v)) m)))
    (pmap-fold (jolt-ns-interns desig)
               (lambda (k v acc) (jolt-assoc acc k v)) m)))

;; What resolve, ns-resolve and find-var answer for the cell a name led to. A
;; macro holding the var can call it or read its metadata.
(define (ns-answer-var c)
  (if (and c (var-cell-defined? c))
      (begin (note-compile-input! (var-cell-ns c)) c)
      jolt-nil))
;; resolve: an unqualified symbol resolves in the current ns then clojure.core; a
;; qualified one in its own ns. Returns the var iff genuinely defined, else nil —
;; never interns an empty cell (var-cell-lookup is non-creating).
;; resolve `sym` in the current ns: a qualified ns part is read as an :as alias
;; (then a real ns); an unqualified name resolves in the current ns, its :refers,
;; then clojure.core. (ns-resolve does the same against an explicit ns.)
(define (jolt-resolve-1 sym)
  (check-var-symbol sym "sym")
  (let* ((cns (chez-current-ns))
         (_ (when (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? cns))
              (jolt-force-lazy-ns! cns)))
         (sns (symbol-t-ns sym)) (nm (symbol-t-name sym))
         (c (if (string? sns)
                (var-cell-lookup (or (chez-resolve-alias cns sns) sns) nm)
                ;; ns / in-ns are always clojure.core's (Compiler.maybeResolveIn),
                ;; as the analyzer resolves them (host-contract.ss hc-resolve-cell)
                (or (and (or (string=? nm "ns") (string=? nm "in-ns"))
                         (var-cell-lookup "clojure.core" nm))
                    (var-cell-lookup cns nm)
                    (let ((ref (chez-resolve-refer cns nm)))
                      (and ref (var-cell-lookup (car ref) (cdr ref))))
                    ;; the implicit clojure.core refer — blocked by a :refer-clojure
                    ;; exclusion or an ns-unmap tombstone
                    (chez-core-refer-cell cns nm)))))
    (ns-answer-var c)))
;; (resolve sym) resolves globally; (resolve &env sym) additionally answers nil
;; when sym names a local in env (the &env map's keys) — a macro's resolve avoids
;; mistaking a local binding for a global var. schema's macros use the 2-arity.
(define (jolt-resolve a . rest)
  (if (null? rest)
      (jolt-resolve-1 a)
      (let ((env a) (sym (car rest)))
        (if (and (pmap? env) (pmap-contains? env sym)) jolt-nil (jolt-resolve-1 sym)))))

;; find-var is Var.find: a namespace that does not exist is the JVM's
;; IllegalArgumentException, not a missing var.
(define (check-var-symbol sym param)
  (unless (symbol-t? sym)
    (jolt-cast-throw sym "clojure.lang.Symbol"
                     (string-append "Cannot read field \"ns\" because \"" param "\" is null"))))
(define (jolt-find-var sym)
  (check-var-symbol sym "nsQualifiedSym")
  (let ((sns (symbol-t-ns sym)) (nm (symbol-t-name sym)))
    (cond ((not (string? sns))
           (throw-jvm (quote IllegalArgumentException) "Symbol must be namespace-qualified"))
          ((not (chez-ns-exists? sns))
           (throw-jvm (quote IllegalArgumentException) (string-append "No such namespace: " sns)))
          (else
           (let ((c (var-cell-lookup sns nm)))
             (if (and c (ns-cell-class-mapping? c)) jolt-nil (ns-answer-var c)))))))

;; The name of a symbol a namespace is to VERB (intern, unintern): its own, so one with
;; a namespace is refused, as Namespace.intern and Namespace.unmap refuse it.
(define (ns-own-name sym verb)
  (when (string? (symbol-t-ns sym))
    (throw-jvm 'IllegalArgumentException
               (string-append "Can't " verb " namespace-qualified symbol")))
  (symbol-t-name sym))
;; ns-unmap: clear the mapping — drop defined? and reset the root to unbound, so a
;; later resolve returns nil. Also records an 'unmapped tombstone in the refer table
;; so the name won't resolve through a refer/all mapping.
(define (jolt-ns-unmap ns-desig sym)
  (let* ((cns (jns-name (jolt-the-ns ns-desig)))   ; the-ns throws if the ns is missing (JVM parity)
         (nm  (ns-own-name sym "unintern"))
         (c   (var-cell-lookup cns nm)))
    (when c (var-cell-defined?-set! c #f)
            (var-root-set! c (make-jolt-var-unbound (var-cell-ns c) (var-cell-name c))))
    (jolt-ns-resolve-bump! cns)
    (note-var-edit! cns 'def)
    ;; tombstone: block resolution of this name in this ns via refers/all
    (jolt-with-mutex ns-map-mu
      (hashtable-set! (ns-sub-table/locked ns-refer-table cns) nm 'unmapped)))
  jolt-nil)

;; --- ns runtime fns ---------------------------------------------------------
;; ns-resolve: resolve `sym` as if reading it in namespace `ns-desig`. Qualified
;; syms consult that ns's :as aliases; unqualified resolve in the ns, its :refers,
;; then clojure.core. Returns the var or nil (never interns).
(define (jolt-ns-resolve ns-desig sym)
  (let* ((cns (jns-name (jolt-the-ns ns-desig)))   ; the-ns throws if the ns is missing (JVM parity)
         (_ (jolt-force-lazy-ns! cns))
         (sns (symbol-t-ns sym)) (nm (symbol-t-name sym))
         (c (if (string? sns)
                (var-cell-lookup (or (chez-resolve-alias cns sns) sns) nm)
                ;; ns / in-ns are always clojure.core's (Compiler.maybeResolveIn),
                ;; as the analyzer resolves them (host-contract.ss hc-resolve-cell)
                (or (and (or (string=? nm "ns") (string=? nm "in-ns"))
                         (var-cell-lookup "clojure.core" nm))
                    (var-cell-lookup cns nm)
                    (let ((ref (chez-resolve-refer cns nm)))
                      (and ref (var-cell-lookup (car ref) (cdr ref))))
                    (chez-core-refer-cell cns nm)))))
    (ns-answer-var c)))

;; remove-ns: drop the namespace from the registry AND its vars, so find-ns
;; (which also derives existence from the var-table) returns nil afterward.
;; Hook notified when remove-ns drops a namespace (loader.ss clears any pending
;; lazy AOT registration for it).
(define ns-removed-hook (lambda (nm) #f))
(define (set-ns-removed-hook! f) (set! ns-removed-hook f))

(define (jolt-remove-ns desig)
  (when (jolt-nil? desig)
    (throw-jvm (quote NullPointerException)
               (jolt-null-invoke "clojure.lang.Symbol.equals(Object)" "name")))
  (let* ((nm (ns-symbol->name desig))
         (n  (jolt-find-ns desig)))            ; the removed Namespace (JVM returns it), or nil
    (when (string=? nm "clojure.core")
      (throw-jvm (quote IllegalArgumentException) "Cannot remove clojure namespace"))
    (jolt-with-mutex ns-registry-mu (hashtable-delete! ns-registry nm))
    ;; a qualified name into nm, from any namespace, would now resolve to a
    ;; fresh var: what was compiled against the old ones is not to be redone
    (jolt-resolve-epoch-bump!)
    ;; the sweep is a var-table mutation, so it runs under rt.ss's var-table-mu
    ;; like every other one — including the hashtable-keys snapshot, which would
    ;; otherwise be taken while another thread interned into the table.
    (jolt-with-mutex var-table-mu
      (hashtable-delete! ns-has-vars-set nm)  ; keep the O(1) index honest, else a
                                              ; later require of nm would no-op
      (ns-cells-remove-ns!/locked nm)         ; and the ns->cells bucket with it
      (vector-for-each
        (lambda (k) (let ((c (hashtable-ref var-table k #f)))
                      (when (and c (string=? (var-cell-ns c) nm))
                        (hashtable-delete! var-table k)
                        ;; a seed var's linked setter goes with its cell: the
                        ;; table is strong (rt.ss), and a re-def makes a new cell
                        (jolt-with-mutex var-linked-mu (hashtable-delete! var-linked-tbl c)))))
        (hashtable-keys var-table)))
    (jolt-with-mutex lazy-ns-unit-mu
      (hashtable-delete! lazy-ns-unit-by-ns nm))
    (ns-removed-hook nm)
    (note-var-edit! nm 'removed)
    n))

;; --- Namespace.checkReplacement ---------------------------------------------
;; Interning a name the namespace currently maps to ANOTHER namespace's var — a
;; clojure.core name through the implicit refer, or a name a refer / use brought
;; in — replaces that mapping and says so on *err*:
;;   WARNING: vals already refers to: #'clojure.core/vals in namespace: a.core,
;;   being replaced by: #'a.core/vals
;; Clojure 1.12 warns for every such var, core or not (the old IllegalStateException
;; for a non-core refer is gone). Nothing is printed when the name is the
;; namespace's own var already (a second def), when it maps to nothing (a
;; :refer-clojure :exclude, an ns-unmap, a bare in-ns namespace that never ran
;; refer-clojure), or inside clojure.core itself.
;;
;; The var `nm` maps to in `cns` when that mapping is a refer of another
;; namespace's var, else #f. Read in the order every resolver reads: the ns's own
;; interns, its refers, then the implicit clojure.core refer — which only exists
;; once refer-clojure has run in the namespace (the ns macro always runs it), or in
;; user, which the runtime refers clojure.core into at startup.
;;
;; jolt's clojure.core publishes several hundred names the reference's does not
;; (its own seams and helpers: atom?, __import, ...). A library defining one of
;; those replaces nothing on the JVM, so the implicit-refer arm only counts the
;; reference's public names (ns-reference-core-publics below).
(define (ns-replaced-refer cns nm)
  (let ((own (var-cell-lookup cns nm)))
    (and (not (and own (var-cell-defined? own)))
         (let* ((ref (chez-resolve-refer cns nm))
                (c (if ref (var-cell-lookup (car ref) (cdr ref)) (ns-core-mapped-cell cns nm))))
           (and c (var-cell-defined? c)
                (not (string=? (var-cell-ns c) cns))
                c)))))
;; The clojure.core var NM is MAPPED to in CNS, as the JVM's namespace map holds
;; it, or #f. Not chez-core-refer-cell, which answers what the compiler falls
;; back on: a namespace before its refer-clojure has run has no core mappings on
;; the JVM (user has them from the start), ns / in-ns stay resolvable whatever
;; the ns excluded, and sci.core's own (def ns ...) replaces nothing.
(define (ns-core-mapped-cell cns nm)
  (and (or (string=? cns "user") (hashtable-ref ns-core-exclude-table cns #f))
       (ns-reference-core-public? nm)
       (not (chez-core-excluded? cns nm))
       (not (chez-refer-unmapped? cns nm))
       (var-cell-lookup "clojure.core" nm)))
(define (ns-refer-replace-message cns nm old)
  (string-append "WARNING: " nm " already refers to: #'" (var-cell-ns old) "/"
                 (var-cell-name old) " in namespace: " cns
                 ", being replaced by: #'" cns "/" nm))
;; One line on *err*, as RT.errPrintWriter().println does: through whatever writer
;; *err* holds, so a (binding [*err* w] ...) captures it.
;; The process streams take the port path, as jolt-write (printing.ss) does for
;; *out*: the default *err* is a port-writer jhost, and Gambit registers no host
;; methods for one (it has no host-static-classes.ss), so dispatching write on it
;; threw there and failed every def that shadows a core name. Only a writer that
;; was bound in — a StringWriter, a reify, a with-out-str capture seen from
;; another thread — goes through its write method.
(define (ns-err-println s)
  (let ((w (var-cell-deref (jolt-var "clojure.core" "*err*")))
        (line (string-append s "\n")))
    (cond ((and (jhost? w) (string=? (jhost-tag w) "port-writer")
                (memq (vector-ref (jhost-state w) 0) '(err stderr)))
           (jolt-eprint line))
          ((and (jhost? w) (out-port-writer? w))
           (display line)
           (flush-output-port (current-output-port)))
          (else
           (record-method-dispatch w "write" (jolt-list line))
           ;; and flushed: errPrintWriter's PrintWriter autoflushes on println
           (when (if (jhost? w) (host-method-ref (jhost-tag w) "flush") (iface-method w "flush" #f))
             (record-method-dispatch w "flush" (jolt-list)))))
    jolt-nil))
;; Warn when interning nm into cns replaces a refer. Returns the message printed,
;; or #f, so the compiler can also record it for a cached load to replay.
(define (ns-check-replacement! cns nm)
  (let ((old (ns-replaced-refer cns nm)))
    (and old
         ;; the name now resolves to another var (rt.ss jolt-resolve-epoch)
         (begin (jolt-ns-resolve-bump! cns) #t)
         (let ((msg (ns-refer-replace-message cns nm old)))
           (ns-err-println msg)
           msg))))
;; The public names of the reference clojure.core: (keys (ns-publics 'clojure.core))
;; on Clojure 1.12.6. Kept as data and only made a table the first time a def
;; shadows a core name, so startup pays nothing for it. A quoted vector: gsc
;; -target js compiles a quoted list to a cons call per element, nested 680
;; deep, which overflows a browser worker's parser stack.
(define ns-reference-core-public-names
  '#(
    "*" "*'" "*1" "*2" "*3" "*agent*" "*allow-unresolved-vars*" "*assert*"
    "*clojure-version*" "*command-line-args*" "*compile-files*" "*compile-path*"
    "*compiler-options*" "*data-readers*" "*default-data-reader-fn*" "*e" "*err*"
    "*file*" "*flush-on-newline*" "*fn-loader*" "*in*" "*math-context*" "*ns*"
    "*out*" "*print-dup*" "*print-length*" "*print-level*" "*print-meta*"
    "*print-namespace-maps*" "*print-readably*" "*read-eval*" "*reader-resolver*"
    "*repl*" "*source-path*" "*suppress-read*" "*unchecked-math*"
    "*use-context-classloader*" "*verbose-defrecords*" "*warn-on-reflection*" "+"
    "+'" "-" "-'" "->" "->>" "->ArrayChunk" "->Eduction" "->Vec" "->VecNode"
    "->VecSeq" "-cache-protocol-fn" "-reset-methods" ".." "/" "<" "<=" "=" "==" ">"
    ">=" "EMPTY-NODE" "Inst" "NaN?" "PrintWriter-on" "StackTraceElement->vec"
    "Throwable->map" "abs" "accessor" "aclone" "add-classpath" "add-tap" "add-watch"
    "agent" "agent-error" "agent-errors" "aget" "alength" "alias" "all-ns" "alter"
    "alter-meta!" "alter-var-root" "amap" "ancestors" "and" "any?" "apply" "areduce"
    "array-map" "as->" "aset" "aset-boolean" "aset-byte" "aset-char" "aset-double"
    "aset-float" "aset-int" "aset-long" "aset-short" "assert" "assoc" "assoc!"
    "assoc-in" "associative?" "atom" "await" "await-for" "await1" "bases" "bean"
    "bigdec" "bigint" "biginteger" "binding" "bit-and" "bit-and-not" "bit-clear"
    "bit-flip" "bit-not" "bit-or" "bit-set" "bit-shift-left" "bit-shift-right"
    "bit-test" "bit-xor" "boolean" "boolean-array" "boolean?" "booleans" "bound-fn"
    "bound-fn*" "bound?" "bounded-count" "butlast" "byte" "byte-array" "bytes"
    "bytes?" "case" "cast" "cat" "char" "char-array" "char-escape-string"
    "char-name-string" "char?" "chars" "chunk" "chunk-append" "chunk-buffer"
    "chunk-cons" "chunk-first" "chunk-next" "chunk-rest" "chunked-seq?" "class"
    "class?" "clear-agent-errors" "clojure-version" "coll?" "comment" "commute"
    "comp" "comparator" "compare" "compare-and-set!" "compile" "complement"
    "completing" "concat" "cond" "cond->" "cond->>" "condp" "conj" "conj!" "cons"
    "constantly" "construct-proxy" "contains?" "count" "counted?" "create-ns"
    "create-struct" "cycle" "dec" "dec'" "decimal?" "declare" "dedupe"
    "default-data-readers" "definline" "definterface" "defmacro" "defmethod"
    "defmulti" "defn" "defn-" "defonce" "defprotocol" "defrecord" "defstruct"
    "deftype" "delay" "delay?" "deliver" "denominator" "deref" "derive"
    "descendants" "destructure" "disj" "disj!" "dissoc" "dissoc!" "distinct"
    "distinct?" "doall" "dorun" "doseq" "dosync" "dotimes" "doto" "double"
    "double-array" "double?" "doubles" "drop" "drop-last" "drop-while" "eduction"
    "empty" "empty?" "ensure" "ensure-reduced" "enumeration-seq" "error-handler"
    "error-mode" "eval" "even?" "every-pred" "every?" "ex-cause" "ex-data" "ex-info"
    "ex-message" "extend" "extend-protocol" "extend-type" "extenders" "extends?"
    "false?" "ffirst" "file-seq" "filter" "filterv" "find" "find-keyword" "find-ns"
    "find-protocol-impl" "find-protocol-method" "find-var" "first" "flatten" "float"
    "float-array" "float?" "floats" "flush" "fn" "fn?" "fnext" "fnil" "for" "force"
    "format" "frequencies" "future" "future-call" "future-cancel"
    "future-cancelled?" "future-done?" "future?" "gen-class" "gen-interface"
    "gensym" "get" "get-in" "get-method" "get-proxy-class" "get-thread-bindings"
    "get-validator" "group-by" "halt-when" "hash" "hash-combine" "hash-map"
    "hash-ordered-coll" "hash-set" "hash-unordered-coll" "ident?" "identical?"
    "identity" "if-let" "if-not" "if-some" "ifn?" "import" "in-ns" "inc" "inc'"
    "indexed?" "infinite?" "init-proxy" "inst-ms" "inst-ms*" "inst?" "instance?"
    "int" "int-array" "int?" "integer?" "interleave" "intern" "interpose" "into"
    "into-array" "ints" "io!" "isa?" "iterate" "iteration" "iterator-seq" "juxt"
    "keep" "keep-indexed" "key" "keys" "keyword" "keyword?" "last" "lazy-cat"
    "lazy-seq" "let" "letfn" "line-seq" "list" "list*" "list?" "load" "load-file"
    "load-reader" "load-string" "loaded-libs" "locking" "long" "long-array" "longs"
    "loop" "macroexpand" "macroexpand-1" "make-array" "make-hierarchy" "map"
    "map-entry?" "map-indexed" "map?" "mapcat" "mapv" "max" "max-key" "memfn"
    "memoize" "merge" "merge-with" "meta" "method-sig" "methods" "min" "min-key"
    "mix-collection-hash" "mod" "munge" "name" "namespace" "namespace-munge"
    "nat-int?" "neg-int?" "neg?" "newline" "next" "nfirst" "nil?" "nnext" "not"
    "not-any?" "not-empty" "not-every?" "not=" "ns" "ns-aliases" "ns-imports"
    "ns-interns" "ns-map" "ns-name" "ns-publics" "ns-refers" "ns-resolve"
    "ns-unalias" "ns-unmap" "nth" "nthnext" "nthrest" "num" "number?" "numerator"
    "object-array" "odd?" "or" "parents" "parse-boolean" "parse-double" "parse-long"
    "parse-uuid" "partial" "partition" "partition-all" "partition-by" "partitionv"
    "partitionv-all" "pcalls" "peek" "persistent!" "pmap" "pop" "pop!"
    "pop-thread-bindings" "pos-int?" "pos?" "pr" "pr-str" "prefer-method" "prefers"
    "primitives-classnames" "print" "print-ctor" "print-dup" "print-method"
    "print-simple" "print-str" "printf" "println" "println-str" "prn" "prn-str"
    "promise" "proxy" "proxy-call-with-super" "proxy-mappings" "proxy-name"
    "proxy-super" "push-thread-bindings" "pvalues" "qualified-ident?"
    "qualified-keyword?" "qualified-symbol?" "quot" "rand" "rand-int" "rand-nth"
    "random-sample" "random-uuid" "range" "ratio?" "rational?" "rationalize"
    "re-find" "re-groups" "re-matcher" "re-matches" "re-pattern" "re-seq" "read"
    "read+string" "read-line" "read-string" "reader-conditional"
    "reader-conditional?" "realized?" "record?" "reduce" "reduce-kv" "reduced"
    "reduced?" "reductions" "ref" "ref-history-count" "ref-max-history"
    "ref-min-history" "ref-set" "refer" "refer-clojure" "reify"
    "release-pending-sends" "rem" "remove" "remove-all-methods" "remove-method"
    "remove-ns" "remove-tap" "remove-watch" "repeat" "repeatedly" "replace"
    "replicate" "require" "requiring-resolve" "reset!" "reset-meta!" "reset-vals!"
    "resolve" "rest" "restart-agent" "resultset-seq" "reverse" "reversible?" "rseq"
    "rsubseq" "run!" "satisfies?" "second" "select-keys" "send" "send-off"
    "send-via" "seq" "seq-to-map-for-destructuring" "seq?" "seqable?" "seque"
    "sequence" "sequential?" "set" "set-agent-send-executor!"
    "set-agent-send-off-executor!" "set-error-handler!" "set-error-mode!"
    "set-validator!" "set?" "short" "short-array" "shorts" "shuffle"
    "shutdown-agents" "simple-ident?" "simple-keyword?" "simple-symbol?" "slurp"
    "some" "some->" "some->>" "some-fn" "some?" "sort" "sort-by" "sorted-map"
    "sorted-map-by" "sorted-set" "sorted-set-by" "sorted?" "special-symbol?" "spit"
    "split-at" "split-with" "splitv-at" "str" "stream-into!" "stream-reduce!"
    "stream-seq!" "stream-transduce!" "string?" "struct" "struct-map" "subs"
    "subseq" "subvec" "supers" "swap!" "swap-vals!" "symbol" "symbol?" "sync"
    "tagged-literal" "tagged-literal?" "take" "take-last" "take-nth" "take-while"
    "tap>" "test" "the-ns" "thread-bound?" "time" "to-array" "to-array-2d"
    "trampoline" "transduce" "transient" "tree-seq" "true?" "type" "unchecked-add"
    "unchecked-add-int" "unchecked-byte" "unchecked-char" "unchecked-dec"
    "unchecked-dec-int" "unchecked-divide-int" "unchecked-double" "unchecked-float"
    "unchecked-inc" "unchecked-inc-int" "unchecked-int" "unchecked-long"
    "unchecked-multiply" "unchecked-multiply-int" "unchecked-negate"
    "unchecked-negate-int" "unchecked-remainder-int" "unchecked-short"
    "unchecked-subtract" "unchecked-subtract-int" "underive" "unquote"
    "unquote-splicing" "unreduced" "unsigned-bit-shift-right" "update" "update-in"
    "update-keys" "update-proxy" "update-vals" "uri?" "use" "uuid?" "val" "vals"
    "var-get" "var-set" "var?" "vary-meta" "vec" "vector" "vector-of" "vector?"
    "volatile!" "volatile?" "vreset!" "vswap!" "when" "when-first" "when-let"
    "when-not" "when-some" "while" "with-bindings" "with-bindings*" "with-in-str"
    "with-loading-context" "with-local-vars" "with-meta" "with-open" "with-out-str"
    "with-precision" "with-redefs" "with-redefs-fn" "xml-seq" "zero?" "zipmap"
    ))
(define ns-reference-core-public-table #f)
(define (ns-reference-core-public? nm)
  (let ((t (or ns-reference-core-public-table
               (let ((t (make-hashtable string-hash string=?)))
                 (vector-for-each (lambda (n) (hashtable-set! t n #t)) ns-reference-core-public-names)
                 ;; a racing first use builds an equal table; either one serves
                 (set! ns-reference-core-public-table t)
                 t))))
    (hashtable-ref t nm #f)))

;; intern: create/set a var ns/sym to val (or an unbound cell). Returns the var.
;; The symbol's metadata becomes the var's metadata (Var.setMeta), and a truthy
;; :macro marks the var as a macro so later-compiled forms expand it.
(define (jolt-intern ns-desig sym . vopt)
  (let ((nm (ns-desig->name ns-desig)))
    ;; the namespace must exist (the-ns), like the JVM's intern -- found the way
    ;; find-ns finds it, so a required image namespace counts before anything
    ;; has materialized its jns. The JVM's throw is a plain Exception.
    (unless (ns-lookup nm)
      (throw-jvm (quote Exception) (string-append "No namespace: " nm " found")))
    (jolt-force-lazy-ns! nm)
    (let ((s (ns-own-name sym "intern")))
      (ns-check-replacement! nm s)
      (let ((cell (if (pair? vopt) (def-var! nm s (car vopt)) (declare-var! nm s)))
            (m (jolt-meta sym)))
        (unless (jolt-nil? m) (jolt-reset-meta! cell m))
        cell))))

;; alias / ns-unalias: register/drop an :as alias under the current (or given) ns.
;; A runtime alias is registered into the SAME table the analyzer consults, so a
;; later form in the program resolves alias/foo (the spine analyzes form by form).
(define (jolt-alias alias-sym ns-sym)
  (let* ((cns    (chez-current-ns))
         (alias  (symbol-t-name alias-sym))
         ;; the-ns throws "No namespace: X found" if the target doesn't exist —
         ;; JVM aliases the resolved Namespace, so aliasing a missing ns fails now
         ;; instead of leaving a dangling alias that later dies with "Unknown class".
         (target (jns-name (jolt-the-ns ns-sym))))
    ;; re-aliasing an existing alias to a DIFFERENT ns is an error (JVM
    ;; Namespace.addAlias); re-aliasing to the same target is a silent no-op.
    (ns-alias-check! cns alias target)
    (chez-register-alias! cns alias target)
    jolt-nil))
(define (jolt-ns-unalias ns-desig alias-sym)
  (let ((cns (jns-name (jolt-the-ns ns-desig))))
    (jolt-force-lazy-ns! cns)
    (jolt-with-mutex ns-map-mu
      (let ((t (hashtable-ref ns-alias-table cns #f)))
        (when t (hashtable-delete! t (symbol-t-name alias-sym))))))
  jolt-nil)

;; refer: bring the public vars of `ns-sym` into the current ns as unqualified
;; names. :only [names] restricts to those names; :exclude [names] drops them;
;; :rename {source local} installs the var under its requested local name.
(define (jolt-refer ns-sym . filters)
  (let ((target (ns-desig->name ns-sym)) (cns (chez-current-ns))
        (only #f) (excl '()) (rename #f))
    (unless (ns-lookup target)
      (throw-jvm (quote Exception) (string-append "No namespace: " target)))
    (jolt-force-lazy-ns! target)
    (jolt-force-lazy-ns! cns)
    ;; parse :only / :exclude name lists and the :rename map
    (let loop ((a filters))
      (when (and (pair? a) (pair? (cdr a)))
        (let ((k (car a)) (v (cadr a)))
          (when (keyword? k)
            (let ((names (lambda () (let ((xs (seq->list v)))
                                      (map symbol-t-name (filter symbol-t? xs))))))
              (cond
                ;; refer's own check, before anything is referred: a set of
                ;; names reads like a list but is not Sequential
                ((string=? (keyword-t-name k) "only")
                 (unless (or (jolt-nil? v) (jolt-sequential? v))
                   (throw-jvm (quote Exception)
                              ":only/:refer value must be a sequential collection of symbols"))
                 (set! only (names)))
                ((string=? (keyword-t-name k) "exclude") (set! excl (names)))
                ((string=? (keyword-t-name k) "rename")  (set! rename v))))))
        (loop (cddr a))))
    (when only
      (for-each (lambda (nm) (unless (member nm excl) (refer-name-check! target nm))) only))
    ;; the target's own bucket (rt.ss ns-cells-index): a refer walked EVERY
    ;; interned var in the image before, so each (:use ...)/(refer ...) cost
    ;; O(total vars) and a program load O(namespaces x total vars)
    (for-each
      (lambda (c)
        ;; publics only, like the JVM's walk over ns-publics
        (when (and (var-cell-defined? c) (not (var-private? c)))
          (let ((nm (var-cell-name c)))
            (when (and (or (not only) (member nm only)) (not (member nm excl)))
              (let ((renamed (and rename
                                  (jolt-get rename (jolt-symbol #f nm)))))
                (chez-register-refer!
                 cns
                 (if (symbol-t? renamed) (symbol-t-name renamed) nm)
                 target
                 nm))))))
      (ns-cells-list target))
    jolt-nil))
;; (:refer-clojure :exclude [names…] :only [names…]) — which clojure.core names
;; the ns does NOT get. clojure.core is never copied into a namespace on Chez: the
;; implicit refer is a fallback every resolver consults last, and what is tracked
;; is which names that fallback withholds. An excluded name resolves nowhere until
;; the ns defines its own — "Unable to resolve symbol" at a use above that def,
;; nil from resolve — and syntax-quote qualifies it to the current ns
;; (core.logic.fd's ==), as on the JVM (jolt#1095).
;;
;; On the JVM each refer-clojure call ADDS the core mappings its filter lets
;; through and removes none, so a name stays unmapped only while EVERY call the ns
;; has seen withheld it: `(ns x)` then `(refer-clojure :exclude '[inc])` leaves inc
;; mapped, the ns macro's default (refer-clojure) having mapped it already. A ns
;; no refer-clojure ever ran in (a bare in-ns) has no entry and sees all of core —
;; permissive where the JVM would see none of it.
;;
;; What a ns has withheld so far is kept as ONE set, however many calls it has
;; seen, so re-evaluating an ns form in a REPL does not lengthen every later core
;; lookup (jolt-09s). A call withholds either a finite set (:exclude E) or all
;; but a finite set (:only O, less any :exclude: O \ E), and the intersection of
;; two such is again one of the two:
;;   excl E1 & excl E2  -> excl (E1 ∩ E2)      excl E & allow A -> excl (E \ A)
;;   allow A1 & allow A2 -> allow (A1 ∪ A2)
;; so the entry is (excl . names) or (allow . names), and a lookup one probe.
(define ns-core-exclude-table (make-hashtable string-hash string=?))  ; cns -> (excl|allow . names)
(define (name-set names)
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (n) (hashtable-set! h n #t)) names)
    h))
(define (name-set-filter keep? h)
  (let ((r (make-hashtable string-hash string=?)))
    (vector-for-each (lambda (n) (when (keep? n) (hashtable-set! r n #t)))
                     (hashtable-keys h))
    r))
(define (core-withheld-meet a b)
  (let ((ka (car a)) (sa (cdr a)) (kb (car b)) (sb (cdr b)))
    (cond ((and (eq? ka 'excl) (eq? kb 'excl))
           (cons 'excl (name-set-filter (lambda (n) (hashtable-ref sb n #f)) sa)))
          ((eq? ka 'excl)
           (cons 'excl (name-set-filter (lambda (n) (not (hashtable-ref sb n #f))) sa)))
          ((eq? kb 'excl) (core-withheld-meet b a))
          (else (let ((u (name-set-filter (lambda (n) #t) sa)))
                  (vector-for-each (lambda (n) (hashtable-set! u n #t)) (hashtable-keys sb))
                  (cons 'allow u))))))
;; excl: the :exclude names; only: the :only names, or #f when :only is absent
(define (chez-register-core-refer! cns excl only)
  (let ((clause (if only
                    (cons 'allow (name-set (filter (lambda (n) (not (member n excl))) only)))
                    (cons 'excl (name-set excl)))))
    (jolt-with-mutex ns-map-mu
      (let ((cur (hashtable-ref ns-core-exclude-table cns #f)))
        (hashtable-set! ns-core-exclude-table cns
          (if cur (core-withheld-meet cur clause) clause))))))
(define (chez-core-excluded? cns name)
  (let ((cur (hashtable-ref ns-core-exclude-table cns #f)))
    (and cur
         (if (eq? (car cur) 'excl)
             (and (hashtable-ref (cdr cur) name #f) #t)
             (not (hashtable-ref (cdr cur) name #f))))))
;; The implicit clojure.core refer of `name` in `cns`: blocked by a
;; :refer-clojure exclusion or an ns-unmap tombstone. The one test the compiler
;; (host-contract.ss hc-resolve-cell), resolve, ns-resolve and ns-refers share.
;; `ns` and `in-ns` are never blocked: Compiler.lookupVar / resolveIn /
;; maybeResolveIn answer RT.NS_VAR / IN_NS_VAR for them before consulting the
;; namespace, so a file can always switch namespaces, whatever it excluded.
(define (chez-core-visible? cns name)
  (or (string=? name "ns") (string=? name "in-ns")
      (and (not (chez-core-excluded? cns name))
           (not (chez-refer-unmapped? cns name)))))
;; The var the implicit clojure.core refer maps NM to in CNS, or #f. Only a
;; PUBLIC var: the JVM's refer copies clojure.core's publics into the namespace,
;; so a private core name (strip-ns, lift-ns) is simply unmapped elsewhere and a
;; bare use is "Unable to resolve symbol", not "is not public" (jolt-zv0).
;; clojure.core itself resolves its privates through its own interns, which
;; every caller consults first.
(define (chez-core-refer-cell cns nm)
  (and (chez-core-visible? cns nm)
       (let ((c (var-cell-lookup "clojure.core" nm)))
         (and c (not (var-private? c)) c))))
;; refer-clojure is a MACRO here (marked below) whose expander is this fn, so
;; args arrive UNEVALUATED: a top-level (:exclude [names]) is raw, while the ns
;; macro emits quoted args ((quote :exclude) (quote [names])) — the JVM shape,
;; where the macro splices them into a (refer ...) call and the quotes evaluate.
;; Unwrapping one quote layer makes both spellings mean the same exclusion.
(define (rc-unquote x)
  (if (cseq? x)
      (let ((items (seq->list x)))
        (if (and (pair? items) (symbol-t? (car items))
                 (string=? (symbol-t-name (car items)) "quote") (pair? (cdr items)))
            (cadr items) x))
      x))
;; The expander must NOT register at expansion time: that would record the
;; exclusion under the ns in effect during ANALYSIS, but an ns form's in-ns only
;; switches chez-current-ns when the expansion EVALUATES. Emit a runtime call
;; instead; it runs after in-ns, so the exclusion lands in the ns the form
;; creates and is in place before the loader reads the next form.
;; A Scheme-side macro expander takes the JVM's leading &form / &env like any
;; other (host-contract.ss hc-expand-1); neither is read here.
(define (jolt-refer-clojure _form _env . args)
  (define (quoted xs) (jolt-list (jolt-symbol #f "quote") (apply jolt-list xs)))
  (define (opt-names k v nm)
    (and (keyword? k) (string=? (keyword-t-name k) nm) v
         (filter symbol-t? (seq->list v))))
  (let loop ((a args) (names '()) (only #f) (rename #f))
    (cond
     ((or (null? a) (null? (cdr a)))
      ;; :only and :rename ride as optional trailing arguments, and only when
      ;; spelled, so an exclude-only form keeps the one-argument call older
      ;; seeds emit.
      (apply jolt-list (jolt-symbol "clojure.core" "refer-clojure-register!")
             (quoted (reverse names))
             (cond (rename (list (if only (quoted only) jolt-nil)
                                 (jolt-list (jolt-symbol #f "quote") rename)))
                   (only (list (quoted only)))
                   (else '()))))
     (else
      (let ((k (rc-unquote (car a))) (v (rc-unquote (cadr a))))
        (cond
         ((opt-names k v "exclude") => (lambda (ns) (loop (cddr a) (append ns names) only rename)))
         ((opt-names k v "only") => (lambda (ns) (loop (cddr a) names (append (or only '()) ns) rename)))
         ((and (keyword? k) (string=? (keyword-t-name k) "rename") (pmap? v))
          (loop (cddr a) names only v))
         (else (loop (cddr a) names only rename))))))))
;; (refer 'clojure.core :exclude … :only … :rename …), the reference's
;; refer-clojure. A :rename'd name is withheld under its own name and referred
;; under the new one; like refer, the :only names are checked, and a :rename
;; entry whose name is not in the refer set does nothing.
(define (jolt-refer-clojure-register! names . more)
  (define (names-of xs) (map symbol-t-name (filter symbol-t? (seq->list xs))))
  (let* ((cns (chez-current-ns))
         (excl (names-of names))
         (only (and (pair? more) (not (jolt-nil? (car more))) (names-of (car more))))
         (rename (and (pair? more) (pair? (cdr more)) (pmap? (cadr more)) (cadr more)))
         (renames (if rename
                      (filter (lambda (p) (and (symbol-t? (car p)) (symbol-t? (cdr p))))
                              (map (lambda (k) (cons k (jolt-get rename k)))
                                   (seq->list (jolt-keys rename))))
                      '()))
         (referred? (lambda (nm) (and (not (member nm excl)) (or (not only) (member nm only))))))
    (when only
      (for-each (lambda (nm)
                  (unless (or (member nm excl) (string=? nm "ns") (string=? nm "in-ns"))
                    (refer-name-check! "clojure.core" nm)))
                only))
    (chez-register-core-refer! cns
                               (append excl (map (lambda (p) (symbol-t-name (car p))) renames))
                               only)
    ;; the JVM's refer maps core's publics OVER what the ns referred before, so a
    ;; name an earlier :require or use referred is core's now (with a WARNING), and
    ;; so is one an ns-unmap took out; an interned var keeps its name
    ;; (refer-replacement-ok?)
    (let ((core-public? (lambda (nm)
                          (let ((c (var-cell-lookup "clojure.core" nm)))
                            (and c (var-cell-defined? c) (not (var-private? c))))))
          (taken (let ((e (ns-sub-entries ns-refer-table cns)))
                   (append
                     (if e
                         (let loop ((i 0) (acc '()))
                           (if (fx=? i (vector-length (car e)))
                               acc
                               (let ((v (vector-ref (cdr e) i)))
                                 (loop (fx+ i 1)
                                       (if (or (eq? v 'unmapped)
                                               (and (pair? v) (not (string=? (car v) "clojure.core"))))
                                           (cons (vector-ref (car e) i) acc)
                                           acc)))))
                         '())
                     (apply append
                            (map (lambda (t)
                                   (filter (lambda (nm) (not (chez-refer-all-excluded? cns t nm)))
                                           (map var-cell-name
                                                (filter (lambda (c) (and (var-cell-defined? c) (not (var-private? c))))
                                                        (ns-cells-list t)))))
                                 (hashtable-ref ns-refer-all-table cns '())))))))
      (for-each (lambda (nm)
                  (when (and (referred? nm) (core-public? nm)
                             (not (assoc nm (map (lambda (p) (cons (symbol-t-name (car p)) #t)) renames))))
                    (chez-register-refer! cns nm "clojure.core" nm)))
                taken))
    (for-each (lambda (p)
                (let ((from (symbol-t-name (car p))))
                  (when (referred? from)
                    (let ((c (var-cell-lookup "clojure.core" from)))
                      (when (and c (var-cell-defined? c) (not (var-private? c)))
                        (chez-register-refer! cns (symbol-t-name (cdr p)) "clojure.core" from))))))
              renames))
  jolt-nil)

;; alter-meta! / reset-meta!: a var's metadata lives in the cell's meta field;
;; any other reference (atom/agent/namespace) uses the identity meta side-table
;; jolt-meta reads. A truthy :macro in the new meta marks the var as a macro
;; (JVM parity: Var.isMacro reads meta), so re-export idioms that copy a macro's
;; meta onto a fresh var — (alter-meta! v merge (meta macro-var)) — work. Marking
;; is one-way: meta without :macro does not demote an existing macro, since
;; defmacro vars derive :macro rather than storing it.
(define (var-meta-sync-macro! cell m)
  (when (jolt-truthy? (jolt-get m jolt-kw-var-macro))
    (var-cell-macro-flag! cell #t)))
;; A deftype/reify declaring clojure.lang.IReference keeps its metadata in its
;; OWN field — its IMeta arm reads that field, never jolt's identity side table —
;; so writing the side table for such a value puts the metadata somewhere `meta`
;; will never look, and the write is silently lost. clojure.core/alter-meta! and
;; reset-meta! ARE .alterMeta / .resetMeta on the JVM, so dispatch to the declared
;; method whenever the value has one. sci.lang.Var is what surfaced this: every
;; def evaluated inside sci lost its metadata, which un-marked every macro sci
;; defined and made a macro call arrive at its expander as an ordinary call.
;; .alterMeta takes (f args-seq), matching the JVM's two-argument method.
;;
;; The built-in IReferences besides a var — atom, ref, agent, namespace — keep
;; theirs in the identity side table. Nothing else is an IReference on the JVM (a
;; map, a record, a fn), so anything that neither is one of those nor declares
;; the interface is the JVM's failed cast, not a write `meta` never reads back.
(define (jolt-builtin-ireference? ref)
  (or (jolt-atom? ref) (jns? ref) (jolt-ref? ref) (jolt-agent? ref)))
;; alterMeta and resetMeta are synchronized on the JVM, so an alter-meta! reads,
;; applies f and writes while it holds the reference's own monitor, the one
;; `locking` takes. Without it two threads read the same metadata and one write
;; replaced the other. Until a second thread starts there is nobody to race, so
;; boot's alter-meta! calls on core vars don't make a monitor each.
;; jolt-with-monitor is in java/concurrency.ss, loaded after this file, and
;; resolves at call time as it does for jolt-alter-var-root (dyn-binding.ss).
(define (jolt-with-meta-monitor ref thunk)
  (if jolt-mt? (jolt-with-monitor ref thunk) (thunk)))
(define (jolt-alter-meta! ref f . args)
  (cond
    ((var-cell? ref)
     (when (eq? (var-cell-dyn-bound? ref) 'lazy)
       (jolt-force-lazy-cell! ref))
     (jolt-with-meta-monitor ref
       (lambda ()
         (let* ((cur (or (var-cell-meta ref) (jolt-hash-map)))
                (new (apply jolt-invoke f cur args)))
           (check-meta-map new)
           (var-cell-meta-set! ref new)
           (note-var-edit! (var-cell-ns ref) 'def)
           (var-meta-sync-macro! ref new)
           new))))
    ((jolt-builtin-ireference? ref)
     (jolt-with-meta-monitor ref
       (lambda ()
         (let* ((cur (let ((m (jolt-meta ref))) (if (jolt-nil? m) (jolt-hash-map) m)))
                (new (apply jolt-invoke f cur args)))
           (check-meta-map new)
           (meta-table-set! ref new)
           new))))
    (else
     (jolt-invoke (jolt-ref-iface-method ref "clojure.lang.IReference" "alterMeta" 3)
                  ref f (list->cseq args)))))
(define (jolt-reset-meta! ref m)
  (check-meta-map m)
  (cond
    ((var-cell? ref)
     (when (eq? (var-cell-dyn-bound? ref) 'lazy)
       (jolt-force-lazy-cell! ref))
     (jolt-with-meta-monitor ref
       (lambda ()
         (var-cell-meta-set! ref m)
         (note-var-edit! (var-cell-ns ref) 'def)
         (var-meta-sync-macro! ref m)
         m)))
    ((jolt-builtin-ireference? ref)
     (jolt-with-meta-monitor ref (lambda () (meta-table-set! ref m) m)))
    (else
     (jolt-invoke (jolt-ref-iface-method ref "clojure.lang.IReference" "resetMeta" 2) ref m))))

;; --- RESOLVE FRICTION: native-op cells -------------------------------------
;; Native-op primitives (+ map reduce …) are INLINED at emit, so they have no
;; var-cell and (resolve '+) would be nil — diverging from Clojure where it is a
;; var. def-var! each to its value-position procedure so it has a real, defined
;; cell (calls still inline, so no perf hit; #'+ deref and ((resolve '+) 1 2) also
;; work now). The clojure.core prelude, loaded AFTER rt.ss, overwrites the cells
;; for names it also defines in the overlay (map/filter/…); the purely-inlined
;; scalars (+/-/</inc/…) keep these.
(for-each
  (lambda (p) (def-var! "clojure.core" (car p) (cdr p)))
  (list
    (cons "+" jolt-add) (cons "-" jolt-sub) (cons "*" jolt-mul) (cons "/" jolt-div)
    ;; the same procedures a value-position reference compiles to (op_registry
    ;; :value), so (identical? > (var-get #'>)) holds as on the JVM and a root
    ;; taken through the var streams apply's rest like the compiled reference
    ;; does -- a raw Scheme > here was neither
    (cons "<" jolt-lt) (cons ">" jolt-gt) (cons "<=" jolt-le) (cons ">=" jolt-ge)
    (cons "=" jolt=) (cons "inc" jolt-inc) (cons "dec" jolt-dec) (cons "not" jolt-not-fn)
    (cons "min" jolt-min) (cons "max" jolt-max)
    (cons "mod" jolt-mod) (cons "rem" jolt-rem) (cons "quot" jolt-quot)
    (cons "vector" jolt-vector) (cons "hash-map" jolt-hash-map) (cons "hash-set" jolt-hash-set)
    (cons "conj" jolt-conj) (cons "imap-cons" jolt-conj)
    (cons "get" jolt-get) (cons "nth" jolt-nth) (cons "count" jolt-count)
    (cons "assoc" jolt-assoc) (cons "dissoc" jolt-dissoc) (cons "contains?" jolt-contains?)
    (cons "empty?" jolt-empty?) (cons "peek" jolt-peek) (cons "pop" jolt-pop)
    (cons "first" jolt-first) (cons "rest" jolt-rest) (cons "next" jolt-next) (cons "seq" jolt-seq)
    (cons "cons" jolt-cons) (cons "list" jolt-list) (cons "reverse" jolt-reverse) (cons "last" jolt-last)
    (cons "map" jolt-map) (cons "filter" jolt-filter) (cons "remove" jolt-remove)
    (cons "reduce" jolt-reduce) (cons "into" jolt-into) (cons "concat" jolt-concat) (cons "apply" jolt-apply)
    (cons "range" jolt-range) (cons "take" jolt-take) (cons "drop" jolt-drop)
    (cons "iterate" jolt-iterate) (cons "repeat" jolt-repeat) (cons "cycle" jolt-cycle)
    (cons "keys" jolt-keys) (cons "vals" jolt-vals)
    (cons "even?" jolt-even?) (cons "odd?" jolt-odd?) (cons "pos?" jolt-pos?) (cons "neg?" jolt-neg?)
    (cons "zero?" jolt-zero?) (cons "identity" jolt-identity-fn)
    (cons "ex-info" jolt-ex-info)))

;; --- bindings + *ns* --------------------------------------------------------
(def-var! "clojure.core" "require" jolt-require)
(def-var! "clojure.core" "use" jolt-use)
(def-var! "clojure.core" "find-ns" jolt-find-ns)
(def-var! "clojure.core" "the-ns" jolt-the-ns)
(def-var! "clojure.core" "create-ns" jolt-create-ns)
(def-var! "clojure.core" "in-ns" jolt-in-ns)
(def-var! "clojure.core" "all-ns" jolt-all-ns)
(def-var! "clojure.core" "ns-publics" jolt-ns-publics)
(def-var! "clojure.core" "ns-map" jolt-ns-map)
(def-var! "clojure.core" "ns-interns" jolt-ns-interns)
(def-var! "clojure.core" "ns-aliases" jolt-ns-aliases)
(def-var! "clojure.core" "ns-refers" jolt-ns-refers)
(def-var! "clojure.core" "ns-imports" jolt-ns-imports)
(def-var! "clojure.core" "resolve" jolt-resolve)
(def-var! "clojure.core" "ns-resolve" jolt-ns-resolve)
(def-var! "clojure.core" "find-var" jolt-find-var)
(def-var! "clojure.core" "ns-unmap" jolt-ns-unmap)
(def-var! "clojure.core" "remove-ns" jolt-remove-ns)
(def-var! "clojure.core" "intern" jolt-intern)
(def-var! "clojure.core" "alias" jolt-alias)
(def-var! "clojure.core" "ns-unalias" jolt-ns-unalias)
(def-var! "clojure.core" "refer" jolt-refer)
(def-var! "clojure.core" "refer-clojure" jolt-refer-clojure)
(mark-macro! "clojure.core" "refer-clojure")
(def-var! "clojure.core" "system-newline" "\n")
;; Runtime half of the refer-clojure macro: the expansion calls this AFTER the
;; enclosing ns form's in-ns has switched chez-current-ns (see jolt-refer-clojure).
(def-var! "clojure.core" "refer-clojure-register!" jolt-refer-clojure-register!)
;; defmacro — special form; the var cell exists so (resolve 'defmacro) works and
;; so macroexpand-1 can answer the JVM's shape,
;;   (do (clojure.core/defn n ([&form &env …] …)) (. (var n) (setMacro)) (var n)).
;; Analysis goes through the special-form path, never through here. The expansion
;; is built by jolt.analyzer, which normalizes a defmacro form the same way that
;; path does, so the reported shape cannot drift from the compiled one; before the
;; analyzer image loads, the form comes back unchanged.
(def-var! "clojure.core" "defmacro"
  (lambda (form _env . args)
    (let ((mk (var-deref "jolt.analyzer" "defmacro-expansion")))
      (if (procedure? mk)
          (jolt-invoke1 mk form)
          (apply jolt-list (jolt-symbol #f "defmacro") args)))))
(mark-macro! "clojure.core" "defmacro")
(def-var! "clojure.core" "alter-meta!" jolt-alter-meta!)
(def-var! "clojure.core" "reset-meta!" jolt-reset-meta!)
;; *ns*'s ROOT is clojure.core, as RT interns it; what a thread reads is its
;; current ns (multimethods.ss chez-current-ns), user for -e and script code, so
;; the root is what .getRawRoot answers and nothing reads it otherwise. in-ns
;; re-binds it. (ns-name is overridden natively in post-prelude.ss.)
(def-dynvar! "clojure.core" "*ns*" (intern-ns! "clojure.core"))

;; Host seam: bare var-cell lookup (no alias resolution) for the defonce macro
;; expansion, which must NOT reference clojure.core/resolve (a tree-shake bail ref).
;; Returns the var cell only when it holds a real root value: a declared cell is
;; "defined" (interned/resolvable) but its root is the unbound sentinel — and in a
;; top-level (do (defonce x 1) …) the analyzer interns x before the form runs, so
;; the bound check is what makes the first defonce actually def.
(def-var! "jolt.host" "find-var"
  (lambda (ns name)
    (let ((c (var-cell-lookup ns name)))
      (if (and c (var-cell-defined? c)
               (not (jolt-var-unbound? (var-cell-root c))))
          c jolt-nil))))
(def-var! "jolt.host" "documented-var" documented-var)
;; The analyzer's lookup: the var, bound or not, else nil.
(def-var! "jolt.host" "var-of"
  (lambda (ns name)
    (let ((c (var-cell-lookup ns name)))
      (if (and c (var-cell-defined? c)) c jolt-nil))))

;; --- printer patches ----------------------------------------------------------
;; A Namespace has no printer of its own on the JVM, so pr and print write
;; Object's #object[clojure.lang.Namespace 0x... "user"] form (the name unquoted
;; under print); its toString, which str is, is the name.
(register-pr-str-arm! jns? (lambda (x) (jolt-object-repr x #f)))
(register-pr-readable-arm! jns? (lambda (x) (jolt-object-repr x #t)))
(register-str-render! jns? jns-name)

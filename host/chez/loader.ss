;; loader.ss — file-based namespace loading + a shell primitive.
;;
;; The corpus/CLI spine compiles one program at a time; namespaces declared in
;; that program see each other because a top-level (do …) unrolls. A real project
;; spans many FILES, so `require` must locate a namespace's source on the search
;; roots and load it — transitively, once each.
;;
;; Loaded by cli.ss AFTER compile-eval.ss (it calls jolt-compile-eval-form). The
;; gates load compile-eval.ss but NOT this file, so the corpus/unit/sci runners
;; keep their alias-only `require` and are unaffected.

;; --- search roots -----------------------------------------------------------
;; An ordered list of directory strings. `require` searches them left to right.
;; The CLI seeds this with the project's resolved deps roots (jolt.deps) plus the
;; jolt-core roots so jolt.main/jolt.deps themselves load.
(define source-roots '("."))
(define (set-source-roots! roots)
  (set! source-roots roots)
  (load-data-readers!))   ; scan every entry point (cli startup + jolt.host wrapper)
;; Roots setter that does NOT re-scan data_readers — for an emitted binary's
;; prologue/launcher, where *data-readers* and the reader namespaces are already
;; baked (bld-emit-data-readers + the app ns walk). Re-scanning would eagerly
;; reload each reader namespace via load-jolt-file/jolt-compile-eval-form, which a
;; tree-shaken no-eval binary has dropped, crashing startup. jolt/build entry
;; points keep the scanning set-source-roots!.
(define (set-source-roots!* roots) (set! source-roots roots))
(define (get-source-roots) source-roots)

;; jolt's answer to (System/getProperty "java.class.path") is these roots — the
;; loader owns them, the runtime's system-property table renders them. Tooling
;; ported from the JVM (orchard's / compliment's classpath scans, cider-nrepl's
;; classpath op) discovers project sources through that property.
(set-class-path-provider! get-source-roots)

;; Install roots — the directories that ship with Jolt (compiler + stdlib + vendored
;; deps). Shared by cli.ss, build-jolt.ss, and the bld-require-closure filter so the
;; literal list stays in one place. ORDER IS PRECEDENCE: the first root holding a
;; namespace wins, on disk (resolve-on-roots) and in a built binary (build-jolt.ss
;; bakes first-wins to match). Grenadine ships host adapters alongside its portable
;; core, one of them named jolt.deps, so jolt-core has to precede it.
;; compatibility holds namespaces jolt carries only so code written for another
;; runtime loads unchanged (cheshire.core, which babashka bundles). It is a root
;; of its own so the language's standard library stays separate from them.
(define ldr-install-roots
  '("jolt-core" "stdlib" "compatibility" "vendor/fs/src" "vendor/process/src" "vendor/cli/src"
    "vendor/grenadine/src"
    ;; the four namespaces grenadine generates instead of committing — see
    ;; vendor/grenadine-generated/README.md
    "vendor/grenadine-generated"))

;; True when `f` is a file owned by the Jolt runtime (compiler + stdlib) — either
;; an embedded-resource key — eagerly registered, or carried by the source blob's
;; index — or a path under one of ldr-install-roots.
(define (ldr-install-file? f)
  (or (embedded-resource-has? f)
      (let loop ((roots ldr-install-roots))
        (and (pair? roots)
             (or (let ((root (car roots)))
                   (and (>= (string-length f) (+ (string-length root) 1))
                        (string=? (substring f 0 (string-length root)) root)
                        (char=? (string-ref f (string-length root)) #\/)))
                 (loop (cdr roots)))))))

;; A Chez source string for the install roots list — "(list \"jolt-core\" \"stdlib\" \"vendor/fs/src\")".
;; Used by build templates so the literal stays in one place.
(define (ldr-install-roots-str)
  (string-append "(list"
    (fold-left (lambda (s r) (string-append s " \"" r "\"")) "" ldr-install-roots)
    ")"))

;; --- namespaces Jolt vendors and owns ---------------------------------------
;; A copy of one of these on a project's roots must not shadow jolt's. A built
;; binary already resolves jolt's copy first (install sources are embedded, and
;; resolve-on-roots probes those before any root), so resolving these from the
;; install roots is what keeps source mode answering the same file as the
;; binary — a project that pulls babashka.fs in as a transitive dependency gets
;; one babashka.fs, not two. babashka does not let a classpath copy shadow a
;; built-in either.
;;
;; There is no per-namespace "supplement" seam any more. There used to be one
;; (babashka.fs -> jolt.bb.fs), because jolt's reader matched :bb and babashka.fs
;; writes list-dir as #?(:bb nil :default (defn list-dir …)) — so on jolt the var
;; stayed declared and unbound and jolt had to fill it. Dropping :bb (issue #893,
;; reader.ss rdr-features) means babashka.fs defines its own list-dir off the
;; :clj branch, which is the one jolt's java.nio shims target.
;;
;; The escape hatch stays, because "jolt always wins" is not a thing a project
;; can be stuck with. A project declares (deps.edn) which of these it supplies
;; itself:
;;
;;   :jolt/replaces [babashka.fs]
;;
;; and its own copy resolves ahead of jolt's. jolt.deps collects the key and
;; jolt.main hands it here through jolt.host/replace-builtin-ns! before any of
;; the project compiles, which is the same ordering :jolt/provides needs.
;;
;; Only the PROJECT may declare one. A library that took a built-in over for the
;; whole program would decide what babashka.fs MEANS for every other library in
;; it, which is the shape the provider table already refuses for classes.
(define ldr-ns-replacements '())
(define (ldr-ns-replaced? name) (and (member name ldr-ns-replacements) #t))
(define (replace-builtin-ns! name)
  (unless (ldr-ns-replaced? name)
    (set! ldr-ns-replacements (cons name ldr-ns-replacements))))
;; the same question at the path level, for resolve-on-roots. A replacement
;; covers the namespace's children too (babashka/fs/whatever), like the
;; built-in list it overrides.
(define (ldr-ns-replaced-rel? rel)
  (let loop ((ns ldr-ns-replacements))
    (and (pair? ns)
         (or (ldr-rel-prefix? rel (ns-name->rel (car ns))) (loop (cdr ns))))))
;; Matched as a namespace PREFIX so a child (babashka/process/pprint) travels
;; with its parent.
;; jsonista/core is the compatibility shim over clojure.data.json: muuntaja puts
;; the real jsonista jar on the classpath, and its jsonista.core can never load
;; (it is Jackson), so the shim must win over it.
(define ldr-builtin-ns-rels '("babashka/fs" "babashka/process" "cheshire/core" "clojure/data/json"
                              "jsonista/core"))
(define (ldr-builtin-ns-rel? rel)
  (let loop ((bs ldr-builtin-ns-rels))
    (and (pair? bs)
         (or (ldr-rel-prefix? rel (car bs)) (loop (cdr bs))))))
;; REL is B, or a child of it: matched as a namespace prefix so a child
;; (babashka/process/pprint) travels with its parent.
(define (ldr-rel-prefix? rel b)
  (let ((bn (string-length b)))
    (and (>= (string-length rel) bn)
         (string=? (substring rel 0 bn) b)
         (or (fx=? (string-length rel) bn)
             (char=? (string-ref rel bn) #\/)))))

;; --- data readers (#tag literals) -------------------------------------------
;; A project's data_readers files map a tag symbol to the name of a reader fn (e.g.
;; {time/date time-literals.data-readers/date}). load-data-readers! puts the vars of
;; those names into clojure.core/*data-readers* and loads their namespaces; while source
;; loads, a #tag form becomes what its reader makes of it (ldr-apply-readers). #inst,
;; #uuid and #"regex" stay built in (the analyzer lowers them) unless the table has them.
;; ldr-data-readers? gates the per-form walk, so projects without data readers (the
;; common case) pay nothing for it.
;; The table the project's files made, #f with none: any other one is the program's.
(define data-readers-project-table #f)
;; The AOT key folds the digest of every registered reader fn's namespace (see
;; aot-readers-digest). A merge adds to the registry, so it invalidates the
;; memo — declared here, before the first merge can run.
(define aot-readers-digest-memo 'unset)
(define (data-readers-table) (var-deref "clojure.core" "*data-readers*"))
;; …and the root, which a build bakes: one started from a program runs under its binding
(define (data-readers-root) (var-cell-root (jolt-var "clojure.core" "*data-readers*")))
(define (ldr-table-empty? t) (or (jolt-nil? t) (and (pmap? t) (fx=? (pmap-cnt t) 0))))
;; whether a text read now has readers to consult: a project's, or what the program
;; bound or set *data-readers* or *default-data-reader-fn* to
(define (ldr-data-readers?)
  (or (not (ldr-table-empty? (data-readers-table)))
      (and (rdr-default-data-reader-fn) #t)))
;; whether they are the program's own, which no cache key covers
(define (ldr-program-readers?)
  (let ((t (data-readers-table)))
    (or (not (or (ldr-table-empty? t) (eq? t data-readers-project-table)))
        (and (rdr-default-data-reader-fn) #t))))
;; What a data reader makes of FORM: MAKE is given the value of the form, as the JVM's
;; reader hands it: a set, a BigDecimal, a Date -- not the set-form and tagged forms the
;; compiler spine keeps. A throw is an ex-info naming the tag, with the reader's own
;; error as the cause. A lazy seq is code too, so it is made a list.
(define (ldr-run-reader tag-kw form make)
  (note-compile-input! #f)
  (let* ((v (rdr-form->data form))
         (made (guard (e (else (ldr-reader-throw tag-kw e))) (make v))))
    (if (jolt-lazyseq? made)
        (let ((s (jolt-seq made))) (if (jolt-nil? s) jolt-empty-list s))
        made)))
(define (ldr-reader-throw tag-kw e)
  (let ((msg (guard (_ (#t #f))
               (let ((m ((var-deref "jolt.host" "condition-message") e))) (and (string? m) m)))))
    (jolt-throw
      (jolt-ex-info (string-append "data reader " (keyword-t-name tag-kw) " threw"
                                   (if msg (string-append ": " msg) ""))
                    (jolt-hash-map (keyword #f "tag") tag-kw)
                    (jolt-unwrap-throw e)))))

;; The call of the reader var RDR on FORM, (#'reader 'form), evaluated with the code. A
;; reader may be private.
(define (ldr-reader-call rdr form)
  (jolt-list (jolt-list (jolt-symbol #f "var") (jolt-symbol (var-cell-ns rdr) (var-cell-name rdr)))
             (jolt-list (jolt-symbol #f "quote") form)))

;; Whether the compiler can write X itself: a literal, or a collection of them. A
;; class, var or namespace is one object for the whole process, so carrying a call
;; for it would put the call wherever else a form holds it.
(define (ldr-code-value? x)
  (cond
    ((pvec? x) (for-all ldr-code-value? (vector->list (pvec-v x))))
    ((pset? x) (for-all ldr-code-value? (seq->list (jolt-seq x))))
    ((pmap? x) (pmap-fold x (lambda (k v a) (and a (ldr-code-value? k) (ldr-code-value? v))) #t))
    (else (or (symbol-t? x) (keyword? x) (string? x) (number? x) (char? x) (boolean? x)
              (jolt-nil? x) (cseq? x) (empty-list-t? x)
              (hc-inst-value? x) (hc-uuid-value? x) (hc-bigdec-value? x) (hc-float-value? x)
              (hc-regex? x) (hc-class-value? x) (hc-var-value? x) (hc-ns-value? x)))))

;; change-tracking walk: rewrite registered #tag forms, keep everything else
;; (and its identity/metadata) intact. Mirrors reader.ss rdr-form->data but keeps
;; set FORMS for the compiler spine instead of building real sets.
(define (ldr-conv-each xs)
  (let loop ((xs xs) (acc '()) (changed #f))
    (if (null? xs) (values (reverse acc) changed)
        (let ((c (ldr-apply-readers (car xs))))
          (loop (cdr xs) (cons c acc) (or changed (not (eq? c (car xs)))))))))
;; ...and in the metadata it carries, which nearly always is just a position
(define (ldr-apply-readers x)
  (let* ((y (ldr-apply-readers* x))
         (m (if (rdr-meta-carrier? x) (jolt-meta x) jolt-nil))
         (m2 (if (and (pmap? m)
                      (pmap-fold m (lambda (k v a)
                                     (or a (pmap? k) (pvec? k) (cseq? k)
                                           (pmap? v) (pvec? v) (cseq? v)))
                                 #f))
                 (ldr-apply-readers* m)
                 m)))
    (cond ((and (pmap? m) (rdr-tagged-form? x))
           ;; ^m #tag form: M goes on what the reader made, or nowhere when that
           ;; takes none -- an #inst or a #uuid, still its form here. A value the
           ;; emitter writes as the reader's call is made again without it.
           (cond ((or (hc-inst? y) (hc-uuid? y) (not (rdr-meta-attachable? y))) (rdr-not-imeta-throw))
                 ((jolt-nil? (hc-reader-value-call y)) (rdr-attach-meta y m2))
                 (else y)))
          ((eq? m2 m) y)
          (else (jolt-with-meta y m2)))))
;; Clojure applies a data reader at read time and substitutes its result as code. A
;; reader that returns a FORM (a list — e.g. borkdude.html's #html expands to
;; (->Html (str …))) must be compiled, so splice it in. So is a VALUE, which a quote or
;; a macro then sees, as on the JVM. A tag with no reader is *default-data-reader-fn*'s,
;; unless it is a built-in one.
(define (ldr-read-tagged x)
  (let* ((tag (jolt-get x rdr-kw-tag)) (form (jolt-get x rdr-kw-form))
         (tm0 (jolt-get x rdr-kw-tag-meta))
         (tm-settled? (eq? (jolt-get x rdr-kw-tag-meta-settled) #t))
         ;; Metadata on the tag symbol is read (and its nested data readers run)
         ;; before the tagged form itself, as LispReader's CtorReader reads the tag first.
         (tm (if (pmap? tm0) (if tm-settled? tm0 (rdr-form->data tm0)) jolt-nil))
         (inner (ldr-apply-readers form))
         (tsym (rdr-tagged-sym x)))
    (cond
      ((and (rdr-data-tag? tag) (rdr-data-reader-sym tsym))
       => (lambda (rdr) (rdr-tagged-value x (ldr-read-with rdr tag inner))))
      ((and (rdr-data-tag? tag) (not (memq tag rdr-built-in-tags)) (rdr-default-data-reader-fn))
       => (lambda (f)
            (rdr-tagged-value x
              (ldr-run-reader tag inner (lambda (v) (jolt-invoke f (rdr-tag-symbol tsym tm) v))))))
      ((and (eq? inner form) (eq? tm tm0) (or (not (pmap? tm)) tm-settled? (rdr-settled? tm))) x)
      (else
       (let* ((r (rdr-make-tagged tag inner))
              (ts (jolt-get x rdr-kw-tag-sym))
              (r (if (symbol-t? ts) (jolt-assoc1 r rdr-kw-tag-sym ts) r))
              (r (if (pmap? tm)
                     (jolt-assoc1 (jolt-assoc1 r rdr-kw-tag-meta tm) rdr-kw-tag-meta-settled #t)
                     r))
              (mns (jolt-get x rdr-kw-map-ns))
              (r (if (jolt-nil? mns) r (jolt-assoc1 r rdr-kw-map-ns mns))))
         (rdr-copied-tag x r))))))
;; One value with no code of its own (time-literals #time/date -> a Date) carries the
;; call that makes it again (host-contract.ss hc-carry-reader-value!): the emitter
;; writes that call, which rebuilds it at startup. A collection holding such a value
;; is that call, since only the whole can be made again. Only a var has a name to call.
;; One declared and not defined yet, in its own namespace's file, is called when the
;; code runs.
(define (ldr-read-with rdr tag inner)
  (if (and (var-cell? rdr) (var-cell-defined? rdr) (not (jolt-var-bound-one? rdr)))
      (ldr-reader-call rdr inner)
      (let ((made (ldr-run-reader tag inner (lambda (v) (jolt-invoke rdr v)))))
        (cond ((or (not (var-cell? rdr)) (ldr-code-value? made)) made)
              ((or (pvec? made) (pmap? made) (pset? made)) (ldr-reader-call rdr inner))
              (else (hc-carry-reader-value! made rdr inner) made)))))
(define (ldr-apply-readers* x)
  (cond
    ((and (pmap? x) (eq? (jolt-get x rdr-kw-jolt-type) rdr-kw-jolt-tagged)) (ldr-read-tagged x))
    ((rdr-set-form? x)
     (let-values (((items changed) (ldr-conv-each (seq->list (jolt-get x rdr-kw-value)))))
       (if changed (rdr-carry-meta x (rdr-make-set items)) x)))
    ((pvec? x)
     (let-values (((items changed) (ldr-conv-each (vector->list (pvec-v x)))))
       (if changed (rdr-carry-meta x (apply jolt-vector items)) x)))
    ((pmap? x)
     (let ((order (rdr-map-order-ref x)))
       (if order
           (let-values (((kvs changed) (ldr-conv-each order)))
             (if changed (rdr-carry-meta x (rdr-make-map kvs)) x))
           (let-values (((kvs changed) (ldr-conv-each (pmap-fold x (lambda (k v a) (cons k (cons v a))) '()))))
             (if changed (rdr-carry-meta x (apply jolt-hash-map kvs)) x)))))
    ((cseq? x)
     (let-values (((items changed) (ldr-conv-each (seq->list x))))
       (if changed (rdr-carry-meta x (if (cseq-list? x) (apply jolt-list items) (rdr-rt-list items))) x)))
    (else x)))

;; A data_readers file is a map {tag-symbol reader-symbol ...}. The table gets the var of
;; each reader's name. What clojure.core/load-data-readers refuses is refused: no map, a
;; tag that is no symbol, a reader of no namespace, a tag the files disagree about.
(define (ldr-read-data-readers path)
  (let ((src (ldr-read-source path)))
    (let-values (((form _) (parameterize ((rdr-source-file path)) (rdr-read-top src 0 (string-length src)))))
      (let ((m (if (rdr-eof? form) jolt-nil (rdr-form->data form))))
        (unless (pmap? m) (ldr-bad-data-readers path "Not a valid data-reader map"))
        (cons path m)))))
(define (ldr-bad-data-readers path msg . kvs)
  (jolt-throw
    (jolt-ex-info msg (apply jolt-hash-map (keyword #f "url")
                             (jolt-make-url (if (jar-path? path) path (jfile->url-spec (root-path-abs path))))
                             kvs))))
(define (ldr-add-data-readers table file)     ; FILE is (path . its map)
  (define (bad msg . kvs) (apply ldr-bad-data-readers (car file) msg kvs))
  (pmap-fold-fwd (cdr file)
    (lambda (tag reader table)
      (unless (symbol-t? tag) (bad "Invalid form in data-reader file" (keyword #f "form") tag))
      (unless (and (symbol-t? reader) (string? (symbol-t-ns reader)))
        (bad "Invalid form in data-reader file" (keyword #f "form") reader))
      (let ((var (jolt-var (symbol-t-ns reader) (symbol-t-name reader))))
        (unless (eq? var (jolt-get table tag var))
          (bad "Conflicting data-reader mapping"
               (keyword #f "conflict") tag (keyword #f "mappings") table))
        (jolt-assoc1 table tag var)))
    table))
;; The files of ROOT: its data_readers.jolt alone, which stands in for the others as a
;; namespace's .jolt does, else both the .clj and the .cljc, as the JVM reads both.
(define (ldr-data-readers-files root)
  (define (file ext) (ldr-root-file root (string-append "data_readers" ext)))
  (cond ((file ".jolt") => list)
        (else (filter values (map file '(".clj" ".cljc"))))))

;; Scan the roots. The table is whole before a reader's namespace loads, since that may
;; use the tags of another file. An earlier scan's mappings go, and what the program put
;; into the table stays.
(define (load-data-readers!)
  (let* ((files (map ldr-read-data-readers (apply append (map ldr-data-readers-files source-roots))))
         (project (fold-left ldr-add-data-readers empty-pmap files))
         (cell (var-cell-lookup "clojure.core" "*data-readers*"))
         (old (var-cell-root cell))
         (own (ldr-program-entries old))
         (new (if (ldr-table-empty? own) project (fold-left ldr-add-data-readers own files))))
    (unless (eq? new old)
      (set! data-readers-project-table project)
      (ldr-set-data-readers! cell old new)
      ;; one settle point for the whole scan: see aot-call-with-readers-batch
      (aot-call-with-readers-batch
        (lambda ()
          (for-each
            ;; Tolerant — a data_readers entry must not kill the project load — but a
            ;; failure is reported in full, or the miss surfaces later as an unrelated
            ;; error at the first #tag read.
            (lambda (ns)
              (guard (e (#t (ldr-warn-reader-ns-failed! ns e project)))
                (load-namespace ns)))
            (ldr-reader-namespaces project)))))))
;; What TABLE has beside the last scan's mappings.
(define (ldr-program-entries table)
  (define project data-readers-project-table)
  (cond ((or (ldr-table-empty? table) (eq? table project)) empty-pmap)
        ((and (pmap? table) project)
         (pmap-fold-fwd table
           (lambda (tag reader own)
             (if (eq? reader (jolt-get project tag jolt-nil)) own (jolt-assoc1 own tag reader)))
           empty-pmap))
        (else table)))
(define (ldr-set-data-readers! cell old new)
  (def-dynvar! "clojure.core" "*data-readers*" new)
  (set! aot-readers-digest-memo 'unset)
  ;; a dep added while the program runs, under its entry's binding: that one is reloaded
  ;; too, as clojure.repl.deps/add-libs does
  (let ((frame (dyn-find-binding-frame cell)))
    (when frame
      (let ((bound (assq cell (dyn-frame-alist frame))))
        (dyn-binding-set! bound (if (eq? (cdr bound) old)
                                    new
                                    (pmap-fold-fwd new (lambda (k v t) (jolt-assoc1 t k v)) (cdr bound))))))))
;; The namespaces the vars of the data-reader table T live in, in its order.
(define (ldr-reader-namespaces t)
  (if (pmap? t)
      (reverse
        (pmap-fold-fwd t
          (lambda (tag reader acc)
            (if (and (var-cell? reader) (not (member (var-cell-ns reader) acc)))
                (cons (var-cell-ns reader) acc)
                acc))
          '()))
      '()))

;; The warning (under JOLT_WARNINGS, rt.ss jolt-warnings?) for a data_readers
;; namespace that failed to load — everything the reader needs to act on it: which
;; namespace, why, WHERE it failed (the throw's own position, in the shape the uncaught
;; report uses), and which tags of the table READERS now have no reader. The load's
;; position does not outlive the warning: load-jolt-file* unwinds it, so the next error
;; in the process is not reported "at" this namespace's failing form.
(define (ldr-warn-reader-ns-failed! ns-name e0 readers)
  ;; the throw the load's CompilerException wraps, as the uncaught report names it
  (define e (jolt-load-wrap-origin e0))
  (when (jolt-warnings?)
    (let ((port (current-error-port))
          (msg (guard (_ (#t "(unprintable error)"))
                 ((var-deref "jolt.host" "condition-message") e)))
          (where (jolt-throwable-source-string e))
          (tags (sort string<?
                      (pmap-fold readers
                                 (lambda (k v a)
                                   (if (and (var-cell? v) (string=? (var-cell-ns v) ns-name))
                                       (cons (string-append "#" (jolt-pr-str k)) a)
                                       a))
                                 '()))))
      (display (string-append "jolt: warning: data-reader namespace " ns-name
                              " failed to load: " msg "\n")
               port)
      (when where (display (string-append "  at " where "\n") port))
      (unless (null? tags)
        (display (string-append "  tags " (jolt-str-join tags) " will not read\n") port)))))
;; --- namespace -> file path -------------------------------------------------
;; "app.commonmark-test" -> "app/commonmark_test": split on '.', munge '-'->'_'
;; per segment, join with '/'. Matches Clojure's ns->file munging.
(define (ns-seg-munge seg) (jch-munge-segments seg)) ; shared with the class graph
(define (ns-name->rel name)
  (let loop ((cs (string->list name)) (seg '()) (segs '()))
    (cond
      ((null? cs)
       (let ((all (reverse (cons (list->string (reverse seg)) segs))))
         (let join ((xs all) (acc ""))
           (cond ((null? xs) acc)
                 ((string=? acc "") (join (cdr xs) (ns-seg-munge (car xs))))
                 (else (join (cdr xs) (string-append acc "/" (ns-seg-munge (car xs)))))))))
      ((char=? (car cs) #\.)
       (loop (cdr cs) '() (cons (list->string (reverse seg)) segs)))
      (else (loop (cdr cs) (cons (car cs) seg) segs)))))

;; The extensions a namespace's source can carry, in resolution order. .jolt is
;; the same language as .clj — the reader, analyzer, and emitter never look at the
;; extension — and only marks intent: the file uses jolt-specific interop and is
;; not portable Clojure. It resolves FIRST so a library can ship a portable
;; foo.cljc/foo.clj alongside a foo.jolt that wins here, the way .clj wins over
;; .cljc on the JVM.
(define ldr-source-exts '(".jolt" ".clj" ".cljc"))

(define (ldr-source-path? p)
  (let loop ((es ldr-source-exts))
    (and (pair? es)
         (let* ((suf (car es)) (n (string-length p)) (m (string-length suf)))
           (or (and (>= n m) (string=? (substring p (- n m) n) suf))
               (loop (cdr es)))))))

;; --- embedded roots ---------------------------------------------------------
;; A root spelled "embed:<prefix>" is not a directory on disk but a prefix
;; into the runtime's embedded-resource table — the store `jolt build`'s
;; deps.edn :jolt/build {:embed [dirs]} registers (io.ss
;; register-embedded-resource!), and the one a self-contained jolt binary
;; carries jolt-core + stdlib under. A loader context over such a root serves
;; namespaces and resources with no files anywhere, which is how a shipped
;; binary runs a library it baked in.
;;
;; The spelling cannot collide with a real path: ":" is illegal in a Windows
;; path, and a POSIX directory literally named "embed:" is not a thing. Keys
;; are "<prefix>/<name>", so the prefix never carries a trailing slash.
(define (ldr-embedded-root? root)
  (and (string? root)
       (>= (string-length root) 6)
       (string=? (substring root 0 6) "embed:")))
(define (ldr-embedded-root-prefix root)
  (substring root 6 (string-length root)))

;; --- jar roots -------------------------------------------------------------
;; A root that names a jar (a .jar or .zip file, either case) is read through
;; its central directory (java/zip-file.ss root-jar-index): a namespace or a
;; resource in it resolves to a jar path, "jar:file:<jar>!/<entry>" (io.ss),
;; which read-file-string reads out of the archive. Nothing is extracted
;; (jolt issue #1005), and the jar's own path is what the roots hold, as a jar
;; on the JVM's classpath is.
;;
;; The location NAME resolves to on ROOT — a disk path under a directory root,
;; a jar path into a jar root, an embedded KEY under an embedded root — or #f
;; when it is not there.
(define (ldr-root-file root name)
  (if (ldr-embedded-root? root)
      ;; The answer is the key itself, not a path: ldr-read-source reads such a
      ;; key (embedded-resource-ref), and io.ss's reader/opener accept it the
      ;; way they accept any other source location.
      (let* ((name (resource-name-under (lambda () "") name))
             (k (and name (string-append (ldr-embedded-root-prefix root) "/" name))))
        (and k (embedded-resource-has? k) k))
      (let ((d (root-jar-index root)))
        (if d
            (and (zipdir-has? d name) (make-jar-path (root-path-abs root) name))
            (let ((f (directory-root-file root name)))
              (and f (file-exists? f) f))))))
;; The source of REL on ROOT: the first extension present, in ldr-source-exts
;; order, or #f.
(define (ldr-root-source root rel)
  (let ext ((es ldr-source-exts))
    (and (pair? es)
         (or (ldr-root-file root (string-append rel (car es)))
             (ext (cdr es))))))

;; First existing <root>/rel.<ext> on the search roots, else #f.
;; A self-contained jolt binary embeds jolt-core + stdlib source keyed by their
;; root-relative path ("clojure/string.clj"); those are checked first, so a
;; `require` resolves with no source on disk. The dev bin/jolt has an empty
;; source store, so the hashtable probes miss and it falls straight to disk.
;; --- classpath names ---------------------------------------------------------
;; A namespace found on a root is NAMED by its path under that root, the way the
;; JVM names a resource ("mylib/where.clj"), not by the location it was read from
;; ("./src/mylib/where.clj", "/abs/proj/src/…", "jar:file:…!/…"). The name is what
;; its defs carry as :file, what *file* is while it loads, and what a diagnostic
;; names, so none of them depends on where the project sits or on how a root is
;; spelled, and an AOT artifact that bakes the name in is good from anywhere.
;;
;; Every location resolve-on-roots answers is recorded with its name here, so a
;; file read from that location is named without the reader knowing about roots
;; (reader.ss rdr-file-name-of), and a report can find the file again to show it
;; (rt.ss jolt-source-location). A location nothing resolved, such as load-file's
;; path, is its own name. Two roots holding the same name (a vendored copy and a
;; jar copy) map back to the location resolved last.
(define ldr-names-mu (make-mutex))
(define ldr-location->name (make-hashtable string-hash string=?))
(define ldr-name->location (make-hashtable string-hash string=?))
(define (ldr-note-name! loc name)
  (jolt-with-mutex ldr-names-mu
    (hashtable-set! ldr-location->name loc name)
    (hashtable-set! ldr-name->location name loc))
  loc)
;; LOC was found for REL, so it ends in REL plus the extension that matched, and
;; that tail is its name.
(define (ldr-note-rel-location! loc rel)
  (let loop ((es ldr-source-exts))
    (if (null? es)
        loc
        (let* ((name (string-append rel (car es)))
               (n (string-length name)) (m (string-length loc)))
          (if (and (fx>=? m n) (string=? (substring loc (fx- m n) m) name)
                   (or (fx=? m n) (memv (string-ref loc (fx- m n 1)) '(#\/ #\\))))
              (ldr-note-name! loc name)
              (loop (cdr es)))))))
;; load-file names the file by its absolute path, as Compiler.loadFile does, even
;; when a root also resolves that location.
(define ldr-file-load-path (sa-make-fresh-parameter #f))
;; The reader asks once per form, so the last answer is kept: one pair, replaced
;; whole, so a racing reader sees an old answer or a new one, never half of each.
(define ldr-last-name (cons "" ""))
(define (ldr-source-name loc)
  (cond ((equal? loc (ldr-file-load-path)) loc)
        ((let ((last ldr-last-name)) (and (string=? (car last) loc) last)) => cdr)
        (else
         (let ((name (or (jolt-with-mutex ldr-names-mu
                           (hashtable-ref ldr-location->name loc #f))
                         loc)))
           (set! ldr-last-name (cons loc name))
           name))))
;; The file each namespace was last entered from, when that file is named by an
;; absolute path: a load-file, an nREPL load-file, a load-string given a path.
;; A namespace loaded off the source roots is named root-relative and is not
;; recorded (a :reload finds it on the roots), and neither is one baked into an
;; image, which has no file. ldr-load-body reads it to refuse a :reload that
;; would otherwise leave the old definitions running in silence.
(define ldr-ns-source (make-hashtable string-hash string=?))
(define ldr-ns-source-mu (make-mutex))
(define (ldr-absolute-path? f)
  (let ((n (string-length f)))
    (and (fx>? n 0)
         (or (memv (string-ref f 0) '(#\/ #\\))
             (and (fx>=? n 3) (char=? (string-ref f 1) #\:))))))
(define (ldr-ns-source-of name)
  (jolt-with-mutex ldr-ns-source-mu (hashtable-ref ldr-ns-source name #f)))
;; RT.load's message for a lib with no resource on the classpath. The file the
;; namespace was entered from is named only when it is that namespace's own file
;; (off/zz.clj for zz): a script that did (in-ns 'yy) is not yy's source, and
;; load-file'ing it again is no advice for reloading yy.
(define (ldr-throw-off-root-reload name src)
  (let* ((rel (ns-name->rel name))
         (stem (let loop ((k (fx- (string-length rel) 1)))
                 (cond ((fx<? k 0) rel)
                       ((char=? (string-ref rel k) #\/) (substring rel (fx+ k 1) (string-length rel)))
                       (else (loop (fx- k 1))))))
         (own-file? (member (path-last src)
                            (map (lambda (ext) (string-append stem ext))
                                 '(".jolt" ".clj" ".cljc")))))
    (throw-jvm (quote java.io.FileNotFoundException)
      (string-append "Could not locate " rel "__init.class, " rel ".clj or " rel
                     ".cljc on classpath."
                     (if own-file?
                         (string-append " " name " was loaded from " src
                                        ", which is under no source root: load-file it"
                                        " again, or add its directory to the source roots")
                         "")))))
(set-ns-entered-hook!
  (lambda (nm)
    (when (ldr-file-cells-ready?)
      (let ((f (var-cell-deref ldr-file-cell)))
        (when (and (string? f) (ldr-absolute-path? f) (file-exists? f))
          (jolt-with-mutex ldr-ns-source-mu
            (hashtable-set! ldr-ns-source nm f)))))))

(define (ldr-source-location name)
  (or (jolt-with-mutex ldr-names-mu (hashtable-ref ldr-name->location name #f))
      name))
(set-rdr-file-name-of! ldr-source-name)
(set-jolt-source-location! ldr-source-location)

(define (resolve-on-roots rel)
  (let ((loc (resolve-on-roots* rel)))
    (and loc (ldr-note-rel-location! loc rel))))
(define (resolve-on-roots* rel)
  (define (embedded-key? k) (embedded-resource-has? k))
  (define (on-roots roots)
    (let loop ((roots roots))
      (and (pair? roots)
           (or (ldr-root-source (car roots) rel)
               (loop (cdr roots))))))
  ;; A namespace the project DECLARED it supplies is the project's, ahead of
  ;; everything — including the embedded copy a built binary carries, which is
  ;; what probes first for every other namespace. Anything less and the hatch
  ;; would work in source mode and not in a build, which is the divergence the
  ;; built-in rule exists to prevent.
  (if (ldr-ns-replaced-rel? rel)
      (on-roots source-roots)
      (or (let loop ((es ldr-source-exts))
            (and (pair? es)
                 (let ((k (string-append rel (car es))))
                   (if (embedded-key? k) k (loop (cdr es))))))
          ;; a namespace jolt provides as a host built-in resolves to jolt's copy
          ;; before a project root's — see ldr-builtin-ns-rels
          (and (ldr-builtin-ns-rel? rel) (on-roots ldr-install-roots))
          (on-roots source-roots))))

;; Read a namespace source. An embedded key (resolve-on-roots above, or the
;; build driver's app-order entries) reads its baked string; everything else is
;; a real path read off disk. Bytevector entries (the bundled boots/stub, and
;; source embeds stored as bytevectors to save heap) decode via utf8->string.
(define (ldr-read-source path)
  (let ((emb (embedded-resource-ref path)))
    (cond ((string? emb) emb)
          ((bytevector? emb) (utf8->string emb))
          (else (read-file-string path)))))

;; The same source as BYTES, for the AOT key, and those bytes as the text
;; ldr-read-source would have answered. The cache keys a namespace on its bytes so
;; a warm hit never decodes: the text is only needed when the source compiles.
(define (ldr-read-source-bytes path)
  (let ((emb (embedded-resource-ref path)))
    (cond ((string? emb) (string->utf8 emb))
          ((bytevector? emb) emb)
          ((jar-path? path) (or (jar-path-bytes path) (jar-path-missing path)))
          (else (read-file-bytes-on-disk path)))))
(define (ldr-source-bytes->string path bv)
  (let ((emb (embedded-resource-ref path)))
    (cond ((string? emb) emb)
          ((bytevector? emb) (utf8->string emb))
          (else (utf8-bytes->string bv)))))

(define (find-ns-file name) (resolve-on-roots (ns-name->rel name)))

;; --- the loaded set ---------------------------------------------------------
;; Seeded with every namespace that already has vars at load time — the baked
;; prelude/image (clojure.core, clojure.string, jolt.analyzer, …). A `require` of
;; one of those then no-ops instead of hunting for a (nonexistent) source file.
;; ldr-tbl-mu covers every MUTATION of loaded-ns and of the AOT memos below, and
;; every WHOLE-TABLE scan of them. Single-key reads stay unlocked (strong general
;; hashtables — see rt.ss's var-table note for why that is sound).
(define ldr-tbl-mu (make-mutex))
(define loaded-ns (make-hashtable string-hash string=?))
(vector-for-each (lambda (c) (hashtable-set! loaded-ns (var-cell-ns c) #t))
                 (var-table-cells))
;; So is every namespace of a lazy unit (ns.ss register-lazy-ns-unit!), which a
;; jolt binary loads on first use: they are part of the seed whether or not their
;; code is in yet. A require of one finds no source to recompile (the binary
;; embeds jolt-core's, which would run a second copy over the image's); its code
;; arrives when the namespace is required (load-namespace**) or looked up (ns.ss
;; ns-has-vars?).
(for-each (lambda (nm) (hashtable-set! loaded-ns nm #t)) (lazy-ns-units-namespaces))

;; clojure.core.async ships native channel primitives (async.ss) AND a Clojure
;; overlay (stdlib/clojure/core/async.clj) with the higher-level dataflow API
;; (alts!, pipe, mult, mix, pub/sub, map, merge, …). The primitives pre-seed the
;; namespace above, which would make a `require` no-op and skip the overlay. Drop
;; it from the loaded set so a require pulls the overlay from the source roots
;; (like clojure.test); the primitives stay defined either way.
(hashtable-delete! loaded-ns "clojure.core.async")

;; Immutable baseline for app-image construction.  The build command itself
;; loads jolt.main and lazy stdlib namespaces before build-binary runs; those
;; process-local additions must not be mistaken for namespaces baked into the
;; runtime image that the new app will inherit.
(define ldr-runtime-image-ns (hashtable-copy loaded-ns #f))
(define (ldr-runtime-image-ns-copy) (hashtable-copy ldr-runtime-image-ns #f))
;; host-contract's seed-var direct-link check reads the same boot set, and the
;; boot's re-assertions of its natives stop counting as redefinitions here.
(hc-runtime-image-booted! ldr-runtime-image-ns-copy)
;; Code the CLI compiles from here on (jolt run, a REPL, nREPL) splices small
;; fns behind a guard (host-contract.ss hc-guarded-inline?); JOLT_GUARDED_INLINE=0
;; keeps every call a call. A build clears it for its duration (build.ss).
(set-guarded-inline-flag! (not (equal? (getenv "JOLT_GUARDED_INLINE") "0")))

;; *loaded-libs* is the other half of the loaded set: a clojure.lang.Ref that
;; tools.namespace and core.typed conj/disj on, and that ns-dedup-loaded? below
;; reads alongside loaded-ns. A bare read-modify-write of the ref field lost marks
;; outright once two loads could overlap: both threads read the old set and the
;; second store dropped the first's symbol, so a
;; namespace that HAD loaded read as unloaded and ran its top level again on the
;; next require — the very bug the load protocol below exists to stop, reached
;; through the other table.
;;
;; The mark goes through a leaf mutex of our own rather than a transaction, so a
;; load never waits on the STM: the rollback path, where a failed load re-takes
;; this lock to unmark before releasing its claim, and the window between claiming
;; a namespace and marking it, take nothing a transaction holds.
;;
;; NOT through the ambient transaction's log when there is one, which is what this
;; did first. It looks like the better answer — transactional, and it takes no lock
;; at all — and it is wrong twice, because the mark is not the transaction's to own.
;; A load either happened or it did not, and the file's defs are in the image either
;; way; an abort that rolls the mark back leaves loaded-ns marked and *loaded-libs*
;; not, which reads as unloaded and re-runs the whole namespace. And a buffered write
;; is invisible to ns-dedup-loaded? until commit, so
;; (dosync (require 'x) (require 'x)) ran x's top level twice.
;;
;; What the direct write leaves open is a mark landing while a user transaction that
;; also writes *loaded-libs* is committing, which costs that namespace one extra
;; reload. Narrow, one-directional, and the alternatives are a hang or the two bugs
;; above.
;;
;; Call with NO loader mutex held either. Sequential, never nested, is what keeps
;; the loader's locks apart.
(define ldr-libs-mu (make-mutex))
(define (ldr-libs-update! f)
  (let* ((libs-cell (var-cell-lookup "clojure.core" "*loaded-libs*"))
         (libs-ref (and libs-cell (var-cell-root libs-cell))))
    (when (and libs-ref (jolt-ref? libs-ref))
      (jolt-with-mutex ldr-libs-mu
        (jolt-ref-val-set! libs-ref (f (jolt-ref-val libs-ref)))))))

;; Seed *loaded-libs* ref from the initial loaded-ns set (for tools.namespace
;; and core.typed which conj/disj on it).  Must happen after the async deletion.
(let ((ks (jolt-with-mutex ldr-tbl-mu (hashtable-keys loaded-ns))))
  (ldr-libs-update!
    (lambda (s)
      (let loop ((i 0) (s s))
        (if (fx=? i (vector-length ks))
            s
            (loop (fx+ i 1) (pset-conj s (jolt-symbol #f (vector-ref ks i)))))))))

;; ns-has-vars? (ns.ss) answers whether a namespace baked into the image after
;; the snapshot above — an AOT'd app namespace in a `jolt build` binary — exists
;; in memory with no source file; a later `require` of it must no-op rather than
;; hunt the (absent) source.

;; Called after a file-backed namespace finishes loading, with (name file). The
;; build driver sets this to record app namespaces in dependency order for AOT
;; emission; a no-op for normal runs.
(define ns-loaded-hook (lambda (name file) #f))
(define (set-ns-loaded-hook! f) (set! ns-loaded-hook f))

;; Read every form from a file and compile+eval it in turn. The first form is
;; normally (ns …), which expands to (in-ns …) and switches the current ns, so
;; later forms compile in that namespace — (chez-current-ns) is re-read each step.
;;
;; Reads by POSITION: a top-level form that reads as
;; nothing — a :cljs-only #? with no matching branch, a #_ discard, a trailing
;; comment — yields rdr-eof but still advances. Taking that for "no
;; more forms" would silently drop the entire rest of the file; here we
;; skip the no-op form and continue to true end-of-string.
;; A file load binds *file* to the path and *source-path* to the bare file
;; name around its forms (the reference binds both in Compiler.load), so loaded
;; code can read its own location, along with the vars every load binds
;; (dyn-binding.ss jolt-ns-load-var-pairs). Cells resolve lazily — the vars'
;; defaults load after this file.
(define ldr-file-cell #f)
(define ldr-spath-cell #f)
(define ldr-assert-cell #f)
(define ldr-allow-cells (make-hashtable string-hash string=?))
(define (ldr-file-cells-ready?)
  (unless ldr-file-cell
    (set! ldr-file-cell (var-cell-lookup "clojure.core" "*file*"))
    (set! ldr-spath-cell (var-cell-lookup "clojure.core" "*source-path*"))
    (set! ldr-assert-cell (var-cell-lookup "clojure.core" "*assert*")))
  (and ldr-file-cell ldr-spath-cell ldr-assert-cell #t))
;; The *file* / *source-path* half of the frame, for `path` as the loader resolved
;; it: *file* is the name the source is known by (root-relative for a classpath
;; namespace, as Compiler.load binds it from RT.load's resource name), and
;; *source-path* the bare file name. Shared with the compiled entrances
;; (ldr-with-compiled-ns-vars), so a namespace sees the same *file* whether it
;; arrived from source or from a cached artifact.
(define (ldr-file-name-pairs path)
  (if (not (and path (ldr-file-cells-ready?)))
      '()
      (let ((name (let loop ((i (- (string-length path) 1)))
                    (cond ((< i 0) path)
                          ((char=? (string-ref path i) #\/)
                           (substring path (+ i 1) (string-length path)))
                          (else (loop (- i 1)))))))
        (list (cons ldr-file-cell (ldr-source-name path))
              (cons ldr-spath-cell name)))))
;; A file's literals register strongly even when an eval loads it
;; (fn-form-registry.ss fn-forms-transient?); so do a compiled file's, below.
(define (ldr-with-file-vars path thunk0)
  (define (thunk) (jolt-with-fn-forms-transient #f thunk0))
  (if (not (ldr-file-cells-ready?))
      (thunk)
      (dyn-with-frame
        (append
          (ldr-file-name-pairs path)
          (jolt-ns-load-var-pairs)
          ;; *ns*, as RT.load binds it: the file's ns form switches this
          ;; frame's binding, not the caller's namespace
          (jolt-ns-binding-pairs))
        thunk)))

;; The loader's two compile-from-source entrances -- load-jolt-file* below and
;; the AOT capture around it (aot-capture-load) -- each refuse BY NAME in a
;; binary built without the compiler, before either touches a compiler binding.
;; build.ss drop-compiler? leaves compile-eval.ss out of such a binary, so
;; jolt-compile-eval-form and the capture parameters both entrances parameterize
;; are unbound there, and the first one touched died as "variable
;; jolt-aot-capture-file is not bound": a raw Chez error naming a loader
;; internal, with nothing pointing at the cause. The one way a compiler-dropped
;; binary reaches source is a :jolt/tree-shake {:allow-dynamic […]} vouch that
;; was wrong -- a require, requiring-resolve or compile of a computed name the
;; vouch said never runs in the binary, or names only what the build baked,
;; running and naming a namespace whose source is on the roots (dce.ss
;; dce-bail-scan); the verdict runs on every build, so the default build is as
;; exposed as a shaken one. Image restore refuses the same way (state-image.ss
;; image-compile-eval-seam). Probed through sa-baked-global, the seam
;; aot-runtime-fingerprint already reads a baked global through.
(define (ldr-need-compiler! path)
  (unless (procedure? (sa-baked-global 'jolt-compile-eval-form))
    (jolt-throw (jolt-ex-info
                  (string-append
                    "this build has no compiler; cannot load " path " from source."
                    " The build dropped the compiler because nothing reachable"
                    " compiles at run time, and a deps.edn :jolt/tree-shake"
                    " {:allow-dynamic […]} entry vouched for the site that just did"
                    " -- a require, requiring-resolve or compile of a computed name"
                    " that never runs in the binary, or names only a namespace the"
                    " build baked. Drop the entry that covers this site, or require"
                    " the namespace statically so the build bakes it.")
                  (jolt-hash-map (keyword #f "file") path)))))

(define (load-jolt-file path)
  (load-jolt-file* path (ldr-read-source path)))

;; load-jolt-file* — the read/compile/eval loop over a PRE-READ source string.
;; Split out so the AOT cache (below) reads source once for both keying and the
;; capture load, instead of re-reading inside the loop.
(define (load-jolt-file* path src)
  (ldr-need-compiler! path)
  ;; this load's snippets read the file, not a text eval-string held for it
  (jolt-eval-source-text-forget! path)
  (let ((end (string-length src))
        ;; a load-file's or require's Compiler.load wrap (rt.ss jolt-load-wrap),
        ;; for this file's own forms only: bound #f below for whatever they
        ;; load. It names the file as *source-path*'s caller sees it: the
        ;; classpath name for a namespace, the path itself for a load-file.
        (w (and (jolt-load-wrap) (vector (ldr-source-name path)))))
    ;; parameterize (not a bare set!) so a require nested in this file's ns form
    ;; restores path when control returns to the rest of this file.
    (parameterize ((rdr-source-file path)    ; list forms read here carry :file = path
                   ;; The current-source position too: loading a file advances it
                   ;; per form, and the requiring file's next error (a second,
                   ;; missing require in the same ns form) must not be blamed on
                   ;; the dependency's last form. Bound around the WHOLE load, so a
                   ;; throw restores it as well — the failing form's position
                   ;; travels with the throw instead (the handler below), which is
                   ;; what the uncaught report prints. Restoring on a normal
                   ;; return only, as this used to, left a throw that was CAUGHT
                   ;; (a data_readers namespace the loader tolerates, a require
                   ;; in a try) pinning the position on the file that failed, and
                   ;; every later, unrelated error was reported "at" it.
                   (jolt-current-source (jolt-current-source))
                   ;; Tee into the AOT capture only while loading the file that
                   ;; capture was opened for. A nested load must not append its
                   ;; forms to the requiring namespace's artifact: that artifact
                   ;; already re-runs the require which loads the nested namespace,
                   ;; so the copy is a SECOND definition of it, replayed after the
                   ;; require — and a top-level registration in it then lands on
                   ;; top of whatever the requiring namespace layered over it.
                   ;; jolt.time (a 14-line ns form) baked in eight install-owned
                   ;; jolt/time/*.clj namespaces this way; on a cache hit
                   ;; jolt.time.local's ISO-only java.time.LocalDate/parse replayed
                   ;; after jolt.time.fmt's pattern-aware override and undid it, so
                   ;; a warm cache silently ignored a DateTimeFormatter. Only
                   ;; install-owned namespaces leaked: a cacheable one opens its own
                   ;; capture (aot-capture-load) and so already redirected.
                   (jolt-aot-capture (and (equal? path (jolt-aot-capture-file))
                                          (jolt-aot-capture)))
                   (jolt-load-wrap #f))
      (ldr-with-file-vars path
        (lambda ()
          ;; The failing form's position, recorded before the stack unwinds (an
          ;; exception handler runs at the raise; a guard runs after) and keyed
          ;; by the raised object, so the report can ask for it back. The
          ;; innermost load records first and outer ones keep its answer.
          ;; raise-continuable, so a continuable raise (a compiler warning)
          ;; resumes exactly as it would without this handler.
          (with-exception-handler
            (lambda (e) (jolt-note-throw-source! e) (raise-continuable e))
            (lambda ()
              ;; rdr-read-top, not rdr-read-form: a stray close delimiter is a
              ;; READ ERROR at a file's top level, and only the top-level entry
              ;; says so. rdr-read-form leaves the position where it found the
              ;; `)`, and the (> j i) guard below reads no progress as end of
              ;; input — so one extra paren silently DROPPED the rest of the file
              ;; and the run exited 0. A test file that lost its whole body that
              ;; way still looked like a pass. The JVM raises "Unmatched
              ;; delimiter: )" here (jolt-3amm).
              ;; the value of the last form is the load's, as Compiler.load's is
              ;; pos: the reader's (line . col) at i, kept only for a wrap
              (jolt-with-form-occurrences (lambda ()
              (let ((locate (make-ce-locator src)))
              (let loop ((i0 0) (ord 0) (last jolt-nil) (pos0 '(1 . 1)))
                (if (>= i0 end)
                    last
                  (let* ((i (if w (ce-skip-ws src i0 end) i0))
                         (pos (if w (ce-advance src i0 i (car pos0) (cdr pos0)) pos0)))
                  ;; a form whose read minted names reads again with numbers seeded
                  ;; from its text (compile-eval.ss jolt-read-stable)
                  (let-values (((form j) (jolt-read-stable src i (chez-current-ns)
                                                         (lambda () (rdr-read-top src i end)))))
                    (if (<= j i)
                        last
                      ;; ord counts every top-level form read (the ns form
                      ;; included): it is the def-ordinal clock for the build's
                      ;; visibility replay — rt.ss var-def-ordinals, stamped via
                      ;; jolt-load-frames (NOT the gate: fibers share a
                      ;; parameter cell, and the gate must stay off outside a
                      ;; build's walks). PUSHED, not set: a file loaded from
                      ;; inside this form — (load "impl") in a multi-file
                      ;; namespace — defines vars that become visible to the
                      ;; rest of THIS file at THIS ordinal, and its own frame
                      ;; alone cannot say that. The frame carries the namespace
                      ;; current as the form starts, so a nested REQUIRE's defs
                      ;; (another namespace) claim no ordinal here. Bound for the
                      ;; form's whole compile+eval (a macro expanding to defs
                      ;; stamps at its call form's ordinal), then bumped. One
                      ;; tail call: an eof placeholder read consumes no ordinal.
                      (if (rdr-eof? form)
                          (loop j ord last (if w (ce-advance src i j (car pos) (cdr pos)) pos))
                          ;; data readers run at the read, outside the wrap: a reader fn's throw is a
                          ;; read error, not the form's run
                          (let* ((form (if (ldr-data-readers?) (ldr-apply-readers form) form))
                                 (v (jolt-load-run-form w pos (lambda ()
                            (when (getenv "JOLT_TRACE_LOAD")
                              (display "  [load-form] " (current-error-port))
                              (display (jolt-pr-str form) (current-error-port)) (newline (current-error-port)))
                            (ce-enter-unpositioned! form locate src i end path)
                            (parameterize ((jolt-load-frames
                                             (cons (make-load-frame path ord (chez-current-ns))
                                                   (jolt-load-frames))))
                              (jolt-compile-eval-form form
                                                      (chez-current-ns)))))))
                            (loop j (fx+ ord 1) v (if w (ce-advance src i j (car pos) (cdr pos)) pos)))))))))))))))))))

;; --- AOT / compile cache for required namespaces ----------------------------
;; A cacheable namespace compiles one form at a time on first load. A
;; subsequent load checks the stored length before replaying the compiled
;; forms. The cache filename embeds a content hash of the
;; source, so any edit (same path, different bytes) misses automatically — no
;; mtime tracking needed. Gated by JOLT_AOT_CACHE; OFF for install-owned source
;; (embedded in the binary) and bypassed on :reload / :reload-all (live editing).
(define (aot-cache-dir)
  (or (getenv "JOLT_CACHE_DIR")
      (string-append (jolt-cache-home) "/.jolt/aot-cache")))
;; Where the ~/.jolt caches hang from: HOME, else on Windows, where a desktop
;; shell sets none, the profile folder user.home reports (host-static-methods.ss),
;; else ".". An empty HOME counts as unset, as jolt.deps.io/getenv reads it.
;; jolt.deps.io/home-dir draws the same line for ~/.m2 and the
;; gitlibs, and build.ss's runtime and build caches come here too.
(define (jolt-cache-home)
  (or (let ((h (getenv "HOME"))) (and h (fx>? (string-length h) 0) h))
      (and (eq? (sa-os-family) 'windows)
           (let ((h (sys-user-home))) (and (fx>? (string-length h) 0) h)))
      "."))
;; Default ON — a built jolt benefits every run (ys-style startup pulling many
;; library namespaces). JOLT_AOT_CACHE=0/false/no/off opts out. The dev bin/jolt
;; script exports JOLT_AOT_CACHE=0, so source-mode dev (a volatile compiler whose
;; "dev" version tag would NOT invalidate the cache across edits, and whose
;; startup is already covered by the devboot cache) stays OFF by default.
;; An explicitly-off env switch (the shared 0/false/no/off spelling). Unset,
;; empty, or any other value is "not off": each switch chooses its own default.
(define (aot-env-off? name)
  (let ((e (getenv name)))
    (and (string? e) (fx>? (string-length e) 0)
         (or (string=? e "0") (string-ci=? e "false")
             (string-ci=? e "no") (string-ci=? e "off")))))
;; The on-demand analyzer (ondemand.ss: JOLT_ON_DEMAND=1, `jolt script`) turns the
;; cache off whatever JOLT_AOT_CACHE says. It resolves a fn's names and macros at
;; the first call, while capturing a load compiles every form eagerly, so a program
;; could answer differently on a miss, on the capturing run and on a hit. Looked up
;; by name: an app image built without the compiler has no ondemand.ss.
(define (aot-on-demand?)
  (let ((p (sa-baked-global 'od-enabled?)))
    (and (procedure? p) (p))))
(define (aot-cache-enabled?)
  (and (not (aot-env-off? "JOLT_AOT_CACHE"))   ; unset/empty → default ON
       (not (aot-on-demand?))))
;; A cached fasl is only valid for the runtime that emitted it, and the version
;; string alone does not pin one: `git describe` reports the same "…-dirty" for
;; every edit in a working tree, so successive builds out of one checkout all
;; share a key and each happily loads the previous runtime's output. Mix in a
;; fingerprint of the runtime itself. A binary bakes one over its whole emitted
;; image (build-jolt.ss); running from a checkout there is none, so hash the
;; runtime sources on disk instead. #f means we could not identify the runtime —
;; the cache stays off rather than key on something that doesn't distinguish it.
(define aot-runtime-source-dirs '("host/chez" "host/chez/java" "host/chez/seed"))
(define (aot-ss-file? f)
  (let ((n (string-length f)))
    (and (> n 3) (string=? (substring f (- n 3) n) ".ss"))))
;; 32-bit multiply-accumulate over each file's length and content hash, folded in
;; sorted path order so the result is reproducible across runs and machines.
(define (aot-hash-mix a b) (bitwise-and (+ (* a 1000003) b) #xFFFFFFFF))
;; FNV-1a 32-bit — every byte contributes. equal-hash on a string is a
;; bounded-sample hash (~26 bytes regardless of length), so a same-length edit
;; away from the sampled offsets produces a cache collision.  This replaces it.
(define (aot-content-hash s)
  (let ((n (string-length s)))
    (let loop ((i 0) (h 2166136261))
      (if (fx=? i n)
          h
          (loop (fx+ i 1)
                (fxlogand (fx* (fxlogxor h (char->integer (string-ref s i)))
                               16777619)
                          #xFFFFFFFF))))))
;; The same hash over BYTES. A file a compile read is whatever the program said it
;; was — a .sql migration, an .edn config, a PNG — so it cannot be decoded as text
;; first; the third would raise. Uses the C jolt_fnv1a_bytes helper when linked
;; into the binary (jolt_exe.h), falling back to the identical Scheme loop under
;; a plain Chez / Gambit host.
(define aot-bytes-hash-c 'unset)
(define (aot-bytes-hash-fn)
  (let ((cfn aot-bytes-hash-c))
    (if (not (eq? cfn 'unset))
        cfn
        (jolt-with-mutex ldr-tbl-mu
          (when (eq? aot-bytes-hash-c 'unset)
            (let ((p (guard (e (#t #f))
                       (jolt-foreign-proc-safe "jolt_fnv1a_bytes" '(u8* size_t) 'unsigned-32))))
              (memory-order-release)
              (set! aot-bytes-hash-c p)))
          aot-bytes-hash-c))))
(define (aot-bytes-hash bv)
  (let ((n (bytevector-length bv))
        (cfn (aot-bytes-hash-fn)))
    (if cfn
        (cfn bv n)
        (let loop ((i 0) (h 2166136261))
          (if (fx=? i n)
              h
              (loop (fx+ i 1)
                    (fxlogand (fx* (fxlogxor h (bytevector-u8-ref bv i))
                                   16777619)
                              #xFFFFFFFF)))))))
(define (aot-source-fingerprint)
  (let loop ((dirs aot-runtime-source-dirs) (h 17) (n 0))
    (if (null? dirs)
        (and (fx>? n 0) (string-append (number->string n 16) "-" (number->string h 16)))
        (let ((files (sort string<?
                           (filter aot-ss-file?
                                   (if (file-directory? (car dirs))
                                       (directory-list (car dirs))
                                       '())))))
          (let inner ((fs files) (h h) (n n))
            (if (null? fs)
                (loop (cdr dirs) h n)
                (let* ((p (string-append (car dirs) "/" (car fs)))
                       ;; an unreadable file just doesn't contribute; a real
                       ;; runtime change still moves some other file's hash.
                       (s (guard (e (else #f)) (read-file-string p))))
                  (if s
                      (inner (cdr fs)
                             (aot-hash-mix (aot-hash-mix h (string-length s)) (aot-content-hash s))
                             (fx+ n 1))
                      (inner (cdr fs) h n)))))))))
;; Computed at most once per process, and only when the cache is consulted, so
;; the source-tree walk never costs a run with the cache off (the default in the
;; dev bin/jolt) or a binary, which reads its baked value.
(define aot-fingerprint-memo 'unset)
(define (aot-runtime-fingerprint)
  (when (eq? aot-fingerprint-memo 'unset)
    (set! aot-fingerprint-memo
      (or (sa-baked-global 'jolt-baked-runtime-fingerprint)
          (aot-source-fingerprint))))
  aot-fingerprint-memo)
;; …-tr when the tail-frame history is on. Whether tracing is enabled changes the
;; CODE the emitter produces — an entry prologue per fn, plus a ring save/restore
;; around every non-tail call that can reach one — so a fasl is only valid for the
;; mode it was compiled under, and the generation has to say which. It did not, so
;; the two modes shared a generation and each was served the other's artifacts. Both
;; directions were wrong, and the frame-losing one is the worse: a traced run after
;; an untraced one reported NO history frames, the feature silently turned off by a
;; cache hit. (The reverse merely paid tracing's cost with tracing nominally off,
;; which is how it surfaced.) Read from the runtime flag rather than from JOLT_TRACE
;; directly, so a REPL that calls jolt.host/enable-trace! with the env var unset is
;; keyed correctly too. trace-smoke.sh gates both directions.
;; Guarded inlining splices callee bodies into what an untraced run compiles, so
;; JOLT_GUARDED_INLINE=0 is a third mode with artifacts of its own ("-ng"); a
;; traced run never splices, so tracing alone decides its tag.
(define (aot-trace-tag)
  (cond (jolt-trace-on? "-tr")
        (hc-guarded-inline-on "")
        (else "-ng")))
;; <dir>/<jolt-version>-<runtime fingerprint>[-tr|-ng]/v1 — the version names the release
;; a fasl came from, the fingerprint pins the exact runtime that emitted it. One
;; such GENERATION per runtime; rebuilding jolt starts a new one and strands the
;; last, so the first consult in a process also collects the superseded ones.
(define (aot-generation-dir)
  (string-append (aot-cache-dir) "/" (jolt-version-string)
                 "-" (aot-runtime-fingerprint) (aot-trace-tag)))
;; Generations are kept by LAST USE, not by age: a marker file refreshed once per
;; process is the only evidence a generation is still someone's, since a run that
;; hits on everything never writes to it.
(define aot-generations-kept 3)
(define aot-prune-grace-seconds 60)
(define (aot-used-marker gen) (string-append gen "/.used"))
(define (aot-touch-used! gen)
  (guard (e (else #f))
    (let ((out (open-output-file (aot-used-marker gen) 'replace)))
      (put-string out "jolt aot cache generation\n")
      (close-port out)
      #t)))
(define (aot-file-seconds path)
  (guard (e (else 0))
    (div (sa-file-mtime-ms path) 1000)))
;; Windows refuses to delete a read-only file, and git writes its objects
;; read-only, so a failed delete clears the attribute (Chez's chmod goes through
;; _wchmod there) and tries once more. Without it a partial git clone could not
;; be scrubbed, and every retry of the clone failed on the leftover directory.
(define (aot-delete-tree path)
  (guard (e (else #f))
    (if (and (file-directory? path) (not (file-symbolic-link? path)))
        (begin
          (for-each (lambda (f) (aot-delete-tree (string-append path "/" f)))
                    (directory-list path))
          (delete-directory path))
        (or (delete-file path #f)
            (begin
              (guard (e (else #f)) (chmod path #o666))
              (delete-file path #f))))))
;; Drop every generation that is neither the current one nor among the few most
;; recently used. The grace period keeps a generation another live process may be
;; midway through: worst case that process misses and recompiles (mkdir -p and the
;; corrupt-fasl guard both recover), so this is a throughput risk, never a crash.
(define (aot-prune-generations! current)
  (guard (e (else #f))
    (let* ((root (aot-cache-dir))
           (now (aot-file-seconds (aot-used-marker current)))
           (gens (filter (lambda (p)
                           (and (not (string=? (cdr p) current))
                                (file-directory? (cdr p))
                                (fx>? (- now (car p)) aot-prune-grace-seconds)))
                         (map (lambda (d)
                                (let ((p (string-append root "/" d)))
                                  (cons (aot-file-seconds (aot-used-marker p)) p)))
                              (if (file-directory? root) (directory-list root) '()))))
           ;; newest first; the current generation holds one of the kept slots
           (ordered (sort (lambda (a b) (> (car a) (car b))) gens))
           (doomed (if (fx>? (length ordered) (fx- aot-generations-kept 1))
                       (list-tail ordered (fx- aot-generations-kept 1))
                       '())))
      (for-each (lambda (p)
                  (aot-info (string-append "pruning superseded generation " (cdr p)))
                  (aot-delete-tree (cdr p)))
                doomed))))
;; The generation is stamped and swept once per process, on the first consult.
;; The cache is an optimisation, so a generation this process cannot create (a
;; sandbox that denies ~/.jolt, a read-only mount, a root another process just
;; deleted under a parent we may not write) turns it off for the process rather
;; than failing the require: aot-cache-usable? gates the cache path, and a load
;; compiles in memory as under JOLT_AOT_CACHE=0. A generation that EXISTS but is
;; read-only stays on — its hits are served, and every write below is best effort.
(define aot-generation-memo #f)
(define aot-cache-unusable? #f)
(define aot-cache-readonly? #f)
(define aot-cache-writable-memo 'unset)
(define (aot-cache-subdir)
  (unless aot-generation-memo
    (let ((gen (aot-generation-dir)))
      (if (guard (e (else (aot-info (string-append "cache off" (ldr-condition-suffix e)))
                          #f))
            (aot-mkdir-p gen)
            #t)
          (begin
            (unless (aot-touch-used! gen)
              (set! aot-cache-readonly? #t))
            (aot-prune-generations! gen))
          (set! aot-cache-unusable? #t))
      (set! aot-generation-memo (string-append gen "/v1"))))
  aot-generation-memo)
(define (aot-cache-usable?)
  (aot-cache-subdir)
  (not aot-cache-unusable?))
;; Read-only caches can still serve hits. On a miss skip byte capture.
(define (aot-cache-writable?)
  (if (not (eq? aot-cache-writable-memo 'unset))
      aot-cache-writable-memo
      (let ((v1 (aot-cache-subdir)))
        (jolt-with-mutex ldr-tbl-mu
          (when (eq? aot-cache-writable-memo 'unset)
            (set! aot-cache-writable-memo
              (and (not aot-cache-unusable?)
                   (not aot-cache-readonly?)
                   (guard (e (else #f))
                     (aot-mkdir-p v1)
                     (let ((probe (string-append v1 "/.wprobe-"
                                                 (number->string (get-process-id)) "-"
                                                 (number->string (get-thread-id)))))
                       (let ((out (open-output-file probe 'replace)))
                         (close-output-port out))
                       (delete-file probe #f)
                       #t)))))
          aot-cache-writable-memo))))
(define (aot-cache-sanitize s)
  (list->string
    (map (lambda (c)
           (let ((n (char->integer c)))
             (if (or (and (>= n 48) (<= n 57))    ; 0-9
                     (and (>= n 65) (<= n 90))    ; A-Z
                     (and (>= n 97) (<= n 122))   ; a-z
                     (char=? c #\-) (char=? c #\.) (char=? c #\_))
                 c #\_)))
         (string->list s))))
;; byte length (hex) + full-content FNV-1a 32-bit hash (hex) of the source's
;; bytes — the bytes, not the decoded text, so a hit never decodes the source. FNV-1a is process-STABLE
;; (no randomized seed), so the key is reproducible across runs and machines —
;; required for the cache to hit at all. The length prefix stays as a cheap second
;; factor: a false share needs a genuine 32-bit collision BETWEEN SOURCES OF EQUAL
;; LENGTH, which is remote enough to sit below other failure modes here.
;;
;; This was equal-hash, which is NOT a content hash: Chez samples a bounded ~26
;; characters (first 6, ~15 strided, last 5) no matter how long the string is, so
;; for any real source ~99% of the bytes were invisible to the key. Length was
;; doing all the invalidation work, and any length-preserving edit — 42→99, <→>,
;; inc→dec, a rename to an equal-length name — kept the key and silently served
;; the previous fasl. Do not "optimize" this back to a sampling hash: the whole
;; cost is one linear pass over source jolt is about to compile anyway.
(define (aot-cache-key bv)
  (aot-cache-key-of (bytevector-length bv) (aot-bytes-hash bv)))
(define (aot-cache-key-of len hash)
  (string-append (number->string len 16) "-" (number->string hash 16)))
(define (aot-info msg)
  (when (getenv "JOLT_DEBUG")
    (display (string-append "[jolt.aot] " msg "\n") (current-error-port))))

;; --- what an artifact is good for ----------------------------------------------
;; The key covers everything whose behaviour the compile could have observed, and
;; an artifact is published or served only while the live namespaces it was, or
;; would be, compiled against match their sources. Three parts:
;;   - a compile that ran user code (a macro, an :inline fn, a data reader, #=) or
;;     read a value one computed (^:const) can have observed anything loaded, so
;;     its key folds its whole dependency closure (aot-note-user-code!);
;;   - any other compile saw only its deps' compile-time surface, so an edit to a
;;     body below it leaves its key alone (narrowing, below);
;;   - a namespace edited from outside a namespace load, at a REPL say, matches no
;;     source: consumers that could see the edit are compiled for this process
;;     and not cached (aot-note-edit!).
;;
;; --- compile-time relevance (AOT key narrowing) -------------------------------
;; A namespace's fasl bakes in what its DEPENDENCIES contributed at COMPILE
;; time: macro expansions, record/protocol registrations, and the files a macro
;; read at expansion time. Everything else a dependency defines is reached
;; through its var cell at RUNTIME — with direct-linking and whole-program
;; inference both off (the plain `jolt run` posture), the emitter never binds or
;; splices a dependency's procedure — so a dependency defining none of those
;; compile-time things changes a consumer's emitted code only through WHICH
;; vars it has: a qualified reference to a var that is gone is a compile error,
;; and under `:refer :all`/`:use` a var the dependency gains can shadow a bare
;; symbol that resolved to clojure.core before. Such a dependency contributes
;; the digest of its var names (its "surface"), not of its source, so a body
;; edit leaves its consumers' keys alone and adding or removing a var does not.
;;
;; The conservative closure stays for every posture where a dependency's
;; compiled body CAN be baked into a consumer: `jolt build` (direct-link and/or
;; inference on) and the build's pass-1 load (ldr-build-aot-cache?). JOLT_AOT_NARROW=0
;; turns the narrowing off everywhere.
;;
;; Which namespaces define a compile-time thing is recorded when they COMPILE,
;; in a sidecar named by the namespace's own source hash (`<base-for-own>.ct`):
;; the captured Scheme carries `(mark-macro! …)` for every defmacro/definline the
;; namespace defines, and the record-shape / protocol-method registries carry the
;; namespace that registered each entry. A `:refer` of a project/library var
;; makes the namespace forward that var's home (a consumer can reach it through
;; the qualified `N/x`), so it counts too.
;;
;; The ordering problem: a consumer's key is computed BEFORE its deps load, so an
;; edited dependency has no `.ct` for its new source hash yet — the moment the
;; narrowing would help most, the flag is unknown. The consumer's own sidecar
;; (`<base-for-own>.cti`) records which of its direct deps were folded by surface
;; when it was compiled, and the surface each had, or that its compile ran user
;; code and folds them all whole ("#full"). A dep with a missing flag that
;; appears there is assumed to have that surface still (the key stays stable
;; across the edit). A flag that is there can be out of date too: a dep's macros
;; can define other vars than they did, with its own source untouched. So a HIT
;; checks every dep folded by surface once the artifact's own requires have
;; loaded it and before the artifact runs anything else (aot-check-assumed!):
;; one whose compile-time surface has moved (gained/lost a var, macro, record,
;; …) has the artifact discarded and recompiled from source. So an edit to an
;; inert namespace recompiles that namespace alone; an edit that changes a
;; compile-time surface invalidates its consumers exactly as before.
;;
;; The one compile-time state a namespace can change that is NOT local to it is a
;; data reader: the fn runs while READING a source, so its code is baked into the
;; forms the read produced. Every key folds the digest of each registered reader
;; fn's namespace (see aot-readers-digest), which is blunt but sound — readers
;; are few and change rarely. A reader registered as a raw fn value (not a
;; symbol/var) has no namespace to name and stays outside this, as it is outside
;; the closure key too unless its namespace is required.
(define (aot-narrow?)
  (and (not (aot-env-off? "JOLT_AOT_NARROW"))
       (not hc-direct-link?)
       (not hc-optimize?)
       ;; a direct-linked load splices its deps' bodies, so a dep's surface is
       ;; not all of it the artifact depends on
       (not (hc-compiler-direct-linking?))
       (not (ldr-build-aot-cache?))))
(define (aot-ct-sidecar base) (string-append base ".ct"))
;; The var names a namespace interns, with what a caller's compile reads off each:
;; whether it is private, dynamic or ^:redef, and the types it declares. One hex
;; digest, asked after the capture load, so it is what the top levels defined.
;; the var's own :tag and :jolt/num-ret, and each tagged arglist's arity and tag
(define aot-kw-arglists (keyword #f "arglists"))
(define aot-kw-tag (keyword #f "tag"))
(define aot-kw-num-ret (keyword "jolt" "num-ret"))
(define (aot-var-types c)
  (define (tag-text m k)
    (let ((t (if (pmap? m) (jolt-get m k jolt-nil) jolt-nil)))
      (if (jolt-nil? t) "" (string-append " " (jolt-pr-str t)))))
  (let* ((m (var-cell-meta c))
         (al (if (pmap? m) (jolt-get m aot-kw-arglists jolt-nil) jolt-nil)))
    (string-append
      (tag-text m aot-kw-tag) (tag-text m aot-kw-num-ret)
      (if (or (jolt-nil? al) (not (jolt-sequential? al)))
          ""
          (apply string-append
                 (map (lambda (v)
                        (let ((t (tag-text (jolt-meta v) aot-kw-tag)))
                          (if (string=? t "") "" (string-append " /" (number->string (jolt-count v)) t))))
                      (seq->list al)))))))
(define (aot-ns-surface name)
  (let ((names (sort string<?
                     (fold-left (lambda (acc c)
                                  (if (var-cell-defined? c)
                                      (cons (string-append (var-cell-name c)
                                                           (if (var-private? c) " p" "")
                                                           (if (hc-var-opted-out? c) " d" "")
                                                           (aot-var-types c))
                                            acc)
                                      acc))
                                '() (ns-cells-list name)))))
    (number->string
      (fold-left (lambda (h n) (aot-hash-mix h (aot-content-hash n))) 19 names)
      16)))
;; A temp name no other writer picks. The pid alone isn't enough: containers
;; sharing a cache directory each have a pid 1.
(define aot-temp-count 0)
(define (aot-temp-name path)
  (let ((t (current-time 'time-utc))
        (n (jolt-with-mutex ldr-tbl-mu (set! aot-temp-count (fx+ aot-temp-count 1)) aot-temp-count)))
    (string-append path ".part" (number->string (get-process-id)) "-"
                   (number->string (time-second t) 36) (number->string (time-nanosecond t) 36) "-"
                   (number->string n))))
;; Drop the temp files writers left behind when they were killed. A writer holds
;; one for well under a second, but whether it is alive can't be asked of a pid
;; from another container, so only one untouched for a day is taken as abandoned.
;; A directory is scanned once per process, when it first publishes there.
(define aot-part-abandoned-seconds 86400)
(define aot-parts-swept '())
(define (aot-sweep-parts! dir)
  (unless (member dir aot-parts-swept)
    (jolt-with-mutex ldr-tbl-mu (set! aot-parts-swept (cons dir aot-parts-swept)))
    (guard (e (else #f))
      (let ((now (time-second (current-time 'time-utc))))
        (for-each
          (lambda (f)
            (when (aot-part-name? f)
              (let ((p (string-append dir "/" f)))
                (when (> (- now (aot-file-seconds p)) aot-part-abandoned-seconds)
                  (delete-file p #f)))))
          (directory-list dir))))))
;; "<file>.part<digit>…"
(define (aot-part-name? f)
  (let ((n (string-length f)))
    (let loop ((i (fx- n 6)))
      (cond ((fx<? i 0) #f)
            ((and (char=? (string-ref f i) #\.)
                  (string=? (substring f i (fx+ i 5)) ".part")
                  (char-numeric? (string-ref f (fx+ i 5)))) #t)
            (else (loop (fx- i 1)))))))
;; A sidecar written whole or not at all: to a file of this process's own, then
;; renamed over the sidecar, so another process reading it sees the old file or
;; the new one. Writing in place ('replace deletes the file first) let a reader
;; that had just seen the file exist find it gone, and two processes compiling
;; the same namespace ended one of them with a FileNotFoundException.
(define (aot-write-sidecar! path write!)
  (let ((tmp (aot-temp-name path)))
    (guard (e (else (guard (e2 (#t #f)) (delete-file tmp #f)) #f))
      (let ((out (open-output-file tmp 'replace)))
        ;; closed on a failed write too, or the .part stays open (and, on
        ;; Windows, undeletable)
        (guard (e (else (close-port out) (raise e)))
          (write! out))
        (close-port out))
      (rename-replace! tmp path))))
(define (aot-write-ct! base relevant? surface lazy-safe?)
  (aot-write-sidecar! (aot-ct-sidecar base)
    (lambda (out)
      (put-string out (if relevant? "1\n" (string-append "0 " surface "\n")))
      (when lazy-safe? (put-string out "lazy\n")))))
;; The compile-time state of a namespace, keyed by its CURRENT source hash:
;;   a string — inert: its artifact says it defines nothing a consumer's compile
;;              bakes in beyond its var names; the string is their digest
;;   relevant — it defines (or may define) macros/records/protocols/forwarded vars
;;   unknown  — no artifact for this exact source (just edited, never compiled)
;; Also memoizes whether the .ct sidecar's second line marks the namespace
;; lazy-safe (pure definitions only, safe to defer on AOT cache replay under
;; --lazy-ns / JOLT_LAZY_NS=1).
(define aot-ct-state-memo (make-hashtable string-hash string=?))
(define aot-ct-lazy-memo (make-hashtable string-hash string=?))
(define (aot-ct-has-lazy-line? s)
  (let ((n (string-length s)))
    (let loop ((i 0))
      (cond ((fx>=? i n) #f)
            ((char=? #\newline (string-ref s i))
             (let ((j (fx+ i 1)))
               (and (fx<=? (fx+ j 4) n)
                    (string=? (substring s j (fx+ j 4)) "lazy"))))
            (else (loop (fx+ i 1)))))))
(define (aot-ct-state name)
  (let ((cached (hashtable-ref aot-ct-state-memo (aot-memo-key name) 'miss)))
    (if (not (eq? cached 'miss))
        cached
        (let* ((own (aot-own-key name))
               (lazy? #f)
               (v (if (not own)
                      'unknown
                      (let ((p (aot-ct-sidecar (aot-base-for-own name own))))
                        ;; gone between the check and the read (another
                        ;; process's cache upkeep): as if never written
                        (if (not (file-exists? p))
                            'unknown
                            (let ((s (guard (e (else "")) (read-file-string p))))
                              (set! lazy? (aot-ct-has-lazy-line? s))
                              (cond
                                ((and (fx>? (string-length s) 0)
                                      (char=? #\1 (string-ref s 0)))
                                 'relevant)
                                ((aot-ct-inert-surface s))
                                (else 'unknown))))))))
          (jolt-with-mutex ldr-tbl-mu
            (hashtable-set! aot-ct-state-memo (aot-memo-key name) v)
            (hashtable-set! aot-ct-lazy-memo (aot-memo-key name) lazy?))
          v))))
(define (aot-ct-lazy-safe? name)
  (aot-ct-state name)
  (jolt-with-mutex ldr-tbl-mu
    (hashtable-ref aot-ct-lazy-memo (aot-memo-key name) #f)))
;; "0 <surface>" → the surface string; anything else (an older "0" with no
;; digest included) → #f.
(define (aot-ct-inert-surface s)
  (let ((n (string-length s)))
    (and (fx>? n 2) (char=? #\0 (string-ref s 0)) (char=? #\space (string-ref s 1))
         (let loop ((e 2))
           (if (or (fx=? e n) (char=? #\newline (string-ref s e)))
               (and (fx>? e 2) (substring s 2 e))
               (loop (fx+ e 1)))))))
;; The direct deps a compiled namespace folded by surface, each with the surface
;; it folded ("<dep> <surface>" lines), or "#full" when its compile ran user
;; code. Named by the namespace's own hash, like the other sidecars.
(define (aot-cti-sidecar base) (string-append base ".cti"))
(define (aot-write-cti! base pairs)
  (aot-write-sidecar! (aot-cti-sidecar base)
    (lambda (out)
      (if (eq? pairs 'full) (put-string out "#full\n") (for-each (lambda (pr)
                  (put-string out (car pr)) (put-string out " ")
                  (put-string out (cdr pr)) (put-string out "\n"))
                (sort (lambda (a b) (string<? (car a) (car b))) pairs))))))
;; The recorded .cti: an alist dep → surface, or 'full.
(define aot-assumed-memo (make-hashtable string-hash string=?))
(define (aot-assumed-inert name own)
  (or (hashtable-ref aot-assumed-memo (aot-memo-key name) #f)
      (let* ((lines (aot-read-dep-list (aot-cti-sidecar (aot-base-for-own name own))))
             (v (if (equal? lines '("#full")) 'full (fold-right
                 (lambda (line acc)
                   (let ((sp (let loop ((i 0))
                               (cond ((fx=? i (string-length line)) #f)
                                     ((char=? #\space (string-ref line i)) i)
                                     (else (loop (fx+ i 1)))))))
                     (if (and sp (fx>? sp 0) (fx<? (fx+ sp 1) (string-length line)))
                         (cons (cons (substring line 0 sp)
                                     (substring line (fx+ sp 1) (string-length line)))
                               acc)
                         acc)))
                 '() lines))))
        (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-assumed-memo (aot-memo-key name) v))
        v)))
;; The surface DEP contributes to a key computed with ASSUMED (the recorded
;; alist of the namespace being keyed) in force, or #f when it contributes its
;; whole digest.
(define (aot-dep-surface dep assumed)
  (and (not (eq? assumed 'full))
       (aot-narrow?)
       (let ((st (aot-ct-state dep)))
         (cond ((string? st) st)
               ((eq? st 'relevant) #f)
               (else (let ((a (assoc dep assumed))) (and a (cdr a))))))))
;; The digest a consumer folds for one dependency. An inert dependency
;; contributes its surface; everything else keeps its whole compiled
;; contribution, which below a consumer that ran user code is the whole closure.
(define (aot-dep-contribution dep assumed)
  (let ((sf (aot-dep-surface dep assumed)))
    (if sf
        (aot-hash-mix 17 (aot-content-hash sf))
        (aot-ns-digest dep (eq? assumed 'full)))))
;; The (dep . surface) pairs the loading artifact's key rests on and that are
;; still to be checked, in a box; #f outside a cached load.
(define aot-loading-assumed (sa-make-fresh-parameter #f))
(define (aot-assumption-holds? a) (equal? (aot-ct-state (car a)) (cdr a)))
;; Between two forms of the artifact: every dep that has finished loading must
;; read inert with the surface folded for it.
(define (aot-check-assumed!)
  (let ((b (aot-loading-assumed)))
    (when (and b (pair? (unbox b)))
      (set-box! b (filter (lambda (a)
                            (cond ((or (not (hashtable-ref loaded-ns (car a) #f))
                                       (hashtable-ref ldr-loading (car a) #f)) #t)
                                  ((aot-assumption-holds? a) #f)
                                  (else (aot-raise-stale!))))
                          (unbox b))))))
;; The loading artifact was compiled against something this process doesn't have:
;; aot-safe-load-or-recompile compiles the namespace instead. Not a condition, so
;; nothing on the way takes it for the program's own error.
(define-record-type aot-stale (fields) (nongenerative))
(define (aot-stale-signal? e)
  (or (aot-stale? e) (and (jolt-throw-condition? e) (aot-stale? (jolt-unwrap-throw e)))))
(define (aot-raise-stale!) (raise (make-aot-stale)))
(set-aot-stale-hook! (lambda () (when (aot-loading-file) (aot-raise-stale!))))

;; --- user code at compile time ------------------------------------------------
;; NS is the runtime's own: its code is in the generation's fingerprint. The
;; image is asked first, since a project with org.clojure/clojure on its classpath
;; has a clojure/core.clj that is not what runs.
(define aot-runtime-ns-memo (make-hashtable string-hash string=?))
(define (aot-runtime-ns? ns)
  (let ((m (hashtable-ref aot-runtime-ns-memo ns 'miss)))
    (if (not (eq? m 'miss))
        m
        (let ((v (or (and (hashtable-ref ldr-runtime-image-ns ns #f) (not (ldr-ns-replaced? ns)))
                     (let ((f (find-ns-file ns))) (and f (ldr-install-file? f) #t)))))
          (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-runtime-ns-memo ns v))
          v))))
;; rt.ss note-compile-input!: the compile ran user code, or code of a namespace
;; edited by hand.
(define (aot-note-user-code! ns)
  (let ((rec (current-load-record)))
    (when (and rec (load-record-open? rec))
      (unless (and ns (aot-runtime-ns? ns))
        (load-record-user-code?-set! rec #t)
        (when (and ns (hashtable-ref aot-live-edits ns #f)) (load-record-live-edit?-set! rec #t))))))

;; --- namespaces edited by hand ------------------------------------------------
;; NS -> 'root (only var roots were replaced, by alter-var-root) or 'def (a def, a
;; declare, an unmap, or metadata), for edits made outside a namespace load. What
;; a load does is described by the sources loaded. Removing the namespace clears
;; it: what comes back is what its source says.
(define aot-live-edits (make-hashtable string-hash string=?))
;; Is a namespace load running here?
(define ldr-in-load? (sa-make-fresh-parameter #f))
;; The last (namespace . mark): a loop of alter-var-roots or defs asks only this.
(define aot-last-edit '(#f . #f))
(define (aot-note-edit! ns kind)
  (unless (and (not (eq? kind 'removed))
               (or (let ((l aot-last-edit)) (and (eq? ns (car l)) (or (eq? (cdr l) 'def) (eq? (cdr l) kind))))
                   (ldr-in-load?)))
    (jolt-with-mutex ldr-tbl-mu
      (let ((was (hashtable-ref aot-live-edits ns #f)))
        (set! aot-last-edit '(#f . #f))
        (unless (if (eq? kind 'removed) (not was) (or (eq? was 'def) (eq? was kind)))
          (if (eq? kind 'removed)
              (hashtable-delete! aot-live-edits ns)
              (hashtable-set! aot-live-edits ns kind))
          (set! aot-any-live-edit (list 'unknown)))
        (unless (eq? kind 'removed)
          (set! aot-last-edit (cons ns (hashtable-ref aot-live-edits ns kind))))))))
;; Whether an edited namespace is one a key can cover: the runtime's own defs at
;; boot, and a script's or the REPL's namespace, are in the table too.
;; #t, #f, or a fresh pair per edit until asked
(define aot-any-live-edit (list 'unknown))
(define (aot-any-live-edit?)
  (let ((m aot-any-live-edit))
    (if (not (pair? m))
        m
        (let* ((nss (jolt-with-mutex ldr-tbl-mu (hashtable-keys aot-live-edits)))
               (v (and (exists aot-cacheable-file (vector->list nss)) #t)))
          (jolt-with-mutex ldr-tbl-mu
            (when (eq? m aot-any-live-edit) (set! aot-any-live-edit v)))
          v))))
;; Whether a compile of NAME against DEPS sees only what their sources say. One
;; that can run or splice their code (FULL?) sees any edit below it; another sees
;; which vars its deps have and their metadata.
(define (aot-live-matches? name deps full?)
  (or (not (aot-any-live-edit?))
      (and (not (eq? 'def (hashtable-ref aot-live-edits name #f)))
           (if full?
               (let ((seen (make-hashtable string-hash string=?)))
                 (let walk ((ds deps))
                   (for-all (lambda (d)
                              (or (hashtable-ref seen d #f)
                                  (begin
                                    (hashtable-set! seen d #t)
                                    (and (not (hashtable-ref aot-live-edits d #f))
                                         (let ((own (aot-own-key d)))
                                           (or (not own) (walk (aot-dep-list d own))))))))
                            ds)))
               (not (exists (lambda (d) (eq? 'def (hashtable-ref aot-live-edits d #f))) deps))))))
(define (aot-sees-all? assumed) (or (eq? assumed 'full) (not (aot-narrow?))))
(set-aot-hooks! aot-note-edit! aot-note-user-code!)

(define (aot-cstring bv)
  (let loop ((i 0))
    (if (or (fx=? i (bytevector-length bv)) (fx=? 0 (bytevector-u8-ref bv i)))
        (utf8->string (let ((out (make-bytevector i))) (bytevector-copy! bv 0 out 0 i) out))
        (loop (fx+ i 1)))))
;; The executable this process is running, or #f — asked of the OS rather than
;; read off argv[0], which is whatever the caller passed (build.ss bld-self-exe).
(define aot-self-exe-memo 'unset)
(define (aot-self-exe)
  (when (eq? aot-self-exe-memo 'unset)
    (set! aot-self-exe-memo
      (guard (e (else #f))
        (case (sa-os-family)
          ((macos)
           (let ((f (jolt-foreign-proc-safe "_NSGetExecutablePath" '(u8* u8*) 'int)))
             (and f
                  (let ((buf (make-bytevector 4096 0)) (sz (make-bytevector 4 0)))
                    (bytevector-u32-native-set! sz 0 4096)
                    (and (fx=? 0 (f buf sz)) (aot-cstring buf))))))
          ((linux)
           (let ((f (jolt-foreign-proc-safe "readlink" '(string u8* size_t) 'long)))
             (and f
                  (let* ((buf (make-bytevector 4096 0)) (n (f "/proc/self/exe" buf 4095)))
                    (and (fx>? n 0) (aot-cstring buf))))))
          ((windows) (win32-exe-path))
          (else #f)))))
  (and (string? aot-self-exe-memo) (file-exists? aot-self-exe-memo) aot-self-exe-memo))
;; The launcher sets this before dispatching. Source mode runs plain Chez.
(define jolt-standalone-binary #f)
;; The jolt executable this process is, when it is one: a built jolt binary
;; answers its own path. nil in source mode (a plain Chez runs the CLI, and
;; bin/jolt exports JOLT_EXE instead) — the caller falls back to `jolt` on PATH.
(def-var! "jolt.host" "self-exe"
  (lambda () (or (and jolt-standalone-binary (aot-self-exe)) jolt-nil)))

;; --- dependency closure ------------------------------------------------------
;; A namespace's fasl bakes in what its dependencies contributed at compile time —
;; macro expansions, inlined defs, record shapes — so its own source hash does not
;; describe it. Editing a macro namespace left every consumer serving expansions of
;; a definition that no longer existed. The key therefore folds in the key of each
;; namespace this one required, which makes it transitive by construction: a change
;; three namespaces down moves each key on the path.
;;
;; The requires are learned by RECORDING them during the compile that produced the
;; fasl, not by re-parsing ns forms: the loader funnels every require/use through
;; ns-load+register (ns.ss), so the record covers a top-level (require …) and a
;; :require clause alike. They are written beside the fasl, in a sidecar named by
;; the namespace's own hash alone — the one key derivable before its deps are known.
;;
;; The record is io.ss's load-record. A namespace's sidecars describe a graph
;; compiled with one set of options, so it notes the edges that cross a binding of
;; them too (mixed), even on a deduped require.
(define (aot-new-record) (new-load-record (aot-linkage-tag)))
;; Called from the require/use load step for every target, whether or not the
;; target was already loaded — a dedup'd require is still a dependency.
(define (aot-record-dep! name)
  (let ((rec (current-load-record)))
    (when (and rec (load-record-open? rec))
      (jolt-with-mutex (load-record-mu rec)
        (unless (member name (load-record-deps rec))
          (load-record-deps-set! rec (cons name (load-record-deps rec))))
        (unless (equal? (load-record-linkage rec) (aot-linkage-tag))
          (load-record-mixed-set! rec (cons name (load-record-mixed rec))))))))

(define (aot-dep-sidecar base) (string-append base ".deps"))
;; Through a temp file and a rename, like every other sidecar: written in place,
;; a run reading it while another process rewrote it saw a truncated list and
;; keyed on part of it.
(define (aot-write-dep-list! path names)
  (aot-write-sidecar! path
    (lambda (out) (for-each (lambda (n) (put-string out n) (put-string out "\n")) names))))
(define (aot-read-dep-list path)
  (if (file-exists? path)
      (guard (e (else '()))
        (filter (lambda (s) (fx>? (string-length s) 0))
                (bld-string-lines-like (read-file-string path))))
      '()))
;; --- files read at compile time ----------------------------------------------
;; The same argument as the dependency closure, for the other thing a compile can
;; bake in. A macro that slurps a SQL migration embeds that file's CONTENTS in the
;; artifact; keying on the .clj alone left every consumer serving the previous
;; build's statements out of the cache, with nothing to notice — the .clj is
;; untouched, so its hash still matches (jolt#576).
;;
;; The reads are RECORDED during the compile, the way the requires are: io.ss's
;; load-record is bound around the capture load and every user-facing read
;; (slurp, io/reader, io/input-stream, io/resource, Files/read*) announces its
;; path. That covers a path spelled any of the ways a program can spell one,
;; without the loader having to know which.
;;
;; The sidecar is written only when the namespace actually read something, so the
;; ordinary namespace carries no extra file — and it is DELETED when a recompile
;; reads nothing, since it is named by the own hash and a stale one would
;; otherwise still be found under an unchanged source.
;;
;; It is named by where the source was found as well as by the own hash. The
;; paths in it are this copy's reads, in this copy's tree. Another copy of the
;; same bytes (a second checkout, another git pin of the same library) reads its
;; own files, but under the own hash alone it was handed the first copy's list:
;; it folded the digests of files it never read, which hadn't changed, and its
;; key landed on the first copy's .so, so an edit to its own resource moved
;; nothing. Only a namespace that reads something has a list, so every other
;; artifact is still shared from any directory, and a reader's .so was already
;; specific to its tree through the paths the fold mixes in.
;;
;; The source roots are in the name too. They decide which file a read lands on
;; (io/resource probes them in order and stops at the first hit), so one library
;; checkout used by two projects whose classpaths supply different copies of a
;; resource has two lists: under one, the second project folded the first
;; project's (unchanged) files and loaded its build.
;;
;; The context is taken once, when the namespace's own key is remembered
;; (aot-remember-own-key!), and kept in the memo: the list written after the
;; compile and the one a consumer's key walk reads must be the same file even
;; when the roots change later in the process (add-deps).
(define (aot-res-location file)
  (if (or (not file)
          (ldr-absolute-path? file)
          (embedded-resource-ref file)
          (jar-path-split file))
      (or file "")
      (string-append (jolt-user-dir) "/" file)))
;; The roots' hash, recomputed only when the list itself is replaced.
(define aot-roots-hash-memo (cons #f 0))
(define (aot-roots-hash)
  (let ((roots (get-source-roots))
        (m aot-roots-hash-memo))
    (if (eq? (car m) roots)
        (cdr m)
        (let ((h (fold-left (lambda (h r) (aot-hash-mix h (aot-content-hash r))) 17 roots)))
          (set! aot-roots-hash-memo (cons roots h))
          h))))
(define (aot-res-context file)
  (aot-hash-mix (aot-content-hash (aot-res-location file)) (aot-roots-hash)))
(define (aot-res-sidecar base ctx)
  (string-append base "-at" (number->string ctx 16) ".res"))
(define (aot-write-res-list! path paths)
  (if (null? paths)
      (guard (e (else #f)) (delete-file path #f))
      (aot-write-dep-list! path paths)))
;; What one recorded file contributes: its length and content, or 0 when it isn't
;; there. ABSENT has to be a value of its own rather than "no contribution":
;; (io/resource "003.sql") answering nil is a compile-time answer, and adding the
;; file has to move the key. An empty file hashes to something else (the fold of a
;; zero length with FNV's basis), so the two never collide.
(define (aot-file-digest path)
  (if (aot-env-read? path)
      (aot-env-digest (substring path (string-length io-env-read-prefix) (string-length path)))
      (aot-path-digest path)))
;; A recorded environment read (io.ss io-note-env-read!): the variable's value as
;; System/getenv serves it now. Unset is a value of its own, as an absent file is:
;; a macro that answered "unset" has to recompile once the variable is set.
(define (aot-env-read? s)
  (let ((n (string-length io-env-read-prefix)))
    (and (fx>=? (string-length s) n)
         (string=? (substring s 0 n) io-env-read-prefix))))
(define (aot-env-value-hash v)
  (if (string? v) (aot-hash-mix 1 (aot-content-hash v)) 0))
(define (aot-env-digest name)
  (guard (e (else 0))
    (if (string=? name "\x0;*")
        ;; (System/getenv) with no argument read every variable
        (fold-left (lambda (h p)
                     (aot-hash-mix (aot-hash-mix h (aot-content-hash (car p)))
                                   (aot-env-value-hash (cdr p))))
                   17 (sort (lambda (a b) (string<? (car a) (car b))) (env-served-pairs)))
        (aot-env-value-hash (env-served name)))))
(define (aot-path-digest path)
  (guard (e (else 0))
    (if (if (jar-path? path) (jar-path-exists? path) (file-exists? path))
        (let ((lh (aot-content-of path)))
          (aot-hash-mix (car lh) (cdr lh)))
        0)))
;; PATH's (length . FNV-1a hash), from the release-jar store when PATH is an
;; entry of one (below), else from reading it.
(define (aot-content-of path)
  (let* ((stamp (aot-source-stamp path))
         (known (aot-release-entry-lookup path stamp)))
    (or known
        (let* ((bv (read-file-bytes path))
               (lh (cons (bytevector-length bv) (aot-bytes-hash bv))))
          (aot-release-entry-record! path stamp lh)
          lh))))

;; --- immutable roots (release jars + pinned git checkouts), keyed by stat -----
;; A Maven release artifact or a content-addressed :git/sha checkout is never
;; republished under the same path, so what its entries hash to is fixed once
;; read. jolt.deps names those roots (add-immutable-roots!).
;;   - For a jar entry, (length . hash) is kept per (jar, jar-mtime).
;;   - For a file under an immutable directory root (e.g. ~/.gitlibs/.../<sha>/src),
;;     (file-mtime . (length . hash)) is kept per root so a warm start stats the
;;     file without opening or hashing it, while any manual edit still moves mtime
;;     and invalidates the entry immediately.
;; Everything else — a SNAPSHOT, a :local/root, project sources — keeps full
;; content hashing.
(define ldr-immutable-roots (make-hashtable string-hash string=?))
(define ldr-immutable-dir-roots '())
(define (aot-strip-trailing-sep r)
  (let loop ((n (string-length r)))
    (if (and (fx>? n 1)
             (let ((c (string-ref r (fx- n 1))))
               (or (char=? c #\/) (char=? c #\\))))
        (loop (fx- n 1))
        (if (fx=? n (string-length r)) r (substring r 0 n)))))
(def-var! "jolt.host" "add-immutable-roots!"
  (lambda (roots)
    (jolt-with-mutex ldr-tbl-mu
      (for-each (lambda (r0)
                  (when (string? r0)
                    (let ((r (aot-strip-trailing-sep r0)))
                      (hashtable-set! ldr-immutable-roots r0 #t)
                      (hashtable-set! ldr-immutable-roots r #t)
                      ;; Directories (not .jar/.zip files) also enter the prefix
                      ;; list for path-under-root matching.
                      (let ((n (string-length r)))
                        (unless (or (fx=? n 0)
                                    (and (fx>=? n 4)
                                         (or (string=? (substring r (fx- n 4) n) ".jar")
                                             (string=? (substring r (fx- n 4) n) ".zip")))
                                    (member r ldr-immutable-dir-roots))
                          (let ((next (cons r ldr-immutable-dir-roots)))
                            (memory-order-release)
                            (set! ldr-immutable-dir-roots next)))))))
                (seq->list roots)))
    jolt-nil))
;; FILE's jar and entry when FILE is an entry of a release jar, else #f.
(define (aot-release-entry file)
  (let ((parts (jar-path-split file)))
    (and parts
         (let ((jar (file-url->path (car parts))))
           (and (hashtable-ref ldr-immutable-roots jar #f)
                (cons jar (uri-decode-lenient (cdr parts))))))))
;; (root . rel-path) when FILE is a file under an immutable directory root, else #f.
(define (aot-immutable-dir-entry file)
  (and (string? file)
       (pair? ldr-immutable-dir-roots)
       (not (jar-path-split file))
       (let ((flen (string-length file)))
         (let loop ((rs ldr-immutable-dir-roots))
           (if (null? rs)
               #f
               (let* ((r (car rs)) (rlen (string-length r)))
                 (if (and (fx>? flen (fx+ rlen 1))
                          (let ((sep (string-ref file rlen)))
                            (or (char=? sep #\/) (char=? sep #\\)))
                          (string=? (substring file 0 rlen) r))
                     (cons r (substring file (fx+ rlen 1) flen))
                     (loop (cdr rs)))))))))
;; jar -> #(stamp table), the table entry -> (length . hash)
(define aot-release-stores (make-hashtable string-hash string=?))
;; immutable dir root -> table(rel -> #(stamp len hash))
(define aot-dir-stores (make-hashtable string-hash string=?))
(define (aot-release-store-path jar stamp)
  (string-append (aot-cache-subdir) "/jars/" (aot-cache-sanitize jar)
                 "-" (number->string stamp 16) ".keys"))
(define (aot-dir-store-path root)
  (string-append (aot-cache-subdir) "/jars/" (aot-cache-sanitize root) ".dirkeys"))
;; One line per entry: length and hash in hex, then the entry name, which is last
;; because it may hold spaces. A line that doesn't parse is skipped; its entry is
;; just read again.
(define (aot-release-store-read path)
  (let ((tbl (make-hashtable string-hash string=?)))
    (for-each
      (lambda (line)
        (let* ((sp1 (aot-index-of line #\space 0))
               (sp2 (and sp1 (aot-index-of line #\space (fx+ sp1 1))))
               (len (and sp2 (string->number (substring line 0 sp1) 16)))
               (hash (and sp2 (string->number (substring line (fx+ sp1 1) sp2) 16))))
          (when (and len hash)
            (hashtable-set! tbl (substring line (fx+ sp2 1) (string-length line))
                            (cons len hash)))))
      (aot-read-dep-list path))
    tbl))
;; Dir-root store format: "<stamp-hex> <len-hex> <hash-hex> <rel-path>"
(define (aot-dir-store-read path)
  (let ((tbl (make-hashtable string-hash string=?)))
    (for-each
      (lambda (line)
        (let* ((sp1 (aot-index-of line #\space 0))
               (sp2 (and sp1 (aot-index-of line #\space (fx+ sp1 1))))
               (sp3 (and sp2 (aot-index-of line #\space (fx+ sp2 1))))
               (st  (and sp3 (string->number (substring line 0 sp1) 16)))
               (len (and sp3 (string->number (substring line (fx+ sp1 1) sp2) 16)))
               (hash (and sp3 (string->number (substring line (fx+ sp2 1) sp3) 16))))
          (when (and st len hash)
            (hashtable-set! tbl (substring line (fx+ sp3 1) (string-length line))
                            (vector st len hash)))))
      (aot-read-dep-list path))
    tbl))
(define (aot-index-of s c from)
  (let loop ((i from))
    (cond ((fx>=? i (string-length s)) #f)
          ((char=? (string-ref s i) c) i)
          (else (loop (fx+ i 1))))))
(define (aot-release-store jar stamp)
  (let ((st (hashtable-ref aot-release-stores jar #f)))
    (if (and st (eqv? (vector-ref st 0) stamp))
        (vector-ref st 1)
        (let* ((tbl (aot-release-store-read (aot-release-store-path jar stamp)))
               (entry (vector stamp tbl)))
          (memory-order-release)
          (jolt-with-mutex ldr-tbl-mu
            (let ((cur (hashtable-ref aot-release-stores jar #f)))
              (if (and cur (eqv? (vector-ref cur 0) stamp))
                  (vector-ref cur 1)
                  (begin
                    (hashtable-set! aot-release-stores jar entry)
                    tbl))))))))
(define (aot-dir-store root)
  (or (hashtable-ref aot-dir-stores root #f)
      (let ((tbl (aot-dir-store-read (aot-dir-store-path root))))
        (memory-order-release)
        (jolt-with-mutex ldr-tbl-mu
          (or (hashtable-ref aot-dir-stores root #f)
              (begin (hashtable-set! aot-dir-stores root tbl) tbl))))))
(define (aot-release-entry-lookup file stamp)
  (and (fixnum? stamp)
       (cond
         ((aot-release-entry file)
          => (lambda (je) (hashtable-ref (aot-release-store (car je) stamp) (cdr je) #f)))
         ((aot-immutable-dir-entry file)
          => (lambda (de)
               (let ((e (hashtable-ref (aot-dir-store (car de)) (cdr de) #f)))
                 (and e (eqv? (vector-ref e 0) stamp)
                      (cons (vector-ref e 1) (vector-ref e 2))))))
         (else #f))))
;; Remember an entry read from a release jar or immutable dir root, and rewrite
;; its store (temp + rename, so a concurrent reader sees the old store or the new
;; one). Best effort: a store that can't be written only means reading the entry
;; again.
(define (aot-release-entry-record! file stamp lh)
  (when (fixnum? stamp)
    (cond
      ((aot-release-entry file)
       => (lambda (je)
            (let ((tbl (aot-release-store (car je) stamp))
                  (path (aot-release-store-path (car je) stamp)))
              (jolt-with-mutex ldr-tbl-mu
                (memory-order-release)
                (hashtable-set! tbl (cdr je) lh)
                (guard (e (else #f))
                  (aot-mkdir-p (path-parent path))
                  (aot-sweep-parts! (path-parent path))
                  (let* ((tmp (aot-temp-name path))
                         (out (open-output-file tmp 'replace)))
                    (let-values (((ks vs) (hashtable-entries tbl)))
                      (vector-for-each
                        (lambda (k v)
                          (put-string out (number->string (car v) 16)) (put-string out " ")
                          (put-string out (number->string (cdr v) 16)) (put-string out " ")
                          (put-string out k) (put-string out "\n"))
                        ks vs))
                    (close-port out)
                    (rename-replace! tmp path)))))))
      ((aot-immutable-dir-entry file)
       => (lambda (de)
            (let ((tbl (aot-dir-store (car de)))
                  (path (aot-dir-store-path (car de))))
              (jolt-with-mutex ldr-tbl-mu
                (let ((entry (vector stamp (car lh) (cdr lh))))
                  (memory-order-release)
                  (hashtable-set! tbl (cdr de) entry))
                (guard (e (else #f))
                  (aot-mkdir-p (path-parent path))
                  (aot-sweep-parts! (path-parent path))
                  (let* ((tmp (aot-temp-name path))
                         (out (open-output-file tmp 'replace)))
                    (let-values (((ks vs) (hashtable-entries tbl)))
                      (vector-for-each
                        (lambda (k v)
                          (put-string out (number->string (vector-ref v 0) 16)) (put-string out " ")
                          (put-string out (number->string (vector-ref v 1) 16)) (put-string out " ")
                          (put-string out (number->string (vector-ref v 2) 16)) (put-string out " ")
                          (put-string out k) (put-string out "\n"))
                        ks vs))
                    (close-port out)
                    (rename-replace! tmp path))))))))))
;; The PATH is folded alongside its content, so gaining or losing an entry moves
;; the digest even when the contents happen to coincide. Sorted, like the deps, so
;; the result doesn't depend on the order the reads happened to be recorded in.
(define (aot-res-fold paths)
  (fold-left (lambda (h p)
               (aot-hash-mix (aot-hash-mix h (aot-content-hash p)) (aot-file-digest p)))
             17 (sort string<? paths)))
;; A dependency's recorded reads, for the transitive fold. Memoized per process
;; like the dep digest — a namespace required from several places is hashed once.
(define aot-res-digest-memo (make-hashtable string-hash string=?))
(define (aot-res-digest name own)
  (or (hashtable-ref aot-res-digest-memo (aot-memo-key name) #f)
      (let ((d (aot-res-fold (aot-read-dep-list
                               (aot-res-sidecar (aot-base-for-own name own)
                                                (aot-res-ctx name))))))
        (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-res-digest-memo (aot-memo-key name) d))
        d)))

;; local line splitter — build.ss's is not loaded on the run path.
(define (bld-string-lines-like s)
  (let ((n (string-length s)))
    (let loop ((i 0) (start 0) (acc '()))
      (cond ((fx>=? i n) (reverse (if (fx>? i start) (cons (substring s start i) acc) acc)))
            ((char=? (string-ref s i) #\newline)
             (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc)))
            (else (loop (fx+ i 1) start acc))))))

;; A namespace contributes to a key only if it is cacheable: install-owned source
;; (stdlib, jolt-core) is part of the runtime and already covered by the runtime
;; fingerprint, so it is skipped — which keeps the walk to project and library
;; namespaces instead of the whole prelude.
(define (aot-cacheable-file name)
  (let ((f (find-ns-file name)))
    (and f (not (ldr-install-file? f)) f)))
;; A namespace's own key, read once per process and shared by every consult: the
;; dep walk of each consumer folds it, and the namespace's own load needs it
;; again. Each entry is #(key file stamp) — the stamp (aot-source-stamp) says
;; which state of the file the key was read from, so the load can tell whether
;; the walk's key still describes the source it is about to load.
(define aot-own-key-memo (make-hashtable string-hash string=?))
;; What a key read from FILE is good for: the backing file's modification time
;; (the archive's, for a jar entry — zipdir-for re-reads an index on the same
;; stamp), 'embedded for a baked source that cannot change, or #f when the file
;; can't be stat'ed and nothing is trusted. A stat, never an open: the point is
;; not to touch the file.
(define (aot-source-stamp file)
  (if (embedded-resource-ref file)
      'embedded
      (let ((parts (jar-path-split file)))
        (guard (e (#t #f))
          (sa-file-mtime-ms (if parts (file-url->path (car parts)) file))))))
;; Read FILE and key it: (values key bytes stamp). The stamp is taken before the
;; read, so a write racing the read leaves a stamp that no longer matches.
;; An entry of a release jar whose key is already stored answers without a read,
;; and #f in place of the bytes.
;;
;; The key folds in FILE's NAME as well as the bytes, because the artifact bakes
;; the name in: it is the var :file metadata, the source registry's frame file,
;; and *file* to a macro expanding there. That is the classpath name
;; (ldr-source-name), so the same source under the same name is the same artifact
;; from any root and any directory, and a project that moves keeps its cache. The
;; name still has to be in the key: the same bytes as a.clj and as a.cljc, or as
;; the classpath name and as a load-file's absolute path, bake different names.
;; Folded into the own key rather than the artifact name, so a consumer whose
;; macro expansion carried the name moves with it.
(define (aot-read-own-key name file)
  (let* ((stamp (aot-source-stamp file))
         (known (aot-release-entry-lookup file stamp))
         (at (lambda (len hash)
               (string-append (aot-cache-key-of len hash) "-"
                              (number->string (aot-bytes-hash (string->utf8 (ldr-source-name file))) 16)))))
    (if known
        (values (at (car known) (cdr known)) #f stamp)
        (begin
          (aot-info (string-append "hash " name))
          (let* ((bv (ldr-read-source-bytes file))
                 (lh (cons (bytevector-length bv) (aot-bytes-hash bv))))
            (aot-release-entry-record! file stamp lh)
            (values (at (car lh) (cdr lh)) bv stamp))))))
;; Record NAME's key. A key that MOVED within this process (the source was edited
;; and reloaded) leaves every digest folded from the old one stale, so those memos
;; go with it and the next consult recomputes them.
(define (aot-remember-own-key! name key file stamp)
  (let ((ctx (aot-res-context file)))
    (jolt-with-mutex ldr-tbl-mu
      (let ((prev (hashtable-ref aot-own-key-memo name #f)))
        (hashtable-set! aot-own-key-memo name (vector key file stamp ctx))
        ;; a new read context names another .res list, so it moves digests too
        (when (and prev (or (not (string=? (vector-ref prev 0) key))
                            (not (eqv? (vector-ref prev 3) ctx))))
          (aot-drop-derived-memos!))))))
;; The read context NAME's own key was remembered under (aot-res-context of the
;; file it was read from, and the roots then), which names its .res list.
(define (aot-res-ctx name)
  (let ((m (hashtable-ref aot-own-key-memo name #f)))
    (if m (vector-ref m 3) (aot-res-context (find-ns-file name)))))
(define (aot-forget-own-key! name)
  (when (hashtable-ref aot-own-key-memo name #f)
    (jolt-with-mutex ldr-tbl-mu
      (hashtable-delete! aot-own-key-memo name)
      (aot-drop-derived-memos!))))
;; caller holds ldr-tbl-mu
(define (aot-drop-derived-memos!)
  (hashtable-clear! aot-dep-digest-memo)
  (hashtable-clear! aot-dep-list-memo)
  (hashtable-clear! aot-res-digest-memo)
  (hashtable-clear! aot-ct-state-memo)
  (hashtable-clear! aot-ct-lazy-memo)
  (hashtable-clear! aot-assumed-memo)
  (unless (eq? aot-readers-digest-memo 'computing)
    (set! aot-readers-digest-memo 'unset)))
(define (aot-own-key name)
  (let ((m (hashtable-ref aot-own-key-memo name #f)))
    (if m
        (vector-ref m 0)
        (let ((f (aot-cacheable-file name)))
          (and f
               ;; NAME can be a cached .deps entry, and a damaged one may name a
               ;; path that cannot be read: no key, so the consumer recompiles
               (let ((r (guard (e (else #f))
                          (call-with-values (lambda () (aot-read-own-key name f)) list))))
                 (and r
                      (begin (aot-remember-own-key! name (car r) f (caddr r))
                             (car r)))))))))
;; Namespaces whose first load has taken its key from the memo. Only a first load
;; may: the walk read the source moments earlier, in the same require. A later
;; load of the same namespace is a reload — its source may have been edited since
;; within the stamp's resolution — so it reads again.
;; Keep the actual options too: a dependency may have been initialized
;; under different bindings before the current require. A mixed graph
;; cannot be keyed by walking the caller's sidecars. Propagate that fact
;; to its consumers instead of publishing a stale macro expansion.
(define aot-own-loaded (make-hashtable string-hash string=?))
(define (aot-compatible-deps? deps)
  (let ((tag (aot-linkage-tag)))
    (for-all (lambda (d) (equal? tag (hashtable-ref aot-own-loaded d tag))) deps)))
;; The key NAME loads under, and a promise of (key . text) from one read of FILE
;; for when the source has to compile. A first load whose memo was read from this
;; same, unchanged file reuses that key and reads nothing unless it misses; the
;; promise then reads afresh, so a miss is always keyed on the bytes it compiles.
(define (aot-load-key name file)
  (let ((m (hashtable-ref aot-own-key-memo name #f))
        (first? (not (hashtable-ref aot-own-loaded name #f))))
    (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-own-loaded name (aot-linkage-tag)))
    (if (and m first?
             (equal? (vector-ref m 1) file)
             (vector-ref m 2)
             (equal? (vector-ref m 2) (aot-source-stamp file)))
        (values (vector-ref m 0)
                (delay (let-values (((k bv stamp) (aot-read-own-key name file)))
                         (aot-remember-own-key! name k file stamp)
                         (cons k (ldr-source-bytes->string file (or bv (ldr-read-source-bytes file)))))))
        (let-values (((k bv stamp) (aot-read-own-key name file)))
          (aot-remember-own-key! name k file stamp)
          (values k (delay (cons k (ldr-source-bytes->string file (or bv (ldr-read-source-bytes file))))))))))
;; A namespace loaded under *compiler-options* {:direct-linking true} compiles to
;; different code (spliced bodies, direct jv$ calls) than the same source loaded
;; open-world, so the two are different artifacts: replaying the linked one in an
;; open-world load would freeze bodies nobody asked to freeze, and the reverse
;; would silently drop the optimization.
;; The loader also inherits *assert* and *unchecked-math*. They change
;; macro expansion and numeric lowering even when the source is identical.
(define (aot-linkage-tag)
  (string-append
    (if (hc-compiler-direct-linking?) "-dl" "")
    (if (and (ldr-file-cells-ready?) (not (jolt-truthy? (var-cell-deref ldr-assert-cell))))
        "-noassert" "")
    (if (hc-unchecked-math?) "-unchecked" "")))
;; Memoize the same variants we distinguish on disk. Otherwise a walk
;; under different bindings could reuse the first walk's dependency list.
(define (aot-memo-key name)
  (string-append name "\x0;" (aot-linkage-tag)))
(define (aot-base-for-own name own) (string-append (aot-cache-subdir) "/"
                                                   (aot-cache-sanitize name)
                                                   (aot-linkage-tag)
                                                   "-" own))
;; NAME's recorded deps, read once per own key.
(define aot-dep-list-memo (make-hashtable string-hash string=?))
(define (aot-dep-list name own)
  (or (hashtable-ref aot-dep-list-memo (aot-memo-key name) #f)
      (let ((v (sort string<? (aot-read-dep-list (aot-dep-sidecar (aot-base-for-own name own))))))
        (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-dep-list-memo (aot-memo-key name) v))
        v)))
;; Fold the dep keys into one integer. Sorted, so the digest doesn't depend on the
;; order requires happened to be recorded in. FULL? folds the whole closure,
;; whatever each namespace's own key narrowed to.
(define aot-dep-digest-memo (make-hashtable string-hash string=?))
;; The in-flight set is one walk's recursion stack — it exists only to stop
;; aot-dep-digest recursing forever on a require cycle — so it is keyed by THREAD
;; as well as namespace. Shared across threads it got the question wrong in both
;; directions once unrelated namespaces could load in parallel: another thread's
;; mark read here as a cycle and truncated this namespace's digest to its own
;; hash, which is a different and wrong cache key (an edit two deps down no longer
;; moves it, so a stale .so hits), and another thread's delete cleared the guard
;; out from under a walk that really was cyclic, which then recursed until the
;; stack gave out. Nothing is shared between the walks, so there is nothing here
;; two threads need to agree on.
(define aot-dep-inflight (make-hashtable string-hash string=?))
(define (aot-digest-memo-key name full?)
  (if full? (string-append (aot-memo-key name) "\x0;full") (aot-memo-key name)))
(define (aot-inflight-key name)
  (string-append (number->string (get-thread-id)) "\x0;" name))
;; The digest of the registered data readers, folded into every key: which var reads
;; each tag, and every namespace those vars live in, since a reader runs while READING a
;; source, so its code, and whatever it calls, is baked into the forms the read
;; produced. The registry is small and changes rarely, so noticing WHICH tags a source
;; used is not worth a read-time hook; folding all of them over-invalidates on a reader
;; edit, never under-invalidates. Memoized per process (a scan resets it), with
;; 'computing cutting a recursive walk — a reader namespace that requires the namespace
;; being keyed — at the same constant an empty registry folds to.
(define (aot-readers-digest)
  (cond
    ((eq? aot-readers-digest-memo 'unset)
     (set! aot-readers-digest-memo 'computing)
     (let ((d (fold-left (lambda (h ns) (aot-hash-mix h (aot-ns-digest ns #t)))
                         (fold-left (lambda (h entry) (aot-hash-mix h (aot-content-hash entry)))
                                    17 (sort string<? (aot-reader-entries)))
                         (sort string<? (aot-reader-namespaces)))))
       (set! aot-readers-digest-memo d)
       d))
    ((eq? aot-readers-digest-memo 'computing) 17)
    (else aot-readers-digest-memo)))
;; "tag ns/name" for each reader the table has a var for
(define (aot-reader-entries)
  (let ((t (data-readers-table)))
    (if (pmap? t)
        (pmap-fold t
          (lambda (tag reader acc)
            (if (var-cell? reader)
                (cons (string-append (jolt-pr-str tag) " " (var-cell-ns reader) "/" (var-cell-name reader)) acc)
                acc))
          '())
        '())))
(define (aot-ns-digest name full?)
  ;; a namespace's whole contribution: its own hash, the files its compile read,
  ;; its deps', and the project's data readers. All four so a change anywhere
  ;; below reaches every consumer.
  (let ((own (aot-own-key name)))
    (if (not own)
        0
        (aot-hash-mix (aot-hash-mix (aot-hash-mix (equal-hash own) (aot-res-digest name own))
                                    (aot-dep-digest name own full?))
                      (aot-readers-digest)))))
(define (aot-dep-digest name own full?)
  (or (hashtable-ref aot-dep-digest-memo (aot-digest-memo-key name full?) #f)
      (let ((ik (aot-inflight-key name)))
        (if (hashtable-ref aot-dep-inflight ik #f)
            ;; a require cycle: stop at the namespace's own hash. Every namespace on
            ;; the cycle still contributes it, so an edit anywhere still moves the key.
            (equal-hash own)
            (begin
              (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-dep-inflight ik #t))
              (let* ((assumed (if full? 'full (aot-assumed-inert name own)))
                     (d (fold-left (lambda (h dep) (aot-hash-mix h (aot-dep-contribution dep assumed)))
                                   17 (aot-dep-list name own))))
                (jolt-with-mutex ldr-tbl-mu
                  (hashtable-delete! aot-dep-inflight ik)
                  (hashtable-set! aot-dep-digest-memo (aot-digest-memo-key name full?) d))
                d))))))
;; The full cache base: own hash, then the dep digest folded with the digest of
;; the files this compile read, then the data readers. A namespace with no
;; recorded deps or reads (or none cacheable) folds to the digest of the empty
;; list, so the suffix is constant for the whole leaf case rather than absent.
;; When DEPS is the namespace's own memoized dep list (the hit path), reuse
;; aot-dep-digest (memoized per process) instead of re-sorting and re-walking.
(define (aot-base-full name own deps res)
  (let* ((dep-hash
           (if (eq? deps (hashtable-ref aot-dep-list-memo (aot-memo-key name) #f))
               (aot-dep-digest name own #f)
               (let ((assumed (aot-assumed-inert name own)))
                 (fold-left (lambda (h dep) (aot-hash-mix h (aot-dep-contribution dep assumed))) 17
                            (sort string<? deps)))))
         (res-hash (if (null? res) 17 (aot-res-fold res))))
    (string-append (aot-base-for-own name own) "-"
                   (number->string
                     (aot-hash-mix
                       (aot-hash-mix dep-hash res-hash)
                       (aot-readers-digest))
                     16))))
;; Tee the per-form emitted Scheme (compile-eval.ss jolt-aot-capture) while running
;; the normal load loop, so a cache miss reproduces the EXACT interleaved analyze
;; →eval semantics (forward macro refs and same-file requires expand correctly).
;; The captured Scheme, loaded in order, reproduces every top-level effect — the
;; same property `jolt build` / the seed mint rely on.
;; parameterize (not a bare set!) so a require fired by this ns's forms — which
;; itself triggers a nested aot-capture-load — restores OUR capture port on
;; return. A bare thread-parameter set would be clobbered by the nested capture
;; and reset to #f, dropping this ns's forms AFTER the require (the require's
;; target would cache, but the requiring ns's own defs would vanish from its .so).
(define (aot-capture-load file src)
  (ldr-need-compiler! file)
  (let ((cap (open-output-string)))
    (parameterize ((jolt-aot-capture cap)
                   (jolt-aot-capture-file file))
      (load-jolt-file* file src)
      (get-output-string cap))))

;; A miss compiles each form once. Append the bytes to the pending namespace
;; and run those very bytes before analyzing the next form, so that macros,
;; bindings and effects are visible in source order. The one-argument call
;; records a warning already printed by the analyzer for replay on hits.
;; Cached .so chunks drop procedure-source-information (bulky Scheme sexprs;
;; patch 0015 keeps line-offset inspector info for stack traces) and enable
;; fasl compression, cutting cache footprint and fasl load allocation.
(define aot-compile-settings
  '((source-info . #f) (compressed . #t) (inline-passes . 1)))
(define (aot-compile-namespace file src)
  (ldr-need-compiler! file)
  (let-values (((out bytes) (open-bytevector-output-port)))
    ;; On replay, clear the active site before reading the next chunk. Keep
    ;; this outside the chunk executed on the miss: an eval during expansion
    ;; needs the form's own value, and a linked definition must stay top level.
    (define leave
      (let-values (((p get) (open-bytevector-output-port)))
        (sa-call-with-compile-settings aot-compile-settings
          (lambda () (compile-to-port '((jolt-current-source #f)) p)))
        (get)))
    (define capture
      (case-lambda
        ((msg) (sa-call-with-compile-settings aot-compile-settings
                 (lambda () (compile-to-port (list (list 'ns-err-println msg)) out))))
        ((scm base site)
         (let* ((trace? (jolt-ce-trace-frames?))
                (name (and trace? (jolt-eval-content-name scm)))
                (form (jolt-ce-scm-datum scm trace? name))
                (pos (jolt-current-source))
                (col (cond ((pmap? pos) (jolt-get pos hc-kw-column #f))
                           ((and (vector? pos) (fx=? (vector-length pos) 3)) (vector-ref pos 2))
                           (else #f)))
                (forms (list (list 'aot-enter-unit! base (or col 1) site) form)))
           (let-values (((p get) (open-bytevector-output-port)))
             (sa-call-with-compile-settings aot-compile-settings
               (lambda ()
                 (compile-to-port
                   (if name
                       (cons (list 'jolt-restore-eval-markers! name base
                                   (list 'quote (jolt-marker-table scm base))) forms)
                       forms)
                   p)))
             (let ((chunk (get)))
               (put-bytevector out chunk)
               (put-bytevector out leave)
               (lambda ()
                 (parameterize ((aot-loading-file #f) (fn-forms-transient? #f))
                   (with-unit-line-base-frame
                     (load-compiled-from-port (open-bytevector-input-port chunk)))))))))))
    (parameterize ((jolt-aot-capture capture) (jolt-aot-capture-file file))
      (load-jolt-file* file src))
    (bytes)))

;; mkdir -p without a subprocess. The built Windows jolt runs jolt-sh via
;; cmd.exe, where `mkdir -p <forward/slash/path>` is invalid syntax, so the
;; cache dir was never created and open-output-file failed. Native mkdir +
;; path-parent recursion is portable (mirrors build.ss bld-mkdir-p).
(define (aot-mkdir-p dir)
  (unless (or (not dir) (string=? dir "") (string=? dir "/") (string=? dir ".") (file-exists? dir))
    (aot-mkdir-p (path-parent dir))
    ;; tolerate the benign race (created concurrently); re-raise a real failure.
    (guard (e (#t (unless (file-exists? dir) (raise e))))
      (mkdir dir))))
;; Require the final marker for this namespace, even when a nested require
;; set its own. The private loader also uses this check for plain fasls.
(define aot-complete-tbl (make-hashtable string-hash string=?))
(define (aot-mark-complete! name)
  (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-complete-tbl name #t)))
(define (aot-complete-reset! name)
  (jolt-with-mutex ldr-tbl-mu (hashtable-delete! aot-complete-tbl name)))
(define (aot-complete? name)
  (jolt-with-mutex ldr-tbl-mu (hashtable-ref aot-complete-tbl name #f)))

;; --- what makes a namespace compile-time relevant -----------------------------
;; All questions are asked AFTER the capture load (the namespace's top levels
;; have run), so the registries and var cells already carry what it defined.

;; Any macro var the namespace owns — defmacro/definline flag it directly, and so
;; does a re-export that copies a macro's meta onto a fresh var (ns.ss
;; var-meta-sync-macro!), which no emitted-text scan would catch. ns-cells-list is
;; the namespace's own bucket in rt.ss's ns-cells-index: O(vars in ns), where the
;; var-table prefix scan this replaced was O(every var in the image) per compile.
;; A ^:const var the analyzer writes in at each reference (host-contract.ss
;; hc-cell-inline-const?) is baked into its consumers the same way, and so is what
;; a var's :inline fn returns. A private var counts for none of these: the
;; analyzer refuses another namespace's reference to one.
(define (aot-ns-has-macro-var? ns)
  (let loop ((cs (ns-cells-list ns)))
    (cond ((null? cs) #f)
          ((var-private? (car cs)) (loop (cdr cs)))
          ((macro-var? (car cs)) #t)
          ((hc-cell-inline-const? (car cs)) #t)
          ((let ((m (var-cell-meta (car cs))))
             (and (pmap? m) (var-cell-defined? (car cs))
                  (not (jolt-nil? (jolt-get m hc-kw-inline jolt-nil))))) #t)
          (else (loop (cdr cs))))))

;; The namespace part of a "<ns>/<name>" table key: ns names hold no '/', so the
;; FIRST slash separates.
(define (aot-key-ns k)
  (let loop ((i 0))
    (cond ((fx>=? i (string-length k)) #f)
          ((char=? (string-ref k i) #\/) (substring k 0 i))
          (else (loop (fx+ i 1))))))
(define (aot-tbl-has-ns? tbl name)
  (let ((ks (jolt-with-mutex rec-tbl-mu (hashtable-keys tbl))))
    (let loop ((i 0))
      (cond ((fx>=? i (vector-length ks)) #f)
            ((string=? name (aot-key-ns (vector-ref ks i))) #t)
            (else (loop (fx+ i 1)))))))

;; A `:refer`/:refer :all of a project/library var makes this namespace forward
;; the var's home: a consumer can call `N/x` (qualified lookup goes through N's
;; ns map) and reach a macro/record that N's own source never defines. clojure.core
;; and the install roots are skipped — they are part of the runtime fingerprint.
(define (aot-ns-forwards-ref? ns)
  (or (let ((es (ns-sub-entries ns-refer-table ns)))
        (and es
             (let ((refs (cdr es)))
               (let loop ((i 0))
                 (cond ((fx>=? i (vector-length refs)) #f)
                       ((let ((ref (vector-ref refs i)))
                          (and (pair? ref) (aot-cacheable-file (car ref)))) #t)
                       (else (loop (fx+ i 1))))))))
      (let ((alls (jolt-with-mutex ns-map-mu (hashtable-ref ns-refer-all-table ns #f))))
        (and (pair? alls)
             (let loop ((xs alls))
               (cond ((null? xs) #f)
                     ((aot-cacheable-file (car xs)) #t)
                     (else (loop (cdr xs)))))))))

(define (aot-ct-relevant? name)
  (or (aot-ns-has-macro-var? name)
      (aot-tbl-has-ns? chez-record-shapes-tbl name)
      (aot-tbl-has-ns? chez-protocol-methods-tbl name)
      (aot-ns-forwards-ref? name)))

;; Compiles whose sidecars are not written yet: name -> the publishes waiting on
;; it (below), each (name . publish!). A data reader's namespace in here makes
;; the readers digest — which every key folds — provisional, since that
;; namespace's digest reads sidecars it has yet to write.
(define aot-open-compiles (make-hashtable string-hash string=?))
;; ...and the eager load of the data_readers namespaces (load-data-readers!), under
;; a key no namespace can have. Until the batch is done, a reader namespace it has
;; yet to reach has no sidecars, so a key folded then is provisional too: with two
;; reader namespaces where one requires the other, the one loaded first and its
;; requires were keyed before the second had compiled, and missed on the next run.
(define aot-readers-batch-key "#data_readers")
(define (aot-call-with-readers-batch thunk)
  (if (jolt-with-mutex ldr-tbl-mu (hashtable-contains? aot-open-compiles aot-readers-batch-key))
      (thunk)
      (jolt-wind*
        (lambda () (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-open-compiles aot-readers-batch-key '())))
        #f
        (lambda () (thunk) (aot-settle! aot-readers-batch-key))
        (jolt-with-mutex ldr-tbl-mu (hashtable-delete! aot-open-compiles aot-readers-batch-key)))))
;; KEY's compile (or the batch) has settled: close it and publish what waited on
;; it. Each goes back through aot-publish-when-readers-settle!, since another
;; settle point may still be open above this one.
(define (aot-settle! key)
  (let ((waiting (jolt-with-mutex ldr-tbl-mu
                   (let ((q (hashtable-ref aot-open-compiles key '())))
                     (hashtable-delete! aot-open-compiles key)
                     q))))
    (for-each (lambda (w) (aot-publish-when-readers-settle! (car w) (cdr w)))
              (reverse waiting))))
;; The namespaces the registered data readers live in.
(define (aot-reader-namespaces) (ldr-reader-namespaces (data-readers-table)))
;; Publish now, or queue it on the reader batch or the open compile of a reader
;; namespace other than NAME. A namespace a data reader's namespace requires
;; compiles inside that namespace's compile, so a base computed then folds a
;; readers digest the next run can't reproduce, and the artifact would miss once
;; more for nothing.
(define (aot-publish-when-readers-settle! name publish!)
  (let ((open (jolt-with-mutex ldr-tbl-mu
                (let loop ((rs (cons aot-readers-batch-key (aot-reader-namespaces))))
                  (cond ((null? rs) #f)
                        ((and (not (string=? (car rs) name))
                              (hashtable-contains? aot-open-compiles (car rs)))
                         (hashtable-set! aot-open-compiles (car rs)
                                         (cons (cons name publish!)
                                               (hashtable-ref aot-open-compiles (car rs) '())))
                         (car rs))
                        (else (loop (cdr rs))))))))
    (if open
        (aot-info (string-append "deferred " name " until " open " settles"))
        (publish!))))
;; Sound purity classifier shared by lazy AOT replay (loader.ss) and lazy build
;; units (build.ss). Accepts only pure top-level definition forms whose load-time
;; initializers and metadata expressions are strictly built from allowlisted pure
;; forms/core value operations. Any side-effecting form (defmethod, extend-*,
;; definterface, top-level calls, IIFEs, reader conditionals, Java interop,
;; unknown functions/macros) returns #f so the namespace stays eager.
(define jolt-lazy-pure-def-heads
  '("defn" "defn-" "defmacro" "definline" "defstruct"))
(define jolt-lazy-pure-ns-heads
  '("ns" "declare" "comment"))
(define jolt-lazy-pure-deferred-heads
  '("fn" "fn*" "quote" "delay" "comment" "var"))
(define jolt-lazy-pure-init-ops
  '(;; pure control flow (let/let*/when-let/if-let/when-some/if-some handled specially
    ;; so locally bound names shadow core ops)
    "if" "if-not" "when" "when-not" "cond" "case" "and" "or" "do" "not"
    ;; pure higher-order combinators (construct closures without invoking args)
    "comp" "partial" "juxt" "fnil" "complement" "constantly" "memoize"
    "every-pred" "some-fn"
    ;; pure arithmetic & numeric coercion
    "+" "-" "*" "/" "+'" "-'" "*'" "quot" "rem" "mod" "inc" "dec" "inc'" "dec'"
    "max" "min" "abs" "bit-and" "bit-or" "bit-xor" "bit-not"
    "bit-shift-left" "bit-shift-right" "unsigned-bit-shift-right"
    "int" "long" "double" "float" "short" "byte" "char" "boolean" "num"
    "bigint" "bigdec" "rationalize" "numerator" "denominator"
    ;; pure predicates & comparisons
    "=" "not=" "==" "<" "<=" ">" ">=" "nil?" "some?" "true?" "false?"
    "zero?" "pos?" "neg?" "even?" "odd?" "number?" "integer?" "string?"
    "keyword?" "symbol?" "vector?" "map?" "set?" "seq?" "coll?" "fn?" "ifn?"
    "identical?" "compare"
    ;; pure strings, symbols, keywords, regexes
    "str" "name" "namespace" "keyword" "symbol" "subs" "re-pattern"
    "format" "pr-str" "print-str"
    ;; pure collections & non-HOF sequence constructors
    ;; (atom/volatile!/ref/sort/into handled specially for arity safety)
    "list" "list*" "vector" "vec" "hash-map" "array-map" "sorted-map"
    "hash-set" "sorted-set" "set" "cons" "conj" "assoc" "assoc-in" "dissoc"
    "select-keys" "merge" "keys" "vals" "key" "val"
    "first" "second" "next" "rest" "last" "butlast"
    "ffirst" "nfirst" "fnext" "nnext" "nth" "get" "get-in" "contains?" "find"
    "count" "empty" "empty?" "not-empty" "reverse" "range" "repeat"
    "take" "drop" "concat" "seq" "zipmap" "interleave" "interpose"
    "partition" "partition-all" "flatten" "distinct" "dedupe"
    "subvec" "rseq" "peek" "pop" "frequencies" "make-hierarchy"))

(define (jolt-lazy-core-head-name sym excluded only-set shadowed)
  (and (symbol-t? sym)
       (let ((ns (symbol-t-ns sym))
             (nm (symbol-t-name sym)))
         (cond
           ((and (string? ns) (string=? ns "clojure.core")) nm)
           ((and (or (not ns) (jolt-nil? ns))
                 (not (member nm shadowed))
                 (not (member nm excluded))
                 (or (not only-set) (member nm only-set)))
            nm)
           (else #f)))))

;; Scan top-level forms for namespace directives (:refer-clojure, :require,
;; :import) and same-file definitions so shadowed or unreferred core names are
;; never treated as clojure.core operations. Returns (values ok? excluded only-set local-protos).
(define (jolt-lazy-analyze-forms forms)
  (let ((ok? #t)
        (ns-count 0)
        (excl '())
        (only-set #f)
        (local-protos '()))
    (define (excl-add! nm)
      (when (and (string? nm) (not (member nm excl)))
        (set! excl (cons nm excl))))
    (define (add-sym-coll! v)
      (if (or (pvec? v) (cseq? v) (pset? v))
          (for-each (lambda (s)
                      (if (symbol-t? s)
                          (excl-add! (symbol-t-name s))
                          (set! ok? #f)))
                    (seq->list v))
          (set! ok? #f)))
    (define (scan-require-spec! spec)
      (cond
        ((symbol-t? spec) (void))
        ((or (pvec? spec) (cseq? spec))
         (let ((items (seq->list spec)))
           (if (or (null? items) (not (symbol-t? (car items))))
               (set! ok? #f)
               (let loop ((xs (cdr items)))
                 (when (and ok? (pair? xs))
                   (let ((x (car xs)))
                     (cond
                       ((keyword-t? x)
                        (let ((kn (keyword-t-name x)))
                          (cond
                            ((or (string=? kn "reload") (string=? kn "reload-all")
                                 (string=? kn "verbose"))
                             (loop (cdr xs)))
                            ((or (string=? kn "as") (string=? kn "as-alias")
                                 (string=? kn "exclude") (string=? kn "include-macros")
                                 (string=? kn "default"))
                             (if (pair? (cdr xs)) (loop (cddr xs)) (set! ok? #f)))
                            ((or (string=? kn "refer") (string=? kn "refer-macros"))
                             (if (not (pair? (cdr xs)))
                                 (set! ok? #f)
                                 (let ((v (cadr xs)))
                                   (cond
                                     ((or (and (keyword-t? v) (string=? (keyword-t-name v) "all"))
                                          (and (symbol-t? v) (string=? (symbol-t-name v) "all")))
                                      (set! ok? #f))
                                     (else
                                      (add-sym-coll! v)
                                      (loop (cddr xs)))))))
                            ((string=? kn "rename")
                             (if (and (pair? (cdr xs)) (pmap? (cadr xs)))
                                 (begin
                                   (pmap-fold (cadr xs)
                                     (lambda (_kk vv acc)
                                       (if (symbol-t? vv)
                                           (excl-add! (symbol-t-name vv))
                                           (set! ok? #f))
                                       acc)
                                     #f)
                                   (loop (cddr xs)))
                                 (set! ok? #f)))
                            (else (set! ok? #f)))))
                       ((or (pvec? x) (cseq? x) (symbol-t? x))
                        (scan-require-spec! x)
                        (loop (cdr xs)))
                       (else (set! ok? #f)))))))))
        (else (set! ok? #f))))
    (define (scan-import-spec! spec)
      (cond
        ((symbol-t? spec)
         (let* ((nm (symbol-t-name spec))
                (dot (let loop ((i (fx- (string-length nm) 1)))
                       (cond ((fx<? i 0) #f)
                             ((char=? (string-ref nm i) #\.) i)
                             (else (loop (fx- i 1)))))))
           (excl-add! (if dot (substring nm (fx+ dot 1) (string-length nm)) nm))))
        ((or (pvec? spec) (cseq? spec))
         (let ((items (seq->list spec)))
           (if (or (null? items) (not (symbol-t? (car items))))
               (set! ok? #f)
               (for-each (lambda (c)
                           (if (symbol-t? c)
                               (excl-add! (symbol-t-name c))
                               (set! ok? #f)))
                         (cdr items)))))
        (else (set! ok? #f))))
    (define (scan-ns-form! rest)
      (set! ns-count (fx+ ns-count 1))
      (when (fx>? ns-count 1) (set! ok? #f))
      (when (and ok? (pair? rest) (symbol-t? (car rest)))
        (let* ((xs (cdr rest))
               (xs (if (and (pair? xs) (string? (car xs))) (cdr xs) xs))
               (xs (if (and (pair? xs) (pmap? (car xs))
                            (not (rdr-tagged-form? (car xs)))
                            (not (rdr-set-form? (car xs))))
                       (cdr xs) xs)))
          (for-each
            (lambda (cl)
              (when ok?
                (if (not (cseq? cl))
                    (set! ok? #f)
                    (let ((ci (seq->list cl)))
                      (if (or (null? ci) (not (keyword-t? (car ci))))
                          (set! ok? #f)
                          (let ((kn (keyword-t-name (car ci))))
                            (cond
                              ((string=? kn "refer-clojure")
                               (let loop ((ys (cdr ci)))
                                 (when (and ok? (pair? ys))
                                   (if (not (and (pair? (cdr ys)) (keyword-t? (car ys))))
                                       (set! ok? #f)
                                       (let ((k (keyword-t-name (car ys))) (v (cadr ys)))
                                         (cond
                                           ((string=? k "exclude")
                                            (add-sym-coll! v)
                                            (loop (cddr ys)))
                                           ((string=? k "only")
                                            (if (or only-set (not (or (pvec? v) (cseq? v) (pset? v))))
                                                (set! ok? #f)
                                                (let ((os '()))
                                                  (for-each
                                                    (lambda (s)
                                                      (if (symbol-t? s)
                                                          (set! os (cons (symbol-t-name s) os))
                                                          (set! ok? #f)))
                                                    (seq->list v))
                                                  (set! only-set os)
                                                  (loop (cddr ys)))))
                                           ((string=? k "rename")
                                            (if (pmap? v)
                                                (begin
                                                  (pmap-fold v
                                                    (lambda (kk vv acc)
                                                      (if (and (symbol-t? kk) (symbol-t? vv))
                                                          (begin
                                                            (excl-add! (symbol-t-name kk))
                                                            (excl-add! (symbol-t-name vv)))
                                                          (set! ok? #f))
                                                      acc)
                                                    #f)
                                                  (loop (cddr ys)))
                                                (set! ok? #f)))
                                           (else (set! ok? #f))))))))
                              ((string=? kn "require")
                               (for-each scan-require-spec! (cdr ci)))
                              ((string=? kn "import")
                               (for-each scan-import-spec! (cdr ci)))
                              ;; :use, :gen-class, :load, or unknown clauses stay eager
                              (else (set! ok? #f)))))))))
            xs))))
    (define (scan-top! f)
      (when (and ok? (cseq? f))
        (let ((items (seq->list f)))
          (when (and (pair? items) (symbol-t? (car items)))
            (let ((ns (symbol-t-ns (car items)))
                  (nm (symbol-t-name (car items)))
                  (rest (cdr items)))
              (when (or (not ns) (jolt-nil? ns) (string=? ns "clojure.core"))
                (cond
                  ((string=? nm "do") (for-each scan-top! rest))
                  ((string=? nm "ns") (scan-ns-form! rest))
                  ((member nm '("def" "defonce" "defn" "defn-" "defmacro"
                                "definline" "defmulti" "defstruct"))
                   (when (and (pair? rest) (symbol-t? (car rest)))
                     (excl-add! (symbol-t-name (car rest)))))
                  ((or (string=? nm "defrecord") (string=? nm "deftype"))
                   (when (and (pair? rest) (symbol-t? (car rest)))
                     (let ((tn (symbol-t-name (car rest))))
                       (excl-add! tn)
                       (excl-add! (string-append "->" tn))
                       (when (string=? nm "defrecord")
                         (excl-add! (string-append "map->" tn))))))
                  ((string=? nm "defprotocol")
                   (when (and (pair? rest) (symbol-t? (car rest)))
                     (let ((pn (symbol-t-name (car rest))))
                       (excl-add! pn)
                       (unless (member pn local-protos)
                         (set! local-protos (cons pn local-protos))))
                     (for-each (lambda (spec)
                                 (when (cseq? spec)
                                   (let ((si (seq->list spec)))
                                     (when (and (pair? si) (symbol-t? (car si)))
                                       (excl-add! (symbol-t-name (car si)))))))
                               (cdr rest))))
                  ((string=? nm "declare")
                   (for-each (lambda (s)
                               (when (symbol-t? s) (excl-add! (symbol-t-name s))))
                             rest)))))))))
    (for-each scan-top! forms)
    (values ok? excl only-set local-protos)))

(define jolt-lazy-pure-built-in-tags
  (list rdr-kw-bigdec rdr-kw-regex rdr-kw-inst rdr-kw-uuid))

(define (jolt-lazy-pure-forms? forms allow-types?)
  (guard (e (#t #f))
    (let-values (((ns-ok? excluded only-set local-protos) (jolt-lazy-analyze-forms forms)))
      (and ns-ok?
           (let ()
             ;; Walk a deferred body (fn/defn/delay/future/record method) for forms
             ;; whose compilation or loading triggers side effects at load time
             ;; (jolt.host/load-time-value, jolt.native/native, etc.). Skips quote.
             (define (body-has-load-time-effect? x)
               (cond
                 ((jolt-reader-conditional-record? x)
                  (let ((fl (jolt-get x (keyword #f "form"))))
                    (and (cseq? fl) (exists body-has-load-time-effect? (seq->list fl)))))
                 ((rdr-tagged-form? x)
                  (body-has-load-time-effect? (jolt-get x rdr-kw-form)))
                 ((rdr-set-form? x)
                  (body-has-load-time-effect? (jolt-get x rdr-kw-value)))
                 ((cseq? x)
                  (let ((items (seq->list x)))
                    (and (pair? items)
                         (let ((hd (car items)))
                           (cond
                             ((and (symbol-t? hd)
                                   (let ((ns (symbol-t-ns hd)) (nm (symbol-t-name hd)))
                                     (and (or (not ns) (jolt-nil? ns) (string=? ns "clojure.core"))
                                          (string=? nm "quote"))))
                              #f)
                             ((and (symbol-t? hd)
                                   (let ((ns (symbol-t-ns hd)) (nm (symbol-t-name hd)))
                                     (or (and (string=? nm "load-time-value")
                                              (or (not ns) (jolt-nil? ns) (string=? ns "jolt.host")))
                                         (and (member nm '("native" "defnative" "defextern"))
                                              (or (not ns) (jolt-nil? ns) (string=? ns "jolt.native")))
                                         (and (string=? nm "defcfn")
                                              (or (not ns) (jolt-nil? ns) (string=? ns "jolt.ffi"))))))
                              #t)
                             (else (exists body-has-load-time-effect? items)))))))
                 ((or (pvec? x) (pset? x))
                  (exists body-has-load-time-effect? (seq->list x)))
                 ((pmap? x)
                  (let ((found #f))
                    (pmap-fold x
                      (lambda (k v a)
                        (when (or (body-has-load-time-effect? k)
                                  (body-has-load-time-effect? v))
                          (set! found #t))
                        a)
                      #f)
                    found))
                 (else #f)))
             (define (pure-meta? x shadowed)
               (let ((m (jolt-meta x)))
                 (or (not m) (jolt-nil? m) (pure-expr? m shadowed))))
             ;; Extract locally bound symbol names from a Clojure binding pattern
             ;; while verifying any evaluated sub-expressions (metadata, map :or
             ;; defaults, and map destructuring lookup keys) are pure under SHADOWED.
             ;; Returns updated shadowed list on success, or #f on invalid/impure pattern.
             (define (bind-pattern pat shadowed)
               (cond
                 ((jolt-reader-conditional-record? pat) #f)
                 ((symbol-t? pat)
                  (and (pure-meta? pat shadowed)
                       (let ((nm (symbol-t-name pat)))
                         (if (string=? nm "&") shadowed (cons nm shadowed)))))
                 ((pvec? pat)
                  (and (pure-meta? pat shadowed)
                       (let loop ((xs (seq->list pat)) (sh shadowed))
                         (cond
                           ((null? xs) sh)
                           ((and (keyword-t? (car xs)) (string=? (keyword-t-name (car xs)) "as"))
                            (and (pair? (cdr xs)) (symbol-t? (cadr xs))
                                 (let ((sh2 (bind-pattern (cadr xs) sh)))
                                   (and sh2 (loop (cddr xs) sh2)))))
                           (else
                            (let ((sh2 (bind-pattern (car xs) sh)))
                              (and sh2 (loop (cdr xs) sh2))))))))
                 ((and (pmap? pat) (not (rdr-tagged-form? pat)) (not (rdr-set-form? pat)))
                  (and (pure-meta? pat shadowed)
                       (let ((sh shadowed) (ok #t))
                         (pmap-fold pat
                           (lambda (k v a)
                             (when ok
                               (cond
                                 ((and (keyword-t? k)
                                       (or (not (keyword-t-ns k)) (jolt-nil? (keyword-t-ns k)))
                                       (string=? (keyword-t-name k) "as"))
                                  (if (and (symbol-t? v) (pure-meta? v shadowed))
                                      (set! sh (cons (symbol-t-name v) sh))
                                      (set! ok #f)))
                                 ((and (keyword-t? k)
                                       (or (not (keyword-t-ns k)) (jolt-nil? (keyword-t-ns k)))
                                       (string=? (keyword-t-name k) "or"))
                                  (if (and (pmap? v) (not (rdr-tagged-form? v)) (not (rdr-set-form? v)))
                                      (pmap-fold v
                                        (lambda (ok-k ok-v _a)
                                          (when (and ok (not (and (symbol-t? ok-k)
                                                                  (pure-expr? ok-v shadowed))))
                                            (set! ok #f))
                                          #f)
                                        #f)
                                      (set! ok #f)))
                                 ((and (keyword-t? k)
                                       (member (keyword-t-name k) '("keys" "strs" "syms")))
                                  (if (pvec? v)
                                      (for-each
                                        (lambda (item)
                                          (when ok
                                            (cond
                                              ((symbol-t? item)
                                               (if (pure-meta? item shadowed)
                                                   (set! sh (cons (symbol-t-name item) sh))
                                                   (set! ok #f)))
                                              ((keyword-t? item)
                                               (set! sh (cons (keyword-t-name item) sh)))
                                              (else (set! ok #f)))))
                                        (seq->list v))
                                      (set! ok #f)))
                                 (else
                                  (let ((sh2 (and (pure-expr? v shadowed) (bind-pattern k sh))))
                                    (if sh2 (set! sh sh2) (set! ok #f))))))
                             a)
                           #f)
                         (and ok sh))))
                 (else #f)))
             (define (pure-let? args shadowed)
               (and (pair? args) (pvec? (car args)) (pure-meta? (car args) shadowed)
                    (let ((bs (seq->list (car args))))
                      (and (even? (length bs))
                           (let loop ((xs bs) (sh shadowed))
                             (if (null? xs)
                                 (for-all (lambda (b) (pure-expr? b sh)) (cdr args))
                                 (let ((pat (car xs)) (init (cadr xs)))
                                   (and (pure-expr? init sh)
                                        (let ((sh2 (bind-pattern pat sh)))
                                          (and sh2 (loop (cddr xs) sh2)))))))))))
             (define (pure-cond-let? args shadowed if-form?)
               (and (pair? args) (pvec? (car args)) (pure-meta? (car args) shadowed)
                    (let ((bs (seq->list (car args)))
                          (body (cdr args)))
                      (and (fx=? (length bs) 2)
                           (pure-expr? (cadr bs) shadowed)
                           (let ((sh2 (bind-pattern (car bs) shadowed)))
                             (and sh2
                                  (if if-form?
                                      (cond
                                        ((fx=? (length body) 1) (pure-expr? (car body) sh2))
                                        ((fx=? (length body) 2)
                                         (and (pure-expr? (car body) sh2)
                                              (pure-expr? (cadr body) shadowed)))
                                        (else #f))
                                      (for-all (lambda (b) (pure-expr? b sh2)) body))))))))
             (define (pure-expr? expr shadowed)
               (cond
                 ((jolt-reader-conditional-record? expr) #f)
                 ((rdr-tagged-form? expr)
                  (let ((tm (jolt-get expr rdr-kw-tag-meta)))
                    (and (pure-meta? expr shadowed)
                         (or (not (pmap? tm))
                             (and (rdr-settled? tm) (pure-expr? tm shadowed)))
                         (memq (jolt-get expr rdr-kw-tag) jolt-lazy-pure-built-in-tags)
                         (pure-expr? (jolt-get expr rdr-kw-form) shadowed)
                         #t)))
                 ((rdr-set-form? expr)
                  (and (pure-meta? expr shadowed)
                       (pure-expr? (jolt-get expr rdr-kw-value) shadowed)))
                 ((or (number? expr) (string? expr) (boolean? expr) (char? expr)
                      (jolt-nil? expr) (keyword-t? expr) (regex-t? expr)
                      (bytevector? expr) (empty-list-t? expr))
                  #t)
                 ((symbol-t? expr) (pure-meta? expr shadowed))
                 ((or (pvec? expr) (pset? expr))
                  (and (pure-meta? expr shadowed)
                       (for-all (lambda (x) (pure-expr? x shadowed)) (seq->list expr))))
                 ((pmap? expr)
                  (and (pure-meta? expr shadowed)
                       (let ((ok #t))
                         (pmap-fold expr
                           (lambda (k v a)
                             (when (and ok (not (and (pure-expr? k shadowed)
                                                     (pure-expr? v shadowed))))
                               (set! ok #f))
                             a)
                           #f)
                         ok)))
                 ((cseq? expr)
                  (and (pure-meta? expr shadowed)
                       (let ((items (seq->list expr)))
                         (if (null? items)
                             #t
                             (let ((head (car items)) (args (cdr items)))
                               (cond
                                 ((keyword-t? head)
                                  (for-all (lambda (x) (pure-expr? x shadowed)) args))
                                 (else
                                  (let ((h (jolt-lazy-core-head-name head excluded only-set shadowed)))
                                    (cond
                                      ((not h) #f)
                                      ((member h jolt-lazy-pure-deferred-heads)
                                       (or (string=? h "quote")
                                           (not (body-has-load-time-effect? expr))))
                                      ((or (string=? h "let") (string=? h "let*"))
                                       (pure-let? args shadowed))
                                      ((or (string=? h "when-let") (string=? h "when-some"))
                                       (pure-cond-let? args shadowed #f))
                                      ((or (string=? h "if-let") (string=? h "if-some"))
                                       (pure-cond-let? args shadowed #t))
                                      ;; 1-arg only: 2-arg sort invokes a comparator; multi-arg
                                      ;; atom/ref accepts :validator/:meta callbacks.
                                      ((or (string=? h "sort") (string=? h "atom")
                                           (string=? h "ref") (string=? h "volatile!"))
                                       (and (fx=? (length args) 1)
                                            (pure-expr? (car args) shadowed)))
                                      ;; 1- or 2-arg into only; 3-arg into runs an arbitrary transducer.
                                      ((string=? h "into")
                                       (and (or (fx=? (length args) 1) (fx=? (length args) 2))
                                            (for-all (lambda (x) (pure-expr? x shadowed)) args)))
                                      ((member h jolt-lazy-pure-init-ops)
                                       (for-all (lambda (x) (pure-expr? x shadowed)) args))
                                      (else #f))))))))))
                 (else #f)))
             (define (pure-defn-attrs? rest)
               ;; Check var-name metadata, optional docstring, optional leading attr-map,
               ;; and for multi-arity defs, optional trailing attr-map.
               (and (pair? rest)
                    (symbol-t? (car rest))
                    (pure-meta? (car rest) '())
                    (let* ((xs (cdr rest))
                           (xs (if (and (pair? xs) (string? (car xs))) (cdr xs) xs)))
                      (let ((xs (if (and (pair? xs) (pmap? (car xs))
                                         (not (rdr-tagged-form? (car xs)))
                                         (not (rdr-set-form? (car xs))))
                                    (and (pure-expr? (car xs) '()) (cdr xs))
                                    xs)))
                        (and xs (pair? xs)
                             (not (exists body-has-load-time-effect? xs))
                             (cond
                               ((pvec? (car xs)) #t)
                               ((cseq? (car xs))
                                (let loop ((ys xs))
                                  (cond
                                    ((null? ys) #t)
                                    ((cseq? (car ys)) (loop (cdr ys)))
                                    ;; single trailing attr-map after multi-arity bodies
                                    ((and (null? (cdr ys)) (pmap? (car ys))
                                          (not (rdr-tagged-form? (car ys)))
                                          (not (rdr-set-form? (car ys))))
                                     (pure-expr? (car ys) '()))
                                    (else #f))))
                               (else #f)))))))
             (define (pure-ns-form? rest)
               (and (pair? rest)
                    (symbol-t? (car rest))
                    (pure-meta? (car rest) '())
                    (let* ((xs (cdr rest))
                           (xs (if (and (pair? xs) (string? (car xs))) (cdr xs) xs)))
                      (if (and (pair? xs) (pmap? (car xs))
                               (not (rdr-tagged-form? (car xs)))
                               (not (rdr-set-form? (car xs))))
                          (pure-expr? (car xs) '())
                          #t))))
             (define (pure-type-form? rest)
               (and (pair? rest) (pair? (cdr rest))
                    (symbol-t? (car rest)) (pure-meta? (car rest) '())
                    (pvec? (cadr rest)) (pure-meta? (cadr rest) '())
                    (for-all (lambda (f) (and (symbol-t? f) (pure-meta? f '())))
                             (seq->list (cadr rest)))
                    ;; Inline implementations of external protocols mutate global
                    ;; protocol registries (extenders/extends?/extend-protocol),
                    ;; so only protocols defined in this same file or Object are
                    ;; pure to defer. Also reject load-time effects in method bodies.
                    (let loop ((xs (cddr rest)))
                      (cond
                        ((null? xs) #t)
                        ((symbol-t? (car xs))
                         (let ((sn (symbol-t-ns (car xs)))
                               (nm (symbol-t-name (car xs))))
                           (and (or (not sn) (jolt-nil? sn))
                                (or (member nm local-protos)
                                    (string=? nm "Object")
                                    (string=? nm "java.lang.Object"))
                                (loop (cdr xs)))))
                        ((and (keyword-t? (car xs)) (pair? (cdr xs)))
                         (and (pure-expr? (cadr xs) '()) (loop (cddr xs))))
                        ((cseq? (car xs))
                         (and (not (body-has-load-time-effect? (car xs)))
                              (loop (cdr xs))))
                        (else #f)))))
             (define (pure-protocol-form? rest)
               (and (pair? rest) (symbol-t? (car rest)) (pure-meta? (car rest) '())
                    (let* ((xs (cdr rest))
                           (xs (if (and (pair? xs) (string? (car xs))) (cdr xs) xs)))
                      (let loop ((ys xs))
                        (cond
                          ((null? ys) #t)
                          ((and (keyword-t? (car ys)) (pair? (cdr ys)))
                           (and (pure-expr? (cadr ys) '()) (loop (cddr ys))))
                          ((cseq? (car ys))
                           (let ((si (seq->list (car ys))))
                             (and (pure-meta? (car ys) '())
                                  (pair? si) (symbol-t? (car si)) (pure-meta? (car si) '())
                                  (loop (cdr ys)))))
                          (else #f))))))
             (define (pure-form? f)
               (cond
                 ((jolt-reader-conditional-record? f) #f)
                 ((cseq? f)
                  (let ((items (seq->list f)))
                    (if (null? items)
                        #t
                        (let ((h (jolt-lazy-core-head-name (car items) excluded only-set '()))
                              (rest (cdr items)))
                          (cond
                            ((not h) #f)
                            ((string=? h "do") (for-all pure-form? rest))
                            ((string=? h "comment") #t)
                            ((string=? h "ns") (pure-ns-form? rest))
                            ((string=? h "declare")
                             (for-all (lambda (s) (and (symbol-t? s) (pure-meta? s '()))) rest))
                            ((or (string=? h "def") (string=? h "defonce"))
                             (and (pair? rest)
                                  (symbol-t? (car rest))
                                  (pure-meta? (car rest) '())
                                  (cond ((fx=? (length rest) 1) #t)
                                        ((fx=? (length rest) 2) (pure-expr? (cadr rest) '()))
                                        ((fx=? (length rest) 3)
                                         (and (string? (cadr rest)) (pure-expr? (caddr rest) '())))
                                        (else #f))))
                            ((string=? h "defmulti")
                             (and (fx>=? (length rest) 2)
                                  (symbol-t? (car rest))
                                  (pure-meta? (car rest) '())
                                  (for-all (lambda (x) (pure-expr? x '())) (cdr rest))))
                            ((string=? h "defstruct")
                             (and (pair? rest)
                                  (symbol-t? (car rest))
                                  (pure-meta? (car rest) '())
                                  (for-all (lambda (x) (pure-expr? x '())) (cdr rest))))
                            ((member h jolt-lazy-pure-def-heads)
                             (pure-defn-attrs? rest))
                            ((and allow-types?
                                  (or (string=? h "defrecord") (string=? h "deftype")))
                             (pure-type-form? rest))
                            ((and allow-types? (string=? h "defprotocol"))
                             (pure-protocol-form? rest))
                            (else #f))))))
                 (else (pure-expr? f '()))))
             (for-all pure-form? forms))))))

(define (jolt-source-lazy-pure? src allow-types?)
  (guard (e (#t #f))
    (let ((forms
           ;; Disallow #= read-eval while scanning so impure read-time forms
           ;; cannot execute during classification and always fail closed (#f).
           (parameterize ((rdr-scan-mode #t)
                          (rdr-suppress-pos #t)
                          (rdr-disallow-read-eval #t))
             (let ((end (string-length src)))
               (let loop ((i 0) (acc '()))
                 (if (fx>=? i end)
                     (reverse acc)
                     (let-values (((form j) (rdr-read-top src i end)))
                       (if (or (rdr-eof? form) (fx<=? j i))
                           (reverse acc)
                           (loop j (cons form acc))))))))))
      (jolt-lazy-pure-forms? forms allow-types?))))

(define (aot-source-lazy-safe? src) (jolt-source-lazy-pure? src #f))

;; --- lazy AOT namespace deferral (--lazy-ns / JOLT_LAZY_NS=1, #2590) ---------
;; Namespaces deferred during AOT cache replay: ns -> (file . so) while pending,
;; 'loading while a thread/fiber is actively loading it, or #f once loaded/dropped.
;; Written exclusively under ldr-load-mu (never hashtable-delete!, so unlocked
;; single-key probes in aot-lazy-ns-pending? are sound on Chez strong tables).
;; Registered into rt.ss's lazy-ns hooks and var-table-miss-hook so creating a
;; var-cache cell does not force the namespace, while any runtime deref, resolve,
;; ns-publics, explicit require, or :reload loads it transparently and blocks
;; concurrent readers until the load completes.
(define aot-lazy-ns-tbl (make-hashtable string-hash string=?))
(define aot-lazy-ns-count 0)
(define (aot-lazy-ns-pending? nm)
  (and (fx>? aot-lazy-ns-count 0)
       (hashtable-ref aot-lazy-ns-tbl nm #f)
       #t))
(define (aot-lazy-ns-drop! nm)
  (when (and (fx>? aot-lazy-ns-count 0)
             (hashtable-ref aot-lazy-ns-tbl nm #f))
    (let ((dropped?
           (jolt-with-mutex ldr-load-mu
             (let ((cur (hashtable-ref aot-lazy-ns-tbl nm #f)))
               (and (pair? cur)
                    (begin
                      (hashtable-set! aot-lazy-ns-tbl nm #f)
                      (set! aot-lazy-ns-count (fx- aot-lazy-ns-count 1))
                      #t))))))
      (when dropped? (jolt-clear-lazy-ns-cells! nm)))))
(define aot-forced-snapshot (sa-make-fresh-parameter #f))
(define (aot-lazy-ns-force! nm)
  (and (fx>? aot-lazy-ns-count 0)
       (hashtable-ref aot-lazy-ns-tbl nm #f)
       (begin
         ;; Force outside any enclosing AOT replay's aot-loading-file binding so
         ;; nested requires run cleanly and errors report against nm's own file.
         ;; ldr-begin-load! atomically claims the T0 (file . so) snapshot while
         ;; keeping aot-lazy-ns-tbl[nm] = 'loading so concurrent readers block
         ;; until the load completes.
         (parameterize ((aot-loading-file #f))
           (load-namespace* nm #f))
         #t)))
(define (aot-lazy-ns-names)
  (if (fx>? aot-lazy-ns-count 0)
      (jolt-with-mutex ldr-load-mu
        (let-values (((ks vs) (hashtable-entries aot-lazy-ns-tbl)))
          (let ((n (vector-length ks)))
            (let loop ((i 0) (acc '()))
              (if (fx=? i n)
                  acc
                  (loop (fx+ i 1)
                        (if (vector-ref vs i) (cons (vector-ref ks i) acc) acc)))))))
      '()))
(add-var-table-miss-hook! (lambda (ns k) (aot-lazy-ns-force! ns)))
(add-lazy-ns-hooks! aot-lazy-ns-pending? aot-lazy-ns-force!)
(set-ns-removed-hook! aot-lazy-ns-drop!)
(set-ns-lazy-extra-names-hook! aot-lazy-ns-names)
(define (aot-assumed-dep? name)
  (let* ((b (aot-loading-assumed))
         (p (and b (pair? (unbox b)) (assoc name (unbox b)))))
    ;; Only block deferral when this dep's compile-time surface assumption has not
    ;; already been satisfied by its current .ct sidecar on disk (e.g. edited source).
    (and p (not (aot-assumption-holds? p)))))
(define (aot-deferred-so target)
  (let* ((file (aot-cacheable-file target))
         (own (and file (aot-own-key target))))
    (and file own
         (let* ((obase (aot-base-for-own target own))
                (deps (aot-dep-list target own))
                (assumed (aot-assumed-inert target own))
                (res (aot-read-dep-list (aot-res-sidecar obase (aot-res-ctx target))))
                (so (string-append (aot-base-full target own deps res) ".so"))
                (assumed-now (fold-right
                               (lambda (d acc)
                                 (let ((sf (aot-dep-surface d assumed)))
                                   (if sf (cons (cons d sf) acc) acc)))
                               '() deps)))
           (and (aot-compatible-deps? deps)
                (file-exists? so)
                (aot-live-matches? target deps (aot-sees-all? assumed))
                (cons file (cons so assumed-now)))))))
(define (aot-can-defer-target? target)
  (and (jolt-lazy-ns-enabled?)
       (aot-loading-file)
       (aot-cache-enabled?)
       (not (ldr-source-only?))
       (not (ldr-reload-all?))
       (not (ldr-program-readers?))
       (not (sa-profile-instrumenting?))
       (not (jolt-frames-instrumenting?))
       (not (ns-dedup-loaded? target))
       (not (aot-lazy-ns-pending? target))
       (not (aot-assumed-dep? target))
       ;; Only defer cacheable project/library namespaces that already have a
       ;; lazy-safe .ct sidecar and an existing cached .so for their current
       ;; source/dep hashes, and are not already loading on this or another thread.
       (not (jolt-with-mutex ldr-load-mu (hashtable-ref ldr-loading target #f)))
       (aot-ct-lazy-safe? target)
       (aot-deferred-so target)))
(define (aot-lazy-ns-in-loaded-libs? name)
  (let* ((libs-cell (var-cell-lookup "clojure.core" "*loaded-libs*"))
         (libs-ref (and libs-cell (var-cell-root libs-cell))))
    (or (not libs-ref)
        (not (jolt-ref? libs-ref))
        (jolt-contains? (txn-read libs-ref) (jolt-symbol #f name)))))
(define (aot-defer-target! target entry)
  ;; Clear any stale loaded-ns mark before deferring (aot-can-defer-target?
  ;; already checked (not (ns-dedup-loaded? target))).
  (jolt-with-mutex ldr-tbl-mu
    (hashtable-delete! loaded-ns target))
  (let ((deferred?
         (jolt-with-mutex ldr-load-mu
           (and (not (hashtable-ref ldr-loading target #f))
                (not (ns-dedup-loaded? target))
                (not (hashtable-ref aot-lazy-ns-tbl target #f))
                (begin
                  (memory-order-release)
                  (hashtable-set! aot-lazy-ns-tbl target entry)
                  (set! aot-lazy-ns-count (fx+ aot-lazy-ns-count 1))
                  #t)))))
    (when deferred?
      ;; Mark any already-interned unbound cells for target as 'lazy so direct
      ;; deref/invoke forces target instead of observing unbound.
      (jolt-mark-lazy-ns-cells! target)
      ;; Mark in *loaded-libs* so tools like jolt.reload / tools.namespace see the
      ;; required namespace as loaded; loaded-ns stays unmarked until forced so
      ;; direct non-replay requires still load it.
      (ldr-libs-update! (lambda (s) (pset-conj s (jolt-symbol #f target))))
      (aot-info (string-append "defer-lazy " target))
      ;; Walk cached transitive dependencies so pure transitive deps also join
      ;; *loaded-libs* and lazy deferral, while any non-lazy-safe (side-effecting)
      ;; transitive dep still loads eagerly. Roll back target's deferred state if
      ;; loading an eager transitive dependency raises.
      (let ((own (aot-own-key target)))
        (when own
          (guard (e (#t
                     (aot-lazy-ns-drop! target)
                     (ldr-libs-update! (lambda (s) (pset-disj s (jolt-symbol #f target))))
                     (raise e)))
            (for-each
              (lambda (d)
                (unless (or (ns-dedup-loaded? d)
                            (aot-lazy-ns-pending? d)
                            (jolt-with-mutex ldr-load-mu (hashtable-ref ldr-loading d #f)))
                  (let ((de (aot-can-defer-target? d)))
                    (if de
                        (aot-defer-target! d de)
                        (parameterize ((aot-loading-file #f))
                          (load-namespace* d #f))))))
              (aot-dep-list target own))))))
    #t))

(define (aot-compile-and-cache name file src own)
  (let ((rec (aot-new-record))
        (stamps (vector file '())))
    ;; open until the sidecars are written; an unwind drops whatever was queued
    ;; on it, which then only misses next run
    (jolt-wind*
      (lambda () (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-open-compiles name '())))
      #f
      (lambda ()
        ;; a nested require binds a record of its own, so a dependency's reads are
        ;; recorded against the dependency
        (let* ((captured (call-with-load-record rec
                           (lambda ()
                             (parameterize ((jolt-def-ordinal-sink stamps))
                               (aot-compile-namespace file src)))))
               (all-deps (load-record-deps rec))
               (deps (filter aot-cacheable-file all-deps))
               (res (load-record-files rec))
               (user-code? (load-record-user-code? rec))
               (non-cacheable-extra?
                (exists (lambda (d)
                          (and (not (aot-cacheable-file d))
                               (not (hashtable-ref ldr-runtime-image-ns d #f))))
                        all-deps)))
          (if (and (aot-compatible-deps? deps)
                   (not (exists (lambda (d) (member d deps)) (load-record-mixed rec)))
                   (not (load-record-live-edit? rec))
                   (aot-live-matches? name deps (or user-code? (not (aot-narrow?)))))
              (begin
                (aot-write-sidecars! name own (aot-base-for-own name own) deps res user-code?
                                     (and (not non-cacheable-extra?)
                                          (aot-source-lazy-safe? src)))
                (aot-publish-when-readers-settle!
                  name (lambda ()
                         ;; A data reader can settle outside the binding.
                         (when (equal? (load-record-linkage rec) (aot-linkage-tag))
                           (aot-publish-artifact! name own deps res captured stamps)))))
              (begin
                (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-own-loaded name 'mixed))
                (aot-info (string-append "not caching " name
                                         ": mixed compiler settings or a namespace edited by hand"))))
          ;; with or without sidecars this namespace's digest is final now, so
          ;; what waited on it goes ahead either way
          (aot-settle! name)))
      (jolt-with-mutex ldr-tbl-mu (hashtable-delete! aot-open-compiles name)))))
;; Everything a later run reads back BEFORE it can compute the full key: the
;; sidecars are named by the own hash (and the .res by read context too).
(define (aot-write-sidecars! name own obase deps res ran-user-code? lazy-safe?)
  ;; the dep list this namespace assumed inert when its key was computed (or when
  ;; its previous artifact was written), which the .cti below records
  (let* ((was (aot-assumed-inert name own))
         (assumed (if (eq? was 'full) '() was)))
    ;; best effort like the writes below: a read-only generation (no v1 yet)
    ;; only means nothing is cached this run
    (guard (e (else #f)) (aot-mkdir-p (path-parent obase)))
    (aot-write-dep-list! (aot-dep-sidecar obase) deps)
    (aot-write-res-list! (aot-res-sidecar obase (aot-res-ctx name)) res)
    ;; ...and the compile-time-relevance flag that lets a later run skip an
    ;; inert dependency (aot-narrow?). Only computed/kept when narrowing is
    ;; in force; a missing sidecar reads as "unknown" and stays conservative.
    ;; The .cti records the direct deps whose key contribution was the inert
    ;; constant, so a later run whose dep flags are missing again can make the
    ;; same assumption, to be checked on a hit (aot-check-assumed!).
    (when (aot-narrow?)
      (aot-write-ct! obase (aot-ct-relevant? name) (aot-ns-surface name) lazy-safe?)
      (aot-write-cti! obase
                      (if ran-user-code?
                          'full
                          (fold-right (lambda (d acc)
                                        (let ((sf (aot-dep-surface d assumed)))
                                          (if sf (cons (cons d sf) acc) acc)))
                                      '() deps))))
    ;; this run already computed digests for `name` from the OLD sidecars; drop
    ;; them so the base, and a later require in the same process, see the new
    ;; ones. The readers digest folds namespace digests too — `name` may be a
    ;; data reader's namespace, or below one — and every key folds it. Memoized
    ;; from before these sidecars existed, it keyed every artifact this run wrote
    ;; on a value the next run can't reproduce.
    ;; A digest above `name` folded them too, and a consumer that hits doesn't
    ;; come through here to drop its own.
    (jolt-with-mutex ldr-tbl-mu
      (hashtable-clear! aot-dep-digest-memo)
      (hashtable-delete! aot-dep-list-memo (aot-memo-key name))
      (hashtable-delete! aot-res-digest-memo (aot-memo-key name))
      (hashtable-delete! aot-ct-state-memo (aot-memo-key name))
      (hashtable-delete! aot-ct-lazy-memo (aot-memo-key name))
      (hashtable-delete! aot-assumed-memo (aot-memo-key name))
      (unless (eq? aot-readers-digest-memo 'computing)
        (set! aot-readers-digest-memo 'unset)))))
;; The full key is known only after the load has discovered its inputs.
;; Publish atomically so concurrent processes never see a partial namespace.
;; The code has already run, so a failed write only costs a future miss.
(define (aot-publish-artifact! name own deps res captured stamps)
  (let* ((so (string-append (aot-base-full name own deps res) ".so"))
         (tmp (aot-temp-name so)))
    (aot-sweep-parts! (path-parent so))
    (guard (e (else
                (guard (_ (else #f)) (delete-file tmp #f))
                (aot-info (string-append "could not cache " name (ldr-condition-suffix e)))))
      (let ((out (open-file-output-port tmp (file-options no-fail)))
            (size (make-bytevector 8)))
        (guard (e (else (close-port out) (raise e)))
          ;; Backpatch the length before the rename. A truncated fasl can
          ;; still run a prefix of the file, including irreversible effects.
          (put-bytevector out #vu8(74 79 76 84)) ; JOLT
          (put-bytevector out size)
          (put-bytevector out captured)
          (compile-to-port
            (list (list 'aot-replay-def-ordinals! (list 'quote (reverse (vector-ref stamps 1))))
                  (list 'aot-mark-complete! name)) out)
          (bytevector-u64-set! size 0 (port-position out) (endianness little))
          (set-port-position! out 4)
          (put-bytevector out size))
        (close-port out))
      (rename-replace! tmp so))))
;; Evaluate a namespace's top-level forms from COMPILED code — an embedded fasl,
;; an AOT-cached .so, a classpath artifact. RT.load brackets a compiled class's
;; init with the compiler-flag vars exactly as Compiler.load brackets a source
;; load, and so does `jolt build` for the namespaces it AOTs into a binary
;; (jolt-ns-load-vars-push! is the same frame ldr-with-file-vars establishes for
;; source). The loader's own compiled paths were the ones left out.
;;
;; Without the frame, a namespace whose top level does (set! *warn-on-reflection*
;; true) — the standard idiom in ported Clojure libraries, and what both vendored
;; babashka namespaces do — writes the ROOT binding and raises. Every caller here
;; reads that raise as a broken artifact, so the failure is invisible and
;; permanent: the embedded fasl silently recompiled babashka.fs and
;; babashka.process from source on every process start, and a cached .so deleted
;; and rebuilt itself on every run without ever once being served. It only ever
;; worked when some enclosing file load happened to have the frame up already,
;; which is why loading such a namespace from a script looked fine and loading it
;; from -e, a REPL, or an nREPL eval did not.
;;
;; The frame also carries *file* and *source-path* for the namespace's source
;; (`file`, #f for an artifact with no source beside it). Without them a cached
;; namespace's top level read whatever its REQUIRER had bound — a (def here
;; *file*) named the requiring script on every warm run, and only the first,
;; cold run named the namespace's own source (#1466).
;; A compiled namespace's def values carry the push/pop of a sited load
;; (compile-eval.ss jolt-eval-site-in), and it runs with no site box: one
;; required from inside a def's value would otherwise record its calls in the
;; requiring form's box, under that form's file.
;; The cached file sets each unit's line base as it replays them (compile-eval.ss
;; ce-compile-eval-one); scoped here, so a require one of its units makes hands
;; the base back as it was.
(define (ldr-with-compiled-ns-vars file thunk)
  (parameterize ((jolt-eval-site-cell #f) (fn-forms-transient? #f))
    (with-unit-line-base-frame
      (dyn-with-frame (append (ldr-file-name-pairs file) (jolt-ns-load-var-pairs))
                      thunk))))

;; " (msg)" for a diagnostic line, or "" when the message can't be read — the
;; jolt.host seam is absent in a bootstrap image, and a diagnostic may not throw.
(define (ldr-condition-suffix e)
  (let ((m (guard (_ (#t #f))
             (let ((m ((var-deref "jolt.host" "condition-message") e)))
               (and (string? m) m)))))
    (if m (string-append " (" m ")") "")))

;; The file a cached artifact is being loaded for, while it loads.
(define aot-loading-file (sa-make-fresh-parameter #f))
;; Replay the first-def stamps a source load of the artifact's file made (rt.ss
;; var-def-ordinals): a cached load runs compiled defs outside the reader walk
;; that stamps them, and a build's pass 1 loading from the cache would otherwise
;; hand the emit walk an unstamped program — the #451 forward-reference
;; divergence. First writer wins, as for a source load.
;; Only a build's emit/wp walks ever read var-def-ordinals (host-contract.ss
;; jolt-form-ordinal), so plain `jolt run` skips replaying thousands of stamps.
(define (aot-replay-def-ordinals! stamps)
  (when (or (ldr-build-aot-cache?) (jolt-check-in-build))
    (let ((file (aot-loading-file)))
      (when file
        (let ((macros (make-hashtable equal-hash equal?)))   ; (ns . name) -> ordinals
          (for-each
            (lambda (s)
              (if (pair? (cdddr s))          ; a defmacro's (rt.ss var-macro-note!)
                  (hashtable-update! macros (cons (car s) (cadr s))
                                     (lambda (os) (cons (caddr s) os)) '())
                  (var-def-ordinal-stamp1! file (car s) (cadr s) (caddr s))))
            stamps)
          (let-values (((ks oss) (hashtable-entries macros)))
            (vector-for-each
              (lambda (k os) (var-macro-replay! file (car k) (cdr k) (reverse os)))
              ks oss)))))))

;; Take back the defs a cached load made (rt.ss jolt-def-capture): every var the
;; load defined that was not defined before it goes back to undefined, as a
;; fresh process has it — not a macro, not dynamic — so the analyzer resolves
;; past it (hc-resolve-cell skips an undefined cell) until the recompile reaches
;; its def. The cell itself stays, since nothing may be holding a different one.
;; A var defined before the load keeps its value: a fresh process has it too.
;;
;; The root is kept. What the load did besides its defs isn't taken back: a fn
;; it registered with another namespace, or with a host hook, still calls
;; through these vars, and it can run while the recompile is still above their
;; defs (a protocol check the compiler makes, a hook the namespace fires before
;; it defines anything). An unbound root there throws, and the recompile dies.
;; Nothing reads a root to resolve a name, so keeping it hides nothing from the
;; recompile, and its def replaces the root in the same cell.
(define (aot-undo-captured-defs! defs)
  (let-values (((cs was) (hashtable-entries (vector-ref defs 1))))
    (vector-for-each
      (lambda (c was-defined?)
        (unless was-defined?
          (var-cell-defined?-set! c #f)
          (var-cell-macro?-set! c #f)
          (var-cell-dynamic?-set! c #f)))
      cs was)))
;; On a hit a user exception is a failed initialization. Retrying the source
;; would repeat every earlier effect. Keep the same def sites and source
;; positions as a load from source, without wrapping fasl read failures.
;; Stores a lightweight 3-slot vector instead of a Clojure pmap per form;
;; compile-eval.ss jolt-source-position->pmap materializes the map on throw.
(define (aot-enter-unit! base col site)
  (jolt-unit-line-base-set! base)
  (let ((f (aot-loading-file)))
    (when f
      (aot-check-assumed!)
      (jolt-eval-site-in site)
      (jolt-current-source (vector f (or base 1) col)))))

;; Check the length on the same open file we load, even if another process
;; replaces the path. A short file never runs, leaving the completion marker
;; unset so the usual recovery path recompiles it once. A form that parks comes
;; back to read the next one, so a park must not close the port.
(define (aot-load-compiled file so)
  (let ((in (open-file-input-port so)))
    (dynamic-wind
      jolt-finally-in
      (lambda ()
        (unless (equal? (get-bytevector-n in 4) #vu8(74 79 76 84))
          (error 'jolt "invalid namespace cache header" so))
        (when (= (port-length in) (bytevector-u64-ref (get-bytevector-n in 8) 0 (endianness little)))
          (aot-replay-forms file in)))
      (lambda () (close-port in)))))

(define (aot-source-pos->pmap p)
  (if (and (vector? p) (fx=? (vector-length p) 3))
      (jolt-hash-map hc-kw-file (vector-ref p 0)
                     hc-kw-line (vector-ref p 1)
                     hc-kw-column (vector-ref p 2))
      p))
(define (aot-replay-forms file in)
  (parameterize ((aot-loading-file file) (jolt-current-source #f))
    ;; A primitive can raise a native condition, just as the fasl reader
    ;; can. Only faults inside a running form belong to its source site.
    (ce-run-sited/when
      (lambda (raw) (and (jolt-current-source) (ce-wraps? raw)))
      (lambda () (parameterize ((jolt-eval-site-armed #f)) (load-compiled-from-port in)))
      (lambda (raw)
        (let ((pos (aot-source-pos->pmap (jolt-current-source))))
          (if (pmap? pos)
              (begin
                (jolt-note-throw-source! raw)
                (jolt-raise-thrown
                  (ce-load-exception raw (ldr-source-name file)
                                     (jolt-get pos hc-kw-line) (jolt-get pos hc-kw-column))))
              (raise-continuable raw)))))))

(define (ldr-wrapping thunk)
  (parameterize ((jolt-load-wrap (vector #t))) (thunk)))
(define (aot-safe-load-or-recompile name file source base assumed-now)
  (let ((so (string-append base ".so"))
        (defs (vector name (make-eq-hashtable))))
    (define (recover! why)
      (aot-info (string-append why " cache for " name ", recompiling"))
      (delete-file so #f)           ; best-effort; ignore if already gone
      ;; The recompile runs in the process the artifact just ran in, and it has
      ;; to compile what a fresh process would: a var the load defined below a
      ;; form must not be visible to that form, or (get m k) above a same-ns
      ;; (defn get ...) binds to the ns's get instead of clojure.core's and the
      ;; artifact published from it is wrong for every later run (#1219). Take
      ;; back the defs the load made, keeping each cell so its later def lands
      ;; in the same place.
      (aot-undo-captured-defs! defs)
      (let ((ks (force source)))
        (ldr-wrapping (lambda () (aot-compile-and-cache name file (cdr ks) (car ks))))))
    ;; A form that required a dep and then failed on its new surface fails for
    ;; the artifact's reason. A dep that never loaded is the program's failure.
    (define (moved? a) (let ((s (aot-ct-state (car a)))) (not (or (eq? s 'unknown) (equal? s (cdr a))))))
    (let ((state (guard (e ((aot-stale-signal? e) 'stale)
                           ((jolt-throw-condition? e) (if (exists moved? assumed-now) 'stale (raise e)))
                           (else 'corrupt))
                   (aot-complete-reset! name)
                   (parameterize ((jolt-def-capture defs) (aot-loading-assumed (box assumed-now)))
                     (ldr-with-compiled-ns-vars file (lambda () (aot-load-compiled file so))))
                   (if (aot-complete? name) 'ok 'incomplete))))
      (case state
        ;; loaded; the last form's own requires are still to be checked, and a dep
        ;; that never loaded is no better than one that moved
        ((ok) (if (for-all aot-assumption-holds? assumed-now)
                  (aot-complete-reset! name)     ; done with the entry
                  (recover! "stale-assumption")))
        ((stale) (recover! "stale-assumption"))
        ((incomplete) (recover! "incomplete"))
        (else (recover! "corrupt"))))))
;; Load an embedded compiled fasl for `name` if one was baked into this binary.
;; The release jolt embeds one fasl per install-owned stdlib namespace so a
;; require never recompiles from source on process start. The embedded bytes
;; are produced by the same runtime that consumes them (build-jolt compiles them
;; in a fresh Chez over this same runtime image), so there is no fingerprint
;; check here — unlike the on-disk AOT cache, an embedded fasl cannot be stale
;; relative to the binary it ships in. A guard falls back to the caller's source
;; path: the bytes are baked (never truncated by a killed write), but a guard
;; beats a dead binary. Returns #t when the embedded fasl was loaded, else #f.
 (define (jolt-load-embedded-fasl! name file)
   (and (not (ldr-source-only?))
        (let ((bv (jolt-embedded-fasl name)))
          (and bv
               (begin
                 ;; Make success explicit: load-compiled-from-port returns the
                 ;; fasl's LAST expression value, which can be #f for a ns whose
                 ;; final form evaluates to nil/false. A #f read as "failed" so
                 ;; the caller reloaded the namespace from source ON TOP of the
                 ;; already-loaded fasl — the override-replay bug class at
                 ;; loader.ss:~432. #t is the real success signal.
                 ;;
                 ;; The aot-info line reports the OUTCOME, not the attempt. It
                 ;; used to print before the load, so it said "embedded" just as
                 ;; loudly for a fasl that raised on its first form and sent the
                 ;; whole namespace to the source compiler — which is exactly
                 ;; what both babashka namespaces did, unnoticed, for as long as
                 ;; they have been embedded.
                 (guard (e (else (aot-info (string-append "embedded " name
                                                          " FAILED to load"
                                                          (ldr-condition-suffix e)
                                                          ", falling back to source"))
                                 #f))
                   (ldr-with-compiled-ns-vars file
                     (lambda () (load-compiled-from-port (open-bytevector-input-port bv))))
                   (aot-info (string-append "embedded " name))
                   #t))))))

;; Dispatch for load-namespace*: embedded fasl (install-owned ns in a built
;; binary) / cache hit (load .so) / miss (compile+cache) / bypass (plain load).
;; `file` is the resolved on-disk path. force? (:reload) and ldr-reload-all?
;; bypass the cache and the embedded branch alike — live editing must win over
;; either a stale cache or a stale embedded fasl. ldr-source-only? is honored so
;; the build driver (jb-emit-cli-ns) keeps loading source to emit it.
(define (aot-safe-load-forced! name sfile so assumed-now file)
  (let ((defs (vector name (make-eq-hashtable))))
    (define (recover! why)
      (aot-info (string-append why " forced cache for " name ", falling back"))
      (delete-file so #f)
      (aot-undo-captured-defs! defs)
      (aot-load-or-compile name file #f))
    (define (moved? a) (not (aot-assumption-holds? a)))
    (let ((state (guard (e ((aot-stale-signal? e) 'stale)
                           ((jolt-throw-condition? e) (if (exists moved? assumed-now) 'stale (raise e)))
                           (else 'corrupt))
                   (aot-complete-reset! name)
                   (parameterize ((jolt-def-capture defs) (aot-loading-assumed (box assumed-now)))
                     (ldr-with-compiled-ns-vars sfile
                       (lambda () (aot-load-compiled sfile so))))
                   (if (aot-complete? name) 'ok 'incomplete))))
      (case state
        ((ok) (if (for-all aot-assumption-holds? assumed-now)
                  (aot-complete-reset! name)
                  (recover! "stale-assumption")))
        ((stale) (recover! "stale-assumption"))
        ((incomplete) (recover! "incomplete"))
        (else (recover! "corrupt"))))))

(define (aot-load-or-compile name file force?)
  (cond
    ;; Forced lazy AOT namespace: replay the exact T0 (file so . assumed-now) snapshot
    ;; that was deferred, with stale-assumption and corrupt/incomplete .so recovery.
    ((let ((snap (aot-forced-snapshot)))
       (and (not force?) (pair? snap) (string=? (car snap) name)
            (pair? (cdr snap)) (pair? (cddr snap))
            (file-exists? (caddr snap))
            (cdr snap)))
     => (lambda (entry)
          (let ((sfile (car entry)) (so (cadr entry)) (assumed-now (cddr entry)))
            (parameterize ((aot-forced-snapshot #f)
                           (current-load-record #f))
              (aot-info (string-append "hit " name))
              (aot-safe-load-forced! name sfile so assumed-now file)))))
    ;; install-owned + an embedded fasl baked in: load the compiled code.
    ;; No record, like a cache hit: the fasl re-runs its own requires and
    ;; reads, which the bytes already describe, so there is nothing to capture.
    ;; Not for a build driver's source-only load, which jolt-load-embedded-fasl!
    ;; refuses: that falls through to the cache below.
    ((and (not force?) (not (ldr-reload-all?)) (not (ldr-source-only?))
          (ldr-install-file? file)
          (jolt-embedded-fasl name))
     (parameterize ((current-load-record #f))
       (unless (jolt-load-embedded-fasl! name file)
         ;; embedded fasl registered but failed to load: fall back to source.
         (ldr-wrapping (lambda () (load-jolt-file file))))))
    ((and (aot-cache-enabled?) (not force?) (not (ldr-reload-all?))
          (not (ldr-program-readers?))
          ;; jolt.profile counts code it compiled itself: a cached fasl carries no
          ;; counters, and what an instrumented compile would write to the cache
          ;; is the slower code every later run would load
          (not (sa-profile-instrumenting?))
          ;; ...and jolt.profile's :debug and :frames modes keep frames (and
          ;; :debug locals) that cached code lacks
          (not (jolt-frames-instrumenting?))
          (or (not (ldr-source-only?)) (ldr-build-aot-cache?))
          ;; an install-owned namespace loads from the fasl embedded in the
          ;; binary (above) -- except in a build's pass, which emits from source
          ;; and so takes no embedded fasl, and compiled jolt.time and
          ;; jolt.socket from source on every build: 8.7s of a 49s rebuild of
          ;; jolt-lsp. The cache serves it there as it serves the app's own
          ;; namespaces -- in a built jolt only, whose fingerprint hashes the
          ;; stdlib it embeds, so the install namespaces an artifact's key
          ;; leaves out (aot-cacheable-file) cannot change under it. A
          ;; source-tree jolt's fingerprint covers only the runtime's .ss files.
          (or (not (ldr-install-file? file))
              (and (ldr-source-only?) (ldr-build-aot-cache?)
                   (sa-baked-global 'jolt-baked-runtime-fingerprint)))
          ;; no fingerprint = we can't tell this runtime from another one, so
          ;; there is no key that would be safe to reuse.
          (aot-runtime-fingerprint)
          ;; and a cache directory this process could not create is no cache
          (aot-cache-usable?))
     ;; the deps and reads this ns's own load records belong to IT, not to
     ;; whoever is requiring it — bind a fresh record so a nested load can't append
     ;; to the enclosing one. A hit binds #f: the fasl it loads re-runs
     ;; the requires and re-does the reads, and those are already described by
     ;; this namespace's own sidecars.
     (let*-values (((own source) (aot-load-key name file)))
      (let* ((obase (aot-base-for-own name own))
            (deps (aot-dep-list name own))
            (assumed (aot-assumed-inert name own))
            (base (aot-base-full name own deps (aot-read-dep-list (aot-res-sidecar obase (aot-res-ctx name)))))
            (so (string-append base ".so"))
            ;; the deps the key folds by surface, for a hit to check once loaded
            (assumed-now (fold-right
                           (lambda (d acc)
                             (let ((sf (aot-dep-surface d assumed)))
                               (if sf (cons (cons d sf) acc) acc)))
                           '() deps)))
       (cond
         ((and (aot-compatible-deps? deps) (file-exists? so)
               (aot-live-matches? name deps (aot-sees-all? assumed)))
          (aot-info (string-append "hit " name))
          (parameterize ((current-load-record #f))
            (aot-safe-load-or-recompile name file source base assumed-now)))
         ((not (aot-cache-writable?))
          (aot-info (string-append "miss-readonly " name))
          (let ((ks (force source)))
            (parameterize ((current-load-record #f) (jolt-aot-capture #f))
              (ldr-wrapping (lambda () (load-jolt-file* file (cdr ks)))))))
         (else
          (aot-info (string-append "miss " name))
          (let ((ks (force source)))
            (ldr-wrapping (lambda () (aot-compile-and-cache name file (cdr ks) (car ks))))))))))
    (else
     ;; a reload bypasses the cache, and whatever key this process read for the
     ;; namespace before may no longer describe its source
     (when force? (aot-forget-own-key! name))
     (parameterize ((current-load-record #f))
       (ldr-wrapping (lambda () (load-jolt-file file)))))))

;; Mark a namespace as loaded in both the host hashtable and the *loaded-libs* ref.
;; Namespaces defined by the CLI's OWN AOT closure (bld-emit-cli-aot bakes
;; jolt.main, jolt.deps and their on-demand requires into the CLI boot image and
;; marks each loaded). They really are preloaded in the jolt process — but an app
;; image written by `jolt build` is a DIFFERENT image and carries none of them,
;; so the app build must not skip them as "already in the image". Without this,
;; a ns that is in the CLI closure and neither in the runtime image nor the
;; stdlib-fasl manifest — jolt.ffi, jolt.mvn-http — has every var it defines
;; interned but UNBOUND in a built binary, while `jolt run` masks it by
;; compiling the source at require time.
(define ldr-cli-aot-ns (make-hashtable string-hash string=?))
(define (ldr-mark-cli-aot! name) (hashtable-set! ldr-cli-aot-ns name #t))
(define (ldr-cli-aot? name) (hashtable-ref ldr-cli-aot-ns name #f))

(define (ldr-mark-loaded! name)
  ;; the overlay has loaded, so a partly-seeded namespace is now complete and
  ;; joins find-ns / all-ns (ns.ss ns-deferred)
  (ns-undefer! name)
  (jolt-with-mutex ldr-tbl-mu (hashtable-set! loaded-ns name #t))
  (ldr-libs-update! (lambda (s) (pset-conj s (jolt-symbol #f name)))))
(set-lazy-ns-unit-on-loaded! ldr-mark-loaded!)

;; Undo ldr-mark-loaded! — a failed load rolls its mark back so a retry loads.
(define (ldr-unmark-loaded! name)
  (aot-lazy-ns-drop! name)
  (jolt-with-mutex ldr-tbl-mu (hashtable-delete! loaded-ns name))
  (ldr-libs-update! (lambda (s) (pset-disj s (jolt-symbol #f name)))))

;; Has `name` cleared the loaded-ns / *loaded-libs* dedup? A tools.namespace disj
;; from *loaded-libs* forces a reload even though loaded-ns still holds.
;;
;; txn-read and not jolt-ref-val, because the disj this is here to honour is a USER
;; write and a user writes a ref through the STM. tools.namespace disj'ing inside a
;; (dosync …) should force the reload from the next form onward, not from the
;; commit. Outside a transaction txn-read IS jolt-ref-val, so the ordinary path is
;; unchanged, and it acquires nothing, so this stays safe to call under ldr-load-mu
;; (see ldr-libs-update!). The loader's own
;; marks are not in any log — ldr-libs-update! writes the ref directly, for the
;; reasons set out there — so this sees them whether a transaction is open or not.
(define (ns-dedup-loaded? name)
  (let* ((libs-cell (var-cell-lookup "clojure.core" "*loaded-libs*"))
         (libs-ref (and libs-cell (var-cell-root libs-cell))))
    (and (hashtable-ref loaded-ns name #f)
         (or (not libs-ref)
             (not (jolt-ref? libs-ref))
             (jolt-contains? (txn-read libs-ref) (jolt-symbol #f name))))))

;; --- clojure.core/compile + *compile-path* -----------------------------------
;; Clojure's `compile` writes a namespace's compiled form under *compile-path* so a
;; later load takes that instead of re-reading the source, and that directory has to
;; be on the classpath for the load side to find it (core.clj's docstring says so
;; outright). jolt keeps the shape and swaps two substrate details: the artifact is
;; a Chez fasl of the emitted Scheme — what the AOT cache above already produces —
;; rather than .class files, and the load side searches the source roots, which are
;; jolt's classpath.
;;
;;   <dir>/<ns-rel>.so     the fasl; published last, so its presence is the signal
;;   <dir>/<ns-rel>.scm    the emitted Scheme it was compiled from
;;   <dir>/<ns-rel>.meta   what it was compiled against (below)
;;
;; RT.load picks a .class over a .clj on mtime alone. A fasl is much less forgiving
;; than a class file — one emitted by a different jolt calls runtime helpers that
;; may not exist any more — so .meta pins the jolt version and the runtime
;; fingerprint, and a mismatch means the artifact is ignored rather than loaded in
;; hope. Staleness against the source is a content hash, not an mtime: same intent
;; as the JVM's comparison, immune to a bare touch, and the same rule the AOT cache
;; decides by. Like the JVM this does NOT walk the whole dependency graph — .meta
;; records the direct requires and their source hashes, so editing a namespace this
;; one requires invalidates it, but a change further down does not. Recompile
;; dependents, the same discipline an edited macro namespace needs under JVM AOT.
(define (cpath-so-file base) (string-append base ".so"))
(define (cpath-scm-file base) (string-append base ".scm"))
(define (cpath-meta-file base) (string-append base ".meta"))

;; The source content key an artifact for `name` can go stale against, or "" when
;; there is none to track: a namespace with no source file (only the artifact was
;; shipped), and install-owned source, which is part of the runtime and already
;; covered by the runtime fingerprint.
(define (cpath-source-key name)
  (let ((f (aot-cacheable-file name)))
    (if f (aot-cache-key (ldr-read-source-bytes f)) "")))

;; Does `name` still hash to what the artifact recorded for it? An empty key now
;; means there is no source to be stale against — the artifact-only deploy, where
;; RT.load takes the .class because there is no .clj beside it — so nothing to
;; check. A key that appeared where none was recorded (source shadowing an
;; install-owned namespace) does not match, and the artifact loses.
(define (cpath-key-current? recorded name)
  (let ((now (cpath-source-key name)))
    (or (string=? now "") (string=? now recorded))))

;; jolt version / runtime fingerprint / own source key, then one "name key" line
;; per direct require that has a key worth tracking.
(define (cpath-meta-lines name deps)
  (cons* (jolt-version-string)
         (or (aot-runtime-fingerprint) "")
         (cpath-source-key name)
         (map (lambda (d) (string-append d " " (cpath-source-key d)))
              (sort string<? deps))))

(define (cpath-write-meta! path lines)
  (let ((out (open-output-file path 'replace)))
    (for-each (lambda (l) (put-string out l) (put-string out "\n")) lines)
    (close-port out)))

;; "name key" -> ("name" . "key"); a dep with no key trails a bare space.
(define (cpath-split-dep-line s)
  (let ((n (string-length s)))
    (let loop ((i 0))
      (cond ((fx>=? i n) #f)
            ((char=? (string-ref s i) #\space)
             (cons (substring s 0 i) (substring s (fx+ i 1) n)))
            (else (loop (fx+ i 1)))))))

(define (cpath-meta-matches? name base)
  (let ((mf (cpath-meta-file base))
        (fp (aot-runtime-fingerprint)))
    (and fp                        ; no fingerprint = can't tell this runtime apart
         (file-exists? mf)
         (let ((lines (guard (e (else '())) (bld-string-lines-like (read-file-string mf)))))
           (and (fx>=? (length lines) 3)
                (string=? (list-ref lines 0) (jolt-version-string))
                (string=? (list-ref lines 1) fp)
                (cpath-key-current? (list-ref lines 2) name)
                (let loop ((ds (list-tail lines 3)))
                  (or (null? ds)
                      (let ((dep (cpath-split-dep-line (car ds))))
                        (and dep
                             (cpath-key-current? (cdr dep) (car dep))
                             (loop (cdr ds)))))))))))

(define (cpath-artifact-valid? name base)
  (and (file-exists? (cpath-so-file base))
       (cpath-meta-matches? name base)))

;; Set while a build driver walks an app's namespaces. `jolt build` emits each
;; namespace from its source, and it learns the load order (and the path to emit
;; from) through ns-loaded-hook — so a compiled artifact standing in for the source
;; would hand it a path with no source behind it. Compiled output is a load
;; shortcut; a build wants the real thing.
(define ldr-source-only?
  (sa-make-process-parameter #f "a namespace the app loads on a thread of its own is part of the build"))
;; ...except the AOT cache, when the build's pass 1 asks for it: a cached
;; namespace loads the same program its source would (the cache's contract for
;; `jolt run`), replays its def-ordinal stamps (aot-replay-def-ordinals!), and
;; the emit walk reads the source file the ns-loaded hook names either way. The
;; build otherwise recompiled every namespace from source on every build just
;; to load it — 16s of a 46s rebuild of a 231-namespace app (#1059).
(define ldr-build-aot-cache?
  (sa-make-process-parameter #f "a namespace the app loads on a thread of its own is part of the build"))

;; The base path of the first usable artifact for `name` on the source roots, or
;; #f. This is the load side: the JVM finds compiled output through the classpath,
;; never through *compile-path* itself, so a compile-path takes effect on load only
;; once it is also a root.
(define (cpath-find-artifact name)
  (and (not (ldr-source-only?))
       (let ((rel (ns-name->rel name)))
         (let loop ((roots source-roots))
           (and (pair? roots)
                ;; a jar root holds sources and resources, never a compiled .so
                (if (root-jar-index (car roots))
                    (loop (cdr roots))
                    (let ((base (string-append (car roots) "/" rel)))
                      (if (cpath-artifact-valid? name base) base (loop (cdr roots))))))))))

;; The first artifact on the roots whatever its state, for the error path: an
;; artifact-only deployment that a jolt upgrade invalidated otherwise reports only
;; that the SOURCE is missing, which says nothing about the .so sitting right there.
(define (cpath-any-artifact name)
  (let ((rel (ns-name->rel name)))
    (let loop ((roots source-roots))
      (and (pair? roots)
           (if (root-jar-index (car roots))
               (loop (cdr roots))
               (let ((base (string-append (car roots) "/" rel)))
                 (if (file-exists? (cpath-so-file base)) base (loop (cdr roots)))))))))

;; *compile-path* as a directory string, or #f when it is nil — the case
;; Compiler.compile reports as "*compile-path* not set".
(define (cpath-dir)
  (let ((v (guard (e (#t jolt-nil)) (var-deref "clojure.core" "*compile-path*"))))
    (and (string? v) v)))

;; *compile-files* is true for the extent of a compile, as core.clj's compile binds
;; it — both so library code can read it and because load-namespace* branches on it
;; (cpath-compiling-dir) to carry the compile through the load closure.
(define (cpath-with-compile-files thunk)
  (let ((cell (var-cell-lookup "clojure.core" "*compile-files*")))
    (if (not cell)
        (thunk)
        (dyn-with-frame (list (cons cell #t)) thunk))))

;; Publish under `dir`, borrowing the AOT cache's discipline: compile to a
;; unique temp and rename(2) each file into place, .so last, so a concurrent
;; reader sees a complete artifact or none. The stale .so goes first for the same
;; reason — until the new one lands there must be no signal pointing at old .meta.
;; The .scm lands at its FINAL name before the compile: compile-file bakes the
;; name of the file it read into the frame source objects, so compiling the temp
;; would leave every frame loaded from this artifact pointing at a path deleted
;; by the rename (same bug as the AOT cache's, fixed alongside it).
(define (cpath-publish! name dir captured deps)
  (let* ((base (string-append dir "/" (ns-name->rel name)))
         (tmp-scm (aot-temp-name (cpath-scm-file base)))
         (tmp-so  (aot-temp-name (cpath-so-file base))))
    (aot-mkdir-p (path-parent base))
    (guard (e (else (delete-file tmp-scm #f) (delete-file tmp-so #f) (raise e)))
      (let ((out (open-output-file tmp-scm 'replace)))
        (put-string out captured) (close-output-port out))
      (rename-replace! tmp-scm (cpath-scm-file base))
      ;; compile-file narrates to current-output-port by default — swallow it so a
      ;; compile can't corrupt the running program's stdout.
      (parameterize ((current-output-port (open-output-string)))
        (sa-compile-file (cpath-scm-file base) tmp-so #f))
      (delete-file (cpath-so-file base) #f)
      (cpath-write-meta! (cpath-meta-file base) (cpath-meta-lines name deps))
      (rename-replace! tmp-so (cpath-so-file base)))
    base))

;; The compiling load: evaluate the namespace while capturing its emitted Scheme,
;; then publish that under `dir`. Returns the artifact base, or #f when the file
;; emitted nothing to compile.
;;
;; load-namespace* takes this branch instead of the plain load whenever
;; *compile-files* is set, which is how the JVM's `(compile 'lib)` ends up emitting
;; classes for lib's whole load closure rather than lib alone (RT.load: when
;; COMPILE_FILES is true and the class wasn't already loaded, compile the .clj).
;; Without it a compiled namespace is undeployable — its artifact still re-runs its
;; requires, and those would find nothing.
(define (cpath-compile-load name file dir)
  (let* ((src (ldr-read-source file))
         (rec (aot-new-record))
         (captured (call-with-load-record rec (lambda () (aot-capture-load file src)))))
    (and (string? captured) (fx>? (string-length captured) 0)
         (cpath-publish! name dir captured (filter aot-cacheable-file (load-record-deps rec))))))

;; Is a compile in progress and pointed somewhere? Install-owned source is exempt:
;; it is part of the runtime (already covered by the runtime fingerprint), and
;; emitting a copy of the stdlib into the user's output directory would shadow the
;; runtime's own on every later load.
(define (cpath-compiling-dir file)
  (and (jolt-truthy? (guard (e (#t #f)) (var-deref "clojure.core" "*compile-files*")))
       (not (ldr-install-file? file))
       (cpath-dir)))

;; clojure.core/compile — core.clj's (binding [*compile-files* true] (load-one lib
;; true true)) wrapped in Compiler.compile's *compile-path* check. Like load-one it
;; loads the namespace into the running image (ignoring the already-loaded dedup,
;; so a compile always recompiles), verifies the file actually produced the
;; namespace, marks it loaded, and returns the lib.
(define (jolt-compile lib)
  (let* ((name (cond ((symbol-t? lib) (symbol-t-name lib))
                     ((string? lib) lib)
                     (else (throw-jvm 'java.lang.IllegalArgumentException
                                      (string-append "compile expects a namespace symbol, got "
                                                     (jolt-pr-str lib))))))
         (dir (or (cpath-dir)
                  (throw-jvm 'java.lang.RuntimeException "*compile-path* not set")))
         (file (or (find-ns-file name)
                   (throw-jvm 'java.io.FileNotFoundException
                              (string-append "Could not locate " (ns-name->rel name)
                                             ".jolt (or .clj/.cljc) on the source roots"))))
         (base (jolt-with-ns-bound
                 (lambda ()
                   (cpath-with-compile-files
                     (lambda ()
                       (parameterize ((ldr-in-load? #t)) (cpath-compile-load name file dir))))))))
    (unless (or (ns-has-vars? name) (hashtable-ref ns-registry name #f))
      (throw-jvm 'java.lang.Exception
                 (string-append "namespace '" name "' not found after loading '" file "'")))
    (unless base
      (throw-jvm 'java.lang.RuntimeException
                 (string-append "compile produced no code for " name)))
    (ldr-mark-loaded! name)
    (ns-loaded-hook name file)
    lib))
(def-var! "clojure.core" "compile" jolt-compile)

;; :reload-all reloads every namespace pulled in during the dynamic extent of a
;; load (the loader learns dependencies only as it loads them) — ONCE each, which
;; is what clojure.core gets by binding a fresh *loaded-libs* for the extent. The
;; parameter is #f outside one, and inside it is the set of namespaces this
;; extent has already claimed. A bare "dedup off" flag reloaded a shared
;; dependency at every require site, so the work doubled with each level of a
;; diamond. Mutated only under ldr-load-mu. :verbose prints each load to stderr.
(define ldr-reload-all? (sa-make-fresh-parameter #f))
(define (ldr-reloaded-in-extent? name)
  (let ((seen (ldr-reload-all?)))
    (and seen (hashtable-contains? seen name))))
(define ldr-verbose? (sa-make-fresh-parameter #f))

;; --- the load protocol (concurrent require) ---------------------------------
;; Two threads requiring one namespace at once both used to pass the loaded-ns
;; check and both run its top-level forms, double-running every def and side
;; effect in the file. The mark-before-load below terminates a require CYCLE, but
;; only re-entry on ONE thread — to another thread the mark just says "loaded"
;; while the namespace is still half-built, which is worse than no dedup at all.
;;
;; This is JLS 12.4.2, the JVM's class-initialization procedure, over namespaces
;; instead of classes. It is the design that fits: initialization here is
;; dynamic, re-entrant, and allowed to be cyclic, which is exactly the shape the
;; JLS procedure exists for. Its step 3 IS jolt's existing mark-before-load
;; semantics, so nothing that works today changes; step 2 is the part that was
;; missing. The steps, and where each one lives:
;;
;;   1. acquire the lock                          -> ldr-load-mu
;;   2. in progress by ANOTHER thread: release,   -> condition-wait, then re-loop
;;      block until notified, repeat
;;   3. in progress by THIS thread: release and   -> 'recursive (a require cycle;
;;      complete normally (recursive request)        the caller sees a partially
;;                                                   loaded ns, as on the JVM)
;;   4. already initialized: release, return      -> 'loaded
;;   6. record in-progress-by-this-thread,        -> 'claimed, and the load then
;;      release, and initialize WITHOUT the lock     runs unlocked
;;  11. on success acquire, mark done, NOTIFY ALL -> ldr-end-load!
;;  12. on failure jolt rolls the mark back so a  -> the guard in load-namespace*
;;      retry can load, where the JVM marks the      (Clojure's behavior, and the
;;      class permanently erroneous                  file's existing behavior)
;;
;; Per namespace and not one global lock, so unrelated namespaces load in parallel
;; and a load that blocks only blocks threads wanting THAT namespace. Clojure went
;; the other way — serialized-require is (locking RT/REQUIRE_LOCK (apply require
;; args)) — but it is private and its own docstring calls it an "Interim function",
;; and it serializes every load in the process. Go avoids the question entirely
;; (package init is one goroutine, sequential, one package at a time, and import
;; cycles are a compile error); none of that is available here.
;;
;; Loading in parallel means COMPILING in parallel, which the compiler had to be
;; made safe for first: its emit-session scratch (the per-def cache cells and the
;; hoisted constant pool) lived on one process-global unit and was swapped in and
;; out around each def, so two threads emitting at once traded collectors and a
;; namespace that compiled cleanly alone died with "variable _kc$81 is not bound".
;; Those are thread-bound vars in backend_scheme now, the analyzer's position box is
;; per compilation, and its gensym counter reads and bumps in one swap!. See
;; test/chez/concurrent-require.clj, which loads distinct namespaces in parallel for
;; exactly this reason.
;;
;; The JVM's own hazard is that two threads entering a genuine require cycle from
;; opposite ends deadlock — spec-conformant, and OpenJDK closed JDK-8037567 and
;; two earlier reports as won't fix. We do not have to inherit the hang: the
;; owner of each in-flight load is already recorded, so ldr-wait-cycle walks the
;; wait-for graph and we raise instead. That changes nothing for a program that
;; works today; it only turns an undiagnosable hang into an error that names both
;; namespaces and both threads.
;;
;; Ownership is by EXECUTION CONTEXT — the fiber when a fiber is loading, the
;; thread id otherwise (ldr-load-ctx) — which is what makes step 3 a cycle break
;; rather than a self-deadlock, and it survives a park: a fiber is pinned to its
;; carrier for life (R0(d)), so a load that parks resumes as the same context and
;; load-namespace* deliberately keeps the claim across the park rather than
;; treating the escape as an exit.
;;
;; A load CAN park. (require 'x) from a go block on the :fiber backend, where x's
;; top level does a blocking channel op, is the shape, and it is the only way one
;; context ever observes another's claim on one carrier — same-carrier fibers do
;; not run concurrently. Everyone else wanting x then waits in step 2 until the
;; fiber comes back and finishes, which is the right answer and better than the
;; pre-protocol behaviour (they read the mark-before-load and returned with x
;; half-built).
;;
;; Thread id alone was not enough for that, because two fibers on one carrier share
;; one: a sibling fiber read the parked load's claim as its own, took step 3, and
;; returned with x half-loaded and no error. Nor is it enough to make a sibling
;; wait, because the wait itself has to be a PARK — a condition-wait would block the
;; carrier the parked load needs in order to finish. ldr-wait-for-load! picks the
;; mechanism from the waiter, and the cycle walk keys on the context, so two fibers
;; deadlocking over each other's loads is reported like any other cycle instead of
;; hanging.
;;
;; One behaviour improves as a side effect: :reload-all over a require cycle used
;; to recurse forever, because it turns the dedup off for the whole extent and
;; the mark was then no longer a stopping condition. Step 3 stops it.
;;
;; WHAT IS ACTUALLY PROVED, and what each proof rests on. Every transition below
;; happens under ldr-load-mu, which is what makes single-step reasoning sound: no
;; other thread can change ldr-loading or ldr-waiting between a check and the write
;; that follows it.
;;
;;   Mutual exclusion   pc = in-body implies you own the claim. Inductive over every
;;                      transition (claim, wait, recursive, end, escape, re-enter).
;;                      This is why ldr-assert-claim! refuses re-entry instead of
;;                      re-taking the claim: re-taking it is a single step that
;;                      breaks the invariant, putting two threads in one load body.
;;   No lost wakeup     a blocked waiter always has an owner left to wake it. Rests
;;                      on the wait committing before the lock drops — condition-wait
;;                      releases ldr-load-mu atomically with blocking, and a fiber
;;                      registers itself and sets its own state to 'parked while the
;;                      lock is still held (its SWITCH is outside the lock, which is
;;                      a separate matter and jolt-lock-wait's; what this property
;;                      needs is the commit, not the switch) — so no ldr-end-load!
;;                      fits between the owner check and the wait, and on
;;                      ldr-end-load! broadcasting
;;                      AND resuming from dynamic-wind's after thunk, which runs on
;;                      every exit. The LOADER's own park is not an exit and is
;;                      skipped there, which keeps the property rather than weakening
;;                      it: the owner is still recorded, still the same context, and
;;                      still on its way back to finish the load and wake everyone.
;;   Cycle detection    ldr-wait-cycle fires on exactly the waits that would
;;                      deadlock: it never misses a cycle and never raises on a
;;                      graph that would still have made progress. Rests on the
;;                      wait-for graph being FUNCTIONAL (one namespace per blocked
;;                      context, one owner per namespace) and on the pre-state being
;;                      acyclic, which holds because every earlier wait was checked.
;;   No deadlock        the lock graph is acyclic, and the edge that is hardest to
;;                      see is the one a park used to add: a fiber parked inside this
;;                      critical section left a blocking re-acquire of ldr-load-mu on
;;                      its resume, which runs in the scheduler and puts every fiber
;;                      on that carrier behind it. That edge is gone rather than
;;                      argued about — the switch happens with the lock released, and
;;                      locks.ss checks it at both switch points (jolt-04ee). A
;;                      transaction holds no lock while its code runs (refs.ss), so a
;;                      dosync waiting on a load adds no edge.
(define ldr-load-mu (make-mutex))
(define ldr-load-cv (make-condition))
(define ldr-loading (make-hashtable string-hash string=?))  ; ns -> the context loading it
(define ldr-waiting (make-eqv-hashtable))                   ; context -> ns it waits on
(define ldr-fiber-waiters (make-hashtable string-hash string=?))  ; ns -> parked fibers

;; --- who a load belongs to ---------------------------------------------------
;; The FIBER when a fiber is loading, and the thread id otherwise. Thread id alone
;; was wrong in both directions once a load could park, because two fibers on one
;; carrier share one. Fiber A's load parks; fiber B on the same carrier requires the
;; same namespace, reads A's claim as its own, takes step 3 and returns with the
;; namespace half-loaded, silently. A fiber is the finer identity and it is the right
;; one: step 3 asks "am I already inside this load", and the answer is per execution,
;; not per OS thread. It is only ever compared and used as a table key, never
;; dereferenced, so nothing here depends on the fiber record's shape.
;;
;; Same-carrier fibers never run concurrently, so B can only ever observe A's claim
;; while A is PARKED — this is the parked-load case and nothing else.
(define (ldr-load-ctx) (or (jolt-current-fiber) (get-thread-id)))
(define (ldr-ctx-str ctx)
  (if (jolt-fiber? ctx) "a fiber" (string-append "thread " (number->string ctx))))

;; --- the load watchdog -------------------------------------------------------
;; How long a THREAD may wait for another context's load before the wait is
;; declared a deadlock and raised with the whole claim state. The require-cycle
;; walk above only sees load-edges; a load that parks on something that is NOT a
;; load — a channel take, a promise — while holding its claim closes a cycle the
;; walk cannot see, and the process used to wedge silently forever (the v0.7.10
;; first-cold-run wedge). 120s is 6x the slowest whole-chain cold compile
;; measured on CI runners; JOLT_LOAD_WAIT_LIMIT_SECS overrides, 0 disables.
;; Fiber waiters park instead of blocking and are not covered here; a parked
;; fiber's carrier keeps running, so a fiber-side wedge starves one fiber, not
;; the process.
(define ldr-wait-limit-ms
  (let ((s (getenv "JOLT_LOAD_WAIT_LIMIT_SECS")))
    (* 1000 (if s (or (string->number s) 120) 120))))
(define ldr-wait-slice (make-time 'time-duration 0 15))

;; under ldr-load-mu: every claim and every waiter, one line each
(define (ldr-claims-str)
  (let ((out ""))
    (vector-for-each
      (lambda (ns)
        (set! out (string-append out "  load " ns " held by "
                                 (ldr-ctx-str (hashtable-ref ldr-loading ns #f)) "
")))
      (hashtable-keys ldr-loading))
    (vector-for-each
      (lambda (ctx)
        (set! out (string-append out "  " (ldr-ctx-str ctx) " waits on "
                                 (hashtable-ref ldr-waiting ctx "?") "
")))
      (hashtable-keys ldr-waiting))
    (vector-for-each
      (lambda (ns)
        (set! out (string-append out "  " (number->string
                                            (length (hashtable-ref ldr-fiber-waiters ns '())))
                                 " fiber(s) parked on " ns "
")))
      (hashtable-keys ldr-fiber-waiters))
    (if (string=? out "") "  (no claims recorded)
" out)))

(define (ldr-watchdog-raise! me name)
  (let ((owner (hashtable-ref ldr-loading name #f)))
    (hashtable-delete! ldr-waiting me)
    (throw-jvm (quote IllegalStateException)
      (string-append
        "Load watchdog: " (ldr-ctx-str me) " waited more than "
        (number->string (quotient ldr-wait-limit-ms 1000)) "s for the load of "
        name " (held by " (if owner (ldr-ctx-str owner) "nobody — claim vanished")
        "). A load is stuck holding its claim while waiting on something that is"
        " not a load, which the require-cycle detector cannot see. Claim state:
"
        (ldr-claims-str)))))

;; Wait for the load of `name` to end. Runs inside jolt-lock-wait's decision, so
;; ldr-load-mu is HELD. Answers #f when the wait is over and the caller should
;; re-check under the lock, or jolt-lock-parked when this fiber has committed to a
;; park that jolt-lock-wait will perform once it has released the lock. A wakeup is
;; "something changed", never "the namespace is yours", either way.
;;
;; A fiber must not use the condition variable. condition-wait blocks the CARRIER
;; thread, and the load it is waiting for is very likely parked on that same carrier
;; (see above), so blocking there is a deadlock, and even when the owner is on
;; another thread it stalls every unrelated fiber the carrier is running. It parks
;; instead, and ldr-end-load! resumes it.
;;
;; NO WAKEUP IS LOST, and the reason is the registration and the 'parked commit both
;; happening under ldr-load-mu, which ldr-end-load! must take: a release either lands
;; before them and is seen by the re-check, or after them and finds a fiber to resume.
;; The SWITCH is the one part that happens outside the lock (jolt-04ee). It used to
;; happen right here, inside the critical section, leaning on jolt-with-mutex being a
;; dynamic-wind to release the lock on the way out and re-acquire it on the resume.
;; That is not safe, for the reason host/chez/locks.ss now states as a rule: the
;; re-acquire runs from Chez's rewind, on the carrier thread, at the interrupt depth
;; the fiber parked at, and the carrier can do nothing else until it succeeds — so the
;; park attaches a blocking acquire to a point in the scheduler, and every fiber on
;; that carrier is behind it. Every fiber and thread requiring any namespace passes
;; through this same region, so the precondition that would have licensed it does not
;; hold here any more than it held for the object monitor (jolt-3a87, jolt-dfuo).
;;
;; Committing here and switching there is also what keeps load-namespace*'s after
;; thunk honest: the escape is still a park and still not an exit, so that one still
;; asks jolt-park-unwinding? and keeps the claim across it.
(define (ldr-wait-for-load! name deadline)
  (let ((f (jolt-current-fiber)))
    (if f
        (begin
          (hashtable-set! ldr-fiber-waiters name
                          (cons f (hashtable-ref ldr-fiber-waiters name '())))
          (jolt-fiber-state-set! f 'parked)
          jolt-lock-parked)
        (begin
          ;; sliced so the deadline is checked even when no wakeup ever comes;
          ;; each slice returns #f and the caller re-checks the owner first.
          (when (and deadline (>= (sa-real-time-ms) deadline))
            (ldr-watchdog-raise! (ldr-load-ctx) name))
          (jolt-condition-wait ldr-load-cv ldr-load-mu ldr-wait-slice)
          #f))))

;; Call with ldr-load-mu HELD. Would `me` waiting on `name` (owned by `owner`) close
;; a cycle? Follow owner -> what it waits on -> who owns that -> …; if the chain
;; reaches `me`, everyone in it is waiting on everyone else. Returns the chain as a
;; list of (context . ns-it-waits-on) in wait order, or #f if there is no cycle — the
;; error names every context in it, because a cycle of three reported as two sends
;; you looking for a two-namespace cycle that isn't there. Bounded so a table
;; mutated under us can never spin.
;;
;; Contexts and not thread ids, which is what extends this to fibers: two fibers on
;; one carrier that park mid-load waiting on each other are a genuine cycle, and
;; keyed by thread id they collided in ldr-waiting and the walk could not see it.
(define (ldr-wait-cycle owner me) (ldr-wait-walk owner me '()))

;; The walk itself, from context T toward ME, ACC holding the edges walked so
;; far. Two kinds of edge leave a context: it waits on a namespace another
;; context is loading (ldr-waiting, then ldr-loading for the owner), or it is
;; blocked until an object settles that some known context will settle -- a
;; future's runner, a thread or fiber it joins (locks.ss jolt-blocked-on). The
;; second kind is what lets a load see that it is waiting on work which is
;; itself waiting on the load: an install namespace whose top level derefs a
;; future that reaches one of the provider's classes, the JVM's
;; class-initialization deadlock. Each edge is #(context text ns): TEXT for the
;; message, NS when the edge is a wait on a load (#f for a blocked-on edge).
;; Call with ldr-load-mu HELD.
(define (ldr-wait-walk t me acc)
  (let loop ((t t) (n 0) (acc acc))
    (and (fx< n 256)
         (let ((w (hashtable-ref ldr-waiting t #f)))
           (if w
               (let ((o (hashtable-ref ldr-loading w #f))
                     (acc (cons (vector t w w) acc)))
                 (and o (if (eqv? o me) (reverse acc) (loop o (fx+ n 1) acc))))
               (let* ((obj (jolt-blocked-on-ref t))
                      (r (and obj (jolt-block-releaser obj))))
                 (and r
                      (let ((acc (cons (vector t (ldr-blocked-text r) #f) acc)))
                        (if (eqv? (car r) me) (reverse acc) (loop (car r) (fx+ n 1) acc))))))))))
(define (ldr-blocked-text r)
  (if (jolt-fiber? (car r))
      (cdr r)
      (string-append (cdr r) " (" (ldr-ctx-str (car r)) ")")))

;; "thread 3 waits on a/b (held by thread 5), thread 5 waits on …" — the wait-for
;; chain the caller is about to close, rendered in the order it was walked. Fibers
;; render as "a fiber" rather than being numbered; the namespaces are what names the
;; cycle, and a fiber has no id to print.
(define (ldr-wait-chain-str chain)
  (let loop ((c chain) (out ""))
    (if (null? c)
        out
        (loop (cdr c)
              (string-append out (if (string=? out "") "" ", ")
                             (ldr-ctx-str (vector-ref (car c) 0))
                             " waits on " (vector-ref (car c) 1))))))
(define (ldr-chain-has-block? chain)
  (exists (lambda (e) (not (vector-ref e 2))) chain))

;; The message for a cycle that runs through a load and through work it is
;; blocked on. ME is the context about to wait on the load of NAME, held by
;; OWNER; CHAIN runs from OWNER back to ME.
(define (ldr-blocked-cycle-message me name owner chain)
  (string-append
    "Deadlocked load: " (ldr-ctx-str me) " is about to wait on the load of " name
    " (held by " (ldr-ctx-str owner) "), and " (ldr-wait-chain-str chain)
    ", which closes back on " (ldr-ctx-str me) ". The load is waiting on work"
    " that needs the load to finish; neither could ever go on. Don't block a"
    " namespace's top level on a thread, future or fiber that uses that"
    " namespace or a class it provides."))

;; Waiters told to give up because their wait closes such a cycle: context ->
;; message. A cycle is usually closed by the waiter (ldr-begin-load! walks before
;; it waits), but when the work is already waiting on the load and the LOAD then
;; blocks on it, the load is the one that closes it (ldr-block-closing!). The
;; waiter is the one that raises either way: its wait is the one that can never
;; end, while the load's block ends as soon as the waiter's raise settles the
;; work -- a future then fails, and the deref in the namespace's top level sees
;; an ExecutionException whose cause names the cycle, the same thing it sees
;; when the waiter closes it. Under ldr-load-mu.
(define ldr-broken (make-eqv-hashtable))
(define (ldr-break-waiter! ctx ns msg)
  (hashtable-set! ldr-broken ctx msg)
  (let ((fs (hashtable-ref ldr-fiber-waiters ns '())))
    (unless (null? fs)
      (hashtable-delete! ldr-fiber-waiters ns)
      ;; every fiber parked on the load comes back and decides again; only the
      ;; broken one raises, the rest park again
      (for-each sa-fiber-resume fs)))
  (condition-broadcast ldr-load-cv))
(set! jolt-block-closing!
  (lambda (obj me)
    (unless (fx= 0 (hashtable-size ldr-loading))
      (let ((r (jolt-block-releaser obj)))
        (when r
          (jolt-with-mutex ldr-load-mu
            (let ((chain (if (eqv? (car r) me)
                             '()
                             (ldr-wait-walk (car r) me (list (vector me (ldr-blocked-text r) #f))))))
              (when chain
                (let ((w (find (lambda (e) (vector-ref e 2)) chain)))
                  (when w
                    ;; rotate the chain to start at the waiter's load owner, as
                    ;; the waiter's own walk would have rendered it
                    (let* ((ns (vector-ref w 2))
                           (owner (hashtable-ref ldr-loading ns #f))
                           (rest (let split ((c chain) (before '()))
                                   (if (eq? (car c) w)
                                       (append (cdr c) (reverse before))
                                       (split (cdr c) (cons (car c) before))))))
                      (ldr-break-waiter! (vector-ref w 0) ns
                        (ldr-blocked-cycle-message (vector-ref w 0) ns owner rest)))))))))))))

;; Every way out of the decision below leaves the wait-for graph as it found it.
;; Deleting on the way out rather than immediately after each wait is what lets the
;; entry STAND while this context is parked, which is the point of recording it: a
;; cycle is only visible to another context's walk if the waits in it are all on the
;; table at once. A delete with nothing to delete is a no-op, so the first-iteration
;; exits (steps 3 and 4) cost one lookup and say what they mean.
(define (ldr-decided! me v) (hashtable-delete! ldr-waiting me) (hashtable-delete! ldr-broken me) v)

;; -> 'loaded | 'recursive | 'claimed. Steps 1-6.
;;
;; The whole decision is jolt-lock-wait's `decide`: it runs under ldr-load-mu, and a
;; fiber that has to wait answers jolt-lock-parked, is switched out with the lock
;; RELEASED, and then runs this again from the top. Retaking it rather than resuming
;; into the middle of it is the same thing step 2 always did on a thread's wakeup —
;; the loop below — and it is now the same code path for both contenders.
(define (ldr-begin-load! name force?)
  (let ((me (ldr-load-ctx))
        (deadline (and (> ldr-wait-limit-ms 0) (+ (sa-real-time-ms) ldr-wait-limit-ms))))
    (jolt-lock-wait ldr-load-mu
      (lambda ()
        (let loop ()
          (let ((owner (hashtable-ref ldr-loading name #f)))
            (cond
              ((and owner (eqv? owner me))                    ; step 3
               (ldr-decided! me 'recursive))
              (owner                                          ; step 2
               ;; a load that blocked on this context's work after it started
               ;; waiting closed the cycle on it (ldr-block-closing!)
               (let ((msg (hashtable-ref ldr-broken me #f)))
                 (when msg
                   (ldr-decided! me #f)
                   (throw-jvm (quote IllegalStateException) msg)))
               (let ((chain (ldr-wait-cycle owner me)))
                 (when chain
                   ;; the entry a previous round of this wait left, gone with it
                   (ldr-decided! me #f)
                   (throw-jvm (quote IllegalStateException)
                     (if (ldr-chain-has-block? chain)
                         (ldr-blocked-cycle-message me name owner chain)
                     (string-append
                       "Deadlocked require: " (ldr-ctx-str me)
                       " is about to wait on " name " (held by "
                       (ldr-ctx-str owner) "), and " (ldr-wait-chain-str chain)
                       ", which closes back on " (ldr-ctx-str me) ". "
                       (number->string (fx+ 1 (length chain)))
                       " loads entered a require cycle from different ends; break"
                       " the cycle or require these namespaces from one thread.")))))
               (hashtable-set! ldr-waiting me name)
               ;; a thread's wait ends under this lock, so it loops HERE; a fiber
               ;; answers jolt-lock-parked and comes back in at the top.
               (or (ldr-wait-for-load! name deadline) (loop)))
              ;; step 4. Inside a :reload-all, "loaded" means loaded by THIS
              ;; extent; a load that failed rolled its mark back, so it retries.
              ;; A deferred lazy AOT entry is NOT loaded yet, even though
              ;; *loaded-libs* lists it.
              ((let ((lazy-entry (and (fx>? aot-lazy-ns-count 0)
                                      (hashtable-ref aot-lazy-ns-tbl name #f))))
                 (and (not force?) (not lazy-entry) (ns-dedup-loaded? name)
                      (or (not (ldr-reload-all?)) (ldr-reloaded-in-extent? name))))
               (ldr-decided! me 'loaded))
              ;; step 6. Masked from the claim on (jolt-wind*, locks.ss), and
              ;; load-namespace* drops it once its wind holds the claim: an
              ;; interrupt's escape in between left the claim standing and every
              ;; later require of the namespace waiting on it.
              (else (let* ((seen (ldr-reload-all?))
                           (lazy-entry (and (fx>? aot-lazy-ns-count 0)
                                            (hashtable-ref aot-lazy-ns-tbl name #f))))
                      (when seen (hashtable-set! seen name #t))
                      (hashtable-set! ldr-loading name me)
                      (jolt-locks-enter!)
                      (cond
                        ((and (pair? lazy-entry) (not force?) (not seen)
                              (aot-lazy-ns-in-loaded-libs? name))
                         ;; Keep aot-lazy-ns-tbl[name] truthy ('loading) until
                         ;; ldr-end-load! so concurrent readers block here
                         ;; instead of observing jolt-var-unbound.
                         (hashtable-set! aot-lazy-ns-tbl name 'loading)
                         (ldr-decided! me (cons 'claimed lazy-entry)))
                        ((pair? lazy-entry)
                         ;; Explicit :reload / :reload-all drops the T0 snapshot
                         ;; and loads fresh from disk.
                         (hashtable-set! aot-lazy-ns-tbl name #f)
                         (set! aot-lazy-ns-count (fx- aot-lazy-ns-count 1))
                         (ldr-decided! me 'claimed))
                        (else (ldr-decided! me 'claimed))))))))))))

;; Step 11: drop the claim and wake everyone waiting on this namespace. Broadcast
;; and not signal — the waiters re-check a condition that may not be true for all
;; of them (a failed load leaves the namespace unloaded, and exactly one of them
;; should go on to claim it). Parked fibers are woken the same way and for the same
;; reason: resume them all and let them re-check.
;;
;; Both under the lock, so a waiter that has registered but not yet parked cannot be
;; missed — it registered with the lock held and stays committed to the park until
;; the escape drops it. The list is cleared as it is drained, so a fiber that goes
;; on to wait again registers itself afresh and no resume is ever delivered twice.
;; sa-fiber-resume takes only its carrier's run-queue mutex, which is the last lock
;; in the order, so calling it from here closes no cycle.
(define (ldr-end-load! name finished? lazy-entry)
  (jolt-with-mutex ldr-load-mu
    (hashtable-delete! ldr-loading name)
    (when lazy-entry
      (if finished?
          (when (hashtable-ref aot-lazy-ns-tbl name #f)
            (memory-order-release)
            (hashtable-set! aot-lazy-ns-tbl name #f)
            (set! aot-lazy-ns-count (fx- aot-lazy-ns-count 1)))
          (when (eq? (hashtable-ref aot-lazy-ns-tbl name #f) 'loading)
            (memory-order-release)
            (hashtable-set! aot-lazy-ns-tbl name lazy-entry))))
    (let ((fs (hashtable-ref ldr-fiber-waiters name '())))
      (unless (null? fs)
        (hashtable-delete! ldr-fiber-waiters name)
        (for-each sa-fiber-resume fs)))
    (condition-broadcast ldr-load-cv))
  (when (and lazy-entry finished?)
    (jolt-clear-lazy-ns-cells! name)))

;; The dynamic-wind before thunk below: the claim must be ours. On first entry it is,
;; because ldr-begin-load! has just set it, so this is a check and nothing more.
;;
;; It re-runs if a continuation captured inside a load escapes and is then re-entered.
;; A PARK is that, and it is not an exit — the after thunk below keeps the claim
;; across one, so the resumed load still owns it and this passes.
;;
;; Any OTHER re-entry is refused. Re-taking the claim unconditionally looks like the
;; natural mirror of dropping it on the way out, and it is wrong: the load has ended
;; by then and another thread can own the namespace, so the re-entering thread would
;; take the claim out from under a thread that is running the body, and both would be
;; in it at once. There is no version of that re-entry that keeps "in the body implies
;; you hold the claim" true, so it is refused rather than papered over.
(define (ldr-assert-claim! name)
  (let ((me (ldr-load-ctx)))
    (jolt-with-mutex ldr-load-mu
      (let ((owner (hashtable-ref ldr-loading name #f)))
        (unless (eqv? owner me)
          (throw-jvm (quote IllegalStateException)
            (string-append
              "Re-entered the load of " name " on " (ldr-ctx-str me)
              ", which no longer holds its claim ("
              (if owner (string-append (ldr-ctx-str owner) " does")
                  "the load has already ended")
              "). A continuation captured inside a load cannot be resumed; the"
              " namespace would be loaded twice at once.")))))))

;; load-namespace: load `name`'s source once. Marked loaded BEFORE eval so a
;; dependency cycle terminates (Clojure's behavior). force? (a :reload of the
;; named lib) bypasses the dedup for THIS load only; ldr-reload-all? reloads each
;; namespace once in its extent (ldr-begin-load!). On a throw the mark is rolled
;; back IF this call made it (a retry then loads) and the caller's ns is restored —
;; matching Clojure, which marks a lib loaded only after success.
(define (load-namespace name) (load-namespace* name #f))
(define (load-namespace* name force?) (load-namespace** name force? #f))
;; (load-namespace/when name run?): load-namespace, except that a context that
;; gets the claim runs the namespace only if (run?) still answers true, asked
;; under that claim -- after any load it waited for has ended. Otherwise it drops
;; the claim and returns with the namespace as it found it. host-static.ss loads
;; a provider's install namespace this way, so a context that waited on a load
;; that failed does not run the failing namespace a second time.
(define (load-namespace/when name run?) (load-namespace** name #f run?))
(define (load-namespace** name force? run?)
  ;; a lazy unit's namespace is loaded (loaded-ns, above) but its code may not be
  ;; in yet: bring it in before any loader lock is taken, as the require's alias
  ;; and the vars named through it resolve straight from the var table
  (ns-lazy-unit-hook name)
  ;; steps 1-6 above: 'loaded and 'recursive are both "complete normally, do
  ;; nothing"; 'claimed (or ('claimed . lazy-entry)) means this thread owns the
  ;; load and must run it.
  (let ((claim (ldr-begin-load! name force?)))
    (when (or (eq? claim 'claimed) (and (pair? claim) (eq? (car claim) 'claimed)))
      (let* ((lazy-entry (and (pair? claim) (cdr claim)))
             ;; read AFTER claiming, not before: while this thread was waiting in step 2
             ;; another may have loaded the namespace and then had its own load fail, and
             ;; a stale #t here would make the guard below skip the rollback.
             (lv (fx- (jolt-locks-held) 1))
             (was-loaded? (if lazy-entry
                              (begin
                                ;; Clear any stale loaded-ns mark left by remove-ns
                                ;; + *loaded-libs* disj before replaying the T0 snapshot.
                                (jolt-with-mutex ldr-tbl-mu (hashtable-delete! loaded-ns name))
                                #f)
                              (ns-dedup-loaded? name)))
             (finished? #f))
        (dynamic-wind
          (lambda () (ldr-assert-claim! name))
          (jolt-masked-body
            (lambda ()
              (when (or (not run?) (run?))
                (call-with-zipdir-read-scope
                  (lambda ()
                    (parameterize ((ldr-in-load? #t)
                                   (aot-forced-snapshot (if lazy-entry
                                                            (cons name lazy-entry)
                                                            (aot-forced-snapshot))))
                      (lib-with-install-ns-mark name (lambda () (ldr-load-body name force? was-loaded?)))))))
              (when lazy-entry (jolt-clear-lazy-ns-cells! name))
              (set! finished? #t)))
          (jolt-masked-cleanup lv
            (unless (jolt-park-unwinding?)
              (unless (or finished? was-loaded?) (ldr-unmark-loaded! name))
              (ldr-end-load! name finished? lazy-entry))))))))

;; --- a dependency's :jolt/native libraries, loaded on first require ----------
;; jolt.main loads the project's own natives at startup and hands each
;; dependency's here with the source roots that dependency contributes. The
;; group loads the first time a namespace is read off one of those roots, before
;; that namespace's code runs, so a library the program never requires a
;; namespace of is never opened (jolt-816). A built binary decides the same
;; thing at build time instead: it loads a dependency's library at startup only
;; when the binary carries one of its namespaces, and otherwise registers it here
;; with no roots, for the foreign-symbol fallback below (build.ss
;; bld-natives-for-closure).
;;
;; A group is #(state thunk roots fallback-tried? fallback-failure): state
;; 'pending, 'running or 'done; fallback-failure is the message of the load the
;; foreign-symbol fallback tried and that failed, or #f. The
;; thunk runs under ldr-natives-mu, which a Chez mutex makes recursive, so a
;; second thread requiring from the same dependency waits for the first to
;; finish loading rather than running ahead of it, and the loading thread
;; reaching another of the dependency's namespaces does not deadlock on itself
;; ('running is skipped). A thunk that raises leaves its group 'pending, so the
;; next require from that dependency reports the same failure again instead of
;; carrying on without the library.
(define ldr-natives-mu (make-mutex))
(define ldr-native-groups '())        ; newest first; read without the mutex
(define ldr-natives-pending 0)        ; groups not yet 'done — the fast path

(define (ldr-defer-natives! roots thunk)
  (jolt-with-mutex ldr-natives-mu
    (set! ldr-native-groups (cons (vector 'pending thunk roots #f #f) ldr-native-groups))
    (set! ldr-natives-pending (fx+ ldr-natives-pending 1))))

;; Is LOC a file under ROOT? A root is an absolute directory; Windows paths may
;; arrive with either separator.
(define (ldr-under-root? loc root)
  (let ((n (string-length root)))
    (and (fx> (string-length loc) n)
         (string=? (substring loc 0 n) root)
         (memv (string-ref loc n) '(#\/ #\\))
         #t)))

(define (ldr-run-native-group! g ns)
  (when (eq? (vector-ref g 0) 'pending)
    (vector-set! g 0 'running)
    (guard (e (#t (vector-set! g 0 'pending) (raise e)))
      ((vector-ref g 1) ns))
    (vector-set! g 0 'done)
    (set! ldr-natives-pending (fx- ldr-natives-pending 1))))

;; Load the pending groups whose roots hold LOC, for namespace NS.
(define (ldr-natives-for-file! loc ns)
  (when (and (fx> ldr-natives-pending 0) (string? loc))
    ;; 'running counts: another thread loading the group is one this thread
    ;; has to wait for, which taking the mutex does
    (let ((hits (filter (lambda (g)
                          (and (not (eq? (vector-ref g 0) 'done))
                               (exists (lambda (r) (ldr-under-root? loc r)) (vector-ref g 2))))
                        ldr-native-groups)))
      (when (pair? hits)
        (jolt-with-mutex ldr-natives-mu
          (for-each (lambda (g) (ldr-run-native-group! g ns)) (reverse hits)))))))

;; Every pending group, for a foreign symbol nothing loaded defines (ffi.ss
;; jolt-ffi-dlsym-native): an app may bind a library a dependency ships without
;; ever requiring a namespace of that dependency. Only a defcfn's first CALL
;; gets here — the call would otherwise fail with "no entry" — never a probe
;; (ffi/find-symbol, ffi/dlsym-native), so a program that looks for an optional
;; symbol does not open, or build, every dependency's library to answer nil.
;; A group that fails here stays pending, says so when its own namespace is
;; required, and keeps its failure (slot 4) for the "no entry" error to name
;; (ldr-natives-fallback-failures); answers whether any group loaded.
;;
;; Each group gets ONE such try (slot 3): a defcfn whose symbol no library has
;; would otherwise rerun every failed group, its :build task included, on every
;; call.
(define (ldr-natives-load-all!)
  (and (fx> ldr-natives-pending 0)
       (let ((before ldr-natives-pending))
         (jolt-with-mutex ldr-natives-mu
           (for-each (lambda (g)
                       (unless (vector-ref g 3)
                         (vector-set! g 3 #t)
                         (guard (e (#t (vector-set! g 4 (ldr-native-failure-message e))))
                           (ldr-run-native-group! g jolt-nil))))
                     (reverse ldr-native-groups)))
         (fx< ldr-natives-pending before))))

(define (ldr-native-failure-message e)
  (let ((m (guard (_ (#t #f)) (jolt-throwable-message e))))
    (if (string? m) m (with-output-to-string (lambda () (display e))))))

;; The messages of the groups the fallback tried and could not load, oldest
;; first: the libraries a "no entry" for a symbol might have come from.
(define (ldr-natives-fallback-failures)
  (filter string?
          (map (lambda (g) (and (not (eq? (vector-ref g 0) 'done)) (vector-ref g 4)))
               (reverse ldr-native-groups))))

(def-var! "jolt.host" "defer-natives!"
  (lambda (roots thunk)
    (ldr-defer-natives! (map jolt-str-render-one (seq->list roots))
                        (lambda (ns) (jolt-invoke thunk ns)))
    jolt-nil))
;; The source roots whose natives have not loaded yet, for a test to ask.
(def-var! "jolt.host" "pending-native-roots"
  (lambda ()
    (make-pvec
     (list->vector
      (apply append (map (lambda (g) (if (eq? (vector-ref g 0) 'done) '() (vector-ref g 2)))
                         (reverse ldr-native-groups)))))))

;; The load itself, run by the one thread that claimed it (never concurrently for
;; a given name, and never re-entered for it on this thread).
(define (ldr-load-body name force? was-loaded?)
  ;; A compiled artifact on the roots wins over the source, like RT.load
  ;; preferring a .class to its .clj. :reload does NOT bypass it, also like the
  ;; JVM: the artifact is only offered here when it still matches the source it
  ;; was built from, so there is nothing stale for a reload to get past.
  (let* ((file (find-ns-file name))
         (art (cpath-find-artifact name)))
    (cond
      ((or art file)
       ;; a dependency's natives, before any of its code runs
       (ldr-natives-for-file! (or file art) name)
       (when (ldr-verbose?)
         (ldr-verbose-line (string-append "(clojure.core/load \"/" (ns-name->rel name) "\")")))
       ;; which file a load took — the artifact or the source — is jolt's to
       ;; report, not :verbose's (the JVM names only the resource), so it is
       ;; JOLT_TRACE_LOAD's, on stderr with the per-form trace
       (when (getenv "JOLT_TRACE_LOAD")
         (display (string-append "Loading " name " from " (or art file) "\n")
                  (current-error-port)))
       (ldr-mark-loaded! name)            ; mark before load so a cycle terminates
       (let ((saved (chez-current-ns)))
         ;; the ns restore is on the way out, not written twice on the two paths
         ;; that used to reach it — a load leaving *ns* pointing at the file it was
         ;; part way through is the kind of damage that surfaces three forms later
         ;; somewhere else, so it happens however the body exits.
         ;; Masked at its edges (jolt-wind*, locks.ss), so an interrupt cannot
         ;; skip the restore.
         ;; The load runs in a *ns* binding of its own, as Compiler.load pushes
         ;; one: the file's ns form then writes THIS frame, which pops with the
         ;; load. Writing the caller's *ns* instead (set-chez-ns! targets the
         ;; innermost binding) reached through a frame a future, a/thread or go
         ;; block CONVEYED from its parent — conveyance shares frames — so a
         ;; require on another thread moved the parent's *ns* mid-file, and the
         ;; restore below wrote back a value read before the load, clobbering any
         ;; change the parent made meanwhile (jolt-1gk). With the frame there is
         ;; nothing to restore. Before *ns* exists (the boot) the parameter is the
         ;; current ns, thread-local already, and the restore stays.
         (let ((body
                (lambda ()
                  (guard (e (else
                              (unless was-loaded? (ldr-unmark-loaded! name)) ; roll the mark back
                              (raise e)))
                    (cond
                      (art (ldr-with-compiled-ns-vars file (lambda () (load (cpath-so-file art)))))
                      ;; inside a compile, loading from source also emits the
                      ;; artifact — RT.load's COMPILE_FILES branch, which is what
                      ;; carries a compile through to the whole load closure.
                      ((cpath-compiling-dir file)
                       => (lambda (dir) (cpath-compile-load name file dir)))
                      (else (aot-load-or-compile name file force?)))))))
           (if star-ns-cell
               (dyn-with-frame (list (cons star-ns-cell (intern-ns! saved))) body)
               (jolt-wind* (lambda () #f) #f body (set-chez-ns! saved))))
         ;; the hook feeds `jolt build`, which needs the SOURCE path; an
         ;; artifact-only namespace has none to give.
         (ns-loaded-hook name (or file art))))
      ;; clojure.core.async with no overlay source and no overlay baked in: the
      ;; boot's native channel primitives make the namespace exist, but its
      ;; Clojure API (alts!, mult, pipeline, …) is the overlay. A built binary
      ;; that never included it would otherwise mark this partial namespace
      ;; loaded, and code fails far away with "No such var: async/alts!!".
      ((and (string=? name "clojure.core.async")
            (not (var-cell-lookup name "alts!!")))
       (throw-jvm (quote java.io.FileNotFoundException)
         (string-append
          "clojure.core.async's Clojure API (alts!, mult, pipeline, …) is not in"
          " this build, only its channel primitives; build with --include"
          " clojure.core.async, or add :jolt/build {:include [clojure.core.async]}"
          " to deps.edn")))
;; A :reload of a namespace that was loaded from a file under no source
      ;; root: RT.load throws here, finding nothing on the classpath. Taking the
      ;; in-memory arm below instead made the reload a silent no-op, and the
      ;; caller went on running the old definitions.
      ;; :reload-all forces every lib in its extent the same way (force? is #f
      ;; there; the extent's claimed set does the forcing).
      ((and (or force? (ldr-reload-all?)) (ldr-ns-source-of name))
       => (lambda (src) (ldr-throw-off-root-reload name src)))
      ;; No source file but the namespace exists in memory (AOT'd into a built
      ;; binary): it's already defined — mark loaded and move on.
      ((ns-has-vars? name)
       (ldr-mark-loaded! name))
      ;; Same-file namespace (inlined ns form in a Jolt file): registered via
      ;; intern-ns! in the runtime registry even if no vars bear its ns name yet.
      ((hashtable-ref ns-registry name #f)
       (ldr-mark-loaded! name))
      (else
        (let ((art (cpath-any-artifact name)))
          (throw-jvm (quote java.io.FileNotFoundException)
            (string-append "Could not locate " (ns-name->rel name)
                           ".jolt (or .clj/.cljc) on the source roots"
                           (cond
                             ((not art) "")
                             ;; a build asked for source and there is only an
                             ;; artifact — say that, rather than blame the artifact
                             ((ldr-source-only?)
                              (string-append "; only the compiled " (cpath-so-file art)
                                             " is there, and a build emits from source"))
                             (else
                               (string-append "; " (cpath-so-file art)
                                              " was compiled by a different jolt build, or"
                                              " a namespace it requires has changed — recompile it"))))))))))

;; load-file / load run a file's forms starting in the current ns, and put
;; *ns* back afterwards however the load exits: Compiler.load binds *ns* for the
;; duration, so an `ns` form in the loaded file never leaks into the caller.
(define (load-jolt-file/restoring-ns path)
  (jolt-with-ns-bound (lambda () (load-jolt-file path))))

;; load-file: load an explicit path, in the current ns.
;; The path is absolute, as Compiler.loadFile's is (File.getAbsolutePath), and is
;; the file's name too (ldr-source-name).
(define (jolt-load-file path)
  ;; load-file is Compiler.load: what a form's run throws leaves as a
  ;; CompilerException naming this path (compile-eval.ss jolt-load-run-form)
  (parameterize ((ldr-file-load-path path) (jolt-load-wrap (vector path)))
    (load-jolt-file/restoring-ns path)))

;; expand-spec: the shared prefix-list expansion (expand-libspec, ns.ss) —
;; kept under its old name for the build driver's callers.
(define (expand-spec s) (expand-libspec s))

;; --- the load step of require/use --------------------------------------------
;; ns.ss owns `require`/`use`; what it cannot own is reading a namespace off the
;; source roots, because it is loaded by runtimes that have no loader. So the
;; body is there and the two steps only a loader can take are installed here.
;;
;; ns-load-target! reads and initializes one already-expanded target. The dep is
;; recorded BEFORE the load: a target already loaded is still a dependency of
;; whoever is being compiled, and load-namespace* would dedup it away.
(set-ns-load-target!
  (lambda (target force-named?)
    (aot-record-dep! target)
    (cond
      ((and (not force-named?) (aot-loading-file)
            (aot-lazy-ns-pending? target) (aot-lazy-ns-in-loaded-libs? target))
       #t)
      ((and (not force-named?) (aot-can-defer-target? target))
       => (lambda (entry) (aot-defer-target! target entry)))
      (else
       (load-namespace* target force-named?)))))

;; :verbose writes what load-lib would have done as the forms that do it, to
;; *out* and flushed, in clojure.core's own words: a load is
;; (clojure.core/load "/clojure/walk"), and after it a libspec's
;; (clojure.core/in-ns 'user), (clojure.core/alias 's 'clojure.set) and
;; (clojure.core/refer 'clojure.set :refer '[union]).
;; Written and flushed through the host, not clojure.core's flush/print-str: a
;; var the loader dereferences by name is one a tree-shaken app can't prune
;; (dce.ss dce-runtime-core-roots), and these are only ever symbols, keywords,
;; vectors and maps, which print and print-str alike.
(define (ldr-verbose-line s)
  (jolt-write (string-append s "\n"))
  (let ((w (var-cell-deref (jolt-var "clojure.core" "*out*"))))
    (cond ((and (jhost? w) (out-port-writer? w))
           (flush-output-port (current-output-port)))
          ((if (jhost? w) (host-method-ref (jhost-tag w) "flush") (iface-method w "flush" #f))
           (record-method-dispatch w "flush" (jolt-list))))))

(define (ldr-print-str v) (jolt-pr-str v))

;; load-lib's lines for one libspec, in its order. need-ns is (or as use): only
;; then does it name the namespace it is in. The refer lists the filters in
;; select-keys' order, :exclude :only :rename :refer, each value print-str'd.
(set-ns-verbose-libspec!
  (lambda (target opts use?)
    (when (ldr-verbose?)
      (let ((opt (lambda (k) (let ((e (assoc k opts))) (and e (jolt-truthy? (cdr e)) (cdr e))))))
        (when (or (opt "as") use?)
          (ldr-verbose-line (string-append "(clojure.core/in-ns '"
                                           (chez-current-ns) ")")))
        (let ((as (opt "as")))
          (when as
            (ldr-verbose-line (string-append "(clojure.core/alias '" (ldr-print-str as)
                                             " '" target ")"))))
        (let ((as-alias (opt "as-alias")))
          (when as-alias
            (ldr-verbose-line (string-append "(clojure.core/alias '" (ldr-print-str as-alias)
                                             " '" target ")"))))
        (when (or use? (assoc "refer" opts))
          (ldr-verbose-line
            (apply string-append "(clojure.core/refer '" target
                   (append
                     (apply append
                            (map (lambda (k)
                                   (let ((e (assoc k opts)))
                                     (if e
                                         (list " :" k " '" (ldr-print-str (cdr e)))
                                         '())))
                                 '("exclude" "only" "rename" "refer")))
                     (list ")")))))))))

;; ns-with-load-opts interprets the keyword flags clojure.core's load-libs
;; collects, once for the whole call: :reload forces the NAMED libs past the
;; dedup, :reload-all forces it off for the whole load (so transitively-required
;; libs reload too), :verbose prints each load.
(set-ns-with-load-opts!
  (lambda (flags k)
    (let ((reload-all? (and (member "reload-all" flags) #t))
          ;; (or *loading-verbosely* verbose), as load-lib binds it: a require
          ;; inside a verbose load (its ns form's) reports too
          (verbose? (or (ldr-verbose?) (and (member "verbose" flags) #t))))
      (if reload-all?
          (parameterize ((ldr-reload-all? (make-hashtable string-hash string=?))
                         (ldr-verbose? verbose?))
            (k #f))
          (parameterize ((ldr-verbose? verbose?))
            (k (and (member "reload" flags) #t)))))))

;; The file is named by its absolute path as Compiler.loadFile names it,
;; File.getAbsolutePath, which puts user.dir in front and normalizes nothing:
;; "./x.clj" from /proj is /proj/./x.clj, in *file* and in :file.
(def-var! "clojure.core" "load-file"
  (lambda (p) (jolt-load-file (host-fs-path (project-relative p)))))

;; The directory of a namespace's resource path: "clojure.tools.reader-test" ->
;; "clojure/tools" (drop the last segment of ns-name->rel). "" for a top-level ns.
(define (ns-rel-dir name)
  (let* ((r (ns-name->rel name)))
    (let loop ((k (fx- (string-length r) 1)))
      (cond ((fx<? k 0) "")
            ((char=? (string-ref r k) #\/) (substring r 0 k))
            (else (loop (fx- k 1)))))))

;; load: an arg starting with "/" is a root-relative resource path ("/app/extra");
;; otherwise it is resolved against the CURRENT namespace's directory, matching
;; Clojure — (load "common_tests") from clojure.tools.reader-test loads
;; clojure/tools/common_tests.clj. Strip the leading slash / try each of
;; ldr-source-exts.
;; The classpath-relative path a load from namespace NS reads, and the file it is.
;; A build asks too, so that it compiles the file a run would have loaded.
(define (jolt-load-rel-path ns p)
  (cond
    ((and (> (string-length p) 0) (char=? (string-ref p 0) #\/))
     (substring p 1 (string-length p)))
    (else (let ((dir (ns-rel-dir ns)))
            (if (string=? dir "") p (string-append dir "/" p))))))
(define (jolt-load-target-file ns p)
  (resolve-on-roots (jolt-load-rel-path ns p)))
(define (jolt-load . paths)
  (for-each
    (lambda (p)
      (let* ((rel (jolt-load-rel-path (chez-current-ns) p))
             (f (resolve-on-roots rel)))
        ;; The namespace compiling this form expands macros from that file, so it is
        ;; a file read at compile time like any other: its content moves the AOT key.
        (when f (io-note-file-read! f))
        (if f (ldr-wrapping (lambda () (load-jolt-file/restoring-ns f)))
            (throw-jvm (quote java.io.FileNotFoundException) (string-append "Could not locate resource on source roots: " p)))))
    paths)
  jolt-nil)
(def-var! "clojure.core" "load" jolt-load)

;; --- shell primitive (jolt.host/sh, sh-out) ---------------------------------
;; `sh` runs `sh -c CMD`, inheriting stdout/stderr (so git progress shows), and
;; returns the exit code. `sh-out` captures stdout to a string (exit ignored) for
;; commands whose output we parse (git rev-parse). Used by jolt.deps for git.
;;
;; Both spawn with an EMPTY signal mask, as ProcessBuilder does (process.ss): the
;; CLI blocks SIGTERM/SIGHUP/SIGINT on the primordial thread at entry for the
;; shutdown watcher (java/concurrency.ss), a blocked mask survives fork and exec,
;; and bash — /bin/sh on macOS and several Linuxes — does not clear it. The
;; child and everything it starts would then ignore ^C and a plain `kill`.
(define (jolt-sh cmd) (jolt-with-empty-sigmask (lambda () (system cmd))))
;; The Clojure-facing sh runs where a ProcessBuilder child does: in the user's
;; directory, not the checkout bin/jolt cd'd to (#1241) — so a bb.edn string
;; task sees the project — and without JOLT_PWD, which names THIS process's
;; directory and would hand a child jolt the parent's (process.ss,
;; proc-child-env-pairs). jolt-sh itself stays as is: the runtime's own callers
;; mean the process cwd. Windows runs `system` through
;; cmd.exe and has no bin/jolt, so it is left alone.
(define (user-dir-sh-prefix)
  (let ((dir (proc-effective-dir #f)))
    (if (and dir (not (eq? (sa-os-family) 'windows))
             (not (string=? dir (current-directory))))
        (string-append "cd " (sh-quote dir) " || exit 1\nunset JOLT_PWD\n")
        "")))
(def-var! "jolt.host" "sh" (lambda (cmd) (jolt-sh (string-append (user-dir-sh-prefix) cmd))))

(define (jolt-sh-out cmd)
  (call-with-values
    (lambda () (jolt-with-empty-sigmask
                 (lambda () (sa-run-process (string-append "exec sh -c " (sh-quote cmd))
                                            (native-transcoder)))))
    (lambda (stdin stdout stderr pid)
      (close-port stdin)
      (let ((out (get-string-all stdout)))
        (close-port stdout) (close-port stderr)
        (if (eof-object? out) "" out)))))
(define (sh-quote s)   ; single-quote for the outer sh -c
  (string-append "'"
    (apply string-append
      (map (lambda (c) (if (char=? c #\') "'\\''" (string c))) (string->list s)))
    "'"))
(def-var! "jolt.host" "sh-out"
  (lambda (cmd) (jolt-sh-out (string-append (user-dir-sh-prefix) cmd))))

;; Expose source-root control + ns loading to Clojure (jolt.main / jolt.deps).
(def-var! "jolt.host" "set-source-roots!"
  (lambda (roots) (set-source-roots! (seq->list roots)) jolt-nil))
(def-var! "jolt.host" "source-roots" (lambda () (list->cseq source-roots)))
;; True for a root spelled as one of jolt's own install roots. source-roots
;; carries them as relative paths the loader resolves against jolt's home, so a
;; tool that walks the roots as directories (jolt.reload's classpath-dirs) would
;; resolve them against the working directory instead. A project's own root is
;; never spelled this way: deps.edn :paths come in as "./dir" or absolute.
(def-var! "jolt.host" "install-root?"
  (lambda (r) (and (string? r) (member r ldr-install-roots) #t)))
;; The file a namespace would load from, or nil: the same search a require
;; does, without loading. jolt.main asks before requiring an entry namespace
;; so it can say "no project here" instead of "could not locate" -- a catch
;; around the require would re-raise a propagating load error from the wrong
;; place and lose its location.
(def-var! "jolt.host" "ns-source"
  (lambda (nm)
    (let ((f (find-ns-file (if (string? nm) nm (jolt-str-render-one nm)))))
      (if f f jolt-nil))))
(def-var! "jolt.host" "load-namespace" (lambda (n) (load-namespace n) jolt-nil))
;; Drop a namespace's loaded mark from both halves of the loaded set (loaded-ns
;; and *loaded-libs*). jolt.loader's unload! calls it for each namespace it
;; unmaps, so the runtime never reports as loaded a name find-ns answers nil for:
;; a later require loads it again instead of no-op'ing (#1469).
(def-var! "jolt.host" "unmark-loaded!"
  (lambda (n) (ldr-unmark-loaded! (jolt-str-render-one n)) jolt-nil))
;; Its inverse, for a namespace loaded from source text rather than through the
;; loader — jolt.reload's load-string of a (possibly patched) file. On the JVM
;; the ns form's own expansion conjs *loaded-libs*; here a require dedups on
;; loaded-ns as well, so without the mark the next namespace that requires this
;; one loads it again from disk, over the vars the reload just kept.
(def-var! "jolt.host" "mark-loaded!"
  (lambda (n) (ldr-mark-loaded! (jolt-str-render-one n)) jolt-nil))

;; --- jolt.loader's artifact cache (#1653) -------------------------------------
;; A context-private namespace (jolt.loader) is read and evaluated by the loader
;; itself, not through load-namespace, so it never reached the AOT cache and
;; every fresh context recompiled it. These are the pieces of the cache it uses.
;; The loader owns the key — it is the one that knows which context's version of
;; each dependency the namespace compiled against — and the artifact is the same
;; captured Scheme a host namespace's is, so it relinks every var by name when it
;; loads: loaded into a context whose dependencies are installed, it links to
;; that context's cells, exactly as a fresh compile there would.

;; The directory the loader's artifacts live in, or nil when this process must
;; not cache — every condition the host's own cache path checks
;; (aot-load-or-compile). Inside the generation directory, so a runtime change
;; retires them with everything else.
(def-var! "jolt.host" "loader-cache-dir"
  (lambda ()
    (if (and (aot-cache-enabled?)
             (not (ldr-reload-all?))
             (not (ldr-program-readers?))
             (not (sa-profile-instrumenting?))
             (not (jolt-frames-instrumenting?))
             (not (ldr-source-only?))
             (aot-runtime-fingerprint)
             (aot-cache-usable?))
        (string-append (aot-cache-subdir) "/loader")
        jolt-nil)))
;; Compile-time state every private artifact shares with the host's: the data
;; readers (their fns run while the source is read) and the linkage posture.
;; clojure.test runs a program's own assert-expr methods while `is` expands
(def-var! "jolt.host" "note-user-code!" (lambda () (note-compile-input! #f) jolt-nil))
(def-var! "jolt.host" "loader-cache-salt"
  (lambda ()
    (string-append (number->string (aot-readers-digest) 16) (aot-linkage-tag)
                   (if (or hc-direct-link? hc-optimize?) "-o" ""))))
;; The content key of a source string (length + FNV-1a over its UTF-8 bytes).
(def-var! "jolt.host" "content-key"
  (lambda (s) (aot-cache-key (string->utf8 (jolt-str-render-one s)))))
;; What a HOST namespace contributes to a consumer's key: the host cache's own
;; transitive digest for a namespace on the source roots, "rt" for one the
;; runtime owns (covered by the generation), and nil for one with no source to
;; key, or one edited at a REPL since, which a consumer cannot be cached against.
(def-var! "jolt.host" "host-ns-digest"
  (lambda (n)
    (let* ((name (jolt-str-render-one n))
           (f (find-ns-file name)))
      (cond ((and f (ldr-install-file? f)) "rt")
            ((and f (not (aot-live-matches? name (let ((own (aot-own-key name))) (if own (aot-dep-list name own) '())) #t)))
             jolt-nil)
            (f (number->string (aot-ns-digest name #t) 16))
            ((hashtable-ref ldr-runtime-image-ns name #f) "rt")
            (else jolt-nil)))))
;; The digest of the files a compile read (the host's .res fold): name and
;; content of each, so an edit to one moves every key folded from it.
(def-var! "jolt.host" "files-digest"
  (lambda (paths)
    (number->string (aot-res-fold (map jolt-str-render-one (seq->list paths))) 16)))
;; Run THUNK with its compiled top-level forms teed into a capture port (the
;; per-form tee of compile-eval.ss), and answer a list of three: the captured
;; Scheme (nil when nothing was captured), the host namespaces the compile
;; required, and the files it read — the two things besides its source and its
;; loader dependencies that the artifact bakes in. With CAPTURE? false nothing
;; is teed or recorded: every private load binds that around itself, so one
;; nested in a capturing load cannot append to it.
(def-var! "jolt.host" "call-with-capture"
  (lambda (capture? thunk)
    (if (not (jolt-truthy? capture?))
        (parameterize ((jolt-aot-capture #f) (current-load-record #f))
          (jolt-invoke0 thunk)
          (jolt-list jolt-nil (jolt-list) (jolt-list)))
        (let ((cap (open-output-string)) (rec (aot-new-record)))
          (call-with-load-record rec
            (lambda ()
              (parameterize ((jolt-aot-capture cap)
                             ;; a host file loaded while this compiles tees nothing
                             (jolt-aot-capture-file #f))
                (jolt-invoke0 thunk))))
          (let ((s (get-output-string cap)))
            (jolt-list (if (fx=? 0 (string-length s)) jolt-nil s)
                       (apply jolt-list (load-record-deps rec))
                       (apply jolt-list (load-record-files rec))))))))
;; Publish CAPTURED as BASE.so (with BASE.scm beside it), the way the host cache
;; publishes: a temp file renamed into place, so a reader sees a whole artifact
;; or none. TOKEN is the
;; completion marker the artifact sets as its last act. Best effort — a failure
;; only misses again next time.
(def-var! "jolt.host" "publish-loader-artifact!"
  (lambda (base captured token)
    (let* ((base (jolt-str-render-one base))
           (scm (string-append base ".scm"))
           (so (string-append base ".so"))
           (tmp-scm (aot-temp-name scm))
           (tmp-so (aot-temp-name so)))
      (guard (e (else (aot-info (string-append "could not cache " base (ldr-condition-suffix e)))
                      (delete-file tmp-scm #f) (delete-file tmp-so #f)))
        (aot-mkdir-p (path-parent base))
        (aot-sweep-parts! (path-parent base))
        (let ((out (open-output-file tmp-scm 'replace)))
          (put-string out captured)
          (put-string out (format "\n(aot-mark-complete! ~s)\n" (jolt-str-render-one token)))
          (close-output-port out))
        (rename-replace! tmp-scm scm)
        (parameterize ((current-output-port (open-output-string)))
          (sa-compile-file scm tmp-so #f))
        (rename-replace! tmp-so so)))
    jolt-nil))
;; Load the artifact SO and answer whether it ran to its completion marker
;; TOKEN. A throw propagates: the caller tells a broken artifact from a failing
;; namespace by recompiling. The caller brackets *ns*, *file* and the compiler
;; flags exactly as for the source evaluation, so the frame is not set here.
(def-var! "jolt.host" "load-loader-artifact!"
  (lambda (so token)
    (let ((token (jolt-str-render-one token)))
      (aot-complete-reset! token)
      ;; the artifact sets each unit's line base as it replays them
      (parameterize ((current-load-record #f)
                     (jolt-aot-capture #f) (fn-forms-transient? #f))
        (with-unit-line-base-frame (load (jolt-str-render-one so))))
      (let ((ok (aot-complete? token)))
        (aot-complete-reset! token)
        (if ok #t #f)))))
;; Record a loader sidecar (a list of names) whole or not at all.
(def-var! "jolt.host" "write-loader-sidecar!"
  (lambda (path text)
    (let ((path (jolt-str-render-one path)))
      (guard (e (else #f)) (aot-mkdir-p (path-parent path)))
      (aot-write-sidecar! path (lambda (out) (put-string out (jolt-str-render-one text)))))
    jolt-nil))
;; The Clojure-facing seam for :jolt/replaces (see ldr-ns-replacements above).
;; jolt.deps collects the key and jolt.main calls this once per namespace after
;; it resolves the project, before any of the project compiles.
(def-var! "jolt.host" "replace-builtin-ns!"
  (lambda (n) (replace-builtin-ns! (jolt-str-render-one n)) jolt-nil))
(def-var! "jolt.host" "file-exists?" (lambda (p) (if (file-exists? (host-user-path p)) #t #f)))
;; …and whether it is a DIRECTORY, which file-exists? also answers #t for. A bare
;; argv token is dispatched as a file to run before a :tasks lookup (main.clj's
;; run-file-arg?), so `jolt test` in any project with a test/ dir — which is every
;; jolt library — took the file path and died decoding a directory.
(def-var! "jolt.host" "directory?" (lambda (p) (if (file-directory? (host-user-path p)) #t #f)))
;; jolt.host/getenv is defined in rt.ss, not here — the compiler image reads it
;; as it loads, which is before this file (see the comment there).

;; --- filesystem primitives (jolt.host) --------------------------------------
;; jolt.deps did its filesystem work by shelling out: `mkdir -p`, `mv`, `rm -f`,
;; `rm -rf`, `test -nt`, `find`. jolt-sh is Chez's `system`, which on Windows
;; runs the string through cmd.exe, where none of those mean what they mean on
;; POSIX — cmd's `mkdir` has no `-p` and takes a list of paths, so `mkdir -p
;; a/b` silently creates a directory literally NAMED `-p` alongside a/b, and
;; mv/rm/test/find are not commands at all. That left every Windows run
;; littering the project with a `-p` dir and `.part-` files the failed `mv`
;; never published, and the classpath cache never hit. Same failure the AOT
;; cache hit (aot-mkdir-p above); these are the native equivalents, so the
;; resolver never spawns a shell for something the filesystem API does. Only
;; git stays a subprocess — it is a real external program. Jars are read in
;; place (the jar seams below).
;;
;; A Windows path can arrive with backslashes (a %TEMP%- or %HOME%-derived one
;; does), and the separator-splitting walks below know only "/" — which Windows
;; accepts everywhere anyway. POSIX keeps the path verbatim: there a backslash
;; is an ordinary character in a filename, not a separator.
(define (host-fs-path p)
  (if (eq? (sa-os-family) 'windows)
      (list->string (map (lambda (c) (if (char=? c #\\) #\/ c)) (string->list p)))
      p))
;; A path a Clojure caller hands jolt.host, as the filesystem should see it: a
;; relative one resolves against the user's directory (JOLT_PWD), as java.io's
;; do (io.ss project-relative), not against the checkout bin/jolt cd'd to —
;; otherwise (spit "a") then (jolt.host/delete-file! "a") touched two different
;; files (#1241). When the two directories agree (a built binary sets no
;; JOLT_PWD and never cd's) the path is left as given, so nothing changes there.
(define (host-user-path p)
  (host-fs-path
    (if (string=? (jolt-user-dir) (current-directory)) p (project-relative p))))
(def-var! "jolt.host" "mkdirs!"
  (lambda (p) (if (mkdirs! (host-user-path p)) #t #f)))
;; `rm -f`: an absent path is success, not failure.
(def-var! "jolt.host" "delete-file!"
  (lambda (p)
    (let ((p (host-user-path p)))
      (if (file-exists? p #f) (if (delete-path! p) #t #f) #t))))
;; `rm -rf`, reusing the AOT cache's pruner (which does not follow symlinks).
(def-var! "jolt.host" "delete-tree!"
  (lambda (p)
    (let ((p (host-user-path p)))
      (aot-delete-tree p)
      (if (file-exists? p) #f #t))))
;; `mv` within one filesystem: rename(2), which is the atomicity the publish
;; steps (a staged cache entry, a staged git checkout) depend on — INCLUDING
;; rename(2)'s replacement of an existing destination, which Windows refuses
;; (java/io.ss rename-replace!, jolt-lang/jolt#1074).
(def-var! "jolt.host" "rename-file!"
  (lambda (from to)
    (guard (e (#t #f)) (rename-replace! (host-user-path from) (host-user-path to)) #t)))
;; last-modified in epoch milliseconds, 0 when absent — what `test -nt` compared.
(def-var! "jolt.host" "file-mtime"
  (lambda (p)
    (let ((p (host-user-path p)))
      (if (file-exists? p) (sa-file-mtime-ms p) 0))))
;; directory entries (names only), nil when p is not a directory — the pieces a
;; `find` walk is built from on the Clojure side. In the OS's order, as `find`
;; walks (io.ss os-directory-list).
(def-var! "jolt.host" "list-dir"
  (lambda (p)
    (let ((p (host-user-path p)))
      (if (file-directory? p)
          (guard (e (#t jolt-nil)) (list->cseq (os-directory-list p)))
          jolt-nil))))
;; …and whether it is a symlink, so that walk can decline to follow one, as
;; `find` does by default.
(def-var! "jolt.host" "symlink?"
  (lambda (p) (if (file-symbolic-link? (host-user-path p)) #t #f)))

;; --- jars on the roots (jolt.host) -------------------------------------------
;; What jolt.deps and jolt.loader ask about a jar: whether a file is a whole
;; archive, the names it holds, the text of one entry, and where a name resolves
;; on a root. Each reads the central directory (java/zip-file.ss); none extracts.

;; Is the file at PATH a whole zip archive — one whose END record and every
;; central-directory header read? The resolver asks this of every jar it puts
;; on the roots, so a cut download or a file that is not a jar fails resolution
;; loudly, before anything is cached, rather than failing the first require.
(def-var! "jolt.host" "zip-archive?"
  (lambda (path) (if (zipdir-for (host-fs-path path)) #t #f)))

;; The entry names of the archive at PATH, in directory order; nil when the file
;; is not a whole archive.
(def-var! "jolt.host" "zip-entry-names"
  (lambda (path)
    (let ((d (zipdir-for (host-fs-path path))))
      (if d (list->cseq (zipdir-names d)) jolt-nil))))

;; The text of the entry a jar path ("jar:file:<jar>!/<entry>") names, or nil
;; when there is no such entry.
(def-var! "jolt.host" "jar-entry-string"
  (lambda (p)
    (let ((bv (jar-path-bytes p)))
      (if bv (utf8-bytes->string bv) jolt-nil))))

;; The location NAME resolves to on ROOT — a file under a directory root, a
;; jar path into a jar root, an embedded key under an "embed:<prefix>" root —
;; or nil. jolt.loader's roots backend locates through this so a context's
;; roots may hold jars (and embedded roots) as the global roots may.
(def-var! "jolt.host" "root-file"
  (lambda (root name)
    (or (ldr-root-file (host-fs-path root) name) jolt-nil)))
;; Announce the file a resource lookup of NAME on ROOT probes, there or not, to
;; the AOT read sink, the way the host resolver announces each root it tries
;; (io.ss resolve-resource): a jolt.loader context that later finds the resource
;; at an earlier root has to miss. An embedded root is baked into the binary and
;; covered by the runtime fingerprint, so it announces nothing.
(def-var! "jolt.host" "note-resource-probe!"
  (lambda (root name)
    (let ((root (host-fs-path root)))
      (unless (ldr-embedded-root? root)
        (note-resource-candidate! (resource-candidate root name))))
    jolt-nil))

;; True when NAME is a key in the runtime's embedded-resource table — what
;; deps.edn :jolt/build {:embed [dirs]} bakes into a binary, and what a
;; jolt.loader embedded root ("embed:<prefix>", ldr-embedded-root? above)
;; resolves against. The Clojure side reads such a source through the host
;; resolver instead of opening the key as a filesystem path.
(def-var! "jolt.host" "embedded-resource?"
  (lambda (name) (if (embedded-resource-has? name) #t #f)))
(def-var! "jolt.host" "embedded-resource-names"
  (lambda () (make-pvec (list->vector (sort string<? (embedded-resource-names))))))

;; jolt version string — one source (jolt-version-string, rt.ss): the baked
;; release tag in a binary, $JOLT_VERSION under bin/jolt, else "dev".
(def-var! "jolt.host" "jolt-version" (lambda () (jolt-version-string)))
;; The identity of this exact build, for a cache of compiled code kept outside
;; jolt: the version, the runtime fingerprint the AOT cache names its
;; generations with, and the Chez release. Two builds of one dirty commit, or a
;; rebuild with other edits, share a version but not this. image-runtime-version
;; is the Chez release alone, because an image holds data only.
(def-var! "jolt.host" "build-id"
  (lambda ()
    (string-append (jolt-version-string) "-" (or (aot-runtime-fingerprint) "nofp")
                   "-" (jolt-image-runtime-version))))

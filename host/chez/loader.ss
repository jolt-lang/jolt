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

(load "host/chez/ir-cache.ss")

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
;; A project's data_readers.{jolt,clj,cljc} at a source root maps a tag symbol to a
;; qualified reader fn (e.g. {time/date time-literals.data-readers/date}). We
;; merge those into clojure.core/*data-readers* and require each reader's
;; namespace, then while loading source rewrite a registered #tag form into a
;; call (reader-fn 'inner-form) so the value is built at runtime. #inst/#uuid and
;; #"regex" stay built-in (the analyzer lowers them); only tags present in
;; *data-readers* are rewritten. data-readers-active gates the per-form walk so
;; projects without data readers (the common case) pay nothing.
(define data-readers-active #f)
;; The AOT key folds the digest of every registered reader fn's namespace (see
;; aot-readers-digest). A merge adds to the registry, so it invalidates the
;; memo — declared here, before the first merge can run.
(define aot-readers-digest-memo 'unset)
(define (data-readers-table) (var-deref "clojure.core" "*data-readers*"))
;; tag keyword (:#time/date) -> its registered reader symbol, or #f.
(define (data-reader-symbol tag)
  (and (keyword? tag)
       (let ((nm (keyword-t-name tag)))
         (and (> (string-length nm) 0) (char=? (string-ref nm 0) #\#)
              (let* ((bare (substring nm 1 (string-length nm)))
                     (slash (let loop ((i 0))
                              (cond ((>= i (string-length bare)) #f)
                                    ((char=? (string-ref bare i) #\/) i)
                                    (else (loop (+ i 1))))))
                     (sym (if slash
                              (jolt-symbol (substring bare 0 slash) (substring bare (+ slash 1) (string-length bare)))
                              (jolt-symbol #f bare)))
                     (t (data-readers-table))
                     (v (and (pmap? t) (jolt-get t sym))))
                 (and v (not (jolt-nil? v)) v))))))
;; Invoke a resolved data-reader fn at load time, letting a throw surface as an
;; ex-info naming the tag (with the reader's own error as the cause) instead of
;; silently degrading to the runtime-call fallback.
(define (ldr-invoke-reader tag-kw rfn inner)
  (guard (e (else
              (let* ((orig (jolt-unwrap-throw e))
                     (orig-msg (guard (_ (#t #f))
                                 (let ((m ((var-deref "jolt.host" "condition-message") e)))
                                   (and (string? m) m))))
                     (msg (string-append "data reader " (keyword-t-name tag-kw) " threw"
                                         (if orig-msg (string-append ": " orig-msg) ""))))
                (jolt-throw
                  (jolt-ex-info msg (jolt-hash-map (keyword #f "tag") tag-kw) orig)))))
    (jolt-invoke rfn inner)))

;; The reader FUNCTION for a *data-readers* value: a fn as-is, a var's root, or a
;; qualified symbol's var — the same three shapes the read-string path accepts
;; (reader.ss rdr-data-reader-fn). The load path took symbols only, so an entry
;; added with (alter-var-root #'*data-readers* assoc 'my/tag (fn …)) reached the
;; analyzer as (#<procedure> 'form) and died there as "unsupported form".
(define (ldr-reader-fn rdr)
  (cond
    ((procedure? rdr) rdr)
    ((var-cell? rdr) (let ((f (var-cell-root rdr))) (and (procedure? f) f)))
    ((and (symbol-t? rdr) (not (jolt-nil? (symbol-t-ns rdr))))
     (guard (e (#t #f))
       (let ((v (var-deref (symbol-t-ns rdr) (symbol-t-name rdr))))
         (and (procedure? v) v))))
    (else #f)))

;; The deferred shape, (reader-fn 'inner) evaluated at runtime. Only a SYMBOL
;; reader can be written as a call; anything else that reaches here is a table
;; entry that is not a reader at all, and saying so beats emitting a form the
;; analyzer can only report as "unsupported form".
(define (ldr-reader-call tag-kw rdr inner)
  (if (symbol-t? rdr)
      (jolt-list rdr (jolt-list (jolt-symbol #f "quote") inner))
      (jolt-throw (jolt-ex-info
                    (string-append "data reader " (keyword-t-name tag-kw) " is not a function")
                    (jolt-hash-map (keyword #f "tag") tag-kw)))))

;; change-tracking walk: rewrite registered #tag forms, keep everything else
;; (and its identity/metadata) intact. Mirrors reader.ss rdr-form->data but keeps
;; set FORMS for the compiler spine instead of building real sets.
(define (ldr-conv-each xs)
  (let loop ((xs xs) (acc '()) (changed #f))
    (if (null? xs) (values (reverse acc) changed)
        (let ((c (ldr-apply-readers (car xs))))
          (loop (cdr xs) (cons c acc) (or changed (not (eq? c (car xs)))))))))
(define (ldr-apply-readers x)
  (cond
    ((and (pmap? x) (eq? (jolt-get x rdr-kw-jolt-type) rdr-kw-jolt-tagged))
     (let ((rdr (data-reader-symbol (jolt-get x rdr-kw-tag)))
           (inner (ldr-apply-readers (jolt-get x rdr-kw-form))))
       (cond
          (rdr
           ;; Clojure applies a data reader at read time and substitutes its result
           ;; as code. A reader that returns a FORM (a list — e.g. borkdude.html's
           ;; #html expands to (->Html (str …))) must be compiled, so splice it in.
           ;; A reader NAMED BY A SYMBOL that returns a VALUE (time-literals
           ;; #time/date -> a Date) is left as a runtime call (reader-fn 'inner):
           ;; the value rebuilds at startup, which also keeps a non-serializable
           ;; constant out of an AOT build. A fn/var reader has no name to call,
           ;; so its value is spliced in. The reader runs at load time only when
           ;; it RESOLVES — a reader whose ns isn't loaded yet falls back to the
           ;; runtime call. A resolved reader that throws surfaces (the prior
           ;; catch-all guard silently downgraded every reader bug to a call).
           (let ((rfn (ldr-reader-fn rdr)))
             (if rfn
                 ;; the fn gets DATA, as the JVM's reader hands it: a set, a
                 ;; BigDecimal, a Date -- not the set-form and tagged forms the
                 ;; compiler spine keeps (the same conversion read-string's
                 ;; rdr-construct-tag gives its reader fns)
                 (let ((result (ldr-invoke-reader (jolt-get x rdr-kw-tag) rfn (rdr-form->data inner))))
                   (cond
                     ((cseq? result) result)
                     ;; a SYMBOL reader has a name to call at runtime
                     ((symbol-t? rdr) (ldr-reader-call (jolt-get x rdr-kw-tag) rdr inner))
                     ;; a fn/var reader has no name to defer to, so splice the value
                     ;; it just produced — what the read-string path does anyway
                     (else result)))
                 ;; unresolved reader (ns not loaded yet): runtime-call fallback
                 (ldr-reader-call (jolt-get x rdr-kw-tag) rdr inner))))
         ((eq? inner (jolt-get x rdr-kw-form)) x)
         (else (rdr-make-tagged (jolt-get x rdr-kw-tag) inner)))))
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
       (if changed (rdr-carry-meta x (apply jolt-list items)) x)))
    (else x)))

;; read+merge one data_readers file: a literal {tag-sym reader-sym …} map.
(define (merge-data-readers-file path)
  (let* ((src (read-file-string path)))
    (let-values (((m j) (rdr-read-form src 0 (string-length src))))
    (when (and (not (rdr-eof? m)) (pmap? m))
      (let ((cur (data-readers-table)))
        (def-dynvar! "clojure.core" "*data-readers*"
          (apply jolt-assoc (if (pmap? cur) cur empty-pmap)
                 (pmap-fold m (lambda (k v a) (cons k (cons v a))) '()))))
      (set! data-readers-active #t)
      (set! aot-readers-digest-memo 'unset)
      ;; eagerly load each reader fn's namespace so the rewritten call resolves.
      ;; Tolerant — a data_readers entry must not kill the project load — but a
      ;; failure is reported in full (ldr-warn-reader-ns-failed!), or the miss
      ;; surfaces later as an unrelated unresolved-var error at first #tag read.
      (pmap-fold m (lambda (k v a)
                     (when (and (symbol-t? v) (symbol-t-ns v) (not (jolt-nil? (symbol-t-ns v))))
                       (guard (e (#t (ldr-warn-reader-ns-failed! (symbol-t-ns v) e m)))
                         (load-namespace (symbol-t-ns v))))
                     a)
                 #f)))))

;; The warning (under JOLT_WARNINGS, rt.ss jolt-warnings?) for a data_readers
;; namespace that failed to load — everything the reader needs to act on it: which namespace, why, WHERE it failed (the throw's
;; own position, in the shape the uncaught report uses), and which tags of the
;; file now have no reader. The load's position does not outlive the warning:
;; load-jolt-file* unwinds it, so the next error in the process is not reported
;; "at" this namespace's failing form.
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
                                   (if (and (symbol-t? v) (equal? (symbol-t-ns v) ns-name))
                                       (cons (string-append "#" (jolt-pr-str k)) a)
                                       a))
                                 '()))))
      (display (string-append "jolt: warning: data-reader namespace " ns-name
                              " failed to load: " msg "\n")
               port)
      (when where (display (string-append "  at " where "\n") port))
      (unless (null? tags)
        (display (string-append "  tags " (jolt-str-join tags) " will not read\n") port)))))
(define (load-data-readers!)
  ;; one settle point for the whole scan: see aot-call-with-readers-batch
  (aot-call-with-readers-batch
   (lambda ()
    (for-each
    (lambda (root)
      ;; data_readers.{jolt,clj,cljc}, in the same precedence as a namespace's
      ;; source (ldr-source-exts below) — first one found on this root wins,
      ;; inside a jar root as on disk.
      (let ((f (ldr-root-source root "data_readers")))
        (when f (merge-data-readers-file f))))
    source-roots))))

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
      (let ((k (string-append (ldr-embedded-root-prefix root) "/" name)))
        (and (embedded-resource-has? k) k))
      (let ((d (root-jar-index root)))
        (if d
            (and (zipdir-has? d name) (make-jar-path (root-path-abs root) name))
            (let ((f (string-append root "/" name)))
              (and (file-exists? f) f))))))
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
(define ldr-file-load-path (make-thread-parameter #f))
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
;; Reads by POSITION rather than via __parse-next: a top-level form that reads as
;; nothing — a :cljs-only #? with no matching branch, a #_ discard, a trailing
;; comment — yields rdr-eof but still advances. parse-next collapses that to "no
;; more forms", which would silently drop the entire rest of the file; here we
;; skip the no-op form and continue to true end-of-string.
;; A file load binds *file* to the path and *source-path* to the bare file
;; name around its forms (the reference binds both in Compiler.load), so loaded
;; code can read its own location. It also rebinds the compiler-flag vars
;; *warn-on-reflection*, *assert* and *unchecked-math* to the values they
;; currently hold, so a file's top-level (set! *unchecked-math* …) is legal and
;; its effect ends with the file rather than leaking into the root.
;;
;; CURRENT, not root: Compiler.load pushes WARN_ON_REFLECTION.deref(), so a file
;; loaded from inside another file INHERITS the outer one's flags and only stops
;; inheriting where the outer frame ends. Binding the root reset every nested
;; load to the defaults instead — measured against the reference, an outer
;; (set! *unchecked-math* true) was invisible to load-string, load-file and
;; require alike. Cells resolve lazily — the vars' defaults load after this file.
(define ldr-file-cell #f)
(define ldr-spath-cell #f)
(define ldr-warn-cell #f)
(define ldr-assert-cell #f)
(define ldr-unchecked-cell #f)
(define ldr-allow-cells (make-hashtable string-hash string=?))
(define (ldr-file-cells-ready?)
  (unless ldr-file-cell
    (set! ldr-file-cell (var-cell-lookup "clojure.core" "*file*"))
    (set! ldr-spath-cell (var-cell-lookup "clojure.core" "*source-path*"))
    (set! ldr-warn-cell (var-cell-lookup "clojure.core" "*warn-on-reflection*"))
    (set! ldr-assert-cell (var-cell-lookup "clojure.core" "*assert*"))
    (set! ldr-unchecked-cell (var-cell-lookup "clojure.core" "*unchecked-math*")))
  (and ldr-file-cell ldr-spath-cell ldr-warn-cell ldr-assert-cell
       ldr-unchecked-cell #t))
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
(define (ldr-with-file-vars path thunk)
  (if (not (ldr-file-cells-ready?))
      (thunk)
      (dyn-with-frame
        (append
          (ldr-file-name-pairs path)
          (list (cons ldr-warn-cell (var-cell-deref ldr-warn-cell))
                (cons ldr-assert-cell (var-cell-deref ldr-assert-cell))
                (cons ldr-unchecked-cell (var-cell-deref ldr-unchecked-cell)))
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
                   (jolt-aot-tier0-tee (and (equal? path (jolt-aot-capture-file))
                                            (jolt-aot-tier0-tee)))
                   (jolt-ir-capture (and (equal? path (jolt-aot-capture-file))
                                         (jolt-ir-capture)))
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
                          (let* ((form (if data-readers-active (ldr-apply-readers form) form))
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
;; A disk-backed namespace is recompiled from source on EVERY run (load-jolt-file
;; → analyze+emit+eval per form). This cache fasls the emitted Scheme on the first
;; load of a namespace and `load`s the .so on subsequent loads, recovering most of
;; that per-run compile cost. The cache FILENAME embeds a content hash of the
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
(define (aot-cache-enabled?)
  (not (aot-env-off? "JOLT_AOT_CACHE")))   ; unset/empty → default ON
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
;; first; the third would raise.
(define (aot-bytes-hash bv)
  (let ((n (bytevector-length bv)))
    (let loop ((i 0) (h 2166136261))
      (if (fx=? i n)
          h
          (loop (fx+ i 1)
                (fxlogand (fx* (fxlogxor h (bytevector-u8-ref bv i))
                               16777619)
                          #xFFFFFFFF))))))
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
;; Check once per process whether v1 accepts writes. Consulted only on Tier-0
;; cache misses so warm hits stay zero-write; a miss on a read-only cache runs
;; on Tier-0 alone instead of emitting Scheme no one can store.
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
;; when it was compiled, and the surface each had. A dep with a missing flag that
;; appears there is assumed to have that surface still (the key stays stable
;; across the edit), and a HIT is then verified after the artifact's own
;; requires have loaded the deps: every assumed dep must now be inert with the
;; recorded surface, or the artifact was compiled against a dependency whose
;; compile-time surface has since moved (gained/lost a var, macro, record, …)
;; and is discarded and recompiled from source. So an edit to an inert namespace
;; recompiles that namespace alone; an edit that changes a compile-time surface
;; invalidates its consumers exactly as before.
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
;; The var names a namespace interns, with the private flag (a consumer's
;; reference to a private var does not compile), as one hex digest. Asked after
;; the capture load, so it is what the namespace's top levels defined.
(define (aot-ns-surface name)
  (let ((names (sort string<?
                     (fold-left (lambda (acc c)
                                  (if (var-cell-defined? c)
                                      (cons (string-append (var-cell-name c)
                                                           (if (var-private? c) " p" ""))
                                            acc)
                                      acc))
                                '() (ns-cells-list name)))))
    (number->string
      (fold-left (lambda (h n) (aot-hash-mix h (aot-content-hash n))) 19 names)
      16)))
;; A sidecar written whole or not at all: to a file of this process's own, then
;; renamed over the sidecar, so another process reading it sees the old file or
;; the new one. Writing in place ('replace deletes the file first) let a reader
;; that had just seen the file exist find it gone, and two processes compiling
;; the same namespace ended one of them with a FileNotFoundException.
(define (aot-write-sidecar! path write!)
  (let ((tmp (string-append path ".part" (number->string (get-process-id)))))
    (guard (e (else (guard (e2 (#t #f)) (delete-file tmp #f)) #f))
      (let ((out (open-output-file tmp 'replace)))
        ;; closed on a failed write too, or the .part stays open (and, on
        ;; Windows, undeletable)
        (guard (e (else (close-port out) (raise e)))
          (write! out))
        (close-port out))
      (rename-replace! tmp path))))
(define (aot-write-ct! base relevant? surface)
  (aot-write-sidecar! (aot-ct-sidecar base)
    (lambda (out) (put-string out (if relevant? "1\n" (string-append "0 " surface "\n"))))))
;; The compile-time state of a namespace, keyed by its CURRENT source hash:
;;   a string — inert: its artifact says it defines nothing a consumer's compile
;;              bakes in beyond its var names; the string is their digest
;;   relevant — it defines (or may define) macros/records/protocols/forwarded vars
;;   unknown  — no artifact for this exact source (just edited, never compiled)
;; Memoized .jirc manifest headers per namespace (vector or 'none when absent).
(define aot-jirc-hdr-memo (make-hashtable string-hash string=?))
(define (aot-jirc-primary-path obase) (string-append obase ".jirc"))
(define (aot-jirc-header name own)
  (let ((cached (hashtable-ref aot-jirc-hdr-memo name 'miss)))
    (if (not (eq? cached 'miss))
        (and (vector? cached) cached)
        (let* ((fp (aot-runtime-fingerprint))
               (hdr (and own fp
                         (jirc-read-header (aot-jirc-primary-path (aot-base-for-own name own)) fp))))
          (jolt-with-mutex ldr-tbl-mu
            (hashtable-set! aot-jirc-hdr-memo name (or hdr 'none)))
          hdr))))
(define (aot-read-deps name own obase)
  (let ((hdr (aot-jirc-header name own)))
    (if (and hdr (fx=? (jirc-manifest-kind hdr) 1))
        (jirc-manifest-deps hdr)
        (aot-read-dep-list (aot-dep-sidecar obase)))))
(define (aot-read-res name own obase)
  (let ((hdr (aot-jirc-header name own))
        (rctx (aot-res-ctx name)))
    (if (and hdr (fx=? (jirc-manifest-kind hdr) 1) (eqv? (jirc-manifest-res-ctx hdr) rctx))
        (jirc-manifest-res hdr)
        (aot-read-dep-list (aot-res-sidecar obase rctx)))))

(define aot-ct-state-memo (make-hashtable string-hash string=?))
(define (aot-ct-state name)
  (let ((cached (hashtable-ref aot-ct-state-memo name 'miss)))
    (if (not (eq? cached 'miss))
        cached
        (let* ((own (aot-own-key name))
               (hdr (and own (aot-jirc-header name own)))
               (v (cond
                    ((not own) 'unknown)
                    ((and hdr (fx=? (jirc-manifest-kind hdr) 1))
                     (jirc-manifest-ct-state hdr))
                    (else
                     (let ((p (aot-ct-sidecar (aot-base-for-own name own))))
                       ;; gone between the check and the read (another
                       ;; process's cache upkeep): as if never written
                       (if (not (file-exists? p))
                           'unknown
                           (let ((s (guard (e (else "")) (read-file-string p))))
                             (cond
                               ((and (fx>? (string-length s) 0)
                                     (char=? #\1 (string-ref s 0)))
                                'relevant)
                               ((aot-ct-inert-surface s))
                               (else 'unknown)))))))))
          (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-ct-state-memo name v))
          v))))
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
;; it folded ("<dep> <surface>" lines), recorded for the next run (when their
;; flag may be missing again). Named by the namespace's own hash, like the other
;; sidecars.
(define (aot-cti-sidecar base) (string-append base ".cti"))
(define (aot-write-cti! base pairs)
  (aot-write-sidecar! (aot-cti-sidecar base)
    (lambda (out)
      (for-each (lambda (pr)
                  (put-string out (car pr)) (put-string out " ")
                  (put-string out (cdr pr)) (put-string out "\n"))
                (sort (lambda (a b) (string<? (car a) (car b))) pairs)))))
;; The recorded .cti as an alist dep → surface.
(define (aot-read-cti-sidecar obase)
  (fold-right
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
    '()
    (aot-read-dep-list (aot-cti-sidecar obase))))
(define aot-assumed-memo (make-hashtable string-hash string=?))
(define (aot-assumed-inert name own)
  (or (hashtable-ref aot-assumed-memo name #f)
      (let* ((hdr (aot-jirc-header name own))
             (v (if (and hdr (fx=? (jirc-manifest-kind hdr) 1))
                    (jirc-manifest-cti hdr)
                    (aot-read-cti-sidecar (aot-base-for-own name own)))))
        (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-assumed-memo name v))
        v)))
;; The surface DEP contributes to a key computed with ASSUMED (the recorded
;; alist of the namespace being keyed) in force, or #f when it contributes its
;; whole digest.
(define (aot-dep-surface dep assumed)
  (and (aot-narrow?)
       (let ((st (aot-ct-state dep)))
         (cond ((string? st) st)
               ((eq? st 'relevant) #f)
               (else (let ((a (assoc dep assumed))) (and a (cdr a))))))))
;; The digest a consumer folds for one dependency. An inert dependency
;; contributes its surface; everything else keeps its whole compiled contribution.
(define (aot-dep-contribution dep assumed)
  (let ((sf (aot-dep-surface dep assumed)))
    (if sf
        (aot-hash-mix 17 (aot-content-hash sf))
        (aot-ns-digest dep))))
;; After a HIT, the artifact's own requires have loaded its deps: every dep the
;; key ASSUMED (dep . surface) must now read inert with that same surface, or the
;; artifact predates a change to that dep's compile-time surface. 'unknown still
;; means the dep never loaded — equally untrustworthy.
(define (aot-assumptions-hold? assumed-now)
  (let loop ((ds assumed-now))
    (cond ((null? ds) #t)
          ((equal? (aot-ct-state (caar ds)) (cdar ds)) (loop (cdr ds)))
          (else #f))))

;; --- compiling the fasl off the startup path ----------------------------------
;; On a miss the namespace has ALREADY been analyzed, emitted and evaluated in
;; this process; the .scm → .so compile exists only for FUTURE runs. Compiling it
;; inline blocks the run that missed — 10.3s of a 24s edit run on kmet's 65-file
;; cascade. Each miss is instead handed to one background worker — a detached
;; child of this executable reading job lines from a manifest as the parent
;; appends them — started on the first miss of the process and exited once the
;; parent is gone and its jobs are done. JOLT_AOT_ASYNC=0 opts back
;; into the in-process compile. Any failure — no executable to name, a non-jolt
;; executable (source mode's bin/jolt runs a plain Chez), an unwritable manifest,
;; a host with no POSIX spawn — falls back to compiling here, so a run
;; never depends on the worker's machinery.
;;
;; Nothing waits on the worker: a program that exits first leaves it compiling
;; the cache it will read next time. A job a worker could not compile (or a
;; worker killed mid-job) only misses again next run; the parent never tracks
;; completion, so there is no protocol to get wrong.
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
;; #t only in a built jolt/app binary. Its launcher (build-jolt.ss
;; jb-emit-launcher) sets jolt-standalone-binary before dispatching; source mode —
;; bin/jolt runs a plain Chez — leaves it #f, so there is no jolt to spawn and
;; the compile happens in-process. No probe is needed to tell them apart, and a
;; launcher that cannot spawn itself (exec denied, binary moved) still falls
;; back: aot-worker-start! reports #f and the caller compiles here.
(define jolt-standalone-binary #f)
(define (aot-worker-capable? exe)
  (and jolt-standalone-binary (string? exe) #t))
;; Every platform: the worker is spawned directly and watched by pid
;; (spawn.ss), and where aot-self-exe cannot name the
;; binary no worker starts and the caller compiles in process.
;; Set for the life of a `jolt --aot-worker` process (aot-compile-worker): what
;; it publishes it compiles itself, since it IS the worker.
(define aot-in-worker #f)
(define (aot-async?)
  (and (not aot-in-worker)
       (not (aot-env-off? "JOLT_AOT_ASYNC"))
       (not (ldr-build-aot-cache?))))
;; #(manifest out-port process owner-lock) once started
(define aot-worker-state (vector #f #f #f #f))
;; aot-jobs-<pid>-<nonce>.edn: the pid says whose it is, and the nonce keeps two
;; runs that were handed the same pid (reuse, or Wine, which gives every
;; top-level process the same one) from sharing a manifest.
(define (aot-manifest-name dir)
  (string-append dir "/aot-jobs-" (number->string (get-process-id))
                 "-" (number->string (sa-epoch-ms) 36)
                 "-" (number->string (random 1679616) 36) ".edn"))
;; Each side of a manifest says it is alive by holding a lock beside it
;; (spawn.ss jolt-lock-hold!): the parent on <mf>.plock for its whole life, the
;; worker on <mf>.wlock. The OS drops a lock when its holder dies, however it
;; dies, so neither the worker's watch of its parent nor a later run's sweep
;; depends on a pid that may have been reused.
(define (aot-owner-lock mf) (string-append mf ".plock"))
(define (aot-worker-lock mf) (string-append mf ".wlock"))
;; A start that fails is not retried: what stops it (no executable to name, a
;; spawn the OS refuses, an unwritable cache) holds for the rest of the run, and
;; each attempt sweeps the cache directory.
(define aot-worker-failed? #f)
(define (aot-worker-start!)
  (and (not aot-worker-failed?)
       (or (aot-worker-start*!)
           (begin (set! aot-worker-failed? #t) #f))))
(define (aot-worker-start*!)
  (let ((exe (aot-self-exe)))
    (and exe (aot-worker-capable? exe)
         (let* ((dir (aot-cache-subdir))
                (mf (aot-manifest-name dir))
                (out (begin
                       ;; the generation's v1 directory exists once a namespace
                       ;; entry has been written into it, not before: a first
                       ;; job from the per-form cache found no directory to
                       ;; open its manifest in
                       (guard (e (else #f)) (aot-mkdir-p dir))
                       (aot-sweep-dead-workers! dir)
                       (vector-set! aot-worker-state 3 (jolt-lock-hold! (aot-owner-lock mf)))
                       (guard (e (else #f)) (open-output-file mf 'replace)))))
           (and out
                (or (aot-worker-spawn! exe mf out)
                    (begin (close-port out)
                           (let ((tok (vector-ref aot-worker-state 3)))
                             (when tok (jolt-lock-release! tok))
                             (vector-set! aot-worker-state 3 #f))
                           (aot-worker-cleanup! mf #f)
                           #f)))))))
(define (aot-worker-spawn! exe mf out)
  ;; never waited on: it outlives this process, finishing the jobs written
  ;; before the exit (aot-compile-worker watches the pid for that). Detached, so
  ;; a ^C that ends this run leaves it to finish and clean up.
  (let ((p (jolt-spawn-detached-worker (list exe "--aot-worker" mf) (string-append mf ".log"))))
    (and p
         (begin
           ;; the manifest's first line names the worker, for the sweep of a
           ;; later run (aot-sweep-dead-workers!); not a job, so the worker skips it
           (let ((pid (jolt-worker-pid p)))
             (when pid
               (guard (e (else #f))
                 (write (list 'worker pid) out)
                 (newline out)
                 (flush-output-port out))))
           (vector-set! aot-worker-state 0 mf)
           (vector-set! aot-worker-state 1 out)
           (vector-set! aot-worker-state 2 p)
           #t))))
;; #t when a worker owns the job, #f when the caller must compile it here.
;; A job is one manifest line: (SCM-FILE SO-FILE) for a namespace, (jirc-so ...)
;; for a namespace to take from its IR cache entry to a fasl (below), or a form
;; job of the per-form compile cache (formc-job, at the end of this file).
(define (aot-enqueue-job! job)
  (and (aot-async?)
       (or (vector-ref aot-worker-state 1) (aot-worker-start!))
       (let ((out (vector-ref aot-worker-state 1)))
         (and out
              (guard (e (else #f))
                (write job out)
                (newline out)
                (flush-output-port out)
                #t)))))
(define (aot-enqueue-compile! scm so) (aot-enqueue-job! (list scm so)))
(define (aot-run-job! job)
  (cond ((formc-job? job) (formc-run-job! job))
        ((aot-jirc-so-job? job) (aot-run-jirc-so-job! job))
        (else (aot-run-file-job! job))))

;; --- from an IR cache entry to a fasl, in the worker --------------------------
;; A .jirc hit replays analyzed IR on Tier-0: no read, analysis or expansion, but
;; interpreted until a fn tiers up, where a .so hit loads native code. A second
;; run under a key is the one the legacy path pays the Scheme emit on (#2167);
;; here that run hits its .jirc and hands the emit to the worker instead. The
;; worker is told what the parent resolved against (cwd, roots, replaced
;; namespaces, class providers, compile settings), checks that the data readers
;; and the source are still the ones the parent keyed, and requires the
;; namespace: with no .so, each namespace that load reaches hits its .jirc, and
;; in a worker the replay also emits each unit's Scheme (aot-replay-ir-units!)
;; and publishes the .scm and .so the legacy path would have. The next run finds
;; the .so first.
;;
;; The worker RUNS the namespace's top-level forms to do this, as the replay
;; that feeds the emit: a form's emit reads what the forms above it defined.
;; Its standard output is dropped. A namespace it cannot take there (it raises,
;; or its key comes out different) gets <base>.nobg and stays on its .jirc.
;; JOLT_AOT_IR_UPGRADE=0 keeps every namespace on its .jirc.
;;
;; Every hit before the .so lands would queue the namespace again, and a run
;; started while an earlier run's worker is still emitting would start a second
;; worker on the same work. So queueing leaves <base>.up, which the worker
;; removes when it is done with the namespace either way, and a hit that finds a
;; recent one queues nothing. One older than aot-upgrade-claim-seconds was left
;; by a worker that died, and is taken over.
(define aot-upgrade-claim-seconds 600)
(define (aot-upgrade-marker base) (string-append base ".up"))
(define (aot-upgrade-claimed? base)
  (let ((m (aot-upgrade-marker base)))
    (and (file-exists? m)
         (guard (e (else #f))
           (< (- (div (sa-epoch-ms) 1000) (aot-file-seconds m)) aot-upgrade-claim-seconds)))))
(define (aot-upgrade-claim! base)
  (guard (e (else #f))
    (close-output-port (open-output-file (aot-upgrade-marker base) 'replace))))
(define (aot-upgrade-release! base)
  (guard (e (else #f)) (delete-file (aot-upgrade-marker base) #f)))
(define (aot-nobg-marker base) (string-append base ".nobg"))
(define (aot-mark-nobg! base)
  (guard (e (else #f))
    (let ((marker (aot-nobg-marker base)))
      (aot-mkdir-p (path-parent marker))
      (close-output-port (open-output-file marker 'replace)))))
;; The compiler flags a namespace's forms can be compiled under are read from
;; vars the worker does not have the parent's bindings of.
(define (aot-default-compile-flags?)
  (and (not (jolt-truthy? (guard (e (#t #f)) (var-deref "clojure.core" "*unchecked-math*"))))
       (jolt-truthy? (guard (e (#t #t)) (var-deref "clojure.core" "*assert*")))
       (not (jolt-truthy? (guard (e (#t #f)) (var-deref "clojure.core" "*warn-on-reflection*"))))
       (let ((opts (guard (e (#t jolt-nil)) (var-deref "clojure.core" "*compiler-options*"))))
         (or (jolt-nil? opts) (and (pmap? opts) (fx=? (pmap-count opts) 0))))))
(define (aot-jirc-upgrade? base)
  (and (not aot-in-worker)
       (not (aot-env-off? "JOLT_AOT_IR_UPGRADE"))
       (aot-async?)
       (aot-worker-capable? (aot-self-exe))
       (aot-cache-writable?)
       (not (file-exists? (aot-nobg-marker base)))
       (not (aot-upgrade-claimed? base))
       (aot-default-compile-flags?)))
(define (aot-worker-providers)
  (let ((ps (jolt-with-mutex lib-claims-mu lib-class-providers)))
    (fold-right
      (lambda (p acc)
        (if (lib-core-provider? p)
            acc
            (cons (list (vector-ref p 0)
                        (let ((coord (vector-ref p 1)))
                          (and coord (jolt-str-render-one coord)))
                        (vector-ref p 2))
                  acc)))
      '() ps)))
;; (jirc-so NAME FILE OWN BASE READERS-DIGEST CWD ROOTS REPLACEMENTS PROVIDERS SETTINGS)
(define (aot-jirc-so-job? x)
  (and (pair? x) (eq? (car x) 'jirc-so) (list? x) (fx=? (length x) 11)
       (string? (list-ref x 1))
       (string? (list-ref x 2))
       (string? (list-ref x 3))
       (string? (list-ref x 4))
       (integer? (list-ref x 5))
       (string? (list-ref x 6))
       (list? (list-ref x 7))
       (list? (list-ref x 8))
       (list? (list-ref x 9))
       (list? (list-ref x 10))))
(define (aot-enqueue-jirc-so! name file own base)
  (when (and (aot-jirc-upgrade? base)
             (aot-enqueue-job!
               (list 'jirc-so name file own base (aot-readers-digest)
                     (current-directory) (get-source-roots) ldr-ns-replacements
                     (aot-worker-providers) (sa-compile-settings))))
    (aot-upgrade-claim! base)
    (aot-info (string-append "queued-ir " name))))
;; #(cwd roots replacements providers) as last set up in this worker: every job
;; of one parent names the same ones.
(define aot-worker-env (vector #f #f #f #f))
(define (aot-worker-configure! cwd roots replacements providers)
  (unless (equal? cwd (vector-ref aot-worker-env 0))
    (current-directory cwd)
    (vector-set! aot-worker-env 0 cwd))
  (unless (equal? replacements (vector-ref aot-worker-env 2))
    (for-each replace-builtin-ns! replacements)
    (vector-set! aot-worker-env 2 replacements))
  (unless (equal? providers (vector-ref aot-worker-env 3))
    (for-each (lambda (p) (register-class-provider! (car p) (cadr p) (caddr p)))
              providers)
    (vector-set! aot-worker-env 3 providers))
  (unless (equal? roots (vector-ref aot-worker-env 1))
    (set-source-roots! roots)
    (vector-set! aot-worker-env 1 roots)))
(define (aot-run-jirc-so-job! job)
  (let* ((name (list-ref job 1))
         (own (list-ref job 3))
         (base (list-ref job 4))
         (so (string-append base ".so")))
    (unless (file-exists? so)
      (guard (e (else (aot-info (string-append "ir upgrade failed for " name (ldr-condition-suffix e)))
                      (aot-mark-nobg! base)))
        (parameterize ((current-output-port (open-output-string)))
          (sa-call-with-compile-settings (list-ref job 10)
            (lambda ()
              (aot-worker-configure! (list-ref job 6) (list-ref job 7)
                                     (list-ref job 8) (list-ref job 9))
              (cond
                ((not (= (aot-readers-digest) (list-ref job 5)))
                 (aot-info (string-append "ir upgrade: readers moved for " name))
                 (aot-mark-nobg! base))
                ;; edited since the parent keyed it: the next run misses anyway
                ((not (equal? (aot-own-key name) own))
                 (aot-info (string-append "ir upgrade: source moved for " name)))
                (else
                 (load-namespace name)
                 (unless (file-exists? so)
                   (aot-info (string-append "ir upgrade: no fasl for " name))
                   (aot-mark-nobg! base))))))))
      (aot-upgrade-release! base))))
(define (aot-run-file-job! job)
  (let* ((scm (car job))
         (so (cadr job))
         (tmp (string-append so ".part" (number->string (get-process-id)))))
    (guard (e (else (when (jolt-warnings?)
                      (display (string-append "jolt: aot worker: compile failed for " scm "\n")
                               (current-error-port)))
                    (guard (e2 (#t #f)) (delete-file tmp #f))))
      (parameterize ((current-output-port (open-output-string)))
        (sa-compile-file scm tmp #f))
      (rename-replace! tmp so))))
;; One manifest line -> its job, or #f for the worker line and anything unreadable.
(define (aot-manifest-line->job line)
  (guard (e (#t #f))
    (let ((x (read (open-input-string line))))
      (and (pair? x)
           (or (formc-job? x)
               (aot-jirc-so-job? x)
               (and (string? (car x)) (pair? (cdr x)) (string? (cadr x))))
           x))))
(define (aot-manifest-jobs manifest)
  (if (not (file-exists? manifest))
      '()
      (let loop ((lines (bld-string-lines-like (read-file-string manifest))) (acc '()))
        (if (null? lines)
            (reverse acc)
            (let ((job (aot-manifest-line->job (car lines))))
              (loop (cdr lines) (if job (cons job acc) acc)))))))
;; A reader of the jobs appended to MANIFEST since its last call: -> a list,
;; empty when nothing new. It keeps the byte offset it has consumed and takes
;; only whole lines, so a line the parent is still writing waits for the next
;; call. Reading the whole manifest per job made the worker quadratic in its job
;; count, which a per-form cache job stream (hundreds per reload) exposed.
(define (aot-manifest-tail manifest)
  (let ((off 0))
    (lambda ()
      (let ((bv (guard (e (#t #f))
                  (call-with-port (open-file-input-port manifest)
                    (lambda (in)
                      (set-port-position! in off)
                      (get-bytevector-all in))))))
        (if (not (bytevector? bv))
            '()
            (let find ((i (fx- (bytevector-length bv) 1)))
              (cond
                ((fx<? i 0) '())
                ((not (fx=? (bytevector-u8-ref bv i) 10)) (find (fx- i 1)))
                (else
                 (let ((whole (make-bytevector (fx+ i 1))))
                   (bytevector-copy! bv 0 whole 0 (fx+ i 1))
                   (set! off (+ off i 1))
                   (let loop ((lines (bld-string-lines-like (utf8->string whole))) (acc '()))
                     (if (null? lines)
                         (reverse acc)
                         (let ((job (aot-manifest-line->job (car lines))))
                           (loop (cdr lines) (if job (cons job acc) acc))))))))))))))
;; Entry for `jolt --aot-worker MANIFEST`: compile every job as it appears and
;; exit once the parent is gone and every job it wrote is done. The worker does
;; NOT exit on idleness while the parent lives: the parent keeps one open port to
;; its manifest for its whole life and never starts a second worker, so a job
;; appended after an idle exit would be lost, and with it the cache for every
;; namespace a long-running program requires late. An idle worker polls from
;; 50ms backing off to ~1s, so it costs one small read a second.
;;
;; The parent's pid is in the manifest's name (aot-jobs-<pid>-<nonce>.edn, or
;; aot-jobs-<pid>.edn from before the nonce) -- it wrote that file, and it is the
;; one that keeps appending to it. -> the pid, or #f for any other name.
(define (aot-manifest-owner manifest)
  (guard (e (else #f))
    (let* ((base (path-last manifest))
           (pre "aot-jobs-") (suf ".edn")
           (n (string-length base)) (pn (string-length pre)) (sn (string-length suf)))
      (and (fx>? n (fx+ pn sn))
           (string=? pre (substring base 0 pn))
           (string=? suf (substring base (fx- n sn) n))
           (let* ((mid (substring base pn (fx- n sn)))
                  (dash (let scan ((i 0))
                          (cond ((fx=? i (string-length mid)) i)
                                ((char=? (string-ref mid i) #\-) i)
                                (else (scan (fx+ i 1))))))
                  (pid (string->number (substring mid 0 dash))))
             (and (fixnum? pid) (fx>? pid 0) pid))))))
(define (aot-proc-alive? pid) (jolt-pid-alive? pid))
;; Is the process behind LOCK (held by it for its whole life) still running?
;; The lock answers when the host can say. Otherwise PID, if there is one, is
;; probed, with the pid-reuse risk that carries; with neither, #f.
(define (aot-lock-alive? lock pid)
  (case (jolt-lock-state lock)
    ((held) #t)
    ((free) #f)
    (else (and pid (aot-proc-alive? pid) #t))))
;; Everything a run's manifest has beside it goes with the worker: each run that
;; missed has its own set, and nothing else reads them once the parent is gone.
;; WORKER-LOCK is the worker's own token, released first so its lock file can go
;; (Windows refuses to delete a file held open). A non-empty log stays, for
;; whoever wants to read what went wrong.
(define (aot-worker-cleanup! manifest worker-lock)
  (when worker-lock (jolt-lock-release! worker-lock))
  (for-each (lambda (f) (guard (e (else #f)) (delete-file f #f)))
            (list manifest (aot-owner-lock manifest) (aot-worker-lock manifest)))
  (let ((log (string-append manifest ".log")))
    (guard (e (else #f))
      (when (and (file-exists? log) (fx=? 0 (string-length (read-file-string log))))
        (delete-file log #f)))))
;; The worker's pid, from the (worker PID) line its parent wrote first, or #f.
(define (aot-manifest-worker manifest)
  (guard (e (else #f))
    (let* ((ip (open-input-file manifest))
           (x (guard (e (else #f)) (read ip))))
      (close-port ip)
      (and (pair? x) (eq? (car x) 'worker) (pair? (cdr x)) (fixnum? (cadr x)) (cadr x)))))
;; Only the worker cleans up after a run, so a worker that died before it could
;; (killed with its process group, kill -9, a crash, a reboot) left its manifest,
;; its log, its locks and the partial fasl of the job it was on in the cache for
;; good. A run that starts a worker first removes what such workers left: every
;; manifest whose parent AND worker are gone, with the <so>.part<worker> of each
;; of its jobs. The locks say who is gone (aot-lock-alive?). A worker that never
;; took its lock (it died starting, or the host has no locks) is asked by the pid
;; on the manifest's first line, and a manifest without one (its parent died
;; between the spawn and the write) is only removed once it is an hour old.
(define aot-headerless-manifest-grace-seconds 3600)
(define (aot-sweep-dead-workers! dir)
  (guard (e (else #f))
    (let ((now (div (sa-epoch-ms) 1000)))
      (for-each
        (lambda (name)
          (let* ((mf (string-append dir "/" name))
                 (owner (aot-manifest-owner mf)))
            (when (and owner
                       (not (equal? mf (vector-ref aot-worker-state 0)))
                       (not (aot-lock-alive? (aot-owner-lock mf) owner)))
              (let ((w (aot-manifest-worker mf)))
                (when (case (jolt-lock-state (aot-worker-lock mf))
                        ((held) #f)
                        ((free) #t)
                        (else (if w
                                  (not (aot-proc-alive? w))
                                  (> (- now (aot-file-seconds mf)) aot-headerless-manifest-grace-seconds))))
                  (when w
                    (for-each (lambda (job)
                                (guard (e (else #f))
                                  (let ((ws (number->string w)))
                                    (cond
                                      ((aot-jirc-so-job? job)
                                       (let ((base (list-ref job 4)))
                                         (delete-file (string-append base ".tmp" ws ".scm") #f)
                                         (delete-file (string-append base ".tmp" ws ".so") #f)))
                                      ((string? (cadr job))
                                       (delete-file (string-append (cadr job) ".part" ws) #f))))))
                              (aot-manifest-jobs mf)))
                  (aot-worker-cleanup! mf #f))))))
        (directory-list dir)))))
;; The worker runs at a lower priority (nice 10): it fills a cache for a later
;; load, and on a busy machine every cycle it takes at the default priority
;; came out of the program it is compiling for. POSIX only; elsewhere it keeps
;; the priority it was started with.
(define (aot-worker-lower-priority!)
  (guard (e (else #f))
    (when (memq (sa-os-family) '(macos linux))
      (let ((f (jolt-foreign-proc-safe "setpriority" '(int unsigned int) 'int)))
        ;; PRIO_PROCESS is 0 on both; who 0 is this process
        (when f (f 0 0 10))))))
(define (aot-compile-worker manifest)
  (aot-worker-lower-priority!)
  (set! aot-in-worker #t)
  ;; nothing here runs long enough to earn a tier-up, and without one Tier-0
  ;; keeps no fn's source
  (let ((disable-tierup! (sa-baked-global 't0-disable-tierup!)))
    (when (procedure? disable-tierup!) (disable-tierup!)))
  (let ((owner (aot-manifest-owner manifest))
        (lock (jolt-lock-hold! (aot-worker-lock manifest))))
    (define next-jobs (aot-manifest-tail manifest))
    (let loop ((pending '()) (idle 0))
      (let ((jobs (if (null? pending) (next-jobs) pending)))
        (cond
          ((pair? jobs)
           (aot-run-job! (car jobs))
           (loop (cdr jobs) 0))
          ;; the parent is gone: no job can arrive after it, but one may have
          ;; landed between the read above and this check, so read once more
          ((and owner (not (aot-lock-alive? (aot-owner-lock manifest) owner)))
           (for-each aot-run-job! (next-jobs))
           (aot-worker-cleanup! manifest lock))
          ;; no owner to watch (a manifest not named by a pid): the old idle
          ;; window, ~10s at the capped poll
          ((and (not owner) (fx>=? idle 20))
           (when lock (jolt-lock-release! lock))
           (guard (e (else #f)) (delete-file (aot-worker-lock manifest) #f)))
          ;; make-time is (type NANOSECONDS seconds). The reversed reading slept
          ;; for a year and a half — and with it the whole async cache, since a
          ;; worker that never wakes never sees the jobs appended after its first
          ;; look at the manifest.
          ;; The nanosecond field must stay below 1e9, so the 1s cap is 950ms.
          (else (sleep (make-time 'time-duration (fxmin 950000000 (fx* 50000000 (fx+ idle 1))) 0))
                (loop '() (fx+ idle 1))))))))
(def-var! "jolt.host" "aot-compile-worker"
  (lambda (manifest) (aot-compile-worker (jolt-str-render-one manifest)) jolt-nil))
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
(define aot-dep-sink (make-thread-parameter #f))
(define (aot-new-dep-sink) (vector '()))
;; Called from the require/use load step for every target, whether or not the
;; target was already loaded — a dedup'd require is still a dependency.
(define (aot-record-dep! name)
  (let ((sink (aot-dep-sink)))
    (when (and (vector? sink) (not (member name (vector-ref sink 0))))
      (vector-set! sink 0 (cons name (vector-ref sink 0))))))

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
;; io-file-read-sink is bound around the capture load and every user-facing read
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

;; --- release jars, keyed by stat ----------------------------------------------
;; A Maven release artifact is never republished under the same path, so what
;; its entries hash to is fixed once read. jolt.deps names those roots
;; (add-immutable-roots!), and for an entry of one the (length . hash) is kept on
;; disk per jar and modification time — a warm start then stats the jar and
;; reads none of it, where it otherwise inflated and hashed every source of the
;; closure only to learn that nothing changed. A jar rewritten in place (a
;; repaired download) has a new mtime and a new store. Everything else — a
;; SNAPSHOT, a :local/root jar, a directory — keeps full content hashing.
(define ldr-immutable-roots (make-hashtable string-hash string=?))
(def-var! "jolt.host" "add-immutable-roots!"
  (lambda (roots)
    (jolt-with-mutex ldr-tbl-mu
      (for-each (lambda (r) (when (string? r) (hashtable-set! ldr-immutable-roots r #t)))
                (seq->list roots)))
    jolt-nil))
;; FILE's jar and entry when FILE is an entry of a release jar, else #f.
(define (aot-release-entry file)
  (let ((parts (jar-path-split file)))
    (and parts
         (let ((jar (file-url->path (car parts))))
           (and (hashtable-ref ldr-immutable-roots jar #f)
                (cons jar (uri-decode-lenient (cdr parts))))))))
;; jar -> #(stamp table), the table entry -> (length . hash)
(define aot-release-stores (make-hashtable string-hash string=?))
(define (aot-release-store-path jar stamp)
  (string-append (aot-cache-subdir) "/jars/" (aot-cache-sanitize jar)
                 "-" (number->string stamp 16) ".keys"))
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
(define (aot-index-of s c from)
  (let loop ((i from))
    (cond ((fx>=? i (string-length s)) #f)
          ((char=? (string-ref s i) c) i)
          (else (loop (fx+ i 1))))))
(define (aot-release-store jar stamp)
  (let ((st (hashtable-ref aot-release-stores jar #f)))
    (if (and st (eqv? (vector-ref st 0) stamp))
        (vector-ref st 1)
        (let ((tbl (aot-release-store-read (aot-release-store-path jar stamp))))
          (jolt-with-mutex ldr-tbl-mu
            (hashtable-set! aot-release-stores jar (vector stamp tbl)))
          tbl))))
(define (aot-release-entry-lookup file stamp)
  (and (fixnum? stamp)
       (let ((je (aot-release-entry file)))
         (and je (hashtable-ref (aot-release-store (car je) stamp) (cdr je) #f)))))
;; Remember an entry read from a release jar, and rewrite the jar's store (temp +
;; rename, so a concurrent reader sees the old store or the new one). Best
;; effort: a store that can't be written only means reading the entry again.
(define (aot-release-entry-record! file stamp lh)
  (when (fixnum? stamp)
    (let ((je (aot-release-entry file)))
      (when je
        (let ((tbl (aot-release-store (car je) stamp))
              (path (aot-release-store-path (car je) stamp)))
          (jolt-with-mutex ldr-tbl-mu
            (hashtable-set! tbl (cdr je) lh)
            (guard (e (else #f))
              (aot-mkdir-p (path-parent path))
              (let* ((tmp (string-append path ".tmp" (number->string (get-process-id))))
                     (out (open-output-file tmp 'replace)))
                (let-values (((ks vs) (hashtable-entries tbl)))
                  (vector-for-each
                    (lambda (k v)
                      (put-string out (number->string (car v) 16)) (put-string out " ")
                      (put-string out (number->string (cdr v) 16)) (put-string out " ")
                      (put-string out k) (put-string out "\n"))
                    ks vs))
                (close-port out)
                (rename-replace! tmp path)))))))))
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
  (or (hashtable-ref aot-res-digest-memo name #f)
      (let ((d (aot-res-fold (aot-read-res name own (aot-base-for-own name own)))))
        (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-res-digest-memo name d))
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
  (hashtable-clear! aot-jirc-hdr-memo)
  (hashtable-clear! aot-dep-digest-memo)
  (hashtable-clear! aot-res-digest-memo)
  (hashtable-clear! aot-ct-state-memo)
  (hashtable-clear! aot-assumed-memo)
  (unless (eq? aot-readers-digest-memo 'computing)
    (set! aot-readers-digest-memo 'unset)))
(define (aot-own-key name)
  (let ((m (hashtable-ref aot-own-key-memo name #f)))
    (if m
        (vector-ref m 0)
        (let ((f (aot-cacheable-file name)))
          (and f (let-values (((k bv stamp) (aot-read-own-key name f)))
                   (aot-remember-own-key! name k f stamp)
                   k))))))
;; Namespaces whose first load has taken its key from the memo. Only a first load
;; may: the walk read the source moments earlier, in the same require. A later
;; load of the same namespace is a reload — its source may have been edited since
;; within the stamp's resolution — so it reads again.
(define aot-own-loaded (make-hashtable string-hash string=?))
;; The key NAME loads under, and a promise of (key . text) from one read of FILE
;; for when the source has to compile. A first load whose memo was read from this
;; same, unchanged file reuses that key and reads nothing unless it misses; the
;; promise then reads afresh, so a miss is always keyed on the bytes it compiles.
(define (aot-load-key name file)
  (let ((m (hashtable-ref aot-own-key-memo name #f))
        (first? (not (hashtable-ref aot-own-loaded name #f))))
    (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-own-loaded name #t))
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
(define (aot-linkage-tag) (if (hc-compiler-direct-linking?) "-dl" ""))
(define (aot-base-for-own name own) (string-append (aot-cache-subdir) "/"
                                                   (aot-cache-sanitize name)
                                                   (aot-linkage-tag)
                                                   "-" own))
;; Fold the dep keys into one integer. Sorted, so the digest doesn't depend on the
;; order requires happened to be recorded in.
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
(define (aot-inflight-key name)
  (string-append (number->string (get-thread-id)) "\x0;" name))
;; The digest of every namespace a registered data reader lives in, folded into
;; every key: a reader runs while READING a source, so its code is baked into the
;; forms the read produced, not just into a macro expansion. The registry is
;; small and changes rarely, so noticing WHICH tags a source used is not worth a
;; read-time hook; folding all of them over-invalidates on a reader edit, never
;; under-invalidates. Memoized per process (a merge resets it), with 'computing
;; cutting a recursive walk — a reader namespace that requires the namespace
;; being keyed — at the same constant an empty registry folds to.
(define (aot-readers-digest)
  (cond
    ((eq? aot-readers-digest-memo 'unset)
     (set! aot-readers-digest-memo 'computing)
     (let* ((names (sort string<? (aot-reader-namespaces)))
            (d (fold-left (lambda (h ns) (aot-hash-mix h (aot-ns-digest ns))) 17 names)))
       (set! aot-readers-digest-memo d)
       d))
    ((eq? aot-readers-digest-memo 'computing) 17)
    (else aot-readers-digest-memo)))
(define (aot-ns-digest name)
  ;; a namespace's whole contribution: its own hash, the files its compile read,
  ;; its deps', and the project's data readers. All four so a change anywhere
  ;; below reaches every consumer.
  (let ((own (aot-own-key name)))
    (if (not own)
        0
        (aot-hash-mix (aot-hash-mix (aot-hash-mix (equal-hash own) (aot-res-digest name own))
                                    (aot-dep-digest name own))
                      (aot-readers-digest)))))
(define (aot-dep-digest name own)
  (or (hashtable-ref aot-dep-digest-memo name #f)
      (let ((ik (aot-inflight-key name)))
        (if (hashtable-ref aot-dep-inflight ik #f)
            ;; a require cycle: stop at the namespace's own hash. Every namespace on
            ;; the cycle still contributes it, so an edit anywhere still moves the key.
            (equal-hash own)
            (begin
              (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-dep-inflight ik #t))
              (let* ((assumed (aot-assumed-inert name own))
                     (deps (sort string<? (aot-read-deps name own (aot-base-for-own name own))))
                     (d (fold-left (lambda (h dep) (aot-hash-mix h (aot-dep-contribution dep assumed))) 17 deps)))
                (jolt-with-mutex ldr-tbl-mu
                  (hashtable-delete! aot-dep-inflight ik)
                  (hashtable-set! aot-dep-digest-memo name d))
                d))))))
;; The full cache base: own hash, then the dep digest folded with the digest of
;; the files this compile read, then the data readers. A namespace with no
;; recorded deps or reads (or none cacheable) folds to the digest of the empty
;; list, so the suffix is constant for the whole leaf case rather than absent.
(define (aot-full-key-suffix/assumed deps res assumed)
  (number->string
    (aot-hash-mix
      (aot-hash-mix
        (fold-left (lambda (h dep) (aot-hash-mix h (aot-dep-contribution dep assumed))) 17
                   (sort string<? deps))
        (aot-res-fold res))
      (aot-readers-digest))
    16))
(define (aot-full-key-suffix name own deps res)
  (aot-full-key-suffix/assumed deps res (aot-assumed-inert name own)))
(define (aot-base-full name own deps res)
  (let ((obase (aot-base-for-own name own)))
    (string-append obase "-" (aot-full-key-suffix/assumed deps res (aot-read-cti-sidecar obase)))))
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
                   (jolt-aot-capture-file file)
                   (jolt-aot-tier0-tee #f))
      (load-jolt-file* file src)
      (get-output-string cap))))

;; --- Tier-0 AOT cache integration ------------------------------------------
;; Active on ordinary AOT namespace cache misses (never
;; clojure.core/compile, jolt build pass 1, direct-linking, profile/debug, or
;; jolt.loader's call-with-capture). A miss runs its top-level forms on Tier-0
;; while the Scheme the compiled path would have run is emitted into the
;; capture, so the artifact, its sidecars (.deps/.ct/.cti/.res) and the next
;; run's hit are exactly what a compiled miss produces. A harness that forces
;; the compiled path (interp.ss t0-compiled-only) captures as compiled code does.
(define aot-t0-enabled-fn 'unset)
(define (aot-tier0-enabled?)
  (when (eq? aot-t0-enabled-fn 'unset)
    (let ((f (sa-baked-global 't0-enabled?)))
      (set! aot-t0-enabled-fn (and (procedure? f) f))))
  (and aot-t0-enabled-fn (aot-t0-enabled-fn) #t))
(define (aot-tier0-cache-mode?)
  (and (aot-tier0-enabled?)
       (not (ldr-build-aot-cache?))
       (not (jolt-check-in-build))
       (not (hc-compiler-direct-linking?))
       (not (sa-profile-instrumenting?))
       (not (jolt-frames-instrumenting?))
       (not (jolt-truthy? (guard (e (#t #f)) (var-deref "clojure.core" "*compile-files*"))))))
;; Emit-only tee capture for Tier-0 cache admission: top-level forms execute on
;; Tier-0 while compile-eval.ss tees Scheme emitted from the pre-analyzed IR into
;; `cap` (zero in-process Chez eval/compile; punted forms still tee via compiler).
(define (aot-capture-load-tier0 file src)
  (ldr-need-compiler! file)
  (let ((cap (open-output-string)))
    (parameterize ((jolt-aot-capture cap)
                   (jolt-aot-capture-file file)
                   (jolt-aot-tier0-tee #t))
      (load-jolt-file* file src)
      (get-output-string cap))))
;; --- a first miss: sidecars now, the artifact next time (#2167) ---------------
;; The tee above is most of what a miss costs: emitting each form's Scheme takes
;; longer than analysing and running it on Tier-0, and the process never runs
;; that Scheme -- only a later run's hit does. So a namespace's FIRST miss under
;; a key loads on Tier-0 alone and writes only what that key needs to be
;; computed again (the .deps/.res/.ct/.cti sidecars, none of which read the
;; captured text) plus a marker, <base>.t0. A miss that finds the marker is the
;; second under the same key and tees and publishes as before. A first run, a
;; CI job and every consumer of an edited macro namespace then load at cache-off
;; speed; what it costs is one more run before a namespace hits, and that run
;; pays the emit. The marker lives under the full key, so any change that moves
;; the key starts over at a first miss. JOLT_AOT_TWO_STAGE=0 publishes on the
;; first miss.
(define (aot-two-stage?)
  (and (not (aot-env-off? "JOLT_AOT_TWO_STAGE"))
       (aot-tier0-cache-mode?)))
;; Single-file binary IR cache (.jirc, ir-cache.ss): on by default when
;; two-stage Tier-0 caching is active. Captures analyzed jolt.ir on Run 1 into
;; one binary file per namespace so Run 2 hits immediately without emitting
;; Scheme or invoking Chez compile-file. JOLT_AOT_IR_CACHE=0 opts back into the
;; legacy two-stage .t0 -> .scm -> .so path; JOLT_AOT_TWO_STAGE=0 keeps direct
;; Run-1 .so publishing.
(define (aot-ir-cache-enabled?)
  (and (not (aot-env-off? "JOLT_AOT_IR_CACHE"))
       (aot-two-stage?)))
(define (aot-capture-load-ir file src)
  (ldr-need-compiler! file)
  (let ((ircap (vector '() #f)))
    (parameterize ((jolt-aot-capture #f)
                   (jolt-aot-tier0-tee #f)
                   (jolt-aot-capture-file file)
                   (jolt-ir-capture ircap))
      (load-jolt-file* file src)
      (and (not (vector-ref ircap 1))
           (reverse (vector-ref ircap 0))))))
(define (aot-first-miss-marker base) (string-append base ".t0"))
(define (aot-load-uncaptured file src)
  (ldr-need-compiler! file)
  (parameterize ((jolt-aot-capture #f)
                 (jolt-aot-tier0-tee #f)
                 (jolt-ir-capture #f))
    (load-jolt-file* file src)))
;; best effort, as every other cache write: a marker that cannot be written only
;; means the next run is a first miss again
(define (aot-mark-first-miss! name own deps res)
  (let ((marker (aot-first-miss-marker (aot-base-full name own deps res))))
    (guard (e (else (aot-info (string-append "could not mark " name (ldr-condition-suffix e)))))
      (aot-mkdir-p (path-parent marker))
      (let ((out (open-output-file marker 'replace)))
        (close-output-port out)))))
;; On a miss: run the capture load (which also evals the ns into the running
;; image), then fasl the captured Scheme. A compile-file failure is non-fatal —
;; the ns is already loaded; we just skip caching this run and miss again next.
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
;; Publish the cached .scm/.so atomically. Parallel jolt processes (e.g. the cts
;; gate's workers) share one cache dir and can compile the SAME namespace at once;
;; writing straight to base.so let a reader's (file-exists? so)+load see a fasl
;; another process was mid-write, loading a truncated image that defined nothing
;; ("No namespace: X found"). So each process compiles to a pid-unique temp and
;; rename(2)s it into place — atomic within a filesystem, so the .so appears
;; complete-or-not-at-all. The .so (the cache-hit signal) is published LAST.
;; The .scm is also published via temp + rename, landing at its FINAL name BEFORE
;; the compile: compile-file bakes the name of the file it read into the frame
;; source objects, so compiling the temp would leave every cached frame pointing
;; at a path deleted by the rename. Temp+rename keeps a concurrent compiler from
;; ever seeing a half-written .scm (two processes race on base.scm; each sees a
;; complete file, and the content is a pure function of the key, so both write
;; the same bytes anyway).
;; The final base is only known AFTER the capture load: it folds in the deps, and
;; the deps are what that load records. Writing under the pre-load base instead
;; would strand the fasl — the next run computes the key WITH deps and misses it,
;; paying a second compile for every namespace that requires anything.
;; Completion markers. compile-file writes a fasl as a SEQUENCE of compiled
;; top-level forms, and `load` of a file cut exactly at a form boundary succeeds
;; silently, running only a prefix of the namespace — the corrupt-fasl guard
;; below never fires, and the partial artifact is served on every later run
;; while a plain source load works. So the published .scm ends with a marker
;; call naming the namespace, and a hit-load that finishes without its marker is
;; treated exactly like a corrupt fasl: drop the artifact, recompile from
;; source. Per-name (not one flag), because a namespace's fasl re-runs its own
;; requires, and a nested cache hit's marker would satisfy a shared flag even
;; when the OUTER fasl is the truncated one. Artifacts published before markers
;; existed read as incomplete and recompile once — self-migrating.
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
;; hc-cell-inline-const?) is baked into its consumers the same way.
(define (aot-ns-has-macro-var? ns)
  (let loop ((cs (ns-cells-list ns)))
    (cond ((null? cs) #f)
          ((macro-var? (car cs)) #t)
          ((hc-cell-inline-const? (car cs)) #t)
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
(define (aot-reader-namespaces)
  (let ((tbl (guard (e (#t #f)) (data-readers-table))))
    (if (not (pmap? tbl))
        '()
        (pmap-fold tbl
                   (lambda (k v acc)
                     (let ((ns (cond ((and (symbol-t? v) (string? (symbol-t-ns v)))
                                      (symbol-t-ns v))
                                     ((var-cell? v) (var-cell-ns v))
                                     (else #f))))
                       (if (and ns (not (member ns acc))) (cons ns acc) acc)))
                   '()))))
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
;; MODE: 'ir (capture & publish single-file binary IR artifact on Run 1),
;; #t (legacy first miss under aot-two-stage?: sidecars + .t0 marker only),
;; or #f (full .scm -> .so publish).
(define (aot-compile-and-cache name file src own . first?)
  (let* ((mode (and (pair? first?) (car first?)))
         (ir-mode? (eq? mode 'ir))
         (first? (and mode (not ir-mode?)))
         (sink (aot-new-dep-sink))
         ;; the files this compile reads, collected the same way and for the same
         ;; reason (io.ss io-file-read-sink). A nested require binds its own, so a
         ;; dependency's reads are recorded against the dependency.
         (res-sink (vector '()))
         (stamps (vector file '())))
    ;; open until the sidecars are written; an unwind drops whatever was queued
    ;; on it, which then only misses next run
    (jolt-wind*
      (lambda () (jolt-with-mutex ldr-tbl-mu (hashtable-set! aot-open-compiles name '())))
      #f
      (lambda ()
        (let ((captured (parameterize ((aot-dep-sink sink) (io-file-read-sink res-sink)
                                       (jolt-def-ordinal-sink stamps))
                          (cond (ir-mode? (aot-capture-load-ir file src))
                                (first? (aot-load-uncaptured file src) #f)
                                ((aot-tier0-cache-mode?) (aot-capture-load-tier0 file src))
                                (else (aot-capture-load file src))))))
          (cond
            (ir-mode?
             (let* ((deps (filter aot-cacheable-file (vector-ref sink 0)))
                    (res (vector-ref res-sink 0))
                    (obase (aot-base-for-own name own)))
               (if (pair? captured)
                   (let* ((rctx (aot-res-ctx name))
                          (assumed (aot-assumed-inert name own))
                          (ct-state (if (aot-narrow?)
                                        (if (aot-ct-relevant? name) 'relevant (aot-ns-surface name))
                                        'unknown))
                          (cti (if (aot-narrow?)
                                   (sort (lambda (a b) (string<? (car a) (car b)))
                                         (fold-right (lambda (d acc)
                                                       (let ((sf (aot-dep-surface d assumed)))
                                                         (if sf (cons (cons d sf) acc) acc)))
                                                     '() deps))
                                   '()))
                          (sorted-deps (sort string<? deps))
                          (sorted-res (sort string<? res)))
                     ;; Install provisional in-memory own-manifest immediately so
                     ;; aot-readers-digest and outer consumers see finalized deps/ct
                     ;; before aot-publish-when-readers-settle! writes the .jirc file.
                     (jolt-with-mutex ldr-tbl-mu
                       (hashtable-set! aot-jirc-hdr-memo name
                                       (vector 1 "" sorted-deps rctx sorted-res ct-state cti 0 0 0 0))
                       (hashtable-delete! aot-dep-digest-memo name)
                       (hashtable-delete! aot-res-digest-memo name)
                       (hashtable-delete! aot-ct-state-memo name)
                       (hashtable-delete! aot-assumed-memo name)
                       (unless (eq? aot-readers-digest-memo 'computing)
                         (set! aot-readers-digest-memo 'unset)))
                     (aot-publish-when-readers-settle!
                       name
                       (lambda ()
                         (aot-publish-ir-artifact! name own obase sorted-deps rctx sorted-res
                                                   ct-state cti (reverse (vector-ref stamps 1))
                                                   captured))))
                   (begin
                     (aot-write-sidecars! name own obase deps res)
                     (aot-publish-when-readers-settle!
                       name (lambda () (aot-mark-first-miss! name own deps res)))))))
            ((or first? (and (string? captured) (fx>? (string-length captured) 0)))
             (let* ((deps (filter aot-cacheable-file (vector-ref sink 0)))
                    (res (vector-ref res-sink 0))
                    (obase (aot-base-for-own name own)))
               (aot-write-sidecars! name own obase deps res)
               ;; the marker's key folds the readers digest as the artifact's
               ;; does, so it waits for the readers to settle the same way
               (aot-publish-when-readers-settle!
                 name (if first?
                          (lambda () (aot-mark-first-miss! name own deps res))
                          (lambda () (aot-publish-artifact! name own deps res captured stamps))))))
            (else
             (aot-info (string-append "nothing captured for " name ", not caching"))))
          ;; with or without sidecars this namespace's digest is final now, so
          ;; what waited on it goes ahead either way
          (aot-settle! name)))
      (jolt-with-mutex ldr-tbl-mu (hashtable-delete! aot-open-compiles name)))))
(define (aot-publish-ir-artifact! name own obase deps rctx res ct-state cti stamps units)
  (define (fallback!)
    (aot-info (string-append "ir-fallback " name))
    (jolt-with-mutex ldr-tbl-mu (hashtable-delete! aot-jirc-hdr-memo name))
    (aot-write-sidecars! name own obase deps res)
    (aot-mark-first-miss! name own deps res))
  (guard (e (else (guard (e2 (#t #f)) (fallback!))))
    (let* ((fp (aot-runtime-fingerprint))
           (full-key (aot-full-key-suffix name own deps res))
           (primary (aot-jirc-primary-path obase))
           (secondary (string-append obase "-" full-key ".jirc"))
           (old-hdr (and fp (jirc-read-header primary fp)))
           (use-secondary?
            (and old-hdr
                 (not (string=? (jirc-manifest-full-key old-hdr) full-key))))
           (target (if use-secondary? secondary primary))
           (ok? (jirc-write-file! target fp 1 full-key deps rctx res ct-state cti stamps units)))
      (if ok?
          (begin
            ;; When a variant comes from a different resource-read context (e.g.
            ;; two projects sharing a library checkout), keep an rctx-keyed .res
            ;; sidecar so later runs in that context reproduce its full-key.
            (when (and old-hdr
                       (not (eqv? (jirc-manifest-res-ctx old-hdr) rctx)))
              (if use-secondary?
                  (aot-write-res-list! (aot-res-sidecar obase rctx) res)
                  (when (pair? (jirc-manifest-res old-hdr))
                    (aot-write-res-list! (aot-res-sidecar obase (jirc-manifest-res-ctx old-hdr))
                                         (jirc-manifest-res old-hdr)))))
            (jolt-with-mutex ldr-tbl-mu
              (if use-secondary?
                  (hashtable-set! aot-jirc-hdr-memo name old-hdr)
                  (hashtable-set! aot-jirc-hdr-memo name
                                  (vector 1 full-key deps rctx res ct-state cti 0 0 0 0))))
            (aot-info (string-append "cached-ir " name)))
          (fallback!)))))
;; Everything a later run reads back BEFORE it can compute the full key: the
;; sidecars are named by the own hash (and the .res by read context too).
(define (aot-write-sidecars! name own obase deps res)
  ;; the dep list this namespace assumed inert when its key was computed (or when
  ;; its previous artifact was written), which the .cti below records
  (let ((assumed (aot-assumed-inert name own)))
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
    ;; same assumption and then VERIFY it after a hit (aot-assumptions-hold?).
    (when (aot-narrow?)
      (aot-write-ct! obase (aot-ct-relevant? name) (aot-ns-surface name))
      (aot-write-cti! obase
                      (fold-right (lambda (d acc)
                                    (let ((sf (aot-dep-surface d assumed)))
                                      (if sf (cons (cons d sf) acc) acc)))
                                  '() deps)))
    ;; this run already computed digests for `name` from the OLD sidecars; drop
    ;; them so the base, and a later require in the same process, see the new
    ;; ones. The readers digest folds namespace digests too — `name` may be a
    ;; data reader's namespace, or below one — and every key folds it. Memoized
    ;; from before these sidecars existed, it keyed every artifact this run wrote
    ;; on a value the next run can't reproduce.
    (jolt-with-mutex ldr-tbl-mu
      (hashtable-delete! aot-jirc-hdr-memo name)
      (hashtable-delete! aot-dep-digest-memo name)
      (hashtable-delete! aot-res-digest-memo name)
      (hashtable-delete! aot-ct-state-memo name)
      (hashtable-delete! aot-assumed-memo name)
      (unless (eq? aot-readers-digest-memo 'computing)
        (set! aot-readers-digest-memo 'unset)))))
;; The artifact under its full key: the captured Scheme, then its fasl.
(define (aot-publish-artifact! name own deps res captured stamps)
  (aot-publish-artifact-at! name (aot-base-full name own deps res) captured
                            (reverse (vector-ref stamps 1))))
;; ...at BASE, with the first-def STAMPS in the order the load made them.
(define (aot-publish-artifact-at! name base captured stamps)
  (let* ((scm (string-append base ".scm"))
         (so  (string-append base ".so"))
         (pid (number->string (get-process-id)))
         (tmp-scm (string-append base ".tmp" pid ".scm"))
         (tmp-so  (string-append base ".tmp" pid ".so")))
    ;; also the read-only cache's miss: open-output-file is refused, nothing is
    ;; published, and the namespace (already loaded) just misses again next run
    (guard (e (else (aot-info (string-append "could not cache " name (ldr-condition-suffix e)))
                    (delete-file tmp-scm #f) (delete-file tmp-so #f) #f))
      (let ((out (open-output-file tmp-scm 'replace)))
        (put-string out captured)
        ;; the first-def stamps this load made, replayed against whatever
        ;; file the artifact is loaded for (aot-replay-def-ordinals!)
        (put-string out (format "\n(aot-replay-def-ordinals! '~s)" stamps))
        (put-string out (format "\n(aot-mark-complete! ~s)\n" name))
        (close-output-port out))
      (rename-replace! tmp-scm scm)
      ;; The fasl is for FUTURE runs; with a worker (JOLT_AOT_ASYNC=1) it
      ;; compiles there and this run starts without waiting. Otherwise the
      ;; in-process compile: compile-file prints "compiling X with output to
      ;; Y" per file to current-output-port by default — swallow it so a
      ;; cache miss can't corrupt the running program's stdout.
      (if (aot-enqueue-compile! scm so)
          (aot-info (string-append "queued " name))
          (begin
            (parameterize ((current-output-port (open-output-string)))
              (sa-compile-file scm tmp-so #f))
            (rename-replace! tmp-so so)
            (unless (file-exists? so)
              (aot-info (string-append "no .so produced for " name))))))))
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
  (parameterize ((jolt-eval-site-cell #f))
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

;; A garbled .so makes `load` throw; one cut at a form boundary loads fine and
;; just stops early, which the completion marker catches instead. Either way:
;; delete the bad files and recompile from source. Recompiling after a partial
;; load is safe — the prefix's defs are idempotent (def-var! replaces roots, a
;; require dedups) and the fresh full load re-runs them; install-owned
;; namespaces, whose defs DO get set!-overridden after load, never take this
;; path at all. Non-fatal — a repeated failure just misses every run.
;; The file a cached artifact is being loaded for, while it loads.
(define aot-loading-file (make-parameter #f))
;; Replay the first-def stamps a source load of the artifact's file made (rt.ss
;; var-def-ordinals): a cached load runs compiled defs outside the reader walk
;; that stamps them, and a build's pass 1 loading from the cache would otherwise
;; hand the emit walk an unstamped program — the #451 forward-reference
;; divergence. First writer wins, as for a source load.
(define (aot-replay-def-ordinals! stamps)
  (let ((file (aot-loading-file)))
    (when file
      (for-each (lambda (s) (var-def-ordinal-stamp1! file (car s) (cadr s) (caddr s)))
                stamps))))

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
  (let-values (((ks was) (hashtable-entries (vector-ref defs 1))))
    (vector-for-each
      (lambda (k was-defined?)
        (unless was-defined?
          (let ((c (jolt-with-mutex var-table-mu (hashtable-ref var-table k #f))))
            (when c
              (var-cell-defined?-set! c #f)
              (var-cell-macro?-set! c #f)
              (var-cell-dynamic?-set! c #f)))))
      ks was)))
;; A namespace load from source is RT.load, which is Compiler.load: what a
;; top-level form's run throws leaves it as a CompilerException naming the file
;; (compile-eval.ss jolt-load-run-form). A cache hit runs no reader walk to wrap
;; a form in, but a throw from it is taken for a broken artifact and the
;; namespace recompiles from source (aot-safe-load-or-recompile), which wraps.
(define (ldr-wrapping thunk)
  (parameterize ((jolt-load-wrap (vector #t))) (thunk)))
(define (aot-assumed-now deps assumed)
  ;; deps the key is folding as a constant only because their current flag
  ;; is missing and the recorded assumption says inert — the ones a HIT
  ;; has to verify after the artifact's requires have loaded them.
  (fold-right
    (lambda (d acc)
      (let ((a (and (eq? (aot-ct-state d) 'unknown) (assoc d assumed))))
        (if a (cons a acc) acc)))
    '() deps))
;; Probe the primary .jirc and then any secondary <obase>-*.jirc candidates,
;; computing each candidate's full key from its own manifest (deps, res, cti).
;; Returns #(so base assumed-now), #(ir path full-key base assumed-now), or #f.
(define (aot-probe-jirc name own obase)
  (let* ((rctx (aot-res-ctx name))
         (fp (aot-runtime-fingerprint))
         (sc-res-box #f)
         (sidecar-res (lambda ()
                        (unless sc-res-box
                          (set! sc-res-box (cons 'ok (aot-read-dep-list (aot-res-sidecar obase rctx)))))
                        (cdr sc-res-box)))
         (check-hdr
          (lambda (path hdr)
            (and hdr (fx=? (jirc-manifest-kind hdr) 1)
                 (let* ((cdeps (jirc-manifest-deps hdr))
                        (cres (if (eqv? (jirc-manifest-res-ctx hdr) rctx)
                                  (jirc-manifest-res hdr)
                                  (sidecar-res)))
                        (cassumed (jirc-manifest-cti hdr))
                        (ckey (aot-full-key-suffix/assumed cdeps cres cassumed)))
                   (and (string=? (jirc-manifest-full-key hdr) ckey)
                        (let* ((cbase (string-append obase "-" ckey))
                               (cnow (aot-assumed-now cdeps cassumed)))
                          (if (file-exists? (string-append cbase ".so"))
                              (vector 'so cbase cnow)
                              (vector 'ir path ckey cbase cnow))))))))
         (primary (aot-jirc-primary-path obase))
         (phdr (aot-jirc-header name own)))
    (or (check-hdr primary phdr)
        (and phdr fp
             (let* ((dir (path-parent obase))
                    (prefix (string-append (path-last obase) "-"))
                    (plen (string-length prefix))
                    (files (guard (e (else '())) (directory-list dir))))
               (let loop ((fs files))
                 (if (null? fs)
                     #f
                     (let* ((f (car fs))
                            (flen (string-length f)))
                       (or (and (fx>? flen (fx+ plen 5))
                                (string=? (substring f 0 plen) prefix)
                                (string=? (substring f (fx- flen 5) flen) ".jirc")
                                (let* ((p (string-append dir "/" f))
                                       (shdr (jirc-read-header p fp)))
                                  (check-hdr p shdr)))
                           (loop (cdr fs)))))))))))
;; Run a namespace's cached units in order, each as the source load ran it: on
;; Tier-0, under the name frame analysis left (ir-cache.ss jirc-r-name-frame!).
;; With CAP, a string port, each unit's Scheme is also emitted into it before the
;; unit runs, in the order and from the frame state the Tier-0 tee emits it on a
;; source load (compile-eval.ss jolt-compile-eval-form): the text of the
;; namespace's .scm. A refer-replacement warning belongs to the analysis this
;; skips; without CAP it is printed again on replay, and with CAP it is written
;; into CAP as (ns-err-println ...) at the same point in the unit order without
;; printing in the emitting process.
(define (aot-replay-ir-units! units cap file w fail-corrupt!)
  (let loop ((us units))
    (unless (null? us)
      (let ((u (car us)))
        (if (eq? (vector-ref u 0) 'warn)
            (guard (e (else (fail-corrupt!)))
              (let ((msg (vector-ref u 1)))
                (if cap
                    (begin
                      (put-string cap "(ns-err-println ")
                      (write msg cap)
                      (put-string cap ")\n"))
                    (ns-err-println msg))))
            (let-values (((thunk def-site sl sc wl wc)
                          (guard (e (else (fail-corrupt!)))
                            (let* ((uns (vector-ref u 0))
                                   (lb  (vector-ref u 1))
                                   (armed (vector-ref u 2))
                                   (frame (vector-ref u 3))
                                   (nd  (vector-ref u 4))
                                   (xlog (vector-ref u 5))
                                   (sl  (vector-ref u 6))
                                   (sc  (vector-ref u 7))
                                   (wl  (vector-ref u 8))
                                   (wc  (vector-ref u 9))
                                   (saved5 (vector-ref frame 5)))
                              (unless (string=? uns (chez-current-ns)) (set-chez-ns! uns))
                              (let ((thunk (parameterize ((jolt-name-frame frame)
                                                          (jolt-emit-line-base lb)
                                                          (hc-expansion-log xlog))
                                             (ce-tier0-try-eval nd #f uns armed #f #f))))
                                (when (eq? thunk ce-tier0-punt)
                                  (fail-corrupt!))
                                (when cap
                                  (vector-set! frame 5 saved5)
                                  (ce-capture-unit! cap (ce-emit-replayed-unit nd uns frame armed lb) lb))
                                (let ((ds (if armed
                                              (parameterize ((jolt-emit-line-base #f))
                                                (ce-def-site nd))
                                              0)))
                                  (values thunk ds sl sc wl wc)))))))
              ;; User-code execution runs outside the corruption guard so a user
              ;; exception propagates wrapped as a source load would, without
              ;; deleting the .jirc artifact or re-running earlier forms.
              (jolt-current-source
                (cond ((and (fx>? sl 0) (fx>? sc 0))
                       (jolt-hash-map hc-kw-line sl hc-kw-column sc hc-kw-file file))
                      ((fx>? sl 0)
                       (jolt-hash-map hc-kw-line sl hc-kw-file file))
                      (else
                       (jolt-hash-map hc-kw-file file))))
              (let ((wrap-pos (and w (fx>? wl 0) (fx>? wc 0) (cons wl wc))))
                (if wrap-pos
                    (jolt-load-run-form w wrap-pos
                      (lambda ()
                        (parameterize ((ce-form-site def-site))
                          (ce-run-thunk #f thunk #f))))
                    (ce-run-thunk #f thunk #f))))))
      (loop (cdr us)))))
;; OWN and BASE name the fasl this entry can become: a hit in the parent queues
;; it for the worker, and a hit in the worker emits and publishes it
;; (aot-run-jirc-so-job!).
(define (aot-safe-load-ir-or-recompile name file source jirc-path full-key assumed-now own base)
  (let ((defs (vector name (make-hashtable string-hash string=?)))
        (cap (and aot-in-worker (open-output-string))))
    (define (recover! why)
      (aot-info (string-append why " ir-cache for " name ", recompiling"))
      (delete-file jirc-path #f)
      (jolt-with-mutex ldr-tbl-mu (hashtable-delete! aot-jirc-hdr-memo name))
      (aot-undo-captured-defs! defs)
      (let ((ks (force source)))
        (ldr-wrapping (lambda () (aot-compile-and-cache name file (cdr ks) (car ks) 'ir)))))
    (let ((decoded (jirc-read-file jirc-path (aot-runtime-fingerprint) full-key)))
      (cond
        ((eq? decoded 'mismatch)
         ;; Another process replaced primary with a valid artifact for another
         ;; full-key after our header memo was populated: treat as a plain miss
         ;; without deleting the other process's file.
         (jolt-with-mutex ldr-tbl-mu (hashtable-delete! aot-jirc-hdr-memo name))
         (let ((ks (force source)))
           (if (aot-cache-writable?)
               (begin
                 (aot-info (string-append "miss-ir " name))
                 (ldr-wrapping (lambda () (aot-compile-and-cache name file (cdr ks) (car ks) 'ir))))
               (begin
                 (aot-info (string-append "miss-readonly " name))
                 (parameterize ((aot-dep-sink #f) (io-file-read-sink #f)
                                (jolt-aot-capture #f) (jolt-aot-tier0-tee #f)
                                (jolt-ir-capture #f))
                   (ldr-wrapping (lambda () (load-jolt-file* file (cdr ks)))))))))
        ((not decoded)
         (recover! "corrupt"))
        (else
         (when cap (ldr-need-compiler! file))
         (let* ((w (vector (ldr-source-name file)))
                (state
                 (call/1cc
                   (lambda (corrupt-k)
                     (define (fail-corrupt!) (corrupt-k 'corrupt))
                     (parameterize ((aot-loading-file file)
                                    (jolt-def-capture defs)
                                    (jolt-aot-capture #f)
                                    (jolt-aot-tier0-tee #f)
                                    (jolt-ir-capture #f)
                                    (jolt-current-source (jolt-current-source))
                                    (jolt-load-wrap #f))
                       (ldr-with-compiled-ns-vars
                         file
                         (lambda ()
                           (with-exception-handler
                             (lambda (e) (jolt-note-throw-source! e) (raise-continuable e))
                             (lambda ()
                               (aot-replay-ir-units! (cdr decoded) cap file w fail-corrupt!)
                               (guard (e (else (fail-corrupt!)))
                                 (aot-replay-def-ordinals! (car decoded))))))))
                     'ok))))
           (cond
             ((not (eq? state 'ok)) (recover! "corrupt"))
             ((not (aot-assumptions-hold? assumed-now)) (recover! "stale-assumption"))
             (cap (aot-publish-artifact-at! name base (get-output-string cap) (car decoded))
                  (aot-upgrade-release! base))
             (else (aot-enqueue-jirc-so! name file own base)))))))))
(define (aot-safe-load-or-recompile name file source base assumed-now)
  (let ((so (string-append base ".so"))
        (defs (vector name (make-hashtable string-hash string=?))))
    (define (recover! why)
      (aot-info (string-append why " cache for " name ", recompiling"))
      (delete-file so #f)           ; best-effort; ignore if already gone
      (delete-file (string-append base ".scm") #f)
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
    (let ((state (guard (e (else 'corrupt))
                   (aot-complete-reset! name)
                   (parameterize ((aot-loading-file file) (jolt-def-capture defs))
                     (ldr-with-compiled-ns-vars file (lambda () (load so))))
                   (if (aot-complete? name) 'ok 'incomplete))))
      (case state
        ;; loaded — but if the key was computed with an inert ASSUMPTION for a dep
        ;; whose flag was missing then, the artifact's own requires have now loaded
        ;; (and recompiled) those deps: each must have turned out inert. Otherwise
        ;; this artifact was compiled against a dependency whose compile-time
        ;; surface has since moved, and it must be recompiled from source.
        ((ok) (if (aot-assumptions-hold? assumed-now)
                  (aot-complete-reset! name)     ; done with the entry
                  (recover! "stale-assumption")))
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
(define (aot-load-or-compile name file force?)
  (cond
    ;; install-owned + an embedded fasl baked in: load the compiled code.
    ;; Sinks are #f like a cache hit: the fasl re-runs its own requires and
    ;; reads, which the bytes already describe, so there is nothing to capture.
    ((and (not force?) (not (ldr-reload-all?))
          (ldr-install-file? file)
          (jolt-embedded-fasl name))
     (parameterize ((aot-dep-sink #f) (io-file-read-sink #f))
       (unless (jolt-load-embedded-fasl! name file)
         ;; embedded fasl registered but failed to load: fall back to source.
         (ldr-wrapping (lambda () (load-jolt-file file))))))
    ((and (aot-cache-enabled?) (not force?) (not (ldr-reload-all?))
          ;; jolt.profile counts code it compiled itself: a cached fasl carries no
          ;; counters, and what an instrumented compile would write to the cache
          ;; is the slower code every later run would load
          (not (sa-profile-instrumenting?))
          ;; ...and jolt.profile's :debug and :frames modes keep frames (and
          ;; :debug locals) that cached code lacks
          (not (jolt-frames-instrumenting?))
          (or (not (ldr-source-only?)) (ldr-build-aot-cache?))
          (not (ldr-install-file? file))
          ;; no fingerprint = we can't tell this runtime from another one, so
          ;; there is no key that would be safe to reuse.
          (aot-runtime-fingerprint)
          ;; and a cache directory this process could not create is no cache
          (aot-cache-usable?))
     ;; the deps and reads this ns's own load records belong to IT, not to
     ;; whoever is requiring it — bind fresh sinks so a nested load can't append
     ;; to the enclosing one. A hit binds #f on both: the fasl it loads re-runs
     ;; the requires and re-does the reads, and those are already described by
     ;; this namespace's own sidecars.
     (let*-values (((own source) (aot-load-key name file)))
      (let* ((obase (aot-base-for-own name own))
             (ir-enabled? (aot-ir-cache-enabled?))
             (hit (and ir-enabled? (aot-probe-jirc name own obase))))
       (cond
         ((and hit (eq? (vector-ref hit 0) 'so))
          (aot-info (string-append "hit " name))
          (parameterize ((aot-dep-sink #f) (io-file-read-sink #f))
            (aot-safe-load-or-recompile name file source (vector-ref hit 1) (vector-ref hit 2))))
         ((and hit (eq? (vector-ref hit 0) 'ir))
          (aot-info (string-append "hit-ir " name))
          (parameterize ((aot-dep-sink #f) (io-file-read-sink #f))
            (aot-safe-load-ir-or-recompile name file source
                                           (vector-ref hit 1) (vector-ref hit 2)
                                           (vector-ref hit 4) own (vector-ref hit 3))))
         (else
          ;; No .jirc candidate matched (or IR cache disabled): resolve from
          ;; on-disk sidecars directly so a primary .jirc from another variant
          ;; cannot shadow a fallback variant's .deps/.res/.cti sidecars.
          (let* ((deps (if ir-enabled?
                           (aot-read-dep-list (aot-dep-sidecar obase))
                           (aot-read-deps name own obase)))
                 (assumed (if ir-enabled?
                              (aot-read-cti-sidecar obase)
                              (aot-assumed-inert name own)))
                 (res (if ir-enabled?
                          (aot-read-dep-list (aot-res-sidecar obase (aot-res-ctx name)))
                          (aot-read-res name own obase)))
                 (full-key (aot-full-key-suffix/assumed deps res assumed))
                 (base (string-append obase "-" full-key))
                 (so (string-append base ".so"))
                 (assumed-now (aot-assumed-now deps assumed)))
            (cond
              ((file-exists? so)
               (aot-info (string-append "hit " name))
               (parameterize ((aot-dep-sink #f) (io-file-read-sink #f))
                 (aot-safe-load-or-recompile name file source base assumed-now)))
              ((and (aot-tier0-cache-mode?) (not (aot-cache-writable?)))
               (aot-info (string-append "miss-readonly " name))
               (let ((ks (force source)))
                 (parameterize ((aot-dep-sink #f) (io-file-read-sink #f)
                                (jolt-aot-capture #f) (jolt-aot-tier0-tee #f)
                                (jolt-ir-capture #f))
                   (ldr-wrapping (lambda () (load-jolt-file* file (cdr ks)))))))
              ((and ir-enabled?
                    (not (file-exists? (aot-first-miss-marker base))))
               (aot-info (string-append "miss-ir " name))
               (let ((ks (force source)))
                 (ldr-wrapping (lambda () (aot-compile-and-cache name file (cdr ks) (car ks) 'ir)))))
              (else
               (let ((first? (and (aot-two-stage?)
                                  (not (file-exists? (aot-first-miss-marker base))))))
                 (aot-info (string-append (if first? "first-miss " "miss ") name))
                 (let ((ks (force source)))
                   (ldr-wrapping (lambda () (aot-compile-and-cache name file (cdr ks) (car ks) first?)))))))))))))
    (else
     ;; a reload bypasses the cache, and whatever key this process read for the
     ;; namespace before may no longer describe its source
     (when force? (aot-forget-own-key! name))
     (parameterize ((aot-dep-sink #f) (io-file-read-sink #f))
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

;; Undo ldr-mark-loaded! — a failed load rolls its mark back so a retry loads.
(define (ldr-unmark-loaded! name)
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
(define ldr-source-only? (make-thread-parameter #f))
;; ...except the AOT cache, when the build's pass 1 asks for it: a cached
;; namespace loads the same program its source would (the cache's contract for
;; `jolt run`), replays its def-ordinal stamps (aot-replay-def-ordinals!), and
;; the emit walk reads the source file the ns-loaded hook names either way. The
;; build otherwise recompiled every namespace from source on every build just
;; to load it — 16s of a 46s rebuild of a 231-namespace app (#1059).
(define ldr-build-aot-cache? (make-thread-parameter #f))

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
;; pid-unique temp and rename(2) each file into place, .so last, so a concurrent
;; reader sees a complete artifact or none. The stale .so goes first for the same
;; reason — until the new one lands there must be no signal pointing at old .meta.
;; The .scm lands at its FINAL name before the compile: compile-file bakes the
;; name of the file it read into the frame source objects, so compiling the temp
;; would leave every frame loaded from this artifact pointing at a path deleted
;; by the rename (same bug as the AOT cache's, fixed alongside it).
(define (cpath-publish! name dir captured deps)
  (let* ((base (string-append dir "/" (ns-name->rel name)))
         (pid (number->string (get-process-id)))
         (tmp-scm (string-append base ".tmp" pid ".scm"))
         (tmp-so  (string-append base ".tmp" pid ".so")))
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
         (sink (aot-new-dep-sink))
         (captured (parameterize ((aot-dep-sink sink)) (aot-capture-load file src))))
    (and (string? captured) (fx>? (string-length captured) 0)
         (cpath-publish! name dir captured (filter aot-cacheable-file (vector-ref sink 0))))))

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
         (saved (chez-current-ns))
         (base (guard (e (else (set-chez-ns! saved) (raise e)))
                 (cpath-with-compile-files
                   (lambda () (cpath-compile-load name file dir))))))
    (set-chez-ns! saved)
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
(define ldr-reload-all? (make-thread-parameter #f))
(define (ldr-reloaded-in-extent? name)
  (let ((seen (ldr-reload-all?)))
    (and seen (hashtable-contains? seen name))))
(define ldr-verbose? (make-thread-parameter #f))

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
              ((and (not force?) (ns-dedup-loaded? name)
                    (or (not (ldr-reload-all?)) (ldr-reloaded-in-extent? name)))
               (ldr-decided! me 'loaded))
              ;; step 6. Masked from the claim on (jolt-wind*, locks.ss), and
              ;; load-namespace* drops it once its wind holds the claim: an
              ;; interrupt's escape in between left the claim standing and every
              ;; later require of the namespace waiting on it.
              (else (let ((seen (ldr-reload-all?)))
                      (when seen (hashtable-set! seen name #t)))
                    (hashtable-set! ldr-loading name me)
                    (jolt-locks-enter!)
                    (ldr-decided! me 'claimed)))))))))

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
(define (ldr-end-load! name)
  (jolt-with-mutex ldr-load-mu
    (hashtable-delete! ldr-loading name)
    (let ((fs (hashtable-ref ldr-fiber-waiters name '())))
      (unless (null? fs)
        (hashtable-delete! ldr-fiber-waiters name)
        (for-each sa-fiber-resume fs)))
    (condition-broadcast ldr-load-cv)))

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
  ;; steps 1-6 above: 'loaded and 'recursive are both "complete normally, do
  ;; nothing"; only 'claimed means this thread owns the load and must run it.
  (when (eq? 'claimed (ldr-begin-load! name force?))
    ;; read AFTER claiming, not before: while this thread was waiting in step 2
    ;; another may have loaded the namespace and then had its own load fail, and
    ;; a stale #t here would make the guard below skip the rollback.
    (let ((lv (fx- (jolt-locks-held) 1))
          (was-loaded? (ns-dedup-loaded? name))
          (finished? #f))
      ;; step 11/12: drop the claim and wake the waiters on EVERY exit. dynamic-wind
      ;; and not a guard: a guard only sees a raise, and any other way out of the
      ;; body — a continuation escaping the load — would leave the claim standing,
      ;; which is a namespace no other thread can ever load and no error to say why.
      ;; The inner guard in ldr-load-body still rolls the mark back and re-raises, so
      ;; the throw path is unchanged.
      ;;
      ;; A PARK is the one escape that is not an exit, and it has to be told apart
      ;; from the others. A fiber whose load parks — a top-level (<!! ch) in a
      ;; namespace required from a go block on the :fiber backend — comes back and
      ;; carries the load on from the park point, on the SAME thread, because R0(d)
      ;; pins a fiber to its carrier for life. Treating that as an exit dropped the
      ;; claim, woke the waiters onto a half-built namespace, and then made the
      ;; resume die in ldr-assert-claim! with the mark still standing and the
      ;; rollback stranded in the abandoned guard — so the namespace was wedged
      ;; loaded-but-empty for the life of the process and every later require of it
      ;; no-op'd. jolt-park-unwinding? answers that question: cleanup belonging to
      ;; the real exit does not run on a park.
      ;;
      ;; jolt's own try/finally used to consult the same flag and no longer does.
      ;; The back end now emits a shared marker (values.ss jolt-finally-in) as
      ;; every finally's before-thunk and the scheduler drops those winders off
      ;; the chain before it escapes, so a finally never runs on a park in the
      ;; first place. That trick is not available here, because THIS wind needs a
      ;; before-thunk of its own: ldr-assert-claim! has to re-run when the fiber
      ;; resumes. A winder that must rewind cannot be dropped, so it stays on the
      ;; chain and asks instead. It is the only such site left.
      ;;
      ;; And when it IS the real exit, a body that neither finished nor raised
      ;; (a continuation escaping the load for good) never reached ldr-load-body's
      ;; guard, so the mark is rolled back here instead. Idempotent against the
      ;; guard's own rollback on the throw path.
      ;;
      ;; RFC 0014: an install namespace's registrations belong to the provider
      ;; that DECLARES it, whichever way the load was reached — the class-miss
      ;; autoload, or a plain require from another provider's install namespace
      ;; (host-static.ss lib-with-install-ns-mark, jolt#926).
      ;;
      ;; The load's jar reads share one reader per archive (zip-file.ss
      ;; call-with-zipdir-read-scope); a nested load joins the outer one's scope.
      ;;
      ;; ldr-begin-load! returned masked; the wind drops the mask as the body
      ;; starts and holds it again from the body's return through the release
      ;; (jolt-wind*, locks.ss), so no escape lands with the claim unowned by a
      ;; winder. lv is the depth before ldr-begin-load! raised it.
      (dynamic-wind
        (lambda () (ldr-assert-claim! name))
        (jolt-masked-body
          (lambda ()
            (when (or (not run?) (run?))
              (call-with-zipdir-read-scope
                (lambda ()
                  (lib-with-install-ns-mark name (lambda () (ldr-load-body name force? was-loaded?))))))
            (set! finished? #t)))
        (jolt-masked-cleanup lv
          (unless (jolt-park-unwinding?)
            (unless (or finished? was-loaded?) (ldr-unmark-loaded! name))
            (ldr-end-load! name)))))))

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
  (let ((saved (chez-current-ns)))
    (jolt-wind* (lambda () #f) #f (lambda () (load-jolt-file path)) (set-chez-ns! saved))))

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
    (load-namespace* target force-named?)))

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
;; (the AOT worker spawn) mean the process cwd. Windows runs `system` through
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
             (not (sa-profile-instrumenting?))
             (not (jolt-frames-instrumenting?))
             (not (ldr-source-only?))
             (aot-runtime-fingerprint)
             (aot-cache-usable?))
        (string-append (aot-cache-subdir) "/loader")
        jolt-nil)))
;; Compile-time state every private artifact shares with the host's: the data
;; readers (their fns run while the source is read) and the linkage posture.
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
;; key — defined at a REPL, say — which a consumer cannot be cached against.
(def-var! "jolt.host" "host-ns-digest"
  (lambda (n)
    (let* ((name (jolt-str-render-one n))
           (f (find-ns-file name)))
      (cond ((and f (ldr-install-file? f)) "rt")
            (f (number->string (aot-ns-digest name) 16))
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
        (parameterize ((jolt-aot-capture #f) (jolt-aot-tier0-tee #f) (aot-dep-sink #f) (io-file-read-sink #f))
          (jolt-invoke0 thunk)
          (jolt-list jolt-nil (jolt-list) (jolt-list)))
        (let ((cap (open-output-string))
              (sink (aot-new-dep-sink))
              (reads (vector '())))
          (parameterize ((jolt-aot-capture cap)
                         (jolt-aot-tier0-tee #f)
                         ;; a host file loaded while this compiles tees nothing
                         (jolt-aot-capture-file #f)
                         (aot-dep-sink sink)
                         (io-file-read-sink reads))
            (jolt-invoke0 thunk))
          (let ((s (get-output-string cap)))
            (jolt-list (if (fx=? 0 (string-length s)) jolt-nil s)
                       (apply jolt-list (vector-ref sink 0))
                       (apply jolt-list (vector-ref reads 0))))))))
;; Publish CAPTURED as BASE.so (with BASE.scm beside it), the way the host cache
;; publishes: a temp file renamed into place, so a reader sees a whole artifact
;; or none; compiled by the AOT worker when one runs, else here. TOKEN is the
;; completion marker the artifact sets as its last act. Best effort — a failure
;; only misses again next time.
(def-var! "jolt.host" "publish-loader-artifact!"
  (lambda (base captured token)
    (let* ((base (jolt-str-render-one base))
           (scm (string-append base ".scm"))
           (so (string-append base ".so"))
           (pid (number->string (get-process-id)))
           (tmp-scm (string-append base ".tmp" pid ".scm"))
           (tmp-so (string-append base ".tmp" pid ".so")))
      (guard (e (else (aot-info (string-append "could not cache " base (ldr-condition-suffix e)))
                      (delete-file tmp-scm #f) (delete-file tmp-so #f)))
        (aot-mkdir-p (path-parent base))
        (let ((out (open-output-file tmp-scm 'replace)))
          (put-string out captured)
          (put-string out (format "\n(aot-mark-complete! ~s)\n" (jolt-str-render-one token)))
          (close-output-port out))
        (rename-replace! tmp-scm scm)
        (if (aot-enqueue-compile! scm so)
            (aot-info (string-append "queued " base))
            (begin
              (parameterize ((current-output-port (open-output-string)))
                (sa-compile-file scm tmp-so #f))
              (rename-replace! tmp-so so)))))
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
      (parameterize ((aot-dep-sink #f) (io-file-read-sink #f)
                     (jolt-aot-capture #f) (jolt-aot-tier0-tee #f))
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
;; walks (Chez's directory-list answers it reversed).
(def-var! "jolt.host" "list-dir"
  (lambda (p)
    (let ((p (host-user-path p)))
      (if (file-directory? p)
          (guard (e (#t jolt-nil)) (list->cseq (reverse (directory-list p))))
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
      (if bv (utf8->string bv) jolt-nil))))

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
        (io-note-file-read! (car (resource-candidate root name)))))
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

;; --- per-form compile cache -----------------------------------------------------
;; The namespace cache above serves a namespace whose source is unchanged, and
;; steps aside on :reload. Editing one form of a namespace, or reloading it,
;; recompiles every form, and the Chez compile is about half of each form's cost.
;; Each form's emitted text is the whole input to that compile: a form compiles
;; to the same text wherever it sits (compile-eval.ss name frames), the traced
;; path's source objects name a table derived from that text
;; (source-registry.ss), and the runtime, the trace mode and guarded inlining
;; each have a generation of their own (aot-generation-dir). So the compiled
;; code is stored under the text and reused when the same text comes back.
;;
;; An entry is "jfc1\n", a 4-byte header length, the header (the compile
;; parameters and the text itself) and the fasl. A hit compares the stored
;; header with the current one byte by byte before it loads anything, so a hash
;; collision in the file name costs a miss, never the wrong code.
;;
;; Only a form that jolt-eval-top-form (rt.ss) would compile -- one holding a
;; lambda or a loop -- is stored. Any other is glue that Chez's interpreter runs
;; for less than loading a fasl of it would cost, so it is interpreted on every
;; load and the cache neither stores it nor counts it as a miss; its one cost
;; here is the lookup that finds no entry.
;;
;; Text seen for the first time in this process runs through plain eval and is
;; not stored: a first load, a one-off REPL eval, never pays for the compile to
;; a fasl or the write. Text the process has compiled before (a reload, a form
;; re-evaluated) is stored, and storing costs more than the eval it replaces
;; (Chez's eval interprets simple forms where compile-to-port generates code
;; for every one, and the entry is a file), so it goes to the namespace cache's
;; worker process as a job (aot-enqueue-job!): the form runs through plain eval
;; here, and the worker rebuilds its datum from the text (formc-datum),
;; compiles it under this process's settings and publishes the entry by rename,
;; so a reader sees an entry whole or not at all. Where no worker can start
;; (source mode, JOLT_AOT_ASYNC=0) the form compiles here, to a fasl that it
;; then runs. The next process to compile that text, or this one on a later
;; reload, loads the entry. Off where the namespace cache is
;; off (JOLT_AOT_CACHE=0, which the source-mode bin/jolt sets), with
;; JOLT_FORM_CACHE=0, and while jolt.profile or jolt.debug instrument, since
;; that code is compiled under instrumentation.
(define formc-magic (string->utf8 "jfc1\n"))
(define formc-hits 0)
(define formc-misses 0)
(define formc-stores 0)
(define formc-queued 0)   ; stores handed to the worker
;; text hashes this process has compiled, for the second-chance admission
;; above: -> #f the first time, then seen, then queued once a job for it went
;; to the worker. A text is queued once per process (a reload outrunning the
;; worker would queue it again and again); a miss on a text compiled here
;; stores again, since its entry may be gone or damaged.
(define formc-seen (make-eqv-hashtable))
(define formc-seen-mutex (make-mutex))
(define (formc-sighting! h)
  (jolt-with-mutex formc-seen-mutex
    (or (hashtable-ref formc-seen h #f)
        (begin (when (fx>=? (hashtable-size formc-seen) 200000) (hashtable-clear! formc-seen))
               (hashtable-set! formc-seen h 'seen)
               #f))))
(define (formc-queued! h)
  (jolt-with-mutex formc-seen-mutex (hashtable-set! formc-seen h 'queued)))
(define (formc-enabled?)
  (and (aot-cache-enabled?)
       (not (aot-env-off? "JOLT_FORM_CACHE"))
       (not (sa-profile-instrumenting?))
       (not (jolt-frames-instrumenting?))
       (aot-runtime-fingerprint)
       #t))
(define (formc-header scm traced?)
  (string->utf8
   (string-append (if traced? "t " "u ")
                  (format "~s" (sa-compile-settings))
                  "\n" scm)))
(define (formc-path scm)
  (let ((h (jolt-text-hash60 scm)))
    (string-append (aot-generation-dir) "/forms/"
                   (number->string (modulo h 256) 16) "/"
                   (number->string h 36) "-" (number->string (string-length scm) 36))))
;; The entry's fasl as a port positioned at it, or #f when there is no entry or
;; it was stored for other text or parameters.
(define (formc-lookup path hdr-of)
  (and (file-exists? path)
       (guard (e (#t #f))
         (let* ((hdr (hdr-of))
                (bv (call-with-port (open-file-input-port path) get-bytevector-all))
                (m (bytevector-length formc-magic))
                (n (bytevector-length hdr)))
           (and (bytevector? bv)
                (fx>=? (bytevector-length bv) (fx+ m 4 n))
                (let loop ((i 0))
                  (or (fx=? i m)
                      (and (fx=? (bytevector-u8-ref bv i) (bytevector-u8-ref formc-magic i))
                           (loop (fx+ i 1)))))
                (= (bytevector-u32-ref bv m (endianness big)) n)
                (let ((off (fx+ m 4)))
                  (let loop ((i 0))
                    (or (fx=? i n)
                        (and (fx=? (bytevector-u8-ref bv (fx+ off i)) (bytevector-u8-ref hdr i))
                             (loop (fx+ i 1))))))
                (let ((p (open-bytevector-input-port bv)))
                  (set-port-position! p (fx+ m 4 n))
                  p))))))
;; bucket directories this process has made, so a store does not mkdir -p each time
(define formc-dirs (make-hashtable string-hash string=?))
;; TMP-SUFFIX names the temporary: a worker's is ".part<pid>", the name the
;; sweep of a dead worker deletes (aot-sweep-dead-workers!), and a store in
;; process adds the thread, since several may load at once.
(define (formc-store! path hdr fasl . tmp-suffix)
  (guard (e (#t #f))
    (let ((dir (path-parent path)))
      (unless (hashtable-ref formc-dirs dir #f)
        (aot-mkdir-p dir)
        (hashtable-set! formc-dirs dir #t)))
    (let ((tmp (string-append path
                              (if (pair? tmp-suffix)
                                  (car tmp-suffix)
                                  (string-append ".part" (number->string (get-process-id))
                                                 "-" (number->string (get-thread-id))))))
          (len (make-bytevector 4)))
      (bytevector-u32-set! len 0 (bytevector-length hdr) (endianness big))
      (let ((out (open-file-output-port tmp (file-options no-fail))))
        (guard (e (#t (close-port out) (raise e)))
          (put-bytevector out formc-magic)
          (put-bytevector out len)
          (put-bytevector out hdr)
          (put-bytevector out fasl))
        (close-port out))
      (rename-replace! tmp path)
      (formc-prune-once! (path-parent (path-parent path))))))

;; The entries are keyed by content and nothing replaces one, so every text a
;; process compiled twice (each edit-and-reload at a REPL) would stay for the
;; life of a jolt version, in a cache every project shares. A process that
;; stores sweeps its generation's forms/ once, after its first store: past
;; JOLT_FORM_CACHE_MAX_MB (256 by default) the oldest entries go until it is
;; under three quarters of that. Oldest by store time: an entry still in use
;; that goes is stored again the next time a process compiles its text twice.
;; A temporary left by a store that died (.part…) goes once it is an hour old.
(define formc-pruned? #f)
(define formc-prune-mutex (make-mutex))
(define (formc-max-bytes)
  (let* ((v (getenv "JOLT_FORM_CACHE_MAX_MB"))
         (n (and v (string->number v))))
    (* (if (and n (>= n 0)) n 256) 1024 1024)))
(define (formc-prune-once! forms-dir)
  (when (jolt-with-mutex formc-prune-mutex
          (and (not formc-pruned?) (begin (set! formc-pruned? #t) #t)))
    (formc-prune! forms-dir (formc-max-bytes))))
(define (formc-part-name? f)
  (let ((n (string-length f)))
    (let loop ((i 0))
      (and (fx<=? (fx+ i 5) n)
           (or (string=? (substring f i (fx+ i 5)) ".part") (loop (fx+ i 1)))))))
(define (formc-prune! forms-dir max-bytes)
  (guard (e (#t #f))
    (let ((now (sa-epoch-ms)) (entries '()) (total 0))
      (for-each
        (lambda (b)
          (let ((bd (string-append forms-dir "/" b)))
            (when (file-directory? bd)
              (for-each
                (lambda (f)
                  (let ((fp (string-append bd "/" f)))
                    (guard (e (#t #f))
                      (let ((mt (sa-file-mtime-ms fp)))
                        (if (formc-part-name? f)
                            (when (> (- now mt) 3600000) (delete-file fp #f))
                            (let ((sz (sa-file-size fp)))
                              (set! total (+ total sz))
                              (set! entries (cons (vector mt sz fp) entries))))))))
                (directory-list bd)))))
        (if (file-directory? forms-dir) (directory-list forms-dir) '()))
      (when (> total max-bytes)
        (let loop ((es (sort (lambda (a b) (< (vector-ref a 0) (vector-ref b 0))) entries))
                   (total total))
          (when (and (pair? es) (> total (quotient (* 3 max-bytes) 4)))
            (delete-file (vector-ref (car es) 2) #f)
            (loop (cdr es) (- total (vector-ref (car es) 1)))))))))
;; What SCM compiles as: its datum with the deferral marks rewritten
;; (jolt-prepare-top-form), and whether jolt-eval-top-form would compile it.
(define (formc-prepare scm traced? name)
  (parameterize ((dfi-cache-key (cons traced? name)))
    (jolt-prepare-top-form (jolt-ce-scm-datum scm traced? name))))
(define (formc-datum scm traced? name)
  (let-values (((form compile?) (formc-prepare scm traced? name))) form))
;; Compile DATUM, prepared from SCM, to a fasl under the current settings
;; -> (values header fasl).
(define (formc-compile scm traced? datum)
  (let-values (((p get) (open-bytevector-output-port)))
    (compile-to-port (list datum) p)
    (values (formc-header scm traced?) (get))))
;; A worker job: (form PATH SCM TRACED? NAME SETTINGS), SETTINGS as
;; sa-compile-settings answered in the process that queued it. The worker
;; compiles under those settings, and the header it stores records the
;; settings it actually ran under, so a setting it could not reproduce makes an
;; entry that never hits rather than one that lies.
(define (formc-job? x)
  (and (pair? x) (eq? (car x) 'form) (list? x) (fx=? (length x) 6)
       (string? (list-ref x 1)) (string? (list-ref x 2)) (boolean? (list-ref x 3))
       (or (string? (list-ref x 4)) (not (list-ref x 4))) (list? (list-ref x 5))))
(define (formc-run-job! job)
  (let ((path (list-ref job 1)) (scm (list-ref job 2))
        (traced? (list-ref job 3)) (name (list-ref job 4)))
    (guard (e (else (when (jolt-warnings?)
                      (display "jolt: aot worker: a form compile failed\n" (current-error-port)))))
      (sa-call-with-compile-settings (list-ref job 5)
        (lambda ()
          (unless (formc-lookup path (lambda () (formc-header scm traced?)))
            (let-values (((hdr fasl) (parameterize ((current-output-port (open-output-string)))
                                       (formc-compile scm traced? (formc-datum scm traced? name)))))
              (formc-store! path hdr fasl
                         (string-append ".part" (number->string (get-process-id)))))))))))
;; Ordinary top-level forms execute directly from IR closures
;; in host/chez/interp.ss without emitting Scheme text, bypassing this text-keyed
;; form cache. Forms that punt from Tier-0 (e.g. direct-linking, FFI) still flow
;; through jolt-form-cache-run.
(define (jolt-form-cache-run scm traced? name)
  (if (not (formc-enabled?))
      (jolt-eval-top-form (jolt-ce-scm-datum scm traced? name))
      (let* ((path (formc-path scm))
             (hit (formc-lookup path (lambda () (formc-header scm traced?)))))
        (if hit
            (begin (set! formc-hits (+ formc-hits 1))
                   (load-compiled-from-port hit))
            (let-values (((datum compile?) (formc-prepare scm traced? name)))
              (cond
                ((not compile?) (interpret datum (interaction-environment)))
                (else
                 (set! formc-misses (+ formc-misses 1))
                 (cond
                   ((memq (formc-sighting! (jolt-text-hash60 scm)) '(#f queued))
                    (eval datum (interaction-environment)))
                   ((aot-enqueue-job! (list 'form path scm traced? name (sa-compile-settings)))
                    (formc-queued! (jolt-text-hash60 scm))
                    (set! formc-queued (+ formc-queued 1))
                    (eval datum (interaction-environment)))
                   (else
                    ;; no worker: compile here once, store it, and run what was stored
                    (let-values (((hdr fasl) (formc-compile scm traced? datum)))
                      (set! formc-stores (+ formc-stores 1))
                      (formc-store! path hdr fasl)
                      (load-compiled-from-port (open-bytevector-input-port fasl))))))))))))
;; --- deferred fn bodies --------------------------------------------------------
;; A top-level (defn …) loads as glue (rt.ss jolt-eval-top-form): the def runs
;; interpreted and its body, a deferred stand-in, compiles on the first call
;; (deferred-fn-force!). That compile is most of what a defn costs, so it goes
;; through the cache too, under the body's own text: (lambda (NAME…) BODY) as
;; printed, with the trace mode, the compile settings and the marker table's
;; name (a traced body's source objects name it) in the header, which a hit
;; compares whole as the form entries' does. A body compiled once in a process
;; runs through plain eval; one compiled again (a reload calling it) is
;; compiled to a fasl here, stored, and run from it, so the next process loads
;; it. Compiled here and not by the worker: a traced body's source objects are
;; offsets into its form's text, which the body's own text cannot reproduce.
(define formc-deferred-hits 0)
(define formc-deferred-stores 0)
(define (formc-deferred-header key form)
  (string->utf8
   (string-append "d " (if (car key) "t " "u ")
                  (format "~s" (sa-compile-settings)) "
"
                  (let ((nm (cdr key))) (if (string? nm) nm "")) "
"
                  (format "~s" (if (annotation? form) (annotation-stripped form) (formc-strip form))))))
;; FORM without annotations: (lambda NAMES BODY) is a fresh list over a BODY as
;; read, which is annotated on the traced path.
(define (formc-strip x)
  (cond ((annotation? x) (annotation-stripped x))
        ((pair? x) (cons (formc-strip (car x)) (formc-strip (cdr x))))
        ((vector? x) (vector-map formc-strip x))
        (else x)))
(define (formc-deferred-compile code)
  (let ((key (deferred-code-cache code)) (form (deferred-code-form code)))
    (if (not (and key (formc-enabled?)))
        (eval form (interaction-environment))
        (let* ((hdr (formc-deferred-header key form))
               (h (jolt-text-hash60 (utf8->string hdr)))
               (path (string-append (aot-generation-dir) "/forms/"
                                    (number->string (modulo h 256) 16) "/d"
                                    (number->string h 36) "-"
                                    (number->string (bytevector-length hdr) 36)))
               (hit (formc-lookup path (lambda () hdr))))
          (cond
            (hit (set! formc-deferred-hits (+ formc-deferred-hits 1))
                 (load-compiled-from-port hit))
            ((not (formc-sighting! h)) (eval form (interaction-environment)))
            (else
             (let-values (((p get) (open-bytevector-output-port)))
               (compile-to-port (list form) p)
               (let ((fasl (get)))
                 (set! formc-deferred-stores (+ formc-deferred-stores 1))
                 (formc-store! path hdr fasl)
                 (load-compiled-from-port (open-bytevector-input-port fasl))))))))))
(jolt-deferred-compile-install! formc-deferred-compile)

;; A built app without the compiler has no compile-eval.ss and so no seam to
;; install into (probed by name, like jolt-compile-eval-form above).
(let ((install (sa-baked-global 'jolt-ce-run-datum-install!)))
  (when (procedure? install) (install jolt-form-cache-run)))
;; this process's counts, for the worker smoke (test/chez/form-cache-worker-smoke.sh)
(def-var! "jolt.host" "form-cache-stats"
  (lambda ()
    (jolt-hash-map (keyword #f "hits") formc-hits (keyword #f "misses") formc-misses
                   (keyword #f "stores") formc-stores (keyword #f "queued") formc-queued)))

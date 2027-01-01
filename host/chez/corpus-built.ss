;; corpus-built.ss — what a row of the corpus answers in a binary, for run-corpus.ss under
;; JOLT_CORPUS_BUILT=1.
;;
;; `jolt build` loads a program, types it as a whole and emits it for a closed world: calls
;; go straight to the fns, and small fns are copied into their callers. The binary runs
;; that in a process that has not loaded the program. So does this, in one process, with
;; the world reset between the load and the run. Not covered: what Chez's own optimizer
;; makes of the text under a build's parameters, and a row that makes a namespace, which a
;; build reads from a file of its own. Such a row answers as a run.
;;
;; Loaded by run-corpus.ss, once it has its snapshot of the world (zj-reset!, zj-ns-base).

(load "host/chez/png.ss")
(load "host/chez/loader.ss")
(load "host/chez/java/ffi.ss")
(set-source-roots! ldr-install-roots)
(load "host/chez/build.ss")
(zj-reset!)   ; the rows run with no loader: back to the require of the snapshot

(define cb-core-records (dce-blob-records "host/chez/seed/prelude.ss"))
(define cb-built 0)
(define cb-as-run 0)

;; Rows that rightly answer otherwise in a binary. It has no macros left to expand, so one
;; that counts the calls of its expander gets 0. A call of a fn that the program defines
;; once, or of core's, does not see a with-redefs of it.
(define cb-other-in-binary
  '("a top-level macro call runs its expander once"
    "each macro in a top-level expansion chain runs once"
    "a macro expanding to do runs its expander once"
    "a macro expanding to false runs its expander once"
    "with-redefs"
    "with-redefs rebinds"
    "with-redefs-fn"
    "a redef is visible to a thread that did not inherit it"
    "with-redefs on deref reaches @ inside a fn"
    "one-argument str goes through the var, so with-redefs reaches it, inline and from a defn"))

;; The row as the file of a program, with the forms of its do at top level. Each row has a
;; file of its own: the classes of fns and reifies are named by file and position.
(define cb-row 0)
(define (cb-write-row! src)
  (set! cb-row (+ cb-row 1))
  (let ((file (string-append (host-temp-dir) "/row" (number->string cb-row) ".clj"))
        (n (string-length src)))
    (call-with-output-file file
      (lambda (p)
        (put-string p (if (and (> n 5) (string=? (substring src 0 4) "(do "))
                          (substring src 4 (- n 1))
                          src))))
    file))

;; What earlier rows defined, which is not in the process of this one. A type this row
;; defines by the name of theirs is not a type defined twice (records.ss
;; chez-redefined-type-tbl), and a literal of its def not theirs (rt.ss jolt-site-const,
;; which a build keys by the def's name).
(define cb-base-types (hashtable-copy chez-tag-desc #t))
(define (cb-forget-rows!)
  (jolt-with-mutex rec-tbl-mu
    (vector-for-each
      (lambda (tag)
        (unless (hashtable-contains? cb-base-types tag) (hashtable-delete! chez-tag-desc tag)))
      (hashtable-keys chez-tag-desc))
    (hashtable-clear! chez-redefined-type-tbl))
  (jolt-with-mutex site-const-mu (hashtable-clear! site-const-tbl)))

(define-syntax cb-quietly
  (syntax-rules ()
    ((_ e) (parameterize ((current-output-port (open-output-string))
                          (current-error-port (open-output-string)))
             (jolt-with-entry-vars (lambda () e))))))

(define (cb-load file)
  (cb-quietly (parameterize ((ldr-source-only? #t)) (load-jolt-file file))))

;; The Scheme text a release build makes of FILE, a string per form.
(define (cb-emit file)
  (define (typed-from nodes)
    (let-values (((open escapes) (dce-wp-by-name nodes '() cb-core-records "user/-main")))
      (values (and (not open) nodes) escapes)))
  (bld-call-emitting "release" #t '("user")
    (lambda ()
      (for-each (lambda (p) (ei-set-cached! (car p) (cdr p)))
                (bld-wp-infer! (list (cons "user" file)) typed-from #f (lambda (converged?) #t)))
      (bld-seed-name-counters! "user" 'emit)
      (ei-with-source-file file
        (lambda () (map dce-rec-str (ei-emit-ns-records "user" (ldr-read-source file))))))))

(define (cb-run text)
  (let ((p (open-input-string text)))
    (let loop ((v jolt-nil))
      (let ((form (read p))) (if (eof-object? form) v (loop (eval form)))))))

(define (cb-made-ns?)
  (or (not (string=? (chez-current-ns) "user"))
      (exists (lambda (k) (not (or (string=? k "user") (hashtable-ref zj-ns-base k #f))))
              (vector->list (hashtable-keys ns-registry)))))
;; Did the compiler refuse the program? Then no build gets as far as emitting it.
(define cb-ex-data (var-deref "clojure.core" "ex-data"))
(define cb-kw-phase (keyword "clojure.error" "phase"))
(define (cb-compile-error? e)
  (let ((data (jolt-invoke cb-ex-data (jolt-unwrap-throw e))))
    (and (pmap? data) (not (jolt-nil? (jolt-get data cb-kw-phase))))))

;; The value of the program SRC in a binary.
(define (cb-eval src)
  (cb-forget-rows!)
  (parameterize ((jolt-macro-log (make-eq-hashtable)))
    (let* ((file (cb-write-row! src))
           (failure #f)
           (v (guard (e (#t (set! failure e) jolt-nil)) (cb-load file))))
      (cond
        ((cb-made-ns?) (set! cb-as-run (+ cb-as-run 1)) (if failure (raise failure) v))
        ((and failure (cb-compile-error? failure)) (raise failure))
        (else
         (let ((text (cb-quietly (cb-emit file))))
           (set! cb-built (+ cb-built 1))
           (zj-reset!)
           (cb-quietly (fold-left (lambda (v text) (cb-run text)) jolt-nil text))))))))

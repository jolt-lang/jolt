;; gen-boot.ss — write host/gambit/boot-<profile>.ss for a build profile.
;;
;; Run on CHEZ from the repo root (make gambitweb PROFILE=... does this):
;;   chez --script host/gambit/gen-boot.ss repl
;;
;; Gambit resolves ##include at expansion time, so which files a build carries
;; cannot be a runtime choice — the boot has to be generated. Same reasoning as
;; the seed and records-gambit.ss: derive it on Chez, check nothing by hand.
;;
;; boot.ss owns the load order; profiles.ss says which of its files are optional
;; and which profile keeps which groups. Excluded files are dropped from the
;; include list, and every clojure.core name they define is bound to a raise
;; naming the group — read out of the files themselves, so the error surface
;; cannot drift from the code.

(import (chezscheme))
(print-brackets #f)

(define args (command-line-arguments))
(define profile-name
  (if (null? args)
      (begin (display "usage: gen-boot.ss <profile>\n") (exit 1))
      (string->symbol (car args))))

(define (read-all f)
  (with-input-from-file f
    (lambda ()
      (let loop ((acc '()))
        (let ((x (read)))
          (if (eof-object? x) (reverse acc) (loop (cons x acc))))))))

;; ---- profiles.ss -----------------------------------------------------------

(define spec (read-all "host/gambit/profiles.ss"))

(define (section name)
  (let loop ((fs spec))
    (cond ((null? fs) (error 'gen-boot "section missing from profiles.ss" name))
          ((and (pair? (car fs)) (eq? (caar fs) name)) (cdar fs))
          (else (loop (cdr fs))))))

(define group-specs (section 'groups))     ; (name label (file ...))
(define profile-specs (section 'profiles)) ; (name (group ...))

(define (profile-names) (map car profile-specs))

(define kept-groups
  (let loop ((ps profile-specs))
    (cond ((null? ps)
           (display "gen-boot: unknown profile ")
           (display profile-name)
           (display "; profiles.ss lists ")
           (write (profile-names))
           (newline)
           (exit 1))
          ((eq? (caar ps) profile-name) (cadar ps))
          (else (loop (cdr ps))))))

(define excluded-groups
  (let loop ((gs group-specs) (acc '()))
    (cond ((null? gs) (reverse acc))
          ((memq (caar gs) kept-groups) (loop (cdr gs) acc))
          (else (loop (cdr gs) (cons (car gs) acc))))))

;; A group is (name label FILES [(inert ...)]) or (name label SEED-SPEC). A seed
;; spec names part of the minted seed instead of files: (seed-ns "ns" ...) for
;; whole namespaces, (seed-call "ns" "name") for the top-level calls of one var
;; (core's docstrings are one call per var), (seed-dead "ns/name" ...) for vars
;; this profile never calls, which takes with them every seed def that only
;; they reach. Those leave the seed itself, so they
;; cost nothing to exclude and need no stubs: a var they would have defined is
;; simply not there.
(define (seed-group? g)
  (and (pair? (caddr g)) (memq (car (caddr g)) '(seed-ns seed-call seed-dead))))
(define (group-files g) (if (seed-group? g) '() (caddr g)))

(define excluded-files
  (apply append (map group-files excluded-groups)))

;; (inert name ...) after a group's files: constructors the seed calls while it
;; LOADS (a #"..." literal in a fn body is built when its def runs). A raising
;; stub there would fail the whole def and leave its var unbound, so these
;; return a stand-in instead: a procedure that raises the excluded message when
;; anything uses it. The reader's own entry (jolt-re-pattern) still raises, so a
;; literal a user types reports the group at once.
(define (group-inert-names g)
  (let loop ((rest (cdddr g)))
    (cond ((null? rest) '())
          ((and (pair? (car rest)) (eq? (caar rest) 'inert)) (cdar rest))
          (else (loop (cdr rest))))))

;; ---- the names an excluded group takes with it ------------------------------
;; Scan for (def-var! "clojure.core" "name" — the one way a host file publishes
;; a core name, and how the emitted prelude publishes every one of them.

(define core-def-prefix
  (string-append "(def-var! " (string #\") "clojure.core" (string #\")
                 " " (string #\")))

(define (name-end text start)
  (let scan ((j start))
    (cond ((>= j (string-length text)) j)
          ((char=? (string-ref text j) (string-ref (string #\") 0)) j)
          (else (scan (+ j 1))))))

(define (file-core-names path)
  (let ((full (string-append "host/gambit/" path)))
    (if (not (file-exists? full))
        (list)
        (let ((text (call-with-input-file full (lambda (p) (get-string-all p)))))
          (let loop ((i 0) (acc (list)))
            (let ((hit (find-substring core-def-prefix text i)))
              (if (not hit)
                  (reverse acc)
                  (let* ((start (+ hit (string-length core-def-prefix)))
                         (end (name-end text start)))
                    (loop end (cons (substring text start end) acc))))))))))

(define (find-substring needle hay from)
  (let ((nl (string-length needle)) (hl (string-length hay)))
    (let loop ((i from))
      (cond ((> (+ i nl) hl) #f)
            ((string=? (substring hay i (+ i nl)) needle) i)
            (else (loop (+ i 1)))))))

;; A name the KEPT files also define is not missing — the kernel or another
;; group still provides it.
(define kept-names
  (let loop ((gs group-specs) (acc '()))
    (cond ((null? gs) acc)
          ((memq (caar gs) kept-groups)
           (loop (cdr gs) (append (apply append (map file-core-names (group-files (car gs)))) acc)))
          (else (loop (cdr gs) acc)))))

(define (missing-names-of group)
  (let ((names (apply append (map file-core-names (group-files group)))))
    ;; dedupe, and drop anything still provided elsewhere
    (let loop ((ns names) (seen '()) (acc '()))
      (cond ((null? ns) (reverse acc))
            ((member (car ns) seen) (loop (cdr ns) seen acc))
            ((member (car ns) kept-names) (loop (cdr ns) (cons (car ns) seen) acc))
            (else (loop (cdr ns) (cons (car ns) seen) (cons (car ns) acc)))))))

;; ---- write the boot --------------------------------------------------------

(define boot-lines
  (let ((p (open-input-file "host/gambit/boot.ss")))
    (let loop ((acc '()))
      (let ((l (get-line p)))
        (if (eof-object? l)
            (begin (close-port p) (reverse acc))
            (loop (cons l acc)))))))

(define (include-line? l)
  (find-substring "(##include \"" l 0))

(define (included-path l)
  (let* ((s (find-substring "\"" l 0))
         (start (+ s 1))
         (end (let scan ((j start))
                (if (char=? (string-ref l j) #\") j (scan (+ j 1))))))
    (substring l start end)))

(define boot-include-paths
  (let loop ((ls boot-lines) (acc (list)))
    (cond ((null? ls) (reverse acc))
          ((find-substring "(##include \"" (car ls) 0)
           (loop (cdr ls) (cons (included-path (car ls)) acc)))
          (else (loop (cdr ls) acc)))))

;; ---- the SCHEME-level names an excluded file takes with it -------------------
;; A booted file may call an excluded file's procedure directly, which no core
;; var covers: the reader builds a #"..." literal through jolt-re-pattern, and
;; the class model probes jolt-regex?. Same rule as the hand-written degradations
;; in host-vars.ss — a PREDICATE answers #f, because a value cannot be of a type
;; this build does not carry, and anything else raises.
;;
;; seed/ files are skipped: their defines are per-var mangled names reached only
;; through var cells, never called by name from a booted file.

(define (seed-file? path) (find-substring "seed/" path 0))

;; Only names WE define may be degraded. A vendored file defines standard-looking
;; helpers (irregex has its own vector-copy) that the host itself provides, and
;; shadowing one of those with a raise would break a build rather than describe
;; it. Vendored code is reached through our wrappers, which are ours to degrade.
(define (vendored-file? path) (find-substring "vendor/" path 0))
(define (degradable-file? path)
  (and (not (seed-file? path)) (not (vendored-file? path))))

(define (file-text path)
  (let ((full (string-append "host/gambit/" path)))
    (if (file-exists? full)
        (call-with-input-file full (lambda (p) (get-string-all p)))
        "")))

(define (token-end text start)
  (let scan ((j start))
    (cond ((>= j (string-length text)) j)
          ((memv (string-ref text j) (list #\space #\newline #\tab #\) #\()) j)
          (else (scan (+ j 1))))))

;; every name a file defines, either shape of define
;; define-record-type generates NAME?, which a define scan cannot see — the blind
;; spot that left jhost? unbound when the class model probed it. A record type
;; from an excluded file has no instances here, so its predicate is #f.
(define (file-record-predicates path)
  (let ((text (file-text path)))
    (let loop ((i 0) (acc (list)))
      (let ((hit (find-substring "(define-record-type " text i)))
        (if (not hit)
            (reverse acc)
            (let* ((after (+ hit (string-length "(define-record-type ")))
                   (start (if (and (< after (string-length text))
                                   (char=? (string-ref text after) #\())
                              (+ after 1)
                              after))
                   (end (token-end text start)))
              (loop end
                    (if (> end start)
                        (append (record-accessors text hit (substring text start end))
                                (cons (string-append (substring text start end) "?") acc))
                        acc))))))))

;; The accessors a define-record-type form generates (NAME-FIELD, and
;; NAME-FIELD-set! for a mutable one), read off the form itself. A kept file that
;; reads a field of an excluded record type needs a stub as much as one calling
;; the predicate does (printing.ss reads regex-t-source).
(define (record-accessors text at name)
  (let ((form (guard (e (#t #f)) (read (open-input-string (substring text at (string-length text)))))))
    (if (not (and (pair? form) (list? form)))
        '()
        (let ((fields (let find ((cl (cddr form)))
                        (cond ((null? cl) '())
                              ((and (pair? (car cl)) (eq? (caar cl) 'fields)) (cdar cl))
                              (else (find (cdr cl)))))))
          (apply append
            (map (lambda (f)
                   (let* ((mut? (and (pair? f) (eq? (car f) 'mutable)))
                          (fname (cond ((symbol? f) f) ((and (pair? f) (pair? (cdr f))) (cadr f)) (else #f))))
                     (if (not fname)
                         '()
                         (let ((acc (string-append name "-" (symbol->string fname))))
                           (if mut? (list acc (string-append acc "-set!")) (list acc))))))
                 fields))))))

;; Top-level defines only: a define at the start of a line. A helper defined
;; inside a procedure (irregex's err, regex.ss's scan) is no global, and stubbing
;; one bound a top-level `char` and `group` that nothing should see.
(define (line-start? text i)
  (or (= i 0) (char=? (string-ref text (- i 1)) #\newline)))

(define (file-defines path)
  (let ((text (file-text path)))
    (let loop ((i 0) (acc (list)))
      (let ((hit (let next ((j i))
                   (let ((h (find-substring "(define " text j)))
                     (cond ((not h) #f)
                           ((line-start? text h) h)
                           (else (next (+ h 1))))))))
        (if (not hit)
            (reverse acc)
            (let* ((after (+ hit (string-length "(define ")))
                   (start (if (and (< after (string-length text))
                                   (char=? (string-ref text after) #\())
                              (+ after 1)
                              after))
                   (end (token-end text start)))
              (loop end
                    (if (> end start) (cons (substring text start end) acc) acc))))))))

(define kept-text
  (let loop ((ls boot-include-paths) (acc (list)))
    (cond ((null? ls) (apply string-append (reverse acc)))
          ((or (member (car ls) excluded-files) (seed-file? (car ls))) (loop (cdr ls) acc))
          (else (loop (cdr ls) (cons (file-text (car ls)) acc))))))

(define kept-defines
  (let loop ((ls boot-include-paths) (acc (list)))
    (cond ((null? ls) acc)
          ((member (car ls) excluded-files) (loop (cdr ls) acc))
          (else (loop (cdr ls) (append (file-defines (car ls)) acc))))))

(define (predicate-name? n)
  (let ((len (string-length n)))
    (and (> len 0) (char=? (string-ref n (- len 1)) #\?))))

;; NAME as a whole token, not inside a longer one: "rf" matched inside every
;; "transform" and "err" inside every "error".
(define (token-char? c)
  (not (memv c (list #\space #\newline #\tab #\( #\) #\' #\` #\, #\" #\;))))
(define (find-word name text)
  (let ((nl (string-length name)) (tl (string-length text)))
    (let loop ((i 0))
      (let ((h (find-substring name text i)))
        (cond ((not h) #f)
              ((and (or (= h 0) (not (token-char? (string-ref text (- h 1)))))
                    (or (= (+ h nl) tl) (not (token-char? (string-ref text (+ h nl))))))
               h)
              (else (loop (+ h 1))))))))

;; Inert names come first and always: the seed calls them, and the seed is no
;; part of kept-text.
(define (scheme-degradations-of group)
  (let loop ((fs (group-files group)) (acc (reverse (group-inert-names group))))
    (if (null? fs)
        (reverse acc)
        (loop (cdr fs)
              (let inner ((ns (if (degradable-file? (car fs))
                                  (append (file-defines (car fs))
                                          (file-record-predicates (car fs)))
                                  (list)))
                          (acc acc))
                (cond ((null? ns) acc)
                      ((member (car ns) kept-defines) (inner (cdr ns) acc))
                      ((member (car ns) acc) (inner (cdr ns) acc))
                      ((find-word (car ns) kept-text)
                       (inner (cdr ns) (cons (car ns) acc)))
                      (else (inner (cdr ns) acc))))))))

(define out-path (string-append "host/gambit/boot-" (symbol->string profile-name) ".ss"))
(define out (open-output-file out-path 'replace))

(put-string out (string-append
  ";; boot-" (symbol->string profile-name) ".ss — GENERATED by host/gambit/gen-boot.ss\n"
  ";; from boot.ss + profiles.ss. Do not edit; regenerate.\n;;\n"
  ";; profile: " (symbol->string profile-name) "\n"))
(put-string out ";; groups kept:")
(for-each (lambda (g) (put-string out (string-append " " (symbol->string g)))) kept-groups)
(put-string out (if (null? kept-groups) " (kernel only)\n" "\n"))
(put-string out ";; groups excluded:")
(for-each (lambda (g) (put-string out (string-append " " (symbol->string (car g)))))
          excluded-groups)
(put-string out (if (null? excluded-groups) " none\n\n" "\n\n"))

;; ---- declarations ----------------------------------------------------------
;; The bundle is ONE compilation unit, so a declare here covers all of it. With
;; standard-bindings and extended-bindings gsc may open-code car, vector-ref,
;; fx+ and the rest instead of calling each through its global: every such call
;; was its own continuation block in the js output. Measured on the full
;; profile: 95 MB -> 73 MB raw, 10.1 MB -> 8.0 MB gzipped.
;;
;; A name the runtime REDEFINES must not be open-coded, or calls would bypass the
;; redefinition (irregex brings its own filter, fold and vector-copy; prelude-
;; shims its own gensym and keyword?). So every name any booted file defines or
;; set!s is opted out, nested defines included: opting out a name gsc does not
;; know costs nothing, and missing one is a silent wrong answer. Not `block`:
;; it lets gsc inline across the unit and took the bundle to 200 MB.
(define (prefix-at? text i p)
  (let ((pl (string-length p)) (tl (string-length text)))
    (and (<= (+ i pl) tl)
         (let loop ((k 0))
           (or (= k pl)
               (and (char=? (string-ref text (+ i k)) (string-ref p k))
                    (loop (+ k 1))))))))

(define (symbol-token? t)
  (and (> (string-length t) 0)
       (not (char-numeric? (string-ref t 0)))
       (let loop ((k 0))
         (or (= k (string-length t))
             (and (let ((c (string-ref t k)))
                    (or (char-alphabetic? c) (char-numeric? c)
                        (memv c (string->list "!$%&*+-./:<=>?@^_~"))))
                  (loop (+ k 1)))))))

(define binding-forms '("(define " "(define-syntax " "(define-macro " "(set! "))

(define (text-bound-names text)
  (let ((tl (string-length text)))
    (let loop ((i 0) (acc '()))
      (cond
        ((>= i tl) acc)
        ((not (char=? (string-ref text i) #\()) (loop (+ i 1) acc))
        ((prefix-at? text i "(define-record-type ")
         (let* ((after (+ i (string-length "(define-record-type ")))
                (start (if (and (< after tl) (char=? (string-ref text after) #\()) (+ after 1) after))
                (end (token-end text start))
                (name (substring text start end)))
           (loop end (append (list name (string-append name "?") (string-append "make-" name))
                             (record-accessors text i name)
                             acc))))
        ((let find ((fs binding-forms))
           (cond ((null? fs) #f) ((prefix-at? text i (car fs)) (car fs)) (else (find (cdr fs)))))
         => (lambda (f)
              (let* ((after (+ i (string-length f)))
                     (start (if (and (< after tl) (char=? (string-ref text after) #\()) (+ after 1) after))
                     (end (token-end text start)))
                (loop end (cons (substring text start end) acc)))))
        (else (loop (+ i 1) acc))))))

(define declared-names
  (let ((seen (make-hashtable string-hash string=?)))
    (for-each
      (lambda (path)
        (for-each (lambda (n) (when (symbol-token? n) (hashtable-set! seen n #t)))
                  (text-bound-names (file-text path))))
      ;; excluded files too: their stubs are defined in this boot under the same names
      (cons "boot.ss" boot-include-paths))
    (list-sort string<? (vector->list (hashtable-keys seen)))))

(define (put-name-list names)
  (let loop ((ns names) (col 4))
    (unless (null? ns)
      (let ((w (+ 1 (string-length (car ns)))))
        (if (> (+ col w) 100)
            (begin (put-string out "\n    ") (loop ns 4))
            (begin (put-string out " ") (put-string out (car ns)) (loop (cdr ns) (+ col w))))))))

(put-string out (string-append ";; " (number->string (length declared-names))
                               " names opted out of open-coding: see gen-boot.ss\n"))
(put-string out "(declare (standard-bindings) (extended-bindings)\n  (not standard-bindings")
(put-name-list declared-names)
(put-string out ")\n  (not extended-bindings")
(put-name-list declared-names)
(put-string out "))\n\n")

;; A group's Scheme-level stubs go where its files would have been included, so
;; a kept file loaded after that point, and the seed, see them bound. At the end
;; of the boot they were still unbound while the seed loaded, and every def that
;; built a #"..." literal failed quietly (clojure.pprint/PrettyWriter among them,
;; which then broke println).
(define (inert-list-name g)
  (string-append "profile-inert-" (symbol->string (car g))))

(define (write-scheme-stubs g)
  (let ((snames (scheme-degradations-of g)))
    (unless (null? snames)
      (put-string out (string-append "\n;; " (symbol->string (car g))
                                     " — direct callers in booted files\n"))
      ;; the stand-ins the inert constructors hand out, so the group's own
      ;; predicates know them: code that asks (jolt-regex? x) then goes on to an
      ;; operation, whose stub names the group, instead of treating the stand-in
      ;; as some other value and failing on it
      (unless (null? (group-inert-names g))
        (put-string out (string-append "(define " (inert-list-name g) " '())\n")))
      (for-each
        (lambda (n)
          (cond
            ((and (predicate-name? n) (pair? (group-inert-names g)))
             (put-string out (string-append "(define (" n " x . args) (and (memq x "
                                            (inert-list-name g) ") #t))\n")))
            ((predicate-name? n)
             (put-string out (string-append "(define (" n " . args) #f)\n")))
            ((member n (group-inert-names g))
             (put-string out
               (string-append "(define (" n " . args)\n"
                              "  (let ((v (lambda more\n"
                              "             (jolt-throw (jolt-host-throwable\n"
                              "               \"java.lang.UnsupportedOperationException\"\n"
                              "               \"" n " is not in this build: the " (cadr g)
                              " feature group was excluded\")))))\n"
                              "    (set! " (inert-list-name g) " (cons v " (inert-list-name g) "))\n"
                              "    v))\n")))
            (else
              (put-string out
                (string-append "(define (" n " . args)\n"
                               "  (jolt-throw (jolt-host-throwable\n"
                               "    \"java.lang.UnsupportedOperationException\"\n"
                               "    \"" n " is not in this build: the " (cadr g)
                               " feature group was excluded\")))\n")))))
        snames))))

(define (group-of-file path)
  (let loop ((gs excluded-groups))
    (cond ((null? gs) #f)
          ((member path (group-files (car gs))) (car gs))
          (else (loop (cdr gs))))))

;; ---- the seed, less the excluded seed groups -------------------------------
;; The mint writes each top-level form inside a (guard (e (#t #f)) ...), so the
;; separator splits it into forms exactly. A form belongs to the namespace of the
;; first var it defines; a form that defines none (a defmethod, an extend) to the
;; namespace before it, since the mint emits a namespace's forms together.
(define seed-sep "(guard (e (#t #f))\n")

(define (index-of text needle from)
  (let ((tl (string-length text)))
    (let loop ((i from))
      (cond ((>= i tl) #f)
            ((prefix-at? text i needle) i)
            (else (loop (+ i 1)))))))

(define (split-seed text)
  ;; (head . forms), each form without its separator
  (let ((first (index-of text seed-sep 0)))
    (if (not first)
        (cons text '())
        (let loop ((i (+ first (string-length seed-sep))) (acc '()))
          (let ((j (index-of text seed-sep i)))
            (if j
                (loop (+ j (string-length seed-sep)) (cons (substring text i j) acc))
                (cons (substring text 0 first)
                      (reverse (cons (substring text i (string-length text)) acc)))))))))

(define (string-after text at)
  ;; the text of the string literal whose opening quote is just before AT
  (let ((tl (string-length text)))
    (let loop ((j at))
      (cond ((>= j tl) (substring text (min at tl) tl))
            ((char=? (string-ref text j) #\") (substring text at j))
            (else (loop (+ j 1)))))))

(define (form-def-ns form)
  (let ((a (index-of form "(def-var! \"" 0))
        (b (index-of form "(def-var-with-meta! \"" 0)))
    (cond ((and a (or (not b) (< a b))) (string-after form (+ a (string-length "(def-var! \""))))
          (b (string-after form (+ b (string-length "(def-var-with-meta! \""))))
          (else #f))))

;; "ns/name" of the first var a form reads, for a form that defines none
(define (form-first-call form)
  (let ((a (index-of form "(var-deref \"" 0)))
    (and a
         (let* ((ns-at (+ a (string-length "(var-deref \"")))
                (ns (string-after form ns-at))
                (nm-at (+ ns-at (string-length ns) 3)))
           (string-append ns "/" (string-after form nm-at))))))

(define excluded-seed-specs
  (map caddr (filter seed-group? excluded-groups)))
(define dropped-namespaces
  (apply append (map cdr (filter (lambda (sp) (eq? (car sp) 'seed-ns)) excluded-seed-specs))))
(define dropped-calls
  (map (lambda (sp) (string-append (cadr sp) "/" (caddr sp)))
       (filter (lambda (sp) (eq? (car sp) 'seed-call)) excluded-seed-specs)))

(define seed-forms-dropped 0)
;; -> (head . kept forms), the seed-ns and seed-call groups applied
(define (filter-seed-forms path)
  (let ((parts (split-seed (file-text path))))
    (let loop ((forms (cdr parts)) (ns #f) (acc '()))
      (if (null? forms)
          (cons (car parts) (reverse acc))
          (let* ((form (car forms))
                 (def-ns (form-def-ns form))
                 (ns (or def-ns ns)))
            (if (or (and ns (member ns dropped-namespaces))
                    (and (not def-ns) (member (form-first-call form) dropped-calls)))
                (begin (set! seed-forms-dropped (+ seed-forms-dropped 1))
                       (loop (cdr forms) ns acc))
                (loop (cdr forms) ns (cons form acc))))))))

;; ---- seed-dead: vars a profile never calls, and what only they reach -------
;; A def is kept when any var it defines is reachable: from a var a prelude form
;; or a booted host file names, or from a seed form that defines nothing (a
;; defmethod, an extend), following the vars each kept def reads. The dead vars
;; are taken out of every form's reads first, so whatever only they lead to is
;; dropped. Each dead var is then bound to a raise naming the group.
(define dead-vars
  (apply append (map cdr (filter (lambda (sp) (eq? (car sp) 'seed-dead)) excluded-seed-specs))))
(define (dead-var-group v)
  (let loop ((gs (filter seed-group? excluded-groups)))
    (cond ((null? gs) #f)
          ((and (eq? (car (caddr (car gs))) 'seed-dead) (member v (cdr (caddr (car gs))))) (car gs))
          (else (loop (cdr gs))))))

;; every "ns/name" in TEXT that follows one of PREFIXES as two string literals
(define (quoted-pairs text prefixes)
  (let ((tl (string-length text)))
    (let loop ((i 0) (acc '()))
      (cond
        ((>= i tl) acc)
        ((let find ((ps prefixes))
           (cond ((null? ps) #f) ((prefix-at? text i (car ps)) (car ps)) (else (find (cdr ps)))))
         => (lambda (pfx)
              (let* ((ns-at (+ i (string-length pfx)))
                     (ns (string-after text ns-at))
                     (sep (+ ns-at (string-length ns) 1)))
                ;; the name must follow as " "name"
                (if (and (< (+ sep 1) tl) (char=? (string-ref text sep) #\space)
                         (char=? (string-ref text (+ sep 1)) #\"))
                    (let ((nm (string-after text (+ sep 2))))
                      (loop (+ sep 2 (string-length nm)) (cons (string-append ns "/" nm) acc)))
                    (loop (+ i 1) acc)))))
        (else (loop (+ i 1) acc))))))

(define def-prefixes '("(def-var! \"" "(def-var-with-meta! \""))
(define ref-prefixes '("(jolt-var \"" "(var-deref \"" "(jolt-symbol \""))

(define (shake-forms prelude-forms image-forms host-text)
  ;; -> image forms to keep
  (let ((defs-by-var (make-hashtable string-hash string=?))
        (live (make-hashtable string-hash string=?))
        (info (map (lambda (f)
                     (let ((d (quoted-pairs f def-prefixes)))
                       (list d
                             (filter (lambda (r) (not (or (member r d) (member r dead-vars))))
                                     (quoted-pairs f ref-prefixes))
                             f)))
                   image-forms)))
    (for-each (lambda (e) (for-each (lambda (v) (hashtable-update! defs-by-var v (lambda (l) (cons e l)) '()))
                                    (car e)))
              info)
    (let ((stack '()))
      (define (mark! v)
        (when (and (not (hashtable-ref live v #f)) (not (member v dead-vars)))
          (hashtable-set! live v #t)
          (set! stack (cons v stack))))
      (for-each (lambda (f) (for-each mark! (quoted-pairs f ref-prefixes))) prelude-forms)
      (for-each mark! (quoted-pairs host-text '("\"")))
      (for-each (lambda (e) (when (null? (car e)) (for-each mark! (cadr e)))) info)
      (let drain ()
        (unless (null? stack)
          (let ((v (car stack)))
            (set! stack (cdr stack))
            (for-each (lambda (e) (for-each mark! (cadr e)))
                      (hashtable-ref defs-by-var v '()))
            (drain)))))
    (let loop ((es info) (acc '()))
      (cond ((null? es) (reverse acc))
            ((and (pair? (car (car es)))
                  (not (exists (lambda (v) (hashtable-ref live v #f)) (car (car es)))))
             (set! seed-forms-dropped (+ seed-forms-dropped 1))
             (loop (cdr es) acc))
            (else (loop (cdr es) (cons (caddr (car es)) acc)))))))

;; seed/prelude.ss -> seed/prelude-<profile>.ss for each seed file the groups
;; change; ((path . new) ...)
(define seed-renames
  (if (null? excluded-seed-specs)
      '()
      (let* ((paths (filter (lambda (path) (and (seed-file? path) (not (member path excluded-files))))
                            boot-include-paths))
             (filtered (map filter-seed-forms paths))
             (prelude (let ((e (assoc "seed/prelude.ss" (map cons paths filtered)))) (if e (cddr e) '())))
             (shaken (map (lambda (path f)
                            (if (and (pair? dead-vars) (string=? path "seed/image.ss"))
                                (cons (car f) (shake-forms prelude (cdr f)
                                                          ;; boot.ss and the entry file name vars too
                                                          (string-append kept-text (file-text "boot.ss")
                                                                         (file-text "repl-main.ss"))))
                                f))
                          paths filtered)))
        (let loop ((ps paths) (fs shaken) (acc '()))
          (cond
            ((null? ps) (reverse acc))
            ((= (length (cdr (car fs))) (length (cdr (split-seed (file-text (car ps))))))
             (loop (cdr ps) (cdr fs) acc))
            (else
             (let* ((path (car ps))
                    (new (string-append (substring path 0 (- (string-length path) 3))
                                        "-" (symbol->string profile-name) ".ss"))
                    (p (open-output-file (string-append "host/gambit/" new) 'replace)))
               (put-string p (car (car fs)))
               (for-each (lambda (f) (put-string p seed-sep) (put-string p f)) (cdr (car fs)))
               (close-port p)
               (loop (cdr ps) (cdr fs)
                     (cons (list path new (- (length (cdr (split-seed (file-text path))))
                                            (length (cdr (car fs)))))
                           acc)))))))))

(define dropped 0)
(define stubbed '())
(for-each
  (lambda (l)
    (if (and (include-line? l) (member (included-path l) excluded-files))
        (let ((g (group-of-file (included-path l))))
          (set! dropped (+ dropped 1))
          (put-string out (string-append ";; excluded by profile: " l "\n"))
          (unless (memq (car g) stubbed)
            (set! stubbed (cons (car g) stubbed))
            (write-scheme-stubs g)))
        (let ((r (and (include-line? l) (assoc (included-path l) seed-renames))))
          (put-string out (if r
                              (string-append "(##include \"" (cadr r) "\")  ;; seed groups dropped "
                                             (number->string (caddr r)) " form(s)")
                              l))
          (put-string out "\n"))))
  boot-lines)

;; Core-var degradation goes last so it wins over anything an earlier file bound.
(unless (null? excluded-groups)
  (put-string out "\n;; ---- excluded features report themselves --------------------------------\n")
  (put-string out ";; Derived from the def-var! forms in the excluded files, so this list cannot\n")
  (put-string out ";; drift from the code. A dropped feature raises with its group named rather\n")
  (put-string out ";; than failing as an unbound global.\n")
  (put-string out ";; A predicate over a type the build cannot hold answers #f — a value simply\n")
  (put-string out ";; is not one — while an operation that would have to produce or consume that\n")
  (put-string out ";; type raises. Same split as the hand-written degradations in host-vars.ss.\n")
  (put-string out "(define (profile-excluded-pred! nm)\n")
  (put-string out "  (def-var! \"clojure.core\" nm (lambda args #f)))\n")
  (put-string out "(define (profile-excluded! nm group)\n")
  (put-string out "  (def-var! \"clojure.core\" nm\n")
  (put-string out "    (lambda args\n")
  (put-string out "      (jolt-throw\n")
  (put-string out "        (jolt-host-throwable \"java.lang.UnsupportedOperationException\"\n")
  (put-string out "          (string-append \"clojure.core/\" nm \" is not in this build: the \"\n")
  (put-string out "                         group \" feature group was excluded\"))))))\n")
  (for-each
    (lambda (g)
      (let ((names (missing-names-of g)))
        (put-string out (string-append "\n;; " (symbol->string (car g)) " ("
                                       (number->string (length names)) " names)\n"))
        (for-each
          (lambda (n)
            (if (predicate-name? n)
                (put-string out (string-append "(profile-excluded-pred! \"" n "\")\n"))
                (put-string out (string-append "(profile-excluded! \"" n "\" \"" (cadr g) "\")\n"))))
          names)))
    excluded-groups))

;; a dead var still answers, naming its group, if anything does call it
(for-each
  (lambda (v)
    (let* ((slash (let loop ((i (- (string-length v) 1)))
                    (if (char=? (string-ref v i) #\/) i (loop (- i 1)))))
           (ns (substring v 0 slash)) (nm (substring v (+ slash 1) (string-length v)))
           (g (dead-var-group v)))
      (put-string out
        (string-append "(def-var! \"" ns "\" \"" nm "\"\n"
                       "  (lambda args (jolt-throw (jolt-host-throwable \"java.lang.UnsupportedOperationException\"\n"
                       "    \"" v " is not in this build: the " (cadr g) " feature group was excluded\"))))\n"))))
  dead-vars)

(close-port out)

;; An entry file (repl-main.ss) includes the ACTIVE profile by a fixed name, so
;; switching profiles is a regeneration rather than an edit.
(let ((active (open-output-file "host/gambit/boot-active.ss" 'replace)))
  (put-string active ";; boot-active.ss — GENERATED. The profile the next bundle build carries.\n")
  (put-string active (string-append "(##include \"boot-" (symbol->string profile-name) ".ss\")\n"))
  (close-port active))

(display (string-append "gen-boot: wrote " out-path
                        " (profile " (symbol->string profile-name)
                        ", " (number->string dropped) " file(s) excluded, "
                        (number->string
                          (apply + (map (lambda (g) (length (missing-names-of g))) excluded-groups)))
                        " name(s) degraded)\n"))

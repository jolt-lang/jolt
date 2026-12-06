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

(define excluded-files
  (apply append (map caddr excluded-groups)))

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
           (loop (cdr gs) (append (apply append (map file-core-names (caddar gs))) acc)))
          (else (loop (cdr gs) acc)))))

(define (missing-names-of group)
  (let ((names (apply append (map file-core-names (caddr group)))))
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
  (let loop ((fs (caddr group)) (acc (reverse (group-inert-names group))))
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
          ((member path (caddr (car gs))) (car gs))
          (else (loop (cdr gs))))))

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
        (begin (put-string out l) (put-string out "\n"))))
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

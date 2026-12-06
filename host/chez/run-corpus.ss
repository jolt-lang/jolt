;; run-corpus.ss — the standing correctness gate.
;;
;; Loads the minted seed (host/chez/seed/{prelude,image}.ss) + the spine,
;; reads test/chez/corpus.edn, and for each row evaluates :actual and
;; :expected through jolt-compile-eval and compares by value-equality (jolt=). The
;; corpus :expected is JVM-sourced (test/conformance/regen-corpus.clj), so this
;; measures jolt-on-Chez against reference Clojure.
;;
;; Each case runs as its own top-level program (a top-level do unrolls, so a macro
;; defined earlier in the program is usable later), and mutable global state is
;; reset between cases so there is no leakage — same isolation a fresh process gives.
;;
;;   chez --script host/chez/run-corpus.ss
;;   JOLT_CHEZ_ZJ_FLOOR=N   override the regression floor (default 4590)
;;   JOLT_CORPUS_LIMIT=N    every-Nth stride (fast iteration; floor drops to 0)
;;   JOLT_DUMP_CRASH_LABELS=1   list crash + allowlisted labels
(import (chezscheme))

(load "host/chez/run-gate-harness.ss")
(load "host/chez/gate-private-tmpdir.ss")

(define (slurp path)
  (call-with-input-file path
    (lambda (p)
      (let loop ((cs '()) (c (read-char p)))
        (if (eof-object? c) (list->string (reverse cs))
            (loop (cons c cs) (read-char p)))))))

(define corpus (jolt-read-string (slurp "test/chez/corpus.edn")))
(define kw-label    (keyword #f "label"))
(define kw-actual   (keyword #f "actual"))
(define kw-expected (keyword #f "expected"))
(define kw-throws   (keyword #f "throws"))

;; --- per-case isolation: snapshot the world after setup, restore it each case ----
;; (1) var-table keys a case ADDS (its defs) are removed; (2) a base cell whose ROOT
;; a case mutated (e.g. in-ns rebinds clojure.core/*ns*) is restored; (3) the ns +
;; type registries are pruned to their base keys; (4) global-hierarchy's contents
;; (mutated by derive) are reset to a fresh hierarchy.
(define zj-base (let ((h (make-hashtable string-hash string=?)))
  (vector-for-each (lambda (k) (hashtable-set! h k #t)) (hashtable-keys var-table)) h))
(define zj-roots '())
(vector-for-each (lambda (k) (let ((c (hashtable-ref var-table k #f)))
                   (when c (set! zj-roots (cons (cons c (var-cell-root c)) zj-roots)))))
                 (hashtable-keys var-table))
(define (zj-snap ht) (let ((h (make-hashtable string-hash string=?)))
  (vector-for-each (lambda (k) (hashtable-set! h k #t)) (hashtable-keys ht)) h))
(define (zj-prune! ht base) (vector-for-each
  (lambda (k) (unless (hashtable-ref base k #f) (hashtable-delete! ht k))) (hashtable-keys ht)))
(define zj-ns-base (zj-snap ns-registry))
(define zj-type-base (zj-snap type-registry))
(define zj-ghier (var-cell-lookup "clojure.core" "global-hierarchy"))
(define (zj-reset!)
  ;; a var-table mutation, so it takes var-table-mu like every other one (rt.ss).
  ;; This harness is single-threaded, but the invariant is easier to keep if it
  ;; has no exceptions.
  (jolt-with-mutex var-table-mu
    (vector-for-each (lambda (k) (unless (hashtable-ref zj-base k #f) (hashtable-delete! var-table k)))
                     (hashtable-keys var-table)))
  (rebuild-ns-cells-index!)   ; the prune bypassed the ns->cells buckets (rt.ss)
  (for-each (lambda (cr) (unless (eq? (var-cell-root (car cr)) (cdr cr))
                           (var-root-set! (car cr) (cdr cr)))) zj-roots)   ; through the linked setter (rt.ss), or a core fn a case altered stays patched for direct callers
  (jolt-with-mutex ns-registry-mu (zj-prune! ns-registry zj-ns-base))  ; same rule as var-table (ns.ss)
  ; the protocol tree AND its by-method index, through the one entry
  ; point that keeps them in step (protocols.ss)
  (prune-type-registry! (lambda (k) (hashtable-ref zj-type-base k #f)))
  (hashtable-clear! ns-alias-table)
  (hashtable-clear! ns-refer-table)
  (hashtable-clear! ns-refer-all-table)
  (hashtable-clear! ns-refer-all-exclude-table)
  (hashtable-clear! ns-core-exclude-table)
  (when zj-ghier (jolt-invoke (var-deref "clojure.core" "reset!")
                   (var-cell-root zj-ghier) (jolt-invoke (var-deref "clojure.core" "make-hierarchy"))))
  (set-chez-ns! "user"))

(define kw-message (keyword #f "message"))
(define (zj-err->str e)
  (cond ((and (pmap? e) (string? (jolt-get e kw-message))) (jolt-get e kw-message))
        ((condition? e) (call-with-string-output-port (lambda (p) (display-condition e p))))
        ((string? e) e)
        (else (call-with-string-output-port (lambda (p) (write e p))))))
(define (zj-clean s)
  (list->string (map (lambda (c) (if (or (char=? c #\tab) (char=? c #\newline)) #\space c))
                     (string->list s))))

;; --- allowlist: conformance gaps vs the JVM spec (no JVM host on Chez) -----------
;; Keyed by label. jolt does not match because it has no Class objects / Java arrays
;; / BigDecimal, supports the :jolt reader-conditional, or prints its own forms for
;; transients/atoms/Infinity. These DIVERGE but are tolerated; the gate fails only on
;; a NEW (unlisted) divergence or a drop below the floor.
(define known-fail-labels
  '("getMessage on a thrown string"
    "close on throw" "macroexpand-1"
    "bean is the map" "proxy resolves nil"
    "transient vector" "transient map"
    "atom override fires nested"
    "reader conditional" "reader cond :jolt" "reader cond no match"
    "reader cond splice" "reader cond splice no match"
    "nil nested" "bool nested"
    ;; jolt's numeric casts accept a char for the FLOAT widths too; the reference
    ;; only does for the integer ones. See known-divergences.edn (:permissive).
    "double and float reject a char; the integer casts take its code point"
        "no param vector"))
(define known-fail (make-hashtable string-hash string=?))
(for-each (lambda (l) (hashtable-set! known-fail l #t)) known-fail-labels)

;; Cases skipped like :throws so they can't perturb the pass count:
;;  - "promise undelivered" BLOCKS forever on a shared-heap host (deref of an
;;    undelivered promise), so one hung case can't stall the run.
;;  - the future-cancel races: whether `future-cancel` catches a trivial
;;    `(future 1)` in-flight is pure thread-scheduling luck (the JVM expects the
;;    future still queued; on a loaded host it may already have completed). A racy
;;    outcome must not be a deterministic gate criterion — counting it inflates the
;;    floor on a fast machine and trips CI on a slow one.
(define skip-blocking (make-hashtable string-hash string=?))
(for-each (lambda (l) (hashtable-set! skip-blocking l #t))
          '("promise undelivered"
            ;; the corpus runner deliberately loads NO loader (alias-only
            ;; require) — a missing-lib require/use cannot throw here; the
            ;; behavior is covered by smoke/unit through the real CLI.
            "require missing lib throws" "use missing lib throws"
            "cancel an in-flight future returns true"
            "future-cancelled? after cancel"))

;; Coarse crash bucket for the punch-list (informational; not gate-critical).
(define (crash-reason m)
  (define (has? sub) (let loop ((i 0))
    (cond ((> (+ i (string-length sub)) (string-length m)) #f)
          ((string=? (substring m i (+ i (string-length sub))) sub) #t)
          (else (loop (+ i 1))))))
  (cond ((has? "unsupported stdlib") "emit: unsupported stdlib fn")
        ((has? "unsupported host") "emit: unsupported host call")
        ((has? "host-static") "emit: host-static")
        ((has? "uncompil") "analyzer: uncompilable")
        ((has? "Unknown class") "runtime: unknown class")
        ((has? "No constructor") "runtime: no constructor")
        ((or (has? "No method") (has? "No implementation of method")) "runtime: no method")
        ((has? "not a fn") "runtime: not a fn")
        ((has? "not seqable") "runtime: not seqable")
        (else (substring m 0 (min 56 (string-length m))))))

;; --- Tier-0 expected failures (consulted ONLY when (t0-enabled?)) ---------------
;; Keyed by row :label -> (list label owner kind expected-normalized-result).
;; kind is 'diverge or 'crash; identity hashes inside #object[...] are normalized
;; to 0xHEX / @HEX. Any unlisted failure, changed result string, unexpected pass,
;; or unreached entry fails the Tier-0 gate. Flag-off `make corpus` ignores this.
(define (t0-hex-char? c)
  (or (and (char>=? c #\0) (char<=? c #\9))
      (and (char>=? c #\a) (char<=? c #\f))
      (and (char>=? c #\A) (char<=? c #\F))))

(define (t0-normalize-id-hashes s)
  (let ((n (string-length s)))
    (let loop ((i 0) (in-obj? #f) (out '()))
      (cond
        ((>= i n) (list->string (reverse out)))
        ((and (not in-obj?)
              (<= (+ i 8) n)
              (string=? (substring s i (+ i 8)) "#object["))
         (loop (+ i 8) #t (append (reverse (string->list "#object[")) out)))
        ((and in-obj? (char=? (string-ref s i) #\]))
         (loop (+ i 1) #f (cons #\] out)))
        ((and in-obj?
              (<= (+ i 3) n)
              (char=? (string-ref s i) #\0)
              (char=? (string-ref s (+ i 1)) #\x)
              (t0-hex-char? (string-ref s (+ i 2))))
         (let skip ((j (+ i 2)))
           (if (and (< j n) (t0-hex-char? (string-ref s j)))
               (skip (+ j 1))
               (loop j #t (append (reverse (string->list "0xHEX")) out)))))
        ((and in-obj?
              (<= (+ i 2) n)
              (char=? (string-ref s i) #\@)
              (t0-hex-char? (string-ref s (+ i 1))))
         (let skip ((j (+ i 1)))
           (if (and (< j n) (t0-hex-char? (string-ref s j)))
               (skip (+ j 1))
               (loop j #t (append (reverse (string->list "@HEX")) out)))))
        (else
         (loop (+ i 1) in-obj? (cons (string-ref s i) out)))))))

(define t0-expected-failures
  '(;; locals clearing at last use (owned by jolt-69)
    ("and sees its captured locals cleared"
     jolt-69 diverge
     "[boom2 boom2 false]")
    ("each capture goes at its own last use"
     jolt-69 diverge
     "[:caught (:a :b)]")
    ("a capture a nested fn closes over goes at its last use too"
     jolt-69 diverge
     "[:caught (x x)]")
    ;; fn-form-registry registration for macro splicing (owned by jolt-78)
    ("a fn literal in an attr-map is registered, so a macro can splice it out of the var meta"
     jolt-78 crash
     "Exception: Cannot compile this value into code: #object[clojure.lang.AFunction$fn__0 0xHEX \"clojure.lang.AFunction$fn__0@HEX\"]. A macro put a live value in the form it returned, and this one cannot be rebuilt as code. It is a fn the runtime built rather than one written as a literal in a namespace, or a host object with no reader syntax. Return a form that BUILDS the value instead of the value itself, or store it in a var and splice the var.")))

(define t0-on? (t0-enabled?))
(define t0-xfail-table
  (let ((h (make-hashtable string-hash string=?)))
    (when t0-on?
      (for-each (lambda (e) (hashtable-set! h (car e) e)) t0-expected-failures))
    h))
(define t0-xfail-reached (make-hashtable string-hash string=?))
(define t0-xfail-hit '())      ; (label owner kind)
(define t0-xfail-changed '())  ; (label owner exp-kind exp-str got-kind got-str)
(define t0-xfail-stale '())    ; (label owner reason)

;; --- run ------------------------------------------------------------------------
(define limit (let ((s (getenv "JOLT_CORPUS_LIMIT")))
                (and s (string->number s))))
(define stride (if (and limit (> limit 0)) (max 1 (quotient (pvec-count corpus) limit)) 1))

(define pass 0) (define throws 0)
(define crashes '())       ; (label . reason)
(define diverged '())      ; (label . got)  — NEW divergence; gate fails
(define known-hit '())     ; label
(define crash-keys (make-hashtable string-hash string=?))
(define (bucket! ht k) (hashtable-set! ht k (+ 1 (hashtable-ref ht k 0))))

(define t0 (current-time))
(let loop ((i 0))
  (when (< i (pvec-count corpus))
    (let* ((row (pvec-nth-d corpus i jolt-nil))
           (label (jolt-get row kw-label))
           (ev-src (jolt-get row kw-expected))
           (av-src (jolt-get row kw-actual))
           (xfail (and t0-on? (hashtable-ref t0-xfail-table label #f))))
      (when xfail (hashtable-set! t0-xfail-reached label #t))
      (cond
        ((hashtable-ref skip-blocking label #f)
         (set! throws (+ throws 1)))
        ;; a :throws row asserts jolt RAISES evaluating :actual — a returned
        ;; value is a divergence. (These rows were previously skipped on the
        ;; jolt side and only certify checked the JVM half, so a jolt-side
        ;; behavioral regression on a :throws row was invisible.)
        ((eq? ev-src kw-throws)
         (let* ((sink (open-output-string))
                (outcome (guard (e (#t 'raised))
                           (parameterize ((current-output-port sink))
                             (jolt-compile-eval av-src "user"))
                           'returned)))
           (if (eq? outcome 'raised)
               (begin
                 (set! throws (+ throws 1))
                 (when xfail
                   (set! t0-xfail-stale (cons (list label (cadr xfail) "now passes") t0-xfail-stale))))
               (cond
                 (xfail
                  (let ((got "expected :throws, returned a value"))
                    (if (and (eq? (caddr xfail) 'diverge) (string=? got (cadddr xfail)))
                        (set! t0-xfail-hit (cons (list label (cadr xfail) 'diverge) t0-xfail-hit))
                        (set! t0-xfail-changed
                              (cons (list label (cadr xfail) (caddr xfail) (cadddr xfail) 'diverge got)
                                    t0-xfail-changed)))))
                 ((hashtable-ref known-fail label #f)
                  (set! known-hit (cons label known-hit)))
                 (else
                  (set! diverged (cons (cons label "expected :throws, returned a value") diverged))))))
         (zj-reset!))
        (else
         (guard (e (#t (let ((clean-err (zj-clean (zj-err->str e))))
                         (if xfail
                             (let ((norm (t0-normalize-id-hashes clean-err)))
                               (if (and (eq? (caddr xfail) 'crash) (string=? norm (cadddr xfail)))
                                   (set! t0-xfail-hit (cons (list label (cadr xfail) 'crash) t0-xfail-hit))
                                   (set! t0-xfail-changed
                                         (cons (list label (cadr xfail) (caddr xfail) (cadddr xfail) 'crash norm)
                                               t0-xfail-changed))))
                             (let ((r (crash-reason clean-err)))
                               (bucket! crash-keys r)
                               (set! crashes (cons (cons label r) crashes)))))))
           ;; discard a case's own stdout (a (println ...) side effect) so it can't
           ;; pollute the gate report — as if the case ran in its own process.
           (let* ((sink (open-output-string))
                  (av (parameterize ((current-output-port sink)) (jolt-compile-eval av-src "user")))
                  (ev (parameterize ((current-output-port sink)) (jolt-compile-eval ev-src "user"))))
             (cond
               ((jolt= ev av)
                (set! pass (+ pass 1))
                (when xfail
                  (set! t0-xfail-stale (cons (list label (cadr xfail) "now passes") t0-xfail-stale))))
               ((hashtable-ref known-fail label #f) (set! known-hit (cons label known-hit)))
               (xfail
                (let ((norm (t0-normalize-id-hashes (zj-clean (jolt-final-str av)))))
                  (if (and (eq? (caddr xfail) 'diverge) (string=? norm (cadddr xfail)))
                      (set! t0-xfail-hit (cons (list label (cadr xfail) 'diverge) t0-xfail-hit))
                      (set! t0-xfail-changed
                            (cons (list label (cadr xfail) (caddr xfail) (cadddr xfail) 'diverge norm)
                                  t0-xfail-changed)))))
               (else (set! diverged (cons (cons label (zj-clean (jolt-final-str av))) diverged))))))
         (zj-reset!))))
    (loop (+ i stride))))

(define n-eval (+ pass (length crashes) (length diverged) (length known-hit)
                  (length t0-xfail-hit) (length t0-xfail-changed)))
(define secs (let ((d (time-difference (current-time) t0)))
               (+ (time-second d) (/ (time-nanosecond d) 1e9))))
(printf "\nCorpus parity: ~a/~a evaluated cases pass  (~as)\n"
        pass n-eval (/ (round (* secs 10)) 10.0))
(printf "  crash: ~a   NEW divergence: ~a   known: ~a   (throws verified: ~a)\n"
        (length crashes) (length diverged) (length known-hit) throws)

(when (> (hashtable-size crash-keys) 0)
  (printf "\ncrash reasons:\n")
  (let-values (((ks vs) (hashtable-entries crash-keys)))
    (for-each (lambda (pair) (printf "  ~a x  ~a\n" (cdr pair) (car pair)))
              (list-sort (lambda (a b) (> (cdr a) (cdr b)))
                         (vector->list (vector-map cons ks vs))))))
(when (getenv "JOLT_DUMP_CRASH_LABELS")
  (printf "\nCRASH LABELS:\n")
  (for-each (lambda (p) (printf "  [~a] :: ~a\n" (cdr p) (car p)))
            (list-sort (lambda (a b) (string<? (cdr a) (cdr b))) crashes))
  (printf "\nKNOWN-HIT LABELS:\n")
  (for-each (lambda (l) (printf "  ~a\n" l)) (list-sort string<? known-hit)))
(when (> (length diverged) 0)
  (printf "\nNEW divergences (ran, wrong value) — gate FAILS:\n")
  (for-each (lambda (p) (printf "  [~a] got ~a\n" (car p) (cdr p)))
            (list-head diverged (min 40 (length diverged)))))
(when (> (length known-hit) 0)
  (printf "\n~a known (allowlisted) failures tolerated.\n" (length known-hit)))

;; Regression floor: fail on any NEW divergence or if pass drops below the floor.
;; Crash baseline (jolt-mw44.50): the crash bucket was ungated and silently
;; absorbed 32 regressions during the audit. Exact-label gating like cts:
;; a crash NOT in test/chez/corpus-crash-baseline.txt is a regression; a
;; baseline label that no longer crashes is STALE (fails until the baseline
;; is updated in the same change). JOLT_CORPUS_CRASH_WRITE=1 regenerates.
;; The baseline is EMPTY: its last ten entries were rows whose :expected was
;; not evaluable source (an unquoted seq, or "throws" written as a string
;; instead of :throws), so they crashed here and jvm-error'd under certify and
;; asserted nothing on either side. Keep it empty — a crash is a bug in the row.
(define crash-baseline-file "test/chez/corpus-crash-baseline.txt")
(define crash-baseline
  (let ((h (make-hashtable string-hash string=?)))
    (when (file-exists? crash-baseline-file)
      (call-with-input-file crash-baseline-file
        (lambda (p)
          (let loop ()
            (let ((l (get-line p)))
              (unless (eof-object? l)
                (when (> (string-length l) 0) (hashtable-set! h l #t))
                (loop)))))))
    h))
(define crash-labels (map car crashes))
(define crash-new
  (filter (lambda (l) (not (hashtable-ref crash-baseline l #f))) crash-labels))
(define crash-stale
  (let ((seen (make-hashtable string-hash string=?)))
    (for-each (lambda (l) (hashtable-set! seen l #t)) crash-labels)
    (filter (lambda (l) (not (hashtable-ref seen l #f)))
            (vector->list (hashtable-keys crash-baseline)))))
(when (getenv "JOLT_CORPUS_CRASH_WRITE")
  (call-with-output-file crash-baseline-file
    (lambda (p) (for-each (lambda (l) (put-string p l) (newline p))
                          (list-sort string<? crash-labels)))
    'replace)
  (printf "crash baseline written: ~a labels\n" (length crash-labels)))
(when (pair? crash-new)
  (printf "\nNEW crashes (not in ~a) — gate FAILS:\n" crash-baseline-file)
  (for-each (lambda (l) (printf "  ~a\n" l)) crash-new))
(when (pair? crash-stale)
  (printf "\nSTALE crash-baseline entries (no longer crash — update the baseline):\n")
  (for-each (lambda (l) (printf "  ~a\n" l)) crash-stale))

(define base-floor (let ((s (getenv "JOLT_CHEZ_ZJ_FLOOR")))
                     (if s (string->number s) 4590)))
(define floor (if limit 0 base-floor))
(define crash-gate-fails (and (not limit) (or (pair? crash-new) (pair? crash-stale))))
(define t0-census-fails #f)
(define t0-xfail-fails #f)
(when t0-on?
  (unless limit
    (for-each
      (lambda (entry)
        (unless (hashtable-ref t0-xfail-reached (car entry) #f)
          (set! t0-xfail-stale (cons (list (car entry) (cadr entry) "never reached") t0-xfail-stale))))
      t0-expected-failures))
  (let ((by-owner (make-eq-hashtable)))
    (for-each (lambda (h) (hashtable-update! by-owner (cadr h) (lambda (n) (+ n 1)) 0)) t0-xfail-hit)
    (printf "\ntier0-expected-failures: ~a/~a matched" (length t0-xfail-hit) (length t0-expected-failures))
    (let-values (((ks vs) (hashtable-entries by-owner)))
      (let ((pairs (list-sort (lambda (a b) (string<? (symbol->string (car a)) (symbol->string (car b))))
                              (vector->list (vector-map cons ks vs)))))
        (unless (null? pairs)
          (printf " (")
          (let loop ((ps pairs) (first? #t))
            (unless (null? ps)
              (unless first? (printf ", "))
              (printf "~a=~a" (caar ps) (cdar ps))
              (loop (cdr ps) #f)))
          (printf ")"))))
    (newline))
  (when (pair? t0-xfail-changed)
    (set! t0-xfail-fails #t)
    (printf "TIER0-XFAIL FAIL: ~a listed row(s) changed result:\n" (length t0-xfail-changed))
    (for-each (lambda (c)
                (printf "  [~a] (~a)\n    want (~a): ~a\n    got  (~a): ~a\n"
                        (list-ref c 0) (list-ref c 1)
                        (list-ref c 2) (list-ref c 3)
                        (list-ref c 4) (list-ref c 5)))
              (reverse t0-xfail-changed)))
  (when (pair? t0-xfail-stale)
    (set! t0-xfail-fails #t)
    (printf "TIER0-XFAIL FAIL: ~a stale entry/entries (remove from t0-expected-failures):\n" (length t0-xfail-stale))
    (for-each (lambda (st)
                (printf "  [~a] (~a): ~a\n" (car st) (cadr st) (caddr st)))
              (reverse t0-xfail-stale)))
  (let* ((s (jolt-tier0-stats))
         (att (cdr (assq 'attempts s)))
         (exe (cdr (assq 'executed s)))
         (pun (cdr (assq 'punted s)))
         (pct (if (> att 0) (inexact->exact (round (* 100.0 (/ exe att)))) 0))
         (by-reason (list-sort (lambda (a b) (> (cdr a) (cdr b))) (cdr (assq 'by-reason s))))
         (by-op (list-sort (lambda (a b) (> (cdr a) (cdr b))) (cdr (assq 'by-op s))))
         ;; Per-reason ceilings based on clean-cache tier0corpus run
         ;; (direct-linking=1, others=0) with modest headroom so a partial
         ;; punt regression cannot pass silently.
         (allowed-reason-caps '((unsupported-op . 25)
                                (direct-linking . 10)
                                (compile-files . 10)
                                (aot-capture . 25)))
         (allowed-ops '(ffi-layout ffi-fn ffi-callable native-region host
                        let-values inline-guard proto-guard letrec-shape))
         (unexpected-reasons (filter (lambda (p) (not (assq (car p) allowed-reason-caps))) by-reason))
         (over-cap-reasons (filter (lambda (p)
                                     (let ((cap (assq (car p) allowed-reason-caps)))
                                       (and cap (> (cdr p) (cdr cap)))))
                                   by-reason))
         (unexpected-ops (filter (lambda (p) (not (memq (car p) allowed-ops))) by-op))
         (vacuous? (or (<= att 0) (< (* exe 100) (* att 95)))))
    (printf "\ntier0-punt-census: forms=~a executed=~a (~a%) punted=~a\n" att exe pct pun)
    (printf "  by-reason:")
    (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) by-reason)
    (newline)
    (printf "  by-op:")
    (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) by-op)
    (newline)
    (when vacuous?
      (set! t0-census-fails #t)
      (printf "TIER0-CENSUS FAIL: vacuous execution (~a/~a forms on Tier-0, < 95%)\n" exe att))
    (when (pair? unexpected-reasons)
      (set! t0-census-fails #t)
      (printf "TIER0-CENSUS FAIL: unexpected punt reason(s):")
      (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) unexpected-reasons)
      (newline))
    (when (pair? over-cap-reasons)
      (set! t0-census-fails #t)
      (printf "TIER0-CENSUS FAIL: punt reason cap exceeded:")
      (for-each (lambda (p)
                  (printf " ~a=~a(cap ~a)" (car p) (cdr p) (cdr (assq (car p) allowed-reason-caps))))
                over-cap-reasons)
      (newline))
    (when (pair? unexpected-ops)
      (set! t0-census-fails #t)
      (printf "TIER0-CENSUS FAIL: unexpected punted op(s):")
      (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) unexpected-ops)
      (newline))))
(when (or (> (length diverged) 0) (< pass floor) crash-gate-fails t0-census-fails t0-xfail-fails)
  (printf "REGRESSION: pass ~a < floor ~a, ~a new divergence(s), ~a new / ~a stale crash(es)\n"
          pass floor (length diverged) (length crash-new) (length crash-stale)))
(flush-output-port)
(exit (if (or (> (length diverged) 0) (< pass floor) crash-gate-fails t0-census-fails t0-xfail-fails) 1 0))

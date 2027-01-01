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
;;   JOLT_CORPUS_BUILT=1    each row answers what it would in a release binary
;;                          (corpus-built.ss): typed as a whole, direct-linked, inlined
;;   JOLT_CORPUS_READS=1    with JOLT_ON_DEMAND=1: check only that no read of a local
;;                          finds the slot its last use emptied (ondemand.ss); what a
;;                          row answers there is the ondemand gate's
(import (chezscheme))

(load "host/chez/run-gate-harness.ss")
(when (equal? (getenv "JOLT_TRACE") "1")
  (jolt-enable-trace!))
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
;; (mutated by derive) are reset to a fresh hierarchy. The lazy host files load
;; first, so a var one defines is part of the base and not pruned as a case's own
;; (run-case-isolation.ss).
(lazy-shims-load-all!)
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
  (let ((pruned? #f))
    (jolt-with-mutex var-table-mu
      (vector-for-each (lambda (k) (unless (hashtable-ref zj-base k #f)
                                     (set! pruned? #t)
                                     (hashtable-delete! var-table k)))
                       (hashtable-keys var-table)))
    (when pruned? (rebuild-ns-cells-index!)))   ; the prune bypassed the ns->cells buckets (rt.ss)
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

(define built? (equal? (getenv "JOLT_CORPUS_BUILT") "1"))
(when built? (load "host/chez/corpus-built.ss"))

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

;; A case's own stdout (a (println ...) side effect) is discarded, so it can't
;; pollute the gate report — as if the case ran in its own process.
(define (corpus-eval src)
  (parameterize ((current-output-port (open-output-string))) (jolt-compile-eval src "user")))

(define (row-eval src) (if built? (cb-eval src) (corpus-eval src)))

(define reads? (equal? (getenv "JOLT_CORPUS_READS") "1"))
(define emptied '())       ; (label . local)
(define row-label #f)
(when reads?
  (set! od-emptied-read! (lambda (name) (set! emptied (cons (cons row-label name) emptied)))))

(define t0 (current-time))
(let loop ((i 0))
  (when (< i (pvec-count corpus))
    (let* ((row (pvec-nth-d corpus i jolt-nil))
           (label (jolt-get row kw-label))
           (ev-src (jolt-get row kw-expected))
           (av-src (jolt-get row kw-actual)))
      (set! row-label label)
      (cond
        ((hashtable-ref skip-blocking label #f)
         (set! throws (+ throws 1)))
        ((and built? (member label cb-other-in-binary))
         (set! known-hit (cons label known-hit)))
        ;; a :throws row asserts jolt RAISES evaluating :actual — a returned
        ;; value is a divergence. (These rows were previously skipped on the
        ;; jolt side and only certify checked the JVM half, so a jolt-side
        ;; behavioral regression on a :throws row was invisible.)
        ((eq? ev-src kw-throws)
         (let ((outcome (guard (e (#t 'raised))
                          (jolt-with-entry-vars (lambda () (row-eval av-src)))
                          'returned)))
           (if (eq? outcome 'raised)
               (set! throws (+ throws 1))
               (cond
                 ((hashtable-ref known-fail label #f)
                  (set! known-hit (cons label known-hit)))
                 (else
                  (set! diverged (cons (cons label "expected :throws, returned a value") diverged))))))
         (zj-reset!))
        (else
         (guard (e (#t (let ((r (crash-reason (zj-clean (zj-err->str e)))))
                         (bucket! crash-keys r)
                         (set! crashes (cons (cons label r) crashes)))))
           ;; under the vars clojure.main binds, as the reference has them, and
           ;; compared there too: = realizes what a row left lazy
           (jolt-with-entry-vars
             (lambda ()
               (let* ((av (row-eval av-src)) (ev (corpus-eval ev-src)))
                 (cond
                   ((jolt= ev av) (set! pass (+ pass 1)))
                   ((hashtable-ref known-fail label #f) (set! known-hit (cons label known-hit)))
                   (else (set! diverged (cons (cons label (zj-clean (jolt-final-str av))) diverged))))))))
         (zj-reset!))))
    (loop (+ i stride))))

(when reads?
  (for-each (lambda (p) (printf "  [~a] reads ~a after its last use\n" (car p) (cdr p)))
            (list-head emptied (min 40 (length emptied))))
  (printf "~a: ~a reads of an emptied local in ~a rows, ~a fn arities compiled on demand\n"
          (if (null? emptied) "ok" "FAIL") (length emptied)
          (+ pass throws (length crashes) (length diverged) (length known-hit))
          od-stat-arities-compiled)
  (exit (if (and (null? emptied) (> od-stat-arities-compiled 1000)) 0 1)))

(define n-eval (+ pass (length crashes) (length diverged) (length known-hit)))
(define secs (let ((d (time-difference (current-time) t0)))
               (+ (time-second d) (/ (time-nanosecond d) 1e9))))
(printf "\nCorpus parity: ~a/~a evaluated cases pass  (~as)\n"
        pass n-eval (/ (round (* secs 10)) 10.0))
(printf "  crash: ~a   NEW divergence: ~a   known: ~a   (throws verified: ~a)\n"
        (length crashes) (length diverged) (length known-hit) throws)

(when built?
  (printf "  as a release build compiles it: ~a, as a run: ~a, which make a namespace\n"
          cb-built cb-as-run)
  (when (< cb-built (* 9 cb-as-run))
    (printf "FAIL: fewer than nine rows in ten were compiled as a build does\n")
    (exit 1)))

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
(when (or (> (length diverged) 0) (< pass floor) crash-gate-fails)
  (printf "REGRESSION: pass ~a (floor ~a), ~a new divergence(s), ~a new / ~a stale crash(es)\n"
          pass floor (length diverged) (length crash-new) (length crash-stale)))
(flush-output-port)
(exit (if (or (> (length diverged) 0) (< pass floor) crash-gate-fails) 1 0))

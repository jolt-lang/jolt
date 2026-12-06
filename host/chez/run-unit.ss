;; run-unit.ss — host-specific unit gate.
;;
;; Loads the minted seed + spine, reads test/chez/unit.edn, and for each case
;; evaluates :expr (wrapped in (do ...), as `jolt -e` does) and compares its PRINTED
;; value (jolt-repl-str, the readable `-e` printer — an :expected string for a
;; string result therefore carries its quotes) to the literal :expected string.
;; :expected :throws asserts
;; the case raises. These cover host-specific behavior (dot-forms, java statics, io,
;; reader, walk, …) that isn't in the JVM-portable corpus. Global state is reset
;; between cases for per-case isolation.
;;
;;   chez --script host/chez/run-unit.ss
(import (chezscheme))

(load "host/chez/run-gate-harness.ss")
;; The loader + install source roots, so a row's (require 'stdlib.ns) resolves the
;; .clj overlay from source exactly like jolt — without this, a require of a ns
;; whose NATIVE vars exist (e.g. clojure.core.async) silently no-ops via the
;; ns-has-vars? arm and the overlay fns are missing at analysis.
(load "host/chez/loader.ss")
;; jolt.ffi's HOST half, in cli.ss's position (after the loader, per its note
;; there). Without it the gate booted a world holding jolt.ffi's Clojure half and
;; not its host half, so stdlib/jolt/ffi.clj's fully-qualified reaches for the
;; primitives (jolt.ffi/__cfn, __remember-size!) resolved to nothing — and the
;; ffi row, which asserts only :throws, passed on "Unknown class jolt.ffi"
;; instead of on the bad-type error it is written to provoke.
(load "host/chez/java/ffi.ss")
(set-source-roots! ldr-install-roots)
;; The base java.time API (stdlib/jolt/time) autoloads on first java.time.* use at
;; runtime; here we load it once BEFORE the per-case snapshot below so its
;; value-semantics arms (impl/install-seams!) and class registrations are part of
;; the stable base world. Otherwise the first java.time case would install those
;; arms after the snapshot, and zj-reset! — which prunes vars but can't unregister
;; a Scheme-level arm — would leave them dangling and break later cases. (Cold
;; autoload is covered per-process by the smoke gate.)
(load-namespace "jolt.time.base")

(load "host/chez/gate-private-tmpdir.ss")

(define (slurp path)
  (call-with-input-file path
    (lambda (p)
      (let loop ((cs '()) (c (read-char p)))
        (if (eof-object? c) (list->string (reverse cs))
            (loop (cons c cs) (read-char p)))))))

(define cases (jolt-read-string (slurp "test/chez/unit.edn")))
(define kw-suite    (keyword #f "suite"))
(define kw-label    (keyword #f "label"))
(define kw-expr     (keyword #f "expr"))
(define kw-expected (keyword #f "expected"))
(define kw-throws   (keyword #f "throws"))

(load "host/chez/run-case-isolation.ss")

;; --- Tier-0 expected failures (consulted ONLY when (t0-enabled?)) ---------------
;; Keyed by row :label when present (else :expr for unlabelled unit.edn rows) ->
;; (list key owner expected-normalized-msg). Identity hashes inside #object[...]
;; are normalized to 0xHEX / @HEX. Any unlisted failure, changed failure string,
;; unexpected pass, or unreached entry fails the Tier-0 gate. Flag-off `make unit`
;; ignores this table completely.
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

(define (t0-ev-err macro col)
  (let ((msg "Cannot compile this value into code: #object[clojure.lang.AFunction$fn__0 0xHEX \\\"clojure.lang.AFunction$fn__0@HEX\\\"]. A macro put a live value in the form it returned, and this one cannot be rebuilt as code. It is a fn the runtime built rather than one written as a literal in a namespace, or a host object with no reader syntax. Return a form that BUILDS the value instead of the value itself, or store it in a var and splice the var.")
        (data (string-append
                "{:clojure.error/phase :compile-syntax-check, :clojure.error/line 1, :clojure.error/column "
                col
                ", :jolt.error/kind :analyze/unsupported-form, :jolt.error/type :analysis-error, :jolt.error/macro \""
                macro
                "\", :jolt.error/line 1, :jolt.error/column "
                col
                "}")))
    (string-append
      "raised #error {\n :cause \"" msg "\"\n :data " data
      "\n :via [ {:type clojure.lang.ExceptionInfo :message \"" msg "\" :data " data " :at nil}]\n :trace []}")))

(define t0-expected-failures
  (list
    ;; fn-form-registry registration for macro splicing (owned by jolt-78)
    (list "(do (defn ev-mk [] (fn [x] (+ x 100))) (defmacro ev-d [] (ev-mk)) ((ev-d) 5))"
          'jolt-78 (t0-ev-err "ev-d" "72"))
    (list "(do (defn ev-clo [n] (fn [x] (+ x n))) (defmacro ev-e [] (ev-clo 7)) ((ev-e) 5))"
          'jolt-78 (t0-ev-err "ev-e" "75"))
    (list "(do (defmacro ev-h [] (let [n 7] (fn [x] (+ x n)))) (try (eval (quote (ev-h))) :no-throw (catch Throwable t (boolean (re-find #\"folded into the code\" (or (.getMessage t) \"\"))))))"
          'jolt-78 "want `true` got `false`")
    (list "(do (defn ev-cs [k] (fn [m] (get m k))) (defmacro ev-i [] (ev-cs (quote foo))) ((ev-i) {(quote foo) 1}))"
          'jolt-78 (t0-ev-err "ev-i" "85"))
    (list "(do (defn ev-cl [k] (fn [] k)) (defmacro ev-j [] (ev-cl (list 1 2))) ((ev-j)))"
          'jolt-78 (t0-ev-err "ev-j" "75"))
    (list "(do (defn ev-cq [k] (fn [] k)) (defmacro ev-o [] (ev-cq (quote clojure.core/inc))) [(symbol? ((ev-o))) ((ev-o))])"
          'jolt-78 (t0-ev-err "ev-o" "99"))
    (list "(do (defn ev-cv [k] (fn [] k)) (defmacro ev-l [] (ev-cv [1 (quote x)])) ((ev-l)))"
          'jolt-78 (t0-ev-err "ev-l" "78"))
    ;; ^:once lazy-seq locals clearing (owned by jolt-69)
    (list "(let [a (atom 0) s (lazy-seq (do (swap! a inc) (when (= 1 @a) (throw (ex-info \"boom\" {})))))] [(try (first s) (catch Throwable e :ex1)) (try (pr-str (first s)) (catch Throwable e :ex2)) @a])"
          'jolt-69 "want `[:ex1 :ex2 1]` got `[:ex1 \"nil\" 2]`")
    ;; per-site fn class identity & Compiler class naming via jolt-procedure-body (owned by jolt-72)
    (list "a fn's class is named as Compiler names it: a defn's ns$f, a fn inside one ns$f$fn__N, a named fn name__N, nested fns, a def'd fn, letfn, #(), a let-bound fn by its local, a deftype method's fn, the evalN of a top-level form; str, pr-str and getSimpleName agree (the counters are jolt's, see known-divergences)"
          'jolt-72
          "want `[\"rfc1.ns$mk\" \"rfc1.ns$mk$fn__N\" \"rfc1.ns$mk2$inner__N\" \"rfc1.ns$mk3$fn__N$fn__N\" \"rfc1.ns$f\" \"rfc1.ns$gg__N\" \"rfc1.ns$lf$h__N\" \"rfc1.ns$pm$fn__N\" \"rfc1.ns$lt$loc__N\" \"rfc1.ns$dash_name_BANG_\" \"rfc1.ns.T$fn__N\" \"rfc1.ns$fn__N$fn__N\" \"rfc1.ns$evalN$fn__N\" \"class rfc1.ns$mk$fn__N\" \"#object[rfc1.ns$mk$fn__N\" \"ns$mk$fn__N\" true false]` got `[\"rfc1.ns$mk\" \"clojure.lang.AFunction$fn__N\" \"clojure.lang.AFunction$fn__N\" \"clojure.lang.AFunction$fn__N\" \"rfc1.ns$f\" \"rfc1.ns$g\" \"clojure.lang.AFunction$fn__N\" \"clojure.lang.AFunction$fn__N\" \"clojure.lang.AFunction$fn__N\" \"rfc1.ns$dash_name_BANG_\" \"clojure.lang.AFunction$fn__N\" \"rfc1.ns$ff\" \"clojure.lang.AFunction$fn__N\" \"class clojure.lang.AFunction$fn__N\" \"#object[clojure.lang.AFunction$fn__N\" \"fn__N\" true true]`")
    (list "...one class per fn literal: class-keyed dispatch and instance? on (class f) tell two sites apart"
          'jolt-72
          "want `[:mk :default true false true true true]` got `[:mk :mk true true true true true]`")
    ;; ArityException fn naming (owned by jolt-70)
    (list "...ArityException names a fn by its demunged class, a core fn defined early by its own class (clojure.core/first--N)"
          'jolt-70
          "want `[\"Wrong number of args (1) passed to: rfc3.ns/mk/fn--N\" \"Wrong number of args (1) passed to: rfc3.ns/mk2/inner--N\" \"Wrong number of args (1) passed to: rfc3.ns/mk\" \"Wrong number of args (0) passed to: clojure.core/first--N\" \"Wrong number of args (1) passed to: rfc3.ns/evalN/fn--N/g--N\"]` got `[\"Wrong number of args (1) passed to: fn\" \"Wrong number of args (1) passed to: fn\" \"Wrong number of args (1) passed to: rfc3.ns/mk\" \"Wrong number of args (0) passed to: clojure.core/first--N\" \"Wrong number of args (1) passed to: fn\"]`")))

(define t0-on? (t0-enabled?))
(define t0-xfail-table
  (let ((h (make-hashtable string-hash string=?)))
    (when t0-on?
      (for-each (lambda (e) (hashtable-set! h (car e) e)) t0-expected-failures))
    h))
(define t0-xfail-reached (make-hashtable string-hash string=?))
(define t0-xfail-hit '())      ; (key owner)
(define t0-xfail-changed '())  ; (key owner want-msg got-msg)
(define t0-xfail-stale '())    ; (key owner reason)

(define (t0-row-key row expr)
  (let ((lbl (jolt-get row kw-label)))
    (if (string? lbl) lbl expr)))

;; --- run ------------------------------------------------------------------------
(define pass 0)
(define fails '())              ; (suite expr msg)
(define suite-pass (make-hashtable string-hash string=?))
(define suite-total (make-hashtable string-hash string=?))
(define (bump! ht k) (hashtable-set! ht k (+ 1 (hashtable-ref ht k 0))))

;; A row that never returns used to stall the whole gate at 100% CPU with nothing
;; printed — in CI, a job that runs to its timeout with no clue which row hung. A
;; watchdog thread watches the row in flight and, past the limit, names it and
;; exits nonzero. It never interrupts a row (that could leave the runtime's locks
;; held mid-update); the process ends instead. JOLT_UNIT_ROW_TIMEOUT overrides the
;; limit in seconds.
(define row-limit-secs
  (or (let ((v (getenv "JOLT_UNIT_ROW_TIMEOUT"))) (and v (string->number v))) 120))
(define row-in-flight #f)      ; (index expr start-seconds) or #f
(fork-thread
  (lambda ()
    (let loop ()
      (sleep (make-time 'time-duration 0 1))
      (let ((r row-in-flight))
        (when (and r (> (- (time-second (current-time)) (caddr r)) row-limit-secs))
          (let ((p (current-error-port)))
            (fprintf p "\nunit gate: row ~a did not finish within ~as — hung?\n  ~a\n"
                     (car r) row-limit-secs (cadr r))
            (flush-output-port p))
          ;; exit from this thread would only unwind this thread; rt.ss's
          ;; jolt-exit-process ends the process from any thread
          (jolt-exit-process 2)))
      (loop))))

;; What a row raised, rendered: "raised" alone left a failure that happened only
;; under load with nothing to go on.
(define (raised-msg e)
  (string-append "raised "
    (guard (_ (#t "(unprintable)"))
      (jolt-repl-str (jolt-unwrap-throw e)))))

(define (record-fail! suite expr xfail msg)
  (if xfail
      (let ((norm (t0-normalize-id-hashes msg)))
        (if (string=? norm (caddr xfail))
            (set! t0-xfail-hit (cons (list (car xfail) (cadr xfail)) t0-xfail-hit))
            (set! t0-xfail-changed (cons (list (car xfail) (cadr xfail) (caddr xfail) norm) t0-xfail-changed))))
      (set! fails (cons (list suite expr msg) fails))))

(let loop ((i 0))
  (when (< i (pvec-count cases))
    (let* ((row (pvec-nth-d cases i jolt-nil))
           (suite (jolt-get row kw-suite))
           (expr (jolt-get row kw-expr))
           (expected (jolt-get row kw-expected))
           (throws? (eq? expected kw-throws))
           (sink (open-output-string))
           (xfail (and t0-on? (hashtable-ref t0-xfail-table (t0-row-key row expr) #f))))
      (when xfail (hashtable-set! t0-xfail-reached (car xfail) #t))
      (bump! suite-total suite)
      (set! row-in-flight (list i expr (time-second (current-time))))
      (guard (e (#t (if throws?
                        (begin
                          (set! pass (+ pass 1))
                          (bump! suite-pass suite)
                          (when xfail
                            (set! t0-xfail-stale (cons (list (car xfail) (cadr xfail) "now passes") t0-xfail-stale))))
                        (record-fail! suite expr xfail (raised-msg e)))))
        (let ((got (jolt-repl-str
                     (parameterize ((current-output-port sink))
                       (jolt-compile-eval (string-append "(do " expr ")") "user")))))
          (cond
            (throws? (record-fail! suite expr xfail (string-append "expected throw; got " got)))
            ((string=? got expected)
             (begin
               (set! pass (+ pass 1))
               (bump! suite-pass suite)
               (when xfail
                 (set! t0-xfail-stale (cons (list (car xfail) (cadr xfail) "now passes") t0-xfail-stale)))))
            (else (record-fail! suite expr xfail
                    (string-append "want `" expected "` got `" got "`"))))))
      (zj-reset!)
      (set! row-in-flight #f))
    (loop (+ i 1))))

(printf "\nunit gate: ~a/~a passed\n" pass (pvec-count cases))
(let-values (((ks vs) (hashtable-entries suite-total)))
  (for-each (lambda (p)
              (printf "  ~a/~a  ~a\n" (hashtable-ref suite-pass (car p) 0) (cdr p) (car p)))
            (list-sort (lambda (a b) (string<? (car a) (car b)))
                       (vector->list (vector-map cons ks vs)))))
(when (> (length fails) 0)
  (printf "\n~a FAIL(s):\n" (length fails))
  (for-each (lambda (f) (printf "  [~a] ~a\n    ~a\n" (car f) (caddr f) (cadr f)))
            (list-head (reverse fails) (min 40 (length fails)))))
(define t0-census-fails #f)
(define t0-xfail-fails #f)
(when t0-on?
  (for-each
    (lambda (entry)
      (unless (hashtable-ref t0-xfail-reached (car entry) #f)
        (set! t0-xfail-stale (cons (list (car entry) (cadr entry) "never reached") t0-xfail-stale))))
    t0-expected-failures)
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
                (printf "  [~a] (~a)\n    want: ~a\n    got:  ~a\n"
                        (list-ref c 0) (list-ref c 1) (list-ref c 2) (list-ref c 3)))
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
         ;; Per-reason ceilings based on clean-cache tier0unit run
         ;; (unsupported-op=1455, compile-files=9, aot-capture=6, direct-linking=0)
         ;; with modest headroom so a partial punt regression cannot pass silently.
         (allowed-reason-caps '((unsupported-op . 1500)
                                (direct-linking . 10)
                                (compile-files . 25)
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
(flush-output-port)
(exit (if (or (> (length fails) 0) t0-census-fails t0-xfail-fails) 1 0))

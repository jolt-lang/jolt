;; tier0-seam-test.ss — tests for Tier-0 seam, JOLT_TIER0 flag, and punt predicates.
;; Run: chez --script test/chez/tier0-seam-test.ss
(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0)
(define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred
    (set! fails (+ fails 1))
    (printf "FAIL: ~a\n" name)))

(define (stat-ref stats key)
  (let ((p (assq key stats))) (and p (cdr p))))

(define (reason-count stats key)
  (let* ((rs (stat-ref stats 'by-reason))
         (p (and rs (assq key rs))))
    (if p (cdr p) 0)))

(define (op-count stats key)
  (let* ((os (stat-ref stats 'by-op))
         (p (and os (assq key os))))
    (if p (cdr p) 0)))

;; --- 1. JOLT_TIER0 flag parsing ---------------------------------------------
(define orig-env (getenv "JOLT_TIER0"))
(define (with-tier0 val thunk)
  (putenv "JOLT_TIER0" val)
  (dynamic-wind
    (lambda () #f)
    thunk
    (lambda () (putenv "JOLT_TIER0" (or orig-env "")))))

(with-tier0 ""      (lambda () (ok "empty JOLT_TIER0 -> #f" (not (t0-enabled?)))))
(with-tier0 "0"     (lambda () (ok "JOLT_TIER0=0 -> #f" (not (t0-enabled?)))))
(with-tier0 "false" (lambda () (ok "JOLT_TIER0=false -> #f" (not (t0-enabled?)))))
(with-tier0 "no"    (lambda () (ok "JOLT_TIER0=no -> #f" (not (t0-enabled?)))))
(with-tier0 "off"   (lambda () (ok "JOLT_TIER0=off -> #f" (not (t0-enabled?)))))
(with-tier0 "2"     (lambda () (ok "JOLT_TIER0=2 -> #f" (not (t0-enabled?)))))
(with-tier0 "1"     (lambda () (ok "JOLT_TIER0=1 -> #t" (t0-enabled?))))
(with-tier0 "true"  (lambda () (ok "JOLT_TIER0=true -> #t" (t0-enabled?))))
(with-tier0 "TRUE"  (lambda () (ok "JOLT_TIER0=TRUE -> #t" (t0-enabled?))))
(with-tier0 "True"  (lambda () (ok "JOLT_TIER0=True -> #t" (t0-enabled?))))
(with-tier0 "yes"   (lambda () (ok "JOLT_TIER0=yes -> #t" (t0-enabled?))))
(with-tier0 "YES"   (lambda () (ok "JOLT_TIER0=YES -> #t" (t0-enabled?))))
(with-tier0 "on"    (lambda () (ok "JOLT_TIER0=on -> #t" (t0-enabled?))))
(with-tier0 "ON"    (lambda () (ok "JOLT_TIER0=ON -> #t" (t0-enabled?))))

;; --- 2. Disabled path leaves stats untouched --------------------------------
(t0-stats-reset!)
(with-tier0 "0"
  (lambda ()
    (ok "disabled eval (+ 1 2) => 3" (equal? 3 (jolt-compile-eval "(+ 1 2)" "user")))
    (let ((s (jolt-tier0-stats)))
      (ok "disabled attempts == 0" (= 0 (stat-ref s 'attempts)))
      (ok "disabled punted == 0" (= 0 (stat-ref s 'punted)))
      (ok "disabled executed == 0" (= 0 (stat-ref s 'executed))))
    (let* ((ctx (make-analyze-ctx "user"))
           (node (jolt-ce-analyze ctx (jolt-ce-read "(+ 1 2)"))))
      (ok "direct jolt-tier0-try-eval returns t0-punt when disabled"
          (eq? t0-punt (jolt-tier0-try-eval node ctx "user" #f #f #f))))))

;; --- 3. Enabled path executes core IR ops and punts unsupported ops cleanly --
(t0-stats-reset!)
(with-tier0 "1"
  (lambda ()
    (ok "enabled eval (+ 1 2) => 3" (equal? 3 (jolt-compile-eval "(+ 1 2)" "user")))
    (ok "enabled eval def" (var-cell? (jolt-compile-eval "(def t0-seam-x 42)" "user")))
    (ok "enabled eval def value" (equal? 42 (jolt-compile-eval "t0-seam-x" "user")))
    (ok "enabled eval let" (equal? 15 (jolt-compile-eval "(let [a 10] (+ a 5))" "user")))
    (ok "enabled eval permanently punted ffi-layout"
        (pmap? (jolt-compile-eval "(jolt.ffi/__layout [:struct [[:x :int32]]])" "user")))
    (let ((s (jolt-tier0-stats)))
      (ok "enabled attempts == 5" (= 5 (stat-ref s 'attempts)))
      (ok "enabled executed == 4" (= 4 (stat-ref s 'executed)))
      (ok "enabled punted == 1" (= 1 (stat-ref s 'punted)))
      (ok "unsupported-op count == 1" (= 1 (reason-count s 'unsupported-op)))
      (ok "by-op ffi-layout == 1" (= 1 (op-count s 'ffi-layout))))))

;; --- 4. Mandatory punt predicates -------------------------------------------
(define set-trace-frames! (var-deref "jolt.backend-scheme" "set-trace-frames!"))
(define set-target!       (var-deref "jolt.backend-scheme" "set-target!"))

(with-tier0 "1"
  (lambda ()
    ;; trace-frames: Tier-0 executes under traced mode without punting (jolt-70)
    (t0-stats-reset!)
    (dynamic-wind
      (lambda () (set-trace-frames! #t))
      (lambda () (ok "trace-frames eval (+ 2 3) => 5" (equal? 5 (jolt-compile-eval "(+ 2 3)" "user"))))
      (lambda () (set-trace-frames! #f)))
    (let ((s (jolt-tier0-stats)))
      (ok "trace-frames does not punt" (= 0 (reason-count s 'trace-frames)))
      (ok "trace-frames executes on Tier-0" (= 1 (stat-ref s 'executed))))

    ;; aot-capture (non-tee: clojure.core/compile, jolt.loader, build-jolt) still punts
    (t0-stats-reset!)
    (let ((p (open-output-string)))
      (parameterize ((jolt-aot-capture p) (jolt-aot-tier0-tee #f))
        (jolt-compile-eval "(+ 2 3)" "user"))
      (ok "punt predicate: aot-capture" (= 1 (reason-count (jolt-tier0-stats) 'aot-capture)))
      (ok "aot-capture received emitted scm" (> (string-length (get-output-string p)) 0)))

    ;; aot-capture with jolt-aot-tier0-tee executes on Tier-0 AND tees emitted scm
    (t0-stats-reset!)
    (let ((p (open-output-string)))
      (parameterize ((jolt-aot-capture p) (jolt-aot-tier0-tee #t))
        (ok "tier0-tee eval (+ 2 3) => 5" (equal? 5 (jolt-compile-eval "(+ 2 3)" "user"))))
      (let ((s (jolt-tier0-stats)))
        (ok "tier0-tee does not punt on aot-capture" (= 0 (reason-count s 'aot-capture)))
        (ok "tier0-tee executes on Tier-0" (= 1 (stat-ref s 'executed)))
        (ok "tier0-tee wrote emitted scm" (> (string-length (get-output-string p)) 0))))

    ;; in-build
    (t0-stats-reset!)
    (parameterize ((jolt-check-in-build #t))
      (jolt-compile-eval "(+ 2 3)" "user"))
    (ok "punt predicate: in-build" (= 1 (reason-count (jolt-tier0-stats) 'in-build)))

    ;; *compile-files*
    (t0-stats-reset!)
    (let ((cf-cell (var-cell-lookup "clojure.core" "*compile-files*")))
      (dyn-with-frame (list (cons cf-cell #t))
        (lambda () (jolt-compile-eval "(+ 2 3)" "user"))))
    (ok "punt predicate: compile-files" (= 1 (reason-count (jolt-tier0-stats) 'compile-files)))

    ;; direct-linking
    (t0-stats-reset!)
    (jolt-compile-eval "(binding [*compiler-options* {:direct-linking true}] (eval '(+ 2 3)))" "user")
    (ok "punt predicate: direct-linking" (= 1 (reason-count (jolt-tier0-stats) 'direct-linking)))

    ;; debug-locals
    (t0-stats-reset!)
    (let ((orig jolt-debug-locals-on?))
      (dynamic-wind
        (lambda () (set! jolt-debug-locals-on? #t))
        (lambda () (jolt-compile-eval "(+ 2 3)" "user"))
        (lambda () (set! jolt-debug-locals-on? orig))))
    (ok "punt predicate: debug-locals" (= 1 (reason-count (jolt-tier0-stats) 'debug-locals)))

    ;; profile
    (t0-stats-reset!)
    (let ((orig sa-profile-on?))
      (dynamic-wind
        (lambda () (set! sa-profile-on? #t))
        (lambda () (jolt-compile-eval "(+ 2 3)" "user"))
        (lambda () (set! sa-profile-on? orig))))
    (ok "punt predicate: profile" (= 1 (reason-count (jolt-tier0-stats) 'profile)))

    ;; gambit-target (direct call: emitting gambit Scheme into Chez eval is not needed)
    (t0-stats-reset!)
    (let* ((ctx (make-analyze-ctx "user"))
           (node (jolt-ce-analyze ctx (jolt-ce-read "(+ 2 3)"))))
      (dynamic-wind
        (lambda () (set-target! (keyword #f "gambit")))
        (lambda ()
          (ok "gambit-target returns t0-punt"
              (eq? t0-punt (jolt-tier0-try-eval node ctx "user" #f #f #f))))
        (lambda () (set-target! (keyword #f "chez")))))
    (ok "punt predicate: gambit-target" (= 1 (reason-count (jolt-tier0-stats) 'gambit-target)))))

;; --- 5. Seam invariants under JOLT_TIER0=1 ----------------------------------
(with-tier0 "1"
  (lambda ()
    ;; hc-probe-expansions: top-level non-do macro expands exactly once
    (jolt-compile-eval "(def t0-mac-cnt (atom 0))" "user")
    (jolt-compile-eval "(defmacro t0-once-mac [x] (swap! t0-mac-cnt inc) `(+ ~x 1))" "user")
    (ok "non-do macro evaluates correctly" (equal? 42 (jolt-compile-eval "(t0-once-mac 41)" "user")))
    (ok "hc-probe-expansions prevents double macro expansion"
        (equal? 1 (jolt-compile-eval "@t0-mac-cnt" "user")))

    ;; jolt-name-frame is NOT active during runtime execution
    (let ((n (string->number (jolt-str-render-one (jolt-compile-eval "(gensym \"\")" "user")))))
      (ok "runtime gensym draws from process counter (< 2^42)" (and n (< n (expt 2 42)))))

    ;; jolt-eval-site-armed / ce-form-site preserved on sited load-string throw
    (let* ((ex-data-fn (var-deref "clojure.core" "ex-data"))
           (ed-got
             (guard (e (#t (ex-data-fn (jolt-unwrap-throw e))))
               (jolt-compile-eval "(load-string \"\\n(def t0-bad (/ 1 0))\")" "user")
               #f)))
      (ok "sited def throw reports :clojure.error/line 2 under JOLT_TIER0=1"
          (and (pmap? ed-got) (equal? 2 (jolt-get ed-got (keyword "clojure.error" "line") #f))))
      (ok "sited def throw reports :clojure.error/column 13 under JOLT_TIER0=1"
          (and (pmap? ed-got) (equal? 13 (jolt-get ed-got (keyword "clojure.error" "column") #f)))))

    ;; jolt-analyze-emit-form hook observes punted forms without re-analyzing
    (let ((seen '())
          (real-emit jolt-analyze-emit-form))
      (jolt-compile-eval "(reset! t0-mac-cnt 0)" "user")
      (dynamic-wind
        (lambda ()
          (set! jolt-analyze-emit-form
                (lambda (form ns)
                  (let ((scm (real-emit form ns)))
                    (set! seen (cons scm seen))
                    scm))))
        (lambda ()
          (ok "hooked eval under JOLT_TIER0=1 => 10"
              (equal? 10 (jolt-compile-eval "(t0-once-mac 9)" "user"))))
        (lambda () (set! jolt-analyze-emit-form real-emit)))
      (ok "jolt-analyze-emit-form hook saw punted form" (= 1 (length seen)))
      (ok "hooked punt did not double-expand macro"
          (equal? 1 (jolt-compile-eval "@t0-mac-cnt" "user"))))

    ;; Non-punt thunk return runs via ce-run-thunk with form/outer forwarded,
    ;; site cell armed->unarmed, and aot-capture disabled during execution.
    (let ((orig-try ce-tier0-try-eval)
          (got-form #f)
          (got-outer #f)
          (armed-in-thunk 'unset)
          (site-in-thunk #f)
          (cap-in-thunk 'unset))
      (dynamic-wind
        (lambda ()
          (set! ce-tier0-try-eval
                (lambda (node ctx ns armed form outer)
                  (set! got-form form)
                  (set! got-outer outer)
                  (lambda ()
                    (set! armed-in-thunk (jolt-eval-site-armed))
                    (let ((c (jolt-eval-site-cell)))
                      (set! site-in-thunk (and c (unbox c))))
                    (set! cap-in-thunk (jolt-aot-capture))
                    99))))
        (lambda ()
          (let ((cell (box 777))
                (p (open-output-string)))
            (parameterize ((jolt-eval-site-armed #t)
                           (jolt-eval-site-cell cell)
                           (jolt-aot-capture p))
              (ok "non-punt thunk return value"
                  (equal? 99 (jolt-compile-eval "(+ 1 2)" "user"))))
            (ok "non-punt thunk receives form" (cseq? got-form))
            (ok "non-punt thunk receives outer (#f for plain form)" (eq? #f got-outer))
            (ok "ce-run-thunk disarms jolt-eval-site-armed inside thunk" (eq? #f armed-in-thunk))
            (ok "ce-run-thunk sets eval-site cell to ce-form-site" (equal? 0 site-in-thunk))
            (ok "ce-run-thunk disables jolt-aot-capture inside thunk" (eq? #f cap-in-thunk))
            (ok "non-punt thunk writes nothing to aot-capture" (= 0 (string-length (get-output-string p))))))
        (lambda () (set! ce-tier0-try-eval orig-try))))))

;; --- IR op coverage ----------------------------------------------------------
;; jolt.ir/node-ops is the IR's own list of ops. Each must be compiled by Tier-0
;; (t0-handled-ops) or deliberately punted (t0-allowed-punt-ops); a handled op the
;; IR no longer has is stale.
(let* ((ir-ops (map (lambda (k) (string->symbol (keyword-t-name k)))
                    (seq->list (var-deref "jolt.ir" "node-ops"))))
       (unplaced (filter (lambda (op) (not (or (memq op t0-handled-ops)
                                               (memq op t0-allowed-punt-ops))))
                         ir-ops))
       (stale (filter (lambda (op) (not (memq op ir-ops))) t0-handled-ops)))
  (ok (format "every jolt.ir/node-ops op is handled or punted by Tier-0 (unplaced: ~s)" unplaced)
      (null? unplaced))
  (ok (format "every Tier-0 handled op is a jolt.ir/node-ops op (stale: ~s)" stale)
      (null? stale)))

(printf "tier0-seam: ~a checks, ~a failure(s)\n" total fails)
(exit (if (= fails 0) 0 1))

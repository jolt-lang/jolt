;; run-narrow.ss — nilable record types + flow-sensitive some?/nil? narrowing.
;;
;; A protocol method (or `if`) returning a record-or-nil types as a NILABLE record:
;; some?/nil? do NOT fold on it (it might be nil), so a runtime guard stays. Inside
;; (if (some? x) ..) / (if x ..) the then-branch narrows x to the non-nil record, so
;; its field reads bare-index and unbox. This is the ray tracer's
;; (let [scattered (scatter ..)] (if (some? scattered) (.. (:ray scattered) ..))).
;;
;; The load-bearing soundness check: the nil case must still take the else branch —
;; narrowing must NOT fold the guard away (else a real nil reaches the bare read).
;;
;;   chez --script host/chez/run-narrow.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes! (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer! (var-deref "jolt.passes.types.whole" "wp-infer!"))
(define run-passes (var-deref "jolt.passes" "run-passes"))
(define emit (var-deref "jolt.backend-scheme" "emit"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") U)
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))
(define (built scm) (eval (read (open-input-string scm)) (interaction-environment)))
(evals "(defrecord R [^double k])")
(evals "(defprotocol P (m [x]))")
(evals "(defrecord A [v] P (m [x] (->R 1.0)))")
(evals "(defrecord B [v] P (m [x] (if (< (:v x) 0) (->R 2.0) nil)))")  ; B.m returns R-or-nil
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (chez-protocol-methods-map))
(set-optimize! #t)
(define na (anode "(defrecord A [v] P (m [x] (->R 1.0)))"))
(define nb (anode "(defrecord B [v] P (m [x] (if (< (:v x) 0) (->R 2.0) nil)))"))
;; guarded read: inside (some? s), s narrows to non-nil R -> (:k s) bare-indexes + unboxes
(define f (anode "(def f (fn [a] (let [s (m a)] (if (some? s) (* (:k s) 2.0) 0.0))))"))
(wp-infer! U (jolt-vector (anode "(defprotocol P (m [x]))") na nb f))
(define fe (emit (run-passes f (make-analyze-ctx "user") U)))
(gate-check "guarded nullable read direct-accesses" (gate-sub? fe "jrec1-f0") #t)
(gate-check "guarded nullable read unboxes to fl*" (gate-sub? fe "fl*") #t)

;; CORRECTNESS + the load-bearing soundness check: the nil case must take the else
;; branch (the guard is preserved), not run the bare read on nil.
(built fe)
(define ff (var-deref "user" "f"))
(gate-check "non-nil (A.m -> R 1.0)"      (jolt-invoke ff (evals "(->A 5)"))  2.0)
(gate-check "non-nil (B.m v<0 -> R 2.0)"  (jolt-invoke ff (evals "(->B -5)")) 4.0)
(gate-check "nil case takes else (guard preserved, no crash)"
       (jolt-invoke ff (evals "(->B 5)")) 0.0)

;; an UNGUARDED nullable read must stay safe: jrec-field-at falls back to jolt-get on
;; nil. (Its result type is conservative — no unbox — so this just checks no crash.)
(define g (anode "(def g (fn [a] (let [s (m a)] (:k s))))"))
(define ge (emit (run-passes g (make-analyze-ctx "user") U)))
;; an UNGUARDED nullable read must NOT take the direct (nil-unsafe) accessor — it
;; keeps the nil-safe jrec-field-at path, so a nil receiver returns nil instead of
;; crashing a bare slot load.
(gate-check "unguarded nilable read stays nil-safe (no direct accessor)" (gate-sub? ge "jrec1-f0") #f)
(built ge)
(define gg (var-deref "user" "g"))
(gate-check "unguarded nullable read on nil returns nil" (jolt-nil? (jolt-invoke gg (evals "(->B 5)"))) #t)
(gate-check "unguarded nullable read on non-nil returns the field" (jolt-invoke gg (evals "(->A 5)")) 1.0)

;; min/max return an operand unchanged, so double contagion would corrupt the
;; result type: (min 2.5 1) must be 1 (int), not 1.0; (max 2.5 3) must be 3, not
;; 3.0. dbl-arith-ops now excludes min/max — pre-fix the int literal was coerced
;; to a flonum before min/max saw it, so the release/--opt build printed 1.0/3.0.
(define mm (anode "(def mm (fn [] (let [x 2.5] (min x 1))))"))
(define mme (emit (run-passes mm (make-analyze-ctx "user") U)))
(built mme)
(gate-check "min preserves exact operand (no double contagion)"
       (jolt-invoke0 (var-deref "user" "mm")) 1)
(define mx (anode "(def mx (fn [] (let [x 2.5] (max x 3))))"))
(define mxe (emit (run-passes mx (make-analyze-ctx "user") U)))
(built mxe)
(gate-check "max preserves exact operand (no double contagion)"
       (jolt-invoke0 (var-deref "user" "mx")) 3)

;; instance? of a record's class proves the record, so its fields read bare, however the
;; test is put (jolt.passes.outcomes)
(define (passed src) (run-passes (anode src) (make-analyze-ctx "user") U))
(define (bare-read? src) (gate-sub? (emit (passed src)) "jrec1-f0"))
(for-each
  (lambda (body) (gate-check (string-append "reads bare: " body) (bare-read? (string-append "(fn [x y] " body ")")) #t))
  '("(if (instance? R x) (:k x) 0)" "(if (instance? user.R x) (:k x) 0)" "(let [r? (instance? R x)] (if r? (:k x) 0))"
    "(condp instance? x R (:k x) 0)" "(cond (instance? A x) 1 (instance? R x) (:k x) :else 0)"
    "(let [z x] (if (instance? R z) (:k x) 0))" "(when (and (instance? R x) y) (:k x))"
    "(if (not (instance? R x)) 0 (:k x))"))
(for-each
  (lambda (body) (gate-check (string-append "not proven: " body) (bare-read? (string-append "(fn [x y] " body ")")) #f))
  '("(if (instance? R x) 0 (:k x))" "(let [r? (instance? R x) x y] (if r? (:k x) 0))" "(if (instance? y x) (:k x) 0)"
    "(if (or (instance? R x) y) (:k x) 0)" "(if (or (instance? R x) (instance? A x)) (:k x) 0)"
    "(let [r? (instance? R x)] (lazy-seq (if r? (list (:k x)) nil)))"))
(built (emit (passed "(def by-class (fn [x] (if (instance? R x) (:k x) :no)))")))
(define (by-class v) (jolt-invoke (var-deref "user" "by-class") (evals v)))
(gate-check "the record reads its field" (by-class "(->R 1.5)") 1.5)
(for-each (lambda (v) (gate-check (string-append v " is no R") (by-class v) (keyword #f "no")))
  '("nil" "(->A 5)" "{:k 1}" "5"))
;; ...and folds where the type settles it
(define (folds-to src) (jolt-get (jolt-get (passed src) (keyword #f "body") jolt-nil) (keyword #f "val") 'no-const))
(gate-check "a record is of its class" (folds-to "(let [r (->R 1.0)] (instance? R r))") #t)
(gate-check "...and of no other record's" (folds-to "(let [r (->R 1.0)] (instance? A r))") #f)

;; What a test proves reaches the fl ops too: number? of a flonum or nil leaves the flonum.
;; Not when the program holds the var of the fn that answered it, or of the test: with-redefs
;; can give either another fn, so nothing is known of the value.
(evals "(declare mk)")
(define claims
  (map (lambda (s) (list (car s) (anode (cdr s))))
       '(("mk" . "(def mk (fn [] (->R 1.5)))")
         ("times" . "(def times (fn [] (* (:k (mk)) 2.0)))")
         ("less" . "(def less (fn [] (< (:k (mk)) 2.0)))")
         ("held" . "(def held (fn [] (let [k (:k (mk))] (* k k))))")
         ("arm" . "(def arm (fn [c] (* (if c (:k (mk)) 1.0) 2.0)))")
         ("some-k" . "(def some-k (fn [a] (let [y (:k (m a))] (if (number? y) (* y 2.0) :no))))"))))
(define (emitted name) (emit (run-passes (cadr (assoc name claims)) (make-analyze-ctx "user") U)))
(define (type-claims!)
  (wp-infer! U (apply jolt-vector (anode "(defprotocol P (m [x]))") na nb (map cadr claims))))
(type-claims!)
(for-each (lambda (name)
            (let ((e (emitted name)))
              (gate-check (string-append "takes the flonum as it is: " name)
                (and (or (gate-sub? e "fl*") (gate-sub? e "fl<")) (not (gate-sub? e "flonum?"))) #t)))
          '("times" "less" "held" "arm" "some-k"))
(let ((held ((var-deref "jolt.passes.types.program" "held-vars")
             (jolt-vector (anode "(with-redefs [mk nil number? nil] nil)")) (jolt-vector) #f))
      (mark-held (var-deref "jolt.passes.types.program" "mark-held")))
  (set! claims (map (lambda (c) (list (car c) (mark-held held (cadr c)))) claims)))
(type-claims!)
(for-each (lambda (c) (built (emitted (car c)))) claims)
(gate-check "of fns the program holds"
            (evals "(= [3.0 true 2.25 3.0 2.0 :no]
                       [(times) (less) (held) (arm true) (some-k (->A 5)) (some-k (->B 5))])") #t)
(for-each
  (lambda (call)
    (gate-check (string-append "a rebound fn answers no flonum: " call)
      (evals (string-append "(with-redefs [mk (constantly {:k \"abcdefgh\"})]
                               (try " call " (catch ClassCastException _ :cast)))"))
      (keyword #f "cast")))
  '("(times)" "(less)" "(held)" "(arm true)"))
(gate-check "nor does a rebound test make one of nil"
  (evals "(with-redefs [number? (constantly true)] (try (some-k (->B 5)) (catch NullPointerException _ :npe)))")
  (keyword #f "npe"))
(gate-check "a rebound fn answers another number" (evals "(with-redefs [mk (constantly {:k 3})] (times))") 6.0)

(gate-summary "narrow")

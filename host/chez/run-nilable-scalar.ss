;; run-nilable-scalar.ss — nilability on scalar/string/vector types + narrowing.
;;
;; A record field joining a flonum and nil used to widen to :any, so a guarded
;; read stayed generic. The lattice now keeps a nilable wrapper around concrete
;; scalar/string/vector types; some?/nil?/truthy guards strip it in the branch,
;; and the numeric pass narrows its maybe-double local so guarded arithmetic
;; unboxes to fl*. Unguarded reads stay generic (sound, as nil must take the
;; generic error path, never an fl op).
;;
;;   chez --script host/chez/run-nilable-scalar.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze              (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes!   (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!            (var-deref "jolt.passes.types" "wp-infer!"))
(define run-passes           (var-deref "jolt.passes" "run-passes"))
(define emit                 (var-deref "jolt.backend-scheme" "emit"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") U)
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))
(define (built scm) (eval (read (open-input-string scm)) (interaction-environment)))
(define (compiled-eval src)
  (let* ((ir (anode src))
         (e (emit (run-passes ir (make-analyze-ctx "user") U))))
    (built e)
    e))

;; --- records whose fields join a concrete type with nil ----------------------
(evals "(defrecord NBox [v])")
(evals "(defrecord SBox [s])")
(evals "(defrecord VBox [xs])")
(evals "(defrecord MixBox [v])")
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (chez-protocol-methods-map))
(set-optimize! #t)

(define ndef (anode "(defrecord NBox [v])"))
(define sdef (anode "(defrecord SBox [s])"))
(define vdef (anode "(defrecord VBox [xs])"))
(define mdef (anode "(defrecord MixBox [v])"))
(define nmk1 (anode "(def nmk1 (fn [] (->NBox 1.5)))"))
(define nmk2 (anode "(def nmk2 (fn [] (->NBox nil)))"))
(define smk1 (anode "(def smk1 (fn [] (->SBox \"abc\")))"))
(define smk2 (anode "(def smk2 (fn [] (->SBox nil)))"))
(define vmk1 (anode "(def vmk1 (fn [] (->VBox [1.5])))"))
(define vmk2 (anode "(def vmk2 (fn [] (->VBox nil)))"))
(define mmk1 (anode "(def mmk1 (fn [] (->MixBox 1.5)))"))
(define mmk2 (anode "(def mmk2 (fn [] (->MixBox \"x\")))"))

(define n-some  (anode "(def n-some (fn [b] (let [v (:v b)] (if (some? v) (* v 2.0) 0.0))))"))
(define n-truthy (anode "(def n-truthy (fn [b] (let [v (:v b)] (if v (* v 2.0) 0.0))))"))
(define n-nil   (anode "(def n-nil (fn [b] (let [v (:v b)] (if (nil? v) 0.0 (* v 2.0)))))"))
(define n-dbl   (anode "(def n-dbl (fn [b] (let [v (:v b)] (if (double? v) (* v 2.0) 0.0))))"))
(define n-unguarded (anode "(def n-unguarded (fn [b] (let [v (:v b)] (* v 2.0))))"))
(define s-some  (anode "(def s-some (fn [b] (let [s (:s b)] (if (some? s) (count s) 0))))"))
(define s-unguarded (anode "(def s-unguarded (fn [b] (count (:s b))))"))
(define v-some  (anode "(def v-some (fn [b] (let [xs (:xs b)] (if (some? xs) (* (nth xs 0) 2.0) 0.0))))"))
(define n-use1  (anode "(def n-use1 (fn [] (n-some (nmk1))))"))
(define n-use2  (anode "(def n-use2 (fn [] (n-some (nmk2))))"))
(define n-use3  (anode "(def n-use3 (fn [] (n-truthy (nmk1))))"))
(define n-use4  (anode "(def n-use4 (fn [] (n-truthy (nmk2))))"))
(define n-use5  (anode "(def n-use5 (fn [] (n-nil (nmk1))))"))
(define n-use6  (anode "(def n-use6 (fn [] (n-nil (nmk2))))"))
(define s-use1  (anode "(def s-use1 (fn [] (s-some (smk1))))"))
(define s-use2  (anode "(def s-use2 (fn [] (s-some (smk2))))"))
(define v-use1  (anode "(def v-use1 (fn [] (v-some (vmk1))))"))
(define v-use2  (anode "(def v-use2 (fn [] (v-some (vmk2))))"))
(define all-nodes
  (list ndef sdef vdef mdef nmk1 nmk2 smk1 smk2 vmk1 vmk2 mmk1 mmk2
        n-some n-truthy n-nil n-dbl n-unguarded s-some s-unguarded v-some
        n-use1 n-use2 n-use3 n-use4 n-use5 n-use6 s-use1 s-use2 v-use1 v-use2))
(wp-infer! U (apply jolt-vector all-nodes))

;; --- guarded reads unbox / specialize ----------------------------------------
(define n-some-e (compiled-eval "(def n-some (fn [b] (let [v (:v b)] (if (some? v) (* v 2.0) 0.0))))"))
(gate-check "some? guarded nilable double unboxes to fl*" (gate-sub? n-some-e "fl*") #t)
(define n-truthy-e (compiled-eval "(def n-truthy (fn [b] (let [v (:v b)] (if v (* v 2.0) 0.0))))"))
(gate-check "truthy guarded nilable double unboxes to fl*" (gate-sub? n-truthy-e "fl*") #t)
(define n-nil-e (compiled-eval "(def n-nil (fn [b] (let [v (:v b)] (if (nil? v) 0.0 (* v 2.0)))))"))
(gate-check "nil? else branch unboxes to fl*" (gate-sub? n-nil-e "fl*") #t)
(define n-dbl-e (compiled-eval "(def n-dbl (fn [b] (let [v (:v b)] (if (double? v) (* v 2.0) 0.0))))"))
(gate-check "double? test unboxes nilable double to fl*" (gate-sub? n-dbl-e "fl*") #t)
(define s-some-e (compiled-eval "(def s-some (fn [b] (let [s (:s b)] (if (some? s) (count s) 0))))"))
(gate-check "some? guarded nilable string lowers count to jolt-str-count"
            (gate-sub? s-some-e "jolt-str-count") #t)
(define v-some-e (compiled-eval "(def v-some (fn [b] (let [xs (:xs b)] (if (some? xs) (* (nth xs 0) 2.0) 0.0))))"))
(gate-check "some? guarded nilable vector types nth and unboxes fl*"
            (gate-sub? v-some-e "fl*") #t)

;; --- unguarded reads stay generic --------------------------------------------
(define n-ung-e (compiled-eval "(def n-unguarded (fn [b] (let [v (:v b)] (* v 2.0))))"))
(gate-check "unguarded nilable double stays generic (no fl*)" (gate-sub? n-ung-e "fl*") #f)
(define s-ung-e (compiled-eval "(def s-unguarded (fn [b] (count (:s b))))"))
(gate-check "unguarded nilable string stays generic (no jolt-str-count)"
            (gate-sub? s-ung-e "jolt-str-count") #f)

;; --- conflicting join still stays :any ---------------------------------------
(define m-use3 (anode "(def m-use3 (fn [b] (let [v (:v b)] (if (some? v) (* v 2.0) 0.0))))"))
(define m-call1 (anode "(def m-call1 (fn [] (m-use3 (mmk1))))"))
(define m-call2 (anode "(def m-call2 (fn [] (m-use3 (mmk2))))"))
(wp-infer! U (apply jolt-vector (append all-nodes (list m-use3 m-call1 m-call2))))
(define m-e (emit (run-passes m-use3 (make-analyze-ctx "user") U)))
(gate-check "conflicting double+string field stays generic (no fl*)" (gate-sub? m-e "fl*") #f)

;; --- runtime: both branches work (no guard folding, no nil in fl op) ---------
(define nbox  (evals "(->NBox 1.5)"))
(define nbox0 (evals "(->NBox nil)"))
(define sbox  (evals "(->SBox \"abc\")"))
(define sbox0 (evals "(->SBox nil)"))
(define vbox  (evals "(->VBox [1.5])"))
(define vbox0 (evals "(->VBox nil)"))
(built n-some-e)
(define f-n-some (var-deref "user" "n-some"))
(gate-check "n-some non-nil -> 3.0" (jolt-invoke f-n-some nbox) 3.0)
(gate-check "n-some nil -> 0.0" (jolt-invoke f-n-some nbox0) 0.0)
(built n-nil-e)
(define f-n-nil (var-deref "user" "n-nil"))
(gate-check "n-nil non-nil -> 3.0" (jolt-invoke f-n-nil nbox) 3.0)
(gate-check "n-nil nil -> 0.0" (jolt-invoke f-n-nil nbox0) 0.0)
(built s-some-e)
(define f-s-some (var-deref "user" "s-some"))
(gate-check "s-some non-nil -> 3" (jolt-invoke f-s-some sbox) 3)
(gate-check "s-some nil -> 0" (jolt-invoke f-s-some sbox0) 0)
(built v-some-e)
(define f-v-some (var-deref "user" "v-some"))
(gate-check "v-some non-nil -> 3.0" (jolt-invoke f-v-some vbox) 3.0)
(gate-check "v-some nil -> 0.0" (jolt-invoke f-v-some vbox0) 0.0)

(gate-summary "nilable-scalar")

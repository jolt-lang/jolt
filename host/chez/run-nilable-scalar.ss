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
(define wp-infer!            (var-deref "jolt.passes.types.whole" "wp-infer!"))
(define param-num-seeds-for  (var-deref "jolt.passes.types" "param-num-seeds-for"))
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

;; --- recursive wrapper traversal --------------------------------------------
(gate-check "cap traverses a nilable vector at the depth limit"
            (jolt=2 (evals "(jolt.passes.types.lattice/cap (jolt.passes.types.lattice/join-t {:vec :double} :nil) 0)")
                    (evals ":any"))
            #t)
(gate-check "erase-decl traverses a nilable vector"
            (jolt=2 (evals "(jolt.passes.types.lattice/erase-decl (jolt.passes.types.lattice/join-t {:vec (jolt.passes.types.lattice/decl :str)} :nil))")
                    (evals "{:nilable true :nilable-base {:vec :any}}"))
            #t)

;; A recursive nilable vector must still reach the bounded lattice fixpoint.
;; The unrelated flonum fn makes erasing every seed on non-convergence observable.
(define RU ((var-deref "jolt.passes.types" "new-unit")))
(set-record-shapes! RU (jolt-hash-map))
(set-protocol-methods! RU (jolt-hash-map))
(define rec-vec (anode "(def rec-vec (fn [x] (if x [(rec-vec false)] nil)))"))
(define unrelated (anode "(def unrelated (fn [x] (* x 2.0)))"))
(define unrelated-use (anode "(def unrelated-use (fn [] (unrelated 1.5)))"))
(gate-check "recursive nilable vector reaches a sound WP fixpoint"
            (wp-infer! RU (jolt-vector rec-vec unrelated unrelated-use)) #t)
(gate-check "recursive nilable vector preserves an unrelated numeric seed"
            (jolt=2 (jolt-get (param-num-seeds-for RU "user/unrelated") "x")
                    (evals ":double"))
            #t)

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
(define n-get   (anode "(def n-get (fn [b] (let [v (get b :v)] (if (some? v) (* v 2.0) 0.0))))"))
(define n-unguarded (anode "(def n-unguarded (fn [b] (let [v (:v b)] (* v 2.0))))"))
(define s-some  (anode "(def s-some (fn [b] (let [s (:s b)] (if (some? s) (count s) 0))))"))
(define s-type  (anode "(def s-type (fn [b] (let [s (:s b)] (if (string? s) (count s) 0))))"))
(define s-unguarded (anode "(def s-unguarded (fn [b] (count (:s b))))"))
(define v-some  (anode "(def v-some (fn [b] (let [xs (:xs b)] (if (some? xs) (* (nth xs 0) 2.0) 0.0))))"))
(define n-use1  (anode "(def n-use1 (fn [] (n-some (nmk1))))"))
(define n-use2  (anode "(def n-use2 (fn [] (n-some (nmk2))))"))
(define n-use3  (anode "(def n-use3 (fn [] (n-truthy (nmk1))))"))
(define n-use4  (anode "(def n-use4 (fn [] (n-truthy (nmk2))))"))
(define n-use5  (anode "(def n-use5 (fn [] (n-nil (nmk1))))"))
(define n-use6  (anode "(def n-use6 (fn [] (n-nil (nmk2))))"))
(define n-use7  (anode "(def n-use7 (fn [] (n-get (nmk1))))"))
(define n-use8  (anode "(def n-use8 (fn [] (n-get (nmk2))))"))
(define s-use1  (anode "(def s-use1 (fn [] (s-some (smk1))))"))
(define s-use2  (anode "(def s-use2 (fn [] (s-some (smk2))))"))
(define s-use3  (anode "(def s-use3 (fn [] (s-type (smk1))))"))
(define s-use4  (anode "(def s-use4 (fn [] (s-type (smk2))))"))
(define v-use1  (anode "(def v-use1 (fn [] (v-some (vmk1))))"))
(define v-use2  (anode "(def v-use2 (fn [] (v-some (vmk2))))"))
(define all-nodes
  (list ndef sdef vdef mdef nmk1 nmk2 smk1 smk2 vmk1 vmk2 mmk1 mmk2
        n-some n-truthy n-nil n-dbl n-get n-unguarded s-some s-type s-unguarded v-some
        n-use1 n-use2 n-use3 n-use4 n-use5 n-use6 n-use7 n-use8
        s-use1 s-use2 s-use3 s-use4 v-use1 v-use2))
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
(define n-get-e (compiled-eval "(def n-get (fn [b] (let [v (get b :v)] (if (some? v) (* v 2.0) 0.0))))"))
(gate-check "get lookup of guarded nilable double unboxes to fl*" (gate-sub? n-get-e "fl*") #t)
(define s-some-e (compiled-eval "(def s-some (fn [b] (let [s (:s b)] (if (some? s) (count s) 0))))"))
(gate-check "some? guarded nilable string lowers count to jolt-str-count"
            (gate-sub? s-some-e "jolt-str-count") #t)
(define s-type-e (compiled-eval "(def s-type (fn [b] (let [s (:s b)] (if (string? s) (count s) 0))))"))
(gate-check "string? guarded nilable string lowers count to jolt-str-count"
            (gate-sub? s-type-e "jolt-str-count") #t)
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
(define mixbox  (evals "(->MixBox 1.5)"))
(define mixbox0 (evals "(->MixBox \"x\")"))
(built n-some-e)
(define f-n-some (var-deref "user" "n-some"))
(gate-check "n-some non-nil -> 3.0" (jolt-invoke f-n-some nbox) 3.0)
(gate-check "n-some nil -> 0.0" (jolt-invoke f-n-some nbox0) 0.0)
(built n-nil-e)
(define f-n-nil (var-deref "user" "n-nil"))
(gate-check "n-nil non-nil -> 3.0" (jolt-invoke f-n-nil nbox) 3.0)
(gate-check "n-nil nil -> 0.0" (jolt-invoke f-n-nil nbox0) 0.0)
(built n-get-e)
(define f-n-get (var-deref "user" "n-get"))
(gate-check "n-get non-nil -> 3.0" (jolt-invoke f-n-get nbox) 3.0)
(gate-check "n-get nil -> 0.0" (jolt-invoke f-n-get nbox0) 0.0)
(built s-some-e)
(define f-s-some (var-deref "user" "s-some"))
(gate-check "s-some non-nil -> 3" (jolt-invoke f-s-some sbox) 3)
(gate-check "s-some nil -> 0" (jolt-invoke f-s-some sbox0) 0)
(built s-type-e)
(define f-s-type (var-deref "user" "s-type"))
(gate-check "s-type non-nil -> 3" (jolt-invoke f-s-type sbox) 3)
(gate-check "s-type nil -> 0" (jolt-invoke f-s-type sbox0) 0)
(built v-some-e)
(define f-v-some (var-deref "user" "v-some"))
(gate-check "v-some non-nil -> 3.0" (jolt-invoke f-v-some vbox) 3.0)
(gate-check "v-some nil -> 0.0" (jolt-invoke f-v-some vbox0) 0.0)
(built m-e)
(define f-m-use3 (var-deref "user" "m-use3"))
(gate-check "conflicting field numeric value -> 3.0" (jolt-invoke f-m-use3 mixbox) 3.0)
(gate-check "conflicting field string value still throws"
            (guard (e (#t #t)) (jolt-invoke f-m-use3 mixbox0) #f) #t)

;; --- capping a container must not erase a nested record's nil arm --------------
(evals "(defrecord CapRecord [x])")
(set-record-shapes! U (chez-record-shapes-map))
(define capdef (anode "(defrecord CapRecord [x])"))
(define cap-mk (anode "(def cap-mk (fn [b] [(if b (->CapRecord 1.5) nil)]))"))
(define cap-read (anode "(def cap-read (fn [b] (:x (first (cap-mk b)))))"))
(wp-infer! U (jolt-vector capdef cap-mk cap-read))
(define cap-e (emit (run-passes cap-read (make-analyze-ctx "user") U)))
(gate-check "nested nilable record keeps the nil-safe field read"
            (gate-sub? cap-e "jrec-field-at") #t)
(gate-check "capping does not narrow a nested nilable record to non-nil"
            (gate-sub? cap-e "jrec1-f0") #f)
(built cap-e)
(define cap-mk-e (emit (run-passes cap-mk (make-analyze-ctx "user") U)))
(built cap-mk-e)
(gate-check "nil inside a capped vector still produces a nil field lookup"
            (jolt-invoke (var-deref "user" "cap-read") #f)
            jolt-nil)

;; --- a narrowed read is boxed, a type test keeps what the base knows ----------
(wp-infer! U (apply jolt-vector all-nodes))
(define (passed src) (emit (run-passes (anode src) (make-analyze-ctx "user") U)))
;; divide(Object, Object) raises on a zero divisor, so the fl op is behind a test
(define n-div-e (compiled-eval "(def n-div (fn [^NBox b] (let [v (:v b)] (if v (/ v v) :none))))"))
(gate-check "a narrowed double divides as a boxed one"
            (guard (e (#t 'threw)) (jolt-invoke (var-deref "user" "n-div") (evals "(->NBox 0.0)"))) 'threw)
(gate-check "number? on a double-or-nil leaves a double"
            (gate-sub? (passed "(def n-num (fn [^NBox b] (let [v (:v b)] (if (number? v) (* v 2.0) 0.0))))") "fl*") #t)

;; --- a nilable field type is projected as its base would be -------------------
(define shallow (var-deref "jolt.passes.types.records" "shallow-field-type"))
(define rich (var-deref "jolt.passes.types.records" "shallow-field-type-rich"))
(define (nilable src) (evals (string-append "(jolt.passes.types.lattice/join-t " src " :nil)")))
(gate-check "a number-or-nil field stays generic, as a number field does"
            (jolt=2 (shallow (nilable ":num")) (evals ":any")) #t)
(gate-check "...and keeps its type for a contagion clone"
            (jolt=2 (rich (nilable ":num")) (nilable ":num")) #t)
(gate-check "a vector-or-nil field drops its element's own fields"
            (jolt=2 (shallow (nilable "{:vec {:type \"T\" :shape [:a] :struct {:a :double}}}"))
                    (nilable "{:vec {:type \"T\" :shape [:a] :struct {}}}")) #t)

(gate-summary "nilable-scalar")

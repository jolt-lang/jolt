;; run-numwp.ss — hintless whole-program :double inference gate (jolt-evr9 R3).
;;
;; run-wp.ss drives the structural (record) fixpoint; this drives its numeric
;; refinement: a hintless fn whose every call site passes a flonum has its param
;; typed :double, which the back end then unboxes to fl-ops — no ^double hint. The
;; bridge is a synthetic [param :double] nhint (jolt.passes/inject-wp-nhints) that
;; the existing hint-directed pass + entry coercion consume unchanged.
;;
;; Soundness pinned here: :double only (never :long — an untyped integer can be a
;; bignum), so a caller passing an integer leaves the param generic; an escaped fn
;; keeps :any.
;;
;;   chez --script host/chez/run-numwp.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze              (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes!   (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!            (var-deref "jolt.passes.types.whole" "wp-infer!"))
(define param-num-seeds-for  (var-deref "jolt.passes.types" "param-num-seeds-for"))
(define inject-wp-nhints     (var-deref "jolt.passes" "inject-wp-nhints"))
(define annotate             (var-deref "jolt.passes.numeric" "annotate"))
(define run-passes           (var-deref "jolt.passes" "run-passes"))
(define emit                 (var-deref "jolt.backend-scheme" "emit"))
(define pr-str               (var-deref "clojure.core" "pr-str"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") U)
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)

(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (built scm) (eval (read (open-input-string scm)) (interaction-environment)))

(set-record-shapes! U (jolt-hash-map))
(set-protocol-methods! U (jolt-hash-map))

;; sq is hintless; its only caller passes a flonum literal, so the fixpoint must
;; type x :double across the fn boundary.
(define sq   (anode "(def sq (fn [x] (* x x)))"))
(define usef (anode "(def usef (fn [] (sq 2.0)))"))
(wp-infer! U (jolt-vector sq usef))

(define nseed (param-num-seeds-for U "user/sq"))
(gate-check "sq has a numeric param seed" (jolt-truthy? nseed) #t)
(when (jolt-truthy? nseed)
  (gate-check "x seeded :double" (gate-sub? (pr-str nseed) ":double") #t))

;; the bridge: inject the derived nhint, run the numeric pass, emit -> fl*.
(define sq-opt (annotate (inject-wp-nhints U sq)))
(gate-check "sq body unboxes to fl*" (gate-sub? (emit sq-opt) "fl*") #t)
;; and the param is coerced at entry like a ^double param (no-op on a real flonum).
(gate-check "sq coerces param at entry" (gate-sub? (emit sq-opt) "jolt->fl") #t)

;; a caller passing an INTEGER must NOT make the param :double — an untyped integer
;; can be a bignum, so fl-ops would diverge. The param stays generic.
(define sqi  (anode "(def sqi (fn [x] (* x x)))"))
(define usei (anode "(def usei (fn [] (sqi 2)))"))
(wp-infer! U (jolt-vector sqi usei))
(gate-check "integer caller leaves param generic"
       (jolt-truthy? (param-num-seeds-for U "user/sqi")) #f)

;; a fn used in value position (escapes) has unknown callers -> no double seed.
(define esc  (anode "(def esc (fn [x] (* x x)))"))
(define hof  (anode "(def hof (fn [g] (g 2.0)))"))
(define ecl  (anode "(def ecaller (fn [] (hof esc)))"))   ; esc escapes
(wp-infer! U (jolt-vector esc hof ecl))
(gate-check "escaped fn keeps no double seed"
       (jolt-truthy? (param-num-seeds-for U "user/esc")) #f)

;; :double flows through a returning helper: mag returns a flonum, so a param fed
;; only (mag _) results types :double too (cross-fn return propagation).
(define mag  (anode "(def mag (fn [a] (* a 2.0)))"))
(define dist (anode "(def dist (fn [b] (+ b b)))"))
(define dcl  (anode "(def dcaller (fn [] (dist (mag 3.0))))"))
(wp-infer! U (jolt-vector mag dist dcl))
(gate-check "param fed a flonum-returning call types :double"
       (jolt-truthy? (param-num-seeds-for U "user/dist")) #t)

;; end to end through the real build pipeline: with optimize on, run-passes wires
;; the WP fixpoint's :double seeds into the numeric pass (inject-wp-nhints) so the
;; emitted def unboxes — proves the production path fires, not just the bridge in
;; isolation.
(set-optimize! #t)
(define sq2 (anode "(def sq2 (fn [x] (* x x)))"))
(define use2 (anode "(def use2 (fn [] (sq2 4.0)))"))
(wp-infer! U (jolt-vector sq2 use2))
(gate-check "run-passes unboxes a hintless double fn"
       (gate-sub? (emit (run-passes sq2 (make-analyze-ctx "user") U)) "fl*") #t)

;; constrained summaries feed the existing numeric annotation channel only when
;; their result is proven; unknown and generic-integer results stay generic.
(define mag-use (anode "(def mag-use (fn [] (+ (mag 3.0) 1.0)))"))
(wp-infer! U (jolt-vector mag mag-use))
(gate-check "proven summary double feeds fl arithmetic"
       (gate-sub? (emit (run-passes mag-use (make-analyze-ctx "user") U)) "fl+") #t)

(define unknown-local (anode "(def unknown-local (fn [x] (let [f (fn [y] (+ y 1.0))] (f x))))"))
(gate-check "unknown local summary argument stays generic"
       (gate-sub? (emit (run-passes unknown-local (make-analyze-ctx "user") U)) "fl+") #f)

(define id-int (anode "(def id-int (fn [x] x))"))
(define int-use (anode "(def int-use (fn [] (+ (id-int 2) 3)))"))
(wp-infer! U (jolt-vector id-int int-use))
(gate-check "generic integer summary does not become a long hint"
       (gate-sub? (emit (run-passes int-use (make-analyze-ctx "user") U)) "jolt-l+") #f)

(define dyn-mag (anode "(def ^:dynamic dyn-mag (fn [a] (* a 2.0)))"))
(define dyn-mag-use (anode "(def dyn-mag-use (fn [] (+ (dyn-mag 3.0) 1.0)))"))
(wp-infer! U (jolt-vector dyn-mag dyn-mag-use))
(gate-check "dynamic return cannot feed fl arithmetic"
       (gate-sub? (emit (run-passes dyn-mag-use (make-analyze-ctx "user") U)) "fl+") #f)

(define predicate-summary
  (anode "(def predicate-summary (fn [] (let [f (fn [x] (if (number? x) x :bad))] (let [y (f 1)] (keyword? y)))))"))
(define predicate-summary-em (emit (run-passes predicate-summary (make-analyze-ctx "user") U)))
(built predicate-summary-em)
(gate-check "unresolved predicate does not change optimized runtime"
       (jolt-truthy? (jolt-invoke0 (var-deref "user" "predicate-summary"))) #f)

(gate-summary "numwp")

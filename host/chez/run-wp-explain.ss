;; run-wp-explain.ss — wp-explain report of whole-program inference decisions.
;;
;; wp-infer! keeps the last round's call/ctor sites (with positions) and
;; wp-explain renders seeded params/fields and the reason an unseeded slot stayed
;; :any: escaping fn/constructor, conflicting sites, demotion, no call sites, or
;; a non-converged fixpoint.
;;
;;   chez --script host/chez/run-wp-explain.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze              (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes!   (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!            (var-deref "jolt.passes.types" "wp-infer!"))
(define wp-explain           (var-deref "jolt.passes.types" "wp-explain"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))

(set-record-shapes! U (jolt-hash-map))
(set-protocol-methods! U (jolt-hash-map))
(gate-check "no report before wp-infer!" (jolt-truthy? (wp-explain U)) #f)

;; --- seeded param and conflicting call sites --------------------------------
(define f (anode "(def f (fn [x] (* x x)))"))
(define call-double (anode "(def call-double (fn [] (f 1.5)))"))
(define call-map (anode "(def call-map (fn [] (f {:a 1})))"))
(define g (anode "(def g (fn [y] (* y 2.0)))"))
(define call-g (anode "(def call-g (fn [] (g 3.0)))"))
(wp-infer! U (jolt-vector f call-double call-map g call-g))
(define e1 (wp-explain U))
(gate-check "report has header" (gate-sub? e1 "whole-program inference explain:") #t)
(gate-check "report names conflicting param" (gate-sub? e1 "param x: :any (no seed)") #t)
(gate-check "conflict reason named" (gate-sub? e1 "conflicting call-site types") #t)
(gate-check "double call site named" (gate-sub? e1 "user/call-double") #t)
(gate-check "double call site type named" (gate-sub? e1 "passes :double") #t)
(gate-check "map call site named" (gate-sub? e1 "user/call-map") #t)
(gate-check "map call site type named" (gate-sub? e1 "passes {:struct") #t)
(gate-check "source position shown" (gate-sub? e1 ":1:") #t)
(gate-check "seeded numeric param shown" (gate-sub? e1 "param y: :double (seeded)") #t)

;; --- escaped fn, no call sites, untyped argument ----------------------------
(define esc (anode "(def esc (fn [x] x))"))
(define use-esc (anode "(def use-esc (fn [h] (h 1)))"))
(define call-esc (anode "(def call-esc (fn [] (use-esc esc)))"))
(define never (anode "(def never (fn [z] z))"))
(define idfn (anode "(def idfn (fn [a] a))"))
(define call-id (anode "(def call-id (fn [v] (idfn v)))"))
(wp-infer! U (jolt-vector esc use-esc call-esc never idfn call-id))
(define e2 (wp-explain U))
(gate-check "escaped fn reason named" (gate-sub? e2 "the fn escapes") #t)
(gate-check "no-call-site reason named" (gate-sub? e2 "no call site provides a type") #t)
(gate-check "untyped argument reason named" (gate-sub? e2 "an untyped value reaches the parameter") #t)

;; --- record fields: inferred, conflicting, demoted, escaped, no ctor --------
(evals "(defrecord Good [v])")
(evals "(defrecord Box [v])")
(evals "(defrecord Dem [v])")
(evals "(defrecord NC [v])")
(evals "(defrecord EscR [v])")
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (chez-protocol-methods-map))
(define gmk (anode "(def gmk (fn [] (->Good 1.5)))"))
(define bmk1 (anode "(def bmk1 (fn [] (->Box 1.5)))"))
(define bmk2 (anode "(def bmk2 (fn [] (->Box \"s\")))"))
(define dmk (anode "(def dmk (fn [] (map->Dem {:v 1.5})))"))
(define emk (anode "(def emk (fn [] (->EscR 1.5)))"))
(define euse (anode "(def euse (fn [] (let [ctor ->EscR] (ctor 1.5))))"))
(wp-infer! U (jolt-vector gmk bmk1 bmk2 dmk emk euse))
(define e3 (wp-explain U))
(gate-check "inferred record field shown" (gate-sub? e3 "field :v: :double (inferred)") #t)
(gate-check "conflicting record field named" (gate-sub? e3 "conflicting constructor-site arg types") #t)
(gate-check "conflicting ctor sites named" (and (gate-sub? e3 "user/bmk1") (gate-sub? e3 "user/bmk2")) #t)
(gate-check "map-> demotion named" (gate-sub? e3 "demoted by map-> constructor") #t)
(gate-check "escaped constructor named" (gate-sub? e3 "record constructor escapes") #t)
(gate-check "no-ctor field reason named" (gate-sub? e3 "no constructor sites in the program") #t)

(gate-summary "wp-explain")

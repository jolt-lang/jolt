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
(define (kw n) (keyword #f n))
(define (gate-sub-count s sub)
  (let ((n (string-length s)) (m (string-length sub)))
    (let loop ((i 0) (count 0))
      (cond ((> (+ i m) n) count)
            ((string=? (substring s i (+ i m)) sub) (loop (+ i m) (+ count 1)))
            (else (loop (+ i 1) count))))))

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

;; --- every analyzed fn and param appears exactly once ------------------------
(define CU ((var-deref "jolt.passes.types" "new-unit")))
(set-record-shapes! CU (jolt-hash-map))
(set-protocol-methods! CU (jolt-hash-map))
(define complete-fn (anode "(def complete-fn (fn [alpha beta] [alpha beta]))"))
(define complete-call (anode "(def complete-call (fn [] (complete-fn 1.5 \"s\")))"))
(define complete-never (anode "(def complete-never (fn [gamma delta] [gamma delta]))"))
(wp-infer! CU (jolt-vector complete-fn complete-call complete-never))
(define complete-report (wp-explain CU))
(gate-check "complete report has every def" (gate-sub-count complete-report "  def user/") 3)
(gate-check "complete report has analyzed fn once" (gate-sub-count complete-report "  def user/complete-fn\n") 1)
(gate-check "complete report has zero-param caller" (gate-sub-count complete-report "  def user/complete-call\n") 1)
(gate-check "complete report has uncalled fn once" (gate-sub-count complete-report "  def user/complete-never\n") 1)
(gate-check "complete report has every param" (gate-sub-count complete-report "    param ") 4)
(gate-check "complete report has first seeded param" (gate-sub? complete-report "param alpha: :double (seeded)") #t)
(gate-check "complete report has second seeded param" (gate-sub? complete-report "param beta: :str (seeded)") #t)
(gate-check "complete report has first uncalled param" (gate-sub? complete-report "param gamma: :any (no seed)") #t)
(gate-check "complete report has second uncalled param" (gate-sub? complete-report "param delta: :any (no seed)") #t)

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
(evals "(defrecord AssocDem [assoced])")
(evals "(defrecord Multi [left right])")
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (chez-protocol-methods-map))
(define gmk (anode "(def gmk (fn [] (->Good 1.5)))"))
(define bmk1 (anode "(def bmk1 (fn [] (->Box 1.5)))"))
(define bmk2 (anode "(def bmk2 (fn [] (->Box \"s\")))"))
(define dmk (anode "(def dmk (fn [] (map->Dem {:v 1.5})))"))
(define emk (anode "(def emk (fn [] (->EscR 1.5)))"))
(define euse (anode "(def euse (fn [] (let [ctor ->EscR] (ctor 1.5))))"))
(define amk (anode "(def amk (fn [m] (assoc m :assoced 1.5)))"))
(define mmk (anode "(def mmk (fn [] (->Multi 1.5 \"s\")))"))
(wp-infer! U (jolt-vector gmk bmk1 bmk2 dmk emk euse amk mmk))
(define e3 (wp-explain U))
(gate-check "inferred record field shown" (gate-sub? e3 "field :v: :double (inferred)") #t)
(gate-check "conflicting record field named" (gate-sub? e3 "conflicting constructor-site arg types") #t)
(gate-check "conflicting ctor sites named" (and (gate-sub? e3 "user/bmk1") (gate-sub? e3 "user/bmk2")) #t)
(gate-check "map-> demotion named" (gate-sub? e3 "demoted by map-> constructor") #t)
(gate-check "escaped constructor named" (gate-sub? e3 "record constructor escapes") #t)
(gate-check "no-ctor field reason named" (gate-sub? e3 "no constructor sites in the program") #t)
(gate-check "assoc demotion named" (gate-sub? e3 "demoted by assoc on an untyped map") #t)
(gate-check "all fields of a multi-field record shown"
            (and (gate-sub? e3 "record user/->Multi\n    field :left: :double (inferred)")
                 (gate-sub? e3 "record user/->Multi\n    field :right: :any / no field type")) #t)

;; The report belongs to the completed round, not to mutable unit configuration.
(set-record-shapes! U (jolt-hash-map))
(gate-check "record-shape cleanup leaves the report unchanged" (string=? e3 (wp-explain U)) #t)

;; Deterministically exercise the non-convergence rendering on the real last round.
(define wp-last-box (jolt-get U (kw "wp-last")))
(define last-good (jolt-deref wp-last-box))
(jolt-reset! wp-last-box
             (jolt-assoc (jolt-assoc last-good (kw "sound?") #f)
                         (kw "param-converged?") #f))
(define nonconverged-report (wp-explain U))
(gate-check "non-convergence header shown" (gate-sub? nonconverged-report "converged: false (params=false") #t)
(gate-check "non-convergence reason shown" (gate-sub? nonconverged-report "whole-program fixpoint did not converge") #t)

;; An untyped constructor argument must not make concrete sites look untyped too.
(evals "(defrecord FieldSites [v])")
(define FSU ((var-deref "jolt.passes.types" "new-unit")))
(set-record-shapes! FSU (chez-record-shapes-map))
(set-protocol-methods! FSU (chez-protocol-methods-map))
(define fsdef (anode "(defrecord FieldSites [v])"))
(define fsmk-concrete (anode "(def fsmk-concrete (fn [] (->FieldSites 1.5)))"))
(define fsmk-untyped (anode "(def fsmk-untyped (fn [x] (->FieldSites x)))"))
(wp-infer! FSU (jolt-vector fsdef fsmk-concrete fsmk-untyped))
(define field-sites-report (wp-explain FSU))
(gate-check "untyped field site reason is present"
            (gate-sub? field-sites-report "an untyped value reaches the field") #t)
(gate-check "untyped field site names the untyped owner"
            (gate-sub? field-sites-report "user/fsmk-untyped at") #t)
(gate-check "untyped field site omits the concrete owner"
            (gate-sub? field-sites-report "user/fsmk-concrete at") #f)

(gate-summary "wp-explain")

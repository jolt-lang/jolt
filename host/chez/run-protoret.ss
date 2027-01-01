;; run-protoret.ss — protocol-method return-type inference gate.
;;
;; A protocol method whose impls all return the same record type has a monomorphic
;; return: collect-pm-rets! joins the impl return types, and call-ret-type then types
;; a (method recv ..) call as that record — so a field read off the result bare-
;; indexes. This is the ray tracer's (:ray (scatter material ..)): scatter's impls
;; all return a ScatterResult, so the bounced ray types without a hint.
;;
;;   chez --script host/chez/run-protoret.ss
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
(define (gate-sub? s t)(let((n(string-length s))(m(string-length t)))(let loop((i 0))(cond((>(+ i m)n)#f)((string=?(substring s i(+ i m))t)#t)(else(loop(+ i 1)))))))
(evals "(defrecord R [^double k])")
(evals "(defprotocol P (m [x]))")
(evals "(defrecord A [v] P (m [x] (->R 1.0)))")
(evals "(defrecord B [v] P (m [x] (->R 2.0)))")
(evals "(defprotocol Q (q [x]))")
(evals "(defrecord C [v] Q (q [x] (->R 3.0)))")
(evals "(defrecord D [v] Q (q [x] 7)))")     ; one impl returns a number, not R
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (chez-protocol-methods-map))
(set-optimize! #t)

;; analyze the impl-registering forms + a consumer; the fixpoint collects the
;; impl return types. (the analyzed defrecord nodes carry register-inline-method.)
(define na (anode "(defrecord A [v] P (m [x] (->R 1.0)))"))
(define nb (anode "(defrecord B [v] P (m [x] (->R 2.0)))"))
(define nc (anode "(defrecord C [v] Q (q [x] (->R 3.0)))"))
(define nd (anode "(defrecord D [v] Q (q [x] 7))"))
(define f  (anode "(def f (fn [a] (* (:k (m a)) 2.0)))"))
(define g  (anode "(def g (fn [a] (:k (q a))))"))
(define np (anode "(defprotocol P (m [x]))"))
(define nq (anode "(defprotocol Q (q [x]))"))
(wp-infer! U (jolt-vector np nq na nb nc nd f g))

;; m's impls all return R -> (:k (m a)) reads off an R -> bare-index + unbox.
(define fe (emit (run-passes f (make-analyze-ctx "user") U)))
(gate-check "monomorphic protocol return direct-accesses the field read" (gate-sub? fe "jrec1-f0") #t)
(gate-check "monomorphic protocol return unboxes the ^double field" (gate-sub? fe "fl") #t)

;; q's impls return R and a number -> joined to non-record -> stays generic (sound).
(define ge (emit (run-passes g (make-analyze-ctx "user") U)))
;; generic = the keyword-invoke site lookup (jolt-kw-get-site, which answers a
;; record through jolt-get-dispatch), never a static field accessor
(gate-check "mixed-return protocol keeps the generic keyword lookup"
            (and (gate-sub? ge "jolt-kw-get-site") (not (gate-sub? ge "jrec1-f0")) (not (gate-sub? ge "jrec-field-at"))) #t)
(gate-check "mixed-return protocol does not bare-index" (gate-sub? ge "jrec-field-at") #f)

;; The return is the join over EVERY impl, however the program gives it, and
;; unknown where one of them cannot be read. (typed? EXTRA ...): is (:k (m a)) read
;; off an R with these forms beside A's and B's impls?
(define (typed? . extra)
  (wp-infer! U (apply jolt-vector np nq na nb f (map anode extra)))
  (gate-sub? (emit (run-passes f (make-analyze-ctx "user") U)) "jrec1-f0"))
(gate-check "the impls alone type the call" (typed?) #t)
(gate-check "a reify that answers an R too keeps the type"
            (typed? "(def r (fn [] (reify P (m [_] (->R 3.0)))))") #t)
(gate-check "a reify that answers something else does not"
            (typed? "(def r (fn [] (reify P (m [_] 3))))") #f)
(gate-check "nor does an extend, whose map is not read"
            (typed? "(extend String P {:m (fn [_] (->R 3.0))})") #f)
(gate-check "an extend of another protocol says nothing of this one"
            (typed? "(extend String Q {:q (fn [_] 3)})") #t)
(gate-check "an extend of a computed protocol could be this one"
            (typed? "(def ex (fn [p] (extend String p {:m (fn [_] 3)})))") #f)
(gate-check "so could extend as a value"
            (typed? "(def ex (fn [args] (apply extend args)))") #f)
(gate-check "an impl of a computed type counts"
            (typed? "(extend-type (Class/forName \"[B\") P (m [_] 3))") #f)
(gate-check "a proxy of the protocol's interface has an impl too"
            (typed? "(def px (fn [] (proxy [user.P] [] (m [] 3))))") #f)
(gate-check "an impl of another arity does not count"
            (typed? "(extend-type String P (m ([_] (->R 3.0)) ([_ y] 3)))") #t)
(gate-check "a protocol none of the forms declares has impls outside them"
            (begin (wp-infer! U (jolt-vector na nb f))
                   (gate-sub? (emit (run-passes f (make-analyze-ctx "user") U)) "jrec1-f0"))
            #f)

(gate-summary "protoret")

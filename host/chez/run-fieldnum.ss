;; run-fieldnum.ss — ^double record field reads unbox to fl-ops (jolt-evr9 R2).
;;
;; A record field tagged ^double reads back as a flonum (:double in the lattice),
;; so hintless arithmetic over those fields — (* (:x a) (:x b)) — lowers to fl-ops,
;; the same machinery as a ^double param. Two halves pinned here: (1) the ctor
;; coerces a ^double field to a flonum at construction (JVM parity, and what makes
;; the fl-op sound), and (2) field-field arithmetic over a record param (typed by
;; the whole-program fixpoint) emits fl*.
;;
;;   chez --script host/chez/run-fieldnum.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze              (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes!   (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!            (var-deref "jolt.passes.types.whole" "wp-infer!"))
(define run-passes           (var-deref "jolt.passes" "run-passes"))
(define emit                 (var-deref "jolt.backend-scheme" "emit"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") U)
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)

(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))

;; a record with ^double fields; the ctor must coerce an integer arg to a flonum.
(evals "(defrecord V [^double x ^double y])")
(gate-check "ctor coerces ^double field to flonum" (flonum? (evals "(:x (->V 1 2))")) #t)
(gate-check "coerced field value matches" (evals "(:x (->V 1 2))") 1.0)
(gate-check "a flonum arg passes through" (evals "(:y (->V 1.5 2.5))") 2.5)

;; dot is hintless; its caller passes V instances, so the fixpoint types a/b as V
;; records, the ^double fields read :double, and the field-field arithmetic unboxes.
(define dot  (anode "(def dot (fn [a b] (+ (* (:x a) (:x b)) (* (:y a) (:y b)))))"))
(define used (anode "(def used (fn [] (dot (->V 1.0 2.0) (->V 3.0 4.0))))"))
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (jolt-hash-map))
(wp-infer! U (jolt-vector dot used))
(set-optimize! #t)
(define dot-emit (emit (run-passes dot (make-analyze-ctx "user") U)))
(gate-check "field-field arithmetic unboxes to fl*" (gate-sub? dot-emit "fl*") #t)
(gate-check "field-field arithmetic unboxes to fl+" (gate-sub? dot-emit "fl+") #t)

;; a ^V param hint types the param with no inferable caller (open-world / cross-fn:
;; the receiver isn't a ctor return). This is the record-ctor-key path — without it
;; the hint is dead and the reads fall back to generic jolt-get + boxed arithmetic.
;; The hint is a declaration, though: (hyp {:x 3 :y 4}) is 25 on the JVM. So the
;; body runs under a test of v's record type (guard-declared-records); the proven
;; branch keeps the direct reads and the unboxed arithmetic, and any other value
;; takes the generic lookup.
(define hinted (anode "(def hyp (fn [^V v] (+ (* (:x v) (:x v)) (* (:y v) (:y v)))))"))
(define hint-emit (emit (run-passes hinted (make-analyze-ctx "user") U)))
;; a record carried through a loop: every recur passes a fresh V, so the loop
;; var is a V and its ^double fields read bare and unbox, with no hint
(define looped (anode "(def lv (fn [n] (loop [i 0 b (->V 1.0 2.0)] (if (< i n) (recur (inc i) (->V (+ (:x b) 0.5) (* (:y b) 0.9))) (+ (:x b) (:y b))))))"))
(define looped-emit (emit (run-passes looped (make-analyze-ctx "user") U)))
(gate-check "loop-carried record: direct field reads" (gate-sub? looped-emit "jrec2-f0") #t)
(gate-check "loop-carried record: unboxed arithmetic" (gate-sub? looped-emit "fl+") #t)
(gate-check "loop-carried record: no generic lookup"
            (or (gate-sub? looped-emit "jolt-get") (gate-sub? looped-emit "jolt-kw-get-site")) #f)
(gate-check "^V param hint direct-accesses field reads" (gate-sub? hint-emit "jrec2-f0") #t)
(gate-check "^V param hint unboxes arithmetic" (gate-sub? hint-emit "fl*") #t)
(gate-check "...under a test of the param's record type" (gate-sub? hint-emit "(eq? (jrec-desc") #t)
(gate-check "...with the generic lookup for any other value"
            (or (gate-sub? hint-emit "jolt-get") (gate-sub? hint-emit "jolt-kw-get-site")) #t)

;; (:x v) answers an Object on the JVM, so a long over it is divide(long, Object),
;; which raises on a zero divisor. Widening the long to unbox the division used to
;; make it look like a primitive double, and the built program answered ##Inf.
(define (fieldnum-emit src) (emit (run-passes (anode src) (make-analyze-ctx "user") U)))
(for-each
  (lambda (c)
    (gate-check (string-append (car c) " over a ^double field read keeps the zero test")
                (gate-sub? (fieldnum-emit (cadr c)) "jolt-div2") #t))
  '(("a long literal" "(def dq1 (fn [^V v] (/ 3 (:x v))))")
    ("a ^long" "(def dq2 (fn [^V v ^long n] (/ n (:x v))))")
    ("a widened quotient" "(def dq3 (fn [^V v] (/ 3 (* 2 (:x v)))))")))
(gate-check "a double literal over a ^double field read is the fl op"
            (let ((e (fieldnum-emit "(def dq4 (fn [^V v] (/ 3.0 (:x v))))")))
              (and (gate-sub? e "fl/") (not (gate-sub? e "(jolt-div2 _")))) #t)

;; an UNTAGGED field whose every ctor site passes a flonum now unboxes too —
;; whole-program field-type inference (run-fieldjoin) derives :double from the ctor
;; joins, so portable hint-free code reaches the same fl* as the ^double case above.
(evals "(defrecord W [p q])")
(define dotw (anode "(def dotw (fn [a b] (* (:p a) (:p b))))"))
(define usew (anode "(def usew (fn [] (dotw (->W 1.0 2.0) (->W 3.0 4.0))))"))
(set-record-shapes! U (chez-record-shapes-map))
(wp-infer! U (jolt-vector dotw usew))
(gate-check "untagged all-flonum field unboxes to fl* (field-typed)"
       (gate-sub? (emit (run-passes dotw (make-analyze-ctx "user") U)) "fl*") #t)

(gate-summary "fieldnum")

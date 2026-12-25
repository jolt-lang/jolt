; jolt.gpu.lower check-product!: a * b leaves the long range exactly when the
; 32-bit-halves test says so. r is the wrapped product. Proved for 16-bit longs
; and 8-bit halves, which z3 does in seconds where 64 bits takes hours: the
; argument uses only that a half is half the width. The gate checks the 64-bit
; code on the edge values. Expect: unsat.
(set-logic QF_BV)
(declare-const a (_ BitVec 16))
(declare-const b (_ BitVec 16))
(define-fun mn () (_ BitVec 16) #x8000)
(define-fun z () (_ BitVec 16) #x0000)
(define-fun mag ((x (_ BitVec 16))) (_ BitVec 16) (ite (bvslt x z) (bvneg x) x))
(define-fun hi ((x (_ BitVec 16))) (_ BitVec 16) (bvlshr x #x0008))
(define-fun lo ((x (_ BitVec 16))) (_ BitVec 16) (bvand x #x00ff))
(define-fun r () (_ BitVec 16) (bvmul a b))
(define-fun cross () (_ BitVec 16) (bvadd (bvmul (hi (mag a)) (lo (mag b))) (bvmul (lo (mag a)) (hi (mag b)))))
(define-fun high () (_ BitVec 16) (bvadd cross (hi (bvmul (lo (mag a)) (lo (mag b))))))
(define-fun flagged () Bool
  (or (and (distinct (hi (mag a)) z) (distinct (hi (mag b)) z))
      (distinct (hi cross) z)
      (distinct (hi high) z)
      (and (distinct (bvlshr high #x0007) z) (distinct r mn))
      (and (= r mn) (bvsge (bvxor a b) z))))
(define-fun wide () (_ BitVec 32) (bvmul ((_ sign_extend 16) a) ((_ sign_extend 16) b)))
(define-fun overflows () Bool (distinct wide ((_ sign_extend 16) r)))
(assert (distinct flagged overflows))
(check-sat)

; jolt.gpu.lower within?: one unsigned comparison of a - lo, which may wrap, with
; hi - lo + 1 says whether lo <= a <= hi, for the two ranges it is asked about: an
; int's and a byte's. Expect: unsat.
(set-logic QF_BV)
(declare-const a (_ BitVec 64)) (declare-const lo (_ BitVec 64)) (declare-const hi (_ BitVec 64))
(assert (or (and (= lo #xffffffff80000000) (= hi #x000000007fffffff))
            (and (= lo #xffffffffffffff80) (= hi #x000000000000007f))))
(assert (distinct (not (bvuge (bvsub a lo) (bvadd (bvsub hi lo) #x0000000000000001)))
                  (and (bvsge a lo) (bvsle a hi))))
(check-sat)

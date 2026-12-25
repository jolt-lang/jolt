; jolt.gpu.check own-cell: s * L + c with 0 <= c < s names one (L, c), so two
; iterations with different L never meet. Used once with s the stride and L the
; row-major form, then once per dimension with s the product of the faster
; extents, L the next index and c the faster ones' form. Expect: unsat.
(declare-const s Int) (declare-const l1 Int) (declare-const l2 Int)
(declare-const c1 Int) (declare-const c2 Int)
(assert (and (<= 0 c1) (< c1 s) (<= 0 c2) (< c2 s)))
(assert (= (+ (* s l1) c1) (+ (* s l2) c2)))
(assert (not (and (= l1 l2) (= c1 c2))))
(check-sat)

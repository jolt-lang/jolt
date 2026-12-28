; jolt.gpu's scan! writes out as m rows of w, a chunk to a row, and then, when n
; is not m * w, one more row of what is left, r elements from element m * w. A cell
; is found as in gpu-axes.smt2, and no two iterations share one by gpu-cells.smt2:
; what is left to show is that the two matrices are out's first n elements, each
; one once, so that every view is within out (which holds n) and element e is
; written with the value for index e. An iteration writes the value for index
; start + c * w + j to element start + (c * w + j), start being 0 in the first
; matrix and m * w in the second, so it is enough that element e is some row's:
; row c = e div w, j = e mod w when that row is whole, else the last one, whose
; j = e - m * w is below r; that nothing written is outside 0..n-1; and that the
; two do not meet. A failure is any e, c, j that breaks one. Expect: unsat.
(declare-const n Int) (declare-const w Int) (declare-const m Int) (declare-const r Int)
(declare-const e Int) (declare-const q Int) (declare-const k Int)
(declare-const c Int) (declare-const j Int) (declare-const j2 Int)
; m = n div w and r = n mod w; q and k are e's
(assert (and (< 0 w) (<= 0 m) (= n (+ (* m w) r)) (<= 0 r) (< r w)))
(assert (and (<= 0 e) (< e n) (= e (+ (* q w) k)) (<= 0 k) (< k w) (<= 0 q)))
; any iteration of the first matrix, and any of the second
(assert (and (<= 0 c) (<= 0 j) (< j w) (<= 0 j2)))
(assert (or
  ; e is in neither matrix
  (not (or (< q m) (and (<= 0 (- e (* m w))) (< (- e (* m w)) r))))
  ; a write outside out's first n
  (and (< c m) (or (< (+ (* c w) j) 0) (>= (+ (* c w) j) n)))
  (and (< j2 r) (or (< (+ (* m w) j2) 0) (>= (+ (* m w) j2) n)))
  ; an element of both
  (and (< c m) (< j2 r) (= (+ (* c w) j) (+ (* m w) j2)))))
(check-sat)

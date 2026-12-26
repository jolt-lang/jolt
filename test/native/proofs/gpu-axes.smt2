; jolt.gpu's arrays with a shape. An access checks each index against its own
; extent and nothing else, so: with 0 <= i < n, 0 <= j < m and n * m the length,
; at most 2^31 - 1, the cell i * m + j is below the length (so finding it cannot
; overflow; with more dimensions, i is the cell of the ones before). And the
; guard s * e <= n puts every index s * k + c, 0 <= c < s and 0 <= k < e, below
; the extent n. (That two iterations never share a cell is gpu-cells.smt2.)
; Expect: unsat.
(declare-const i Int) (declare-const j Int) (declare-const n Int) (declare-const m Int)
(declare-const s Int) (declare-const e Int) (declare-const k Int) (declare-const c Int)
(assert (and (<= 0 i) (< i n) (<= 0 j) (< j m) (<= (* n m) 2147483647)))
(assert (and (<= 0 c) (< c s) (<= 0 k) (< k e) (<= (* s e) n)))
(assert (or (< (+ (* i m) j) 0) (>= (+ (* i m) j) (* n m))
            (< (+ (* s k) c) 0) (>= (+ (* s k) c) n)))
(check-sat)

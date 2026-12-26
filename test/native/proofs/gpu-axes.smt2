; jolt.gpu's arrays with a shape. An access checks each index against its own
; extent and nothing else, and its cell is the sum of each index times that
; dimension's stride. Views are cut from a buffer of n rows of m, row after row
; and n * m at most 2^31 - 1, so: for the h x w submatrix at row a, column b, and
; 0 <= i < h and 0 <= j < w, the cell (a + i) * m + (b + j) is one of the buffer's
; and no other i, j gives it. (A column, a row and a transpose are the same cells
; under fewer or exchanged names, and a diagonal is those with i = j; with more
; dimensions, a row is itself a buffer.) And the guard s * e <= n puts every index
; s * k + c, 0 <= c < s and 0 <= k < e, below the extent n. (That two iterations
; then never share a cell of a written array is gpu-cells.smt2.) Expect: unsat.
(declare-const a Int) (declare-const b Int) (declare-const h Int) (declare-const w Int)
(declare-const i Int) (declare-const j Int) (declare-const i2 Int) (declare-const j2 Int)
(declare-const n Int) (declare-const m Int)
(declare-const s Int) (declare-const e Int) (declare-const k Int) (declare-const c Int)
(define-fun cell ((x Int) (y Int)) Int (+ (* (+ a x) m) (+ b y)))
(assert (and (<= 0 a) (<= 0 b) (<= (+ a h) n) (<= (+ b w) m) (<= (* n m) 2147483647)))
(assert (and (<= 0 i) (< i h) (<= 0 j) (< j w) (<= 0 i2) (< i2 h) (<= 0 j2) (< j2 w)))
(assert (and (<= 0 c) (< c s) (<= 0 k) (< k e) (<= (* s e) n)))
(assert (or (< (cell i j) 0) (>= (cell i j) (* n m))
            (and (= (cell i j) (cell i2 j2)) (not (and (= i i2) (= j j2))))
            (< (+ (* s k) c) 0) (>= (+ (* s k) c) n)))
(check-sat)

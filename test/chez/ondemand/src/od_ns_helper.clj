(ns od-ns-helper)

;; Defined while *unchecked-math* is false (caller setting *unchecked-math* true
;; must not leak into this fn's lazy compilation).
(defn checked-inc [x]
  (+ x 1))

;; Defined while *unchecked-math* is true so each lazy site punts to the
;; fallback compiler in od-ns-helper at runtime when invoked from another ns.
(set! *unchecked-math* true)

(defn unchecked-add1 [x]
  (+ x 1))

(defn unchecked-branch [flag x]
  (if flag
    (+ x 1)
    0))

(defn unchecked-branch-nolocals []
  (if (pos? 1)
    (+ 1 2)
    0))

(defn unchecked-catch [x]
  (try
    (/ 1 x)
    (catch ArithmeticException _
      (+ x 1))))

(set! *unchecked-math* false)

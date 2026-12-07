;; Regression test for finding 8: a punted branch with no locals must be
;; compiled once and cached, not recompiled on every execution.

(def branch-compiles (atom 0))

(defmacro count-compile [expr]
  (swap! branch-compiles inc)
  expr)

(set! *unchecked-math* true)

(def tick
  (fn []
    (if (pos? 1)
      (count-compile (+ 1 2))
      0)))

(println (reduce + (repeatedly 200 tick)) @branch-compiles)

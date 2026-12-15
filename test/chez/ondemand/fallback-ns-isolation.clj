;; Regression test for finding 3: run-time fallback compiles from lazy
;; fn/branch/catch sites must not permanently switch *ns*.
;; NOTE: The test runner must add test/chez/ondemand/src to the classpath
;; (e.g. `jolt -Scp test/chez/ondemand/src run test/chez/ondemand/fallback-ns-isolation.clj`).

(ns od-ns-caller
  (:require [od-ns-helper]))

(set! *unchecked-math* true)
(def r-checked
  (try
    (od-ns-helper/checked-inc Long/MAX_VALUE)
    (catch ArithmeticException _ :overflow)))
(def r-fn (od-ns-helper/unchecked-add1 Long/MAX_VALUE))
(def r-br (od-ns-helper/unchecked-branch true Long/MAX_VALUE))
(def r-br0 (od-ns-helper/unchecked-branch-nolocals))
(def r-catch (od-ns-helper/unchecked-catch 0))
(set! *unchecked-math* false)

(def y 2)
(println (ns-name *ns*) #'y r-checked r-fn r-br r-br0 r-catch)

(ns libnat.regions
  "A native region the build compiled, and one the library makes as it runs."
  (:require [jolt.ffi :as ffi]
            [jolt.native :refer [native defnative native-fn]]))

;; a helper with a loop: a C function of the region's that is not one to look up
(defnative times [n x] (loop [i 0 s 0] (if (< i n) (recur (inc i) (+ s x)) s)))

(defn square [x] (native [^long x] (times x x)))
(defn cube [x] ((native-fn '[^long a] '((* a (* a a)))) x))

(ffi/export! "nat_region" square [:int64] :int64)
(ffi/export! "nat_made" cube [:int64] :int64)

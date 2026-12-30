(ns libnat.core
  "A library whose C comes along in it: a :static archive's function, a native
  region the build compiled, and one the library makes as it runs."
  (:require [jolt.ffi :as ffi]
            [jolt.native :refer [native native-fn]]))

(ffi/defcfn answer "libnat_answer" [] :int64)

(defn square [x] (native [^long x] (* x x)))
(defn cube [x] ((native-fn '[^long a] '((* a (* a a)))) x))

(ffi/export! "nat_archive" (fn [x] (+ x (answer))) [:int64] :int64)
(ffi/export! "nat_region" square [:int64] :int64)
(ffi/export! "nat_made" cube [:int64] :int64)

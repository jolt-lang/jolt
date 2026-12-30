(ns libnat.core
  "A library whose C comes along in it: a :static archive's function, and the
  native regions of libnat.regions."
  (:require [jolt.ffi :as ffi]
            [libnat.regions]))

(ffi/defcfn answer "libnat_answer" [] :int64)

(ffi/export! "nat_archive" (fn [x] (+ x (answer))) [:int64] :int64)

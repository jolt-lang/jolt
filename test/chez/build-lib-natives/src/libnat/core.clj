(ns libnat.core
  "A library whose C comes along in it: a :static archive's functions, and the
  native regions of libnat.regions."
  (:require [jolt.ffi :as ffi]
            [libnat.regions]))

(ffi/defcfn answer "libnat_answer" [] :int64)
(ffi/defcfn weak "libnat_weak" [] :int64)

(ffi/export! "nat_archive" (fn [x] (+ x (answer) (weak))) [:int64] :int64)

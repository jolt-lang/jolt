;; run-op-facts.ss — derived builtin facts and decision-vs-emission check.
;;
;; op-registry is the single source for result/element/HOF/error-domain/nil/
;; str-prim facts; the lattice, types and check tables alias its derived sets.
;; This gate checks the derived tables, the registry's internal consistency
;; (verify-op-facts), and that a proven-string lowering emits the proc named by
;; the registry row (:str-prim).
;;
;;   chez --script host/chez/run-op-facts.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(set-optimize! #t)
(define (evals src) (jolt-compile-eval src "u"))
(define (truth? src) (jolt-truthy? (evals src)))
(define (emitf str)
  (let-values (((f j) (rdr-read-form str 0 (string-length str))))
    (let ((ctx (make-analyze-ctx "u")))
      (jolt-ce-emit (jolt-ce-run-passes (jolt-ce-analyze ctx f) ctx)))))

;; --- one source: derived tables match the old hand lists ---------------------
(gate-check "verify-op-facts is clean"
            (truth? "(empty? (jolt.op-registry/verify-op-facts))") #t)
(gate-check "lattice vector-ret-fns comes from op-registry"
            (truth? "(= jolt.passes.types.lattice/vector-ret-fns
                         #{\"vec\" \"vector\" \"mapv\" \"filterv\" \"subvec\"})") #t)
(gate-check "lattice str-ret-fns comes from op-registry"
            (truth? "(= jolt.passes.types.lattice/str-ret-fns
                         #{\"str\" \"name\" \"pr-str\" \"format\"})") #t)
(gate-check "lattice string-ns-ret-fns comes from op-registry"
            (truth? "(= jolt.passes.types.lattice/string-ns-ret-fns #{\"join\"})") #t)
(gate-check "op elem-fns derived"
            (truth? "(= jolt.op-registry/elem-fns
                         #{\"rand-nth\" \"first\" \"peek\" \"last\" \"nth\" \"fnext\" \"second\"})") #t)
(gate-check "op hof-table derived"
            (truth? "(= (set (keys jolt.op-registry/hof-table))
                         #{\"map\" \"mapv\" \"filter\" \"filterv\" \"keep\" \"remove\" \"run!\" \"mapcat\"})") #t)
(gate-check "op seq-ops derived"
            (truth? "(= jolt.op-registry/seq-ops
                         #{\"count\" \"first\" \"rest\" \"next\" \"seq\" \"nth\"})") #t)
(gate-check "nil contracts derived"
            (truth? "(and (contains? jolt.op-registry/may-nil-ops \"get\")
                           (contains? jolt.op-registry/may-nil-ops \"first\")
                           (contains? jolt.op-registry/may-nil-ops \"seq\")
                           (not (contains? jolt.op-registry/may-nil-ops \"count\")))") #t)
(gate-check "interop return facts come from op-registry"
            (truth? "(and (= jolt.passes.types.lattice/str-method-ret
                            jolt.op-registry/str-method-ret)
                           (= (jolt.passes.types.lattice/interop-ret-type :str \"substring\") :str)
                           (= (jolt.passes.types.lattice/interop-ret-type :kw \"hashCode\") :num))") #t)
(gate-check "registry-emitted-names covers str-prim procs"
            (truth? "(and (contains? jolt.op-registry/registry-emitted-names \"jolt-str-count\")
                           (contains? jolt.op-registry/registry-emitted-names \"jolt-str-cat2\")
                           (contains? jolt.op-registry/registry-emitted-names \"jolt-str-cat3\"))") #t)

;; --- decision-vs-emission: registry :str-prim procs are what gets emitted ----
(gate-check "str-prim count row names jolt-str-count"
            (truth? "(= (get-in jolt.op-registry/op-registry [\"count\" :str-prim 1])
                         \"jolt-str-count\")") #t)
(gate-check "str-prim str rows name jolt-str-cat2/3"
            (truth? "(and (= (get-in jolt.op-registry/op-registry [\"str\" :str-prim 2]) \"jolt-str-cat2\")
                           (= (get-in jolt.op-registry/op-registry [\"str\" :str-prim 3]) \"jolt-str-cat3\"))") #t)
(define fp1 (emitf "(defn fp1 [x] (count (str x)))"))
(gate-check "proven-string count emits jolt-str-count" (gate-sub? fp1 "jolt-str-count") #t)
(define fp2 (emitf "(defn fp2 [x y] (str (str x) (str y)))"))
(gate-check "proven-string 2-arg str emits jolt-str-cat2" (gate-sub? fp2 "jolt-str-cat2") #t)
(define fp3 (emitf "(defn fp3 [x y z] (str (str x) (str y) (str z)))"))
(gate-check "proven-string 3-arg str emits jolt-str-cat3" (gate-sub? fp3 "jolt-str-cat3") #t)

(gate-summary "op-facts")

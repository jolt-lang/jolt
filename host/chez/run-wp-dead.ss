;; run-wp-dead.ss — whole-program inference ignores closed-world-dead defs.
;;
;; In a --tree-shake build a def unreachable from -main (and from the top-level
;; side-effecting forms) is dropped from the binary. It must not feed the
;; whole-program param/field fixpoint either: its call-site arg types would
;; otherwise widen a live param or field to :any. dce-wp-reachable-nodes filters
;; the analyzed top-level nodes through the same ref graph dce-shake walks, and
;; bails back to every node when code resolves vars dynamically.
;;
;;   chez --script host/chez/run-wp-dead.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")
(load "host/chez/dce.ss")
(load "host/chez/loader.ss")

(define analyze              (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes!   (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!            (var-deref "jolt.passes.types" "wp-infer!"))
(define param-num-seeds-for  (var-deref "jolt.passes.types" "param-num-seeds-for"))
(define inject-wp-nhints     (var-deref "jolt.passes" "inject-wp-nhints"))
(define annotate             (var-deref "jolt.passes.numeric" "annotate"))
(define emit                 (var-deref "jolt.backend-scheme" "emit"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") U)

(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))

(set-record-shapes! U (jolt-hash-map))
(set-protocol-methods! U (jolt-hash-map))

;; --- a dead caller must not widen the live param ------------------------------
;; hot is called with a flonum from -main and with a string from dead. The full
;; node set joins :double with a string to :any (no numeric seed); the filtered
;; set drops dead so hot's param is :double and its body unboxes to fl*.
(define hot   (anode "(def hot (fn [x] (* x x)))"))
(define dead  (anode "(def dead (fn [] (hot \"not-a-number\")))"))
(define main1 (anode "(def -main (fn [] (hot 3.0)))"))
(define all-nodes (list hot dead main1))

(wp-infer! U (apply jolt-vector all-nodes))
(gate-check "unfiltered dead caller suppresses hot's numeric seed"
            (jolt-truthy? (param-num-seeds-for U "user/hot")) #f)

(define kept (dce-wp-reachable-nodes all-nodes "user"))
(gate-check "filter drops the dead def" (length kept) 2)
(gate-check "filter keeps the live def and -main"
            (jolt-truthy? (and (member hot kept) (member main1 kept) (not (member dead kept)))) #t)

(wp-infer! U (apply jolt-vector kept))
(gate-check "filtered wp seeds hot's param :double"
            (gate-sub? ((var-deref "clojure.core" "pr-str") (param-num-seeds-for U "user/hot")) ":double") #t)
(define hot-opt (annotate (inject-wp-nhints U hot)))
(gate-check "filtered hot body unboxes to fl*" (gate-sub? (emit hot-opt) "fl*") #t)

;; --- top-level side-effecting forms are roots ---------------------------------
(define side  (anode "(hot 4.0)"))
(define kept2 (dce-wp-reachable-nodes (list hot dead main1 side) "user"))
(gate-check "a top-level non-def form is a root"
            (jolt-truthy? (and (member hot kept2) (member side kept2) (not (member dead kept2)))) #t)

;; --- reachable dynamic resolution falls back to all nodes ---------------------
;; A reachable def using resolve can name any var at run time, so the static
;; graph cannot prune dead defs from inference.
(define lookup (anode "(def lookup (fn [] (resolve (quote user/dead))))"))
(define main2  (anode "(def -main (fn [] (lookup)))"))
(define all2   (list hot dead lookup main2))
(gate-check "dynamic resolution returns every node"
            (length (dce-wp-reachable-nodes all2 "user"))
            (length all2))

;; --- emitted-only references belong to the same graph -------------------------
;; dce-shake collects refs from post-pass IR unioned with the emitted Scheme.
;; Model that handoff on the analyzed node: the emitted main below reaches dead
;; through a literal var-deref that has no corresponding IR node.
(define (with-dce-refs node str)
  (jolt-assoc node (keyword #f "dce-refs")
              (apply jolt-vector (dce-app-refs node str))))

(define emitted-main
  (with-dce-refs main1 "(begin (var-deref \"user\" \"dead\"))"))
(define emitted-nodes (list hot dead emitted-main))
(define kept3 (dce-wp-reachable-nodes emitted-nodes "user"))
(gate-check "an emitted-only caller stays in wp inference"
            (jolt-truthy? (and (member dead kept3) (member emitted-main kept3))) #t)
(wp-infer! U (apply jolt-vector kept3))
(gate-check "an emitted-only alien caller suppresses hot's numeric seed"
            (jolt-truthy? (param-num-seeds-for U "user/hot")) #f)

;; The same reference channel can reveal dynamic resolution. The shaker bails on
;; this emitted var-deref; wp must return every node rather than pruning on the
;; incomplete IR-only graph.
(define dynamic-main
  (with-dce-refs main1 "(begin (var-deref \"clojure.core\" \"resolve\"))"))
(define dynamic-nodes (list hot dead dynamic-main))
(gate-check "an emitted-only dynamic reference returns every node"
            (length (dce-wp-reachable-nodes dynamic-nodes "user"))
            (length dynamic-nodes))

;; Final emission runs with wp seeds, so its graph can differ from the reference
;; walk that chose the input. The build checks the actual shaker records before
;; accepting the result, and retries with every node if coverage is incomplete.
(define emitted-records (map dce-wp-node-record emitted-nodes))
(gate-check "the final graph accepts a covering wp input"
            (dce-wp-covers? emitted-nodes kept3 '() emitted-records "user/-main" '())
            #t)
(gate-check "the final graph rejects an input missing a retained caller"
            (dce-wp-covers? emitted-nodes kept '() emitted-records "user/-main" '())
            #f)

(gate-summary "wp-dead")

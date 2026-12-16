;; run-wp.ss — whole-program param-type fixpoint gate (jolt.passes.types/wp-infer!).
;;
;; run-infer.ss drives the per-form inference; this drives the inter-procedural
;; driver: analyze a multi-def unit, run wp-infer!, and assert that a record type
;; flows across fn boundaries — a callee's param picks up its caller's ctor return
;; type, so a field read off it is marked for the bare-index back-end path.
;;
;;   chez --script host/chez/run-wp.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze            (var-deref "jolt.analyzer" "analyze"))
(define run-inference      (var-deref "jolt.passes.types" "run-inference"))
(define set-record-shapes! (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!          (var-deref "jolt.passes.types" "wp-infer!"))
(define param-seeds-for    (var-deref "jolt.passes.types" "param-seeds-for"))
(define reinfer-def        (var-deref "jolt.passes.types" "reinfer-def"))
(define infer-body         (var-deref "jolt.passes.types" "infer-body"))
(define set-check-mode!    (var-deref "jolt.passes.types" "set-check-mode!"))
(define take-diags!        (var-deref "jolt.passes.types" "take-diags!"))
(define fn-summary-for     (var-deref "jolt.passes.types" "fn-summary-for"))
(define pr-str             (var-deref "clojure.core" "pr-str"))
(define U ((var-deref "jolt.passes.types" "new-unit")))

(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))

;; Node record shape (left/right untagged), like binary-trees. A real defrecord
;; interns its ->Node constructor var as well as registering the shape; these
;; fixtures register only the shape, so intern the ctor by hand or the analyzer
;; (rightly) reports it unresolved in the fixture bodies below.
(declare-var! "user" "->Node")
(set-record-shapes! U
  (jolt-hash-map "user/->Node"
                 (jolt-hash-map (keyword #f "fields") (jolt-vector (keyword #f "left") (keyword #f "right"))
                                (keyword #f "tags")   (jolt-vector jolt-nil jolt-nil)
                                (keyword #f "type")   "user.Node"
                                (keyword #f "record") #t)))
(set-protocol-methods! U (jolt-hash-map))

;; a 3-def unit: make-tree returns ->Node, run calls check-tree with a make-tree
;; result, so check-tree's `node` param must be inferred as a Node.
(define mt (anode "(def make-tree (fn [depth] (if (zero? depth) (->Node nil nil) (->Node (make-tree (dec depth)) (make-tree (dec depth))))))"))
(define ct (anode "(def check-tree (fn [node] (:left node)))"))
(define rn (anode "(def run (fn [d] (check-tree (make-tree d))))"))

(wp-infer! U (jolt-vector mt ct rn))

;; check-tree's param `node` should be seeded with a struct carrying the Node type
(define seed (param-seeds-for U "user/check-tree"))
(gate-check "check-tree has a param seed" (jolt-truthy? seed) #t)
(when (jolt-truthy? seed)
  (gate-check "node seeded as user.Node struct"
         (gate-sub? (pr-str seed) "user.Node") #t))

;; reinfer-def then must mark the (:left node) read site for the bare-index path
(define marked (reinfer-def U ct seed))
(gate-check "read site marked :hint :struct" (gate-sub? (pr-str marked) ":hint :struct") #t)

;; a fn used only via value position (escape) must NOT be specialized — unknown
;; callers make a concrete seed unsound.
(define ev (anode "(def use-it (fn [f] (f 1)))"))
(define ec (anode "(def caller (fn [] (use-it check-tree)))"))  ; check-tree escapes
(wp-infer! U (jolt-vector mt ct rn ev ec))
(gate-check "escaped fn keeps no param seed" (jolt-truthy? (param-seeds-for U "user/check-tree")) #f)

;; a self-recursive fn that recurses on a record-or-nil child field is seeded with a
;; NILABLE record: its layout is proven (so reads bare-index) but it is never typed
;; non-nil, because the recursion can pass nil. The nilable flag is what keeps the
;; back end on the nil-safe read and off devirt — assert it is present, not just that
;; a seed exists.
(define ctr (anode "(def walk (fn [node] (let [l (:left node)] (if (nil? l) 1 (walk l)))))"))
(define rnr (anode "(def run2 (fn [d] (walk (make-tree d))))"))
(wp-infer! U (jolt-vector mt ctr rnr))
(define wseed (param-seeds-for U "user/walk"))
(gate-check "self-recursive nilable param is seeded" (jolt-truthy? wseed) #t)
(when (jolt-truthy? wseed)
  (gate-check "recursive param carries the record layout" (gate-sub? (pr-str wseed) "user.Node") #t)
  (gate-check "recursive param is typed NILABLE, never non-nil"
              (gate-sub? (pr-str wseed) ":nilable true") #t))

;; a self-recursive fn that recurses passing the SAME record type (make-tree always
;; returns a Node) is still safe to specialize — the recursion preserves the type.
(define mtt (anode "(def grow (fn [n acc] (if (zero? n) acc (grow (dec n) (->Node acc acc)))))"))
(define gcl (anode "(def gcaller (fn [] (grow 5 (->Node nil nil))))"))
(wp-infer! U (jolt-vector mtt gcl))
(gate-check "self-recursive same-type param keeps its seed"
       (jolt-truthy? (param-seeds-for U "user/grow")) #t)

;; a recursive fn that threads a param STRAIGHT THROUGH its recursion (same arg at
;; the same position) must keep that param's type — a pass-through self-call adds no
;; information and must not poison the param to :any. This is the ray tracer's
;; hittables, passed unchanged through ray-cast's recursion while its reduce element
;; reads the records' fields.
(define cwalk (anode "(def cwalk (fn [hs] (reduce (fn [acc h] (:left h)) nil hs)))"))
(define crec  (anode "(def crec (fn [hs d] (if (< d 0) nil (do (cwalk hs) (crec hs (- d 1))))))"))
(define cdrv  (anode "(def cdrive (fn [] (crec [(->Node nil nil) (->Node nil nil)] 5)))"))
(wp-infer! U (jolt-vector cwalk crec cdrv))
(gate-check "recursion pass-through param keeps its vec element type"
       (gate-sub? (pr-str (param-seeds-for U "user/crec")) "user.Node") #t)

;; constrained summaries preserve per-call result relationships across defs.
(define (def-body-ret n)
  (let* ((f (jolt-get n (keyword #f "init")))
         (a (jolt-nth (jolt-get f (keyword #f "arities")) 0))
         (b (jolt-get a (keyword #f "body"))))
    (jolt-nth (infer-body U b (jolt-hash-map)) 0)))
(define id (anode "(def id (fn [x] x))"))
(define id-num (anode "(def id-num (fn [] (id 1)))"))
(define id-str (anode "(def id-str (fn [] (id \"s\")))"))
(wp-infer! U (jolt-vector id id-num id-str))
(gate-check "wp summary preserves number return" (def-body-ret id-num) (keyword #f "num"))
(gate-check "wp summary preserves string return" (def-body-ret id-str) (keyword #f "str"))
(gate-check "wp summary is registered" (jolt-truthy? (fn-summary-for U "user/id")) #t)

(define inc1 (anode "(def inc1 (fn [x] (+ x 1)))"))
(define bad-inc (anode "(def bad-inc (fn [] (inc1 :k)))"))
(wp-infer! U (jolt-vector inc1 bad-inc))
(set-check-mode! U #t #f)
(run-inference U bad-inc)
(define bad-diags (take-diags! U))
(gate-check "wp summary reports definite argument misuse" (jolt-count bad-diags) 1)
(define bad-diag (jolt-nth bad-diags 0))
(gate-check "wp rejection uses the user-call operation"
       (jolt-get bad-diag (keyword #f "op")) (keyword #f "user-call"))
(gate-check "wp rejection names the qualified function"
       (gate-sub? (jolt-get bad-diag (keyword #f "msg")) "user/inc1") #t)
(set-check-mode! U #f #f)

(define escaped-id (anode "(def escaped-id (fn [f] (f 1)))"))
(define escape-use (anode "(def escape-use (fn [] (escaped-id id)))"))
(wp-infer! U (jolt-vector id id-num escaped-id escape-use))
(gate-check "escaped var loses its summary" (jolt-nil? (fn-summary-for U "user/id")) #t)

(define dyn-id (anode "(def ^:dynamic dyn-id (fn [x] x))"))
(define dyn-use (anode "(def dyn-use (fn [] (dyn-id 1)))"))
(wp-infer! U (jolt-vector dyn-id dyn-use))
(gate-check "dynamic var has no summary" (jolt-nil? (fn-summary-for U "user/dyn-id")) #t)
(gate-check "dynamic caller return widens to any" (def-body-ret dyn-use) (keyword #f "any"))

(define redef-id-1 (anode "(def redef-id (fn [x] x))"))
(define redef-id-2 (anode "(def redef-id (fn [x] x))"))
(define redef-use (anode "(def redef-use (fn [] (redef-id 1)))"))
(wp-infer! U (jolt-vector redef-id-1 redef-id-2 redef-use))
(gate-check "redefined var has no summary" (jolt-nil? (fn-summary-for U "user/redef-id")) #t)

(define idiomatic-id (anode "(defn idiomatic-id [x] x)"))
(define idiomatic-use (anode "(defn idiomatic-use [] (idiomatic-id 1))"))
(wp-infer! U (jolt-vector idiomatic-id idiomatic-use))
(gate-check "idiomatic defn receives a summary"
       (jolt-truthy? (fn-summary-for U "user/idiomatic-id")) #t)
(gate-check "idiomatic defn summary preserves return" (def-body-ret idiomatic-use) (keyword #f "num"))

(wp-infer! U (jolt-vector id id-num)
           (jolt-hash-map (keyword #f "force-nonconvergence") #t))
(gate-check "failed convergence clears summaries" (jolt-nil? (fn-summary-for U "user/id")) #t)
(gate-check "failed convergence clears return estimates" (def-body-ret id-num) (keyword #f "any"))

(gate-summary "wp")

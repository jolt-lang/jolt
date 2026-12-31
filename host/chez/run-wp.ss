;; run-wp.ss — whole-program param-type fixpoint gate (jolt.passes.types.whole/wp-infer!).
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
(define wp-infer!          (var-deref "jolt.passes.types.whole" "wp-infer!"))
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

(define catch-inc (anode "(def catch-inc (fn [x] (try (inc x) (catch Exception _ 0))))"))
(define catch-use (anode "(def catch-use (fn [] (number? (catch-inc \"s\"))))"))
(wp-infer! U (jolt-vector catch-inc catch-use))
(set-check-mode! U #t #f)
(define catch-out (run-inference U catch-use))
(gate-check "a def that catches its own throw is not reported" (jolt-count (take-diags! U)) 0)
(set-check-mode! U #f #f)
(gate-check "its caller's number? is not folded"
       (gate-sub? (pr-str catch-out) ":val false") #f)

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

;; A fn's calls to itself are calls like any other. Each f is called with a flonum
;; from outside and hands itself a string some other way, so x may not stay :double:
;; that would unbox a string. The first two pass a local that only shares the
;; param's name; the next three spell f by the name its own literal binds.
(define (double-seeded? src)
  (let* ((f (anode src)) (caller (anode "(def fcall (fn [] (f 1.5 1)))")))
    (wp-infer! U (jolt-vector f caller)))
  (jolt-truthy? ((var-deref "jolt.passes.types" "param-num-seeds-for") U "user/f")))
(for-each
  (lambda (src) (gate-check src (double-seeded? src) #f))
  '("(def f (fn [x n] (if (= n 0) (* x 2.0) (let [x \"s\"] (f x 0)))))"
    "(def f (fn [x n] (if (= n 0) (* x 2.0) (let [x \"s\"] (recur x 0)))))"
    "(def f (fn g [x n] (if (= n 0) (* x 2.0) (g \"s\" 0))))"
    "(def f (fn g [x n] (if (= n 0) (* x 2.0) (map g [\"s\"] [0]))))"
    "(def f (fn g [x n] (if (= n 0) (* x 2.0) (map (fn [q] (g q 0)) [\"s\"]))))"
    "(def ^{:test (fn [] (f \"s\" 0))} f (fn [x n] (* x 2.0)))"))
;; a name of its own that is then rebound says nothing about which fn a call means
(gate-check "a fn that rebinds its own name is not typed"
            (double-seeded? "(def f (fn g [x n] (let [g str] (g x))))") #f)
(gate-check "a self-call by the literal's own name keeps a type it agrees with"
            (double-seeded? "(def f (fn g [x n] (if (= n 0) (* x 2.0) (g (* x 2.0) (- n 1)))))") #t)

;; A field round re-walks what reads a field whose type it changed. Round 0 reads
;; Sq's untagged :w as :any; the ctor joins prove it :double for round 1, which
;; types area's return :double, and that reaches use-area's param. The fixpoint
;; keeps each node's walks across rounds, matched on the field types each walk
;; read (wp-entry-matches?): if those reads were not part of the match, area's
;; round-0 walk would stand in for round 1 and use-area would get no seed.
(for-each (lambda (n) (declare-var! "user" n)) (list "->Sq" "mk-sq" "area" "use-area"))
(set-record-shapes! U
  (jolt-hash-map "user/->Sq"
                 (jolt-hash-map (keyword #f "fields") (jolt-vector (keyword #f "w"))
                                (keyword #f "tags")   (jolt-vector jolt-nil)
                                (keyword #f "type")   "user.Sq"
                                (keyword #f "record") #t)))
(wp-infer! U (jolt-vector (anode "(def mk-sq (fn [] (->Sq 3.0)))")
                          (anode "(def area (fn [s] (* (:w s) 2.0)))")
                          (anode "(def use-area (fn [x] (+ x 1.0)))")
                          (anode "(def run-sq (fn [] (use-area (area (mk-sq)))))")))
(gate-check "a field type proven in a later round reaches a caller's param"
            (gate-sub? (pr-str ((var-deref "jolt.passes.types" "param-num-seeds-for") U "user/use-area"))
                       ":double")
            #t)

;; Which of two defs of one name a call reaches depends on when it runs, wherever
;; the second sits.
(define (twice-seeded? second-def)
  (wp-infer! U (jolt-vector (anode "(def tw (fn [x] (* x 2.0)))")
                            (anode "(def use-tw (fn [] (tw 3.0)))") (anode second-def)))
  (gate-sub? (pr-str ((var-deref "jolt.passes.types" "param-num-seeds-for") U "user/tw")) ":double"))
(for-each (lambda (n) (declare-var! "user" n)) (list "tw" "use-tw" "tw2"))
(gate-check "a fn defined once is typed" (twice-seeded? "(when (rand) (def tw2 (fn [x] x)))") #t)
(gate-check "a second def under a when counts" (twice-seeded? "(when (rand) (def tw (fn [x] x)))") #f)
(gate-check "...and one under a let" (twice-seeded? "(let [c 3] (def tw (fn [x] c)))") #f)

;; A self-call by the literal's own name returns what the fn does.
(for-each (lambda (n) (declare-var! "user" n)) (list "halve" "use-half" "run-half"))
(wp-infer! U (jolt-vector (anode "(def halve (fn halve [n] (if (= n 0) 1.5 (do (use-half (halve (- n 1))) 2.5))))")
                          (anode "(def use-half (fn [x] (+ x 1.0)))")
                          (anode "(def run-half (fn [] (halve 3)))")))
(gate-check "a self-call has its own fn's return type"
            (gate-sub? (pr-str ((var-deref "jolt.passes.types" "param-num-seeds-for") U "user/use-half"))
                       ":double")
            #t)

;; --- the vars a program can replace (jolt.passes.types.program) -------------------
;; Once with-redefs or alter-var-root gives f another root, its definition says nothing
;; about a call of it.
(define held-vars (var-deref "jolt.passes.types.program" "held-vars"))
(define mark-held (var-deref "jolt.passes.types.program" "mark-held"))
(for-each (lambda (n) (declare-var! "user" n)) (list "hf" "use-hf" "hg"))
(define (held src open?)
  (pr-str ((var-deref "clojure.core" "sort")
           (held-vars (jolt-vector (anode src)) (jolt-vector "user/by-name") open?))))
(for-each
  (lambda (c) (gate-check (string-append "held in " (car c)) (held (car c) #f) (cadr c)))
  '(;; the var it names
    ("(with-redefs [hf inc] #'hg)" "(\"user/hf\")")
    ("(with-redefs-fn {#'hf inc} (fn [] 1))" "(\"user/hf\")")
    ("(alter-var-root #'hf (fn [f] #'hg))" "(\"user/hf\")")
    ("(alter-var-root (def hf 1) inc)" "(\"user/hf\")")
    ("(#'alter-var-root #'hf inc)" "(\"user/hf\")")
    ("(.bindRoot #'hf #'hg)" "(\"user/hf\")")
    ("(intern 'user 'hf #'hg)" "(\"user/hf\")")
    ("(intern 'user 'hf)" "()")
    ("(def hg (fn [] [#'hf (def hf 1)]))" "()")
    ;; one it does not name is any of those taken as values, or reached by name
    ("(let [v #'hf] (alter-var-root v inc))" "(\"user/by-name\" \"user/hf\")")
    ("(let [v (def hf 1)] (.alterRoot v inc nil))" "(\"user/by-name\" \"user/hf\")")
    ("(with-redefs-fn (zipmap [#'hf] [inc]) (fn [] 1))" "(\"user/by-name\" \"user/hf\")")
    ("(apply alter-var-root #'hf [inc])" "(\"user/by-name\" \"user/hf\")")
    ("(intern *ns* 'hf #'hf)" "(\"user/by-name\" \"user/hf\")")
    ("[(intern 'user (symbol \"hf\") 1) #'hf]" "(\"user/by-name\" \"user/hf\")")
    ("[(clojure.lang.Var/intern (the-ns 'user) 'hf 1) #'hf]" "(\"user/by-name\" \"user/hf\")")
    ("[(run! intern []) #'hf]" "(\"user/by-name\" \"user/hf\")")
    ("[#'alter-var-root #'hf]" "(\"user/by-name\" \"user/hf\")")))
(for-each
  (lambda (c) (gate-check (string-append "held by unseen code in " (car c)) (held (car c) #t) (cadr c)))
  '(("[#'hf]" "(\"user/by-name\" \"user/hf\")")
    ("(def hg (fn [] (def hf 1)))" "(\"user/by-name\" \"user/hf\")")
    ;; reading a var takes nothing, nor does a def whose value goes nowhere
    ("[(deref #'hf) (var-get #'hf) (meta #'hf) (alter-meta! #'hf assoc :a 1)]" "(\"user/by-name\")")
    ("(alter-meta! (def hf 1) assoc :a 1)" "(\"user/by-name\")")
    ("(do (def hf 1) (when (rand) (def hg 2)))" "(\"user/by-name\")")
    ("(let [x 1] (def hg (fn [] x)) (def hf (fn [] x)))" "(\"user/by-name\")")
    ("(try (def hf 1) (catch Exception e (def hf 2)))" "(\"user/by-name\")")))
(define (held-ret held def-src call-src)
  (let ((use (string-append "(def use-hf (fn [] " call-src "))"))
        (mark (lambda (src) (mark-held held (anode src)))))
    (let ((u (mark use)))
      (wp-infer! U (jolt-vector (mark def-src) u))
      (def-body-ret u))))
(define hf-held (jolt-hash-set "user/hf" "clojure.core/name" "clojure.core/inc"))
(define none-held (jolt-hash-set))
(for-each
  (lambda (c)
    (gate-check (string-append (car c) " answers what its definition does") (held-ret none-held (cadr c) (car c)) (caddr c))
    (gate-check (string-append (car c) " answers anything once its var is held")
                (held-ret hf-held (cadr c) (car c)) (keyword #f "any")))
  (list (list "(hf 1)" "(def hf (fn [x] (str x)))" (keyword #f "str"))
        (list "(hf \"s\")" "(def hf (fn [x] x))" (keyword #f "str"))
        (list "(name :a)" "(def hf 1)" (keyword #f "str"))))
(gate-check "a native op compiles in place, whoever holds its var"
            (held-ret hf-held "(def hf 1)" "(inc 1)") (keyword #f "num"))

(gate-summary "wp")

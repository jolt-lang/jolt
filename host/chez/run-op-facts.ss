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
            (truth? "(= jolt.op-registry/vector-ret-fns
                         jolt.passes.types.lattice/vector-ret-fns
                         #{\"vec\" \"vector\" \"mapv\" \"filterv\" \"subvec\"})") #t)
(gate-check "lattice str-ret-fns comes from op-registry"
            (truth? "(= jolt.op-registry/str-ret-fns
                         jolt.passes.types.lattice/str-ret-fns
                         #{\"str\" \"name\" \"pr-str\" \"format\"})") #t)
(gate-check "lattice string-ns-ret-fns comes from op-registry"
            (truth? "(= jolt.op-registry/string-ns-ret-fns
                         jolt.passes.types.lattice/string-ns-ret-fns #{\"join\"})") #t)
(gate-check "op elem-fns derived: an element, or a raise"
            (truth? "(= jolt.op-registry/elem-fns #{\"rand-nth\" \"nth\"})") #t)
(gate-check "op elem-or-nil-fns derived: an element, or nil"
            (truth? "(= jolt.op-registry/elem-or-nil-fns
                         #{\"first\" \"peek\" \"last\" \"fnext\" \"second\"})") #t)
(gate-check "op hof-table derived with every element position"
            (truth? "(= jolt.op-registry/hof-table
                         {\"map\" {:epos 0} \"mapv\" {:epos 0} \"filter\" {:epos 0}
                          \"filterv\" {:epos 0} \"keep\" {:epos 0} \"remove\" {:epos 0}
                          \"run!\" {:epos 0} \"mapcat\" {:epos 0}})") #t)
;; An op that says here what it answers has no second answer in its signature, and
;; one whose arguments are numbers has a signature that takes nothing else.
(gate-check "no signature repeats an answer the op-registry gives"
            (truth? "(= [] (vec (for [[op spec] jolt.op-registry/op-registry
                                      :let [row (get jolt.passes.types.signatures/core-rows op)]
                                      :when (and (:gives row)
                                                 (or (:num-result? spec) (:ret spec) (:elem spec) (:bool? spec)))]
                                  op)))") #t)
(gate-check "every :num-args? op's signature takes numbers alone"
            (truth? "(let [sig-of (fn [op] (get jolt.passes.types.signatures/core op))
                           numbers jolt.passes.types.kinds/numbers
                           wrong (for [[op spec] jolt.op-registry/op-registry :when (:num-args? spec)
                                       n [2 3] :when ((or (:arity spec) (constantly true)) n)
                                       i (range (if (contains? #{\"<\" \"<=\" \">\" \">=\" \"==\"} op) 2 n))
                                       :let [d (jolt.passes.types.signatures/domain-at (sig-of op) i n)]
                                       :when (or (nil? d) (not (jolt.passes.types.kinds/within? (:kinds d) numbers)))]
                                   [op n i])]
                       (= [] (vec wrong)))") #t)
(gate-check "complete nil contracts derived"
            (truth? "(= jolt.op-registry/may-nil-ops
                         #{\"rand-nth\" \"fnext\" \"second\" \"get\" \"nth\" \"find\"
                           \"first\" \"peek\" \"next\" \"seq\" \"last\"})") #t)
(gate-check "namespace and interop facts have explicit row registries"
            (truth? "(let [lib (resolve 'jolt.op-registry/library-ret-registry)
                           interop (resolve 'jolt.op-registry/interop-ret-registry)]
                       (and lib interop
                            (= @lib {[\"clojure.string\" \"join\"] {:ret :str}})
                            (= (set (keys @interop))
                               #{[:str \"length\"] [:str \"indexOf\"] [:str \"lastIndexOf\"]
                                 [:str \"hashCode\"] [:str \"compareTo\"] [:str \"compareToIgnoreCase\"]
                                 [:str \"codePointAt\"] [:str \"toString\"] [:str \"substring\"]
                                 [:str \"subSequence\"] [:str \"concat\"] [:str \"toUpperCase\"]
                                 [:str \"toLowerCase\"] [:str \"trim\"] [:str \"strip\"]
                                 [:str \"stripLeading\"] [:str \"stripTrailing\"] [:str \"replace\"]
                                 [:str \"replaceAll\"] [:str \"replaceFirst\"] [:str \"repeat\"]
                                 [:str \"intern\"] [:str \"getName\"] [:str \"getCanonicalName\"]
                                 [:str \"getSimpleName\"] [:str \"getMessage\"]
                                 [:str \"getLocalizedMessage\"] [:kw \"getName\"] [:kw \"toString\"]
                                 [:kw \"hashCode\"] [:sb \"toString\"] [:sb \"length\"]})))") #t)
(gate-check "all interop return facts and lattice aliases match the old tables"
            (truth? "(let [sret {\"length\" :num \"indexOf\" :num \"lastIndexOf\" :num
                                  \"hashCode\" :num \"compareTo\" :num \"compareToIgnoreCase\" :num
                                  \"codePointAt\" :num \"toString\" :str \"substring\" :str
                                  \"subSequence\" :str \"concat\" :str \"toUpperCase\" :str
                                  \"toLowerCase\" :str \"trim\" :str \"strip\" :str
                                  \"stripLeading\" :str \"stripTrailing\" :str \"replace\" :str
                                  \"replaceAll\" :str \"replaceFirst\" :str \"repeat\" :str
                                  \"intern\" :str \"getName\" :str \"getCanonicalName\" :str
                                  \"getSimpleName\" :str \"getMessage\" :str \"getLocalizedMessage\" :str}
                           kret {\"getName\" :str \"toString\" :str \"hashCode\" :num}
                           bret {\"toString\" :str \"length\" :num}]
                       (and (= jolt.op-registry/str-method-ret jolt.passes.types.lattice/str-method-ret sret)
                            (= jolt.op-registry/kw-method-ret jolt.passes.types.lattice/kw-method-ret kret)
                            (= jolt.op-registry/sb-method-ret jolt.passes.types.lattice/sb-method-ret bret)
                            (= (jolt.passes.types.lattice/interop-ret-type :str \"substring\") :str)
                            (= (jolt.passes.types.lattice/interop-ret-type :kw \"hashCode\") :num)
                            (= (jolt.passes.types.lattice/interop-ret-type :sb \"length\") :num)))") #t)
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
(gate-check "locals cannot shadow emitted str primitives"
            (truth? "(= [2 \"xy\" \"xyz\"]
                         [(let [jolt-str-count (fn [_] 99)] (count (str \"ab\")))
                          (let [jolt-str-cat2 (fn [_ _] \"bad\")]
                            (str (str \"x\") (str \"y\")))
                          (let [jolt-str-cat3 (fn [_ _ _] \"bad\")]
                            (str (str \"x\") (str \"y\") (str \"z\")))])") #t)

;; --- a receiver proven by what it calls runs once ------------------------------------
;; A build compiles with tracing on, where the text of a call starts with the marker of
;; its line.
((var-deref "jolt.backend-scheme" "set-trace-frames!") #t)
(define (once? expr want)
  (gate-check (string-append "runs its operands once: " expr)
              (truth? (string-append "(let [n (atom []) f (fn [x] (swap! n conj x) x) r " expr "] (= [r @n] " want "))"))
              #t))
(once? "(inc (.length (str (f \"abc\"))))" "[4 [\"abc\"]]")
(once? "(.toUpperCase (name (f :abc)))" "[\"ABC\" [:abc]]")
(once? "(.indexOf (subs (f \"abc\") 1) ^String (f \"c\"))" "[1 [\"abc\" \"c\"]]")
(once? "(.getName (keyword (f \"abc\")))" "[\"abc\" [\"abc\"]]")
(once? "(.length (.trim (str (f \" a \"))))" "[1 [\" a \"]]")
((var-deref "jolt.backend-scheme" "set-trace-frames!") #f)

;; --- contradiction reporting: inject invalid facts without changing globals ---
(gate-check "verifier reports str-prim procs missing from emitted names"
            (truth? "(= 3 (count (with-redefs-fn {(var jolt.op-registry/registry-emitted-names) #{}}
                                   (fn [] (jolt.op-registry/verify-op-facts)))))") #t)
(gate-check "verifier reports unsupported core return categories"
            (truth? "(= [\"bad: unsupported :ret category :bogus\"]
                         (with-redefs-fn {(var jolt.op-registry/op-registry)
                                          (assoc jolt.op-registry/op-registry \"bad\" {:ret :bogus})}
                           (fn [] (jolt.op-registry/verify-op-facts))))") #t)
(gate-check "verifier reports unconditional non-nil results marked may-nil"
            (truth? "(= [\"first: both a non-nil result table and :may-nil?\"]
                         (with-redefs-fn {(var jolt.op-registry/str-ret-fns)
                                          (conj jolt.op-registry/str-ret-fns \"first\")}
                           (fn [] (jolt.op-registry/verify-op-facts))))") #t)
(gate-check "verifier reports numeric non-identity results marked may-nil"
            (truth? "(= [\"first: both a non-nil result table and :may-nil?\"]
                         (with-redefs-fn {(var jolt.op-registry/num-result-ops)
                                          (conj jolt.op-registry/num-result-ops \"first\")}
                           (fn [] (jolt.op-registry/verify-op-facts))))") #t)
(gate-check "verifier permits unary numeric identity nilability"
            (truth? "(= []
                         (with-redefs-fn {(var jolt.op-registry/num-result-ops)
                                          (conj jolt.op-registry/num-result-ops \"first\")
                                          (var jolt.op-registry/arg1-identity-ops)
                                          (conj jolt.op-registry/arg1-identity-ops \"first\")}
                           (fn [] (jolt.op-registry/verify-op-facts))))") #t)
(gate-check "verifier rejects fractional HOF positions"
            (truth? "(= [\"bad: bad :hof-pos\"]
                         (with-redefs-fn {(var jolt.op-registry/op-registry)
                                          (assoc jolt.op-registry/op-registry \"bad\" {:hof-pos 0.5})}
                           (fn [] (jolt.op-registry/verify-op-facts))))") #t)
(gate-check "verifier rejects negative HOF positions"
            (truth? "(= [\"bad: bad :hof-pos\"]
                         (with-redefs-fn {(var jolt.op-registry/op-registry)
                                          (assoc jolt.op-registry/op-registry \"bad\" {:hof-pos -1})}
                           (fn [] (jolt.op-registry/verify-op-facts))))") #t)
(gate-check "verifier rejects an unknown :elem kind"
            (truth? "(= [\"bad: :elem must be :or-raise or :or-nil\"]
                         (with-redefs-fn {(var jolt.op-registry/op-registry)
                                          (assoc jolt.op-registry/op-registry \"bad\" {:elem true})}
                           (fn [] (jolt.op-registry/verify-op-facts))))") #t)
(gate-check "verifier rejects nonpositive str-prim arities"
            (truth? "(= [\"bad: :str-prim arity must be a positive integer: 0\"]
                         (with-redefs-fn {(var jolt.op-registry/op-registry)
                                          (assoc jolt.op-registry/op-registry \"bad\" {:str-prim {0 \"bad-prim\"}})
                                          (var jolt.op-registry/registry-emitted-names)
                                          (conj jolt.op-registry/registry-emitted-names \"bad-prim\")}
                           (fn [] (jolt.op-registry/verify-op-facts))))") #t)
(gate-check "verifier reports unsupported library return categories"
            (truth? "(let [v (resolve 'jolt.op-registry/library-ret-registry)]
                       (and v (= [\"clojure.string/bad: unsupported :ret category :bogus\"]
                                  (with-redefs-fn {v (assoc @v [\"clojure.string\" \"bad\"] {:ret :bogus})}
                                    (fn [] (jolt.op-registry/verify-op-facts))))))") #t)
(gate-check "verifier reports unsupported interop return categories"
            (truth? "(let [v (resolve 'jolt.op-registry/interop-ret-registry)]
                       (and v (= [\":str/bad: unsupported :ret category :bogus\"]
                                  (with-redefs-fn {v (assoc @v [:str \"bad\"] {:ret :bogus})}
                                    (fn [] (jolt.op-registry/verify-op-facts))))))") #t)

(gate-summary "op-facts")

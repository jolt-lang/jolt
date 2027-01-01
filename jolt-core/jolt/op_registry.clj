(ns jolt.op-registry
  "The single source of truth for per-op facts about the clojure.core operations
  the compiler special-cases. One entry per op name; every fact table the back
  end and the passes need is DERIVED from it here, so a fact is edited in one
  place and the mirrors can't drift.

  A leaf namespace: it depends only on clojure.core, and both jolt.backend-scheme
  and the jolt.passes.* namespaces require it. It loads before them.

  Entry fields:
    :call    Scheme proc emitted for a CALL-position use (bare head). Its presence
             is what makes an op a `native-op` — the emitter lowers it inline, so
             the analyzer can resolve the name to an unbound-rooted clojure.core
             var (host-contract.ss declares them; manifest-check.sh pins that list
             to native-ops).
    :value   Scheme proc for a VALUE-position use ((map + xs)); defaults to :call.
             REQUIRED when the :call name is a Scheme MACRO rather than a
             procedure (the arithmetic ops, and the spliced predicates in
             values.ss): a macro name in value position is a compile error on
             Gambit and a variable transformer at best on Chez, so these name
             their <proc>-fn twin here.
    :dbl     flonum fast-path proc (^double contagion) — emit-numeric splices it.
    :lng     fixnum fast-path proc (^long). `/` has none (long/long is a Ratio).
    :bd      BigDecimal fast-path proc.
    :bool?   the emitted proc(s) return a genuine Scheme boolean, so an :if test
             built from one needs no jolt-truthy? wrapper.
    :arity   predicate on the call's arg count — a use of another arity is not
             lowered (falls back to a var call).
    :fixed   {arg-count -> specialized proc} for a hot fixed arity.
    :paired? clojure.core inlines the op with nary-inline: a call of more than two
             arguments is left-nested pairs, (op (op a b) c), so an argument from
             the third on is evaluated once the pair before it has answered, and
             not at all if that raises (calls.clj paired-call, ondemand.ss
             od-paired-form).

  Classifier facts (booleans) used by the type/inference/fold passes. Each was
  formerly a hand-maintained set in a separate namespace; the value in each
  comment names the mirror it replaces:
    :dbl-contagion?  arithmetic op that yields a flonum under double contagion
                     across fn boundaries (types/dbl-arith-ops). min/max are OUT:
                     they return an operand unchanged, so contagion would change
                     its type ((min 2.5 1) must stay 1). Comparisons are OUT
                     (bool result).
    :num-result?     result is provably a number (lattice/num-ret-fns).
    :num-args?       every argument must be a number (check/num-ops).
    :pure?           pure AND total — never throws on a legal input, so a fold may
                     duplicate or discard the call (inline/pure-fns). `/`/quot/rem/
                     mod throw on a zero divisor and are OUT; even?/odd? throw on a
                     non-integer and are OUT.
    :foldable?       a seed-tier pure numeric fn that constant-folds at compile
                     time (fold/foldable's key set). min/max/abs are OUT: they live
                     in a later core tier that isn't loaded when fold loads.
    :ret             result type category for inference's result tables (:str,
                     :vec); derived vector-ret-fns/str-ret-fns.
    :elem            result is an element of arg 0. :or-raise when there is no
                     such element raises (nth, rand-nth; nth's 3-arity answers
                     its default instead), :or-nil when it answers nil (first,
                     peek, ...); derived elem-fns / elem-or-nil-fns.
    :hof-pos         fn-arg index a HOF seeds with the collection's element type
                     (map/mapv/filter/...); derived hof-table.
    :arg0-seqable?   arg 0 must be seqable/countable; derived seq-ops for the
                     success-type error domain.
    :str-prim        {arity proc} friendly primitive a proven-string call lowers
                     to (count -> jolt-str-count, str -> jolt-str-cat2/3).
    :may-nil?        the result may be nil at a non-identity arity; derived
                     may-nil-ops (nil contract). Unary :arg1-identity? ops carry
                     their nilable arity through that field instead, so the two
                     fields may coexist.

  Non-core return facts use row registries in this same leaf namespace:
    library-ret-registry  [namespace op] -> {:ret category}
    interop-ret-registry  [receiver method] -> {:ret category}")

(def op-registry
  ;; arithmetic
  {"+"   {:call "jolt-n+"    :value "jolt-add"   :dbl "fl+"  :lng "jolt-l+"    :bd "jbd-add"
          :paired? true :arg1-identity? true :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "-"   {:call "jolt-n-"    :value "jolt-sub"   :dbl "fl-"  :lng "jolt-l-"    :bd "jbd-sub"
          :paired? true :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "*"   {:call "jolt-n*"    :value "jolt-mul"   :dbl "fl*"  :lng "jolt-l*"    :bd "jbd-mul"
          :paired? true :arg1-identity? true :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "/"   {:call "jolt-n-div" :value "jolt-div"   :dbl "fl/"                   :bd "jbd-div"
          :paired? true :dbl-contagion? true :num-result? true :num-args? true :foldable? true}
   ;; comparisons: vacuously true at arity 1 and don't inspect the arg, but
   ;; Scheme's < demands a number even there — cmp1-ops special-cases that.
   "<"   {:cmp1? true :arity #(>= % 1) :call "jolt-n<"   :value "jolt-lt" :bool? true
          :dbl "fl<?"  :lng "jolt-l<"  :bd "jbd-lt?" :pure? true :foldable? true}
   ">"   {:cmp1? true :arity #(>= % 1) :call "jolt-n>"   :value "jolt-gt" :bool? true
          :dbl "fl>?"  :lng "jolt-l>"  :bd "jbd-gt?" :pure? true :foldable? true}
   "<="  {:cmp1? true :arity #(>= % 1) :call "jolt-n<="  :value "jolt-le" :bool? true
          :dbl "fl<=?" :lng "jolt-l<=" :bd "jbd-le?" :pure? true :foldable? true}
   ">="  {:cmp1? true :arity #(>= % 1) :call "jolt-n>="  :value "jolt-ge" :bool? true
          :dbl "fl>=?" :lng "jolt-l>=" :bd "jbd-ge?" :pure? true :foldable? true}
   "="   {:call "jolt=" :bool? true :arity #(>= % 2)
          :fixed {2 "jolt=2"} :dbl "fl=?" :lng "jolt-l=" :pure? true :foldable? true}
   "=="  {:cmp1? true :call "jolt-num-equiv" :bool? true :fixed {2 "jolt-num-equiv2"}
          :dbl "fl=?" :lng "jolt-l="}
   "not=" {:pure? true}                ; not a native op; pure classifier only
   "inc" {:call "jolt-n-inc" :value "jolt-inc" :arity #(= % 1)
          :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "dec" {:call "jolt-n-dec" :value "jolt-dec" :arity #(= % 1)
          :dbl-contagion? true :num-result? true :num-args? true :pure? true :foldable? true}
   "not" {:call "jolt-not" :value "jolt-not-fn" :arity #(= % 1) :bool? true :pure? true}
   "min" {:call "jolt-n-min" :value "jolt-min"
          :dbl "flmin" :lng "jolt-l-min" :bd "jbd-min"
          :paired? true :arg1-identity? true :num-result? true :num-args? true :pure? true}
   "max" {:call "jolt-n-max" :value "jolt-max"
          :dbl "flmax" :lng "jolt-l-max" :bd "jbd-max"
          :paired? true :arg1-identity? true :num-result? true :num-args? true :pure? true}
   "abs" {:num-result? true :num-args? true :pure? true}  ; a var the runtime defines, not a native op
   ;; clojure.core fns, not native ops
   "+'" {:paired? true}
   "-'" {:paired? true}
   "*'" {:paired? true}
   "bit-and-not" {:paired? true}
   ;; no :bd — there is no jbd-mod. The bigdec kind is only assigned to quot/rem
   ;; (passes.numeric bd-result-kind), so a "jbd-mod" here never reached emission;
   ;; it did reach registry-emitted-names, reserving a name nothing defines and
   ;; arming the pass to emit an unbound identifier the day mod joined that set.
   ;; Bigdec mod goes through the generic jolt-mod, which is already bigdec-aware.
   "mod"   {:call "jolt-mod"  :arity #(= % 2)
            :lng "jolt-l-mod"
            :num-result? true :num-args? true :foldable? true}
   "rem"   {:call "jolt-rem"  :arity #(= % 2)
            :lng "jolt-l-rem"  :bd "jbd-rem"
            :num-result? true :num-args? true :foldable? true}
   "quot"  {:call "jolt-quot" :arity #(= % 2)
            :lng "jolt-l-quot" :bd "jbd-quot"
            :num-result? true :num-args? true :foldable? true}
   ;; The unchecked family lowers to its runtime helpers directly. Before, only a
   ;; proven-:long operand pair reached jolt-uncadd2 (via :lng); every other call
   ;; was var-deref + jolt-invoke + the variadic rest-list fold — 29 ns against
   ;; 3.6 for + on the same operands, and the hinted-Clojure idiom libraries
   ;; write (unchecked-inc on a loop counter, unchecked-add on an accumulator) is
   ;; exactly what paid it. :lng keeps the proven-long path on the same WRAPPING
   ;; helpers (never the raising fx ops); :dbl is the same flonum op as +/-/*:
   ;; unchecked-* wrap only longs and are ordinary arithmetic on a flonum operand,
   ;; so a proven-double pair unboxes too. add/subtract/multiply take exactly two
   ;; args, as on the JVM, where each has a single [x y] arity; (+ a b c) under
   ;; *unchecked-math* becomes nested pairs (jolt.analyzer.interop).
   "unchecked-add"      {:call "jolt-uncadd2" :arity #(= % 2)
                         :lng "jolt-uncadd2" :dbl "fl+"
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-subtract" {:call "jolt-uncsub2" :arity #(= % 2)
                         :lng "jolt-uncsub2" :dbl "fl-"
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-multiply" {:call "jolt-uncmul2" :arity #(= % 2)
                         :lng "jolt-uncmul2" :dbl "fl*"
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-inc"      {:call "jolt-uncinc" :arity #(= % 1)
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-dec"      {:call "jolt-uncdec" :arity #(= % 1)
                         :dbl-contagion? true :num-result? true :num-args? true}
   "unchecked-negate"   {:call "jolt-uncneg" :arity #(= % 1)
                         :dbl-contagion? true :num-result? true :num-args? true}
   ;; The -int family wraps to 32 bits. Fixed arity only, as on the JVM: any
   ;; other arity isn't lowered and raises through the var. The result is always
   ;; an int-range integer, so no :dbl and no contagion.
   "unchecked-add-int"       {:call "jolt-uncaddi2" :arity #(= % 2) :lng "jolt-uncaddi2"
                              :num-result? true}
   "unchecked-subtract-int"  {:call "jolt-uncsubi2" :arity #(= % 2) :lng "jolt-uncsubi2"
                              :num-result? true}
   "unchecked-multiply-int"  {:call "jolt-uncmuli2" :arity #(= % 2) :lng "jolt-uncmuli2"
                              :num-result? true}
   "unchecked-divide-int"    {:call "jolt-uncdivi2" :arity #(= % 2) :lng "jolt-uncdivi2"
                              :num-result? true}
   "unchecked-remainder-int" {:call "jolt-uncremi2" :arity #(= % 2) :lng "jolt-uncremi2"
                              :num-result? true}
   "unchecked-inc-int"       {:call "jolt-uncinci" :arity #(= % 1) :num-result? true}
   "unchecked-dec-int"       {:call "jolt-uncdeci" :arity #(= % 1) :num-result? true}
   "unchecked-negate-int"    {:call "jolt-uncnegi" :arity #(= % 1) :num-result? true}
   ;; Their *unchecked-math* twins: private names the analyzer rewrites an -int
   ;; call to in such a file (jolt.analyzer.interop/unchecked-arith). The ops
   ;; above cast each operand with RT.intCast's range check, as the JVM compiler
   ;; does by default; these wrap each operand to 32 bits instead, as its
   ;; uncheckedIntCast does under *unchecked-math*.
   "__unchecked-add-int"       {:call "jolt-uncaddi2w" :arity #(= % 2) :lng "jolt-uncaddi2w"
                                :num-result? true}
   "__unchecked-subtract-int"  {:call "jolt-uncsubi2w" :arity #(= % 2) :lng "jolt-uncsubi2w"
                                :num-result? true}
   "__unchecked-multiply-int"  {:call "jolt-uncmuli2w" :arity #(= % 2) :lng "jolt-uncmuli2w"
                                :num-result? true}
   "__unchecked-divide-int"    {:call "jolt-uncdivi2w" :arity #(= % 2) :lng "jolt-uncdivi2w"
                                :num-result? true}
   "__unchecked-remainder-int" {:call "jolt-uncremi2w" :arity #(= % 2) :lng "jolt-uncremi2w"
                                :num-result? true}
   "__unchecked-inc-int"       {:call "jolt-uncinciw" :arity #(= % 1) :num-result? true}
   "__unchecked-dec-int"       {:call "jolt-uncdeciw" :arity #(= % 1) :num-result? true}
   "__unchecked-negate-int"    {:call "jolt-uncnegiw" :arity #(= % 1) :num-result? true}
   ;; collections
   "vector"      {:call "jolt-vector" :ret :vec}
   ;; result-shape / type-inference facts (no native call of their own)
   "vec"         {:ret :vec}
   "mapv"        {:ret :vec :hof-pos 0}
   "filterv"     {:ret :vec :hof-pos 0}
   "subvec"      {:ret :vec}
   "str"         {:ret :str :str-prim {2 "jolt-str-cat2" 3 "jolt-str-cat3"}}
   "name"        {:ret :str}
   "pr-str"      {:ret :str}
   "format"      {:ret :str}
   ;; element-returning reads (elem-fns) and nil contracts
   "rand-nth"    {:elem :or-raise :may-nil? true}
   "fnext"       {:elem :or-nil :may-nil? true}
   "second"      {:elem :or-nil :may-nil? true}
   "hash-map"    {:call "jolt-hash-map-fn"}
   "hash-set"    {:call "jolt-hash-set"}
   "conj"        {:call "jolt-conj"    :arity #(>= % 1) :fixed {2 "jolt-conj2"}}
   "get"         {:call "jolt-get"     :arity #(or (= % 2) (= % 3)) :pure? true :may-nil? true}
   ;; Reads a deftype/defrecord's DECLARED slot, bypassing the get path — the
   ;; deftype macro binds each immutable field with it. Not a public name: a
   ;; type declaring clojure.lang.ILookup answers get through its own valAt, and
   ;; a method body reading its own fields through get would re-enter that valAt
   ;; on every entry. Cheaper than get too — straight to the slot, no type
   ;; cascade. (records.ss jrec-field / clojure.core/__deftype-field.)
   "__deftype-field" {:call "jrec-field" :arity #(= % 2) :pure? true}
   ;; The same reads with the field's place in the type, [index field-count], as
   ;; the deftype macro now writes them; the back end open-codes them as the slot
   ;; accessor inside a def (backend_scheme.clj emit-deftype-slot-read), and this
   ;; is the call everywhere else. An immutable field's read is pure; a mutable
   ;; field's live read and the write are not.
   "__deftype-slot" {:call "jrec-slot-read" :arity #(= % 4) :pure? true}
   "__deftype-mutable-slot" {:call "jrec-slot-read" :arity #(= % 4)}
   "__deftype-slot-set!" {:call "jrec-slot-write!" :arity #(= % 5)}
   "nth"         {:call "jolt-nth"     :arity #(or (= % 2) (= % 3))
                  :elem :or-raise :arg0-seqable? true :may-nil? true}
   "count"       {:call "jolt-count"   :arity #(= % 1) :num-result? true
                  :arg0-seqable? true :str-prim {1 "jolt-str-count"}}
   "assoc"       {:call "jolt-assoc"   :arity #(and (>= % 3) (odd? %))
                  :fixed {3 "jolt-assoc3"}}
   "dissoc"      {:call "jolt-dissoc"  :arity #(>= % 1) :fixed {2 "jolt-dissoc2"}}
   "contains?"   {:call "jolt-contains?" :arity #(= % 2) :bool? true}
   ;; :inline-only? — jolt-find2 answers for the native map and hands everything
   ;; else to clojure.core/find-other, so it is only the 2-arity call form; a
   ;; value-position `find` still resolves to the overlay var.
   "find"        {:call "jolt-find2"  :arity #(= % 2) :inline-only? true :may-nil? true}
   ;; The two halves of every `lazy-seq` form (00-syntax.clj): the node over the
   ;; thunk, and the body's answer as a seq. Not public names -- the macro's
   ;; expansion is their only caller -- so nothing rebinds them, and through their
   ;; vars they cost a deref and a generic invoke each, on every element of every
   ;; lazy-seq walk (lazy-bridge.ss).
   "make-lazy-seq" {:call "jolt-make-lazy-seq/once" :arity #(= % 1)}
   "coll->cells"   {:call "jolt-coll->cells" :arity #(= % 1)}
   ;; ...and what a `delay` form makes its value with (30-macros.clj)
   "make-delay"    {:call "jolt-make-delay" :arity #(= % 1)}
   ;; Asked of every element by the lazy-seq fns that keep a chunked source
   ;; chunked (keep, keep-indexed, ...); through the var it cost a deref and a
   ;; generic invoke each time. The overlay's placeholder (21-coll.clj) still binds
   ;; the var until post-prelude.ss re-asserts it.
   "chunked-seq?"  {:call "jolt-chunked-seq?" :arity #(= % 1) :bool? true :pure? true}
   ;; doseq's chunk walk (00-syntax.clj, natives-transduce.ss): its expansion is
   ;; their only caller, so nothing rebinds them, and through their vars each
   ;; step would pay a deref and a generic invoke
   "__chunk-vec"   {:call "doseq-chunk-vec" :arity #(= % 1)}
   "__chunk-start" {:call "doseq-chunk-start" :arity #(= % 1) :num-result? true}
   "__chunk-end"   {:call "doseq-chunk-end" :arity #(= % 1) :num-result? true}
   "__chunk-after" {:call "doseq-chunk-after" :arity #(= % 1)}
   "__chunk-nth"   {:call "doseq-chunk-nth" :arity #(= % 2)}
   ;; case's own: the number a case of int constants looks its value up by
   "__case-int"  {:call "jolt-case-int" :arity #(= % 1)}
   "empty?"      {:call "jolt-empty?"   :arity #(= % 1) :bool? true}
   "peek"        {:call "jolt-peek"    :arity #(= % 1) :elem :or-nil :may-nil? true}
   "pop"         {:call "jolt-pop"     :arity #(= % 1)}
   ;; deref is deliberately NOT here. A lowered op bypasses its var for good, and
   ;; clojure.core/deref is a var libraries rebind: glimmer.ratom replaces it so
   ;; @ tracks a reactive cell that is no atom, and delegates to the captured
   ;; original for everything else — which is what the JVM's plain var call
   ;; lets it do. Lowered, every @ in a built app called jolt-deref past the
   ;; rebind and died with "cannot be cast to java.util.concurrent.Future". The
   ;; atom-first case-lambda in atoms.ss is where @ on an atom is cheap; a built
   ;; app still direct-calls it as an unlinked seed var (host-contract.ss
   ;; seed-callable?, root hoisted at load), so what a site pays here is the
   ;; var-cell deref + invoke of `jolt run` only.
   ;; Java arrays: the hot 1-dim forms lower to the native array-aware ops
   ;; (aget->jolt-aget, alength->jolt-count) and a write helper (aset->jolt-aset3),
   ;; skipping the clojure.core overlay's var-deref + reduce/seq alloc. Multi-dim
   ;; (aget arity >=3 / aset arity >=4) falls back to that overlay (2D corpus test).
   ;; :inline-only? — the :call proc is valid ONLY at the native arity, so it must
   ;; NOT alias the op in value position / at other arities (jolt-aget takes one
   ;; index). Excluded from core-value-procs so those
   ;; uses fall back to the clojure.core overlay var (the multi-dim walker).
   "aget"    {:call "jolt-aget"   :arity #(= % 2) :inline-only? true}
   "aset"    {:call "jolt-aset3"  :arity #(= % 3) :inline-only? true}
   "alength" {:call "jolt-alength" :arity #(= % 1) :num-result? true}
   ;; seq
   "first"   {:call "jolt-first"   :arity #(= % 1) :elem :or-nil :arg0-seqable? true :may-nil? true}
   "rest"    {:call "jolt-rest"    :arity #(= % 1) :arg0-seqable? true}
   "next"    {:call "jolt-next"    :arity #(= % 1) :arg0-seqable? true :may-nil? true}
   "seq"     {:call "jolt-seq"     :arity #(= % 1) :arg0-seqable? true :may-nil? true}
   "cons"    {:call "jolt-cons"    :arity #(= % 2)}
   "list"    {:call "jolt-list"}
   "reverse" {:call "jolt-reverse" :arity #(= % 1)}
   "last"    {:call "jolt-last"    :arity #(= % 1) :elem :or-nil :may-nil? true}
   "map"     {:call "jolt-map"     :arity #(>= % 2) :hof-pos 0}
   "filter"  {:call "jolt-filter"  :arity #(= % 2) :hof-pos 0}
   "remove"  {:call "jolt-remove"  :arity #(= % 2) :hof-pos 0}
   "keep"    {:hof-pos 0}
   "run!"    {:hof-pos 0}
   "mapcat"  {:hof-pos 0}
   "reduce"  {:call "jolt-reduce"  :arity #(or (= % 2) (= % 3))}
   "reduce-kv" {:call "jolt-reduce-kv" :arity #(= % 3)}
   "into"    {:call "jolt-into"    :arity #(= % 2)}
   "concat"  {:call "jolt-concat"}
   "apply"   {:call "jolt-apply"   :arity #(>= % 2)}
   "range"   {:call "jolt-range"   :arity #(and (>= % 0) (<= % 3))}
   "take"    {:call "jolt-take"    :arity #(= % 2)}
   "drop"    {:call "jolt-drop"    :arity #(= % 2)}
   "keys"    {:call "jolt-keys"    :arity #(= % 1)}
   "vals"    {:call "jolt-vals"    :arity #(= % 1)}
   ;; predicates
   "even?"    {:call "jolt-even?"  :arity #(= % 1) :bool? true}
   "odd?"     {:call "jolt-odd?"   :arity #(= % 1) :bool? true}
   "pos?"     {:call "jolt-pos?"   :arity #(= % 1) :bool? true :bd "jbd-pos?" :pure? true}
   "neg?"     {:call "jolt-neg?"   :arity #(= % 1) :bool? true :bd "jbd-neg?" :pure? true}
   "zero?"    {:call "jolt-zero?"  :arity #(= % 1) :bool? true :bd "jbd-zero?" :pure? true}
   "identity" {:call "jolt-identity" :value "jolt-identity-fn" :arity #(= % 1)}
   "nil?"     {:call "jolt-nil?"   :value "jolt-nil?-fn"   :arity #(= % 1) :bool? true :pure? true}
   "some?"    {:call "jolt-some?"  :value "jolt-some?-fn"  :arity #(= % 1) :bool? true :pure? true}
   ;; double? is flonum? (host/chez/predicates.ss). Native, like nil?/some?, because
   ;; the numeric pass narrows a local it tests to :double and runs unsafe fl ops
   ;; on it in the guarded branch (jolt.passes.fold/test-facts): the test
   ;; must be the host predicate, not whatever the var holds.
   "double?"  {:call "jolt-double?" :arity #(= % 1) :bool? true :pure? true}
   ;; the reference inlines identical? (:inline -> Util/identical); a var call
   ;; here cost ~100ns per use in cell-less seed code (true?/false?/boolean?).
   "identical?" {:call "jolt-identical?" :value "jolt-identical?-fn" :arity #(= % 2) :bool? true :pure? true}
   "ex-info"  {:call "jolt-ex-info" :arity #(or (= % 2) (= % 3))}
   ;; bit ops emit a direct call to their helper instead of var-deref + the
   ;; variadic overlay. The helpers coerce through ->int, which rejects a
   ;; non-integer operand with the JVM's IllegalArgumentException; the raw Chez
   ;; bitwise primitives were inlined here instead, and their error escaped with
   ;; no class, so the same call was catchable in value position and not in call
   ;; position. and/or/xor get strict min-2 twins as their VALUE (the 2-arg
   ;; helpers are exactly 2-arg); bit-and-not is left to its overlay: its only
   ;; Scheme impl is 2-arg, so a value-position arity-3 use (via the variadic
   ;; overlay) would mis-emit.
   "bit-and"                 {:call "jolt-bit-and"  :value "jolt-bit-and*" :arity #(= % 2)
                              :paired? true :num-result? true :num-args? true :pure? true :foldable? true}
   "bit-or"                  {:call "jolt-bit-or"   :value "jolt-bit-or*"  :arity #(= % 2)
                              :paired? true :num-result? true :num-args? true :pure? true :foldable? true}
   "bit-xor"                 {:call "jolt-bit-xor"  :value "jolt-bit-xor*" :arity #(= % 2)
                              :paired? true :num-result? true :num-args? true :pure? true :foldable? true}
   "bit-not"                 {:call "jolt-bit-not"  :arity #(= % 1) :num-args? true}
   "bit-shift-left"          {:call "jolt-bit-shift-left"          :arity #(= % 2) :num-args? true}
   "bit-shift-right"         {:call "jolt-bit-shift-right"         :arity #(= % 2) :num-args? true}
   "unsigned-bit-shift-right" {:call "jolt-unsigned-bit-shift-right" :arity #(= % 2)}
   ;; positional protocol-method dispatch (defprotocol-emitted shims) — bind
   ;; directly to the records.ss entry points so a protocol call doesn't
   ;; var-deref. Emitted bare (call name == op name).
   "protocol-dispatch1" {:call "protocol-dispatch1" :arity #(= % 3)}
   "protocol-dispatch2" {:call "protocol-dispatch2" :arity #(= % 4)}
   "protocol-dispatch3" {:call "protocol-dispatch3" :arity #(= % 5)}
   "protocol-dispatch4" {:call "protocol-dispatch4" :arity #(= % 6)}
   "protocol-dispatch5" {:call "protocol-dispatch5" :arity #(= % 7)}})

;; --- derived accessor tables (edit per-op facts above, not here) -------------
(def native-ops
  (into {} (keep (fn [[op spec]] (when (:call spec) [op (:call spec)]))) op-registry))
(def core-value-procs
  (into {} (keep (fn [[op spec]]
                   (when (and (:call spec) (not (:inline-only? spec)))
                     [op (or (:value spec) (:call spec))]))
                 op-registry)))
;; Native-op Scheme procedures that return a genuine Scheme boolean, so an :if
;; test built from them needs no jolt-truthy? wrapper. Covers every proc a :bool?
;; op can emit — its :call name plus each :fixed helper — so jolt=2 is covered.
(def bool-returning-ops
  (into #{}
        (for [[_ spec] op-registry
              :when (:bool? spec)
              proc (cons (:call spec) (vals (:fixed spec)))
              :when proc]
          proc)))
(def op-arity
  (into {} (keep (fn [[op spec]] (when (:arity spec) [op (:arity spec)]))) op-registry))
(def fixed-arity-ops
  (into {} (keep (fn [[op spec]] (when (:fixed spec) [op (:fixed spec)]))) op-registry))
(def dbl-ops
  (into {} (keep (fn [[op spec]] (when (:dbl spec) [op (:dbl spec)]))) op-registry))
(def lng-ops
  (into {} (keep (fn [[op spec]] (when (:lng spec) [op (:lng spec)]))) op-registry))
(def bd-ops
  (into {} (keep (fn [[op spec]] (when (:bd spec) [op (:bd spec)]))) op-registry))

;; jolt's comparison ops are vacuously true at arity 1 and DON'T inspect the arg
;; (< > <= >= ==, marked :cmp1?; = is not one of them); Scheme's < demands a
;; number even at arity 1. They are marked rather than told apart by a missing
;; :arity: each now has one, so (<) reaches the var and its ArityException names
;; clojure.core/< as the reference's does.
(def cmp1-ops
  (into #{} (keep (fn [[_ spec]] (when (:cmp1? spec) (:call spec))))
        op-registry))

;; Every bare Scheme identifier the registry drives the back end to emit — each
;; :call/:dbl/:lng/:value/:bd name plus each :fixed helper and :str-prim proc.
;; The back end unions this with its own closed set of runtime helpers for the
;; local-shadow guard.
(def registry-emitted-names
  (into #{}
        (comp (mapcat (fn [[_ spec]]
                        (keep identity
                              (concat [(:call spec) (:dbl spec) (:lng spec)
                                       (:value spec) (:bd spec)]
                                      (vals (:fixed spec))
                                      (vals (:str-prim spec))))))
              (remove nil?))
        op-registry))

;; --- classifier op-name sets (each replaces a hand-list in a pass) -----------
(defn- keys-with [flag] (into #{} (keep (fn [[op spec]] (when (flag spec) op))) op-registry))

;; types/dbl-arith-ops: arithmetic ops that yield a flonum under double contagion.
(def dbl-arith-ops (keys-with :dbl-contagion?))
;; lattice/num-ret-fns: ops whose result is provably a number — at arity 2 and up
;; for the arg1-identity ops below.
(def num-result-ops (keys-with :num-result?))
;; Ops whose 1-arg call answers its argument unchanged, number or not, as the
;; JVM's do: (+ nil) and (* nil) are nil, (min "s") is "s". So at arity 1 the
;; result has the argument's type (not :num), and a non-number argument is no
;; error for the checker. Found by the return-type gate (test/chez/rettype-test.ss).
(def arg1-identity-ops (keys-with :arg1-identity?))
;; check/num-ops: ops that require every argument to be a number.
(def num-arg-ops (keys-with :num-args?))
;; inline/pure-fns: pure AND total ops (a fold may duplicate or discard them).
(def pure-ops (keys-with :pure?))
;; fold/foldable's key set: seed-tier pure numeric fns that constant-fold.
(def foldable-ops (keys-with :foldable?))
;; result type categories (lattice/vector-ret-fns, str-ret-fns)
(def vector-ret-fns
  (into #{} (keep (fn [[op spec]] (when (= :vec (:ret spec)) op)) op-registry)))
(def str-ret-fns
  (into #{} (keep (fn [[op spec]] (when (= :str (:ret spec)) op)) op-registry)))
;; Namespace-qualified library result rows. clojure.string transforms other than
;; join nil-pun like core replace, so they have no row.
(def library-ret-registry
  {["clojure.string" "join"] {:ret :str}})
(def string-ns-ret-fns
  (into #{}
        (keep (fn [[[ns op] spec]]
                (when (and (= ns "clojure.string") (= :str (:ret spec))) op)))
        library-ret-registry))
;; an element of arg 0 (types/elem-fns), and those answering nil for no element
;; (types/elem-or-nil-fns)
(defn- keys-where [k v] (into #{} (keep (fn [[op spec]] (when (= v (get spec k)) op))) op-registry))
(def elem-fns (keys-where :elem :or-raise))
(def elem-or-nil-fns (keys-where :elem :or-nil))
;; HOF element-seeding positions (types/hof-table)
(def hof-table
  (into {} (keep (fn [[op spec]]
                   (when (contains? spec :hof-pos)
                     [op {:epos (get spec :hof-pos)}]))
                 op-registry)))
;; success-type error domain arg 0 (types.check/seq-ops)
(def seq-ops (keys-with :arg0-seqable?))
;; nil-result contracts (nil may flow out of these)
(def may-nil-ops (keys-with :may-nil?))

;; Interop method result rows (types/lattice/interop-ret-type), keyed by the
;; proven receiver type and method name.
(def interop-ret-registry
  {[:str "length"] {:ret :num} [:str "indexOf"] {:ret :num}
   [:str "lastIndexOf"] {:ret :num} [:str "hashCode"] {:ret :num}
   [:str "compareTo"] {:ret :num} [:str "compareToIgnoreCase"] {:ret :num}
   [:str "codePointAt"] {:ret :num} [:str "toString"] {:ret :str}
   [:str "substring"] {:ret :str} [:str "subSequence"] {:ret :str}
   [:str "concat"] {:ret :str} [:str "toUpperCase"] {:ret :str}
   [:str "toLowerCase"] {:ret :str} [:str "trim"] {:ret :str}
   [:str "strip"] {:ret :str} [:str "stripLeading"] {:ret :str}
   [:str "stripTrailing"] {:ret :str} [:str "replace"] {:ret :str}
   [:str "replaceAll"] {:ret :str} [:str "replaceFirst"] {:ret :str}
   [:str "repeat"] {:ret :str} [:str "intern"] {:ret :str}
   [:str "getName"] {:ret :str} [:str "getCanonicalName"] {:ret :str}
   [:str "getSimpleName"] {:ret :str} [:str "getMessage"] {:ret :str}
   [:str "getLocalizedMessage"] {:ret :str}
   [:kw "getName"] {:ret :str} [:kw "toString"] {:ret :str}
   [:kw "hashCode"] {:ret :num}
   [:sb "toString"] {:ret :str} [:sb "length"] {:ret :num}})
(defn- interop-method-rets [receiver]
  (into {}
        (keep (fn [[[r method] spec]]
                (when (= receiver r) [method (:ret spec)])))
        interop-ret-registry))
(def str-method-ret (interop-method-rets :str))
(def kw-method-ret (interop-method-rets :kw))
(def sb-method-ret (interop-method-rets :sb))

(defn- fact-row-label [op]
  (if (vector? op) (str (nth op 0) "/" (nth op 1)) (str op)))

(defn- str-prim-problems []
  (concat
    (for [[op spec] op-registry
          proc (vals (:str-prim spec))
          :when (not (contains? registry-emitted-names proc))]
      (str op ": str-prim proc missing from registry-emitted-names: " proc))
    (for [[op spec] op-registry
          arity (keys (:str-prim spec))
          :when (not (and (integer? arity) (pos? arity)))]
      (str op ": :str-prim arity must be a positive integer: " arity))))

(defn- ret-category-problems []
  (for [[op spec] (concat op-registry library-ret-registry interop-ret-registry)
        :when (and (:ret spec) (not (contains? #{:str :vec :num} (:ret spec))))]
    (str (fact-row-label op) ": unsupported :ret category " (:ret spec))))

(defn- nil-contract-problems []
  (for [op (concat (into #{} (concat vector-ret-fns str-ret-fns))
                   (remove (fn [op] (contains? arg1-identity-ops op)) num-result-ops))
        :when (contains? may-nil-ops op)]
    (str op ": both a non-nil result table and :may-nil?")))

(defn- row-shape-problems []
  (concat
    (for [[op spec] op-registry
          :when (and (contains? spec :hof-pos)
                     (not (and (integer? (:hof-pos spec)) (>= (:hof-pos spec) 0))))]
      (str op ": bad :hof-pos"))
    (for [[op spec] op-registry
          :when (and (contains? spec :elem)
                     (not (contains? #{:or-raise :or-nil} (:elem spec))))]
      (str op ": :elem must be :or-raise or :or-nil"))))

(defn verify-op-facts
  "Check the registry rows and derived tables for internal contradictions.
  Returns a vector of problem strings (empty when consistent)."
  []
  (into [] (concat (str-prim-problems) (ret-category-problems)
                   (nil-contract-problems) (row-shape-problems))))

;; --- the current compilation unit ------------------------------------------
;; A pointer to the unit the back end is emitting with, held in this leaf so both
;; the back end and the passes (jolt.passes.inline, which the back end can't
;; require without a cycle) reach the same emit-session state (the mode flags,
;; record-ctor shapes, gensym counter, cache cells — all fields on the unit). Read
;; in VALUE position only (@op-registry/current-unit-box, or as a reset! arg): a
;; 0-arg qualified CALL to a fn here would be misread by the mint analyzer as a
;; Class/staticField access, so this stays a bare atom, not an accessor fn.
(def current-unit-box (atom nil))

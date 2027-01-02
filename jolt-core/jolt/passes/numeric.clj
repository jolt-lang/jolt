(ns jolt.passes.numeric
  "Hint-directed numeric specialization. A local forward type-flow that seeds
  local kinds from `^double`/`^long` fn-param hints and float literals, propagates
  them through let inits, arithmetic results, if/do, loops and tries, and tags an
  arithmetic `:invoke` node with `:num-kind :double` or `:long` when every operand is
  that kind (an integer literal is a wildcard, valid in either). The back end then
  emits Chez `fl*`/`fx*` ops instead of generic arithmetic.

  Soundness: `:long` is seeded from an explicit `^long` hint, OR — matching JVM loop
  semantics — from an integer-literal loop init that fits Chez's fixnum range, so a
  literal-init loop var is a primitive long whose fx/jolt-l ops raise on overflow
  rather than promoting to bignum (jolt previously promoted here, a divergence; this
  closes it modulo the documented 61-bit vs 64-bit width). Integer code outside a
  typed loop keeps jolt's arbitrary-precision numbers. `:double` is seeded from
  `^double` hints and float literals; flonum arithmetic is always flonum, so this
  matches the generic result. A `^long`/`fixnum-literal` seed is a promise the value
  is a fixnum: `fx+` raises on overflow rather than promoting, exactly as a JVM
  primitive long is fixed-width. A `:long` operand at a `:double`-specialized site is
  widened via `fixnum->flonum` (== JVM long->double widening), so mixed long×double
  contagion is value-neutral.

  Runs in every build and at `-e`/repl, but not the seed mint (which compiles with
  the passes off), so it stays out of the self-host fixpoint and benefits open and
  closed builds alike."
  (:require [jolt.host :refer [var-redefined?]]
            [jolt.ir :refer [map-ir-children reduce-ir-children once-captures thread-bindings coerce-node assoc-ir]]
            [jolt.passes.fold :refer [const-fold]]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.outcomes :refer [bind unbind branches spread native-only]]
            [jolt.passes.loop-vars :refer [settle]]))

;; java.lang.Math members that ALWAYS return a double on the JVM and have a native
;; Chez flonum op. When every operand is a proven flonum, the Math call lowers to
;; the flonum op (the back end reads :fl-op) instead of the generic string-keyed
;; host-static dispatch — and, crucially, the result types :double so it doesn't
;; break flonum contagion in the surrounding arithmetic. abs/floor/ceil are
;; double-in→double-out here because the branch only fires on a proven-double
;; operand.
;;
;; As [op arity], the arity being the JVM method's, as math-lng-ops below does. A
;; call at any other arity is not this method, so it keeps host-static-call and
;; its "No matching method" miss: without the arity, (Math/floor 4.5 1) lowered
;; to (flfloor 4.5 1.0) and failed Chez's compile-time arity check instead. (Chez
;; flatan and fllog take a second argument; Math/atan and Math/log do not.)
;; pow is jolt-fl-pow (host/chez/seq.ss), flexpt behind the two special cases
;; where Java's pow and C's disagree.
(def ^:private math-fl-ops
  {"sqrt" ["flsqrt" 1] "sin" ["flsin" 1] "cos" ["flcos" 1] "tan" ["fltan" 1]
   "asin" ["flasin" 1] "acos" ["flacos" 1] "atan" ["flatan" 1] "atan2" ["flatan" 2]
   "exp" ["flexp" 1] "log" ["fllog" 1] "floor" ["flfloor" 1] "ceil" ["flceiling" 1]
   "pow" ["jolt-fl-pow" 2] "abs" ["flabs" 1]})

;; A host call the JVM compiler types as a primitive double or float (the
;; analyzer's :jvm-prim-ret, read from the runtime's signature table: Math/sqrt
;; of anything, Math/ulp of a double, Double/parseDouble, (Math/random), a
;; (.doubleValue ^Long x)) is still that on the JVM when the branches below
;; cannot lower it, so it types that kind and (/ (Math/sqrt 4) 0) is the double
;; division, ##Inf (#2044). The host call answers it, so the type is a claim
;; about the shims: :num-ret-guard has the back end check it (a stray exact
;; answer widens as the JVM's double would), and make rettype checks the Math
;; shims answer a flonum.
(defn- jvm-prim-ret-kind [node1]
  (let [k (get node1 :jvm-prim-ret)]
    (when k [k (assoc node1 :num-ret-guard k)])))

;; java.lang.Math members that are integer-in/integer-out on the JVM, as
;; [op arity] over the jolt-l-* fixnum macros (host/chez/seq.ss). Without this a
;; Math call on a proven :long took host-static-call — a string-keyed method
;; lookup per invocation — where the flonum side had been lowering to a native op
;; all along.
;;
;; The jolt-l-* helpers, not bare fx ops: a :long is promised to be within the
;; 64-bit range, which is WIDER than Chez's 61-bit fixnum, so a bare fxmin would
;; crash on a legitimate :long. Each one tests its operands and falls back to the
;; generic op, exactly as the arithmetic path does. floorMod is jolt-l-floor-mod —
;; Scheme's modulo, with Java's "/ by zero" — and floorDiv gets jolt-floor-quotient, since
;; the quot above truncates toward zero where floorDiv floors.
;;
;; Only members the Math shim (host/chez/java/host-static-methods.ss) actually
;; carries. A member absent there must stay absent here too, or a type hint would
;; decide whether the call RESOLVES at all: Math/addExact is not shimmed, so
;; (Math/addExact 2 3) raises IllegalArgumentException — and lowering a hinted
;; (Math/addExact ^long a ^long b) to jolt-l+ would make the same call succeed
;; because a parameter carried a tag. Adding the Exact family is a shim change, not
;; an optimization; see the follow-up bead.
(def ^:private math-lng-ops
  {"abs" ["jolt-l-abs" 1]
   "min" ["jolt-l-min" 2] "max" ["jolt-l-max" 2]
   "floorDiv" ["jolt-floor-quotient" 2] "floorMod" ["jolt-l-floor-mod" 2]})

;; Interop methods that answer a Chez FIXNUM when the receiver is proven (the
;; :target-type stamp jolt.passes.types/the analyzer puts on a :host-call). Both
;; the direct emit (string-direct-emit) and the generic jolt-string-method arm
;; return a fixnum for these — string-length, str-index-of-any, java-string-hash
;; (which is jolt-s32-narrowed), jolt-str-compare's -1/0/1, char->integer — so a
;; :long kind lets the surrounding arithmetic take the fx path.
;;
;; A method whose answer is NOT a fixnum is absent, and so is every method on an
;; unproven receiver: a `.length` on a record is a protocol method that can answer
;; anything. A LYING hint (a non-string at runtime) reaches record-method-dispatch
;; and its result meets an fx op, which is the same contract a wrong ^String hint
;; already has at the accessor.
(def ^:private str-fx-methods
  #{"length" "indexOf" "lastIndexOf" "hashCode" "compareTo" "compareToIgnoreCase"
    "codePointAt"})
(defn- interop-fx-kind [tt m]
  (when (or (and (= :str tt) (contains? str-fx-methods m))
            (and (= :kw tt) (= "hashCode" m)))
    :long))

;; The array hints. Every aget/aset/alength/aclone through one is lowered to a
;; helper (or an inline flvector access) that makes the hint's cast where the
;; body uses the array, as the JVM's checkcast does (host/chez/java/
;; array-hints.ss): the lowered node carries the hint as :akind, and the back
;; end hands it to the helper. :doubles/:floats read and write their flvector
;; unboxed AND typed (:fl-aget/:fl-aset); the rest read through jolt-vaget and
;; write through jolt-vaset, except :bytes, whose store narrows to signed 8 bits
;; and answers what it stored (jolt-baset).
(def ^:private fl-akinds #{:doubles :floats})
(def ^:private boxed-akinds #{:longs :ints :bytes :objects :chars :shorts :booleans})
(def ^:private all-akinds (into fl-akinds boxed-akinds))
(def ^:private integer-akinds #{:longs :ints :shorts :bytes})
;; The array a core constructor answers is that kind of array, hint or not:
;; (let [a (double-array n)] (aget a i)) read through jolt-nth / jolt-aset3 and
;; generic arithmetic, 30 ns an access where ^doubles a costs 2. The kind is what
;; a ^doubles/^longs/... hint would give the local, so every array path below
;; applies; arities are the constructors' own (size, or size/init or a coll).
(def ^:private array-ctor-kinds
  {"double-array" [:doubles #{1 2}] "float-array" [:floats #{1 2}]
   "long-array" [:longs #{1 2}] "int-array" [:ints #{1 2}]
   "byte-array" [:bytes #{1 2}] "short-array" [:shorts #{1 2}] "char-array" [:chars #{1 2}]
   "boolean-array" [:booleans #{1 2}] "object-array" [:objects #{1}]})

;; --- operand classification -------------------------------------------------
(defn- int-lit? [n]
  (and (= :const (get n :op))
       (let [v (get n :val)] (and (number? v) (integer? v)))))
(defn- float-lit? [n]
  (and (= :const (get n :op))
       (let [v (get n :val)] (and (number? v) (float? v)))))

;; Chez's signed 61-bit fixnum range on a 64-bit host is asymmetric: [-2^60, 2^60-1]
;; (most-positive-fixnum = 2^60-1, most-negative-fixnum = -2^60). An integer literal
;; within it is a real fixnum, so a literal-init loop var seeded :long needs no entry
;; coercion (the literal IS a fixnum by this check). jolt targets Chez exclusively and
;; the width is fixed (see host/chez/hasheq.ss), so the bound is a compile-time const.
(def ^:private fixnum-max (dec (bit-shift-left 1 60)))
;; -(inc fixnum-max) = -2^60 — the true minimum. (NB: (- fixnum-max (inc fixnum-max))
;; is -1, which silently keeps every negative literal below -1 generic.)
(def ^:private fixnum-min (- (inc fixnum-max)))
(defn- fixnum-lit? [v] (and (integer? v) (<= fixnum-min v fixnum-max)))

;; A bigdec (1.5M) LITERAL operand — its node op, not a let-bound copy of one.
(defn- bigdec-lit? [n] (= :bigdec (get n :op)))
;; A bigdec literal promoted to a flonum const for double contagion: (+ 1.5M 2.0)
;; => 3.5 Double, the bigdec contributing its double value (BigDecimal.doubleValue).
;; The source is the bare numeric text (M stripped at read); double-rounding the
;; parsed value yields the nearest double — identical to the JVM conversion.
(defn- bigdec-lit->flonum [n] {:op :const :val (double (read-string (get n :source)))})

;; result kind of a double-specialized op at this name/arity, or nil if N/A.
;; arithmetic -> :double; comparison -> :bool (operands specialized, result not numeric).
;; Every op name dbl-spec / lng-spec returns non-nil for must have a Chez op in
;; jolt.backend-scheme/dbl-ops resp. lng-ops, or emit-numeric splices a nil op.
(defn- dbl-spec [nm n]
  (cond
    (and (>= n 1) (contains? #{"+" "-" "*" "min" "max"} nm)) :double
    (and (= n 2) (contains? #{"unchecked-add" "unchecked-subtract" "unchecked-multiply"} nm)) :double
    ;; Not unary /: Clojure inlines / only at two or more operands, so (/ x) is a
    ;; call through the Object path, which raises on a zero divisor even for 0.0.
    (and (>= n 2) (= "/" nm)) :double
    (and (= n 1) (contains? #{"inc" "dec" "unchecked-inc" "unchecked-dec" "unchecked-negate"} nm)) :double
    (and (>= n 2) (contains? #{"<" ">" "<=" ">=" "=" "=="} nm)) :bool
    :else nil))

;; result kind of a long-specialized op, or nil. `/` is absent on purpose:
;; (/ long long) is a Ratio in Clojure, not a long. unchecked-* join the fast path
;; (they aren't native ops otherwise).
(defn- lng-spec [nm n]
  (cond
    (and (>= n 1) (contains? #{"+" "-" "*" "min" "max"} nm)) :long
    (and (= n 2) (contains? #{"unchecked-add" "unchecked-subtract" "unchecked-multiply"} nm)) :long
    (and (= n 1) (contains? #{"inc" "dec" "unchecked-inc" "unchecked-dec" "unchecked-negate"} nm)) :long
    (and (= n 2) (contains? #{"quot" "rem" "mod"} nm)) :long
    ;; the -int family: an int-range integer for any operands
    (and (= n 2) (contains? #{"unchecked-add-int" "unchecked-subtract-int" "unchecked-multiply-int"
                              "unchecked-divide-int" "unchecked-remainder-int"
                              "__unchecked-add-int" "__unchecked-subtract-int" "__unchecked-multiply-int"
                              "__unchecked-divide-int" "__unchecked-remainder-int"} nm)) :long
    (and (= n 1) (contains? #{"unchecked-inc-int" "unchecked-dec-int" "unchecked-negate-int"
                              "__unchecked-inc-int" "__unchecked-dec-int" "__unchecked-negate-int"} nm)) :long
    (and (>= n 2) (contains? #{"<" ">" "<=" ">=" "=" "=="} nm)) :bool
    :else nil))

;; result kind of a bigdec-specialized op, or nil. Arithmetic / quot / rem yield a
;; bigdec; the comparisons and zero?/pos?/neg? yield a bool. `=` is left to the
;; generic jolt= (already bigdec-aware), and `/` can throw (non-terminating) but is
;; still a bigdec op. Each non-nil name must have an entry in backend bd-ops.
(defn- bd-spec [nm n]
  (cond
    (and (>= n 1) (contains? #{"+" "-" "*" "/" "min" "max"} nm)) :bigdec
    (and (= n 2) (contains? #{"quot" "rem"} nm)) :bigdec
    (and (= n 1) (contains? #{"zero?" "pos?" "neg?"} nm)) :bool
    (and (>= n 2) (contains? #{"<" ">" "<=" ">="} nm)) :bool
    :else nil))

;; A non-numeric result (a comparison) doesn't propagate a numeric kind.
(defn- propagate [spec] (if (= spec :bool) nil spec))

(declare an mark-boxed rebind-boxed boxed-operand? jvm-long-expr? rebind-jvm-long)

;; --- joining kinds --------------------------------------------------------------
;; What an `if`, a loop or a try answers has the kind its ways out share. Some kinds
;; exist only there, and no local ever has one (bind-fact):
;;   :lit        an integer literal. Beside a :long it is one, as (if c 0 (inc n)) is
;;               to the JVM; by itself it stays a generic integer.
;;   :throw      no value: the expression ends in a throw. It leaves the kind of an
;;               `if` to the other arm, but the JVM gives such an `if` no type, so what
;;               the other arm answers is held in a box.
;;   :recur      no value either, and the `if` keeps the primitive type of the other arm.
;;   :case-throw a throw that is an arm of a case, which has no part in the case's type.
;;               A case of nothing else has none (an-let).
(defn- no-value? [k] (or (= k :throw) (= k :recur) (= k :case-throw)))
(defn- flonum-or-nil? [k] (or (= k :double) (= k :double?)))
(defn- join-kind [a b]
  (cond (= a b) a
        (no-value? a) (if (no-value? b) (if (or (= a :throw) (= b :throw)) :throw :case-throw) b)
        (no-value? b) a
        (and (contains? #{:lit :long} a) (contains? #{:lit :long} b)) :long
        (and (flonum-or-nil? a) (flonum-or-nil? b)) :double?
        :else nil))

;; What a local holds: [kind boxed? jvm-long? proven-arr?], the middle two being what
;; the JVM makes of it (boxed-result?, jvm-long-expr?), and the last whether an array
;; kind is runtime-proven non-nil (from an array ctor, not a source hint).
(defn- boxed-local? [tenv nm] (contains? (or (get tenv :boxed-locals) #{}) nm))
(defn- jvm-long-local? [tenv nm] (contains? (or (get tenv :jvm-long-locals) #{}) nm))
(defn- proven-arr-local? [tenv nm] (contains? (or (get tenv :proven-arrs) #{}) nm))
(defn- proven-arr-expr? [n tenv]
  (or (true? (get n :proven-arr))
      (case (get n :op)
        :local (proven-arr-local? tenv (get n :name))
        :do (proven-arr-expr? (get n :ret) tenv)
        (:let :let-values) (proven-arr-expr? (get n :body) tenv)
        false)))
(defn- fact-of [[k n] tenv]
  [k (boolean (boxed-operand? n)) (jvm-long-expr? n tenv) (boolean (proven-arr-expr? n tenv))])
(defn- join-fact [[ka boxeda longa pa] [kb boxedb longb pb]]
  [(join-kind ka kb) (or boxeda boxedb) (and longa longb)
   (cond (no-value? ka) pb (no-value? kb) pa :else (and pa pb))])
(defn- rebind-proven-arr [tenv nm proven?]
  (let [s (or (get tenv :proven-arrs) #{})]
    (assoc tenv :proven-arrs (if proven? (conj s nm) (disj s nm)))))
(defn- bind-fact [tenv nm [k boxed? long? proven?]]
  (-> (assoc tenv nm (when-not (or (= k :lit) (no-value? k)) k))
      (rebind-boxed nm boxed?)
      (rebind-jvm-long nm long?)
      (rebind-proven-arr nm proven?)))

;; [then-tenv else-tenv] for an `if` on TEST: TENV with what each outcome proves of a
;; local (case-based narrowing; jolt.passes.outcomes). (double? x) makes an untyped
;; local a flonum, so its arithmetic takes the fl ops. A :double? local holds a flonum
;; or nil (a read :num-nilable marks), so any outcome nil cannot give makes it one:
;; (if x ..), some?, the else of nil?. Until then it is no operand of a known kind. A
;; narrowed local is boxed: the JVM holds an Object there, so a cast over it answers what
;; a boxed Double's does, and division by zero raises. An fl op takes its operands
;; unchecked, so native ops alone are believed (outcomes native-only): what another
;; test proves in a linked build, inference marks where the local is read (an-local).
(def ^:private double-kind (k/mask :double))
(defn- branch-envs [test tenv]
  (mapv (fn [facts]
          (reduce-kv (fn [te nm {:keys [kinds]}]
                       (if (case (get te nm)
                             nil (= kinds double-kind)
                             :double? (not (k/overlap? kinds k/nil-kind))
                             false)
                         (mark-boxed (assoc te nm :double) nm true)
                         te))
                     tenv (spread tenv facts)))
        (branches tenv test)))

;; A let's bindings analyzed in its scope order (jolt.ir/thread-bindings): each
;; name gets its init's fact, once HOLD has had a look at the analyzed init. A letfn
;; sibling is bound with no kind before any init is seen. A ^doubles/… let binding's
;; init is a :coerce of the array kind, which answers that kind like any coerce.
;; Answers [tenv' bindings' facts].
(defn- let-scope
  ([node tenv] (let-scope node tenv identity))
  ([node tenv hold]
   (let [[scope binds facts]
         (thread-bindings node tenv identity
                          (fn [te nm _ [fact init]] (bind (bind-fact te nm fact) nm init))
                          (fn [te init] (let [r (hold (an init te))] [(nth r 1) [(fact-of r te) init]])))]
     [scope binds (mapv first facts)])))

;; Seed a fn arity's local env from its numeric param hints; an unhinted param
;; shadows any same-named outer local to nil.
;; A cast answers differently on a double the JVM holds primitive and one it holds
;; boxed (converters.ss), and this pass can prove a double the JVM never unboxes: a
;; param typed by the whole-program seeds (:wp-seeded), an untyped param after a
;; splice (:boxed-param on the substituted node), what an `if` with an arm that
;; throws answers, or a loop or a try, which it compiles as a call of a fn. Such a
;; value keeps the window's fast path, where the two agree, and the boxed cast outside
;; it. Division differs too: / of two boxed operands raises on a zero divisor, 0.0
;; included (:div-boxed), and quot and rem over a boxed long raise "Divide by zero"
;; rather than Java's own "/ by zero". :boxed-locals, in tenv beside the local kinds,
;; is the set of names holding one; `an` marks every numeric node whose value the JVM
;; holds boxed :boxed-num, afresh each time, and boxed-operand? reads an annotated node.
;; A literal or a long one of the passes widened beside a double (:dbl-widened)
;; is no primitive double either: (/ 3 (:x r)) is divide(long, Object).
(defn- flonum-class? [c] (or (= c :double) (= c :float)))
(defn- boxed-operand? [n]
  (or (get n :boxed-param) (get n :boxed-num) (get n :dbl-widened)))
(defn- boxed-result? [n tenv]
  (or (get n :boxed-param)
      (case (get n :op)
        ;; every primitive use of a ^double- or ^long-hinted local unboxes it (dcast-use?)
        :local (and (not (get n :dcast)) (boxed-local? tenv (get n :name)))
        ;; a keyword read of a proven-flonum field answers an Object on the JVM,
        ;; and so does a call of a fn that declares no return, whatever inference
        ;; proved of it, and arithmetic with no primitive operand
        :invoke (or (and (= :double (get n :num-read))
                         (not (flonum-class? (get (get n :fn) :num-ret))))
                    (get n :boxed-arith))
        :if (or (boxed-operand? (get n :then)) (boxed-operand? (get n :else)))
        :do (boxed-operand? (get n :ret))
        (:let :let-values) (boxed-operand? (get n :body))
        false)))

(defn- mark-boxed [tenv nm boxed?]
  (let [s (or (get tenv :boxed-locals) #{})]
    (assoc tenv :boxed-locals (if boxed? (conj s nm) (disj s nm)))))
;; Every binding site comes through here, so a new binding of the name forgets what
;; was known of an outer one: that it was a JVM primitive long, and what a test of it
;; says. let-scope then records what it learns of this one.
(defn- rebind-boxed [tenv nm boxed?]
  (let [j (get tenv :jvm-long-locals)
        p (get tenv :proven-arrs)]
    (cond-> (mark-boxed (unbind tenv [nm]) nm boxed?)
      (and j (contains? j nm)) (assoc :jvm-long-locals (disj j nm))
      (and p (contains? p nm)) (assoc :proven-arrs (disj p nm)))))

;; --- what the JVM compiler types as a primitive long ---------------------------
;; quot and rem raise "/ by zero" when the JVM compiled them to its (long, long)
;; overload, Java's own / and %, and "Divide by zero" through the Object one. The
;; JVM picks by the static type of each operand, which is wider than what :long
;; proves here: a let-bound literal, (count xs), a cast, an int-returning interop
;; call and arithmetic over those are all primitive there. Tracking that as :long
;; would change the arithmetic (a :long overflows where jolt's integers promote),
;; so it is a fact of its own, :jvm-long-locals in tenv, and it only picks which
;; message the division raises: such a quot/rem keeps the generic op behind a
;; zero test (jolt-pquot/jolt-prem). A wrong answer here can only cost a message.
(defn- rebind-jvm-long [tenv nm long?]
  (let [j (or (get tenv :jvm-long-locals) #{})]
    (assoc tenv :jvm-long-locals (if long? (conj j nm) (disj j nm)))))

(def ^:private jvm-long-casts
  #{"jolt-long-cast" "jolt-int-cast" "jolt-short-cast" "jolt-byte-cast"
    "jolt-unchecked-long" "jolt-unchecked-int"})
;; clojure.core fns the JVM inlines to a primitive long when every argument is one
(def ^:private jvm-long-ops
  #{"inc" "dec" "+" "-" "*" "min" "max" "quot" "rem" "bit-and" "bit-or" "bit-xor"
    "bit-not" "bit-shift-left" "bit-shift-right" "unsigned-bit-shift-right"
    "unchecked-inc" "unchecked-dec" "unchecked-negate" "unchecked-add"
    "unchecked-subtract" "unchecked-multiply" "unchecked-inc-int" "unchecked-dec-int"
    "unchecked-negate-int" "unchecked-add-int" "unchecked-subtract-int"
    "unchecked-multiply-int" "unchecked-divide-int" "unchecked-remainder-int"})
(def ^:private long-range-max 9223372036854775807)
(def ^:private long-range-min -9223372036854775808)

(declare jvm-long-expr?)

;; Math members and parse methods that answer a primitive long or int
(defn- jvm-long-static? [fnode args tenv]
  (let [c (get fnode :class) m (get fnode :member)]
    (or (and (contains? #{"Long" "java.lang.Long"} c) (= m "parseLong"))
        (and (contains? #{"Integer" "java.lang.Integer"} c) (= m "parseInt"))
        (and (contains? #{"Math" "java.lang.Math"} c)
             (or (= m "round")
                 (and (contains? #{"abs" "min" "max" "floorDiv" "floorMod"} m)
                      (seq args) (every? (fn [a] (jvm-long-expr? a tenv)) args)))))))

;; clojure.core calls the JVM compiles to a primitive long or int
(defn- jvm-long-core? [nm args tenv]
  (let [n (count args)]
    (or (and (contains? #{"count" "alength"} nm) (= n 1))
        (and (contains? jvm-long-ops nm) (pos? n)
             (every? (fn [a] (jvm-long-expr? a tenv)) args)))))

(defn- jvm-long-invoke? [node tenv]
  (let [fnode (get node :fn) args (get node :args)]
    (or (= :long (get node :num-kind))
        (some? (get node :lng-op))
        (some? (get node :v-alength))
        ;; an element read from or stored to an array of integers
        (and (or (get node :v-aget) (get node :v-aset) (get node :b-aset))
             (contains? integer-akinds (get node :akind)))
        (= :long (get fnode :num-ret))
        (true? (get fnode :jvm-long-ret))
        (true? (get node :jvm-long-call))
        (and (= :var (get fnode :op)) (= "clojure.core" (get fnode :ns))
             (jvm-long-core? (get fnode :name) args tenv))
        (and (= :host-static (get fnode :op)) (jvm-long-static? fnode args tenv)))))

(defn- jvm-long-const? [node]
  (let [v (get node :val)]
    (and (number? v) (integer? v) (<= long-range-min v long-range-max))))

(defn- jvm-long-expr?
  "Whether the JVM compiler would type the (annotated) node a primitive long or int."
  [node tenv]
  (cond
    ;; a spliced call of a ^long var (inline.clj long-splice) whatever its body
    (get node :jvm-long-splice) true
    (or (get node :boxed-num) (get node :boxed-param)) false
    :else
    (case (get node :op)
      :const (jvm-long-const? node)
      :local (let [nm (get node :name)]
               (or (= :long (get tenv nm)) (jvm-long-local? tenv nm)))
      ;; a ^long RETURN coercion (an inlined fn's body, ir/coerce-node with no
      ;; cast-fn) answers a primitive long too
      :coerce (let [cf (get node :cast-fn)]
                (or (contains? jvm-long-casts cf)
                    (and (nil? cf) (= :long (get node :kind)))))
      :if (and (jvm-long-expr? (get node :then) tenv) (jvm-long-expr? (get node :else) tenv))
      ;; left out of the type of the case it is an arm of
      :throw (true? (get node :case-arm))
      :do (jvm-long-expr? (get node :ret) tenv)
      ;; a spliced call is a :let around its body (inline.clj splice-call,
      ;; guarded-splice); its binders shadow whatever the env knew of their names
      :let (jvm-long-expr? (get node :body)
                           (reduce (fn [e b]
                                     (let [nm (nth b 0)]
                                       (assoc (assoc e nm nil) :jvm-long-locals
                                              (disj (or (get e :jvm-long-locals) #{}) nm))))
                                   tenv (get node :bindings)))
      :host-call (or (true? (get node :jvm-long-call))
                     (= :long (interop-fx-kind (get node :target-type) (get node :method))))
      :invoke (jvm-long-invoke? node tenv)
      false)))

(defn- arity-env [tenv a]
  (let [nh (into {} (get a :nhints))
        ah (into {} (get a :ahints))
        seeded (or (get a :wp-seeded) #{})
        pe (reduce (fn [e p] (rebind-boxed (assoc e p (or (get nh p) (get ah p))) p (contains? seeded p)))
                   tenv (get a :params))]
    (if (get a :rest) (assoc (rebind-boxed pe (get a :rest) false) (get a :rest) nil) pe)))

;; An operand that is a proven :long or a fixnum-range integer literal: what the
;; fx arms (and an inline flvector index) accept. r is an [kind node] pair.
(defn- fixnum-operand? [r]
  (let [nd (nth r 1)]
    (or (= :long (nth r 0))
        (and (int-lit? nd) (fixnum-lit? (get nd :val))))))

;; java.lang.Math over proven flonum operands -> native Chez flonum op, result
;; typed :double (so it doesn't de-opt the surrounding arithmetic). Requires at
;; least one genuine :double operand (so (Math/abs 5) keeps its int result) and
;; every other operand a :double, a :long (widened to flonum — JVM widens a long
;; arg to these double-returning overloads too), or an integer literal.
(defn- math-fl-invoke [node1 math-op ars n]
  (when (and math-op (= (nth math-op 1) n)
             (some (fn [r] (= :double (nth r 0))) ars)
             (every? (fn [r] (let [k (nth r 0)]
                               (or (= k :double) (= k :long) (int-lit? (nth r 1))))) ars))
    (let [args' (mapv (fn [r] (let [k (nth r 0) nd (nth r 1)]
                               (cond (int-lit? nd) (assoc nd :val (double (get nd :val)))
                                     (= k :long) (assoc nd :fl-coerce true)
                                     :else nd)))
                      ars)]
      [:double (assoc node1 :args args' :fl-op (nth math-op 0))])))

;; java.lang.Math over proven fixnum operands -> the jolt-l-* fixnum macro,
;; result typed :long so it doesn't de-opt the surrounding integer arithmetic.
;; Mirrors the flonum clause above: at least one genuine :long operand (so
;; (Math/abs 5) keeps its generic result) and every other operand a :long or a
;; fixnum-range integer literal. A bignum literal is excluded for the reason
;; the :long arithmetic path excludes it — the fx arm takes fixnums only.
(defn- math-lng-invoke [node1 math-lng ars n]
  (when (and math-lng (= (nth math-lng 1) n)
             (some (fn [r] (= :long (nth r 0))) ars)
             (every? fixnum-operand? ars))
    ;; reflective, so boxed, when an operand is
    [:long (assoc node1 :lng-op (nth math-lng 0)
                  :boxed-arith (boolean (some (fn [r] (boxed-operand? (nth r 1))) ars)))]))

(defn- math-invoke
  "A java.lang.Math call lowered to a native flonum or fixnum op, or nil."
  [fnode node1 ars n]
  (when (and (= :host-static (get fnode :op)) (= "Math" (get fnode :class))
             ;; an int overload with its own member (abs(int) wraps at 32 bits)
             (nil? (get fnode :entry)))
    (let [member (get fnode :member)]
      (or (math-fl-invoke node1 (get math-fl-ops member) ars n)
          (math-lng-invoke node1 (get math-lng-ops member) ars n)))))

;; (aget ^doubles-array i) -> unboxed flvector read, result proven :double, so
;; the surrounding arithmetic unboxes to fl*/fl+. A PROVEN-:long (or fixnum-
;; literal) index is tagged :fl-idx-long so the back end emits (flvector-ref
;; (jolt-array-vec A) I) INLINE — keeping the value unboxed across the procedure
;; boundary instead of boxing at the jolt-flaget call. An unproven index keeps
;; (jolt-flaget A I), which owns the fixnum?/na-idx coercion.
;; A ^floats read is the same flvector read typed :float (:fl-float): an fl
;; op takes the double, anything else gets the Float (the back end).
(defn- fl-aget [node1 ars]
  (let [fl? (= :floats (nth (nth ars 0) 0))
        arr-boxed? (boolean (boxed-operand? (nth (nth ars 0) 1)))]
    [(if fl? :float :double)
     (cond-> (assoc node1 :fl-aget true)
       fl? (assoc :fl-float true)
       (fixnum-operand? (nth ars 1)) (assoc :fl-idx-long true))
     arr-boxed?]))

;; (aset ^doubles-array i v) -> unboxed flvector-set!; returns the stored value
;; (:double), so an accumulator over the aset result types too. A proven-:long
;; (or fixnum-literal) index tags :fl-idx-long and a proven-:double value tags
;; :fl-val-double; when BOTH hold the back end emits (flvector-set! ...) inline
;; (returning the stored value — JVM contract). Otherwise it keeps (jolt-flaset
;; ...), which owns exact->inexact for an int / non-double value.
;; ^floats stores the same way, rounded to single precision, and answers the
;; Float (:fl-float). A :float value (a (float x) cast) stores the double it
;; holds, unboxed like any :float operand.
(defn- fl-aset [node1 ars]
  (let [vkind (nth (nth ars 2) 0)
        fl? (= :floats (nth (nth ars 0) 0))]
    [(if fl? :float :double)
     (cond-> (assoc node1 :fl-aset true)
       fl? (assoc :fl-float true)
       (fixnum-operand? (nth ars 1))
       (assoc :fl-idx-long true)
       (or (= vkind :double) (= vkind :float))
       (assoc :fl-val-double true)
       (= vkind :float)
       (update :args (fn [as] (assoc as 2 (assoc (nth as 2) :fl-unbox true)))))]))

(def ^:private array-rules
  "[op arity array-kinds lower] rows for array-invoke, tried in order: an
  aget/aset/alength/aclone of that arity on an array hinted one of those kinds
  is lowered by (lower node1 ars). array-invoke adds the hint as :akind."
  [["aget" 2 fl-akinds fl-aget]
   ;; (aget ^longs/^ints/^bytes/^objects/... a i) -> the direct backing read
   ;; (jolt-vaget), skipping jolt-nth's index nil-check, coercion and
   ;; pvec/string/cseq/record dispatch walk. NO result kind: an int/long array
   ;; widens past the fixnum range, so an element is not provably a fixnum.
   ["aget" 2 boxed-akinds (fn [node1 ars]
                            [nil (cond-> (assoc node1 :v-aget true)
                                   (boxed-operand? (nth (nth ars 0) 1)) (assoc :boxed-num true))])]
   ;; (alength a) -> jolt-valength, skipping jolt-count's dispatch walk. An
   ;; array's length is a fixnum, so the result is :long and a loop test stays
   ;; unboxed.
   ["alength" 1 all-akinds (fn [node1 _] [:long (assoc node1 :v-alength true)])]
   ;; (aclone a) -> jolt-vaclone: nil is the JVM's NullPointerException, where
   ;; the unhinted aclone puns nil.
   ["aclone" 1 all-akinds (fn [node1 _] [nil (assoc node1 :v-aclone true)])]
   ;; (aset ^bytes a i v) -> jolt-baset, which stores an in-range fixnum into
   ;; the bytevector directly and hands everything else (a flonum, a bignum, an
   ;; out-of-range value, a boxed backing) to the generic seam that narrows it.
   ;;
   ;; NO result kind, for the reason :v-aget has none: the stored byte IS a
   ;; fixnum, but the seam answers whatever it stored, so the surrounding
   ;; arithmetic must not be told it is one.
   ["aset" 3 #{:bytes} (fn [node1 _] [nil (assoc node1 :b-aset true)])]
   ["aset" 3 fl-akinds fl-aset]
   ;; (aset ^longs/^ints/^objects/... a i v) -> the direct backing write,
   ;; returning the stored value (JVM contract).
   ["aset" 3 boxed-akinds (fn [node1 _] [nil (assoc node1 :v-aset true)])]])

(defn- array-invoke
  "An aget/aset/alength/aclone on a hinted or proven array, lowered to its direct
  read or write (array-rules), or nil. When the array is statically boxed on the
  JVM (e.g. passed through an untyped param or return), only aget and alength
  lower (proven arrays keep direct reads with boxed element semantics)."
  [nm n node1 ars unheld?]
  (when (or unheld? (not= nm "aclone"))
    (let [akind (when (pos? n) (nth (nth ars 0) 0))
          arr-boxed? (and (pos? n) (boxed-operand? (nth (nth ars 0) 1)))]
      (when (or (not arr-boxed?) (= nm "aget") (= nm "alength"))
        (some (fn [[op arity kinds lower]]
                (when (and (= nm op) (= n arity) (contains? kinds akind))
                  (lower (assoc node1 :akind akind) ars)))
              array-rules)))))

;; (nth coll i) / (get coll i) with a proven-:long index (a loop counter, a
;; literal): the back end tests for a vector and reads it inline, falling back to
;; the call -- the way RT.nth tests Indexed first, and what (aget a i) gets on a
;; hinted array. No result kind: an element is whatever the vector holds.
(defn- indexed-invoke [nm n node1 ars]
  (when (and (or (= nm "nth") (= nm "get")) (= n 2) (fixnum-operand? (nth ars 1)))
    [nil (assoc node1 :vec-idx true)]))

(defn- core-kind-invoke
  "The kind of a clojure.core call that answers one without being lowered, or nil."
  [nm n node1 ars unheld?]
  (cond
    ;; a bitwise and/or/xor of :long operands is a long: (bit-and i 1023)
    ;; indexes an array inline. Only the KIND; the back end keeps its own
    ;; fixnum fast path, since a :long may still be past the fixnum range.
    (and (contains? #{"bit-and" "bit-or" "bit-xor"} nm)
         (or (= n 2) (and (> n 2) unheld?))
         (every? fixnum-operand? ars))
    [:long node1]
    (and unheld?
         (contains? array-ctor-kinds nm)
         (contains? (nth (get array-ctor-kinds nm) 1) n))
    [(nth (get array-ctor-kinds nm) 0) (assoc node1 :proven-arr true)]
    ;; a long is the number a case of ints looks it up by
    (and (= nm "__case-int") (= :long (nth (nth ars 0) 0)))
    (nth ars 0)
    :else nil))

;; per-operand class: :double / :long / :bigdec (typed), :wild (a
;; fixnum-range integer literal, valid in any kind), :wild-big (a bignum
;; integer literal — valid for :double/:bigdec, but NOT :long: the fx ops
;; take only fixnums, so a bignum literal operand blocks :long), or :no.
(defn- operand-class [r]
  (let [k (nth r 0) nd (nth r 1)]
    (cond (= k :double) :double
          (= k :long) :long
          (= k :float) :float
          (= k :bigdec) :bigdec
          (int-lit? nd) (if (fixnum-lit? (get nd :val)) :wild :wild-big)
          :else :no)))

;; ...one the JVM holds as a primitive, not in a box
(defn- prim-flonum? [c nd] (and (flonum-class? c) (not (boxed-operand? nd))))

;; double specialization. Operands are :double, :long (a proven fixnum,
;; widened to flonum — JVM long->double widening == fixnum->flonum, so this
;; is value-neutral), :wild (an integer literal coerced to flonum), or a
;; bigdec LITERAL — double contagion: (+ 1.5M 2.0) => 3.5 Double, the bigdec
;; contributing its double value. A :float operand (a (float x) cast, a
;; jfloat) widens to the double it holds, as the JVM widens a primitive
;; float, so it joins too: the back end unboxes it (:fl-unbox) and a cast
;; in operand position never builds the jfloat at all. A let-bound bigdec (kind :bigdec, not a
;; literal) can't be turned into a compile-time flonum, so it de-opts to the
;; generic bigdec-aware op. min/max return the ORIGINAL operand and `=` is
;; exactness-aware (0 != 0.0), so int/bigdec-literal/:long contagion is
;; blocked for those — every operand must be pure :double (a :long widened
;; to flonum would also change exactness there). + and * of one operand return it
;; too, a Float as a Float. fl< and friends compare
;; numerically, so coercing stays sound.
(defn- dbl-operands? [nm cls argnodes]
  (and (some flonum-class? cls)
       (every? (fn [[c nd]] (or (= c :double) (= c :long) (= c :float) (= c :wild) (= c :wild-big)
                                (and (= c :bigdec) (bigdec-lit? nd))))
               (map vector cls argnodes))
       (or (not (or (contains? #{"min" "max" "="} nm)
                    (and (= 1 (count cls)) (contains? #{"+" "*"} nm))))
           (every? (fn [c] (= c :double)) cls))))

;; coerce integer-literal and bigdec-literal operands to a flonum const, and
;; tag a :long operand so the back end wraps it in (fixnum->flonum ...) — so
;; fl-ops only ever see flonums (an exact int, a fixnum, or a jbigdec record
;; would crash fl+). The :long contract guarantees a fixnum, so the coercion
;; is sound (the #3%fl per-site-unsafe proof obligation still holds).
(defn- dbl-invoke [ds node1 cls argnodes]
  (let [boxed? (not-any? true? (map prim-flonum? cls argnodes))
        args' (mapv (fn [[c nd]] (cond (int-lit? nd) (assoc nd :val (double (get nd :val)) :dbl-widened true)
                                       (bigdec-lit? nd) (assoc (bigdec-lit->flonum nd) :dbl-widened true)
                                       (= c :long) (assoc nd :fl-coerce true)
                                       (= c :float) (assoc nd :fl-unbox true)
                                       :else nd))
                    (map vector cls argnodes))]
    [(propagate ds) (assoc node1 :args args' :num-kind :double :boxed-arith boxed?)]))

;; :long needs every operand a fixnum-range literal (:wild) or a :long
;; (the fx ops take only fixnums; a bignum literal would crash fx+).
(defn- long-operands? [cls]
  (and (some (fn [c] (= c :long)) cls)
       (every? (fn [c] (or (= c :wild) (= c :long))) cls)))

;; quot and rem over two fixnum literals: the JVM compiles them to its
;; primitive (long, long) overload, which is Java's / and %, so the long op's
;; zero divisor ("/ by zero") is the one to raise.
(defn- literal-long-division? [nm cls]
  (and (contains? #{"quot" "rem"} nm) (= 2 (count cls)) (every? (fn [c] (= c :wild)) cls)))

;; :bigdec tolerates any integer literal (:wild or :wild-big).
(defn- bigdec-operands? [cls]
  (and (some (fn [c] (= c :bigdec)) cls)
       (every? (fn [c] (or (= c :wild) (= c :wild-big) (= c :bigdec))) cls)))

;; + - * or / over a flonum and an operand of no known kind keeps the generic op,
;; which answers a flonum whatever number that operand is. It is a primitive double
;; to the JVM when one of the flonums is, so (/ 1 (* 1.0 x)) is ##Inf for a zero x.
(defn- mixed-dbl-result [node1 cls argnodes]
  [:double (if (some true? (map prim-flonum? cls argnodes)) node1 (assoc node1 :boxed-arith true))])

;; Division the fl op did not take still has to pick the JVM's overload
;; per step: a step with a primitive double or float operand divides as
;; IEEE does, where divide(Object, Object) raises on a zero divisor.
;; (/ a b c) is (/ (/ a b) c), and a primitive step answers a primitive
;; double, so a step is primitive once any operand up to it is.
;; :div-prim is that per-step vector; the back end emits jolt-div2-prim
;; for a true step and jolt-div2 for the rest.
(defn- div-prim-invoke [node1 cls argnodes]
  (let [prim (mapv prim-flonum? cls argnodes)]
    (mixed-dbl-result
     (assoc node1 :div-prim
            (vec (rest (reductions (fn [acc p] (or acc p)) (first prim) (rest prim)))))
     cls argnodes)))

;; A division whose operands are all proven flonums (or literals) but whose first
;; step has no primitive one: divide(Object, Object) on the JVM, which raises on a
;; zero divisor. Two operands keep the fl op behind a test of the divisor
;; (:div-boxed); more take the per-step division.
(defn- dbl-div-invoke [ds node1 cls argnodes]
  (cond
    (some true? (map prim-flonum? (take 2 cls) argnodes))
    (dbl-invoke ds (dissoc node1 :div-boxed) cls argnodes)
    (= 2 (count cls)) (dbl-invoke ds (assoc node1 :div-boxed true) cls argnodes)
    :else (div-prim-invoke (dissoc node1 :num-kind :div-boxed) cls argnodes)))

(defn- mixed-dbl-invoke
  "Arithmetic over a flonum that the fl op did not take, for an operand of no
  known kind: the generic op, typed by what the JVM's overload answers."
  [nm node1 cls argnodes]
  (cond
    (= nm "/") (div-prim-invoke node1 cls argnodes)
    ;; quot and rem answer a primitive double only when neither operand is an
    ;; Object: quotient(double, Object) is declared Number.
    (and (contains? #{"quot" "rem"} nm) (some #{:no :bigdec :wild-big} cls))
    [:double (assoc node1 :boxed-arith true)]
    :else (mixed-dbl-result node1 cls argnodes)))

;; (+ a b x) is (+ (+ a b) x): how many operands come before the first flonum, when
;; that is two or more. The steps over them are exact, and can overflow, where a sum
;; of their double values is neither.
(defn- exact-prefix [nm cls]
  (when (and (contains? #{"+" "-" "*"} nm) (> (count cls) 2))
    (let [k (count (take-while (fn [c] (not (flonum-class? c))) cls))]
      (when (and (> k 1) (< k (count cls))) k))))

;; (< a b x) compares a with b as they are, so the fl op, over their double values,
;; needs a flonum in each pair, or a literal no other integer shares a double with.
(def ^:private max-exact-int 9007199254740992)
(defn- fl-comparable-pairs? [nm cls argnodes]
  (or (< (count cls) 3) (not (contains? #{"<" ">" "<=" ">=" "=="} nm))
      (let [ok? (mapv (fn [c nd] (or (flonum-class? c)
                                     (and (= c :wild) (< (- max-exact-int) (get nd :val) max-exact-int))))
                      cls argnodes)]
        (every? (fn [i] (or (nth ok? i) (nth ok? (inc i)))) (range (dec (count cls)))))))

(declare arith-invoke)
(defn- nest-exact-prefix
  "NODE1, an n-ary + - or *, with its first K operands as a call of their own."
  [nm k node1 ars tenv]
  (let [inner (const-fold (assoc (select-keys node1 [:op :fn :pos :inline-chain])
                                 :args (mapv (fn [r] (nth r 1)) (subvec ars 0 k))))
        ir (if (= :const (get inner :op))
             [nil inner]
             (arith-invoke nm k inner (subvec ars 0 k) (get inner :args) tenv))
        ars (into [ir] (subvec ars k))
        args (mapv (fn [r] (nth r 1)) ars)]
    (arith-invoke nm (count ars) (assoc node1 :args args) ars args tenv)))

(defn- dbl-arith-invoke [ds nm node1 ars argnodes tenv]
  (let [cls (mapv operand-class ars) prefix (exact-prefix nm cls)]
    (cond
      prefix (nest-exact-prefix nm prefix node1 ars tenv)
      (= nm "/") (dbl-div-invoke ds node1 cls argnodes)
      :else (dbl-invoke ds node1 cls argnodes))))

;; Arithmetic over longs, LS its result kind. The JVM's quot and rem over a boxed one
;; are quotient(Object, Object) and its like, which word a zero divisor their own way;
;; so does mod, a fn of Objects whatever it is given.
(def ^:private boxed-long-ops {"quot" "jolt-l-quot-boxed" "rem" "jolt-l-rem-boxed"})
(defn- long-invoke [ls nm node1 argnodes]
  (let [boxed? (boolean (some boxed-operand? argnodes))
        node2 (assoc node1 :boxed-arith (or boxed? (= nm "mod")))]
    [(propagate ls) (if (and boxed? (contains? boxed-long-ops nm))
                      (assoc node2 :lng-op (get boxed-long-ops nm))
                      (assoc node2 :num-kind :long))]))

(defn- arith-invoke
  "Specialize a clojure.core arithmetic/comparison call to the one kind every
  operand shares (:double, :long or :bigdec)."
  [nm n node1 ars argnodes tenv]
  (let [cls (mapv operand-class ars)
        ds (dbl-spec nm n)
        ls (lng-spec nm n)
        bs (bd-spec nm n)]
    (cond
      (and ds (dbl-operands? nm cls argnodes) (fl-comparable-pairs? nm cls argnodes))
      (dbl-arith-invoke ds nm node1 ars argnodes tenv)
      (and ls (pos? n) (or (long-operands? cls) (literal-long-division? nm cls)))
      (long-invoke ls nm node1 argnodes)
      ;; bigdec: every operand a bigdec (integer literals allowed, coerced at
      ;; runtime). A flonum operand blocks this (double contagion) and falls
      ;; through to the generic op.
      (and bs (pos? n) (bigdec-operands? cls))
      [(propagate bs) (assoc node1 :num-kind :bigdec)]
      (and (>= n 2) (some flonum-class? cls) (contains? #{"+" "-" "*" "/" "quot" "rem"} nm))
      (mixed-dbl-invoke nm node1 cls argnodes)
      ;; quot/rem the JVM compiles to its (long, long) overload: the generic op,
      ;; with Java's zero message (see jvm-long-expr?)
      (and (contains? #{"quot" "rem"} nm) (= n 2)
           (every? (fn [a] (jvm-long-expr? a tenv)) argnodes))
      [nil (assoc node1 :lng-op (if (= nm "quot") "jolt-pquot" "jolt-prem"))]
      :else [nil node1])))

;; --- ^double/^long-hinted let/loop locals (jolt-3h7.3) ------------------------
;; On the JVM a ^double or ^long hint on a let or loop local whose init is an
;; Object does not convert the value -- (str x), (identity x) and (class x) see
;; what the init answered -- but every primitive arithmetic USE unboxes it with
;; RT.doubleCast / RT.longCast of an Object: (let [^double x (first [2])] (* x x))
;; is 4.0, (let [^long x (first [2.5])] (* x x)) is 4, and over a string either
;; throws ClassCastException. jolt used to ignore the hint (4, 6.25).
;; So, as Baker's Nimble inferencer inserts a check where a declaration can't be
;; proven (sec. 6.6), each such use is wrapped in the checked cast a ^double or
;; ^long PARAMETER takes (jolt->fl / jolt->fx: a char is not a Number there,
;; a double past the long range is "Value out of range for long"), which is both
;; the JVM's answer and a proven kind the fl/fx ops can take.
;;
;; The analyzer marks each read of such a binding :dcast <kind> (hints.clj
;; binding-unbox-kind), so the mark follows the binding, not its name: a later
;; rebinding of the name is not cast, and a later binding's init that reads it
;; is. A use whose kind the init already proved to be the hinted one needs no cast (and
;; boxed-result? reads it as the primitive the cast would answer); any other kind does,
;; as ^long over a proven flonum truncates it, RT.longCast of a Double.
(defn- dcast-use? [a tenv]
  (and (= :local (get a :op)) (get a :dcast)
       (not= (get a :dcast) (get tenv (get a :name)))))
;; The JVM inlines these to a Numbers (or Util) method with a primitive overload,
;; so only at these arities does a hinted operand unbox: (+ x) and (* x) are the
;; argument itself. `=` unboxes a ^long operand (Util.equiv(long,long) and
;; Numbers.equal agree with = over the cast) but a ^double one is left alone
;; (Util.equiv(double,double) is numeric ==, which the generic = over a cast
;; would not be). The bit ops have only long overloads.
(defn- dcast-arity? [kind nm n]
  (cond (contains? #{"+" "*" "min" "max" "/"} nm) (>= n 2)
        (= "-" nm) (>= n 1)
        (contains? #{"unchecked-add" "unchecked-subtract" "unchecked-multiply"} nm) (= n 2)
        (contains? #{"inc" "dec" "unchecked-inc" "unchecked-dec" "unchecked-negate"
                     "zero?" "pos?" "neg?"} nm) (= n 1)
        (contains? #{"<" ">" "<=" ">=" "==" "quot" "rem"} nm) (= n 2)
        (not= kind :long) false
        (contains? #{"bit-and" "bit-or" "bit-xor" "bit-and-not"} nm) (>= n 2)
        (contains? #{"=" "bit-shift-left" "bit-shift-right" "unsigned-bit-shift-right"} nm) (= n 2)
        (= "bit-not" nm) (= n 1)
        :else false))
(defn- dcast-arg [nm n tenv]
  (fn [a] (if (and (dcast-use? a tenv) (dcast-arity? (get a :dcast) nm n))
            (coerce-node (get a :dcast) a)
            a)))
(defn- dcast-args [node tenv]
  (let [fnode (get node :fn) args (get node :args)]
    (if (and (= :var (get fnode :op)) (= "clojure.core" (get fnode :ns))
             (some (fn [a] (dcast-use? a tenv)) args))
      (assoc node :args (mapv (dcast-arg (get fnode :name) (count args) tenv) args))
      node)))

(defn- min-max-operands
  "The analyzed operands of a call of NM. Every overload of Numbers.max and min takes a
  primitive float as the double it widens to, and that is the number it answers. A
  Float in a box is answered as it is."
  [nm ars]
  (if (and (contains? #{"min" "max"} nm) (> (count ars) 1))
    (mapv (fn [[k nd :as r]]
            (if (and (= k :float) (not (boxed-operand? nd))) [:double (assoc nd :fl-unbox true)] r))
          ars)
    ars))

(defn- an-invoke
  "Annotate an :invoke with its numeric kind. An arithmetic core op specializes to
  the Chez fl*/fx* op only when every operand is the same kind (:double or :long),
  except an integer literal is :wild — valid in either — so (+ ^double x 2) stays
  double. A call to a ^double/^long-returning var yields that kind without lowering
  the call (its body already coerces the return)."
  [node0 tenv]
  (let [node (dcast-args node0 tenv)
        fnode (get node :fn)
        nm (when (and (= :var (get fnode :op)) (= "clojure.core" (get fnode :ns)))
             (get fnode :name))
        fnode' (nth (an fnode tenv) 1)
        ars (min-max-operands nm (mapv (fn [a] (an a tenv)) (get node :args)))
        argnodes (mapv (fn [r] (nth r 1)) ars)
        node1 (assoc node :fn fnode' :args argnodes)
        n (count ars)]
    (cond
      ;; a field read the structural inference proved is a flonum (a ^double record
      ;; field) is a :double operand — so (* (:x v) (:x v)) unboxes. The read itself
      ;; isn't lowered here; it keeps its keyword/jrec-field-at emit.
      ;; A nilable double read is maybe-double: it does not specialize arithmetic
      ;; directly, and a non-nil guard narrows it to :double in the branch.
      (and (= :double (get node :num-read)) (get node :num-nilable)) [:double? node1]
      (= :double (get node :num-read)) [:double node1]
      ;; a call to a var with a declared numeric return (^double/^long) yields that
      ;; kind, so an accumulator over the result types. The call itself isn't an
      ;; arithmetic op to lower — its body already coerces the return.
      ;;
      ;; The declaration is a claim about the var, not a proof about this call:
      ;; redefining the var leaves this site compiled against it, and a :double or
      ;; :float operand reaches an unsafe fl op. :num-ret-guard has the back end
      ;; check the value the call answers. A :long needs none, since the jolt-l
      ;; ops test their operands.
      (get fnode :num-ret)
      (let [k (get fnode :num-ret)]
        [k (if (or (= k :double) (= k :float)) (assoc node1 :num-ret-guard k) node1)])
      ;; a deftype method's read of its own mutable ^double or ^float field
      (= nm "__deftype-mutable-slot") (or (jvm-prim-ret-kind node1) [nil node1])
      (nil? nm) (or (math-invoke fnode node1 ars n) (jvm-prim-ret-kind node1) [nil node1])
      :else (let [unheld? (and (not (get fnode :held)) (not (var-redefined? nil "clojure.core" nm)))]
              (or (array-invoke nm n node1 ars unheld?)
                  (indexed-invoke nm n node1 ars)
                  (core-kind-invoke nm n node1 ars unheld?)
                  (arith-invoke nm n node1 ars argnodes tenv))))))

;; The casts whose :coerce node takes the inline window fast path when its
;; operand is a proven double (:fl-arg, read by the back end's :coerce arm; the
;; window constants are converters.ss's jolt-cast-windows). The same seven
;; strings as the back end's cast-window-suffix.
(def ^:private lowered-cast-fns
  #{"jolt-long-cast" "jolt-int-cast" "jolt-short-cast" "jolt-byte-cast" "jolt-char"
    "jolt-unchecked-long" "jolt-unchecked-int"})

;; a cast on a PROVEN double: the back end emits the window test and
;; flonum->fixnum in place of the runtime cast's dispatch (:fl-arg). The
;; flag is set from THIS analysis every time, never kept from an earlier
;; one, so a body inlined into a new context carries only what that
;; context proves. The node's own kind (what it answers) is unchanged.
;; :prim-arg says the JVM holds the operand primitive too, which picks the
;; cast the back end calls: outside the window for a double, always for a
;; float, which has no window (it is a jfloat, not a flonum), and for the
;; long a float cast takes.
(defn- an-coerce [node tenv]
  (let [ir (an (get node :expr) tenv)
        k (nth ir 0)
        node1 (dissoc (assoc node :expr (nth ir 1)) :fl-arg :prim-arg)
        cast? (contains? lowered-cast-fns (get node :cast-fn))
        prim? (if cast?
                (and (or (= :double k) (= :float k)) (not (boxed-operand? (nth ir 1))))
                (and (= "jolt-float" (get node :cast-fn)) (jvm-long-expr? (nth ir 1) tenv)))
        node2 (if (and cast? (= :double k)) (assoc node1 :fl-arg true) node1)]
    ;; one inference put on an operand it could not prove a flonum, and this pass can
    (if (and (get node :dbl-widened) (flonum-class? k))
      ir
      (let [rk (get node :kind)
            proven? (and (contains? all-akinds rk) (= k rk) (proven-arr-expr? (nth ir 1) tenv))]
        [rk (cond-> node2
              prim? (assoc :prim-arg true)
              proven? (assoc :proven-arr true))]))))

(defn- an-let [node tenv]
  (let [res (let-scope node tenv)
        br (an (get node :body) (nth res 0))
        ;; :akinds, one per binding: :doubles or :floats when the local is
        ;; that array kind (a hint, or a double-array/float-array init), for
        ;; the back end to bind its backing flvector once beside it (emit-let),
        ;; as it does a ^doubles param's
        aks (mapv (fn [fact] (let [k (when fact (nth fact 0))]
                               (when (or (= k :doubles) (= k :floats)) k)))
                  (nth res 2))]
    [(if (= :case-throw (nth br 0)) :throw (nth br 0))
     (cond-> (assoc node :bindings (nth res 1) :body (nth br 1))
                  (some some? aks) (assoc :akinds aks))]))

;; What a loop var holds of an analyzed init: an integer literal that fits the fixnum
;; range makes it a :long (JVM loop semantics: it is a primitive long, so the
;; fx/jolt-l ops raise on overflow rather than promoting), and a primitive float a
;; double.
(defn- held-in-loop [[k n :as r]]
  (cond (= k :lit) [:long n]
        (and (= k :float) (not (boxed-operand? n))) [:double (assoc n :fl-unbox true)]
        :else r))

;; A loop var keeps the kind of its init while every recur hands it that kind, and is
;; boxed once the init or a recur's value is, as the JVM's loop local is
;; (loop-vars/settle finds which). One that is handed another kind is generic, with
;; arbitrary-precision integers. A typed var's inits and recur args are all
;; flonums/fixnums, so no entry coercion is needed, unlike a fn param.
(def ^:private facts-lattice {:join join-fact :top [nil true false false]})

;; Inits evaluate in sequence, each seeing the loop vars bound before it (as a
;; let's do). Reading an earlier var's name in the OUTER env seeded a slot with
;; an outer local's kind: (let [x 1.5] (loop [x 1 y x] ...)) ran fl ops on 1.
(defn- an-loop [node tenv]
  (let [names (mapv first (get node :bindings))
        [_ binds facts] (let-scope node tenv held-in-loop)
        walk (fn [held env]
               (let [handed (atom [])
                     te (assoc (reduce (fn [e [nm f]] (bind-fact e nm f)) env (map vector names held))
                               :loop-vars {:held held :handed handed})
                     [k body] (an (get node :body) te)]
                 [k body @handed]))
        known-of (fn [nm] [(get tenv nm) (boxed-local? tenv nm) (jvm-long-local? tenv nm)
                           (proven-arr-local? tenv nm)])
        [_ k body] (settle facts-lattice node facts [known-of] tenv walk)]
    [(if (= k :recur) :throw k) (assoc node :bindings binds :body body) true]))

;; A recur hands its args to the vars of the loop around it. A primitive float handed
;; to a var that holds a primitive double is widened to one.
(defn- an-recur [node tenv]
  (let [{:keys [held handed]} (get tenv :loop-vars)
        double-var? (fn [i] (let [[k boxed?] (when held (nth held i))] (and (= k :double) (not boxed?))))
        ars (vec (map-indexed (fn [i a] (let [r (an a tenv)] (if (double-var? i) (held-in-loop r) r)))
                              (get node :args)))]
    (when handed (swap! handed conj (mapv (fn [r] (fact-of r tenv)) ars)))
    [:recur (assoc node :args (mapv second ars))]))

(defn- an-if [node tenv]
  (let [tr (an (get node :test) tenv)
        [then-tenv else-tenv] (branch-envs (get node :test) tenv)
        [tk thn] (an (get node :then) then-tenv)
        [ek els] (an (get node :else) else-tenv)
        proven? (cond (no-value? tk) (proven-arr-expr? els else-tenv)
                      (no-value? ek) (proven-arr-expr? thn then-tenv)
                      :else (and (proven-arr-expr? thn then-tenv)
                                 (proven-arr-expr? els else-tenv)))]
    [(join-kind tk ek)
     (cond-> (assoc node :test (nth tr 1) :then thn :else els)
       proven? (assoc :proven-arr true))
     (or (= tk :throw) (= ek :throw))]))

;; A try answers what its body or its catch clause does.
(defn- an-try [node tenv]
  (let [[k body] (an (get node :body) tenv)
        [ck catch-body] (when-let [c (get node :catch-body)] (an c (bind-fact tenv (get node :catch-sym) nil)))]
    [(if catch-body (join-kind k ck) k)
     (cond-> (assoc-ir node :body body)
       catch-body (assoc-ir :catch-body catch-body)
       (get node :finally) (assoc-ir :finally (nth (an (get node :finally) tenv) 1)))
     true]))

(defn- an-do [node tenv]
  (let [stmts (mapv (fn [s] (nth (an s tenv) 1)) (get node :statements))
        r (an (get node :ret) tenv)]
    [(nth r 0) (assoc node :statements stmts :ret (nth r 1))]))

;; bind the self-name too (a (fn f [] …) reference shadows any same-named
;; outer local), mirroring jolt.passes.types — else it inherits the outer
;; kind and arithmetic over the fn mis-specializes.
(defn- boxed-read?
  "Does NODE read the local NM as a spliced callee's untyped param? The JVM holds
  an Object there, whatever the caller's local is."
  [node nm]
  (or (and (= :local (get node :op)) (= nm (get node :name)) (true? (get node :boxed-param)))
      (reduce-ir-children (fn [hit c] (or hit (boxed-read? c nm))) false node)))

(defn- prim-capture? [node tenv nm]
  (and (or (jvm-long-local? tenv nm)
           (and (contains? #{:double :long :float} (get tenv nm))
                (not (boxed-local? tenv nm))))
       (not (boxed-read? node nm))))

;; A ^:once fn (a lazy-seq or delay body) gives up each capture at its last use, so
;; a body that threw and runs again reads nil there. The JVM nulls only the ones it
;; holds as objects: a primitive is kept (:prim-captures), and stays a flonum or a
;; fixnum on the rerun. Any other loses its kind, or an fl op would take the nil; a
;; boxed flonum is a flonum or nil. What a test outside said of one no longer holds.
;; Answers [node' tenv'].
(defn- once-scope [node tenv]
  (if-not (get node :once)
    [node tenv]
    (let [caps (or (once-captures node) (filterv string? (keys tenv)))
          prim (if (= 1 (count (get node :arities)))
                 (filterv (fn [nm] (prim-capture? node tenv nm)) caps)
                 [])
          node (if (seq prim) (assoc node :prim-captures prim) (dissoc node :prim-captures))
          kept (set prim)]
      [node (reduce (fn [e nm]
                      (if (or (contains? kept nm) (nil? (get e nm)))
                        e
                        (assoc e nm (when (flonum-or-nil? (get e nm)) :double?))))
                    (assoc tenv :known native-only) caps)])))

(defn- an-fn [node tenv]
  (let [self (get node :name)
        ;; a recur in the fn's own body is the fn's
        [node tenv] (once-scope node (dissoc tenv :loop-vars))
        base (if self
               (-> (assoc tenv self nil)
                   (rebind-boxed self false)
                   (rebind-jvm-long self false))
               tenv)]
    [nil (assoc node :arities
                (mapv (fn [a]
                        (let [e (arity-env base a)]
                          (assoc a :body (nth (an (get a :body) e) 1))))
                      (get node :arities)))]))

;; the evaluated metadata too: a fn in it (clojure.test's :test body) is
;; code like the init, and left unanalyzed its arithmetic stayed generic
(defn- an-def [node tenv]
  [nil (let [n (assoc node :init (nth (an (get node :init) tenv) 1))]
         (if-let [me (get node :meta-expr)]
           (assoc n :meta-expr (nth (an me tenv) 1))
           n))])

;; a const's kind: an integer literal is only a :lit (join-kind) until an op takes it
(defn- const-kind [node]
  (cond (float-lit? node) :double
        (and (int-lit? node) (fixnum-lit? (get node :val))) :lit))

;; A local that inference proves a flonum, or a flonum or nil, is marked as a read of
;; one is (types infer-local). The JVM knows it for no more than an Object.
(defn- an-local [node tenv]
  (let [k (get tenv (get node :name))
        proven (when (= :double (get node :num-read)) (if (get node :num-nilable) :double? :double))]
    (if (or (nil? proven) (= k proven) (and k (not= k :double?)))
      [k node]
      [proven node true])))

(defn- an-node [node tenv]
  (let [op (get node :op)]
    (cond
      ;; Local storage does not make a source map lookup a primitive numeric
      ;; operand. An explicit cast or typed boundary outside this read still
      ;; supplies its own kind.
      (:boxed-map-read node) [nil (map-ir-children #(nth (an % tenv) 1) node)]
      (= op :const) [(const-kind node) node]
      ;; a bigdec (M) literal seeds the :bigdec kind so call-position arithmetic
      ;; over it (and let-bound copies of it) dispatches to the bigdec engine.
      (= op :bigdec) [:bigdec node]
      (= op :local) (an-local node tenv)
      (= op :coerce) (an-coerce node tenv)
      (= op :invoke) (an-invoke node tenv)
      (= op :let) (an-let node tenv)
      (= op :let-values)
      (let [scope (reduce #(rebind-boxed (dissoc %1 %2) %2 false) tenv (:names node))
            [kind body] (an (:body node) scope)]
        [kind (assoc node :init (nth (an (:init node) tenv) 1) :body body)])
      (= op :loop) (an-loop node tenv)
      (= op :recur) (an-recur node tenv)
      (= op :if) (an-if node tenv)
      (= op :try) (an-try node tenv)
      (= op :throw) [(if (get node :case-arm) :case-throw :throw)
                     (map-ir-children (fn [c] (nth (an c tenv) 1)) node)]
      (= op :do) (an-do node tenv)
      (= op :fn) (an-fn node tenv)
      (= op :def) (an-def node tenv)
      ;; a proven-receiver interop call answering a fixnum is a :long operand, so
      ;; (+ (.length s) 1) lowers to the fx path rather than generic jolt-n+.
      (= op :host-call)
      (let [node1 (map-ir-children (fn [c] (nth (an c tenv) 1)) node)]
        (or (jvm-prim-ret-kind node1)
            [(interop-fx-kind (get node :target-type) (get node :method)) node1]))
      ;; every other op introduces no bindings and isn't numeric: descend with the
      ;; same env to specialize nested arithmetic, no kind.
      :else [nil (map-ir-children (fn [c] (nth (an c tenv) 1)) node)])))

;; Returns [kind node'] — kind is :double, :long, or nil. A number the JVM holds boxed
;; is marked (boxed-result?, or an-node says so); a hinted array held boxed loses its
;; static kind (a hint can lie), while a proven non-nil array keeps its kind for fast
;; reads and carries :boxed-num so element reads preserve JVM boxed semantics.
(defn- an [node tenv]
  (let [[k n boxed?] (an-node node tenv)]
    (cond
      (contains? all-akinds k)
      (let [b? (or boxed? (boxed-result? n tenv))
            p? (proven-arr-expr? n tenv)]
        (cond
          (not b?) [k (cond-> (dissoc n :boxed-num) p? (assoc :proven-arr true))]
          p?       [k (assoc n :boxed-num true :proven-arr true)]
          :else    [nil (dissoc n :boxed-num :proven-arr)]))
      (not (contains? #{:double :float :long :lit} k)) [k n]
      (or boxed? (boxed-result? n tenv)) [k (assoc n :boxed-num true)]
      (get n :boxed-num) [k (dissoc n :boxed-num)]
      :else [k n])))

(defn annotate
  "Tag arithmetic nodes with :num-kind from local numeric type-flow. Returns the
  rewritten IR (no kind escapes to the caller)."
  [node]
  (nth (an node {:known native-only}) 1))

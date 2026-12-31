;; eval-test.ss — the G3 gate for the Gambit compiler path (jolt-mj95.4).
;;
;; Run via `make gambiteval` (detection-gated, from the repo root). Boots the
;; full manifest + the cross-minted :gambit seed, then drives real jolt SOURCE
;; through jolt-compile-eval and compares the jolt-pr-readable rendering
;; against values captured from the Chez build (bin/jolt -e "(pr-str EXPR)").
;; The same rows run compiled-to-js under node (manual; see the demo recipe in
;; the site docs) — this gate pins the gsi half.

(##include "boot.ss")

(define failures 0)

(define (check src expected)
  (let ((actual (guard (e (#t "THREW"))
                  (jolt-pr-readable (jolt-compile-eval src "user")))))
    (if (string=? actual expected)
        (printf "  ok     ~a => ~a\n" src actual)
        (begin (printf "  FAIL   ~a: got ~s expected ~s\n" src actual expected)
               (set! failures (+ failures 1))))))

(printf "== jolt source through jolt-compile-eval on gsi ==\n")

;; arithmetic + tower
(check "(+ 1 2)" "3")
(check "(* 2/3 6)" "4")
(check "(+ 9007199254740993 1)" "9007199254740994")
;; comparisons of proven doubles, whose heads are the op registry's :dbl names
(check "[((fn [^double a ^double b] [(= a b) (== a b) (< a b) (> a b) (<= a b) (>= a b)]) 1.0 1.0) (== 1 1.0) (case 1.5 1.5 :a :b) (loop [i 0 s 0.0] (if (= s 2.0) i (recur (inc i) (+ s 0.5))))]"
       "[[true true false false true true] true :a 4]")
;; the random draws: a double's from [0, n), an integer's below its bound
(check "[(every? (fn [_] (<= 0.0 (rand) 1.0)) (range 20)) (every? (fn [_] (<= 0 (rand-int 10) 9)) (range 50)) (contains? #{1 2 3} (rand-nth [1 2 3])) (count (random-sample 1 [1 2])) (sort (shuffle [3 1 2])) (vector? (shuffle '(1))) (count (distinct (repeatedly 20 rand)))]"
       "[true true true 2 (1 2 3) true 20]")
;; collections + rendering
(check "{:a 1 :b 2}" "{:a 1, :b 2}")
(check "(conj [1 2] 3)" "[1 2 3]")
(check "(assoc {:a 1} :b 2)" "{:a 1, :b 2}")
;; The compiler proof names the shared pmap dispatch arm. A custom driver can
;; retain an earlier version and return its own Reduced value.
(let* ((prove (var-deref "jolt.passes.facts" "reducer-confinement-at"))
       (unit ((var-deref "jolt.backend-scheme" "current-unit")))
       (source "(fn [m] (reduce-kv (fn [a k v] (assoc a k v)) {} m))")
       (ir (jolt-ce-analyze (make-analyze-ctx "user") (jolt-ce-read source)))
       (path (jolt-vector (keyword #f "arities") 0 (keyword #f "body")))
       (proof (prove unit ir path (keyword #f "opaque-accumulator-frames")))
       (guard-spec (jolt-get proof (keyword #f "guard")))
       (custom (jolt-compile-eval
                 "(reify clojure.lang.IKVReduce
                    (kvreduce [_ f seed]
                      (let [old (f seed :a 1)] (reduced [seed old (f old :b 2)]))))" "user"))
       (run (jolt-compile-eval source "user"))
       (result (jolt-invoke run custom)))
  (unless (and (jolt-nil? (prove unit ir path))
               (equal? "pmap?" (jolt-get guard-spec (keyword #f "predicate")))
               (pmap? (jolt-invoke run (jolt-compile-eval "{:a 1}" "user")))
               (not (pmap? custom))
               (jolt-reduced? result)
               (string=? "[{} {:a 1} {:a 1, :b 2}]" (jolt-pr-readable (jolt-reduced-val result))))
    (printf "  FAIL   reduce-kv native guard and custom traversal\n")
    (set! failures (+ failures 1))))

;; The native host can see the previous map through an opaque callable, even
;; though Gambit's public jolt.debug frames are empty.
(let* ((a (keyword #f "a"))
       (b (keyword #f "b"))
       (source "(fn [f m] (reduce-kv (fn [acc k v] (assoc acc k (f k))) {} m))")
       (input (jolt-compile-eval "(array-map :a 1 :b 2)" "user")))
  (define (previous-map cont)
    (let frames ((fr cont))
      (if (not fr)
          jolt-nil
          (let slots ((i (##continuation-fs fr)))
            (if (= i 0)
                (frames (##continuation-next fr))
                (let ((x (and (##continuation-slot-live? fr i) (##continuation-ref fr i))))
                  (if (and (pmap? x) (= 1 (pmap-cnt x)) (eqv? 1 (jolt-get x a)))
                      x
                      (slots (- i 1)))))))))
  (define (step k) (if (eq? a k) 1 (##continuation-capture previous-map)))
  (for-each
    (lambda (optimize?)
      (set-optimize! optimize?)
      (set-direct-link-flag! optimize?)
      (let* ((ctx (make-analyze-ctx "user"))
             (ir (jolt-ce-run-passes (jolt-ce-analyze ctx (jolt-ce-read source)) ctx))
             (unit ((var-deref "jolt.backend-scheme" "current-unit")))
             (path (jolt-vector (keyword #f "arities") 0 (keyword #f "body")))
             (proof ((var-deref "jolt.passes.facts" "reducer-confinement-at") unit ir path))
             (run (jolt-compile-eval source "user"))
             (result (jolt-invoke run step input)))
        (unless (and (jolt-nil? proof) (string=? "{:a 1}" (jolt-pr-readable (jolt-get result b))))
          (printf "  FAIL   Gambit native frames, optimize=~a\n" optimize?)
          (set! failures (+ failures 1)))))
    '(#f #t))
  (set-optimize! #f)
  (set-direct-link-flag! #f))

(check "(let [source (apply array-map (interleave [:a :b :c :d :e :f :g :h :i] (range 9)))
              p (reduce-kv (fn [a k v] (assoc a k v)) {} source)
              t (persistent! (reduce-kv assoc! (transient {}) source))]
          [(= p t) (= clojure.lang.PersistentArrayMap (class p))
           (= clojure.lang.PersistentHashMap (class t)) (= (keys p) (keys t))])"
       "[true true true false]")
(check "(let [s (with-meta (set (range 128)) {:tag :left})
               r (reduce disj s [13 35 57])
               d (clojure.set/difference s r)]
          [(= d (jolt.host/try-set-difference s r disj))
           (= #{13 35 57} d) (count d) (meta d)])"
       "[true true 3 {:tag :left}]")
(check "(let [s (set (range 128)) bigger (conj s :extra) seen (atom [])
               keep (fn [acc key] (swap! seen conj key) acc)]
          (with-redefs [disj keep]
            (let [same (clojure.set/difference s s)
                  same-trace @seen
                  _ (reset! seen [])
                  larger (clojure.set/difference s bigger)]
              [(identical? s same) (identical? s larger)
               (= (vec s) same-trace @seen)])))"
       "[true true true]")
;; lazy seqs + HOFs through the prelude
(check "(map inc [1 2 3])" "(2 3 4)")
(check "(->> (range 100) (filter odd?) (map #(* % %)) (reduce +))" "166650")
(check "(->> (range 20) (filter even?) (map inc) (take 5) vec)" "[1 3 5 7 9]")
;; def + cross-row invocation + recursion
(check "(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))" "#'user/fib")
(check "(fib 20)" "6765")
;; let/loop
(check "(let [x 10] (* x x))" "100")
(check "(loop [i 0 acc 0] (if (< i 5) (recur (inc i) (+ acc i)) acc))" "10")
;; strings + regex
(check "(str \"jolt on \" \"gambit\")" "\"jolt on gambit\"")
(check "(re-seq #\"[a-z]+\" \"jolt on gambit js\")" "(\"jolt\" \"on\" \"gambit\" \"js\")")
;; defmacro then use in a later row
(check "(defmacro unless2 [c a b] (list 'if c b a))" "#'user/unless2")
(check "(unless2 false :yes :no)" ":yes")
;; try/catch
(check "(try (/ 1 0) (catch Exception e :caught))" ":caught")
;; sort with comparator
(check "(sort > [3 1 4 1 5 9 2 6])" "(9 6 5 4 3 2 1 1)")
;; sort-by decorates and sorts with the host's vector-sort!, which R6RS does not
;; promise is stable: equal keys keep their input order on gsi too
(check "(mapv :i (sort-by :k (map-indexed (fn [i k] {:i i :k k}) [2 1 2 1 0 2 1 0])))" "[4 7 1 3 6 0 2 5]")
(check "(mapv :i (sort-by :k > (map-indexed (fn [i k] {:i i :k k}) [2 1 2 1 0 2 1 0])))" "[0 2 5 1 3 6 4 7]")
(check "[((juxt inc dec str -) 5) ((juxt + * - max) 2 3)]" "[[6 4 \"5\" -5] [5 6 -1 3]]")
;; records + protocols
(check "(defrecord Pt [x y])" "user.Pt")
(check "(:x (->Pt 3 4))" "3")
(check "(pr-str (->Pt 1 2))" "\"#user.Pt{:x 1, :y 2}\"")
(check "(defprotocol Shape (perim [s]))" "Shape")
(check "(defrecord Sq [w] Shape (perim [s] (* 4 (:w s))))" "user.Sq")
(check "(perim (->Sq 5))" "20")
;; wider than eight fields: the jrec* spill layout, through the generic copy,
;; constructor and vector arms (records.ss generates no per-width code here)
(check "(defrecord W9 [a b c d e f g h i])" "user.W9")
(check "(defrecord W33 [f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22 f23 f24 f25 f26 f27 f28 f29 f30 f31 f32])" "user.W33")
(check "(deftype T12 [a b c d e f g h i j k l])" "user.T12")
(check (string-append "(let [w (->W9 1 2 3 4 5 6 7 8 9) v (apply ->W33 (range 33)) m (with-meta w {:m 1})]"
                      " [(:i w) (:i (assoc w :a 0)) (:a (assoc w :a 0)) (= w (->W9 1 2 3 4 5 6 7 8 9))"
                      "  (= (hash w) (hash (->W9 1 2 3 4 5 6 7 8 9))) (meta m) (= m w) (:i m)"
                      "  (:f32 v) (:f0 (assoc v :f0 9)) (:f32 (assoc v :f0 9)) (count (assoc v :z 1))"
                      "  (map? (dissoc w :a)) (:z (assoc w :z 1)) (.-l (T12. 0 1 2 3 4 5 6 7 8 9 10 11))"
                      "  (:i (map->W9 {:a 1 :i 9}))])")
       "[9 9 0 true true {:m 1} true 9 32 9 32 34 true 1 11 9]")
;; multimethods
(check "(defmulti area :shape)" "#'user/area")
(check "(area {:shape :circle :r 21})" "THREW")   ; no method yet -> throws
(check "(defmethod area :circle [c] (* 2 (:r c)))" "#object[clojure.lang.MultiFn 0x0 \"area\"]")
(check "(area {:shape :circle :r 21})" "42")
;; anonymous fns + map results
(check "((fn [a b] {:sum (+ a b) :prod (* a b)}) 3 4)" "{:sum 7, :prod 12}")
;; deftype interface surface: a CharSequence window answers count/seq/nth and the
;; regex entry points, and a collection deftype prints in its collection's shape.
;; These live in records.ss, so they reach here only through the GENERATED
;; records-gambit.ss — a stale generation shows up as a failure on these rows.
(check (string-append "(do (deftype Sg [s cnt] CharSequence (length [_] cnt)"
                      " (charAt [_ i] (.charAt s i)) (subSequence [_ a b] (subs s a b))"
                      " (toString [_] (subs s 0 cnt)))"
                      " [(count (->Sg \"abcd\" 3)) (vec (seq (->Sg \"abcd\" 3))) (nth (->Sg \"abcd\" 3) 1)])")
       "[3 [\\a \\b \\c] \\b]")
(check (string-append "(do (deftype Sgr [s cnt] CharSequence (length [_] cnt)"
                      " (charAt [_ i] (.charAt s i)) (subSequence [_ a b] (subs s a b))"
                      " (toString [_] (subs s 0 cnt)))"
                      " (re-matches #\"a+\" (->Sgr \"aaa\" 3)))")
       "\"aaa\"")
(check (string-append "(do (deftype Psq [v] clojure.lang.ISeq (seq [_] (seq v))"
                      " (first [_] (first v)) (next [_] (next (seq v))) (more [_] (rest (seq v)))"
                      " (count [_] (count v)) (equiv [_ o] (= (seq v) o)) (empty [_] nil)"
                      " (cons [_ o] (cons o (seq v))))"
                      " [(pr-str (->Psq [1 2 3])) (clojure.string/replace (str (->Psq [1 2 3])) #\"@[0-9a-f]+\" \"@H\")])")
       ;; str is toString, which a deftype implementing ISeq does not override:
       ;; Object's Class@hash, as on the JVM
       "[\"(1 2 3)\" \"user.Psq@H\"]")
;; the runtime target must never emit chez unsafe spellings
(check "(count \"gambit\")" "6")

;; ---- host tier: the names the excluded java/ tree owns on Chez ---------------
;; `time` reaches current-time-ms and the printer's host-writer probe; both were
;; unbound names before host-vars.ss, so the macro died with a bare Gambit error.
(check "(time 1)" "1")
(check "(time (reduce + (range 100)))" "4950")
(check "(> (current-time-ms) 1700000000000)" "true")
(check "(do (flush) :ok)" ":ok")

;; A type this target cannot construct answers the question instead of raising.
(check "(delay? 1)" "false")
(check "(queue? 1)" "false")
(check "(tap> 1)" "false")

;; An absent capability raises a catchable, named error rather than crashing on
;; an unbound global.
(check "(try (future 1) (catch Exception e (str (class e))))"
       "\"class java.lang.UnsupportedOperationException\"")

;; Gambit has no arity introspection, so its own runtime raises on a mismatch;
;; those exceptions must still carry a class and a message (they rendered as
;; "#object[:object]" before).
(check "(try ((fn [x] x)) (catch Exception e (str (class e))))"
       "\"class clojure.lang.ArityException\"")
(check "(str (class 1))" "\"class java.lang.Long\"")

;; ---- jolt-cw2p: the names the boot had lost since 2026-09-02 ------------------
;; Every row here died on an unbound global or an unbound var while the gate sat
;; outside ci. gambitunbound / gambitvars pin the names statically; these pin
;; the paths.

;; Gambit's case-lambda miscompiles the two-clause (fixed n / variadic n) fn —
;; the emitter merges it on this target (backend_scheme.clj emit-fn), in the
;; seed (bit-and) and in eval'd code (f2), under jolt-apply's boxed rest too.
(check "(bit-and 12 10)" "8")
(check "(bit-or 1 2 4)" "7")
(check "(do (defn f2 ([x y] [x y]) ([x y & more] [x y more])) [(f2 1 2) (f2 1 2 3) (apply f2 1 2 [3 4]) (apply f2 1 [2])])"
       "[[1 2] [1 2 (3)] [1 2 (3 4)] [1 2]]")
;; the same pair declared variadic-first: the emitter orders the fixed clause
;; ahead of the variadic one before the merge reads them by position
(check "(do (defn f3 ([x y & more] [x y more]) ([x y] [x y])) [(f3 1 2) (f3 1 2 3) (apply f3 1 [2]) (apply f3 1 2 [3 4])])"
       "[[1 2] [1 2 (3)] [1 2] [1 2 (3 4)]]")
;; for-all / real->flonum (prelude-shims), the chunk builder (natives-transduce.ss)
(check "(seq (chunk-first (seq (vec (range 40)))))"
       "(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31)")
(check "(* 2 1.5)" "3.0")
;; the hash caches (hasheq.ss mirrors) and Object.hashCode parity (natives-misc.ss)
(check "(hash [1 2 3])" "736442005")
(check "(hash (map inc [1 2]))" "-1504369821")
(check "[(.hashCode :a) (.hashCode (quote a/b)) (.hashCode \"ab\")]" "[1013910569 -1640525104 3105]")
(check "(defrecord Q [a])" "user.Q")
(check "(= (hash (->Q 1)) (hash (->Q 1)))" "true")
;; rt-core: indexOf/lastIndexOf on the kernel's own search, object monitors, the
;; ns-cells index ns.ss reads, proc-name-of for (class a-fn)
(check "[(.indexOf \"hello\" \"l\") (.indexOf \"hello\" \"l\" 3) (.lastIndexOf \"hello\" \"l\") (.indexOf \"hello\" \\l)]" "[2 3 3 2]")
;; a code no string holds answers -1, as on the JVM (integer->char refuses it)
(check "(let [s \"abc\"] [(.indexOf s (int 0xD800)) (.indexOf s 0x110000) (.indexOf s -1) (.lastIndexOf s (int 0xDFFF)) (.indexOf s (int 98))])" "[-1 -1 -1 -1 1]")
(check "(locking :x 1)" "1")
(check "(count (ns-publics (quote clojure.set)))" "12")
(check "(str (find-var (quote clojure.core/print-method)))" "\"#'clojure.core/print-method\"")
;; java/class-model.ss (shared with Chez): the class model core's predicates and isa? read
(check "[(isa? Long Number) (seqable? 1) (ifn? :a) (class? String) (instance? String \"a\")]"
       "[true false true true true]")
(check "(count (supers Long))" "4")
(check "(do (defmulti m1 (fn [x] (class x))) (defmethod m1 Number [x] :num) (m1 1))" ":num")
;; a type's own deref, and a reify's; one that declares IDeref without it
(check "(do (deftype Dr [x] clojure.lang.IDeref (deref [_] x)) [@(Dr. 1) (deref (reify clojure.lang.IDeref (deref [_] 2))) (.deref (Dr. 3))])" "[1 2 3]")
(check "(do (deftype Dn [] clojure.lang.IDeref) (try @(Dn.) (catch AbstractMethodError e :abstract)))" ":abstract")
;; the prelude's own (import '(clojure.lang … Sequential …)) binds under
;; clojure.core now that the boot brackets the prelude in that namespace
(check "(instance? Sequential (eduction (map inc) [1 2]))" "true")
(check "(seq (eduction (map inc) [1 2]))" "(2 3)")
;; host-new builds the typed throwable every core throw site constructs
(check "(try (zero? \"a\") (catch ClassCastException e (ex-message e)))"
       "\"class java.lang.String cannot be cast to class java.lang.Number\"")
;; with-open's close seam, the printer's *out* default, the eval'd-code twins of
;; the spliced predicates (a catch clause reads jolt-truthy? as a function)
(check "(with-open [r (reify java.io.Closeable (close [_] nil))] 1)" "1")
(check "(with-out-str (print \"hi\"))" "\"hi\"")
(check "(try (throw (ex-info \"x\" {})) (catch Exception e :caught))" ":caught")
;; A DIVERGENCE this target documents rather than hides: a \\p{…} class is a
;; PatternSyntaxException (no Unicode categories here; Chez matches).
(check "(try (re-pattern \"\\\\p{L}\") (catch Exception e (str (class e))))"
       "\"class java.util.regex.PatternSyntaxException\"")

;; ---- the seed's own statics and constructors (host-statics.ss) ---------------
;; Every Class/member the seed emits resolves (make gambitstatics); these rows
;; run the paths behind them. parse-long is Long/parseLong with the throw
;; caught, munge/demunge are the Compiler statics compile-eval.ss registers,
;; pprint and cl-format build into a StringBuilder (java/string-builder.ss,
;; shared with Chez), and (Object.) is the fresh-identity sentinel.
(check "[(parse-long \"42\") (parse-long \"x\") (parse-long \"-7\")]" "[42 nil -7]")
(check "(try (Long/parseLong \"zz\") (catch NumberFormatException e (ex-message e)))"
       "\"For input string: \\\"zz\\\"\"")
(check "[(munge \"a-b?\") (clojure.lang.Compiler/demunge \"a_b_QMARK_\")]" "[\"a_b_QMARK_\" \"a-b?\"]")
(check "[(Math/floor 2.5) (Math/abs -3) (String/join \",\" [\"a\" \"b\"]) (Character/isWhitespace \\space) (clojure.lang.Util/equiv 1 1)]"
       "[2.0 3 \"a,b\" true true]")
;; java.lang.Math and clojure.math are math.ss, shared with Chez; number
;; printing is number-print.ss, also shared (a subnormal prints its two nearest
;; digits, as Double.toString does).
(check "[(clojure.math/sqrt 16) (clojure.math/next-up 1.0) (clojure.math/ulp 1.0) (str (clojure.math/copy-sign 1.0 -0.0)) (clojure.math/IEEE-remainder 11.0 3.0) (clojure.math/get-exponent 1024.5)]"
       "[4.0 1.0000000000000002 2.220446049250313E-16 \"-1.0\" -1.0 10]")
(check "[(try (clojure.math/add-exact 9223372036854775807 1) (catch ArithmeticException e (ex-message e))) (Math/multiplyExact 6 7) (str (Math/min -0.0 0.0)) (Math/signum -2.5)]"
       "[\"long overflow\" 42 \"-0.0\" -1.0]")
(check "[(Double/doubleToLongBits 1.5) (str (Double/longBitsToDouble 1)) (Float/floatToIntBits 0.1) (str 9.9E-324)]"
       "[4609434218613702656 \"4.9E-324\" 1036831949 \"9.9E-324\"]")
(check "[(= (class (Object.)) Object) (identical? (Object.) (Object.)) (System/getProperty \"line.separator\")]"
       "[true false \"\\n\"]")
(check "(= \"\" (System/getProperty \"user.home\"))" "false")
(check "(let [sb (StringBuilder.)] (.append sb \"a\") (.append sb 1) (.append sb \\c) (str sb))" "\"a1c\"")
(check "(let [sb (StringBuilder. \"abc\")] [(.length sb) (.charAt sb 1) (str (.reverse sb)) (count sb) (instance? CharSequence sb)])"
       "[3 \\b \"cba\" 3 true]")
(check "(with-out-str (clojure.pprint/pprint {:a [1 2] :b \"x\"}))" "\"{:a [1 2], :b \\\"x\\\"}\\n\"")
;; a reference prints its identity, System/identityHashCode's
(check "(clojure.string/replace (with-out-str (clojure.pprint/pprint (atom {:a 1}))) #\"@[0-9a-f]+\" \"@\")" "\"#<Atom@: {:a 1}>\\n\"")
(check "[(System/identityHashCode nil) (let [x (Object.)] (= (System/identityHashCode x) (System/identityHashCode x)))]" "[0 true]")
(check "(clojure.pprint/cl-format nil \"~5d|~a|~{~a~^,~}\" 42 :x [1 2 3])" "\"   42|:x|1,2,3\"")
;; code-dispatch's table: pprint-if is a top-level formatter with a numeric
;; param (~1I), compiled while the seed prelude loads; an instance? miss there
;; once hit an unbound host fn and the def was dropped
(check "(binding [clojure.pprint/*print-right-margin* 24] (with-out-str (clojure.pprint/with-pprint-dispatch clojure.pprint/code-dispatch (clojure.pprint/pprint '(defn f [x] (if (pos? x) (inc x) (dec x)))))))" "\"(defn \\n  f\\n  [x]\\n  (if\\n    (pos? x)\\n    (inc x)\\n    (dec x)))\\n\"")
(check "(clojure.pprint/cl-format nil \"~,2f\" 3.14159)" "\"3.14\"")
(check "(with-out-str (clojure.pprint/print-table [{:a 1 :b 2}]))"
       "\"\\n| :a | :b |\\n|----+----|\\n|  1 |  2 |\\n\"")
;; java/class-model.ss (shared with Chez): the Class object's own methods and
;; the JVM's three spellings of a class
(check "[(.getName (class 1)) (.getSimpleName String) (.isInterface Sequential) (str (.getSuperclass Long))]"
       "[\"java.lang.Long\" \"String\" true \"class java.lang.Number\"]")
(check "[(str (class [])) (str Sequential) (pr-str Long)]"
       "[\"class clojure.lang.PersistentVector\" \"interface clojure.lang.Sequential\" \"java.lang.Long\"]")
;; java/byte-buffer.ss (shared with Chez): ByteBuffer over a bytevector — the
;; widths, byte order, the exact-arithmetic float codecs, views, the JDK's
;; exceptions and value semantics, and compact's in-place block move
(check "(let [b (java.nio.ByteBuffer/allocate 16)] (.putInt b 258) (.putDouble b 1.5) (.flip b) [(.getInt b) (.getDouble b) (.remaining b)])"
       "[258 1.5 0]")
(check "(let [b (.order (java.nio.ByteBuffer/allocate 4) java.nio.ByteOrder/LITTLE_ENDIAN)] (.putInt b 1) (.rewind b) [(.get b) (.get b 1) (str (.order b))])"
       "[1 0 \"LITTLE_ENDIAN\"]")
(check "(let [b (java.nio.ByteBuffer/allocate 4)] (.putFloat b 0.1) [(.getFloat b 0) (.getInt b 0)])"
       "[0.1 1036831949]")
(check "[(str (java.nio.ByteBuffer/allocate 2)) (.getName (class (java.nio.ByteBuffer/allocateDirect 1))) (instance? java.nio.Buffer (java.nio.ByteBuffer/allocate 1))]"
       "[\"java.nio.HeapByteBuffer[pos=0 lim=2 cap=2]\" \"java.nio.DirectByteBuffer\" true]")
(check "(let [b (java.nio.ByteBuffer/allocate 8) i (.asIntBuffer b)] (.put i 1 7) [(.getInt b 4) (str (.asCharBuffer (doto (java.nio.ByteBuffer/allocate 4) (.putChar \\h) (.putChar \\i) .flip)))])"
       "[7 \"hi\"]")
(check "[(try (.getInt (java.nio.ByteBuffer/allocate 2)) (catch java.nio.BufferUnderflowException e :underflow)) (try (.put (.asReadOnlyBuffer (java.nio.ByteBuffer/allocate 1)) (byte 1)) (catch java.nio.ReadOnlyBufferException e :read-only))]"
       "[:underflow :read-only]")
(check "[(= (java.nio.ByteBuffer/allocate 2) (java.nio.ByteBuffer/allocate 2)) (.hashCode (doto (java.nio.ByteBuffer/allocate 2) (.put (byte 1)) .flip)) (compare (doto (java.nio.ByteBuffer/allocate 1) (.put 0 (byte 5))) (java.nio.ByteBuffer/allocate 1))]"
       "[true 32 5]")
(check "(let [b (java.nio.ByteBuffer/allocate 4)] (.putInt b 16909060) (.flip b) (.get b) (.compact b) [(.position b) (.get b 0) (.get b 2)])"
       "[3 2 4]")
;; a StringCharBuffer needs no array, so CharBuffer/wrap of a string is here too
(check "(let [s (java.nio.CharBuffer/wrap \"hi\") v (.asCharBuffer (doto (java.nio.ByteBuffer/allocate 4) (.putChar \\h) (.putChar \\i) .flip))] [(= s v) (.hashCode s) (str (.subSequence s 1 2)) (.getName (class s)) (.isReadOnly s)])"
       "[true 4320 \"i\" \"java.nio.StringCharBuffer\" true]")

;; java/tree-map.ss + java/jutil-colls.ss (shared with Chez): a TreeMap over
;; clojure.core's sorted map, its live views, TreeSet, the Comparator statics,
;; and the java.util.Map seam (=, pr, str, reduce-kv). Values from the Chez build.
(check "(let [m (java.util.TreeMap. {:c 3 :a 1 :b 2})] [(vec (keys m)) (str m) (pr-str m) (.firstKey m) (.floorKey m :bb) (vec (keys (.headMap m :b true)))])"
       "[[:a :b :c] \"{:a=1, :b=2, :c=3}\" \"{:a 1, :b 2, :c 3}\" :a :b [:a :b]]")
(check "(let [m (java.util.TreeMap. >) d (.descendingMap m)] (.put m 1 :a) (.put d 3 :c) [(vec (keys m)) (vec (keys d)) (count m) (get m 3) (try (.put (.headMap m 2) 0 :x) (catch IllegalArgumentException e :iae))])"
       "[[3 1] [1 3] 2 :c :iae]")
(check "[(vec (java.util.TreeSet. [3 1 2])) (vec (java.util.TreeSet. (java.util.TreeSet. #{2 1})))]" "[[1 2 3] [1 2]]")
(check "(let [s (java.util.TreeSet. (java.util.Comparator/reverseOrder))] (.addAll s [1 3 2]) [(vec s) (.first s) (vec (.headSet s 2)) (= s #{1 2 3}) (str s)])"
       "[[3 2 1] 3 [3] true \"[3, 2, 1]\"]")
(check "[(try (.put (java.util.TreeMap.) nil 1) (catch NullPointerException e :npe)) (try (let [m (java.util.TreeMap.)] (.put m :a 1) (.put m \"b\" 2)) (catch ClassCastException e :cce)) (= (java.util.TreeMap. {:a 1}) {:a 1}) (reduce-kv (fn [a k v] (conj a k v)) [] (java.util.TreeMap. {2 :b 1 :a}))]"
       "[:npe :cce true [1 :a 2 :b]]")

(check "(vec (for [c [[\"A\"] [\"A\" \"B\"] #{\"A\" \"b\"} [] {1 2}]] (let [s (java.util.TreeSet. (comparator (fn [a b] (neg? (compare (.toLowerCase a) (.toLowerCase b))))))] (.addAll s [\"a\" \"b\"]) (try [(.removeAll s c) (vec s)] (catch ClassCastException e :cce)))))"
       "[[true [\"b\"]] [false [\"a\" \"b\"]] [true [\"a\"]] [false [\"a\" \"b\"]] :cce]")

;; the constructor's Collection check is jutil-colls.ss's, which this boot loads
(check "[(vec (java.util.TreeSet. [3 1 2])) (vec (java.util.TreeSet. '(2 1))) (vec (java.util.TreeSet. #{2 1})) (vec (java.util.TreeSet. (map inc [2 1]))) (try (java.util.TreeSet. 1) (catch Throwable e :refused))]"
       "[[1 2 3] [1 2] [1 2] [2 3] :refused]")

(check "(let [m (java.util.TreeMap. {:a 1 :b 2})] (doseq [e (.entrySet m)] (.setValue e (* 10 (val e)))) [(str m) (str (first m)) (into {} m) (try (.setValue (.firstEntry m) 0) (catch UnsupportedOperationException e :uoe))])"
       "[\"{:a=10, :b=20}\" \":a=10\" {:a 10, :b 20} :uoe]")

;; ---- library value seams: __register-compare! / __register-class! ------------
;; jolt-lang/time registers its java.time values through these at load; both
;; were unbound here, so its install-seams! died on the first one. A tagged
;; table stands in for a library value: it orders through the compare arm,
;; answers (class x) through the class arm, and dispatches a protocol extended
;; to a class its tags-fn reports.
(check "[(jolt.host/profile-instrument! true) (jolt.host/profile-instrument! false) (jolt.host/profile-instrumenting?) (jolt.host/profile-sites) (count (jolt.host/profile-stats))]" "[false true false [] 7]")
(check "[(jolt.host/sample-start! 1000000 8) (jolt.host/sampling?) (jolt.host/sample-stop!) (jolt.host/sample-read)]" "[false false nil [0 []]]")
(check "(do (defn spt? [x] (= :spt (jolt.host/ref-get x :tag))) (defn spt [n] (doto (jolt.host/tagged-table :spt) (jolt.host/ref-put! :tag :spt) (jolt.host/ref-put! :n n))) :ok)" ":ok")
(check "(clojure.core/__register-compare! (fn [a b] (or (spt? a) (spt? b))) (fn [a b] (compare (jolt.host/ref-get a :n) (jolt.host/ref-get b :n))))" "nil")
(check "[(compare (spt 1) (spt 2)) (compare (spt 2) (spt 2)) (mapv #(jolt.host/ref-get % :n) (sort [(spt 3) (spt 1) (spt 2)]))]"
       "[-1 0 [1 2 3]]")
(check "(clojure.core/__register-class! spt? (fn [_] \"my.Spt\") (fn [_] [\"my.Spt\" \"my.Shape\"]))" "nil")
(check "(do (defprotocol SptName (spt-name [x])) (extend-protocol SptName my.Shape (spt-name [x] :shape)) [(str (class (spt 1))) (spt-name (spt 1))])"
       "[\"class my.Spt\" :shape]")
;; ...and falls back to an Object extension its tags-fn doesn't list
(check "(do (defprotocol SptObj (spt-obj [x])) (extend-protocol SptObj Object (spt-obj [x] :object)) [(spt-obj (spt 1)) (spt-name (spt 1))])"
       "[:object :shape]")
;; the ctor/statics halves of the same library surface (jolt/time/*.clj call
;; __register-class-statics! at the top level)
(check "[(clojure.core/__register-class-statics! \"my.SptUtil\" {\"twice\" (fn [x] (* 2 x)) \"ZERO\" 0}) (clojure.core/__register-class-ctor! \"my.SptBox\" (fn [x] [:box x]))]" "[nil nil]")
(check "[(my.SptUtil/twice 21) my.SptUtil/ZERO (my.SptBox. 1)]" "[42 0 [:box 1]]")

;; a ^double-hinted fn compiles WITHOUT #3% in the emitted text (the R9
;; target-prims table at :gambit maps the unsafe prefix to "")
(let ((scm (jolt-analyze-emit-form
             (jolt-ce-read "(defn dd [^double x] (* x x))") "user")))
  (if (let loop ((i 0))
        (cond ((> (+ i 3) (string-length scm)) #f)
              ((string=? (substring scm i (+ i 3)) "#3%") #t)
              (else (loop (+ i 1)))))
      (begin (printf "  FAIL   ^double emission contains #3%\n")
             (set! failures (+ failures 1)))
      (printf "  ok     ^double emission carries no #3% (target-prims :gambit)\n")))

;; every local the back end writes for this target carries the $R escape
;; (names.clj munge-name, target-prims :unhygienic-syntax-rules?). The seed's
;; compiled code calls seq.ss's jolt-n< with these locals in this same unit, and
;; Gambit's syntax-rules is not hygienic: spelled a and x, jolt-n<'s variadic
;; rule rebinds a around the last operand, so (< 0 x a) with a = 10, x = 5 was
;; #f, and its fast path called a local named number? in place of the global.
;; Pinned as text: eval'd code calls eval-fns.ss's function twins, not the
;; macros, so only a unit-compiled form shows the difference itself.
(let ((scm (jolt-analyze-emit-form
             (jolt-ce-read "(defn lt3 [a x number?] (< 0 x a))") "user"))
      (has? (lambda (s sub)
              (let loop ((i 0))
                (cond ((> (+ i (string-length sub)) (string-length s)) #f)
                      ((string=? (substring s i (+ i (string-length sub))) sub) #t)
                      (else (loop (+ i 1))))))))
  (if (and (has? scm "(lambda ($Ra $Rx $Rnumber?)") (has? scm "(jolt-n< 0 $Rx $Ra)"))
      (printf "  ok     emitted locals carry $R (target-prims :unhygienic-syntax-rules?)\n")
      (begin (printf "  FAIL   emitted locals are not all $R-prefixed: ~a\n" scm)
             (set! failures (+ failures 1)))))

;; a cast on a proven double takes the inline window + flonum->fixnum (the
;; back end's :fl-arg branch); the emitted fl>=?/fl<=? and flonum->fixnum
;; are prelude-shims names on this host. Edges: the window keeps the cast's
;; results, out of it the runtime cast still answers.
(check "(let [f (fn [^double d] (long d)) i (fn [^double d] (int d)) c (fn [^double d] (char d)) u (fn [^double d] (unchecked-int d)) m (fn [t] (try (t) (catch IllegalArgumentException e (ex-message e))))] [(f 2.9) (f -2.9) (f 1.152921504606847E18) (f ##NaN) (i 2147483647.0) (m (fn [] (i 2147483647.9))) (int (c 55295.0)) (int (c 55296.0)) (u 4294967296.5)])"
       "[2 -2 1152921504606846976 0 2147483647 \"Value out of range for int: 2.1474836479E9\" 55295 55296 2147483647]")

;; outside the window a primitive double takes the cast's -prim entry and a boxed
;; one the helper: RT's two overloads differ on NaN and on a fractional edge.
(check "(let [b (fn [^double d] (byte d)) c (fn [^double d] (char d)) m (fn [t] (try (t) (catch IllegalArgumentException e (ex-message e))))] [(m (fn [] (b ##NaN))) (m (fn [] (b 127.9))) (m (fn [] (c ##NaN))) (byte (identity ##NaN)) (byte (identity 127.9)) (m (fn [] (byte (identity ##Inf)))) (m (fn [] (byte (float ##NaN))))])"
       "[\"Value out of range for byte: NaN\" \"Value out of range for byte: 127.9\" \"Value out of range for char: NaN\" 0 127 \"Value out of range for long: Infinity\" \"Value out of range for byte: NaN\"]")

;; a def that shadows a clojure.core name compiles, and warns on stderr the way
;; the JVM does. The warning goes through *err*, whose default is a port-writer
;; jhost with no host methods on this target: dispatching write on it threw, so
;; every such def failed to compile here (ns.ss ns-err-println).
(let* ((ep (open-output-string))
       (v (parameterize ((current-error-port ep))
            (guard (e (#t "THREW"))
              (jolt-pr-readable (jolt-compile-eval "(defn vals [] 1)" "user")))))
       (err (get-output-string ep))
       (want "WARNING: vals already refers to: #'clojure.core/vals in namespace: user, being replaced by: #'user/vals\n"))
  (if (and (string=? v "#'user/vals") (string=? err want))
      (printf "  ok     (defn vals [] 1) => ~a, warned on stderr\n" v)
      (begin (printf "  FAIL   (defn vals [] 1): got ~s with stderr ~s\n" v err)
             (set! failures (+ failures 1)))))
(check "(vals)" "1")

;; jolt.ffi/pointer-fn has no gambit lowering (no ffi tier here): the binding
;; defines, scalar or by-value, and calling it raises an exception jolt can
;; catch, naming the form and the target. Not a Chez capture: on Chez the same
;; call through a NULL pointer raises NullPointerException instead.
(check "(def pf (jolt.ffi/__cfn-pointer [:int64] :int64))" "#'user/pf")
(check "(def pb (jolt.ffi/__cfn-pointer [[:by-value [:struct [[:a :int]]]]] :int64))" "#'user/pb")
(check "(try (pf 1 2) (catch Throwable t (ex-message t)))"
       "\"jolt.ffi/pointer-fn: ffi is unsupported on the gambit target\"")
(check "(try (pb 1 2) (catch UnsupportedOperationException t (ex-message t)))"
       "\"jolt.ffi/pointer-fn: ffi is unsupported on the gambit target\"")

;; A by-value jolt.ffi callback has no gambit lowering (no ffi tier here, and no
;; define-ftype): making one raises an exception jolt can catch, naming the form
;; and the target, for a struct argument and a struct result alike. Not a Chez
;; capture: on Chez the same forms build a callback.
(check "(try (jolt.ffi/__ccallable (fn [p] 0) [[:by-value [:struct [[:a :int]]]]] :int) (catch UnsupportedOperationException t (ex-message t)))"
       "\"jolt.ffi/foreign-callable: ffi is unsupported on the gambit target\"")
(check "(try (jolt.ffi/__ccallable (fn [d] nil) [:int] [:by-value [:struct [[:a :int]]]]) (catch Throwable t (ex-message t)))"
       "\"jolt.ffi/foreign-callable: ffi is unsupported on the gambit target\"")

;; A host call on a receiver whose class the compiler knows casts its argument
;; at the call site with the checkcast's wording; one through an untyped local
;; reaches the method, which refuses with Class.cast's (records-interop.ss).
(check "(try (let [e (Exception. \"o\")] (.addSuppressed e \"s\")) (catch ClassCastException c (ex-message c)))"
       "\"class java.lang.String cannot be cast to class java.lang.Throwable (java.lang.String and java.lang.Throwable are in module java.base of loader 'bootstrap')\"")
(check "(try ((fn [e x] (.addSuppressed e x)) (Exception. \"o\") \"s\") (catch ClassCastException c (ex-message c)))"
       "\"Cannot cast java.lang.String to java.lang.Throwable\"")
(check "(try (.compareTo \"a\" 1) (catch ClassCastException c (ex-message c)))"
       "\"class java.lang.Long cannot be cast to class java.lang.String (java.lang.Long and java.lang.String are in module java.base of loader 'bootstrap')\"")

;; instance? on jolt's own collections answers from the class graph, which a
;; resolved call's argument cast relies on ((String/join "," [...]) casts the
;; vector to Iterable)
(check "[(mapv #(instance? % [1]) [java.util.List clojure.lang.IPersistentVector java.util.Collection Iterable java.util.RandomAccess]) (mapv #(instance? Iterable %) [(list 1) {:a 1} #{1} (seq [1]) (range 3)])]"
       "[[true true true true true] [true true true true true]]")

;; The JDK signature table's methods (records-interop.ss) dispatch here too:
;; String.compareTo and the strip family, a number's compareTo, the boxed
;; numbers' and Character's valueOf, String/valueOf, and java.util.UUID's
;; statics and compareTo, each answering what the Chez build answers.
(check "((fn [x y] (.compareTo x y)) \"a\" \"c\")"
       "-2")
(check "(try ((fn [x y] (.compareTo x y)) \"a\" 1) (catch ClassCastException c (ex-message c)))"
       "\"Cannot cast java.lang.Long to java.lang.String\"")
(check "[((fn [x y] (.compareTo x y)) 1 2) ((fn [x y] (.compareTo x y)) 2.5 1.5) ((fn [x y] (.compareTo x y)) 1/2 1) (.compareTo 3 3)]"
       "[-1 1 -1 0]")
(check "(try ((fn [x y] (.compareTo x y)) 1 \"a\") (catch ClassCastException c (ex-message c)))"
       "\"Cannot cast java.lang.String to java.lang.Long\"")
(check "(try (let [x (Long/valueOf 1)] (.compareTo x \"a\")) (catch ClassCastException c (ex-message c)))"
       "\"class java.lang.String cannot be cast to class java.lang.Long (java.lang.String and java.lang.Long are in module java.base of loader 'bootstrap')\"")
(check "[(Long/valueOf \"12\") (Long/valueOf 7) (Long/decode \"0x10\") (Double/valueOf \"1.5\") (Double/valueOf 2.0) (Character/valueOf \\a) (String/valueOf 12)]"
       "[12 7 16 1.5 2.0 \\a \"12\"]")
;; a static call no overload fits takes the Reflector's member: a Double fits
;; neither Long.valueOf(long) nor (String)
(check "(try (Long/valueOf (Double/valueOf \"1\")) (catch IllegalArgumentException e (ex-message e)))"
       "\"No matching method valueOf found taking 1 args\"")
;; compareTo of nil is the method's NullPointerException, resolved or not
(check "(try (.compareTo (java.util.UUID/fromString \"1-1-1-1-1\") nil) (catch NullPointerException e (ex-message e)))"
       "\"Cannot read field \\\"mostSigBits\\\" because \\\"val\\\" is null\"")
(check "[(try ((fn [x y] (.compareTo x y)) 1 nil) (catch NullPointerException e (ex-message e))) (try ((fn [x y] (.compareTo x y)) \"a\" nil) (catch NullPointerException e (ex-message e)))]"
       "[\"Cannot read field \\\"value\\\" because \\\"anotherLong\\\" is null\" \"Cannot read field \\\"value\\\" because \\\"anotherString\\\" is null\"]")
;; a constructor handed a nil cause has set it: initCause refuses after
(check "(try (.initCause (Exception. \"o\" nil) (Exception. \"b\")) (catch IllegalStateException e (ex-message e)))"
       "\"Can't overwrite cause with java.lang.Exception: b\"")
;; a throwable's toString is Throwable's, ExceptionInfo's with its data
(check "[(str (Exception. \"b\")) (.toString (Exception. \"b\")) (str (ex-info \"x\" {:a 1})) (str (RuntimeException.))]"
       "[\"java.lang.Exception: b\" \"java.lang.Exception: b\" \"clojure.lang.ExceptionInfo: x {:a 1}\" \"java.lang.RuntimeException\"]")
(check "(str (java.util.UUID/fromString \"1-1-1-1-1\"))"
       "\"00000001-0001-0001-0001-000000000001\"")
(check "(class (java.util.UUID/randomUUID))"
       "java.util.UUID")
(check "(.compareTo (java.util.UUID/fromString \"00000000-0000-0000-0000-000000000001\") (java.util.UUID/fromString \"00000000-0000-0000-0000-000000000002\"))"
       "-1")
(check "(try ((fn [x y] (.compareTo x y)) (java.util.UUID/randomUUID) \"a\") (catch ClassCastException c (ex-message c)))"
       "\"Cannot cast java.lang.String to java.util.UUID\"")
(check "[(.strip \" a \") (.stripLeading \" a \") (.stripTrailing \" a \") (.intern \"a\")]"
       "[\"a\" \"a \" \" a\" \"a\"]")

;; with-precision binds *math-context* to a java.math.MathContext, so the
;; class (and RoundingMode's constants) must construct here too, though this
;; target has no BigDecimal for the context to round
(check "(with-precision 5 (+ 1 2))" "3")
(check "(with-precision 5 :rounding FLOOR (str *math-context*))" "\"precision=5 roundingMode=FLOOR\"")
(check "[(str (java.math.MathContext. 7 java.math.RoundingMode/HALF_EVEN)) (= java.math.MathContext/DECIMAL32 (java.math.MathContext. \"precision=7 roundingMode=HALF_EVEN\")) (.getPrecision (java.math.MathContext. 3)) (class (java.math.MathContext. 3))]"
       "[\"precision=7 roundingMode=HALF_EVEN\" true 3 java.math.MathContext]")
(check "(try (java.math.MathContext. -1) (catch IllegalArgumentException e (ex-message e)))" "\"Digits < 0\"")

;; delay: single-threaded here, but forced once and cached like the JVM's
(check "(let [n (atom 0) d (delay (swap! n inc) :v)] [(delay? d) (realized? d) @d @d (force d) (realized? d) @n])"
       "[true false :v :v :v true 1]")
(check "(let [d (delay (throw (ex-info \"boom\" {})))] [(try @d (catch Exception e (ex-message e))) (try @d (catch Exception e (ex-message e)))])"
       "[\"boom\" \"boom\"]")
(check "(clojure.string/replace (pr-str (delay 1)) #\"0x[0-9a-f]+\" \"0x\")" "\"#object[clojure.lang.Delay 0x {:status :pending, :val nil}]\"")
(check "(let [d (delay 1)] @d (clojure.string/replace (pr-str d) #\"0x[0-9a-f]+\" \"0x\"))" "\"#object[clojure.lang.Delay 0x {:status :ready, :val 1}]\"")
(check "(force 5)" "5")

;; require of a namespace the image already holds: aliases and refers, loads
;; nothing. One it does not hold says it cannot be loaded here.
(check "(do (require '[clojure.string :as s]) (s/upper-case \"ab\"))" "\"AB\"")
(check "(do (require '[clojure.set :refer [union]]) (union #{1} #{2}))" "#{1 2}")
(check "(do (use 'clojure.walk) (keywordize-keys {\"a\" 1}))" "{:a 1}")
(check "(try (require 'no.such.lib) (catch Exception e (ex-message e)))"
       "\"Could not locate no.such.lib: this target loads no source at runtime\"")

;; the array primitives the back end emits for a hinted aget report the absent
;; capability instead of an unbound Scheme global
(check "(try ((fn [^ints a] (aget a 0)) nil) (catch Exception e (ex-message e)))"
       "\"clojure.core/aget is unsupported on the gambit target: arrays are not wired up on this target (java/natives-array.ss)\"")

;; the boxed numbers' bounds and parsers, as Chez registers them
(check "[Long/MAX_VALUE Long/MIN_VALUE Integer/MAX_VALUE Integer/MIN_VALUE]"
       "[9223372036854775807 -9223372036854775808 2147483647 -2147483648]")
(check "[(Integer/parseInt \"42\") (Integer/parseInt \"ff\" 16) (Integer/valueOf \"-7\")]" "[42 255 -7]")
(check "(try (Integer/parseInt \"3000000000\") (catch NumberFormatException e :nfe))" ":nfe")

;; the vars a session binds once (repl-main.ss): what one text set!s the next finds,
;; *ns* included, and it is over with the session
(jolt-with-entry-vars
  (lambda ()
    (check "(set! *print-length* 2)" "2")
    (check "(range 5)" "(0 1 ...)")
    (check "(set! *print-length* nil)" "nil")
    (check "{:a/b 1 :a/c 2}" "#:a{:b 1, :c 2}")
    (check "(do (set! *ns* (create-ns 'zork)) (clojure.core/str clojure.core/*ns*))" "\"zork\"")))
(check "[*print-length* {:a/b 1 :a/c 2} (str *ns*)]" "[nil {:a/b 1, :a/c 2} \"user\"]")
(check "(try (set! *print-length* 2) (catch IllegalStateException e (ex-message e)))"
       "\"Can't change/establish root binding of: *print-length* with set\"")

;; String.repeat, compiled for a known String, and StringBuilder's
(check "[(.repeat \"ab\" 3) (.repeat \"\" 5) (str (.repeat (StringBuilder. \"x\") \"ab\" 2))]" "[\"ababab\" \"\" \"xabab\"]")
(check "(try (.repeat \"ab\" -1) (catch IllegalArgumentException e (ex-message e)))" "\"count is negative: -1\"")

;; clojure.core's docs reach a var that is defined after them, and make none of a
;; name this target does not have
(check "[(mapv (fn [v] (string? (:doc (meta v)))) [#'eval #'load-string #'parse-uuid]) (resolve 'load-file) (resolve 'clojure.java.io/reader)]" "[[true true true] nil nil]")

(printf "eval-test: ~a failure(s)\n" failures)
(if (= failures 0)
    (begin (display "eval-test: PASS — jolt compiles and evaluates on native gsi\n") (exit 0))
    (exit 1))

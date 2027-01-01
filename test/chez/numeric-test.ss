;; Hint-directed fast arithmetic (jolt.passes.numeric). A ^double/^long param hint
;; (or a float literal) drives Chez fl* / long-op emission instead of generic arithmetic;
;; un-hinted integer code stays generic (arbitrary-precision preserved). The pass
;; runs in run-passes with optimization OFF, so this is the open-build path. Run:
;;   chez --script test/chez/numeric-test.ss

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred) (set! total (+ total 1)) (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

(define (has? s sub)
  (let ((ns (string-length s)) (nsub (string-length sub)))
    (let loop ((i 0))
      (cond ((> (+ i nsub) ns) #f)
            ((string=? (substring s i (+ i nsub)) sub) #t)
            (else (loop (+ i 1)))))))

;; analyze + run-passes (optimization OFF — the always-on numeric pass still runs)
;; + emit one form to a Scheme string.
(define (emitf ns str)
  (let-values (((f j) (rdr-read-form str 0 (string-length str))))
    (let ((ctx (make-analyze-ctx ns)))
      (jolt-ce-emit (jolt-ce-run-passes (jolt-ce-analyze ctx f) ctx)))))
(define (ev s) (jolt-compile-eval s "u"))

;; --- emission: ^double -> fl-ops, ^long -> long-ops ---
(let ((e (emitf "u" "(fn* ([^double a ^double b] (+ (* a a) (* b b))))")))
  (ok "double + lowers to fl+" (has? e "(#3%fl+"))
  (ok "double * lowers to fl*" (has? e "(#3%fl*"))
  (ok "double arith is NOT generic +" (not (has? e "(jolt-invoke"))))

(ok "long + lowers to jolt-l+"        (has? (emitf "u" "(fn* ([^long a ^long b] (+ a b)))") "(jolt-l+"))
(ok "long * lowers to jolt-l*"        (has? (emitf "u" "(fn* ([^long a ^long b] (* a b)))") "(jolt-l*"))
(ok "double < lowers to fl<?"     (has? (emitf "u" "(fn* ([^double x] (< x 1.0)))") "(#3%fl<?"))
;; ^long comparisons / inc / dec / quot use the jolt-l* fast-path-with-fallback
;; helpers so a full 64-bit operand (past the 61-bit fixnum range) is handled.
(ok "long < lowers to jolt-l<"    (has? (emitf "u" "(fn* ([^long a ^long b] (< a b)))") "(jolt-l<"))
(ok "long inc lowers to jolt-l-inc" (has? (emitf "u" "(fn* ([^long n] (inc n)))") "(jolt-l-inc"))
(ok "double inc lowers to fl+ 1.0" (has? (emitf "u" "(fn* ([^double x] (inc x)))") "(#3%fl+"))
(ok "long dec lowers to jolt-l-dec" (has? (emitf "u" "(fn* ([^long n] (dec n)))") "(jolt-l-dec"))
;; An :if test built from zero?/pos?/neg? or a two-argument = needs no
;; jolt-truthy?: native-op picks their /i forms on Chez, which return what the
;; registered procedure returns, a Scheme boolean. nth answers a value, so it
;; keeps the wrapper.
(for-each
 (lambda (op)
   (let ((e (emitf "u" (string-append "(fn* ([j] (if " (car op) " 1 2)))"))))
     (ok (string-append (car op) " in an if test emits " (cdr op) " bare")
         (and (has? e (string-append "(" (cdr op))) (not (has? e "(jolt-truthy?"))))))
 '(("(zero? j)" . "jolt-zero?/i") ("(pos? j)" . "jolt-pos?/i")
   ("(neg? j)" . "jolt-neg?/i") ("(= j 0)" . "jolt=2/i")))
(ok "nth in an if test keeps jolt-truthy?"
    (has? (emitf "u" "(fn* ([v j] (if (nth v j) 1 2)))") "(jolt-truthy?"))
(ok "an unwrapped zero? test still answers past the fixnum path"
    (jolt= ((ev "(fn* ([xs] (mapv (fn* ([j] (if (zero? j) :z :n))) xs)))") (ev "[0 0.0 1/2 100000000000000000000N -0.0]"))
           (ev "[:z :z :n :n :z]")))
(ok "an unwrapped = test compares a non-fixnum"
    (jolt= ((ev "(fn* ([xs] (mapv (fn* ([j] (if (= j :k) 1 2))) xs)))") (ev "[:k \"k\" nil 0]"))
           (ev "[1 2 2 2]")))
;; GENERIC (unproven) inc/dec open-code the number fast path like jolt-n+ —
;; not a jolt-inc procedure call. Value position keeps the (decorated) proc.
(let ((e (emitf "u" "(fn* ([x] (inc x)))")))
  (ok "generic inc open-codes via jolt-n-inc" (has? e "(jolt-n-inc"))
  (ok "generic inc is not a jolt-inc call"    (not (has? e "(jolt-inc"))))
(ok "generic dec open-codes via jolt-n-dec" (has? (emitf "u" "(fn* ([x] (dec x)))") "(jolt-n-dec"))
(ok "value-position inc stays the jolt-inc proc" (has? (emitf "u" "(fn* ([xs] (map inc xs)))") "jolt-inc"))
;; semantics through the open-coded path: bignum promotion (unhinted code keeps
;; arbitrary precision), flonum contagion, and the bigdec fallback all hold.
(ok "generic inc promotes past the fixnum boundary"
    (jolt= ((ev "(fn* ([x] (inc x)))") 1152921504606846975) 1152921504606846976))
(ok "generic dec promotes past the negative fixnum boundary"
    (jolt= ((ev "(fn* ([x] (dec x)))") -1152921504606846976) -1152921504606846977))
(ok "generic inc of a flonum stays flonum"
    (jolt= ((ev "(fn* ([x] (inc x)))") 2.5) 3.5))
(ok "generic inc of a bigdec routes to the decorated proc"
    (let ((r ((ev "(fn* ([x] (inc x)))") (ev "1.5M")))) (and (jbigdec? r) (jolt= r (ev "2.5M")))))
;; unchecked-* WRAP to signed 64 bits (Java long), so they emit the wrapping
;; jolt-unc* helpers, not the raising fx ops.
(ok "unchecked-add lowers to jolt-uncadd2" (has? (emitf "u" "(fn* ([^long n] (unchecked-add n 1)))") "(jolt-uncadd2"))
(ok "long quot lowers to jolt-l-quot" (has? (emitf "u" "(fn* ([^long a ^long b] (quot a b)))") "(jolt-l-quot"))
(ok "double == lowers to fl=?"    (has? (emitf "u" "(fn* ([^double a ^double b] (== a b)))") "(#3%fl=?"))

;; integer literal in a double op is coerced to a flonum (fl+ never sees an exact int)
(let ((e (emitf "u" "(fn* ([^double x] (+ x 1)))")))
  (ok "double op with int literal coerces it to 1.0" (and (has? e "(#3%fl+") (has? e "1.0"))))

;; let init kind propagates: d is double from (* x x)
(let ((e (emitf "u" "(fn* ([^double x] (let [d (* x x)] (+ d 1.0))))")))
  (ok "let-bound double propagates (fl* then fl+)" (and (has? e "(#3%fl*") (has? e "(#3%fl+"))))

;; --- loop-carried variable typing (round 2) ---
;; a double accumulator types via fixpoint, so its recur arithmetic is fl-ops.
(let ((e (emitf "u" "(fn* ([] (loop [acc 0.0 i 0] (if (< i 5) (recur (+ acc 1.5) (inc i)) acc))))")))
  (ok "loop double accumulator lowers (+ acc 1.5) to fl+" (has? e "(#3%fl+")))
;; a literal-init integer accumulator is now :long-typed (its init fits the fixnum
;; range), so (* acc i) -> jolt-l*, which throws on 64-bit overflow rather than promoting.
(let ((e (emitf "u" "(fn* ([] (loop [acc 1 i 1] (if (< i 25) (recur (* acc i) (inc i)) acc))))")))
  (ok "loop integer accumulator IS long-specialized" (has? e "(jolt-l*")))
;; a literal-init increment counter is now :long-typed — JVM loop semantics: a
;; literal-init loop var is a primitive long (when the literal fits the fixnum
;; range), so (inc i) -> jolt-l-inc and the counter's compare -> jolt-l<.
(let ((e (emitf "u" "(fn* ([] (loop [i 0] (if (< i 5) (recur (inc i)) i))))")))
  (ok "literal-init increment counter IS long-typed" (has? e "(jolt-l-inc"))
  (ok "literal-init counter compare lowers to jolt-l<" (has? e "(jolt-l<")))
;; a NEGATIVE literal-init loop var is also :long-typed: the fixnum range is
;; asymmetric ([-2^60, 2^60-1]), so a negative int literal in range seeds :long and
;; (inc i) -> jolt-l-inc exactly as a positive literal does. Guards fixnum-min, which
;; was once (- fixnum-max (inc fixnum-max)) = -1 and silently kept negative inits generic.
(let ((e (emitf "u" "(fn* ([] (loop [i -5] (if (< i 0) (recur (inc i)) i))))")))
  (ok "negative literal-init counter IS long-typed" (has? e "(jolt-l-inc"))
  (ok "negative literal-init counter compare lowers to jolt-l<" (has? e "(jolt-l<"))
  ;; runtime via a BARE top-level loop (an immediate `((fn* …))` call wraps in
  ;; jolt-invoke0 and de-specializes; a bare loop seeds :long and exercises the path).
  (ok "negative literal-init counter runtime: counts -5..0 to 0"
      (= 0 (jnum->exact (ev "(loop [i -5] (if (< i 0) (recur (inc i)) i))")))))
;; a literal-init multiplicative accumulator (and its counter) are now :long too:
;; (* acc i) -> jolt-l*, which THROWS on 64-bit overflow rather than promoting to bignum.
(let ((e (emitf "u" "(fn* ([] (loop [acc 1 i 0] (if (< i 100) (recur (* acc i) (inc i)) acc))))")))
  (ok "counter beside a * accumulator: counter IS long-typed" (has? e "(jolt-l-inc"))
  (ok "the * accumulator IS long-specialized" (has? e "(jolt-l*")))
;; an immediately-INVOKED ((fn* ([] (loop …)))) now specializes too: an-invoke descends
;; into its :fn child (the loop lives there), so the literal-init slots seed :long and
;; (* acc i) -> jolt-l*. This was the WP-B fixpoint gap — a 2-var accumulator loop wrapped in
;; a ((fn* …)) stayed generic while the bare/non-invoked form specialized.
(let ((e (emitf "u" "((fn* ([] (loop [acc 1 i 1] (if (< i 100) (recur (* acc i) (inc i)) acc)))))")))
  (ok "INVOKED 2-var accumulator: the * IS long-specialized (acc1 i1, exact failing shape)" (has? e "(jolt-l*"))
  (ok "INVOKED 2-var accumulator: the counter IS jolt-l-inc" (has? e "(jolt-l-inc")))
(let ((e (emitf "u" "((fn* ([] (loop [acc 2 i 1] (if (< i 100) (recur (* acc i) (inc i)) acc)))))")))
  (ok "INVOKED 2-var accumulator: the * IS long-specialized (acc2 i1, the discriminating probe)" (has? e "(jolt-l*")))
;; a literal-init accumulator whose product leaves the fixnum range throws a CATCHABLE
;; ArithmeticException (JVM loop semantics: a primitive-long loop var overflows rather
;; than promoting to bignum). Asserted with a jolt-level try/catch INSIDE the evaluated
;; form: the raw fx condition converts to ArithmeticException on jolt's normal exception
;; path, but escapes a Scheme-level (guard ...) around ev — the harness's eval runs the
;; compiled body outside the converter, so an outer guard never unwinds (process exit).
(ok "literal-init * accumulator overflow throws catchable ArithmeticException"
    (eq? (ev "(try (loop [acc 1 i 1] (if (< i 100) (recur (* acc i) (inc i)) acc)) (catch ArithmeticException e :overflow))")
         (keyword #f "overflow")))
;; same loop wrapped in an immediately-invoked ((fn* …)) now ALSO overflows — before the
;; an-invoke fix this stayed generic, promoted to bignum, and returned 99!.
(ok "INVOKED * accumulator overflow throws (exact failing shape)"
    (eq? (ev "(try ((fn* ([] (loop [acc 1 i 1] (if (< i 100) (recur (* acc i) (inc i)) acc))))) (catch ArithmeticException e :overflow))")
         (keyword #f "overflow")))
;; the discriminating probe shape: same structure, acc seeded 2 instead of 1. Same result.
(ok "INVOKED * accumulator overflow throws (acc2 i1 probe shape)"
    (eq? (ev "(try ((fn* ([] (loop [acc 2 i 1] (if (< i 100) (recur (* acc i) (inc i)) acc))))) (catch ArithmeticException e :overflow))")
         (keyword #f "overflow")))
(ok "increment counter runtime: counts to 1000"
    (= 1000 (jnum->exact (ev "((fn* ([] (loop [i 0] (if (< i 1000) (recur (inc i)) i)))))"))))
;; a literal-init loop var beside a BIGNUM literal operand stays generic: the fx ops
;; take only fixnums, so a bignum-literal operand blocks :long and arbitrary precision
;; is preserved ((+ 5 Long/MAX) is a bignum, exactly as (let [i 5] ...) gives).
(let ((e (emitf "u" "(fn* ([] (loop [i 5] (+ i 9223372036854775807))))")))
  (ok "loop var + bignum literal: the + is NOT long-typed" (not (has? e "(jolt-l+"))))
(ok "loop var + bignum literal stays exact (bignum)"
    (jolt-truthy? (ev "(< 9223372036854775807 ((fn* ([] (loop [i 5] (+ i 9223372036854775807))))))")))
;; A ^long counter overflows at 2^63, where the reference does — not at the 2^60
;; Chez fixnum edge. Values between the two are ordinary longs and must compute:
;; inc/dec bound their result the same way +/-/* do (jolt-l-checked).
(ok "^long inc past the fixnum edge computes (not an overflow)"
    (= 1152921504606846976
       (jnum->exact (ev "((fn* ([^long i] (inc i))) 1152921504606846975)"))))
(ok "^long inc past Long/MAX throws catchable ArithmeticException"
    (eq? (ev "(try ((fn* ([^long i] (inc i))) 9223372036854775807) (catch ArithmeticException e :overflow))")
         (keyword #f "overflow")))
(ok "^long dec past Long/MIN throws catchable ArithmeticException"
    (eq? (ev "(try ((fn* ([^long i] (dec i))) -9223372036854775808) (catch ArithmeticException e :overflow))")
         (keyword #f "overflow")))

;; --- n-ary (3+) operands over a BINARY fast-path op ---
;; +/-/*/min/max are variadic in Clojure, but every fast-path op they lower to is
;; binary: jolt-l+ is a 2-arg macro (3 operands is an expansion-time syntax error,
;; not a runtime one) and jolt-uncadd2 a 2-arg proc. N operands therefore lower as
;; a LEFT FOLD of the binary op, which is also the reference semantics: (+ a b c)
;; is (+ (+ a b) c), so each step overflow-checks separately.
(let ((e (emitf "u" "(fn* ([^long a ^long b ^long c] (+ a b c)))")))
  (ok "3-arg long + folds into nested binary jolt-l+" (has? e "(jolt-l+ (jolt-l+ ")))
(let ((e (emitf "u" "(fn* ([^long a ^long b ^long c] (- a b c)))")))
  (ok "3-arg long - folds LEFT (not right)" (has? e "(jolt-l- (jolt-l- ")))
(let ((e (emitf "u" "(fn* ([^long a ^long b ^long c ^long d] (* a b c d)))")))
  (ok "4-arg long * folds into three nested jolt-l*" (has? e "(jolt-l* (jolt-l* (jolt-l* ")))
(let ((e (emitf "u" "(fn* ([^long a ^long b ^long c] [(min a b c) (max a b c)]))")))
  (ok "3-arg long min folds" (has? e "(jolt-l-min (jolt-l-min "))
  (ok "3-arg long max folds" (has? e "(jolt-l-max (jolt-l-max ")))
;; an integer literal is a long operand like any other — this is the shape that
;; made a 2-operand call go n-ary without any extra hint.
(let ((e (emitf "u" "(fn* ([^long a ^long b] (+ a b 5)))")))
  (ok "^long params plus an int literal folds" (has? e "(jolt-l+ (jolt-l+ ")))
;; the double specializations fold the same way (fl+ is variadic in Chez, but one
;; lowering rule beats two).
(let ((e (emitf "u" "(fn* ([^double a ^double b ^double c] (+ a b c)))")))
  (ok "3-arg double + folds into nested binary fl+" (has? e "(#3%fl+ (#3%fl+ ")))
;; unchecked-add is strictly 2-arg (jolt-985, matching JVM Clojure): a 3-arg call
;; must NOT fold into nested jolt-uncadd2, whereas nested 2-arg calls specialize.
(let ((e (emitf "u" "(fn* ([^long a ^long b ^long c] (unchecked-add a b c)))")))
  (ok "3-arg unchecked-add does not fold into nested jolt-uncadd2" (not (has? e "(jolt-uncadd2 (jolt-uncadd2 "))))
(let ((e (emitf "u" "(fn* ([^long a ^long b ^long c] (unchecked-add (unchecked-add a b) c)))")))
  (ok "nested 2-arg unchecked-add emits nested jolt-uncadd2" (has? e "(jolt-uncadd2 (jolt-uncadd2 ")))
;; comparisons keep their own expansion: (< a b c) is (and (< a b) (< b c)), which
;; is a chain over the ORIGINAL operands, not a fold over the previous result.
(let ((e (emitf "u" "(fn* ([^long a ^long b ^long c] (< a b c)))")))
  (ok "3-arg long < still expands to an and-chain" (has? e "(and (jolt-l< "))
  (ok "3-arg long < does NOT fold" (not (has? e "(jolt-l< (jolt-l< "))))
;; UNHINTED < > <= >= (seq.ss define-n-cmp) test fixnum? first and compare with an
;; inline fx op, then any number with the generic op, then the jolt-lt2 family.
;; The emitted call is the macro; its expansion carries the fx compare.
(let ((e (emitf "u" "(fn* ([n] (<= n 1)))")))
  (ok "unhinted <= emits jolt-n<=" (has? e "(jolt-n<= "))
  (ok "unhinted <= expands to an inline fx<=?"
      (has? (format "~s" (expand (read (open-input-string e)))) "fx<=?")))
;; every arm answers as the JVM does: [(< a b) (> a b) (<= a b) (>= a b)]
(jolt-compile-eval "(def cmp4 (fn* ([a b] [(< a b) (> a b) (<= a b) (>= a b)])))" "u")
(for-each
  (lambda (c)
    (ok (string-append "unhinted compare " (car c))
        (jolt= (ev (string-append "(cmp4 " (car c) ")")) (ev (cadr c)))))
  '(("1 2" "[true false true false]")
    ("2 2" "[false false true true]")
    ("-3 -7" "[false true false true]")
    ;; Chez fixnum extremes, then the first bignums past them (still Longs on the JVM)
    ("1152921504606846975 -1152921504606846976" "[false true false true]")
    ("1152921504606846975 1152921504606846976" "[true false true false]")
    ("-1152921504606846977 -1152921504606846976" "[true false true false]")
    ("9223372036854775807 1267650600228229401496703205376N" "[true false true false]")
    ("1267650600228229401496703205376N 1267650600228229401496703205376N" "[false false true true]")
    ("1 1.0" "[false false true true]")
    ("0.0 -0.0" "[false false true true]")
    ("##NaN 1" "[false false false false]")
    ("1 ##NaN" "[false false false false]")
    ("##NaN ##NaN" "[false false false false]")
    ("##Inf 9223372036854775807" "[false true false true]")
    ("##-Inf -1267650600228229401496703205376N" "[true false true false]")
    ("1/3 1/2" "[true false true false]")
    ("1/2 0.5" "[false false true true]")
    ("1.5M 2" "[true false true false]")
    ("2.0M 2" "[false false true true]")
    ("(float 1.5) 1.5" "[false false true true]")
    ("(float 0.1) 0.1" "[false true false true]")
    ("3 (float 2.5)" "[false true false true]")))
;; the flonum arm (both operands doubles) answers as generic < does for every pair:
;; NaN on either side is false for all four, -0.0 = 0.0, infinities are ordered.
(ok "unhinted <= expands to an inline fl<=? arm"
    (has? (format "~s" (expand (read (open-input-string (emitf "u" "(fn* ([x] (<= x 1.5)))"))))) "fl<=?"))
(for-each
  (lambda (c)
    (ok (string-append "unhinted double compare " (car c))
        (jolt= (ev (string-append "(cmp4 " (car c) ")")) (ev (cadr c)))))
  '(("1.5 2.5" "[true false true false]")
    ("2.5 2.5" "[false false true true]")
    ("-1.5 -7.25" "[false true false true]")
    ("##NaN 1.0" "[false false false false]")
    ("1.0 ##NaN" "[false false false false]")
    ("##NaN ##NaN" "[false false false false]")
    ("##NaN ##Inf" "[false false false false]")
    ("##-Inf ##NaN" "[false false false false]")
    ("-0.0 0.0" "[false false true true]")
    ("-0.0 -0.0" "[false false true true]")
    ("0.0 0.0" "[false false true true]")
    ("##Inf ##Inf" "[false false true true]")
    ("##-Inf ##-Inf" "[false false true true]")
    ("##-Inf ##Inf" "[true false true false]")
    ("##Inf 1.7976931348623157E308" "[false true false true]")
    ("##-Inf -1.7976931348623157E308" "[true false true false]")
    ("4.9E-324 0.0" "[false true false true]")
    ("2.5 3" "[true false true false]")
    ("3 2.5" "[false true false true]")
    ("3.0 3" "[false false true true]")
    ("-0.0 0" "[false false true true]")
    ("##NaN 0" "[false false false false]")
    ("0 ##NaN" "[false false false false]")
    ("(float 2.5) 2.5" "[false false true true]")))
(ok "unhinted 3-arg compare chains stop at a NaN"
    (jolt= (ev "(let [f (fn* ([a b c] [(< a b c) (<= a b c) (> c b a) (>= c b a)]))] (f 1.0 ##NaN 2.0))")
           (ev "[false false false false]")))
;; three-arg chains over the original operands, with a fixnum/bignum/double mix
(ok "unhinted 3-arg compare chains"
    (jolt= (ev "(let [f (fn* ([a b c] [(< a b c) (< a c b) (<= a a b) (> c b a) (>= b b c)]))] (f 1 2 1152921504606846976))")
           (ev "[true false true true false]")))
(ok "unhinted 3-arg compare chains over doubles"
    (jolt= (ev "(let [f (fn* ([a b c] [(< a b c) (<= a b c) (> c b a)]))] (f -0.0 0.0 2.5))")
           (ev "[false true false]")))
;; non-numbers take the jolt-lt2 family's exceptions, in either position
(for-each
  (lambda (c)
    (ok (string-append "unhinted compare throws " (car c))
        (jolt= (ev (string-append "(let [f (fn* ([a b] " (car c) "))] (try (f " (cadr c) ") (catch "
                                  (caddr c) " e :thrown)))"))
               (keyword #f "thrown"))))
  '(("(< a b)" "nil 1" "NullPointerException")
    ("(> a b)" "1 nil" "NullPointerException")
    ("(<= a b)" "nil 1.5" "NullPointerException")
    ("(>= a b)" "2 nil" "NullPointerException")
    ("(< a b)" "\"a\" 1" "ClassCastException")
    ("(> a b)" "1 \"a\"" "ClassCastException")
    ("(<= a b)" "\"a\" 1.5" "ClassCastException")
    ("(>= a b)" "2 \"a\"" "ClassCastException")
    ("(< a b)" "1.5 nil" "NullPointerException")
    ("(> a b)" "nil 2.5" "NullPointerException")
    ("(<= a b)" "1.5 \"a\"" "ClassCastException")
    ("(>= a b)" "\"a\" 2.5" "ClassCastException")))
;; runtime: values, left-associativity, and per-step overflow checking
(ok "3-arg long + runtime: 1+2+3 = 6"
    (= 6 (jnum->exact (ev "((fn* ([^long a ^long b ^long c] (+ a b c))) 1 2 3)"))))
(ok "3-arg long - runtime: 7-2-3 = 2 (left-associative)"
    (= 2 (jnum->exact (ev "((fn* ([^long a ^long b ^long c] (- a b c))) 7 2 3)"))))
(ok "3-arg long * runtime: 7*2*3 = 42"
    (= 42 (jnum->exact (ev "((fn* ([^long a ^long b ^long c] (* a b c))) 7 2 3)"))))
(ok "3-arg long min/max runtime"
    (and (= 2 (jnum->exact (ev "((fn* ([^long a ^long b ^long c] (min a b c))) 7 2 3)")))
         (= 7 (jnum->exact (ev "((fn* ([^long a ^long b ^long c] (max a b c))) 7 2 3)")))))
;; Long/MAX + 1 - 1 overflows at the FIRST step, exactly as on the JVM — a single
;; check over the whole sum would have returned Long/MAX instead.
(ok "n-ary long + overflow-checks each step, not just the result"
    (eq? (ev "(try ((fn* ([^long a ^long b ^long c] (+ a b c))) 9223372036854775807 1 -1) (catch ArithmeticException e :overflow))")
         (keyword #f "overflow")))
(ok "3-arg unchecked-add throws ArityException"
    (eq? (ev "(try ((fn* ([^long a ^long b ^long c] (unchecked-add a b c))) 9223372036854775807 1 1) (catch clojure.lang.ArityException _ :arity))")
         (keyword #f "arity")))
(ok "nested 2-arg unchecked-add runtime wraps at each step (no throw)"
    (= -9223372036854775807
       (jnum->exact (ev "((fn* ([^long a ^long b ^long c] (unchecked-add (unchecked-add a b) c))) 9223372036854775807 1 1)"))))
;; the site this regressed on: a three-term long hash mix.
(ok "three-term long hash mix runtime"
    (= 902766131
       (jnum->exact (ev "((fn* ([^long a ^long b ^long s] (+ (* a 73856093) (* b 19349663) (* s 83492791)))) 3 5 7)"))))

;; the other end of the same gap: ONE operand. (+ x)/(* x)/(min x)/(max x) are the
;; operand itself, and no fast-path op has a 1-operand form to splice it into (a
;; ^long operand is already coerced, so there is nothing left to check either).
;; - and / are NOT identities at arity 1 -- they negate and reciprocate -- and
;; every fast-path op spells those out, so they keep their call.
(let ((e (emitf "u" "(fn* ([^long a] (+ a)))")))
  (ok "arity-1 long + emits the operand, not a jolt-l+ call" (not (has? e "(jolt-l+"))))
(let ((e (emitf "u" "(fn* ([^long a] (* a)))")))
  (ok "arity-1 long * emits the operand" (not (has? e "(jolt-l*"))))
(let ((e (emitf "u" "(fn* ([^long a] (min a)))")))
  (ok "arity-1 long min emits the operand" (not (has? e "(jolt-l-min"))))
(let ((e (emitf "u" "(fn* ([^long a] (max a)))")))
  (ok "arity-1 long max emits the operand" (not (has? e "(jolt-l-max"))))
(let ((e (emitf "u" "(fn* ([^long a] (- a)))")))
  (ok "arity-1 long - still calls jolt-l- (negate, not identity)" (has? e "(jolt-l-")))
(ok "arity-1 long +/*/min/max runtime: all the operand"
    (and (= 5 (jnum->exact (ev "((fn* ([^long a] (+ a))) 5)")))
         (= 5 (jnum->exact (ev "((fn* ([^long a] (* a))) 5)")))
         (= 5 (jnum->exact (ev "((fn* ([^long a] (min a))) 5)")))
         (= 5 (jnum->exact (ev "((fn* ([^long a] (max a))) 5)")))))
(ok "arity-1 long - runtime negates" (= -5 (jnum->exact (ev "((fn* ([^long a] (- a))) 5)"))))
;; jnum->exact truncates, so the reciprocal is compared as a flonum.
(ok "arity-1 double +/min runtime: the operand; / reciprocates"
    (and (= 4 (jnum->exact (ev "((fn* ([^double a] (+ a))) 4.0)")))
         (= 4 (jnum->exact (ev "((fn* ([^double a] (min a))) 4.0)")))
         (= 0.25 (ev "((fn* ([^double a] (/ a))) 4.0)"))))

;; a ^long-seeded loop accumulator IS fx-typed (the hint is a fixnum promise, and
;; the value flows from a coerced ^long param).
(let ((e (emitf "u" "(fn* ([^long start] (loop [acc start] (if (< acc 100) (recur (inc acc)) acc))))")))
  (ok "long-seeded loop accumulator lowers (inc acc) to jolt-l-inc" (has? e "(jolt-l-inc"))
  (ok "long-seeded loop comparison lowers to jolt-l<" (has? e "(jolt-l<")))

;; --- soundness: un-hinted / integer-literal code stays generic ---
(let ((e (emitf "u" "(fn* ([a b] (+ a b)))")))
  (ok "un-hinted + stays generic (no fl/long)" (and (not (has? e "(#3%fl+")) (not (has? e "(jolt-l+")))))
(let ((e (emitf "u" "(+ 1 2)")))
  (ok "bare integer literals stay generic (arbitrary precision)" (not (has? e "(jolt-l+"))))
;; a constant float op like (+ 1.0 2.0) is const-folded to 3.0 (no op at all); a
;; float-literal-bound local is double-typed and its body op isn't foldable (a
;; local operand), so numeric specializes it.
(ok "float-literal-bound local specializes to fl+"
    (has? (emitf "u" "(fn* ([] (let [a 2.0] (+ a 3.0))))") "(#3%fl+"))
;; (/ ^long ^long) is a Ratio in Clojure, not a long -> must NOT lower to a fixnum op
(let ((e (emitf "u" "(fn* ([^long a ^long b] (/ a b)))")))
  (ok "long division is NOT specialized (stays generic /)" (not (has? e "(fx"))))

;; --- runtime values match the generic result ---
(ok "double dot: 3^2+4^2 = 25" (= 25 (jnum->exact (ev "((fn* ([^double a ^double b] (+ (* a a) (* b b)))) 3.0 4.0)"))))
(ok "long sum: 2+3 = 5"        (= 5  (jnum->exact (ev "((fn* ([^long a ^long b] (+ a b))) 2 3)"))))
(ok "double compare true"      (jolt-truthy? (ev "((fn* ([^double x] (< x 5.0))) 3.0)")))
(ok "double unary negate"      (= -5 (jnum->exact (ev "((fn* ([^double x] (- x))) 5.0)"))))
(ok "long unary negate"        (= -5 (jnum->exact (ev "((fn* ([^long a] (- a))) 5)"))))
(ok "long quot 7/2 = 3"        (= 3  (jnum->exact (ev "((fn* ([^long a ^long b] (quot a b))) 7 2)"))))
(ok "double + int literal = 4.5" (= 9 (jnum->exact (ev "((fn* ([^double x] (* (+ x 1) 2))) 3.5)"))))
(ok "loop double accumulator: 10*1.5 = 15"
    (= 15 (jnum->exact (ev "((fn* ([] (loop [acc 0.0 i 0] (if (< i 10) (recur (+ acc 1.5) (inc i)) acc)))))"))))
;; JVM loop semantics: a literal-init factorial loop is primitive-long arithmetic and
;; overflows past the fixnum range (this asserted bignum preservation before literal
;; inits seeded :long; a bignum-preserving loop now needs a non-literal generic init).
(ok "loop integer factorial overflows (literal-init loop vars are primitive longs)"
    (eq? (ev "(try ((fn* ([] (loop [acc 1 i 1] (if (< i 25) (recur (* acc i) (inc i)) acc))))) (catch ArithmeticException e :overflow))")
         (keyword #f "overflow")))
;; the bignum-preserving path still exists: an init the pass can't prove (via identity)
;; keeps the loop generic and the product exact.
(ok "factorial with unproven init stays exact (bignum preserved)"
    (jolt-truthy? (ev "(< 1000000000000000000000 ((fn* ([] (loop [acc (identity 1) i 1] (if (< i 25) (recur (* acc i) (inc i)) acc)))) ))")))
(ok "long-seeded loop accumulator counts to 100"
    (= 100 (jnum->exact (ev "((fn* ([^long start] (loop [acc start] (if (< acc 100) (recur (inc acc)) acc)))) 0)"))))

;; --- numeric return hints (round 3) ---
;; a ^double / ^long hint on a defn's name coerces the fn's value on the way out
;; (the contract); on a plain def's it does not.
(jolt-compile-eval "(def ^double dplain (fn* ([x] x)))" "u")
(ok "^double on a plain def coerces nothing" (eqv? 3 (ev "(dplain 3)")))
(jolt-compile-eval "(defn ^double dsq [x] (* x x))" "u")
(ok "^double return coerces value to a flonum" (flonum? (ev "(dsq 3)")))
(jolt-compile-eval "(defn ^long ldbl [x] (+ x x))" "u")
(ok "^long return coerces value to a fixnum" (let ((r (ev "(ldbl 5)"))) (and (fixnum? r) (= r 10))))
;; the defn macro must carry the name's return hint through to the def.
(jolt-compile-eval "(defn ^double dnsq [x] (* x x))" "u")
(ok "defn ^double return coerces to flonum" (flonum? (ev "(dnsq 4)")))

;; caller propagation: a call to a ^double-returning fn types an accumulator over it.
(let ((e (emitf "u" "(fn* ([] (loop [acc 0.0 i 0] (if (< i 3) (recur (+ acc (dsq 2.0)) (inc i)) acc))))")))
  (ok "accumulator over a ^double-returning call lowers to fl+" (has? e "(#3%fl+")))
(ok "accumulator over ^double call runtime: 3 * (2*2) = 12.0"
    (= 12 (jnum->exact (ev "((fn* ([] (loop [acc 0.0 i 0] (if (< i 3) (recur (+ acc (dsq 2.0)) (inc i)) acc)))))"))))
;; a ^double call result also specializes a straight-line op
(let ((e (emitf "u" "(fn* ([^double y] (+ y (dsq 2.0))))")))
  (ok "straight-line op over ^double call lowers to fl+" (has? e "(#3%fl+")))

;; A call typed :double from a var's declared return is a claim about the var,
;; not a proof: redefining the var leaves the compiled site behind. The site
;; checks the value the call answers before an unsafe fl op takes it, so a
;; stale site raises ClassCastException on a non-number (a stale invokePrim
;; site on the JVM raises too) and widens a number, never reading a string as
;; a flonum.
(jolt-compile-eval "(defn ^double stale-d [] 1.0)" "u")
(jolt-compile-eval "(def stale-user (fn* ([] (+ 0.5 (stale-d)))))" "u")
(jolt-compile-eval "(def stale-acc (fn* ([] (loop [acc 0.0 i 0] (if (< i 2) (recur (+ acc (stale-d)) (inc i)) acc)))))" "u")
(jolt-compile-eval "(def stale-let (fn* ([] (let [x (stale-d)] (* x x)))))" "u")
(ok "^double call site before redefinition" (eqv? 1.5 (ev "(stale-user)")))
;; ...wherever the call stands in what the op takes
(define stale-shapes
  '(("a loop's exit" . "(loop [i 0] (if (< i 2) (recur (inc i)) (stale-d)))")
    ("a try's body" . "(try (stale-d) (finally nil))")
    ("a catch" . "(try (throw (ex-info \"x\" {})) (catch Exception _ (stale-d)))")
    ("an if beside a throw" . "(if (identity true) (stale-d) (throw (ex-info \"x\" {})))")
    ("a case arm" . "(case (identity 1) 1 (stale-d))")
    ("a loop var" . "(loop [x 0.5 i 0] (if (< i 2) (recur (stale-d) (inc i)) x))")))
(define stale-fns
  (map (lambda (s) (cons (car s) (ev (string-append "(fn* ([] (+ 0.5 " (cdr s) ")))")))) stale-shapes))
(for-each (lambda (s) (ok (string-append "^double call before redefinition, in " (car s))
                          (eqv? 1.5 ((cdr s)))))
          stale-fns)
(jolt-compile-eval "(def stale-d (fn* ([] \"x\")))" "u")
(define (raises-cce? call)
  (jolt= (keyword #f "cce")
         (guard (e (#t #f))
           (ev (string-append "(try " call " (catch ClassCastException e :cce))")))))
(ok "stale ^double site raises on a string" (raises-cce? "(stale-user)"))
(ok "stale ^double accumulator raises on a string" (raises-cce? "(stale-acc)"))
(ok "stale ^double let-bound operand raises on a string" (raises-cce? "(stale-let)"))
(jolt-compile-eval "(def raises-cce? (fn* ([f] (try (f) false (catch ClassCastException _ true)))))" "u")
(for-each (lambda (s) (ok (string-append "stale ^double call raises on a string, in " (car s))
                          (eq? #t ((ev "raises-cce?") (cdr s)))))
          stale-fns)
(jolt-compile-eval "(def stale-d (fn* ([] 2)))" "u")
(ok "stale ^double site widens a long" (eqv? 2.5 (ev "(stale-user)")))
(ok "stale ^double let-bound operand widens a long" (eqv? 4.0 (ev "(stale-let)")))
(for-each (lambda (s) (ok (string-append "stale ^double call widens a long, in " (car s)) (eqv? 2.5 ((cdr s)))))
          stale-fns)

;; --- Part 1 (jolt-30q9): (double x)/(long x)/(int x)/(float x) casts ---
;; A non-shadowed clojure.core cast becomes a :coerce node carrying the checked
;; runtime helper, so it feeds the numeric lattice like a ^double/^long hint:
;; (* (double x) 2.0) emits fl*, (+ (long x) 1) emits jolt-l+.

;; the cast windows (converters.ss jolt-cast-windows): inclusive flonum windows
;; the lowered casts test before flonum->fixnum, as a function of the fixnum
;; limits so both widths are checked on this 61-bit host.
(let ((w (jolt-cast-windows -536870912 536870911)))          ; 30-bit
  (ok "30-bit long window" (equal? (list (vector-ref w 0) (vector-ref w 1)) '(-536870912.0 536870656.0)))
  (ok "30-bit int window clamps to the fixnum window" (equal? (list (vector-ref w 2) (vector-ref w 3)) '(-536870912.0 536870656.0)))
  (ok "30-bit short/byte/char windows" (equal? (list (vector-ref w 4) (vector-ref w 5) (vector-ref w 6) (vector-ref w 7) (vector-ref w 8) (vector-ref w 9)) '(-32768.0 32767.0 -128.0 127.0 0.0 55295.0))))
(let ((w (jolt-cast-windows -1152921504606846976 1152921504606846975)))  ; 61-bit
  (ok "61-bit long window" (equal? (list (vector-ref w 0) (vector-ref w 1)) '(-1.152921504606847e18 1.15292150460684672e18)))
  (ok "61-bit int window is the int range" (equal? (list (vector-ref w 2) (vector-ref w 3)) '(-2147483648.0 2147483647.0))))
(ok "the load-time constants are this host's windows"
    (and (= jolt-cast-lo-long (fixnum->flonum (most-negative-fixnum)))
         (= jolt-cast-hi-long (fixnum->flonum (- (most-positive-fixnum) 255)))
         (= jolt-cast-hi-int 2147483647.0) (= jolt-cast-hi-char 55295.0)))
;; every window edge converts: flonum->fixnum must not raise at either end
(ok "window edges are fixnums" (and (fixnum? (flonum->fixnum jolt-cast-lo-long)) (fixnum? (flonum->fixnum jolt-cast-hi-long))))

;; (double x) in arithmetic yields fl-ops AND the checked helper.
(let ((e (emitf "u" "(fn* ([x] (* (double x) 2.0)))")))
  (ok "(double x) operand lowers * to fl*" (has? e "(#3%fl*"))
  (ok "(double x) lowers to jolt-double helper" (has? e "(jolt-double")))
;; (long x) in arithmetic yields fx-ops AND the checked helper.
(let ((e (emitf "u" "(fn* ([x] (+ (long x) 1)))")))
  (ok "(long x) operand lowers + to jolt-l+" (has? e "(jolt-l+"))
  (ok "(long x) lowers to jolt-long-cast helper" (has? e "(jolt-long-cast")))
;; (int x) is long-kind (feeds fx) but routes to jolt-int-cast (JVM int range).
(let ((e (emitf "u" "(fn* ([x] (+ (int x) 1)))")))
  (ok "(int x) operand lowers + to jolt-l+" (has? e "(jolt-l+"))
  (ok "(int x) lowers to jolt-int-cast helper" (has? e "(jolt-int-cast")))
;; a cast on a PROVEN double takes the inline window + flonum->fixnum, with the
;; runtime cast as the fallback outside the window (PR 2 of #1492).
(let ((e (emitf "u" "(fn* ([^double x] (long x)))")))
  (ok "(long ^double) emits the window test" (has? e "jolt-cast-lo-long"))
  (ok "(long ^double) emits flonum->fixnum" (has? e "(flonum->fixnum"))
  (ok "(long ^double) keeps the helper as the fallback" (has? e "(jolt-long-cast")))
(ok "(int ^double) uses the int window" (has? (emitf "u" "(fn* ([^double x] (int x)))") "jolt-cast-hi-int"))
(ok "(short ^double) uses the short window" (has? (emitf "u" "(fn* ([^double x] (short x)))") "jolt-cast-hi-short"))
(ok "(byte ^double) uses the byte window" (has? (emitf "u" "(fn* ([^double x] (byte x)))") "jolt-cast-hi-byte"))
(let ((e (emitf "u" "(fn* ([^double x] (char x)))")))
  (ok "(char ^double) uses the char window" (has? e "jolt-cast-hi-char"))
  (ok "(char ^double) builds the char inline" (has? e "(integer->char (flonum->fixnum"))
  (ok "(char ^double) keeps jolt-char as the fallback" (has? e "(jolt-char")))
;; outside the window a proven double takes the cast's PRIMITIVE entry, which
;; refuses NaN for byte/short/char and checks the raw value; an operand the JVM
;; would hold boxed keeps the helper (the boxed entry).
(ok "(byte ^double) falls back to the primitive entry" (has? (emitf "u" "(fn* ([^double x] (byte x)))") "(jolt-byte-cast-prim "))
(ok "(short ^double) falls back to the primitive entry" (has? (emitf "u" "(fn* ([^double x] (short x)))") "(jolt-short-cast-prim "))
(ok "(int ^double) falls back to the primitive entry" (has? (emitf "u" "(fn* ([^double x] (int x)))") "(jolt-int-cast-prim "))
(ok "(char ^double) falls back to the primitive entry" (has? (emitf "u" "(fn* ([^double x] (char x)))") "(jolt-char-prim "))
(ok "(long ^double) falls back to the primitive entry" (has? (emitf "u" "(fn* ([^double x] (long x)))") "(jolt-long-cast-prim "))
(ok "(unchecked-long ^double) has one entry" (not (has? (emitf "u" "(fn* ([^double x] (unchecked-long x)))") "-prim ")))
(ok "(byte x) on an untyped operand takes the boxed entry" (not (has? (emitf "u" "(fn* ([x] (byte x)))") "-prim ")))
(ok "(byte (let [y ^double]) stays primitive" (has? (emitf "u" "(fn* ([^double x] (let* [y x] (byte y))))") "(jolt-byte-cast-prim "))
(ok "(unchecked-long ^double) uses the long window" (has? (emitf "u" "(fn* ([^double x] (unchecked-long x)))") "jolt-cast-hi-long"))
(ok "(unchecked-int ^double) uses the int window" (has? (emitf "u" "(fn* ([^double x] (unchecked-int x)))") "jolt-cast-hi-int"))
(ok "(long (aget ^doubles)) is lowered" (has? (emitf "u" "(fn* ([^doubles a i] (long (aget a i))))") "(flonum->fixnum"))
(ok "(long (* ^double 2.0)) is lowered" (has? (emitf "u" "(fn* ([^double x] (long (* x 2.0))))") "(flonum->fixnum"))
(ok "(long x) on an untyped operand is NOT lowered" (not (has? (emitf "u" "(fn* ([x] (long x)))") "(flonum->fixnum")))
(ok "(char x) on an untyped operand still calls jolt-char" (has? (emitf "u" "(fn* ([x] (char x)))") "(jolt-char"))
(ok "(double x) is not touched" (not (has? (emitf "u" "(fn* ([^double x] (double x)))") "(flonum->fixnum")))
;; (float x) is double-kind but routes to jolt-float (Float range check).
(let ((e (emitf "u" "(fn* ([x] (* (float x) 2.0)))")))
  (ok "(float x) operand lowers * to fl*" (has? e "(#3%fl*"))
  (ok "(float x) lowers to jolt-float helper" (has? e "(jolt-float")))
;; a (double x) accumulator loop runs on fl+ (the headline use case).
(let ((e (emitf "u" "(fn* ([f] (loop [acc (double 0) i 0] (if (< i 3) (recur (+ acc (double (f i))) (inc i)) acc))))")))
  (ok "(double x) accumulator loop lowers to fl+" (has? e "(#3%fl+")))
;; a shadowing local named `double` does NOT trigger the cast: (double double)
;; is a call to the local fn, emitting a normal invoke (no jolt-double helper).
(let ((e (emitf "u" "(fn* ([double] (+ (double double) 1)))")))
  (ok "shadowing local `double` does NOT lower to jolt-double" (not (has? e "(jolt-double"))))
;; a clojure.core-qualified cast (from syntax-quote) also specializes.
(let ((e (emitf "u" "(fn* ([x] (* (clojure.core/double x) 2.0)))")))
  (ok "clojure.core/double operand lowers * to fl*" (has? e "(#3%fl*")))
;; (byte x)/(short x) are casts to a RANGE, so their answer is a fixnum on every
;; tower jolt has and they take the same :long kind `int` does. They were the two
;; left out of the table, which cost a var-deref + jolt-invoke1 per call in the
;; code that reaches for them most — a byte-filling loop.
(let ((e (emitf "u" "(fn* ([x] (+ (byte x) 1)))")))
  (ok "(byte x) operand lowers + to jolt-l+" (has? e "(jolt-l+"))
  (ok "(byte x) lowers to jolt-byte-cast helper" (has? e "(jolt-byte-cast"))
  (ok "(byte x) is NOT a var-deref call any more" (not (has? e "jolt-invoke1"))))
(let ((e (emitf "u" "(fn* ([x] (+ (short x) 1)))")))
  (ok "(short x) operand lowers + to jolt-l+" (has? e "(jolt-l+"))
  (ok "(short x) lowers to jolt-short-cast helper" (has? e "(jolt-short-cast")))
;; the bfill shape: the cast feeds the hinted byte store directly, no invoke between
(let ((e (emitf "u" "(fn* ([^bytes a ^long i] (aset a i (byte (bit-and i 127)))))")))
  (ok "(aset ^bytes a i (byte v)) is jolt-baset over jolt-byte-cast"
      (has? e "(jolt-baset a i (jolt-byte-cast"))
  (ok "...with no jolt-invoke1 left in the loop body" (not (has? e "jolt-invoke1"))))
;; a shadowing local named `byte` does NOT trigger the cast, as for `double`.
(let ((e (emitf "u" "(fn* ([byte] (+ (byte 5) 1)))")))
  (ok "shadowing local `byte` does NOT lower to jolt-byte-cast" (not (has? e "(jolt-byte-cast"))))

;; --- cast runtime semantics (JVM-certified corpus rows) ---
(ok "(double 5) => 5.0 flonum" (let ((r (ev "(double 5)"))) (and (flonum? r) (fl= r 5.0))))
(ok "(double 1/2) => 0.5" (fl= (ev "(double 1/2)") 0.5))
(ok "(double 5M) => 5.0 flonum (bigdec->double)" (let ((r (ev "(double 5M)"))) (and (flonum? r) (fl= r 5.0))))
(ok "(double \"s\") throws" (guard (e (#t #t)) (ev "(double \"s\")") #f))
(ok "(double nil) throws" (guard (e (#t #t)) (ev "(double nil)") #f))
(ok "(long 1.5) => 1 (truncate toward zero)" (= (ev "(long 1.5)") 1))
(ok "(long -1.5) => -1 (truncate toward zero)" (= (ev "(long -1.5)") -1))
(ok "(long ##NaN) => 0 (JVM (long)NaN)" (= (ev "(long ##NaN)") 0))
(ok "(long ##Inf) throws (out of range)" (guard (e (#t #t)) (ev "(long ##Inf)") #f))
(ok "(long 5/2) => 2 (ratio truncate)" (= (ev "(long 5/2)") 2))
(ok "(long \"s\") throws" (guard (e (#t #t)) (ev "(long \"s\")") #f))
(ok "(int 5.7) => 5" (= (ev "(int 5.7)") 5))
(ok "(int -5.7) => -5" (= (ev "(int -5.7)") -5))
;; byte/short keep clojure.core's checked-narrow semantics through the lowering:
;; in range is the value, out of range is IllegalArgumentException (NOT a wrap),
;; a flonum truncates toward zero and range-checks BEFORE truncating, and a char
;; casts by code point. Each row is what JVM Clojure answers.
(ok "(byte 7) => 7" (= (ev "(byte 7)") 7))
(ok "(byte -128) / (byte 127) => the bounds"
    (and (= (ev "(byte -128)") -128) (= (ev "(byte 127)") 127)))
(ok "(byte 200) throws (out of range, not a wrap to -56)"
    (guard (e (#t #t)) (ev "(byte 200)") #f))
(ok "(byte 1.9) => 1 / (byte -1.9) => -1 (truncate toward zero)"
    (and (= (ev "(byte 1.9)") 1) (= (ev "(byte -1.9)") -1)))
(ok "(byte 127.000001) throws (range-checked before truncation)"
    (guard (e (#t #t)) (ev "(byte 127.000001)") #f))
(ok "(byte \\A) => 65 (code point)" (= (ev "(byte \\A)") 65))
(ok "(byte :k) throws" (guard (e (#t #t)) (ev "(byte :k)") #f))
(ok "(short 32767) => 32767" (= (ev "(short 32767)") 32767))
(ok "(short 32768) throws" (guard (e (#t #t)) (ev "(short 32768)") #f))
(ok "(+ (byte 5) 1) => 6" (= (ev "(+ (byte 5) 1)") 6))
;; value position is still the var — only the CALL form lowers.
(ok "byte in value position is still callable" (= (ev "(reduce + (mapv byte [1 2 3]))") 6))
;; a cast result composes with arithmetic at runtime.
(ok "(* (double 3) 2.0) => 6.0" (fl= (ev "(* (double 3) 2.0)") 6.0))
(ok "(+ (long 7.9) 1) => 8" (= (ev "(+ (long 7.9) 1)") 8))

;; --- Part 2 (jolt-isgk): bigdec call-position contagion ---
;; JVM: (+ 1.5M 2.0) => 3.5 Double (flonum wins); (+ 1.5M 1) => 2.5M bigdec.
(ok "(+ 1.5M 2.0) => 3.5 Double contagion"
    (let ((r (ev "(+ 1.5M 2.0)"))) (and (flonum? r) (fl= r 3.5))))
(ok "(+ 1.5M 1) => 2.5M bigdec"
    (let ((r (ev "(+ 1.5M 1)"))) (and (jbigdec? r) (jolt= r (ev "2.5M")))))
(ok "(* 1.5M 2.0) => 3.0 Double contagion"
    (let ((r (ev "(* 1.5M 2.0)"))) (and (flonum? r) (fl= r 3.0))))
(ok "(- 1.5M 2.0) => -0.5 Double contagion"
    (let ((r (ev "(- 1.5M 2.0)"))) (and (flonum? r) (fl= r -0.5))))
;; SPECIALIZATION (the Part 2 coverage goal): a static bigdec + a :double operand
;; lowers to the flonum path (bigdec coerced to flonum), not the generic jolt op.
(let ((e (emitf "u" "(fn* ([^double y] (+ 1.5M y)))")))
  (ok "bigdec+double operand lowers + to fl+" (has? e "(#3%fl+")))
;; a statically-bigdec operand mixed with an untyped (:any) value routes through
;; the generic bigdec-aware jolt op, not the raw Chez op (de-opt to correct).
(ok "(+ 1.5M x) with x untyped => 4.5M bigdec"
    (let ((r ((ev "(fn* ([x] (+ 1.5M x)))") 3))) (and (jbigdec? r) (jolt= r (ev "4.5M")))))

;; --- who owns a name: a NAMESPACE-LEVEL def, not just a local -----------------
;; `shadowed` in the analyzer sees only LOCALS, so it cannot answer this: a
;; (defn double …) at the top of a namespace owns `double` in call position, with
;; or without :refer-clojure :exclude, and rewriting such a call to a cast calls
;; the wrong function. The op-registry lowering one layer down already resolves
;; the head and tests the var's ns (backend_scheme/native-op), which is why a
;; user-defined `first` always worked where a user-defined `double` did not.
;; Both layers ask the same question now, and every row here is what JVM Clojure
;; answers. Last in the file: it defs into its own ns, and *unchecked-math* is a
;; process-wide compile-time read.
(define (evns s ns) (jolt-compile-eval s ns))
(define (emit-in ns str) (emitf ns str))
(evns "(defn double [x] :mine)" "shadow-cast-ns")
(evns "(defn byte [x] :mine)"   "shadow-cast-ns")
(evns "(defn + [a b] :mine)"    "shadow-cast-ns")
(let ((e (emit-in "shadow-cast-ns" "(fn* ([x] (* (double x) 2.0)))")))
  (ok "an ns-level `double` does NOT lower to jolt-double" (not (has? e "(jolt-double")))
  (ok "...so its operand does NOT lower * to fl* either" (not (has? e "(#3%fl*"))))
(let ((e (emit-in "shadow-cast-ns" "(fn* ([x] (+ (byte x) 1)))")))
  (ok "an ns-level `byte` does NOT lower to jolt-byte-cast" (not (has? e "(jolt-byte-cast"))))
;; the same head written clojure.core-QUALIFIED names core's var outright and
;; still lowers, in the very ns that redefined the bare name.
(let ((e (emit-in "shadow-cast-ns" "(fn* ([x] (* (clojure.core/double x) 2.0)))")))
  (ok "clojure.core/double still lowers where `double` was redefined" (has? e "(jolt-double")))
;; and a ns that did NOT redefine it is untouched — the fast path is still there
(let ((e (emit-in "u" "(fn* ([x] (* (double x) 2.0)))")))
  (ok "core's `double` still lowers in an ordinary ns" (has? e "(jolt-double")))
;; runtime: the ns-level def is the fn that actually runs
(ok "an ns-level `double` is the fn that runs"
    (jolt= (evns "(double 5)" "shadow-cast-ns") (keyword #f "mine")))
(ok "an ns-level `byte` is the fn that runs"
    (jolt= (evns "(byte 5)" "shadow-cast-ns") (keyword #f "mine")))
(ok "core's cast still runs in an ordinary ns" (= 5.0 (ev "(double 5)")))
;; The *unchecked-math* rewrite asks the same question — it turns (+ a b) into
;; unchecked-add, just as wrong when `+` is the user's fn. Set the compile-time
;; var directly (hc-unchecked-math? var-derefs it) and put it back after.
(def-var! "clojure.core" "*unchecked-math*" #t)
(let ((e (emit-in "shadow-cast-ns" "(fn* ([a b] (+ a b)))")))
  ;; the rewrite's target is the unchecked-add native op (jolt-uncadd2); the
  ;; user's `+` must stay an ordinary var call instead
  (ok "an ns-level `+` is NOT rewritten to unchecked-add under *unchecked-math*"
      (not (has? e "jolt-uncadd2")))
  ;; through its var either way: per access, or through the interned cell the
  ;; form's constant pool hoists (a top-level fn gets one — emit-top-cells)
  (ok "...it calls the ns's own + through its var"
      (or (has? e "(var-deref \"shadow-cast-ns\" \"+\")")
          (has? e "(jolt-var \"shadow-cast-ns\" \"+\")"))))
(let ((e (emit-in "u" "(fn* ([a b] (+ a b)))")))
  (ok "...while core's `+` still is" (has? e "jolt-uncadd2")))
(def-var! "clojure.core" "*unchecked-math*" jolt-nil)
(ok "an ns-level `+` is the fn that runs"
    (jolt= (evns "(+ 1 2)" "shadow-cast-ns") (keyword #f "mine")))
(ok "core's + still runs in an ordinary ns" (= 3 (ev "(+ 1 2)")))

;; --- case-based narrowing (jolt-3h7.1): a (double? x) test proves x a flonum in
;; the branch it guards, so the arithmetic there takes the fl ops; double? itself
;; is the native flonum test, so a rebound var cannot feed those ops a non-flonum.
(let ((e (emitf "u" "(fn* ([x] (if (double? x) (+ (* x x) 1.0) 0.0)))")))
  (ok "double? test lowers to the native jolt-double?" (has? e "(if (jolt-double? x)"))
  (ok "double?-guarded arithmetic lowers to fl*" (has? e "(#3%fl* x x)"))
  (ok "double?-guarded arithmetic lowers to fl+" (has? e "(#3%fl+ (#3%fl* x x) 1.0)")))
(ok "an and-chain of double? tests narrows every conjunct"
    (has? (emitf "u" "(fn* ([x y] (if (and (double? x) (double? y)) (* x y) 0.0)))") "(#3%fl* x y)"))
(ok "a cond arm on double? narrows"
    (has? (emitf "u" "(fn* ([x] (cond (double? x) (* x 2.0) :else x)))") "(#3%fl* x 2.0)"))
(ok "the else branch of a double? test stays generic"
    (has? (emitf "u" "(fn* ([x] (if (double? x) 0.0 (* x x))))") "(jolt-n* x x)"))
(ok "number? does not narrow to a flonum"
    (has? (emitf "u" "(fn* ([x] (if (number? x) (* x x) 0)))") "(jolt-n* x x)"))
(ok "float? does not narrow (a jfloat is no flonum)"
    (not (has? (emitf "u" "(fn* ([x] (if (float? x) (* x x) 0.0)))") "#3%fl*")))
(ok "a double? test on a different local narrows nothing here"
    (has? (emitf "u" "(fn* ([x y] (if (double? y) (* x x) 0.0)))") "(jolt-n* x x)"))
(let ((f (ev "(fn* ([x] (if (double? x) (* x x) (if (number? x) (* x 3) :other))))")))
  (ok "narrowed branch computes on a flonum" (jolt= (f 1.5) 2.25))
  (ok "a fixnum takes the generic branch" (jolt= (f 2) 6))
  (ok "a ratio takes the generic branch" (jolt= (f (ev "1/2")) (ev "3/2")))
  (ok "a jfloat takes the generic branch" (jolt= (f (ev "(float 2.0)")) (ev "(* (float 2.0) 3)")))
  (ok "a non-number takes the else branch" (jolt= (f "s") (keyword #f "other"))))
(ok "a rebound double? var does not reach the guarded fl ops"
    (jolt= (ev "(with-redefs [double? (fn [_] true)] ((fn [x] (if (double? x) (* x x) :no)) \"s\"))")
           (keyword #f "no")))
;; ...whatever the test or the local is called there (jolt.passes.outcomes)
(for-each (lambda (src) (ok (string-append "a flonum under its test: " src) (has? (emitf "u" src) "(#3%fl* ")))
  '("(fn* ([x] (if (instance? Double x) (* x x) 0.0)))"
    "(fn* ([x] (let [d? (double? x)] (if d? (* x x) 0.0))))"
    "(fn* ([x y] (let [d? (and y (double? x))] (when d? (* x x)))))"
    "(fn* ([x] (let [y x] (if (double? y) (* x x) 0.0))))"
    "(fn* ([x] (let [y x] (if (double? x) (* y y) 0.0))))"
    "(fn* ([x y] (if (or (not (double? x)) y) 0.0 (* x x))))"
    "(fn* ([x] (condp instance? x Double (* x x) 0.0)))"
    "(fn* ([x] (let [d? (double? x)] (fn* ([] (if d? (* x x) 0.0))))))"))
(for-each (lambda (src) (ok (string-append "no flonum for certain: " src) (has? (emitf "u" src) "(jolt-n* ")))
  '("(fn* ([x] (if (instance? Number x) (* x x) 0.0)))"
    "(fn* ([x] (if (instance? Float x) (* x x) 0.0)))"
    "(fn* ([x] (if (= x 1.5) (* x x) 0.0)))"
    "(fn* ([x y] (let [d? (double? x) x y] (if d? (* x x) 0.0))))"
    "(fn* ([x y] (let [d? (double? x) d? y] (if d? (* x x) 0.0))))"
    "(fn* ([x y] (let [z x x y] (if (double? z) (* x x) 0.0))))"
    "(fn* ([x] (let [d? (double? x)] (fn* ([x] (if d? (* x x) 0.0))))))"
    "(fn* ([x] (let [d? (double? x)] (fn* ([d?] (if d? (* x x) 0.0))))))"
    "(fn* ([x] (let [d? (double? x)] (fn* ([& x] (if d? (* x x) 0.0))))))"
    "(fn* ([x] (let [d? (double? x)] (fn* x ([] (if d? (* x x) 0.0))))))"
    "(fn* ([x y] (let [d? (double? x)] (loop [x (first y)] (if d? (* x x) (recur 1))))))"
    "(fn* ([x f] (let [d? (double? x)] (try (f) (catch Exception x (if d? (* x x) 0.0))))))"
    "(fn* ([x] (let [d? (double? x)] (letfn [(x [] 1)] (if d? (* x x) 0.0)))))"
    ;; a rerun of the body reads x nil
    "(fn* ([x] (let [d? (double? x)] (lazy-seq (if d? (cons (* x x) nil) nil)))))"))
(ok "nor does a rebound identical? condp tests with"
    (jolt= (ev "(with-redefs [identical? (fn [_ _] true)] ((fn [x] (condp identical? x 1.5 (* x x) :no)) \"s\"))")
           (keyword #f "no")))
;; Two tests can say it together. An fl op takes what it is handed without a look, so
;; it goes by native ops only, which with-redefs does not reach; number? is no such op.
(ok "two native tests make a flonum together"
    (has? (emitf "u" "(fn* ([x] (if (and (or (double? x) (nil? x)) (pos? x)) (* x x) 0.0)))") "(#3%fl* x x)"))
(for-each (lambda (src) (ok (string-append "a fn that can be rebound says nothing: " src) (has? (emitf "u" src) "(jolt-n* ")))
  '("(fn* ([x] (if (and (or (double? x) (string? x)) (number? x)) (* x x) 0.0)))"
    "(fn* ([x] (if (and (or (double? x) (nil? x)) (not (coll? x)) (number? x)) (* x x) 0.0)))"
    "(fn* ([x] (let [n? (number? x)] (if (and (or (double? x) (nil? x)) n?) (* x x) 0.0))))"))
(ok "a rebound number? does not hand a string to an fl op"
    (jolt= (ev "(with-redefs [number? (fn [_] true)]
                  (try ((fn [x] (if (and (or (double? x) (string? x)) (number? x)) (* x 2.0) :no)) \"abcdefgh\")
                       (catch ClassCastException _ :cast)))")
           (keyword #f "cast")))


;; --- ^double let/loop hints (jolt-3h7.3). The JVM does not convert a hinted
;; local's value, but each primitive arithmetic use unboxes it (RT.doubleCast), so
;; each such use is a checked (double x) cast — the JVM's answer, and a :double
;; the fl ops take. Expected values are what JVM Clojure 1.12 answers.
(let ((e (emitf "u" "(fn* ([y] (let [^double x (first y)] (* x x))))")))
  (ok "a ^double let local's arithmetic use is cast and takes fl*"
      (and (has? e "(jolt->fl _nc$") (has? e "(#3%fl* ") (not (has? e "(jolt-n* ")))))
(ok "a (double x) cast tests for a flonum before calling the helper"
    (has? (emitf "u" "(fn* ([x] (double x)))") "(if (flonum? _dc$"))
(ok "a ^double loop local's arithmetic use is cast"
    (has? (emitf "u" "(fn* ([y] (loop [^double x (first y) i 0] (if (< i 3) (recur (* x 2.0) (inc i)) x))))")
          "(#3%fl* (let ((_nc$"))
(ok "a non-arithmetic use is not cast"
    (not (has? (emitf "u" "(fn* ([y] (let [^double x (first y)] (str x))))") "jolt-double")))
(ok "a 1-arg + is the argument, not a cast"
    (not (has? (emitf "u" "(fn* ([y] (let [^double x (first y)] (+ x))))") "jolt-double")))
(ok "= is left alone"
    (not (has? (emitf "u" "(fn* ([y] (let [^double x (first y)] (= x 2))))") "jolt-double")))
(ok "a shadowing let drops the hint"
    (not (has? (emitf "u" "(fn* ([y] (let [^double x (first y)] (let [x (second y)] (* x x)))))") "jolt-double")))
(define (hinted s) (ev (string-append "(fn* ([y] (let [^double x (first y)] " s ")))")))
(ok "over an integer, arithmetic answers a double (JVM: 4.0)" (jolt= ((hinted "(* x x)") (ev "[2]")) 4.0))
(ok "over a ratio (JVM: 1.0)" (jolt= ((hinted "(* x 3)") (ev "[1/3]")) 1.0))
(ok "inc over an integer (JVM: 3.0)" (jolt= ((hinted "(inc x)") (ev "[2]")) 3.0))
(ok "min over an integer (JVM: 2.0)" (jolt= ((hinted "(min x 5)") (ev "[2]")) 2.0))
(ok "+ over a bigint (JVM: 1.0E20)" (jolt= ((hinted "(+ x 1)") (ev "[100000000000000000000N]")) 1e20))
(ok "the value itself is not converted (JVM: \"2\")" (jolt= ((hinted "(str x)") (ev "[2]")) "2"))
(ok "a 1-arg + answers the value (JVM: 2)" (jolt= ((hinted "(+ x)") (ev "[2]")) 2))
(ok "over a string, arithmetic throws ClassCastException"
    (jolt= ((hinted "(try (* x x) (catch ClassCastException e :cce))") (ev "[\"s\"]")) (keyword #f "cce")))
(ok "over a flonum, the answer is unchanged" (jolt= ((hinted "(+ (* x x) x)") (ev "[1.5]")) 3.75))
(ok "a hinted loop local (JVM: 16.0)"
    (jolt= ((ev "(fn* ([y] (loop [^double x (first y) i 0] (if (< i 2) (recur (* x x) (inc i)) x))))") (ev "[2]")) 16.0))

;; --- kinds through code that does not answer, loops, tries and cases ---
;; A throw and a recur have no value, so what stands beside one keeps its kind, and a
;; loop or a try answers what its body does.
(define (all-fl? src)
  (let ((e (emitf "u" src)))
    (and (has? e "(#3%fl") (not (has? e "(jolt-n*")) (not (has? e "(jolt-n+")))))
(define-syntax fl-row
  (syntax-rules () ((_ name src) (ok name (all-fl? src)))))
(fl-row "a throw arm leaves the kind of the other"
        "(fn* ([^double x c] (* (if c x (throw (ex-info \"x\" {}))) 2.0)))")
(fl-row "...through a let"
        "(fn* ([^double x c] (let [a (if c x (throw (ex-info \"x\" {})))] (* a a))))")
(fl-row "a loop answers what its exits do"
        "(fn* ([^double x ^long n] (* 2.0 (loop [a x i 0] (if (< i n) (recur (* a 1.5) (inc i)) a)))))")
(fl-row "a loop inside a loop feeds the outer var"
        "(fn* ([^long n] (loop [a 0.0 i 0] (if (< i n) (recur (loop [b a j 0] (if (< j n) (recur (+ b 1.5) (inc j)) b)) (inc i)) a))))")
(fl-row "a try answers its body or its catch"
        "(fn* ([^double x] (* 2.0 (try (* x x) (catch Exception e 1.5)))))")
(fl-row "a case with no default"
        "(fn* ([k ^double x] (* 2.0 (case k :a x :b 1.5))))")
(fl-row "a case with an arm that throws"
        "(fn* ([k ^double x] (* 2.0 (case k :a x :b (throw (ex-info \"x\" {})) 1.5))))")
(fl-row "a case through a table"
        "(fn* ([k ^double x] (* 2.0 (case k \"a\" x \"b\" 1.5 \"c\" x \"d\" x \"e\" x \"f\" x \"g\" x \"h\" x \"i\" x \"j\" x))))")
(let ((e (emitf "u" "(fn* ([^long m] (loop [i 0 n 0] (if (< i m) (recur (inc i) (if (= i 5) 0 (inc n))) n))))")))
  (ok "a counter reset by a literal stays a long" (not (has? e "(jolt-n"))))
(let ((e (emitf "u" "(fn* ([^long m] (loop [i 0 s 0] (if (< i m) (recur (inc i) (loop [j 0 t s] (if (< j m) (recur (inc j) (+ t j)) t))) s))))")))
  (ok "a sum through a loop in a loop stays a long" (not (has? e "(jolt-n"))))
;; ...and what is not one kind has none
(ok "a loop with two kinds of exit has no kind"
    (has? (emitf "u" "(fn* ([^double x y ^long n] (* 2.0 (loop [i 0] (if (< i n) (recur (inc i)) (if (= i 3) x y))))))") "(jolt-n*"))
(ok "a catch of another kind leaves a try none"
    (has? (emitf "u" "(fn* ([^double x y] (* 2.0 (try (* x x) (catch Exception e y)))))") "(jolt-n*"))
(ok "a literal beside a throw stays an integer that promotes"
    (jolt= (ev "(let [n (if (identity true) 2 (throw (ex-info \"x\" {})))] (* n 9223372036854775807))") (ev "18446744073709551614N")))
(ok "a recur in a fn inside a loop is not the loop's"
    (jolt= (ev "(loop [a 1.5 i 0] (if (< i 2) (recur (* a 2.0) (inc i)) [a ((fn [b j] (if (< j 2) (recur (str b) (inc j)) b)) a 0)]))")
           (ev "[6.0 \"6.0\"]")))
(ok "a catch's name hides the local of that name"
    (jolt= (ev "(let [e 1.5] (try (throw (ex-info \"x\" {})) (catch Exception e (try (* e 2.0) (catch ClassCastException _ :cce)))))")
           (keyword #f "cce")))

(printf "~a/~a passed~n" (- total fails) total)
(exit (if (zero? fails) 0 1))

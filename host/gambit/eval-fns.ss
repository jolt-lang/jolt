;; eval-fns.ss — FUNCTION equivalents of seq.ss's call-position numeric macros,
;; registered into the interaction environment for runtime-eval'd compiled code.
;;
;; WHY NOT eval-syntax.ss's define-syntax approach: Gambit's eval of a
;; define-syntax needs the _define-library/define-library-expand module, which
;; a `gsc -target js -exe` bundle does not embed (Module not found at the
;; first eval). Plain defines eval fine on both targets (G0 pin), and every
;; macro in this set is a STRICT fast-path wrapper over runtime helpers that
;; are unit globals visible from eval'd code — so same-named functions are
;; semantically identical (the macro buys inlining, which the interpretation
;; path forgoes anyway). The set is derived by host/gambit/eval-twins-check.sh
;; (make gambittwins): every call-position macro the emitter can write has a
;; twin here, or the gate names it.
;;
;; Registration is (eval '(define ...) (interaction-environment)) per form —
;; eval'd, not unit-defined, so the definitions land where eval'd emitted code
;; resolves its free variables.

(define-syntax %eval-fn
  (syntax-rules ()
    ((_ form) (eval 'form (interaction-environment)))))

;; the spliced predicates (values.ss / rt-core.ss, macros since 2026-08-28):
;; every `if` on a non-boolean test and every catch clause in eval'd code
;; reads jolt-truthy? as a function — unbound, (try (/ 1 0) (catch …)) died on
;; the catch. The -fn twins are the macros' own fallbacks.
(%eval-fn (define (jolt-nil? x) (jolt-nil?-fn x)))
(%eval-fn (define (jolt-some? x) (jolt-some?-fn x)))
(%eval-fn (define (jolt-truthy? x) (jolt-truthy?-fn x)))
(%eval-fn (define (jolt-not x) (jolt-not-fn x)))
;; identical? and identity are spliced the same way (natives-seq.ss / seq.ss);
;; eval-twins-check.sh (make gambittwins) derives this set from the op
;; registry, so a newly spliced op cannot be missed here again.
(%eval-fn (define (jolt-identical? a b) (jolt-identical?-fn a b)))
(%eval-fn (define (jolt-identity x) (jolt-identity-fn x)))

;; checked arithmetic: fold the 2-arg fast path (+/-/* when both are numbers,
;; else the jolt-add/sub/mul dispatch) exactly like the macro chains
(%eval-fn (define (jolt-n+ . xs)
            (cond ((null? xs) 0)
                  ((null? (cdr xs)) (jolt-add (car xs)))
                  (else (let loop ((acc (car xs)) (r (cdr xs)))
                          (if (null? r) acc
                              (loop (let ((a acc) (b (car r)))
                                      (if (and (number? a) (number? b))
                                          (if (or (flonum? a) (flonum? b))
                                              (fl+ (real->flonum a) (real->flonum b))
                                              (+ a b))
                                          (jolt-add a b)))
                                    (cdr r))))))))
(%eval-fn (define (jolt-n- . xs)
            (cond ((null? xs) (jolt-sub))
                  ((null? (cdr xs)) (jolt-sub (car xs)))
                  (else (let loop ((acc (car xs)) (r (cdr xs)))
                          (if (null? r) acc
                              (loop (let ((a acc) (b (car r)))
                                      (if (and (number? a) (number? b))
                                          (if (or (flonum? a) (flonum? b))
                                              (fl- (real->flonum a) (real->flonum b))
                                              (- a b))
                                          (jolt-sub a b)))
                                    (cdr r))))))))
(%eval-fn (define (jolt-n* . xs)
            (cond ((null? xs) 1)
                  ((null? (cdr xs)) (jolt-mul (car xs)))
                  (else (let loop ((acc (car xs)) (r (cdr xs)))
                          (if (null? r) acc
                              (loop (let ((a acc) (b (car r)))
                                      (if (and (number? a) (number? b))
                                          (if (or (flonum? a) (flonum? b))
                                              (fl* (real->flonum a) (real->flonum b))
                                              (* a b))
                                          (jolt-mul a b)))
                                    (cdr r))))))))
(%eval-fn (define (jolt-n-div . xs)
            (cond ((null? xs) (jolt-div))
                  ((null? (cdr xs)) (jolt-div (car xs)))
                  (else (let loop ((acc (car xs)) (r (cdr xs)))
                          (if (null? r) acc (loop (jolt-div2 acc (car r)) (cdr r))))))))

;; chained comparisons: (n< a b c) = (and (n< a b) (n< b c)); operands strict.
;; Same arms as seq.ss define-n-cmp: fixnum, flonum, then jolt-lt2 and its
;; siblings, which convert an exact operand meeting a double as the JVM does. Gambit spells the compares fx< and fl< etc.: prelude-shims.ss's fx<? and
;; fl<? aliases are unit macros, which this eval'd code cannot see.
(%eval-fn (define (jolt-n< . xs)
            (or (null? xs) (null? (cdr xs))
                (let loop ((a (car xs)) (r (cdr xs)))
                  (or (null? r)
                      (and (let ((b (car r)))
                             (cond ((and (fixnum? a) (fixnum? b)) (fx< a b))
                                   ((and (flonum? a) (flonum? b)) (fl< a b))
                                   (else (jolt-lt2 a b))))
                           (loop (car r) (cdr r))))))))
(%eval-fn (define (jolt-n> . xs)
            (or (null? xs) (null? (cdr xs))
                (let loop ((a (car xs)) (r (cdr xs)))
                  (or (null? r)
                      (and (let ((b (car r)))
                             (cond ((and (fixnum? a) (fixnum? b)) (fx> a b))
                                   ((and (flonum? a) (flonum? b)) (fl> a b))
                                   (else (jolt-gt2 a b))))
                           (loop (car r) (cdr r))))))))
(%eval-fn (define (jolt-n<= . xs)
            (or (null? xs) (null? (cdr xs))
                (let loop ((a (car xs)) (r (cdr xs)))
                  (or (null? r)
                      (and (let ((b (car r)))
                             (cond ((and (fixnum? a) (fixnum? b)) (fx<= a b))
                                   ((and (flonum? a) (flonum? b)) (fl<= a b))
                                   (else (jolt-le2 a b))))
                           (loop (car r) (cdr r))))))))
(%eval-fn (define (jolt-n>= . xs)
            (or (null? xs) (null? (cdr xs))
                (let loop ((a (car xs)) (r (cdr xs)))
                  (or (null? r)
                      (and (let ((b (car r)))
                             (cond ((and (fixnum? a) (fixnum? b)) (fx>= a b))
                                   ((and (flonum? a) (flonum? b)) (fl>= a b))
                                   (else (jolt-ge2 a b))))
                           (loop (car r) (cdr r))))))))

(%eval-fn (define (jolt-n-min . xs)
            (cond ((null? xs) (jolt-min))
                  ((null? (cdr xs)) (jolt-min2 (car xs) (car xs)))
                  (else (let loop ((acc (car xs)) (r (cdr xs)))
                          (if (null? r) acc (loop (jolt-min2 acc (car r)) (cdr r))))))))
(%eval-fn (define (jolt-n-max . xs)
            (cond ((null? xs) (jolt-max))
                  ((null? (cdr xs)) (jolt-max2 (car xs) (car xs)))
                  (else (let loop ((acc (car xs)) (r (cdr xs)))
                          (if (null? r) acc (loop (jolt-max2 acc (car r)) (cdr r))))))))
(%eval-fn (define (jolt-n-inc a) (if (number? a) (+ a 1) (jolt-inc a))))
(%eval-fn (define (jolt-n-dec a) (if (number? a) (- a 1) (jolt-dec a))))
;; Chez's open-coded spellings of nth and neg? (rt.ss jolt-nth/i, jolt-neg?/i):
;; the back end emits them only for Chez, but they are call-position heads of
;; its tables, so they get twins with their macros' fallback answers.
(%eval-fn (define (jolt-nth/i c k . d) (apply jolt-nth c k d)))
(%eval-fn (define (jolt-nth-rest/i c k . d) (apply jolt-nth c k d)))
(%eval-fn (define (jolt-neg?/i x) (jolt-neg? x)))

;; long ops: the range check calls the same unit globals the macro used
(%eval-fn (define (jolt-l-check r)
            (if (fixnum? r) r
                (if (and (>= r l-long-min) (<= r l-long-max)) r (jolt-l-overflow)))))
(%eval-fn (define (jolt-l+ a b) (jolt-l-check (+ a b))))
(%eval-fn (define (jolt-l- a . b) (jolt-l-check (if (null? b) (- a) (- a (car b))))))
(%eval-fn (define (jolt-l* a b) (jolt-l-check (* a b))))
(%eval-fn (define (jolt-l-inc a) (jolt-l-check (+ a 1))))
(%eval-fn (define (jolt-l-dec a) (jolt-l-check (- a 1))))
(%eval-fn (define (jolt-l< a b) (< a b)))
(%eval-fn (define (jolt-l> a b) (> a b)))
(%eval-fn (define (jolt-l<= a b) (<= a b)))
(%eval-fn (define (jolt-l>= a b) (>= a b)))
(%eval-fn (define (jolt-l= a b) (= a b)))
(%eval-fn (define (jolt-l-min a b) (min a b)))
(%eval-fn (define (jolt-l-max a b) (max a b)))
(%eval-fn (define (jolt-l-quot a b) (if (eqv? b 0) (jolt-l-div0-throw) (quotient a b))))
(%eval-fn (define (jolt-l-rem a b) (if (eqv? b 0) (jolt-l-div0-throw) (remainder a b))))
(%eval-fn (define (jolt-l-quot-boxed a b) (if (eqv? b 0) (jolt-div0-throw) (quotient a b))))
(%eval-fn (define (jolt-l-rem-boxed a b) (if (eqv? b 0) (jolt-div0-throw) (remainder a b))))
(%eval-fn (define (jolt-l-mod a b) (if (eqv? b 0) (jolt-div0-throw) (modulo a b))))
(%eval-fn (define (jolt-pquot a b) (if (eq? b 0) (jolt-l-div0-throw) (jolt-quot a b))))
(%eval-fn (define (jolt-prem a b) (if (eq? b 0) (jolt-l-div0-throw) (jolt-rem a b))))
(%eval-fn (define (jolt-l-floor-mod a b) (if (eqv? b 0) (jolt-l-div0-throw) (modulo a b))))
;; java.lang.Math over proven longs (jolt.passes.numeric math-lng-ops). Mirrors
;; seq.ss: floorMod is modulo with Java's zero message, floorDiv needs floor semantics, abs is the
;; generic one there too.
(%eval-fn (define (jolt-l-abs a) (let ((r (abs a))) (if (eqv? r 9223372036854775808) (- r) r))))
(%eval-fn (define (jolt-fl-pow a b)
            (cond ((fl= b 2.0) (fl* a a))
                  ((or (nan? b) (and (infinite? b) (fl= (flabs a) 1.0))) +nan.0)
                  (else (flexpt a b)))))
(%eval-fn (define (jolt-floor-quotient a b)
            (when (eqv? b 0) (jolt-l-div0-throw))
            (let ((q (quotient a b)))
              (cond ((and (not (eqv? 0 (remainder a b)))
                          (if (negative? b) (positive? a) (negative? a)))
                     (- q 1))
                    ((eqv? q 9223372036854775808) (- q))
                    (else q)))))
;; post-prelude.ss's loop-map helper (the fused loop-map emitter writes it in
;; call position): the standard-update capture is a plain define there.
(%eval-fn (define (jolt-loop-map-update? f) (eq? f jolt-loop-map-standard-update)))

;; prelude-shims.ss's variadic fx aliases are unit macros; the emitter writes
;; fx+/fx- (^long arithmetic, the recursion-depth counter) and the bit-op
;; inline writes fxand/fxior/fxxor, so eval'd code needs them as procedures.
(%eval-fn (define (fx+ . xs) (apply + xs)))
(%eval-fn (define (fx- . xs) (apply - xs)))
(%eval-fn (define (fx* . xs) (apply * xs)))
(%eval-fn (define (fxand . xs) (apply bitwise-and xs)))
(%eval-fn (define (fxior . xs) (apply bitwise-ior xs)))
(%eval-fn (define (fxxor . xs) (apply bitwise-xor xs)))
(%eval-fn (define (fxmax . xs) (apply max xs)))
(%eval-fn (define (fxmin . xs) (apply min xs)))
(%eval-fn (define (fxlogand . xs) (apply bitwise-and xs)))
(%eval-fn (define (fxlogor . xs) (apply bitwise-ior xs)))
(%eval-fn (define (fxlogxor . xs) (apply bitwise-xor xs)))

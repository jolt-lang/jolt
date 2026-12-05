;; tier0-test.ss — conformance, edge-case, and corpus punt-census suite for
;; the Tier-0 Chez Scheme IR closure evaluator (host/chez/interp.ss).
;;
;; Run tests:  chez --script test/chez/tier0-test.ss
;; Run census: chez --script test/chez/tier0-test.ss --census
;;             JOLT_CORPUS_LIMIT=200 chez --script test/chez/tier0-test.ss --census
(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0)
(define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred
    (set! fails (+ fails 1))
    (printf "FAIL: ~a\n" name)))

(define (stat-ref stats key)
  (let ((p (assq key stats))) (and p (cdr p))))

(define (reason-count stats key)
  (let* ((rs (stat-ref stats 'by-reason))
         (p (and rs (assq key rs))))
    (if p (cdr p) 0)))

(define (op-count stats key)
  (let* ((os (stat-ref stats 'by-op))
         (p (and os (assq key os))))
    (if p (cdr p) 0)))

(define (with-tier0 val thunk)
  (let ((prev (getenv "JOLT_TIER0")))
    (putenv "JOLT_TIER0" val)
    (dynamic-wind
      (lambda () #f)
      thunk
      (lambda () (putenv "JOLT_TIER0" (or prev ""))))))

(define (string-contains? hay needle)
  (let ((hl (string-length hay))
        (nl (string-length needle)))
    (let loop ((i 0))
      (cond ((> (+ i nl) hl) #f)
            ((string=? (substring hay i (+ i nl)) needle) #t)
            (else (loop (+ i 1)))))))

;; Evaluate SRC in both compiled mode (JOLT_TIER0=0) and Tier-0 mode (JOLT_TIER0=1),
;; asserting identical jolt= results AND that Tier-0 actually executed (>=1 executed, 0 punted).
(define (check-same name src)
  (let* ((compiled (with-tier0 "0" (lambda () (jolt-compile-eval src "user"))))
         (t0-stats #f)
         (t0-val
          (with-tier0 "1"
            (lambda ()
              (t0-stats-reset!)
              (let ((v (jolt-compile-eval src "user")))
                (set! t0-stats (jolt-tier0-stats))
                v)))))
    (set! total (+ total 1))
    (let ((eq-ok (jolt= compiled t0-val))
          (exec-ok (and (>= (stat-ref t0-stats 'executed) 1)
                        (= 0 (stat-ref t0-stats 'punted)))))
      (unless (and eq-ok exec-ok)
        (set! fails (+ fails 1))
        (printf "FAIL: ~a\n" name)
        (unless eq-ok
          (printf "  compiled: ~a\n  tier0:    ~a\n"
                  (jolt-pr-str compiled) (jolt-pr-str t0-val)))
        (unless exec-ok
          (printf "  stats:    ~s\n" t0-stats))))))

;; Evaluate SRC expecting an exception in both compiled and Tier-0 modes,
;; verifying the rendered exception contains EXPECT-SUB and Tier-0 did not punt.
(define (check-same-error name src expect-sub)
  (define (run-capture)
    (guard (e (#t (cons 'err (jolt-pr-str (jolt-unwrap-throw e)))))
      (cons 'ok (jolt-compile-eval src "user"))))
  (let* ((c-res (with-tier0 "0" run-capture))
         (t0-stats #f)
         (t-res
          (with-tier0 "1"
            (lambda ()
              (t0-stats-reset!)
              (let ((r (run-capture)))
                (set! t0-stats (jolt-tier0-stats))
                r)))))
    (set! total (+ total 1))
    (let ((both-err (and (eq? (car c-res) 'err) (eq? (car t-res) 'err)))
          (c-match (and (eq? (car c-res) 'err) (string-contains? (cdr c-res) expect-sub)))
          (t-match (and (eq? (car t-res) 'err) (string-contains? (cdr t-res) expect-sub)))
          (exec-ok (and (>= (stat-ref t0-stats 'executed) 1)
                        (= 0 (stat-ref t0-stats 'punted)))))
      (unless (and both-err c-match t-match exec-ok)
        (set! fails (+ fails 1))
        (printf "FAIL: ~a\n" name)
        (printf "  compiled: ~s\n  tier0:    ~s\n  expect:   ~s\n  stats:    ~s\n"
                c-res t-res expect-sub t0-stats)))))

;; --- census mode detection --------------------------------------------------
(define args (cdr (command-line)))
(define census-mode?
  (or (member "--census" args)
      (let ((e (getenv "JOLT_TIER0_CENSUS")))
        (and (string? e) (or (string=? e "1") (string=? e "true"))))))

;; ============================================================================
;; 1. Core IR ops parity tests (compiled vs Tier-0)
;; ============================================================================
(define (run-unit-tests!)
  ;; --- :const (wrapped in fn/let so compile-eval does not short-circuit bare literals) ---
  (check-same "const: nil" "((fn [] nil))")
  (check-same "const: true" "((fn [] true))")
  (check-same "const: false" "((fn [] false))")
  (check-same "const: fixnum" "((fn [] 42))")
  (check-same "const: negative fixnum" "((fn [] -987654321))")
  (check-same "const: bigint" "((fn [] 123456789012345678901234567890N))")
  (check-same "const: flonum" "((fn [] 3.14159))")
  (check-same "const: ratio" "((fn [] 22/7))")
  (check-same "const: string" "((fn [] \"hello world\"))")
  (check-same "const: keyword bare" "((fn [] :foo))")
  (check-same "const: keyword qualified" "((fn [] :a.b/bar))")
  (check-same "const: char" "((fn [] \\λ))")

  ;; --- :local & :let ---
  (check-same "let: empty" "(let [] 7)")
  (check-same "let: 1 binding" "(let [a 10] a)")
  (check-same "let: sequential 2" "(let [a 10 b (+ a 5)] b)")
  (check-same "let: sequential 3" "(let [a 1 b (+ a 2) c (* b 3)] [a b c])")
  (check-same "let: sequential 4" "(let [a 1 b 2 c 3 d (+ a b c)] [a b c d])")
  (check-same "let: sequential 6 (>4)" "(let [a 1 b 2 c 3 d 4 e 5 f (+ a b c d e)] [a b c d e f])")
  (check-same "let: sequential shadowing" "(let [x 1 x (+ x 10) x (* x 2)] x)")
  (check-same "let: nested shadowing" "(let [x 1] [(let [x 2] x) x])")
  (check-same "let: sibling slot reuse" "(let [outer 99] (+ (let [a 1 b 2] (+ a b)) (let [c 10 d 20] (+ c d)) outer))")

  ;; --- :if & :do ---
  (check-same "if: truthy true" "(if true :t :f)")
  (check-same "if: truthy 0" "(if 0 :t :f)")
  (check-same "if: truthy empty string" "(if \"\" :t :f)")
  (check-same "if: truthy empty vec" "(if [] :t :f)")
  (check-same "if: falsy false" "(if false :t :f)")
  (check-same "if: falsy nil" "(if nil :t :f)")
  (check-same "if: 2-arg true" "(if true :yes)")
  (check-same "if: 2-arg false -> nil" "(if false :yes)")
  (check-same "do: empty (non-top)" "((fn [] (do)))")
  (check-same "do: 1 form (non-top)" "((fn [] (do 42)))")
  (check-same "do: 2 forms (non-top)" "((fn [] (do 1 2)))")
  (check-same "do: 3 forms (non-top)" "((fn [] (do 1 2 3)))")
  (check-same "do: 6 forms with side-effect order"
              "(let [a (atom [])] (do (swap! a conj 1) (swap! a conj 2) (swap! a conj 3) (swap! a conj 4) (swap! a conj 5) @a))")

  ;; --- :var, :the-var, :the-ns ---
  (check-same "var: clojure.core/+" "(+ 1 2 3)")
  (check-same "var: *ns* name" "(ns-name *ns*)")
  (check-same "the-var: var equality" "(= #'clojure.core/+ (var clojure.core/+))")
  (check-same "the-var: invoke var" "(#'+ 10 20)")
  (with-tier0 "1"
    (lambda ()
      (jolt-compile-eval "(defmacro t0-ns-splicer [] `~*ns*)" "user")
      (t0-stats-reset!)
      (let* ((got (jolt-compile-eval "((fn [] (t0-ns-splicer)))" "user"))
             (s (jolt-tier0-stats)))
        (ok "the-ns: spliced live ns returns user ns" (and (jns? got) (string=? "user" (jns-name got))))
        (ok "the-ns: executed on Tier-0" (and (= 1 (stat-ref s 'executed)) (= 0 (stat-ref s 'punted)))))))

  ;; --- :loop & :recur ---
  ;; CRITICAL ACCEPTANCE: loop-closure capture invariance
  (check-same "loop-closure capture invariance ([0 1 2] not [3 3 3])"
              "(loop [i 0 a []] (if (< i 3) (recur (inc i) (conj a (fn [] i))) (mapv #(%) a)))")
  (check-same "loop-closure nested capture invariance"
              "(let [base 100] (loop [i 0 a []] (if (< i 4) (recur (inc i) (conj a (fn [x] (+ base i x)))) (mapv #(% 1) a))))")
  (check-same "loop: 0-arg recur"
              "(let [a (atom 0)] (loop [] (if (< @a 5) (do (swap! a inc) (recur)) @a)))")
  (check-same "loop: 1-arg recur"
              "(loop [n 10] (if (zero? n) :done (recur (dec n))))")
  (check-same "loop: 2-arg swap (args eval before mutation)"
              "(loop [a 1 b 2 n 5] (if (zero? n) [a b] (recur b (+ a b) (dec n))))")
  (check-same "loop: 4-arg recur"
              "(loop [a 1 b 2 c 3 d 4] (if (zero? d) [a b c d] (recur (+ a 1) (+ b a) (+ c b) (dec d))))")
  (check-same "loop: 6-arg (>4) recur"
              "(loop [a 1 b 2 c 3 d 4 e 5 n 3] (if (zero? n) [a b c d e] (recur b c d e a (dec n))))")
  (check-same "loop: recur arg left-to-right eval order"
              "(let [log (atom [])] (loop [i 0 a 0 b 0] (if (= i 1) [@log a b] (recur (inc i) (do (swap! log conj :first) 10) (do (swap! log conj :second) 20)))))")
  (check-same "loop: nested loops + loop in init"
              "(loop [x (loop [k 0 s 0] (if (< k 4) (recur (inc k) (+ s k)) s)) acc []] (if (zero? x) acc (recur (dec x) (conj acc x))))")
  (check-same "loop: deep tail recursion (50000 iterations, constant stack)"
              "(loop [i 50000 s 0] (if (zero? i) s (recur (dec i) (+ s 1))))")
  (check-same "loop: sequential init referencing earlier loop binder"
              "(loop [x 1 y (+ x 10)] (if (< y 15) (recur (inc x) (+ y 1)) [x y]))")

  ;; --- :invoke ---
  (check-same "invoke: 0..6 args"
              "(let [f (fn [& xs] (vec xs))] [(f) (f 1) (f 1 2) (f 1 2 3) (f 1 2 3 4) (f 1 2 3 4 5) (f 1 2 3 4 5 6)])")
  (check-same "invoke: non-proc IFns (kw, map, vec, set, sym)"
              "[(:a {:a 1}) (:b {:a 1} :def) ({:x 9} :x) ({:x 9} :y :d) ([10 20 30] 2) (#{:k} :k) (#{:k} :z) ('s {'s 7}) ('t {'s 7} :d)]")
  (check-same "invoke: left-to-right eval order (fn then args)"
              "(let [log (atom [])] ((do (swap! log conj :fn) vector) (do (swap! log conj :a0) 1) (do (swap! log conj :a1) 2) (do (swap! log conj :a2) 3)) @log)")
  (check-same-error "invoke: calling nil throws NPE" "(let [f (identity nil)] (f 1))" "NullPointerException")
  (check-same-error "invoke: calling non-IFn throws ClassCastException" "(let [f (identity 42)] (f 1))" "ClassCastException")

  ;; --- :fn (fixed, multi-arity, variadic, named, apply, identity, meta) ---
  (check-same "fn: 0-arg zero-slot frame" "((fn [] 42))")
  (check-same "fn: fixed 1..6 args"
              "[((fn [a] a) 1) ((fn [a b] (+ a b)) 1 2) ((fn [a b c] (+ a b c)) 1 2 3) ((fn [a b c d] (+ a b c d)) 1 2 3 4) ((fn [a b c d e f] (+ a b c d e f)) 1 2 3 4 5 6)]")
  (check-same "fn: variadic 0, 1, 2, 3 fixed"
              "[((fn [& r] r)) ((fn [& r] (vec r)) 1 2) ((fn [a & r] [a r]) 1) ((fn [a & r] [a (vec r)]) 1 2 3) ((fn [a b & r] [a b r]) 1 2) ((fn [a b & r] [a b (vec r)]) 1 2 3 4) ((fn [a b c & r] [a b c (vec r)]) 1 2 3 4 5)]")
  (check-same "fn: multi-arity fixed only"
              "(let [f (fn ([] :zero) ([a] [:one a]) ([a b c] [:three a b c]))] [(f) (f 1) (f 1 2 3)])")
  (check-same "fn: multi-arity fixed beats variadic (fixed first)"
              "(let [f (fn ([a] [:f1 a]) ([a b] [:f2 a b]) ([a b & r] [:var a b (vec r)]))] [(f 1) (f 1 2) (f 1 2 3) (f 1 2 3 4)])")
  (check-same "fn: multi-arity fixed beats variadic (variadic first)"
              "(let [f (fn* ([a b & r] [:var a b (vec r)]) ([a b] [:f2 a b]) ([a] [:f1 a]))] [(f 1) (f 1 2) (f 1 2 3) (f 1 2 3 4)])")
  (check-same "fn: apply fixed, variadic, and infinite seq lazy rest"
              "(let [f (fn ([a] [:f1 a]) ([a b] [:f2 a b]) ([a b & r] [:var a b (vec (take 3 r))]))] [(apply f [1]) (apply f [1 2]) (apply f 1 [2]) (apply f 1 2 []) (apply f 1 2 [3 4]) (apply f 10 20 (range))])")
  (check-same "fn: apply 0-fixed variadic with infinite seq"
              "(let [f (fn [& r] (vec (take 4 r)))] (apply f (range)))")
  (check-same "fn: recur inside fixed and variadic arities"
              "[((fn [n acc] (if (zero? n) acc (recur (dec n) (+ acc n)))) 10 0) ((fn [acc & more] (if more (recur (+ acc (first more)) (next more)) acc)) 0 1 2 3 4 5)]")
  (check-same "fn: named self-recursion"
              "((fn fact [n] (if (<= n 1) 1 (* n (fact (dec n))))) 6)")
  (check-same "fn: named escaping self-ref"
              "(let [f (fn me [] me)] (identical? (f) f))")
  (check-same "fn: named with captures + params + self-call"
              "(let [k 10] ((fn f [n] (if (zero? n) k (+ n (f (dec n))))) 4))")
  (check-same "fn: param shadows fn name"
              "((fn foo [foo] (+ foo 1)) 41)")
  (check-same "fn: 3-level nested closure capture"
              "(let [a 1] (let [f (fn [b] (fn [c] (fn [d] (+ a b c d))))] (((f 2) 3) 4)))")
  (check-same "fn: fresh identity per eval"
              "(let [mk (fn [] (fn [] 1))] [(identical? (fn [] 1) (fn [] 1)) (identical? (mk) (mk))])")
  (check-same "fn: metadata via with-meta preserves original and callability"
              "(let [f (fn [x] (+ x 1)) fm (with-meta f {:doc \"inc\" :n 1})] [(meta f) (meta fm) (f 5) (fm 5) (identical? f fm)])")

  ;; Arity errors on fixed, variadic, multi-arity, and with-meta wrapped fns
  (check-same-error "fn arity error: fixed 1 called with 0" "((fn [x] x))" "ArityException")
  (check-same-error "fn arity error: fixed 1 called with 2" "((fn [x] x) 1 2)" "ArityException")
  (check-same-error "fn arity error: variadic [a b & r] called with 1" "((fn [a b & r] r) 1)" "ArityException")
  (check-same-error "fn arity error: multi-arity ([a] [a b c]) called with 2" "((fn ([a] a) ([a b c] c)) 1 2)" "ArityException")
  (check-same-error "fn arity error: multi-arity ([a] [a b c]) called with 4" "((fn ([a] a) ([a b c] c)) 1 2 3 4)" "ArityException")
  (check-same-error "fn arity error: with-meta fn preserves arity error" "((with-meta (fn [x] x) {:k 1}) 1 2)" "ArityException")

  ;; Code-name safety: registering a variadic Tier-0 fn MUST NOT pollute fixed Tier-0 fns
  (with-tier0 "1"
    (lambda ()
      (t0-stats-reset!)
      (let ((vf (jolt-compile-eval "(fn [a b & r] r)" "user"))
            (ff (jolt-compile-eval "(fn [a b] (+ a b))" "user")))
        (ok "code-name safety: variadic Tier-0 fn registered with vfixed=2"
            (equal? 2 (variadic-fixed-arity-of vf)))
        (ok "code-name safety: fixed Tier-0 fn NOT registered as variadic"
            (eq? #f (variadic-fixed-arity-of ff)))
        (ok "code-name safety: both fns executed on Tier-0"
            (and (= 2 (stat-ref (jolt-tier0-stats) 'executed))
                 (= 0 (stat-ref (jolt-tier0-stats) 'punted)))))))

  ;; --- :def (all 4 shapes + :meta-expr + :inline-token + defn) ---
  (with-tier0 "1"
    (lambda ()
      ;; 1. plain declare-var!
      (t0-stats-reset!)
      (let ((v (jolt-compile-eval "(eval '(def t0-decl-plain))" "user")))
        (ok "def shape 1 (declare-var!): returns var" (var-cell? v))
        (ok "def shape 1 (declare-var!): unbound" (jolt-var-unbound? (var-cell-root v)))
        (ok "def shape 1 (declare-var!): executed on Tier-0" (= 0 (stat-ref (jolt-tier0-stats) 'punted))))

      ;; 2. set-var-meta! + declare-var!
      (t0-stats-reset!)
      (let ((v (jolt-compile-eval "(def ^:dynamic *t0-decl-dyn*)" "user")))
        (ok "def shape 2 (meta+declare): returns var" (var-cell? v))
        (ok "def shape 2 (meta+declare): dynamic flag set" (var-cell-dynamic? v))
        (ok "def shape 2 (meta+declare): meta has :dynamic true"
            (equal? #t (jolt-get (var-cell-meta v) (keyword #f "dynamic") #f)))
        (ok "def shape 2 (meta+declare): executed on Tier-0" (= 0 (stat-ref (jolt-tier0-stats) 'punted))))

      ;; 3. def-var-with-meta! with evaluated :meta-expr
      (t0-stats-reset!)
      (let ((v (jolt-compile-eval "(def ^{:k (+ 1 2) :tag String} t0-def-meta \"hello\")" "user")))
        (ok "def shape 3 (with-meta!): returns var" (var-cell? v))
        (ok "def shape 3 (with-meta!): root value" (equal? "hello" (var-cell-root v)))
        (ok "def shape 3 (with-meta!): evaluated :meta-expr :k => 3"
            (equal? 3 (jolt-get (var-cell-meta v) (keyword #f "k") #f)))
        (ok "def shape 3 (with-meta!): resolved :tag Class"
            (jclass? (jolt-get (var-cell-meta v) (keyword #f "tag") #f)))
        (ok "def shape 3 (with-meta!): executed on Tier-0" (= 0 (stat-ref (jolt-tier0-stats) 'punted))))

      ;; 3b. def-var-with-meta! evaluates meta before init (matching compiled)
      (t0-stats-reset!)
      (jolt-compile-eval "(def t0-def-order-log (atom []))" "user")
      (jolt-compile-eval "(def ^{:m (swap! t0-def-order-log conj :meta)} t0-def-order-z (swap! t0-def-order-log conj :init))" "user")
      (ok "def with-meta!: top-level meta evaluated before init"
          (jolt= (with-tier0 "0"
                   (lambda ()
                     (jolt-compile-eval "(def t0-def-order-log-c (atom []))" "user")
                     (jolt-compile-eval "(def ^{:m (swap! t0-def-order-log-c conj :meta)} t0-def-order-z-c (swap! t0-def-order-log-c conj :init))" "user")
                     (jolt-compile-eval "@t0-def-order-log-c" "user")))
                 (jolt-compile-eval "@t0-def-order-log" "user")))
      (ok "def with-meta!: top-level meta-before-init order is [:meta :init]"
          (jolt= (jolt-compile-eval "[:meta :init]" "user")
                 (jolt-compile-eval "@t0-def-order-log" "user")))
      (ok "def with-meta!: meta-before-init executed on Tier-0"
          (= 0 (stat-ref (jolt-tier0-stats) 'punted)))

      ;; 4. def-var-plain! (unpositioned eval)
      (t0-stats-reset!)
      (let ((v (jolt-compile-eval "(eval '(def t0-def-plain 123))" "user")))
        (ok "def shape 4 (plain!): returns var" (var-cell? v))
        (ok "def shape 4 (plain!): root value" (equal? 123 (var-cell-root v)))
        (ok "def shape 4 (plain!): executed on Tier-0" (= 0 (stat-ref (jolt-tier0-stats) 'punted))))

      ;; 5. defn with docstring + attr-map + arglists
      (t0-stats-reset!)
      (let ((v (jolt-compile-eval "(defn t0-add \"adds two\" {:added \"1.0\"} [a b] (+ a b))" "user")))
        (ok "def defn: returns var" (var-cell? v))
        (ok "def defn: callable" (equal? 7 (jolt-compile-eval "(t0-add 3 4)" "user")))
        (ok "def defn: docstring meta"
            (equal? "adds two" (jolt-get (var-cell-meta v) (keyword #f "doc") #f)))
        (ok "def defn: attr-map meta"
            (equal? "1.0" (jolt-get (var-cell-meta v) (keyword #f "added") #f)))
        (ok "def defn: arglists meta"
            (jolt= (jolt-compile-eval "'([a b])" "user")
                   (jolt-get (var-cell-meta v) (keyword #f "arglists") jolt-nil)))
        (ok "def defn: executed on Tier-0" (= 0 (stat-ref (jolt-tier0-stats) 'punted))))

      ;; 6. :inline-token -> jolt-inline-mark!
      (t0-stats-reset!)
      (let* ((ctx (make-analyze-ctx "user"))
             (nd0 (jolt-ce-analyze ctx (jolt-ce-read "(def t0-inlined-fn (fn [x] (+ x 1)))")))
             (nd  (jolt-assoc nd0 (keyword #f "inline-token") "t0-tok-42"))
             (thk (jolt-tier0-try-eval nd ctx "user" #f #f #f)))
        (ok "def :inline-token: compiled without punting" (procedure? thk))
        (let ((v (thk)))
          (ok "def :inline-token: returns var" (var-cell? v))
          (ok "def :inline-token: jolt-inline-root matches stamped token"
              (eq? (var-cell-root v) (jolt-inline-root v "t0-tok-42")))
          (ok "def :inline-token: jolt-inline-root rejects wrong token"
              (eq? jolt-inline-no-root (jolt-inline-root v "wrong-tok")))))))

  ;; --- :quote ---
  (check-same "quote: scalars and symbols" "['foo 'a/bar '() '(1 2 3) '[a b] '{:x 1} '#{1 2}]")
  (check-same "quote: symbol metadata" "(meta '^:tag-a foo)")
  (check-same "quote: collection metadata" "[(meta '^:v [1 2]) (meta '^:m {:a 1}) (meta '^:s #{1})]")
  (check-same "quote: list reader pos metadata has no :file"
              "(let [m (meta '(a b))] [(integer? (:line m)) (integer? (:column m)) (contains? m :file)])")
  (check-same "quote: sourced forms inside quote"
              "(let [q '[#inst \"2020-01-01T00:00:00Z\" #uuid \"550e8400-e29b-41d4-a716-446655440000\" 1.5M #my/tag [1 2]]] [(pr-str (nth q 0)) (pr-str (nth q 1)) (nth q 2) (pr-str (nth q 3))])")
  (check-same "quote: per-site identity (same site -> true, distinct sites -> false)"
              "(let [f (fn [] '(1 2 3))] [(identical? (f) (f)) (identical? '(1 2 3) '(1 2 3))])")

  ;; --- :vector, :map, :set ---
  (check-same "vector: empty, 1..4, 6 elements"
              "[(identical? [] []) [1] [1 2] [1 2 3] [1 2 3 4] [1 2 3 4 5 6]]")
  (check-same "vector: left-to-right eval order"
              "(let [a (atom [])] [(swap! a conj 1) (swap! a conj 2) (swap! a conj 3) (swap! a conj 4) (swap! a conj 5)] @a)")
  (check-same "vector: reader metadata" "(meta ^{:tag :v :k (+ 1 2)} [1 2])")
  (check-same "map: empty, 1, 2, 3, 10 (hash) entries"
              "[(identical? {} {}) {:a 1} {:a 1 :b 2} {:a 1 :b 2 :c 3} {:a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9 :j 10}]")
  (check-same "map: dynamic keys + left-to-right eval order"
              "(let [a (atom [])] {(do (swap! a conj :k1) :a) (do (swap! a conj :v1) 1) (do (swap! a conj :k2) :b) (do (swap! a conj :v2) 2) (do (swap! a conj :k3) :c) (do (swap! a conj :v3) 3)} @a)")
  (check-same "map: reader metadata" "(meta ^{:m (+ 2 3)} {:a 1})")
  (check-same "map: constant hoisting identity" "(let [f (fn [] {:a 1 :b [2 3]})] (identical? (f) (f)))")
  (check-same-error "map: duplicate dynamic key (2 entries)" "(let [x 1 y 1] {x :a y :b})" "Duplicate key")
  (check-same-error "map: duplicate dynamic key (3 entries)" "(let [x :a y :a] {x 1 :b 2 y 3})" "Duplicate key")
  (check-same "set: empty, 1, 2, 3, 5 elements"
              "[(identical? #{} #{}) #{1} #{1 2} #{1 2 3} #{1 2 3 4 5}]")
  (check-same "set: constant set holding quoted symbol is hoisted per site"
              "(let [f (fn [] #{:for 'for})] (identical? (f) (f)))")
  (check-same "set: dynamic elements + left-to-right eval order"
              "(let [a (atom [])] #{(do (swap! a conj 1) :a) (do (swap! a conj 2) :b) (do (swap! a conj 3) :c) (do (swap! a conj 4) :d)} @a)")
  (check-same "set: reader metadata" "(meta ^{:s true} #{1 2})")
  (check-same-error "set: duplicate dynamic element (2 items)" "(let [x 1 y 1] #{x y})" "Duplicate key")
  (check-same-error "set: duplicate dynamic element (4 items)" "(let [x :a y :a] #{:z x :w y})" "Duplicate key")

  ;; --- :regex, :inst, :uuid, :bigdec ---
  (check-same "regex: matching and per-site identity"
              "(let [f (fn [] #\"[a-z]+([0-9]+)\")] [(re-find (f) \"abc42\") (identical? (f) (f)) (identical? #\"abc\" #\"abc\")])")
  (check-same "inst: value and dead-branch safety"
              "[(pr-str #inst \"2020-01-01T00:00:00Z\") (if false #inst \"not-a-date\" :ok)]")
  (check-same "uuid: value and equality"
              "[(= #uuid \"550e8400-e29b-41d4-a716-446655440000\" #uuid \"550e8400-e29b-41d4-a716-446655440000\") (pr-str #uuid \"550e8400-e29b-41d4-a716-446655440000\")]")
  (check-same "bigdec: value and arithmetic"
              "[(+ 1.5M 2.25M) (= 1.5M 1.5M) (pr-str 123.45M)]")
  (with-tier0 "1"
    (lambda ()
      (t0-stats-reset!)
      (ok "inst hoisted per-site identity on Tier-0"
          (equal? #t (jolt-compile-eval "(let [f (fn [] #inst \"2020-01-01T00:00:00Z\")] (identical? (f) (f)))" "user")))
      (ok "uuid hoisted per-site identity on Tier-0"
          (equal? #t (jolt-compile-eval "(let [f (fn [] #uuid \"550e8400-e29b-41d4-a716-446655440000\")] (identical? (f) (f)))" "user")))
      (ok "bigdec hoisted per-site identity on Tier-0"
          (equal? #t (jolt-compile-eval "(let [f (fn [] 1.5M)] (identical? (f) (f)))" "user")))
      (ok "inst/uuid/bigdec all executed on Tier-0"
          (= 0 (stat-ref (jolt-tier0-stats) 'punted)))))

  ;; --- Whole-form punt: zero side effects & clean fallback ---
  (with-tier0 "1"
    (lambda ()
      (jolt-compile-eval "(def t0-punt-side-fx (atom 0))" "user")
      (t0-stats-reset!)
      (let* ((f (jolt-compile-eval "(let [_ (swap! t0-punt-side-fx inc)] (fn [] (let [x 1] (if x (letfn [(even? [n] (if (zero? n) true (odd? (dec n)))) (odd? [n] (if (zero? n) false (even? (dec n))))] (even? 4)) false))))" "user"))
             (s (jolt-tier0-stats))
             (r (jolt-invoke f))
             (cnt (jolt-compile-eval "@t0-punt-side-fx" "user")))
        (ok "punt side-effect freedom: nested letfn* result is true" (equal? #t r))
        (ok "punt side-effect freedom: pre-punt swap! ran exactly once" (equal? 1 cnt))
        (ok "punt side-effect freedom: whole form punted (0 executed, 1 punted)"
            (and (= 0 (stat-ref s 'executed)) (= 1 (stat-ref s 'punted))))
        (ok "punt side-effect freedom: recorded letrec op punt" (= 1 (op-count s 'letrec))))

      ;; fn with :nhints punts cleanly until jolt-65
      (t0-stats-reset!)
      (let* ((r (jolt-compile-eval "((fn [^long x] (+ x 1)) 41)" "user"))
             (s (jolt-tier0-stats)))
        (ok "fn-nhint punt: result matches compiled (42)" (equal? 42 r))
        (ok "fn-nhint punt: recorded fn-nhint op punt" (= 1 (op-count s 'fn-nhint))))))

  (printf "tier0: ~a checks, ~a failure(s)\n" total fails)
  (unless (= fails 0) (exit 1)))

;; ============================================================================
;; 2. Corpus punt-census mode (--census or JOLT_TIER0_CENSUS=1)
;; ============================================================================
(define (run-corpus-census!)
  (define (slurp path)
    (call-with-input-file path
      (lambda (p)
        (let loop ((cs '()) (c (read-char p)))
          (if (eof-object? c) (list->string (reverse cs))
              (loop (cons c cs) (read-char p)))))))
  (define corpus (jolt-read-string (slurp "test/chez/corpus.edn")))
  (define kw-label    (keyword #f "label"))
  (define kw-actual   (keyword #f "actual"))
  (define kw-expected (keyword #f "expected"))
  (define kw-throws   (keyword #f "throws"))
  (define skip-blocking
    (let ((h (make-hashtable string-hash string=?)))
      (for-each (lambda (l) (hashtable-set! h l #t))
                '("promise undelivered"
                  "require missing lib throws" "use missing lib throws"
                  "cancel an in-flight future returns true"
                  "future-cancelled? after cancel"))
      h))
  (define known-fail
    (let ((h (make-hashtable string-hash string=?)))
      (for-each (lambda (l) (hashtable-set! h l #t))
                '("getMessage on a thrown string"
                  "close on throw" "macroexpand-1"
                  "bean is the map" "proxy resolves nil"
                  "transient vector" "transient map"
                  "atom override fires nested"
                  "reader conditional" "reader cond :jolt" "reader cond no match"
                  "reader cond splice" "reader cond splice no match"
                  "nil nested" "bool nested"
                  "double and float reject a char; the integer casts take its code point"
                  "no param vector"))
      h))

  ;; World snapshot/reset matching host/chez/run-corpus.ss
  (define zj-base (let ((h (make-hashtable string-hash string=?)))
    (vector-for-each (lambda (k) (hashtable-set! h k #t)) (hashtable-keys var-table)) h))
  (define zj-roots
    (let ((acc '()))
      (vector-for-each (lambda (k) (let ((c (hashtable-ref var-table k #f)))
                         (when c (set! acc (cons (cons c (var-cell-root c)) acc)))))
                       (hashtable-keys var-table))
      acc))
  (define (zj-snap ht) (let ((h (make-hashtable string-hash string=?)))
    (vector-for-each (lambda (k) (hashtable-set! h k #t)) (hashtable-keys ht)) h))
  (define (zj-prune! ht base) (vector-for-each
    (lambda (k) (unless (hashtable-ref base k #f) (hashtable-delete! ht k))) (hashtable-keys ht)))
  (define zj-ns-base (zj-snap ns-registry))
  (define zj-type-base (zj-snap type-registry))
  (define zj-ghier (var-cell-lookup "clojure.core" "global-hierarchy"))
  (define (zj-reset!)
    (jolt-with-mutex var-table-mu
      (vector-for-each (lambda (k) (unless (hashtable-ref zj-base k #f) (hashtable-delete! var-table k)))
                       (hashtable-keys var-table)))
    (rebuild-ns-cells-index!)
    (for-each (lambda (cr) (unless (eq? (var-cell-root (car cr)) (cdr cr))
                             (var-root-set! (car cr) (cdr cr)))) zj-roots)
    (jolt-with-mutex ns-registry-mu (zj-prune! ns-registry zj-ns-base))
    (prune-type-registry! (lambda (k) (hashtable-ref zj-type-base k #f)))
    (hashtable-clear! ns-alias-table)
    (hashtable-clear! ns-refer-table)
    (hashtable-clear! ns-refer-all-table)
    (hashtable-clear! ns-refer-all-exclude-table)
    (hashtable-clear! ns-core-exclude-table)
    (when zj-ghier (jolt-invoke (var-deref "clojure.core" "reset!")
                     (var-cell-root zj-ghier) (jolt-invoke (var-deref "clojure.core" "make-hierarchy"))))
    (set-chez-ns! "user"))

  (let* ((limit-str (getenv "JOLT_CORPUS_LIMIT"))
         (limit (and limit-str (string->number limit-str)))
         (nc (pvec-count corpus))
         (stride (if (and limit (> limit 0)) (max 1 (quotient nc limit)) 1))
         (cases-run 0)
         (t0-diverged '()))
    (t0-stats-reset!)
    (with-tier0 "1"
      (lambda ()
        (let loop ((i 0))
          (when (< i nc)
            (let* ((row (pvec-nth-d corpus i jolt-nil))
                   (label (jolt-get row kw-label))
                   (ev-src (jolt-get row kw-expected))
                   (av-src (jolt-get row kw-actual)))
              (unless (or (jolt-truthy? (jolt-get row kw-throws))
                          (hashtable-ref skip-blocking label #f))
                (set! cases-run (+ cases-run 1))
                (zj-reset!)
                (let* ((before-exec (stat-ref (jolt-tier0-stats) 'executed))
                       (got (guard (e (#t (cons 'err e)))
                              (cons 'ok (jolt-compile-eval av-src "user"))))
                       (after-exec (stat-ref (jolt-tier0-stats) 'executed)))
                  (when (and (> after-exec before-exec)
                             (not (hashtable-ref known-fail label #f)))
                    (let ((exp (with-tier0 "0"
                                 (lambda ()
                                   (guard (e (#t (cons 'err e)))
                                     (cons 'ok (jolt-compile-eval ev-src "user")))))))
                      (when (eq? (car exp) 'ok)
                        (unless (and (eq? (car got) 'ok) (jolt= (cdr got) (cdr exp)))
                          (set! t0-diverged
                                (cons (list label
                                            (if (eq? (car got) 'ok) (jolt-pr-str (cdr got)) (cdr got))
                                            (jolt-pr-str (cdr exp)))
                                      t0-diverged)))))))))
            (loop (+ i stride))))))
    (let* ((s (jolt-tier0-stats))
           (att (stat-ref s 'attempts))
           (exe (stat-ref s 'executed))
           (pun (stat-ref s 'punted))
           (pct (if (> att 0) (inexact->exact (round (* 100.0 (/ exe att)))) 0))
           (by-reason (list-sort (lambda (a b) (> (cdr a) (cdr b))) (stat-ref s 'by-reason)))
           (by-op     (list-sort (lambda (a b) (> (cdr a) (cdr b))) (stat-ref s 'by-op))))
      (printf "tier0-census: cases=~a forms=~a executed=~a (~a%) punted=~a\n"
              cases-run att exe pct pun)
      (printf "  by-reason:")
      (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) by-reason)
      (newline)
      (printf "  by-op:")
      (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) by-op)
      (newline)
      (printf "  tier0-diverged=~a\n" (length t0-diverged))
      (when (and (member "--strict" args) (not (null? t0-diverged)))
        (printf "FAIL: ~a corpus case(s) diverged under Tier-0:\n" (length t0-diverged))
        (for-each (lambda (d)
                    (printf "  [~a]\n    got: ~s\n    exp: ~s\n" (car d) (cadr d) (caddr d)))
                  (reverse t0-diverged))
        (exit 1)))))

(if census-mode?
    (run-corpus-census!)
    (run-unit-tests!))
(exit 0)

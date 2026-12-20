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
  ;; "0": the compiled back end (interp.ss t0-compiled-only); "1": Tier-0
  (parameterize ((t0-compiled-only (string=? val "0"))) (thunk)))

(define (slurp-file path)
  (call-with-input-file path
    (lambda (p)
      (let loop ((cs '()) (c (read-char p)))
        (if (eof-object? c) (list->string (reverse cs))
            (loop (cons c cs) (read-char p)))))))

(define (string-contains? hay needle)
  (let ((hl (string-length hay))
        (nl (string-length needle)))
    (let loop ((i 0))
      (cond ((> (+ i nl) hl) #f)
            ((string=? (substring hay i (+ i nl)) needle) #t)
            (else (loop (+ i 1)))))))

(define (hex-char? c)
  (or (and (char>=? c #\0) (char<=? c #\9))
      (and (char>=? c #\a) (char<=? c #\f))
      (and (char>=? c #\A) (char<=? c #\F))))

;; Mask per-instance identity hashes inside `#object[...]` renderings
;; (`0x<hex>` -> `0xHEX`, `@<hex>` -> `@HEX`) without touching ordinary text.
(define (normalize-id-hashes s)
  (let ((n (string-length s)))
    (let loop ((i 0) (in-obj? #f) (out '()))
      (cond
        ((>= i n) (list->string (reverse out)))
        ((and (not in-obj?)
              (<= (+ i 8) n)
              (string=? (substring s i (+ i 8)) "#object["))
         (loop (+ i 8) #t (append (reverse (string->list "#object[")) out)))
        ((and in-obj? (char=? (string-ref s i) #\]))
         (loop (+ i 1) #f (cons #\] out)))
        ((and in-obj?
              (<= (+ i 3) n)
              (char=? (string-ref s i) #\0)
              (char=? (string-ref s (+ i 1)) #\x)
              (hex-char? (string-ref s (+ i 2))))
         (let skip ((j (+ i 2)))
           (if (and (< j n) (hex-char? (string-ref s j)))
               (skip (+ j 1))
               (loop j #t (append (reverse (string->list "0xHEX")) out)))))
        ((and in-obj?
              (<= (+ i 2) n)
              (char=? (string-ref s i) #\@)
              (hex-char? (string-ref s (+ i 1))))
         (let skip ((j (+ i 1)))
           (if (and (< j n) (hex-char? (string-ref s j)))
               (skip (+ j 1))
               (loop j #t (append (reverse (string->list "@HEX")) out)))))
        (else
         (loop (+ i 1) in-obj? (cons (string-ref s i) out)))))))

(define (val-class-name v)
  (guard (_ (#t "?"))
    (if (jolt-nil? v) "nil" (jolt-class-name v))))

(define (val-pr-str v)
  (guard (_ (#t "<unprintable>")) (jolt-pr-str v)))

;; Recursive canonical representation: preserves every value's exact class,
;; metadata, and element order across vectors, seqs, and PersistentArrayMap,
;; while sorting entries only of genuinely unordered PersistentHashMap and
;; PersistentHashSet at any nesting depth.
(define (canonical-val-repr* v depth)
  (let* ((cls (val-class-name v))
         (m (guard (_ (#t jolt-nil)) (jolt-meta v)))
         (meta-prefix
          (if (or (jolt-nil? m) (<= depth 0))
              ""
              (string-append "^" (canonical-val-repr* m (- depth 1)) " ")))
         (body
          (cond
            ((<= depth 0)
             (string-append cls ":" (normalize-id-hashes (val-pr-str v))))
            ((and (pmap? v) (string=? cls "clojure.lang.PersistentHashMap"))
             (string-append cls "{"
               (apply string-append
                 (list-sort string<?
                   (pmap-fold v
                     (lambda (k val acc)
                       (cons (string-append (canonical-val-repr* k (- depth 1))
                                            "=>"
                                            (canonical-val-repr* val (- depth 1))
                                            ",")
                             acc))
                     '())))
               "}"))
            ((and (pmap? v) (string=? cls "clojure.lang.PersistentArrayMap"))
             (string-append cls "{"
               (apply string-append
                 (reverse
                   (pmap-fold-fwd v
                     (lambda (k val acc)
                       (cons (string-append (canonical-val-repr* k (- depth 1))
                                            "=>"
                                            (canonical-val-repr* val (- depth 1))
                                            ",")
                             acc))
                     '())))
               "}"))
            ((and (pset? v) (string=? cls "clojure.lang.PersistentHashSet"))
             (string-append cls "#{"
               (apply string-append
                 (list-sort string<?
                   (pset-fold v
                     (lambda (elem acc)
                       (cons (string-append (canonical-val-repr* elem (- depth 1)) ",") acc))
                     '())))
               "}"))
            ((pvec? v)
             (let ((n (pvec-count v)))
               (let loop ((i 0) (parts '()))
                 (if (< i n)
                     (loop (+ i 1)
                           (cons (string-append (canonical-val-repr* (pvec-nth-d v i jolt-nil) (- depth 1)) ",")
                                 parts))
                     (string-append cls "[" (apply string-append (reverse parts)) "]")))))
            ((or (jolt-seq? v) (jolt-lazyseq? v))
             (guard (_ (#t (string-append cls ":" (normalize-id-hashes (val-pr-str v)))))
               (let loop ((s (jolt-seq v)) (parts '()) (n 0))
                 (if (or (jolt-nil? s) (>= n 4096))
                     (string-append cls "(" (apply string-append (reverse parts)) ")")
                     (loop (jolt-next s)
                           (cons (string-append (canonical-val-repr* (jolt-first s) (- depth 1)) ",")
                                 parts)
                           (+ n 1))))))
            (else
             (string-append cls ":" (normalize-id-hashes (val-pr-str v)))))))
    (string-append meta-prefix body)))

(define (canonical-val-repr v)
  (canonical-val-repr* v 32))

;; Strict value parity: checks class name, jolt= (treating NaN==NaN; a throwing
;; jolt= is a mismatch, never a match), and recursive canonical-val-repr
;; (which always checks nested element classes, metadata, and exact array-map /
;; sequential order, sorting only unordered hash maps/sets).
;; For clojure.core.Eduction (whose jolt= is reference identity and jolt-pr-str
;; prints only #object[clojure.core.Eduction 0x...]), normalize only the identity
;; hash in the printed form AND verify strict parity of the realized seq + meta.
(define (strict-ok-match? va ca sa vb cb sb)
  (and (equal? ca cb)
       (cond
         ((and (flonum? va) (flonum? vb) (flnan? va) (flnan? vb))
          (equal? (canonical-val-repr va) (canonical-val-repr vb)))
         ((equal? ca "clojure.core.Eduction")
          (and (string=? (normalize-id-hashes sa) (normalize-id-hashes sb))
               (equal? (canonical-val-repr va) (canonical-val-repr vb))
               (let ((sq-a (guard (_ (#t 'eduction-seq-err)) (jolt-seq va)))
                     (sq-b (guard (_ (#t 'eduction-seq-err)) (jolt-seq vb))))
                 (and (not (eq? sq-a 'eduction-seq-err))
                      (not (eq? sq-b 'eduction-seq-err))
                      (strict-ok-match? sq-a (val-class-name sq-a) (val-pr-str sq-a)
                                        sq-b (val-class-name sq-b) (val-pr-str sq-b))))))
         (else
          (and (guard (_ (#t #f)) (jolt= va vb))
               (equal? (canonical-val-repr va) (canonical-val-repr vb)))))))

;; Evaluate SRC on both the compiled back end and Tier-0,
;; asserting identical jolt=, class, and pr-str results AND that Tier-0 actually
;; executed (>=1 executed, 0 punted).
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
    (let* ((cc (val-class-name compiled))
           (cs (val-pr-str compiled))
           (tc (val-class-name t0-val))
           (ts (val-pr-str t0-val))
           (eq-ok (strict-ok-match? compiled cc cs t0-val tc ts))
           (exec-ok (and (>= (stat-ref t0-stats 'executed) 1)
                         (= 0 (stat-ref t0-stats 'punted)))))
      (unless (and eq-ok exec-ok)
        (set! fails (+ fails 1))
        (printf "FAIL: ~a\n" name)
        (unless eq-ok
          (printf "  compiled: ~a | ~a\n  tier0:    ~a | ~a\n" cc cs tc ts))
        (unless exec-ok
          (printf "  stats:    ~s\n" t0-stats))))))

;; Evaluate SRC expecting an exception in both compiled and Tier-0 modes,
;; verifying the whole normalized rendered exception matches compiled mode,
;; contains EXPECT-SUB, and Tier-0 did not punt.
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
    (let* ((both-err (and (eq? (car c-res) 'err) (eq? (car t-res) 'err)))
           (c-norm (and both-err (normalize-id-hashes (cdr c-res))))
           (t-norm (and both-err (normalize-id-hashes (cdr t-res))))
           (same-msg (and both-err (string=? c-norm t-norm)))
           (c-match (and both-err (string-contains? (cdr c-res) expect-sub)))
           (t-match (and both-err (string-contains? (cdr t-res) expect-sub)))
           (exec-ok (and (>= (stat-ref t0-stats 'executed) 1)
                         (= 0 (stat-ref t0-stats 'punted)))))
      (unless (and both-err same-msg c-match t-match exec-ok)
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
  ;; a binding the body never reads is not stored (its slot would hold the old
  ;; value while the next is computed); its init and recur values still run,
  ;; in order with the others
  (check-same "loop: an unread binding's init and recur values run in order"
              "(let [a (atom [])] (loop [i 0 w (do (swap! a conj :init) []) j (do (swap! a conj :j) 0)] (if (< i 3) (recur (inc i) (do (swap! a conj i) [i]) (do (swap! a conj (- i)) (+ j i))) [j @a])))")
  (check-same "loop: an unread binding beside a fn that captures the others"
              "(loop [i 0 w nil fs []] (if (< i 3) (recur (inc i) (vec (range i)) (conj fs (fn [] i))) (mapv #(%) fs)))")
  (check-same "loop: a binding read only by a later binding's init"
              "(loop [a 5 b (* a 2) i 0] (if (< i 2) (recur 1 7 (inc i)) [b i]))")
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

  ;; --- :throw & :try (catch, multi-class, rethrow, finally, binding, call-cc, fibers) ---
  (check-same "try: empty and body-only"
              "[(try) (try 42) (try 1 2 3)]")
  (check-same "try: empty catch and empty finally"
              "[(try (finally)) (try 42 (finally)) (try (catch Exception e)) (try (throw (ex-info \"e\" {})) (catch Exception e))]")
  (check-same-error "throw: uncaught ex-info"
                    "(throw (ex-info \"t0-boom\" {:code 7}))"
                    "t0-boom")
  (check-same "try/catch: ex-info message and data"
              "(try (throw (ex-info \"boom\" {:a 1})) (catch clojure.lang.ExceptionInfo e [(ex-message e) (ex-data e)]))")
  (check-same "try/catch: multi-class dispatch (IAE, ExceptionInfo, Exception, Throwable)"
              "(let [run (fn [f]
                          (try
                            (f)
                            (catch IllegalArgumentException e [:iae (ex-message e)])
                            (catch ArithmeticException e [:arith])
                            (catch clojure.lang.ExceptionInfo e [:ex-info (ex-data e)])
                            (catch Exception e [:ex])
                            (catch Throwable e [:th])))]
                 [(run (fn [] :ok))
                  (run (fn [] (/ 1 0)))
                  (run (fn [] (throw (ex-info \"ei\" {:k 1}))))
                  (run (fn [] (throw :non-ex)))])")
  (check-same "try/catch: :default catches non-Throwable thrown value"
              "[(try (throw \"raw-str\") (catch :default e e))
                (try (throw :kw-val) (catch Throwable t t))]")
  (check-same "try/catch: unmatched catch rethrows to outer catch"
              "(try
                 (try
                   (throw (ex-info \"inner\" {:v 9}))
                   (catch ArithmeticException e :wrong))
                 (catch clojure.lang.ExceptionInfo e [:outer (ex-data e)]))")
  (check-same "try/catch: explicit rethrow preserves value to outer catch"
              "(try
                 (try
                   (throw (ex-info \"re\" {:n 3}))
                   (catch Exception e (throw e)))
                 (catch clojure.lang.ExceptionInfo e [(ex-message e) (ex-data e)]))")
  (check-same "try/catch: throwing new exception inside catch propagates new exception"
              "(try
                 (try
                   (throw (ex-info \"first\" {}))
                   (catch Exception e (throw (ex-info \"second\" {:orig (ex-message e)}))))
                 (catch clojure.lang.ExceptionInfo e [(ex-message e) (ex-data e)]))")
  (check-same "try/finally: runs on return and preserves body return value"
              "(let [log (atom [])]
                 (let [v (try
                           (swap! log conj :body)
                           :body-val
                           (finally
                             (swap! log conj :fin)
                             :ignored-fin-val))]
                   [v @log]))")
  (check-same "try/finally: runs on throw and propagates original exception"
              "(let [log (atom [])]
                 (let [v (try
                           (try
                             (swap! log conj :body)
                             (throw (ex-info \"boom\" {:x 1}))
                             (finally
                               (swap! log conj :fin)))
                           (catch clojure.lang.ExceptionInfo e [:caught (ex-message e)]))]
                   [v @log]))")
  (check-same "try/catch/finally: normal, caught, and rethrown paths"
              "(let [run (fn [mode]
                          (let [log (atom [])]
                            (let [res (try
                                        (try
                                          (swap! log conj :body)
                                          (when (not= mode :ok)
                                            (throw (ex-info \"err\" {:m mode})))
                                          :ok-val
                                          (catch clojure.lang.ExceptionInfo e
                                            (swap! log conj :catch)
                                            (if (= mode :rethrow)
                                              (throw e)
                                              [:handled (:m (ex-data e))]))
                                          (finally
                                            (swap! log conj :finally)))
                                        (catch clojure.lang.ExceptionInfo e
                                          [:outer (:m (ex-data e))]))]
                              [res @log])))]
                 [(run :ok) (run :catch) (run :rethrow)])")
  (check-same "try/finally: throw in finally replaces return value and original throw"
              "[(try
                  (try :ok (finally (throw (ex-info \"fin-ret\" {}))))
                  (catch clojure.lang.ExceptionInfo e (ex-message e)))
                (try
                  (try (throw (ex-info \"orig\" {})) (finally (throw (ex-info \"fin-err\" {}))))
                  (catch clojure.lang.ExceptionInfo e (ex-message e)))]")
  (check-same "try: nested try/catch/finally + closure capturing caught exception"
              "(let [log (atom [])]
                 (let [res (try
                             (throw (ex-info \"outer\" {:o 1}))
                             (catch Exception e1
                               (let [f (fn [] (ex-message e1))]
                                 (try
                                   (throw (ex-info \"inner\" {:i 2}))
                                   (catch Exception e2
                                     [(f) (ex-message e2)])
                                   (finally
                                     (try
                                       (throw (ex-info \"fin-inner\" {}))
                                       (catch Exception e3
                                         (swap! log conj (ex-message e3))))
                                     (swap! log conj :inner-fin)))))
                             (finally
                               (swap! log conj :outer-fin)))]
                   [res @log]))")
  (check-same "try: inner loop/recur inside try, catch, and finally"
              "(let [log (atom [])]
                 [(try
                    (loop [i 0 s 0] (if (< i 5) (recur (inc i) (+ s i)) s))
                    (finally
                      (swap! log conj (loop [i 0 s 0] (if (< i 4) (recur (inc i) (+ s i)) s)))))
                  (try
                    (throw (ex-info \"go\" {}))
                    (catch Exception _
                      (loop [i 0 s 0] (if (< i 6) (recur (inc i) (+ s i)) s))))
                  @log])")

  ;; binding (expands to push-binding1! + try/finally pop-thread-bindings)
  (jolt-compile-eval "(def ^:dynamic *t0-dyn-a* :root-a)" "user")
  (jolt-compile-eval "(def ^:dynamic *t0-dyn-b* :root-b)" "user")
  (check-same "binding: normal return, nested binding, and restoration on throw"
              "(let [before [*t0-dyn-a* *t0-dyn-b*]
                     mid (binding [*t0-dyn-a* :a1]
                           [*t0-dyn-a*
                            (binding [*t0-dyn-a* :a2 *t0-dyn-b* :b2]
                              [*t0-dyn-a* *t0-dyn-b*])
                            *t0-dyn-a*])
                     caught (try
                              (binding [*t0-dyn-a* :temp]
                                (throw (ex-info \"in-bind\" {:v *t0-dyn-a*})))
                              (catch clojure.lang.ExceptionInfo e (ex-data e)))
                     after [*t0-dyn-a* *t0-dyn-b*]]
                 [before mid caught after])")

  ;; Runtime contracts: jolt-catch-complete!, :catch-raw-sym, call-cc, fibers, interrupt masking
  (with-tier0 "1"
    (lambda ()
      ;; jolt-catch-complete! clears jolt-throw-cont and jolt-throw-sitep after catch completes
      (t0-stats-reset!)
      (let* ((r (jolt-compile-eval "(try (throw (ex-info \"clr\" {})) (catch Exception e (ex-message e)))" "user"))
             (s (jolt-tier0-stats)))
        (ok "try/catch: catch-complete! cleared jolt-throw-cont" (eq? #f (jolt-throw-cont)))
        (ok "try/catch: catch-complete! cleared jolt-throw-sitep" (eq? #f (jolt-throw-sitep)))
        (ok "try/catch: result ok and executed on Tier-0"
            (and (equal? "clr" r) (= 1 (stat-ref s 'executed)) (= 0 (stat-ref s 'punted)))))

      ;; Rethrow preserves original jolt-throw-cont until an outer catch completes
      (let ((seen-tc #f)
            (rethrow-tc #f))
        (def-var! "user" "t0-snap-tc-1" (lambda () (set! seen-tc (jolt-throw-cont)) jolt-nil))
        (def-var! "user" "t0-snap-tc-2" (lambda () (set! rethrow-tc (jolt-throw-cont)) jolt-nil))
        (t0-stats-reset!)
        (let* ((r (jolt-compile-eval
                    "(try
                       (try
                         (throw (ex-info \"rethrow-tc\" {}))
                         (catch Exception e
                           (t0-snap-tc-1)
                           (throw e)))
                       (catch Exception e
                         (t0-snap-tc-2)
                         (ex-message e)))"
                    "user"))
               (s (jolt-tier0-stats)))
          (ok "try/catch rethrow: original throw-cont preserved across rethrow"
              (and (pair? seen-tc) (eq? seen-tc rethrow-tc)))
          (ok "try/catch rethrow: outer catch-complete! cleared jolt-throw-cont"
              (eq? #f (jolt-throw-cont)))
          (ok "try/catch rethrow: result ok and executed on Tier-0"
              (and (equal? "rethrow-tc" r) (= 1 (stat-ref s 'executed)) (= 0 (stat-ref s 'punted))))))

      ;; :catch-raw-sym binds raw condition while :catch-sym binds unwrapped value
      (t0-stats-reset!)
      (let* ((ctx (make-analyze-ctx "user"))
             (nd (jolt-hash-map
                   (keyword #f "op") (keyword #f "try")
                   (keyword #f "body") (jolt-ce-analyze ctx (jolt-ce-read "(throw (ex-info \"raw-test\" {:ok true}))"))
                   (keyword #f "catch-sym") "_t0_e"
                   (keyword #f "catch-raw-sym") "_t0_raw"
                   (keyword #f "catch-body")
                   (jolt-hash-map
                     (keyword #f "op") (keyword #f "vector")
                     (keyword #f "items")
                     (jolt-vector
                       (jolt-hash-map (keyword #f "op") (keyword #f "local") (keyword #f "name") "_t0_e")
                       (jolt-hash-map (keyword #f "op") (keyword #f "local") (keyword #f "name") "_t0_raw")))))
             (thk (jolt-tier0-try-eval nd ctx "user" #f #f #f)))
        (ok "try :catch-raw-sym: compiled on Tier-0" (procedure? thk))
        (let* ((res (thk))
               (unwrapped (pvec-nth-d res 0 jolt-nil))
               (raw (pvec-nth-d res 1 jolt-nil)))
          (ok "try :catch-raw-sym: catch-sym received unwrapped ex-info"
              (and (jolt-ex-info-record? unwrapped)
                   (equal? "raw-test" (jolt-ex-info-record-message unwrapped))))
          (ok "try :catch-raw-sym: catch-raw-sym received raw &jolt-throw condition"
              (and (jolt-throw-condition? raw)
                   (eq? unwrapped (jolt-unwrap-throw raw))))))

      ;; Load jolt.continuations and jolt.fibers for call-cc and fiber tests
      (jolt-invoke (var-deref "clojure.core" "load-string") (slurp-file "stdlib/jolt/continuations.clj"))
      (jolt-invoke (var-deref "clojure.core" "load-string") (slurp-file "stdlib/jolt/fibers.clj"))
      (set-chez-ns! "user")))

  ;; jolt.continuations/call-cc inside try/catch/finally (compiled vs Tier-0)
  (check-same "call-cc inside try/catch/finally: escape runs inner finally, not catch"
              "(let [log (atom [])]
                 (let [v (try
                           (jolt.continuations/call-cc
                             (fn [esc]
                               (try
                                 (swap! log conj :in-inner)
                                 (esc :escaped)
                                 (swap! log conj :unreachable)
                                 (finally (swap! log conj :inner-fin)))))
                           (catch Exception e :caught)
                           (finally (swap! log conj :outer-fin)))]
                   [v @log]))")
  (check-same "call-cc inside try/catch: throw inside call-cc is caught normally"
              "(let [log (atom [])]
                 (let [v (try
                           (jolt.continuations/call-cc
                             (fn [esc]
                               (swap! log conj :before-throw)
                               (throw (ex-info \"cc-boom\" {:n 5}))
                               (esc :never)))
                           (catch clojure.lang.ExceptionInfo e
                             (swap! log conj :caught)
                             (ex-data e))
                           (finally (swap! log conj :fin)))]
                   [v @log]))")
  (check-same "call-cc outside try/finally: escape runs finally and restores binding"
              "(let [log (atom [])]
                 (let [v (jolt.continuations/call-cc
                           (fn [esc]
                             (binding [*t0-dyn-a* :bound-in-cc]
                               (try
                                 (swap! log conj *t0-dyn-a*)
                                 (esc :out)
                                 (finally (swap! log conj :fin-on-esc))))))]
                   [v *t0-dyn-a* @log]))")

  ;; Fiber park/resume across try/finally, try/catch/finally, binding, and call-cc
  (check-same "fiber park/resume across try/finally: finally does not fire prematurely on park"
              "(let [log (atom [])
                     entered (promise)
                     gate (promise)
                     f (jolt.fibers/spawn
                         (fn []
                           (try
                             (swap! log conj :before-park)
                             (deliver entered true)
                             (let [v @gate]
                               (swap! log conj [:resumed v])
                               v)
                             (finally
                               (swap! log conj :finally)))))]
                 @entered
                 (loop [i 0]
                   (when (and (< i 500) (not= :parked (jolt.fibers/state f)))
                     (deref (promise) 1 nil)
                     (recur (inc i))))
                 (let [mid-state (jolt.fibers/state f)
                       mid-log @log]
                   (deliver gate :go)
                   (let [res (jolt.fibers/join f)]
                     [mid-state mid-log @log res])))")
  (check-same "fiber park/resume across try/catch/finally with throw after resume"
              "(let [log (atom [])
                     entered (promise)
                     gate (promise)
                     f (jolt.fibers/spawn
                         (fn []
                           (try
                             (swap! log conj :start)
                             (deliver entered true)
                             (let [v @gate]
                               (throw (ex-info \"after-park\" {:v v})))
                             (catch clojure.lang.ExceptionInfo e
                               (swap! log conj [:caught (:v (ex-data e))])
                               :recovered)
                             (finally
                               (swap! log conj :finally)))))]
                 @entered
                 (loop [i 0]
                   (when (and (< i 500) (not= :parked (jolt.fibers/state f)))
                     (deref (promise) 1 nil)
                     (recur (inc i))))
                 (let [mid-log @log]
                   (deliver gate :boom)
                   (let [res (jolt.fibers/join f)]
                     [mid-log @log res])))")
  (check-same "fiber park/resume across binding (try/finally) preserves dynamic var"
              "(let [entered (promise)
                     gate (promise)
                     f (jolt.fibers/spawn
                         (fn []
                           (binding [*t0-dyn-a* :fiber-val]
                             (let [a1 *t0-dyn-a*]
                               (deliver entered true)
                               @gate
                               [a1 *t0-dyn-a*]))))]
                 @entered
                 (deliver gate true)
                 [(jolt.fibers/join f) *t0-dyn-a*])")
  (check-same "fiber park between call-cc capture and escape inside try/finally"
              "(let [log (atom [])
                     entered (promise)
                     gate (promise)
                     f (jolt.fibers/spawn
                         (fn []
                           (try
                             (jolt.continuations/call-cc
                               (fn [esc]
                                 (try
                                   (swap! log conj :park)
                                   (deliver entered true)
                                   (let [v @gate]
                                     (esc [:escaped v]))
                                   (finally (swap! log conj :inner-fin)))))
                             (finally (swap! log conj :outer-fin)))))]
                 @entered
                 (loop [i 0]
                   (when (and (< i 500) (not= :parked (jolt.fibers/state f)))
                     (deref (promise) 1 nil)
                     (recur (inc i))))
                 (let [mid-state (jolt.fibers/state f)
                       mid-log @log]
                   (deliver gate :resumed)
                   [mid-state mid-log (jolt.fibers/join f) @log]))")

  ;; Interrupt-masking edge check on Tier-0 binding (try/finally):
  ;; sweeping run-interruptible across ticks must interrupt at least once and
  ;; never leak dyn-binding-stack, virtual-register 7, or interrupt disable depth.
  (with-tier0 "1"
    (lambda ()
      (t0-stats-reset!)
      (let* ((bind-fn (jolt-compile-eval "(fn [] (binding [*t0-dyn-a* :in-sweep] *t0-dyn-a*))" "user"))
             (s-stats (jolt-tier0-stats))
             (l0 (virtual-register 7))
             (d0 (sa-disable-count))
             (st0 (dyn-binding-stack)))
        (ok "try/finally interrupt sweep: binding fn compiled on Tier-0"
            (and (= 1 (stat-ref s-stats 'executed)) (= 0 (stat-ref s-stats 'punted))))
        (let loop ((t 1) (interrupted 0) (bad #f))
          (if (or bad (> t 200))
              (ok "try/finally interrupt sweep: vreg 7, disable count, and binding stack stay balanced"
                  (and (not bad) (> interrupted 0)
                       (= l0 (virtual-register 7))
                       (= d0 (sa-disable-count))
                       (eq? st0 (dyn-binding-stack))))
              (let ((tok (jolt-make-interrupt)))
                (jolt-interrupt! tok)
                (let* ((r (guard (e (#t 'interrupted))
                            (jolt-run-interruptible tok
                              (lambda () (set-timer t) (jolt-invoke bind-fn)))))
                       (ok-tick (and (= l0 (virtual-register 7))
                                     (= d0 (sa-disable-count))
                                     (eq? st0 (dyn-binding-stack)))))
                  (loop (+ t 1)
                        (if (eq? r 'interrupted) (+ interrupted 1) interrupted)
                        (not ok-tick)))))))))

  ;; --- Interop: .method, .-field, Class/static, Class., set-field, deftype/defrecord/reify ---
  (check-same "interop .method: 0, 1, 2, 3 args on String/StringBuilder/File"
              "(let [sb (StringBuilder. \"hi\")
                     f (java.io.File. \".\")]
                 [(.length \"hello\")
                  (.charAt \"hello\" 1)
                  (.substring \"hello\" 1 4)
                  (.indexOf \"ababa\" \"ba\" 2)
                  (.toString (.append (.append sb \"!\") 42))
                  (.isDirectory f)
                  (>= (count (.listFiles f)) 1)
                  (.toString (doto (java.util.ArrayList.) (.add 10) (.add 20)))])")
  (check-same "interop Class/static: fields, 0..3+ args, overloads (:entry), Character preds"
              "[Long/MAX_VALUE
                Long/MIN_VALUE
                Math/PI
                (Math/sqrt 9.0)
                (Math/pow 2.0 10.0)
                (Math/abs -42)
                (Math/abs (long -42))
                (Math/abs -3.5)
                (Math/max 10 20)
                (Long/parseLong \"ff\" 16)
                (Long/valueOf \"7\" 8)
                (String/valueOf (char-array \"abc\") 1 2)
                (String/join \",\" [\"a\" \"b\" \"c\"])
                (Character/isDigit \\7)
                (Character/isDigit \\a)
                (try (String/valueOf nil) (catch NullPointerException _ :npe))]")
  (check-same "interop Class.: host ctors (0, 1, 2 args)"
              "[(.toString (StringBuilder.))
                (.toString (StringBuilder. \"init\"))
                (ex-message (Exception. \"boom\"))
                (.getName (java.io.File. \".\"))
                (count (java.util.ArrayList. [1 2 3]))
                (= java.lang.Character (class (Character. \\z)))]")

  ;; defprotocol + defrecord + deftype (mutable fields, __deftype-slot*, >3 arg method) + reify
  (with-tier0 "1"
    (lambda ()
      (t0-stats-reset!)
      (jolt-compile-eval "(defprotocol T0Proto (t0-val [this]) (t0-add4 [this a b c d]))" "user")
      (jolt-compile-eval "(defrecord T0Rec [x y] T0Proto (t0-val [this] (+ x y)) (t0-add4 [this a b c d] (+ x y a b c d)))" "user")
      (jolt-compile-eval "(deftype T0Mut [^:unsynchronized-mutable n ^:volatile-mutable ^double d imm]
                            T0Proto
                            (t0-val [this] [n d imm])
                            (t0-add4 [this a b c d2]
                              (set! n (+ n a b))
                              (set! d (+ d c d2))
                              [n d imm]))" "user")
      (ok "defprotocol/defrecord/deftype definitions executed on Tier-0 (0 punts)"
          (= 0 (stat-ref (jolt-tier0-stats) 'punted)))))
  (check-same "interop defrecord: positional ctor, .-field, protocol dispatch, .method (>3 args)"
              "(let [r (T0Rec. 3 4)]
                 [(.-x r) (.-y r) (t0-val r) (.t0-val r)
                  (t0-add4 r 1 2 3 4) (.t0-add4 r 10 20 30 40)])")
  (check-same "interop deftype mutable fields: __deftype-slot*, set! inside method, (set! (.-field x) v) + ^double coercion"
              "(let [m (T0Mut. 1 2.5 :tag)]
                 (let [s0 [(.-n m) (.-d m) (.-imm m) (t0-val m)]
                       s1 (.t0-add4 m 2 3 1 4)
                       r1 (set! (.-n m) 99)
                       r2 (set! (.-d m) 7)]
                   [s0 s1 r1 r2 (class (.-d m)) (t0-val m)]))")
  (check-same-error "interop set-field: unknown field throws IAE"
                    "(let [m (T0Mut. 1 2.0 :k)] (set! (.-nope m) 5))"
                    "IllegalArgumentException")
  (check-same-error "interop set-field: non-record throws IAE"
                    "(set! (.-x 42) 5)"
                    "IllegalArgumentException")
  ;; reify creation uses :load-time-value (owned by jolt-66); exercise protocol & .method calls on Tier-0
  (jolt-compile-eval "(def t0-reify-obj (reify T0Proto (t0-val [this] :from-reify) (t0-add4 [this a b c d] (+ a b c d))))" "user")
  (check-same "interop reify: protocol dispatch and .method (0 and >3 args) execute on Tier-0"
              "[(t0-val t0-reify-obj) (.t0-val t0-reify-obj)
                (t0-add4 t0-reify-obj 1 2 3 4) (.t0-add4 t0-reify-obj 5 6 7 8)]")

  ;; --- :arg-casts: exception class, resolved vs reflective wording, left-to-right eval order ---
  (check-same "arg-casts: strings, Throwables, primitives (int/long/char/double), primitive & ref arrays"
              "(let [msg (fn [f] (try (f) :ok (catch Throwable t [(.getName (class t)) (ex-message t)])))
                     untyped (fn [o x] (.setLevel o x))]
                 [(msg #(.compareTo \"a\" 1))
                  (msg #(let [e (Exception. \"o\")] (.addSuppressed e \"s\")))
                  (msg #(let [^Exception e nil] (.addSuppressed e \"s\")))
                  (msg #(let [d (java.util.zip.Deflater.)] (.setLevel d \"a\")))
                  (msg #(untyped (java.util.zip.Deflater.) \"a\"))
                  (msg #(let [d (java.util.zip.Deflater.)] (.setLevel d 3000000000)))
                  (msg #(let [d (java.util.zip.Deflater.)] (.setLevel d 1e30)))
                  (msg #(let [e (java.util.zip.ZipEntry. \"a\")] (.setTime e \"x\")))
                  (msg #(let [e (java.util.zip.ZipEntry. \"a\")] (.setTime e 1e30)))
                  (msg #(Character/valueOf \"a\"))
                  (msg #(Character/valueOf nil))
                  (msg #(Math/sqrt \"a\"))
                  (msg #(let [e (java.util.zip.ZipEntry. \"a\")] (.setExtra e \"bad\")))
                  (msg #(String/copyValueOf \"bad\"))
                  (msg #(let [^\"[Ljava.lang.CharSequence;\" a (into-array Long [1])] (String/join \",\" a)))])")
  (check-same "arg-casts: left-to-right eval and cast order on :host-call and :host-static"
              "[(let [log (atom [])]
                  (try
                    (.update (do (swap! log conj :recv) (java.util.zip.CRC32.))
                             (do (swap! log conj :a0) \"bad\")
                             (do (swap! log conj :a1) \"bad2\")
                             (do (swap! log conj :a2) 1))
                    (catch ClassCastException e [@log (ex-message e)])))
                (let [log (atom [])]
                  (try
                    (.update (do (swap! log conj :recv) (java.util.zip.CRC32.))
                             (do (swap! log conj :a0) (byte-array 3))
                             (do (swap! log conj :a1) \"bad\")
                             (do (swap! log conj :a2) 1))
                    (catch ClassCastException e [@log (ex-message e)])))
                (let [log (atom [])]
                  (try
                    (Long/parseLong 123 (do (swap! log conj :a1) \"bad\"))
                    (catch ClassCastException e [@log (ex-message e)])))]")
  ;; Verify all 8 primitive array kind casts ([B [I [J [D [F [C [S [Z) in t0-arg-caster
  (let ((pairs (list (cons "[B" (jolt-compile-eval "(byte-array 1)" "user"))
                     (cons "[I" (jolt-compile-eval "(int-array 1)" "user"))
                     (cons "[J" (jolt-compile-eval "(long-array 1)" "user"))
                     (cons "[D" (jolt-compile-eval "(double-array 1)" "user"))
                     (cons "[F" (jolt-compile-eval "(float-array 1)" "user"))
                     (cons "[C" (jolt-compile-eval "(char-array 1)" "user"))
                     (cons "[S" (jolt-compile-eval "(short-array 1)" "user"))
                     (cons "[Z" (jolt-compile-eval "(boolean-array 1)" "user")))))
    (for-each
      (lambda (pr)
        (let* ((tag (car pr))
               (arr (cdr pr))
               (cf  (t0-arg-caster tag))
               (bad (guard (e (#t (jolt-class-name (jolt-unwrap-throw e))))
                      (cf "not-an-array") 'no-throw)))
          (ok (string-append "arg-casts primitive array " tag ": accepts matching, nil, rejects String with CCE")
              (and (procedure? cf)
                   (eq? arr (cf arr))
                   (jolt-nil? (cf jolt-nil))
                   (equal? "java.lang.ClassCastException" bad)))))
      pairs))

  ;; --- :nhints, :ret-nhint, :dcast, :coerce, and fixnum-literal :loop overflow ---
  (check-same "fn :nhints: ^long and ^double param coercions, mixed widening, bignum long->double"
              "[((fn [^long x] (+ x 1)) 41)
                ((fn [^long x] x) 3.9)
                ((fn [^double x] (+ x 1)) 3)
                ((fn [^double x ^long y] (+ x y)) 1.5 (bit-shift-left 1 62))
                (try ((fn [^long x] x) 1e30) (catch IllegalArgumentException e [:iae (ex-message e)]))
                (try ((fn [^long x] x) \\a) (catch ClassCastException _ :cce))
                (try ((fn [^long x] x) nil) (catch NullPointerException _ :npe))
                (try ((fn [^double x] x) \"s\") (catch ClassCastException _ :cce))]")
  (check-same "fn :ret-nhint: ^long return wraps/saturates (jolt->fx-ret), ^double widens, deep recur O(1) stack"
              "[((fn ^long [x] x) 18446744073709551616N)
                ((fn ^long [x] x) ##Inf)
                ((fn ^long [x] x) ##NaN)
                ((fn ^long [x] x) 3.9)
                ((fn ^double [x] x) 3)
                (try ((fn ^double [x] x) \"s\") (catch ClassCastException _ :cce))
                ((fn ^long [n acc] (if (zero? n) acc (recur (dec n) (+ acc n)))) 10000 0)]")
  (check-same "local :dcast: ^double/^long let locals unbox on arithmetic, preserve boxed value elsewhere"
              "[(let [^double x (first [2])] [(class x) (identity x) (* x x)])
                (let [^long x (first [2.5])] [(class x) (identity x) (* x x)])
                (try (let [^long x (first [\"s\"])] (+ x 1)) (catch ClassCastException _ :cce))]")
  (check-same "coerce: checked/unchecked casts, :fl-prim vs boxed, overflow errors"
              "(let [msg (fn [f] (try (f) (catch Throwable t [(.getName (class t)) (ex-message t)])))]
                 [(long \\a) (long ##NaN) (double 3) (class (float 1.5))
                  (unchecked-long 18446744073709551616N)
                  (unchecked-int 2147483648)
                  (msg #(long 1e30))
                  (msg #(int 2147483648))
                  (msg #(int 2.5e9))
                  (msg #(int (identity 2.5e9)))
                  (msg #(short 40000))
                  (msg #(byte 200))
                  (msg #(char -1))])")
  (check-same "loop fixnum-literal overflow & BigInt demotion parity"
              "[(try (loop [i 1] (if (> i 0) (recur (* i 2)) i))
                  (catch ArithmeticException e [:overflow (ex-message e)]))
                (try (loop [i 1152921504606846975] (if (> i 0) (recur (* i 10)) i))
                  (catch ArithmeticException e [:overflow (ex-message e)]))
                (try (loop [i (+ 1 2)] (if (> i 0) (recur (* i 2)) i))
                  (catch ArithmeticException e [:overflow (ex-message e)]))
                (loop [i 1 n 0] (if (< n 2) (recur (* i 10000000000000000000N) (inc n)) i))]")
  (check-same "hinted array ops: ^doubles, ^floats, ^longs, ^bytes, aclone nil throws NPE, a non-array casts where read"
              "(let [da (double-array [1.0 2.0 3.0])
                     fa (float-array [1.5 2.5])
                     ba (byte-array [1 2])]
                 [((fn [^doubles a] (aset a 1 9.5) (+ (aget a 0) (aget a 1) (alength a))) da)
                  ((fn [^floats a] (aset a 0 3.5) [(class (aget a 0)) (+ (aget a 0) 1.0)]) fa)
                  ((fn [^bytes a] (aset a 0 255) (aget a 0)) ba)
                  (try ((fn [^doubles a] (aclone a)) nil) (catch NullPointerException _ :npe))
                  (try ((fn [^doubles a] 1) \"not-arr\") (catch ClassCastException _ :cce))
                  (try ((fn [^doubles a ^long i] (aget a i)) \"not-arr\" 0) (catch ClassCastException _ :cce))])")

  ;; A ^doubles/^floats access casts its array to [D/[F where the body uses it:
  ;; a float[] under ^doubles (or the reverse), another array kind or a
  ;; non-array is the JVM's ClassCastException naming both classes, nil the
  ;; NPE -- through the hoisted param, the helper an unproven index takes, and
  ;; a let-bound local's inline read and write, compiled and in Tier-0 alike.
  (check-same "hinted double/float array casts: kind, class and nil at every access path"
              "(let [m (fn [f] (try (f) (catch Throwable e [(.getSimpleName (class e)) (ex-message e)])))
                     pd (fn [^doubles a ^long i] (aget a i))
                     pf (fn [^floats a ^long i] (aget a i))
                     pdu (fn [^doubles a i] (aget a i))
                     pfu (fn [^floats a i] (aget a i))
                     pdw (fn [^doubles a ^long i] (aset a i 2.0))
                     pfw (fn [^floats a ^long i] (aset a i (float 2.0)))
                     ld (fn [x] (let [^doubles a x] (aget a 0)))
                     lf (fn [x] (let [^floats a x] (aget a 0)))
                     ldw (fn [x] (let [^doubles a x] (aset a 0 1.0)))]
                 [(m #(pd (float-array 2) 0)) (m #(pf (double-array 2) 0))
                  (m #(pdu (float-array 2) 0)) (m #(pfu (double-array 2) 0))
                  (m #(pdw (float-array 2) 0)) (m #(pfw (double-array 2) 0))
                  (m #(pd (long-array 2) 0)) (m #(pd (int-array 2) 0)) (m #(pdu (long-array 2) 0))
                  (m #(ld (float-array 2))) (m #(lf (double-array 2))) (m #(ld \"x\"))
                  (m #(ld [1.0])) (m #(ldw \"x\")) (m #(ld nil)) (m #(ldw nil)) (m #(pd nil 0)) (m #(pdw nil 0))
                  (pd (double-array 2 1.5) 1) (pf (float-array 2 2.5) 0) (pdu (double-array 2 1.5) 1.0)
                  (pfw (float-array 1) 0) (ld (double-array 1 4.0)) (lf (float-array 1 3.0))
                  ((fn [^doubles a ^long i] (let [^doubles a (double-array 2 9.0)] (aget a i))) (double-array 2 1.0) 1)
                  ((fn [^long i] (let [a (double-array 2 1.0) b (float-array 2 2.0) a (double-array 2 3.0)]
                                   (aset a i 5.0) [(aget a i) (aget b i) (aget a 0)])) 1)
                  (m #((let [^doubles a (float-array 1)] (fn [] (aget a 0)))))])")

  ;; --- Core-op registry lowering & with-redefs parity ---
  (jolt-compile-eval "(defn t0-ordinary-fn [x] (+ x 10))" "user")
  (check-same "with-redefs parity: op-registry core ops ignore redef, ordinary vars honor redef"
              "[(with-redefs [+ (fn [a b] (* a b))] [(+ 2 3) (apply + [2 3])])
                (with-redefs [keys (fn [_] :redefd)] [(keys {:a 1}) ((identity keys) {:a 1})])
                (with-redefs [zero? (fn [_] :redefd)] (zero? 0))
                (with-redefs [str (fn [& xs] :redefd-str)] (str \"a\" \"b\"))
                (with-redefs [t0-ordinary-fn (fn [x] (* x 100))] (t0-ordinary-fn 3))
                (with-redefs [find (fn [_ _] :redefd-find)]
                  [(find {:a 1} :a) (apply find [{:a 1} :a])])]")
  (check-same "core-op parity regressions: keys/vals, peek/pop, zero?/pos?, hash-map, reduce-kv, division/##Inf"
              "(let [err (fn [f] (try (f) (catch Throwable t [(.getName (class t)) (ex-message t)])))]
                 [(zero? 0M)
                  (err #(zero? nil))
                  (err #(pos? false))
                  (err #(keys [\"ab\"]))
                  (err #(peek (cons 1 (list 2))))
                  (err #(pop (cons 1 (list 2))))
                  (err #(peek #{1 2}))
                  (meta (pop (with-meta '(1) {:k 9})))
                  (= clojure.lang.APersistentMap$KeySeq (class (keys {:a 1})))
                  (= clojure.lang.APersistentMap$ValSeq (class (vals {:a 1})))
                  (= clojure.lang.PersistentHashMap (class (hash-map :a 1 :b 2)))
                  (reduce-kv (fn [_ k _] (reduced [:k k])) (reduced 0) (hash-map :a 1))
                  (/ 1.0 0.0)
                  (/ -1.0 0.0)
                  (Double/isNaN (/ 0.0 0.0))
                  (Double/isInfinite ##Inf)
                  (/ 1.0 (identity 0.0))
                  (err #(/ (identity 1.0) (identity 0.0)))
                  (err #(quot 1 0))])")

  (check-same "interop :target-type direct natives (:str/:kw/:sb/:sbuf) valid, lying hints, and unproven receivers"
              "(let [err (fn [f] (try (f) (catch Throwable t [(.getName (class t)) (ex-message t)])))
                     untyped-sw (fn [s p] (.startsWith s p))
                     untyped-ew (fn [s p] (.endsWith s p))]
                 [((fn [^String s] (.toString s)) 42)
                  (class ((fn [^String s] (.toString s)) 42))
                  (err #((fn [^String s] (.length s)) 42))
                  (err #((fn [^String s] (.isEmpty s)) 42))
                  (err #((fn [^String s] (.toUpperCase s)) 42))
                  (err #((fn [^String s] (.charAt s 0)) 42))
                  (err #((fn [^String s] (.substring s 1 2)) [1 2 3]))
                  (err #((fn [^String s] (.length s)) nil))
                  (err #(.startsWith \"abc\" nil))
                  (err #(.endsWith \"abc\" 5))
                  (err #((fn [^String s] (.startsWith s nil)) \"abc\"))
                  (err #(untyped-sw \"abc\" nil))
                  (err #(untyped-ew \"abc\" 5))
                  ((fn [^clojure.lang.Keyword k] [(.sym k) (.getName k) (.getNamespace k) (.toString k) (.hashCode k) (.equals k :ns/a)]) :ns/a)
                  ((fn [^StringBuilder sb] (.toString (.append sb \"!\"))) (StringBuilder. \"hi\"))
                  ((fn [^StringBuffer sb] [(.length sb) (.isEmpty sb) (.charAt sb 0) (.toString (.append sb \"!\"))]) (StringBuffer. \"ok\"))
                  (err #((fn [^StringBuilder sb] (.append sb \"x\")) \"notsb\"))
                  (err #((fn [^StringBuffer sb] (.append sb \"x\")) \"notsbuf\"))])")
  (check-same-error "interop :target-type :kw lying hint at top level throws ClassCastException"
                    "(let [^clojure.lang.Keyword k (identity \"x\")] (.getName k))"
                    "ClassCastException")
  ;; Lying ^clojure.lang.Keyword hint inside a fn throws ClassCastException under Tier-0
  ;; (compiled hits Chez's $record-oops who quirk on named letrec fns, so verify Tier-0
  ;; throws ClassCastException via Clojure try/catch instead of returning "x").
  (with-tier0 "1"
    (lambda ()
      (t0-stats-reset!)
      (let* ((cls (jolt-compile-eval
                    "(try ((fn [^clojure.lang.Keyword k] (.getName k)) \"x\") (catch Throwable t (.getName (class t))))"
                    "user"))
             (s (jolt-tier0-stats)))
        (ok "interop :target-type :kw lying hint inside fn throws ClassCastException (not \"x\")"
            (and (equal? "java.lang.ClassCastException" cls)
                 (>= (stat-ref s 'executed) 1)
                 (= 0 (stat-ref s 'punted)))))))

  ;; --- :letrec (`letfn*`) ---
  (check-same "letfn*: empty bindings" "(letfn [] 42)")
  (check-same "letfn*: single self-recursive fn"
              "(letfn [(fact [n] (if (<= n 1) 1 (* n (fact (dec n)))))] (fact 6))")
  (check-same "letfn*: 2-way mutual recursion (even?/odd?)"
              "(letfn [(even? [n] (if (zero? n) true (odd? (dec n))))
                      (odd? [n] (if (zero? n) false (even? (dec n))))]
                 [(even? 0) (even? 1) (even? 10) (odd? 9) (odd? 10)])")
  (check-same "letfn*: 3-way mutual recursion"
              "(letfn [(a [n] (if (zero? n) :a (b (dec n))))
                      (b [n] (if (zero? n) :b (c (dec n))))
                      (c [n] (if (zero? n) :c (a (dec n))))]
                 [(a 0) (a 1) (a 2) (a 3) (a 7)])")
  (check-same "letfn*: >3 bindings (general else path)"
              "(letfn [(f0 [n] (if (zero? n) :f0 (f1 (dec n))))
                      (f1 [n] (if (zero? n) :f1 (f2 (dec n))))
                      (f2 [n] (if (zero? n) :f2 (f3 (dec n))))
                      (f3 [n] (if (zero? n) :f3 (f4 (dec n))))
                      (f4 [n] (if (zero? n) :f4 (f0 (dec n))))]
                 [(f0 4) (f0 5) (f0 8)])")
  (check-same "letfn*: closures escaping letfn* (direct return & nested closure over sibling)"
              "(let [f (letfn [(even? [n] (if (zero? n) true (odd? (dec n))))
                              (odd? [n] (if (zero? n) false (even? (dec n))))]
                         even?)
                    mk (let [base 100]
                         (letfn [(make-adder [x] (fn [y] (+ base (step x y))))
                                 (step [a b] (+ a b))]
                           make-adder))]
                 [(f 12) (f 13) ((mk 20) 3)])")
  (check-same "letfn*: recur inside letfn* fn (fixed, variadic, deep tail recursion)"
              "(letfn [(sum-even [n acc]
                        (if (zero? n)
                          acc
                          (if (odd? n)
                            (step-odd n acc)
                            (recur (- n 2) (+ acc n)))))
                      (step-odd [n acc]
                        (sum-even (dec n) acc))
                      (sum-all [acc & more]
                        (if more
                          (recur (+ acc (first more)) (next more))
                          acc))]
                 [(sum-even 10 0) (sum-even 9 0) (sum-even 20000 0) (sum-all 0 1 2 3 4 5)])")
  (check-same "letfn*: recur from letfn* body to enclosing loop"
              "(loop [i 0 acc []]
                 (letfn [(tag [x] (if (even? x) [:e x] [:o x]))]
                   (if (< i 4)
                     (recur (inc i) (conj acc (tag i)))
                     acc)))")
  (check-same "letfn*: inside loop allocates fresh boxes per iteration (no cross-iteration corruption)"
              "(let [fns (loop [i 0 acc []]
                          (if (< i 4)
                            (let [k (* i 10)]
                              (letfn [(get-k [] (helper))
                                      (helper [] (+ k i))]
                                (recur (inc i) (conj acc get-k))))
                            acc))]
                 (mapv #(%) fns))")
  (check-same "letfn*: shadowing outer local and shadowing letfn binding with inner let/param"
              "(let [f :outer]
                 [(letfn [(f [x] (g x))
                          (g [x] (let [f (+ x 1)] (+ f 10)))]
                    (f 5))
                  (letfn [(f [g] (+ g 1))
                          (g [x] (f x))]
                    (g 41))
                  f])")
  (check-same "letfn*: raw letfn* with anonymous mutually recursive fns"
              "(letfn* [a (fn [n] (if (zero? n) 5 (b (dec n))))
                       b (fn [n] (+ 1 (a n)))]
                 (a 4))")
  (let* ((nested-src "(letfn* [a (let [k 5] (fn [n] (if (zero? n) k (b (dec n)))))
                               b (fn [n] (+ 1 (a n)))]
                        (a 4))")
         (c-val (with-tier0 "0" (lambda () (jolt-compile-eval nested-src "user"))))
         (s #f)
         (t-val (with-tier0 "1" (lambda ()
                                  (t0-stats-reset!)
                                  (let ((r (jolt-compile-eval nested-src "user")))
                                    (set! s (jolt-tier0-stats))
                                    r)))))
    (ok "letfn*: raw letfn* with non-fn (let) init punts and matches compiled value"
        (and (equal? c-val 9)
             (equal? t-val 9)
             (= 0 (stat-ref s 'executed))
             (= 1 (op-count s 'letrec-shape)))))

  ;; --- :set-var (`set!`) ---
  (check-same "set-var: set! on user ^:dynamic var inside binding and nested binding restoration"
              "(let [r0 *t0-dyn-a*
                    r1 (binding [*t0-dyn-a* :outer]
                         (let [v1 (set! *t0-dyn-a* :mut-outer)
                               inner (binding [*t0-dyn-a* :inner]
                                       (let [v2 (set! *t0-dyn-a* :mut-inner)]
                                         [v2 *t0-dyn-a*]))]
                           [v1 inner *t0-dyn-a*]))
                    r2 *t0-dyn-a*]
                 [r0 r1 r2])")
  (check-same "set-var: set! on *warn-on-reflection* inside binding and load-string"
              "[(binding [*warn-on-reflection* false]
                  (let [r (set! *warn-on-reflection* true)]
                    [r *warn-on-reflection*]))
                (load-string \"(let [r (set! *warn-on-reflection* true)] [r *warn-on-reflection*])\")
                *warn-on-reflection*]")
  (check-same-error "set-var: error on root-only ^:dynamic var without thread binding"
                    "(set! *t0-dyn-a* :nope)"
                    "IllegalStateException")
  (jolt-compile-eval "(def t0-non-dyn-var 10)" "user")
  (check-same-error "set-var: error on non-dynamic root-only var"
                    "(set! t0-non-dyn-var 20)"
                    "IllegalStateException")
  (check-same-error "set-var: error from non-binding thread (future)"
                    "(binding [*t0-dyn-a* :parent]
                       @(future (set! *t0-dyn-a* :child)))"
                    "IllegalStateException")

  ;; --- :defmacro ---
  (check-same "defmacro: defined and immediately invoked in next form (top-level do)"
              "(do
                 (defmacro t0-dm-inc [x] (list '+ x 1))
                 (t0-dm-inc 41))")
  (check-same "defmacro: return value matches compiled (nil)"
              "(do (def t0-dm-ret-val (defmacro t0-dm-ret [x] x)) [t0-dm-ret-val (t0-dm-ret :ok)])")
  (check-same "defmacro: macro expanding to (do ...) defines vars/macros visible immediately"
              "(load-string \"(defmacro t0-dm-do [nm v] `(do (def ~nm ~v) (defmacro ~(symbol (str (name nm) \\\"-get\\\")) [] '~nm)))
                             (t0-dm-do t0-dm-x 99)
                             [(t0-dm-x-get) t0-dm-x]\")")
  (check-same "defmacro: metadata (name ^meta, docstring, attr-map, trailing attr-map, evaluated meta-expr, :arglists, :macro)"
              "(do
                 (defmacro ^:t0-flag t0-dm-meta \"macro doc\" {:k (+ 1 2)}
                   ([x] x)
                   ([x y] (list '+ x y))
                   {:trail :yes})
                 (let [m (meta #'t0-dm-meta)]
                   [(:macro m) (:t0-flag m) (:doc m) (:k m) (:trail m)
                    (pr-str (:arglists m)) (t0-dm-meta 7) (t0-dm-meta 3 4)]))")
  (check-same "defmacro: &form, &env, destructuring, and non-top-level (when true (defmacro ...))"
              "(load-string \"(when true
                               (defmacro t0-dm-env [{:keys [a b]}]
                                 (list 'quote [(name (first &form)) (contains? &env 'local-x) a b])))
                             (let [local-x 1]
                               (t0-dm-env {:a 10 :b 20}))\")")

  ;; --- :load-time-value & reify ---
  (check-same "load-time-value: evaluated exactly once across repeated calls"
              "(do
                 (def t0-ltv-cnt (atom 0))
                 (defn t0-ltv-fn []
                   (jolt.host/load-time-value (swap! t0-ltv-cnt inc)))
                 [(t0-ltv-fn) (t0-ltv-fn) (t0-ltv-fn) @t0-ltv-cnt])")
  (check-same "load-time-value: multiple and nested LTVs evaluate once in order with own local slots"
              "(do
                 (def t0-ltv-log (atom []))
                 (defn t0-ltv-multi [x]
                   [x
                    (jolt.host/load-time-value
                      (let [a (swap! t0-ltv-log conj :first)]
                        (count a)))
                    (jolt.host/load-time-value
                      (let [inner (jolt.host/load-time-value (do (swap! t0-ltv-log conj :inner) 10))]
                        (swap! t0-ltv-log conj :outer)
                        (+ inner 5)))])
                 [(t0-ltv-multi :a) (t0-ltv-multi :b) @t0-ltv-log])")
  (check-same "load-time-value: reify evaluated on Tier-0 shares one site shape across repeated calls"
              "(do
                 (defn t0-mk-reify [v]
                   (reify T0Proto
                     (t0-val [this] v)
                     (t0-add4 [this a b c d] (+ v a b c d))))
                 (let [r1 (t0-mk-reify 10)
                       r2 (t0-mk-reify 20)]
                   [(identical? (type r1) (type r2))
                    (t0-val r1) (t0-val r2)
                    (.t0-val r1) (t0-add4 r2 1 2 3 4)]))")

  ;; --- :eval-site CompilerException bracketing ---
  (jolt-compile-eval "(defn t0-boom [] (throw (ex-info \"site-boom\" {:ok true})))" "user")
  (jolt-compile-eval "(defn t0-ok-num [] 1)" "user")
  (jolt-compile-eval "(defn t0-ok-str [] \"not-a-num\")" "user")
  (let ((check-eval-site
         (lambda (name src)
           (check-same name
             (string-append
               "(try " src
               "  :no-throw"
               "  (catch Throwable e"
               "    [(.getName (class e))"
               "     (ex-message e)"
               "     (select-keys (ex-data e) [:clojure.error/phase :clojure.error/line :clojure.error/column :clojure.error/source :clojure.error/symbol])"
               "     (when-let [c (ex-cause e)] [(.getName (class c)) (ex-message c)])]))")))))
    (check-eval-site "eval-site: top-level (def x (t0-boom)) under load-string"
                     "(load-string \"(def t0-es1 (t0-boom))\")")
    (check-eval-site "eval-site: multi-line def with throwing call at line 3 col 6"
                     "(load-string \"(def t0-es2\\n  (+ (t0-ok-num)\\n     (t0-boom)))\")")
    (check-eval-site "eval-site: returning calls restore outer + site via jolt-eval-site-out"
                     "(load-string \"(def t0-es3\\n  (+ (t0-ok-num)\\n     (t0-ok-str)))\")")
    (check-eval-site "eval-site: explicit source path via jolt.host/load-string"
                     "(jolt.host/load-string \"\\n(def t0-es4\\n  (t0-boom))\" \"my/dir/sample.clj\")")
    (check-eval-site "eval-site: throwing call inside def :meta-expr"
                     "(load-string \"(def ^{:m (t0-boom)} t0-es5 1)\")")
    (check-eval-site "eval-site: nested def inside def init"
                     "(load-string \"(def t0-es6\\n  (do\\n    (def t0-es6b (t0-boom))\\n    1))\")")
    (check-eval-site "eval-site: let / letfn* / try inside top-level def init"
                     "(load-string \"(def t0-es7\\n  (let [a (t0-ok-num)]\\n    (t0-boom)))\")")
    (check-eval-site "eval-site: eval of top-level def with throwing call"
                     "(eval (read-string \"(def t0-es8 (t0-boom))\"))"))

  ;; --- Pre-scan pass skipping, permanent punts, & missing-passes punt ---
  (let ((ctx (make-analyze-ctx "user")))
    (define (scan src)
      (t0-prescan (jolt-ce-analyze ctx (jolt-ce-read src))))
    (let-values (((p1 np1) (scan "(defn t0-ps-plain [m] (assoc m :a (= m {})))"))
                 ((p2 np2) (scan "(let [x 1.5] (str x))"))
                 ((p3 np3) (scan "(loop [i 1] (if (> i 0) (recur (* i 2)) i))"))
                 ((p4 np4) (scan "(quot 1 0)"))
                 ((p5 np5) (scan "(/ 1.0 0.0)"))
                 ((p6 np6) (scan "(let [^double x (first [2])] (* x x))"))
                 ((p7 np7) (scan "(letfn [(f [x] (+ x 1))] (f 2))"))
                 ((p8 np8) (scan "(jolt.ffi/__layout [:struct [[:x :int32] [:y :int32]]])"))
                 ((p9 np9) (scan "(reify clojure.lang.IFn (invoke [_ x] x))"))
                 ((p10 np10) (scan "(when false (jolt.host/load-time-value 1))")))
      (ok "prescan skips passes on non-numeric defn with =" (and (not p1) (not np1)))
      (ok "prescan skips passes on float literal with no numeric consumer" (and (not p2) (not np2)))
      (ok "prescan runs passes on numeric loop" (and (not p3) (eq? np3 'all)))
      (ok "prescan runs passes on literal quot" (and (not p4) (eq? np4 'all)))
      (ok "prescan runs passes on float division" (and (not p5) (eq? np5 'all)))
      (ok "prescan runs passes on :dcast local arithmetic" (and (not p6) (eq? np6 'all)))
      (ok "prescan accepts letrec (no punt)" (not p7))
      (ok "prescan punts early on ffi-layout before running passes" (and (pair? p8) (eq? (cdr p8) 'ffi-layout)))
      (ok "prescan skips passes on unconditional reify (load-time-value not in :if)" (and (not p9) (not np9)))
      (ok "prescan uses fold-only mode for load-time-value inside :if branch" (and (not p10) (eq? np10 'fold))))
    ;; Verify all 8 permanent-punt ops punt cleanly in t0-prescan.
    (for-each
      (lambda (op-sym)
        (let ((nd (jolt-hash-map (keyword #f "op") (keyword #f (symbol->string op-sym)))))
          (let-values (((p _np) (t0-prescan nd)))
            (ok (string-append "prescan permanent punt: :" (symbol->string op-sym))
                (and (pair? p) (eq? (car p) 'unsupported-op) (eq? (cdr p) op-sym))))))
      '(host ffi-layout ffi-fn ffi-callable native-region let-values inline-guard proto-guard)))

  (with-tier0 "1"
    (lambda ()
      (t0-stats-reset!)
      (let ((orig-na t0-numeric-annotate-fn))
        (dynamic-wind
          (lambda () (set! t0-numeric-annotate-fn #f))
          (lambda ()
            (let ((r (jolt-compile-eval "(+ 1 2)" "user")))
              (ok "missing jolt.passes.numeric/annotate punts cleanly and evaluates via compiled"
                  (and (equal? 3 r)
                       (= 0 (stat-ref (jolt-tier0-stats) 'executed))
                       (= 1 (reason-count (jolt-tier0-stats) 'missing-passes))))))
          (lambda () (set! t0-numeric-annotate-fn orig-na))))
      (t0-stats-reset!)
      (let ((orig-cf t0-const-fold-fn))
        (dynamic-wind
          (lambda () (set! t0-const-fold-fn #f))
          (lambda ()
            (let ((r (jolt-compile-eval "(+ 3 4)" "user")))
              (ok "missing jolt.passes.fold/const-fold punts cleanly and evaluates via compiled"
                  (and (equal? 7 r)
                       (= 0 (stat-ref (jolt-tier0-stats) 'executed))
                       (= 1 (reason-count (jolt-tier0-stats) 'missing-passes))))))
          (lambda () (set! t0-const-fold-fn orig-cf))))))

  ;; --- Whole-form punt: zero side effects & clean fallback (incl. load-time-value) ---
  (with-tier0 "1"
    (lambda ()
      (jolt-compile-eval "(def t0-punt-side-fx (atom 0))" "user")
      (jolt-compile-eval "(def t0-punt-ltv-fx (atom 0))" "user")
      (t0-stats-reset!)
      (let* ((f (jolt-compile-eval "(let [_ (swap! t0-punt-side-fx inc) _ltv (jolt.host/load-time-value (swap! t0-punt-ltv-fx inc))] (fn [] (jolt.ffi/__layout [:struct [[:x :int32] [:y :int32]]])))" "user"))
             (s (jolt-tier0-stats))
             (r (jolt-invoke f))
             (cnt (jolt-compile-eval "@t0-punt-side-fx" "user"))
             (ltv-cnt (jolt-compile-eval "@t0-punt-ltv-fx" "user")))
        (ok "punt side-effect freedom: ffi-layout returns layout descriptor" (not (jolt-nil? r)))
        (ok "punt side-effect freedom: pre-punt swap! ran exactly once" (equal? 1 cnt))
        (ok "punt side-effect freedom: pre-punt load-time-value ran exactly once" (equal? 1 ltv-cnt))
        (ok "punt side-effect freedom: whole form punted (0 executed, 1 punted)"
            (and (= 0 (stat-ref s 'executed)) (= 1 (stat-ref s 'punted))))
        (ok "punt side-effect freedom: recorded ffi-layout op punt" (= 1 (op-count s 'ffi-layout))))))

  ;; --- Dead-branch :load-time-value parity (const-fold before hoist) ---
  (check-same "dead-branch load-time-value does not run"
    "(do (def t0-ltv-dead (atom [])) (when false (jolt.host/load-time-value (swap! t0-ltv-dead conj :x))) @t0-ltv-dead)")
  (check-same "live-branch load-time-value runs once"
    "(do (def t0-ltv-live (atom [])) (when true (jolt.host/load-time-value (swap! t0-ltv-live conj :x))) @t0-ltv-live)")

  ;; --- letfn* / :letrec duplicate-var and non-fn init punt parity ---
  (let ()
    (define (run-cap src)
      (guard (e (#t (cons 'err (jolt-pr-str (jolt-unwrap-throw e)))))
        (cons 'ok (jolt-compile-eval src "user"))))
    (let* ((dup-src "(letfn [(f [] 1) (f [] 2)] (f))")
           (c-dup (with-tier0 "0" (lambda () (run-cap dup-src))))
           (s-dup #f)
           (t-dup (with-tier0 "1" (lambda ()
                                    (t0-stats-reset!)
                                    (let ((r (run-cap dup-src)))
                                      (set! s-dup (jolt-tier0-stats))
                                      r)))))
      (ok "letfn duplicate binding punts and matches compiled error"
          (and (eq? (car c-dup) 'err)
               (eq? (car t-dup) 'err)
               (string-contains? (cdr c-dup) "duplicate bound variable")
               (string-contains? (cdr t-dup) "duplicate bound variable")
               (= 0 (stat-ref s-dup 'executed))
               (= 1 (op-count s-dup 'letrec-shape)))))
    (let* ((raw-src "(letfn* [b (fn [] a) a (b)] a)")
           (c-raw (with-tier0 "0" (lambda () (run-cap raw-src))))
           (s-raw #f)
           (t-raw (with-tier0 "1" (lambda ()
                                    (t0-stats-reset!)
                                    (let ((r (run-cap raw-src)))
                                      (set! s-raw (jolt-tier0-stats))
                                      r)))))
      (ok "raw letfn* non-fn init punts and matches compiled undefined-variable error"
          (and (eq? (car c-raw) 'err)
               (eq? (car t-raw) 'err)
               (string-contains? (cdr c-raw) "attempt to reference undefined variable")
               (string-contains? (cdr t-raw) "attempt to reference undefined variable")
               (= 0 (stat-ref s-raw 'executed))
               (= 1 (op-count s-raw 'letrec-shape))))))

  ;; --- Protocol call-site dispatch (with-redefs, alter-var-root, redefinition, :extend-via-metadata) ---
  (check-same "protocol call site: with-redefs ignores direct deftype/defrecord/reify impls"
    "(do (defprotocol T0VP (t0-vp [x] [x y]))
         (deftype T0VPT [] T0VP (t0-vp [_] :real) (t0-vp [_ y] [:real y]))
         (defrecord T0VPR [] T0VP (t0-vp [_] :rec) (t0-vp [_ y] [:rec y]))
         (deftype T0VPE [])
         (extend-type T0VPE T0VP (t0-vp ([_] :ext) ([_ y] [:ext y])))
         (defn t0-vpc [x] (t0-vp x))
         (defn t0-vpc2 [x y] (t0-vp x y))
         (def t0-vpf (reify T0VP (t0-vp [_] :reify) (t0-vp [_ y] [:reify y])))
         [(with-redefs [t0-vp (fn ([x] :redef) ([x y] [:redef y]))]
            [(t0-vpc (T0VPT.)) (t0-vpc (->T0VPR)) (t0-vpc (T0VPE.)) (t0-vpc t0-vpf)
             (t0-vpc2 (T0VPT.) 1) (t0-vpc2 (T0VPE.) 2) (t0-vp (T0VPT.)) (t0-vp (T0VPE.))
             (mapv t0-vp [(T0VPT.) (T0VPE.)]) (t0-vpc nil) (t0-vpc \"s\")])
          [(t0-vpc (T0VPT.)) (t0-vpc (T0VPE.))]])")
  (check-same "protocol call site: alter-var-root preserves direct impls"
    "(do (defprotocol T0VPA (t0-vpa [x]))
         (deftype T0VPAT [] T0VPA (t0-vpa [_] :real))
         (deftype T0VPAE [])
         (extend-type T0VPAE T0VPA (t0-vpa [_] :ext))
         (alter-var-root (var t0-vpa) (constantly (fn [x] :redef)))
         (defn t0-vpah [] [(t0-vpa (T0VPAT.)) (t0-vpa (T0VPAE.))])
         [(t0-vpah) (t0-vpa (T0VPAT.)) (t0-vpa (T0VPAE.)) (let [x (T0VPAT.)] (t0-vpa x))])")
  (check-same "protocol call site: defprotocol redefinition pins earlier call site to old gen"
    "(do (defprotocol T0VP11 (t0-vp11 [x]))
         (deftype T0VT11 [] T0VP11 (t0-vp11 [_] :one))
         (defn t0-vc11 [x] (t0-vp11 x))
         (let [r1 (t0-vc11 (T0VT11.))]
           (defprotocol T0VP11 (t0-vp11 [x]))
           (extend-type T0VT11 T0VP11 (t0-vp11 [_] :two))
           [r1 (t0-vc11 (T0VT11.)) (t0-vp11 (T0VT11.))]))")
  (check-same "protocol call site: :extend-via-metadata with with-redefs"
    "(do (defprotocol T0PEvm :extend-via-metadata true (t0-per [x]))
         (deftype T0TEvm [] T0PEvm (t0-per [_] :real))
         (extend-protocol T0PEvm String (t0-per [_] :string))
         (defn t0-perc [x] (t0-per x))
         [(t0-perc (T0TEvm.))
          (t0-perc (with-meta {} {`t0-per (fn [_] :meta)}))
          (t0-perc \"s\")
          (with-redefs [t0-per (fn [x] :redef)]
            [(t0-perc (T0TEvm.))
             (t0-perc (with-meta {} {`t0-per (fn [_] :meta)}))
             (t0-perc \"s\")
             (t0-perc nil)])])")

  ;; --- Transients & letcc unwinding parity (jolt-68) ---
  (check-same "transients: vector/map/set conj!/assoc!/dissoc!/disj!/pop!/persistent!"
    "(let [v (persistent! (pop! (reduce conj! (transient []) (range 10))))
           m (persistent! (dissoc! (reduce (fn [t i] (assoc! t i (* i i))) (transient {}) (range 12)) 0))
           s (persistent! (disj! (reduce conj! (transient #{}) [:a :b :c :a]) :b))
           f (frequencies (map #(mod % 7) (range 70)))]
       [v (count m) (get m 5) (contains? m 0) s (count f) (get f 3)])")
  (check-same "transients: source persistent collection unaffected and use-after-persistent! throws"
    "(let [src [1 2 3]
           t (transient src)
           res (persistent! (conj! t 4))
           post (try (conj! t 5) :no-throw (catch Throwable _ :threw))]
       [src res post])")
  (check-same "jolt.continuations/letcc unwinds try/finally and dynamic binding"
    "(let [log (atom [])]
       (let [r (binding [*t0-dyn-a* :outer]
                 (jolt.continuations/letcc [escape]
                   (binding [*t0-dyn-a* :inner]
                     (try
                       (swap! log conj *t0-dyn-a*)
                       (escape [:escaped *t0-dyn-a*])
                       (finally (swap! log conj :finally))))))]
         [r *t0-dyn-a* @log]))")

  ;; --- Locals clearing & ^:once capture clearing (jolt-69) ---
  (check-same "^:once lazy-seq clears captured local at last use before throw"
    "(let [s (let [v [1 2 3]]
              (lazy-seq (if (nil? v) (list :locals-cleared) (throw (ex-info \"boom2\" {})))))]
       [(try (seq s) (catch Exception e (ex-message e)))
        (try (seq s) (catch Exception e (ex-message e)))
        (realized? s)])")
  (check-same "^:once lazy-seq clears each capture at its own last use"
    "(do (def t0-lc-c1 (atom 0))
         (let [s (let [a [:a] b (list :b)]
                   (lazy-seq
                     (let [x (first a)]
                       (when (= 1 (swap! t0-lc-c1 inc)) (throw (ex-info \"w\" {})))
                       (cons x b))))]
           [(try (seq s) (catch Exception e :caught)) (seq s)]))")
  (check-same "^:once lazy-seq clears capture closed over by nested fn at last use"
    "(do (def t0-lc-c2 (atom 0))
         (let [s (let [v (str \"x\")]
                   (lazy-seq
                     (let [f (fn [] v) w v]
                       (when (= 1 (swap! t0-lc-c2 inc)) (throw (ex-info \"q\" {})))
                       (list (f) w))))]
           [(try (seq s) (catch Exception e :caught)) (seq s)]))")
  (check-same "^:once lazy-seq nested fn is last use of capture: normal and rerun"
    "(do (def t0-lc-c3 (atom 0))
         (let [s1 (let [v (str \"ok\")] (lazy-seq (let [w v f (fn [] v)] (list (f) w))))
               s2 (let [v (str \"x\")]
                    (lazy-seq
                      (let [w v f (fn [] v)]
                        (when (= 1 (swap! t0-lc-c3 inc)) (throw (ex-info \"q2\" {})))
                        (list (f) w))))]
           [(seq s1) (try (seq s2) (catch Exception e :caught)) (seq s2)]))")
  (check-same "^:once lazy-seq rerun-after-throw clears atom capture after last read"
    "(let [a (atom 0)
          s (lazy-seq (do (swap! a inc) (when (= 1 @a) (throw (ex-info \"boom\" {})))))]
       [(try (first s) (catch Throwable e :ex1))
        (try (pr-str (first s)) (catch Throwable e :ex2))
        @a])")
  (check-same "^:once capture read in loop or only in other branch stays alive across throw"
    "(do (def t0-lc-c4 (atom 0))
         (def t0-lc-c5 (atom 0))
         (let [s1 (let [v [1 2 3]]
                    (lazy-seq
                      (loop [i 0 acc []]
                        (if (< i 3)
                          (do (when (and (= i 1) (= 1 (swap! t0-lc-c4 inc))) (throw (ex-info \"y\" {})))
                              (recur (inc i) (conj acc (nth v i))))
                          (seq acc)))))
               s2 (let [v (list 1 2)]
                    (lazy-seq (if (= 1 (swap! t0-lc-c5 inc)) (throw (ex-info \"z\" {})) v)))]
           [(try (doall s1) (catch Exception e :caught)) (doall s1)
            (try (seq s2) (catch Exception e :caught)) (seq s2)]))")
  (check-same "^:once multi-arity clears captures on entry"
    "(let [v [1 2]
          f (^:once fn* ([x] (if (nil? v) [:cleared x] (throw (ex-info \"e1\" {}))))
                        ([x y] [v x y]))]
       [(try (f 1) (catch Exception _ :caught)) (f 2) (f 3 4)])")
  ;; Prove frame slots and ^:once captures are actually collected mid-execution
  ;; (not merely overwritten on return) using a weak cell + forced GC.
  (with-tier0 "1"
    (lambda ()
      (let* ((wp-let #f)
             (wp-branch #f)
             (wp-once #f)
             (wp-recur #f))
        (def-var-plain! "user" "t0-mk-weak"
          (lambda (tag)
            (let* ((obj (jolt-vector tag 1 2 3))
                   (w (weak-cons obj #f)))
              (cond ((equal? tag "let") (set! wp-let w))
                    ((equal? tag "branch") (set! wp-branch w))
                    ((equal? tag "once") (set! wp-once w))
                    ((equal? tag "recur") (set! wp-recur w)))
              obj)))
        (def-var-plain! "user" "t0-gc-collected?"
          (lambda (tag)
            (collect (collect-maximum-generation))
            (let ((w (cond ((equal? tag "let") wp-let)
                           ((equal? tag "branch") wp-branch)
                           ((equal? tag "once") wp-once)
                           ((equal? tag "recur") wp-recur))))
              (bwp-object? (car w)))))
        (let ((r1 (jolt-compile-eval
                    "(let [x (t0-mk-weak \"let\")
                           _ (count x)]
                       (t0-gc-collected? \"let\"))"
                    "user"))
              (r2 (jolt-compile-eval
                    "(let [x (t0-mk-weak \"branch\")]
                       (if true
                         (t0-gc-collected? \"branch\")
                         (count x)))"
                    "user"))
              (r3 (jolt-compile-eval
                    "(let [s (let [x (t0-mk-weak \"once\")]
                               (lazy-seq
                                 (let [n (count x)]
                                   (list n (t0-gc-collected? \"once\")))))]
                       (vec s))"
                    "user"))
              (r4 (jolt-compile-eval
                    "(loop [i 0]
                       (if (= i 0)
                         (let [dead (t0-mk-weak \"recur\")]
                           (if true (recur 1) (count dead)))
                         (t0-gc-collected? \"recur\")))"
                    "user")))
          (ok "locals clearing: dead let local collected before body finishes" (eq? r1 #t))
          (ok "locals clearing: dead :if branch local collected inside taken branch" (eq? r2 #t))
          (ok "locals clearing: ^:once capture collected inside lazy-seq body after last use"
              (and (pvec? r3) (eq? (pvec-nth-d r3 1 #f) #t)))
          (ok "locals clearing: loop-body let local cleared on recur" (eq? r4 #t))))))

  ;; --- Stack-depth parity (jolt-69) ---
  (with-tier0 "1"
    (lambda ()
      (def-var-plain! "user" "t0-cur-stack-bytes" (lambda () (sa-current-stack-bytes)))
      (let* ((base (sa-current-stack-bytes))
             (loop-bytes (jolt-compile-eval
                           "(loop [i 50000] (if (zero? i) (t0-cur-stack-bytes) (recur (dec i))))"
                           "user"))
             (fnrec-bytes (jolt-compile-eval
                            "((fn f [i] (if (zero? i) (t0-cur-stack-bytes) (recur (dec i)))) 50000)"
                            "user"))
             (saved-lim (jolt-stack-limit)))
        (ok "stack parity: loop recur is O(1) stack over 50k iterations"
            (< (- loop-bytes base) 65536))
        (ok "stack parity: fn-head recur is O(1) stack over 50k iterations"
            (< (- fnrec-bytes base) 65536))
        ;; Under a 64m stack limit, non-tail recursion of 4M frames must complete
        ;; on Tier-0 across all four canonical recursion shapes (f, g, h, k) in
        ;; both untraced and traced modes.
        (let ((set-tf! (var-deref "jolt.backend-scheme" "set-trace-frames!")))
          (dynamic-wind
            (lambda () (jolt-stack-limit-set! (* 64 1024 1024)))
            (lambda ()
              (for-each
                (lambda (mode)
                  (let ((tr? (car mode))
                        (tag (cdr mode)))
                    (dynamic-wind
                      (lambda () (set-tf! tr?))
                      (lambda ()
                        (let ((res (jolt-compile-eval
                                     "(do (defn t0-depth-f [n] (if (zero? n) 0 (inc (t0-depth-f (dec n)))))
                                          (defn t0-depth-g [n] (if (zero? n) 0 (+ 1 (t0-depth-g (- n 1)))))
                                          (defn t0-depth-h [n] (if (zero? n) 0 (+ (t0-depth-h (dec n)) 1)))
                                          (defn t0-depth-k [n] (if (zero? n) 0 (let [r (t0-depth-k (dec n))] (inc r))))
                                          [(t0-depth-f 4000000) (t0-depth-g 4000000)
                                           (t0-depth-h 4000000) (t0-depth-k 4000000)])"
                                     "user")))
                          (ok (string-append "stack parity (" tag "): f/g/h/k all complete at 4M under 64m")
                              (equal? "[4000000 4000000 4000000 4000000]" (jolt-pr-str res)))))
                      (lambda () (set-tf! #f)))))
                '((#f . "untraced") (#t . "traced")))
              (let ((trace-ok
                     (jolt-compile-eval
                       "(do (defn t0-runaway-probe [x] (inc (t0-runaway-probe x)))
                            (try (t0-runaway-probe 1) :returned
                                 (catch StackOverflowError e
                                   (boolean (some #(.contains (.getClassName %) \"t0_runaway_probe\")
                                                  (.getStackTrace e))))))"
                       "user")))
                (ok "stack parity: runaway StackOverflowError trace names recursing Tier-0 fn"
                    (eq? trace-ok #t)))
              ;; jolt-69 review regression: a returned named Tier-0 fn must NEVER
              ;; appear in a later anonymous StackOverflowError trace.
              (let ((innocent-trace
                     (jolt-compile-eval
                       "(do (defn t0-innocent-named [] 1)
                            (def t0-so-box (atom nil))
                            (reset! t0-so-box (fn [x] (inc (@t0-so-box x))))
                            (t0-innocent-named)
                            (try (@t0-so-box 1)
                                 (catch StackOverflowError e
                                   (mapv #(.getClassName %) (take 3 (.getStackTrace e))))))"
                       "user")))
                (ok "stack parity: returned named fn cannot haunt anonymous StackOverflowError"
                    (equal? "[]" (jolt-pr-str innocent-trace)))))
            (lambda () (jolt-stack-limit-set! saved-lim)))))))

  ;; --- Tier-0 stack traces, fn class/arity naming, and traced mode (jolt-70) ---
  (check-same-error "jolt-70: named local fn ArityException matches compiled"
                    "((fn foo [x] x) 1 2)"
                    "foo--")
  (check-same-error "jolt-70: seq on fn matches compiled class name"
                    "(seq (fn [x] x))"
                    "Don't know how to create ISeq from:")
  (check-same "jolt-70: (class f), (str f), (pr-str f) for local named fn"
              "(let [f (fn foo [x] x)] [(.getName (class f)) (.contains (str f) \"foo__\") (.contains (pr-str f) \"foo__\")])")
  (check-same "jolt-70: non-tail try/finally preserves caller and helper frames"
              "(do (defn t0-tf-helper [] (throw (ex-info \"tf-boom\" {})))
                   (defn t0-tf-caller [] (try (t0-tf-helper) (finally :done)))
                   (try (t0-tf-caller)
                        (catch Throwable e
                          (mapv #(.getClassName %) (.getStackTrace e)))))")
  (with-tier0 "1"
    (lambda ()
      ;; Top-level duplicate-key error must not leak internal Tier-0 frame names
      ;; (e.g. base-fn / t0-*) into the rendered backtrace.
      (let ((bt (guard (e (#t (jolt-throwable-backtrace-string e)))
                  (jolt-compile-eval "(do (def t0-dk1 1) (def t0-dk2 1) (def t0-dk-dup #{t0-dk1 t0-dk2}))" "user")
                  "")))
        (ok "jolt-70: duplicate-key error leaks no base-fn/t0- frame"
            (and (not (string-contains? bt "base-fn"))
                 (not (string-contains? bt "t0-")))))
      ;; Untraced self-recursion stack trace is deterministic across repeated calls
      ;; (no global-tick sampling drift).
      (let ((counts (jolt-compile-eval
                      "(do (defn t0-det-rec [n]
                             (if (zero? n)
                               (throw (ex-info \"det\" {}))
                               (inc (t0-det-rec (dec n)))))
                           (mapv (fn [_]
                                   (try (t0-det-rec 30)
                                        (catch Throwable e (count (.getStackTrace e)))))
                                 (range 6)))"
                      "user")))
        (ok "jolt-70: untraced self-recursion .getStackTrace count is deterministic [31 x 6]"
            (equal? "[31 31 31 31 31 31]" (jolt-pr-str counts))))
      ;; Untraced fused let1 helpers (t0-sf-let1-inv0..3): `site` must stay live
      ;; across the callee call so enclosing fn frames are never lost under JOLT_TRACE=0.
      (let ((let1-res
             (jolt-compile-eval
               "(do (defn t0-l1-st [e]
                      (mapv #(.getClassName %)
                            (filter #(re-find #\"user\\$t0_l1_\" (.getClassName %))
                                    (.getStackTrace e))))
                    (defn t0-l1-leaf [] (throw (ex-info \"x\" {})))
                    (defn t0-l1-leaf1 [x] (throw (ex-info \"x\" {:x x})))
                    (defn t0-l1-leaf3 [x y z] (throw (ex-info \"x\" {:x x :y y :z z})))
                    (defn t0-l1-mid [a] (let [r (t0-l1-leaf)] (+ r a)))
                    (defn t0-l1-top [] (inc (t0-l1-mid 1)))
                    (defn t0-l1-mid1 [a] (let [r (t0-l1-leaf1 a)] (+ r a)))
                    (defn t0-l1-top1 [] (inc (t0-l1-mid1 1)))
                    (defn t0-l1-mid3 [a] (let [r (t0-l1-leaf3 a 2 3)] (+ r a)))
                    (defn t0-l1-top3 [] (inc (t0-l1-mid3 1)))
                    (defn t0-l1-midfn [] (let [r (t0-l1-leaf)] (mapv #(inc %) [r])))
                    (defn t0-l1-topfn [] (inc (count (t0-l1-midfn))))
                    (defn t0-l1-k2 [n a]
                      (if (zero? n)
                        (t0-l1-leaf)
                        (let [r (t0-l1-k2 (dec n) a)] (+ r a))))
                    (defn t0-l1-sum2 [a b] (let [r (t0-l1-leaf)] (+ r a b)))
                    (defn t0-l1-top4 [] (inc (t0-l1-sum2 1 2)))
                    (defn t0-l1-cur []
                      (mapv #(.getClassName %)
                            (filter #(re-find #\"user\\$t0_l1_\" (.getClassName %))
                                    (.getStackTrace (Thread/currentThread)))))
                    (defn t0-l1-c2 [a] (let [r (t0-l1-cur)] (conj r a)))
                    (defn t0-l1-c3 [] (let [r (t0-l1-c2 :x)] r))
                    [(try (t0-l1-top) (catch Exception e (t0-l1-st e)))
                     (try (t0-l1-top1) (catch Exception e (t0-l1-st e)))
                     (try (t0-l1-top3) (catch Exception e (t0-l1-st e)))
                     (try (t0-l1-topfn) (catch Exception e (t0-l1-st e)))
                     (try (t0-l1-k2 3 1) (catch Exception e (t0-l1-st e)))
                     (try (t0-l1-top4) (catch Exception e (t0-l1-st e)))
                     (t0-l1-c3)])"
               "user")))
        (ok "jolt-70: untraced t0-sf-let1-inv0 preserves [leaf mid top]"
            (equal? "[user$t0_l1_leaf user$t0_l1_mid user$t0_l1_top]"
                    (jolt-pr-str (pvec-nth-d let1-res 0 jolt-nil))))
        (ok "jolt-70: untraced t0-sf-let1-inv1 preserves [leaf1 mid1 top1]"
            (equal? "[user$t0_l1_leaf1 user$t0_l1_mid1 user$t0_l1_top1]"
                    (jolt-pr-str (pvec-nth-d let1-res 1 jolt-nil))))
        (ok "jolt-70: untraced t0-sf-let1-inv3 preserves [leaf3 mid3 top3]"
            (equal? "[user$t0_l1_leaf3 user$t0_l1_mid3 user$t0_l1_top3]"
                    (jolt-pr-str (pvec-nth-d let1-res 2 jolt-nil))))
        (ok "jolt-70: untraced let1 with inner fn preserves [leaf midfn topfn]"
            (equal? "[user$t0_l1_leaf user$t0_l1_midfn user$t0_l1_topfn]"
                    (jolt-pr-str (pvec-nth-d let1-res 3 jolt-nil))))
        (ok "jolt-70: untraced t0-sf-let1-inv2 self-recursion preserves [leaf k2 x3]"
            (equal? "[user$t0_l1_leaf user$t0_l1_k2 user$t0_l1_k2 user$t0_l1_k2]"
                    (jolt-pr-str (pvec-nth-d let1-res 4 jolt-nil))))
        (ok "jolt-70: untraced let1 with 2 outer args preserves [leaf sum2 top4]"
            (equal? "[user$t0_l1_leaf user$t0_l1_sum2 user$t0_l1_top4]"
                    (jolt-pr-str (pvec-nth-d let1-res 5 jolt-nil))))
        (ok "jolt-70: untraced Thread.getStackTrace through let1 preserves [cur c2 c3 :x]"
            (equal? "[user$t0_l1_cur user$t0_l1_c2 user$t0_l1_c3 :x]"
                    (jolt-pr-str (pvec-nth-d let1-res 6 jolt-nil)))))
      ;; Traced mode (set-trace-frames! #t): Tier-0 executes without punting,
      ;; recovers erased tail chains, handles fn-level recur, preserves frames on
      ;; coercions / hinted params, matches (class f) for anon/letfn, and restores vreg 2.
      (let ((set-tf! (var-deref "jolt.backend-scheme" "set-trace-frames!")))
        (t0-stats-reset!)
        (dynamic-wind
          (lambda () (set-tf! #t))
          (lambda ()
            (let* ((tail-frames
                    (jolt-compile-eval
                     "(do (defn t0-tc-leaf [] (throw (ex-info \"tc-boom\" {})))
                          (defn t0-tc-mid [] (t0-tc-leaf))
                          (defn t0-tc-top [] (t0-tc-mid))
                          (try (t0-tc-top)
                               (catch Throwable e
                                 (mapv #(.getClassName %) (.getStackTrace e)))))"
                     "user"))
                  (catch-clean
                   (jolt-compile-eval
                     "(do (defn t0-ct-thrower [] (throw (ex-info \"inner\" {})))
                          (defn t0-ct-caller []
                            (try (t0-ct-thrower) (catch Throwable _ nil))
                            (try (/ 1 0)
                                 (catch ArithmeticException e
                                   (mapv #(.getClassName %) (.getStackTrace e)))))
                          (t0-ct-caller))"
                     "user"))
                  (recur-sum
                   (jolt-compile-eval
                     "(do (defn t0-tr-sum [n acc]
                            (if (zero? n) acc (recur (dec n) (+ acc n))))
                          (t0-tr-sum 10 0))"
                     "user"))
                  (recur-throw
                   (jolt-compile-eval
                     "(do (defn t0-tr-rc-leaf [] (/ 1 0))
                          (defn t0-tr-rc-loop [n]
                            (if (zero? n)
                              (t0-tr-rc-leaf)
                              (let [x (+ n 1)] (recur (dec n)))))
                          (try (t0-tr-rc-loop 5)
                               (catch ArithmeticException e
                                 (mapv #(.getClassName %) (.getStackTrace e)))))"
                     "user"))
                  (coerce-frames
                   (jolt-compile-eval
                     "(do (defn t0-tr-long [] (inc (long \"x\")))
                          (defn t0-tr-dbl [] (inc (double \"x\")))
                          (defn t0-tr-int [] (inc (int \"x\")))
                          (defn t0-tr-darith [x] (+ 1.0 ^double x))
                          (defn t0-tr-hinted [^long x] (+ x 1))
                          (defn t0-tr-go [] (+ 1 (t0-tr-hinted \"a\")))
                          (let [st (fn [f]
                                     (try (f) []
                                          (catch Throwable e
                                            (mapv #(.getClassName %) (.getStackTrace e)))))]
                            [(st t0-tr-long)
                             (st t0-tr-dbl)
                             (st t0-tr-int)
                             (st #(t0-tr-darith \"x\"))
                             (st t0-tr-go)]))"
                     "user"))
                  (anon-letfn-match
                   (jolt-compile-eval
                     "(do (defn t0-tr-hof []
                            (let [f (fn [] (throw (ex-info \"anon\" {})))]
                              [(.getName (class f))
                               (try (f) (catch Throwable e (.getClassName (first (.getStackTrace e)))))]))
                          (defn t0-tr-letfn []
                            (letfn [(a [] (b))
                                    (b [] (throw (ex-info \"lf\" {})))]
                              [(.getName (class b))
                               (try (a) (catch Throwable e (.getClassName (first (.getStackTrace e)))))]))
                          [(t0-tr-hof) (t0-tr-letfn)])"
                     "user"))
                  (s (jolt-tier0-stats)))
              (ok "jolt-70: traced mode executes on Tier-0 with zero trace-frames punts"
                  (and (>= (stat-ref s 'executed) 6)
                       (= 0 (reason-count s 'trace-frames))))
              (ok "jolt-70: traced mode recovers tail-call chain (leaf -> mid -> top)"
                  (let ((rendered (jolt-pr-str tail-frames)))
                    (and (string-contains? rendered "t0_tc_leaf")
                         (string-contains? rendered "t0_tc_mid")
                         (string-contains? rendered "t0_tc_top"))))
              (ok "jolt-70: traced mode caught throw cannot haunt subsequent host fault"
                  (let ((rendered (jolt-pr-str catch-clean)))
                    (and (string-contains? rendered "t0_ct_caller")
                         (not (string-contains? rendered "t0_ct_thrower")))))
              (ok "jolt-70: traced mode fn-level recur succeeds without sw-slot corruption"
                  (eqv? recur-sum 55))
              (ok "jolt-70: traced mode fn-level recur with let preserves caller and leaf frames"
                  (let ((rendered (jolt-pr-str recur-throw)))
                    (and (string-contains? rendered "t0_tr_rc_leaf")
                         (string-contains? rendered "t0_tr_rc_loop"))))
              (ok "jolt-70: traced mode coerce/cast and hinted params preserve enclosing frames"
                  (let ((rendered (jolt-pr-str coerce-frames)))
                    (and (string-contains? rendered "t0_tr_long")
                         (string-contains? rendered "t0_tr_dbl")
                         (string-contains? rendered "t0_tr_int")
                         (string-contains? rendered "t0_tr_darith")
                         (string-contains? rendered "t0_tr_hinted")
                         (string-contains? rendered "t0_tr_go"))))
              (ok "jolt-70: traced mode anon fn and letfn stack frame classes match (class f)"
                  (let* ((hof-pair (pvec-nth-d anon-letfn-match 0 jolt-nil))
                         (lf-pair  (pvec-nth-d anon-letfn-match 1 jolt-nil))
                         (hof-cls  (pvec-nth-d hof-pair 0 ""))
                         (hof-st   (pvec-nth-d hof-pair 1 ""))
                         (lf-cls   (pvec-nth-d lf-pair 0 ""))
                         (lf-st    (pvec-nth-d lf-pair 1 "")))
                    (and (string=? hof-cls hof-st)
                         (string=? lf-cls lf-st)
                         (string-contains? lf-st "$b__"))))

              ;; --- jolt-71: lazy callsite queue & cached t0-frame-site edge cases ---
              ;; 1. Direct jolt-callsite-* reads before any exception flush pending entries.
              (jolt-compile-eval
                "(do (defn t0-q71-leaf [] 1)
                     (defn t0-q71-mid [] (t0-q71-leaf))
                     (defn t0-q71-dyn [f] (f)))"
                "user")
              (let ((callees (jolt-callsite-fn-callees "user/t0-q71-mid"))
                    (exits   (jolt-callsite-tail-exits "user/t0-q71-mid"))
                    (entries (jolt-callsite-tail-entries "user/t0-q71-leaf"))
                    (dynlns  (jolt-callsite-dynamic-tail-lines "user/t0-q71-dyn")))
                (ok "jolt-71: direct jolt-callsite-* reads flush lazy Tier-0 queue"
                    (and (pair? callees)
                         (member "user/t0-q71-leaf" callees)
                         (pair? exits)
                         (pair? entries)
                         (exists (lambda (e) (equal? (car e) "user/t0-q71-mid")) entries)
                         (pair? dynlns))))

              ;; 2. Def redefined before flush preserves both callsites and matches compiled backtrace.
              (jolt-compile-eval
                "(do (defn t0-rd71-old [] (throw (ex-info \"old\" {})))
                     (defn t0-rd71-new [] (throw (ex-info \"new\" {})))
                     (defn t0-rd71-fn [] (t0-rd71-old))
                     (defn t0-rd71-fn [] (t0-rd71-new)))"
                "user")
              (let* ((rd-frames
                      (jolt-compile-eval
                        "(try (t0-rd71-fn)
                           (catch Throwable e
                             (mapv (fn [el] [(.getClassName el) (.getLineNumber el)])
                                   (take 3 (.getStackTrace e)))))"
                        "user"))
                     (rd-fncs (jolt-callsite-fn-callees "user/t0-rd71-fn"))
                     (rd-str  (jolt-pr-str rd-frames)))
                (ok "jolt-71: redefined def before flush flushes callsites and recovers tail trace"
                    (and (pair? rd-fncs)
                         (member "user/t0-rd71-old" rd-fncs)
                         (member "user/t0-rd71-new" rd-fncs)
                         (string-contains? rd-str "t0_rd71_new")
                         (string-contains? rd-str "t0_rd71_fn"))))

              ;; 3. Exception unwinding mid-def-init & earlier def in same let/do.
              (let ((unwind-src
                     "(let []
                        (defn t0-uw71-ok-leaf [] (throw (ex-info \"ok-leaf\" {})))
                        (defn t0-uw71-ok [] (t0-uw71-ok-leaf))
                        (let [init-trace
                              (try
                                (def t0-uw71-bad
                                  (let [f (fn t0-uw71-bad-fn [] (t0-uw71-ok))]
                                    (f)))
                                (catch Throwable e
                                  (mapv #(.getClassName %) (take 3 (.getStackTrace e)))))
                              ok-trace
                              (try
                                (t0-uw71-ok)
                                (catch Throwable e
                                  (mapv #(.getClassName %) (take 3 (.getStackTrace e)))))]
                          [init-trace ok-trace]))"))
                (let* ((t0-uw (jolt-compile-eval unwind-src "user"))
                       (cmp-uw (with-tier0 "0" (lambda () (jolt-compile-eval unwind-src "user")))))
                  (ok "jolt-71: mid-def-init throw unwinds cleanly and matches compiled traces"
                      (let ((init-s (jolt-pr-str (pvec-nth-d t0-uw 0 jolt-nil)))
                            (ok-s   (jolt-pr-str (pvec-nth-d t0-uw 1 jolt-nil))))
                        (and (equal? (jolt-pr-str t0-uw) (jolt-pr-str cmp-uw))
                             (string-contains? init-s "t0_uw71_ok_leaf")
                             (string-contains? init-s "t0_uw71_ok")
                             (string-contains? ok-s "t0_uw71_ok_leaf")
                             (string-contains? ok-s "t0_uw71_ok"))))))

              ;; 4. Concurrent futures/pmap defining fns and reading traces/callsites.
              (let ((conc-ok
                     (jolt-compile-eval
                       "(let [futs (mapv
                                     (fn [i]
                                       (future
                                         (let [lnm (symbol (str \"t0-cf71-leaf-\" i))
                                               cnm (symbol (str \"t0-cf71-call-\" i))]
                                           (eval (list 'do
                                                       (list 'defn lnm '[] (list 'throw (list 'ex-info \"cf\" {})))
                                                       (list 'defn cnm '[] (list lnm))))
                                           (let [f @(ns-resolve 'user cnm)
                                                 st (try (f)
                                                      (catch Throwable e
                                                        (mapv #(.getClassName %) (take 3 (.getStackTrace e)))))]
                                             (and (some #(clojure.string/includes? % (str \"t0_cf71_leaf_\" i)) st)
                                                  (some #(clojure.string/includes? % (str \"t0_cf71_call_\" i)) st)
                                                  true)))))
                                     (range 8))]
                          (every? true? (mapv deref futs)))"
                       "user")))
                (ok "jolt-71: lazy callsite queue is thread-safe under concurrent futures"
                    (eq? conc-ok #t)))

              ;; 5. Cached t0-frame-site: two calls on same line, macro sharing line, recursion.
              (let ((same-line-src
                     "(do
                        (defn t0-sl71-inner [x] (if (zero? x) (throw (ex-info \"inner\" {})) (inc x)))
                        (defn t0-sl71-outer [y] (if (= y 2) (throw (ex-info \"outer\" {})) (inc y)))
                        (defn t0-sl71-both [x]
                          (+ 1 (t0-sl71-outer (t0-sl71-inner x))))
                        (defmacro t0-sl71-mac [x]
                          `(let [v# (t0-sl71-inner ~x)
                                 f# (fn t0-sl71-mfn [z#] (+ 1 (t0-sl71-outer z#)))]
                             (+ 1 (f# v#))))
                        (defn t0-sl71-use-mac [x]
                          (t0-sl71-mac x))
                        (defn t0-sl71-rec [n]
                          (if (zero? n)
                            (throw (ex-info \"rec\" {}))
                            (inc (t0-sl71-rec (dec n)))))
                        (let [norm (fn [el]
                                     [(clojure.string/replace (.getClassName el) #\"__[0-9]+\" \"__N\")
                                      (.getLineNumber el)])]
                          [(try (t0-sl71-both 0) (catch Throwable e (mapv norm (take 2 (.getStackTrace e)))))
                           (try (t0-sl71-both 1) (catch Throwable e (mapv norm (take 2 (.getStackTrace e)))))
                           (try (t0-sl71-use-mac 0) (catch Throwable e (mapv norm (take 2 (.getStackTrace e)))))
                           (try (t0-sl71-use-mac 1) (catch Throwable e (mapv norm (take 3 (.getStackTrace e)))))
                           (try (t0-sl71-rec 4) (catch Throwable e (mapv norm (take 5 (.getStackTrace e)))))]))"))
                (let* ((t0-r (jolt-compile-eval same-line-src "user"))
                       (cmp-r (with-tier0 "0" (lambda () (jolt-compile-eval same-line-src "user")))))
                  (ok "jolt-71: cached t0-frame-site matches compiled frames on same-line, macro, and recursion"
                      (equal? (jolt-pr-str t0-r) (jolt-pr-str cmp-r)))))

              ;; 6. Repeated def execution & repeated eval of defs bound callsite queue heap & read latency.
              (t0-flush-callsites!)
              (collect (collect-maximum-generation))
              (let ((heap0 (bytes-allocated)))
                (jolt-compile-eval
                  "(do (defn t0-q71-g [n] (def t0-q71-h (fn t0-q71-hh [x] (inc (count (str x n))))))
                       (dotimes [i 500000] (t0-q71-g i)))"
                  "user")
                (collect (collect-maximum-generation))
                (let* ((heap1 (bytes-allocated))
                       (pending-n (length t0-pending-callsites))
                       (t0 (jolt-mono-nanos))
                       (callees (jolt-callsite-fn-callees "jfn$user/t0-q71-h$0/t0-q71-hh"))
                       (dt-ms (/ (- (jolt-mono-nanos) t0) 1000000.0)))
                  (ok "jolt-71: repeated def execution bounds pending callsite queue, heap, and first-read time"
                      (and (fx<=? pending-n 4)
                           (< (- heap1 heap0) (* 4 1024 1024))
                           (< dt-ms 50.0)
                           (pair? callees)))))
              (let ((orig-lim t0-pending-callsites-batch-limit))
                (dynamic-wind
                  (lambda () (set! t0-pending-callsites-batch-limit 32))
                  (lambda ()
                    (t0-flush-callsites!)
                    (collect (collect-maximum-generation))
                    (let ((heap0 (bytes-allocated)))
                      (jolt-compile-eval
                        "(dotimes [i 120]
                           (eval '(def t0-q71-eval-h (fn t0-q71-eval-hh [x] (inc (count (str x)))))))"
                        "user")
                      (collect (collect-maximum-generation))
                      (let* ((heap1 (bytes-allocated))
                             (pending-n (length t0-pending-callsites))
                             (t0 (jolt-mono-nanos))
                             (callees (jolt-callsite-fn-callees "jfn$user/t0-q71-eval-h$0/t0-q71-eval-hh"))
                             (dt-ms (/ (- (jolt-mono-nanos) t0) 1000000.0)))
                        (ok "jolt-71: repeated eval of defs auto-flushes at queue cap and bounds read time"
                            (and (fx<? pending-n 32)
                                 (< (- heap1 heap0) (* 8 1024 1024))
                                 (< dt-ms 50.0)
                                 (pair? callees))))))
                  (lambda () (set! t0-pending-callsites-batch-limit orig-lim))))))
          (lambda () (set-tf! #f))))))

  ;; --- Census strict-ok-match? contract checks ---
  (let ((am1 (jolt-compile-eval "(array-map :a 1 :b 2)" "user"))
        (am2 (jolt-compile-eval "(array-map :b 2 :a 1)" "user"))
        (v-dbl (jolt-compile-eval "[(double 1.0)]" "user"))
        (v-flt (jolt-compile-eval "[(float 1.0)]" "user"))
        (m1 (jolt-compile-eval "(with-meta [1] {:a 1})" "user"))
        (m2 (jolt-compile-eval "(with-meta [1] {:a 2})" "user"))
        (m0 (jolt-compile-eval "[1]" "user"))
        (ed1 (jolt-compile-eval "(->Eduction (map inc) [1 2])" "user"))
        (ed2 (jolt-compile-eval "(->Eduction (map inc) [1 2])" "user"))
        (ed3 (jolt-compile-eval "(->Eduction (map dec) [1 2])" "user")))
    (ok "strict-ok-match?: PersistentArrayMap key order is significant"
        (not (strict-ok-match? am1 (val-class-name am1) (val-pr-str am1)
                               am2 (val-class-name am2) (val-pr-str am2))))
    (ok "strict-ok-match?: nested Float vs Double class differs even when pr-str matches"
        (not (strict-ok-match? v-dbl (val-class-name v-dbl) (val-pr-str v-dbl)
                               v-flt (val-class-name v-flt) (val-pr-str v-flt))))
    (ok "strict-ok-match?: metadata differences are detected"
        (and (not (strict-ok-match? m1 (val-class-name m1) (val-pr-str m1)
                                    m2 (val-class-name m2) (val-pr-str m2)))
             (not (strict-ok-match? m1 (val-class-name m1) (val-pr-str m1)
                                    m0 (val-class-name m0) (val-pr-str m0)))))
    (ok "strict-ok-match?: Eduction compares realized elements while normalizing only identity hash"
        (and (strict-ok-match? ed1 (val-class-name ed1) (val-pr-str ed1)
                               ed2 (val-class-name ed2) (val-pr-str ed2))
             (not (strict-ok-match? ed1 (val-class-name ed1) (val-pr-str ed1)
                                    ed3 (val-class-name ed3) (val-pr-str ed3))))))

  ;; --- tier-up: a hot capture-free fn is compiled and swapped in place ---------
  (let ((prev-threshold t0-tierup-threshold)
        (ev (lambda (s) (jolt-compile-eval s "user")))
        (tiered (lambda () (stat-ref (jolt-tier0-stats) 'tiered-up))))
    (set! t0-tierup-threshold 50)
    (dynamic-wind
      (lambda () #f)
      (lambda ()
        (with-tier0 "1"
          (lambda ()
            (ev "(defn tu-fib [n] (if (< n 2) n (+ (tu-fib (- n 1)) (tu-fib (- n 2)))))")
            (ev "(def tu-ref tu-fib)")
            (let* ((w (var-deref "user" "tu-fib"))
                   (before (wrapper-procedure-procedure w))
                   (cls0 (ev "(str (class tu-fib))"))
                   (n0 (tiered)))
              (ok "tier-up: hot fn answers the same" (equal? (ev "(tu-fib 15)") 610))
              (ok "tier-up: the site compiled" (> (tiered) n0))
              (ok "tier-up: the wrapper now calls compiled code"
                  (not (eq? before (wrapper-procedure-procedure w))))
              (ok "tier-up: identity is kept" (eq? (ev "(identical? tu-ref tu-fib)") #t))
              (ok "tier-up: class is kept" (equal? (ev "(str (class tu-fib))") cls0))
              (ok "tier-up: compiled answers the same" (equal? (ev "(tu-fib 20)") 6765)))
            ;; a refer changing what a name means in ONE namespace leaves every
            ;; other namespace's sites faithful (rt.ss jolt-resolve-epoch-in)
            (let ((n0 (tiered)))
              (ev "(create-ns 'tue.a)")
              (ev "(create-ns 'tue.b)")
              (jolt-compile-eval "(clojure.core/defn tue-f [x] (clojure.core/+ x 1))" "tue.a")
              (jolt-compile-eval "(clojure.core/refer 'clojure.string :only '[join])" "tue.b")
              (jolt-compile-eval "(clojure.core/refer 'clojure.set :only '[join])" "tue.b")
              (jolt-compile-eval "(clojure.core/dotimes [i 200] (tue-f i))" "tue.a")
              (ok "tier-up: a refer change in another namespace leaves a site faithful"
                  (> (tiered) n0)))
            (ev "(defn tu-v [a & r] (+ a (count r)))")
            (ev "(dotimes [_ 100] (apply tu-v 1 [2 3]))")
            (ok "tier-up: variadic fn through apply"
                (eq? (ev "(= [(apply tu-v 1 [2 3]) (tu-v 1) (tu-v 1 2 3 4)] [3 1 4])") #t))
            (ev "(defn tu-m ([] 0) ([a] a) ([a b] (+ a b)))")
            (ev "(dotimes [i 100] (tu-m) (tu-m i) (tu-m i i))")
            (ok "tier-up: every arity of a multi-arity fn"
                (eq? (ev "(= [(tu-m) (tu-m 7) (tu-m 3 4)] [0 7 7])") #t))
            (ev "(defn tu-t [x] (if (> x 100) (throw (ex-info \"big\" {:x x})) x))")
            (ev "(dotimes [i 100] (tu-t i))")
            (ok "tier-up: a compiled fn's throw is caught as before"
                (equal? (ev "(try (tu-t 1000) (catch clojure.lang.ExceptionInfo e (:x (ex-data e))))") 1000))
            (ev "(def tu-mf (with-meta (fn [x] (inc x)) {:k 1}))")
            (ev "(dotimes [i 100] (tu-mf i))")
            (ok "tier-up: metadata survives" (eq? (ev "(= [(:k (meta tu-mf)) (tu-mf 1)] [1 2])") #t))
            (let ((n0 (tiered)))
              (ev "(def tu-c (let [k 5] (fn [x] (+ x k))))")
              (ev "(dotimes [i 200] (tu-c i))")
              (ok "tier-up: a closure with captures is compiled" (> (tiered) n0))
              (ok "tier-up: ...and answers with its captures" (equal? (ev "(tu-c 1)") 6)))
            ;; instances of one site: each compiled over its own captures, those
            ;; made before (swapped) and after (made compiled)
            (ev "(defn tu-adder [n] (fn [x] (+ x n)))")
            (ev "(def tu-a1 (tu-adder 1))")
            (ev "(dotimes [i 200] (tu-a1 i))")
            (ok "tier-up: instances keep their own captures"
                (eq? (ev "(= [(tu-a1 1) ((tu-adder 100) 1) (map (tu-adder 2) [1 2])] [2 101 [3 4]])") #t))
            ;; a captured ^double local keeps its hint (analyzer :reenv)
            (ev "(def tu-d (let [^double d 1.5] (fn [x] (+ x d))))")
            (ev "(dotimes [i 200] (tu-d 1.0))")
            (ok "tier-up: a captured hinted local" (equal? (ev "(tu-d 2.0)") 3.5))
            ;; a fn's own name, escaping as a value, is still the fn
            (ev "(defn tu-me [] tu-me)")
            (ev "(def tu-h (let [k 3] (fn tu-self [x] (if (pos? x) (tu-self (dec x)) [k tu-self]))))")
            (ev "(dotimes [i 200] (tu-me) (tu-h 2))")
            (ok "tier-up: an escaping own name is the fn itself"
                (eq? (ev "(and (identical? tu-me (tu-me)) (identical? tu-h (second (tu-h 3))) (= 3 (first (tu-h 0))))") #t))
            ;; class names of the fns a compiled fn makes are the ones Tier-0 gave
            (ev "(defn tu-outer [n] (fn tu-inner [] (fn [] n)))")
            (let ((c0 (ev "(pr-str [(class (tu-outer 1)) (class ((tu-outer 1)))])")))
              (ev "(dotimes [i 200] ((tu-outer i)))")
              (ok "tier-up: inner fn class names are kept"
                  (equal? (ev "(pr-str [(class (tu-outer 1)) (class ((tu-outer 1)))])") c0)))
            ;; letfn captures are filled after the fns are made
            (ev "(defn tu-even? [n] (letfn [(e? [n] (if (zero? n) true (o? (dec n)))) (o? [n] (if (zero? n) false (e? (dec n))))] (e? n)))")
            (ok "tier-up: letfn siblings" (eq? (ev "(= [(tu-even? 300) (tu-even? 301)] [true false])") #t))
            ;; a ^:once site (lazy-seq's body) hot across many instances
            (ev "(defn tu-lz [s] (lazy-seq (when (seq s) (cons (inc (first s)) (tu-lz (rest s))))))")
            (ok "tier-up: ^:once fns" (equal? (ev "(reduce + (tu-lz (range 500)))") 125250))
            (ev "(defn tu-mo [] (let [a (atom []) m {:a (swap! a conj 1) :b (swap! a conj 2) :c (swap! a conj 3) :d (swap! a conj 4) :e (swap! a conj 5) :f (swap! a conj 6) :g (swap! a conj 7) :h (swap! a conj 8) :i (swap! a conj 9)}] @a))")
            (ev "(dotimes [i 200] (tu-mo))")
            (ok "tier-up: a map literal still evaluates in source order"
                (eq? (ev "(= (tu-mo) [1 2 3 4 5 6 7 8 9])") #t))
;; what Tier-0 already did, or the source meant then, is kept: a
            ;; load-time-value runs once; a macro or protocol redefined later
            ;; does not reach a site made before it
            (ev "(def tu-ln (atom 0))")
            (ev "(defn tu-ltv [] (jolt.host/load-time-value (swap! tu-ln inc)))")
            (ev "(dotimes [i 200] (tu-ltv))")
            (ok "tier-up: a load-time-value runs once" (equal? (ev "@tu-ln") 1))
            (ev "(defmacro tu-mac [] 1)")
            (ev "(defn tu-um [] (tu-mac))")
            (ev "(defmacro tu-mac [] 2)")
            (let ((n0 (tiered)))
              (ev "(dotimes [i 200] (tu-um))")
              (ok "tier-up: a later macro redefinition" (equal? (ev "(tu-um)") 1))
              ;; the kept expansion is replayed, so the site still compiles (#2287)
              (ok "tier-up: ...and the site compiles with the old expansion" (> (tiered) n0)))
            ;; a macro redefined anywhere left every earlier site on Tier-0 (#2287)
            (let ((n0 (tiered)) (f0 (stat-ref (jolt-tier0-stats) 'tier-failed)))
              (jolt-compile-eval "(clojure.core/defn tum-g [x] (clojure.core/inc x))" "tum.hot")
              (jolt-compile-eval "(clojure.core/defn tum-f [x] (clojure.core/+ (tum-g x) 1))" "tum.hot")
              (ev "(defmacro tu-unrelated [] 1)")
              (ev "(defmacro tu-unrelated [] 2)")
              (ev "(dotimes [i 200] (tum.hot/tum-f i))")
              (ok "tier-up: an unrelated macro redefinition leaves earlier sites faithful"
                  (and (>= (- (tiered) n0) 2)
                       (= f0 (stat-ref (jolt-tier0-stats) 'tier-failed)))))
            ;; a site that gets hot while another form's compile is in progress
            ;; (session/*in-emit?*, which makes the tier-up's compile start from
            ;; fresh state) still replays its kept expansions
            (let ((n0 (tiered)))
              (ev "(def tu-ec (atom 0))")
              (ev "(defmacro tu-ecm [] (swap! tu-ec inc) 1)")
              (ev "(defn tu-ech [x] (+ x (tu-ecm)))")
              (ev "(binding [jolt.backend-scheme.session/*in-emit?* true] (dotimes [i 200] (tu-ech i)))")
              (ok "tier-up: inside another form's compile, a macro does not expand again"
                  (and (> (tiered) n0) (eq? (ev "(= [@tu-ec (tu-ech 1)] [1 2])") #t))))
            ;; a fn turned into a macro: a site compiled before calls the var (the
            ;; expander, so the call throws, as on the JVM), and a tier-up that
            ;; analyzed its source afresh expanded the call instead
            (ev "(defn tu-fm [x] (* 2 x))")
            (ev "(defn tu-fms [x] (try (tu-fm x) (catch Throwable _ :threw)))")
            (ev "(defmacro tu-fm [x] (list 'clojure.core/+ 100 x))")
            (ev "(dotimes [i 200] (tu-fms i))")
            (ok "tier-up: a fn redefined as a macro does not change a site made before"
                (eq? (ev "(= (tu-fms 1) :threw)") #t))
            ;; and back: .bindRoot over a macro leaves a fn, and a site made
            ;; before keeps the expansion it was compiled with
            (ev "(defmacro tu-mf2 [x] (list 'clojure.core/+ 100 x))")
            (ev "(defn tu-mf2s [x] (tu-mf2 x))")
            (ev "(.bindRoot #'tu-mf2 (fn [x] (* 2 x)))")
            (ev "(dotimes [i 200] (tu-mf2s i))")
            (ok "tier-up: a macro turned into a fn does not change a site made before"
                (eq? (ev "(= [(tu-mf2s 1) (tu-mf2 1)] [101 2])") #t))
            (ev "(defprotocol TuP (tu-pm [x]))")
            (ev "(defn tu-mk [] (reify TuP (tu-pm [_] :old)))")
            (ev "(defprotocol TuP (tu-pm [x]))")
            (ev "(dotimes [i 200] (tu-mk))")
            (ok "tier-up: a later protocol redefinition" (eq? (ev "(satisfies? TuP (tu-mk))") #f))
            (let ((n0 (tiered)))
              (ev "(def tu-lv (loop [i 0 s 0] (if (< i 1000) (recur (inc i) (+ s (jolt.host/load-time-value (swap! tu-ln inc)))) s)))")
              (ok "osr: a loop with a load-time-value stays on Tier-0"
                  (and (eq? (ev "(= [tu-lv @tu-ln] [2000 2])") #t) (= (tiered) n0))))
            ;; a fn's own recur in one long call, with a capture and a hinted param
            (let ((n0 (tiered)))
              (ev "(def tu-fr (let [k 2] (fn [^long i acc] (if (< i 100000) (recur (inc i) (+ acc k)) [i acc]))))")
              (ok "osr: a fn-level recur in one call" (eq? (ev "(= (tu-fr 0 0) [100000 200000])") #t))
              (ok "osr: ...compiled mid-call" (> (tiered) n0)))
            (ev "(defn tu-frs [n acc] (if (pos? n) (recur (dec n) (conj acc tu-frs)) (every? #(identical? % tu-frs) acc)))")
            (ok "osr: an escaping own name across a fn-level recur" (eq? (ev "(tu-frs 20000 [])") #t))
            ;; a def's ^long name hint still coerces the compiled fn's return
            (ev "(defn ^long tu-rl [x] x)")
            (ev "(dotimes [i 200] (tu-rl i))")
            (ok "tier-up: a def's ^long return hint" (eq? (ev "(= [3 Long/MAX_VALUE] [(tu-rl 7/2) (tu-rl 1e300)])") #t))
            ;; a tier-up compiles under what the site was analyzed under: the
            ;; load's *unchecked-math* and *ns*, and the expansions its macros
            ;; made then (they do not run again)
            (let ((n0 (tiered)))
              (ev "(binding [*unchecked-math* true] (eval '(defn tu-uck [^long a] (+ a 1))))")
              (ev "(dotimes [i 200] (tu-uck 1))")
              (ok "tier-up: the load's *unchecked-math*"
                  (eq? (ev "(= (tu-uck Long/MAX_VALUE) Long/MIN_VALUE)") #t))
              (ok "tier-up: ...compiled" (> (tiered) n0)))
            (ev "(defmacro tu-nsm [] (str *ns*))")
            (ev "(binding [*ns* (create-ns 'tu.oth)] (eval '(clojure.core/defn tu-which [] (user/tu-nsm))))")
            (ev "(dotimes [i 200] (tu.oth/tu-which))")
            (ok "tier-up: a macro reading *ns* keeps the load's" (equal? (ev "(tu.oth/tu-which)") "tu.oth"))
            (ev "(def tu-xc (atom 0))")
            (ev "(defmacro tu-cm [x] (swap! tu-xc inc) x)")
            (ev "(defn tu-cmf [y] (when (pos? y) (tu-cm (+ y 1))))")
            (ev "(dotimes [i 200] (tu-cmf 1))")
            (ok "tier-up: a macro does not expand again" (eq? (ev "(= [@tu-xc (tu-cmf 1)] [1 2])") #t))
            ;; nested macro calls share their kept expansions: unpacked as a
            ;; tree, a doseq six deep was millions of forms and ran out of memory
            (ev "(def tu-dc (atom 0))")
            (ev "(defmacro tu-dd [n] (if (zero? n) `(swap! tu-dc inc) `(doseq [x# [1 2]] (tu-dd ~(dec n)))))")
            (ev "(defn tu-ddf [] (tu-dd 6))")
            (ev "(dotimes [i 200] (tu-ddf))")
            (ok "tier-up: nested doseq expansions stay shared" (eqv? (ev "@tu-dc") 12800))
            ;; an expansion that holds its own call form, as lazytest's expect
            ;; does ((expect x) is (expect x nil), which hands its &form on):
            ;; packing the site followed it around that cycle until it ran out
            ;; of memory
            (ev "(defmacro tu-cyf [form] (count form))")
            (ev "(defmacro tu-cy ([x] (with-meta (list `tu-cy x nil) (meta &form))) ([x y] `(+ ~x (tu-cyf ~&form))))")
            (ev "(def tu-cyfn (fn [] (tu-cy 1)))")
            (ev "(defn tu-cyd [] (tu-cy 2))")
            (ev "(dotimes [i 200] (tu-cyfn) (tu-cyd))")
            (ok "tier-up: an expansion holding its own call form"
                (eq? (ev "(= [4 5] [(tu-cyfn) (tu-cyd)])") #t))
            ;; the constants Tier-0 built are the compiled code's too
            (ev "(defn tu-lq [] '(1 2 3))")
            (ev "(defn tu-lv [] [1 2 3])")
            (ev "(defn tu-lm [] {:a 1})")
            (ev "(defn tu-ls [] #{:a})")
            (ev "(defn tu-lr [] #\"a+\")")
            (ev "(defrecord TuRec [a])")
            (ev "(defn tu-lrec [] '#user.TuRec{:a 1})")
            (ev "(def tu-l0 [(tu-lq) (tu-lv) (tu-lm) (tu-ls) (tu-lr) (tu-lrec)])")
            (ev "(dotimes [i 200] (tu-lq) (tu-lv) (tu-lm) (tu-ls) (tu-lr) (tu-lrec))")
            (ok "tier-up: literals stay identical?"
                (eq? (ev "(every? true? (map identical? tu-l0 [(tu-lq) (tu-lv) (tu-lm) (tu-ls) (tu-lr) (tu-lrec)]))") #t))
            ;; a letrec slot cleared at its last use, before the hot loop
            (ok "osr: a letfn fn past its last use"
                (equal? (ev "((fn [n] (letfn [(g [x] (inc x))] (let [a (g 1)] (loop [i 0 acc a] (if (< i n) (recur (inc i) (+ acc i)) acc))))) 20000)")
                        199990002))
            ;; a ^long or ^double param past its last use, in the loop's init:
            ;; its frame slot is cleared, so it is not bound again as (long x)
            (ok "osr: a ^long param past its last use"
                (equal? (guard (_ (#t 'threw))
                          (ev "((fn [^long start] (loop [i start acc 0] (if (< i 20000) (recur (inc i) (+ acc i)) acc))) 0)"))
                        199990000))
            (ok "osr: a ^double param past its last use"
                (equal? (guard (_ (#t 'threw))
                          (ev "((fn [^double start] (loop [i (long start) acc 0] (if (< i 20000) (recur (inc i) (+ acc i)) acc))) 0.0)"))
                        199990000))
            ;; the loop's bindings keep the kinds their inits gave them
            (ok "osr: loop binding kinds"
                (equal? (let ((k (ce-osr-loop-kinds
                                  (jolt-ce-read "(loop* [i 0 acc 0.0 s nil] (if (< i 3) (recur (inc i) (+ acc 1.0) s) acc))")
                                  "user" (jolt-hash-map) '())))
                          (and (pvec? k) (map (lambda (i) (pvec-nth-d k i #f)) '(0 1 2))))
                        (list (keyword #f "long") (keyword #f "double") jolt-nil)))
            ;; a long loop inside one call moves to compiled code mid-run (t0-osr)
            (let ((n0 (tiered)))
              (ev "(defn tu-sum [n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (+ acc i)) acc)))")
              (ok "osr: a loop in one call answers the same" (equal? (ev "(tu-sum 100000)") 4999950000))
              (ok "osr: the loop compiled mid-call" (> (tiered) n0)))
            (ok "osr: an outer local, a shadowed one, closures over loop locals"
                (eq? (ev "(= [1000 [1001 1002] true] (let [k 3 x 10] (loop [x 0 v []] (if (< x 1000) (recur (inc x) (conj v (fn [] (+ x k)))) [x (mapv #(%) (take-last 2 v)) (= (class (first v)) (class (peek v)))]))))") #t))
            (ok "osr: a hinted ^double loop local"
                (equal? (ev "(loop [^double x 0.0 i 0] (if (< i 1000) (recur (+ x 0.5) (inc i)) x))") 500.0))
            (ok "osr: an inner loop compiled while its outer one runs on"
                (equal? (ev "(let [a (atom 0)] (dotimes [i 3] (loop [j 0] (when (< j 1000) (swap! a inc) (recur (inc j))))) @a)") 3000))
            (ok "osr: a letfn sibling in scope"
                (eq? (ev "(letfn [(f [x] (* 2 x))] (loop [i 0 s 0] (if (< i 1000) (recur (inc i) (+ s (f i))) (= s 999000))))") #t))
            (ok "osr: destructuring loop"
                (equal? (ev "(loop [[a b] [0 1] n 0] (if (< n 1000) (recur [b (mod (+ a b) 1000)] (inc n)) a))")
                        (ev "(loop [[a b] [0 1] n 0] (if (< n 10) (recur [b (mod (+ a b) 1000)] (inc n)) (let [r (atom [a b])] (dotimes [_ 990] (let [[a b] @r] (reset! r [b (mod (+ a b) 1000)]))) (first @r))))")))
            ;; the budget: a site past it is not tiered; what a collected fn
            ;; kept is returned, and the next site gets a tier again
            (let ((b0 t0-tierup-budget)
                  (tier-of (lambda (v) (t0-fn-spec-tier (t0-fn-data-spec (wrapper-procedure-data (var-deref "user" v)))))))
              (ev "(def tu-junk (fn [a b c] (let [x (+ a b)] [x c {:k a :j b}])))")
              (ok "tier-up: a cold site keeps a packed source" (> (stat-ref (jolt-tier0-stats) 'tier-retained) 0))
              ;; earlier forms' dead sites returned first, so the budget is what
              ;; the live ones keep
              (collect (collect-maximum-generation))
              (jolt-with-mutex t0-tierup-mu (t0-reclaim!))
              (set! t0-tierup-budget (stat-ref (jolt-tier0-stats) 'tier-retained))
              (dynamic-wind
                (lambda () #f)
                (lambda ()
                  (ev "(def tu-x (fn [] 1))")
                  (ok "tier-up: past the budget a site is not tiered" (not (tier-of "tu-x")))
                  (ev "(def tu-junk nil)")
                  (collect (collect-maximum-generation))
                  (ev "(def tu-y (fn [] 2))")
                  (ok "tier-up: a collected fn's share is returned" (and (tier-of "tu-y") #t))
                  (ok "tier-up: ...and the fns answer" (eq? (ev "(= [(tu-x) (tu-y)] [1 2])") #t)))
                (lambda () (set! t0-tierup-budget b0)))))))
      (lambda () (set! t0-tierup-threshold prev-threshold))))

  (printf "tier0: ~a checks, ~a failure(s)\n" total fails)
  (unless (= fails 0) (exit 1)))

;; ============================================================================
;; 2. Corpus punt-census mode (--census or JOLT_TIER0_CENSUS=1)
;; ============================================================================
;; Compares Tier-0 directly against the compiled back end (t0-compiled-only)
;; on every non-blocking corpus row (both value rows and :throws rows).
(define (run-corpus-census!)
  (define corpus (jolt-read-string (slurp-file "test/chez/corpus.edn")))
  (define kw-label    (keyword #f "label"))
  (define kw-actual   (keyword #f "actual"))
  (define kw-throws   (keyword #f "throws"))
  (define ex-msg-fn   (var-deref "clojure.core" "ex-message"))
  (define skip-blocking
    (let ((h (make-hashtable string-hash string=?)))
      (for-each (lambda (l) (hashtable-set! h l #t))
                '("promise undelivered"
                  "require missing lib throws" "use missing lib throws"
                  "cancel an in-flight future returns true"
                  "future-cancelled? after cancel"))
      h))
  ;; Known out-of-scope Tier-0 divergences (tracked by follow-up pellets).
  ;; Keyed by label -> (expected-normalized-t0 . expected-normalized-cmp) so any
  ;; regression that changes a row's actual Tier-0 or compiled result still
  ;; fails `--strict`.
  (define known-t0-divergences
    (let ((h (make-hashtable string-hash string=?)))
      (for-each
        (lambda (entry) (hashtable-set! h (car entry) (cdr entry)))
        '())
      h))
  ;; Two multi-threaded rows whose PersistentArrayMap key order depends on
  ;; thread scheduling (corpus.edn:8562 CyclicBarrier frequencies, :9847
  ;; initCause under pmap). Allowlisted only when both sides are `ok`, `jolt=`,
  ;; and match one of the exact valid key-order permutations.
  (define scheduling-ordered-rows
    (let ((h (make-hashtable string-hash string=?)))
      (hashtable-set! h "a barrier is reusable across rounds"
        '("clojure.lang.PersistentVector | [{0 2, 1 2, 2 2} 0 false]"
          "clojure.lang.PersistentVector | [{0 2, 2 2, 1 2} 0 false]"
          "clojure.lang.PersistentVector | [{1 2, 0 2, 2 2} 0 false]"
          "clojure.lang.PersistentVector | [{1 2, 2 2, 0 2} 0 false]"
          "clojure.lang.PersistentVector | [{2 2, 0 2, 1 2} 0 false]"
          "clojure.lang.PersistentVector | [{2 2, 1 2, 0 2} 0 false]"))
      (hashtable-set! h "initCause from eight threads at once: exactly one sets the cause"
        '("clojure.lang.PersistentArrayMap | {:ok 1, :ise 7}"
          "clojure.lang.PersistentArrayMap | {:ise 7, :ok 1}"))
      h))
  (define (classify-divergence label got cmp got-str cmp-str)
    (let ((rec (hashtable-ref known-t0-divergences label #f)))
      (cond
        (rec
         (and (string=? (normalize-id-hashes got-str) (car rec))
              (string=? (normalize-id-hashes cmp-str) (cdr rec))
              'known))
        (else
         (let ((perms (hashtable-ref scheduling-ordered-rows label #f)))
           (and perms
                (eq? (car got) 'ok)
                (eq? (car cmp) 'ok)
                (guard (_ (#t #f)) (jolt= (cadr got) (cadr cmp)))
                (member got-str perms)
                (member cmp-str perms)
                'scheduling))))))

  (define (capture-eval src)
    (guard (e (#t (let* ((u (jolt-unwrap-throw e))
                         (cls (guard (_ (#t "?")) (jolt-class-name u)))
                         (msg (guard (_ (#t (jolt-pr-str u)))
                                (let ((m (jolt-invoke ex-msg-fn u)))
                                  (if (jolt-nil? m) "" m)))))
                    (list 'err cls msg))))
      (let* ((v (jolt-compile-eval src "user"))
             (cls (val-class-name v))
             (s (val-pr-str v)))
        (list 'ok v cls s))))
  (define (results-match? a b)
    (cond
      ((and (eq? (car a) 'ok) (eq? (car b) 'ok))
       (strict-ok-match? (cadr a) (caddr a) (cadddr a)
                         (cadr b) (caddr b) (cadddr b)))
      ((and (eq? (car a) 'err) (eq? (car b) 'err))
       (and (equal? (cadr a) (cadr b))
            (equal? (normalize-id-hashes (caddr a))
                    (normalize-id-hashes (caddr b)))))
      (else #f)))
  (define (fmt-result r)
    (if (eq? (car r) 'ok)
        (string-append (caddr r) " | " (cadddr r))
        (string-append "ERR " (cadr r) " | " (caddr r))))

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
  (define zj-inline-base (zj-snap inline-stash-table))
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
    (zj-prune! inline-stash-table zj-inline-base)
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
         (expected-diverged '())
         (scheduling-diverged '())
         (unexpected-diverged '())
         (reached-known (make-hashtable string-hash string=?))
         (stale-known '())
         (orig-gi hc-guarded-inline-on))
    (t0-stats-reset!)
    (dynamic-wind
      (lambda () #f)
      (lambda ()
        ;; Always run every strided index PLUS every row in known-t0-divergences
        ;; so even the sampled gate (JOLT_CORPUS_LIMIT=500) covers and stale-checks
        ;; 100% of allowlisted divergences.
        (let loop ((i 0))
          (when (< i nc)
            (let* ((row (pvec-nth-d corpus i jolt-nil))
                   (label (jolt-get row kw-label))
                   (known? (and (string? label) (hashtable-ref known-t0-divergences label #f)))
                   (selected? (or (= 0 (modulo i stride)) known?)))
              (when (and selected? (not (hashtable-ref skip-blocking label #f)))
                (let ((throws? (jolt-truthy? (jolt-get row kw-throws)))
                      (av-src (jolt-get row kw-actual)))
                  (when known? (hashtable-set! reached-known label #t))
                  (set! cases-run (+ cases-run 1))
                  (zj-reset!)
                  ;; Match CLI defaults (guarded inlining enabled, tracing off) on both sides.
                  (set-guarded-inline-flag! #t)
                  (let* ((before-exec (stat-ref (jolt-tier0-stats) 'executed))
                         (got (with-tier0 "1" (lambda () (capture-eval av-src))))
                         (after-exec (stat-ref (jolt-tier0-stats) 'executed)))
                    (cond
                      ((<= after-exec before-exec)
                       (when known?
                         (set! stale-known
                               (cons (cons label "punted instead of executing on Tier-0") stale-known))))
                      (else
                       (zj-reset!)
                       (set-guarded-inline-flag! #t)
                       (let ((cmp (with-tier0 "0" (lambda () (capture-eval av-src)))))
                         (if (results-match? got cmp)
                             (when known?
                               (set! stale-known
                                     (cons (cons label "now matches compiled") stale-known)))
                             (let* ((got-str (fmt-result got))
                                    (cmp-str (fmt-result cmp))
                                    (entry (list label (if throws? 'throws 'value)
                                                 got-str cmp-str)))
                               (case (classify-divergence label got cmp got-str cmp-str)
                                 ((known)
                                  (set! expected-diverged (cons entry expected-diverged)))
                                 ((scheduling)
                                  (set! scheduling-diverged (cons entry scheduling-diverged)))
                                 (else
                                  (set! unexpected-diverged (cons entry unexpected-diverged)))))))))))))
            (loop (+ i 1)))))
      (lambda () (set-guarded-inline-flag! orig-gi)))
    (vector-for-each
      (lambda (lbl)
        (unless (hashtable-ref reached-known lbl #f)
          (set! stale-known (cons (cons lbl "never reached") stale-known))))
      (hashtable-keys known-t0-divergences))
    (let* ((s (jolt-tier0-stats))
           (att (stat-ref s 'attempts))
           (exe (stat-ref s 'executed))
           (pun (stat-ref s 'punted))
           (pct (if (> att 0) (inexact->exact (round (* 100.0 (/ exe att)))) 0))
           (by-reason (list-sort (lambda (a b) (> (cdr a) (cdr b))) (stat-ref s 'by-reason)))
           (by-op     (list-sort (lambda (a b) (> (cdr a) (cdr b))) (stat-ref s 'by-op)))
           ;; Per-reason ceilings based on clean full-corpus census (direct-linking=1,
           ;; others=0) with modest headroom so a partial punt regression cannot slip by.
           (allowed-reason-caps '((unsupported-op . 25)
                                  (direct-linking . 10)
                                  (compile-files . 10)))
           (allowed-ops '(ffi-layout ffi-fn ffi-callable native-region host
                          let-values inline-guard proto-guard letrec-shape))
           (unexpected-reasons (filter (lambda (p) (not (assq (car p) allowed-reason-caps))) by-reason))
           (over-cap-reasons (filter (lambda (p)
                                       (let ((cap (assq (car p) allowed-reason-caps)))
                                         (and cap (> (cdr p) (cdr cap)))))
                                     by-reason))
           (unexpected-ops (filter (lambda (p) (not (memq (car p) allowed-ops))) by-op))
           (vacuous? (or (<= att 0) (< (* exe 100) (* att 95))))
           (strict-fail? #f))
      (printf "tier0-census: cases=~a forms=~a executed=~a (~a%) punted=~a\n"
              cases-run att exe pct pun)
      (printf "  by-reason:")
      (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) by-reason)
      (newline)
      (printf "  by-op:")
      (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) by-op)
      (newline)
      (printf "  tier0-diverged=~a (expected=~a/~a scheduling=~a unexpected=~a stale=~a)\n"
              (+ (length expected-diverged) (length scheduling-diverged) (length unexpected-diverged))
              (length expected-diverged)
              (hashtable-size known-t0-divergences)
              (length scheduling-diverged)
              (length unexpected-diverged)
              (length stale-known))
      (unless (null? expected-diverged)
        (printf "  expected divergences (~a):\n" (length expected-diverged))
        (for-each (lambda (d)
                    (printf "    [~a] (~a)\n      t0:  ~a\n      cmp: ~a\n"
                            (car d) (cadr d) (caddr d) (cadddr d)))
                  (reverse expected-diverged)))
      (unless (null? scheduling-diverged)
        (printf "  scheduling-ordered divergences (~a):\n" (length scheduling-diverged))
        (for-each (lambda (d)
                    (printf "    [~a] (~a)\n      t0:  ~a\n      cmp: ~a\n"
                            (car d) (cadr d) (caddr d) (cadddr d)))
                  (reverse scheduling-diverged)))
      (when (member "--strict" args)
        (when vacuous?
          (set! strict-fail? #t)
          (printf "FAIL: vacuous Tier-0 execution (~a/~a forms, < 95%)\n" exe att))
        (when (pair? unexpected-reasons)
          (set! strict-fail? #t)
          (printf "FAIL: unexpected punt reason(s):")
          (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) unexpected-reasons)
          (newline))
        (when (pair? over-cap-reasons)
          (set! strict-fail? #t)
          (printf "FAIL: punt reason cap exceeded:")
          (for-each (lambda (p)
                      (printf " ~a=~a(cap ~a)" (car p) (cdr p) (cdr (assq (car p) allowed-reason-caps))))
                    over-cap-reasons)
          (newline))
        (when (pair? unexpected-ops)
          (set! strict-fail? #t)
          (printf "FAIL: unexpected punted op(s):")
          (for-each (lambda (p) (printf " ~a=~a" (car p) (cdr p))) unexpected-ops)
          (newline))
        (when (pair? stale-known)
          (set! strict-fail? #t)
          (printf "FAIL: ~a stale known-t0-divergences entry/entries:\n" (length stale-known))
          (for-each (lambda (st)
                      (printf "  [~a]: ~a\n" (car st) (cdr st)))
                    (reverse stale-known)))
        (when (not (null? unexpected-diverged))
          (set! strict-fail? #t)
          (printf "FAIL: ~a unexpected corpus case(s) diverged under Tier-0:\n"
                  (length unexpected-diverged))
          (for-each (lambda (d)
                      (printf "  [~a] (~a)\n    t0:  ~a\n    cmp: ~a\n"
                              (car d) (cadr d) (caddr d) (cadddr d)))
                    (reverse unexpected-diverged)))
        (when strict-fail? (exit 1))))))

(if census-mode?
    (run-corpus-census!)
    (run-unit-tests!))
(exit 0)

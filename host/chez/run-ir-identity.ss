;; run-ir-identity.ss — a pass that changes nothing returns the node it was given.
;;
;; The IR walks rebuild a node only where a child came back different: an
;; unchanged subtree is the same object afterwards (ir.clj assoc-ir / mapv-ir,
;; which every infer arm and map-ir-children go through). That is what keeps a
;; build's optimized IR from being a full copy of the analyzed IR for every pass
;; it goes through, and it makes "nothing changed" an identical? test a fixpoint
;; or a later pass can use. A walk that rebuilds unconditionally gives the same
;; ANSWER, so no behavioural gate notices when an arm stops preserving it; these
;; rows do:
;;
;;   identity walk  map-ir-children with an identity child fn returns the node
;;                  itself, at every node of every form below
;;   re-inference   inferring an already-inferred tree returns it unchanged:
;;                  every annotation infer adds is already there, so no arm has
;;                  anything to rebuild
;;   re-pass        const-fold, flatten-lets and scalar-replace, run again on
;;                  their own output, return it: the inline fixpoint reruns them
;;                  every round, and an unchanged subtree should come back as the
;;                  same object, not a copy
;;
;; The forms cover each infer arm (types.clj infer's case), the call patterns
;; infer-invoke dispatches to, and every child shape in ir.clj's layout.
;;
;;   chez --script host/chez/run-ir-identity.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")
(jolt-push-thread-bindings
  (jolt-hash-map (jolt-var "clojure.core" "*allow-unresolved-vars*") #t))

(define analyze          (var-deref "jolt.analyzer" "analyze"))
(define run-inference    (var-deref "jolt.passes.types" "run-inference"))
(define map-ir-children  (var-deref "jolt.ir" "map-ir-children"))
(define reduce-ir-children (var-deref "jolt.ir" "reduce-ir-children"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
(define const-fold       (var-deref "jolt.passes.fold" "const-fold"))
(define flatten-lets     (var-deref "jolt.passes.inline" "flatten-lets"))
(define scalar-replace   (var-deref "jolt.passes.inline" "scalar-replace"))
(define unit-box (var-deref "jolt.op-registry" "current-unit-box"))
;; flatten-lets and scalar-replace read the unit through the box, which the back
;; end also reads: set it only around a pass
(define (under-unit f n)
  (let ((old (jolt-deref unit-box)))
    (jolt-reset! unit-box U)
    (let ((r (f n))) (jolt-reset! unit-box old) r)))

(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))
(define (infer n) (run-inference U n))

(evals "(defrecord IdP [x y]) (defprotocol IdProto (idm [o]))")

(define forms
  '("1" "\"s\"" ":k" "nil"
    "(fn [a] a)"
    "{:a 1 :b (inc 2)}" "[1 (inc 2) 3]" "#{1 2}"
    "(fn [a] (if (pos? a) (inc a) (dec a)))"
    "(fn [a] (do (prn a) (inc a)))"
    "(fn [a] (throw (ex-info \"x\" {:a a})))"
    "(fn [] str)"
    "(fn [a b] (+ a b))"
    "(fn [a] (string? a))"
    "(fn [p] (:x p))"
    "(fn [p] (get p :y 0))"
    "(fn [xs] (reduce + 0 xs))"
    "(fn [xs] (reduce (fn [acc x] (+ acc x)) 0.0 xs))"
    "(fn [xs] (mapv (fn [x] (inc x)) xs))"
    "(fn [xs] (into [] xs))"
    "(fn [v] (conj v 1))"
    "(fn [a] (let [b (inc a) c (* b 2.0)] (+ b c)))"
    "(fn [a] (let [[x y] a {:keys [k]} y] [x k]))"
    "(fn [] (loop [i 0 acc 0.0] (if (< i 10) (recur (inc i) (+ acc 1.5)) acc)))"
    "(fn f [n] (if (zero? n) 0 (recur (dec n))))"
    "(fn [a] (letfn [(g [x] (h x)) (h [x] (inc x))] (g a)))"
    "(def id-v (fn [a] (inc a)))"
    "(fn [a] (try (inc a) (catch Exception e 0) (finally (prn 1))))"
    "(fn [^String s] (.trim s))"
    "(fn [s] (.length (str s)))"
    "(fn [] (IdP. 1 2))"
    "(fn [] (let [p (->IdP 1.5 2.5)] (* (:x p) (:y p))))"
    "(fn [^IdP p] (:x p))"
    "(fn [o] (idm o))"
    "(fn [] (reify IdProto (idm [_] 1)))"
    "(fn [a] (case a 1 :one 2 :two :other))"
    "(fn [^long a] (+ a 1))"
    "(fn ^double [^double a] (* a a))"
    "(fn [a] (set! *warn-on-reflection* a))"
    "(fn [a] (let [m (transient {})] (persistent! (assoc! m :a a))))"
    "(fn [] (binding [*print-length* 3] (pr-str (range 10))))"
    "(fn [a] (lazy-seq (cons a nil)))"
    "(fn [a] (when-let [b (seq a)] (first b)))"
    "(fn [a] (if a (+ 1 2) (if true 3 a)))"
    "(fn [a] (let [x (let [y (inc a)] (* y 2))] (+ x 1)))"
    "(fn [a] (let [m {:k a :j 2}] (:k m)))"
    "(fn [a] (:k {:k a}))"))

;; every node of a tree
(define (nodes n)
  (let walk ((n n) (acc '()))
    (reduce-ir-children (lambda (acc c) (walk c acc)) (cons n acc) n)))

(define (identity-walk-misses n)
  (let ((id (lambda (c) c)))
    (filter (lambda (x) (not (eq? x (map-ir-children id x)))) (nodes n))))

(define (op-of n) (jolt-get n (keyword #f "op") jolt-nil))

(for-each
  (lambda (src)
    (let* ((n0 (anode src))
           (n1 (infer n0))
           (n2 (infer n1))
           (miss (identity-walk-misses n1)))
      (gate-check (string-append "identity walk: " src)
                  (map (lambda (x) (jolt-str-render-one (op-of x))) miss) '())
      (gate-check (string-append "re-inference: " src) (eq? n1 n2) #t)
      (for-each
        (lambda (p)
          (let ((once (under-unit (cdr p) n0)))
            (gate-check (string-append "re-pass " (car p) ": " src)
                        (eq? once (under-unit (cdr p) once)) #t)))
        (list (cons "const-fold" const-fold) (cons "flatten-lets" flatten-lets)
              (cons "scalar-replace" scalar-replace)))))
  forms)

(gate-summary "ir-identity")

;; run-type-signatures.ss — external signature sidecars seed open-world passes.
;;
;; A sidecar keyed by ns/var + fixed arity supplies numeric param/return hints
;; (entry coercion / guarded return) and record param declarations (wrapped by
;; guard-declared-records, so a wrong argument falls back to the generic body).
;; No whole-program wp-infer! runs here: the signature is what lets an
;; open-world/per-namespace compile specialize.
;;
;;   chez --script host/chez/run-type-signatures.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")
(load "host/chez/gate-private-tmpdir.ss")

(define analyze (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes! (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define set-type-signatures! (var-deref "jolt.passes.types" "set-type-signatures!"))
(define parse-type-signatures (var-deref "jolt.passes.types" "parse-type-signatures"))
(define read-type-signature-file (var-deref "jolt.passes.types" "read-type-signature-file"))
(define apply-type-signatures (var-deref "jolt.passes.types" "apply-type-signatures"))
(define new-unit (var-deref "jolt.passes.types" "new-unit"))
(define wp-infer! (var-deref "jolt.passes.types" "wp-infer!"))
(define wp-signatures-edn (var-deref "jolt.passes.types" "wp-signatures-edn"))
(define run-passes (var-deref "jolt.passes" "run-passes"))
(define emit (var-deref "jolt.backend-scheme" "emit"))
(define pr-str (var-deref "clojure.core" "pr-str"))
(define clj-deref (var-deref "clojure.core" "deref"))
(define clj-reset! (var-deref "clojure.core" "reset!"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") U)
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
(set-record-shapes! U (jolt-hash-map))
(set-protocol-methods! U (jolt-hash-map))
(set-optimize! #t)
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))
(define (built scm) (eval (read (open-input-string scm)) (interaction-environment)))
(define (compiled src)
  (let* ((ir (anode src))
         (e (emit (run-passes ir (make-analyze-ctx "user") U))))
    (built e)
    e))
(define (set-wp-last! u m)
  (jolt-invoke clj-reset! (jolt-get u (keyword #f "wp-last")) m))
(define sig-dir (or gate-private-tmpdir (host-temp-dir)))
(define sig-path
  (string-append sig-dir "/jolt-type-signatures-" (number->string (get-process-id)) ".edn"))
(define (write-text path s)
  (call-with-output-file path
    (lambda (p) (put-string p s) (newline p))
    'replace))

;; --- sidecar EDN parses and validates its version and fixed arities -----------
(define sigs
  (parse-type-signatures
    "{:version 1 :vars {\"user/sq\" {:arities {1 {:params [:double] :ret :double}}}}}"))
(gate-check "EDN sidecar parses vars" (gate-sub? (pr-str sigs) "user/sq") #t)
(gate-check "unsupported sidecar version is rejected"
            (evals "(try (jolt.passes.types/parse-type-signatures \"{:version 2 :vars {}}\") false (catch :default e (= 2 (:version (ex-data e)))))") #t)
(gate-check "missing sidecar version is rejected"
            (evals "(try (jolt.passes.types/parse-type-signatures \"{:vars {}}\") false (catch :default e (:signatures-error (ex-data e))))") #t)
(define bad-arities
  (parse-type-signatures
    "{:version 1 :vars {\"user/bad\" {:arities {1.5 {:params [:double]} -1 {:params [:long]}}}}}"))
(gate-check "fractional arity is ignored" (gate-sub? (pr-str bad-arities) "1.5") #f)
(gate-check "negative arity is ignored" (gate-sub? (pr-str bad-arities) "-1") #f)
(set-type-signatures! U sigs)

;; --- numeric param + return hints seed an open-world def and caller -----------
(define sq-e (compiled "(def sq (fn [x] (* x x)))"))
(gate-check "signature seeds numeric param -> fl*" (gate-sub? sq-e "fl*") #t)
(gate-check "signature seeds param entry coercion" (gate-sub? sq-e "jolt->fl") #t)
(gate-check "sq value 2.5" (jolt-invoke (var-deref "user" "sq") 2.5) 6.25)
(define call-e (compiled "(def call-sq (fn [y] (+ (sq y) 1.0)))"))
(gate-check "signature return hint reaches caller (fl+)" (gate-sub? call-e "fl+") #t)
(gate-check "caller guards a declared return" (or (gate-sub? call-e "flonum?") (gate-sub? call-e "jolt-double")) #t)
(gate-check "call-sq value" (jolt-invoke (var-deref "user" "call-sq") 3.0) 10.0)

;; --- returns belong to the exact fixed arity, never to a var in value position --
(set-type-signatures! U
  (parse-type-signatures
    "{:version 1 :vars {\"user/multi\" {:arities {1 {:ret :double} 0 {:ret :long}}}}}"))
(compiled "(def multi (fn ([] 1) ([x] 2.5)))")
(define multi-call-e (compiled "(def multi-call (fn [] (+ (multi) 1)))"))
(gate-check "zero-arity long return is not taken from the double arity"
            (jolt-invoke (var-deref "user" "multi-call")) 2)
(gate-check "zero-arity call uses the long arithmetic path"
            (gate-sub? multi-call-e "fl+") #f)
(define standalone-var
  (apply-type-signatures (anode "(def multi-ref (fn [] multi))") U))
(gate-check "sidecar does not annotate a standalone var with an arbitrary return"
            (gate-sub? (pr-str standalone-var) ":num-ret") #f)

;; --- every explicit source param hint wins over an external declaration -------
(define (source-param-node src)
  (set-type-signatures! U
    (parse-type-signatures
      "{:version 1 :vars {\"user/source-param\" {:arities {1 {:params [:double]}}}}}"))
  (apply-type-signatures (anode src) U))
(gate-check "source array hint suppresses numeric sidecar param"
            (gate-sub? (pr-str (source-param-node "(def source-param (fn [^doubles xs] (aget xs 0)))")) ":nhints") #f)
(gate-check "source class hint suppresses numeric sidecar param"
            (gate-sub? (pr-str (source-param-node "(def source-param (fn [^String x] x))")) ":nhints") #f)
(gate-check "source inert primitive hint suppresses numeric sidecar param"
            (gate-sub? (pr-str (source-param-node "(def source-param (fn [^boolean x] x))")) ":nhints") #f)
(gate-check "source numeric hint keeps its own kind"
            (gate-sub? (pr-str (source-param-node "(def source-param (fn [^long x] x))")) ":double") #f)

;; --- record param declaration is guarded, not blindly trusted ----------------
(evals "(defrecord Point [^double x ^double y])")
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (chez-protocol-methods-map))
(set-type-signatures! U
  (parse-type-signatures
    "{:version 1 :vars {\"user/dist2\" {:arities {1 {:params [\"user/->Point\"] :ret :double}}}}}"))
(define dist2-e (compiled "(def dist2 (fn [p] (+ (* (:x p) (:x p)) (* (:y p) (:y p)))))"))
(gate-check "record signature adds a record-type guard" (gate-sub? dist2-e "jrec2?") #t)
(gate-check "record signature specializes field reads to fl ops" (gate-sub? dist2-e "fl*") #t)
(gate-check "record signature keeps the generic fallback arm" (gate-sub? dist2-e "jolt-n*") #t)
(define f-dist2 (var-deref "user" "dist2"))
(gate-check "dist2 record -> 25.0" (jolt-invoke f-dist2 (evals "(->Point 3.0 4.0)")) 25.0)
(gate-check "dist2 non-record map falls back safely -> 5.0"
            (jolt-invoke f-dist2 (evals "{:x 1.0 :y 2.0}")) 5.0)

;; --- emitted sidecar from a closed-world wp pass -----------------------------
(define hot (anode "(def hot (fn [x] (* x x)))"))
(define caller (anode "(def caller (fn [] (hot 1.5)))"))
(wp-infer! U (jolt-vector hot caller))
(define emitted-edn (wp-signatures-edn U))
(gate-check "emitted sidecar names the inferred def" (gate-sub? emitted-edn "user/hot") #t)
(gate-check "emitted sidecar carries the double type" (gate-sub? emitted-edn ":double") #t)
(gate-check "emitted sidecar has an arity entry" (gate-sub? emitted-edn ":arities") #t)
(gate-check "emitted sidecar round-trips through the parser"
            (gate-sub? (pr-str (parse-type-signatures emitted-edn)) "user/hot") #t)
(gate-check "wp-last carries the final return map"
            (gate-sub? (pr-str (jolt-invoke clj-deref (jolt-get U (keyword #f "wp-last")))) ":rets") #t)

;; The no-memo walk has no per-node memo returns; the final :rets map is the
;; source of truth for both walks.
(define Urets (new-unit))
(set-wp-last! Urets
  (evals "{:sound? true :spec {\"user/r\" {:params [\"x\"]}} :ptypes {\"user/r\" [:double]} :rets {\"user/r\" :double} :memo []}"))
(gate-check "emission reads final rets without memo entries"
            (gate-sub? (wp-signatures-edn Urets) ":ret :double") #t)

(evals
  "(defn signature-order-probe [flip]
     (let [u (jolt.passes.types/new-unit)
           ks (if flip [\"user/b\" \"user/a\"] [\"user/a\" \"user/b\"])
           spec (reduce (fn [m k] (assoc m k {:params []})) {} ks)
           rets (reduce (fn [m k] (assoc m k :double)) {} ks)
           memo (mapv (fn [k] {:owner k :ret :double}) ks)]
       (reset! (:wp-last u) {:sound? true :spec spec :ptypes {} :rets rets :memo memo})
       (jolt.passes.types/wp-signatures-edn u)))")
(gate-check "sidecar emission is canonical across insertion orders"
            (equal? (jolt-invoke (var-deref "user" "signature-order-probe") #f)
                    (jolt-invoke (var-deref "user" "signature-order-probe") #t))
            #t)
(evals
  "(defn signature-record-order-probe [flip]
     (let [u (jolt.passes.types/new-unit)
           entries [[\"z/->Z\" {:type \"Same\"}] [\"a/->A\" {:type \"Same\"}]]
           shapes (reduce (fn [m [k v]] (assoc m k v)) {} (if flip (reverse entries) entries))]
       (jolt.passes.types/set-record-shapes! u shapes)
       (reset! (:wp-last u)
               {:sound? true
                :spec {\"user/area\" {:params [\"p\"]}}
                :ptypes {\"user/area\" [{:struct {} :type \"Same\"}]}
                :rets {} :memo []})
       (jolt.passes.types/wp-signatures-edn u)))")
(gate-check "record ctor selection is canonical across shape insertion orders"
            (equal? (jolt-invoke (var-deref "user" "signature-record-order-probe") #f)
                    (jolt-invoke (var-deref "user" "signature-record-order-probe") #t))
            #t)
(gate-check "record ctor selection chooses the lexically first key"
            (gate-sub? (jolt-invoke (var-deref "user" "signature-record-order-probe") #f) "a/->A") #t)

;; --- JOLT_TYPE_SIGNATURES env file loads afresh into each new unit ------------
(write-text sig-path "{:version 1 :vars {\"user/envsq\" {:arities {1 {:params [:double] :ret :double}}}}}")
(gate-check "signature file reader parses vars"
            (gate-sub? (pr-str (read-type-signature-file sig-path)) "user/envsq") #t)
(sa-setenv! "JOLT_TYPE_SIGNATURES" sig-path)
(define Uenv (new-unit))
(define env-node (apply-type-signatures (anode "(def envsq (fn [x] (* x x)))") Uenv))
(gate-check "env sidecar installs numeric param hint"
            (gate-sub? (pr-str env-node) ":nhints") #t)
(gate-check "env sidecar installs numeric return hint"
            (gate-sub? (pr-str env-node) ":ret-nhint") #t)

(write-text sig-path "{:version 1 :vars {\"user/envsq\" {:arities {1 {:params [:long] :ret :long}}}}}")
(define Ureplaced (new-unit))
(define replaced-node (apply-type-signatures (anode "(def envsq (fn [x] (* x x)))") Ureplaced))
(gate-check "same-path sidecar replacement is read by a new unit"
            (gate-sub? (pr-str replaced-node) ":long") #t)
(gate-check "same-path replacement does not retain the old double hint"
            (gate-sub? (pr-str replaced-node) ":double") #f)
(delete-file sig-path)
(gate-check "same-path sidecar deletion is observed by a new unit"
            (guard (e (#t #t)) (new-unit) #f) #t)
(sa-setenv! "JOLT_TYPE_SIGNATURES" "")

(evals
  "(defn signature-error-probe [path]
     (try
       (jolt.passes.types/read-type-signature-file path)
       false
       (catch :default e
         [(= path (:path (ex-data e))) (some? (ex-cause e))])))")
(define signature-error-probe (var-deref "user" "signature-error-probe"))
(gate-check "missing sidecar error carries path and cause"
            (pr-str (jolt-invoke signature-error-probe sig-path)) "[true true]")
(write-text sig-path "{")
(gate-check "malformed sidecar error carries path and reader cause"
            (pr-str (jolt-invoke signature-error-probe sig-path)) "[true true]")

(gate-summary "type-signatures")

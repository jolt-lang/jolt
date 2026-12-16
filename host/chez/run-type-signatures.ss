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

;; --- sidecar EDN parses and rejects malformed shape --------------------------
(define sigs
  (parse-type-signatures
    "{:version 1 :vars {\"user/sq\" {:arities {1 {:params [:double] :ret :double}}}}}"))
(gate-check "EDN sidecar parses vars" (gate-sub? (pr-str sigs) "user/sq") #t)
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

;; --- JOLT_TYPE_SIGNATURES env file loads into a fresh unit -------------------
(define sig-path "/tmp/jolt-type-signatures-gate.edn")
(when (file-exists? sig-path) (delete-file sig-path))
(call-with-output-file sig-path
  (lambda (p)
    (put-string p "{:version 1 :vars {\"user/envsq\" {:arities {1 {:params [:double] :ret :double}}}}}")
    (newline p)))
(gate-check "signature file reader parses vars"
            (gate-sub? (pr-str (read-type-signature-file sig-path)) "user/envsq") #t)
(putenv "JOLT_TYPE_SIGNATURES" sig-path)
(define Uenv (new-unit))
(define env-node (apply-type-signatures (anode "(def envsq (fn [x] (* x x)))") Uenv))
(gate-check "env sidecar installs numeric param hint"
            (gate-sub? (pr-str env-node) ":nhints") #t)
(gate-check "env sidecar installs numeric return hint"
            (gate-sub? (pr-str env-node) ":ret-nhint") #t)

(gate-summary "type-signatures")

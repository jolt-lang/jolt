;; browser-test.ss — the gate for the `browser` profile (make gambitprofile).
;;
;; The site's REPL: clojure.core, the compiler and regex, without pprint, the
;; repl tools, core docstrings, JSON, nio, or the compiler's optimizer and
;; success-type check. The language has to work the same; what was left out has
;; to be absent cleanly, and a dead compiler var has to name its group.
;;
;; gen-boot.ss writes boot-browser.ss; make regenerates it before running this.

(##include "boot-browser.ss")

(define failures 0)

(define (report ok label detail)
  (if ok
      (printf "  ok     ~a\n" label)
      (begin (printf "  FAIL   ~a: ~a\n" label detail)
             (set! failures (+ failures 1)))))

(define (error-text e)
  (or (guard (ee (#t #f))
        (let ((v (jolt-unwrap-throw e)))
          (and (jolt-ex-info-record? v) (jolt-ex-info-record-message v))))
      (guard (ee (#t #f)) (condition-message e))
      "?"))

(define (result src)
  (guard (e (#t (string-append "THREW " (error-text e))))
    (jolt-pr-readable (jolt-compile-eval src "user"))))

(define (evals-to label src expected)
  (let ((actual (result src)))
    (report (string=? actual expected) label (string-append "got " actual " expected " expected))))

(define (contains? s part)
  (let loop ((i 0))
    (cond ((> (+ i (string-length part)) (string-length s)) #f)
          ((string=? (substring s i (+ i (string-length part))) part) #t)
          (else (loop (+ i 1))))))

(define (throws-with label src part)
  (let ((actual (result src)))
    (report (contains? actual part) label (string-append "got " actual))))

(printf "== profile browser: the language ==\n")
(evals-to "arithmetic" "(+ 1 2)" "3")
(evals-to "macros" "(do (defmacro unless2 [c & b] `(if ~c nil (do ~@b))) (unless2 false :ran))" ":ran")
(evals-to "protocols and records"
          "(do (defprotocol S (area [s])) (defrecord R [w h] S (area [_] (* w h))) (area (->R 2 3)))" "6")
(evals-to "transducers" "(transduce (comp (map inc) (filter even?)) + 0 (range 10))" "30")
(evals-to "regex" "(re-seq #\"\\w+\" \"a bc\")" "(\"a\" \"bc\")")
(evals-to "clojure.string" "(clojure.string/split \"a,b\" #\",\")" "[\"a\" \"b\"]")
(evals-to "println" "(with-out-str (println :x))" "\":x\\n\"")

(printf "== what the profile leaves out ==\n")
(throws-with "clojure.pprint" "(clojure.pprint/pprint 1)" "No such namespace: clojure.pprint")
(evals-to "core docstrings" "(:doc (meta #'inc))" "nil")
;; no success-type check: the call compiles and fails when it runs
(throws-with "unchecked call" "(inc \"a\")" "cannot be cast")
(throws-with "a dead optimizer var names its group"
             "(jolt.passes/optimize-inline nil nil nil)" "compiler optimizer feature group was excluded")

(printf "browser-test: ~a failure(s)\n" failures)
(if (= failures 0)
    (begin (display "browser-test: PASS\n") (exit 0))
    (exit 1))

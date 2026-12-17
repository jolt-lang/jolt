;; A memory fault's stack trace is the program's frames where it faulted
;; (host/chez/chez-patches/0016-fault-context.patch; #2259, #2266). Chez resets
;; the faulting thread's stack before it raises, so before the patch a caught
;; fault had only the catch's own frames, or none. Run by host/chez/smoke.sh:
;; prints FAULT-TRACE OK, or FAULT-TRACE SKIP on a kernel without the patch.
(ns fault-trace-test
  (:require [jolt.scheme :as s]))

(def patched? (s/eval-string "(foreign-entry? \"(cs)jolt_fault_count\")"))
;; a procedure that faults: an unsafe car of a fixnum reads an unmapped address
(def bad (s/eval-string "(lambda (x) (#3%car x))"))
(defn inner [x] (let [r (bad x)] [r 1]))
(defn middle [x] (let [r (inner x)] (conj r 2)))
(defn outer [x] (let [r (middle x)] (conj r 3)))

(defn check [what ok?]
  (when-not ok? (println "FAULT-TRACE FAIL" what))
  ok?)

(cond
  (not patched?) (println "FAULT-TRACE SKIP (no chez-patches/0016)")
  ;; off keeps Chez's behaviour, which saves no frames
  (= "off" (System/getenv "JOLT_FAULT")) (println "FAULT-TRACE SKIP (JOLT_FAULT=off)")
  :else
  (let [e (try (outer 64) nil (catch Throwable e e))
        frames (mapv str (.getStackTrace e))
        named (fn [nm] (some #(.startsWith ^String % (str "fault_trace_test$" nm ".invoke")) frames))
        ok (every? true?
                   [(check "caught" (some? e))
                    (check "class" (instance? RuntimeException e))
                    (check "message" (= "invalid memory reference.  Some debugging context lost" (ex-message e)))
                    (check (str "frames " frames) (and (named "inner") (named "middle") (named "outer")))
                    (check "innermost first" (.startsWith ^String (first frames) "fault_trace_test$inner.invoke"))
                    ;; the process goes on, and faults again the same way
                    (check "again" (= frames (mapv str (.getStackTrace (try (outer 64) nil (catch Throwable e e))))))])]
    (when ok (println "FAULT-TRACE OK"))))

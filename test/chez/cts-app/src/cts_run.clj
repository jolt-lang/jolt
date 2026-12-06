(ns cts-run
  "Runner for the vendored jank-lang/clojure-test-suite (vendor/clojure-test-suite):
  requires each test namespace given on the command line and runs its clojure.test
  tests, printing one machine-readable result line per namespace. Driven per-process
  by host/chez/cts.sh so a hang or crash in one namespace can't take out the run."
  (:require [clojure.string :as str]
            [clojure.test :as t]))

(defn- tier0-census-check []
  (when-let [v (System/getenv "JOLT_TIER0")]
    (when-not (contains? #{"" "0" "false" "no" "off"} (str/lower-case v))
      (let [scheme-eval (requiring-resolve 'jolt.scheme/eval-string)]
        (scheme-eval
         "(let* ((s (jolt-tier0-stats))
                 (att (cdr (assq 'attempts s)))
                 (exe (cdr (assq 'executed s)))
                 (by-r (cdr (assq 'by-reason s)))
                 (by-o (cdr (assq 'by-op s)))
                 (caps '((unsupported-op . 10) (direct-linking . 10)
                         (compile-files . 10) (aot-capture . 25)))
                 (ops '(ffi-layout ffi-fn ffi-callable native-region host
                        let-values inline-guard proto-guard letrec-shape))
                 (bad-r (filter (lambda (p) (not (assq (car p) caps))) by-r))
                 (over-r (filter (lambda (p) (let ((c (assq (car p) caps))) (and c (> (cdr p) (cdr c))))) by-r))
                 (bad-o (filter (lambda (p) (not (memq (car p) ops))) by-o)))
            (cond
              ((not (t0-enabled?)) \"t0-enabled? is false\")
              ((or (<= att 0) (< (* exe 100) (* att 95)))
               (format \"vacuous Tier-0 execution: ~a/~a forms\" exe att))
              ((pair? bad-r) (format \"unexpected punt reasons: ~s\" bad-r))
              ((pair? over-r) (format \"punt reason cap exceeded: ~s\" over-r))
              ((pair? bad-o) (format \"unexpected punted ops: ~s\" bad-o))
              (else #f)))")))))

(defn -main [& nses]
  (doseq [n nses]
    (let [ns-sym (symbol n)]
      (try
        (require ns-sym)
        (let [r (t/run-tests ns-sym)
              t0-err (tier0-census-check)]
          (if t0-err
            (println "CTS-RESULT" n (:pass r 0) (:fail r 0) (inc (:error r 0))
                     (str "ERROR: TIER0-CENSUS: " t0-err))
            (println "CTS-RESULT" n (:pass r 0) (:fail r 0) (:error r 0))))
        (catch Throwable e
          (println "CTS-RESULT" n 0 0 1
                   (str "LOAD: " (.getName (class e)) ": " (.getMessage e)))))))
  (System/exit 0))

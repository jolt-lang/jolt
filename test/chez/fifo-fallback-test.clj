;; The unit gate's FIFO channel rows, run again by `make fifofallback` with
;; JOLT_NO_INTERRUPT_SIGNAL=1: the path a stock Chez takes, where no signal can
;; end a blocked read(2), so the wait polls (nio-file.ss fc-stream-poll). Every
;; Chez CI builds is patched, so without this the fallback runs nowhere, and a
;; read on it once waited out an interrupt for good (jolt-k6met).
(require '[clojure.edn :as edn] '[clojure.string :as str])

(def rows
  (filter #(and (= "nio-filechannel" (:suite %)) (str/includes? (:label %) "FIFO"))
          (edn/read-string (slurp "test/chez/unit.edn"))))

(def fails
  (doall
    (for [{:keys [label expr expected]} rows
          :let [got (try (pr-str (eval (read-string expr)))
                         (catch Throwable t (str "threw " (ex-message t))))]
          :when (not= got expected)]
      (do (println "FAIL:" label) (println "  expected" expected) (println "  got     " got) label))))

(when (empty? rows) (println "FAIL: no FIFO rows found in test/chez/unit.edn"))
(shutdown-agents)                       ; the rows' futures would hold exit 60 s
(if (or (empty? rows) (seq fails))
  (do (println "fifo-fallback:" (count fails) "of" (count rows) "failed") (System/exit 1))
  (println "fifo-fallback:" (count rows) "FIFO rows pass"))

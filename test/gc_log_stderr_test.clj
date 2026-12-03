;; JOLT_GC_LOG=1 with threads writing to stderr while they allocate (Makefile
;; gcpolicy). The log line is written from the collect handler, with every other
;; thread stopped; when it went through the error port it waited on the port's
;; lock, held by a thread stopped inside its own stderr write, and the process
;; hung for good: one core spinning, SIGTERM ignored. Prints "done N" when every
;; thread finishes; a hang is the gate's timeout.
(ns gc-log-stderr-test)

(def threads 4)
(def lines 20000)

(defn worker [id]
  (dotimes [i lines]
    (binding [*out* *err*]
      (println "worker" id "line" i "xxxxxxxxxxxxxxxx"))
    ;; garbage between writes, so collections land while a writer holds the port
    (vec (range 64))))

(let [fs (mapv (fn [id] (future (worker id))) (range threads))]
  (run! deref fs)
  (println "done" (* threads lines))
  (shutdown-agents))

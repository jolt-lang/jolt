(ns app.core
  (:require [jolt.io-poller :as poller]
            [clojure.java.shell :as sh]))

;; The binary keeps the poller's wait-ready, as a program using jolt.socket
;; does, and runs a child process: closing the child's pipes calls the poller's
;; cancel! and forget! by name, which the shake must keep (jolt#2360).
(defn -main [& args]
  (when (seq args) (poller/wait-ready 0 :read))
  (let [r (sh/sh "echo" "hi")]
    (println (:exit r) (pr-str (:out r)))))

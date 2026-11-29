;; clojure.core.async.executor-factory, honored as core.async 1.9.865 honors it
;; (host/chez/java/async-dispatch.ss). Its own process, run by `make fibers`:
;; the factory is asked once per workload and the answer kept, so the property
;; must be set before the first dispatch. The same file run on JVM Clojure 1.12
;; with core.async 1.9.865 prints the same line.
(ns async-executor-factory-test
  (:require [clojure.core.async :as a]
            [clojure.core.async.impl.dispatch :as d]))

(def asked (atom []))
(def custom
  (reify java.util.concurrent.Executor
    (execute [_ r] (.start (Thread. ^Runnable r "custom-mixed")))))

(defn factory [workload]
  (swap! asked conj workload)
  ;; nil for :core-async-dispatch, so callbacks and go blocks fall back to
  ;; whatever :mixed gets; nil for :io and :compute, so those keep the default
  (when (= workload :mixed) custom))

(System/setProperty "clojure.core.async.executor-factory" "async-executor-factory-test/factory")

(defn me [] (.getName (Thread/currentThread)))

(let [thread-name (a/<!! (a/thread (me)))
      go-name (a/<!! (a/go (me)))
      cb-name (let [p (promise)] (a/put! (a/chan 1) 1 (fn [_] (deliver p (me))) false) (deref p 2000 :timeout))
      compute-name (a/<!! (a/thread-call me :compute))
      io-virtual (a/<!! (a/io-thread (.isVirtual (Thread/currentThread))))
      result [thread-name go-name cb-name
              (boolean (re-matches #"async-compute-\d+" compute-name))
              io-virtual
              (identical? custom (d/executor-for :mixed))
              (identical? custom (d/executor-for :core-async-dispatch))
              (frequencies @asked)]]
  (prn result)
  (when (= result ["custom-mixed" "custom-mixed" "custom-mixed" true true true true
                   {:mixed 1 :core-async-dispatch 1 :compute 1 :io 1}])
    (println "EXECUTOR-FACTORY-TEST OK")))
(shutdown-agents)

;;   Copyright (c) Rich Hickey and contributors. All rights reserved.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^{:skip-wiki true} clojure.core.async.impl.dispatch
  "The workload -> Executor mapping core.async.flow runs its processes on.

  Upstream this namespace is also core.async's own go-block dispatcher; on jolt
  the channel runtime is Scheme (host/chez/java/async.ss) and dispatches itself,
  so what remains here is the executor registry flow asks for by workload tag.

  The three tags mean what they mean for clojure.core.async/thread-call, and get
  the same carriers:

    :io      a fiber. Blocking-shaped I/O that the runtime can see — channel ops,
             jolt.socket reads, subprocess pipes — PARKS and frees its carrier, so
             a flow can hold far more :io processes than there are threads, and
             each costs a stack rather than an OS thread. A flow process's loop is
             mostly channel ops, which is exactly this shape.
    :mixed   a real thread. A :mixed step may block somewhere the runtime
             cannot see (a raw fd, a blocking FFI call), and that pins a fiber's
             carrier; a thread is the escape. It is core.async's own :mixed pool,
             the one go blocks, thread bodies and callbacks run on: cached and
             unbounded like upstream's, so a long-lived flow process holds one
             thread and none is stranded behind a worker count.
    :compute a cached pool of its own (async-compute-N), as upstream's. Unlike
             the other two this runs one SHORT task per message (flow futurizes a
             :compute step per call and waits on it), so thread reuse is the
             whole point.

  The clojure.core.async.executor-factory system property is honored as
  upstream honors it: the fn it names is asked once per workload, and an
  Executor it answers replaces the default (host/chez/java/async-dispatch.ss)."
  (:require [clojure.core.async :as async])
  (:import [java.util.concurrent Executor]))

;; Fire-and-forget onto a fiber. clojure.core.async/fiber-execute is the lean
;; spawn behind this: no result channel, because Executor/execute returns void
;; and there would be nobody to hand one to.
(def ^:private io-executor
  (reify Executor
    (execute [_ r] (async/fiber-execute r))))

(defn- pool-executor [workload]
  (reify Executor
    (execute [_ r] (async/__exec r workload))))

(def ^:private mixed-executor (pool-executor :mixed))
(def ^:private compute-executor (pool-executor :compute))

(defn executor-for
  "Given a workload tag, returns the Executor for it: the one
  clojure.core.async.executor-factory names, else the default. The tags are
  :io, :compute and :mixed; :core-async-dispatch gets what :mixed gets unless
  the factory answers for it, as upstream. Throws on any other tag."
  ^Executor [workload]
  (or (async/__factory-executor workload)
      (case workload
        :io io-executor
        :core-async-dispatch (executor-for :mixed)
        :mixed mixed-executor
        :compute compute-executor
        (throw (IllegalArgumentException.
                (str "Invalid workload " (pr-str workload)
                     " — expected :io, :compute or :mixed"))))))

(defn exec
  "Runs Runnable r on the executor for the given workload tag."
  [r workload]
  (.execute (executor-for workload) r)
  nil)

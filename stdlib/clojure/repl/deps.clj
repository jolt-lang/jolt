;; Jolt Standard Library: clojure.repl.deps
; Part of the source roots (not the seed image); loaded on require.
;
; The reference namespace dynamically resolves and adds libraries to a running
; REPL classloader. Jolt resolves deps.edn at startup; this port keeps the
; namespace loadable for tools that only refer to it, and reports that runtime
; dependency addition is not supported.

(ns clojure.repl.deps
  "clojure.repl.deps provides facilities for dynamically modifying the available
  libraries in the runtime when running at the REPL, without restarting.
  In jolt dependencies are resolved from deps.edn at startup, so runtime
  addition is not supported.")

(defn- unsupported! [op]
  (throw (UnsupportedOperationException.
          (str "clojure.repl.deps/" op
               " is not supported in jolt: add the dependency to deps.edn and restart"))))

(defn add-libs
  "Runtime dependency addition is not supported in jolt."
  {:added "1.12"}
  [_lib-coords]
  (unsupported! "add-libs"))

(defn add-lib
  "Runtime dependency addition is not supported in jolt."
  {:added "1.12"}
  ([_lib]
   (unsupported! "add-lib"))
  ([_lib _coord]
   (unsupported! "add-lib")))

(defn sync-deps
  "Runtime dependency addition is not supported in jolt."
  {:added "1.12"}
  [& _opts]
  (unsupported! "sync-deps"))

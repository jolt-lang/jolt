(ns jolt.analyzer.lazy-fn
  "Which top-level defn bodies the analyzer leaves for their first call: the
  :lazy-fn node wraps a fully analyzed :fn whose passes and Tier-0 closures
  wait until it is called (interp.ss t0-compile-lazy-fn)."
  (:require [jolt.ir :refer [reduce-ir-children]]
            [jolt.host :refer [form-sym? form-list? form-elements]]
            [jolt.analyzer.hints :refer [arglist-meta]]))

;; Bound true by the runtime compile spine for a form it runs on Tier-0 now
;; (compile-eval.ss ce-analyze-runtime). Builds, the AOT cache's emit and
;; everything else analyze eagerly.
(def ^:dynamic *lazy-fn-analysis* false)

(defn def-env
  "env for a def's init: a def run as it loads (not a macro or native helper)
  marks its init so a fn there may be deferred."
  [env node-meta]
  (if (and (= :eval (:cx env))
           (not (:macro node-meta))
           (not (:jolt.native/helper node-meta)))
    (assoc env ::top-level-def true)
    env))

(defn inner-env
  "env below a def's init: nothing nested is a top-level def's fn."
  [env]
  (dissoc env ::top-level-def))

(defn- candidate? [ctx items env same-objx?]
  (and *lazy-fn-analysis*
       (::top-level-def env)
       (:def-name env)
       (empty? (:locals env))
       (nil? (:objx env))
       (not (:direct-linking *compiler-options*))
       (not (jolt.host/inline-enabled? ctx))
       (not (jolt.host/inference-enabled? ctx))
       (not same-objx?)
       (let [p1 (first (if (form-sym? (nth items 1)) (drop 2 items) (drop 1 items)))
             pm (arglist-meta (if (form-list? p1) (first (form-elements p1)) p1))]
         (not (and (map? pm) (or (:jolt/objx pm) (:jolt/same-objx pm)))))))

;; A load-time value must still be initialized as the definition loads, so a
;; body with one stays on ordinary eager Tier-0.
(defn- body? [node]
  (and (not= :load-time-value (:op node))
       (reduce-ir-children (fn [ok child] (and ok (body? child))) true node)))

(defn wrap
  "node, the analyzed fn* of items, deferred to its first call when it may be."
  [ctx items env same-objx? node]
  (if (and (candidate? ctx items env same-objx?) (body? node))
    {:op :lazy-fn :fn node}
    node))

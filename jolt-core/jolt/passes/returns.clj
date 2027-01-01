(ns jolt.passes.returns
  "The return type a fn def's own body proves, which a def the runtime spine
  compiles direct-linked stamps on its var for its direct-linked callers
  (jolt.passes :dl-ret, rt.ss jolt-dl-mark!)."
  (:require [jolt.ir :as ir]
            [jolt.passes.types :refer [infer-body]]
            [jolt.passes.types.program :refer [var-key]]
            [jolt.passes.types.lattice :refer [type-depth bottom? kinds-only?]]
            [jolt.passes.types.records :refer [record-type-from-entry]]))

(defn def-return-type
  "The type a call to def NODE's fn answers, as its own body proves it with its
  params unknown (a declared ^Record param is that record, as infer-fn-arity
  seeds it), or nil when that says too little to link a call for (:any, or a choice of
  kinds), it never answers, or NODE is not a single-fixed-arity fn that stays linked
  (^:dynamic/^:redef). What a runtime direct-linked def stamps for its callers
  (jolt.passes, rt.ss jolt-dl-mark!)."
  [unit node]
  (let [f (get node :init)]
    (when (and (= :def (get node :op)) (ir/single-fixed-arity-fn? f)
               (not (ir/closed-world-opt-out? (get node :meta))))
      (let [a (first (get f :arities))
            shapes (get @(:config unit) :record-shapes)
            tenv (reduce (fn [m pr]
                           (let [e (get shapes (nth pr 1))]
                             (if e
                               (assoc m (nth pr 0) (record-type-from-entry e (nth pr 1) type-depth shapes))
                               m)))
                         (zipmap (get a :params) (repeat :any)) (get a :phints))
            t (nth (infer-body unit (get a :body) tenv {:defining (var-key node)}) 0)]
        (when-not (or (nil? t) (= t :any) (kinds-only? t) (bottom? t)) t)))))

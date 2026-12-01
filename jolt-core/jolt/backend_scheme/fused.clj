(ns jolt.backend-scheme.fused
  "Fused call lowering on Chez: explicit filter/map into empty vectors and
  confined reduce-kv map builders.
  Each emitter checks linkage and emits a runtime fallback when a linked root
  or runtime domain guard fails."
  (:require [clojure.string :as str]
            [jolt.host :refer [seed-callable?]]
            [jolt.ir :as ir]
            [jolt.passes.facts :as facts]
            [jolt.passes.transducers :as transducers]
            [jolt.backend-scheme.session :as session
             :refer [cur direct-link? fresh-label
                     node-line register-callsite! seed-mint? static-callee target
                     with-site]]
            [jolt.backend-scheme.hoist :refer [*const-pool* hoist-seed-root]]
            [jolt.backend-scheme.calls :refer [emit-call node-inline-chain plain-call]]
            [jolt.backend-scheme.lambda :refer [*step-variant*]]))

(defn- emit-fused-site-call [node tail? proc args]
  (let [line (or (node-line node) 0)]
    (register-callsite! line (static-callee (:fn node)) tail?)
    (with-site node (emit-call tail? proc args line (node-inline-chain node)))))

(defn- emit-filter-map-walk [emit node operands compose tail?]
  (let [[to p filter-ok filter-xf m map-ok map-xf c fuse xf from]
        (repeatedly 11 #(fresh-label "_xf$"))
        [dest pred mapper source] (mapv emit operands)
        core "clojure.core"
        into-proc (hoist-seed-root core "into")
        filter-proc (hoist-seed-root core "filter")
        map-proc (hoist-seed-root core "map")
        [comp-node] (rest (:args node))
        [filter-node map-node] (:args comp-node)
        call emit-fused-site-call
        td-filter (plain-call "td-filter" [p])
        td-map (plain-call "td-map" [m])
        ;; The linked comp root is read after evaluating the stages. Build
        ;; nonstandard stages at their original position and call comp before
        ;; the source. Only pure standard constructors can be deferred.
        binds [[to dest]
               [p pred]
               [filter-ok (plain-call "eq?" [filter-proc "jolt-filter"])]
               [filter-xf (str "(and (not " filter-ok ") " (call filter-node false filter-proc [p]) ")")]
               [m mapper]
               [map-ok (plain-call "eq?" [map-proc "jolt-map"])]
               [map-xf (str "(and (not " map-ok ") " (call map-node false map-proc [m]) ")")]
               [c compose]
               [fuse (str "(and " filter-ok " " map-ok " (eq? " c " jolt-vector-filter-map-comp)"
                          " (eq? " into-proc " jolt-into))")]
               [xf (str "(and (not " fuse ") "
                        (call comp-node false "jolt-invoke2"
                              [c (str "(if " filter-ok " " td-filter " " filter-xf ")")
                               (str "(if " map-ok " " td-map " " map-xf ")")]) ")")]
               [from source]]
        ordinary-xf (str "(if " fuse " " (with-site comp-node (plain-call c [td-filter td-map])) " " xf ")")]
    (str "(let* (" (str/join " " (map (fn [[name value]] (str "(" name " " value ")")) binds)) ")"
         " (if (and " fuse " (pvec? " from ") (not (eq? (pvec-ent " from ") #t)))"
         " " (call node tail? "jolt-vector-filter-map" [to p m from])
         " " (call node tail? into-proc [to ordinary-xf from]) "))")))

(defn- chez-linked-fast-path? []
  (and *const-pool* (= :chez (target)) (direct-link?)
       (not (seed-mint?)) (not (session/debug-locals?))))

(defn- emit-vector-filter-map [emit node tail?]
  (when (and (:vector-filter-map node) (chez-linked-fast-path?))
    ;; Three native seed calls hoist their procedure at the enclosing def.
    ;; comp uses its linked Scheme binding and can change while evaluating
    ;; the stage arguments. Leave all other linkage to emit-var-invoke.
    (let [core "clojure.core"
          compose (seed-callable? nil core "comp" 2)]
      (when (and (string? compose)
                 (true? (seed-callable? nil core "into" 3))
                 (true? (seed-callable? nil core "filter" 1))
                 (true? (seed-callable? nil core "map" 1)))
        (when-let [operands (transducers/filter-map-operands node)]
          (emit-filter-map-walk emit node operands compose tail?))))))

(defn- collecting-step
  "The reducer's arity with its final assoc re-targeted to the runtime
  collector. The confinement proof makes that assoc the accumulator's only
  use, so the step computes the same key and value and conses them on."
  [arity]
  (update arity :body
          (fn [edit]
            (assoc (ir/invoke (ir/host-ref "reduce-kv-collect") (:args edit))
                   :runtime-call "jolt-reduce-kv-collect"))))

(defn- emit-reduce-kv-builder [emit node tail?]
  (when (and (= "reduce-kv" (:name (:fn node))) (chez-linked-fast-path?)
             (facts/reducer-confinement-at (cur) node [] :opaque-accumulator-frames))
    (let [variant (atom {:rewrite collecting-step})
          ;; The callback is emitted once more, as the collecting step.
          args (into [(binding [*step-variant* variant] (emit (first (:args node))))]
                     (map emit) (rest (:args node)))
          temps (mapv (fn [_] (fresh-label "_kv$")) args)
          binds (str/join " " (map (fn [nm arg] (str "(" nm " " arg ")")) temps args))
          call (fn [proc as] (emit-fused-site-call node tail? proc as))
          ordinary (call "jolt-reduce-kv" temps)]
      (if-let [collect (:step @variant)]
        (str "(let* (" binds ") (if " (plain-call "jolt-reduce-kv-builder-source?" [(peek temps)])
             " " (call "jolt-reduce-kv-build" (conj (subvec temps 1) collect)) " " ordinary "))")
        (str "(let* (" binds ") " ordinary ")")))))

(defn emit-fused-invoke [emit node tail?]
  (or (emit-vector-filter-map emit node tail?)
      (emit-reduce-kv-builder emit node tail?)))

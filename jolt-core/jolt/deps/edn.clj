;   Copyright (c) Rich Hickey. All rights reserved.
;   The use and distribution terms for this software are covered by the
;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;   which can be found in the file epl-v10.html at the root of this distribution.
;   By using this software in any fashion, you are agreeing to be bound by
;   the terms of this license.
;   You must not remove this notice, or any other, from this software.

(ns jolt.deps.edn
  "deps.edn manipulation: merging deps.edn maps and combining alias maps.

  The merge and alias-combination functions are taken directly from
  clojure.tools.deps.edn (org.clojure/tools.deps.edn) so jolt's alias
  semantics match the reference tools.deps implementation key for key —
  :extra-deps/:override-deps/:default-deps/:replace-deps merge as maps,
  :extra-paths/:replace-paths append uniquely, :main-opts/:exec-fn are
  last-wins. Reading/validation stay in jolt.deps (jolt has its own edn
  reader; spec validation needs spec.alpha, not bundled)."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]))

;;;; Canonicalize

(defn- printerrln
  [& msgs]
  (binding [*out* *err*]
    (println (str/join " " msgs))))

(defn- canonicalize-sym
  [s & opts]
  (if (simple-symbol? s)
    (let [cs (as-> (name s) n (symbol n n))]
      (printerrln "DEPRECATED: Libs must be qualified, change" s "=>" cs
        (if-let [path (:path opts)] (str "(" path ")") ""))
      cs)
    s))

(defn- canonicalize-exclusions
  [{:keys [exclusions] :as coord} & opts]
  (if (seq (filter simple-symbol? exclusions))
    (assoc coord :exclusions (mapv #(canonicalize-sym % opts) exclusions))
    coord))

(defn- canonicalize-dep-map
  [deps-map & opts]
  (when deps-map
    (reduce-kv (fn [acc lib coord]
                 (let [new-lib (if (simple-symbol? lib) (canonicalize-sym lib opts) lib)
                       new-coord (canonicalize-exclusions coord opts)]
                   (assoc acc new-lib new-coord)))
      {} deps-map)))

(defn canonicalize
  "Canonicalize a deps.edn map (convert simple lib symbols to qualified lib symbols).
  Returns the deps-edn map.

  Opts:
    :path String path to file being read"
  [deps-edn & opts]
  (walk/postwalk
    (fn [x]
      (if (map? x)
        (reduce (fn [xr k]
                  (if-let [xm (get xr k)]
                    (assoc xr k (canonicalize-dep-map xm opts))
                    xr))
          x #{:deps :default-deps :override-deps :extra-deps :classpath-overrides})
        x))
    deps-edn))

;;;; deps edn manipulation

(defn- merge-or-replace
  "If maps, merge, otherwise replace"
  [& vals]
  (when (some identity vals)
    (reduce (fn [ret val]
              (if (and (map? ret) (map? val))
                (merge ret val)
                (or val ret)))
      nil vals)))

(defn- merge-tree-shake
  "jolt's own top-level key across the chain. :jolt/tree-shake holds
  {:allow-dynamic [...]}, a list of vouched-for resolution sites, and two sources
  that both declare one — the user deps.edn and the project's, or -Sdeps over
  either — mean the UNION: a vouch the project makes is not withdrawn by the
  user file also making one. The generic one-level map merge kept only the
  last source's list."
  [deps-edn-maps]
  (let [ts (keep :jolt/tree-shake deps-edn-maps)]
    (when (seq ts)
      (let [allow (into [] (distinct) (mapcat :allow-dynamic ts))]
        (cond-> (apply merge ts) (seq allow) (assoc :allow-dynamic allow))))))

(defn merge-edns
  "Merge multiple deps edn maps from left to right into a single deps edn map."
  [deps-edn-maps]
  (let [maps (remove nil? deps-edn-maps)
        merged (apply merge-with merge-or-replace maps)
        ts (merge-tree-shake maps)]
    (if ts (assoc merged :jolt/tree-shake ts) merged)))

;;;; Aliases

;; per-key binary merge-with rules

(def ^:private last-wins (comp last #(remove nil? %) vector))
(def ^:private append (comp vec concat))
(def ^:private append-unique (comp vec distinct concat))
(defn- merge-lists-in
  "A map merge where the keys in LIST-KEYS append uniquely when both sides hold
  a list, and every other key is last-wins."
  [list-keys]
  (fn [m1 m2]
    (if (and (map? m1) (map? m2))
      (reduce-kv (fn [m k v]
                   (if (and (list-keys k) (sequential? (get m k)) (sequential? v))
                     (assoc m k (append-unique (get m k) v))
                     (assoc m k v)))
                 m1 m2)
      (if (nil? m2) m1 m2))))
(def merge-build
  "Two :jolt/build maps, the second over the first, :embed, :include and
  :exclude-resources appended."
  (merge-lists-in #{:embed :include :exclude-resources}))

(def ^:private merge-alias-rules
  {:deps merge ;; FUTURE: remove
   :replace-deps merge ;; formerly :deps
   :extra-deps merge
   :override-deps merge
   :default-deps merge
   :classpath-overrides merge
   :paths append-unique ;; FUTURE: remove
   :replace-paths append-unique ;; formerly :paths
   :extra-paths append-unique
   :jvm-opts append
   :main-opts last-wins
   :exec-fn last-wins
   :exec-args merge-or-replace
   :ns-aliases merge
   :ns-default last-wins
   ;; jolt's own keys: one level of merge as for any map, except that their
   ;; list-valued entries add up across aliases as they do onto the project's
   ;; (jolt.deps build-options-for), so -A:a:b keeps a's :embed beside b's
   :jolt/build merge-build
   :jolt/tree-shake (merge-lists-in #{:allow-dynamic})})

(defn- choose-rule [alias-key val]
  (or (merge-alias-rules alias-key)
    (if (map? val)
      merge
      (fn [_v1 v2] v2))))

(defn merge-alias-maps
  "Like merge-with, but using custom per-alias-key merge function"
  [& ms]
  (reduce
    #(reduce
       (fn [m [k v]] (update m k (choose-rule k v) v))
       %1 %2)
    {} ms))

(defn combine-aliases
  "Find, read, and combine alias maps identified by alias keywords from
  a deps edn map into a single args map."
  [edn-map alias-kws]
  (->> alias-kws
    (map #(get-in edn-map [:aliases %]))
    (apply merge-alias-maps)))

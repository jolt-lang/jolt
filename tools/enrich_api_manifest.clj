(ns enrich-api-manifest
  (:require [api-manifest :as api]
            [clojure.edn :as edn]
            [clojure.java.io :as io]))

(defn -main [output-edn & fragment-paths]
  (when-not (seq fragment-paths)
    (throw (ex-info "Usage: enrich-api-manifest <output.edn> <fragment.edn> ..."
                    {:output output-edn})))
  (let [fragments (mapv #(edn/read-string (slurp %)) fragment-paths)
        _ (api/check-complete! fragments)
        policy (edn/read-string
                 (slurp (io/file "tools" "api-coverage-policy.edn")))
        manifest (api/enrich-fragments fragments policy)
        _ (api/check-documented! manifest)
        output (io/file output-edn)]
    (when-let [parent (.getParentFile output)]
      (.mkdirs parent))
    (spit output (str (pr-str manifest) "\n"))
    (let [parent (or (.getParentFile output) (io/file "."))
          report (io/file parent "undocumented-api.edn")]
      (spit report (str (pr-str (api/undocumented-report manifest)) "\n")))))

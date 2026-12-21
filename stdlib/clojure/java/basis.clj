;; Jolt Standard Library: clojure.java.basis
; Part of the source roots (not the seed image); loaded on require.
;
; The reference namespace reports the Clojure CLI's resolved basis. Jolt
; resolves a project's deps.edn itself (jolt.deps), so current-basis builds the
; same shape from that resolution: :libs maps each selected lib to its coord
; with its :paths, and :argmap is the combined alias args map.

(ns clojure.java.basis
  "The lib basis includes which libraries and versions were loaded both
  for direct dependencies and transitive dependencies, as well as the
  classpath and possibly other information from the resolution process."
  (:require [clojure.java.basis.impl :as impl]))

(defn initial-basis
  "Initial runtime basis at launch, nil if unknown."
  {:added "1.12"}
  []
  @impl/init-basis)

(defn current-basis
  "Return the current basis, which may have been modified since runtime launch."
  {:added "1.12"}
  []
  @@impl/the-basis)

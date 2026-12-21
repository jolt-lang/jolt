;; Jolt Standard Library: clojure.java.basis.impl
; Part of the source roots (not the seed image); loaded on require.
;
; The reference namespace reads a basis EDN file named by System property
; clojure.basis at launch. Jolt resolves deps.edn itself, so the basis is built
; lazily from jolt.deps/resolve-project.

(ns clojure.java.basis.impl)

(defn- project-dir []
  (or (jolt.host/getenv "JOLT_PWD") "."))

(defn- lib-paths [lib coord]
  (try
    (let [info ((requiring-resolve 'jolt.deps.ext/coord-info) lib coord)
          roots ((requiring-resolve 'jolt.deps.library/info-roots) info)]
      (vec (remove nil? roots)))
    (catch Throwable _ [])))

(defn- fallback-basis []
  (let [roots (vec (jolt.host/source-roots))]
    {:paths []
     :deps {}
     :aliases {}
     :argmap {}
     :libs {}
     :classpath-roots roots
     :classpath (into {} (map (fn [r] [r {:path-key :paths}]) roots))
     :basis-config {:project "deps.edn" :user nil :extra nil}}))

(defn- resolve-basis []
  (try
    (let [dir (project-dir)
          resolved ((requiring-resolve 'jolt.deps/resolve-project) dir [] nil nil)
          libs (into {}
                     (map (fn [[lib coord]]
                            [lib (assoc coord :paths (lib-paths lib coord))]))
                     (:libs resolved))
          roots (vec (:roots resolved))
          project-roots (set (:project-roots resolved))
          root->lib (into {} (for [[lib coord] libs, p (:paths coord)] [p lib]))]
      {:paths (vec (:project-paths resolved))
       :deps (or (:deps resolved) {})
       :aliases (or (:aliases resolved) {})
       :argmap (or (:argmap resolved) {})
       :libs libs
       :classpath-roots roots
       :classpath (into {}
                        (map (fn [r]
                               [r (cond (contains? project-roots r) {:path-key :paths}
                                        (get root->lib r) {:lib-name (get root->lib r)}
                                        :else {:path-key :paths})]))
                        roots)
       :basis-config {:project "deps.edn" :user nil :extra nil}})
    (catch Throwable _
      (fallback-basis))))

(def init-basis
  (delay (resolve-basis)))

(def the-basis
  (delay (atom @init-basis)))

(defn update-basis!
  "Update the runtime basis by applying f with args"
  [f & args]
  (apply swap! @the-basis f args))

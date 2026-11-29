(ns jolt.deps.cp
  "-Scp: the libraries behind a recorded classpath, found on disk instead of
  resolved. Each one's deps.edn sits above the roots it contributes, and the
  :deps it declares still say which of the other found libraries it depends on,
  so its declarations reconcile with the same precedence a resolved run uses."
  (:require [clojure.string :as str]
            [jolt.deps.declarations :as decl]
            [jolt.deps.git :as git]
            [jolt.deps.io :refer [file-exists? sanitize]]
            [jolt.deps.library :as library :refer [deps-edn-roots manifest-info]]
            [jolt.deps.path :refer [abspath canonical-path]]))

;; --- finding the libraries ------------------------------------------------------
;; A gitlib checkout or a :local/root directory holds its deps.edn beside src/.
;; The library that owns a root is the NEAREST deps.edn at or above it, and only
;; when that file's :paths (else src) name the root, so a farther deps.edn that
;; happens to list it (a workspace above the project) is never reached. The walk
;; stops at the project, whose deps.edn is read already, and the project's own
;; :paths are its own however far up they point. A jar, a bare source tree, or a
;; root nothing names declares nothing, as it would when resolved.

(defn- canonical [p] (try (canonical-path p) (catch :default _ p)))

(defn- parent-dir [dir] (.getParent (java.io.File. dir)))

(defn- owning-library
  "The library whose deps.edn declares ROOT (canonical): the nearest directory
  at or above it with a deps.edn, below STOP, if that deps.edn names ROOT."
  [read-manifest stop root]
  (loop [dir root]
    (when (and dir (not= dir stop))
      (if (file-exists? (str dir "/deps.edn"))
        (let [{:keys [edn] :as info} (read-manifest dir)]
          (when (some #(= root (canonical %)) (deps-edn-roots dir edn))
            (assoc info :dir dir)))
        (recur (parent-dir dir))))))

(defn- archive? [root]
  (and (file-exists? root) (not (jolt.host/directory? root))))

(defn- found-libraries
  "One info per library behind CP, in classpath order, keyed by its canonical
  :dir and carrying the CP entries that named it, as given."
  [project-dir project-roots cp]
  (let [stop (canonical project-dir)
        own (set (map canonical project-roots))
        read-manifest (memoize manifest-info)
        found (keep (fn [entry]
                      (let [root (canonical (abspath project-dir entry))]
                        (when-not (or (own root) (archive? root))
                          (some-> (owning-library read-manifest stop root)
                                  (assoc :entry entry)))))
                    cp)
        by-dir (group-by :dir found)]
    (for [dir (distinct (map :dir found))
          :let [mine (by-dir dir)]]
      (assoc (first mine) :source-roots (vec (distinct (map :entry mine)))))))

;; --- the edges between them -----------------------------------------------------
;; A :local/root names its directory. A git or Maven coordinate names no path, but
;; every place one is checked out spells the lib and its version into the path:
;; tools.gitlibs as libs/<group>/<name>/<sha>, jolt's clone cache as
;; <url, sanitized>/<sha>, a Maven repository as <group path>/<name>/<version>.
;; The version has to match too, so another version of the library on the
;; classpath is no edge. The coordinate a dependent wrote is also the name a
;; resolved run gives the library, so the first one found names it in messages;
;; one nothing depends on keeps its directory.

(defn- segments [p] (vec (remove str/blank? (str/split p #"[/\\]"))))

(defn- checkout-segments
  "DIR's path segments down to the checkout COORD names: a :deps/root inside the
  checkout is dropped from the end."
  [dir coord]
  (let [segs (segments dir)
        below (some-> (:deps/root coord) segments)]
    (if (and (seq below) (= below (take-last (count below) segs)))
      (subvec segs 0 (- (count segs) (count below)))
      segs)))

(defn- version-dir? [leaf coord]
  (let [{:git/keys [sha] :mvn/keys [version]} coord]
    (cond sha (str/starts-with? leaf sha)
          version (= leaf version)
          :else true)))

(defn- lib-dirs?
  "Do the directories ABOVE a checkout's version directory name LIB at COORD?"
  [above lib coord]
  (let [group (or (namespace lib) (name lib))
        url (or (:git/url coord) (git/infer-git-url lib))
        maven (conj (str/split group #"\.") (name lib))]
    (or (and url (= (peek above) (sanitize url)))
        (= [group (name lib)] (take-last 2 above))
        (= maven (take-last (count maven) above)))))

(defn- holds-coordinate? [dir lib coord]
  (let [coord (git/git-coord coord)
        segs (checkout-segments dir coord)]
    (and (< 1 (count segs))
         (version-dir? (peek segs) coord)
         (lib-dirs? (pop segs) lib coord))))

(defn- dependency-targets
  "[target-dir lib] for each found library the deps map DEPS, written in BASE,
  points at."
  [infos base deps]
  (for [[lib coord] deps
        :let [local (:local/root coord)
              dir (if local
                    (some #{(canonical (abspath base local))} (map :dir infos))
                    (some #(when (holds-coordinate? % lib coord) %) (map :dir infos)))]
        :when dir]
    [dir lib]))

(defn- library-names
  "dir -> the coordinate a dependent wrote for it, the project's first, each name
  used once."
  [targets]
  (reduce (fn [names [dir lib]]
            (if (or (contains? names dir) (some #{lib} (vals names)))
              names
              (assoc names dir lib)))
          {} targets))

(defn cp-declarations
  "What the libraries behind CP (the CLI's -Scp roots, as given) declare, in
  resolve-deps' shape with its :descendants. PROJECT-ROOTS are the project's own
  absolute roots and PROJECT-DEPS its deps map. A library's natives defer on the
  CP entries that named it, spelled as given, because the loader matches a
  namespace's file against those root strings."
  [project-dir project-roots project-deps cp]
  (let [found (found-libraries project-dir project-roots cp)
        edges (into {} (for [{:keys [dir edn]} found]
                         [dir (remove #(= dir (first %))
                                      (dependency-targets found dir (:deps edn)))]))
        names (library-names (concat (dependency-targets found project-dir project-deps)
                                     (mapcat edges (map :dir found))))
        name-of #(get names % %)
        infos (map #(assoc % :lib (name-of (:dir %))) found)
        children (into {} (for [[dir ts] edges] [(name-of dir) (mapv (comp name-of first) ts)]))
        by-lib (into {} (map (juxt :lib identity)) infos)
        decl-infos (keep by-lib (decl/dependents-first (map :lib infos) children))]
    (assoc (library/declarations infos decl-infos)
           :descendants (decl/descendants-by-lib children))))

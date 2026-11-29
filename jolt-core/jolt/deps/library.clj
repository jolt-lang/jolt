(ns jolt.deps.library
  "What a library's deps.edn declares: its source roots and the jolt keys read
  from it (:jolt/native, :jolt/provides, :jolt/tree-shake, :jolt/min-version,
  :deps/prep-lib). A resolved run reaches each library through the expansion;
  -Scp resolves nothing, so cp-declarations finds each one on disk, above the
  roots it was given, and reads the same keys from the same file."
  (:require [jolt.deps.declarations :as decl]
            [jolt.deps.edn :as dedn]
            [jolt.deps.io :refer [file-exists? warn]]
            [jolt.deps.path :refer [abspath canonical-path]]))

;; A project file is edn that also carries CODE: a :tasks body is a form jolt
;; evaluates, and the ones people write are full of reader macros —
;; (run 'clean), (require '[app.core]), @(future …), a `~ template. So the
;; reader here is the source one with *read-eval* off, which is what babashka
;; reads a bb.edn with and the only reader that takes those.
;;
;; clojure.edn cannot: EDN has no quote and no deref, and refuses ' @ ` ~
;; outright. It only appeared to work while jolt's edn mode still honored the
;; source reader macros, and the moment that seam was made strict (#905) a task
;; body holding an @ stopped reading at all. *read-eval* false is the piece
;; worth keeping from the edn reading — a project file must not evaluate
;; anything at READ time.
(defn read-edn [path]
  (when (file-exists? path)
    (try (binding [*read-eval* false] (read-string (slurp path)))
         (catch :default e
           (throw (ex-info (str path ": " (ex-message e)) {:path path :error e}))))))

(defn manifest-info
  "Manifest detection for a git/local directory root: its deps.edn, else a bare
  source tree. A directory with no deps.edn contributes its default `src` path
  and no transitive deps — a pom.xml is only consulted for an EXTRACTED artifact
  (a Maven dep or a jar local root), where it is the only source of children."
  [root]
  (if (file-exists? (str root "/deps.edn"))
    (let [edn (try (some-> (read-edn (str root "/deps.edn")) dedn/canonicalize)
                   (catch :default e (warn (ex-message e)) nil))]
      (when (and edn (:deps edn) (not (map? (:deps edn))))
        (throw (ex-info (str "malformed :deps in " root "/deps.edn: expected a map")
                        {:path root :given (class (:deps edn))})))
      {:root root :manifest :deps-edn :edn edn})
    {:root root :manifest :deps-edn :edn nil}))

(defn- deps-edn-roots
  "The absolute source roots a deps.edn at ROOT declares (:paths, else src)."
  [root edn]
  (map #(abspath root %) (or (:paths edn) ["src"])))

(defn info-roots [{:keys [root manifest edn]}]
  (if (= manifest :deps-edn)
    (deps-edn-roots root edn)
    [root]))

(defn- info-natives
  "A library's :jolt/native specs, each tagged with the root that declared it,
  the library, and its source roots: the ones a -Scp run named it by, else, for
  a deps.edn library, the ones it declares."
  [{:keys [edn root manifest lib source-roots]}]
  (let [paths (or source-roots
                  (when (= manifest :deps-edn)
                    (vec (deps-edn-roots root edn))))]
    (map #(cond-> (assoc % :jolt.deps/root root :jolt.deps/lib (str lib))
            (seq paths) (assoc :jolt.deps/paths paths))
         (:jolt/native edn))))

(defn declarations
  "The jolt keys the libraries' deps.edn files declare, in resolve-deps' shape.
  INFOS are the libraries in classpath order; DECL-INFOS the same libraries
  dependents-first, for the declarations a closer library overrides."
  [infos decl-infos]
  ;; Each native spec carries the ROOT of the deps.edn that declared it. A
  ;; :jolt/native path is written relative to its own project ("native/
  ;; libfoo.so" is what a build task produces beside the sources), and
  ;; without the root there is nothing to resolve it against: a dependency's
  ;; relative path was being resolved against the APP's directory, and a
  ;; :static archive not at all — it went to `cc` verbatim and resolved
  ;; against whatever the build's cwd happened to be (jolt-9a8).
  ;;
  ;; It also carries the dependency's SOURCE roots and its coordinate: a
  ;; dependency's natives load when the first namespace from one of those
  ;; roots is required, not at startup (jolt.main apply-project!), and a
  ;; library that is missing then names the dependency that declared it.
  {:natives (vec (mapcat info-natives decl-infos))
   ;; The defs each dep vouches never resolve vars at runtime in a built
   ;; binary (:jolt/tree-shake {:allow-dynamic […]}). A LIBRARY is the
   ;; natural declarer — spec.alpha knows its `res` only qualifies a symbol
   ;; for a description and its `dynaload` sits behind a delay — and it
   ;; ships the list once for every app that uses it, the way :jolt/native
   ;; ships a shared library.
   :allow-dynamic (vec (mapcat (fn [{:keys [edn]}] (decl/allow-dynamic-entries edn)) infos))
   ;; Each dep's declared jolt floor, as [lib version] — checked by
   ;; resolve-project against the running runtime. A LIBRARY is the common
   ;; declarer: it knows which jolt its FFI bindings or host shims need, and
   ;; the app that pulls it in does not.
   :min-versions (vec (keep (fn [{:keys [lib edn]}]
                              (when-let [v (:jolt/min-version edn)] [lib v]))
                            infos))
   ;; Host classes each dep declares it provides (RFC 0014), as
   ;; [install-ns lib class-name …]. A library knows which java.* classes
   ;; its shim installs; the runtime must not, or core ends up naming
   ;; specific libraries to decide what to autoload on a class miss.
   :provides (vec (mapcat (fn [{:keys [lib edn]}] (decl/provides-entries edn lib)) decl-infos))
   ;; libs whose deps.edn declares :deps/prep-lib — jolt runs no prep
   ;; steps, so their compiled/generated assets will be missing; the
   ;; caller warns with the lib names.
   :prep (vec (keep (fn [{:keys [lib edn]}] (when (:deps/prep-lib edn) lib)) infos))})

;; --- -Scp ---------------------------------------------------------------------
;; Under -Scp nothing is resolved, but each library's deps.edn still sits above
;; the roots it contributes: a gitlib checkout or a :local/root directory holds
;; it beside src/. The library that owns a root is the NEAREST deps.edn at or
;; above it, and only when that file's :paths (else src) name the root, so a
;; farther deps.edn that happens to list it (a workspace above the project) is
;; never reached. The walk stops at the project, whose deps.edn is read already,
;; and the project's own :paths are its own however far up they point. A jar, a
;; bare source tree, or a root nothing names declares nothing, as it would when
;; resolved. Each library is identified by its canonical directory, which also
;; stands in for its coordinate in messages: there is no coordinate under :cp.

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
            (assoc info :lib dir)))
        (recur (parent-dir dir))))))

(defn- archive? [root]
  (and (file-exists? root) (not (jolt.host/directory? root))))

(defn cp-declarations
  "What the libraries behind CP (the CLI's -Scp roots, as given) declare, in
  resolve-deps' shape. PROJECT-ROOTS are the project's own absolute roots. A
  library's natives defer on the CP entries that named it, spelled as given,
  because the loader matches a namespace's file against those root strings."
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
        by-lib (group-by :lib found)
        infos (for [lib (distinct (map :lib found))
                    :let [mine (by-lib lib)]]
                (assoc (first mine) :source-roots (vec (distinct (map :entry mine)))))]
    (declarations infos infos)))

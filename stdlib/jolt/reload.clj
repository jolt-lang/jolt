;; Ported from clj-reload 1.0.0, https://github.com/tonsky/clj-reload
;;
;; Copyright (c) 2024 Nikita Prokopov
;;
;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

(ns jolt.reload
  "Smarter namespace reloading for the REPL: clj-reload, ported to jolt.

  `init` names the source dirs to watch; `reload` unloads every namespace whose
  file changed since the last call, plus everything that depends on it, and
  loads them back in dependency order. A var can survive a reload — mark its
  form ^:jolt.reload/keep, or use defonce — and a namespace can opt out with
  ^:jolt.reload/no-reload or ^:jolt.reload/no-unload on its name. The
  upstream :clj-reload/... spellings of those three keys work too.

      (require '[jolt.reload :as reload])
      (reload/init {:dirs [\"src\" \"dev\" \"test\"]})
      (reload/reload)

  Loading this namespace initializes it over every source dir on the class
  path, unless JOLT_RELOAD_AUTO_INIT=false (or the system property
  jolt.reload.auto-init is \"false\"). See https://github.com/tonsky/clj-reload
  for the full guide; every option there is the same here."
  (:require
   [jolt.reload.keep :as keep]
   [jolt.reload.parse :as parse]
   [jolt.reload.util :as util]
   [clojure.java.io :as io])
  (:import
   [java.util.concurrent.locks ReentrantLock]))

; Config :: {:dirs        [<string> ...]       - where to look for files
;            :files       #"<regex>"           - which files to scan, defaults to #".*\.(clj|cljc|jolt)"
;            :no-unload   #{<symbol> ...}      - list of nses to skip unload
;            :no-reload   #{<symbol> ...}      - list of nses to skip reload
;            :reload-hook <symbol>             - if function with this name exists,
;                                                it will be called after reloading.
;                                                default: after-ns-reload
;            :unload-hook <symbol>             - if function with this name exists,
;                                                it will be called before unloading.
;                                                default: before-ns-unload
;            :output      <keyword>}           - verbosity of log output. Options:
;                                                :verbose - print Unloading/Reloading for each namespace
;                                                :quieter - only print 'Reloaded N namespaces'
;                                                :quiet - no output at all
;                                                default: :quieter

(def ^:private ^:dynamic *config*)

; State :: {:since       <long>               - last time list of files was scanned
;           :files       {<file> -> File}     - all found files
;           :namespaces  {<symbol> -> NS}     - all found namespaces
;           :to-unload   #{<symbol> ...}      - list of nses pending unload
;           :to-load     #{<symbol> ...}}     - list of nses pending load
;
; File ::  {:namespaces #{<symbol> ...}       - nses defined in this file
;           :modified   <modified>}           - lastModified
;
; NS   ::  {:ns-files    #{<file> ...}        - files containing (ns ...) declaration
;           :in-ns-files #{<file> ...}        - files containing (in-ns ...) declaration
;           :requires    #{<symbol> ...}      - other nses this depends on
;           :meta        {}                   - metadata from ns symbol
;           :keep        {<symbol> -> Keep}}} - vars to keep between reloads
;
; Keep ::  {:tag      <symbol>                - type of value ('def, 'defonce etc)
;           :form     <any>                   - full source form, just in case
;                          
;           // stashed vars                   - one or more of these will contain
;                                               values remembered between reloads
;           :var      Var?
;           :ctor     Var?
;           :map-ctor Var?
;           :proto    Var?
;           :methods  {<symbol> Var}?}

;; jolt: the namespace-metadata flags, under this namespace's name or under
;; clj-reload's, so source already annotated for clj-reload reloads unchanged.
(defn- ns-flag [ns-meta flag]
  (or (get ns-meta (keyword "jolt.reload" flag))
    (get ns-meta (keyword "clj-reload" flag))))

(def ^:private *state
  (atom {}))

(def ^ReentrantLock lock
  (ReentrantLock.))

(defmacro with-lock [& body]
  `(try
     (.lock lock)
     ~@body
     (finally
       (.unlock lock))))

(defn- files->namespaces [files already-read]
  (let [*res (volatile! {})]
    (doseq [file files
            [name namespace] (or
                               (already-read file)
                               (parse/read-file file))
            :when (not (util/throwable? namespace))]
      (vswap! *res update name #(merge-with into % namespace)))
    @*res))

(defn- scan-impl [{files-before :files
                   nses-before  :namespaces} since]
  (let [files-now        (->> (:dirs *config*)
                           (mapcat #(file-seq (io/file %)))
                           (filter util/file?)
                           (filter #(re-matches (:files *config*) (util/file-name %)))
                           ;; jolt: a file require never picks (foo.clj beside
                           ;; foo.jolt) is not that namespace's source
                           (remove util/shadowed-source?))

        ;; jolt: a file read before is changed when its mtime is not the one it
        ;; was read at. Against SINCE, the wall clock at the scan before, an edit
        ;; just after that scan was missed for good: the kernel stamps an mtime
        ;; from a coarse clock that runs up to a tick behind the wall clock, so
        ;; the edit's mtime could read as at or before the scan that preceded
        ;; it (jolt watch dropped the edit, now and then, under load). A new
        ;; file, or a scan from 0 (everything), still goes by SINCE.
        ;; Each mtime is read once, before the file is: what is recorded is
        ;; the one compared, so an edit landing between the read and a second
        ;; look is seen at the next scan rather than recorded as already read.
        mtimes           (into {} (map (fn [f] [f (util/last-modified f)])) files-now)
        unchanged?       (fn [file]
                           (let [m    (get mtimes file)
                                 prev (get-in files-before [file :modified])]
                             (if (and prev (pos? since)) (= m prev) (<= m since))))
        [files-modified
         files-broken]   (reduce
                           (fn [[modified broken] file]
                             (if (unchanged? file)
                               [modified broken]
                               (let [res (parse/read-file file)]
                                 (if (util/throwable? res)
                                   [modified (assoc broken file res)]
                                   [(assoc modified file res) broken]))))
                           [{} {}] files-now)

        files-deleted    (reduce disj (set (keys files-before)) files-now)
        
        nses-broken      (util/for-map [[file ex] files-broken
                                        ns (get-in files-before [file :namespaces])]
                           [ns ex])
        
        nses-unload      (reduce
                           #(into %1 (get-in files-before [%2 :namespaces]))
                           #{}
                           (concat (keys files-modified) files-deleted))
        
        nses-load        (util/for-set [[file namespaces] files-modified
                                        ns (keys namespaces)]
                           ns)
        
        files'           (as-> files-before %
                           (reduce dissoc % files-deleted)
                           (merge %
                             (util/for-map [[file namespaces] files-modified]
                               [file {:namespaces (set (keys namespaces))
                                      :modified   (get mtimes file)}])
                             ;; jolt: a broken file keeps its namespaces but not
                             ;; its old mtime, or every later scan reads it again
                             (util/for-map [[file _] files-broken
                                            :when (contains? files-before file)]
                               [file (assoc (get files-before file) :modified (get mtimes file))])))
        
        already-read     (merge
                           (util/for-map [[file {:keys [namespaces]}] files-before]
                             [file (select-keys nses-before namespaces)])
                           files-modified
                           (util/for-map [[file _] files-broken]
                             [file {}]))
        
        nses'            (files->namespaces (keys files') already-read)]
                           
    {:broken      nses-broken
     :files'      files'
     :namespaces' nses'
     :to-unload'  nses-unload
     :to-load'    nses-load}))

(defn find-namespaces
  "Returns namespaces matching regex, or all of them"
  ([]
   (find-namespaces #".*"))
  ([regex]
   (binding [util/*log-fn* nil]
     (let [{:keys [namespaces']} (scan-impl @*state 0)]
       (into #{} (filter #(re-matches regex (name %)) (keys namespaces')))))))

(def ^{:doc "Returns dirs that are currently on classpath"
       :arglists '([])}
  classpath-dirs
  util/classpath-dirs)

(defn init
  "Options:
   
   :dirs        :: [<string> ...]  - where to look for files
   :files       :: #\"<regex>\"    - which files to scan, defaults to #\".*\\\\.(clj|cljc|jolt)\"
   :no-reload   :: #{<symbol> ...} - list of namespaces to skip reload entirely
   :no-unload   :: #{<symbol> ...} - list of namespaces to skip unload only.
                                     These will be loaded “on top” of previous state.
                                     jolt: a fn of the namespace symbol works too,
                                     so (constantly true) loads every one on top
   :unload-hook :: <symbol>        - if function with this name exists in a namespace,
                                     it will be called before unloading. Default: 'before-ns-unload
   :reload-hook :: <symbol>        - if function with this name exists in a namespace,
                                     it will be called after reloading. Default: 'after-ns-reload
   :output      :: <keyword>       - verbosity of log output. Options:
                                     :verbose - print Unloading/Reloading for each namespace
                                     :quieter - only print 'Reloaded N namespaces'
                                     :quiet - no output at all
                                     Default: :quieter"
  [opts]
  (if (.isHeldByCurrentThread lock)
    (util/log "Called `init` from inside `reload`, skipping")
    (with-lock
      (binding [util/*log-fn* nil]
        (let [dirs  (vec (or (:dirs opts) (classpath-dirs)))
              ;; jolt: .jolt is a source extension too, ahead of .clj on lookup
              files (or (:files opts) #".*\.(clj|cljc|jolt)")
              now   (util/now)]
          (alter-var-root #'*config*
            (constantly
              {:dirs        dirs
               :files       files
               :no-unload   (let [x (:no-unload opts)] (if (fn? x) x (set x)))
               :no-reload   (set (:no-reload opts))
               :reload-hook (:reload-hook opts 'after-ns-reload)
               :unload-hook (:unload-hook opts 'before-ns-unload)
               :output      (:output opts :quieter)}))
          (let [{:keys [files' namespaces']} (scan-impl nil 0)]
            (reset! *state {:since       now
                            :files       files'
                            :namespaces  namespaces'})))))))

(defn- topo-sort-fn
  "Accepts dependees map {ns -> #{downsteram-ns ...}},
   returns a fn that topologically sorts dependencies"
  [deps]
  (let [sorted (parse/topo-sort deps)]
    (fn [coll]
      (filter (set coll) sorted))))

(defn- add-unloaded [scan re loaded]
  (let [new (->> (keys (:namespaces' scan))
              (remove loaded)
              (filter #(re-matches re (str %))))]
    (update scan :to-load' into new)))

(defn carry-keeps [from to]
  (util/for-map [[ns-sym ns] to]
    [ns-sym (assoc ns :keep
              (merge-with merge
                (get-in from [ns-sym :keep])
                (:keep ns)))]))

(defn- scan [state opts]
  (let [{:keys [no-unload no-reload]} *config*
        {:keys [since to-load to-unload files namespaces]} state
        {:keys [only] :or {only :changed}} opts
        now              (util/now)
        loaded           @@#'clojure.core/*loaded-libs*
        {:keys [broken
                files'
                namespaces'
                to-unload'
                to-load']} (case only
                             :changed (scan-impl state since)
                             :loaded  (scan-impl state 0)
                             :all     (scan-impl state 0)
                             #_regex  (-> (scan-impl state since)
                                        (add-unloaded only loaded)))
        
        ;; jolt: broken maps ns -> the read's exception itself. Upstream
        ;; destructures {:keys [exception]} out of it, so it threw nil (an NPE
        ;; on the JVM) instead of saying which file failed to read and why.
        _                (doseq [[ns exception] broken
                                 :when (loaded ns)
                                 :when (not (no-reload ns))]
                           (throw exception))
        
        since'           (transduce (map :modified) max (max since now) (vals files'))
        
        unload?          #(and
                            (loaded %)
                            (not (ns-flag (:meta (namespaces %)) "no-unload"))
                            (not (ns-flag (:meta (namespaces %)) "no-reload"))
                            (not (no-unload %))
                            (not (no-reload %)))
        deps             (parse/dependees namespaces)
        topo-sort        (topo-sort-fn deps) 
        to-unload''      (->> to-unload'
                           (filter unload?)
                           (parse/transitive-closure deps)
                           (filter unload?)
                           (concat to-unload)
                           (topo-sort)
                           (reverse))
        
        load?            #(and
                            (case only
                              :changed (loaded %)
                              :loaded  (loaded %)
                              :all     true
                              #_regex  (or (loaded %) (re-matches only (str %))))
                            (not (ns-flag (:meta (namespaces %)) "no-reload"))
                            (not (no-reload %))
                            (namespaces' %))
        deps'            (parse/dependees namespaces')
        topo-sort'       (topo-sort-fn deps')
        to-load''        (->> to-load'
                           (filter load?)
                           (parse/transitive-closure deps')
                           (filter load?)
                           (concat to-load)
                           (topo-sort'))]
    (assoc state
      :since      since'
      :files      files'
      :namespaces (carry-keeps namespaces namespaces')
      :to-unload  to-unload''
      :to-load    to-load'')))

(defn- ns-unload [ns]
  (when (= (:output *config*) :verbose)
    (util/log "Unloading" ns))
  (try
    (when-some [unload-hook (:unload-hook *config*)]
      (when-some [ns-obj (find-ns ns)]
        (when-some [unload-fn (ns-resolve ns-obj unload-hook)]
          (unload-fn))))
    (catch Throwable t
      ;; eat up unload error
      ;; if we can’t unload there’s no way to fix that
      ;; because any changes would require reload first
      (util/log "  exception during unload hook" t)))
  (remove-ns ns)
  (dosync
    (alter @#'clojure.core/*loaded-libs* disj ns)))

(defn- ns-load [ns file keeps]
  (when (= (:output *config*) :verbose)
    (util/log "Loading" ns #_"from" #_(util/file-path file)))
  (try
    (if (empty? keeps)
      (util/ns-load-file (slurp file) ns file)
      (keep/ns-load-patched ns file keeps))
    
    (when-some [reload-hook (:reload-hook *config*)]
      (when-some [reload-fn (ns-resolve (find-ns ns) reload-hook)]
        (reload-fn)))
    
    nil
    (catch Throwable t
      (util/log "  failed to load" ns t)
      t)))

(defn unload
  "Same as `reload`, but does not loads namespaces back"
  ([]
   (unload nil))
  ([opts]
   (with-lock
     (when (empty? *config*)
       (throw (IllegalStateException. "jolt.reload not initialized. Call `init` first")))
     (binding [util/*log-fn* (:log-fn opts util/*log-fn*)]
       (swap! *state scan opts)
       (when (= (:output *config*) :quieter)
         (util/log (format "Reloading %s namespaces..." (count (:to-load @*state)))))
       (loop [unloaded []]
         (let [state @*state]
           (if (not-empty (:to-unload state))
             (let [[ns & to-unload'] (:to-unload state)
                   keeps             (keep/resolve-keeps ns (-> state :namespaces ns :keep))]
               (ns-unload ns)
               (swap! *state
                 #(-> % 
                    (assoc :to-unload to-unload')
                    (update :namespaces update ns update :keep util/deep-merge keeps)))
               (recur (conj unloaded ns)))
             (do
               (when (and
                       (= (:output *config*) :verbose)
                       (empty? unloaded))
                 (util/log "Nothing to unload"))
               {:unloaded unloaded}))))))))

(defn reload
  "Options:
   
     :throw  :: true | false  - throw or return exception, default true
     :log-fn :: (fn [& args]) - fn to display unload/reload status
     :only   :: :changed      - default. Only reloads changed already loaded files
              | :loaded       - Reload all loaded files
              | <Pattern>     - Reload all nses matching this pattern
              | :all          - Reload everything it can find in dirs
   
   Returns map of what was reloaded
   
     {:unloaded [<symbol> ...]
      :loaded   [<symbol> ...]}
   
   If anything fails, throws. If :throw false, return value will also have keys
   
     {:failed    <symbol>
      :exception <Throwable>}
   
   Can be called multiple times. If reload fails, fix the error and call `reload` again"
  ([]
   (reload nil))
  ([opts]
   (with-lock
     (binding [util/*log-fn* (:log-fn opts util/*log-fn*)]
       (let [t (System/currentTimeMillis)
             {:keys [unloaded]} (unload opts)]
         (loop [loaded []]
           (let [state @*state]
             (if (not-empty (:to-load state))
               (let [[ns & to-load'] (:to-load state)
                     files (-> state :namespaces ns :ns-files)
                     keeps (-> state :namespaces ns :keep)
                     ;; jolt: kept values are captured as a namespace unloads.
                     ;; One that is loaded on top (no-unload, which is every
                     ;; namespace under jolt watch) was never unloaded, so take
                     ;; them from it as it stands, or its kept defs would be
                     ;; evaluated again.
                     keeps (if (find-ns ns)
                             (util/deep-merge keeps (keep/resolve-keeps ns keeps))
                             keeps)]
                 (if-some [ex (some #(ns-load ns % keeps) files)]
                   (do
                     ;; jolt: queued to unload before the next try -- unless it
                     ;; is never unloaded, which upstream also queued, so a
                     ;; no-unload namespace that failed to load was removed by
                     ;; the next reload instead of loaded on top again. It is
                     ;; still first in :to-load, so the next reload retries it.
                     (when-not (or (ns-flag (-> state :namespaces ns :meta) "no-unload")
                                   ((:no-unload *config*) ns))
                       (swap! *state update :to-unload #(cons ns %)))
                     (if (:throw opts true)
                       (throw
                         (ex-info
                           (str "Failed to load namespace: " ns)
                           {:unloaded unloaded
                            :loaded   loaded
                            :failed   ns}
                           ex))
                       {:unloaded  unloaded
                        :loaded    loaded
                        :failed    ns
                        :exception ex}))
                   (do
                     (swap! *state #(-> %
                                      (assoc :to-load to-load')
                                      (update-in [:namespaces ns :keep] util/map-vals
                                        (fn [keep]
                                          (select-keys keep [:tag :form])))))
                     (recur (conj loaded ns)))))
               (do
                 (when (and
                         (= (:output *config*) :verbose)
                         (empty? loaded))
                   (util/log "Nothing to reload"))
                 (when (#{:verbose :quieter} (:output *config*))
                   (util/log (format "Reloaded %s namespaces in %s ms" (count loaded) (- (System/currentTimeMillis) t))))
                 {:unloaded unloaded
                  :loaded   loaded})))))))))

(defmulti keep-methods
  (fn [tag]
    tag))

(defmethod keep-methods :default [tag]
  (throw
    (ex-info
      (str "Keeping " tag " forms is not implemented")
      {:tag tag})))
    
(defmethod keep-methods 'def [_]
  keep/keep-methods-defs)

(defmethod keep-methods 'defn [_]
  keep/keep-methods-defs)

(defmethod keep-methods 'defn- [_]
  keep/keep-methods-defs)

(defmethod keep-methods 'defonce [_]
  keep/keep-methods-defs)

(defmethod keep-methods 'deftype [_]
  keep/keep-methods-deftype)

(defmethod keep-methods 'defrecord [_]
  keep/keep-methods-defrecord)

(defmethod keep-methods 'defprotocol [_]
  keep/keep-methods-defprotocol)

;; Initialize with classpath-dirs to support “init-less” workflow
;; See https://github.com/tonsky/clj-reload/pull/4
;; and https://github.com/clojure-emacs/cider-nrepl/issues/849
;; jolt: JOLT_RELOAD_AUTO_INIT / jolt.reload.auto-init, and upstream's names.
(when (and
        (not= "false" (System/getenv "JOLT_RELOAD_AUTO_INIT"))
        (not= "false" (System/getenv "CLJ_RELOAD_AUTO_INIT"))
        (not= "false" (System/getProperty "jolt.reload.auto-init"))
        (not= "false" (System/getProperty "clj-reload.auto-init")))
  (init
    {:dirs (classpath-dirs)}))

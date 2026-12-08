;; jolt.reload behavior with no clj-reload counterpart: the source extensions
;; jolt resolves (.jolt ahead of .clj ahead of .cljc) and the class path jolt
;; reports, which carries jolt's own install roots.
(ns jolt.reload.jolt-test
  (:require
   [jolt.reload :as reload]
   [jolt.reload.test-util :as tu]
   [jolt.reload.util :as util]
   [clojure.java.io :as io]
   [clojure.test :refer [is deftest use-fixtures]]))

(defn wrap-test [f]
  (binding [tu/*dir* "fixtures/shadow_test"]
    (tu/reset '[shadow-ext shadow-cljc])
    (f)))

(use-fixtures :each wrap-test)

(defn- touch-file [path]
  (util/set-last-modified (io/file tu/*dir* path)
    (swap! @#'tu/*time #(max (+ % 1000) (+ (util/now) 1000)))))

;; require loads shadow_ext.jolt and shadow_cljc.clj; a reload has to load the
;; same files, once each, and never their shadowed siblings
(deftest shadowed-sibling-test
  (tu/init 'shadow-ext 'shadow-cljc)
  (is (= :jolt @(resolve 'shadow-ext/v)))
  (is (= :clj @(resolve 'shadow-cljc/v)))
  (is (= '#{shadow-ext shadow-cljc} (reload/find-namespaces)))
  (touch-file "shadow_ext.jolt")
  (touch-file "shadow_ext.clj")
  (touch-file "shadow_cljc.clj")
  (touch-file "shadow_cljc.cljc")
  (tu/reload)
  (is (= :jolt @(resolve 'shadow-ext/v)))
  (is (= :clj @(resolve 'shadow-cljc/v)))
  ;; each named once unloading and once loading
  (is (= {'shadow-ext 2 'shadow-cljc 2}
        (select-keys (frequencies (tu/trace)) '[shadow-ext shadow-cljc])))
  ;; a change to a shadowed file alone reloads nothing
  (touch-file "shadow_ext.clj")
  (tu/reload)
  (is (= [] (tu/trace))))

;; An edit right after a scan can carry an mtime at or before that scan's wall
;; clock (the kernel stamps from a coarse clock that runs behind it). It has to
;; reload all the same: a file is changed when its mtime is not the one it was
;; read at, whichever side of the last scan that falls.
(deftest edit-stamped-before-the-scan-test
  (tu/init 'shadow-ext)
  (let [f     (io/file tu/*dir* "shadow_ext.jolt")
        since (:since @@#'reload/*state)]
    (util/set-last-modified f (- since 500))
    (tu/reload)
    (is (= 2 (get (frequencies (tu/trace)) 'shadow-ext)))
    ;; ...and once: the mtime it was read at is now the one it has
    (tu/reload)
    (is (= [] (tu/trace)))))

(deftest shadowed-source-test
  (is (util/shadowed-source? (io/file tu/*dir* "shadow_ext.clj")))
  (is (not (util/shadowed-source? (io/file tu/*dir* "shadow_ext.jolt"))))
  (is (util/shadowed-source? (io/file tu/*dir* "shadow_cljc.cljc")))
  (is (not (util/shadowed-source? (io/file tu/*dir* "shadow_cljc.clj")))))

;; jolt's install roots are on the class path as relative paths the loader
;; resolves against jolt's home; resolved against the working directory they
;; would watch a directory that merely shares the name. The gate runs from a
;; scratch copy, so a stdlib/ made here is a project directory, not jolt's.
(deftest classpath-dirs-test
  (let [stdlib (io/file "stdlib")]
    (.mkdirs stdlib)
    (try
      (let [dirs (set (reload/classpath-dirs))]
        (is (some #(.endsWith ^String % "fixtures/shadow_test") dirs))
        (is (not-any? #(jolt.host/install-root? %) dirs))
        (is (not (contains? dirs "stdlib"))))
      (finally
        (.delete stdlib)))))

;; --- load on top, and the broken-file throw --------------------------------
;; jolt.reload as `jolt watch` drives it: every namespace never unloaded, so a
;; reload redefines the vars a running program already holds.
(defmacro ^:private in-watch-dir [& body]
  `(binding [tu/*dir* "fixtures/watch_test"]
     (tu/reset '[~'onto])
     ~@body))

(deftest no-unload-predicate-test
  (in-watch-dir
    (tu/init {:no-unload (constantly true)} 'onto)
    (let [v (resolve 'onto/f)]
      (is (= 1 (v)))
      (tu/with-changed 'onto "(ns onto)\n\n(defn f [] 2)\n"
        (tu/reload)
        (is (identical? v (resolve 'onto/f)) "loaded on top: the same var")
        (is (= 2 (v)))))))

;; Upstream threw nil here: it destructured {:keys [exception]} out of the
;; exception itself.
(deftest broken-file-throws-its-read-error-test
  (in-watch-dir
    (tu/init 'onto)
    (tu/with-changed 'onto "(ns onto)\n\n(defn f [] (inc)\n"
      (let [e (try (tu/reload) nil (catch Throwable e e))]
        (is (some? e))
        (is (re-find #"onto\.clj" (str (ex-message e))))))))

;; A namespace that is never unloaded and fails to load is loaded on top again
;; by the next reload; upstream queued it to unload and removed it.
(deftest failed-no-unload-ns-stays-test
  (in-watch-dir
    (tu/init {:no-unload (constantly true)} 'onto)
    (let [v (resolve 'onto/f)]
      (tu/with-changed 'onto "(ns onto)\n\n(defn f [] 3)\n(/ 1 0)\n"
        (is (thrown? Throwable (tu/reload)))
        (tu/with-changed 'onto "(ns onto)\n\n(defn f [] 4)\n"
          (tu/reload)
          (is (some? (find-ns 'onto)))
          (is (identical? v (resolve 'onto/f)))
          (is (= 4 (v))))))))

;; A namespace that is never unloaded (what jolt watch does to every one) still
;; keeps a ^:jolt.reload/keep def: upstream captured kept values only while
;; unloading, so a load on top evaluated the def again.
(deftest keep-in-no-unload-ns-test
  (in-watch-dir
    (tu/with-changed 'onto "(ns onto)\n\n^:jolt.reload/keep\n(def kept (atom 1))\n(def plain (atom 1))\n(defn f [] 1)\n"
      (tu/init {:no-unload (constantly true)} 'onto)
      (reset! @(resolve 'onto/kept) 2)
      (reset! @(resolve 'onto/plain) 2)
      (tu/with-changed 'onto "(ns onto)\n\n^:jolt.reload/keep\n(def kept (atom 1))\n(def plain (atom 1))\n(defn f [] 5)\n"
        (tu/reload)
        (is (= 5 ((resolve 'onto/f))))
        (is (= 2 @@(resolve 'onto/kept)) "kept")
        (is (= 1 @@(resolve 'onto/plain)) "evaluated again")))))

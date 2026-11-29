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

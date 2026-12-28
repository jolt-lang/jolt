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

(ns ^{:jolt.api/internal true} jolt.reload.util
  (:require
    [clojure.java.io :as io]
    [clojure.string :as str])
  (:import
    [clojure.lang LineNumberingPushbackReader]
    [java.io File StringReader]))

(def ^:dynamic *log-fn*
  println)

(defn log [& args]
  (when *log-fn*
    (apply *log-fn* args)))

(def reader-opts
  {:read-cond :allow
   :features  #{:clj}
   :eof       ::eof})

(def dummy-resolver
  (reify clojure.lang.LispReader$Resolver
    (currentNS [_]
      'user)
    (resolveClass [_ sym]
      sym)
    (resolveAlias [_ sym]
      (symbol (str ":" sym)))
    (resolveVar [_ sym]
      sym)))

(defn read-form [reader]
  (binding [*read-eval*       false
            *suppress-read*   true
            *reader-resolver* dummy-resolver]
    (read reader-opts reader)))

(defn throwable? [o]
  (instance? Throwable o))

(defn update! [m k f & args]
  (assoc! m k (apply f (m k) args)))

(def conjs
  (fnil conj #{}))

(def intos
  (fnil into #{}))

(defn assoc-some [m & kvs]
  (reduce
    (fn [m [k v]]
      (cond-> m
        (some? v) (assoc k v)))
    m
    (partition 2 kvs)))

(defn some-set [& vals]
  (not-empty
    (set (filter some? vals))))

(defn map-vals [m f]
  (when (some? m)
    (persistent!
      (reduce-kv
        #(assoc! %1 %2 (f %3))
        (transient (empty m))
        m))))

(defn deep-merge [& ms]
  (apply merge-with merge ms))

(defmacro for-map [& body]
  `(into {}
     (for ~@body)))

(defmacro for-set [& body]
  `(into #{}
     (for ~@body)))

(defn doeach [f xs]
  (doseq [x xs]
    (f x)))

(defn now []
  (System/currentTimeMillis))

(defn last-modified [^File f]
  (some-> f .lastModified))

(defn set-last-modified [^File f t]
  (some-> f (.setLastModified t)))

(defn file? [^File f]
  (some-> f .isFile))

(defn directory? [^File f]
  (some-> f .isDirectory))

(defn file-name [^File f]
  (some-> f .getName))

;; jolt: the extensions a namespace's source can carry, in the order require
;; picks among them (loader.ss ldr-source-exts): foo.jolt over foo.clj over
;; foo.cljc in the same directory.
(def source-exts
  [".jolt" ".clj" ".cljc"])

;; jolt: true when a sibling with an earlier extension exists, so require never
;; loads this file and a reload must not either.
(defn shadowed-source? [^File f]
  (let [n (.getName f)]
    (boolean
      (some (fn [[i ext]]
              (when (str/ends-with? n ext)
                (let [base (subs n 0 (- (count n) (count ext)))]
                  (some #(.isFile (io/file (.getParentFile f) (str base %)))
                    (take i source-exts)))))
        (map-indexed vector source-exts)))))

(defn file-path [^File f]
  (some-> f .getPath))

(defn file-delete [^File f]
  (some-> f .delete))

(defn file-reader ^LineNumberingPushbackReader [f]
  (LineNumberingPushbackReader.
    (io/reader (io/file f))))

(defn string-reader ^LineNumberingPushbackReader [^String s]
  (LineNumberingPushbackReader.
    (StringReader. s)))

;; jolt: Compiler/load is jolt.host/load-string, which binds *ns* for the load
;; the same way and takes the source path the load reports as *file*.
(defn ns-load-file [content ns ^File file]
  (let [[_ ext] (re-matches #".*\.([^.]+)" (.getName file))
        path    (-> ns str (str/replace #"\-" "_") (str/replace #"\." "/") (str "." ext))]
    (jolt.host/load-string content path)
    ;; jolt: mark it loaded the way a require would (see jolt.host/mark-loaded!)
    (when (find-ns ns)
      (jolt.host/mark-loaded! ns))))

;; jolt: a binary jolt build made is the uberjar case: its sources are compiled
;; in, and its source roots are the project's relative paths resolved against
;; whatever directory it runs in, so scanning them would read some other tree.
;; The build's launcher defines jolt-app-init! (build.ss), which nothing else
;; does, so a top-level probe for it answers "am I a built binary".
(defn built-binary? []
  (try (jolt.host/scheme-proc "jolt-app-init!") true
    (catch Exception _ false)))

;; jolt: there is no class loader chain to walk; the loader's source roots are
;; the class path (deps.edn :paths, then each dependency's). jolt's own install
;; roots are on it too, as relative paths the loader resolves against jolt's
;; home. They are not the program's sources: resolved against the working
;; directory they name some other tree (or, run from a jolt checkout, the
;; compiler itself, which a reload would then unload), so they are left out.
;; A built binary has no class path dirs, as an uberjar has none upstream.
(defn classpath-dirs []
  (if (built-binary?)
    []
    (->> (jolt.host/source-roots)
      (remove jolt.host/install-root?)
      (map io/as-file)
      (filter directory?)
      (distinct)
      (mapv file-path))))

(comment
  (classpath-dirs))
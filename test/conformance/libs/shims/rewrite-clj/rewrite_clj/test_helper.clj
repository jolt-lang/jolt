;; rewrite-clj.test-helper stand-in, for conformance runs only.
;;
;; rewrite-clj's parser_test (since upstream #484, 2026-09) wraps its file-leak
;; test in a macro that asks test-helper/jdk-major for the running JDK, and
;; jdk-major parses the java.version property. jolt leaves that property nil on
;; purpose (host-static-methods.ss): libraries read it to pick JVM-only paths.
;; So Integer/parseInt of nil threw while parser_test compiled, and the whole
;; namespace was a load-fail.
;;
;; This copy answers jdk-major from Runtime/version, the Java version jolt does
;; model (21). os and with-test-file do what the upstream helper's do. A shim
;; rather than an edit: the library under test is unmodified.
(ns rewrite-clj.test-helper
  (:require [clojure.string :as str])
  (:import [java.io File]))

(defmacro with-test-file
  "Binds a fresh temp file for body, then deletes it with a delete that throws
  on failure, since the delete is part of what the caller verifies."
  [[temp-file-sym {:keys [prefix suffix]}] & body]
  `(let [~temp-file-sym (File/createTempFile (or ~prefix "rewrite-clj-test") ~suffix)]
     (try
       ~@body
       (finally
         (java.nio.file.Files/delete (.toPath ~temp-file-sym))))))

(defn os []
  (let [os-name (str/lower-case (System/getProperty "os.name"))]
    (condp re-find os-name
      #"win" :win
      #"mac" :mac
      #"(nix|nux|aix)" :linux
      #"sunos" :solaris
      :unknown)))

(defn jdk-major [] (.feature (Runtime/version)))

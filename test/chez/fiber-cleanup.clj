;; test/chez/fiber-cleanup.clj — a fiber that leaves its carrier inside a host
;; operation finds that operation's file, buffer or stream as it left it.
;;
;; A park unwinds the fiber's dynamic-winds, and a time slice that ends is a park.
;; A cleanup whose before-thunk is not jolt-finally-in (values.ss) runs then, under
;; a body that has yet to finish: a copy to a stream that waits on a channel failed
;; with "not permitted on closed port", and decoding a long string in a charset
;; iconv handles freed the buffers mid-decode and aborted the process.
;;
;; Run: jolt run test/chez/fiber-cleanup.clj  (wired into smoke.sh)

(ns fiber-cleanup
  (:require [clojure.core.async :as a] [clojure.java.io :as io])
  (:import [java.nio.file CopyOption Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.zip ZipEntry ZipOutputStream]))

;; slices short enough that several end inside each operation below; read when the
;; pool starts
(alter-var-root #'a/*fiber-preempt-ticks* (constantly 1000))

(def failures (atom 0))
(defn on-fibers
  "What n fibers running f at once answer, a throw as its message."
  [n f]
  (mapv a/<!! (doall (repeatedly n #(a/go (try (f) (catch Throwable e (str e))))))))
(defn check [label expected actual]
  (when (not= expected actual)
    (swap! failures inc)
    (println "FAIL:" label "expected" (pr-str expected) "got" (pr-str actual))))

(def dir (Files/createTempDirectory "fiber-cleanup" (make-array FileAttribute 0)))
(def in-file (io/file (str dir) "in"))
(def zip-file (io/file (str dir) "a.zip"))
(def size 40000)
(spit in-file (apply str (repeat size "x")))

(defn slow-sink [n]
  (proxy [java.io.OutputStream] []
    (write ([b] nil) ([b off len] (a/<!! (a/timeout 1)) (swap! n + len)))))
(defn slow-source []
  (let [left (atom size)]
    (proxy [java.io.InputStream] []
      (read ([] -1) ([b] -1)
        ([b off len]
         (a/<!! (a/timeout 1))
         (let [n (min len 1000 @left)]
           (if (zero? n) -1 (do (swap! left - n) n))))))))

(check "io/copy from a file to a stream that parks" [size]
       (on-fibers 1 #(let [n (atom 0)] (io/copy in-file (slow-sink n)) @n)))
(check "Files/copy from a path to a stream that parks" [size]
       (on-fibers 1 #(let [n (atom 0)] (Files/copy (.toPath in-file) (slow-sink n)) @n)))
(check "Files/copy from a stream that parks to a path" [size]
       (on-fibers 1 #(Files/copy (slow-source) (.resolve dir "out") (make-array CopyOption 0))))

(def text (apply str (repeat 20000 "abcdéfghij")))
(def latin2 (.getBytes ^String text "ISO-8859-2"))
(check "decoding through iconv across time slices" [true true true true]
       (on-fibers 4 #(= text (String. ^bytes latin2 "ISO-8859-2"))))
(with-open [z (ZipOutputStream. (io/output-stream zip-file))]
  (.putNextEntry z (ZipEntry. "a.txt"))
  (.write z (.getBytes ^String text "UTF-8"))
  (.closeEntry z))
(check "inflating a zip entry across time slices" [true true true true]
       (on-fibers 4 #(= text (slurp (str "jar:file:" zip-file "!/a.txt")))))

(doseq [f (.listFiles (io/file (str dir)))] (.delete f))
(Files/delete dir)
(println (if (zero? @failures) "FIBER-CLEANUP OK" "FIBER-CLEANUP FAILED"))
(System/exit (if (zero? @failures) 0 1))

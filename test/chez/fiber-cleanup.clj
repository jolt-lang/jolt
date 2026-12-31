;; test/chez/fiber-cleanup.clj — a fiber that leaves its carrier inside a host
;; operation finds that operation's file, buffer or stream as it left it.
;;
;; A park unwinds the fiber's dynamic-winds, and a time slice that ends is a park.
;; A cleanup whose before-thunk is not jolt-finally-in (values.ss) runs then, under
;; a body that has yet to finish: a copy to a stream that waits on a channel failed
;; with "not permitted on closed port", and decoding a long string in a charset
;; iconv handles freed the buffers mid-decode and aborted the process.
;;
;; And one that is killed or interrupted inside an operation that makes something
;; outside the program, a child process with its pipes, leaves nothing of it behind.
;;
;; Run: jolt run test/chez/fiber-cleanup.clj  (wired into smoke.sh)

(ns fiber-cleanup
  (:require [clojure.core.async :as a] [clojure.java.io :as io] [jolt.fibers :as fibers])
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

(defn open-fds [] (count (.list (io/file "/dev/fd"))))
(defn kill-soon!
  "Kills the fiber f some microseconds from now, another number of them for each i."
  [i f]
  (Thread/sleep 0 (int (* 10000 (mod (* i 37) 100))))
  (fibers/kill! f (Exception. "stop"))
  (try (fibers/join f 10000 :stuck) (catch Throwable _)))
(defn killed-in-read
  "Whether a stream was closed whose reader, the function f of it, was killed as it
  waited for the stream."
  [f]
  (let [reading (promise) closed (atom false)
        in (proxy [java.io.InputStream] []
             (read ([] -1) ([b] -1) ([b off len] (deliver reading true) (a/<!! (a/chan)) -1))
             (close [] (reset! closed true)))
        fiber (fibers/spawn #(f in))]
    (deref reading 10000 nil)
    (kill-soon! 0 fiber)
    @closed))
(check "a slurp that is killed closes its stream" [true true]
       [(killed-in-read slurp) (killed-in-read #(slurp % :encoding "ISO-8859-1"))])
(spit in-file (apply str (repeat 2000000 "x")))
(doseq [encoding ["ISO-8859-1" "Shift_JIS"]]
  ;; a kill between the open and the read is the collector's to clean up after
  (check (str "a slurp from " encoding " that is killed closes its file") true
         (let [before (open-fds)]
           (dotimes [i 60] (kill-soon! i (fibers/spawn #(slurp in-file :encoding encoding))))
           (< (- (open-fds) before) 10))))

(doseq [f (.listFiles (io/file (str dir)))] (.delete f))
(Files/delete dir)

(defn child [& cmd] (.start (ProcessBuilder. (vec cmd))))
(defn zombies
  "How many of this process's children have ended and wait for it to say so."
  []
  (let [me (str (.pid (java.lang.ProcessHandle/current)))]
    (->> (slurp (.getInputStream (child "ps" "-axo" "ppid=,stat=")))
         (re-seq #"(\d+)\s+(\S+)")
         (filter (fn [[_ parent stat]] (and (= parent me) (.startsWith ^String stat "Z"))))
         count)))
(defn run-child []
  (let [p (child "true")]
    (try (.waitFor p)
         (finally (.close (.getOutputStream p)) (.close (.getInputStream p)) (.close (.getErrorStream p))))))
(defn left-behind
  "The descriptors and the zombies that n fibers leave, each stopped somewhere on its
  way through a run-child. A pipe that nobody closed is given back by a collection and
  the next start."
  [n stop!]
  (run-child)
  (let [before (open-fds)]
    (dotimes [i n]
      (let [f (fibers/spawn run-child)]
        (Thread/sleep 0 (int (* 10000 (mod (* i 37) 100))))
        (when (even? i) (Thread/sleep (long (mod i 5))))
        (stop! f (Exception. "stop"))
        (try (fibers/join f 10000 :stuck) (catch Throwable _))))
    (loop [tries 0]
      (System/gc)
      (run-child)
      (let [left {:descriptors (max 0 (- (open-fds) before 4)) :zombies (zombies)}]
        (if (or (= left {:descriptors 0 :zombies 0}) (= tries 100))
          left
          (do (Thread/sleep 20) (recur (inc tries))))))))
(check "a fiber killed while it runs a process leaves no pipe and no zombie"
       {:descriptors 0 :zombies 0} (left-behind 200 fibers/kill!))
(check "a fiber interrupted while it runs a process leaves no pipe and no zombie"
       {:descriptors 0 :zombies 0} (left-behind 200 fibers/interrupt!))
(println (if (zero? @failures) "FIBER-CLEANUP OK" "FIBER-CLEANUP FAILED"))
(System/exit (if (zero? @failures) 0 1))

;; FileChannel.map on the host it runs on: unit.edn's nio-filechannel map rows
;; as a script, so windows-static runs them against jolt.exe, where the mapping is
;; CreateFileMappingW and MapViewOfFile rather than mmap(2):
;;
;;   target/release/jolt.exe test/chez/filechannel-map-smoke.clj
;;
;; Expected values are the JDK's (recorded on JDK 20 with Clojure 1.12). Windows
;; refuses to delete a file a live mapping still covers, as it does on the JDK,
;; so the cleanup collects first and does not insist. Prints one line per check
;; and exits 1 if any failed.
(ns filechannel-map-smoke
  (:import [java.nio.channels FileChannel FileChannel$MapMode]
           [java.nio.file Files OpenOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute]))

(def windows? (.startsWith (System/getProperty "os.name") "Windows"))
(def failures (atom 0))
(defn check [label got want]
  (if (= got want)
    (println "ok  " label)
    (do (swap! failures inc)
        (println "FAIL" label)
        (println "     got: " (pr-str got))
        (println "     want:" (pr-str want)))))

(def RO FileChannel$MapMode/READ_ONLY)
(def RW FileChannel$MapMode/READ_WRITE)
(def PV FileChannel$MapMode/PRIVATE)
(def R StandardOpenOption/READ)
(def W StandardOpenOption/WRITE)
(def ^:dynamic *path* nil)
(defn open [& os] (FileChannel/open *path* (into-array OpenOption os)))
(defn err [f] (try (f) (catch Throwable e [(.getSimpleName (class e)) (.getMessage e)])))
(defn bytes-of [b n] (String. (let [a (byte-array n)] (.get b a) a)))
(defn with-file [f]
  (let [d (Files/createTempDirectory "jmap" (into-array FileAttribute []))
        p (.resolve d "f")]
    (Files/write p (.getBytes "hello mapped world") (into-array OpenOption []))
    (let [r (binding [*path* p] (f p))]
      (System/gc)
      (try (Files/delete p) (Files/delete d) (catch Exception _ nil))
      r)))

(check "map: READ_ONLY reads the file, READ_WRITE writes it, PRIVATE writes only its own copy"
  (with-file (fn [p]
    [(mapv str [RO RW PV]) (with-open [c (open R)] (let [b (.map c RO 6 6)] [(.getName (class b)) (instance? java.nio.MappedByteBuffer b) (.isReadOnly b) (bytes-of b 6) (.position c) (err (fn [] (.put b 0 (byte 65))))])) (with-open [c (open R W)] (let [b (.map c RW 0 5)] (.put b 0 (byte 72)) (.force b) (.isReadOnly b))) (with-open [c (open R W)] (let [b (.map c PV 0 5)] (.put b 0 (byte 106)) [(char (.get b 0)) (.isReadOnly (.map c RO 0 1))])) (String. (java.nio.file.Files/readAllBytes p)) (with-open [c (open R)] (bytes-of (.map c RO 1 4) 4)) (with-open [c (open R W)] (.write c (java.nio.ByteBuffer/wrap (.getBytes "ZZ")) 0) (bytes-of (.map c RO 0 2) 2))]))
  '[["READ_ONLY" "READ_WRITE" "PRIVATE"] ["java.nio.DirectByteBufferR" true true "mapped" 0 ["ReadOnlyBufferException" nil]] false [\j true] "Hello mapped world" "ello" "ZZ"])

(check "map extends a short file through a writable channel, and checks size, open, arguments and mode in the JDK's order"
  (with-file (fn [p]
    [(with-open [c (open R W)] (let [b (.map c RW 16 8)] (.put b 7 (byte 33)) (.capacity b))) (java.nio.file.Files/size p) (err (fn [] (with-open [c (open R)] (.map c RO 0 100)))) (err (fn [] (with-open [c (open R)] (.map c RW 0 1)))) (err (fn [] (with-open [c (open R)] (.map c PV 0 1)))) (err (fn [] (with-open [c (open W)] (.map c RO 0 1)))) (err (fn [] (with-open [c (open R)] (.map c RO -1 1)))) (err (fn [] (with-open [c (open R)] (.map c RO 0 -1)))) (err (fn [] (with-open [c (open R)] (.map c RO 0 3000000000)))) (err (fn [] (let [c (open R)] (.close c) (.map c RO 0 1)))) (err (fn [] (let [c (open R)] (.close c) (.map c RO 0 3000000000)))) (err (fn [] (with-open [c (open R)] (.map c nil 0 1))))]))
  '[8 24 ["IOException" "Channel not open for writing - cannot extend file to required size"] ["NonWritableChannelException" nil] ["NonWritableChannelException" nil] ["NonReadableChannelException" nil] ["IllegalArgumentException" "Negative position"] ["IllegalArgumentException" "Negative size"] ["IllegalArgumentException" "Size exceeds Integer.MAX_VALUE"] ["ClosedChannelException" nil] ["IllegalArgumentException" "Size exceeds Integer.MAX_VALUE"] ["NullPointerException" "Mode is null"]])

(check "a mapped buffer's force, load and isLoaded, on an empty mapping, a slice that outlives its channel and a direct buffer that maps nothing"
  (with-file (fn [p]
    [(with-open [c (open R)] (let [b (.map c RO 3 0)] [(.capacity b) (.isReadOnly b) (.isLoaded b) (identical? b (.load b)) (identical? b (.force b))])) (let [s (with-open [c (open R)] (.slice (.map c RO 0 5) 1 3))] (System/gc) (bytes-of s 3)) (with-open [c (open R)] (let [b (.map c RO 0 5)] (.load b) (.isLoaded b))) (with-open [c (open R W)] (let [b (.map c RW 0 5)] [(identical? b (.force b 1 2)) (err (fn [] (.force b 4 5)))])) (let [b (java.nio.ByteBuffer/allocateDirect 4)] [(instance? java.nio.MappedByteBuffer b) (.isLoaded b) (identical? b (.force b))])]))
  ;; the JDK's Windows isLoaded0 has no residency query and answers false
  [[0 true true true true] "ell" (not windows?) [true ["IndexOutOfBoundsException" "Range [4, 4 + 5) out of bounds for length 5"]] [true true true]])

(check "a mapping no buffer holds any more is unmapped: 100000 maps stay under Linux's 65530-mapping limit"
  (with-file (fn [p]
    (with-open [c (open R)] (loop [i 0 s 0] (if (= i 100000) s (recur (inc i) (+ s (.get (.map c RO 1 1) 0))))))))
  '10100000)

(when (pos? @failures) (System/exit 1))

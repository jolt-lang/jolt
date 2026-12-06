;; The zip filesystem writing an archive back on the host it runs on, so
;; windows-static runs it against jolt.exe, where the write-back replaces the
;; archive through MoveFileExW rather than rename(2):
;;
;;   target/release/jolt.exe test/chez/zipfs-smoke.clj
;;
;; Expected values are the JDK's (recorded on JDK 20 with Clojure 1.12). Prints
;; one line per check and exits 1 if any failed.
(ns zipfs-smoke
  (:import [java.nio.file Files FileSystems OpenOption Path]
           [java.nio.file.attribute FileAttribute]
           [java.util.zip ZipEntry ZipOutputStream]))

(def failures (atom 0))
(defn check [label got want]
  (if (= got want)
    (println "ok  " label)
    (do (swap! failures inc)
        (println "FAIL" label)
        (println "     got: " (pr-str got))
        (println "     want:" (pr-str want)))))

(def dir (Files/createTempDirectory "jzipfs" (into-array FileAttribute [])))
(def zip (.resolve dir "a.zip"))
(with-open [out (ZipOutputStream. (java.io.FileOutputStream. (str zip)))]
  (doseq [[n s] [["a.txt" "hello"] ["d/b.txt" "inner"]]]
    (.putNextEntry out (ZipEntry. ^String n))
    (.write out (.getBytes ^String s))
    (.closeEntry out)))

(defn zpath [fs s] (.getPath fs s (into-array String [])))
(defn names [fs s] (sort (map str (iterator-seq (.iterator (Files/newDirectoryStream (zpath fs s)))))))
(defn text [fs s] (String. (Files/readAllBytes (zpath fs s))))

(check "a changed archive is written back over the original on close"
  (do (with-open [fs (FileSystems/newFileSystem ^Path zip)]
        (Files/write (zpath fs "/c.txt") (.getBytes "added") (into-array OpenOption []))
        (Files/delete (zpath fs "/a.txt")))
      (with-open [fs (FileSystems/newFileSystem ^Path zip)]
        [(names fs "/") (text fs "/c.txt") (text fs "/d/b.txt")]))
  ['("/c.txt" "/d") "added" "inner"])

(check "a jar: URI filesystem writes back too, and a second write replaces the first"
  (let [uri (java.net.URI/create (str "jar:" (.toUri zip)))]
    (with-open [fs (FileSystems/newFileSystem uri {})]
      (Files/write (zpath fs "/c.txt") (.getBytes "again") (into-array OpenOption [])))
    (with-open [fs (FileSystems/newFileSystem uri {})]
      [(names fs "/") (text fs "/c.txt")]))
  ['("/c.txt" "/d") "again"])

(check "no temporary file is left beside the archive"
  (map #(str (.getFileName %)) (iterator-seq (.iterator (Files/newDirectoryStream dir))))
  ["a.zip"])

(Files/delete zip)
(Files/delete dir)
(when (pos? @failures) (System/exit 1))

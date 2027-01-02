;; The runtime's own calls of variadic C functions. Apple arm64 reads the variadic
;; arguments from the stack, so a call bound with a fixed arity goes wrong there and
;; nowhere else, often with a result that says it worked.
(import '[java.nio.file Files OpenOption Path StandardOpenOption]
        '[java.nio.file.attribute FileAttribute]
        '[java.nio.channels FileChannel])

(def failed (atom 0))
(defn check [what got want]
  (when-not (= got want)
    (swap! failed inc)
    (println "FAIL:" what "=>" (pr-str got) "want" (pr-str want))))

(def dir (Files/createTempDirectory "host-variadic" (make-array FileAttribute 0)))
(defn at ^Path [n] (.resolve ^Path dir ^String n))
(defn perms [p] (set (map str (Files/getPosixFilePermissions p (make-array java.nio.file.LinkOption 0)))))
(defn sh [& cmd] (.waitFor (.start (ProcessBuilder. ^java.util.List (vec cmd)))))

(try
  ;; ioctl(FIONREAD): what a pipe holds. The child waits for its stdin to end.
  (let [p (.start (ProcessBuilder. ^java.util.List ["sh" "-c" "printf hello; read x"]))]
    (try
      (with-open [in (.getInputStream p)
                  out (.getOutputStream p)]
        (loop [tries 0]
          (when (and (zero? (.available in)) (< tries 200))
            (Thread/sleep 20)
            (recur (inc tries))))
        (check "available() counts what a pipe holds" (.available in) 5)
        (.close out))
      (.waitFor p)
      (finally
        (when (.isAlive p)
          (.destroyForcibly p)
          (.waitFor p)))))

  ;; open(path, flags, mode): a new file's permissions. touch asks for 0666 too, so the
  ;; umask is the same for both.
  (sh "touch" (str (at "touched")))
  (let [want (perms (at "touched"))]
    (.close (FileChannel/open (at "channel") (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/WRITE])))
    (check "a file a channel creates has the usual permissions" (perms (at "channel")) want)
    (.waitFor (.start (.redirectOutput (ProcessBuilder. ^java.util.List ["echo" "x"]) (.toFile (at "redirect")))))
    (check "...and so does one a process's output goes to" (perms (at "redirect")) want))
  (check "a temp file is its owner's alone"
         (perms (Files/createTempFile dir "t" ".tmp" (make-array FileAttribute 0)))
         #{"OWNER_READ" "OWNER_WRITE"})

  ;; fcntl(fd, F_SETLK, lock)
  (with-open [ch (FileChannel/open (at "touched") (into-array OpenOption [StandardOpenOption/WRITE]))]
    (check "a file lock is granted"
           (try
             (if-let [lk (.tryLock ch)]
               (try (.isValid lk) (finally (.release lk)))
               :nil-lock)
             (catch java.io.IOException e (.getMessage e)))
           true))
  (finally
    (sh "rm" "-rf" (str dir))))
(if (zero? @failed)
  (println "HOST-VARIADIC-TEST OK")
  (do (println "HOST-VARIADIC-TEST:" @failed "failed") (System/exit 1)))

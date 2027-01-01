;; End-to-end checks for the Windows parity reports #1108, #1109, #1117, #1118
;; and #1119: each is the issue's own repro, asserted the way the JVM answers.
;; Runs on any host (the child program and the drive spelling follow os.name),
;; but it exists for the ones a POSIX runner cannot see:
;;
;;   tools/wine/run.sh jolt-nt test/chez/win-parity-smoke.clj  # under Wine
;;   make winparity                                             # this host
;;
;; Exits 1 on any failure.
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.java.io :as io]
         '[clojure.java.shell :as sh]
         '[clojure.string :as str])

(def windows? (str/starts-with? (System/getProperty "os.name") "Windows"))

;; ONE carrier for the fiber rows below: a fiber that blocked its carrier on a
;; socket instead of parking would then stop every other fiber, which is what
;; they assert does not happen. Set before anything spawns.
(require 'jolt.fibers)
(jolt.fibers/set-carrier-count! 1)
(def fails (atom 0))
(def total (atom 0))

(defmacro check [label expr want]
  `(let [got# (try ~expr (catch Throwable e# [:threw (str e#)]))]
     (swap! total inc)
     (if (= got# ~want)
       (println "ok  " ~label)
       (do (swap! fails inc)
           (println "FAIL" ~label "\n     got: " (pr-str got#) "\n     want:" (pr-str ~want))))))

(def root (str (fs/create-temp-dir {:prefix "jolt-parity"})))
(defn under [& parts] (str/join "/" (cons root parts)))
(defn gone? [f] (not (fs/exists? f)))

;; --- #1108: every subprocess spawn --------------------------------------------
(def echo-argv (if windows? ["cmd" "/c" "echo" "hi"] ["sh" "-c" "echo hi"]))

;; FIRST, before anything else here spawns: the kernel32 entry points behind a
;; spawn are resolved on first use, and that lookup marked itself done before it
;; had an answer, so threads starting their first child together read #f and
;; failed with "no Windows spawn path" (#1331). Only a process's first spawns can
;; show it, which is why this row comes ahead of the others.
(check "#1331 concurrent first spawns all start"
       (let [n 8
             go (promise)
             ts (mapv (fn [_]
                        (future
                          @go
                          (try
                            (let [pr (.start (ProcessBuilder. echo-argv))]
                              (slurp (.getInputStream pr))
                              (.waitFor pr))
                            (catch Throwable e (str e)))))
                      (range n))]
         (deliver go true)
         (mapv deref ts))
       (vec (repeat 8 0)))

(check "#1108 ProcessBuilder reads the child's stdout"
       (let [pr (.start (ProcessBuilder. echo-argv))
             out (str/trim (slurp (.getInputStream pr)))]
         [out (.waitFor pr)])
       ["hi" 0])
(check "#1108 babashka.process/shell"
       (-> (apply p/shell {:out :string :err :string} echo-argv) :out str/trim)
       "hi")
(check "#1108 clojure.java.shell/sh, nonzero exit"
       (let [r (apply sh/sh (if windows? ["cmd" "/c" "exit 3"] ["sh" "-c" "exit 3"]))] (:exit r))
       3)
(check "#1108 an argument with a space arrives whole"
       (let [r (apply sh/sh (if windows?
                              ["cmd" "/c" "echo" "a b"]
                              ["sh" "-c" "printf '%s' \"$1\"" "sh" "a b"]))]
         (str/trim (:out r)))
       (if windows? "\"a b\"" "a b"))

;; --- a child's standard streams redirected to and from files --------------------
;; Each kind of redirect opens its file through CreateFileW. From v0.8.36 none
;; could, on Windows alone, and the first a user met was git's: resolving a
;; :git/tag dependency runs it with a redirected stdin and stderr.
(let [d    (under "redirect")
      f    (fn [n] (io/file d n))
      sh   (fn [win posix] (if windows? ["cmd" "/c" win] ["sh" "-c" posix]))
      run  (fn [argv redirect]
             (let [pb (ProcessBuilder. ^java.util.List argv)]
               (redirect pb)
               (let [p (.start pb), out (slurp (.getInputStream p))]
                 [(.waitFor p) (str/trim out)])))
      text (fn [n] (mapv str/trim (str/split-lines (slurp (f n)))))]
  (fs/create-dirs d)
  (check "redirectOutput to a file"
         [(run echo-argv #(.redirectOutput % (f "out"))) (text "out")] [[0 ""] ["hi"]])
  (check "redirectOutput to a file replaces what it held"
         [(run echo-argv #(.redirectOutput % (f "out"))) (text "out")] [[0 ""] ["hi"]])
  (check "redirectOutput appending"
         [(run echo-argv #(.redirectOutput % (java.lang.ProcessBuilder$Redirect/appendTo (f "out")))) (text "out")]
         [[0 ""] ["hi" "hi"]])
  (check "redirectError to a file"
         [(run (sh "echo oops 1>&2" "echo oops 1>&2") #(.redirectError % (f "err"))) (text "err")]
         [[0 ""] ["oops"]])
  (spit (f "in") "from a file\n")
  (check "redirectInput from a file"
         (run (sh "findstr file" "grep file") #(.redirectInput % (f "in"))) [0 "from a file"])
  (check "redirectOutput to DISCARD"
         (run echo-argv #(.redirectOutput % java.lang.ProcessBuilder$Redirect/DISCARD)) [0 ""])
  (check "the redirected files delete" (do (fs/delete-tree d) (gone? d)) true))
(require 'jolt.deps.io 'jolt.deps.git)
(check "the dependency resolver runs a program"
       (select-keys ((resolve 'jolt.deps.io/sh-out*) echo-argv) [:exit :out]) {:exit 0 :out "hi"})
;; what `jolt nrepl-server` does first in a project with a :git/tag dependency
(let [repo (under "tagged")
      git  (fn [& args] (:exit (apply sh/sh "git" "-C" repo "-c" "user.name=t" "-c" "user.email=t@example.com" args)))]
  (fs/create-dirs repo)
  (check "a git repository with a tag"
         (mapv #(apply git %) [["init" "-q"] ["commit" "-q" "--allow-empty" "-m" "one"] ["tag" "v1"]]) [0 0 0])
  (check "a :git/tag is listed"
         (boolean (re-find #"refs/tags/v1" ((resolve 'jolt.deps.git/ls-remote-tag) repo "v1"))) true)
  ;; git makes its object files read-only, which Windows will not delete as is
  (check "the repository deletes" (do (fs/delete-tree repo {:force true}) (gone? repo)) true))

;; --- #1109: PushbackReader.close closes the wrapped reader ---------------------
(let [f (under "close-only.clj")]
  (spit f "(ns dep)")
  (with-open [r (java.io.PushbackReader. (io/reader f))])
  (fs/delete f)
  (check "#1109 with-open PushbackReader releases the file" (gone? f) true))

;; --- #1117: ...and still after clojure.core/read -------------------------------
(let [f (under "read-then-close.clj")]
  (spit f "(ns dep)")
  (check "#1117 read over a PushbackReader(FileReader)"
         (with-open [r (java.io.PushbackReader. (java.io.FileReader. f))] (read r false nil))
         '(ns dep))
  (fs/delete f)
  (check "#1117 ...and the file is released on close" (gone? f) true))
(let [f (under "read-io-reader.clj")]
  (spit f "(ns dep)")
  (with-open [r (java.io.PushbackReader. (io/reader f))] (read r false nil))
  (fs/delete f)
  (check "#1117 read over a PushbackReader(io/reader) releases the file" (gone? f) true))

;; --- #1118: file: URLs -----------------------------------------------------------
(let [d (under "has space")
      f (str d "/x.txt")
      abs (str (fs/absolutize f))
      slashed (str/replace abs "\\" "/")
      url-path (if windows? (str "/" slashed) slashed)]
  (fs/create-dirs d)
  (spit f "payload")
  (check "#1118 File.toURI is the JDK's spelling"
         (str (.toURI (io/file abs)))
         (str "file:" (str/replace url-path " " "%20")))
  (check "#1118 toURI -> toURL round trip opens"
         (with-open [is (io/input-stream (.toURL (.toURI (io/file abs))))] (slurp is))
         "payload")
  (check "#1118 io/as-url opens" (slurp (io/as-url (io/file abs))) "payload")
  (check "#1118 file:/… opens" (slurp (java.net.URL. (str "file:" url-path))) "payload")
  (check "#1118 file:///… opens" (slurp (java.net.URL. (str "file://" url-path))) "payload")
  (check "#1118 a file: string opens" (slurp (str "file:" url-path)) "payload")
  ;; the same FILE: its spelling may differ from abs's, whose separators are
  ;; whatever TEMP held (the #1110 rendering question), so ask canonically
  (check "#1118 io/as-file of the URL is the file"
         (.getCanonicalPath (io/as-file (.toURL (.toURI (io/file abs)))))
         (.getCanonicalPath (io/file abs))))
(let [jar (under "has space" "r.jar")
      jar-path (str/replace (str (fs/absolutize jar)) "\\" "/")]
  (with-open [zo (java.util.zip.ZipOutputStream. (io/output-stream jar))]
    (.putNextEntry zo (java.util.zip.ZipEntry. "data.txt"))
    (.write zo (.getBytes "in-jar"))
    (.closeEntry zo))
  (check "#1118 jar:file: over toURI opens"
         (slurp (java.net.URL. (str "jar:" (.toURI (io/file jar-path)) "!/data.txt")))
         "in-jar"))

;; --- #1203: jolt.loader opens a file: resource hit -------------------------------
;; The loader stripped "file:" with (subs url 5), so the drive form a resource
;; URL has on Windows, file:/C:/…, became /C:/… and could not be opened; on every
;; platform a %hh escape or a localhost authority was left in the path. A hit's
;; URL is the JDK's spelling: absolute, the drive behind a "/", escaped.
(require '[jolt.loader :as jl])
(let [d (under "res dir")
      f (str d "/r.txt")
      abs (str (fs/absolutize f))
      uri (str (.toURI (io/file abs)))
      slashed (str/replace abs "\\" "/")
      url-path (if windows? (str "/" slashed) slashed)
      located (fn [url] (jl/->loader (fn [req] (when (= :resource (:kind req))
                                                 {:kind :resource :url url}))))]
  (fs/create-dirs d)
  (spit f "resource")
  (doseq [[label url] [["an escaped file: URI" uri]
                       ["a localhost authority" (str "file://localhost" url-path)]
                       ["an empty authority" (str "file://" url-path)]
                       ["the unescaped spelling" (str "file:" url-path)]]]
    (let [l (located url)
          hit (first (jl/find l {:kind :resource :name "r.txt"}))]
      (check (str "#1203 open-hit: " label) (slurp (jl/open-hit l hit)) "resource")
      (check (str "#1203 getResource: " label)
             (slurp (.getResource (jl/as-classloader l) "r.txt")) "resource")))
  (let [l (jl/classpath [d])
        hit (first (jl/find l {:kind :resource :name "r.txt"}))]
    (check "#1203 a classpath root's hit is the JDK's URL" (:url hit) uri)
    (check "#1203 ...and opens" (slurp (jl/open-hit l hit)) "resource")
    (check "#1203 ...and getResource answers the same URL"
           (str (.getResource (jl/as-classloader l) "r.txt")) uri)))

;; --- #1208: Socket half-close -----------------------------------------------------
;; Winsock's shutdown takes SD_SEND / SD_RECEIVE, and a proxy that closed without
;; half-closing first got a reset on Windows where Linux closed gracefully. The
;; exchange a proxy pumps: the client sends and half-closes, the server reads to
;; EOF and answers, the client reads the answer, and each side's state is named.
(defn- read-all [in]
  (loop [acc []]
    (let [b (.read in)]
      (if (neg? b) (String. (byte-array acc) "UTF-8") (recur (conj acc b))))))
(let [ss (java.net.ServerSocket. 0 50 (java.net.InetAddress/getLoopbackAddress))
      c (java.net.Socket. "127.0.0.1" (.getLocalPort ss))
      s (.accept ss)
      cin (.getInputStream c)
      cout (.getOutputStream c)
      msg (fn [f] (try (f) :ok (catch java.net.SocketException e (.getMessage e))))]
  (try
    (.write cout (.getBytes "req" "UTF-8"))
    (.shutdownOutput c)
    (let [req (read-all (.getInputStream s))]
      (.write (.getOutputStream s) (.getBytes (str "echo:" req) "UTF-8"))
      (.shutdownOutput s)
      (check "#1208 shutdownOutput: the peer reads to EOF and answers"
             [req (read-all cin) (.isOutputShutdown c) (.isInputShutdown c) (.isClosed c)]
             ["req" "echo:req" true false false]))
    (check "#1208 a write after shutdownOutput throws" (msg #(.write cout 1)) "Broken pipe")
    (check "#1208 shutdownOutput twice" (msg #(.shutdownOutput c)) "Socket output is already shutdown")
    (.shutdownInput c)
    (check "#1208 shutdownInput reads EOF"
           [(.isInputShutdown c) (.read cin) (msg #(.getInputStream c))]
           [true -1 "Socket input is shutdown"])
    (finally (.close s) (.close c) (.close ss))))

;; --- sockets wait on jolt.io-poller everywhere --------------------------------------
;; Windows sockets were blocking, for want of a readiness poller there: a fiber
;; reading one held its carrier, and SO_TIMEOUT and the connect timeout were
;; stored but never enforced. The WSAPoll backend makes them what they are on
;; POSIX.
(defn- pair []
  (let [ss (java.net.ServerSocket. 0 50 (java.net.InetAddress/getLoopbackAddress))
        c (java.net.Socket. "127.0.0.1" (.getLocalPort ss))
        s (.accept ss)]
    [ss c s]))

(let [[ss c s] (pair)]
  (try
    (.setSoTimeout s 300)
    ;; On nanoTime, the clock the poller's deadlines are on, so the timeout is
    ;; never early (exact lower bound). The cap only catches one that fires far
    ;; too late; a reading past it is taken again before it counts, so one late
    ;; wakeup on a loaded machine (or under Wine) does not fail the row.
    (let [timed-read (fn []
                       (let [t0 (System/nanoTime)
                             r (try (.read (.getInputStream s)) :no-timeout
                                    (catch java.net.SocketTimeoutException e (.getMessage e)))]
                         [r (/ (- (System/nanoTime) t0) 1000000)]))
          [r dt] (timed-read)
          on-time? (fn [[r dt]] (and (= r "Read timed out") (<= 300 dt 5000)))]
      (check "SO_TIMEOUT: a read with no data times out"
             [r (>= dt 300) (or (<= dt 5000) (on-time? (timed-read)))]
             ["Read timed out" true true]))
    (.write (.getOutputStream c) 65)
    (check "SO_TIMEOUT: the socket still reads after a timeout"
           (.read (.getInputStream s)) 65)
    (finally (.close s) (.close c) (.close ss))))

(let [ss (java.net.ServerSocket. 0)]
  (try
    (.setSoTimeout ss 300)
    (check "SO_TIMEOUT: accept with no client times out"
           (try (.accept ss) :accepted
                (catch java.net.SocketTimeoutException e (.getMessage e)))
           "Accept timed out")
    (finally (.close ss))))

(check "connect to a closed port is refused"
       (let [ss (java.net.ServerSocket. 0) port (.getLocalPort ss)]
         (.close ss)
         (try (java.net.Socket. "127.0.0.1" (int port)) :connected
              (catch java.net.ConnectException e (.getMessage e))))
       "Connection refused")

(let [[ss c s] (pair)
      r (promise)
      t (Thread. (fn [] (deliver r (try (.read (.getInputStream s)) :read
                                         (catch java.net.SocketException e (.getMessage e))))))]
  (.start t)
  (Thread/sleep 200)
  (.close s)
  (check "close wakes a read blocked on another thread"
         (deref r 3000 :still-blocked) "Socket closed")
  (.close c) (.close ss))

;; eight fibers park reading silent sockets on the ONE carrier, and a ninth
;; still runs; then every reader gets its byte
(let [pairs (vec (repeatedly 8 pair))
      readers (mapv (fn [[_ _ s]] (jolt.fibers/spawn (fn [] (.read (.getInputStream s)))))
                    pairs)
      other (jolt.fibers/spawn (fn [] :ran))]
  (try
    (check "fibers park on socket reads: another fiber still runs"
           (jolt.fibers/join other 3000 :starved) :ran)
    (doseq [[_ c _] pairs] (.write (.getOutputStream c) 7))
    (check "fibers park on socket reads: every reader wakes with its byte"
           (mapv #(jolt.fibers/join % 3000 :stuck) readers) (vec (repeat 8 7)))
    (finally
      (doseq [[ss c s] pairs] (.close s) (.close c) (.close ss)))))

;; --- #1119: last-modified time ---------------------------------------------------
(let [d (under "lock")
      now (System/currentTimeMillis)]
  (fs/create-dirs d)
  (fs/set-last-modified-time d (- now 60000))
  (check "#1119 a directory back-dated with a number"
         (- now (fs/file-time->millis (fs/last-modified-time d)))
         60000)
  (fs/set-last-modified-time d (java.time.Instant/ofEpochMilli (- now 120000)))
  (check "#1119 ...and with an Instant"
         (- now (fs/file-time->millis (fs/last-modified-time d)))
         120000)
  (check "#1119 last-modified-time is a FileTime"
         (instance? java.nio.file.attribute.FileTime (fs/last-modified-time d))
         true))
(let [f (under "file.txt")]
  (spit f "x")
  (fs/set-last-modified-time f 1500000000456)
  (check "#1119 a file, to the millisecond"
         (fs/file-time->millis (fs/last-modified-time f))
         1500000000456))

;; --- POSIX permissions follow the filesystem provider ----------------------------
;; The JDK's Windows provider has no POSIX view: get and set both raise. The shim
;; answered rwxr-xr-x and ignored the set, so a read-only check always passed.
(let [f (under "perms.txt")]
  (spit f "x")
  (check "POSIX permissions: set"
         (try (fs/set-posix-file-permissions f "r--r--r--") :set
              (catch UnsupportedOperationException _ :unsupported))
         (if windows? :unsupported :set))
  (check "POSIX permissions: get"
         (try (fs/posix->str (fs/posix-file-permissions f))
              (catch UnsupportedOperationException _ :unsupported))
         (if windows? :unsupported "r--r--r--"))
  (when-not windows? (fs/set-posix-file-permissions f "rw-r--r--")))

;; --- Files/move with ATOMIC_MOVE (#1531) ---------------------------------------
;; One step on every host, so a reader of the target never finds it missing, and an
;; existing target is replaced whether or not REPLACE_EXISTING is given.
(let [fa  (into-array java.nio.file.attribute.FileAttribute [])
      d   (java.nio.file.Files/createTempDirectory "jwa" fa)
      dst (.resolve d "target")
      A   (into-array java.nio.file.CopyOption [java.nio.file.StandardCopyOption/ATOMIC_MOVE])
      done (atom false)]
  (spit (str dst) "v0")
  (let [reader (future (loop [missing 0]
                         (if @done
                           missing
                           (recur (if (java.nio.file.Files/exists dst (into-array java.nio.file.LinkOption []))
                                    missing
                                    (inc missing))))))]
    (dotimes [i 300]
      (let [tmp (.resolve d (str "tmp-" i))]
        (spit (str tmp) (str "v" i))
        (java.nio.file.Files/move tmp dst A)))
    (reset! done true)
    (check "an atomic move replaces the target with no gap" @reader 0)
    (check "the last move's content is there" (slurp (str dst)) "v299"))
  (check "an atomic move of a missing source names both paths"
         (try (java.nio.file.Files/move (.resolve d "zz") (.resolve d "b") A)
              (catch java.nio.file.NoSuchFileException e
                [(= (.getFile e) (str (.resolve d "zz"))) (= (.getOtherFile e) (str (.resolve d "b")))]))
         [true true])
  (java.nio.file.Files/delete dst)
  (java.nio.file.Files/delete d))

;; --- user.home is the profile folder, as the JVM reports it --------------------
;; The JVM asks Windows for the profile directory and reads neither HOME nor
;; USERPROFILE. jolt answered HOME, so a desktop shell (no HOME) got "" and
;; MSYS2's bash got its own C:\msys64\home\<name>. .NET's UserProfile folder is
;; the same known folder, asked through a different door.
(when windows?
  (let [want (str/trim (:out (sh/sh "powershell" "-NoProfile" "-Command"
                                    "[Environment]::GetFolderPath('UserProfile')")))]
    (check "user.home is the profile folder" (System/getProperty "user.home") want)
    (check "fs/home is the profile folder" (str (fs/home)) want)
    ;; jolt's own caches (~/.m2, the gitlibs, ~/.jolt) hang from HOME when it is
    ;; set and from the profile when it is not, as in a desktop shell. They read
    ;; HOME alone, so each project grew its own ./.m2 and ./.jolt.
    (require 'jolt.deps)
    (let [base (or (not-empty (System/getenv "HOME")) want)]
      (check "the deps home is HOME, else the profile"
             ((:home-dir ((resolve 'jolt.deps/required-host)))) base)
      (check "the gitlibs live under it"
             (str/starts-with? ((resolve 'jolt.deps.git/gitlibs-dir)) base) true))))

;; --- a path longer than MAX_PATH ----------------------------------------------
;; Win32 refuses a path of 260 characters or more unless it is spelled \\?\...,
;; and the JDK spells it that way for every call it makes. jolt handed paths over
;; as they were, so past about 250 characters every file operation failed:
;; mkdir, open, stat, listing, and delete-tree, which left the tree behind. The
;; path here is over 300 characters on any host.
(let [deep (apply under "long" (map #(str "segment-of-thirty-characters-" %) (range 9)))
      f    (str deep "/file.txt")
      g    (str deep "/moved.txt")]
  (check "a long path is long" (> (count f) 300) true)
  (check "create-dirs makes a long path" (do (fs/create-dirs deep) (fs/directory? deep)) true)
  (check "spit and slurp a long path" (do (spit f "long") (slurp f)) "long")
  (check "a long file's size" (fs/size f) 4)
  (check "a long directory lists" (mapv #(str (fs/file-name %)) (fs/list-dir deep)) ["file.txt"])
  (check "a long file copies" (do (fs/copy f (str f ".copy")) (slurp (str f ".copy"))) "long")
  (check "a long file moves" (do (fs/move f g) [(fs/exists? f) (slurp g)]) [false "long"])
  (check "a long file's last-modified time" (pos? (fs/file-time->millis (fs/last-modified-time g))) true)
  ;; File.setWritable reads the mode back through Chez's stat (_wstat64)
  (check "a long file's writable bit" (let [jf (io/file g)]
                                        [(.setWritable jf false) (.canWrite jf)
                                         (.setWritable jf true) (.canWrite jf)])
         [true false true true])
  ;; Asked with no buffer, GetFullPathNameW answers a size near the string's own
  ;; length, not the full form's: one with "." or ".." or a doubled separator in
  ;; it, collapsing to a shorter full form, was passed without \\?\ and failed.
  ;; (x exists for POSIX, which resolves .. on the disk.)
  (fs/create-dirs (str deep "/x"))
  (doseq [[label p] [["a long path's .." (str deep "/x/../moved.txt")]
                     ["a long path's ." (str deep "/././././moved.txt")]
                     ["a long path's doubled separator" (str/replace g "/segment" "//segment")]]]
    (check (str label ": slurp") (slurp p) "long")
    (check (str label ": spit") (do (spit p "long") (slurp g)) "long")
    (check (str label ": exists") (fs/exists? p) true)
    (check (str label ": size") (fs/size p) 4))
  ;; GetFullPathNameW makes //?/C:/x \\?\C:\x, which was then taken for a UNC path
  (when windows?
    (let [p (str "//?/" (str/replace (str (fs/absolutize g)) "\\" "/"))]
      (check "a long //?/ path: slurp" (slurp p) "long")
      (check "a long //?/ path: size" (fs/size p) 4)))
  (check "a long tree deletes" (do (fs/delete-tree (under "long")) (gone? (under "long"))) true))

;; --- jolt-3ufbu: ProcessHandle.parent / info / descendants on every host -----
;; Windows answered an empty parent, empty info fields and no descendants. The
;; JVM fills parent, startInstant, totalCpuDuration, command and user there
;; (DOMAIN\name), and no arguments, so arguments and commandLine are empty.
(let [me (ProcessHandle/current)
      info (.info me)
      opt (fn [o] (.orElse o nil))
      start (opt (.startInstant info))
      now (java.time.Instant/now)]
  ;; Windows: a process started from outside Windows (under Wine, from a Linux
  ;; shell) has parent pid 0, so the parent may be empty there. The child rows
  ;; below check the parent of a process this one started.
  (check "current: parent present and alive"
         (let [pp (opt (.parent me))] (if (and windows? (nil? pp)) true (some-> pp .isAlive)))
         true)
  (check "current: startInstant before now and within a day"
         (and (some? start) (not (.isAfter start now))
              (< (.toMillis (java.time.Duration/between start now)) 86400000))
         true)
  (check "current: totalCpuDuration present" (instance? java.time.Duration (opt (.totalCpuDuration info))) true)
  (check "current: user present" (boolean (seq (opt (.user info)))) true)
  (check "current: command is an absolute path"
         (boolean (some->> (opt (.command info)) (re-find (if windows? #"^[A-Za-z]:\\" #"^/"))))
         true)
  (check "current: arguments read only off Windows"
         [(.isPresent (.arguments info)) (.isPresent (.commandLine info))]
         (if windows? [false false] [true true])))

;; a child that waits on its stdin until it is killed
(let [p (.start (ProcessBuilder. (if windows? ["cmd"] ["cat"])))]
  (try
    (Thread/sleep 200)
    (let [h (.toHandle p)
          info (.info h)
          me (ProcessHandle/current)]
      (check "child: parent is this process" (some-> (.orElse (.parent h) nil) .pid) (.pid me))
      (check "child: among this process's descendants"
             (boolean (some #(= (.pid h) (.pid %)) (iterator-seq (.iterator (.descendants me))))) true)
      ;; the OS answers the resolved executable: on Android and busybox
      ;; systems cat is a link to a multicall binary (toybox, coreutils), so
      ;; off Windows compare with the canonical path of the cat on PATH
      (check "child: command names its executable"
             (if windows?
               (boolean (some->> (.orElse (.command info) nil) str/lower-case (re-find #"cmd\.exe$")))
               (= (.orElse (.command info) nil)
                  (some (fn [d] (let [f (io/file d "cat")]
                                  (when (.canExecute f) (.getCanonicalPath f))))
                        (str/split (System/getenv "PATH") #":"))))
             true)
      (check "child: started within 10s of now"
             (some-> (.orElse (.startInstant info) nil)
                     (java.time.Duration/between (java.time.Instant/now)) .toMillis Math/abs (< 10000))
             true))
    (finally (.destroyForcibly p) (.waitFor p))))

(let [p (.start (ProcessBuilder. (if windows? ["cmd" "/c" "exit" "0"] ["true"])))
      _ (.waitFor p)
      h (.toHandle p)]
  (check "a reaped child: empty info and parent"
         [(.isPresent (.startInstant (.info h))) (.isPresent (.command (.info h))) (.isPresent (.parent h))]
         [false false false]))

;; --- the tree the loader and the checks above used deletes cleanly -------------
(let [src (under "src")]
  (fs/create-dirs src)
  (spit (str src "/parity_dep.clj") "(ns parity-dep) (def x 1)")
  (require '[jolt.loader :as jl])
  ((resolve 'jl/load) ((resolve 'jl/classpath) [src]) {:kind :ns :name "parity-dep"})
  (check "#1117 a loaded source tree deletes" (do (fs/delete-tree src) (gone? src)) true))
(check "the whole scratch tree deletes" (do (fs/delete-tree root) (gone? root)) true)

(println (format "parity smoke: %d/%d passed" (- @total @fails) @total))
(System/exit (if (pos? @fails) 1 0))

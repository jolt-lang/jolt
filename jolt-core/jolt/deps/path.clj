(ns jolt.deps.path
  "Paths as deps.edn names them: classified, made absolute against the
  directory that named them, and canonicalized. Pure string work apart from
  canonical-path, so a Windows path can be checked from a POSIX host."
  (:require [clojure.string :as str]))

;; The directory a path names, as File.getCanonicalPath answers it: "." and ".."
;; folded and symlinks resolved. A :local/root is identified by this, not by its
;; spelling — tools.deps canonicalizes the root the same way — so a multi-module
;; project that reaches one module as "../libs" and again as "../tui/../libs"
;; holds one coordinate, not two that cannot be compared.
(defn canonical-path [p] (.getCanonicalPath (java.io.File. p)))

(defn- ascii-alpha? [c]
  (let [n (int c)]
    (or (<= (int \A) n (int \Z))
        (<= (int \a) n (int \z)))))

(defn- path-separator? [c] (or (= c \/) (= c \\)))

(defn- native-path-kind-for
  "Classify P without touching the filesystem. Windows has four useful forms:
  drive-absolute (C:/x), UNC/device (//server/share, //?/C:/x), root-relative
  (/x), and drive-relative (C:x). The last one depends on Windows' hidden
  per-drive current directory, which the source launcher cannot preserve after
  it changes directory, so the resolver rejects it rather than inventing a
  different path."
  [windows? p]
  (let [n (count p)
        drive? (and (>= n 2) (ascii-alpha? (nth p 0)) (= \: (nth p 1)))
        sep0? (and (pos? n) (path-separator? (nth p 0)))]
    (cond
      (not windows?) (if (str/starts-with? p "/") :absolute :relative)
      drive? (if (and (>= n 3) (path-separator? (nth p 2)))
               :absolute
               :drive-relative)
      sep0? (if (and (>= n 2) (path-separator? (nth p 1)))
              :absolute
              :root-relative)
      :else :relative)))

(defn- windows? []
  (str/includes? (str/lower-case (or (System/getProperty "os.name") "")) "win"))

;; native-path-kind-for against the RUNNING host, public because the same line
;; has to be drawn outside the resolver: jolt.main classifies the FILE argument
;; with it. Recognizing only the POSIX root there read `jolt C:/x/hello.clj` as
;; project-relative and tried to open "./C:/x/hello.clj" (jolt-lang/jolt#992).
(defn path-kind [p] (native-path-kind-for (windows?) p))

(defn- windows-drive-prefix? [p]
  (and (>= (count p) 2)
       (ascii-alpha? (nth p 0))
       (= \: (nth p 1))))

(defn- root-relative-for [dir p]
  (cond
    (windows-drive-prefix? dir) (str (subs dir 0 2) p)
    (= :absolute (native-path-kind-for true dir))
    (str (if (and (> (count dir) 2)
                  (path-separator? (nth dir (dec (count dir)))))
           (subs dir 0 (dec (count dir)))
           dir)
         p)
    :else p))

(defn- abspath-for [windows? dir p]
  (case (native-path-kind-for windows? p)
    :absolute p
    :root-relative (root-relative-for dir p)
    :drive-relative
    (throw (ex-info (str "drive-relative path " (pr-str p)
                         " is ambiguous; use a drive-absolute path such as C:/path")
                    {:path p :kind :drive-relative}))
    (str dir "/" p)))

(defn abspath [dir p]
  (abspath-for (windows?) dir p))

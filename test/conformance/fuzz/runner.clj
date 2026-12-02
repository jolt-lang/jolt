;; runner.clj — evaluate a batch of forms and print one canonical result per form.
;;
;; Runs unchanged on JVM Clojure and on jolt:
;;   <clojure-or-jolt> runner.clj BATCH START
;; BATCH holds one form per line. Forms before line START are skipped, so a
;; driver can resume after a form that hung or killed the process. Each result
;; is printed as "INDEX<TAB>CANONICAL" and flushed at once, so the lines that
;; made it out before a kill are the forms that finished.
;;
;; The canonical rendering is what the two runtimes are compared on. It keeps
;; what a program can observe and drops what is incidental: identity hashes,
;; and which integer class holds a value (jolt has one exact integer type).
(require '[clojure.string :as str]
         '[clojure.set :as set]
         '[clojure.walk :as walk]
         '[clojure.edn :as edn]
         '[clojure.pprint :as pp]
         '[clojure.data :as data]
         '[clojure.zip :as zip]
         '[clojure.math :as math])

;; ---- the fixture every form may use ---------------------------------------
(defrecord FzRec [a b])
(defrecord FzRec1 [x])
(defprotocol FzProto (fz-describe [x]))
(extend-protocol FzProto
  nil (fz-describe [_] :nil)
  Object (fz-describe [_] :object)
  clojure.lang.IPersistentVector (fz-describe [_] :vector)
  clojure.lang.IPersistentMap (fz-describe [_] :map)
  String (fz-describe [_] :string)
  Number (fz-describe [_] :number))
(defmulti fz-kind (fn [x] (cond (number? x) :num (string? x) :str (coll? x) :coll :else :other)))
(defmethod fz-kind :num [x] [:num x])
(defmethod fz-kind :str [x] [:str (count x)])
(defmethod fz-kind :default [x] :other)

;; ---- canonical rendering --------------------------------------------------
(def ^:private max-items 40)
(def ^:private max-depth 7)

(defn- simple-class [x]
  (let [n (.getName (class x))
        i (.lastIndexOf n ".")]
    (if (neg? i) n (subs n (inc i)))))

(defn- reader-meta [m]
  ;; position keys a reader may or may not attach; not a program's own meta
  (not-empty (dissoc m :line :column :file :end-line :end-column)))

(declare canon*)

(defn- canon-items [xs depth]
  (let [items (take (inc max-items) xs)
        shown (map #(canon* % (inc depth)) (take max-items items))]
    (str (str/join " " shown) (when (> (count items) max-items) " ..."))))

(defn- sorted-items [xs depth]
  (str/join " " (sort (map #(canon* % (inc depth)) (take max-items xs)))))

(defn- canon-coll [x depth]
  (cond
    (instance? clojure.lang.MapEntry x) (str "[" (canon-items x depth) "]")
    (record? x) (str "#" (simple-class x) "{" (sorted-items (map vec x) depth) "}")
    (map? x) (if (sorted? x)
               (str "#sorted-map{" (canon-items (map vec x) depth) "}")
               (str "{" (sorted-items (map vec x) depth) "}"))
    (set? x) (if (sorted? x)
               (str "#sorted-set{" (canon-items x depth) "}")
               (str "#{" (sorted-items x depth) "}"))
    (vector? x) (str "[" (canon-items x depth) "]")
    :else (str "(" (canon-items x depth) ")")))

(defn- canon* [x depth]
  (let [body
        (cond
          (> depth max-depth) "#deep"
          (nil? x) "nil"
          (boolean? x) (str x)
          (integer? x) (str x)
          (instance? Float x) (str "f:" (pr-str x))
          (double? x) (pr-str x)
          (ratio? x) (pr-str x)
          (decimal? x) (str x "M")
          (string? x) (pr-str x)
          (char? x) (pr-str x)
          (keyword? x) (pr-str x)
          (symbol? x) (pr-str x)
          (fn? x) "#fn"
          (instance? java.util.regex.Pattern x) (str "#regex " (pr-str (str x)))
          (instance? Throwable x) (str "#throwable " (simple-class x))
          (instance? clojure.lang.IDeref x) "#deref"
          (uuid? x) (pr-str x)
          (inst? x) (pr-str x)
          (coll? x) (canon-coll x depth)
          (instance? clojure.lang.Sequential x) (canon-coll (seq x) depth)
          :else (str "#object " (simple-class x)))
        m (when (instance? clojure.lang.IMeta x) (reader-meta (meta x)))]
    (if (and m (or (coll? x) (symbol? x)))
      (str "^" (canon* m (inc depth)) " " body)
      body)))

(defn canon [x] (canon* x 0))

;; An exception renders as its class, the root cause's class, and its message:
;; the driver decides how much of that to compare.
(defn- root-cause [t]
  (loop [t t] (if-let [c (.getCause t)] (recur c) t)))

(defn- render-throw [t]
  (let [r (root-cause t)]
    (str "!THROW " (simple-class t) " " (simple-class r) " "
         (pr-str (or (ex-message r) "")))))

(defn- one-line [s]
  (-> s (str/replace "\\" "\\\\") (str/replace "\n" "\\n") (str/replace "\r" "\\r")
      (str/replace "\t" "\\t")))

(defn- run-one [form]
  (try
    (let [v (eval form)]
      ;; render inside the try: realizing a lazy result can throw too
      (canon v))
    (catch Throwable t (render-throw t))))

(let [[batch start] *command-line-args*
      start (if start (Long/parseLong start) 0)
      lines (str/split-lines (slurp batch))]
  (doseq [[i line] (map-indexed vector lines)
          :when (>= i start)]
    (let [result (try
                   (run-one (read-string line))
                   (catch Throwable t (str "!READ " (render-throw t))))]
      (println (str i "\t" (one-line result)))
      (flush)))
  (shutdown-agents)
  (System/exit 0))

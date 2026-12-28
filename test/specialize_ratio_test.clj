;; The runtime specializer's payoff on tools.reader, as a RATIO in one process
;; (#1861).
;;
;; tools.reader reads every char through three protocol calls: an
;; IndexingPushbackReader over a PushbackReader over a StringReader. The #1713
;; benchmarks (tools.reader read-string, rewrite-clj parse-string) spend much of
;; their time there. Sampling finds those sites hot and monomorphic, and the
;; specializer recompiles the outer readers' methods with the inner ones inlined
;; behind a guard, their fields read and written with no receiver test
;; (host/chez/specialize.ss). On the real libraries that took read-char from 83
;; to 64 ns/char and the benchmarks 10-15%.
;;
;; Two arms run the same token-read mix -- peek-char, read-char, and every
;; eighth char unread and read again -- over an indexing push-back reader. Each
;; is a verbatim copy of tools.reader's own reader-types (vendor/tools.reader,
;; pinned) loaded under a name of its own. One runs with sampling on, so the
;; specializer recompiles it; the other with sampling off, so it keeps every
;; call. Samples alternate, and the ratio is the median of the pairs', so one
;; lucky or interrupted sample decides nothing. Without the specializer the arms
;; read ~1.0.
;;
;; In about one process in fifty the unspecialized arm runs a third faster than
;; it does in the rest, as fast as the specialized one: which code is recompiled
;; is the same every time, so it is where that arm's code landed. So a ratio over
;; the ceiling is measured again on two fresh copies, twice at most: a specializer
;; that stopped paying fails all three. A QUIET-GATE: a neighbour's burst on one
;; arm moves a ratio.
(ns specialize-ratio-test
  (:require [clojure.string :as str]
            [jolt.scheme :as scheme]))

(def ^:private ceiling 0.85)
(def ^:private samples 7)
(def ^:private attempts 3)

(defn- sampling! [on?] (scheme/eval-string (if on? "(set-specialize-flag! #t)" "(set-specialize-flag! #f)")))

;; reader-types again as NM, from the same source text
(def ^:private src (slurp "vendor/tools.reader/src/main/clojure/clojure/tools/reader/reader_types.clj"))
(defn- load-copy! [nm]
  (binding [*ns* *ns*]
    (load-string (-> src
                     (str/replace "clojure.tools.reader.reader-types" (str nm ".reader-types"))
                     (str/replace "clojure.tools.reader.reader_types" (str nm ".reader_types")))))
  (symbol (str nm ".reader-types")))

(def ^:private text (apply str (repeat 4000 "(defn f [x] (inc x))\n")))

;; [make peek read unread] for one copy of reader-types
(defn- arm [ns-sym]
  (let [v (fn [n] @(ns-resolve ns-sym n))]
    [(v 'indexing-push-back-reader) (v 'peek-char) (v 'read-char) (v 'unread)]))

(defn- drain-ns [[make peek-char read-char unread]]
  (let [r (make text)]
    (loop [n 0]
      (if (peek-char r)
        (let [c (read-char r)]
          (when (zero? (bit-and n 7)) (unread r c) (read-char r))
          (recur (inc n)))
        n))))

(defn- ns-per-char [a]
  (let [t0 (System/nanoTime) n (drain-ns a)]
    (/ (double (- (System/nanoTime) t0)) n)))

(defn- run-on [a] (sampling! true) (ns-per-char a))
(defn- run-off [a] (sampling! false) (ns-per-char a))
(defn- median [xs] (nth (sort xs) (quot (count xs) 2)))
(defn- recompiled [] (scheme/eval-string "(hashtable-size spec-proc-owner)"))

;; one measurement, on two copies of its own
(defn- measure [k]
  (let [on (arm (load-copy! (str "spec" k)))
        off (arm (load-copy! (str "plain" k)))
        before (recompiled)]
    ;; warm both; the first gets hot enough to sample, agree and recompile
    (dotimes [_ 3] (run-on on) (run-off off))
    (let [n (- (recompiled) before)
          pairs (vec (repeatedly samples (fn [] [(run-on on) (run-off off)])))
          ratio (median (map (fn [[a b]] (/ a b)) pairs))]
      (println (format "specialize-ratio: tools.reader indexing reader, specialized %.1f ns/char, unspecialized %.1f, ratio %.2f (ceiling %.2f, %d recompiled)"
                       (median (map first pairs)) (median (map second pairs)) ratio ceiling n))
      {:ratio ratio :recompiled n})))

(loop [k 1]
  (let [{:keys [ratio recompiled]} (measure k)]
    (cond
      (zero? recompiled)
      (do (println "FAIL specialize-ratio: nothing was specialized") (System/exit 1))
      (<= ratio ceiling)
      (println "specialize-ratio: passed")
      (< k attempts)
      (recur (inc k))
      :else
      (do (println "FAIL specialize-ratio: the specialized reader chain is not faster than the unspecialized one")
          (System/exit 1)))))

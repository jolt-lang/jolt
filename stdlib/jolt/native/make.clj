(ns ^{:jolt.api/internal true} jolt.native.make
  "What jolt.native/native-fn runs: a region checked, compiled and wrapped in a
  fn while the program runs. Apart from jolt.native because it evals, which
  keeps jolt's compiler in a binary: only one built with --jit gets this
  namespace (host/chez/java/natives-array.ss jolt-native-get-maker)."
  (:require [jolt.native :as native]
            [jolt.scheme]))

;; key -> fn, for each region made. The code a region compiles to is kept for
;; the life of the process whether or not its fn is, so holding the fn costs
;; little, and a region asked for again skips the eval and the compile.
(def ^:private made (atom {}))

(defn- region-key
  "What decides the fn beyond the region's C, whose hash sym is: how it is
  called and what it specializes by (positions, since the C has no names)."
  [sym params ns]
  (let [m (meta params)
        names (mapv #(with-meta % nil) params)]
    [sym (boolean (:hold-gc m))
     (when-let [spec (:specialize m)]
       [(mapv #(.indexOf names %) spec) (:max-variants m) (ns-name ns)])]))

(defn- make-fn [sym params body]
  (let [f (eval (list 'fn* (mapv #(with-meta % nil) params)
                      (list* 'jolt.native/native params body)))]
    ;; loading the fn compiled the region; one the JIT could not compile or
    ;; link (a defextern nothing loaded defines) raises here, not at a call
    (when-not (jolt.scheme/call "jolt-native-entry" sym)
      (jolt.scheme/call "jolt-native-unavailable" sym))
    f))

(defn make
  "The fn of the region params and body describe, resolving names in ns."
  [params body ns]
  (let [ns (the-ns ns)]
    (binding [*ns* ns]
      ;; checked first, so a bad program throws the region's own error; in ns,
      ;; where its helpers and macros resolve
      (let [{:keys [sym]} (native/compile-region params body)
            k (region-key sym params ns)]
        (or (get @made k)
            (let [f (make-fn sym params body)]
              (get (swap! made (fn [m] (if (contains? m k) m (assoc m k f)))) k)))))))

(jolt.scheme/call "jolt-native-set-maker!" make)

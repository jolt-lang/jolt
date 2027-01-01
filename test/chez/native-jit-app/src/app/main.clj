(ns app.main
  "Regions a built program makes while it runs, beside one the build compiled."
  (:require [clojure.string :as str]
            [jolt.native :as n :refer [native defnative native-fn]]))

(defnative sq [x] (* x x))
(defmacro twice [x] `(* 2 ~x))

(defn known [^doubles xs]
  (native [^doubles xs]
    (loop [i 0 s 0.0] (if (< i (alength xs)) (recur (inc i) (+ s (sq (aget xs i)))) s))))

(defn weighted
  "A region with the constant k in it: each k is another region."
  [k]
  (native-fn '[^doubles xs]
             (list (list 'loop '[i 0 s 0.0]
                         (list 'if '(< i (alength xs))
                               (list 'recur '(inc i) (list '+ 's (list '* (double k) '(aget xs i))))
                               's)))))

(defn ps-kb
  "The process's COLUMN of ps: \"rss\", its memory, or \"vsz\", its address space."
  [column]
  (let [p (.exec (Runtime/getRuntime)
                 (into-array String ["ps" "-o" (str column "=") "-p"
                                     (str (.pid (java.lang.ProcessHandle/current)))]))]
    (Long/parseLong (str/trim (slurp (.getInputStream p))))))

(defmacro row [label & body]
  `(println ~label (try (pr-str (do ~@body))
                        (catch Throwable e# (str (.getSimpleName (class e#)) ": " (.getMessage e#))))))

(defn answers []
  (let [xs (double-array [1 2 3])]
    (row "jit" (n/jit?))
    (row "known" (known xs))
    (row "made" ((native-fn '[^long a] '((* a a))) 7))
    (row "overflow" ((native-fn '[^long a] '((* a a))) 4294967296))
    (row "helper" ((native-fn '[^doubles ys] '((sq (aget ys 1))) 'app.main) xs))
    (row "macro" ((native-fn '[^long a] '((twice a)) 'app.main) 21))
    (row "text" ((native-fn '[^doubles ys] (read-string "((* 3.0 (aget ys 2)))")) xs))
    (row "array" (vec ((native-fn '[^long n] '((let [a (double-array n)] (dotimes [i n] (aset a i (* 0.5 (double i)))) a))) 3)))
    (row "threads" (->> (range 8)
                        (mapv (fn [t] (future (mapv #((weighted (+ (* 10 t) %)) xs) (range 10)))))
                        (mapcat deref)
                        (= (map #(* 6.0 %) (range 80)))))
    ;; calls to a region while others are made, from threads that never wait
    (row "running" (let [f (weighted 3)
                         done (atom false)
                         calls (mapv (fn [_] (future (loop [right true]
                                                       (if @done right (recur (and right (= 18.0 (f xs))))))))
                                     (range 4))]
                     (dotimes [i 40] (weighted (+ 300 i)))
                     (reset! done true)
                     (every? true? (map deref calls))))
    ;; a constant read back once later compiles have reused the memory
    ;; the first one's compile gave back
    (row "kept" (let [f (weighted 7)] (dotimes [i 20] (weighted (+ 100 i))) (f xs)))
    (row "same" (identical? (weighted 7) (weighted 7)))
    (row "how" (sort (distinct (vals (n/linked-regions)))))))

(defn memory
  "What a distinct region leaves behind once made, in KB: its code, and no more
  of the compile than that. Then the address space it takes."
  []
  (dotimes [i 50] (weighted (+ 1000 i)))
  (System/gc)
  (let [before (ps-kb "rss") space (ps-kb "vsz")]
    (dotimes [i 300] (weighted (+ 2000 i)))
    (System/gc)
    (println "kb-per-region" (quot (- (ps-kb "rss") before) 300))
    (println "address-kb-per-region" (quot (- (ps-kb "vsz") space) 300))))

(defn -main [& args]
  (case (first args)
    "memory" (memory)
    (answers))
  ;; or the futures' idle threads hold the exit for a minute
  (shutdown-agents))

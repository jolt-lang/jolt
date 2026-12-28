(ns gpu-json
  "The first steps of reading JSON, on this machine's GPU and in a loop on its CPU:
  which bytes are inside a string, where the structural characters { } [ ] : , are,
  and how deep each is. After https://chunkofcoal.com/posts/gpu-json/. It needs a
  GPU and has no JVM side, so run.sh leaves it out:

      jolt run bench/gpu_json.clj              ; 64 KB, 1 MB and 16 MB
      jolt run bench/gpu_json.clj 268435456    ; or texts of the sizes given

  The two must agree, or it raises."
  (:require [jolt.gpu :as gpu]
            [jolt.native :refer [defnative]]))

;; A quote is a string's end or not depending on every byte before it, which a small
;; state machine settles: 0 outside a string, 1 in one, 2 after a backslash in one.
;; A byte is the table of the state it leads to from each, 2 bits apiece, and two
;; bytes are the table of doing one and then the other, which is associative.
(defnative after [table state] (bit-and 3 (bit-shift-right table (* 2 state))))
(defnative then [a b]
  (bit-or (after b (after a 0)) (bit-shift-left (after b (after a 1)) 2) (bit-shift-left (after b (after a 2)) 4)))
(defnative table-of [b] (cond (= b 34) 17 (= b 92) 24 :else 20))
(def same-state 36)

(defnative structural? [b]
  (or (= b 44) (= b 58) (= b 91) (= b 93) (= b 123) (= b 125)))
;; [ and { are 32 apart, and so are ] and }
(defnative nesting [b]
  (let [b (bit-or b 32)] (cond (= b 123) 1 (= b 125) -1 :else 0)))

(defn on-gpu!
  "The structural characters' places into at and their depths into depths; how many.
  states: room for a byte each of text."
  [text states at depths]
  (gpu/scan! then same-state [^bytes text] [i (alength text)] (table-of (aget text i)) ^bytes states)
  (let [n (gpu/keep-indices! [^bytes text ^bytes states] [i (alength text)]
                             (and (structural? (aget text i)) (= 0 (bit-and 3 (aget states i)))) at)]
    (gpu/scan! + 0 [^bytes text ^ints at ^long n] [k n] (nesting (aget text (aget at k))) ^ints depths :inclusive true)
    n))

(defn on-cpu! [^bytes text ^ints at ^ints depths]
  (let [size (alength text)]
    (loop [i 0 state 0 n 0 depth 0]
      (if (= i size)
        n
        (let [b (long (aget text i))]
          (if (and (= state 0) (structural? b))
            (let [depth (+ depth (long (nesting b)))]
              (aset at n (int i))
              (aset depths n (int depth))
              (recur (inc i) 0 (inc n) depth))
            (recur (inc i) (long (after (table-of b) state)) n depth)))))))

(defn text-of
  "size bytes of JSON, cut off where they end."
  ^bytes [size]
  (let [row (.getBytes "{\"id\": 1234567, \"name\": \"a \\\"quoted\\\" [name], {or} so\", \"path\": \"c:\\\\dir\\\\\", \"tags\": [\"x\", \"y\", [1, 2.5e3, null]], \"ok\": true},\n")
        text (byte-array size)]
    (loop [at 0]
      (when (< at size)
        (let [n (min (alength row) (- size at))]
          (System/arraycopy row 0 text at n)
          (recur (+ at n)))))
    text))

(defn ms
  "The fastest of a few runs of f, the first not counted: it compiles."
  [f]
  (f)
  (apply min (repeatedly 5 (fn [] (let [t (System/nanoTime)] (f) (/ (- (System/nanoTime) t) 1e6))))))

(defn agree? [n ^ints xs ^ints ys]
  (loop [i 0] (or (= i n) (and (= (aget xs i) (aget ys i)) (recur (inc i))))))

(println (:name (gpu/device)))
(println (format "%12s %10s %10s %10s %14s" "bytes" "tokens" "CPU ms" "GPU ms" "GPU+copy ms"))
(doseq [size (or (seq (map parse-long *command-line-args*)) [65536 1048576 16777216])]
  (let [text (text-of size) at (int-array size) depths (int-array size) n (on-cpu! text at depths)]
    (with-open [t (gpu/buffer :byte text) states (gpu/buffer :byte size) gat (gpu/buffer :int size) gdepths (gpu/buffer :int size)]
      (let [got (on-gpu! t states gat gdepths)]
        (when-not (and (= n got) (agree? n at (gpu/read gat)) (agree? n depths (gpu/read gdepths)))
          (throw (ex-info "the GPU and the CPU disagree" {:size size :cpu n :gpu got}))))
      (println (format "%12d %10d %10.2f %10.2f %14.2f" size n
                       (ms #(on-cpu! text at depths))
                       (ms #(on-gpu! t states gat gdepths))
                       (ms #(do (gpu/write! t text) (on-gpu! t states gat gdepths))))))))
(shutdown-agents)

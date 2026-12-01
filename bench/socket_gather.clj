(ns socket-gather
  "Loopback diagnostic for SocketChannel's scalar and gathering write paths.

  This is deliberately not a scorecard row: it measures the socket, poller and
  kernel together. It prints one EDN map per line so runs can be archived and
  compared without scraping prose.

    target/release/jolt -Sdeps '{:paths [\"bench\"]}' \\
      -m socket-gather [rounds] [target-MiB-per-sample] [max-iterations]"
  (:require [jolt.profile :as prof])
  (:import (java.net InetSocketAddress)
           (java.nio ByteBuffer)
           (java.nio.channels ServerSocketChannel SocketChannel)
           (java.util Arrays)
           (java.util.zip CRC32)))

(def body-sizes [0 256 4096 65536 131072])
(def body-segment-counts [1 2 4 8])

(defn- slice [^bytes payload offset length]
  (.slice (ByteBuffer/wrap payload offset length)))

(defn- payload ^bytes [body-bytes]
  (let [head (.getBytes (str "HTTP/1.1 200 OK\r\nContent-Length: "
                             body-bytes "\r\n\r\n")
                        "US-ASCII")
        result (byte-array (+ (alength head) body-bytes))]
    (System/arraycopy head 0 result 0 (alength head))
    (dotimes [i body-bytes]
      (aset result (+ (alength head) i)
            (unchecked-byte (mod (+ 17 (* i 31)) 251))))
    result))

(defn- buffers [^bytes payload body-bytes body-segments]
  (let [head-bytes (- (alength payload) body-bytes)
        base (quot body-bytes body-segments)
        extra (rem body-bytes body-segments)]
    (into-array
     ByteBuffer
     (loop [i 0 off head-bytes result [(slice payload 0 head-bytes)]]
       (if (= i body-segments)
         result
         (let [n (+ base (if (< i extra) 1 0))]
           (recur (inc i) (+ off n) (conj result (slice payload off n)))))))))

(defn- rewind-all! [buffers]
  (dotimes [i (alength buffers)] (.rewind ^ByteBuffer (aget buffers i))))

(defn- any-remaining? [buffers]
  (loop [i 0]
    (cond
      (= i (alength buffers)) false
      (.hasRemaining ^ByteBuffer (aget buffers i)) true
      :else (recur (inc i)))))

(defn- write-scalar-all! [^SocketChannel ch buffers]
  (dotimes [i (alength buffers)]
    (let [^ByteBuffer bb (aget buffers i)]
      (while (.hasRemaining bb) (.write ch bb)))))

(defn- write-gather-all! [^SocketChannel ch buffers]
  (loop []
    (.write ch buffers)
    (when (any-remaining? buffers) (recur))))

(defn- repeated-payload ^bytes [^bytes payload iterations]
  (let [n (alength payload)
        result (byte-array (* n iterations))]
    (dotimes [i iterations]
      (System/arraycopy payload 0 result (* i n) n))
    result))

(defn- crc32 [^bytes bytes]
  (let [crc (CRC32.)]
    (.update crc bytes 0 (alength bytes))
    (.getValue crc)))

(defn- run-once [mode iterations body-bytes body-segments collect?]
  (let [payload (payload body-bytes)
        expected (repeated-payload payload iterations)
        received (byte-array (alength expected))
        source-buffers (buffers payload body-bytes body-segments)
        ^ServerSocketChannel server (ServerSocketChannel/open)]
    (try
      (.bind server (InetSocketAddress. "127.0.0.1" 0))
      (let [ready (promise)
            drained
            (future
              (let [^SocketChannel peer (.accept server)
                    bb (ByteBuffer/wrap received)]
                (deliver ready true)
                (try
                  (loop [n 0]
                    (if (.hasRemaining bb)
                      (let [read (.read peer bb)]
                        (when (neg? read)
                          (throw (ex-info "peer closed before the payload drained"
                                          {:expected (alength expected) :actual n})))
                        (recur (+ n read)))
                      n))
                  (finally (.close peer)))))
            ^SocketChannel client (SocketChannel/open (.getLocalAddress server))]
        (try
          @ready
          (when collect? (System/gc))
          (let [measurement
                (prof/measure*
                 (fn []
                   (dotimes [_ iterations]
                     (rewind-all! source-buffers)
                     (if (= mode :gather)
                       (write-gather-all! client source-buffers)
                       (write-scalar-all! client source-buffers)))
                   (.shutdownOutput client)))
                actual @drained
                mismatch (Arrays/mismatch expected received)
                expected-digest (crc32 expected)
                actual-digest (crc32 received)]
            (when-not (and (= actual (alength expected))
                           (= mismatch -1)
                           (= expected-digest actual-digest))
              (throw (ex-info "gather benchmark byte verification failed"
                              {:mode mode :expected-bytes (alength expected)
                               :actual-bytes actual :mismatch mismatch
                               :expected-digest expected-digest
                               :actual-digest actual-digest})))
            (assoc measurement :verified true :bytes actual :digest actual-digest))
          (finally (.close client))))
      (finally (.close server)))))

(defn- median [xs]
  (let [ordered (vec (sort xs))]
    (nth ordered (quot (count ordered) 2))))

(defn- spread-pct [xs]
  (let [m (double (median xs))]
    (if (zero? m) 0.0 (* 100.0 (/ (- (apply max xs) (apply min xs)) m)))))

(defn- mad-pct [xs]
  (let [m (double (median xs))
        mad (median (map #(Math/abs (- (double %) m)) xs))]
    (if (zero? m) 0.0 (* 100.0 (/ mad m)))))

(defn- iterations-for [target-bytes max-iterations body-bytes]
  (let [bytes-per-response (alength (payload body-bytes))]
    (max 16 (min max-iterations (quot target-bytes bytes-per-response)))))

(defn- sample-record [round case-index order mode iterations body-bytes
                      body-segments measurement]
  (let [real-ns (* 1000000.0 (:real-ms measurement))
        cpu-ns (* 1000000.0 (:cpu-ms measurement))
        allocated (:allocated-bytes measurement)]
    (array-map
     :type :sample :round round :case case-index :order order :mode mode
     :body-bytes body-bytes :body-segments body-segments
     :wire-segments (inc body-segments) :iterations iterations
     :wire-bytes (:bytes measurement) :digest (:digest measurement)
     :verified (:verified measurement)
     :real-ns-per-response (/ real-ns iterations)
     :cpu-ns-per-response (/ cpu-ns iterations)
     ;; profile-stats is process-wide, so this includes allocations made by the
     ;; receiver while the sender is timed. Setup and byte verification are out.
     :process-allocated-bytes allocated
     :process-allocated-bytes-per-response (/ (double allocated) iterations)
     :gc-count (:gc-count measurement) :gc-ms (:gc-ms measurement))))

(defn- summaries [samples cases]
  (doseq [[case-index [body-bytes body-segments]] (map-indexed vector cases)]
    (let [for-mode (fn [mode]
                     (filter #(and (= case-index (:case %)) (= mode (:mode %))) samples))
          scalar (for-mode :scalar)
          gather (for-mode :gather)
          scalar-times (map :real-ns-per-response scalar)
          gather-times (map :real-ns-per-response gather)
          scalar-allocs (map :process-allocated-bytes-per-response scalar)
          gather-allocs (map :process-allocated-bytes-per-response gather)
          scalar-median (median scalar-times)
          gather-median (median gather-times)
          ratio (/ (double gather-median) (double scalar-median))
          scalar-mad (mad-pct scalar-times)
          gather-mad (mad-pct gather-times)
          delta-pct (* 100.0 (Math/abs (- ratio 1.0)))
          ;; A deliberately conservative descriptive label, not a hypothesis
          ;; test: a median gap inside twice the noisier arm's MAD is noise.
          noise-floor-pct (* 2.0 (max scalar-mad gather-mad))
          verdict (if (<= delta-pct noise-floor-pct)
                    :noise
                    (if (< ratio 1.0) :gather :scalar))]
      (prn
       (array-map
        :type :summary :case case-index :body-bytes body-bytes
        :body-segments body-segments :wire-segments (inc body-segments)
        :rounds (count scalar)
        :scalar-median-real-ns scalar-median :gather-median-real-ns gather-median
        :gather-over-scalar ratio :winner (if (< ratio 1.0) :gather :scalar)
        :median-delta-pct delta-pct :noise-floor-pct noise-floor-pct
        :verdict verdict :scalar-mad-pct scalar-mad :gather-mad-pct gather-mad
        :scalar-spread-pct (spread-pct scalar-times)
        :gather-spread-pct (spread-pct gather-times)
        :scalar-median-process-allocated-bytes (median scalar-allocs)
        :gather-median-process-allocated-bytes (median gather-allocs))))))

(defn -main [& [rounds target-mib max-iterations]]
  (let [rounds (Long/parseLong (or rounds "7"))
        target-mib (Long/parseLong (or target-mib "4"))
        max-iterations (Long/parseLong (or max-iterations "30000"))
        target-bytes (* target-mib 1024 1024)
        cases (vec (for [body-bytes body-sizes body-segments body-segment-counts]
                     [body-bytes body-segments]))
        samples (atom [])]
    (prn (array-map :type :config :rounds rounds
                    :target-bytes-per-sample target-bytes
                    :max-iterations max-iterations :body-sizes body-sizes
                    :body-segment-counts body-segment-counts
                    :poller (or (System/getenv "JOLT_IO_POLLER") :default)))
    (doseq [[body-bytes body-segments] cases mode [:scalar :gather]]
      (run-once mode
                (min 64 (iterations-for target-bytes max-iterations body-bytes))
                body-bytes body-segments false))
    (dotimes [round rounds]
      (doseq [[case-index [body-bytes body-segments]] (map-indexed vector cases)]
        (let [iterations (iterations-for target-bytes max-iterations body-bytes)
              modes (if (even? (+ round case-index))
                      [:scalar :gather]
                      [:gather :scalar])]
          (doseq [[order mode] (map-indexed vector modes)]
            (let [record (sample-record
                          round case-index order mode iterations body-bytes body-segments
                          (run-once mode iterations body-bytes body-segments true))]
              (swap! samples conj record)
              (prn record)
              (flush))))))
    (summaries @samples cases)
    (shutdown-agents)))

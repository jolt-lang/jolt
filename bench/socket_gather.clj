(ns socket-gather
  "Loopback diagnostic for SocketChannel's scalar and gathering write paths.

  This is deliberately not a scorecard row: it measures the socket, poller and
  kernel together. Compare the interleaved rows on one checkout and host.

    target/release/jolt -m socket-gather [iterations] [body-bytes]"
  (:import (java.net InetSocketAddress)
           (java.nio ByteBuffer)
           (java.nio.channels ServerSocketChannel SocketChannel)))

(def ^bytes response-head
  (.getBytes "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n" "US-ASCII"))

(defn- write-all! [^SocketChannel ch ^ByteBuffer bb]
  (while (.hasRemaining bb) (.write ch bb)))

(defn- write-gather-all! [^SocketChannel ch buffers]
  (loop []
    (.write ch buffers)
    (when (some #(.hasRemaining ^ByteBuffer %) buffers)
      (recur))))

(defn- once [mode iterations body-bytes]
  (let [^ServerSocketChannel server (ServerSocketChannel/open)]
    (try
      (.bind server (InetSocketAddress. "127.0.0.1" 0))
      (let [total (* iterations (+ (alength response-head) body-bytes))
            drained
            (future
              (let [^SocketChannel peer (.accept server)
                    bb (ByteBuffer/allocate 65536)]
                (try
                  (loop [n 0]
                    (if (= n total)
                      n
                      (let [read (.read peer bb)]
                        (when (neg? read)
                          (throw (ex-info "peer closed before the payload drained"
                                          {:expected total :actual n})))
                        (.clear bb)
                        (recur (+ n read)))))
                  (finally (.close peer)))))
            ^SocketChannel client (SocketChannel/open (.getLocalAddress server))
            head (ByteBuffer/wrap response-head)
            body (ByteBuffer/wrap (byte-array body-bytes))
            buffers (into-array ByteBuffer [head body])]
        (try
          (let [started (System/nanoTime)]
            (dotimes [_ iterations]
              (.rewind head)
              (.rewind body)
              (if (= mode :gather)
                (write-gather-all! client buffers)
                (do (write-all! client head) (write-all! client body))))
            (.shutdownOutput client)
            (let [elapsed (- (System/nanoTime) started)]
              (when-not (= total @drained)
                (throw (ex-info "receiver byte count differs" {:expected total
                                                                :actual @drained})))
              (quot elapsed iterations)))
          (finally (.close client))))
      (finally (.close server)))))

(defn -main [& [iterations body-bytes]]
  (let [iterations (Long/parseLong (or iterations "20000"))
        body-bytes (Long/parseLong (or body-bytes "1024"))]
    ;; First pair warms the compiler, socket code and allocator. The next pairs
    ;; stay interleaved so host load does not systematically favor one path.
    (once :scalar (min iterations 2000) body-bytes)
    (once :gather (min iterations 2000) body-bytes)
    (dotimes [_ 5]
      (println "scalar" (once :scalar iterations body-bytes) "ns/response")
      (println "gather" (once :gather iterations body-bytes) "ns/response"))
    (shutdown-agents)))

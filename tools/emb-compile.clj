(ns emb-compile
  "jolt-emb source->IR->C front end.

  Reads a Jolt/Clojure source file, analyzes every top-level form with the
  portable analyzer (jolt.analyzer/analyze over a jolt.host ctx), and emits C for
  an embedded target with jolt.backend-c. This is the front end that turns real
  source into firmware — the hand-built IR in tools/emb-build.clj was the
  bootstrap demo; this compiles actual .jolt/.clj programs.

  Inputs (env):
    JOLT_EMB_SRC     source file to compile
    JOLT_EMB_TARGET  host | arduino | esp32 | baremetal (default host)
    JOLT_EMB_OUT     output .c path (default /tmp/jolt-emb-compiled.c)

  The (ns ...) form is honored for the compilation namespace but not analyzed as
  code (it is a directive); its :require/:use clauses are not processed — the M1
  embedded subset uses only the built-in clojure.core primitives, which resolve
  implicitly."
  (:require [jolt.host :as host]
            [jolt.analyzer :as analyzer]
            [jolt.backend-c :as backend]))

(defn- source->ir [src ns-box]
  ;; Read top-level forms with the jolt reader; (read rdr nil :eof) yields :eof
  ;; at end of input.
  (let [rdr (java.io.StringReader. src)
        out (transient [])]
    (loop []
      (let [f (read rdr nil :eof)]
        (when (not= f :eof)
          (if (and (seq? f) (= 'ns (first f)) (seq (rest f)))
            ;; (ns name ...) — record the namespace, skip the directive itself.
            (let [nm (second f)]
              (reset! ns-box (when nm (str nm))))
            (conj! out f))
          (recur))))
    (persistent! out)))

(defn- compile-source [src target]
  (let [ns-box (atom nil)
        forms (source->ir src ns-box)
        ns-name (or @ns-box "user")
        ctx (host/ctx-for-ns ns-name)]
    ;; Target primitives the embedded backend lowers inline (jolt.backend-c's
    ;; prims table): declared in the compile ns so the analyzer resolves them
    ;; as vars. They are not jolt.core — memory-mapped I/O is a target
    ;; concept, so they must not leak into the JVM language.
    (doseq [nm ["mmio-read" "mmio-write"]]
      (host/host-intern! ctx ns-name nm))
    (mapv #(analyzer/analyze ctx %) forms)))

(let [src-path (or (System/getenv "JOLT_EMB_SRC") "/home/jm/projects/jolt/jolt-lang/emb/demo/hello.jolt")
      target (keyword (or (System/getenv "JOLT_EMB_TARGET") "host"))
      out (or (System/getenv "JOLT_EMB_OUT") "/tmp/jolt-emb-compiled.c")
      src (slurp src-path)
      ir (compile-source src (atom nil))
      c (backend/emit-program ir target)]
  (spit out c)
  (println "emb-compile:" (count ir) "forms ->" target "->" out))

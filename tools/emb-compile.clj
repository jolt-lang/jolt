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
  code (it is a directive). Its :require/:use clauses ARE processed for FFI
  declarations: a required namespace such as [pid.ffi] resolves to a sibling
  file (pid/ffi.jolt, relative to this source's directory) whose top-level forms
  are inlined before analysis, making its (def-ffi ...) signature table and
  (def-ffn ...) bindings available here. No other namespaces are loaded — the M1
  embedded subset otherwise uses only the built-in clojure.core primitives, which
  resolve implicitly."
  (:require [clojure.string :as str]
            [jolt.host :as host]
            [jolt.analyzer :as analyzer]
            [jolt.backend-c :as backend]))

(defn- read-forms [src]
  ;; Read top-level forms with the jolt reader; (read rdr nil :eof) yields :eof
  ;; at end of input.
  (let [rdr (java.io.StringReader. src)]
    (loop [f (read rdr nil :eof) acc []]
      (if (= f :eof) (vec acc) (recur (read rdr nil :eof) (conj acc f))))))

(defn- ns-form? [f] (and (seq? f) (= 'ns (first f)) (seq (rest f))))

(defn- leading-symbols [v]
  ;; The leading symbols of a :require/:use clause vector, stopping at the first
  ;; non-symbol (:as/:refer modifiers). [pid.ffi] -> (pid.ffi);
  ;; [a b :refer [c]] -> (a b).
  (loop [x v acc []]
    (cond
      (empty? x) acc
      (symbol? (first x)) (recur (rest x) (conj acc (first x)))
      :else acc)))

(defn- ns-requires [ns-form]
  ;; The namespace symbols a (ns ...) form :require/:use's, across all its
  ;; clause lists: (ns pid-demo (:require [pid.ffi])) -> (pid.ffi).
  (when ns-form
    (loop [clauses (rest (rest ns-form)) acc []]
      (cond
        (empty? clauses) acc
        (seq? (first clauses))
        (let [clause (first clauses)]
          (recur (rest clauses)
                 (if (#{:require :use} (first clause))
                   (into acc (mapcat leading-symbols (rest clause)))
                   acc)))
        :else (recur (rest clauses) acc)))))

(defn- require-file [sym src-dir]
  ;; Resolve a required namespace to a sibling file: pid.ffi ->
  ;; <src-dir>/pid/ffi.jolt.
  (let [f (java.io.File. src-dir (str (str/replace (name sym) "." "/") ".jolt"))]
    (when (.isFile f) f)))

(defn- src-dir [src-path]
  (let [f (java.io.File. src-path)]
    (.getAbsolutePath (or (.getParentFile f) (java.io.File. ".")))))

;; ---- FFI binding sugar -----------------------------------------------------
;; (def-ffi '{name {:c-symbol "..." :argtypes [...] :rettype ...} ...}) declares a
;; signature table, and (def-ffn name) binds one entry:
;;
;;   (def-ffi '{pid-compute {:c-symbol "je_pid_compute"
;;                           :argtypes [:double :double] :rettype :double}})
;;   (def-ffn pid-compute)
;;
;; The embedded analyzer does not macroexpand macros defined in source (that
;; machinery lives in the full host runtime), so this sugar is handled here in
;; the front end instead: tables are collected, and each (def-ffn name) is
;; rewritten to the plain (def name (jolt.ffi/__cfn "sym" argtypes ret)) form the
;; analyzer already understands. The emitted C is identical to writing __cfn by
;; hand — this is purely a readability aid at the source level.

(defn- ffi-table-form? [f] (and (seq? f) (= 'def-ffi (first f))))
(defn- ffi-def-form?  [f] (and (seq? f) (= 'def-ffn  (first f))))

(defn- ffi-table-map [f]
  (let [m (second f)]
    (if (and (seq? m) (= 'quote (first m))) (second m) m)))

(defn- preprocess-ffi [forms]
  (let [sigs (reduce (fn [acc f]
                       (if (ffi-table-form? f)
                         (let [m (ffi-table-map f)]
                           (when-not (map? m)
                             (throw (ex-info "def-ffi expects a map of name -> {:c-symbol .. :argtypes .. :rettype ..}" {})))
                           (merge acc m))
                         acc))
                     {} forms)]
    (mapv (fn [f]
            (if (ffi-def-form? f)
              (let [nm (second f)
                    {:keys [c-symbol argtypes rettype] :as s} (get sigs nm)]
                (when-not s
                  (throw (ex-info (str "def-ffn: no def-ffi signature for " nm
                                       (when (seq sigs)
                                         (str " (known: " (sort (map str (keys sigs))) ")")))
                                  {})))
                (when-not (and (string? c-symbol) (sequential? argtypes) rettype)
                  (throw (ex-info (str "def-ffi: bad signature for " nm ": " (pr-str s)) {:sig s})))
                (list 'def nm (list (symbol "jolt.ffi" "__cfn") c-symbol argtypes rettype)))
              f))
          (remove ffi-table-form? forms))))

(defn- compile-source [src src-path]
  (let [forms (read-forms src)
        ns-form (first (filter ns-form? forms))
        body (remove ns-form? forms)
        ns-name (or (when ns-form (str (second ns-form))) "user")
        ;; Inline the top-level forms of any required FFI-declaration namespace
        ;; (resolved as a sibling file) ahead of this source's own body, so its
        ;; (def-ffi ...) signature table and (def-ffn ...) bindings are in scope
        ;; here. A require that resolves to no file is ignored.
        required (mapcat (fn [sym]
                           (let [f (require-file sym (src-dir src-path))]
                             (when f (remove ns-form? (read-forms (slurp f))))))
                         (ns-requires ns-form))
        ir-forms (preprocess-ffi (vec (concat required body)))
        ctx (host/ctx-for-ns ns-name)]
    ;; Target primitives the embedded backend lowers inline (jolt.backend-c's
    ;; prims table): declared in the compile ns so the analyzer resolves them
    ;; as vars. They are not jolt.core — memory-mapped I/O is a target
    ;; concept, so they must not leak into the JVM language.
    (doseq [nm ["mmio-read" "mmio-write"]]
      (host/host-intern! ctx ns-name nm))
    (mapv #(analyzer/analyze ctx %) ir-forms)))

(let [src-path (or (System/getenv "JOLT_EMB_SRC") (throw (ex-info "JOLT_EMB_SRC not set" {})))
      target (keyword (or (System/getenv "JOLT_EMB_TARGET") "host"))
      out (or (System/getenv "JOLT_EMB_OUT") "/tmp/jolt-emb-compiled.c")
      src (slurp src-path)
      ir (compile-source src src-path)
      c (backend/emit-program ir target)]
  (spit out c)
  (println "emb-compile:" (count ir) "forms ->" target "->" out))

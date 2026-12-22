(ns emb-build
  "IR builder for jolt-emb. Reads JOLT_EMB_TARGET (host|arduino|esp32|baremetal)
  and JOLT_EMB_OUT (output .c path), emits the target C via jolt.backend-c.
  The M1 program is hand-built IR; a source->IR front end is the next layer."
  (:require [jolt.ir :as ir]
            [jolt.backend-c :as bc]
            [clojure.string :as str]
            [clojure.java.io :as io]))

(defn- call [f & args] (ir/invoke f (vec args)))
(defn- core [nm] (ir/var-ref 'clojure.core nm))
(defn- println-call [arg] (call (core 'println) arg))

;; (println 42) (println (+ 40 2)) — the M1 demo program.
(def forms
  [(println-call (ir/const 42))
   (println-call (call (core '+) (ir/const 40) (ir/const 2)))])

(def target (keyword (or (System/getenv "JOLT_EMB_TARGET") "host")))
(def out (or (System/getenv "JOLT_EMB_OUT") "/tmp/jolt-emb-prog.c"))

(spit out (bc/emit-program forms target))
(println "jolt-emb: emitted" target "->" out)

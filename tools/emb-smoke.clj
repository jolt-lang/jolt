;; jolt.backend-c + emb/runtime end-to-end proof: hand-built IR -> C -> cc -> run.
;; Run from the repo root:  jolt run tools/emb-smoke.clj
(ns emb-smoke
  (:require [jolt.ir :as ir]
            [jolt.backend-c :as bc]
            [clojure.string :as str]
            [clojure.java.shell :as sh]))

(defn- call [f & args] (ir/invoke f (vec args)))
(defn- core [nm] (ir/var-ref 'clojure.core nm))
(defn- println-call [arg] (call (core 'println) arg))

;; (defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(def fib-def
  (ir/def-node 'user 'fib
    (ir/fn-node 'fib [{:params ['n]
                      :body (ir/if-node
                             (call (core '<) (ir/local 'n) (ir/const 2))
                             (ir/local 'n)
                             (call (core '+)
                                   (call (ir/var-ref 'user 'fib)
                                         (call (core '-') (ir/local 'n) (ir/const 1)))
                                   (call (ir/var-ref 'user 'fib)
                                         (call (core '-') (ir/local 'n) (ir/const 2)))))}])))
(def fib-call (println-call (call (ir/var-ref 'user 'fib) (ir/const 10))))

;; (println (loop [i 0 acc 0] (if (< i 5) (recur (+ i 1) (+ acc i)) acc)))
(def loop-demo
  (println-call
    {:op :loop
     :bindings [['i (ir/const 0)] ['acc (ir/const 0)]]
     :body (ir/if-node
            (call (core '<) (ir/local 'i) (ir/const 5))
            {:op :recur
             :args [(call (core '+) (ir/local 'i) (ir/const 1))
                    (call (core '+) (ir/local 'acc) (ir/local 'i))]}
            (ir/local 'acc))}))

;; ((fn [x] (fn [y] (+ x y))) 3 4)  — nested closure capture
(def closure-demo
  (println-call
    (call
      (call
        (ir/fn-node nil [{:params ['x]
                          :body (ir/fn-node nil
                                  [{:params ['y]
                                    :body (call (core '+) (ir/local 'x) (ir/local 'y))}])}])
        (ir/const 3))
      (ir/const 4))))

;; (def f3 (fn [x] (fn [y] (+ x y)))) followed by ((f3 3) 4) — closure via a global
(def f3-def
  (ir/def-node 'user 'f3
    (ir/fn-node 'f3 [{:params ['x]
                      :body (ir/fn-node nil
                              [{:params ['y]
                                :body (call (core '+) (ir/local 'x) (ir/local 'y))}])}])))
(def f3-call (println-call (call (call (ir/var-ref 'user 'f3) (ir/const 3)) (ir/const 4))))

(def v123 (ir/vector-node [(ir/const 1) (ir/const 2) (ir/const 3)]))
(def m-a1 (ir/map-node [[(ir/const :a) (ir/const 1)]]))

(def forms
  [fib-def fib-call
   loop-demo
   closure-demo
   f3-def f3-call
   (println-call v123)
   (println-call m-a1)
   (println-call (ir/const :kw))
   (println-call (ir/const "s"))
   (println-call (call (core (symbol "/")) (ir/const 7) (ir/const 2)))
   (println-call (call (core 'quot) (ir/const 7) (ir/const 2)))
   (println-call (call (core 'count) v123))
   (println-call (call (core 'nth) v123 (ir/const 1)))
   (println-call (call (core 'get) m-a1 (ir/const :a)))
   (println-call (call (core 'assoc) m-a1 (ir/const :b) (ir/const 2)))])

(def expected
  "55\n10\n7\n7\n[1 2 3]\n{:a 1}\n:kw\ns\n3.5\n3\n3\n2\n1\n{:a 1 :b 2}\n")

(let [c (bc/emit-program forms)
      _ (spit "/tmp/emb-smoke.c" c)
      cc (sh/sh "cc" "-std=c11" "-Wno-unused-variable" "-I" "emb/runtime"
                "/tmp/emb-smoke.c" "emb/runtime/jolt_emb.c" "emb/bsp/bsp_host.c"
                "-o" "/tmp/emb-smoke")]
  (when (not= 0 (:exit cc))
    (println "COMPILE FAILED:\n" (:err cc) "\n--- generated C ---\n" c)
    (System/exit 1))
  (let [run (sh/sh "/tmp/emb-smoke")]
    (when (not= 0 (:exit run))
      (println "RUN FAILED (exit" (:exit run) "):\n" (:out run) (:err run))
      (System/exit 1))
    (if (= expected (:out run))
      (println "PASS — all" (count (str/split-lines expected)) "checks")
      (do (println "FAIL\nexpected:\n" expected "got:\n" (:out run))
          (System/exit 1)))))

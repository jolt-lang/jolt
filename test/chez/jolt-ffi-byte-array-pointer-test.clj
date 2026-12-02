(ns jolt-ffi-byte-array-pointer-test
  (:require [jolt.ffi :as ffi]
            [jolt.fibers :as fib]))

(def failures (atom []))

(defmacro check [label expr]
  `(when-not ~expr (swap! failures conj ~label)))

;; Timer preemption may arrive anywhere in an ordinary callback. The counted
;; scope must defer it rather than retire the pointer before the callback runs.
(let [a (byte-array [0])
      calls (atom 0)]
  (dotimes [i 32]
    (fib/join
     (fib/spawn
      (fn []
        (ffi/with-byte-array-pointer
         a
         (fn [p _]
           ;; Enough managed work to cross scheduler ticks on a busy runner.
           (loop [n 0 x 0]
             (if (< n 20000)
               (recur (inc n) (bit-xor x n))
               (do (ffi/write p :uint8 i)
                   (swap! calls inc))))))))))
  (check "ordinary fiber loans survive scheduler preemption"
         (and (= 32 @calls) (= 31 (bit-and 0xff (aget a 0))))))

;; A fiber park leaves the dynamic extent that owns the native pointer. Cleanup
;; must unlock the backing, and attempting to resume must fail before callback
;; code can observe the retired address.
(let [a (byte-array [1 2])
      resumed? (atom false)
      result
      (try
        (fib/join
         (fib/spawn
          (fn []
            (ffi/with-byte-array-pointer
             a 0 2
             (fn [p _]
               (ffi/write p :uint8 202)
               (fib/yield)
               (reset! resumed? true))))))
        :did-not-throw
        (catch Throwable e
          [(.getName (class e)) (ex-message e)]))]
  (check (str "parked callback cleanup and rejection: "
              (pr-str {:result result :bytes (vec a) :resumed? @resumed?}))
         (and (= "java.lang.RuntimeException" (first result))
              (.contains ^String (second result)
                         "a fiber cannot leave the CPU while its carrier holds a counted lock")
              (= [-54 2] (vec a))
              (false? @resumed?))))

(if (empty? @failures)
  (do (println "JOLT-FFI-BYTE-ARRAY-POINTER-TEST OK")
      (flush)
      (System/exit 0))
  (do (doseq [failure @failures] (println "FAIL:" failure))
      (flush)
      (System/exit 1)))

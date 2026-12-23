;; Regions whose compile once never finished, run by native-terminates-smoke.sh
;; under a time limit: a compile that hangs inside MIR holds the process, so no
;; timeout in here could report it. One line per region, "<label> <answer>".
(ns native-terminates
  (:require [jolt.native :refer [native native-fn]]))

(defn show [label x] (println label x) (flush))

;; the range analysis (jolt.native.range): a bound widened to the long range's
;; end came back in by one each round
(defn hop [n]
  (native [^long n]
    (loop [x 0 k 0] (if (< k n) (recur (if (> x 100) (dec x) (+ x 10)) (inc k)) x))))
(show "a variable that climbs and steps back:" (mapv hop [0 5 11 12 300]))
(defn bounce [n]
  (native [^long n]
    (loop [i 0 dir 1 p 0]
      (if (< i n)
        (if (> p 10) (recur (inc i) dir (dec p)) (recur (inc i) dir (+ p 3)))
        (* dir p)))))
(show "the same by two recurs:" (mapv bounce [0 1 4 5 6 7]))

;; MIR's GVN (host/chez/mir-patches/0004): a loop behind a branch it folded
;; away. A constant test, one through native-fn, and a :specialize constant.
(defn dead-loop [m]
  (native [^long m]
    (let [z 0]
      (if (> z 0)
        (loop [i 0 s 0] (if (< i 100) (recur (inc i) (if (< s m) (+ i 1) s)) s))
        m))))
(show "a loop behind a false test:" (dead-loop 7))
(show "the same through native-fn:"
      ((native-fn '[^long m] '((let [z 0]
                                 (if (> z 0)
                                   (loop [i 0 s 0] (if (< i 100) (recur (inc i) (if (< s m) (+ i 1) s)) s))
                                   m))))
       8))
(defn spec-loop [z m]
  (native ^{:specialize [z]} [^long z ^long m]
    (if (> z 0)
      (loop [i 0 s 0] (if (< i 100) (recur (inc i) (if (< s m) (+ i 1) s)) s))
      m)))
(show "a loop a specialized value rules out:" (mapv #(spec-loop % 200) [0 1 -1 0]))

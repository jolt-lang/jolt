NS=${NS:-80}; FNS=${FNS:-60}
gen() {
  d="$1"
  mkdir -p "$d/src/workload"
  echo '{:paths ["src"]}' > "$d/deps.edn"
  cat > "$d/src/workload/common.clj" <<'CLJ'
(ns workload.common)
(defn mix [n k] (mod (+ (* n 31) (* k 17) 7) 1000003))
(defn step-sum [xs] (reduce + 0 xs))
CLJ
  cat > "$d/src/workload/macros.clj" <<'CLJ'
(ns workload.macros)
(defmacro defstep [name args & body]
  `(defn ~name ~args (mod (do ~@body) 1000003)))
CLJ
  cat > "$d/src/workload/compute.clj" <<'CLJ'
(ns workload.compute)
(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(defn kernel [n]
  (+ (fib n)
     (reduce (fn [acc x] (if (odd? x) (+ acc (* x x)) (- acc x))) 0 (range 200000))))
CLJ
  i=0
  while [ "$i" -lt "$NS" ]; do
    f="$d/src/workload/leaf$i.clj"
    {
      echo "(ns workload.leaf$i"
      echo "  (:require [workload.common :as c] [workload.macros :refer [defstep]]))"
      echo "(defrecord P$i [x y])"
      j=0
      while [ "$j" -lt "$FNS" ]; do
        case $((j % 5)) in
          0) echo "(defn f$j [n] (mod (+ (c/mix n $j) (count (str n \"-\" $j))) 1000003))" ;;
          1) echo "(defn f$j [n] (mod (reduce (fn [acc x] (bit-xor acc (* x $j))) n (range 8)) 1000003))" ;;
          2) echo "(defn f$j [n] (let [m {:a n :b $j} p (->P$i n $j)] (mod (+ (:a m) (get m :b 0) (:y p) (count (keys m))) 1000003)))" ;;
          3) echo "(defn f$j [n] (loop [i 0 acc n] (if (< i 5) (recur (inc i) (+ acc (c/mix i $j))) (mod acc 1000003))))" ;;
          4) echo "(defn f$j [n] (mod (apply + n (map inc (filter odd? (range $j)))) 1000003))" ;;
        esac
        j=$((j + 1))
      done
      echo "(defstep s$i [x] (c/mix x $i))"
      printf "(defn entry [seed] (-> seed"
      j=0
      while [ "$j" -lt "$FNS" ]; do printf " f$j"; j=$((j + 1)); done
      echo " s$i))"
    } > "$f"
    i=$((i + 1))
  done
  {
    echo "(ns workload.main"
    printf "  (:require [workload.compute :as k]"
    i=0
    while [ "$i" -lt "$NS" ]; do printf " workload.leaf$i"; i=$((i + 1)); done
    echo "))"
    echo "(defn run [seed]"
    printf "  (mod (+"
    i=0
    while [ "$i" -lt "$NS" ]; do printf " (workload.leaf$i/entry seed)"; i=$((i + 1)); done
    echo ") 1000003))"
    echo "(defn compute [n] (k/kernel n))"
  } > "$d/src/workload/main.clj"
}
gen "$1"

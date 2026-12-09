#!/bin/sh
# Load and run times across the AOT cache's life cycle, on a generated project.
#
# The project: NS leaf namespaces of FNS fns each, all requiring one inert
# shared namespace (workload.common), one macro namespace (workload.macros)
# and one compute namespace (workload.compute); workload.main requires them all.
# Each sequence starts from an empty cache and runs, in order:
#
#   nocache   JOLT_AOT_CACHE=0: every form read, analyzed and run each start
#   miss      an empty cache: the first run of the project
#   miss2     the second run: a namespace's second miss under one key emits
#             and publishes its artifact (loader.ss aot-two-stage?)
#   hit       nothing changed since then
#   leaf      one leaf's body edited
#   common    the shared namespace's body edited (inert: narrowing keeps its
#             consumers' entries)
#   macro     the macro namespace edited (every consumer misses)
#
# Each edit is followed by a second run as well (leaf2, common2, macro2), where
# what the edit made miss is published. With JOLT_AOT_TWO_STAGE=0 the first
# miss publishes, and each *2 row is a hit.
#
# For each run it reports the process wall time, the time to require
# workload.main (load), the time of a checksum over every leaf (run), and a
# compute kernel after the load (compute: fib and a reduce, in a namespace
# that a miss loads on Tier-0, so hot code there runs as Tier-0 tiers it up).
# `settle` is how long the detached AOT worker took to finish compiling after
# the process exited. JOLT_TIERUP_THRESHOLD passes through (0: no tier-up).
#
#   bench/tier0-matrix.sh                  # NS=40 FNS=40 REPS=3
#   NS=80 FNS=60 REPS=5 bench/tier0-matrix.sh
#   JOLT_BIN=path/to/jolt bench/tier0-matrix.sh
set -e

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(CDPATH= cd -- "$script_dir/.." && pwd)
jolt="${JOLT_BIN:-$root/target/release/jolt}"
[ -x "$jolt" ] || { echo "error: no jolt at $jolt (make testbin, or set JOLT_BIN)" >&2; exit 1; }
NS="${NS:-40}"
FNS="${FNS:-40}"
REPS="${REPS:-3}"
FIB_N="${FIB_N:-25}"

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# --- the project -------------------------------------------------------------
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

# Edits that keep every answer the same, so a checksum still checks.
edit_leaf()   { sed -i.bak 's/^(defn f0 \[n\] (mod (+ /(defn f0 [n] (mod (+ 0 /' "$1/src/workload/leaf0.clj"; }
edit_common() { sed -i.bak 's/(mod (+ (\* n 31)/(mod (+ 0 (* n 31)/' "$1/src/workload/common.clj"; }
edit_macro()  { sed -i.bak 's/(mod (do ~@body) 1000003)/(mod (+ 0 (do ~@body)) 1000003)/' "$1/src/workload/macros.clj"; }

expr="(def t0 (System/nanoTime))
(require (quote workload.main))
(def t1 (System/nanoTime))
(def r (workload.main/run 42))
(def t2 (System/nanoTime))
(def k (workload.main/compute $FIB_N))
(def t3 (System/nanoTime))
(printf \"BENCH load=%.3f run=%.3f compute=%.3f chk=%s/%s\n\"
        (/ (- t1 t0) 1e9) (/ (- t2 t1) 1e9) (/ (- t3 t2) 1e9) r k)"

now() { date +%s.%N; }
# only this run's worker: its manifest lives under the run's cache dir (an
# nREPL session elsewhere keeps a worker of its own alive)
wait_workers() {
  while pgrep -f -- "--aot-worker $1" >/dev/null 2>&1; do sleep 0.1; done
}

# one run: prints "wall load run compute settle chk"
run_one() {
  dir="$1"; cache="$2"; nocache="$3"
  t0=$(now)
  out=$(
    cd "$dir"
    if [ "$nocache" = 1 ]; then export JOLT_AOT_CACHE=0; else unset JOLT_AOT_CACHE; fi
    JOLT_CACHE_DIR="$cache" "$jolt" -e "$expr" 2>&1
  ) || { echo "FAIL: $out" >&2; exit 1; }
  t1=$(now)
  wait_workers "$cache"
  t2=$(now)
  line=$(echo "$out" | grep '^BENCH') || { echo "FAIL: no BENCH line: $out" >&2; exit 1; }
  echo "$line" | awk -v t0="$t0" -v t1="$t1" -v t2="$t2" 'BEGIN { w = t1 - t0; s = t2 - t1 } {
    for (i = 2; i <= NF; i++) { split($i, kv, "="); v[kv[1]] = kv[2] }
    printf "%.3f %s %s %s %.3f %s\n", w, v["load"], v["run"], v["compute"], s, v["chk"] }'
}

# a failed run must stop the bench: assigned, not interpolated into an echo
rec() {
  r=$(run_one "$proj" "$cache" "$2")
  echo "$1 $r" >> "$results"
}

results="$work/results"
: > "$results"
gen "$work/pristine"
lines=$(cat "$work/pristine"/src/workload/*.clj | wc -l | tr -d ' ')
echo "project: $NS leaf namespaces x $FNS fns, $lines lines; fib $FIB_N; $REPS reps; $jolt"

rep=1
while [ "$rep" -le "$REPS" ]; do
  proj="$work/p-$rep"; cache="$work/c-$rep"
  cp -R "$work/pristine" "$proj"; mkdir -p "$cache"
  rec nocache 1
  rec miss 0
  rec miss2 0
  rec hit 0
  edit_leaf "$proj";   rec leaf 0;   rec leaf2 0
  edit_common "$proj"; rec common 0; rec common2 0
  edit_macro "$proj";  rec macro 0;  rec macro2 0
  echo "rep $rep done" >&2
  rep=$((rep + 1))
done

# checksums must agree across every cell
nchk=$(awk '{print $7}' "$results" | sort -u | wc -l | tr -d ' ')
[ "$nchk" = 1 ] || { echo "FAIL: checksums differ:"; cat "$results"; exit 1; }

# medians per scenario
printf "\n%-8s %8s %8s %8s %8s %8s\n" scenario wall load run compute settle
med() { awk -v c="$1" '{print $c}' "$work/cell" | sort -n | awk '{a[NR]=$1} END {print a[int((NR+1)/2)]}'; }
for sc in nocache miss miss2 hit leaf leaf2 common common2 macro macro2; do
  awk -v s="$sc" '$1 == s' "$results" > "$work/cell"
  printf "%-8s %8s %8s %8s %8s %8s\n" "$sc" "$(med 2)" "$(med 3)" "$(med 4)" "$(med 5)" "$(med 6)"
done

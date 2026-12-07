#!/bin/sh
# Tier-0 cold-start, memory, phase-breakdown, SCI, and hot-loop benchmark.
#
# Compares JOLT_TIER0=1 (default trace & JOLT_TRACE=0) vs JOLT_TIER0=0
# (all with JOLT_AOT_CACHE=0), plus Babashka (bb) when on PATH.
#
# Usage:
#   bench/tier0-cold.sh                     # run all sections (clj200k, phases, portable200k, sci, loops)
#   bench/tier0-cold.sh clj200k phases      # run selected sections only
#   RUNS=11 bench/tier0-cold.sh clj200k     # 11 runs per Tier-0 cell (median/min/max/spread)
#   bench/tier0-cold.sh --compare A B       # interleaved paired rounds of binaries A and B on clj200k
#
# Environment overrides:
#   JOLT_BIN          built jolt binary (default: target/release/jolt, else bin/jolt)
#   CLJ200K_DIR       path to clj200k workload (default: /Users/admin/src/jolt-bench-code-gen/out/clj200k)
#   PORTABLE200K_DIR  path to portable200k workload (default: /Users/admin/src/jolt-bench-code-gen/out/portable200k)
#   RUNS              repetitions per Tier-0 cell (default: 3; --compare default: 11)
#   COMPILED_RUNS     repetitions for JOLT_TIER0=0 on 200k workloads (default: 1)
#   BB_RUNS           repetitions for bb when on PATH (default: 3)
#   FIB_N             argument for bench/fib.clj (default: 30)
#   LOOP_N            argument for bench/loop_recur.clj (default: 10000)
set -e

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(CDPATH= cd -- "$script_dir/.." && pwd)

jolt="${JOLT_BIN:-$root/target/release/jolt}"
if [ ! -x "$jolt" ]; then
  jolt="$root/bin/jolt"
fi
if [ ! -x "$jolt" ]; then
  echo "error: no executable jolt found (build with 'make testbin' or set JOLT_BIN)" >&2
  exit 1
fi
case "$jolt" in
  /*) ;;
  *) jolt="$PWD/$jolt" ;;
esac

CLJ200K_DIR="${CLJ200K_DIR:-/Users/admin/src/jolt-bench-code-gen/out/clj200k}"
PORTABLE200K_DIR="${PORTABLE200K_DIR:-/Users/admin/src/jolt-bench-code-gen/out/portable200k}"
RUNS_SET="${RUNS:+1}"
RUNS="${RUNS:-3}"
COMPILED_RUNS="${COMPILED_RUNS:-1}"
BB_RUNS="${BB_RUNS:-3}"
FIB_N="${FIB_N:-30}"
LOOP_N="${LOOP_N:-10000}"

os_name=$(uname -s 2>/dev/null || echo unknown)
if [ "$os_name" = "Darwin" ]; then
  TIME_FLAG="-l"
else
  TIME_FLAG="-v"
fi

work=$(mktemp -d)
keep_work=0
trap 'if [ "$keep_work" = "0" ]; then rm -rf "$work"; fi' EXIT

# Parse peak RSS in MB from /usr/bin/time output file $1.
parse_rss_mb() {
  tf="$1"
  if [ "$os_name" = "Darwin" ]; then
    awk '/maximum resident set size/{printf "%.1f", $1 / 1048576.0; found=1; exit} END{if (!found) printf "-"}' "$tf"
  else
    awk '/Maximum resident set size/{printf "%.1f", $NF / 1024.0; found=1; exit} END{if (!found) printf "-"}' "$tf"
  fi
}

# Parse wall seconds from /usr/bin/time output file $1.
parse_wall_s() {
  tf="$1"
  if [ "$os_name" = "Darwin" ]; then
    awk '/ real /{printf "%.3f", $1; found=1; exit} END{if (!found) printf "-"}' "$tf"
  else
    awk '/Elapsed \(wall clock\) time/{
      t=$NF; n=split(t, a, ":");
      if (n==3) printf "%.3f", a[1]*3600 + a[2]*60 + a[3];
      else if (n==2) printf "%.3f", a[1]*60 + a[2];
      else printf "%.3f", t;
      found=1; exit
    } END{if (!found) printf "-"}' "$tf"
  fi
}

# Compute "median min max n" from whitespace-separated numbers on stdin.
stats_summary() {
  awk '
    { for (i = 1; i <= NF; i++) { n++; a[n] = $i + 0 } }
    END {
      if (n == 0) { print "- - - 0"; exit }
      for (i = 2; i <= n; i++) {
        v = a[i]; j = i - 1
        while (j >= 1 && a[j] > v) { a[j+1] = a[j]; j-- }
        a[j+1] = v
      }
      if (n % 2 == 1) med = a[(n + 1) / 2]
      else med = (a[n / 2] + a[n / 2 + 1]) / 2.0
      printf "%.3f %.3f %.3f %d\n", med, a[1], a[n], n
    }
  '
}

# Single workload run for Jolt.
# Args: bin dir expected_chk tier0 trace_mode out_prefix
run_jolt_workload_once() {
  bin="$1"; dir="$2"; exp_chk="$3"; tier0="$4"; tr="$5"; outp="$6"
  expr='(require (quote jolt.scheme))
(def t0 (System/nanoTime))
(require (quote workload.main))
(def t1 (System/nanoTime))
(def r1 (workload.main/run 42 1))
(def t2 (System/nanoTime))
(def r2 (workload.main/run 42 1))
(def t3 (System/nanoTime))
(let [st (jolt.scheme/eval-string "(let* ((s (statistics)) (pk (maximum-memory-bytes)) (pre (bytes-allocated)) (ts (jolt-tier0-stats))) (collect (collect-maximum-generation)) (let ((live (bytes-allocated)) (ms (lambda (t) (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))) (format \"cpu_ms=~a gc_ms=~a gcs=~a alloc_mb=~a peak_mb=~a pre_mb=~a live_mb=~a t0_att=~a t0_exe=~a t0_pun=~a t0_reasons=~s t0_ops=~s\" (ms (sstats-cpu s)) (ms (sstats-gc-cpu s)) (sstats-gc-count s) (quotient (sstats-bytes s) 1048576) (quotient pk 1048576) (quotient pre 1048576) (quotient live 1048576) (cdr (assq (quote attempts) ts)) (cdr (assq (quote executed) ts)) (cdr (assq (quote punted) ts)) (cdr (assq (quote by-reason) ts)) (cdr (assq (quote by-op) ts)))))")]
  (printf "BENCH load=%.3f run1=%.3f total=%.3f run2=%.3f chk1=%s chk2=%s %s\n"
          (/ (- t1 t0) 1e9) (/ (- t2 t1) 1e9) (/ (- t2 t0) 1e9) (/ (- t3 t2) 1e9)
          r1 r2 st))'
  rc=0
  (
    cd "$dir"
    unset JOLT_TRACE
    export JOLT_AOT_CACHE=0
    export JOLT_TIER0="$tier0"
    if [ "$tr" = "0" ]; then
      export JOLT_TRACE=0
    fi
    /usr/bin/time "$TIME_FLAG" "$bin" -e "$expr" >"$outp.out" 2>"$outp.err"
  ) || rc=$?
  if [ "$rc" -ne 0 ]; then
    keep_work=1
    echo "FAIL: jolt exited rc=$rc on $dir (tier0=$tier0 trace=$tr); outputs kept in $work ($outp.out / $outp.err)" >&2
    cat "$outp.out" "$outp.err" >&2
    exit "$rc"
  fi
  line=$(grep '^BENCH ' "$outp.out" | tail -n 1 || true)
  if [ -z "$line" ]; then
    keep_work=1
    echo "FAIL: missing BENCH line for $dir (tier0=$tier0 trace=$tr); outputs kept in $work" >&2
    cat "$outp.out" "$outp.err" >&2
    exit 1
  fi
  chk1=$(printf '%s\n' "$line" | sed -n 's/.* chk1=\([^ ]*\).*/\1/p')
  chk2=$(printf '%s\n' "$line" | sed -n 's/.* chk2=\([^ ]*\).*/\1/p')
  if [ "$chk1" != "$exp_chk" ] || [ "$chk2" != "$exp_chk" ]; then
    keep_work=1
    echo "FAIL: checksum mismatch on $dir (tier0=$tier0 trace=$tr): got run1=$chk1 run2=$chk2, expected $exp_chk; outputs kept in $work" >&2
    exit 1
  fi
  wall=$(parse_wall_s "$outp.err")
  rss=$(parse_rss_mb "$outp.err")
  printf '%s wall=%s rss_mb=%s\n' "$line" "$wall" "$rss"
}

# Single workload run for bb.
# Args: dir expected_chk out_prefix
run_bb_workload_once() {
  dir="$1"; exp_chk="$2"; outp="$3"
  expr='(def t0 (System/nanoTime))
(require (quote workload.main))
(def t1 (System/nanoTime))
(def r1 (workload.main/run 42 1))
(def t2 (System/nanoTime))
(def r2 (workload.main/run 42 1))
(def t3 (System/nanoTime))
(printf "BENCH load=%.3f run1=%.3f total=%.3f run2=%.3f chk1=%s chk2=%s\n"
        (/ (- t1 t0) 1e9) (/ (- t2 t1) 1e9) (/ (- t2 t0) 1e9) (/ (- t3 t2) 1e9)
        r1 r2)'
  (
    cd "$dir"
    /usr/bin/time "$TIME_FLAG" bb -cp src -e "$expr" >"$outp.out" 2>"$outp.err"
  )
  line=$(grep '^BENCH ' "$outp.out" | tail -n 1 || true)
  chk1=$(printf '%s\n' "$line" | sed -n 's/.* chk1=\([^ ]*\).*/\1/p')
  chk2=$(printf '%s\n' "$line" | sed -n 's/.* chk2=\([^ ]*\).*/\1/p')
  if [ "$chk1" != "$exp_chk" ] || [ "$chk2" != "$exp_chk" ]; then
    echo "FAIL: bb checksum mismatch on $dir: got run1=$chk1 run2=$chk2, expected $exp_chk" >&2
    exit 1
  fi
  wall=$(parse_wall_s "$outp.err")
  rss=$(parse_rss_mb "$outp.err")
  printf '%s wall=%s rss_mb=%s\n' "$line" "$wall" "$rss"
}

# Summarize a file of BENCH lines into one clean report block.
# Args: label file
summarize_cell() {
  label="$1"; f="$2"
  totals=$(awk '{for(i=1;i<=NF;i++) if($i~/^total=/){sub(/^total=/,"",$i); print $i}}' "$f")
  loads=$(awk '{for(i=1;i<=NF;i++) if($i~/^load=/){sub(/^load=/,"",$i); print $i}}' "$f")
  run1s=$(awk '{for(i=1;i<=NF;i++) if($i~/^run1=/){sub(/^run1=/,"",$i); print $i}}' "$f")
  run2s=$(awk '{for(i=1;i<=NF;i++) if($i~/^run2=/){sub(/^run2=/,"",$i); print $i}}' "$f")
  walls=$(awk '{for(i=1;i<=NF;i++) if($i~/^wall=/){sub(/^wall=/,"",$i); print $i}}' "$f")
  rsss=$(awk '{for(i=1;i<=NF;i++) if($i~/^rss_mb=/){sub(/^rss_mb=/,"",$i); print $i}}' "$f")
  set -- $(printf '%s\n' "$totals" | stats_summary)
  t_med=$1; t_min=$2; t_max=$3; t_n=$4
  set -- $(printf '%s\n' "$loads" | stats_summary)
  l_med=$1
  set -- $(printf '%s\n' "$run1s" | stats_summary)
  r1_med=$1
  set -- $(printf '%s\n' "$run2s" | stats_summary)
  r2_med=$1
  set -- $(printf '%s\n' "$walls" | stats_summary)
  w_med=$1; w_min=$2; w_max=$3
  set -- $(printf '%s\n' "$rsss" | stats_summary)
  rss_med=$(awk -v x="$1" 'BEGIN{printf "%.1f", x}')
  last=$(tail -n 1 "$f")
  alloc=$(printf '%s\n' "$last" | sed -n 's/.* alloc_mb=\([^ ]*\).*/\1/p')
  peak=$(printf '%s\n' "$last" | sed -n 's/.* peak_mb=\([^ ]*\).*/\1/p')
  live=$(printf '%s\n' "$last" | sed -n 's/.* live_mb=\([^ ]*\).*/\1/p')
  att=$(printf '%s\n' "$last" | sed -n 's/.* t0_att=\([^ ]*\).*/\1/p')
  exe=$(printf '%s\n' "$last" | sed -n 's/.* t0_exe=\([^ ]*\).*/\1/p')
  pun=$(printf '%s\n' "$last" | sed -n 's/.* t0_pun=\([^ ]*\).*/\1/p')
  reasons=$(printf '%s\n' "$last" | sed -n 's/.* t0_reasons=\(.*\) t0_ops=.*/\1/p')
  ops=$(printf '%s\n' "$last" | sed -n 's/.* t0_ops=\(.*\) wall=.*/\1/p')
  printf '  %-24s n=%-2s total=%ss (min=%s max=%s) load=%ss run1=%ss run2=%ss wall=%ss (min=%s max=%s) rss=%sMB' \
    "$label" "$t_n" "$t_med" "$t_min" "$t_max" "$l_med" "$r1_med" "$r2_med" "$w_med" "$w_min" "$w_max" "$rss_med"
  if [ -n "$alloc" ]; then
    printf ' alloc=%sMB peak=%sMB live=%sMB' "$alloc" "$peak" "$live"
  fi
  printf '\n'
  if [ -n "$att" ] && [ "$att" != "0" ]; then
    printf '    tier0 forms: attempts=%s executed=%s punted=%s reasons=%s ops=%s\n' "$att" "$exe" "$pun" "$reasons" "$ops"
  fi
  spread=$(printf '%s\n' "$totals" | tr '\n' ' ' | sed 's/ $//')
  printf '    total runs (s): %s\n' "$spread"
}

run_workload_section() {
  name="$1"; dir="$2"; exp_chk="$3"
  echo "=== $name ($dir, checksum=$exp_chk) ==="
  if [ ! -d "$dir" ]; then
    echo "  skipped (directory not found: $dir)"
    return 0
  fi
  f_t0_tr="$work/${name}_t0_tr.log"
  f_t0_nt="$work/${name}_t0_nt.log"
  f_c0_tr="$work/${name}_c0_tr.log"
  f_bb="$work/${name}_bb.log"
  : >"$f_t0_tr"; : >"$f_t0_nt"; : >"$f_c0_tr"; : >"$f_bb"

  i=1
  while [ "$i" -le "$RUNS" ]; do
    run_jolt_workload_once "$jolt" "$dir" "$exp_chk" 1 default "$work/${name}_t0_tr_$i" >>"$f_t0_tr"
    run_jolt_workload_once "$jolt" "$dir" "$exp_chk" 1 0       "$work/${name}_t0_nt_$i" >>"$f_t0_nt"
    i=$((i + 1))
  done
  i=1
  while [ "$i" -le "$COMPILED_RUNS" ]; do
    run_jolt_workload_once "$jolt" "$dir" "$exp_chk" 0 default "$work/${name}_c0_tr_$i" >>"$f_c0_tr"
    i=$((i + 1))
  done
  if command -v bb >/dev/null 2>&1; then
    i=1
    while [ "$i" -le "$BB_RUNS" ]; do
      run_bb_workload_once "$dir" "$exp_chk" "$work/${name}_bb_$i" >>"$f_bb"
      i=$((i + 1))
    done
  fi

  summarize_cell "tier0=1 (default trace)" "$f_t0_tr"
  summarize_cell "tier0=1 (trace=0)"       "$f_t0_nt"
  if [ "$COMPILED_RUNS" -gt 0 ]; then
    summarize_cell "tier0=0 (compiled)"    "$f_c0_tr"
  fi
  if [ -s "$f_bb" ]; then
    summarize_cell "bb"                    "$f_bb"
  fi
  echo
}

# Exclusive-time phase breakdown on clj200k using runtime Scheme hook wrapping
# (zero overhead on uninstrumented runs).
run_phases_for_mode() {
  dir="$1"; exp_chk="$2"; tr="$3"; label="$4"
  cat >"$work/phase-driver.clj" <<'EOF'
(require 'jolt.scheme)
(jolt.scheme/eval-string "
(define prof-mu (make-mutex))
(define prof-all-accs '())
(define prof-acc-param (make-thread-parameter #f))
(define prof-stk-param (make-thread-parameter #f))

;; Phases: 0=other 1=read 2=expand 3=analyze 4=check 5=t0-prescan 6=t0-passes
;;         7=t0-liveness 8=t0-compile 9=t0-run 10=punt-emit-eval
(define (prof-get-acc)
  (or (prof-acc-param)
      (let ((v (make-vector 11 0)))
        (prof-acc-param v)
        (jolt-with-mutex prof-mu (set! prof-all-accs (cons v prof-all-accs)))
        v)))

(define (prof-get-stk)
  (or (prof-stk-param)
      (let ((s (vector 0 (jolt-mono-nanos) (make-vector 64 0) 0)))
        (prof-stk-param s)
        s)))

(define (prof-enter! p)
  (let* ((s (prof-get-stk))
         (now (jolt-mono-nanos))
         (cur (vector-ref s 0))
         (acc (prof-get-acc))
         (dt (- now (vector-ref s 1)))
         (d (vector-ref s 3)))
    (vector-set! acc cur (+ (vector-ref acc cur) dt))
    (vector-set! (vector-ref s 2) d cur)
    (vector-set! s 3 (fx+ d 1))
    (vector-set! s 0 p)
    (vector-set! s 1 now)))

(define (prof-leave!)
  (let* ((s (prof-get-stk))
         (now (jolt-mono-nanos))
         (cur (vector-ref s 0))
         (acc (prof-get-acc))
         (dt (- now (vector-ref s 1)))
         (d (fx- (vector-ref s 3) 1)))
    (vector-set! acc cur (+ (vector-ref acc cur) dt))
    (vector-set! s 3 d)
    (vector-set! s 0 (vector-ref (vector-ref s 2) d))
    (vector-set! s 1 now)))

(define (prof-wrap orig p)
  (lambda args
    (prof-enter! p)
    (call-with-values
      (lambda () (apply orig args))
      (lambda vals
        (prof-leave!)
        (apply values vals)))))

(set! load-jolt-file*        (prof-wrap load-jolt-file* 0))
(set! rdr-read-top           (prof-wrap rdr-read-top 1))
(set! ce-expand-to-top-do    (prof-wrap ce-expand-to-top-do 2))
(set! jolt-ce-analyze        (prof-wrap jolt-ce-analyze 3))
(set! jolt-check-node!       (prof-wrap jolt-check-node! 4))
(set! t0-prescan             (prof-wrap t0-prescan 5))
(set! t0-prepare-ir          (prof-wrap t0-prepare-ir 6))
(set! t0-analyze-liveness    (prof-wrap t0-analyze-liveness 7))
(set! ce-tier0-try-eval      (prof-wrap ce-tier0-try-eval 8))
(set! ce-run-thunk           (prof-wrap ce-run-thunk 9))
(set! ce-emit-node           (prof-wrap ce-emit-node 10))
(set! ce-run-emitted         (prof-wrap ce-run-emitted 10))

(define (prof-reset!)
  (prof-get-stk)
  (let ((acc (prof-get-acc)) (s (prof-get-stk)))
    (do ((i 0 (fx+ i 1))) ((fx=? i 11)) (vector-set! acc i 0))
    (vector-set! s 1 (jolt-mono-nanos))))

(define (prof-report)
  (let* ((s (prof-get-stk))
         (now (jolt-mono-nanos))
         (cur (vector-ref s 0))
         (acc (prof-get-acc)))
    (vector-set! acc cur (+ (vector-ref acc cur) (- now (vector-ref s 1))))
    (vector-set! s 1 now)
    (let ((tot (make-vector 11 0)))
      (jolt-with-mutex prof-mu
        (for-each (lambda (v)
                    (do ((i 0 (fx+ i 1))) ((fx=? i 11))
                      (vector-set! tot i (+ (vector-ref tot i) (vector-ref v i)))))
                  prof-all-accs))
      (let* ((ms (lambda (i) (/ (vector-ref tot i) 1000000.0)))
             (t0-tot (+ (ms 5) (ms 6) (ms 7) (ms 8)))
             (ts (jolt-tier0-stats)))
        (format \"read=~,1f expand=~,1f analyze=~,1f check=~,1f t0_prescan=~,1f t0_passes=~,1f t0_liveness=~,1f t0_compile=~,1f t0_total=~,1f t0_run=~,1f punt_emit_eval=~,1f other=~,1f attempts=~a executed=~a punted=~a by_reason=~s by_op=~s\"
                (ms 1) (ms 2) (ms 3) (ms 4) (ms 5) (ms 6) (ms 7) (ms 8) t0-tot (ms 9) (ms 10) (ms 0)
                (cdr (assq (quote attempts) ts))
                (cdr (assq (quote executed) ts))
                (cdr (assq (quote punted) ts))
                (cdr (assq (quote by-reason) ts))
                (cdr (assq (quote by-op) ts)))))))
")
(jolt.scheme/eval-string "(prof-reset!)")
(def t0 (System/nanoTime))
(require 'workload.main)
(def t1 (System/nanoTime))
(def rep (jolt.scheme/eval-string "(prof-report)"))
(def r1 (workload.main/run 42 1))
(def t2 (System/nanoTime))
(printf "PHASES load=%.3fs run1=%.3fs total=%.3fs chk1=%s %s\n"
        (/ (- t1 t0) 1e9) (/ (- t2 t1) 1e9) (/ (- t2 t0) 1e9) r1 rep)
EOF
  (
    cd "$dir"
    unset JOLT_TRACE
    export JOLT_AOT_CACHE=0
    export JOLT_TIER0=1
    if [ "$tr" = "0" ]; then
      export JOLT_TRACE=0
    fi
    "$jolt" run "$work/phase-driver.clj" >"$work/phases_$tr.out" 2>"$work/phases_$tr.err"
  )
  line=$(grep '^PHASES ' "$work/phases_$tr.out" | tail -n 1 || true)
  chk1=$(printf '%s\n' "$line" | sed -n 's/.* chk1=\([^ ]*\).*/\1/p')
  if [ "$chk1" != "$exp_chk" ]; then
    echo "FAIL: phase breakdown checksum mismatch ($label): got $chk1, expected $exp_chk" >&2
    cat "$work/phases_$tr.out" "$work/phases_$tr.err" >&2
    exit 1
  fi
  echo "  $label (exclusive ms during require):"
  echo "    $line"
}

run_phases_section() {
  echo "=== clj200k Phase Breakdown (JOLT_TIER0=1 JOLT_AOT_CACHE=0) ==="
  if [ ! -d "$CLJ200K_DIR" ]; then
    echo "  skipped (directory not found: $CLJ200K_DIR)"
    return 0
  fi
  run_phases_for_mode "$CLJ200K_DIR" 986453 default "default trace"
  run_phases_for_mode "$CLJ200K_DIR" 986453 0       "JOLT_TRACE=0"
  echo
}

run_sci_section() {
  echo "=== vendor/sci Cold Load + scifunctional (JOLT_AOT_CACHE=0) ==="
  if [ ! -d "$root/vendor/sci" ]; then
    echo "  skipped (vendor/sci not found)"
    return 0
  fi
  for spec in "tier0=1:default:1:default" "tier0=1:trace=0:1:0" "tier0=0:compiled:0:default"; do
    lbl=$(printf '%s' "$spec" | cut -d: -f1-2)
    t0flag=$(printf '%s' "$spec" | cut -d: -f3)
    trflag=$(printf '%s' "$spec" | cut -d: -f4)
    (
      cd "$root"
      unset JOLT_TRACE
      export JOLT_AOT_CACHE=0
      export JOLT_TIER0="$t0flag"
      export JOLT_NO_USER_DEPS=1
      if [ "$trflag" = "0" ]; then export JOLT_TRACE=0; fi
      /usr/bin/time "$TIME_FLAG" "$jolt" -Sdeps '{:deps {borkdude/sci {:local/root "vendor/sci"}}}' \
        -e '(require (quote jolt.scheme)) (def t0 (System/nanoTime)) (require (quote sci.core)) (def t1 (System/nanoTime)) (load-file "test/chez/sci-functional-test.clj") (def t2 (System/nanoTime)) (let [st (jolt.scheme/eval-string "(let* ((s (statistics)) (ts (jolt-tier0-stats))) (collect (collect-maximum-generation)) (format \"alloc_mb=~a live_mb=~a t0_att=~a t0_exe=~a t0_pun=~a t0_ops=~s\" (quotient (sstats-bytes s) 1048576) (quotient (bytes-allocated) 1048576) (cdr (assq (quote attempts) ts)) (cdr (assq (quote executed) ts)) (cdr (assq (quote punted) ts)) (cdr (assq (quote by-op) ts))))")] (printf "SCI load=%.3fs func=%.3fs total=%.3fs %s\n" (/ (- t1 t0) 1e9) (/ (- t2 t1) 1e9) (/ (- t2 t0) 1e9) st))' \
        >"$work/sci_${t0flag}_${trflag}.out" 2>"$work/sci_${t0flag}_${trflag}.err"
    )
    line=$(grep '^SCI ' "$work/sci_${t0flag}_${trflag}.out" | tail -n 1 || true)
    if [ -z "$line" ]; then
      echo "FAIL: sci run failed for $lbl" >&2
      cat "$work/sci_${t0flag}_${trflag}.out" "$work/sci_${t0flag}_${trflag}.err" >&2
      exit 1
    fi
    wall=$(parse_wall_s "$work/sci_${t0flag}_${trflag}.err")
    rss=$(parse_rss_mb "$work/sci_${t0flag}_${trflag}.err")
    printf '  %-20s %s wall=%ss rss=%sMB\n' "$lbl" "$line" "$wall" "$rss"
  done
  echo
}

run_one_loop() {
  ns="$1"; arg="$2"; mode="$3"; t0flag="$4"; trflag="$5"
  outf="$work/loop_${ns}_${mode}.out"
  if [ "$mode" = "bb" ]; then
    (cd "$root/bench" && bb -cp . -m "$ns" "$arg") >"$outf" 2>&1
  else
    (
      cd "$root/bench"
      unset JOLT_TRACE
      export JOLT_AOT_CACHE=0
      export JOLT_TIER0="$t0flag"
      if [ "$trflag" = "0" ]; then export JOLT_TRACE=0; fi
      "$jolt" -m "$ns" "$arg"
    ) >"$outf" 2>&1
  fi
  res=$(awk '/result /{print $NF; exit}' "$outf")
  mean=$(awk '/^mean:/{print $2; exit}' "$outf")
  printf '%s %s\n' "$res" "$mean"
}

run_loops_section() {
  echo "=== Steady-State Hot Loops (JOLT_AOT_CACHE=0) ==="
  for pair in "loop-recur:$LOOP_N" "fib:$FIB_N"; do
    ns="${pair%%:*}"; arg="${pair##*:}"
    set -- $(run_one_loop "$ns" "$arg" c0 0 default)
    c0_res="$1"; c0_ms="$2"
    set -- $(run_one_loop "$ns" "$arg" t0_tr 1 default)
    tr_res="$1"; tr_ms="$2"
    set -- $(run_one_loop "$ns" "$arg" t0_nt 1 0)
    nt_res="$1"; nt_ms="$2"
    if [ "$tr_res" != "$c0_res" ] || [ "$nt_res" != "$c0_res" ]; then
      echo "FAIL: $ns $arg checksum mismatch: compiled=$c0_res tier0-tr=$tr_res tier0-nt=$nt_res" >&2
      exit 1
    fi
    tr_ratio=$(awk -v a="$tr_ms" -v b="$c0_ms" 'BEGIN{printf "%.2fx", (b>0 ? a/b : 0)}')
    nt_ratio=$(awk -v a="$nt_ms" -v b="$c0_ms" 'BEGIN{printf "%.2fx", (b>0 ? a/b : 0)}')
    printf '  %-14s (n=%-6s chk=%s)  compiled=%7s ms  tier0(tr)=%7s ms (%s)  tier0(nt)=%7s ms (%s)' \
      "$ns" "$arg" "$c0_res" "$c0_ms" "$tr_ms" "$tr_ratio" "$nt_ms" "$nt_ratio"
    if command -v bb >/dev/null 2>&1; then
      set -- $(run_one_loop "$ns" "$arg" bb 0 0)
      bb_res="$1"; bb_ms="$2"
      if [ "$bb_res" != "$c0_res" ]; then
        echo >&2
        echo "FAIL: $ns $arg bb checksum mismatch: compiled=$c0_res bb=$bb_res" >&2
        exit 1
      fi
      printf '  bb=%7s ms' "$bb_ms"
    fi
    printf '\n'
  done
  echo
}

# Interleaved A/B comparison on clj200k with paired per-round deltas.
run_compare_mode() {
  bin_a="$1"; bin_b="$2"
  case "$bin_a" in /*) ;; *) bin_a="$PWD/$bin_a" ;; esac
  case "$bin_b" in /*) ;; *) bin_b="$PWD/$bin_b" ;; esac
  if [ ! -x "$bin_a" ] || [ ! -x "$bin_b" ]; then
    echo "error: --compare requires two executable jolt binaries" >&2
    exit 1
  fi
  if [ -z "$RUNS_SET" ]; then RUNS=11; fi
  echo "=== Interleaved A/B Compare on clj200k (n=$RUNS rounds, JOLT_TIER0=1 JOLT_AOT_CACHE=0) ==="
  echo "  A = $bin_a"
  echo "  B = $bin_b"
  for tr in default 0; do
    fa="$work/cmp_a_$tr.log"; fb="$work/cmp_b_$tr.log"
    : >"$fa"; : >"$fb"
    i=1
    while [ "$i" -le "$RUNS" ]; do
      if [ $((i % 2)) -eq 1 ]; then
        run_jolt_workload_once "$bin_a" "$CLJ200K_DIR" 986453 1 "$tr" "$work/cmp_a_${tr}_$i" >>"$fa"
        run_jolt_workload_once "$bin_b" "$CLJ200K_DIR" 986453 1 "$tr" "$work/cmp_b_${tr}_$i" >>"$fb"
      else
        run_jolt_workload_once "$bin_b" "$CLJ200K_DIR" 986453 1 "$tr" "$work/cmp_b_${tr}_$i" >>"$fb"
        run_jolt_workload_once "$bin_a" "$CLJ200K_DIR" 986453 1 "$tr" "$work/cmp_a_${tr}_$i" >>"$fa"
      fi
      i=$((i + 1))
    done
    echo "--- trace=$tr ---"
    summarize_cell "A (trace=$tr)" "$fa"
    summarize_cell "B (trace=$tr)" "$fb"
    # Paired per-round deltas (B - A in seconds, negative = B faster)
    paste "$fa" "$fb" | awk '
      {
        a = ""; b = ""
        for (i = 1; i <= NF; i++) {
          if ($i ~ /^total=/) {
            v = $i; sub(/^total=/, "", v)
            if (a == "") a = v + 0; else b = v + 0
          }
        }
        n++; d[n] = b - a; sum += d[n]; raw[n] = d[n]
        if (b < a) wins++
      }
      END {
        printf "  paired deltas (B - A, s):"
        for (i = 1; i <= n; i++) printf " %+.3f", raw[i]
        printf "\n"
        for (i = 2; i <= n; i++) {
          v = d[i]; j = i - 1
          while (j >= 1 && d[j] > v) { d[j+1] = d[j]; j-- }
          d[j+1] = v
        }
        med = (n % 2 == 1) ? d[(n+1)/2] : (d[n/2] + d[n/2+1]) / 2.0
        printf "  paired delta (B - A, s): median=%+.3f  mean=%+.3f  min=%+.3f  max=%+.3f  B<A=%d/%d\n",
          med, sum / n, d[1], d[n], wins + 0, n
      }
    '
    echo
  done
}

if [ "${1:-}" = "--compare" ]; then
  if [ "$#" -lt 3 ]; then
    echo "usage: bench/tier0-cold.sh --compare <binA> <binB>" >&2
    exit 1
  fi
  run_compare_mode "$2" "$3"
  exit 0
fi

echo "Tier-0 cold-start benchmark"
echo "  jolt: $jolt"
echo "  runs: tier0=$RUNS compiled=$COMPILED_RUNS bb=$BB_RUNS"
echo

if [ "$#" -eq 0 ]; then
  set -- clj200k phases portable200k sci loops
fi

for sec in "$@"; do
  case "$sec" in
    clj200k)      run_workload_section clj200k "$CLJ200K_DIR" 986453 ;;
    phases)       run_phases_section ;;
    portable200k) run_workload_section portable200k "$PORTABLE200K_DIR" 212653 ;;
    sci)          run_sci_section ;;
    loops)        run_loops_section ;;
    *)
      echo "error: unknown section '$sec' (expected: clj200k phases portable200k sci loops)" >&2
      exit 1
      ;;
  esac
done

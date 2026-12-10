#!/bin/sh
# Paired cache-off load comparison of two jolt binaries (#2167): arm 0 runs
# BASE_BIN, arm 1 JOLT_BIN. MODE=aa runs JOLT_BIN in both arms to measure noise.
set -eu

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(CDPATH= cd -- "$script_dir/../.." && pwd)
jolt="${JOLT_BIN:-$root/target/release/jolt}"
base="${BASE_BIN:-}"
[ -x "$jolt" ] || { echo "error: no jolt at $jolt" >&2; exit 1; }

REPS="${REPS:-5}"
MODE="${MODE:-ab}"
case "$REPS" in *[!0-9]*|0) echo "error: REPS must be a positive integer" >&2; exit 2 ;; esac
case "$MODE" in ab|aa) ;; *) echo "usage: BASE_BIN=... MODE=ab|aa REPS=5 sh $0" >&2; exit 2 ;; esac
[ "$MODE" = aa ] || [ -x "$base" ] || { echo "error: BASE_BIN must name a jolt to compare with" >&2; exit 2; }

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
results="$work/results.tsv"
: > "$results"

run_one() {
  corpus=$1
  rep=$2
  order=$3
  label=$4
  if [ "$MODE" = ab ] && [ "$label" = 0 ]; then bin=$base; else bin=$jolt; fi

  if out=$(JOLT_BIN="$bin" sh "$script_dir/load.sh" "$corpus" 2>&1); then
    status=0
  else
    status=$?
  fi
  printf '%s\n' "$out"
  printf 'LAZYFN-RUN corpus=%s rep=%s order=%s arm=%s bin=%s status=%s\n' \
    "$corpus" "$rep" "$order" "$label" "$bin" "$status"
  [ "$status" -eq 0 ] || exit "$status"

  seconds=$(printf '%s\n' "$out" | awk -v c="$corpus" '
    $1 == "LAZYFN-LOAD" && $2 == "corpus=" c {
      sub(/^seconds=/, "", $3); print $3
    }')
  checksum=$(printf '%s\n' "$out" | awk -v c="$corpus" '
    $1 == "LAZYFN-CHK" && $2 == "corpus=" c {
      sub(/^checksum=/, "", $3); print $3
    }')
  [ -n "$seconds" ] && [ -n "$checksum" ] || {
    echo "error: missing load time or checksum for $corpus arm $label" >&2
    exit 1
  }
  [ "$(printf '%s\n' "$seconds" | wc -l | tr -d ' ')" = 1 ] || {
    echo "error: multiple load times for $corpus arm $label" >&2
    exit 1
  }
  awk -v n="$seconds" 'BEGIN { exit !(n + 0 > 0) }' || {
    echo "error: invalid load time '$seconds' for $corpus arm $label" >&2
    exit 1
  }
  printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
    "$corpus" "$rep" "$order" "$label" "$bin" "$seconds" "$checksum" "$status" >> "$results"
}

for corpus in bench sci; do
  rep=1
  while [ "$rep" -le "$REPS" ]; do
    if [ $((rep % 2)) -eq 1 ]; then
      run_one "$corpus" "$rep" 1 0
      run_one "$corpus" "$rep" 2 1
    else
      run_one "$corpus" "$rep" 1 1
      run_one "$corpus" "$rep" 2 0
    fi
    rep=$((rep + 1))
  done
done

median() {
  corpus=$1
  label=$2
  awk -F '\t' -v c="$corpus" -v a="$label" '$1 == c && $4 == a {print $6}' "$results" |
    sort -n |
    awk '{a[NR]=$1} END {if (NR) printf "%.6f", a[int((NR+1)/2)]}'
}

for corpus in bench sci; do
  nchk=$(awk -F '\t' -v c="$corpus" '$1 == c {print $7}' "$results" | sort -u | wc -l | tr -d ' ')
  [ "$nchk" = 1 ] || {
    echo "error: checksums differ for $corpus" >&2
    cat "$results" >&2
    exit 1
  }
  checksum=$(awk -F '\t' -v c="$corpus" '$1 == c {print $7; exit}' "$results")
  for label in 0 1; do
    printf 'LAZYFN-MEDIAN corpus=%s arm=%s seconds=%s runs=%s checksum=%s\n' \
      "$corpus" "$label" "$(median "$corpus" "$label")" "$REPS" "$checksum"
  done
  a0=$(median "$corpus" 0)
  a1=$(median "$corpus" 1)
  awk -v c="$corpus" -v e="$a0" -v l="$a1" -v mode="$MODE" 'BEGIN {
    pct = 100 * (e - l) / e
    printf "LAZYFN-REDUCTION corpus=%s mode=%s percent=%.3f arm0_seconds=%.6f arm1_seconds=%.6f\n", c, mode, pct, e, l
  }'
done

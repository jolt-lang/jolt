#!/usr/bin/env bash
# emb-test-libraries.sh — the friendly entrypoint to the jolt-emb library suite.
#
#   sh tools/emb-test-libraries.sh            run every rung you have tools for
#   sh tools/emb-test-libraries.sh --list     show the rungs and what they need
#   sh tools/emb-test-libraries.sh --help     this help, plainly
#   make emb-libraries                        the same thing, from the repo root
#
# This is the suite for running real Arduino libraries inside jolt-emb firmware
# and calling them from jolt source (see emb/demo/libraries/README.md for the
# methodology). It runs each rung in turn. A rung whose toolchain is not
# installed is skipped with a note telling you what to install — a missing
# toolchain is never reported as a jolt failure. The summary at the end says how
# many rungs passed, failed, and skipped.
#
# The first rung, ffi-host, is the zero-friction one: it needs nothing but a C
# compiler and jolt, no microcontroller toolchain and no emulator. Start there.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
PATH="$ROOT/bin:$PATH"   # prefer the repo's own jolt when present
cd "$ROOT"

# The rungs, in the order they should run. Each is "name|script|what it proves".
RUNGS=(
  "ffi-host|tools/emb-verify-ffi-host.sh|the jolt.ffi seam on the host target — jolt calls C functions across the int64/double/bool boundary; no hardware prereqs"
  "pid-lib|tools/emb-verify-pid-lib.sh|the real Arduino-PID-Library compiled into ATmega328P firmware and run under simavr — the Arduino-library link path end to end"
  "gps-lib|tools/emb-verify-gps-lib.sh|the real TinyGPSPlus NMEA parser compiled into ATmega328P firmware and run under simavr — a substantial parsing library through the same seam"
)

passed=0; failed=0; skipped=0
ran_names=()

usage() {
  cat <<'USAGE'
emb-test-libraries — run the jolt-emb Arduino-library test suite.

Usage:
  sh tools/emb-test-libraries.sh [NAME ...]   run the named rungs (default: all)
  sh tools/emb-test-libraries.sh --list       list the rungs and their prereqs
  sh tools/emb-test-libraries.sh --help       show this help

Each rung is a small script under tools/ that builds jolt firmware linking a
real library and checks its output. Rungs whose toolchain is missing are
skipped with a note on what to install; they are not failures.

Rungs:
USAGE
  local entry name script desc
  for entry in "${RUNGS[@]}"; do
    IFS='|' read -r name script desc <<< "$entry"
    printf '  %-10s %s\n' "$name" "$desc"
  done
  cat <<'USAGE'

The quickest way in is the ffi-host rung — it needs only a C compiler and jolt:
  sh tools/emb-verify-ffi-host.sh
The AVR rungs need the Arduino toolchain and an emulator:
  sudo apt install gcc-avr avr-libc simavr
USAGE
}

list_rungs() {
  echo "Rungs (name — prereqs):"
  echo "  ffi-host   jolt, a C compiler (cc)            [zero friction]"
  echo "  pid-lib    jolt, cc, avr-gcc, avr-g++, simavr, g++"
  echo "  gps-lib    pid-lib's set + vendor/TinyGPSPlus (make emb-vendor)"
  echo
  echo "Run one:  sh tools/emb-verify-<name>.sh    or    sh tools/emb-test-libraries.sh <name>"
}

# Run one rung. Echo its output, then tally pass / fail / skip from its exit
# code and the house-style ": SKIP" marker its scripts print when a toolchain
# is absent.
run_rung() {
  local name="$1" script="$2" desc="$3" out rc
  printf '\n=== %s ===\n' "$name"
  printf '%s\n' "$desc"
  if [ ! -f "$script" ]; then
    printf 'FAIL %s: script not found: %s\n' "$name" "$script"
    failed=$((failed+1)); return
  fi
  set +e
  out="$(bash "$script" 2>&1)"; rc=$?
  set -e
  printf '%s\n' "$out"
  if printf '%s\n' "$out" | grep -q ': SKIP'; then
    skipped=$((skipped+1)); ran_names+=("$name (skipped)")
  elif [ "$rc" -eq 0 ]; then
    passed=$((passed+1)); ran_names+=("$name")
  else
    failed=$((failed+1)); ran_names+=("$name (FAILED)")
  fi
}

# ---- argument handling ----
case "${1:-}" in
  --help|-h) usage; exit 0 ;;
  --list|-l) list_rungs; exit 0 ;;
esac

# Which rungs to run: the named ones, or all.
wanted=("$@")
run_selected() {
  local entry name script desc match w
  for entry in "${RUNGS[@]}"; do
    IFS='|' read -r name script desc <<< "$entry"
    if [ ${#wanted[@]} -eq 0 ]; then
      run_rung "$name" "$script" "$desc"
    else
      match=0
      for w in "${wanted[@]}"; do
        [ "$w" = "$name" ] && match=1
      done
      [ "$match" -eq 1 ] && run_rung "$name" "$script" "$desc"
    fi
  done
}

# Warn about names that match no rung, so a typo is not silently ignored.
if [ ${#wanted[@]} -gt 0 ]; then
  for w in "${wanted[@]}"; do
    found=0
    for entry in "${RUNGS[@]}"; do
      IFS='|' read -r name _ _ <<< "$entry"
      [ "$name" = "$w" ] && found=1
    done
    [ "$found" -eq 0 ] && { echo "emb-test-libraries: no such rung: $w (try --list)" >&2; exit 2; }
  done
fi

run_selected

# ---- summary ----
printf '\n========================================\n'
printf 'emb-test-libraries: %d passed, %d failed, %d skipped\n' "$passed" "$failed" "$skipped"
if [ "$skipped" -gt 0 ] && [ "$failed" -eq 0 ]; then
  printf 'Skipped rungs need toolchains that are not installed here; the notes\n'
  printf 'above say what to install. The ffi-host rung runs with no extras.\n'
fi
[ "$failed" -eq 0 ]

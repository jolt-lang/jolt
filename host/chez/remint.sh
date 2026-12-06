#!/bin/sh
# Mint the Chez seed (host/chez/seed/, generated and not tracked: #2110).
# Iterates bootstrap.ss to a byte-fixpoint, starting from the seed already
# there, or from the pinned stage0 (host/chez/stage0.lock) when there is none,
# then checks that the Gambit seed still mints from the result.
#
#   remint.sh             mint now (`make remint`): after changing a seed source
#                         such as the reader, the analyzer/IR/backend or the
#                         clojure.core overlay
#   remint.sh --if-stale  mint only when the seed is missing or its inputs
#                         changed since it was minted (`make seed`, which every
#                         target that loads the seed waits on)
#   remint.sh --stage0    mint from stage0 even when a seed is there
set -e
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"
. host/chez/seed-lib.sh

mode="${1:-}"
case "$mode" in ""|--if-stale|--stage0) ;; *) echo "usage: remint.sh [--if-stale|--stage0]" >&2; exit 2 ;; esac

stamp="$(seed_inputs_hash)"
fresh() {
  [ "$mode" = --if-stale ] && seed_present && [ -f "$SEED_STAMP" ] \
    && [ "$(cat "$SEED_STAMP")" = "$stamp" ]
}
fresh && exit 0

# One mint at a time: make runs `seed` and gambit-seed-fresh (which calls this
# itself) side by side under -j, and two mints fetch stage0 into the same
# files and install over each other. Whoever waited re-checks, since the mint
# it waited on is usually the one it wanted.
tmp=
seed_lock
trap 'rm -rf "$tmp"; seed_unlock' EXIT
fresh && exit 0

tmp="$(seed_workdir)"

if seed_present && [ "$mode" != --stage0 ]; then
  from="the current seed"
  start="$SEED_DIR"
else
  from="stage0"
  start="$(seed_stage0_dir)"
fi
[ "$mode" = --if-stale ] && echo "seed: missing or older than its sources; minting from $from" >&2

if ! seed_converge "$start/prelude.ss" "$start/image.ss" "$tmp"; then
  # The seed is untracked, so it survives a checkout: one minted from newer
  # sources can call a runtime helper an older tree lacks, and then never
  # mints that tree's seed. stage0 is what the tree pins, so try it before
  # failing every target that waits on the seed.
  if [ "$from" = "stage0" ]; then
    echo "re-mint failed (from stage0)" >&2
    exit 1
  fi
  echo "re-mint from the current seed failed; minting from stage0" >&2
  rm -rf "$tmp"
  tmp="$(seed_workdir)"
  from="stage0"
  start="$(seed_stage0_dir)"
  if ! seed_converge "$start/prelude.ss" "$start/image.ss" "$tmp"; then
    echo "re-mint failed (from the current seed, then from stage0)" >&2
    exit 1
  fi
fi
seed_install "$tmp" "$stamp"
echo "minted seed from $from (converged after $SEED_PASSES pass(es))"

# The gambit seed is cross-minted from this one: the Gambit gates mint it from
# the tree they run on (gambit-seed-fresh). An explicit remint checks here that
# it still can, so a change that breaks the :gambit emission fails now rather
# than later in a gate. set -e: a failure fails the remint.
if [ "$mode" != --if-stale ]; then
  GEN_SEED_OUT_DIR="$tmp" "$CHEZ" --script host/gambit/gen-seed.ss >/dev/null
fi

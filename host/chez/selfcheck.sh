#!/bin/sh
# self-host fixpoint gate: bootstrap.ss rebuilds the prelude + compiler image from
# source on pure Chez; the rebuild must equal the checked-in seed byte-for-byte. If
# it doesn't, a seed source changed without a re-mint — run `make remint`.
#
# JOLT_SELFHOST_BASE=<commit> starts from that commit's seed instead of the
# checked-in one, and iterates bootstrap.ss to its fixpoint as remint does (a
# compiler change takes more than one pass to settle). CI sets it to a PR's base
# (#2110): rebuilt from the tree's own seed, a seed carrying code no source says
# to emit, and emitting that code again, would rebuild to itself and pass. From
# the base's seed, only what the sources compile to can come out.
set -e
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"
# JOLT_CHEZ wins (the Makefile exports it, never CHEZ, so a bare ${CHEZ:-...}
# fallback here would silently re-search PATH instead of using the Chez make
# actually selected — the seed self-host check would then run under whichever
# Chez happens to be on PATH).
CHEZ="${JOLT_CHEZ:-${CHEZ:-$(command -v chez || command -v chezscheme || command -v scheme)}}"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

base="${JOLT_SELFHOST_BASE:-}"
if [ -z "$base" ]; then
  "$CHEZ" --script host/chez/bootstrap.ss \
    host/chez/seed/prelude.ss host/chez/seed/image.ss "$tmp/p.ss" "$tmp/i.ss" >/dev/null
  if diff -q host/chez/seed/prelude.ss "$tmp/p.ss" >/dev/null \
     && diff -q host/chez/seed/image.ss "$tmp/i.ss" >/dev/null; then
    echo "self-host fixpoint: rebuild == checked-in seed"
    exit 0
  fi
  echo "self-host FAILED: bootstrap rebuild != checked-in seed; run 'make remint'" >&2
  exit 1
fi

# A shallow checkout lacks the base commit; fetch it. No fallback to the tree's
# own seed: that is the check this mode exists to replace.
if ! git cat-file -e "$base:host/chez/seed/image.ss" 2>/dev/null; then
  git fetch -q --depth=1 origin "$base" 2>/dev/null || true
fi
for f in prelude image; do
  if ! git show "$base:host/chez/seed/$f.ss" > "$tmp/cur-$f.ss" 2>/dev/null; then
    echo "self-host FAILED: no host/chez/seed/$f.ss at JOLT_SELFHOST_BASE=$base" >&2
    exit 1
  fi
done
i=0
while [ "$i" -lt 8 ]; do
  i=$((i + 1))
  "$CHEZ" --script host/chez/bootstrap.ss \
    "$tmp/cur-prelude.ss" "$tmp/cur-image.ss" "$tmp/new-prelude.ss" "$tmp/new-image.ss" >/dev/null
  if diff -q "$tmp/cur-prelude.ss" "$tmp/new-prelude.ss" >/dev/null \
     && diff -q "$tmp/cur-image.ss" "$tmp/new-image.ss" >/dev/null; then
    if diff -q host/chez/seed/prelude.ss "$tmp/new-prelude.ss" >/dev/null \
       && diff -q host/chez/seed/image.ss "$tmp/new-image.ss" >/dev/null; then
      echo "self-host fixpoint: rebuilt from $base's seed in $i pass(es) == checked-in seed"
      exit 0
    fi
    echo "self-host FAILED: rebuilt from $base's seed, the fixpoint != checked-in seed;" >&2
    echo "  run 'make remint', and if the seed still differs, it holds code its sources do not emit" >&2
    exit 1
  fi
  mv "$tmp/new-prelude.ss" "$tmp/cur-prelude.ss"
  mv "$tmp/new-image.ss" "$tmp/cur-image.ss"
done
echo "self-host FAILED: no fixpoint after $i passes from $base's seed" >&2
exit 1

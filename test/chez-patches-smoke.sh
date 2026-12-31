#!/bin/sh
# ci/apply-chez-patches.sh and tools/cross-compile/make-pack.sh, on a small tree
# with two patches where the second edits a line the first adds: a patched tree is
# recognised, a new patch is added to it, and a pack is made only from a tree
# built after it was patched with the set jolt has now.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
fails=0
check() { # check LABEL WANT-STATUS WANT-TEXT command...
  label=$1 want=$2 text=$3; shift 3
  out=$("$@" 2>&1); got=$?
  if [ "$got" != "$want" ] || ! printf '%s\n' "$out" | grep -qF -- "$text"; then
    echo "  FAIL: $label (exit $got, want $want and \"$text\")"; printf '%s\n' "$out" | sed 's/^/    /'
    fails=$((fails + 1))
  fi
}

jolt=$work/jolt
mkdir -p "$jolt/ci" "$jolt/host/chez/chez-patches" "$jolt/tools/cross-compile"
cp "$root/ci/apply-chez-patches.sh" "$jolt/ci/"
cp "$root/tools/cross-compile/make-pack.sh" "$jolt/tools/cross-compile/"
patches=$jolt/host/chez/chez-patches
apply=$jolt/ci/apply-chez-patches.sh
hunk() { # hunk NAME OLD NEW
  printf -- '--- a/c/thread.c\n+++ b/c/thread.c\n@@ -1,3 +1,3 @@\n one\n-%s\n+%s\n three\n' "$2" "$3" > "$patches/$1"
}
hunk 0001-a.patch two TWO
hunk 0002-b.patch TWO 2

tree() { rm -rf "$1"; mkdir -p "$1/c"; printf 'one\ntwo\nthree\n' > "$1/c/thread.c"; }
src=$work/src
tree "$src"
check "an unpatched tree is reported" 1 "is not patched" sh "$apply" --check "$src"
check "the patches go in" 0 "applied 0002-b.patch" sh "$apply" "$src"
check "a patched tree passes --check" 0 "" sh "$apply" --check "$src"
check "a second run changes nothing" 0 "already patched" sh "$apply" "$src"
[ "$(sed -n 2p "$src/c/thread.c")" = 2 ] || { echo "  FAIL: the patched line"; fails=$((fails + 1)); }

mv "$src/jolt-chez-patches" "$work/list"
check "a patched tree without the list needs a fresh one" 1 "start from a fresh checkout" sh "$apply" "$src"
mv "$work/list" "$src/jolt-chez-patches"

# a pack: the files make-pack.sh collects, built after the patches
export CHEZ_SRC="$src"
pack=$jolt/tools/cross-compile/make-pack.sh
built() {
  mkdir -p "$1/tx/boot/tx" "$1/xc-tx/s"
  for f in petite.boot scheme.boot libkernel.a scheme.h; do : > "$1/tx/boot/tx/$f"; done
  : > "$1/xc-tx/s/xpatch"
}
built "$src"
touch -t 202001010000 "$src/jolt-chez-patches"
check "a patched build makes a pack" 0 "wrote target pack" sh "$pack" tx "$work/pack"
touch -t 201901010000 "$src/xc-tx/s/xpatch"
check "a tree patched after it was built is refused" 1 "built before" sh "$pack" tx "$work/pack2"
tree "$work/stock"; built "$work/stock"
CHEZ_SRC="$work/stock" check "a stock tree is refused" 1 "is not patched" sh "$pack" tx "$work/pack3"
[ ! -e "$work/pack2" ] && [ ! -e "$work/pack3" ] ||
  { echo "  FAIL: a refused pack was started"; fails=$((fails + 1)); }

hunk 0003-c.patch 2 deux
check "a new patch makes the tree stale" 1 "is not patched" sh "$apply" --check "$src"
check "only the new one is applied" 0 "applied 0003-c.patch" sh "$apply" "$src"
[ "$(sed -n 2p "$src/c/thread.c")" = deux ] || { echo "  FAIL: the third patch"; fails=$((fails + 1)); }
hunk 0001-a.patch two Two
check "a changed patch needs a fresh tree" 1 "fresh" sh "$apply" "$src"

if [ "$fails" -gt 0 ]; then echo "chez-patches smoke: $fails failure(s)"; exit 1; fi
echo "chez-patches smoke: PASS"

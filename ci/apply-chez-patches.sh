#!/bin/sh
# Apply jolt's Chez Scheme patches (host/chez/chez-patches/*.patch, in name
# order) to a cisco/ChezScheme source tree before it is configured:
#
#   sh ci/apply-chez-patches.sh <chez-src>
#   sh ci/apply-chez-patches.sh --check <chez-src>   # 1 unless it has them all
#
# Every workflow that builds Chez from source runs this right after the clone,
# and keys its Chez cache on the patches' hash, so a cached kernel is always
# the patched one. Idempotent: <chez-src>/jolt-chez-patches lists each patch as
# it goes in, with its checksum, and a listed one is skipped, so a tree restored
# from a cache or patched by an earlier step is left alone. The tree itself can't
# say: a patch whose lines a later one edits reads as unapplied there.
#
# The patches change the C kernel and Scheme sources (s/7.ss, s/inspect.ss,
# s/vfasl.ss, s/arm64.ss, s/x86_64.ss, s/syntax.ss, s/cp0.ss, s/cpnanopass.ss,
# s/np-languages.ss), so the kernel and boot files must come
# from the same patched build, which configure + make + install from one tree
# guarantees. A jolt built against a stock Chez (Homebrew, a distro) still
# works; it just pays the stock price for collect-safe foreign calls (see the
# comments in c/thread.c), keeps a copy of each string literal per form, gives
# a built binary's fn a copy of itself for its own self-reference,
# keeps stock Chez's placement of C arguments past the registers, and has no
# signal relay, so sun.misc.Signal falls back to blocking signals up front
# (host/chez/java/concurrency.ss), has no signal that ends a blocking call, so
# FileChannel.lock and a channel read or write on a FIFO or socket wait by
# polling (host/chez/java/nio-file.ss), records no inlining information for a
# top-level definition (sa-define-inlinable! defines it, uninlined), and keeps
# the s-expressions in what jolt compiles at run time's inspector information,
# roughly doubling a compiled namespace's heap and .so. It also writes nothing
# when it hits a memory fault, and keeps none of the fault's frames: the error
# is raised from a fresh stack, with a stack trace that has only the catch in it
# (c/schsig.c, JOLT_FAULT). And a thread looks for a requested collection only
# every 1000th call, so one that makes long foreign calls holds a collection or
# the exit up for as many.
set -eu

check=
if [ "${1-}" = --check ]; then check=1; shift; fi
src=${1:?usage: apply-chez-patches.sh [--check] <chez-src>}
here=$(cd "$(dirname "$0")/.." && pwd)
[ -f "$src/c/thread.c" ] || { echo "apply-chez-patches: $src is not a Chez source tree" >&2; exit 2; }

stamp=$src/jolt-chez-patches
line() { echo "$(basename "$1") $(cksum < "$1" | awk '{print $1 "-" $2}')"; }
want=$(for p in "$here"/host/chez/chez-patches/*.patch; do line "$p"; done)
have=$(cat "$stamp" 2>/dev/null || true)

if [ "$have" = "$want" ]; then
  [ -n "$check" ] || echo "apply-chez-patches: $src is already patched"
  exit 0
fi
if [ -n "$check" ]; then
  echo "apply-chez-patches: $src is not patched with this jolt's host/chez/chez-patches" >&2
  exit 1
fi
# What the tree has must be how the current set begins; anything else was
# patched with another version of a patch, which can't be taken out again.
case "$want
" in
  "$have
"*) ;;
  *) [ -z "$have" ] || {
       echo "apply-chez-patches: $src has other versions of these patches; start from a fresh checkout" >&2
       exit 1
     } ;;
esac

# git apply where there is git, and the tree is its own repository or in none
# (it works outside a repository too, so a release tarball is fine). Inside
# ANOTHER repository it would apply relative to that one's root and skip
# every file, so there, and where there is no git, patch(1).
use_git=
if command -v git >/dev/null 2>&1; then
  top=$(git -C "$src" rev-parse --show-toplevel 2>/dev/null || true)
  if [ -z "$top" ] || [ "$(cd "$top" && pwd -P)" = "$(cd "$src" && pwd -P)" ]; then
    use_git=1
  fi
fi
if [ -n "$use_git" ]; then
  apply() { git -C "$src" apply "$1"; }
else
  # -N refuses an already-applied hunk instead of offering to reverse it, and
  # -f keeps patch from asking.
  apply() { patch -d "$src" -p1 -N -f -s < "$1"; }
fi

for p in "$here"/host/chez/chez-patches/*.patch; do
  [ -f "$p" ] || continue
  name=$(basename "$p")
  # A CRLF checkout (Windows, without the -text attribute in .gitattributes)
  # turns every line into a mismatch against Chez's LF sources.
  if ! tr -d '\r' < "$p" | cmp -s - "$p"; then
    echo "apply-chez-patches: $name has CRLF line endings; it must be checked out as written (.gitattributes)" >&2
    exit 1
  fi
  entry=$(line "$p")
  if printf '%s\n' "$have" | grep -qxF -- "$entry"; then
    echo "apply-chez-patches: $name already applied"
  else
    # a jolt that kept no list may have patched the tree
    apply "$p" || {
      echo "apply-chez-patches: $name does not apply to $src, which is another Chez, or patched already and without a list of what went in; start from a fresh checkout" >&2
      exit 1
    }
    echo "$entry" >> "$stamp"
    echo "apply-chez-patches: applied $name"
  fi
done

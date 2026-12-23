#!/bin/sh
# Print the directory holding the MIR sources to compile, making it first if it
# is not there: vendor/mir with jolt's patches (host/chez/mir-patches/*.patch,
# in name order) applied to a copy, so the submodule's own tree stays clean.
#
#   dir=$(sh host/chez/mir-source.sh)
#
# Everything that compiles MIR takes its sources from here: make mirlib and
# build-jolt.ss, which every release, Windows and Nix build runs. The copy's
# mir.h defines JOLT_MIR_PATCHES and jolt_mir.c refuses to compile without it.
#
# The directory is target/mir-src/<hash of the sources, the patches and this
# script>, written once under a temporary name and never changed after, so two
# builds at once can share it and its path is the cache key for objects.
set -eu
cd "$(dirname "$0")/../.."
fail() { echo "mir-source: $*" >&2; exit 1; }

[ -f vendor/mir/c2mir/c2mir.c ] ||
  fail "vendor/mir is empty: git submodule update --init vendor/mir"
[ -f host/chez/mir-patches/0001-licm-keeps-overflow-insns.patch ] ||
  fail "host/chez/mir-patches is missing"

sha() { if command -v sha256sum >/dev/null 2>&1; then sha256sum "$@"; else shasum -a 256 "$@"; fi; }
hash=$(sha vendor/mir/*.[ch] vendor/mir/c2mir/*.[ch] vendor/mir/c2mir/*/*.[ch] \
           host/chez/mir-patches/*.patch host/chez/mir-source.sh | sha | cut -c1-16)
[ -n "$hash" ] || fail "could not hash the MIR sources"
out=target/mir-src/$hash
if [ -d "$out" ]; then echo "$out"; exit 0; fi

mkdir -p target/mir-src
tmp=target/mir-src/tmp.$$
rm -rf "$tmp"
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp"
# tr: a checkout with autocrlf (Windows) has CRLF sources, which no patch fits
for f in vendor/mir/*.[ch] vendor/mir/c2mir/*.[ch] vendor/mir/c2mir/*/*.[ch]; do
  to=$tmp/${f#vendor/mir/}
  mkdir -p "${to%/*}"
  tr -d '\r' < "$f" > "$to"
done

root=$(pwd -P)
n=0
for p in host/chez/mir-patches/*.patch; do
  name=${p##*/}
  tr -d '\r' < "$p" | cmp -s - "$p" ||
    fail "$name has CRLF line endings; it must be checked out as written (.gitattributes)"
  files=$(sed -n 's,^+++ b/,,p' "$p")
  [ -n "$files" ] || fail "$name changes no file"
  for f in $files; do cp "$tmp/$f" "$tmp/$f.before" || fail "$name: MIR has no $f"; done
  # git, or patch(1) where there is none (a Nix sandbox). Not patch first: on
  # Windows the one on PATH can be Strawberry Perl's 2.5.9, which dies on a good
  # patch ("Assertion failed: hunk"). git is told not to look above the copy for a
  # repository: inside jolt's it would skip every file and answer 0.
  if command -v git >/dev/null 2>&1; then
    (cd "$tmp" && unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE &&
      GIT_CEILING_DIRECTORIES="$root/target/mir-src" git -c core.autocrlf=false apply - ) < "$p" >&2 ||
      fail "$name does not apply to vendor/mir"
  else
    patch -d "$tmp" -p1 -N -f -s -F0 < "$p" >&2 || fail "$name does not apply to vendor/mir"
  fi
  for f in $files; do
    if cmp -s "$tmp/$f" "$tmp/$f.before"; then fail "$name left $f unchanged"; fi
    rm -f "$tmp/$f.before" "$tmp/$f.orig"
  done
  n=$((n + 1))
done
printf '\n#define JOLT_MIR_PATCHES %s\n' "$n" >> "$tmp/mir.h"

# another build may have finished the same copy meanwhile
[ -d "$out" ] || mv "$tmp" "$out"
echo "$out"

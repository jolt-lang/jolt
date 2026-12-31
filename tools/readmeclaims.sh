#!/bin/sh
# What README.md, CONTRIBUTING.md and llms.txt list has to be what the sources list:
# the platforms release.yml builds, and the stdlib namespaces compiled into the seed.
set -eu
cd "$(dirname "$0")/.."
bad=0

install=$(sed -n '/^## Install$/,/^With Homebrew:$/p' README.md | tr '\n' ' ')
targets=$(sed -n 's/^ *target: *\([a-z0-9_]*-[a-z]*\) *$/\1/p' .github/workflows/release.yml | sort -u)
[ -n "$targets" ] || { echo "readmecheck: no targets found in release.yml" >&2; exit 1; }
for t in $targets; do
  case "${t%-*}" in aarch64) arch=arm64 ;; *) arch=${t%-*} ;; esac
  case "${t##*-}" in
    linux) os=Linux ;; macos) os=macOS ;; windows) os=Windows ;; android) os=Android ;;
    *) os=${t##*-} ;;
  esac
  # "macOS arm64 and x86_64 (11+)": the names up to the comma are of one system
  printf '%s' "$install" | grep -Eq "$os [^,]*$arch" || {
    echo "readmecheck: README.md's Install section does not name $os $arch ($t in release.yml)" >&2
    bad=1
  }
done

namespaces=$(sed -n '/^(define ei-prelude-ns-files$/,/^$/s/.*(cons "\([^"]*\)" "stdlib\/.*/\1/p' host/chez/emit-image.ss)
[ -n "$namespaces" ] || { echo "readmecheck: no stdlib namespaces found in emit-image.ss" >&2; exit 1; }
for f in CONTRIBUTING.md llms.txt; do
  for n in $namespaces; do
    grep -Fq "\`$n\`" "$f" || {
      echo "readmecheck: $f does not list $n, which the seed holds (emit-image.ss ei-prelude-ns-files)" >&2
      bad=1
    }
  done
done
exit $bad

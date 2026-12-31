#!/bin/sh
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
if [ "$#" -ne 3 ]; then
  echo "Usage: tools/gen-api-manifest.sh <jolt> <target> <output>" >&2
  exit 2
fi
jolt=$1
target=$2
output=$3
case "$jolt" in /*) ;; *) jolt="$root/$jolt" ;; esac
case "$output" in /*) ;; *) output="$root/$output" ;; esac
if ! command -v clojure >/dev/null 2>&1; then
  echo "api-manifest: clojure not on PATH" >&2
  exit 1
fi
if ! java=$(sh "$root/test/conformance/oracle-java.sh"); then
  echo "api-manifest: the JDK test/conformance/profile.edn pins was not found; set JAVA_CMD" >&2
  exit 1
fi
v=$(sed -n 's/^ :clojure-version "\([^"]*\)".*/\1/p' "$root/test/conformance/profile.edn")
mkdir -p "$root/target" "$(dirname "$output")"
# Each run has a directory of its own: apidocs and apidocscheck run at once under
# make -j, and clojure -Spath writes a .cpcache where it runs.
work=$(mktemp -d "$root/target/api-manifest.XXXXXX")
trap 'rm -rf "$work"' EXIT HUP INT TERM
runtime="$work/runtime.edn"
cd "$root"
"$jolt" run tools/gen-runtime-api.clj "$target" "$runtime"
cp=$(cd "$work" && JAVA_CMD="$java" clojure -Spath -Sdeps "{:paths [] :deps {org.clojure/clojure {:mvn/version \"$v\"}}}")
"$java" -cp "$cp:$root/tools" clojure.main -m enrich-api-manifest "$output" "$runtime"

#!/bin/sh
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
if ! command -v clojure >/dev/null 2>&1; then
  echo "api-manifest: clojure not on PATH" >&2
  exit 1
fi
if ! java=$(sh "$root/test/conformance/oracle-java.sh"); then
  echo "api-manifest: the JDK test/conformance/profile.edn pins was not found; set JAVA_CMD" >&2
  exit 1
fi
v=$(sed -n 's/^ :clojure-version "\([^"]*\)".*/\1/p' "$root/test/conformance/profile.edn")
out="$root/target/api-manifest-tests"
mkdir -p "$out"
cp=$(cd "$out" && JAVA_CMD="$java" clojure -Spath -Sdeps "{:paths [] :deps {org.clojure/clojure {:mvn/version \"$v\"}}}")
cd "$root"
exec "$java" -cp "$cp:$root/tools:$root/test/tools" clojure.main -e "(require 'api-manifest-test)"

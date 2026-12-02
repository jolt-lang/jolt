#!/bin/sh
# run.sh — run the differential fuzzer (`make fuzz`, `make fuzzcheck`).
#
#   sh test/conformance/fuzz/run.sh selftest
#   sh test/conformance/fuzz/run.sh fuzz :seed 1 :batches 4 :size 300 :parallel 3
#   sh test/conformance/fuzz/run.sh shrink | reclassify | report | summary
#
# The driver runs on jolt (JOLT_BIN, default target/release/jolt). The oracle
# is JVM Clojure at the version and JDK test/conformance/profile.edn pins, the
# same oracle `make certify` uses. Skips when the clojure launcher is absent;
# fails when the pinned JDK is (set JAVA_CMD to point at it).
set -eu
root=$(cd "$(dirname "$0")/../../.." && pwd)
here="$root/test/conformance/fuzz"
if ! command -v clojure >/dev/null 2>&1; then
  echo "fuzz: clojure not on PATH — skipped"; exit 0
fi
if ! java=$(sh "$root/test/conformance/oracle-java.sh"); then
  echo "fuzz: the JDK test/conformance/profile.edn pins was not found; set JAVA_CMD" >&2; exit 1
fi
v=$(sed -n 's/^ :clojure-version "\([^"]*\)".*/\1/p' "$root/test/conformance/profile.edn")
out="${FUZZ_OUT:-$root/target/fuzz}"
mkdir -p "$out/oracle"
# -Spath from a scratch dir: no project deps.edn on the oracle's classpath, and
# the launcher's .cpcache lands under target/ rather than in the tree.
cp=$(cd "$out/oracle" && JAVA_CMD="$java" clojure -Spath -Sdeps "{:paths [] :deps {org.clojure/clojure {:mvn/version \"$v\"}}}")
jolt="${JOLT_BIN:-target/release/jolt}"
case "$jolt" in /*) ;; *) jolt="$root/$jolt" ;; esac
cmd="${1:-fuzz}"; [ $# -gt 0 ] && shift
if [ "$cmd" = selftest ]; then ns=jolt-fuzz.self-test; else ns=jolt-fuzz.main; set -- "$cmd" "$@"; fi
cd "$here"
FUZZ_HOME="$here" FUZZ_OUT="$out" FUZZ_JAVA="$java" FUZZ_CLOJURE_CP="$cp" FUZZ_JOLT="$jolt" \
  JOLT_NO_USER_DEPS=1 exec "$jolt" run -m "$ns" "$@"

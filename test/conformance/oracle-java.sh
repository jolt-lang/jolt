#!/bin/sh
# oracle-java.sh — print the java of the JDK the JVM oracle is pinned to.
#
# test/conformance/profile.edn pins the oracle's JDK (:oracle-jdk). A JDK other
# than that one reports its own java.* changes as jolt divergences, and the
# clojure launcher runs whatever java is first on PATH, which on a machine with
# several JDKs is rarely the pinned one. JAVA_CMD wins when set; otherwise look
# in the usual places (Homebrew, the Linux jvm directory, macOS java_home).
# Prints nothing and exits 1 when none is found. Used by `make certify` and
# `make fuzz`.
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
if [ -n "${JAVA_CMD:-}" ]; then echo "$JAVA_CMD"; exit 0; fi
jdk=$(sed -n 's/^ :oracle-jdk \([0-9]*\).*/\1/p' "$root/test/conformance/profile.edn")
if [ -z "$jdk" ]; then echo "oracle-java: no :oracle-jdk in test/conformance/profile.edn" >&2; exit 1; fi
for c in /opt/homebrew/opt/openjdk@$jdk/bin/java /usr/local/opt/openjdk@$jdk/bin/java \
         /usr/lib/jvm/java-$jdk-openjdk*/bin/java /usr/lib/jvm/temurin-$jdk-jdk*/bin/java \
         /usr/lib/jvm/java-$jdk-*/bin/java; do
  if [ -x "$c" ]; then echo "$c"; exit 0; fi
done
if [ -x /usr/libexec/java_home ]; then
  h=$(/usr/libexec/java_home -v "$jdk" 2>/dev/null) && [ -x "$h/bin/java" ] && { echo "$h/bin/java"; exit 0; }
fi
exit 1

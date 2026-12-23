#!/bin/sh
# java-render-check.sh — a class under host/chez/java renders a value as Java
# does: java-string-of (String.valueOf) or jolt-str-piece (str).
#
# jolt-str-render-one prints as print does, so a string inside a collection
# loses its quotes and a type's own toString is not asked. spit, StringBuilder,
# String/valueOf and a few dozen other sites called it, and (spit f {:a "b"})
# wrote {:a b}, which does not read back.
#
#   sh host/chez/java-render-check.sh
set -eu
cd "$(dirname "$0")/../.."

# inst-time.ss and tz-primitives.ss render zone ids and patterns through it.
hits=$(grep -n 'jolt-str-render-one' host/chez/java/*.ss \
  | grep -v '^host/chez/java/\(inst-time\|tz-primitives\)\.ss:' \
  | grep -v '^[^:]*:[0-9]*:[[:space:]]*;' || true)
if [ -n "$hits" ]; then
  echo "java-render-check: use java-string-of or jolt-str-piece (converters.ss), not"
  echo "                   jolt-str-render-one, whose collections print strings bare:"
  echo "$hits" | sed 's/^/  /'
  exit 1
fi
echo "java-render-check: values render through java-string-of or jolt-str-piece"

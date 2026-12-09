#!/bin/sh
# aot-cache-env smoke: a namespace whose compile read an environment variable
# is recompiled when that variable changes (#2178).
#
# A macro that expands (System/getenv "PROBE") bakes the value into the
# artifact. The cache recorded the files a compile read (#576) but not the
# variables, so a later run with another PROBE loaded the first run's
# expansion. The read now goes into the same .res list and its value into the
# key: set, changed and unset are three different keys, and a run with the same
# value as before is still a hit.

set -e

pass=0
fails=0
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
jolt="$root/target/release/jolt"
cache="$(mktemp -d)"
tmp="$(cd "$(mktemp -d)" && pwd -P)"
trap 'rm -rf "$cache" "$tmp"' EXIT
mkdir -p "$tmp/proj/src/probe"

cat > "$tmp/proj/src/probe/envns.clj" <<'EOF'
(ns probe.envns)
(defmacro probe-env [] (or (System/getenv "PROBE") "unset"))
(defn expanded [] (probe-env))
EOF
cat > "$tmp/proj/src/probe/user.clj" <<'EOF'
(ns probe.user (:require [probe.envns :as e]))
(defn via [] (e/expanded))
EOF
cat > "$tmp/proj/src/probe/plain.clj" <<'EOF'
(ns probe.plain)
(defn runtime [] (or (System/getenv "PROBE") "unset"))
EOF
echo '{:paths ["src"]}' > "$tmp/proj/deps.edn"
cat > "$tmp/proj/q.clj" <<'EOF'
(require 'probe.user 'probe.plain)
(println (probe.user/via) (probe.plain/runtime))
EOF

# JOLT_AOT_TWO_STAGE=0 publishes on the first miss, and JOLT_AOT_ASYNC=0 compiles
# in-process, so the next run is a hit rather than waiting for another miss or a
# detached worker. $1 is PROBE, "-" for unset.
jolt_with() {
  probe="$1"; shift
  (cd "$tmp/proj"
   if [ "$probe" = "-" ]; then unset PROBE; else PROBE="$probe"; export PROBE; fi
   JOLT_AOT_CACHE=1 JOLT_AOT_TWO_STAGE=0 JOLT_AOT_ASYNC=0 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 \
     "$@" "$jolt" q.clj)
}
run() { jolt_with "$1" env 2>&1 || true; }
# 1 when namespace probe.$2 was served from the cache, else 0
hits() {
  jolt_with "$1" env JOLT_DEBUG=1 2>&1 >/dev/null \
    | grep -c "\[jolt.aot\] hit probe\.$2\$" || true
}
# 1 when namespace probe.$2 was compiled (a cache miss), else 0
misses() {
  jolt_with "$1" env JOLT_DEBUG=1 2>&1 >/dev/null \
    | grep -c "\[jolt.aot\] miss probe\.$2\$" || true
}

check() {
  label="$1"; got="$2"; want="$3"
  if [ "$got" = "$want" ]; then
    echo "PASS: ($label) $want"; pass=$((pass+1))
  else
    echo "FAIL: ($label) got '$got', want '$want'"; fails=$((fails+1))
  fi
}

check a "$(run one)" "one one"         # cold: fills the cache
check b "$(hits one envns)" 1          # same value: a hit
check c "$(run two)" "two two"         # changed: the expansion follows
check d "$(run -)" "unset unset"       # unset is a value of its own
check e "$(run one)" "one one"         # and back
# each value keys its own artifact, so going back to one is a hit, not a compile
check e2 "$(hits one envns)" 1
# the consumer folds the reader's key, so it recompiles with it
check f "$(hits three user)" 0
# a namespace that never read the variable while compiling keeps its artifact
check g "$(hits three plain)" 1

# (h) alternating one, two, one, two from an empty cache compiles each value
# once: the first two runs miss, the next two hit.
rm -rf "$cache"; cache="$(mktemp -d)"
alt="$(misses one envns)$(misses two envns)$(misses one envns)$(misses two envns)"
check h "$alt" "1100"
alt="$(hits one envns)$(hits two envns)"
check h2 "$alt" "11"

echo
echo "aot-cache-env smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

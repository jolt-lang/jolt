#!/bin/sh
# A cached namespace must report the original Clojure call site. The compiler
# stores the marker table with the code, so neither launch needs a .scm file.
set -e

pass=0
fails=0
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="bin/jolt"
cache="$(mktemp -d)"
tmp="$(mktemp -d)"
mkdir -p "$tmp/src/mylib"

cat > "$tmp/src/mylib/core.clj" <<'EOF'
(ns mylib.core)
;; throw in operand position: a tail-position throw TCO-erases boom's frame from
;; the live continuation, and this check drives the continuation path.
(defn boom []
  (+ 1
     (throw (ex-info "boom" {}))))
EOF

run_app() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$1" JOLT_QUIET=1 JOLT_DEBUG=1 \
    JOLT_TRACE=1 JOLT_GUARDED_INLINE=0 \
    "$jolt" -e "
      (require 'jolt.deps)
      (jolt.deps/add-deps {:deps {'mylib/mylib {:local/root \"$tmp\"}}})
      (require 'mylib.core)
      (println (mylib.core/boom))" 2>&1 || true
}

for state in miss hit; do
  out="$(run_app "$cache")"
  if printf '%s\n' "$out" | grep -Fq "[jolt.aot] $state mylib.core" \
     && printf '%s\n' "$out" | grep -Eq 'mylib[.]core/boom \((.*/)?mylib/core[.]clj:6\)'; then
    echo "PASS: $state reports the throwing call on line 6"
    pass=$((pass+1))
  else
    echo "FAIL: $state did not report mylib.core/boom on line 6"
    printf '%s\n' "$out" | tail -25
    fails=$((fails+1))
  fi
done

echo
echo "aot-cache-path smoke: $pass passed, $fails failed"
rm -rf "$cache" "$tmp"
[ "$fails" -eq 0 ]

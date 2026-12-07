#!/bin/sh
# hash-js-parity.sh — the js bodies of hasheq.ss's hash entry points against
# its Scheme bodies (see hash-js-parity.scm). JOLT_GSI/JOLT_GSC name the
# Gambit binaries; the js link needs the prefix's lib/_gambit.js.
set -eu
cd "$(dirname "$0")"
tmp=$(mktemp -d "${TMPDIR:-/tmp}/hash-js-parity.XXXXXX")
trap 'rm -rf "$tmp"' EXIT

# hasheq.ss up to its caches: the hash arithmetic, no runtime dependencies
end=$(grep -n '^;; String hasheq cache' hasheq.ss | cut -d: -f1)
{ head -n "$((end - 1))" hasheq.ss | grep -v '^(define symbol-hasheq-cache'
  cat hash-js-parity.scm; } > "$tmp/parity.scm"

"$JOLT_GSI" "$tmp/parity.scm" > "$tmp/gsi.txt"
"$JOLT_GSC" -target js -exe -o "$tmp/parity.js" "$tmp/parity.scm"
grep -q joltM3MixK1 "$tmp/parity.js" || { echo "hash-js-parity: the js build did not take the js arm" >&2; exit 1; }
node "$tmp/parity.js" < /dev/null > "$tmp/js.txt"

grep -v '^(fixnum ' "$tmp/gsi.txt" > "$tmp/gsi-main.txt"
grep -v '^(fixnum ' "$tmp/js.txt" > "$tmp/js-main.txt"
if ! diff "$tmp/gsi-main.txt" "$tmp/js-main.txt" > "$tmp/diff.txt"; then
  head -20 "$tmp/diff.txt"; echo "hash-js-parity: FAILED — the js hash bodies disagree with the Scheme ones" >&2; exit 1
fi
grep '^(fixnum ' "$tmp/gsi.txt" | sort > "$tmp/gsi-fx.txt"
grep '^(fixnum ' "$tmp/js.txt" | sort > "$tmp/js-fx.txt"
bad=$(comm -13 "$tmp/gsi-fx.txt" "$tmp/js-fx.txt")
if [ -n "$bad" ]; then
  printf '%s\n' "$bad" | head -10; echo "hash-js-parity: FAILED — fixnum hash rows disagree" >&2; exit 1
fi
echo "hash-js-parity: $(wc -l < "$tmp/js.txt" | tr -d ' ') row(s) agree between the js and Scheme bodies"

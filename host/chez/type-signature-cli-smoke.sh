#!/bin/sh

# Real CLI proof for signature sidecars: a closed-world build emits EDN, a fresh
# open-world process reads it without WP inference, and both binaries agree.
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root" || exit 1

jolt="${JOLT_BIN:-bin/jolt}"
case "$jolt" in /*) ;; *) jolt="$root/$jolt" ;; esac

csv="$JOLT_CHEZ_CSV"
if [ -z "$csv" ]; then
  chez_bin="${JOLT_CHEZ:-$(command -v chez || command -v chezscheme || command -v scheme || command -v petite || true)}"
  if [ -n "$chez_bin" ]; then
    base="$(cd "$(dirname "$chez_bin")/.." 2>/dev/null && pwd)"
    for d in "$base"/lib/csv*/*/; do
      [ -f "${d}libkernel.a" ] && csv="${d%/}" && break
    done
  fi
fi
if ! command -v cc >/dev/null 2>&1 || [ -z "$csv" ] || [ ! -f "$csv/scheme.h" ] || [ ! -f "$csv/libkernel.a" ]; then
  echo "type-signature CLI: skipped (Chez kernel dev files or C compiler not available)"
  exit 0
fi
export JOLT_CHEZ_CSV="$csv"

app="$root/test/chez/type-signature-app"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
sigs="$tmp/signatures.edn"
fails=0

fail() {
  echo "  FAIL: $*"
  fails=$((fails + 1))
}

build_app() {
  out="$1"; shift
  JOLT_PWD="$app" JOLT_CACHE_DIR="$tmp/aot" JOLT_BUILD_CACHE=0 JOLT_RUNTIME_CACHE=0 \
    "$jolt" build -m typesig.core -o "$out" "$@"
}

if ! (export JOLT_EMIT_SIGNATURES="$sigs"; build_app "$tmp/closed") >"$tmp/closed.log" 2>&1; then
  tail -20 "$tmp/closed.log"
  echo "type-signature CLI: initial closed-world build failed"
  exit 1
fi
[ -s "$sigs" ] || fail "closed-world build did not emit a sidecar"
grep -qF 'typesig.core/hot' "$sigs" || fail "emitted sidecar omits hot"
grep -qF 'typesig.core/dist2' "$sigs" || fail "emitted sidecar omits dist2"
grep -qF 'typesig.core/->Point' "$sigs" || fail "emitted sidecar omits the record param"
cp "$sigs" "$tmp/first.edn"

# The second closed-world build replaces the same destination. Disabling the WP
# memo must not change the bytes, since both modes consume the final :rets map.
if ! (export JOLT_NO_WP_MEMO=1 JOLT_EMIT_SIGNATURES="$sigs"; build_app "$tmp/closed-nomemo") >"$tmp/nomemo.log" 2>&1; then
  fail "repeat emission with JOLT_NO_WP_MEMO=1 failed"
  tail -5 "$tmp/nomemo.log"
else
  cmp -s "$tmp/first.edn" "$sigs" || fail "memo and no-memo sidecars differ"
  if ls "$sigs".tmp-* >/dev/null 2>&1; then
    fail "atomic sidecar publication left a temporary file"
  fi
fi

# This is a separate Jolt process and build unit. No WP inference runs; the
# emitted declarations alone must specialize the app while preserving results.
if ! (unset JOLT_EMIT_SIGNATURES; export JOLT_NO_WP_INFER=1 JOLT_TYPE_SIGNATURES="$sigs"; build_app "$tmp/open" --no-direct-link) >"$tmp/open.log" 2>&1; then
  fail "fresh open-world build with sidecar failed"
  tail -5 "$tmp/open.log"
else
  open_output="$("$tmp/open" 2>&1)"
  expected='6.25
10.0
25.0'
  [ "$open_output" = "$expected" ] || fail "open-world binary output was [$open_output]"
  if ! cat "$tmp/open.build"/app-[0-9]*.ss 2>/dev/null | grep -qF 'fl*'; then
    fail "open-world sidecar did not produce specialized fl* code"
  fi
fi

# An explicit request must not be silently ignored or leave a stale artifact.
if (export JOLT_EMIT_SIGNATURES="$tmp/dev.edn"; build_app "$tmp/dev" --dev) >"$tmp/dev.log" 2>&1; then
  fail "dev build silently accepted JOLT_EMIT_SIGNATURES"
else
  grep -qF 'requires whole-program inference' "$tmp/dev.log" || fail "dev emission error is not explicit"
fi
if (export JOLT_NO_WP_INFER=1 JOLT_EMIT_SIGNATURES="$tmp/no-wp.edn"; build_app "$tmp/no-wp") >"$tmp/no-wp.log" 2>&1; then
  fail "JOLT_NO_WP_INFER silently accepted JOLT_EMIT_SIGNATURES"
else
  grep -qF 'requires whole-program inference' "$tmp/no-wp.log" || fail "disabled-WP emission error is not explicit"
fi

# Non-convergence publishes an empty artifact instead of leaving stale data.
if ! (export JOLT_WP_MAX_ROUNDS=0 JOLT_EMIT_SIGNATURES="$tmp/nonconverged.edn"; build_app "$tmp/nonconverged") >"$tmp/nonconverged.log" 2>&1; then
  fail "non-converged closed-world build failed unexpectedly"
  tail -5 "$tmp/nonconverged.log"
else
  grep -qF 'writing empty type signature sidecar' "$tmp/nonconverged.log" || fail "non-converged emission has no explicit warning"
  grep -qF ':vars {}' "$tmp/nonconverged.edn" || fail "non-converged emission is not empty"
  if grep -qF 'typesig.core/hot' "$tmp/nonconverged.edn"; then
    fail "non-converged emission retained an inferred declaration"
  fi
fi

if [ "$fails" -eq 0 ]; then
  echo "type-signature CLI: closed emit, repeat/no-memo, fresh open read, and lifecycle checks passed"
else
  echo "type-signature CLI: $fails failed"
fi
[ "$fails" -eq 0 ]

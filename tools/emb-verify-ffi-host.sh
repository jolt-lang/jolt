#!/usr/bin/env bash
# emb-verify-ffi-host.sh — the zero-friction proof of the jolt.ffi seam.
#
# This is the easiest way to see the embedded foreign-function seam work: it
# needs nothing but a C compiler and jolt (no microcontroller toolchain, no
# emulator). It compiles a tiny C library, builds a jolt program that calls it
# through (jolt.ffi/__cfn ...), runs the result natively, and checks the answers.
#
# What it proves about the seam (jolt-core/jolt/backend_c.clj's :ffi-fn lowering
# + bin/jolt-emb's JOLT_EMB_LIB_SRC link):
#   - a jolt program can declare and call plain C functions,
#   - the integer, double, and boolean type conversions agree across the boundary,
#   - external sources link into the firmware image (the same path an Arduino
#     library takes — see emb/demo/libraries/).
#
# Run it directly, or as part of the suite:  sh tools/emb-test-libraries.sh
# Prereqs: jolt on PATH (the repo's bin/jolt counts), cc. Nothing else.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
PATH="$ROOT/bin:$PATH"   # prefer the repo's own jolt when present
cd "$ROOT"

pass=0; fail=0
ok()  { pass=$((pass+1)); echo "ok  $1"; }
bad() { fail=$((fail+1)); echo "FAIL $1"; }
check() { if echo "$3" | grep -q -- "$2"; then ok "$1"; else bad "$1: expected [$2] in [$3]"; fi; }

# ---- graceful skip when the (minimal) prereqs are absent ----
missing=()
command -v jolt >/dev/null 2>&1 || missing+=("jolt (build it, or put bin/jolt on PATH)")
command -v cc   >/dev/null 2>&1 || missing+=("a C compiler (cc)")
if [ ${#missing[@]} -gt 0 ]; then
  echo "SKIP: emb-verify-ffi-host needs: ${missing[*]}"
  echo "SKIP: this rung is the zero-friction ffi proof; it has no hardware prereqs."
  echo "emb-verify-ffi-host: SKIP - missing prereqs (0 failed)"
  exit 0
fi

TMP="$(mktemp -d /tmp/emb-ffi-host-XXXXXX)"
trap 'rm -rf "$TMP"' EXIT

# ---- a tiny C library. The ffihost_ prefix keeps it clear of the runtime's
#      own je_ namespace (jolt_emb.h declares je_add and friends). ----
cat > "$TMP/lib.c" <<'EOF'
#include <stdint.h>
#include <stdbool.h>
int64_t ffihost_add(int64_t a, int64_t b) { return a + b; }
double  ffihost_scale(double x, double k) { return x * k; }
bool    ffihost_is_even(int64_t n) { return (n & 1) == 0; }
int64_t ffihost_identity(int64_t n) { return n; }
EOF

# ---- the jolt side: the FFI surface lives in its own namespace (ffi.jolt),
#      which the demo simply imports. def-ffi declares the signature table and
#      def-ffn binds each entry; the emb front end (tools/emb-compile.clj)
#      rewrites those into plain jolt.ffi/__cfn defs, so the emitted C is
#      identical to spelling __cfn out. prog.jolt carries no FFI machinery. ----
cat > "$TMP/ffi.jolt" <<'EOF'
(ns ffi)
(def-ffi '{add   {:c-symbol "ffihost_add"      :argtypes [:int64 :int64]   :rettype :int64}
           scale {:c-symbol "ffihost_scale"    :argtypes [:double :double] :rettype :double}
           even  {:c-symbol "ffihost_is_even"  :argtypes [:int64]          :rettype :bool}
           ident {:c-symbol "ffihost_identity" :argtypes [:int64]          :rettype :int64}})
(def-ffn add)
(def-ffn scale)
(def-ffn even)
(def-ffn ident)
EOF

cat > "$TMP/prog.jolt" <<'EOF'
(ns ffi-host
  (:require [ffi]))
(prn (add 40 2))
(prn (scale 6.5 2))
(prn (even 4))
(prn (even 3))
(prn (ident 7))
(println "ffi-host done")
EOF

# ---- build (jolt source -> IR -> C, linked with the C library) and run ----
if ! JOLT_EMB_LIB_SRC="$TMP/lib.c" bin/jolt-emb build host "$TMP/prog.jolt" "$TMP/out" >"$TMP/build.log" 2>&1; then
  bad "build: see $TMP/build.log"
  echo "emb-verify-ffi-host: $pass passed, $fail failed"
  exit 1
fi
OUT="$("$TMP/out/prog.elf")"

check "int64 add (40+2)"        "42"           "$OUT"
check "double scale (6.5*2)"    "13.0"         "$OUT"
check "bool true (even 4)"      "true"         "$OUT"
check "bool false (even 3)"     "false"        "$OUT"
check "int64 identity (7)"      "7"            "$OUT"
check "completion marker"       "ffi-host done" "$OUT"

echo "emb-verify-ffi-host: $pass passed, $fail failed"
[ "$fail" -eq 0 ]

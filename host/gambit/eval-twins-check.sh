#!/bin/sh
# eval-twins-check.sh — every macro the emitter can put in call position has a
# function twin in host/gambit/eval-fns.ss (POSIX sh, no Gambit needed;
# `make gambittwins`).
#
# Compiled code the Gambit boot evals at run time cannot see the unit's macros
# (eval-fns.ss says why), so a call-position macro — jolt-nil?, jolt-n+,
# jolt-identical? — has to exist as a same-named FUNCTION in the interaction
# environment, or the first eval'd use raises "Unbound variable". The set is
# derived, not remembered: every procedure jolt-core/jolt/op_registry.clj names
# for a call (:call, :fixed, and the typed :dbl, :lng and :bd) and the numeric op
# names the back end emits (its jolt-l* / jolt-n* tables, in backend_scheme.clj
# and backend_scheme/*.clj), intersected with the names host/chez/*.ss and
# host/gambit/*.ss define as syntax: directly, through the adapter's
# sa-define-sourced-syntax, or by a macro that defines macros (define-n-cmp).
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root" || exit 1
tmp="$(mktemp -d)"; trap 'rm -rf "$tmp"' EXIT

{
  grep -oE ':(call|dbl|lng|bd) "[^"]+"|:fixed \{[^}]*\}' jolt-core/jolt/op_registry.clj \
    | grep -oE '"[^"]+"' | tr -d '"'
  grep -ohE '"jolt-[ln]-?[^" ]*"' jolt-core/jolt/backend_scheme.clj jolt-core/jolt/backend_scheme/*.clj | tr -d '"'
} | LC_ALL=C sort -u > "$tmp/heads"

# the macros whose own expansion defines one, called name in each of them
awk '/^\(define-syntax / { m = $2 }
     /^ +\((sa-define-sourced-syntax|define-syntax) name/ { print m }' \
  host/chez/*.ss host/gambit/*.ss | LC_ALL=C sort -u > "$tmp/definers"
{
  echo define-syntax
  cat "$tmp/definers"
} | while read -r form; do
  grep -ohE "^\\($form [^ )]+" host/chez/*.ss host/gambit/*.ss
done | sed 's/^([^ ]* //' | LC_ALL=C sort -u > "$tmp/macros"

grep -oE '\(%eval-fn \(define \(?[^ )]+' host/gambit/eval-fns.ss \
  | sed -E 's/.*\(define \(?//' | LC_ALL=C sort -u > "$tmp/twins"

LC_ALL=C comm -12 "$tmp/heads" "$tmp/macros" > "$tmp/call-macros"
LC_ALL=C comm -23 "$tmp/call-macros" "$tmp/twins" > "$tmp/missing"

n="$(grep -c . "$tmp/call-macros")"
if [ -s "$tmp/missing" ]; then
  echo "gambit eval twins: $n call-position macro(s); these have NO function twin in host/gambit/eval-fns.ss:" >&2
  sed 's/^/  /' "$tmp/missing" >&2
  echo "Add a (%eval-fn (define (NAME …) …)) for each, with the macro's own fallback body." >&2
  exit 1
fi
echo "gambit eval twins: $n call-position macro(s), every one twinned in eval-fns.ss"

#!/bin/sh
# table-lock-check.sh — wrapper for the gate over the runtime's hashtables (POSIX sh).
#
# Runs host/chez/table-lock-check.ss under the build's Chez, first over the fixture whose
# races it has to see, then over the runtime. The checker reads the runtime's files as
# data and fails on a table that two threads can write without a lock in common;
# host/chez/table-lock-allowlist.txt holds the uses it cannot follow, with the reason
# each is safe.
#
#   --all   name the lock of every table
#
# Chez resolution mirrors host/chez/portability-check.sh: JOLT_CHEZ wins (the
# Makefile hands down the interpreter it selected), then a PATH search.
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root" || exit 1

if [ -z "${JOLT_CHEZ:-}" ]; then
  for c in chez chezscheme; do
    if command -v "$c" >/dev/null 2>&1; then
      JOLT_CHEZ="$c"
      break
    fi
  done
  if [ -z "${JOLT_CHEZ:-}" ]; then
    echo "table-lock check: no Chez Scheme executable found on PATH" >&2
    exit 1
  fi
fi

"$JOLT_CHEZ" --script host/chez/table-lock-check.ss --fixture || exit 1
exec "$JOLT_CHEZ" --script host/chez/table-lock-check.ss "$@"

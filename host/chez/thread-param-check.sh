#!/bin/sh
# thread-param-check.sh -- every parameter of the runtime says which threads its
# value is for.
#
# Chez copies a thread parameter into each thread forked while it is set, and a
# pool's worker or a fiber carrier lives as long as the process. So one that holds
# what is true only during a call (the bindings, a transaction, a reader's options)
# has to start afresh on a new thread, and a plain parameter, one value for all
# threads, must not hold such a thing at all. The adapter has a constructor for each
# case (scheme-adapter-runtime.ss, "parameters"): sa-make-fresh-parameter, which the
# fork resets, and sa-make-inherited-parameter and sa-make-process-parameter, which
# do not expand without the reason written out. A bare make-thread-parameter or
# make-parameter anywhere else in the runtime fails here.
set -eu
cd "$(dirname "$0")/../.."
bad=$(grep -nE '^[^;]*[^a-z-]make-(thread-)?parameter[^a-z-]' \
           host/chez/*.ss host/chez/java/*.ss host/gambit/*.ss \
        | grep -vE "^host/(chez|gambit)/scheme-adapter-runtime\.ss:[0-9]+:.*[(]make-(thread-)?parameter v[)]" \
        | grep -vF 'host/gambit/prelude-shims.ss:' \
        | grep -v '^host/gambit/boot-' || true)   # boot-*.ss are built, not source
if [ -n "$bad" ]; then
  echo "threadparamcheck: which threads is the value for? Make it with one of the" >&2
  echo "sa-make-*-parameter constructors (host/chez/scheme-adapter-runtime.ss):" >&2
  printf '%s\n' "$bad" >&2
  exit 1
fi
echo "threadparamcheck: every parameter of the runtime says which threads its value is for"

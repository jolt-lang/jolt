#!/bin/sh
# Opt-in like ci/bench-gate.sh. Run on a quiet Blood host, outside CI shards.
# Arguments go to the same entry point used locally. No PR or release tokens.
set -eu
cd "$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)"
bb bench/blood-gate/test.bb || exit 2
if [ "$#" -eq 0 ]; then set -- quick; fi
exec bb bench/blood-gate.bb "$@"

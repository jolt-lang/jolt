#!/bin/sh
# Load-only Phase 0 measurement for lazy fn-body analysis (#2167).
set -eu

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(CDPATH= cd -- "$script_dir/../.." && pwd)
jolt="${JOLT_BIN:-$root/target/release/jolt}"
corpus="${1:-bench}"
[ -x "$jolt" ] || { echo "error: no jolt at $jolt" >&2; exit 1; }

export JOLT_AOT_CACHE=0
export JOLT_NO_USER_DEPS=1

case "$corpus" in
  bench)
    work=$(mktemp -d)
    trap 'rm -rf "$work"' EXIT
    NS="${NS:-80}" FNS="${FNS:-60}" sh "$script_dir/gen.sh" "$work/project"
    cd "$work/project"
    requires="(require 'workload.main)"
    checksum="(workload.main/run 42)"
    set -- "$jolt"
    ;;
  sci)
    cd "$root"
    requires="(require 'sci.core 'clojure.tools.reader)"
    checksum="(+ (sci.core/eval-string \"(+ 1 2)\") (count (ns-publics 'sci.core)) (count (pr-str (clojure.tools.reader/read-string \"(+ 1 2)\"))))"
    set -- "$jolt" -Sdeps '{:paths ["vendor/tools.reader/src/main/clojure"] :deps {borkdude/sci {:local/root "vendor/sci"}}}'
    ;;
  *) echo "usage: $0 [bench|sci]" >&2; exit 2 ;;
esac

expr="(when-let [reset (resolve 'jolt.host/phase0-reset!)] (reset))
(def phase0-t0 (System/nanoTime))
$requires
(def phase0-t1 (System/nanoTime))
(printf \"PHASE0-LOAD corpus=$corpus seconds=%.6f\\n\" (/ (- phase0-t1 phase0-t0) 1e9))
(when-let [report (resolve 'jolt.analyzer/phase0-report)] (report))
(def phase0-checksum $checksum)
(printf \"PHASE0-CHK corpus=$corpus checksum=%s\\n\" phase0-checksum)"

"$@" -e "$expr"

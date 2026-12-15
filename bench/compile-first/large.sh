set -eu
cd "$(dirname "$0")"
ROOT="$PWD"
bin="$ROOT/$1"
cd clj200k
export JOLT_CACHE_DIR="$ROOT/cache-$1-large" JOLT_NO_USER_DEPS=1
mkdir -p "$JOLT_CACHE_DIR"
for phase in "${@:2}"; do
  echo "$1 $phase"
  mode=run
  if [ "$phase" = script ]; then mode=script; fi
  /usr/bin/time -lp "$bin" "$mode" measure.clj 42 1 <<EOF
run
run
EOF
  t=$SECONDS
  while find "$JOLT_CACHE_DIR" -name 'aot-jobs-*.edn' | grep -q .; do sleep .2; done
  echo "settle=$((SECONDS-t)) files=$(find "$JOLT_CACHE_DIR" -name '*.so' | wc -l) size=$(du -sh "$JOLT_CACHE_DIR")"
done

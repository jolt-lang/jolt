#!/bin/bash
# From the experiment directory, supply the clean PR checkout, a fresh
# destination OUTSIDE the checkout, and optionally the generated clj200k directory.
set -eu
repo=$(cd "$1" && pwd -P)
out=$2
if [ "$#" -gt 2 ]; then large=$(cd "$3" && pwd -P); fi
: "${JOLT_CHEZ:?Use the patched Chez interpreter selected by Jolt}"
test "$(git -C "$repo" rev-parse HEAD)" = 19ef6c9af8d7afaae0f48ddc6c891bc2daecc07a
test -x "$repo/target/release/jolt"
test -s "$repo/host/chez/seed/image.ss"
test ! -e "$out"
mkdir "$out"
out=$(cd "$out" && pwd -P)
case "$out" in "$repo"/*) echo "Pick a destination outside the source checkout"; exit 1;; esac
assets=$(cd "$(dirname "$0")" && pwd -P)
cp "$assets"/*.sh "$assets"/*.py "$out/"
cp "$repo/target/release/jolt" "$out/baseline"
if [ "$#" -gt 2 ]; then cp -R "$large" "$out/clj200k"; fi
mkdir "$out/src"
rsync -a --exclude=.git --exclude=/target --exclude=/.cache "$repo/" "$out/src/"
cd "$out/src"
cp "$assets"/../../host/chez/{interp,rt,loader,compile-eval,cli-core,ondemand}.ss host/chez/
export JOLT_VERSION=v0.8.34-experiment JOLT_NO_USER_DEPS=1
"$JOLT_CHEZ" --script host/chez/build-jolt.ss release target/release/jolt
cp target/release/jolt ../lean

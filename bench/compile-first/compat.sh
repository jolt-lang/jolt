set -eu
cd src
export JOLT_BIN="$PWD/target/release/jolt" JOLT_CACHE_DIR="$PWD/../compat-cache" JOLT_NO_USER_DEPS=1 JOLT_BUILD_CACHE_DIR="$PWD/../build-cache"
sed 's|^jolt="bin/jolt"|jolt="target/release/jolt"|' test/chez/aot-cache-smoke.sh > test/chez/exp-cache.sh
bash test/chez/exp-cache.sh

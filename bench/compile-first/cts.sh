set -eu
export JOLT_NO_USER_DEPS=1 JOLT_BIN="$PWD/lean" JOLT_CTS_JOBS=3 JOLT_CACHE_DIR="$PWD/cts-cache"
cd src
bash host/chez/cts.sh

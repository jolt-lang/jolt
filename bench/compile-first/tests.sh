set -u
export JOLT_BIN="$PWD/lean" JOLT_CACHE_DIR="$PWD/test-cache" JOLT_NO_USER_DEPS=1
cd src
for test in test/chez/{ondemand,compile-path,aot-cache-env,aot-cache-source-path,aot-cache-star-file}-smoke.sh host/chez/watch-smoke.sh host/chez/loaderconf.sh; do
  printf '\n===== %s =====\n' "$test"
  sh "$test"
  echo "exit=$?"
done

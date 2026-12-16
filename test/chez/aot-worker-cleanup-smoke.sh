#!/bin/sh
# The Windows job calls this by its old worker-test name. Namespace compilation
# is synchronous now. Check publication at process exit and reuse on the next run.
set -eu
jolt="${JOLT_BIN:-target/release/jolt}"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/proj/src/mylib" "$tmp/cache"
for i in 1 2 3; do
  printf '(ns mylib.n%s)\n(defn f [] %s)\n' "$i" "$i" > "$tmp/proj/src/mylib/n$i.clj"
done

case "$(uname -s)" in
  MINGW*|MSYS*|CYGWIN*) root="$(cygpath -m "$tmp")" ;;
  *) root="$tmp" ;;
esac
export JOLT_NO_USER_DEPS=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$root/cache" JOLT_PROJ="$root/proj"
run() {
  "$jolt" -e "
    (require 'jolt.deps)
    (jolt.deps/add-deps {:deps {'mylib/mylib {:local/root (System/getenv \"JOLT_PROJ\")}}})
    (require 'mylib.n1 'mylib.n2 'mylib.n3)
    (println (+ (mylib.n1/f) (mylib.n2/f) (mylib.n3/f)))"
}
run >"$tmp/cold"
for i in 1 2 3; do
  if [ -z "$(find "$tmp/cache" -name "mylib.n$i*.so" -print)" ]; then
    echo "FAIL: mylib.n$i was not published before exit" >&2
    exit 1
  fi
done
if [ -n "$(find "$tmp/cache" -name 'aot-jobs-*' -print)" ]; then
  echo "FAIL: a namespace load left worker files in the cache" >&2
  exit 1
fi
JOLT_DEBUG=1 run >"$tmp/warm" 2>"$tmp/log" || { cat "$tmp/log" >&2; exit 1; }
for i in 1 2 3; do
  grep -Fq "hit mylib.n$i" "$tmp/log" || { cat "$tmp/log" >&2; exit 1; }
done
if [ "$(tr -d '\r' <"$tmp/cold")" != 6 ] || [ "$(tr -d '\r' <"$tmp/warm")" != 6 ]; then
  echo "FAIL: expected 6 on both cold and warm loads" >&2
  cat "$tmp/cold" "$tmp/warm" >&2
  exit 1
fi
echo "PASS: all three namespaces were published before exit and reused"

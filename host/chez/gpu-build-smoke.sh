#!/bin/sh

# gpu-build smoke: a program with jolt.gpu kernels answers the same under jolt
# run and as a jolt build binary, whose shaders were compiled at build time.
# On a machine without a GPU both say so, which still checks that the binary
# builds and that asking for a device it does not have is not an error.
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root" || exit 1
jolt="${JOLT_BIN:-bin/jolt}"
case "$jolt" in /*) ;; *) jolt="$root/$jolt" ;; esac

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
want="[0.0 1.0 4.0 9.0 16.0]
30.0
out of bounds
318549 50 98
[[2.0 1.0] [4.0 3.0]]
[1.0 2.0 3.0 4.0 5.0]
[[1.0 2.0]] [[-0.75 0.75]] [0.5 1.0]"

# On macOS, an Objective-C object autoreleased outside a pool (a leak) is printed,
# and so fails the comparison with want.
OBJC_DEBUG_MISSING_POOLS=YES
export OBJC_DEBUG_MISSING_POOLS

cd "$root/test/chez/gpu-app" || exit 1
ran="$("$jolt" run -m app.main 2>&1)"
if ! "$jolt" build -m app.main -o "$work/app" >"$work/build.log" 2>&1; then
  echo "gpu-build smoke FAIL: jolt build:"; cat "$work/build.log"; exit 1
fi
built="$("$work/app" 2>&1)"

if [ "$ran" = "no device" ] && [ -z "${GPU_REQUIRE:-}" ]; then want="no device"; fi
[ "$ran" = "$want" ] || { echo "gpu-build smoke FAIL: jolt run printed:"; echo "$ran"; exit 1; }
[ "$built" = "$want" ] || { echo "gpu-build smoke FAIL: the binary printed:"; echo "$built"; exit 1; }
echo "gpu-build smoke: passed ($(echo "$built" | head -1))"

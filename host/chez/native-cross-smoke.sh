#!/bin/sh

# native-cross smoke: native regions in what `jolt build --target` makes. The
# target's C compiler compiles the regions the build knows and links them in, and
# with --jit it compiles MIR for the target too, so the program can make regions
# while it runs. Checked in an executable and in a library opened RTLD_LOCAL.
#
#   native-cross-smoke.sh                          the target is this machine under
#     another name, with a pack made of its own Chez: the whole cross path, with
#     no cross toolchain, and what it makes runs here
#   native-cross-smoke.sh MACHINE PACK [RUNNER..]  a real target; RUNNER runs its
#     programs (qemu-aarch64-static -L /usr/aarch64-linux-gnu), and
#     JOLT_TARGET_CC / JOLT_TARGET_ARCH_FLAG name its compiler, as for the build
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root" || exit 1
jolt="${JOLT_BIN:-target/release/jolt}"
case "$jolt" in /*) ;; *) jolt="$root/$jolt" ;; esac
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
fails=0
fail() { echo "  FAIL: $1"; [ -n "$2" ] && printf '%s\n' "$2"; fails=$((fails + 1)); }

# As in build-lib-smoke.sh: a machine that cannot run this skips, except in CI.
skip_or_fail() {
  if [ -n "${JOLT_REQUIRE_BUILDLIB:-}" ]; then echo "  FAIL: $1"; exit 1; fi
  echo "native-cross smoke: skipped ($1)"; exit 0
}

if [ $# -ge 2 ]; then
  target="$1"; pack="$2"; shift 2
else
  set --
  csv="${JOLT_CHEZ_CSV:-}"
  if [ -z "$csv" ]; then
    chez="${JOLT_CHEZ:-$(command -v chez || command -v scheme || true)}"
    for d in "$(dirname "$chez")"/../lib/csv*/*/; do [ -f "${d}libkernel.a" ] && csv="${d%/}" && break; done
  fi
  { [ -n "$csv" ] && [ -f "$csv/scheme.h" ] && command -v cc >/dev/null 2>&1; } ||
    skip_or_fail "no Chez kernel files or no C compiler"
  target="self-$(basename "$csv")"
  pack="$work/pack"
  mkdir -p "$pack/lib"
  cp "$csv/petite.boot" "$csv/scheme.boot" "$csv/libkernel.a" "$csv/scheme.h" "$pack/"
  cp "$csv/liblz4.a" "$csv/libz.a" "$pack/lib/" 2>/dev/null
  : >"$pack/xpatch"          # nothing to retarget
  case "$(uname -s)" in
    Darwin) libs="-llz4 -lz -lncurses -framework Foundation -liconv -lm" ;;
    *) libs="-llz4 -lz -lm -ldl -lrt -lpthread"
       # what this Chez was configured with, as far as the linker can find it
       echo 'int main(void) { return 0; }' >"$work/probe.c"
       for l in ncurses tinfo uuid iconv; do
         cc "$work/probe.c" -l$l -o "$work/probe" 2>/dev/null && libs="$libs -l$l"
       done ;;
  esac
  echo "$libs" >"$pack/link-libs"
fi
case "$target" in *osx) so=dylib ;; *nt) so=dll ;; *) so=so ;; esac
target_cc() { ${JOLT_TARGET_CC:-cc} ${JOLT_TARGET_ARCH_FLAG:-} "$@"; }

echo "native-cross smoke: an executable for $target, --jit"
app="$root/test/chez/native-jit-app"
if JOLT_PWD="$app" "$jolt" build -m app.main -o "$work/app" --jit \
     --target "$target" --target-pack "$pack" >"$work/app.log" 2>&1; then
  got="$(cd / && "$@" "$work/app" 2>&1)"
  [ "$got" = "$(cat "$app/answers.txt")" ] ||
    fail "its regions, want $app/answers.txt, got:" "$got"
else
  fail "jolt build exited non-zero" "$(tail -20 "$work/app.log")"
fi

echo "native-cross smoke: a library for $target, --jit"
app="$root/test/chez/build-lib-natives"
target_cc -O2 "$app/driver.c" -ldl -o "$work/driver" 2>"$work/driver.err" ||
  fail "the driver did not compile" "$(cat "$work/driver.err")"
if JOLT_PWD="$app" "$jolt" build -m libnat.regions -o "$work/libnat.$so" --library --jit \
     --target "$target" --target-pack "$pack" >"$work/lib.log" 2>&1; then
  got="$(cd / && "$@" "$work/driver" "$work/libnat.$so" nat_region nat_made 2>&1)"
  [ "$got" = "nat_region 9
nat_made 27" ] || fail "a linked region and a made one, got:" "$got"
elif grep -qiE 'recompile with .*-fPIC|can not be used when making a shared object' "$work/lib.log"; then
  skip_or_fail "the pack's libkernel.a is not position-independent"
else
  fail "jolt build --library exited non-zero" "$(tail -20 "$work/lib.log")"
fi

[ $fails = 0 ] || { echo "native-cross smoke: $fails failure(s)"; exit 1; }
echo "native-cross smoke: OK"

#!/bin/sh

# native-jit-build smoke: where a jolt build binary's native regions come from.
#   --jit            MIR is linked into the binary, so it compiles the regions it
#                    makes while it runs (native-fn, :specialize); the ones the
#                    build knew are still cc's.
#   no C compiler    the build warns and links MIR in, which compiles every region
#                    when the program starts; --no-jit makes that an error again.
#   neither          the binary has no JIT, and does not carry the Clojure
#                    compiler for variants it can never make.
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"
jolt="${JOLT_BIN:-target/release/jolt}"
case "$jolt" in /*) ;; *) jolt="$root/$jolt" ;; esac
app="$root/test/chez/native-jit-app"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
nocc="$work/no-such-cc"
fails=0
fail() { echo "  FAIL: $1"; [ -n "$2" ] && printf '%s\n' "$2"; fails=$((fails + 1)); }
same() { # label want got
  [ "$2" = "$3" ] || fail "$1" "--- want ---
$2
--- got ----
$3"
}
# build OUT NS ARGS...; the log is OUT.log
build() {
  b_out="$work/$1"; b_ns="$2"; shift 2
  JOLT_PWD="$app" "$jolt" build -m "$b_ns" -o "$b_out" "$@" >"$b_out.log" 2>&1
}
built() { build "$@" || fail "$1: jolt build exited non-zero" "$(tail -20 "$work/$1.log")"; }
run() { r_out="$1"; shift; (cd / && "$work/$r_out" "$@" 2>&1); }
size() { wc -c <"$work/$1" | tr -d ' '; }

answers="$(cat "$app/answers.txt")"

# Most of this needs cc. CI's machines have one, and set JOLT_REQUIRE_BUILDLIB
# so that a skip there is a failure.
have_cc=0
if command -v cc >/dev/null 2>&1; then have_cc=1
elif [ -n "${JOLT_REQUIRE_BUILDLIB:-}" ]; then fail "no cc on PATH, and JOLT_REQUIRE_BUILDLIB is set"
else echo "native-jit-build smoke: no cc on PATH, skipping everything but the builds without one"; fi

if [ $have_cc = 1 ]; then
  echo "native-jit-build smoke: --jit"
  built jit app.main --jit
  same "--jit: a region the build knew is cc's, one the program makes is the JIT's" \
    "$answers" "$(run jit)"
  memory="$(run jit memory)"
  kb="$(printf '%s\n' "$memory" | sed -n 's/^kb-per-region //p')"
  # MIR's own data for one region is ~800 KB; the code and constants ~20
  { [ -n "$kb" ] && [ "$kb" -lt 200 ]; } || fail "a region keeps ${kb:-?} KB once made, want under 200"
  # MIR asks for 128 MB of address space at a time, which regions have to share
  space="$(printf '%s\n' "$memory" | sed -n 's/^address-kb-per-region //p')"
  { [ -n "$space" ] && [ "$space" -lt 8000 ]; } ||
    fail "a region takes ${space:-?} KB of address space, want under 8000"
  echo "  (${kb:-?} KB a region, ${space:-?} KB of address space)"
  built sgn app.main --jit --signable
  same "--jit --signable" "$answers" "$(run sgn)"
  built shook app.main --jit --tree-shake
  same "--jit --tree-shake" "$answers" "$(run shook)"
  # one line says what --jit turns off, and nothing advises what cannot help
  [ "$(grep -c -e '--jit keeps' "$work/shook.log")" = 1 ] && ! grep -q 'allow-dynamic\|tree-shake skipped\|inference is off' "$work/shook.log" ||
    fail "--jit says that --tree-shake does not apply" "$(cat "$work/shook.log")"

  echo "native-jit-build smoke: no JIT asked for"
  built plain app.main
  got="$(run plain)"
  case "$got" in "jit false
known 14.0
made UnsupportedOperationException: "*--jit*) ;; *) fail "a binary without --jit says how to get one" "$got" ;; esac
  # JOLT_CC goes into shell commands: flags after the compiler, as JN_NO_CPU_CLONES
  # is turned on, and a path with a space in it, quoted or as it is
  mkdir "$work/c c"
  printf '#!/bin/sh\nexec cc "$@"\n' >"$work/c c/cc"
  chmod +x "$work/c c/cc"
  (JOLT_CC="'$work/c c/cc' -DJN_NO_CPU_CLONES"; export JOLT_CC; build known app.regions) ||
    fail "JOLT_CC quoted, with flags" "$(tail -20 "$work/known.log")"
  same "JOLT_CC may be a quoted path with flags after it" "15.0 49 integer overflow
regions (:linked)" "$(run known)"
  (JOLT_CC="$work/c c/cc"; export JOLT_CC; build spec app.spec) ||
    fail "JOLT_CC with a space in its path" "$(tail -20 "$work/spec.log")"
  grep -q 'compiled 1 native region' "$work/spec.log" ||
    fail "JOLT_CC may be a path with a space in it" "$(cat "$work/spec.log")"
  same "a specialized region without a JIT runs as written" "3.0 variants 0" "$(run spec)"
  [ "$(size spec)" -lt $(($(size known) + 2000000)) ] ||
    fail "a :specialize region keeps the compiler in a binary with no JIT ($(size spec) bytes, $(size known) without it)"
  # the build runs this one's region itself, and makes a variant of it; the binary
  # has no more use for the compiler than spec has, so there is less to keep
  built table app.table --tree-shake
  same "a specialized region that runs as the program loads" "[0.0 0.5 1.0 1.5] variants 0" "$(run table)"
  [ "$(size table)" -lt "$(size spec)" ] ||
    fail "a region that runs as the program loads keeps the compiler ($(size table) bytes shaken, $(size spec) for app.spec)"
  built specjit app.spec --jit
  same "--jit compiles a specialized region's variants" "3.0 variants 1" "$(run specjit)"
fi

echo "native-jit-build smoke: no C compiler"
JOLT_CC="$nocc"; export JOLT_CC
built nocc app.regions
grep -q 'no C compiler' "$work/nocc.log" || fail "the build says it has no C compiler" "$(cat "$work/nocc.log")"
same "without a C compiler MIR compiles every region" "15.0 49 integer overflow
regions (:jit)" "$(run nocc)"
built noccmake app.main --jit
same "--jit needs no C compiler" "$(printf '%s\n' "$answers" | sed 's/^how .*/how (:jit)/')" "$(run noccmake)"
if build refused app.regions --no-jit; then fail "--no-jit without a C compiler still built"
else grep -q 'C compiler' "$work/refused.log" || fail "--no-jit names what is missing" "$(cat "$work/refused.log")"; fi
if build library app.regions --library; then fail "--library without a C compiler still built"
else
  grep -q -e '--library links' "$work/library.log" || fail "--library names what is missing" "$(cat "$work/library.log")"
  # said before anything is compiled, not after
  grep -q 'compiling' "$work/library.log" && fail "--library finds out late" "$(cat "$work/library.log")"
fi
unset JOLT_CC

[ $fails = 0 ] || { echo "native-jit-build smoke: $fails failure(s)"; exit 1; }
echo "native-jit-build smoke: OK"

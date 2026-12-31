#!/usr/bin/env bash

set -euo pipefail

root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$root"

# Test each caller override independently of the Make process that launched us.
# Command-line variables also propagate to nested Makes through these flags.
unset CC JOLT_CC CHEZ CHEZSCHEME JOLT_SYSTEM_CHEZ MAKEFLAGS MAKEOVERRIDES GAMBIT_PREFIX JOLT_REQUIRE_GAMBIT

# bionic (Android/Termux) provisions Chez through host/chez/provision-chez.sh
# with the host cc instead of xPack GCC: that GCC is a glibc binary the
# Android loader cannot exec. The provisioning checks below therefore expect no
# pinned GCC there; the host cc links, and provision-chez.sh passes
# CFLAGS+=-fPIC for the same PIC kernel every other provision builds.
bionic=0
case "$(cc -dumpmachine 2>/dev/null)" in *android*) bionic=1 ;; esac

tmp="$(mktemp -d)"
# A provision-armed Makefile parse mkdirs .cache/local (local.mk runs at parse;
# no downloads happen there). If a check dies mid-run, don't leave those dirs
# behind on a checkout that never provisioned. Recorded BEFORE the first make
# runs: an early failure here must not delete a toolchain that was already
# provisioned when the gate started.
had_provision_dirs=0
[ -e "$root/.cache/local" ] && had_provision_dirs=1
trap 'rm -rf "$tmp"; if [ "${had_provision_dirs:-0}" -eq 0 ] && [ -e "$root/.cache/local" ]; then rm -rf "$root/.cache/local"; fi' EXIT

fake_chez="$tmp/chez"
cat >"$fake_chez" <<'FAKE'
#!/bin/sh
# /bin/sh, not /usr/bin/env bash: this script is EXECUTED (make runs the fake
# Chez directly), and Android/Termux has no /usr/bin/env — the kernel answers
# ENOENT and make reports the recipe as error 126. A #!/bin/sh script runs
# there: /bin is /system/bin on a device, and where there is no /bin at all
# (termux-docker) termux-exec rewrites the interpreter to $PREFIX/bin/sh.
case ${1-} in
  -q)
    cat >/dev/null
    printf '#t\n'
    ;;
  --version)
    printf '10.4.1\n'
    ;;
  *)
    exit 1
    ;;
esac
FAKE
chmod +x "$fake_chez"

# The probe lives in its own makefile that includes the real one, rather than
# being injected with `make --eval`: --eval arrived in GNU Make 3.82, and macOS
# still ships 3.81, where every check here died with "unrecognized option". Since
# this gate is part of `ci`, that took `make test` down on any Mac using the
# system make. Running with -C keeps every relative path in the included Makefile
# (.cache/makes, host/chez/...) resolving against the repo root.
probe_mk="$tmp/probe.mk"
cat >"$probe_mk" <<'MK'
include Makefile
inspect-chez:
	@printf "%s\n" \
	  "chez=$(CHEZ)" \
	  "jolt-chez=$(JOLT-CHEZ)" \
	  "local-root=$(LOCAL-ROOT)" \
	  "local-origin=$(origin LOCAL-LOADED)" \
	  "gcc-origin=$(origin GCC-LOADED)" \
	  "joltcc-origin=$(origin JOLT_CC)" \
	  "joltcc-env=$${JOLT_CC-}" \
	  "chez-stamp=$(CHEZSCHEME-STAMP)"
inspect-gambit:
	@printf "%s\n" "gsi=$(GAMBIT_GSI)" "gsc=$(GAMBIT_GSC)"
MK

check_override() {
  local name=$1
  local output

  output="$(
    make -C "$root" -f "$probe_mk" --no-print-directory -s \
      "$name=$fake_chez" inspect-chez
  )"

  grep -Fx "chez=$fake_chez" <<<"$output" >/dev/null
  grep -Fx "jolt-chez=$fake_chez" <<<"$output" >/dev/null
  grep -Fx "local-origin=undefined" <<<"$output" >/dev/null
  grep -Fx "gcc-origin=undefined" <<<"$output" >/dev/null
  # No provisioning armed, so JOLT_CC must be unset — the caller's system
  # toolchain links whatever gets built.
  grep -Fx "joltcc-origin=undefined" <<<"$output" >/dev/null
  grep -Fx "joltcc-env=" <<<"$output" >/dev/null

  make --no-print-directory -s "$name=$fake_chez" deps
}

check_override CHEZ
check_override CHEZSCHEME

# A fake Chez answering all three names a Chez goes by (chez, chezscheme,
# scheme) with a chosen version, put first on PATH to show make ignores it.
fake_chez_bin() {
  local dir=$1 line=$2 bare=$3

  mkdir -p "$dir"
  cat >"$dir/chez" <<FAKE
#!/bin/sh
case \${1-} in
  -q)
    prog=\$(cat)
    case \$prog in
      *scheme-version*) printf '%s\n' '$line' ;;
      *) printf '#t\n' ;;
    esac
    ;;
  --version)
    printf '%s\n' '$bare'
    ;;
  *)
    exit 1
    ;;
esac
FAKE
  chmod +x "$dir/chez"
  ln -sf chez "$dir/chezscheme"
  ln -sf chez "$dir/scheme"
}

# With nothing explicit selected, make provisions the pinned, patched Chez —
# whatever Chez is on PATH, newer ones included, since nothing says a Chez on
# PATH carries jolt's kernel patches. CC is pinned to the Chez build's own
# compiler, so the standalone-binary link cannot mix one compiler's driver
# with another's binutils (#788: distro cc 16 driving the provisioned
# pre-.base64 gas).
check_provision() {
  local version=$1 bin out

  bin="$tmp/path-$version"
  fake_chez_bin "$bin" "Chez Scheme Version $version" "$version"
  bin="$(cd "$bin" && pwd -P)"

  out="$(PATH="$bin:$PATH" make -C "$root" -f "$probe_mk" --no-print-directory -s inspect-chez)"

  if [ "$bionic" -eq 1 ]; then
    grep -Fx "gcc-origin=undefined" <<<"$out" >/dev/null || {
      echo "bionic provisioning armed makes' glibc GCC provisioning too:" >&2
      echo "$out" >&2
      exit 1
    }
  else
    grep -Fx "gcc-origin=file" <<<"$out" >/dev/null || {
      echo "provisioning did not arm with Chez $version on PATH:" >&2
      echo "$out" >&2
      exit 1
    }
  fi
  # Against LOCAL-ROOT as the Makefile computes it, not against a hardcoded
  # .cache/local: the nix develop shell puts the provisioned toolchain somewhere
  # else entirely, and a pattern anchored on this checkout asserts the layout
  # rather than the property (which is that the PINNED toolchain won, not the
  # one on PATH).
  local root_dir
  root_dir="$(sed -n 's/^local-root=//p' <<<"$out")"
  grep -E "^jolt-chez=${root_dir%/}/chezscheme-[0-9.]+/bin/scheme$" <<<"$out" >/dev/null || {
    echo "pinned provisioned Chez not selected over Chez $version on PATH:" >&2
    echo "$out" >&2
    exit 1
  }
  # The provisioned Chez carries jolt's kernel patches (#1699): it is built
  # through provision-chez.sh, behind a stamp named for the patch set, so a
  # prefix built without them, or with an older set, is rebuilt.
  local hash
  hash="$(sh "$root/host/chez/provision-chez.sh" --hash)"
  grep -E "^chez-stamp=${root_dir%/}/chezscheme-[0-9.]+/jolt-patches-$hash$" <<<"$out" >/dev/null || {
    echo "provisioned Chez is not keyed on the chez-patches hash ($hash):" >&2
    echo "$out" >&2
    exit 1
  }
  if [ "$bionic" -eq 1 ]; then
    # No xPack GCC on bionic, so JOLT_CC is empty and build.ss falls back to cc.
    grep -Fx "joltcc-env=" <<<"$out" >/dev/null || {
      echo "bionic JOLT_CC is not the host cc (empty):" >&2
      echo "$out" >&2
      exit 1
    }
  elif [ "$(uname -s)" = Darwin ]; then
    # macOS builds the provisioned Chez with the host cc (#1601), and the same
    # driver links the binary, so JOLT_CC is the cc on PATH, never a bundle's.
    grep -Fx "joltcc-env=$(command -v cc)" <<<"$out" >/dev/null || {
      echo "macOS JOLT_CC is not the host cc:" >&2
      echo "$out" >&2
      exit 1
    }
  else
    grep -E "^joltcc-env=${root_dir%/}/gcc-[0-9.-]+/bin/gcc$" <<<"$out" >/dev/null || {
      echo "provisioning armed but JOLT_CC not pinned to the provisioned GCC:" >&2
      echo "$out" >&2
      exit 1
    }
  fi
}

# The gambit gates find gsi/gsc under GAMBIT_PREFIX (brew's prefix when unset;
# tests.yml points it at the Gambit it builds from source) and skip when there
# is none there — unless JOLT_REQUIRE_GAMBIT is set, which makes the skip a
# failure. CI sets it: without that, an install step that quietly stopped
# installing turns every gambit gate into a no-op that reads as green, which is
# exactly how the boot ran dead for two weeks before the gates existed.
# Probed with a prefix holding no binaries at all, so the branch under test is
# the one taken on a machine without gambit.
check_gambit_detection() {
  local out t
  mkdir -p "$tmp/no-gambit/bin"

  # A relative prefix resolves against the repo root: gambitboot and
  # unbound-check.sh cd into host/gambit before running the binary.
  out="$(make -C "$root" -f "$probe_mk" --no-print-directory -s "GAMBIT_PREFIX=test/.no-gambit" inspect-gambit)"
  grep -Fx "gsi=$root/test/.no-gambit/bin/gsi" <<<"$out" >/dev/null || {
    echo "GAMBIT_PREFIX not honored, or not made absolute:" >&2
    echo "$out" >&2
    exit 1
  }
  grep -Fx "gsc=$root/test/.no-gambit/bin/gsc" <<<"$out" >/dev/null || {
    echo "GAMBIT_GSC does not follow GAMBIT_PREFIX:" >&2
    echo "$out" >&2
    exit 1
  }

  # One gsi-gated and one gsc-gated target (the latter also pulls gambitboot).
  for t in gambitcheck gambitunbound; do
    out="$(JOLT_REQUIRE_GAMBIT= make -C "$root" --no-print-directory "GAMBIT_PREFIX=$tmp/no-gambit" "$t" 2>&1)" || {
      echo "$t failed instead of skipping on a machine without gambit:" >&2
      echo "$out" >&2
      exit 1
    }
    grep -q "skipped" <<<"$out" || {
      echo "$t skipped silently (no skip line to read in a log):" >&2
      echo "$out" >&2
      exit 1
    }
    if out="$(JOLT_REQUIRE_GAMBIT=1 make -C "$root" --no-print-directory "GAMBIT_PREFIX=$tmp/no-gambit" "$t" 2>&1)"; then
      echo "$t skipped although JOLT_REQUIRE_GAMBIT is set:" >&2
      echo "$out" >&2
      exit 1
    fi
    grep -q "JOLT_REQUIRE_GAMBIT" <<<"$out" || {
      echo "$t failed under JOLT_REQUIRE_GAMBIT without saying why:" >&2
      echo "$out" >&2
      exit 1
    }
  done
}

check_provision 10.3.9
check_provision 10.4.1
check_provision 10.9.0
check_gambit_detection

# build.ss bld-cc is the seam the JOLT_CC pin lands on: the native link honors
# $JOLT_CC (empty/unset falls back to cc); JOLT_TARGET_CC still rules cross.
bldcc_ss="$tmp/bldcc.ss"
cat >"$bldcc_ss" <<'SS'
;; build-jolt.ss's exact preamble in a fresh Chez: build.ss's top level derefs
;; compiler vars (jolt.passes.types), so it loads inside the booted compiler
;; image — the same environment `make testbin` actually links in. The bld-cc
;; under test comes from the on-disk file via plain load, exactly as in a real
;; build.
(import (chezscheme))
(load "host/chez/scheme-adapter-runtime.ss")
(load "host/chez/rt.ss")
(set-chez-ns! "clojure.core")
(load "host/chez/seed/prelude.ss")
(load "host/chez/post-prelude.ss")
(load "host/chez/post-prelude-str.ss")
(set-chez-ns! "user")
(load "host/chez/host-contract.ss")
(load "host/chez/seed/image.ss")
(load "host/chez/compile-eval.ss")
(load "host/chez/cli-core.ss")
(load "host/chez/png.ss")
(load "host/chez/loader.ss")
(load "host/chez/java/ffi.ss")
(set-source-roots! ldr-install-roots)
(load "host/chez/build.ss")
(define cross-machine (string-append "zz-" bld-machine))
(define (probe-cc var val)
  (putenv var val)
  (let ((r (if (string=? var "JOLT_TARGET_CC")
               (parameterize ((bld-target cross-machine)) (bld-cc))
               (bld-cc))))
    (putenv var "")
    r))
(write (probe-cc "JOLT_CC" "/x/y/cc")) (newline)
(write (probe-cc "JOLT_CC" "")) (newline)
(write (probe-cc "JOLT_TARGET_CC" "/t/arm-gcc")) (newline)
(write (probe-cc "JOLT_TARGET_CC" "")) (newline)
SS
expected_bldcc="$(cat <<'EOF'
"/x/y/cc"
"cc"
"/t/arm-gcc"
"cc"
EOF
)"
actual_bldcc="$("${JOLT_CHEZ:-chez}" --script "$bldcc_ss")" || {
  echo "makefile smoke: bld-cc probe failed to run" >&2
  exit 1
}
[ "$actual_bldcc" = "$expected_bldcc" ] || {
  echo "makefile smoke: bld-cc does not honor CC / JOLT_TARGET_CC; expected:" >&2
  echo "$expected_bldcc" >&2
  echo "got:" >&2
  echo "$actual_bldcc" >&2
  exit 1
}

# Every gate in CI-GATES has a recipe. A name listed there also gets a rule from
# `$(SEED-USERS): | seed`, so one nobody wrote a recipe for is no error to make:
# it runs the prerequisites, prints nothing, and the gate reads as passed.
# typeconstraint was listed that way and never ran. Reads make's own database:
# "recipe to execute" in GNU Make 4, "commands to execute" in macOS's 3.81.
gates_without_recipe() {
  make -C "$root" -f "$1" CHEZ="$fake_chez" --no-print-directory -pn inspect-gambit 2>/dev/null | awk '
    /^CI-GATES :?= / { n = split($0, g, " ") }
    /^# Not a target:/ { skip = 1; next }
    /^[^#\t ][^:=]*:/ { t = $0; sub(/:.*/, "", t); if (skip) { skip = 0; t = "" } next }
    /^#  (recipe|commands) to execute/ { has[t] = 1 }
    END {
      if (n < 100) { print "(CI-GATES not found in the make database)"; exit }
      for (i = 3; i <= n; i++) if (!(g[i] in has)) print g[i]
    }'
}
missing="$(gates_without_recipe "$probe_mk")"
[ -z "$missing" ] || {
  echo "makefile smoke: in CI-GATES but with no recipe, so CI passes them without running anything:" >&2
  echo "$missing" >&2
  exit 1
}
# and the check does find one: the same Makefile with a gate's recipe cut out
sed '/^typeconstraint:$/,/^$/d' "$root/Makefile" >"$tmp/no-recipe.mk"
sed "s,^include Makefile$,include $tmp/no-recipe.mk," "$probe_mk" >"$tmp/probe-no-recipe.mk"
missing="$(gates_without_recipe "$tmp/probe-no-recipe.mk")"
[ "$missing" = typeconstraint ] || {
  echo "makefile smoke: a gate with no recipe went unnoticed; expected typeconstraint, got: $missing" >&2
  exit 1
}

# an empty CHEZ= falls back to the Chez make would have picked: a recipe that
# starts with --script runs script(1) over the file it names
for empty in arg env; do
  if [ "$empty" = arg ]; then out="$(make -n CHEZ= CHEZSCHEME="$fake_chez" values)"
  else out="$(CHEZ= make -n CHEZSCHEME="$fake_chez" values)"; fi
  case "$out" in
    *"$fake_chez --script test/chez/values-test.ss"*) ;;
    *) echo "makefile smoke: an empty CHEZ ($empty) left the recipe with no Chez: $out" >&2; exit 1 ;;
  esac
done

echo "makefile smoke: explicit Chez overrides bypass local provisioning,"
echo "                a Chez on PATH is never used: the patched Chez is provisioned,"
echo "                provisioning pins CC to the provisioned GCC,"
echo "                the gambit gates honor GAMBIT_PREFIX and JOLT_REQUIRE_GAMBIT,"
echo "                bld-cc honors CC / JOLT_TARGET_CC,"
echo "                and every gate in CI-GATES has a recipe"

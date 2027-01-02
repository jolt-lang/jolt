#!/bin/sh
# Decides how much of tests.yml a run does, and writes the answer as step
# outputs (GITHUB_OUTPUT, or stdout when run by hand).
#
#   tier     full | pr     full = every gate on every platform
#   gate     true | false  the Linux gate shards
#   android  true | false  the bionic gate
#   windows  true | false  the Windows dependency/path job
#   macos    true | false  the provisioned-Chez macOS build
#   prgates  a,b | empty   PR-SKIP-GATES (Makefile) a pr-tier run keeps
#
# Everything but a pull request is full: a push to main, a merge-queue group
# and a manual run each check the whole of what main will hold. A pull request
# runs the pr tier (`make ci-shard SHARD-SET=pr`: the gate without PR-SKIP-GATES)
# and the platform jobs only when it touches what they exist to watch; main runs
# them again once the PR lands. The `full-ci` label, or a change to how CI
# itself is decided, makes a PR full. A PR that changes only prose runs no gate.
#
# Changed files are the PR merge commit's diff against its first parent (the
# base as it is now), which needs fetch-depth 2. When that diff cannot be read
# the run is full: guessing wrong costs minutes, skipping wrong ships a bug.
#
# Env: EVENT, LABELS (space-separated), and optionally CHANGED (one path per
# line) to try the rules without git.

out=${GITHUB_OUTPUT:-/dev/stdout}
emit() { printf '%s=%s\n' "$1" "$2" >> "$out"; }
full() {
  echo "plan: full ($1)"
  emit tier full; emit gate true; emit android true; emit windows true; emit macos true
  emit prgates ''
  exit 0
}

[ "$EVENT" = pull_request ] || full "event ${EVENT:-unknown}"
case " $LABELS " in *" full-ci "*) full "full-ci label";; esac

if [ -z "${CHANGED+set}" ]; then
  CHANGED=$(git diff --name-only HEAD^1 HEAD 2>/dev/null) || full "no diff against the base"
fi
[ -n "$CHANGED" ] || full "empty diff"

# Does any changed path match one of the patterns ($1..)? Patterns are case globs.
touches() {
  printf '%s\n' "$CHANGED" | while IFS= read -r f; do
    for p in "$@"; do
      # shellcheck disable=SC2254
      case "$f" in $p) echo y; exit 0;; esac
    done
  done | grep -q y
}
# Is every changed path one of the patterns?
only() {
  printf '%s\n' "$CHANGED" | while IFS= read -r f; do
    m=
    for p in "$@"; do
      # shellcheck disable=SC2254
      case "$f" in $p) m=y; break;; esac
    done
    [ -n "$m" ] || { echo n; exit 0; }
  done | grep -q n && return 1 || return 0
}

touches '.github/workflows/tests.yml' '.github/actions/*' 'ci/plan.sh' \
        'tools/shard-gates.sh' 'tools/gate-timer.sh' && full "CI itself changed"

if only '*.md' 'docs/*' 'LICENSE*' 'NOTICE*' '.github/ISSUE_TEMPLATE/*' \
        '.github/workflows/flake.yml' '.github/workflows/metrics.yml' \
        'bench/*' 'ci/metrics-allow.edn'; then
  echo "plan: pr, prose and other workflows only: no gate"
  emit tier pr; emit gate false; emit android false; emit windows false; emit macos false
  emit prgates ''
  exit 0
fi

echo "plan: pr tier for:"; printf '  %s\n' $CHANGED | head -20
emit tier pr
emit gate true

# The ratio gates a pull request skips (Makefile PR-SKIP-GATES), kept when it
# touches what they measure: eval, the back end and its passes, protocol
# dispatch and the specializer. #2158 made three of them fail on main with every
# PR green, because no PR ran them.
if touches 'host/chez/ondemand.ss' 'host/chez/compile-eval.ss' 'host/chez/specialize.ss' \
           'host/chez/protocols.ss' 'host/chez/records*.ss' 'host/chez/rt.ss' \
           'jolt-core/jolt/backend_scheme*' 'jolt-core/jolt/passes*' 'jolt-core/jolt/analyzer*' \
           'test/fastpath_ratio_test.clj' 'test/specialize_ratio_test.clj'; then
  emit prgates fastpathratio,specializeratio
else
  emit prgates ''
fi

# The platform jobs, by what each is there to see. A file outside these lists
# can still break a platform; main's full run is where that shows.
#
# bionic: libc, the kernel build, process/terminal/charset/ffi seams, and the
# Termux harness. thread-probe.ss calls sysconf, whose names bionic numbers
# differently. java/math.ss wraps the host libm, whose last-ulp answers bionic's
# differs on (#2199 went red there and nothing ran it).
if touches '*.c' '*.h' 'build/*' 'host/chez/provision-chez.sh' 'host/chez/chez-patches/*' \
           'host/chez/mir-*' 'vendor/mir' \
           'host/chez/build*.ss' 'host/chez/cap.sh' 'host/chez/spawn.ss' 'host/chez/thread-probe.ss' \
           'host/chez/terminal.ss' 'host/chez/java/ffi.ss' 'host/chez/java/process.ss' \
           'host/chez/java/charset*' 'host/chez/java/zlib.ss' 'host/chez/java/io*.ss' \
           'host/chez/java/nio-file.ss' 'host/chez/java/tz-*' 'host/chez/java/inst-time.ss' \
           'host/chez/java/simple-date-format.ss' \
           'host/chez/java/math.ss' \
           'ci/termux-build.sh' 'ci/pull-image.sh' 'tools/termux/*' 'Makefile'; then
  emit android true
else
  emit android false
fi

# Windows: paths, PATH, process spawning, the console, file streams, the
# dependency resolver and its HTTPS transport.
if touches '*win*' '*Win*' 'host/chez/spawn.ss' 'host/chez/loader.ss' 'host/chez/cli*.ss' \
           'host/chez/terminal.ss' 'host/chez/java/process.ss' 'host/chez/java/io*.ss' \
           'host/chez/java/nio-file.ss' 'host/chez/java/streams.ss' 'host/chez/java/ffi.ss' \
           'host/chez/java/zlib.ss' 'host/chez/java/zip-*' 'host/chez/java/concurrency*.ss' \
           'host/chez/https-fetch-smoke.sh' 'host/chez/chez-patches/*' \
           'host/chez/mir-*' 'vendor/mir' \
           'jolt-core/jolt/deps*' 'jolt-core/clojurestar/deps*' 'stdlib/jolt/mvn_http.clj' \
           'stdlib/jolt/winsock.clj' 'stdlib/jolt/socket*' 'stdlib/babashka/*' \
           'host/chez/deps-*' 'vendor/process' 'vendor/fs' 'build/*' 'Makefile'; then
  emit windows true
else
  emit windows false
fi

# macOS with a provisioned Chez: the provisioning path and the build it feeds, the
# JIT, which writes code its own way there, and calls of C, which takes variadic
# arguments its own way.
if touches 'host/chez/provision-chez.sh' 'host/chez/chez-patches/*' 'ci/apply-chez-patches.sh' \
           'host/chez/mir-*' 'vendor/mir' 'host/chez/build*.ss' 'Makefile' '*.c' '*.h' \
           'host/chez/java/natives-array.ss' 'stdlib/jolt/native/make.clj' \
           'host/chez/native-jit-build-smoke.sh' \
           'host/chez/java/ffi.ss' 'host/chez/java/io*.ss' 'host/chez/java/nio-file.ss' \
           'host/chez/java/process.ss' 'host/chez/java/references.ss' \
           'jolt-core/jolt/backend_scheme/ffi.clj' \
           'jolt-core/jolt/analyzer/ffi.clj' 'stdlib/jolt/ffi.clj' \
           'stdlib/jolt/socket/native.clj' \
           'test/chez/*ffi-*' 'test/chez/host-variadic-test.clj'; then
  emit macos true
else
  emit macos false
fi

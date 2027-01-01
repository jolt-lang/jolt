#!/bin/sh
# Tree-shake soundness smoke: build each example app twice — default and
# --tree-shake — run both, and require identical output. A wrongly-dropped def
# (incl. a core fn once core-shaking lands) shows up as a diff or a crash. Covers a
# pure-compute app and several that pull libraries via deps.edn (the key risk).
#
# Skips (like build-smoke) when the Chez kernel dev files / C compiler aren't
# available, and fails without the examples repo. Slow (two full binary builds per
# app); not in the default gate — run with `make shakesmoke`.
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

# JOLT_BIN overrides the jolt under test. The gate targets point it at the
# freshly built target/release/jolt: a `jolt build` costs ~2.5s through the
# prebuilt binary and ~12.5s through the source-mode driver, and this gate
# drives two per app. JOLT_BIN=bin/jolt forces script mode.
jolt="${JOLT_BIN:-bin/jolt}"
# Absolute form, for the cases that cd into a fixture directory first.
case "$jolt" in /*) joltabs="$jolt" ;; *) joltabs="$root/$jolt" ;; esac
# SHAKESMOKE_SCOPE=local runs ONLY the no-git-dep correctness fixtures under
# test/chez (ns-publics/defonce/data-reader apps) — these build in seconds and
# don't need the examples repo, so they're wired into `make shakelocal` / ci. The
# git-dep apps (markdown/malli/…) stay in the manual `make shakesmoke`.
scope="${SHAKESMOKE_SCOPE:-all}"
# Ceiling, in percent, on how much of the program a fixture's shake may KEEP.
# Every local fixture is a hello-world-sized app whose reachable set is a thin
# slice of the prelude — measured 239-242 of ~683 defs, ~35% — so 50% catches a
# shake that ran but kept nearly everything while leaving room for the handful
# of defs a fixture's own source adds. Per-case override: run_local_case's 6th
# argument.
shake_max_kept="${SHAKE_MAX_KEPT_PCT:-50}"
. host/chez/siblings-lib.sh
examples="${JOLT_EXAMPLES:-$(checkout_parent "$root")/examples}"
if [ "$scope" != "local" ] && [ ! -d "$examples" ]; then
  echo "shake smoke: FAIL (no examples repo at $examples; set JOLT_EXAMPLES)"; exit 1
fi

csv="$JOLT_CHEZ_CSV"
if [ -z "$csv" ]; then
  # JOLT_CHEZ wins (see host/chez/selfcheck.sh) — else this can pair a
  # PATH-resolved Chez's csv dir with a running interpreter built elsewhere.
  chez_bin="${JOLT_CHEZ:-$(command -v chez || command -v chezscheme || command -v scheme || command -v petite || true)}"
  if [ -n "$chez_bin" ]; then
    base="$(cd "$(dirname "$chez_bin")/.." 2>/dev/null && pwd)"
    for d in "$base"/lib/csv*/*/; do [ -f "${d}libkernel.a" ] && csv="${d%/}" && break; done
  fi
fi
if ! command -v cc >/dev/null 2>&1 || [ -z "$csv" ] || [ ! -f "$csv/scheme.h" ]; then
  echo "shake smoke: skipped (Chez kernel dev files or C compiler not available)"; exit 0
fi
export JOLT_CHEZ_CSV="$csv"

tmp="$(mktemp -d)"; trap 'rm -rf "$tmp"' EXIT
fail=0

# app-dir | main-ns | args — looked up under $examples
run_case() {
  app="$examples/$1"; ns="$2"; args="$3"
  [ -d "$app" ] || { echo "  - $1: FAIL (no $app)"; fail=1; return; }
  b0="$tmp/$1-plain"; b1="$tmp/$1-shake"
  # the build's own output is kept, and shown on a failure: a "FAIL (default
  # build)" with nothing under it once cost a CI round trip to see the reason
  if ! JOLT_PWD="$app" "$jolt" build -m "$ns" -o "$b0" >"$tmp/$1-plain-out" 2>&1; then
    echo "  - $1: FAIL (default build)"; tail -5 "$tmp/$1-plain-out" | sed 's/^/      /'; fail=1; return; fi
  if ! JOLT_PWD="$app" "$jolt" build -m "$ns" -o "$b1" --tree-shake >"$tmp/$1-shake-out" 2>&1; then
    echo "  - $1: FAIL (--tree-shake build)"; tail -5 "$tmp/$1-shake-out" | sed 's/^/      /'; fail=1; return; fi
  o0="$(cd "$app" && "$b0" $args 2>&1)"
  o1="$(cd "$app" && "$b1" $args 2>&1)"
  if [ "$o0" != "$o1" ]; then
    echo "  - $1: FAIL (output differs default vs --tree-shake)"
    echo "    --- default ---"; echo "$o0" | head -5
    echo "    --- shake -----"; echo "$o1" | head -5
    fail=1; return
  fi
  s0="$(wc -c < "$b0")"; s1="$(wc -c < "$b1")"
  echo "  - $1: ok (output identical; $((s0/1024))K -> $((s1/1024))K)"
}

# Same as run_case but looked up under the local test/chez/ directory, with two
# further checks. ASSERT_MISSING ($4): grep the --tree-shake .build dir for a
# string and fail if found — a def the shake must have pruned. EXPECT ($5):
# "shake" (the default) requires the shaken build to report `tree-shake kept`
# and fails on `tree-shake skipped`, printing the offenders jolt named; "bail"
# is for a fixture that resolves vars at runtime on purpose (ns-publics-app),
# whose point is that the keep-everything fallback still answers identically.
# Without the EXPECT check a bail passes this gate silently: it keeps every def,
# so the outputs match by construction — which is how a prelude change that
# bailed every --tree-shake build (0.7.29 to 0.8.4) went unnoticed here.
# (The .build dir is the binary's build artifacts, kept alongside the binary.)
#
# EXPECT also decides two quantitative checks, because "it shook" is not the same
# claim as "it shook anything". A regression that shakes but keeps nearly every
# def, or that stops dropping the compiler image, still prints `tree-shake kept`
# and still matches the plain build's output:
#   - kept fraction: at most $shake_max_kept percent of the defs, or the 6th
#     argument when a fixture legitimately keeps more.
#   - the compiler image: a shake that does NOT bail drops it, unless a compile
#     ref outside the bail set keeps it (an image write, a bare :& binding --
#     see dce.ss dce-compile-refs; no fixture here has one), and a bail always
#     keeps it. An allowed def that evals still BAILS: the compiler image is
#     direct-linked against the whole core and cannot run over a shaken one.
#
# EXPECT_OUT ($7): a fixed string the --tree-shake build's stdout must contain —
# for a bailing fixture, the paste-ready :allow-dynamic hint naming exactly the
# sites that remain, which is how the gate proves an allowed site next to a
# non-allowed one is neither let through nor re-suggested.
run_local_case() {
  app="$root/test/chez/$1"; ns="$2"; args="$3"; assert_missing="$4"; expect="${5:-shake}"
  max_kept="${6:-$shake_max_kept}"; expect_out="${7:-}"
  [ -d "$app" ] || { echo "  - $1: FAIL (no $app)"; fail=1; return; }
  b0="$tmp/$1-plain"; b1="$tmp/$1-shake"
  bdir="$tmp/$1-shake.build"
  if ! JOLT_PWD="$app" "$jolt" build -m "$ns" -o "$b0" >"$tmp/$1-plain-out" 2>&1; then
    echo "  - $1: FAIL (default build)"; tail -5 "$tmp/$1-plain-out" | sed 's/^/      /'; fail=1; return; fi
  if ! JOLT_PWD="$app" "$jolt" build -m "$ns" -o "$b1" --tree-shake >"$tmp/$1-shake-out" 2>"$tmp/$1-shake-err"; then
    echo "  - $1: FAIL (--tree-shake build)"
    cat "$tmp/$1-shake-err" | head -5
    fail=1; return; fi
  case "$expect" in
    shake)
      if grep -q '^jolt build: tree-shake skipped' "$tmp/$1-shake-out"; then
        echo "  - $1: FAIL (tree-shake skipped; the fixture must shake)"
        sed -n '/^jolt build: tree-shake skipped/,/^jolt build: compiling/p' "$tmp/$1-shake-out" | grep -v '^jolt build: compiling' | head -8
        fail=1; return
      fi
      if ! grep -q '^jolt build: tree-shake kept ' "$tmp/$1-shake-out"; then
        echo "  - $1: FAIL (no 'tree-shake kept' report in the --tree-shake build output)"
        fail=1; return
      fi
      counts="$(sed -n 's/^jolt build: tree-shake kept \([0-9]*\) of \([0-9]*\) defs.*/\1 \2/p' "$tmp/$1-shake-out" | head -1)"
      kept_n="${counts%% *}"; kept_m="${counts##* }"
      if [ -z "$kept_n" ] || [ -z "$kept_m" ] || [ "$kept_m" = 0 ]; then
        echo "  - $1: FAIL (could not read the kept/total counts off the tree-shake report)"
        fail=1; return
      fi
      kept_pct=$(( kept_n * 100 / kept_m ))
      if [ "$kept_pct" -gt "$max_kept" ]; then
        echo "  - $1: FAIL (tree-shake kept $kept_n of $kept_m defs, ${kept_pct}% > the ${max_kept}% ceiling)"
        fail=1; return
      fi
      if ! grep -q '^jolt build: dropping compiler image' "$tmp/$1-shake-out"; then
        echo "  - $1: FAIL (the shake ran but the binary kept the compiler image)"
        fail=1; return
      fi ;;
    bail)
      if ! grep -q '^jolt build: tree-shake skipped' "$tmp/$1-shake-out"; then
        echo "  - $1: FAIL (expected the keep-everything bail; the shake ran)"
        fail=1; return
      fi
      if grep -q '^jolt build: dropping compiler image' "$tmp/$1-shake-out"; then
        echo "  - $1: FAIL (a bailed build must keep the compiler image)"
        fail=1; return
      fi ;;
    *) echo "  - $1: FAIL (unknown EXPECT '$expect')"; fail=1; return ;;
  esac
  if [ -n "$expect_out" ] && ! grep -qF -- "$expect_out" "$tmp/$1-shake-out"; then
    echo "  - $1: FAIL (the --tree-shake build output lacks: $expect_out)"
    sed -n '/^jolt build: tree-shake skipped/,/^jolt build: compiling/p' "$tmp/$1-shake-out" | grep -v '^jolt build: compiling' | head -8
    fail=1; return
  fi
  o0="$(cd "$app" && "$b0" $args 2>&1)"; rc0=$?
  o1="$(cd "$app" && "$b1" $args 2>&1)"; rc1=$?
  if [ "$rc0" != 0 ] || [ "$rc1" != 0 ] || [ "$o0" != "$o1" ]; then
    echo "  - $1: FAIL (output differs or a program exits nonzero)"
    echo "    --- default (exit $rc0) ---"; echo "$o0" | head -5
    echo "    --- shake (exit $rc1) ---"; echo "$o1" | head -5
    fail=1; return
  fi
  # Check that a def that should be pruned is indeed absent from the shaken
  # build. A core def lives in the runtime unit (runtime.ss) and an app def in
  # the app's units (flat.ss, app-N.ss, app-post.ss), so look in all of them — a
  # grep over one file alone passes for a def in another whatever the shake did.
  if [ -n "$assert_missing" ]; then
    blddir="$tmp/$1-shake.build"
    for f in "$blddir/flat.ss" "$blddir/runtime.ss" "$blddir"/app-[0-9]*.ss "$blddir/app-post.ss"; do
      if [ -f "$f" ] && grep -q "$assert_missing" "$f" 2>/dev/null; then
        echo "  - $1: FAIL (pruned def '$assert_missing' found in shaken $(basename "$f"))"
        fail=1; return
      fi
    done
  fi
  s0="$(wc -c < "$b0")"; s1="$(wc -c < "$b1")"
  echo "  - $1: ok (output identical; $((s0/1024))K -> $((s1/1024))K)"
}

# Library apps (deps.edn git deps) with deterministic stdout — the key risk is that
# tree-shaking a binary that pulled libraries drops a reachable lib (or, later, core)
# fn. A timing/benchmark app (e.g. ray-tracer) is unsuitable: its output varies.
echo "shake smoke: building each app default vs --tree-shake (output must match)"
if [ "$scope" = all ]; then
run_case markdown-app   app.core  ""
run_case malli-app      app.core  ""
run_case commonmark-app app.core  ""
run_case hiccup-app     app.core  ""
fi

# Tree-shake correctness fixtures: apps whose output IDENTICAL default vs --tree-shake
# verifies the fixes in jolt-2f87. The defonce-app additionally asserts a never-referenced
# def ("app.core/dead") is absent from the shaken output. The pattern names the var
# without its def form: app defs are emitted as def-var-with-meta!, and a pattern
# pinned to def-var! matched nothing, so the assertion passed against an unshaken
# flat.ss for as long as the emitter has carried metadata.
# ns-publics-app is the one fixture that must BAIL: it enumerates its namespace at
# runtime, which the static graph cannot follow.
echo "shake smoke: correctness fixtures (ns-publics, defonce, data-readers)"
run_local_case ns-publics-app   app.core  ""   ""   bail
run_local_case defonce-app      app.core  ""   "\"app.core\" \"dead\""
run_local_case datareader-app   app.core  ""   ""
# The linked calls must retain update, assoc-in and comp for both the
# optimized paths and ordinary dispatch after a root redefinition.
run_local_case optional-guards-app app.core "" ""
# data-reader literal rewriting: a #tag whose reader returns a FORM must splice
# identically under a plain and a --tree-shake build (the tree-shake path once
# skipped the per-form reader hook and crashed on the raw tagged literal).
run_local_case datareader-tag-app app.core "" ""
# a PROGRAMMATICALLY-registered reader (alter-var-root on *data-readers*, no
# data_readers.clj): its reader fn is reachable only through the baked data-readers
# map, so it must be a DCE root or the shake prunes it and read-string degrades.
run_local_case progreader-app     app.core "" ""
# multi-path: the same app exercised down BOTH argv branches — a def wrongly
# shaken off the non-default path diffs on the second invocation.
run_local_case multipath-app    app.core  ""     ""
run_local_case multipath-app    app.core  "alt"  ""
# duplicate-fqn regression: a twice-defined var whose first def references a
# helper referenced nowhere else — the union (not overwrite) keeps the helper alive.
run_local_case dupfqn-app      app.core  ""     ""
# spliced-callee regression (#882): a private helper that calls `resolve` and is
# reachable only through the copies the inline pass made of it. It is KEPT (an
# inlined frame still names ns/file:line) but is not reachable code, so it must
# not bail the shake — core.async's go-macro walkers have exactly this shape, and
# rooting them kept every def and the compiler image in any app that merely
# loaded core.async. Bails against the pre-#882 dce.ss. app.core/walk-body is the
# unreachable caller the helpers were spliced into, so it must be pruned.
run_local_case spliced-resolve-app app.core "" "\"app.core\" \"walk-body\""
# deps.edn :jolt/tree-shake {:allow-dynamic […]}: two reachable dynamic callers
# on paths -main never takes — the app's own `res` (spec.alpha/res's shape, a
# `resolve`) and a :local/root library's `dynaload` behind a delay (spec.gen's
# shape, whole: a `require` of a COMPUTED name, then a `resolve`). The app's
# deps.edn vouches for the first, the LIBRARY's for the second, and the union
# lets the shake run: `dead` is pruned and the compiler image dropped. Bails
# against a jolt that does not read the key, and against 0.8.7, whose vouch
# covered the resolve but not the computed require — the shape every spec app
# has. Both callers are ^:redef so the inline pass leaves them as the defs the
# bail names.
run_local_case allow-dynamic-app app.core "" "\"app.core\" \"dead\""
# …and the same app with one more reachable caller nothing vouches for must
# still bail, with the hint naming that caller alone — proof the allowed sites
# were honoured (neither is listed) and the non-allowed one was not let through.
run_local_case allow-dynamic-partial-app app.core "" "" bail "" \
  ':jolt/tree-shake {:allow-dynamic [app.core/lookup]}'
# …and :allow-dynamic vouches for a RESOLUTION only: an allowed def that EVALS
# still bails, naming the eval and offering no allow entry for it, because the
# compiler image is direct-linked against the whole core and cannot run over a
# shaken one. It used to shake (and drop the compiler), and the eval died.
run_local_case allow-dynamic-eval-app app.core "" "" bail "" \
  "  app.core/compute -> clojure.core/eval"

# Whole-program inference types a shaken program from the code it keeps:
# wp-dead-app's dead def calls hot with a long, and hot unboxes to fl* only
# when that call is left out, as the default build, which keeps dead, shows.
run_local_case wp-dead-app app.core "" '"app.core" "dead"'
if [ -d "$tmp/wp-dead-app-plain.build" ] && grep -q 'fl\*' "$tmp/wp-dead-app-plain.build"/app-[0-9]*.ss; then
  echo "  - wp-dead-app: FAIL (dead's call did not widen hot in the default build: nothing for the shake to leave out)"; fail=1
fi
if [ -d "$tmp/wp-dead-app-shake.build" ] && ! grep -q 'fl\*' "$tmp/wp-dead-app-shake.build"/app-[0-9]*.ss; then
  echo "  - wp-dead-app: FAIL (the dead caller still widened hot: no fl* in the shaken app)"; fail=1
fi
# A fixpoint held under its cap (JOLT_WP_MAX_ROUNDS=0) does not converge: the
# build says so, types nothing (no fl* for hot), and the binary still answers;
# under JOLT_WP_REQUIRE_CONVERGENCE=1 it fails, after the JOLT_WP_EXPLAIN report.
# A cap that is not a non-negative integer stops the build by name.
wpdead="$root/test/chez/wp-dead-app"
if [ -d "$wpdead" ]; then
  wc_bin="$tmp/wp-dead-uncapped"
  if ! env -u JOLT_WP_REQUIRE_CONVERGENCE JOLT_PWD="$wpdead" JOLT_WP_MAX_ROUNDS=0 \
       "$jolt" build -m app.core -o "$wc_bin" --tree-shake >"$tmp/wpc-out" 2>"$tmp/wpc-err"; then
    echo "  - wp-converge: FAIL (an unconverged build did not compile)"; tail -5 "$tmp/wpc-err" | sed 's/^/      /'; fail=1
  elif ! grep -q 'warning: whole-program inference did not converge' "$tmp/wpc-err"; then
    echo "  - wp-converge: FAIL (an unconverged build did not warn)"; fail=1
  elif [ "$(cd "$wpdead" && "$wc_bin" 2>&1)" != "9.0" ]; then
    echo "  - wp-converge: FAIL (the unconverged binary did not print 9.0)"; fail=1
  else
    echo "  - wp-converge: ok (an unconverged build warns and runs)"
  fi
  if JOLT_PWD="$wpdead" JOLT_WP_MAX_ROUNDS=0 JOLT_WP_EXPLAIN=1 JOLT_WP_REQUIRE_CONVERGENCE=1 \
       "$jolt" build -m app.core -o "$tmp/wp-dead-strict" --tree-shake >"$tmp/wps-out" 2>"$tmp/wps-err"; then
    echo "  - wp-converge: FAIL (JOLT_WP_REQUIRE_CONVERGENCE=1 built an unconverged program)"; fail=1
  elif ! grep -q 'nothing is typed, it did not converge' "$tmp/wps-err"; then
    echo "  - wp-converge: FAIL (the required-convergence failure came before the report)"; fail=1
  else
    echo "  - wp-converge: ok (JOLT_WP_REQUIRE_CONVERGENCE=1 reports, then fails)"
  fi
  for bad in bogus 1.5 -1; do
    if JOLT_PWD="$wpdead" JOLT_WP_MAX_ROUNDS="$bad" \
         "$jolt" build -m app.core -o "$tmp/wp-dead-bad" --tree-shake >"$tmp/wpb-out" 2>"$tmp/wpb-err"; then
      echo "  - wp-converge: FAIL (JOLT_WP_MAX_ROUNDS=$bad was accepted)"; fail=1
    elif ! grep -q 'JOLT_WP_MAX_ROUNDS must be a non-negative integer' "$tmp/wpb-err"; then
      echo "  - wp-converge: FAIL (JOLT_WP_MAX_ROUNDS=$bad failed without naming it)"; fail=1
    fi
  done
fi
# A child process with the IO poller in the binary: closing its pipes calls the
# poller's cancel! and forget! by name, from the process shim (jolt#2360).
run_local_case shake-poller-process-app app.core "" ""
# A core.async port of the program's own: the native channel ops call the
# overlay's fns for one by name.
run_local_case shake-async-port-app app.core "" ""
# Calls the fixpoint has to see or allow for, each of which gave a wrong answer
# or crashed: from a macro's expander, ns metadata, a #tag's form, through #'f,
# and to a ^:redef fn. The printed answers are the interpreter's.
run_local_case wp-macro-app app.main "" ""
run_local_case wp-open-calls-app app.core "" ""
# A call through a name built at run time: the fixpoint cannot see it, so no
# build seeds a param from the calls it does see (jolt#2365).
run_local_case wp-computed-name-app app.core "" "" bail
for b in plain shake; do
  if [ -f "$tmp/wp-computed-name-app-$b-out" ] \
     && ! grep -q '^jolt build: note: whole-program inference is off: app.core/-main calls' "$tmp/wp-computed-name-app-$b-out" \
     && ! grep -q '^jolt build: note: whole-program inference is off: app.core/-main calls' "$tmp/wp-computed-name-app-$b-err" 2>/dev/null; then
    echo "  - wp-computed-name-app: FAIL (the $b build did not say inference is off)"; fail=1
  fi
done
# Each diagnostic says where the call is (jolt#590).
for want in '-main calls clojure.core/resolve (app/core.clj:10:' \
            'app.core/-main -> clojure.core/load-string (app/core.clj:14:'; do
  if [ -f "$tmp/wp-computed-name-app-shake-out" ] \
     && ! grep -qF -- "$want" "$tmp/wp-computed-name-app-shake-out" "$tmp/wp-computed-name-app-shake-err" 2>/dev/null; then
    echo "  - wp-computed-name-app: FAIL (no \"$want\" in the shake build's output)"; fail=1
  fi
done
# Calls through literal names, an alias's and a :rename's too: the build reads
# them, so inference stays on and only the fns they name go untyped.
run_local_case wp-named-calls-app app.core "" "" bail
if grep -qs 'whole-program inference is off' "$tmp/wp-named-calls-app-plain-out" "$tmp/wp-named-calls-app-shake-err"; then
  echo "  - wp-named-calls-app: FAIL (literal names turned inference off)"; fail=1
fi
# Values the inference types: every way to write a record field, a field that
# may be nil, an element that is not there, a lazy body run again. A wrong type
# crashes the binary.
JOLT_WP_TRACE=1 run_local_case wp-typed-values-app app.core "" ""
if [ -f "$tmp/wp-typed-values-app-shake-out" ] && ! grep -q 'field-types [1-9]' "$tmp/wp-typed-values-app-shake-out"; then
  echo "  - wp-typed-values-app: FAIL (the fixture no longer gives any field a type)"; fail=1
fi
run_local_case wp-open-writes-app app.core "" ""
# A dead fn's inlined callee keeps a def whose init runs at load, which only the
# emitted program shows: the build emits twice, the second time from clean
# inline and link state, so the forward reference still fails.
JOLT_WP_TRACE=1 JOLT_WP_EXPLAIN=1 run_local_case wp-retry-app app.core "" ""
if [ -f "$tmp/wp-retry-app-shake-out" ] && ! grep -q 'emitting again' "$tmp/wp-retry-app-shake-out"; then
  echo "  - wp-retry-app: FAIL (the fixture no longer makes the build emit again)"; fail=1
fi
# JOLT_WP_EXPLAIN reports on the emission the binary is made of: once, though this
# build inferred twice.
if [ -f "$tmp/wp-retry-app-shake-err" ] \
   && [ "$(grep -c '^whole-program inference:$' "$tmp/wp-retry-app-shake-err")" != 1 ]; then
  echo "  - wp-retry-app: FAIL (want one whole-program inference report on stderr)"; fail=1
  head -20 "$tmp/wp-retry-app-shake-err" | sed 's/^/      /'
fi
# Values that reach a typed param, call result or field other than by the call
# that typed it: a recur, a self-call, an impl no body of which can be read.
JOLT_WP_TRACE=1 run_local_case wp-unseen-values-app app.core "" ""
if grep -qs 'whole-program inference is off' "$tmp/wp-unseen-values-app-plain-out" "$tmp/wp-unseen-values-app-shake-err"; then
  echo "  - wp-unseen-values-app: FAIL (inference is off, so nothing here is typed)"; fail=1
fi
# A load-time value's expression runs as its namespace loads, and calls, builds and
# finds by name what the code around it does. app.by-name finds a fn by a name no build
# can read, so nothing there is typed; app.core's are all typed and kept from it.
run_local_case wp-load-time-app app.by-name "" "" bail
b="$tmp/wp-load-time-app-shake"
if [ -x "$b" ] && [ "$("$b" 2>&1 | tr '\n' ' ')" != "9.0 9 " ]; then
  echo "  - wp-load-time-app: FAIL (app.by-name: want '9.0 9', got '$("$b" 2>&1 | head -5)')"; fail=1
fi
rm -f "$b"
run_local_case wp-load-time-app app.core "" ""
if grep -qs 'whole-program inference is off' "$tmp/wp-load-time-app-plain-out" "$tmp/wp-load-time-app-shake-err"; then
  echo "  - wp-load-time-app: FAIL (inference is off, so nothing here is typed)"; fail=1
fi
# The launcher hands -main strings, whatever else calls it.
run_local_case wp-main-args-app app.core "9" ""
b="$tmp/wp-main-args-app-shake"
if [ -x "$b" ] && [ "$("$b" 9 2>&1 | tr '\n' ' ')" != "string 10 number 8081 " ]; then
  echo "  - wp-main-args-app: FAIL (got '$("$b" 9 2>&1 | head -5)')"; fail=1
fi
for c in "wp-open-calls-app:9.0 9 [1 4] 16 3.0 6" "wp-computed-name-app:9.0 9 9 9 9 9 9 9" \
         "wp-named-calls-app:9.0 9.0 9.0 9.0 9.0 9.0 9 9 9 9 9 9" \
         "shake-async-port-app:true 1 true 2 nil" \
         "wp-retry-app:threw 3 9.0" \
         "wp-typed-values-app:ok" \
         "wp-unseen-values-app:ok" \
         "wp-load-time-app:ok" \
         "wp-open-writes-app:3.0 6.0 ClassCastException NullPointerException ClassCastException"; do
  b="$tmp/${c%%:*}-shake"
  if [ -x "$b" ] && [ "$("$b" 2>&1 | tr '\n' ' ' | sed 's/ $//')" != "${c#*:}" ]; then
    echo "  - ${c%%:*}: FAIL (want '${c#*:}', got '$("$b" 2>&1 | head -5)')"; fail=1
  fi
done

# …and a WRONG vouch fails by name. allow-dynamic-wrong-app vouches for a
# dynaload whose computed require RUNS at -main and names a namespace the build
# never baked, with its source on the roots. The vouch lets every build drop
# the compiler -- the DEFAULT build too, since the verdict runs on every build,
# which is why this is the plain build and not --tree-shake -- and the loader
# then has source to compile and no compiler. It must refuse naming the file
# and the vouch, not die on the first unbound compiler variable it touches.
wrong="$root/test/chez/allow-dynamic-wrong-app"
if [ -d "$wrong" ]; then
  wb="$tmp/allow-dynamic-wrong-plain"
  if ! JOLT_PWD="$wrong" "$jolt" build -m app.core -o "$wb" >"$tmp/wrong-out" 2>&1; then
    echo "  - allow-dynamic-wrong-app: FAIL (default build)"; tail -5 "$tmp/wrong-out" | sed 's/^/      /'; fail=1
  elif ! grep -q '^jolt build: dropping compiler image' "$tmp/wrong-out"; then
    echo "  - allow-dynamic-wrong-app: FAIL (the vouched build kept the compiler; the fixture must drop it)"; fail=1
  else
    wo="$(cd "$wrong" && "$wb" 2>&1)"; wrc=$?
    if [ "$wrc" = 0 ]; then
      echo "  - allow-dynamic-wrong-app: FAIL (a run that compiles source without a compiler exited 0)"
      echo "$wo" | head -5 | sed 's/^/      /'; fail=1
    elif ! echo "$wo" | grep -q 'this build has no compiler; cannot load [./]*src/plugin/core\.clj from source'; then
      echo "  - allow-dynamic-wrong-app: FAIL (the refusal does not name the file and the missing compiler)"
      echo "$wo" | head -8 | sed 's/^/      /'; fail=1
    elif ! echo "$wo" | grep -q ':allow-dynamic'; then
      echo "  - allow-dynamic-wrong-app: FAIL (the refusal does not point at the vouch)"
      echo "$wo" | head -8 | sed 's/^/      /'; fail=1
    elif echo "$wo" | grep -q 'is not bound'; then
      echo "  - allow-dynamic-wrong-app: FAIL (a raw unbound-variable error reached the report)"
      echo "$wo" | head -8 | sed 's/^/      /'; fail=1
    else
      echo "  - allow-dynamic-wrong-app: ok (the wrong vouch is refused by name)"
    fi
  fi
else
  echo "  - allow-dynamic-wrong-app: skipped (not present)"
fi

[ "$fail" = 0 ] && echo "shake smoke: passed" || echo "shake smoke: FAILED"
exit $fail

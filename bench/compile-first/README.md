# Can Jolt retire adaptive execution and multi-run cache warming?

[PR #2305](https://github.com/jolt-lang/jolt/pull/2305) gives startup-sensitive programs an explicit `jolt script` command. It extracts the on-demand analyzer from [the #2155 spike](https://github.com/jolt-lang/jolt/pull/2155), which found that 70.4% of the `fn*` definitions in its generated workload went unused. That raises a question for the other commands. If users can choose fast startup, how much code do we still need to bridge interpretation and compilation?

**The prototype removes 7,344 net lines across six runtime files.** It runs compiled code on the first invocation and can leave a populated namespace cache at exit. On a small CPU benchmark it cut the first kernel from 50 to 20 ms. Cold `jolt script` stayed close at 1.82 vs 1.78 s to first result. Cold `jolt run` and repeated large edits were substantially slower. Those costs need a decision before changing defaults.

This is a research branch based on [`19ef6c9af`](https://github.com/jolt-lang/jolt/commit/19ef6c9af8d7afaae0f48ddc6c891bc2daecc07a) from #2305. Measurements used macOS arm64 release binaries, the same generated seed and patched Chez 10.4.1. The [prototype commit](https://github.com/jolt-lang/jolt/commit/fcc4a51710b031b7a31423637911f29890c16df2) contains the six Scheme files as measured. The scripts and logs are separate.

## Proposed command behavior

| Workload | Execution model |
|---|---|
| `jolt script` | Optimize for time to first useful output. Analyze function arities, branches and catches on demand. Bypass the namespace AOT cache. |
| `jolt run` | Optimize for computation. Load valid compiled namespaces. On a miss, compile and execute each form once in order and publish the compiled namespace on success. |
| REPL, nREPL, watch | Share strict compilation. Long sessions amortize startup, but every edit still matters. Test process-local reuse for repeated forms. |
| `jolt build` | Keep standalone packaging, its workers and its existing build cache. |

### Alternatives considered

- **Keep staged warming.** The [#2167](https://github.com/jolt-lang/jolt/issues/2167) design protects first runs and CI. On a typical cold miss the first process executes Tier-0 and writes metadata plus a `.t0` marker. The next process analyzes again, runs Tier-0 and emits Scheme in the foreground. A worker compiles that Scheme for a future hit. Edits can restart the sequence.
- **Tune the existing switches.** We measured one-stage asynchronous publication, synchronous publication and Tier-0 without promotion. The first two still execute interpreted code on a miss. Removing promotion alone hurts compute throughput.
- **Keep adaptive execution only for interactive use.** That retains most of the interpreter and promotion machinery. The experiment instead measures how much reload latency a small cache can recover while using one strict path.
- **Call `build` and then launch the executable.** Packaging brings extra work and can run top-level effects both during the build and at launch. Compiling in process preserves the ordering that macros and top-level effects depend on.
- **Make all execution lazy.** Unused code can hide resolution errors and delaying analysis can change when names and macros resolve. Keep that behavior opt-in for scripts. See the [original benchmark discussion](https://github.com/jolt-lang/jolt/pull/2155#issuecomment-7689221329).

## What the build actually removes

| File under host/chez | Original lines | Experimental lines | Change |
|---|---:|---:|---|
| interp.ss | 6,637 | 349 | Keep helpers used by on-demand execution. Remove general IR execution, hot counters, tier-up and on-stack replacement. |
| loader.ss | 4,579 | 3,903 | Remove staged warming, detached compilation and disk form cache. Publish compiled namespace bytes immediately and compile private loader entries synchronously. |
| compile-eval.ss | 1,790 | 1,571 | Remove Tier-0 dispatch and tier-up compiler glue. Add single-pass caching and optional process-local memoization. |
| rt.ss | 4,895 | 4,741 | Remove deferred function compilation and its runtime rewrite. |
| cli-core.ss | 551 | 545 | Remove the AOT worker entry point. |
| ondemand.ss | 2,424 | 2,423 | Remove a check for the deleted interpreter's test switch. |

Net reduction of **7,344 lines** in this experiment, including comments. The production diff would depend on the remaining cleanup. Compatibility stubs, obsolete comments, test hooks, manifests, sampler paths and auxiliary compiler metadata still need cleanup. The executable shrank by only about 49 KiB in these builds. The [symbol probe](symbols.log) verifies which procedures were present in each running binary.

The compiled path analyzes each form in order, compiles to a byte buffer, appends those same bytes to the namespace artifact, and runs them immediately. It preserves the dynamic discovery of dependencies and resources, compiler flags, reference warnings, definition ordinals and completion markers. It stores trace lookup data with the compiled namespace. The runner compiles in process. Build packaging and build workers remain separate. File entry points still use load-file and bypass namespace caching for the entry file itself. Required namespaces can use the cache.

## Cold `jolt script` stayed close

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="script-cold-dark.png">
  <img width="760" src="script-cold.png" alt="Cold jolt script on clj200k. Median to first result in eight fresh launches each was 1.82 s on #2305 and 1.78 s on the prototype.">
</picture>

The initial single empty-cache runs took 1.74 s and 2.29 s through two calls and exit. To check that difference, we rebuilt the prototype from this branch and ran [eight pairs](script-cold.csv), alternating which binary ran first. Each process had fresh Jolt cache directories. The OS file cache was left alone. We timed from launch to the readiness message, the first verified answer, and exit after two calls. Both calls returned 986453 every time. No run produced a cached `.so`.

| Median elapsed time | #2305 | Prototype |
|---|---:|---:|
| Ready for input | 1.44 s | 1.39 s |
| First result | 1.82 s | 1.78 s |
| Two calls and exit | 1.86 s | 1.82 s |

The single-run slowdown did not recur consistently. The difference between medians is small relative to run-to-run variation, so these samples support similar script performance on this workload. They do not establish a speedup or cover every fallback from the on-demand analyzer.

## Cold `jolt run` paid for compilation up front

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="first-launch-dark.png">
  <img width="760" src="first-launch.png" alt="First process on clj200k. Current 9.84 s, one stage 21.04 s, compile-first 57.17 s.">
</picture>

The `clj200k` generator produced 199,111 lines across 414 workers. I used the local copy of that project, 42 and 1 as inputs, with two invocations of its workload per process. Every call returned 986453. The wall times include **both** calls and process startup and shutdown. They are not directly comparable to a load-plus-first-call-only timing. The worker column measures extra time after the parent exited, rounded to seconds. Users who start again immediately can overlap that interval.

| Path | First process | Second process | Extra worker time | Settled warm process |
|---|---:|---:|---:|---:|
| Current defaults | 9.84 s | 22.63 s | ~15 s after second | 1.75 s |
| Current with JOLT_AOT_TWO_STAGE=0 | 21.04 s | already warm after worker | ~14 s after first | 1.80 s |
| Compile-first prototype | 57.17 s isolated, 63.33 s with other tests | already warm | none | 2.23 s |

Baseline and prototype warm medians use three alternating trials in [confirm.log](confirm.log), including a 4.59 s baseline outlier. Separate script measurements reusing the populated cache directories gave medians of 1.80 s current and 1.73 s stripped. No meaningful advantage is established by that small difference. Cold trials are individual measurements. The prototype cached 521 artifacts using 133 MiB versus 210 MiB for the existing artifacts and emitted Scheme. See [base.log](base.log), [one.log](one.log), [lean2.log](lean2.log).

For SCI require plus one evaluation, the current sequence was 0.81 s, 1.54 s plus 4.51 s of worker time, then 0.25 s. One-stage asynchronous loading took 1.63 s plus 4.55 s after exit. With both warming and async disabled the existing binary took 7.29 s cold. That configuration still executes Tier-0 and writes code for later runs. The actual compile-first prototype took 7.21 s cold and 0.26 s warm. Both release builds passed SCI's functional test. Individual cold timings are indicative. Some shorter runs overlapped builds or other checks.

For a small compute-heavy namespace with Fibonacci and a two-million-step loop, median first kernel times on three fresh caches were 50 ms current, 155 ms with tier-up switched off and Tier-0 retained, and 20 ms compile-first. Total process times including two kernel calls were 181, 416 and 169 ms respectively. Merely disabling promotion while keeping interpreted execution is expensive. A 400-definition uncached entry file took 168 ms current and 416 ms compiled (three-run medians). See [bench-base.log](bench-base.log) and [bench-lean.log](bench-lean.log). Fields after the argument are process ms, worker settle ms, .so count and stdout. Kernel output contains the two answers and their times in ms.

## Interactive latency

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="watch-edits-dark.png">
  <img width="760" src="watch-edits.png" alt="Watch edit medians in ms for current, compile-first and compile-first with a memory cache. 40 functions 20/37/17, 400 functions 67/298/128, shared macro 67/350/151.">
</picture>

Median milliseconds. nREPL samples use actual loopback requests, omit two warmups and check each result. Watch uses a 20 ms poll interval and times the edit through observed output from the newly loaded code. The shared macro case changes a macro used by 10 namespaces with 40 other definitions apiece and verifies all ten changes. Edit latency includes polling. The optional process-local cache keys emitted text, trace/source identity and compile settings. It skips repeated Chez compilation but still pays for analysis and emission.

| Operation | Samples | Current | Compile-first | Compile-first with memory cache |
|---|---:|---:|---:|---:|
| nREPL expression | 30 | 0.14 | 0.14 | 0.22 |
| nREPL define and call | 30 | 0.27 | 0.94 | 0.66 |
| nREPL reload 40 functions | 7 | 6.64 | 28.88 | 13.87 |
| nREPL reload 400 functions | 7 | 58.74 | 278.70 | 112.87 |
| Watch 40 functions | 7 | 19.88 | 37.16 | 17.12 |
| Watch 400 functions | 7 | 67.20 | 297.80 | 128.19 |
| Watch shared macro | 8 | 66.70 | 349.80 | 151.40 |

The memory cache is empty on first reload. That edit cost 354 ms in the macro case. Its first edit in the 400-function watch test took about 358 ms. A first nREPL expression after connection took about 25 ms in the compiled build versus 4 ms current. See [graph.log](graph.log), [bench-lean.log](bench-lean.log), and [console.log](console.log).

## Checks and limitations

- [Cold](cts.log) and [warm](cts-warm.log) Clojure test suite runs both matched the exact checked-in baseline for 243 namespaces, including 134 existing failures and zero errors, hangs or crashes. 6,086 assertions passed in each.
- [Smoke tests](test.log) passed for on-demand execution (17), compile path including a standalone build (13), environment and source path checks (22), watch (13) and loader conformance (43). [Targeted probe](check.log) covered one top-level effect per launch, macro invalidation, with-redefs and a warm trace. [Console REPL](console.log) saw redefinitions, rejected an unresolved name, then kept running.
- The existing [AOT suite](compat.log) ran against the experimental binary with its launcher changed. Case (o) returned the right values but its inspection of the old .scm file failed. The suite stopped in (u), whose setup also needs that file. [Continuation](more.log) adapted (u) and (ae) to truncate at a compiled chunk boundary, omitted the deleted worker tests, and passed 34 checks plus both stack trace scripts. Old test labels mentioning Tier-0 describe the original engine. The unmodified AOT suite remains an open compatibility check.
- The compatibility checks above ran on the stripped build with the optional memory cache off. The memory cache was tested on the focused interactive workloads only. It is a simple 4,096-entry experiment, with no byte budget or synchronization. Its settings key, marker lifetime, invalidation, concurrent evaluation, and memory pressure need production review. The prototype restores marker tables directly and lacks complete eviction handling. Whole-repo CI, library and cross-target builds, profiling, debugger behavior and packaging compatibility remain unverified. Explicit `jolt script` is the tested script mode. The JOLT_ON_DEMAND environment switch alone still interacts with AOT. Legacy harnesses that reference deleted functions and the host manifest require migration.

## What to resolve before adoption

1. Measure empty-cache CI jobs, real compute-heavy projects and edits to widely required macros on more than one machine. Set budgets for time to first output, warm throughput and edit-to-output latency separately.
2. Test reuse under concurrent nREPL evaluations, invalidation, memory pressure and changing instrumentation. Evaluate whether a bounded cache earns its maintenance cost.
3. Port the artifact tests, verify source locations, profiling, packaging and cross-target builds, and specify the behavior of file entry points, legacy switches and diagnostics. Keep strict checking available for CI.

## Reproduction

Start at the root of the research branch on macOS with the normal Jolt build prerequisites, Python 3 and rsync. Use a fresh directory for each run. The helper copies a clean, built baseline into a scratch directory, overlays the six experimental files and builds a second release with the same seed. It leaves the baseline checkout alone. `baseline` is #2305, `lean` is the stripped runtime and `memo` uses that same binary with `EXPERIMENT_MEMO=1`. Leave that variable unset for the other runs.

```bash
research="$PWD/bench/compile-first"
lab=$(mktemp -d)
git clone --no-checkout https://github.com/jolt-lang/jolt.git "$lab/base"
git -C "$lab/base" checkout --detach 19ef6c9af8d7afaae0f48ddc6c891bc2daecc07a
export JOLT_NO_USER_DEPS=1
unset EXPERIMENT_MEMO
(cd "$lab/base" && make deps seed jolt-release)
export JOLT_CHEZ="$lab/base/.cache/local/chezscheme-10.4.1/bin/scheme"
work="$lab/run"
bash "$research/prepare.sh" "$lab/base" "$work" ${CLJ200K:+"$CLJ200K"}
cd "$work"
export JOLT_BUILD_CACHE_DIR="$work/build-cache" JOLT_CACHE_DIR="$work/default-cache"
bash symbols.sh
if [ -d clj200k ]; then
  python3 script-cold.py "$work/clj200k"
  bash large.sh baseline script cold second warm
  bash large.sh lean script cold warm
  bash confirm.sh
  bash one.sh
fi
python3 bench.py baseline one sync notierup
bash session.sh
python3 graph.py
bash extra.sh
bash check.sh lean
bash tests.sh
bash cts.sh
bash cts.sh
bash compat.sh  # expected to stop at the old .scm assumption
bash more.sh    # run separately after compat.sh
```

The large generated fixture is an external input. To include it, set `CLJ200K` before running the commands to the directory containing `measure.clj`, `deps.edn` and `src/` from `jolt-bench-code-gen/out/clj200k` (seed 42, 200,000 target lines, 400 per worker). The other workloads run without it. SHA-256 fingerprints of the measured input follow.

```text
beb139fcd8c7bdfa9d25b8816b9745de9bce03ee43654f22c9e45743b393564c  manifest.edn
c88131d43f4e22ddc0c9f74255e5d5fe63bd196bd26663ebfed225f655e9cc86  measure.clj
```

The logs preserve the original results with temporary paths shortened and whitespace normalized. The scripts are research probes. Check the reported results and individual exit codes, especially for the expected failures above. To regenerate both figures from the recorded logs, run `python3 "$research/charts.py"` with `rsvg-convert` on PATH.

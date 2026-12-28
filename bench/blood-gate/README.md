# Blood Jolt performance gate

Run `bb bench/blood-gate.bb quick` on a quiet machine before submitting a change.
The gate builds the working copy and a pinned Blood Jolt release from source.
Each timing has two independent limits. A large lead over Chez cannot hide a
slowdown against Blood.

## Running it

Use Babashka, Blood 0.0.22 with its standard library and native build tools,
an installed Chez Jolt, Git, tar and `/usr/bin/time`. The reference host is
macOS arm64. Run from a checkout containing the pinned commit and tree in
[`ci/blood-gate.edn`](../../ci/blood-gate.edn). Shallow CI checkouts need
that history. Use `--chez /path/to/jolt` or `CHEZ_JOLT` to select Chez.

| Command | Coverage |
| --- | --- |
| `bb bench/blood-gate.bb quick` | All 44 small cases and seven 20k projects including all four that lost cache hits |
| `bb bench/blood-gate.bb full` | All 44 cases, all 16 profiles at 20k, three 10k profiles with reloads, and a 12-edit `watch-chaos` stream at 10k |
| `bb bench/blood-gate.bb stress` | All 16 profiles and three reload plans at both 50k with seed 7 and 200k with seed 13. Watch streams cover `macro-hater` at 50k and `biz-maxxer` at 200k |

Use `--list` with any mode to inspect the plan without building. To focus a run,
select within that mode. A case selects only microbenchmarks. A project filter
skips microbenchmarks. Unknown names and empty selections fail.

```sh
bb bench/blood-gate.bb quick --case "edit-chain update/cond-> 100k"
bb bench/blood-gate.bb quick --case gaps
bb bench/blood-gate.bb quick --suite guards --presets macro-hater,biz-maxxer
bb bench/blood-gate.bb full --suite profile --lines 20k --presets dsl-malli
bb bench/blood-gate.bb full --suite reload --presets reload-storm
bb bench/blood-gate.bb full --suite watch
bb bench/blood-gate.bb stress --lines 200k --presets biz-maxxer
bb bench/blood-gate.bb stress --suite profile --lines 50k --seed 13
```

Use `--suite micro` for all 44 cases. The groups are `cli`, `warm` and `gaps`.
The existing [Chez comparison](../blood-jolt-expr/README.md) and
[profile sweep](../generated-project/README.md) remain standalone. The sweep's
`--strict` flag still checks correctness only.

## Reading a result

Exit **0** means the selected checks passed. Exit **1** means a timing or
memory regression repeated on the same row against the same reference.
Exit **2** means the run is invalid or a correctness or deterministic guard
failed. These failures stop immediately. Warnings, unconfirmed breaches
(`NOISE`) and explicitly accepted tradeoffs are visible in the report.

The default report is `target/blood-jolt/gate/MODE.edn`. Use `--out FILE.edn`
to retain a particular run. Each completed group replaces the report atomically.
A report with `:status :running` is incomplete. Inspect individual rows with
Babashka, for example

```sh
bb -e '(let [r (clojure.edn/read-string (slurp "target/blood-jolt/gate/full.edn"))]
         (prn (:status r) (:counts r))
         (doseq [row (mapcat :rows (:groups r)) :when (not= :pass (:status row))]
           (prn row)))'
```

Each row records its limits, raw samples by runtime and round, medians,
ratios and any recheck. Microbenchmarks use nanoseconds, project times use
milliseconds and peak RSS uses MiB. The group records launch order. Reports
also contain build IDs, flags, binary hashes, the plan, oracle answers, edit
tiers and separate counter probes. Keep the report with the reviewed change.
A focused pass only covers the selection in that report.

## Decision rules

All ratios are candidate divided by reference. Smaller is better. Exceeding a
Blood warning threshold calls for inspection. Exceeding a failure threshold
triggers a fresh paired measurement.

| Row | Warn vs pinned Blood | Fail vs pinned Blood | Fail vs Chez |
| --- | ---: | ---: | ---: |
| Execution, workers, pipelines | 1.05× | 1.10× | 1.25× |
| Cold and cached load, reload and watch tiers | 1.07× | 1.15× | 1.25× |
| Peak RSS, including edit processes | 1.05× | 1.10× | — |
| Each CLI, warm or final-GC case | 1.10× | 1.20× | 1.25× |

- Both Blood builds use `blood build jolt.cli.main --opt 3 --lto thin` in
  separate temporary directories and stores. The baseline comes from
  `git archive`. The candidate includes local edits in `experiments/blood-jolt/src`,
  `package.blood` and `package.lock`. The usual `BLOOD_JOLT` binary override
  is ignored. Local JIT, profiling and cache overrides are cleared.
- The gate generates each project once using the current checkout. All three
  runtimes run serially on those same files. Their order rotates and reverses.
  Every cold launch uses an empty cache and only its own warm launch reuses it.
  The CLI cases prime separate caches per runtime.
- The gate compares medians across three paired rounds. It takes a median
  within each round for repeated edits in one tier and for the five measured
  samples of each warmed expression or final-GC batch. CLI cases have seven
  timed launches each. Projects use two warmups, a GC, ten full iterations,
  ten worker iterations and five pipeline iterations. Display rounding never
  enters a decision. There is no absolute time limit for a performance row.
- Only suspect rows are judged again. A profile reruns the original batch
  to preserve warmup and GC state. Independent reloads select the affected
  tiers. Cumulative watch streams replay the required prefix. A recheck
  cannot erase a checksum mismatch or make an incomplete run pass.
- Every microbenchmark sample must match its recorded integer checksum.
  The independent generated-project oracle checks full, worker and pipeline
  results. Every planned edit must be observed. Broken syntax must produce
  the expected reader error followed by a successful recovery. The broken
  step has no load time.

## Deterministic guards

The gate runs seven existing Blood release tests for edit fusion, cache
installation, collection operations, allocation reduction and the JIT code pool.
It also runs each selected profile separately with `JOLT_PROFILE_BOOT=1`.
The current and pinned builds must both compile and enter native code. On
cold and warm runs the candidate must compile at least 90% as many functions
and allocate at most 110% as many VM objects as the pin. The large projects
exercise the JIT with many live modules. A change that intentionally compiles
fewer functions needs evidence that the hot code still runs natively.

Every cold probe must start with zero hits. A warm probe must retain at least
the pin's hits for the same number of namespaces. The four seed-42 projects
also have individual floors totaling 199 of 207 namespaces. This protects all
146 recovered hits. Two large projects have their own floors. New generators
or intentional changes to cache eligibility require an explicit review of
those counts.

## CI and baseline review

Run `bb bench/blood-gate/test.bb` anywhere Babashka is installed. These tests
simulate a repeat slowdown, a noisy first measurement, missing data and
incorrect answers without launching a compiler.

On a quiet, provisioned arm64 worker, `ci/blood-gate.sh quick` runs those tests
and then the same gate. Use `full` before merge and `stress` for larger changes.
Keep timing jobs separate from parallel build and test shards. A local file
lock prevents concurrent invocations by the same user in the same temporary
directory. Archive the EDN report even on failure and propagate the exit code.
The script needs no credentials and does not publish results.

The baseline never advances automatically. To promote it, compare a reviewed
commit against the old pin, inspect the full report and relevant stress results,
and verify the counters. Obtain its full IDs with `git show -s --format='%H %T'
REV`. Update `:baseline` and `:tree` together in `ci/blood-gate.edn`, remove
old allowances and rerun against the new pin. Keep the evidence and reason
in the review.

To accept a specific tradeoff, add one map to `:accept` in that file. Use
the exact row ID from the report, the current full baseline SHA, an explicit
maximum ratio and a review reference explaining the benefit. For example,
a hypothetical allowance could look like this

```clojure
{:baseline "382cd6d5c5826a3433142469a442dc7ed3f5e576"
 :row "profile/20k/42/calibrated/cold-ms"
 :max-ratio 1.18
 :reason "Replace with the review link and measured benefit"}
```

This widens only the Blood limit for that row and pin. It cannot waive the
Chez ceiling, a correctness check or a deterministic guard. Stale or duplicate
allowances fail validation. No allowances ship with the initial pin.

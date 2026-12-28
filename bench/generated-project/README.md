# Seeded Profiled Jolt Workloads (Blood vs. Chez)

Generates deterministic, Colorado-hunt-code profiled Clojure projects for
head-to-head benchmarking and differential correctness testing of **Blood Jolt**
against **Chez Jolt**, adapted from `isaksky/light-cljs`'s
`benchmarks/generated-project` suite plus Jolt-native runtime operations.

Use [the Blood performance gate](../blood-gate/README.md) to check a change
against both pinned Blood and Chez. The standalone sweep's `--strict` flag
checks correctness and does not fail on timing ratios.

## Quick start

```sh
# List all 8 axes (M D B P U G R J) and 18 named presets:
bb bench/generated-project/generate.bb --list-codes

# Generate a single profiled workload:
bb bench/generated-project/generate.bb /tmp/jolt-penpot --seed 42 --lines 20k --preset spa-penpot
bb bench/generated-project/generate.bb /tmp/jolt-custom --seed 42 --lines 20k --code M3D3P3U3J2

# Run the head-to-head Blood vs. Chez sweep across all 16 core + Jolt presets:
bb bench/generated-project/profile-sweep.bb --lines 20k --runs 3 --iters 10

# Sweep a targeted subset with incremental AOT-cache reload tiers:
bb bench/generated-project/profile-sweep.bb \
  --presets calibrated,macro-maxxer,data-maxxer,proto-maxxer,defmethod-maxxer,jolt-fibers \
  --lines 20k --runs 3 --iters 10 --reload

# Run the self-test suite (generation, oracle, AOT cache, and watch-stream invalidation):
bb bench/generated-project/test.bb --chez jolt --blood target/blood-jolt/jolt
```

## The 8 Hunt-Code Axes (`M D B P U G R [J]`)

| Axis | Meaning | `0` → `3` |
| --- | --- | --- |
| **`M`** | Macros | 0 custom macros → shared macro hub + recursive `macro-tree` & `def-arity-family` unrollers |
| **`D`** | Data Literals | Scalar vegan → depth 4–6 Hiccup/schema trees, dynamic `>8`-key hash-maps & giant 160-key `^:const` tables |
| **`B`** | Behavior | Tight `loop`/`recur` + bitops + transients → chained `assoc`/`update`/`cond->`, `assoc-in` tries & `(:k m)` |
| **`P`** | Protocols & Types | 0 protocols/types → mega-protocol records (3–5 protos), 2 `^:unsynchronized-mutable` `deftype`s/worker, `reify`/`delay`, `extend-protocol` |
| **`U`** | Multimethods | 0 `defmulti` → shared hub `workload.common/dispatch-visit` with 30–150+ arms & `derive` hierarchies |
| **`G`** | Graph & File Sizes | Flat leaf grid → power-law hub-and-spoke / giant monoliths + wide barrel facades |
| **`R`** | Reload & AOT Cache | Static pure batch → `defonce` registries + `workload.boot` guard + 20-step `reload-plan.edn` |
| **`J`** | Jolt Runtime & Shims | Pure portable Clojure (`J0`) → light mix (`J1`) → heavy fibers/channels/continuations (`J2`) → full Jolt + JVM + `babashka.fs` maxxer (`J3`) |

Every profiled project also includes `workload.pipelines` (4 large-collection
kernels: lazy `->>` seq chain, composed stateless+stateful `transduce`,
`into`/`frequencies`/`group-by`/`reduce-kv` aggregation, and `assoc`/`update`/`assoc-in`
mutation chain), independently verified by `oracle.bb`.

## Metrics reported by `profile-sweep.bb`

- **Cold load (`JOLT_CACHE_DIR` empty, `JOLT_AOT_CACHE=1`):** wall time from process spawn to `workload-ready` plus peak RSS.
- **Warm AOT-cached load:** wall time to `workload-ready` reusing the populated cache plus peak RSS.
- **Worker graph execution (`workers/iter`):** in-process `System/nanoTime` per iteration over the generated worker namespaces alone (isolating the hunt-code profile's own ops from `workload.pipelines`).
- **Standalone pipelines (`pipelines/iter`):** in-process `System/nanoTime` per iteration of `workload.pipelines/run`.
- **Total warm execution (`exec/iter`):** in-process `System/nanoTime` per iteration over all workers + `workload.pipelines` after warmup and explicit GC.
- **Incremental reload tiers (`--reload` / `reload-bench.bb`):** cold, warm-0, leaf, mid, hub, and macro edits against a warm `JOLT_AOT_CACHE=1` snapshot, plus `--watch-stream` semantic edit verification with per-step oracle checksums.

## Environment variables

- `BLOOD_JOLT` defaults to `target/blood-jolt/jolt`.
- `CHEZ_JOLT` defaults to `jolt` on `PATH`.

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
# List all 14 axes and 26 named presets:
bb bench/generated-project/generate.bb --list-codes

# Generate a single profiled workload:
bb bench/generated-project/generate.bb /tmp/jolt-penpot --seed 42 --lines 20k --preset spa-penpot
bb bench/generated-project/generate.bb /tmp/jolt-custom --seed 42 --lines 20k --code M3D3P3U3J2

# Run the head-to-head Blood vs. Chez sweep across all 16 core + Jolt presets:
bb bench/generated-project/profile-sweep.bb --lines 20k --runs 3 --iters 10

# Exercise the eight new profiles without changing the original sweep or gate:
bb bench/generated-project/profile-sweep.bb --presets expanded --lines 20k --runs 3 --iters 10 --strict

# Isolate all four levels of a dimension or combine dimensions:
bb bench/generated-project/profile-sweep.bb --codes T0,T1,T2,T3,T3C3 --lines 20k --runs 3 --iters 10 --strict

# Sweep a targeted subset with incremental AOT-cache reload tiers:
bb bench/generated-project/profile-sweep.bb \
  --presets the-unspeakable,csp-sicko \
  --lines 20k --runs 3 --iters 10 --reload --strict

# Run the self-test suite (generation, oracle, AOT cache, and watch-stream invalidation):
bb bench/generated-project/test.bb --chez jolt --blood target/blood-jolt/jolt
```

## The 14 hunt-code axes

Each pair sets one level from 0 to 3. The order is flexible and hyphens are
optional. A partial code overrides the chosen preset or the calibrated
`M1D1B1P1U1G1R1J0` baseline. For example, `--code T3-C3` sets two axes.
Use `--preset the-unspeakable --code C0E0` to override two levels.

Omitting T, C, S, F, E or V preserves the original operation mix. Explicit
zeroes restrict the workload and survive code formatting. Original seven-
and eight-axis codes retain their original spelling after normalization.

| Axis | Dimension | `0` | `1` | `2` | `3` |
|---|---|---|---|---|---|
| `M` | Macros | Macro Luddite | Macro Enjoyer | Macro Apologist | Homoiconicity Fundamentalist |
| `D` | Data Literals | Data Vegan | EDN Microdoser | Hiccup Sommelier | EDN Prepper |
| `B` | Behavior | Compute Maxxer | Balanced Enjoyer | Map Connoisseur | Biz-Logic Sicko |
| `P` | Protocols & Types | Protocol Teetotaler | Record Dabbler | Protocol Evangelist | Protocol Zealot |
| `U` | Multimethods | Defmethod Hater | Dispatch Microdoser | Defmethod Truther | Multimethod Absolutist |
| `G` | Graph Topology | Extract-File Sicko | F2 Enjoyer | `utils` Hoarder | Ctrl-F Maximalist |
| `R` | Reload & Cache | State Sober | Reload Dabbler | Reload Spiraler | Reload Doomer |
| `J` | Jolt Runtime & Shims | Jolt Luddite | Shim Microdoser | Fiber-pilled | Runtime Maximalist |
| `T` | Transducers & Laziness | Eager Purist | Lazy Dabbler | Chunked-Seq Apologist | Transducer Evangelist |
| `C` | Concurrency & `core.async` | Single-Thread Sober | Atom Microdoser | `core.async` Enjoyer | CSP Sicko |
| `S` | Strings, Regex & Parsing | Regex Teetotaler | `str/join` Enjoyer | Regex Connoisseur | Parser Prepper |
| `F` | Higher-Order & Call-Shape | Direct-Call Luddite | Lambda Enjoyer | Point-Free Apologist | Closure-Factory Sicko |
| `E` | Exceptions & Dynamic Scope | Happy-Path Purist | Boundary Catcher | `ex-info` Connoisseur | Stack-Unwind Doomer |
| `V` | Validation & Spec/Schema | Trust-Me-Bro Purist | `:pre`/`:post` Microdoser | Schema Respecter | Spec Zealot |

### Expanded presets

| Preset | Overrides |
| --- | --- |
| `transducer-evangelist` | `T3F2B1` |
| `chunked-seq-apologist` | `T2D2F1` |
| `csp-sicko` | `C3J2E2` |
| `parser-prepper` | `S3D3T2` |
| `point-free-apologist` | `F3T3P0U0` |
| `spec-zealot` | `V3D3E2B2` |
| `happy-path-bare-metal` | `M0D0B0P0U0G0R0J0T0C0S0F0E0V0` |
| `the-unspeakable` | `M3D3B3P3U3G3R3J3T3C3S3F3E3V3` |

### How the new dimensions interact

Each selected operation runs on live worker results. The manifest records call
sites by operation. The independent oracle uses arithmetic and ordered loops
over the input and seed, so it never needs to schedule fibers, invoke macros
or run the generated program. For example, the C3 consumer weights each value
by its source channel and sums the contributions in any arrival order.

* **T** progresses from eager vectors and indexed loops through light lazy
  traversal to `for`, `mapcat`, `reductions` and an unbounded lazy source
  zipped with a finite one. T3 composes stateless and stateful transducers,
  including early termination and partial partitions.
* **C** adds local state, then buffered fan-out and fan-in, then a group of
  fibers and a `go` consumer using `alts!`. C0 excludes atom, channel and
  fiber helpers even when J or R requests them. With C0, exception
  handlers record cleanup in a local array.
* **S** adds slicing and joining, then regexes and constructed keywords,
  then repeated EDN round trips through a string builder. T0 uses regex
  captures to avoid a lazy `re-seq`.
* **F** controls calls in the generated graph, from fixed arities to
  lambdas, composition, variadic calls, memoized closures and mutual
  recursion. F3 also calls a record when P enables types.
* **E** moves from no handlers or bindings to rare boundary catches,
  validation and cleanup, then repeated unwinds. When enabled, fibers
  and continuations exercise the same cleanup logic across suspension.
* **V** adds contracts, recursive schema validation, then coercion and
  a nested error tree with key and index paths. V3 normally parses
  decimal strings. S0 and S1 use single-element vectors as boxed inputs.

Zeroes constrain the generated workers and their support code. Macro
expansion and the measurement CLI have their own scaffolding. An explicit
operation keeps the callbacks its API requires, such as a reducing
function in T3 or a fiber body in C3. F0 uses named, fixed-arity
functions for stream callbacks and indexed loops for schema traversal.

By default `workload.pipelines` covers a lazy sequence, a stateful transducer,
grouped aggregation and a vector/map mutation chain. T0, T1 and F0 use indexed
loops for the four large collections. T2 keeps the long lazy sequence and
uses loops for the remaining three. All variants have the same independent
reference result for a given pipeline configuration.

## Metrics reported by `profile-sweep.bb`

- **Cold load (`JOLT_CACHE_DIR` empty, `JOLT_AOT_CACHE=1`):** wall time from process spawn to `workload-ready` plus peak RSS.
- **Warm AOT-cached load:** wall time to `workload-ready` reusing the populated cache plus peak RSS.
- **Worker graph execution (`workers/iter`):** in-process `System/nanoTime` per iteration over the generated worker namespaces alone (isolating the hunt-code profile's own ops from `workload.pipelines`).
- **Standalone pipelines (`pipelines/iter`):** in-process `System/nanoTime` per iteration of `workload.pipelines/run`.
- **Total warm execution (`exec/iter`):** in-process `System/nanoTime` per iteration over all workers + `workload.pipelines` after warmup and explicit GC.
- **Incremental reload tiers (`--reload` / `reload-bench.bb`):** The sweep reports cold startup, warm-0, and every edit tier in the plan. These can include leaf comments, body changes, new definitions, mid-level and hub edits, macro edits, and multi-file changes against a warm `JOLT_AOT_CACHE=1` snapshot. Reload ratios count toward the ranked gaps. The separate `--watch-stream` mode verifies per-step oracle checksums.

## Environment variables

- `BLOOD_JOLT` defaults to `target/blood-jolt/jolt`.
- `CHEZ_JOLT` defaults to `jolt` on `PATH`.

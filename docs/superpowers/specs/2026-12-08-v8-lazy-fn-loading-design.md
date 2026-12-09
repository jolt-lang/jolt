# V8-style lazy fn loading for Jolt

Status: approved

## Intent

Make a cold Jolt load cost closer to reading source and executing top-level forms than to fully compiling every function body. A top-level `defn` body should receive cheap validation at load and full analysis plus Tier-0 compilation on its first call.

This is a single-process design: it starts no compiler worker and requires no new threads. It must improve cache-off loads, the REPL, and `load-string`. It must also improve the first AOT cache miss when combined with the two-stage cache admission in #2190; current single-stage miss emission requires full IR and cannot be made lazy without changing that behavior.

## Evidence

Phase 0 used direct thread-CPU counters and three repeated runs on the `exp/lazy-fn-bodies-2167` branch. A separate coarse run disabled detailed attribution timers to check their overhead.

| Corpus | Unmodified load | Analysis CPU | Outermost fn-body analysis | Body share | Fn sites called during load |
| --- | ---: | ---: | ---: | ---: | ---: |
| 80 x 60 generated project | 1.391 s | 862 ms | 450 ms | 52.4% | 1 / 5,047 |
| sci + tools.reader | 0.772 s | 513 ms | 365 ms | 71.2% | 82 / 979 |

Detailed runs attributed 61 ms and 110 ms of body analysis to macro expansion plus symbol resolution, respectively 12% and 25% of body analysis. Whole-form passes cost 76 ms and 19 ms; outermost Tier-0 closure construction cost 154 ms and 99 ms. Thus eager validation need not surrender most of the lazy-loading win.

## Goals

- Preserve current load-time behavior for unresolved symbols, forward references, macro errors, and macro side effects.
- Defer full body-IR construction, optimization passes, and Tier-0 closure construction until first call for eligible functions.
- Keep the same observable function identity, class, metadata, arity checking, dynamic-binding behavior, and source locations.
- Improve cache-off loads, the REPL, `load-string`, and the first miss under #2190 without adding a worker.
- Keep whole-program builds and direct-linking semantics unchanged.
- Make concurrent first calls safe, even though this feature creates no threads.

## Non-goals

- Deferring macro expansion or symbol resolution to first call.
- Initially supporting every anonymous, nested, or lexical-capturing function. Those remain eager until the top-level mechanism is proven.
- Serializing lazy stubs into the current AOT artifacts, or changing built-binary closed-world behavior.
- Reviving the IR-codec experiment or changing the cache format independently of #2190.
- Retaining lazy loading if validation itself consumes most of full body analysis or the end-to-end improvement is negligible.

## Approaches considered

### Eager validation, lazy compilation — selected

Run macro expansion and symbol resolution at load through the existing analyzer machinery, but produce only validation summaries. Defer full body IR, passes, and Tier-0 closures. This preserves Clojure's load-time contract while targeting the measured costs.

### Fully lazy body analysis

Defer all body analysis. This offers the largest theoretical cold-load reduction but changes unresolved-symbol errors, declare-before-use, macro timing, and macro side effects. It is rejected because those changes break existing Clojure semantics.

### Defer only passes and Tier-0 closures

Keep full body analysis eager and defer only later stages. This is simpler and remains a fallback, but Phase 0 shows that it leaves 450 ms / 365 ms of body analysis on the load path and is not the intended V8-style change.

## Design

### 1. Eligibility and eager fallback

Initially, a candidate is a runtime-loaded top-level `def` whose direct initializer is a `fn*` with no lexical captures. This covers ordinary top-level `defn` functions while avoiding captured-environment reconstruction.

Do not make a function lazy when it is a macro expander, contains unsupported host/native forms, participates in direct linking or whole-program optimization, or is consumed by a compiled/AOT emit that needs full IR immediately. Nested and capturing functions remain eager in the first version. Eligibility is a conservative optimization decision: an uncertain case always takes the existing eager path.

`jolt build`, build-time inference, and direct-linking compilation always force eager analysis. Their function bodies must remain available to inlining, type inference, and closed-world emission.

### 2. Validation mode in the existing analyzer

Add an explicit validation mode to `jolt.analyzer`, rather than a second macroexpand/resolve walker. Validation reuses:

- macro dispatch and `hc-expand-1`, including the current expansion log;
- `resolve-global` and existing diagnostics;
- lexical-local tracking and `&env` construction;
- parameter parsing and the environment/hint information needed for identical macro expansion and interop resolution;
- current source positions and dynamic compiler bindings.

Validation traverses the body but does not construct full body IR, run recur/IR post-processing, compute free-name trees, or run optimization passes. Parents that currently inspect a complete child node receive a small summary containing only information still required for macro expansion, hints, and resolution. Full analysis mode remains the existing behavior.

Every macro expansion performed during validation is retained in `hc-expansion-log`, and every symbol-resolution answer is retained by source-occurrence identity. First-call analysis replays both, so a macro executes exactly once at load and a later definition cannot change an earlier reference's resolved var. Macros and references see their original namespace, locals, and dynamic bindings.

Validation is a feasibility checkpoint, not a license to duplicate full analysis. If the summary mode cannot be made substantially cheaper than full body analysis while producing identical expansions and errors, stop this design and use the passes/Tier-0-only fallback instead.

### 3. Lazy IR and retained source

For an eligible function, `analyze-fn` emits a lazy-fn IR node instead of a normal `:fn` node. It carries:

- the original post-expansion `fn*` source;
- parsed arity metadata needed to construct the wrapper and enforce arities;
- namespace, class name, source file, and line base;
- the re-environment required by `analyze-in`;
- saved dynamic compiler bindings;
- once/self metadata needed by Tier-0.

The IR schema and validation learn the new node. Ordinary IR walkers must not pretend it is an analyzed `:fn`. Backends either handle it deliberately or force it eager; no pass receives an opaque lazy body accidentally.

Use the existing Tier-0 source packing (`t0-pack`) and its identity-preserving macro-expansion records instead of introducing a second source serializer.

### 4. First-call materialization in Tier-0

Tier-0 builds an arity-correct stub wrapper for the lazy node. On its first call it:

1. claims the site's cold-to-compiling transition;
2. restores the saved namespace, line base, dynamic bindings, and expansion/resolution replay;
3. runs full `analyze-in` on the saved `fn*` source;
4. runs the normal Tier-0 preparation passes;
5. builds the real Tier-0 function specification and procedure;
6. replaces the stub's procedure slot and continues the original call with the original arguments.

The first call constructs Tier-0, not a native Scheme tier-up. Normal hotness-based tier-up remains available afterward.

Reuse the existing tier-up wrapper-replacement and source-packing mechanisms where they fit, but do not inherit two tier-up policies: lazy materialization errors must propagate with the original source location instead of silently leaving an interpreted fallback, and the resolve-epoch check must not turn a first-call compile into a permanent stub. Validation has already fixed macro expansions and symbol resolution at load.

Concurrent first calls may compile redundantly, but expansion replay prevents repeated macro side effects and publication is idempotent: one result becomes visible and equivalent losers are discarded. No compiler worker or new thread is created. Function wrapper identity, class metadata, and variadic registration survive the swap.

### 5. AOT-cache interaction

The current miss path tees Scheme from analyzed IR, so it forces eligible functions eager. This remains the safe fallback on the unmodified single-stage cache path and is not presented as a first-miss improvement.

With #2190, the first miss does not emit an artifact. It therefore takes the lazy path and receives the cache-off/REPL benefit. The second miss forces full analysis and emit for every lazy function before publishing the AOT artifact. Cache hits are unchanged.

If #2190 does not land, first-miss improvement requires a separately reviewed lazy-stub artifact design; simply skipping emit is not a correct substitute. The implementation plan treats #2190 integration as an explicit final phase, not an assumed completed dependency.

## Correctness validation

Add focused conformance coverage for:

- unresolved symbols and forward references in an uncalled `defn` still failing at load;
- macro errors at load and side-effecting macros running exactly once at load, including after a first call;
- macros that inspect `&env`, `*ns*`, or dynamic compiler vars seeing the same values as before;
- a macro redefined after load not changing the retained expansion used at first call;
- fixed, multi-arity, and variadic calls, arity errors, self-calls, and function identity/class/metadata;
- first-call analysis errors and runtime exceptions reporting the original file and line rather than the caller;
- concurrent first calls publishing safely without repeated macro effects;
- eager behavior under direct linking, `jolt build`, and the unmodified single-stage AOT miss;
- #2190 first miss staying lazy and second miss fully materializing before artifact publication.

Run the standard CLI/AOT smokes, `make ci` or its chunks, and `make libconformance` in library chunks before merging. Also cold-load every changed compiler namespace in fresh processes.

## Performance validation and gates

Measure against the same unmodified revision on the same machine, with repeated paired runs:

- the 80 x 60 generated project and sci + tools.reader load-only harness;
- `bench/tier0-matrix.sh` for cache off, first miss, second miss, and hit;
- REPL evaluation and `load-string` microbenchmarks containing many uncalled definitions;
- first-call latency for cold and hot functions, plus retained-memory cost of packed lazy sites.

Record validation cost separately from deferred analysis. The design proceeds only if validation is substantially cheaper than full body analysis and both corpora show a meaningful end-to-end cache-off improvement; target at least 20% on each. A first-call regression must remain small relative to the load win, and normal tier-up must still work.

## Implementation sequence

1. Add validation-mode differential tests and the lazy IR schema behind an opt-in runtime flag.
2. Implement analyzer validation summaries and prove identical expansion/error behavior.
3. Add lazy nodes for eligible top-level definitions and the Tier-0 first-call swap.
4. Add eager fallbacks for compiled, direct-linked, and single-stage AOT paths.
5. Measure the feasibility and end-to-end gates; stop or fall back if they fail.
6. Broaden conformance coverage and run the full gates.
7. Integrate with #2190 and measure first miss, second miss, and hit before enabling the behavior by default.

## Builder discretion

The builder may choose the concrete summary representation and how to factor existing Tier-0 arity-wrapper construction, provided there is one shared implementation for lazy and eager functions. The builder may also make eligibility more conservative when a semantic interaction is not yet covered. Broadening to nested/capturing functions, changing macro timing, and designing a new AOT lazy-stub format are outside this document.

## Final outcome

The passes/Tier-0-only fallback was selected; the original validation/lazy-analysis mode was rejected by its correctness and performance gates. The fallback remains opt-in with `JOLT_LAZY_FN=1` (unset stays eager and `0` is the explicit escape hatch) because it retains an additional 22.516 MiB per 2,000 uncalled generated functions. No validation mode was shipped, and default enablement was not approved.

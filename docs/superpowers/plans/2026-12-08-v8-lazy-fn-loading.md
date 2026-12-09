# V8-style Lazy Fn Loading Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Load eligible top-level `defn` bodies through cheap eager validation, then perform full analysis and Tier-0 construction on first call while preserving Clojure load-time semantics.

**Architecture:** The existing analyzer gains a validation-only mode that records macro expansions and resolutions without full body IR. Eligible definitions produce a `:lazy-fn` IR node; Tier-0 creates an arity-correct stub and materializes the real function on first call. Compiled, direct-linked, and current single-stage AOT paths reanalyze eagerly; #2190 supplies the first-miss win in the final integration phase.

**Tech Stack:** Clojure/Jolt analyzer and IR, Chez Scheme Tier-0 runtime and loader, POSIX shell and Clojure test/benchmark harnesses.

**Spec:** `docs/superpowers/specs/2026-12-08-v8-lazy-fn-loading-design.md`

## Global Constraints

- Work in the existing `exp/lazy-fn-bodies-2167` worktree and keep each task's commit independently revertable.
- No compiler worker, new thread, new dependency, IR-codec format, or lazy macro expansion/symbol resolution.
- Initial candidates are top-level, non-capturing `defn` initializers only; uncertain cases always remain eager.
- Preserve unresolved-symbol, forward-reference, macro-error, and macro-side-effect behavior at load.
- Preserve function identity, class/metadata, arity behavior, dynamic compiler bindings, and original source locations.
- Keep `jolt build`, direct linking, and current single-stage AOT emission eager.
- Do not claim first-miss improvement before Task 7 passes with #2190.
- After every analyzer or seed-source change, run `host/chez/remint.sh --if-stale` and inspect its output before `make testbin`; a definition-order error is a failure even if later commands run.
- Keep the existing Phase 0 instrumentation until the final cleanup; use `JOLT_LAZY_FN=1` for opt-in tests and `JOLT_LAZY_FN=0` for the final escape hatch.

## Review Focus

- Macros that inspect `&env` or have side effects must see load-time locals and run exactly once: pinned by Tasks 2 and 4.
- A Tier-0 punt, direct-linked build, or single-stage AOT tee must never receive opaque lazy IR: pinned by Task 5.
- Concurrent first calls must preserve wrapper identity and avoid repeated macro effects: pinned by Task 4.
- Deferred errors and dynamic compiler state must report/use the original definition context: pinned by Tasks 4 and 5.
- A #2190 first miss must leave an uncalled function unmaterialized, while the second miss fully analyzes and publishes correct artifacts: pinned by Task 7.

## File Structure

- `jolt-core/jolt/analyzer.clj`: validation mode, eligibility, lazy-node construction, and `validate-in` differential-test entry point.
- `jolt-core/jolt/ir.clj`: shallow schema for the source-carrying `:lazy-fn` leaf.
- `host/chez/host-contract.ss` and `host/chez/jolt-host-manifest.txt`: shared `jolt.host/lazy-fn-enabled?` flag.
- `host/chez/interp.ss`: lazy wrapper, first-call materialization, publication, and lazy counters in `t0-stats`.
- `host/chez/compile-eval.ss`: Tier-0-only enablement and eager reanalysis on compiled/AOT paths.
- `test/chez/lazy-fn-test.clj`: behavioral and differential coverage; `host/chez/smoke.sh` runs it.
- `test/chez/aot-two-stage-smoke.sh`: first-miss/second-miss lazy assertions after #2190 integration.
- `bench/lazy-fn-phase0/`: existing load harness plus paired comparison and `load-string`/first-call measurements.
- `CHANGELOG.md`: final user-facing behavior and escape hatch.

---

### Task 1: Add the lazy IR schema and opt-in flag

**Files:**
- Modify: `jolt-core/jolt/ir.clj:296-320`
- Modify: `host/chez/host-contract.ss`
- Modify: `host/chez/jolt-host-manifest.txt`
- Create: `test/chez/lazy-fn-test.clj`
- Modify: `host/chez/smoke.sh`

**Interfaces:**
- Consumes: existing `jolt.ir/node-problems` and `jolt.host/getenv` conventions.
- Produces: `:lazy-fn`, a leaf with required keys `:arities`, `:src-form`, and `:reenv`; `(jolt.host/lazy-fn-enabled?) -> boolean`, initially true only when `JOLT_LAZY_FN=1`.

- [ ] **Step 1: Write the failing schema/flag test and smoke invocation**

In `test/chez/lazy-fn-test.clj`, use the loader test's `chk` pattern and assert:

```clojure
(chk "lazy IR is a source-carrying leaf"
     (empty? (jolt.ir/node-problems
               {:op :lazy-fn :arities [] :src-form '(fn* [x] x) :reenv {}})))
(chk "lazy loading is enabled by its opt-in flag"
     (true? (jolt.host/lazy-fn-enabled?)))
```

Print `LAZY-FN OK` only when `@failures` is empty. Add a smoke block running `JOLT_LAZY_FN=1 "$jolt" run test/chez/lazy-fn-test.clj` and requiring that marker.

- [ ] **Step 2: Run the test to verify it fails**

Run: `JOLT_LAZY_FN=1 target/release/jolt run test/chez/lazy-fn-test.clj`
Expected: failure because `:lazy-fn` and `jolt.host/lazy-fn-enabled?` do not exist.

- [ ] **Step 3: Implement the schema and flag**

Add `:lazy-fn` to `node-ops` and `required-node-keys`; do not add child positions because its source is unanalyzed. Define `lazy-fn-enabled?` beside the host configuration functions, export it through `def-var!`, and regenerate/check the sorted host manifest. Wire the new test into `host/chez/smoke.sh`.

- [ ] **Step 4: Run the focused test and manifest check**

Run: `host/chez/remint.sh --if-stale && make testbin && JOLT_LAZY_FN=1 target/release/jolt run test/chez/lazy-fn-test.clj && sh host/chez/manifest-check.sh`
Expected: `LAZY-FN OK` and `manifest check: passed`.

- [ ] **Step 5: Commit**

```bash
git add jolt-core/jolt/ir.clj host/chez/host-contract.ss host/chez/jolt-host-manifest.txt test/chez/lazy-fn-test.clj host/chez/smoke.sh
git commit -m "feat: scaffold lazy fn loading"
```

### Task 2: Implement analyzer validation mode

**Files:**
- Modify: `jolt-core/jolt/analyzer.clj`
- Test: `test/chez/lazy-fn-test.clj`

**Interfaces:**
- Consumes: the Task 1 lazy node and existing `analyze-in`, `hc-expansion-log`, `resolve-global`, parameter parsing, and lexical environment helpers.
- Produces: `(validate-in [ctx form reenv locals] -> lazy-fn-node)`, private to the compiler but callable in tests through `@#'jolt.analyzer/validate-in`; full-analysis `analyze-in` behavior is unchanged.

- [ ] **Step 1: Add failing differential validation tests**

Using `(jolt.host/ctx-for-ns "lazy-fn-test")`, `(@#'jolt.analyzer/empty-env)`, and `@#'jolt.analyzer/validate-in`, define local `validate` and `error-kind` helpers around that entry point and `try`/`catch`, then assert:

```clojure
(= :lazy-fn (:op (validate '(fn* [x] (inc x)))))
(= 1 @macro-runs)                    ; after validating one (counted x) call
(= :load-error (error-kind '(fn* [] missing-forward-reference)))
(= :load-error (error-kind '(fn* [x] (bad-macro x))))
```

Add a macro that records whether `&env` contains `x` and assert validation expands it with `x` present. Also validate a namespaced host call to ensure resolution follows the existing interop path.

- [ ] **Step 2: Run the focused test to verify it fails**

Run: `JOLT_LAZY_FN=1 target/release/jolt run test/chez/lazy-fn-test.clj`
Expected: unresolved `validate-in` and failing validation assertions.

- [ ] **Step 3: Implement validation summaries**

Add an explicit validation mode to the existing recursive analyzer. Reuse its macro dispatch, expansion log, `&env`, local/hint propagation, resolver, and diagnostics. Return only summaries required by parent validation; skip full body-IR assembly, free-name computation, recur/IR post-processing, and passes. Implement `validate-in` with the same file/line/dynamic bindings as `analyze-in`; retain every expansion by form identity and every resolution by source-occurrence identity for replay.

- [ ] **Step 4: Run the focused test and remint**

Run: `host/chez/remint.sh --if-stale && make testbin && JOLT_LAZY_FN=1 target/release/jolt run test/chez/lazy-fn-test.clj`
Expected: all Task 1–2 checks print `LAZY-FN OK`; macro counters remain one after re-reading the result.

- [ ] **Step 5: Commit**

```bash
git add jolt-core/jolt/analyzer.clj test/chez/lazy-fn-test.clj
git commit -m "feat: validate lazy fn bodies at load"
```

### Task 3: Emit lazy nodes for eligible top-level definitions

**Files:**
- Modify: `jolt-core/jolt/analyzer.clj:482`
- Test: `test/chez/lazy-fn-test.clj`

**Interfaces:**
- Consumes: `validate-in`, `jolt.host/lazy-fn-enabled?`, and existing `analyze-fn*` full analysis.
- Produces: `(lazy-fn-candidate? [ctx form items env] -> boolean)` and an `analyze-fn` result whose `:op` is `:lazy-fn` only for a direct top-level `def` initializer with no locals/captures; all other inputs still return `:fn`.

- [ ] **Step 1: Add failing eligibility tests**

Analyze `(def f (fn* [x] (inc x)))` at top level and assert its initializer is `:lazy-fn`. Assert that a nested `(let [n 1] (fn [x] (+ n x)))` and a `defmacro` expander remain `:fn`; repeat the top-level analysis under `(with-redefs [jolt.host/lazy-fn-enabled? (fn [] false)] ...)` and assert eager output. Include an uncalled forward reference inside an otherwise valid lazy definition and assert load-time rejection.

- [ ] **Step 2: Run the focused test to verify it fails**

Run: `JOLT_LAZY_FN=1 target/release/jolt run test/chez/lazy-fn-test.clj`
Expected: the top-level initializer is still `:fn`.

- [ ] **Step 3: Implement conservative eligibility and lazy construction**

Add `lazy-fn-candidate?` and route only eligible calls through validation. Carry parsed arity metadata, original `fn*` source, reenv, namespace/class, source line base, saved dynamic compiler bindings, and once/self metadata. Keep macro, nested/capturing, unsupported native/host, direct-link, and uncertain cases on `analyze-fn*`.

- [ ] **Step 4: Run the focused test and IR validation**

Run: `host/chez/remint.sh --if-stale && make testbin && JOLT_LAZY_FN=1 JOLT_IR_VALIDATE=1 target/release/jolt run test/chez/lazy-fn-test.clj`
Expected: `LAZY-FN OK` and no IR-schema diagnostics.

- [ ] **Step 5: Commit**

```bash
git add jolt-core/jolt/analyzer.clj test/chez/lazy-fn-test.clj
git commit -m "feat: emit lazy nodes for top-level defns"
```

### Task 4: Materialize Tier-0 functions on first call

**Files:**
- Modify: `host/chez/interp.ss`
- Modify: `host/chez/compile-eval.ss`
- Test: `test/chez/lazy-fn-test.clj`

**Interfaces:**
- Consumes: Task 3 lazy nodes, `jolt.analyzer/analyze-in`, `t0-pack`/`t0-unpack`, expansion replay, `t0-prepare-ir`, `t0-instantiate-fn`, and wrapper replacement.
- Produces: `(t0-compile-lazy-fn node cctx env)`, `(t0-materialize-lazy! site)`, and `lazy-created`/`lazy-materialized` entries in the existing `t0-stats` alist.

- [ ] **Step 1: Add failing first-call and concurrency tests**

Assert all of the following under `JOLT_LAZY_FN=1`:

```clojure
(= 42 (f 41))                              ; fixed arity
(= 42 (variadic-f 40 1 1))                 ; variadic arity
(identical? original-wrapper f)            ; before/after materialization
(= 1 @macro-runs)                          ; load plus first/repeated calls
(= (repeat 8 42) (mapv deref eight-first-call-futures))
```

Also check multi-arity dispatch, arity errors, class/metadata, normal hot tier-up, `lazy-created` greater than `lazy-materialized` before an uncalled definition, and equality after its first call. Add `(defn bad [] (+ 1 (recur 0)))`, which validation accepts but full analysis rejects as a non-tail recur, and assert the first-call error names the defining file and original line.

- [ ] **Step 2: Run the focused test to verify it fails**

Run: `JOLT_LAZY_FN=1 target/release/jolt run test/chez/lazy-fn-test.clj`
Expected: lazy IR reaches Tier-0 and is rejected as an unsupported op.

- [ ] **Step 3: Implement lazy wrappers and materialization**

Add `t0-compile-lazy-fn` and `t0-materialize-lazy!`. Build the wrapper from parsed arity metadata. On first call, claim the cold transition, restore source/dynamic context and expansion/resolution replay, run `analyze-in` with lazy construction disabled, run normal Tier-0 preparation, construct the ordinary function specification/procedure, publish it, and tail-continue with the original arguments. Reuse source packing and wrapper replacement; do not use tier-up's silent-failure or resolve-epoch fallback policies. Publication is idempotent and wrapper identity/variadic registration survive. Expose the two counters through `t0-stats`.

- [ ] **Step 4: Run focused and CLI smoke tests**

Run: `host/chez/remint.sh --if-stale && make testbin && JOLT_LAZY_FN=1 target/release/jolt run test/chez/lazy-fn-test.clj && make smoke`
Expected: `LAZY-FN OK`, `cli smoke: 0 failed`, and exactly one macro execution across concurrent first calls.

- [ ] **Step 5: Commit**

```bash
git add host/chez/interp.ss host/chez/compile-eval.ss test/chez/lazy-fn-test.clj host/chez/smoke.sh
git commit -m "feat: compile lazy defns on first call"
```

### Task 5: Force eager analysis on compiled and dynamic-boundary paths

**Files:**
- Modify: `host/chez/compile-eval.ss`
- Modify: `jolt-core/jolt/analyzer.clj`
- Test: `test/chez/lazy-fn-test.clj`
- Test: `test/chez/aot-cache-smoke.sh`

**Interfaces:**
- Consumes: `lazy-fn-candidate?`, Tier-0's punt path, AOT capture/tee flags, and direct-linking bindings.
- Produces: one rule that lazy construction is allowed only on the Tier-0 runtime path; compiled/AOT fallback reanalyzes the original top-level form with lazy loading disabled.

- [ ] **Step 1: Add failing fallback and context tests**

Assert that a Tier-0-punting native/host form still runs correctly, `JOLT_LAZY_FN=1 JOLT_AOT_TWO_STAGE=0` publishes the same AOT artifacts as the unmodified path, and `jolt build` emits no lazy stub. Add a macro-redefinition-after-load case proving the retained expansion is used, plus a dynamic `*ns*`/`*unchecked-math*` first-call case proving definition-time bindings win.

- [ ] **Step 2: Run the focused and AOT tests to verify the gap**

Run: `JOLT_LAZY_FN=1 JOLT_AOT_TWO_STAGE=0 sh test/chez/aot-cache-smoke.sh`
Expected: failure or unsupported lazy IR wherever the compiled path receives it.

- [ ] **Step 3: Implement explicit eager reanalysis**

Bind lazy eligibility only around Tier-0 analysis. On a Tier-0 punt, compiled emit, direct-linked compile, or single-stage AOT tee, discard preanalyzed lazy IR and reanalyze the original top-level form with lazy loading disabled. Never pass `:lazy-fn` to ordinary IR passes or backend emission.

- [ ] **Step 4: Run build and AOT gates**

Run: `make buildsmoke && JOLT_LAZY_FN=1 JOLT_AOT_TWO_STAGE=0 sh test/chez/aot-cache-smoke.sh && JOLT_LAZY_FN=1 target/release/jolt run test/chez/lazy-fn-test.clj`
Expected: build smoke and `aot-cache smoke: 0 failed` pass, with correct context-sensitive results.

- [ ] **Step 5: Commit**

```bash
git add host/chez/compile-eval.ss jolt-core/jolt/analyzer.clj test/chez/lazy-fn-test.clj test/chez/aot-cache-smoke.sh
git commit -m "fix: keep compiled and AOT paths eager"
```

### Task 6: Measure the feasibility and end-to-end gates

**Files:**
- Create: `bench/lazy-fn-phase0/compare.sh`
- Create: `bench/lazy-fn-phase0/load_string.clj`
- Modify: `bench/lazy-fn-phase0/load.sh` only if needed for consistent flags

**Interfaces:**
- Consumes: the Phase 0 generated/sci corpora and the Task 5 implementation.
- Produces: paired median cache-off, first-call, REPL, and `load-string` measurements using `JOLT_LAZY_FN=0` versus `1` on one binary.

- [ ] **Step 1: Add the paired benchmark driver**

`compare.sh` runs the existing load-only harness for `bench` and `sci`, alternating `JOLT_LAZY_FN=0` and `1`, with `REPS` defaulting to 5 and checksums/exit statuses required. `load_string.clj` creates many uncalled definitions, reports load-string time and first/second call time, and checks their answers.

- [ ] **Step 2: Verify benchmark correctness and repeatability**

Run: `REPS=5 sh bench/lazy-fn-phase0/compare.sh`
Expected: every run succeeds and reports both arms; an A/A run has no systematic winner beyond run noise.

- [ ] **Step 3: Measure the lazy implementation and apply the stop/go gate**

Run the paired corpora, REPL/load-string benchmark, and `NS=80 FNS=60 REPS=5 JOLT_LAZY_FN=1 bench/tier0-matrix.sh`. Record validation cost, retained lazy-site memory, first-call cost, and normal tier-up. Require at least 20% lower cache-off load time on both corpora and no incorrect checksum. If validation is not substantially cheaper or either corpus misses the gate, stop this design and implement the documented passes/Tier-0-only fallback instead of enabling it.

- [ ] **Step 4: Commit the reproducible measurements**

```bash
git add bench/lazy-fn-phase0
git commit -m "bench: measure lazy fn loading"
```

### Task 7: Integrate with #2190 two-stage AOT admission

**Files:**
- Modify: `host/chez/loader.ss` only for integration conflicts, not to redesign #2190
- Modify: `test/chez/aot-two-stage-smoke.sh`
- Modify: `bench/tier0-matrix.sh` only if its #2190 version is not already integrated

**Interfaces:**
- Consumes: #2190's first-miss marker and second-miss publication behavior, plus Task 4 lazy counters.
- Produces: first-miss lazy execution, eager second-miss emission, and unchanged hits; no lazy stub in the artifact.

- [ ] **Step 1: Integrate the reviewed #2190 base and write failing lazy assertions**

Rebase/cherry-pick the reviewed #2190 changes without mixing in the IR-codec experiment. Extend the two-stage fixture with an uncalled `defn unused`, and print the relevant `(jolt.scheme/call "t0-stats")` counters after each run so the shell test can assert them. Assert the first miss has `lazy-created` greater than `lazy-materialized`, publishes no `.so`, and leaves `unused` unmaterialized; the second miss eagerly analyzes all definitions and publishes correct artifacts; the third hits.

- [ ] **Step 2: Run the two-stage test to verify it fails**

Run: `JOLT_LAZY_FN=1 sh test/chez/aot-two-stage-smoke.sh`
Expected: failure until first-miss analysis enables lazy nodes and second-miss emit forces them eager.

- [ ] **Step 3: Implement the narrow integration**

Enable lazy analysis on #2190's non-emitting first miss and disable it on second-miss publication and `JOLT_AOT_TWO_STAGE=0`. Resolve loader conflicts without changing #2190's key/marker contract or introducing lazy artifact serialization.

- [ ] **Step 4: Verify AOT behavior and performance**

Run: `JOLT_LAZY_FN=1 sh test/chez/aot-two-stage-smoke.sh && JOLT_LAZY_FN=1 sh test/chez/aot-cache-smoke.sh && NS=80 FNS=60 REPS=5 JOLT_LAZY_FN=1 bench/tier0-matrix.sh`
Expected: both smoke suites report zero failures and checksum parity. The first miss improves with cache-off behavior, the second miss pays full analysis/emit, and hits are unchanged within measured noise.

- [ ] **Step 5: Commit**

```bash
git add host/chez/loader.ss test/chez/aot-two-stage-smoke.sh bench/tier0-matrix.sh
git commit -m "feat: lazy-load first AOT misses"
```

### Task 8: Enable by default, remove experiment scaffolding, and run full gates

**Files:**
- Modify: `host/chez/host-contract.ss`, `host/chez/jolt-host-manifest.txt`, and the Phase 0 sites in `compile-eval.ss`, `interp.ss`, and `analyzer.clj`
- Modify: `CHANGELOG.md`
- Test: all suites below

**Interfaces:**
- Consumes: all previous tasks and their measured acceptance results.
- Produces: lazy loading enabled by default, `JOLT_LAZY_FN=0` as an eager escape hatch, and removal of Phase 0-only counters/host exports.

- [ ] **Step 1: Add the final default/escape-hatch test**

Assert that an ordinary run creates and materializes lazy sites, `JOLT_LAZY_FN=0` keeps them eager, and all Task 4–7 semantics remain unchanged.

- [ ] **Step 2: Enable by default and remove Phase 0 scaffolding**

Change `lazy-fn-enabled?` to default true except explicit `JOLT_LAZY_FN=0`. Remove the Phase 0-only timers and host-manifest entries while retaining the small lazy-created/materialized counters needed by `t0-stats` and tests. Update `CHANGELOG.md` with behavior and the escape hatch.

- [ ] **Step 3: Run fresh builds and standard smoke/AOT gates**

Run: `host/chez/remint.sh --if-stale && make testbin && sh host/chez/manifest-check.sh && make smoke aotcachesmoke && JOLT_LAZY_FN=1 sh test/chez/aot-two-stage-smoke.sh`
Expected: a clean remint with no definition-order error, `LAZY-FN OK`, and zero smoke/AOT failures.

- [ ] **Step 4: Run full correctness and library gates**

Run `make ci`, or use `make ci-shard SHARD=n SHARDS=N` chunks that cover the complete gate. Run `make libconformance LIBS="malli honeysql"` and the remaining libraries in further `LIBS` chunks rather than one full sweep. Cold-load every changed compiler namespace in a fresh process and review the final diff for stale comments.

- [ ] **Step 5: Repeat final performance checks and commit**

Repeat Task 6 with default-on versus `JOLT_LAZY_FN=0`, plus Task 7 first-miss/second-miss/hit checks. Do not merge unless correctness passes, both cache-off corpora retain the 20% gate, and AOT checksums/hits remain correct. Then commit:

```bash
git add host/chez jolt-core/jolt/analyzer.clj jolt-core/jolt/ir.clj test bench CHANGELOG.md
git commit -m "feat: enable lazy defn loading by default"
```

## Final outcome

The implementation shipped the passes/Tier-0-only fallback, not the original validation mode, which was rejected by Task 6's correctness and performance results. Task 8 therefore kept the feature opt-in rather than enabling it by default: the fallback retains an additional 22.516 MiB per 2,000 uncalled generated functions. `JOLT_LAZY_FN=1` opts in, an unset variable stays eager, and `JOLT_LAZY_FN=0` remains the explicit escape hatch.

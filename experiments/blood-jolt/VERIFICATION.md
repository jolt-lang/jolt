# Verifying Blood Jolt

Run these commands in `experiments/blood-jolt` with Blood 0.0.22. The lockfile
pins Blood's `verify` package as a test-only dependency (`test_deps` in
`package.blood`), so production binaries are unaffected.

If your default Blood version differs, put the installed 0.0.22 toolchain on
your shell's `PATH` before running these commands or the performance gate.
For a standard install, use `export PATH="$HOME/.blood/toolchains/v0.0.22:$PATH"`.

Run `make bloodlint` from the repository root to reproduce the
[lint gate](../../ci/blood-lint.sh). It uses `jq` to fail on advisories as
well as warnings. One Linux test shard runs it in full CI and on PRs that
change Blood Jolt sources, the package manifest, the lockfile or the lint
script. CI downloads Blood 0.0.22 and checks the archive's SHA-256 digest.

```sh
blood pkg fetch
blood --db ../../target/blood-jolt/store check --all-errors
blood --db ../../target/blood-jolt/store lint src/
blood --db ../../target/blood-jolt/store test src/vm/spine_property_tests.blood src/vm/value_hash_property_tests.blood src/vm/fiber_lifecycle_spec.blood src/rt/reentrant_map_spec.blood --engine native --timeout 30
blood --db ../../target/blood-jolt/store test src/vm/spine_property_tests.blood src/vm/value_hash_property_tests.blood src/vm/fiber_lifecycle_spec.blood src/rt/reentrant_map_spec.blood --release --timeout 30
blood --db ../../target/blood-jolt/store test --all-reaching --timeout 30
blood --db ../../target/blood-jolt/store test -k jolt_jit_ --release --timeout 30
blood --db ../../target/blood-jolt/store build jolt.cli.main --opt 3 --lto thin -o ../../target/blood-jolt/jolt
```

Note: `blood pkg` does not accept `--db`.

`lint src/` checks the project, including tests. Running `lint` without a
path also checks the fetched `verify` sources. Keep test fixtures in
`*_tests.blood` or `*_spec.blood` files so Blood can distinguish helpers
used only by tests from production exports.

## Checking runtime optimizations against Chez

After building the release executable above, run these commands from the
repository root with Babashka and Chez Jolt (`jolt`) on `PATH`.

```sh
bb bench/chez-gaps.bb all
JOLT_NO_JIT=1 bb bench/chez-gaps.bb all
```

Use the first run for timing and the second for an independent check of
outputs and checksums. The runner checks agreement with Chez in both modes.
For the 1.25× performance target, divide Blood milliseconds by Chez
milliseconds **for each row**. The column order changes in the final group,
which includes garbage collection. Repeat complete runs serially on a quiet
machine when a row is close to the limit.

When extending an optimization, exercise both its fast path and its fallback.

- For private collection edits, retain an earlier value, change the editing
  Var, and check the resulting values and metadata.
- For chunked operations, observe when callbacks run, including unforced
  tails, and check a chunk that overflows or throws partway through.
- For native code that elides objects, check live registers across branches,
  closure captures, yields and garbage collection. For continuations, check
  that resuming restores registers and preserves writes to captured atoms.

## Exhaustive Bounded Model Checks

Each spec explores every reachable state of its finite model, checks safety
invariants on every state, and replays a representative path to each starting
state against the live Blood Jolt implementation via `verify.Sut`.

| Check | Domain and Guarantee |
| --- | --- |
| [Fiber lifecycle](src/vm/fiber_lifecycle_spec.blood) | 124 states, 624 transitions (`parks_left <= 2`). Drives real `jolt.vm.fiber.*` transitions (`alloc_fiber_slot`, `enqueue_ready`, `pop_ready`, `begin_park`, `set_park_deadline`, `advance_clock_and_wake_deadlines`, `wake_fiber`, `interrupt_fiber`, `kill_fiber`, `safepoint_poll`, `finish_fiber`, `can_resume_fiber`). Checks terminal fibers never have `mutator_state == .Running` or `can_resume_fiber == true`, parked fibers stay `.BlockedSafe`, stale wake tokens fail, and `pending_kill` is sticky. Proves `.Eventually { pred: .Terminal }` under weak fairness for `Scheduler` and `Waker`. Negative checks via `verify.breaks` catch dropping `Scheduler` fairness, dropping `Waker` fairness (`.Liveness` lassos), and a mutated `SafepointPoll` restoring `.Running` (`.ConformDrift`). |
| [Reentrant map entry identity](src/rt/reentrant_map_spec.blood) | `HashMap` model: 28 states, 484 transitions (includes `putIfAbsent`, `replace/2`, `replace/3`, `SeedOld`, `SeedNil`). `LinkedHashMap` model: 19 states, 158 transitions. Drives live Blood Jolt `java.util.HashMap` and `java.util.LinkedHashMap` instances through precompiled Clojure hooks covering `Hook.None`, `HashClearReinsert`, `EqClearOnly`, and `EqClearReinsert`. Checks `size <= 1` (zero duplicate keys), `(size == 0) == (val == .Absent)`, JDK 25 `remove` leaving `table_allocated` unchanged, and exact `last_ret` / `last_hashed` agreement. Also checks `LinkedHashMap.reversed()` allocation preservation and detached `HashSet.{add,remove}`. Negative check via `verify.breaks` catches a pre-#4p detached-entry fallthrough producing `size = 2` (`.ConformDrift`). |

Real runtime bug caught by `reentrant_map_spec.blood`:
- On `remove_Hook.EqClearOnly`, `hash_map_remove_host` and `LinkedHashMap.remove` returned `nil` instead of the removed entry's matched value `mval` (and `hash_set_remove_host` returned `false` instead of `true`) when the entry had been detached during `equals`. Fixed in [core_natives.blood](src/rt/core_natives.blood).

## Sampled Property Tests

| Test | Seed | Trials | Oracle / Invariant |
| --- | ---: | ---: | --- |
| [Mixed seq spines](src/vm/spine_property_tests.blood) | 413 | 512 | Random `Cons`, offset `ChunkedSeq`, realized `LazySeq`, and `Range` spines against a flat `Vec<JVal>` oracle for `coll_count_checked`, `seq_to_vec_alloc`, and `coll_nth_alloc`. Plus exhaustive empty realized lazy-cycle lassos (`stem in 0..4`, `period in 1..=4`) asserting `count == 0`, `first == nil`, `nth 0` OOB, `str_val == "()"`, and `pr_str == "()"`. |
| [Productive lazy cycles](src/vm/spine_property_tests.blood) | 709 | 256 | Random finite stems (`0..4`) plus cyclic lassos (`1..=4` productive elements wrapped in `0..2` realized `LazySeq` thunks). Asserts `coll_nth` and `coll_nth_alloc` return exact expected values for `k in 0..24` without false OOB, and bounded `pr_str_opts` terminates with `"..."`. |
| [JVal NaN-boxing](src/vm/value_hash_property_tests.blood) | 101 | 1024 | Round-trips all `JVal` constructors (`nil`, `bool`, 48-bit signed `Fixnum`, inline `f64`, raw `u32` `Float32`, Unicode `Char`, ID tags, sentinels), verifies `is_falsy`/`is_truthy`, rejects invalid encodings (`NO_ID`, `0xFFFC..=0xFFFF`, out-of-range char/sentinel/bool), and verifies JVM `f2d`/`d2f` NaN sign, payload, and sNaN-quieting invariants. |
| [Three-mode hashing](src/vm/value_hash_property_tests.blood) | 202 | 512 | Random numbers (`Fixnum`, `Long64`, `BigInt`, `Ratio`, `BigDecimal`, `Double` including `±0.0`, `Float32`), keywords, symbols, persistent collections, `RecordInstance` (`RecA`/`RecB`), JVM `ArrayList`/`HashMap`/`HashSet`/`Optional`, and nested combinations. Verifies `java_eq` symmetry/reflexivity, `java_eq => java_hash`, `(java_eq || clj_eq) => equiv_routing_hash`, and `clj_eq => hasheq` outside `Float32`/`Double` and mixed `JvmObj`/persistent pairs. Includes explicit checks for `ArrayList([RecA(1)])` vs `ArrayList([{:x 1}])` and `Optional([1])` vs `Optional(ArrayList([1]))`. |

## Replaying a Counterexample

When a `verify.property` test fails, copy its `bt1_...` token into the test's
options as `replay: "bt1_..."` to reproduce the exact failing choices, or into
`regress: ["bt1_..."]` to pin the case alongside new trials. Changing a
generator can invalidate an older tape.

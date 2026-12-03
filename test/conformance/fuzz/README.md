# Differential fuzzing against JVM Clojure

Forms are generated from a seed, evaluated on jolt and on JVM Clojure, and
every form whose results differ is recorded, classified and, on request,
shrunk to a small reproduction. Ported from
[dxnn/fizzjolt](https://github.com/dxnn/fizzjolt), whose runs found the
divergences behind jolt-lang/jolt#2008–#2045.

Opt-in, like `make certify` and `make libconformance`: it needs the `clojure`
launcher and the JDK `test/conformance/profile.edn` pins (`JAVA_CMD` overrides
the lookup), and it is a search rather than a pinned suite.

```sh
make fuzz                                   # seed 1, 4 batches of 400 forms
make fuzz FUZZ_SEED=7 FUZZ_BATCHES=20       # another or a longer campaign
make fuzz FUZZ_CMD=shrink                   # minimal forms for the last run
make fuzz FUZZ_CMD=report                   # target/fuzz/catalog.md
make fuzz FUZZ_CMD=reclassify               # re-apply edited rules, run nothing
make fuzzcheck                              # self-tests (both runtimes)
```

`make fuzz` prints the high-severity divergences no rule explains and exits 1
when there are any. Output goes to `target/fuzz/` (`FUZZ_OUT`); `JOLT_BIN`
picks the jolt binary under test, `FUZZ_STALL_MS` (default 10000) the hang
timeout.

## How it works

1. **Generate** (`src/jolt_fuzz/gen.clj`). A form is built as data from a kind
   (`:num`, `:str`, `:coll`, `:xform`, …): a literal from the kind's pool, or
   a call from a catalog of about 400 signatures whose result has that kind,
   so most forms are well typed. The pools hold the awkward values: `-0.0`,
   NaN, the long and fixnum boundaries, BigDecimals at several scales, ratios,
   floats, quoted and Unicode strings, metadata, sorted collections, records.
   Templates cover what random composition rarely lands on: transducers that
   stop early, `format` and `cl-format` directives, regexes, the print vars,
   read round trips, destructuring, metadata through collection ops, equality
   and hashing, `with-precision`, transients, arrays, exceptions, reference
   types, hierarchies and protocols. Infinite sources only appear under
   `take`, so no form hangs or allocates without bound on its own.
2. **Run** (`runner.clj`, `src/jolt_fuzz/exec.clj`). The same runner file runs
   on both runtimes and prints one canonical rendering per form, flushed as it
   goes. The rendering keeps what a program can observe and drops what is
   incidental (identity hashes, which integer class holds a value). A watchdog
   kills a process that stalls, records the form as a hang, and resumes after
   it.
3. **Compare** (`src/jolt_fuzz/compare.clj`). Results are normalized and
   bucketed: `value`, `jolt-throws`, `jolt-hang`, `jolt-crash` (high
   severity), and `jvm-throws` (jolt's documented permissive superset),
   `throw-class`, `ulp`, `jvm-hang` (low). Two rule lists explain a
   divergence: `rules`, each citing the `known-divergences.edn` entry that
   documents it, and `known`, each naming the upstream PR or issue that
   already tracks it. When that PR merges its `known` rule should go.
4. **Shrink** (`src/jolt_fuzz/shrink.clj`). Each round proposes every one-step
   reduction (hoist a subform, replace one with a child or a literal, drop an
   argument or element, simplify a number or string), runs them as one batch,
   and keeps the smallest that still diverges the same way.

The driver itself runs on jolt, so a jolt printer or reader bug can show up as
a form the JVM refuses to read (`!READ`): that is a finding too.

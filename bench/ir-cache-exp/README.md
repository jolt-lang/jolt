# IR-cache feasibility experiment (#2167)

Throwaway instrumentation, not for merging. It checks whether an AOT cache miss could write
its analyzed IR and have another process emit the cached Scheme from it.

- `host/chez/compile-eval.ss`: the `ce-irx-*` hooks.
  - `JOLT_IRX=<file>` streams one fasl record per tee'd form: the encoded form, ns, name frame,
    line base, armed flag, encoded IR, and the Scheme the miss emitted.
  - `ce-irx-enc` / `ce-irx-dec` are a jolt-value <-> plain-datum codec that preserves sharing.
  - `ce-irx-replay-stream!` re-emits each record in a fresh process and compares the result
    with the recorded Scheme.
  - `JOLT_IRX_INLINE` times encode + fasl-write per form; any value turns it on, including an
    empty string.
- `irrec.clj`: put it on the project's source path and require it first. It records the answers
  to `jolt.host/protocol-call-key` and `record-field-kw?` during the miss; call `(irrec/save path)`.
- `oracle3.clj`: the replay process. Env: `ANS` (answers .edn), `IMG` (the stream file), `MM`
  (a directory for mismatching want/got pairs).
- `w.ss`: pure-Chez serializer microbenchmark over a bulk dump.
- `gen.sh`: generates the 80x60 bench project.

Results are in bead jolt-f7vg. Briefly:
- **Bench project:** byte-identical apart from instrumentation leaks.
- **sci + tools.reader:** 119 of 1661 forms mismatch, because:
  - the oracle keys answers by arguments only;
  - the instrumentation leaks into the emit;
  - 10 forms carry non-data values such as regex literals.
- **Cost:** encode is 136 ms; write is ~0.3 s with a hand-rolled writer (~1 s with fasl-write);
  load + decode is ~0.9 s.

# Strict Jolt clj200k workload

Generate the canonical seed-42 project and measure a release binary from the repository root.

```sh
bb bench/clj200k/generate.bb target/clj200k
bb bench/clj200k/check.bb target/clj200k target/release/jolt
```

Generate once into an empty directory. Reuse that directory when comparing Chez and Blood binaries. The runner uses a fresh namespace cache for each invocation. It obtains the expected answer from the Babashka interpreter of the generated model before starting the clock. It then launches Jolt in strict `run` mode, requires the full worker graph, and measures wall time through receipt of the first verified result. It runs the same input again in the same process and reports the execution time in milliseconds. A hang fails the run after five minutes.

The canonical fixture has 199,372 nonblank lines, 543 source namespaces, and 409 workers. Its input `42` with one iteration produces `80676`. Input `7` with three iterations produces `465857`. To exercise the latter, append `7 3` to the check command. The seed-42 model SHA-256 is `5ed2ea6023768bd5fbc5653713f41aa04b0a6e5693c6170b5099ec2c1b6d442f`.

On the shared virtual M3 Ultra, Chez Jolt `v0.8.37-39-g3b6a8af19` took 65.37 s from cold launch to the verified seed-42 result. Repeating the execution in the same process took 26.91 ms. These are single-run measurements from `check.bb`.

## Work performed

Generated workers mix macros, records, protocols, multimethods, transducers, persistent and transient collections, and Java-shaped host calls. They also make 304 live calls across six Jolt operations. Each combines runtime input with a generated salt and contributes to the final checksum.

| Operation | Generated call sites | Behavior |
| --- | ---: | --- |
| Fiber join | 49 | Yield in a child and join its completed handle twice. |
| Binding conveyance | 50 | Read a parent's dynamic binding inside a child after yielding. |
| Channel rendezvous | 44 | Pass a value over an unbuffered channel to a fiber and join it. |
| Fiber exception | 58 | Recover the original exception data through a join. |
| One-shot escape | 59 | Capture an escape, yield, invoke it on the same fiber, and observe its finally clause. |
| Multi-shot continuation | 44 | Resume the same captured Scheme continuation twice with different values and sum all three visits. |

The entry namespace checks a top-level initialization counter after loading the dependency graph. The oracle models the values returned by guest operations with ordinary arithmetic, independently of Jolt's fiber scheduler and continuation implementation. The manifest records source hashes and live call-site counts. Generated sources and model data live under the ignored `target/` directory.

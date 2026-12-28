# Blood Jolt vs. Chez Jolt Expression Benchmarks

Compares one-shot CLI `-e` latency (6 expressions) and in-process warm steady-state execution (21 expressions, including 2 collection edit-chain benchmarks) between Chez Jolt and Blood Jolt, asserting exact stdout/checksum equality on every row.

## Combined Chez comparison

For a regression check against pinned Blood as well as Chez, run
`bb bench/blood-gate.bb quick --suite micro`. See the
[gate guide](../blood-gate/README.md) for focused runs and raw samples.

From the repository root, run the expression benchmarks together with the collection and runtime gap benchmarks:

```sh
bb bench/chez-gaps.bb all
bb bench/chez-gaps.bb --list
bb bench/chez-gaps.bb gaps
bb bench/chez-gaps.bb "map kw-get 500k"
```

Select `cli` for process latency, `warm` for in-process expression timing, or `gaps` for in-process batches that include a final explicit GC. The combined runner uses `jolt` on PATH for Chez and `target/blood-jolt/jolt` for Blood. Set `CHEZ_JOLT` and `BLOOD_JOLT` to override them.

## Build & Run

Requires **Blood `0.0.22`** and Babashka (`bb`):

```sh
cd experiments/blood-jolt
blood pkg fetch
blood --db ../../target/blood-jolt/store build jolt.cli.main --opt 3 --lto thin -o ../../target/blood-jolt/jolt

cd ../..
bb bench/chez-gaps.bb all
```

## Baseline (`spike/blood-jolt` `e38eea4f8` vs. Chez Jolt `v0.8.37-39-g3b6a8af19`)

### Category 1: One-shot CLI `-e` latency (median of 7 runs, ms)

| Expression | Chez ms | Blood ms | Relative | Output |
| --- | ---: | ---: | --- | --- |
| `trivial (+ 1 2)` | 101.81 | 3.84 | Blood 26.49x faster | `3` |
| `lazy range 10k` | 102.69 | 7.63 | Blood 13.46x faster | `25005000` |
| `group-by 10k` | 104.12 | 8.91 | Blood 11.69x faster | `17` |
| `defn + fib 25` | 104.61 | 7.35 | Blood 14.23x faster | `75025` |
| `regex re-seq 2k` | 102.23 | 6.98 | Blood 14.64x faster | `6000` |
| `map build 10k` | 104.27 | 10.57 | Blood 9.87x faster | `10000` |

### Category 2: In-process warm expressions (median of 5 runs, ms)

| Expression | Chez ms | Blood ms | Relative | Checksum |
| --- | ---: | ---: | --- | ---: |
| `loop/recur 500k` | 3.77 | 4.52 | Chez 1.20x faster | `375084213` |
| `fib 32` | 18.80 | 55.67 | Chez 2.96x faster | `2178309` |
| `tak 24 16 8` | 6.91 | 20.50 | Chez 2.97x faster | `9` |
| `vec conj 200k` | 4.71 | 33.93 | Chez 7.20x faster | `200000` |
| `vec transient 200k` | 1.85 | 7.07 | Chez 3.83x faster | `200000` |
| `vec nth 500k` | 4.93 | 9.72 | Chez 1.97x faster | `2499750000` |
| `map assoc 50k` | 8.36 | 22.06 | Chez 2.64x faster | `50000` |
| `map kw-get 500k` | 14.77 | 105.44 | Chez 7.14x faster | `12500000` |
| `lazy-seq pipe 200k` | 6.76 | 70.45 | Chez 10.43x faster | `999999517` |
| `transduce pipe 200k` | 6.70 | 7.61 | Chez 1.14x faster | `999999517` |
| `protocol dispatch 500k` | 4.46 | 42.65 | Chez 9.56x faster | `125020750000` |
| `record field 500k` | 4.04 | 28.18 | Chez 6.97x faster | `21000000` |
| `multimethod 200k` | 5.41 | 43.02 | Chez 7.96x faster | `9500000` |
| `sorted-map 20k` | 8.44 | 9.60 | Chez 1.14x faster | `199990000` |
| `regex+split 20k` | 1.68 | 18.96 | Chez 11.31x faster | `80000` |
| `fiber+chan 2k` | 35.30 | 1.91 | Blood 18.44x faster | `5997000` |
| `one-shot call-cc 50k` | 1.40 | 12.47 | Chez 8.90x faster | `1250325000` |
| `multi-shot call/cc 2k` | 0.17 | 3.41 | Chez 19.73x faster | `6000` |
| `dynamic binding 50k` | 4.48 | 5.66 | Chez 1.26x faster | `1250025000` |
| `edit-chain assoc/dissoc 100k` | 10.57 | 69.11 | Chez 6.54x faster | `15001050000` |
| `edit-chain update/cond-> 100k` | 10.21 | 67.41 | Chez 6.60x faster | `5001300000` |

Summary (21 rows): `Blood faster=1 | <=1.5x=4 | <=3x=4 | >3x=12 | geomean Blood/Chez=3.59x`.

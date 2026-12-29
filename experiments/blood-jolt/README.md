# Blood Jolt

Experimental Blood-hosted Jolt compiler, explicit-stack Scheme-style bytecode VM, runtime, and Tier 1 ARM64/x86-64 JIT.

Build, check, test, and run from this directory with **Blood `0.0.22`**:

```sh
blood pkg fetch
blood --db ../../target/blood-jolt/store check --all-errors
blood --db ../../target/blood-jolt/store lint src/
blood --db ../../target/blood-jolt/store test --all-reaching --timeout 60
blood --db ../../target/blood-jolt/store test -k jolt_jit_ --release --timeout 60
blood --db ../../target/blood-jolt/store build jolt.cli.main --opt 3 --lto thin -o ../../target/blood-jolt/jolt
../../target/blood-jolt/jolt -e '(+ 1 (* 2 3))'
```

From the repository root, run `bb bench/blood-gate.bb quick` to check
performance against pinned Blood and Chez. The [performance gate guide](../../bench/blood-gate/README.md)
covers targeted checks, full and stress runs, and baseline review.

See [VERIFICATION.md](VERIFICATION.md) for bounded model checks and property tests, and [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) for third-party table licenses.

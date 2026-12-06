# Chez bootstrap seed

This directory holds the **bootstrap compiler** for jolt, the seed that makes
the build self-hosting:

- `prelude.ss` — the `clojure.core` prelude (all tiers + clojure.string/walk/
  template/edn/set/pprint) as Scheme `def-var!` forms.
- `image.ss` — the compiler image (`jolt.ir` + `jolt.analyzer` +
  `jolt.backend-scheme`) as Scheme `def-var!` forms.

Both are **generated** and not tracked (#2110). `make seed` mints them:
`host/chez/bootstrap.ss` loads a seed, then rebuilds the prelude + image from the
`.clj`/`.ss` sources with the on-Chez compiler (read → analyze → emit, all on
Chez), and is run again on its own output until a pass reproduces its input
byte-for-byte. A checkout with no seed starts from the pinned **stage0** seed
(`host/chez/stage0.lock`: a URL and the sha256 of each file, fetched once into
`.cache/stage0/`); one with a seed starts from it. `.stamp` records a hash of
the inputs the seed was minted from (`host/chez/seed-lib.sh` lists them), so
`make seed` re-mints only when they change. Every make target that loads the
seed runs `make seed` first.

`make selfhost` (`host/chez/selfcheck.sh`) rebuilds from stage0 and checks that
the fixpoint equals the seed here. `make remint` re-mints now. When the sources
can no longer be built from stage0, bump it with `tools/stage0-bump.sh`.

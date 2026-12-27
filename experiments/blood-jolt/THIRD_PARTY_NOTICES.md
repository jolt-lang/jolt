# Third-party notices

The Unicode and regular-expression character tables under `src/bbp/tables_*.blood` incorporate data from the following projects:

## QuickJS

- Upstream: <https://github.com/bellard/quickjs>
- License: MIT License, reproduced in [licenses/QUICKJS-LICENSE](licenses/QUICKJS-LICENSE).
- Files: `src/bbp/tables_js_identifiers.blood`, `src/bbp/tables_regexp_emoji.blood`, `src/bbp/tables_regexp_folds.blood`, and `src/bbp/tables_regexp_properties.blood`.

## Unicode Character Database (Unicode 17.0.0)

- Upstream: <https://www.unicode.org/Public/17.0.0/ucd/>
- License: Unicode License v3, reproduced in [licenses/UNICODE-LICENSE](licenses/UNICODE-LICENSE).
- Files: Unicode property, case-folding, identifier, and emoji tables in `src/bbp/tables_*.blood`.

## Embedded standard library

`src/comp/embedded_stdlib.blood` is generated from this repository's standard library via `scripts/gen_embedded_stdlib.bb` and remains covered by the repository root `LICENSE` and `NOTICE`.

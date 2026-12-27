# Jolt API Manifest and Coverage Pipeline Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Generate a canonical, deterministic EDN manifest of Jolt's public Clojure and Java API, compare Java members with JDK 21 per signature, track reasonable additions and exclusions, and publish the manifest with stable and nightly releases.

**Architecture:** A lazy Scheme inventory adapter reads the same registries and native tables used by dispatch. A Jolt-side tool adds public namespace/var metadata; a JVM Clojure tool running on JDK 21 merges target fragments, adds official signatures and coverage dispositions, and validates the final schema. The website consumes only the final manifest.

**Tech Stack:** Chez Scheme, Clojure/Jolt, JVM Clojure 1.12.5 on JDK 21, EDN, GNU Make, GitHub Actions.

**Spec:** `docs/superpowers/specs/2026-12-26-api-manifest-and-reference-design.md`

## Global Constraints

- JDK 21 is the only official API baseline; use `test/conformance/oracle-java.sh` to select it.
- Full JDK coverage is not a goal. Candidates are reasonable methods on existing core classes; library usage prioritizes later work.
- Do not interpret Scheme source in the website or add individual method names to the runtime exporter.
- Exact signature support and name/arity-only support remain distinct for every official overload.
- Internal namespaces and vars are excluded by source metadata; undocumented public vars remain visible.
- Runtime fragments come from actual release binaries on every shipped target. Platform-specific availability is preserved.
- Generation is deterministic and adds no third-party dependency beyond the project's existing Clojure/JDK tooling.

## Review Focus

- Lazy and inherited methods must appear alongside direct registrations, without synthetic names such as `abs(int)` (Task 1, Step 1).
- Two official overloads with the same name and arity must not both become exact support from one dynamic dispatch entry (Task 3, Step 1).
- An internal-heavy namespace must expose only opted-in public vars, while an undocumented public var elsewhere remains in the manifest (Task 2, Step 1).
- A platform-only member must carry its target set and a conflicting portable definition must fail instead of being picked arbitrarily (Task 5, Step 1).
- A candidate whose implementation has landed must become reviewed automatically; a missing implementation must remain a candidate (Task 4, Step 1).

---

### Task 1: Canonical Java Runtime Inventory

**Files:**
- Create: `host/chez/java/api-manifest.ss`
- Create: `test/chez/api-manifest-test.clj`
- Modify: `host/chez/rt.ss` after `java/class-extensions.ss` at lines 4996-4999
- Modify: `Makefile:122-133,187-196`

**Interfaces:**
- Consumes: `class-statics-tbl`, `class-ctors-tbl`, `host-methods-tbl`, `host-method-entries`, `jhost-tag->fqn`, `cd-default-tbl`, `jolt-string-method-arities`, `jbd-instance-tbl`, `method-sigs-tbl`, and `lazy-shims-load-all!`.
- Produces: `(jolt.host/java-api-inventory)` -> a Clojure map `{:classes [class-entry ...]}`. Each class has `:name`, `:package`, `:kind`, `:support`, `:supers`, `:constructors`, `:fields`, and `:methods`; methods have `:name`, `:static?`, `:arities`, `:signatures`, `:origin`, and `:targets`. No target argument means `:targets :all` in a single-fragment local export.

- [ ] **Step 1: Write the failing inventory gate**

In `test/chez/api-manifest-test.clj`, add helpers `(class-entry [inventory fqn])` and `(method-entry [class method-name static?])`, then assertions for these exact cases:

```clojure
;; String native dispatch
(= [1] (:arities (method-entry (class-entry inv "java.lang.String") "charAt" false)))
(= [0] (:arities (method-entry (class-entry inv "java.lang.String") "lines" false)))
;; inherited collection defaults and direct overloads
(= [1] (:arities (method-entry (class-entry inv "java.util.ArrayList") "indexOf" false)))
(= [0 1] (:arities (method-entry (class-entry inv "java.util.ArrayList") "toArray" false)))
(= [1 2] (:arities (method-entry (class-entry inv "java.util.HashMap") "remove" false)))
;; lazy host registration and native BigDecimal dispatch
(= [1 2] (:arities (method-entry (class-entry inv "java.lang.StringBuilder") "substring" false)))
(= [1] (:arities (method-entry (class-entry inv "java.math.BigDecimal") "sqrt" false)))
;; statics, constructors, and hierarchy-only types
(= [1] (:arities (method-entry (class-entry inv "java.lang.Math") "abs" true)))
(= [0 1] (-> (class-entry inv "java.util.ArrayList") :constructors first :arities))
(= :type-only (:support (class-entry inv "java.io.Serializable")))
```

Also assert that `PI` is a static field on `java.lang.Math`, every `[class name static?]` method identity is unique, and no public method name contains `(int)`, `(reflect)`, or `(d2f`.

- [ ] **Step 2: Run the gate and verify it fails**

Run: `bin/jolt run test/chez/api-manifest-test.clj`
Expected: FAIL because `jolt.host/java-api-inventory` is unresolved.

- [ ] **Step 3: Implement the lazy inventory adapter**

Create `host/chez/java/api-manifest.ss` and register `jolt.host/java-api-inventory` with `def-var!`. The function calls `lazy-shims-load-all!` before reading any table. It merges registry kinds by class and collapses overrides by `[name static?]`, unioning arities and exact signature rows. Read shared defaults and native tables as data; do not list their members in the new file.

Decode fixed procedure arity masks and the declared rows in `host-static.ss`; retain varargs explicitly instead of inventing a finite arity. Use `method-sigs-tbl` for exact parameter/return signatures when present. Mark classes with no callable constructors, fields, or methods as `:type-only`. Load the adapter with `lazy-load` after all Java shims in `host/chez/rt.ss`.

Add `apiinventory` to the Makefile dependency lists and `CI-GATES`, running `bin/jolt run test/chez/api-manifest-test.clj`.

- [ ] **Step 4: Run the inventory and existing registry gates**

Run: `make apiinventory hostregistry hostarity`
Expected: all PASS, including the lazy StringBuilder and inherited HashMap/ArrayList cases.

- [ ] **Step 5: Commit**

```bash
git add host/chez/java/api-manifest.ss host/chez/rt.ss test/chez/api-manifest-test.clj Makefile
git commit -m "Add canonical Java API inventory"
```

### Task 2: Public Clojure Namespace and Runtime Fragment Export

**Files:**
- Create: `tools/gen-runtime-api.clj`
- Create: `stdlib/jolt/host.clj`
- Create: `test/chez/api-runtime-test.clj`
- Modify: `host/chez/emit-image.ss:787` to include `jolt/host.clj` in the image stdlib list
- Modify: obvious internal namespaces under `stdlib/jolt/` to add `:jolt.api/internal true` metadata
- Modify: `Makefile` to add `apiruntime`

**Interfaces:**
- Consumes: `(jolt.host/java-api-inventory)`, `(jolt.host/source-roots)`, `(jolt.host/install-root? root)`, `jolt.reload.util/read-form`, and namespace/var metadata.
- Produces: `(gen-runtime-api/runtime-manifest target)` -> `{:schema 1 :target target :jolt {...} :namespaces [...] :classes [...]}`; `(gen-runtime-api/public-var? ns-meta var)` -> boolean; CLI `<target> <output-edn>` writes that map.

- [ ] **Step 1: Write failing public-boundary and metadata tests**

In `test/chez/api-runtime-test.clj`, test these exact policies and representative output:

```clojure
(is (gen-runtime-api/public-var? {} (with-meta 'join {:doc "doc"})))
(is (not (gen-runtime-api/public-var? {} (with-meta 'hidden {:private true}))))
(is (not (gen-runtime-api/public-var? {} (with-meta '__register-class! {}))))
(is (not (gen-runtime-api/public-var? {:jolt.api/internal true} (with-meta 'join {}))))
(is (gen-runtime-api/public-var? {:jolt.api/var-policy :opt-in}
                                 (with-meta 'extend-class! {:jolt.api/public true})))
(is (not (gen-runtime-api/public-var? {:jolt.api/var-policy :opt-in}
                                      (with-meta 'scheme-eval-string {}))))
(is (gen-runtime-api/public-var? {} (with-meta 'undocumented {})))
```

After calling `(runtime-manifest "test-target")`, assert that `clojure.string/join` has arglists, a docstring, and file/line source; `jolt.host/extend-class!` is present; `jolt.host/scheme-eval-string` and `jolt.native.ast` are absent; repeated calls return equal maps.

- [ ] **Step 2: Run the tests and verify they fail**

Run: `bin/jolt run test/chez/api-runtime-test.clj`
Expected: FAIL because `gen-runtime-api` does not exist.

- [ ] **Step 3: Implement public metadata and fragment generation**

Create `stdlib/jolt/host.clj` with `{:jolt.api/var-policy :opt-in}` namespace metadata. At the existing host vars, attach `:jolt.api/public true` to the documented host seams: `add-shutdown-hook`, `all-classes`, `block-sigint`, `build-id`, `call-on-main-thread`, `call-on-main-thread-async`, `class-names`, `extend-class!`, `jolt-class-for`, `park-until-interrupt`, `ref-get`, `ref-put!`, `register-class-supers!`, `register-enum!`, `run-main-pump`, `stop-main-pump`, `table?`, and `tagged-table`. Leave `java-api-inventory` internal.

Mark these initial internal namespaces with `:jolt.api/internal true`: `jolt.io-poller`, `jolt.line-editor`, `jolt.mvn-http`, `jolt.socket.native`, `jolt.winsock`, `jolt.time.impl`, `jolt.reload.util`, `jolt.reload.parse`, `jolt.reload.keep`, `jolt.native.ast`, `jolt.native.emit`, `jolt.native.layout`, `jolt.native.memory`, `jolt.native.range`, `jolt.native.rt`, and `jolt.native.stack`. Other shipped namespaces remain public by default and can be curated later by the same metadata rule.

In `tools/gen-runtime-api.clj`, discover namespace declarations from install source roots, preferring `.jolt` over `.clj` over `.cljc` as the loader does. Require public namespaces before reading `ns-publics`; do not scan compiler source roots. Emit vars sorted by namespace and name, preserving `:doc`, `:arglists`, `:macro`, `:dynamic`, `:file`, and `:line`. Include `jolt.host/build-id` and the runtime version/revision in `:jolt`.

Add `apiruntime` to the Makefile to run `bin/jolt run test/chez/api-runtime-test.clj`.

- [ ] **Step 4: Verify the fragment and image load**

Run: `make apiruntime apiinventory && bin/jolt run tools/gen-runtime-api.clj local target/api/runtime.edn`
Expected: tests PASS and the EDN contains `:schema 1`, `:target "local"`, sorted namespaces, and Java classes.

Run: `make remint && make apiruntime`
Expected: the image containing `jolt/host.clj` loads and the same tests PASS.

- [ ] **Step 5: Commit**

```bash
git add tools/gen-runtime-api.clj stdlib/jolt/host.clj host/chez/emit-image.ss stdlib/jolt test/chez/api-runtime-test.clj Makefile
git commit -m "Export public Jolt API metadata"
```

### Task 3: JDK 21 Enrichment and Schema Validation

**Files:**
- Create: `tools/api_manifest.clj`
- Create: `tools/enrich_api_manifest.clj`
- Create: `test/tools/api_manifest_test.clj`
- Create: `tools/test-api-manifest.sh`
- Create: `tools/gen-api-manifest.sh`

**Interfaces:**
- Consumes: the Task 2 runtime fragment and JDK 21 `jrt:/`/public reflection.
- Produces: `(api-manifest/jdk-api class-name)` -> official public constructors, fields, and method signatures; `(api-manifest/enrich-fragments fragments policy)` -> final manifest; `(api-manifest/validate-manifest! manifest)` -> the manifest or throws `ex-info`; CLI `<output.edn> <fragment.edn> ...` writes the final manifest.

- [ ] **Step 1: Write failing signature and validation tests**

Use small fake fragments in `test/tools/api_manifest_test.clj` to pin:

- A dynamic `ArrayList.remove` arity-1 entry yields `:support :arity` for both JDK overloads `remove(int)` and `remove(Object)`.
- Adding exact `["int"]` signature data changes only `remove(int)` to `:support :signature`; `remove(Object)` stays `:arity`.
- `HashMap.remove` arities `[1 2]` produce support for both official signatures, with exact/arity determined by available signature rows.
- `String` native methods are matched against official JDK 21 methods; synthetic `abs(int)` is rejected.
- Duplicate class identities, negative arities, unknown origins, and an exact signature absent from JDK 21 throw `ex-info` with `:class` and `:name` in `ex-data`.
- Two enrichment runs over identical inputs return equal manifests.

- [ ] **Step 2: Run the JVM tests and verify they fail**

Run: `tools/test-api-manifest.sh`
Expected: FAIL because `api-manifest` is not defined.

- [ ] **Step 3: Implement official signature extraction, joining, and validation**

Use `ModuleFinder/ofSystem` and the `jrt:/` filesystem as `tools/gen-jdk-interfaces.clj` does. Restrict official entries to public, exported `java.*` classes. Render parameter and return types with JVM `Class.getTypeName`, preserving array spellings.

Join each official signature independently. Registry signature rows can promote one overload to `:signature`; dynamic name/arity evidence leaves every other same-arity overload at `:arity`. Never infer exact support from arity alone. Keep Jolt extensions in a separate `:extensions` collection rather than reporting them as official signatures.

`validate-manifest!` checks schema 1, required version/revision/JDK fields, unique class and namespace identities, unique `[kind name static? params]` member identities, allowed support/review/origin values, non-negative arities, and absence of synthetic overload names.

`tools/test-api-manifest.sh` selects JDK 21 through `test/conformance/oracle-java.sh` and Clojure 1.12.5 through `test/conformance/profile.edn`. `tools/gen-api-manifest.sh <jolt> <target> <output>` provides the local single-target pipeline using the same two tools. Mark both shell scripts executable. Include each official class's `:module` in the enriched output so the website can construct its JDK 21 URL.

- [ ] **Step 4: Run unit and end-to-end validation**

Run: `tools/test-api-manifest.sh && tools/gen-api-manifest.sh bin/jolt local target/api/jolt-api.edn`
Expected: JVM tests PASS and the real manifest validates with `:jdk-baseline 21`.

Run: `tools/gen-api-manifest.sh bin/jolt local target/api/jolt-api-2.edn && cmp target/api/jolt-api.edn target/api/jolt-api-2.edn`
Expected: byte-identical output.

- [ ] **Step 5: Commit**

```bash
git add tools/api_manifest.clj tools/enrich_api_manifest.clj test/tools/api_manifest_test.clj tools/test-api-manifest.sh tools/gen-api-manifest.sh
git commit -m "Enrich Jolt API manifest with JDK signatures"
```

### Task 4: Reviewed Coverage Policy and Initial Candidate Report

**Files:**
- Create: `tools/api-coverage-policy.edn`
- Modify: `tools/api_manifest.clj`
- Modify: `test/tools/api_manifest_test.clj`

**Interfaces:**
- Consumes: policy entries keyed `[class kind method params]`, with `:review`, `:reason`, and optional `:evidence`.
- Produces: final `:coverage` rows containing `:support` (`:signature`, `:arity`, or `:missing`) and `:review` (`:reviewed`, `:candidate`, `:excluded`, or `:unreviewed`), plus target availability.

- [ ] **Step 1: Add failing coverage disposition tests**

Pin these cases:

- An unmentioned official signature defaults to `:support :missing` and `:review :unreviewed`.
- A candidate with no implementation remains `:candidate`.
- A candidate whose runtime support becomes `:signature` or `:arity` is normalized to `:reviewed` while retaining its original rationale/evidence.
- An excluded method remains `:excluded` with its reason, even if another overload of the same name has arity support.
- Exact support and arity-only support are counted separately; no whole-JDK percentage is emitted.

- [ ] **Step 2: Run the tests and verify they fail**

Run: `tools/test-api-manifest.sh`
Expected: FAIL because coverage policy is not loaded or normalized.

- [ ] **Step 3: Implement policy merging and seed the reviewed candidates**

Default absent policy to `:unreviewed`; normalize implemented candidates to `:reviewed`. Keep policy data limited to rationale, exclusions, and evidence—never a second implemented-method list.

Seed entries for the design's initial candidates: `ArrayList.clone`, `ArrayList.toArray(IntFunction)`, Optional's `map`, `filter`, `flatMap`, `ifPresentOrElse`, `or`, both `orElseThrow` overloads, and `stream`; String's `transform`, `indent`, `stripIndent`, and `translateEscapes`; and `StringBuilder.repeat`. Use official JDK 21 parameter types in the keys. Leave other methods unreviewed until their semantic review.

- [ ] **Step 4: Verify policy and real output**

Run: `tools/test-api-manifest.sh && tools/gen-api-manifest.sh bin/jolt local target/api/jolt-api.edn`
Expected: tests PASS; the real report contains the candidates and exact/arity support distinctions.

- [ ] **Step 5: Commit**

```bash
git add tools/api-coverage-policy.edn tools/api_manifest.clj test/tools/api_manifest_test.clj
git commit -m "Add reviewed Java API coverage policy"
```

### Task 5: Merge Release-Target Runtime Fragments

**Files:**
- Modify: `tools/api_manifest.clj`
- Modify: `tools/enrich_api_manifest.clj`
- Modify: `test/tools/api_manifest_test.clj`

**Interfaces:**
- Consumes: two or more Task 2 fragments with distinct `:target` values.
- Produces: `(api-manifest/merge-runtime-fragments fragments)` -> one fragment with sorted `:targets` and per-entry target sets; conflicting namespace/var definitions throw `ex-info`.

- [ ] **Step 1: Add failing merge tests**

Use Linux/macOS/Windows fixtures to assert:

- A shared member with identical definitions has `:targets :all`.
- A Linux-only member appears with `#{ "x86_64-linux" }` and is absent from a simulated macOS-only view.
- Target-specific arities and exact signatures union deterministically.
- Two targets reporting different docstrings or arglists for one var throw with namespace/var identity in `ex-data`.
- Reversing fragment input order produces byte-identical final EDN.

- [ ] **Step 2: Run the tests and verify they fail**

Run: `tools/test-api-manifest.sh`
Expected: FAIL because multi-fragment merge is not implemented.

- [ ] **Step 3: Implement deterministic target merging**

Canonicalize each fragment before merging, attaching its target to each class/member/constructor/field. Union method arities and signature rows, and collapse class support to `:callable` when any target provides callable support. Set `:targets :all` only when the entry is identical and present on every fragment. Sort target names, classes, namespaces, and members before enrichment. Reject conflicting var metadata instead of selecting the first fragment.

- [ ] **Step 4: Run the full JVM suite**

Run: `tools/test-api-manifest.sh`
Expected: all signature, policy, merge, validation, and determinism tests PASS.

- [ ] **Step 5: Commit**

```bash
git add tools/api_manifest.clj tools/enrich_api_manifest.clj test/tools/api_manifest_test.clj
git commit -m "Merge API inventories across release targets"
```

### Task 6: Make Targets and Release Publication

**Files:**
- Modify: `Makefile` dependency lists, `CI-GATES`, and recipes
- Modify: `.github/workflows/release.yml` build matrix at lines 574-640 and publish jobs at lines 997-1069

**Interfaces:**
- Consumes: `tools/gen-runtime-api.clj`, `tools/enrich_api_manifest.clj`, and the release matrix's actual binaries.
- Produces: `make apidocs`, `make apidocscheck`, per-target `api-runtime-<target>` workflow artifacts, and one `jolt-api.edn` stable/nightly release asset.

- [ ] **Step 1: Add failing Make and workflow checks**

Run: `make -n apidocs apidocscheck`
Expected: FAIL because the targets do not exist.

Inspect `.github/workflows/release.yml` and confirm there is currently no `jolt-api.edn` artifact or `api-runtime-*` fragment.

- [ ] **Step 2: Implement local gates**

Add `apidocs` to generate `target/api/jolt-api.edn` with `tools/gen-api-manifest.sh bin/jolt local ...`. Add `apidocscheck` to generate two files and compare them byte-for-byte, also running `apiinventory`, `apiruntime`, and `tools/test-api-manifest.sh`. Add both to the appropriate dependency lists and `CI-GATES`. Do not create an unignored file under `target/`.

- [ ] **Step 3: Implement release fragment and manifest jobs**

On every release build-matrix row, run the runtime exporter against that row's binary (`target/release/jolt` or `jolt.exe`) using the same `JOLT_RUN_PREFIX` as the existing runtime smoke checks, then upload `target/api/runtime.edn` as `api-runtime-${{ matrix.target }}`.

Add an `api-manifest` job needing `meta` and `build`, running on Ubuntu with JDK 21 and the existing Clojure setup. Download all fragments, run the enrichment CLI to `dist/jolt-api.edn`, and validate it again. Check out `jolt-lang/jolt-lang.github.io` into `site/` and run `lein run check-api "$GITHUB_WORKSPACE/dist/jolt-api.edn"` from that directory so the consumer validates the merged file before publication. For stable releases, attach it to the existing draft. For nightly, upload `nightly-api-manifest` so the existing `nightly-*` download carries it into `publish-nightly`; dry runs upload only a workflow artifact. Add `api-manifest` to both final publish jobs' `needs` lists.

Do not run a release or edit an existing release during implementation. The first public stable manifest will ship with the first release containing this workflow.

- [ ] **Step 4: Verify local and workflow behavior**

Run: `make apidocs apidocscheck`
Expected: both PASS and produce byte-identical valid manifests.

Run: `git diff --check && git status --short`
Expected: no whitespace errors; no generated API files or logs are untracked outside ignored output directories.

Run: `make ci`
Expected: complete PASS and gate receipt. If the environment lacks a required external suite, report the exact skipped gate separately rather than treating it as a pass.

- [ ] **Step 5: Commit**

```bash
git add Makefile .github/workflows/release.yml tools test/chez/api-manifest-test.clj test/chez/api-runtime-test.clj test/tools/api_manifest_test.clj host/chez stdlib/jolt
git commit -m "Publish generated Jolt API manifest"
```

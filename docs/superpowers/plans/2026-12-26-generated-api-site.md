# Generated Jolt API Website Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Refactor `jolt-lang.github.io` to add a separate, generated API reference grouped by Clojure namespace and Java package/class, with coverage status, search, source links, machine-readable output, and stable-release updates.

**Architecture:** The JVM Clojure site validates the Jolt-owned EDN manifest independently, then renders page triples through a dedicated Hiccup renderer and one Selmer layout. Existing narrative docs keep their URLs and build path; API search, `llms`, and raw EDN output derive from the same loaded manifest.

**Tech Stack:** Clojure 1.11.1, Selmer, Hiccup, markdown-clj, EDN, Leiningen, Lunr, GitHub Actions, JDK 21.

**Spec:** `/Users/yogthos/src/jolt-lang/jolt/docs/superpowers/specs/2026-12-26-api-manifest-and-reference-design.md`

## Global Constraints

- Repository root for every relative path in this plan: `/Users/yogthos/src/jolt-lang/jolt-lang.github.io`.
- Consume the schema produced by `2026-12-26-jolt-api-manifest.md`; do not parse Jolt source in this repository.
- Preserve `/docs/api/*.html` guides and existing documentation tests.
- Exact and arity-only support render differently; no same-arity overload is presented as exactly implemented without `:support :signature`.
- Public output describes the latest stable release and displays its version and full revision.
- Tests use fixtures only. Deployment fails on an unavailable or invalid manifest instead of publishing an empty reference.
- Do not edit or close issue #90 or publish a release from the implementation session without explicit approval.

## Review Focus

- Overloads with identical names and arities need unique anchors and honest exact/arity labels (Task 3, Step 1).
- Nil docstrings, Markdown, and special characters in names must produce valid escaped HTML and deterministic routes (Tasks 2 and 3, Step 1).
- A duplicate route or malformed coverage row must abort generation before `docs/` is replaced (Task 1, Steps 1 and 3).
- Platform-specific members must show availability without making portable entries noisy (Task 3, Step 1).
- Search, `llms-full.txt`, and the raw manifest must describe the same release and page URLs as the rendered site (Task 4, Steps 1 and 3).

---

### Task 1: Manifest Reader, Schema Validation, and Fixtures

**Files:**
- Create: `src/site/api.clj`
- Create: `test/site/api_test.clj`
- Create: `test/fixtures/jolt-api.edn`

**Interfaces:**
- Consumes: a local path, URL, `java.io.Reader`, or manifest map.
- Produces: `(site.api/load-manifest source)` -> validated manifest map; `(site.api/validate-manifest! manifest)` -> the manifest or throws `ex-info`; `(site.api/index-manifest manifest)` -> `{:namespaces-by-name ... :classes-by-name ... :packages ... :coverage-by-class ...}`; `site.api/latest-stable-url` = `"https://github.com/jolt-lang/jolt/releases/latest/download/jolt-api.edn"`.

- [ ] **Step 1: Write failing validation tests**

Create a small fixture containing schema 1, version `v0.0.0-test`, full revision `0123456789abcdef0123456789abcdef01234567`, JDK baseline 21, `clojure.string/join`, `java.lang.String`, `java.util.ArrayList`, and representative exact/arity/candidate/excluded/platform rows.

In `test/site/api_test.clj`, assert:

```clojure
(is (= "clojure.string" (get-in manifest [:namespaces 0 :name])))
(is (= "java.lang" (get-in manifest [:classes 0 :package])))
(is (thrown-with-msg? clojure.lang.ExceptionInfo #"duplicate"
                      (api/validate-manifest! duplicate-class-fixture)))
(is (thrown-with-msg? clojure.lang.ExceptionInfo #"duplicate route"
                      (api/validate-manifest! duplicate-namespace-fixture)))
(is (thrown-with-msg? clojure.lang.ExceptionInfo #"schema"
                      (api/validate-manifest! (assoc manifest :schema 999))))
(is (thrown-with-msg? clojure.lang.ExceptionInfo #"revision"
                      (api/validate-manifest! (assoc-in manifest [:jolt :revision] "short"))))
```

Also test unknown support/review values, negative arities, duplicate `[namespace var]` and `[class kind name static? params]` identities, and a candidate without its required reason.

- [ ] **Step 2: Run the tests and verify they fail**

Run: `lein test site.api-test`
Expected: FAIL because `site.api` does not exist.

- [ ] **Step 3: Implement loading, validation, and indexing**

Read EDN with `clojure.edn/read`, never `read-string` on an unbounded string. `load-manifest` accepts an already decoded map for tests and uses `clojure.java.io/reader` for paths/URLs/readers. `validate-manifest!` checks the schema and identities before any output directory is changed. Require a 40-character hexadecimal revision and JDK baseline 21. Add path/line information to `ex-data` for every failure.

`index-manifest` returns sorted package and namespace indexes and coverage grouped by class without changing the source map.

- [ ] **Step 4: Run validation and existing tests**

Run: `lein test site.api-test && lein test`
Expected: all PASS; existing docs behavior is untouched.

- [ ] **Step 5: Commit**

```bash
git add src/site/api.clj test/site/api_test.clj test/fixtures/jolt-api.edn
git commit -m "Validate Jolt API manifests"
```

### Task 2: API Layout and Clojure Namespace Pages

**Files:**
- Create: `src/site/api_render.clj`
- Create: `resources/templates/api.html`
- Create: `test/site/api_render_test.clj`
- Modify: `resources/static/css/screen.css`
- Modify: `resources/templates/base.html:23-26`
- Modify: `src/site/core.clj` to render the initial API page triples locally

**Interfaces:**
- Consumes: `(site.api/index-manifest manifest)` and validated namespace entries.
- Produces: `(site.api.render/pages manifest)` -> page triples in the existing `[url template params]` form; `(site.api.render/namespace-content ns-entry)` -> Hiccup; routes `/api/`, `/api/clojure/`, and `/api/clojure/<namespace>.html`.

- [ ] **Step 1: Write failing route and namespace-rendering tests**

Assert that the fixture produces exactly the landing/index/detail routes and that `clojure.string/join` shows its arglists, docstring, macro/dynamic markers when present, and a source URL of:

```text
https://github.com/jolt-lang/jolt/blob/0123456789abcdef0123456789abcdef01234567/stdlib/clojure/string.clj#L100
```

Also assert that an undocumented public var renders `No docstring provided`, a name containing `<`, `>`, `&`, or `'` is escaped in HTML, namespaces are sorted, and repeated generation yields identical page triples.

- [ ] **Step 2: Run the renderer tests and verify they fail**

Run: `lein test site.api-render-test`
Expected: FAIL because `site.api.render` and `api.html` do not exist.

- [ ] **Step 3: Implement the shared layout and namespace renderer**

Use Hiccup for detail content and one Selmer `api.html` layout for release metadata, sidebar navigation, title, and safe rendered content. Reuse the existing `docs-layout`, collapsible `docs-menu`, and `docs.js` behavior; add `nav="api"` and an API link to `base.html`. Add only focused API styles for release metadata, var summaries, arglists, source links, and mobile wrapping.

`(pages manifest)` initially emits `/api/`, `/api/clojure/`, and namespace detail pages. Render docstrings with the site's existing Markdown support; plain names and signatures go through Hiccup escaping. Keep all output deterministic and do not fetch sources during rendering.

- [ ] **Step 4: Verify rendered files and existing templates**

Run: `lein test site.api-render-test && lein test site.templates-test`
Expected: all PASS, including the current navbar/sidebar tests.

Run: `JOLT_API_MANIFEST=test/fixtures/jolt-api.edn lein run build` after wiring only the local `generate!` invocation needed for this task.
Expected: `docs/api/index.html`, `docs/api/clojure/index.html`, and `docs/api/clojure/clojure.string.html` exist and contain the fixture release.

- [ ] **Step 5: Commit**

```bash
git add src/site/api_render.clj resources/templates/api.html resources/templates/base.html resources/static/css/screen.css test/site/api_render_test.clj src/site/core.clj
git commit -m "Generate Clojure namespace API pages"
```

### Task 3: Java Class and Coverage Pages

**Files:**
- Modify: `src/site/api_render.clj`
- Modify: `resources/static/css/screen.css`
- Modify: `test/site/api_render_test.clj`
- Modify: `test/fixtures/jolt-api.edn`

**Interfaces:**
- Consumes: validated class and coverage entries from Task 1.
- Produces: routes `/api/java/`, `/api/java/<package>/<Class>.html`, and `/api/java/coverage.html`; `(site.api.render/class-content class-entry coverage)` and `(site.api.render/coverage-content manifest)` -> Hiccup.

- [ ] **Step 1: Add failing Java rendering tests**

Pin these exact behaviors:

- `java.util.ArrayList` groups constructors, fields, static methods, and instance methods and links to `https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/util/ArrayList.html`.
- `remove(int)` with `:support :signature` renders `exact signature`; `remove(Object)` with `:support :arity` renders `arity-level support`, with distinct anchors including a stable signature hash/slug.
- A hierarchy-only class renders `type model only` and no claim that its JDK methods work.
- A Linux-only member shows `x86_64-linux`; a member with `:targets :all` has no platform badge.
- Candidate, excluded, and unreviewed rows are separate on `coverage.html`; no whole-JDK percentage appears.
- Two same-name/same-arity overloads produce different anchors and repeated generation produces no duplicate IDs.

- [ ] **Step 2: Run the tests and verify they fail**

Run: `lein test site.api-render-test`
Expected: FAIL on missing Java routes/content.

- [ ] **Step 3: Implement class and coverage rendering**

Extend `(pages manifest)` with package indexes, class pages, and coverage. Group methods by static/instance and then by name; show exact parameter/return types only for exact support. For arity-level entries show the supported arities and link to the official overload details. Use a short deterministic SHA-256 prefix of the full signature for anchors when names/arities collide.

Use `:type-only`, `:candidate`, `:excluded`, `:unreviewed`, `:signature`, and `:arity` labels directly from the schema. Display targets only when not `:all`. Build JDK URLs from module/package/class data when available; default `java.*` classes to the documented `java.base` mapping only where that is the actual module.

- [ ] **Step 4: Verify Java pages and all site tests**

Run: `lein test && JOLT_API_MANIFEST=test/fixtures/jolt-api.edn lein run build`
Expected: all tests PASS; ArrayList, String, type-only, and coverage pages exist with unique anchors and correct labels.

- [ ] **Step 5: Commit**

```bash
git add src/site/api_render.clj resources/static/css/screen.css test/site/api_render_test.clj test/fixtures/jolt-api.edn
git commit -m "Generate Java class and coverage pages"
```

### Task 4: Search, Raw EDN, `llms`, and Full Build Integration

**Files:**
- Modify: `src/site/core.clj:53-69`
- Modify: `src/site/search.clj`
- Modify: `src/site/llms.clj:26-51`
- Modify: `src/site/api.clj`
- Modify: `src/site/api_render.clj`
- Modify: `resources/static/llms.txt`
- Modify: `test/site/search_test.clj`
- Modify: `test/site/llms_test.clj`
- Modify: `test/site/api_render_test.clj`

**Interfaces:**
- Consumes: `(site.api.render/pages manifest)` and the validated manifest.
- Produces: `(site.search/page-sections title url html)` -> search maps; `(site.search/build-documents docs extra-documents)` -> deterministic JSON; `(site.llms/full-document docpages extra-pages)` -> Markdown; `(site.api/write-manifest! manifest destination)` -> raw `/api/jolt-api.edn`; `(site.api.render/llms-pages manifest)` -> `{:url :title :content}` entries; `lein run check-api <manifest>` -> validates and prints namespace/class counts without generating the site.

- [ ] **Step 1: Add failing integration tests**

Assert that one namespace and one class produce search entries pointing to their `/api/...` URLs and anchors, `llms-full.txt` uses those same URLs and release metadata, and `/api/jolt-api.edn` round-trips to the input manifest. Verify the API landing page and raw manifest are linked from `resources/static/llms.txt` and all generated outputs report `v0.0.0-test` and the same revision.

Keep every existing `doc-sections`, `build-documents`, and `llms` test passing through compatibility arities.

- [ ] **Step 2: Run integration tests and verify they fail**

Run: `lein test site.search-test site.llms-test site.api-render-test`
Expected: FAIL because API pages are not included in these outputs.

- [ ] **Step 3: Integrate all output paths in `generate!`**

Load and validate the manifest once before deleting `docs/`. Generate narrative pages and API page triples together. Pass API search maps as the second argument to `build-documents`; make the old one-argument behavior delegate with an empty collection. Append API `llms-pages` through a new second arity of `full-document`, and make `render-full` prefer an entry's explicit `:url` over its narrative `doc-id`. Write the validated manifest to `/api/jolt-api.edn` using deterministic pretty-printed EDN. Add the `check-api` CLI branch, which loads and validates its argument and prints namespace/class counts without touching `docs/`.

Make `search/page-sections` the URL-generic implementation and `doc-sections` a compatibility wrapper. Preserve deterministic sorting by URL across narrative and API records.

- [ ] **Step 4: Run the complete build twice and compare**

Run: `lein test && JOLT_API_MANIFEST=test/fixtures/jolt-api.edn lein run build`
Expected: all tests PASS and every API output exists.

Copy `docs/api` to a temporary directory, rerun the same build, and compare recursively.
Expected: byte-identical generated API files, search JSON, raw EDN, and `llms-full.txt`.

- [ ] **Step 5: Commit**

```bash
git add src/site resources/static/llms.txt test/site
git commit -m "Integrate generated API reference into site outputs"
```

### Task 5: Browser Acceptance and Stable-Release Deployment

**Files:**
- Modify: `.github/workflows/deploy.yml`
- Modify: `README.md`
- Modify: `test/site/api_test.clj` for any URL/configuration behavior added here

**Interfaces:**
- Consumes: `JOLT_API_MANIFEST` as a local path or URL; default `site.api/latest-stable-url`.
- Produces: daily and push-triggered deployment of the latest stable API reference after the first capable stable Jolt release publishes `jolt-api.edn`.

- [ ] **Step 1: Run local end-to-end acceptance**

Run: `JOLT_API_MANIFEST=/Users/yogthos/src/jolt-lang/jolt/target/api/jolt-api.edn lein run 8080` in the background.
Expected: the server starts with a real generated manifest.

In the browser, verify `/api/`, `/api/clojure/clojure.core.html`, `/api/java/java.util/ArrayList.html`, and `/api/java/coverage.html` at desktop and mobile widths. Check navigation, collapsible sidebar, long signatures, source links, one JDK 21 link, raw EDN download, and search for `join` and `ArrayList`.

Run: `curl -fsI https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/util/ArrayList.html`
Expected: HTTP success.

- [ ] **Step 2: Add deployment configuration and documentation**

Add a daily schedule and keep push/`workflow_dispatch` triggers. Download the manifest with `curl -fL` to `target/jolt-api.edn`, set `JOLT_API_MANIFEST` to that file, then run the existing build. Validate before deploying. Document local generation with a path/URL and the release-gating rule in `README.md`.

Keep this workflow change on the release-gated branch and merge/enable it only when the first stable release containing the manifest exists. Preview against a local or nightly manifest until then; a 404 must fail the job rather than commit stale pages.

- [ ] **Step 3: Verify workflow-safe build and final repository state**

Run: `lein test && JOLT_API_MANIFEST=/Users/yogthos/src/jolt-lang/jolt/target/api/jolt-api.edn lein run build`
Expected: all PASS with the real manifest.

Run: `git diff --check && git status --short`
Expected: no whitespace errors; generated logs, temporary servers, and unrelated `target/` files are not staged. Existing `docs/` output changes correspond to the generated site only.

- [ ] **Step 4: Commit and record the release gate**

```bash
git add .github/workflows/deploy.yml README.md src test resources
git commit -m "Publish stable Jolt API reference"
```

After the first capable stable release, run the deployment workflow and verify the public URLs in Step 1. Only then report issue #90 as ready to close; leave the actual issue update to the user or request approval first.

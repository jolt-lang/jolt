# Jolt API manifest, Java coverage review, and generated API reference

## Intent

Make Jolt's supported Clojure and Java API visible and keep the documentation
correct as the runtime changes. Use the same canonical inventory to review the
Java compatibility surface and plan reasonable additions to classes Jolt already
supports.

The work spans two repositories:

- `/Users/yogthos/src/jolt-lang/jolt`: runtime inventory, JDK 21 comparison,
  coverage policy, conformance tests, and manifest publication.
- `/Users/yogthos/src/jolt-lang/jolt-lang.github.io`: generated public API pages,
  search, machine-readable documentation, and deployment. This addresses
  jolt-lang/jolt-lang.github.io#90.

## Decisions and scope

- JDK 21 is the reference version, matching `test/conformance/profile.edn`.
- Full JDK coverage is not a goal. Clojure library compatibility remains the
  primary reason for the compatibility layer, and libraries can provide their
  own shims.
- Reasonable missing methods on classes already in core are candidates even
  when no library currently fails. Library evidence sets priority; consistency
  across related classes, inherited defaults, and overloads shapes each batch.
- New classes are outside the initial coverage program. A class may be added
  later when a concrete library or application need justifies it.
- The public reference describes the latest stable Jolt release. It displays
  the Jolt version and exact source revision. The release publishes the manifest
  as an asset; nightly publishes the same artifact for development use.
- Jolt owns the canonical manifest. The website renders it and does not parse
  Scheme or reinterpret host dispatch.
- Existing narrative guides under `/docs/api/` remain. The generated reference
  is a separate `/api/` section linked from the top-level navigation.
- The initial manifest covers namespaces and classes shipped in core Jolt.
  Separately distributed first-party and community libraries keep their own
  documentation.

## Goals

1. Enumerate callable Java constructors, fields, static methods, instance
   methods, inherited defaults, and native-dispatch methods accurately,
   including lazy shims.
2. Enumerate public Clojure namespaces and vars with docstrings, arglists,
   macro/dynamic metadata, and source locations.
3. Distinguish exact overload knowledge from name/arity-only knowledge so the
   reference never turns a dynamically dispatched arity into a claim that every
   JDK overload is supported.
4. Compare supported classes with the official JDK 21 API and maintain a
   reviewed backlog of reasonable additions and explicit exclusions.
5. Generate a JDK-style API index: Clojure APIs grouped by namespace and Java
   APIs grouped by package and class, with detail pages, search, source links,
   and official JDK links.
6. Publish a deterministic, versioned, machine-readable manifest with each
   release and regenerate the website without manual method lists.

## Non-goals and anti-goals

- No percentage target for implementing the JDK, and no attempt to add every
  missing method.
- No second static interpreter of Jolt's Scheme registrations in the website.
- No use of JVM reflection as Jolt's runtime implementation; reflection is only
  a build-time source of official JDK signatures.
- No automatic implementation of methods from JDK metadata. Every addition gets
  a semantic review and JVM-certified tests.
- No documentation of compiler internals merely because they are interned.
- No duplicated hand-maintained lists of implemented methods in Markdown.
- No class-count or method-count claim based on `jolt.host/class-names` alone:
  it includes hierarchy-only names and names without callable members.

## Approaches considered

### Chosen: Jolt-owned canonical manifest

Add a runtime export that merges the registries and native dispatch inventories.
Enrich it offline with official JDK 21 signatures and coverage policy. Publish
the result with Jolt and render it in the website.

This follows the actual dispatch model, including lazy shims, shared defaults,
and native values. It also gives runtime reflection and documentation a path to
share the same inventory later.

### Rejected: website-owned source extraction

Parse Jolt's Clojure and Scheme sources during the site build. This avoids
runtime changes initially, but must duplicate lazy loading, inheritance,
registration merging, and native dispatch rules. Current reflection already
demonstrates that looking at only one registry produces false gaps.

### Rejected: current reflection output as the manifest

`Class.getMethods` is useful to callers but is not a complete inventory today.
For example, working `String` instance methods and `ArrayList.indexOf` are
omitted, while `HashMap.remove(key, value)` works despite only the one-argument
overload appearing through the reflective member view. Synthetic dispatch names
such as `abs(int)` and `abs(reflect)` are implementation details, not public API
names.

### Versioning alternative

Tracking `main` would match the continuously deployed prose documentation, but
would describe APIs users cannot necessarily install. The selected stable
release manifest has a clear version and revision. Nightly uses the same
machinery for development verification.

## Canonical manifest

Use EDN with an explicit `:schema` version. Both Jolt and the website already
have EDN readers, so no new library is needed. The manifest contains data only,
not HTML.

Illustrative shape, not a promise that every optional key is present:

```clojure
{:schema 1
 :jolt {:version "v0.8.37"
        :revision "<full-sha>"
        :jdk-baseline 21}
 :namespaces
 [{:name "clojure.string"
   :doc "..."
   :source {:file "stdlib/clojure/string.clj" :line 1}
   :vars [{:name "join"
           :arglists [[separator coll]]
           :doc "..."
           :macro false
           :dynamic false
           :source {:file "stdlib/clojure/string.clj" :line 100}}]}]
 :classes
 [{:name "java.util.ArrayList"
   :package "java.util"
   :kind :class
   :support :callable                 ; or :type-only
   :supers ["java.util.AbstractList"]
   :constructors [{:arities [0 1] :precision :arity}]
   :fields []
   :methods [{:name "remove"
              :static? false
              :arities [1 2]
              :precision :arity       ; or :signature
              :signatures []          ; exact supported signatures, when known
              :targets :all            ; or the release targets providing it
              :origin :shared-default}] ; :registry, :native, :inherited, ...
   ]}]
 :coverage
 [{:class "java.util.ArrayList"
   :kind :method
   :name "clone"
   :params []
   :support :missing                  ; :signature, :arity, or :missing
   :review :candidate                 ; :reviewed, :candidate, :excluded, :unreviewed
   :reason "..."
   :evidence []}]
 :targets ["x86_64-linux" "aarch64-macos" "x86_64-windows"]}
```

### Precision and coverage identity rules

- Coverage is joined per official JDK signature, including parameter types, not
  merely per name and arity.
- `:signature` support means parameter and return types are recorded and matched
  to that JDK signature. The site can display the exact signature as supported.
- `:arity` support means an implementation exists for the name and argument
  count, but this particular overload is not proven. The site displays the name
  and supported arities and links to the JDK overload details; it does not mark
  the overload as exactly implemented.
- Support and review are orthogonal manifest fields. `:support` is
  `:signature`, `:arity`, or `:missing`; `:review` is `:reviewed`, `:candidate`,
  `:excluded`, or `:unreviewed`. An arity-covered overload can therefore have a
  reviewed disposition without being counted as exact coverage.
- Review completion counts explicit dispositions. Exact and arity-only support
  are reported separately. Neither is presented as whole-JDK coverage.
- Synthetic overload entries are folded into their real member or omitted from
  public output. They remain available to the compiler internally.
- Jolt-specific extension members are allowed, marked as extensions, and are not
  treated as JDK signature mismatches.
- An implemented method with a recorded behavioral difference links to the
  relevant entry in `known-divergences.edn`.

### Java inventory sources

The exporter forces all built-in lazy shims to load before taking the inventory.
It merges:

- constructor and static-member registries, including static fields;
- host-method tables and their tag-to-class mapping;
- inherited host methods and the class graph;
- shared collection and functional-interface defaults, using the same default
  tables that dispatch reads;
- native-dispatch tables such as String's arity table and BigDecimal's member
  table;
- registered signature data where it provides exact parameter and return types.

Introduce small inventory adapters at the dispatch ownership boundaries rather
than teaching the exporter individual method names. A dispatch path that cannot
be enumerated must be made enumerable from its existing data table; source-text
pattern matching is not an acceptable inventory adapter.

Public Java pages include official public classes that have callable support.
Hierarchy-only classes are listed separately as `:type-only`, with no implication
that their JDK methods work. Non-public JDK implementation classes and synthetic
runtime classes are excluded from the public reference.

### Clojure inventory and public boundary

Discover shipped namespaces from the source registry, load the public ones, and
read `ns-publics` and var metadata. Do not use only the namespaces that happened
to be loaded in the exporter's initial image.

Namespace metadata controls the boundary:

- `:jolt.api/internal true` excludes an internal namespace.
- Ordinary public namespaces include public vars except `:private` and
  `:no-doc` vars and internal `__...` registration hooks.
- An internal-heavy namespace such as `jolt.host` uses
  `:jolt.api/var-policy :opt-in`; only vars with `:jolt.api/public true` are
  included. Annotate the documented host seams at their definitions.
- Undocumented public vars remain in the manifest with no docstring and appear
  in an undocumented-api report. Missing documentation does not silently remove
  a public var from the reference.

Clojure var source links use the release revision and the var's file and line.
Java pages always link to official JDK 21 documentation; implementation source
links are included when the registration carries reliable provenance.

## Java coverage review and policy

The JDK enrichment step runs on JDK 21 and uses `jrt:/` plus public reflection
to obtain official class, constructor, field, and method signatures. It joins
those to Jolt's inventory by class and member identity.

Every official signature of a supported class has separate support and review
fields:

- `:support :signature`: that exact overload is present in Jolt's inventory.
- `:support :arity`: the name and argument count are present, but this overload
  is not proven. It is reported separately from exact support.
- `:support :missing`: no corresponding name/arity implementation exists.
- `:review :candidate`: a reasonable addition or an exact-overload promotion for
  an already supported class. Include a short rationale and, when available,
  library or conformance evidence.
- `:review :excluded`: deliberately unsupported, with a reason such as JVM-only
  class loading, reflection internals, unavailable host capability, or a
  misleading semantic mismatch.
- `:review :unreviewed`: not yet triaged. This is the default and carries no
  implication that the method should or should not be added.
- `:review :reviewed`: the current support level has been assessed and needs no
  queued change.

The public report emphasizes **review completion**, **exact support**, and
**arity-only support**, never percentage of the whole JDK. Adding an
implementation automatically changes support on regeneration; the implemented
method list is never edited in the coverage policy file.

Initial examples confirmed against JDK 21 and the running runtime:

| Class | Finding | Treatment |
| --- | --- | --- |
| `java.util.ArrayList` | `clone()` is absent | Coherence candidate; sibling collection classes already implement cloning |
| `java.util.ArrayList` | `toArray(IntFunction)` is absent although shared collection defaults support it | Shared-default consistency candidate; use the common implementation |
| `java.util.Optional` | `map`, `filter`, `flatMap`, `ifPresentOrElse`, `or`, `orElseThrow`, and `stream` are absent | Reasonable value/functional API batch, with JVM-certified tests |
| `java.lang.String` | `transform`, `indent`, `stripIndent`, and `translateEscapes` are absent | Text-family candidates; test Jolt's codepoint semantics explicitly |
| `java.lang.StringBuilder` | JDK 21 `repeat` is absent | Lower-priority text-family candidate; review together with `StringBuffer` |
| `java.util.HashMap` | `remove(key, value)` works but reflection omits its arity | Inventory defect, not an implementation gap |

These are starting candidates, not a commitment to implement every method named
above before the audit ranks them.

### Implementation batches

The initial delivery includes the manifest, audit, website, publication
automation, and one bounded collection batch: implement `ArrayList.clone()` and
`ArrayList.toArray(IntFunction)`, reuse the shared array-conversion logic, and
add sibling regression checks for override-versus-default drift. The Optional
and text batches are follow-up work, not acceptance criteria for the initial
delivery.

Later batches are:

1. **Broader collection consistency:** other reasonable `Collection`/`List`
   methods and overloads identified by the audit.
2. **Value and functional classes:** the reasonable Optional operation group and
   other small, high-coherence gaps the audit confirms.
3. **Text:** reasonable String additions, then corresponding
   `StringBuilder`/`StringBuffer` operations where the semantics transfer.
4. **Remaining supported families:** math, I/O and NIO, networking, time, and
   concurrency in audit-ranked order. Each batch records exclusions as well as
   additions so review completion advances deliberately.

Each added method gets a small JVM-certified conformance case, plus tests for
relevant inherited and sibling behavior. Library suites are discovery and
validation evidence; the self-contained corpus remains the regression gate.

## Website design

### Routes and navigation

- `/api/`: reference landing page with Clojure namespaces and Java classes as
  the two primary sections, release/revision information, and a coverage link.
- `/api/clojure/`: namespace index.
- `/api/clojure/<namespace>.html`: namespace summary and var details.
- `/api/java/`: package index and reviewed-coverage summary.
- `/api/java/<package>/<Class>.html`: class hierarchy, constructors, fields,
  supported methods, arities or exact signatures, divergence notes, and JDK 21
  links.
- `/api/java/coverage.html`: candidates, exclusions, type-only classes, and
  review status. It does not present unreviewed JDK methods as promised work.

The existing `/docs/api/*.html` guides keep their URLs. The top navigation gains
an API item. Generated pages use a dedicated template and responsive sidebar;
large package or namespace lists stay on index pages rather than making every
page render the entire inventory.

### Detail content

Clojure namespace pages show namespace documentation, a var summary, arglists,
docstrings, macro/dynamic markers, and source links. Java class pages group
constructors, fields, static methods, and instance methods. Methods with only
arity-level knowledge are labelled as such. Official JDK links provide the full
JDK contract without copying Oracle's documentation into the generated site.

Generated API sections join the existing Lunr search documents. The raw manifest
is copied to `/api/jolt-api.edn`. Generated API content is also represented in
`llms-full.txt`, and `llms.txt` links to the API landing page and raw manifest.

### Build and publication

Add release steps that run the runtime exporter on each built target and emit a
minimal runtime fragment. A single JDK 21 enrichment job merges those fragments,
validates the schema and invariants, and emits `jolt-api.edn`. The manifest
records the targets that provide each platform-dependent class or member;
`:all` is the default for portable entries. The public page shows availability
only where targets differ. This avoids calling a Linux-only inventory accurate
for macOS, Windows, or Android. Attach the merged manifest to stable and nightly
releases through the existing staged artifact flow.

Public generation waits for the first stable release containing this pipeline.
Do not backport the exporter onto an older stable release: its binary lacks the
inventory adapters and public-API metadata, and a manifest produced from `main`
would not describe that release. Until then, render the site in development and
preview against a local or nightly manifest, but do not enable the stable deploy
URL.

The website build accepts `JOLT_API_MANIFEST` as a local path or URL. Tests use
small fixtures; local development can point at a freshly generated file. Once
the first capable stable release exists, deploy uses
`https://github.com/jolt-lang/jolt/releases/latest/download/jolt-api.edn`.
The deployment workflow also runs on a daily schedule so a new stable release is
picked up without a cross-repository write token. A failed manifest download or
validation fails deployment rather than silently publishing stale or empty API
pages.

## Verification and maintenance gates

### Jolt

- Schema validation rejects duplicate class/var identities, invalid arities,
  unknown coverage states, synthetic public member names, and missing release
  metadata.
- Inventory fixtures prove String native methods, ArrayList inherited defaults,
  HashMap's two-argument `remove`, lazy StringBuilder methods, static fields,
  and BigDecimal native members are present.
- Every registered built-in public member is represented exactly once after
  overrides are collapsed; every claimed exact signature exists in JDK 21.
- Generation is deterministic across repeated runs. A freshness/check target
  makes stale generated artifacts fail CI.
- Runtime fragments come from the actual release binaries on every shipped
  target. Merge tests prove that a member available on only one target is marked
  with that availability rather than presented as portable.
- The merged manifest is loaded by the website fixture reader before release
  publication.
- Runtime changes run relevant focused gates and the project's standard `make
  ci` gate. New Java methods also run their JVM certification and relevant
  library conformance suites.

### Website

- Unit tests cover manifest validation, grouping, routes, signature/arity
  rendering, public-var filtering, search records, and malformed-input failure.
- `lein test` passes.
- `lein run build` against a real generated manifest produces all index and
  detail pages with stable anchors and no duplicate routes.
- Checks verify source/JDK links, API navigation, raw manifest availability,
  search inclusion, and `llms` output.
- Serve the generated site and exercise the API landing page, one Clojure
  namespace, one Java class, and the coverage page in a browser at desktop and
  mobile widths.
- The deployment workflow is tested with a local manifest override before its
  release-asset URL is enabled.

## Builder latitude

The builder may choose concrete function names, file layouts within the existing
`tools/` and `src/site/` conventions, the exact EDN key names, and the smallest
registry-adapter changes that satisfy the inventory rules. The builder may rank
later method batches from real audit evidence. The builder may not weaken the
public/private policy, claim same-arity overloads without evidence, introduce a
second source parser in the website, or turn the work into full-JDK coverage.

# Jolt

[![tests](https://github.com/jolt-lang/jolt/actions/workflows/tests.yml/badge.svg)](https://github.com/jolt-lang/jolt/actions/workflows/tests.yml)

Jolt is a Clojure implementation on top of Scheme. It works by compiling Clojure source to a host-neutral intermediate representation, which is emitted as Scheme and then compiled to native code. Clojure layer compiles to portable Scheme which, in turn, targets a specific runtime backend. Currently, Chez Scheme is the primary host, and Gambit Scheme is supported as a secondary target.

A Clojure-compatible standard library is included, and [many JVM Clojure libraries](https://jolt-lang.net/docs/libraries.html#jvm_libraries) work out of the box.

For more about Jolt, installation and documentation,
[check the website](https://jolt-lang.github.io).

### Quickstart

The install script puts the binary in `~/.local/bin` (or `/usr/local/bin` when
run as root):

```bash
curl -sL https://raw.githubusercontent.com/jolt-lang/jolt/main/install | bash
```

For other installation options check [Install](https://github.com/jolt-lang/jolt/#install) section. 

Once Jolt is installed, try it out with:

```bash
$ jolt -e '(->> (range 10) (filter even?) (map (fn [x] (* x x))) (reduce +))'
120
$ jolt -e '(/ 1 2)'
1/2
```

Use `jolt run` for strict compilation. The first load of a required namespace
compiles its forms in order and caches eligible code for later runs. A file
passed directly to `run` is compiled each time. For short-lived programs,
`jolt script FILE` or `jolt script -m NS` skips the namespace cache and analyzes
functions as they are called. Errors in unused code can go undetected.

You can also use `#!/usr/bin/env jolt` to make an executable script:

```bash
$ cat hello
#!/usr/bin/env jolt
(println "hello" (first *command-line-args*))
$ chmod +x hello
$ ./hello world
hello world
```

As with `clojure.main`, a script waits at exit for live non-daemon threads, so one
that used `future` (or `clojure.java.shell/sh`, which reads output on two futures)
lingers for the agent pool's 60 s keep-alive unless it ends with `(shutdown-agents)`.
Tasks run their futures on daemon threads, as in babashka, and exit at once.

When the current directory has a `deps.edn`, Jolt resolves it first, so the
program sees the project's namespaces and its dependencies. The familiar `clj`
options work as you would expect: `-Sdeps`, `-A`, `-M:alias`, `-Spath`, `-Stree`,
including git and Maven dependencies.

## Install

Prebuilt binaries are self-contained, with the runtime, compiler, and standard
library packaged in a single file, for Linux x86_64 and arm64 (glibc 2.17+), macOS arm64
and x86_64 (11+), Windows x86_64, and Android arm64 under Termux.

With Homebrew:

```bash
brew install jolt-lang/jolt/jolt
```

Or download the archive for your platform from the
[releases page](https://github.com/jolt-lang/jolt/releases). The "Source code"
archives GitHub attaches to a release omit the submodules,
so you should clone the repository instead.

Nix users can run a checkout directly:

```sh
nix run 'git+https://github.com/jolt-lang/jolt.git?submodules=1'
```

To run from a source checkout, run `make seed` once after cloning. It builds the Chez Scheme jolt
runs on and generates the bootstrap seed, which isn't checked in:

```bash
git clone --recurse-submodules https://github.com/jolt-lang/jolt.git
cd jolt
make seed
bin/jolt -e '(+ 1 2)'        # => 3
```

The submodules are needed because they carry jolt's regex engine, its Maven resolver, and its test
suites. A checkout missing them needs to run:

`git submodule update --init --recursive`.

A full clone downloads several hundred megabytes, because the history holds many
old versions of the generated seed files. A partial clone is much smaller. It
still has every commit, and git fetches old file contents when it needs them:

```bash
git clone --filter=blob:none --recurse-submodules https://github.com/jolt-lang/jolt.git
```

## Differences from Clojure

Most portable Clojure runs unchanged, and all the standard features behave the same as they do on the JVM. There are a few differences that matter however:

- Interop syntax (`Class.`, `Class/static`, `.method`) resolves against a
  shimmed subset of the `java.*` standard library written in Scheme.
- `gen-class` is accepted and makes no class. Reflection lists what jolt knows of a
  class, which for most `java.*` classes is some of its members.
- For calling C libraries directly, jolt provides the `jolt.ffi` foreign-function interface.
- Strings are indexed by codepoint rather than by UTF-16 unit:
  `(count "😀")` is 1 rather than 2, and `subs` does not split characters.
- Regex Patterns compile through a vendored
  [irregex](https://github.com/ashinn/irregex) engine rather than
  `java.util.regex`, behind a translator that reads Java's grammar. Most common
  patterns behave as on the JVM, but there may be differences.
- The coverage of `clojure.core` is implemented against a
  JVM-sourced conformance corpus. It is broad, but not yet total.
- Clojure is a terminal dependency because Jolt supplies
  its own version of `org.clojure/clojure`.
  JVM Clojure pulls in `spec.alpha` transitively, but on Jolt a project that wants
  `clojure.spec.alpha` has to declare it explicitly.

Jolt also adds a few reader conveniences that do not have a JVM equivalent: a
`.jolt` file extension for jolt-specific code, digit separators such as
`1_000_000`, `#$"a ~{x}"` string interpolation, and an open `#` dispatch table
via `jolt.reader/set-dispatch-macro!`.

The full list of value-level divergences is tracked and gated in
[test/conformance/known-divergences.edn](test/conformance/known-divergences.edn);
the prose version is
[Differences from Clojure](https://jolt-lang.github.io/docs/differences.html)
on the docs site.

## Tools

- `jolt build` compiles a project into a single self-contained executable. The
  runtime, `clojure.core`, the standard library, the app, and its dependencies
  are linked in, and the result is a standalone binary. `--dev` keeps every app var redefinable, while `--closed-world` prunes everything that cannot be reached from `-main` (for apps without runtime `eval` or dynamic extension loading; dynamic apps bail by design). By default, pure-def namespaces in the static require closure, `:include` namespaces, deferred class providers, and `:embed` resources are packed into a seekable lazy blob and loaded on first use (`:jolt/build {:eager [ns ...]}` keeps named namespaces eager, and `--no-lazy-ns` / `--eager-ns` / `:jolt/build {:lazy-ns false}` forces all units eager). See
  [Building & Running](https://jolt-lang.github.io/docs/building-and-deps.html).
- `jolt build --library` produces a shared object with a small C ABI that a
  C, C++, or Rust host can link or `dlopen`. See
  [Native Interop](https://jolt-lang.github.io/docs/native-interop.html).
- `jolt.ffi` binds C libraries directly from Clojure. On Jolt this is treated as the equivalent of Java interop in the JVM Clojure, and is used by the official libraries to wrap things like database drivers.
- `jolt repl` starts a line REPL, and `jolt nrepl-server` starts an nREPL
  server that CIDER, Calva, and Cursive connect to. See
  [REPL-Driven Development](https://jolt-lang.github.io/docs/repl-driven-development.html).
- `jolt watch -m app.main` runs a program and reloads each namespace whose
  file changes while it runs, through `jolt.reload`; a bare `jolt watch`
  does the same around a REPL.
- Projects can define babashka-style tasks in `bb.edn` or `deps.edn` can be run with
  `jolt task-name`.
- A namespace that a program requires is compiled once and cached in
  `~/.jolt/aot-cache` (`JOLT_CACHE_DIR` moves it). The cached copy is used
  until the namespace's source changes, or one of the namespaces it requires,
  the files its compile read, or the environment variables its compile read
  through `System/getenv`. `JOLT_AOT_CACHE=0` turns the cache off. Cached
  pure-def namespaces are deferred until first var deref, resolve, or namespace
  inspection by default (`--no-lazy-ns` / `--eager-ns` or `JOLT_LAZY_NS=0`
  disables lazy loading).

### Whole-program inference diagnostics

Release and optimized builds type the program with a whole-program fixpoint. If
it does not converge, the build warns and types no parameter or record field
from it. `JOLT_WP_REQUIRE_CONVERGENCE=1` makes that a build error.
`JOLT_WP_EXPLAIN=1` reports what each parameter and field was typed as, and why
one was not. `JOLT_WP_MAX_ROUNDS=n` caps each fixpoint phase at `n` passes after
its first (a non-negative integer), and `JOLT_WP_TRACE=1` logs every pass.

## Documentation

Full documentation is at [jolt-lang.github.io](https://jolt-lang.github.io):
[Getting Started](https://jolt-lang.github.io/docs/getting-started.html),
[Differences from Clojure](https://jolt-lang.github.io/docs/differences.html),
[Host Interop](https://jolt-lang.github.io/docs/host-interop.html),
[Native Interop (FFI)](https://jolt-lang.github.io/docs/native-interop.html),
[Writing Libraries](https://jolt-lang.github.io/docs/writing-libraries.html),
the [language specification](https://jolt-lang.github.io/docs/spec/README.html),
and the [RFCs](https://jolt-lang.github.io/docs/rfc/README.html). The site's
[`llms.txt`](https://jolt-lang.github.io/llms.txt) lists its pages.

## Contributing

Building from source, the seed and re-minting, the architecture, the Scheme
backends, and the test gates are in [CONTRIBUTING.md](CONTRIBUTING.md).

## License

[Eclipse Public License 2.0](https://www.eclipse.org/legal/epl-2.0/)

Jolt builds on other people's work, among them Chez Scheme, Clojure and
ClojureScript, and babashka with its fs, process, and cli libraries.
[NOTICE](NOTICE) lists each one with its copyright and license, and
[licenses/](licenses/) holds the license texts. Those parts stay under their
own licenses.

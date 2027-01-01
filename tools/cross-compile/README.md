# Cross-compilation (issue #375)

Answer to [jolt-lang/jolt#375](https://github.com/jolt-lang/jolt/issues/375):
**yes — jolt cross-compiles.** It is productized as `jolt build --target
<machine> --target-pack <dir>` (and jolt itself via build-jolt.ss's 3rd arg +
`$JOLT_TARGET_PACK`). This directory holds the tooling and the proof-of-concept
that verified the mechanism.

## Using `jolt build --target`

The one-time step is preparing a **target pack** — the target's Chez boots,
kernel, `scheme.h`, the cross `xpatch`, and static lz4/zlib — from a ChezScheme
cross checkout (the ~10-min setup under [Reproduction](#reproduction)). A
`--library` target pack must contain a position-independent (`-fPIC`)
`libkernel.a` and position-independent static dependencies. `make-pack.sh`
assembles the checkout's scattered artifacts into one pack dir:

```sh
# after the ChezScheme cross setup below:
CHEZ_SRC=~/dev/ChezScheme tools/cross-compile/make-pack.sh ta6osx /tmp/pack-ta6osx

# then, for any app (macOS arm64 host -> x86_64 target):
JOLT_TARGET_CC=cc JOLT_TARGET_ARCH_FLAG="-arch x86_64" \
  bin/jolt build -m app.core -o app-x86 --target ta6osx --target-pack /tmp/pack-ta6osx
file app-x86        # => Mach-O 64-bit executable x86_64
```

- `--target <machine>` is a Chez machine string (`ta6osx`, `tarm64le`, `ta6nt`, …).
- `--target-pack <dir>` (or `$JOLT_TARGET_PACK`) is the assembled pack.
- `$JOLT_TARGET_CC` / `$JOLT_TARGET_ARCH_FLAG` select the target C compiler and
  arch flags (e.g. `aarch64-linux-gnu-gcc` with no arch flag for a Linux cross;
  a `zig cc` wrapper for cross-OS). The pack's `link-libs` supplies the rest.

`build.ss` keeps `flat.ss` machine-neutral and retargets only step 4
(compile-file / make-boot-file / cc-link) under the pack's `xpatch`; the
`cross-smoke` workflow pins both executable and shared-library outputs on the
target. Cross shared libraries use the same CLI composition:

```sh
JOLT_TARGET_CC=aarch64-linux-gnu-gcc \
  bin/jolt build --library -m lib.core -o libcore.so \
    --target tarm64le --target-pack /tmp/pack-tarm64le
```

Native regions (`jolt.native`) are compiled by `$JOLT_TARGET_CC` and linked in.
With `--jit` it compiles MIR too, so the program can also make regions while it
runs; the pack needs nothing for that. `host/chez/native-cross-smoke.sh` checks
both for a target and its pack.

Not yet cross-supported: `:jolt/native` static archives. They must be loaded
while emitting the app as well as linked into the target, so supporting them
needs explicit host and per-target archive variants.

`cross-build-poc.sh` is the original hand-driven step 4, kept for reference.

## What was proven

On an ARM64 Mac (`tarm64osx`, Chez 10.4.1), `jolt build` output was
cross-compiled into an **x86_64 macOS** (`ta6osx`) executable and verified
under Rosetta 2:

| host → target | app | result |
|---|---|---|
| tarm64osx → ta6osx | `hello/` (pure fns, loop/recur, reduce) | `Mach-O 64-bit executable x86_64`; output byte-identical to the native arm64 build (Rosetta 2) |
| tarm64osx → ta6osx | `examples/hiccup-app` (real git dep, macros) | same — byte-identical HTML output |
| ta6le → tarm64le | `hello/` (Arch Linux x86_64 host) | `ELF 64-bit LSB pie executable, ARM aarch64`; identical output, exit 0 under `qemu-aarch64-static` |
| tarm64osx → ta6le | `hello/` (**cross-OS**: built on the arm64 Mac with `zig cc`) | `ELF 64-bit LSB executable, x86-64`; sha-matched transfer to a physical x86_64 Arch Linux machine, identical output, exit 0 — **native, no emulation** |

Additionally verified on **physical Intel hardware**: the cross-built
`hello-x86` was transferred (sha256-matched) to an Intel MacBook Pro
(macOS 26.5.2, x86_64) and ran natively with identical output, exit 0.
For binaries meant for other Macs, pass
`ARCH_FLAG="-arch x86_64 -mmacosx-version-min=11.0"` (and build the target
kernel with the same `-mmacosx-version-min` in `CFLAGS`) — clang otherwise
stamps the build host's OS version as the binary's minimum.

`otool -L` on the produced binaries shows only macOS system libraries
(`libSystem`, `libncurses`, `libiconv`, `Foundation`) — lz4/zlib are linked
statically, so the binary is as self-contained as a native `jolt build` one.

## Why it works

`jolt build` (host/chez/build.ss) splits exactly at the machine boundary:

1. **Steps 1–3 are machine-neutral.** Loading the entry ns, re-emitting each
   namespace to Scheme, and flattening runtime + app + launcher into
   `<out>.build/flat.ss` produces plain Scheme *text*. Audited: no absolute
   host paths, no host machine-type baked as data; every `(machine-type)`
   in the image is a runtime call (so `os.name` etc. are correct on the
   target at runtime).
2. **Step 4 is machine-specific** — `compile-file` → `make-boot-file` →
   cc link — and Chez Scheme ships cross-compilation for precisely those
   two functions. `make bootquick XM=<target>` emits the target's boot
   files **plus** `xc-<target>/s/xpatch`; loading that xpatch into the host
   Chez retargets `compile-file`/`make-boot-file` to emit target-machine
   code (ChezScheme/BUILDING, "CROSS COMPILING SCHEME PROGRAMS").
   The target's C kernel (`libkernel.a`) comes from
   `./configure --cross --force -m=<target>` — for macOS arm64→x86_64 that
   is literally just `CFLAGS+="-arch x86_64"`.

`cross-build-poc.sh` is jolt build's step 4, retargeted. Everything else is
stock `jolt build`.

## Reproduction

```sh
# one-time, from the root of the jolt checkout: prepare Chez artifacts
# (~10 min total on an M-series Mac)
git clone --branch v10.4.1 --recurse-submodules https://github.com/cisco/ChezScheme ~/dev/ChezScheme
sh ci/apply-chez-patches.sh ~/dev/ChezScheme   # before the first configure
cd ~/dev/ChezScheme
./configure -m=tarm64osx && make          # host compiler
make bootquick XM=ta6osx                  # target boots + xpatch
# CFLAGS+=, not CFLAGS=, which would drop configure's own -O2
./configure --cross --force -m=ta6osx CFLAGS+="-arch x86_64" CC_FOR_BUILD=cc
make                                      # target kernel

# per app (~1 min), from the jolt checkout again
cd tools/cross-compile/hello
../../../bin/jolt build -m hello.core -o hello-host        # normal host build
CHEZ_SRC=~/dev/ChezScheme ../cross-build-poc.sh hello-host.build hello-x86
file hello-x86                 # Mach-O 64-bit executable x86_64
arch -x86_64 ./hello-x86       # runs under Rosetta; same output as ./hello-host
```

Don't skip the patches. The `xpatch` writes the target's constants, and one built
from stock 10.4.1 gets some negative bignums wrong without an error: `-862048943`
on a 32-bit target, or `-1152921504606846977` on a 64-bit one, reads back as
another number. A checkout that was built before it was patched has to be built
again from `./configure`, and its pack made again. `make-pack.sh` refuses such a
checkout; `cross-build-poc.sh` doesn't look.

## Trying it from a Linux host

The same flow works with Linux machine types (`ta6le` = x86_64, `tarm64le` =
aarch64) — **verified 2026-07-19 on Arch Linux** (packages:
`aarch64-linux-gnu-gcc`, `qemu-user-static`). Clone and patch the checkout as
above first:

```sh
cd ~/dev/ChezScheme
./configure -m=ta6le && make
make bootquick XM=tarm64le
# --disable-curses --disable-x11: a cross sysroot has no ncurses or X11
# headers, and the expeditor otherwise needs both (same reason jolt's CI
# builds Chez with X11 off).
./configure --cross --force -m=tarm64le --toolprefix=aarch64-linux-gnu- \
  --disable-curses --disable-x11 CC_FOR_BUILD=cc
make

HOST_M=ta6le TARGET_M=tarm64le ARCH_FLAG="" CC=aarch64-linux-gnu-gcc \
  CHEZ_SRC=~/dev/ChezScheme tools/cross-compile/cross-build-poc.sh app.build app-arm64
qemu-aarch64-static -L /usr/aarch64-linux-gnu ./app-arm64   # or a real ARM box
```

The script picks the matching Linux link libs automatically for `*le`
targets. A machine that only *runs* a cross-built binary needs nothing
installed — no Chez, no jolt.

## Target-pack requirements

The productized path keeps every target-owned decision in the pack and the
target toolchain:

1. **One Chez revision.** The host compiler, xpatch, target boots, and target
   kernel must come from one Chez tree (jolt pins 10.4.1 in CI), patched with
   `ci/apply-chez-patches.sh` before it is configured.
2. **Spawn-path cross compile.** Both executable and library builds spawn a
   fresh host Chez, load the pack's xpatch, and run `compile-file` plus
   `make-boot-file` against the target boots. The self-contained in-process
   compiler is deliberately not retargeted.
3. **Target-aware linking.** `JOLT_TARGET_CC` and `JOLT_TARGET_ARCH_FLAG` select
   the compiler and architecture; the pack's `link-libs` (or
   `JOLT_TARGET_LINK_LIBS`) supplies OS/libc-specific libraries. A machine tag
   such as `tarm64le` cannot by itself distinguish glibc Linux from Android.
4. **PIC shared-library inputs.** `--library` folds `libkernel.a`, lz4, and zlib
   into the output, so all of them must have been compiled with `-fPIC`.
5. **No cross static natives yet.** A `:jolt/native` static archive is loaded
   into the host while emitting the app and linked into the target afterwards;
   supporting it requires separate host-loadable and target-linkable artifacts.

App macros that inspect the build host can still bake host facts (none of the
stdlib does). Windows (`ta6nt` via mingw-w64) remains the one untested target
family — buildable from any host, but verification needs Windows or Wine.

## Cross-OS: macOS → Linux with `zig cc` (verified)

The macOS arm64 host built a `ta6le` (x86_64 Linux) binary that ran
natively on a physical Arch Linux machine — no emulation. `zig cc` supplies
the Linux libc/sysroot; three extra wrinkles beyond the same-OS flow, on the
same patched checkout:

```sh
cd ~/dev/ChezScheme
printf '#!/bin/sh\nexec zig cc -target x86_64-linux-gnu -I<zlibdir> -I<lz4dir>/lib "$@"\n' > zig-cc-ta6le
chmod +x zig-cc-ta6le
bin/zuo tarm64osx bootquick ta6le          # target boots + xc-ta6le/s/xpatch

# 1) In-tree zlib's configure sniffs the *host* (Darwin) and builds a broken
#    Mach-O-flavored archive from ELF objects. Build zlib + lz4 out of tree
#    with zig and archive with `zig ar` (macOS ar/ranlib silently produce an
#    EMPTY archive from ELF objects — the empty-libz.a failure mode):
(cp -r zlib /tmp/zl && cd /tmp/zl && CC=$PWD/../zig-cc-ta6le CHOST=x86_64-linux-gnu ./configure --static && make libz.a && zig ar rcs libz.a <the 15 obj files>)
(cp -r lz4 /tmp/l4 && make -C /tmp/l4/lib liblz4.a CC=... AR="zig ar" BUILD_SHARED=no)

# 2) Hand them to configure via ZLIB=/LZ4= (include dirs ride in the wrapper),
#    with the same curses/X11 disables as any Linux cross kernel:
./configure --cross --force -m=ta6le --disable-curses --disable-x11 \
  CC="$PWD/zig-cc-ta6le" AR="zig ar" CC_FOR_BUILD=cc ZLIB=/tmp/zl/libz.a LZ4=/tmp/l4/lib/liblz4.a
make
# 3) Stage the archives where the POC script expects them:
mkdir -p ta6le/lz4/lib ta6le/zlib && cp /tmp/l4/lib/liblz4.a ta6le/lz4/lib/ && cp /tmp/zl/libz.a ta6le/zlib/

# then, as usual:
HOST_M=tarm64osx TARGET_M=ta6le ARCH_FLAG="" CC=~/dev/ChezScheme/zig-cc-ta6le \
  CHEZ_SRC=~/dev/ChezScheme tools/cross-compile/cross-build-poc.sh app.build app-linux
```

This also means CI could build **every Linux artifact from any runner** —
and, with mingw-w64, plausibly the Windows one too — without per-target
runner hardware.

## Why bother (beyond the issue)

`.github/workflows/release.yml` ships **no x86_64-macos binary** — GitHub
retired the Intel runners ("Intel Macs build from source"). Item 1–3 above
would restore that artifact by cross-building `ta6osx` on the existing
`macos-14` arm64 runner, POC'd here end to end.

## CI integration

- [`.github/workflows/cross-smoke.yml`](../../.github/workflows/cross-smoke.yml)
  — manual-dispatch job that runs this POC end to end on one ubuntu runner
  (ta6le → tarm64le, qemu-verified, byte-identical-output diff). It pins the
  machine-neutrality invariant: a change that bakes host state into the
  Scheme emission fails the diff. Not a per-push gate.
- [`release-macos-x86_64.draft.yml`](release-macos-x86_64.draft.yml) — the
  release.yml matrix row that restores the dropped x86_64-macos artifact by
  cross-building on the arm64 runner (smoke via Rosetta, which GitHub's
  macos-14 runners ship). Deliberately a draft outside `.github/workflows/`:
  it is blocked on cross-target support in `build-jolt.ss` (the artifact is
  jolt itself, which embeds the target's boots/stub/kernel). Move it into
  release.yml with the `--target` PR.

## Observed timings (M-series Mac)

- host Chez build: ~6 min (one-time)
- `bootquick XM=ta6osx`: ~2 min (one-time)
- cross kernel: ~1 min (one-time)
- per-app cross step 4 (compile + boot + link): ~30 s

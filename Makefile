# jolt — Clojure on Chez Scheme. Single substrate, no Janet.
#
# bin/jolt runs jolt directly off the bootstrap seed (host/chez/seed/), which
# `make seed` mints from the pinned stage0 (host/chez/stage0.lock) and re-mints
# when its sources change. `make build` builds the standalone binary, `make test`
# is the full gate, and `make remint` re-mints the seed on demand.

R := https://github.com/makeplus/makes
M ?= .cache/makes
# PINNED. Unpinned, this clone is whatever makeplus/makes HEAD is on the day of
# the build — including a release build, whose toolchain would then be decided by
# a repository this one records no version of. Bump deliberately.
V := d14cb578c2f04e6f9d00e01c7c4e416a9baf94e9
# Nix supplies a locked, source-only tree through M. Ordinary checkouts retain
# the Git clone so their pinned revision is verified and provisioned on demand.
$(shell [ -f '$M/init.mk' ] || git clone -q $R '$M')
# Fetch only when the pin is absent, so a normal build stays offline. A
# source-only Nix input has no .git directory, so there is nothing to fetch.
$(shell [ ! -d '$M/.git' ] || { git -C '$M' cat-file -e '$V^{commit}' 2>/dev/null || git -C '$M' fetch -q origin; git -C '$M' rev-parse -q --verify HEAD 2>/dev/null | grep -qx '$V' || git -C '$M' checkout -q '$V'; })

include $M/init.mk

# The Chez jolt builds with always carries jolt's kernel patches
# (host/chez/chez-patches). An explicit CHEZ= or CHEZSCHEME= is authoritative:
# CI, the release jobs and the nix shell build a patched Chez and pass it in.
# Otherwise the pinned Chez is built and patched below; a Chez on PATH is never
# used, since nothing says it carries the patches.
JOLT-CHEZ := $(or $(CHEZ),$(CHEZSCHEME))
# bionic (Android's libc) is not readable off a machine tag — Android builds as
# tarm64le, the same tag as glibc arm64 Linux — so ask the compiler, as
# build.ss's bld-bionic? does. makes' xPack GCC is a glibc binary, so bionic
# builds Chez with the host cc below.
JOLT-BIONIC := $(if $(findstring android,$(shell cc -dumpmachine 2>/dev/null)),1,)

ifneq (,$(JOLT-CHEZ))
SHELL-DEPS += $(JOLT-CHEZ)
else ifneq (windows,$(OS-NAME))
$(eval $(call include-local))
# The pinned release, patched with host/chez/chez-patches the way every CI and
# release Chez is, so a from-source build runs the same kernel the releases
# do. makes' chezscheme.mk can't patch (its one recipe extracts, configures
# and installs), so host/chez/provision-chez.sh builds it instead; that
# script says why it stages by hand. The prefix is makes' own layout, so
# bin/jolt's .cache/local glob finds it, and it is keyed on the patches' hash:
# the stamp names the patch set, so a prefix built before a patch changed (or
# before patches were applied here at all) is rebuilt.
#
# The compiler: on Linux, makes' xPack GCC; on macOS the host compiler, Apple's
# clang, as release.yml builds it (xPack GCC 14.2.0-1's fixed <stdio.h> doesn't
# compile against current macOS SDKs, #1601); on bionic the host cc, since
# xPack GCC is a glibc binary the Android loader cannot exec.
ifeq (1,$(JOLT-BIONIC))
CHEZSCHEME-CC := cc
else ifeq (macos,$(OS-NAME))
GCC-LOADED := true
GCC := $(shell command -v cc)
CHEZSCHEME-CC := $(GCC)
else
include $M/gcc.mk
CHEZSCHEME-CC := $(GCC)
CHEZSCHEME-CC-DEP := $(GCC)
endif
CHEZSCHEME-VERSION ?= $(or $(shell sed -n 's/^CHEZSCHEME-VERSION ?= *//p' $M/chezscheme.mk | head -n1),10.4.1)
CHEZSCHEME-LOCAL := $(LOCAL-ROOT)/chezscheme-$(CHEZSCHEME-VERSION)
CHEZSCHEME := $(CHEZSCHEME-LOCAL)/bin/scheme
PETITE-CHEZSCHEME := $(CHEZSCHEME-LOCAL)/bin/petite
CHEZSCHEME-STAMP := $(CHEZSCHEME-LOCAL)/jolt-patches-$(shell sh host/chez/provision-chez.sh --hash)
$(CHEZSCHEME-STAMP): $(CHEZSCHEME-CC-DEP)
	$Q sh host/chez/provision-chez.sh '$(CHEZSCHEME-LOCAL)' '$(CHEZSCHEME-VERSION)' '$(CHEZSCHEME-CC)'
$(CHEZSCHEME): $(CHEZSCHEME-STAMP)
	@:
SHELL-DEPS += $(CHEZSCHEME)
JOLT-CHEZ := $(CHEZSCHEME)
else
# Windows: Chez's `make install` doesn't run under MSYS2, so the Windows CI
# jobs build and lay out a patched Chez themselves and pass it in. Only the
# targets that need a Chez fail without one.
JOLT-CHEZ := chez-not-provisioned-on-windows
.PHONY: $(JOLT-CHEZ)
$(JOLT-CHEZ):
	@echo "On Windows, build Chez from source with ci/apply-chez-patches.sh and pass it as CHEZ= (see the Windows jobs in .github/workflows/tests.yml)" >&2
	@exit 1
endif

include $M/clean.mk
include $M/shell.mk

MAKES-CLEAN := \
  build/ \
  target/ \

MAKES-REALCLEAN := \
  .jolt/ \
  test/chez/*/.jolt/ \
  test/chez/*/*/.jolt/ \

PREFIX ?= $(if $(IS-ROOT),/usr/local,$(HOME)/.local)
CHEZ ?= $(JOLT-CHEZ)
# CHEZ= set but empty (an unset shell variable in CHEZ=$chez) is no Chez, as
# JOLT-CHEZ above reads it. Left empty, `$(CHEZ) --script FILE` is `--script FILE`,
# make takes the dashes for its ignore-errors prefix, and script(1) writes a
# terminal log over FILE.
ifeq (,$(strip $(CHEZ)))
override CHEZ := $(JOLT-CHEZ)
endif

# Hand the selected Chez down to bin/jolt, so the targets that shell out to it
# run the same interpreter as the ones that call $(CHEZ) directly. When make
# provisions its own Chez, bin/jolt would otherwise have to find it again.
export JOLT_CHEZ := $(CHEZ)

ifneq (,$(CHEZSCHEME-LOCAL))
# The provisioned GCC (on macOS, the host cc) built Chez, so the same driver
# links the standalone binary: gcc.mk puts the bundle's bin FIRST on the
# exported PATH, but the bundle ships no `cc`, so a bare cc falls through to
# the distro driver and pairs it with the bundle's older as/ld (#788: gcc 16
# .base64 into pre-2.43 gas). build.ss bld-cc reads JOLT_CC. A command-line
# JOLT_CC=... still wins.
export JOLT_CC := $(GCC)
endif

JOLT-TARGETS-NEEDING-DEPS := \
  aotcacheperf aotcachesmoke aotfingerprint asynctimer buildlibsmoke buildsmoke reprobuildsmoke emitcachesmoke profilebuildsmoke embeddedresources \
  aotcachepathsmoke aotcachesourcepathsmoke aotcachestarfilesmoke aotcacheenvsmoke compilepathsmoke contagion corpus cts dcerefs depssmoke depsunit devboot \
  corpustraced corpusbuilt unittraced unituncached readscaling vecscaling recwidth pipescaling chunkscaling printscaling pmoverhead complexity ioscaling hotscaling applyscaling zipmemory lazyscaling \
  devbootsmoke devirt directlink linkedrace mintgate ffi fficall fibers fiberspoll fieldjoin fieldnum fieldread flarr fnform emitstable ondemand ondemandreads expandpreempt poolshape coreproc grenadine sentinelthrow \
  gateboot gatebootsmoke gosm hasheq httpsfetch infer callcheck typeconstraint inferscaling inline inline-body guardedinline specialize specializeratio irvalidate statlayout \
  jolt jolt-debug jolt-release joltsmoke lazyunits libconformance libperf mandelbrot-num mathfl mvnhttp defmetacells staticsite gcpolicy cleaner stacklimit lazyretain \
  deadhost recordshadow guardcheck emittedheads mirrordrift mirrordrift-regen regexdfacheck regexdfacheck-regen regexdfa regexanchor regexanchorprims regexanchorcheck regexsyntax regexbacktrack \
  apiinventory apiruntime apidocs apidocscheck hostarity hostnilprim enummodel comparablemodel enumregistrymodel cowpublishmodel doseqperf failfastmodel imagecoverage lazyshims narrow narrowhash numeric numwp oparity arithsource loopsource faultcontext termopen dirtycard inspectorsexpr rettype typefuzz s64wrap toplevelinline pic protoret printperf remint sbperf sci selfhost shakelocal \
  traceemit tracecompilecost vfaslceiling protohost sbiter \
  shakesmoke smoke sortedcoll staticnativesmoke stateimage test testbin transient unit unitcontext zlibregistersmoke zlibnativesmoke noexecsmoke \
  threadsafety maskedacquire ioerrno values wp ci

# Only mark PHONY targets for names that have file system conflicts:
.PHONY: seed nsaudit fuzz fuzzcheck kondocheck build install test ci mirlib bionic-ci ci-shard ci-shard-list gate-run-test gate-run-ci gate-run-bionic-ci gate-run-ci-shard gate-status hooks attributioncheck noticecheck monitormodel \
        gambitcheck gambitkernel gambiteval gambitseed gambitweb gambitprofile \
        gambitgen gambitgencheck gambitseedcheck gambit-seed-fresh gambitunbound gambitunbound-regen gambitwebcheck gambithashjs \
        gambitvars gambitvars-regen gambitstatics gambitstatics-regen gambittwins grenadinecheck \
        fibersbench dynbench \
        fibersresidue

default:: build

# Honor an explicit Chez or install the pinned toolchain, initialize every
# vendored dependency, and enforce Jolt's threaded-runtime requirement.
deps: submodules $(JOLT-CHEZ)
	@threaded=$$(printf '(write (threaded?)) (newline)\n' | \
	  '$(JOLT-CHEZ)' -q 2>/dev/null | tr -d '\r'); \
	  test "$$threaded" = '#t' || { \
	    echo "Jolt requires a threaded Chez Scheme ($(JOLT-CHEZ) reported $$threaded)" >&2; \
	    exit 1; \
	  }

submodules:
	@if git submodule status --recursive | grep -q '^-'; then \
	  git submodule update --init --recursive; \
	fi

# Every target that runs Chez directly or through bin/jolt waits until deps is
# complete. This keeps direct targets and parallel aggregate gates race-free.
$(JOLT-TARGETS-NEEDING-DEPS): | deps

build: testbin

install: build
	install -d '$(PREFIX)/bin'
	install -m 755 target/release/jolt '$(PREFIX)/bin/jolt'

# --- the gate ---------------------------------------------------------------
#
# A gate is only worth anything if an INCOMPLETE run cannot be read as a pass.
# Three things go wrong otherwise, and all three have happened:
#
#   1. make stops at the first failing target, so every target after it never
#      runs. Re-running a hand-picked subset afterwards prints per-target
#      success that looks exactly like the whole gate's.
#   2. `make test | tail` reports tail's status, and the log then ENDS on some
#      passing target's output — the failure scrolled past.
#   3. `make -i` exits 0 even when targets failed.
#
# So: the gate runs as a sub-make, a verdict line is printed either way (the log
# can never end on a passing target), the exit status is preserved, and a receipt
# naming the covered tree is written ONLY on a complete pass. `make gate-status`
# answers "is this working tree gated?" — which is not something to remember.

CI-GATES := submodules values flonumprint recordinline corpus corpustraced corpusbuilt nsaudit unit unittraced unituncached documented grenadine clishim sentinelthrow mvnhttp readscaling gcpolicy cleaner stacklimit footprint lazyretain iridentity compilescaling nsscaling applyscaling lazyscaling vecscaling recwidth pipescaling chunkscaling printscaling pmoverhead complexity ioscaling hotscaling fastpathratio stdlibratio depssmoke taskssmoke scriptsmoke exitwait exitteardown watchsmoke fifofallback completionssmoke depscpcache depsunit \
  smoke tracesmoke errorreport errorkinds buildsmoke embeddedresources reprobuildsmoke emitcachesmoke profilebuildsmoke buildlibsmoke staticnativesmoke zlibregistersmoke sci scifunctional cts loaderconf loadercache ffi ffidupsym ffiloadfail continuations stdlibfasl lazyunits lazybuildsmoke lazyaotsmoke lazytimeprovidersmoke zlibunit depsnounzip zlibnativesmoke zipmemory noexecsmoke \
  transient sortedcoll rrbprop rrbscaling stateimage infer callcheck typeconstraint inferscaling wp devirt fieldread numwp fieldnum fieldjoin contagion \
  hasheq narrowhash stringloops opfacts instancemiss constinline \
  protoret accfix pic narrow directlink linkedrace mintgate directcall defmetacells staticsite arraymap hamt recfast recfold arraybacking largebytesgc largefxgc unitcontext numeric oparity arithsource loopsource faultcontext termopen dirtycard inspectorsexpr rettype typefuzz s64wrap toplevelinline mathfl flonumdisp flarr \
  fnform ondemand ondemandreads expandpreempt poolshape coreproc traceemit traceeval tracecompilecost degradedbacktrace \
  inline inline-body guardedinline specialize specializeratio dcerefs hostdce shakelocal manifestcheck readmecheck portcheck mirrordrift regexdfacheck regexdfa regexanchor regexanchorprims regexanchorcheck regexreplace regexsyntax regexbacktrack deadhost recordshadow emittedheads adaptercheck hostprops normalizecheck hostregistry loadtables apiinventory apiruntime apidocs apidocscheck hostarity hostnilprim enummodel comparablemodel imagecoverage lazyshims foreignhandles dispatchalloc protohost sbiter hostsite regexmatcher winpath winplatform winparity unboundnames statlayout lockcheck tablelockcheck mmepochcheck threadparamcheck parkcheck guardcheck shelloutcheck errnocheck strrender irvalidate seeddefs devbootsmoke \
  gatebootsmoke aotcachesmoke aotcachepathsmoke aotcachesourcepathsmoke aotcachestarfilesmoke aotcacheenvsmoke aotfingerprint vfaslceiling vfaslstrings vfaslbignums vfaslselfclosure collecthurry buildscaling buildnatives buildsegments compilepathsmoke makefilesmoke versionsmoke chezpatches attributioncheck noticecheck \
  systemstreams closedstdout stderrsplit filelock deleteonclose userdirpaths mimetypes utf8decode \
  certify gambitcheck gambitkernel gambitgencheck gambitseedcheck gambitboot gambiteval gambitunbound gambitvars gambitstatics gambittwins gambitprofile grenadinecheck fibers fiberspoll gosm asynctimer ticks interruptnest monitorescape windescape threadsafety maskedacquire ioerrno cas flow native nativesan nativebuild nativejitbuild nativecrossbuild gpu gpubuild
TEST-GATES := submodules selfhost ci

# The bootstrap seed (host/chez/seed/) is generated, not tracked (#2110). A
# checkout with none mints it from the pinned stage0 (host/chez/stage0.lock,
# fetched into .cache/stage0/); one whose seed is older than its sources
# re-mints it from that seed. seed/.stamp records the inputs it was minted from,
# so this is a ~50 ms check when nothing changed. Every target that loads the
# seed, directly or through bin/jolt, waits on it; SEED-FREE are the static
# checks that read neither, and the Gambit gates, which skip without Gambit
# and otherwise reach the seed through gambit-seed-fresh: one that waited on
# `seed` would demand a provisioned Chez just to print its skip line.
seed: | submodules $(JOLT-CHEZ)
	@sh host/chez/remint.sh --if-stale
SEED-FREE := submodules seed remint shelloutcheck strrender attributioncheck noticecheck readmecheck portcheck lockcheck threadparamcheck guardcheck tablelockcheck \
  gambit-seed-fresh gambitcheck gambitkernel gambitgencheck gambitboot gambiteval gambitunbound gambitvars \
  gambitstatics gambittwins gambitprofile gambitweb gambitwebcheck gambithashjs
SEED-USERS := $(filter-out $(SEED-FREE),$(sort $(JOLT-TARGETS-NEEDING-DEPS) $(CI-GATES) $(TEST-GATES) gambitseed \
  bionic-ci census documented-record dynbench fibersbench fibersresidue fuzz fuzzcheck nativeemitgate regexanchorcheck-regen))
$(SEED-USERS): | seed

GATE-RECEIPT := target/gate-receipt

# Every tracked and every untracked-but-not-ignored file, so adding a source file
# invalidates the receipt as surely as editing one does. Hash each file's NAME and
# content, over a SORTED list: `git ls-files -c -o` groups untracked separately, so
# concatenating in its order made the hash change when a file merely went from
# untracked to tracked — committing, which changes nothing, read as "not gated".
# The submodule paths list as directories, which the per-file hash cannot read;
# their pinned SHAs come from submodule status instead, so a submodule bump
# invalidates the receipt too.
GATE-FINGERPRINT = { git ls-files -z -c -o --exclude-standard \
    | LC_ALL=C sort -z | xargs -0 $(GATE-SHA) 2>/dev/null; \
    git submodule status --recursive 2>/dev/null; } \
  | $(GATE-SHA) | cut -d' ' -f1
GATE-SHA = $$(command -v sha256sum >/dev/null 2>&1 && echo sha256sum || echo "shasum -a 256")

# -i ignores failures outright; -k runs on past them and leaves a later target's
# success as the last thing in the log. Both turn the gate into decoration. This
# has to refuse at PARSE time: -i ignores the failure of a recipe line, including
# a guard's own, so a guard inside the recipe is itself ignored and the gate runs.
# make groups SHORT flags into the first word of MAKEFLAGS with no leading dash
# ("ik"); long options stay separate words. Read the first word only when it is
# that group, or --no-print-directory matches a search for "i".
MAKE-SHORT-FLAGS := $(filter-out -%,$(firstword $(MAKEFLAGS)))
ifneq (,$(filter test ci ci-shard gate-run-test gate-run-ci gate-run-ci-shard,$(MAKECMDGOALS)))
ifneq (,$(findstring i,$(MAKE-SHORT-FLAGS)))
$(error make -i ignores failures, so the gate cannot fail — drop -i)
endif
ifneq (,$(findstring k,$(MAKE-SHORT-FLAGS)))
$(error make -k runs past failures, so the log's last line is not the verdict — drop -k)
endif
endif

# $(1) = gate name, $(2) = target list.
# The `+` on the sub-make hands the jobserver down; without it the sub-make runs
# -j1 and a parallel gate silently serializes.
define run-gate
@rm -f '$(GATE-RECEIPT)'
+@if $(MAKE) --no-print-directory gate-run-$(1); then \
  mkdir -p target; \
  { echo "gate: $(1)"; \
    echo "tree: $$($(GATE-FINGERPRINT))"; \
    echo "head: $$(git rev-parse HEAD 2>/dev/null || echo none)"; \
    echo "targets: $(2)"; } > '$(GATE-RECEIPT)'; \
  echo "OK: $(1) gate passed ($(words $(2)) targets)"; \
else \
  st=$$?; \
  echo "FAILED: $(1) gate did not complete — targets after the failure never ran,"; \
  echo "        so nothing here is evidence the rest of the gate passes."; \
  exit $$st; \
fi
endef

# Full gate (dev machine). Includes the self-host byte-fixpoint, which only holds
# on the same Chez that minted the seed.
test:
	$(call run-gate,test,$(TEST-GATES))

# CI gate: behavior only, without selfhost (jolt-8479: it once compared a seed
# minted on one Chez with a rebuild on another). The seed is now minted on the
# Chez that runs the gate, so selfhost holds anywhere; `test` runs it.
ci:
	$(call run-gate,ci,$(CI-GATES))

# The CI gate on bionic (Android/Termux, #943), which tests.yml runs inside
# termux/termux-docker through ci/termux-build.sh. It is now the CI gate: the
# ten gates that used to be skipped here (jolt-rcz9) all pass on bionic — the
# charset layer finds libiconv, the provisioned kernel is PIC, CTS matches its
# baseline, and the fixtures that asserted off-Android behavior branch on the
# platform.
bionic-ci:
	$(call run-gate,bionic-ci,$(CI-GATES))

# Gates that judge a constant-factor timing ratio, run on their own once every
# other gate of the run has finished. Under make -j they shared a 4-core runner
# with the rest of the gate list, and a neighbour's burst landing on one arm
# moved a ratio by 1.5-3x: over 134 CI jobs (2026-11-03..04) fastpathratio put
# a row over its ceiling in 9, 7 of them x86, with no step change in any row and
# the same commit's other run passing where there was one. A quiet machine reads
# well inside every ceiling. stdlibratio is the same kind of gate and failed
# the same way beside its shard (clojure.string/blank? 1.74 against 1.3, the same
# commit's rerun 0.95; jolt-h1d). pmoverhead is the same kind again: beside its
# shard it read 0.65-1.87 for a ratio quiet runs put at 1.05-1.15. A scaling
# gate (n vs 4n of the same work) is not listed: interference moves both of its
# arms alike.
# gambitunbound is listed for memory, not timing: its gsc -target js compile of
# the whole boot peaks at ~14GB on the 16GB runner (main and branches alike,
# measured 2026-11-24), so a neighbour's binary build landing on that peak ran
# the runner out of memory and GitHub reported it lost, with no log.
QUIET-GATES := fastpathratio stdlibratio specializeratio pmoverhead gambitunbound

# Gates a pull request does not run; main runs them on every push, so a change
# that breaks one shows on main's next run instead of on the PR. In the
# month to 2026-12-02 (300 failed runs mined) these were either never the
# failure, or failed as often on unrelated branches and on main as anywhere —
# noise that held PRs. The QUIET-GATES are here too: they run one at a time
# at the end of a shard, so on a PR they cost more wall time than any other
# gate, and fastpathratio was the most frequent single failure in that month
# (21 runs, 4 of them main). gambitunbound failed on branches that never
# touched the Gambit backend (14GB peak, see above).
PR-SKIP-GATES := $(QUIET-GATES)
# Runs the QUIET-GATES of $(1) one at a time. -j1 takes the sub-make off the
# jobserver, so nothing else this make started is running beside them.
# GATE-BOOT-BUILT=1 tells that sub-make the run before it built the dev boot
# cache: as a second make it would build it again, 30-46 s alone at the end of
# three of the four shards in the CI run of v0.8.36.
define run-quiet
+@$(if $(filter $(QUIET-GATES),$(1)),$(MAKE) --no-print-directory -j1 GATE-BOOT-BUILT=1 $(filter $(QUIET-GATES),$(1)),:)
endef

# The prerequisite-only targets the wrappers drive. Not meant to be run directly:
# they pass silently, which is the thing the wrappers exist to prevent.
gate-run-test: $(TEST-GATES)
gate-run-ci: $(filter-out $(QUIET-GATES),$(CI-GATES))
	$(call run-quiet,$(CI-GATES))
gate-run-bionic-ci: $(filter-out $(QUIET-GATES),$(CI-GATES))
	$(call run-quiet,$(CI-GATES))

# A gate run builds the gate boot image before any gate starts. 104 of the
# CI-GATES are Chez scripts that boot the runtime through gate-boot.ss, 119
# boots between them, and with no fresh target/dev/gate.so each one loads the
# runtime from source: 12.7 s against 0.8 s (M-series, 2026-12-24). Nothing
# built the image unless the run held gatebootsmoke, so in the 4-shard CI run
# of v0.8.36 those gates had a median of 1 s in the shard that held it and
# 19-22 s in the other three. The build is ~45 s, once per run.
# Only for a whole run: one gate run by hand boots from source sooner than it
# could build the image (see gateboot). The SEED-FREE gates stay out, so a
# static check still asks for no Chez.
ifneq (,$(filter gate-run-ci gate-run-bionic-ci gate-run-ci-shard,$(MAKECMDGOALS)))
GATEBOOT-USERS := $(filter-out $(SEED-FREE) gateboot,$(CI-GATES))
$(GATEBOOT-USERS): | gateboot
endif

# One shard of a gate, so CI can run a gate as parallel jobs. SHARD-SET is test
# (selfhost plus CI-GATES) or ci (CI-GATES alone, what bionic-ci runs), and
# SHARD of SHARDS takes every SHARDS-th gate of that set's sorted list, so the
# shards between them run every gate exactly once and a gate added to CI-GATES
# lands in some shard without anyone listing it. `make ci-shard-list` prints a
# shard's gates. A shard is not the gate: it leaves no receipt, and gate-status
# keeps saying NOT GATED.
SHARD ?= 1
SHARDS ?= 1
SHARD-SET ?= test
# SHARD-TIER=pr leaves out PR-SKIP-GATES: what a pull request runs (ci/plan.sh
# decides). full, the default, is what a push to main and a merge group run.
SHARD-TIER ?= full
# SHARD-PR-KEEP: comma-separated PR-SKIP-GATES the pr tier runs anyway, because
# the PR touches what they measure (ci/plan.sh prgates). Commas, so the list
# passes through the Termux harness's sh -c as one word.
SHARD-PR-KEEP ?=
shard-comma := ,
SHARD-PR-SKIP = $(filter-out $(subst $(shard-comma), ,$(SHARD-PR-KEEP)),$(PR-SKIP-GATES))
SHARD-POOL = $(sort $(filter-out ci $(if $(filter pr,$(SHARD-TIER)),$(SHARD-PR-SKIP)),$(if $(filter ci,$(SHARD-SET)),$(CI-GATES),$(TEST-GATES) $(CI-GATES))))
SHARD-GATES = $(shell printf '%s\n' $(SHARD-POOL) | sh tools/shard-gates.sh '$(SHARD)' '$(SHARDS)' '$(SHARD-WEIGHTS)' '$(QUIET-GATES)' 4)
# What each gate cost in CI, seconds, for the deal above. The deal used to be
# every SHARDS-th name of the sorted list, which put selfhost, certify, cts and
# sci in one shard: it ran 27-38 minutes while another finished in 10-15. Refresh
# it from a run's "gate times" lines (each shard prints its own) when a gate's
# cost moves a lot; a stale or missing line only unbalances, it never drops a gate.
SHARD-WEIGHTS := ci/gate-times.txt
# Each shard times its gates (GATE-TIMING=1, which reaches the quiet sub-make
# too): their recipe lines run through tools/gate-timer.sh,
# which appends "<gate> <seconds>" per line to GATE-TIMES, and ci-shard prints
# the per-gate sums when it finishes, pass or fail.
#
# A shard also builds the dev boot cache before any of its gates starts. Most
# gates drive bin/jolt, and with no fresh target/dev/flat.so every bin/jolt
# call compiles the runtime from source (~10 s, more on a loaded runner). A
# fresh CI checkout has none, and only a shard that happened to hold
# devbootsmoke built it, so in the others systemstreams (~80 calls) took 20
# minutes and aotcachesmoke 23. devboot costs ~70 s, once per shard.
GATE-TIMES := $(CURDIR)/target/gate-times
ifeq (1,$(GATE-TIMING))
$(SHARD-GATES): SHELL = /bin/sh $(CURDIR)/tools/gate-timer.sh $@ $(GATE-TIMES)
ifneq (1,$(GATE-BOOT-BUILT))
$(filter-out submodules,$(SHARD-GATES)): | devboot
endif
endif
ci-shard:
	@case '$(SHARD-SET)' in test|ci) ;; *) echo "ci-shard: SHARD-SET must be test or ci, not '$(SHARD-SET)'"; exit 2;; esac
	@case '$(SHARD-TIER)' in full|pr) ;; *) echo "ci-shard: SHARD-TIER must be full or pr, not '$(SHARD-TIER)'"; exit 2;; esac
	@if ! [ '$(SHARDS)' -ge 1 ] 2>/dev/null || ! [ '$(SHARD)' -ge 1 ] 2>/dev/null || [ '$(SHARD)' -gt '$(SHARDS)' ]; then \
	  echo "ci-shard: need 1 <= SHARD <= SHARDS, got SHARD=$(SHARD) SHARDS=$(SHARDS)"; exit 2; fi
	@echo "ci-shard: $(SHARD-SET) ($(SHARD-TIER) tier) shard $(SHARD)/$(SHARDS), $(words $(SHARD-GATES)) of $(words $(SHARD-POOL)) gates"
	@mkdir -p target && rm -f '$(GATE-TIMES)'
	+@if $(MAKE) --no-print-directory gate-run-ci-shard GATE-TIMING=1; then \
	  $(MAKE) --no-print-directory gate-times; \
	  echo "OK: $(SHARD-SET) shard $(SHARD)/$(SHARDS) passed ($(words $(SHARD-GATES)) targets)"; \
	else \
	  st=$$?; \
	  $(MAKE) --no-print-directory gate-times; \
	  echo "FAILED: $(SHARD-SET) shard $(SHARD)/$(SHARDS) did not complete — targets after the failure never ran,"; \
	  echo "        so nothing here is evidence the rest of the shard passes."; \
	  exit $$st; \
	fi
gate-run-ci-shard: $(filter-out $(QUIET-GATES),$(SHARD-GATES))
	$(call run-quiet,$(SHARD-GATES))
ci-shard-list:
	@printf '%s\n' $(SHARD-GATES)
# The last shard's per-gate seconds, heaviest first, in SHARD-WEIGHTS' format.
# A prerequisite such as testbin is timed under its own name, once.
gate-times:
	@echo "gate times (seconds, this shard):"
	@if [ -f '$(GATE-TIMES)' ]; then \
	  awk '{ s[$$1] += $$2 } END { for (g in s) print g, s[g] }' '$(GATE-TIMES)' | sort -k2,2nr -k1,1; fi

# Is THIS working tree covered by a complete gate run? A subset run leaves the
# receipt absent (the wrapper clears it) and any edit since changes the tree hash.
gate-status:
	@if [ ! -f '$(GATE-RECEIPT)' ]; then \
	  echo "NOT GATED: no receipt — run 'make test'"; exit 1; fi
	@recorded=$$(sed -n 's/^tree: //p' '$(GATE-RECEIPT)'); \
	 current=$$($(GATE-FINGERPRINT)); \
	 if [ "$$recorded" != "$$current" ]; then \
	   echo "NOT GATED: tree changed since the last full gate run"; \
	   echo "  receipt: $$(sed -n 's/^gate: //p' '$(GATE-RECEIPT)') at $$(sed -n 's/^head: //p' '$(GATE-RECEIPT)')"; \
	   exit 1; \
	 fi; \
	 echo "GATED: $$(sed -n 's/^gate: //p' '$(GATE-RECEIPT)') gate passed on this exact tree"

# Self-host fixpoint: bootstrap.ss run from the pinned stage0 converges to the
# seed the tree runs on (host/chez/selfcheck.sh says why from stage0).
selfhost:
	@sh host/chez/selfcheck.sh

# Value-model unit tests (nil/truthiness/collections on Chez).
values:
	@$(CHEZ) --script test/chez/values-test.ss

# A double's printed form: number-print.ss's flonum fast path (short decimals)
# against the host's shortest digits, pinned Double.toString text, and the fast
# path's speed as a ratio of the host path's in one process. fx-digits-width
# checks the digit helpers' 30-bit build (#2068): no multiply-shift divide there.
flonumprint:
	@$(CHEZ) --script test/chez/flonum-print-test.ss
	@$(CHEZ) --script test/chez/fx-digits-width-test.ss

# Record predicates/accessors/mutators/constructors are open-coded: the
# define-record-type in scheme-adapter-runtime.ss binds them as syntax over the
# constant rtd. The gate pins the expansion shape and the semantics kept.
recordinline:
	@$(CHEZ) --script test/chez/record-inline-test.ss

# The hash engine's VALUES, pinned to JVM Clojure. hasheq.ss gets tuned for speed
# (its 32-bit leaf helpers are macros so they inline), and a tuning pass that
# changes a hash VALUE rather than its cost fails nothing until a hash crosses the
# JVM boundary — so the goldens are literal here, plus a flat-vs-layered mixer
# sweep over every length and char class.
hasheq:
	@$(CHEZ) --script test/chez/hasheq-test.ss

# The same suites again with the hash engine's NARROW arms selected. hasheq.ss
# and collections.ss compute in the Java int window, which is fixnum on a 64-bit
# Chez and bignum on a 32-bit one (tpb32l, the pb/WASM build), so each operator
# has a generic exact-integer twin that only a 32-bit host would otherwise ever
# run. JOLT_NARROW_HASH=1 forces that arm at expand time here, which puts the
# generic twins under the JVM-pinned hash goldens, the value-model suite and the
# transient HAMT suite on ordinary hardware. Slower than `hasheq`: the knob is
# read during expansion, so gate-boot has to compile the preamble from source.
# flonum-print-narrow runs number-print.ss's narrow double printer under 30-bit
# checked fixnum ops against the wide one (it sets the knob itself).
narrowhash:
	@JOLT_NARROW_HASH=1 $(CHEZ) --script test/chez/hasheq-test.ss
	@JOLT_NARROW_HASH=1 $(CHEZ) --script test/chez/values-test.ss
	@JOLT_NARROW_HASH=1 $(CHEZ) --script test/chez/transient-test.ss
	@$(CHEZ) --script test/chez/flonum-print-narrow-test.ss

# Fibers R1 (epic jolt-nvpr.2): the fiber primitive + single-carrier scheduler
# behind the CONTRACT.txt coroutines tier. Correctness (round trip, completion,
# per-fiber raise isolation, round-robin order, deep-stack yield) plus the
# pinned numbers (spawn < 5us, switch < 100ns, per-fiber live < 8KB by R0's
# corrected absolute-live-bytes measurement). Detection-free, no jolt boot.
# fibers-state-test.ss is the R2 dynamic-slice gate (per-fiber bindings/ns/txn;
# loads rt.ss for the real thread parameters).
# fibers-chan-test.ss is the R3 waiter-protocol gate (fiber <! / >! over the
# existing channel handlers; loads rt.ss for the real async.ss channels).
# fibers-go-test.ss is the R4 gate (epic jolt-nvpr.5): go on fibers via the
# *go-backend* opt-in (sections 1-3 through the compiler), and alts! as a wait
# set (sections 4-7 through the host seam; the :default check loads the
# overlay).
# fibers-lock-test.ss is the object-monitor gate (jolt-3a87): `locking` and the
# bare monitor-enter/monitor-exit halves across a fiber switch. A monitor is the
# one lock in the runtime that wraps user code, so neither half of locks.ss's
# premise — short regions, never spanning a park — holds for it.
# fibers-interrupt-test.ss is the interrupt gate: jolt.fibers/interrupt! raises
# a throwable in another fiber wherever it is -- spinning, parked on a channel or
# a deref, a CPS'd go body -- and an abandoned channel wait swallows no value.
# async-io-thread-test.ss is the io-thread gate (jolt-579): core.async's third
# carrier. It runs with the pool pinned to ONE carrier, which is what makes "8
# bodies parked at the same time, all of them resuming" mean that a fiber released
# its carrier rather than held it.
# The WSAPoll backend jolt.io-poller uses on Windows, run on POSIX: with
# JOLT_IO_POLLER=poll the poller is the poll(2) one, which is the same code over
# the same contract (native/c-poll is poll there and WSAPoll on Windows). So the
# Windows backend's parking, wake channel, cancel and timed waits are exercised
# by every POSIX gate run, not only on a Windows runner.
fiberspoll:
	@JOLT_IO_POLLER=poll $(CHEZ) --script host/chez/cli.ss test/chez/poll-backend-active.clj
	@JOLT_IO_POLLER=poll $(CHEZ) --script test/chez/fibers-io-test.ss
	@out="$$(JOLT_IO_POLLER=poll $(CHEZ) --script host/chez/cli.ss test/chez/socket-test.clj 2>&1)"; \
	  if printf '%s' "$$out" | grep -q 'SOCKET-TEST OK'; then echo "fiberspoll: socket-test OK"; \
	  else printf '%s\n' "$$out" | tail -40; echo "fiberspoll: socket-test FAILED"; exit 1; fi
	@JOLT_IO_POLLER=poll $(CHEZ) --script host/chez/cli.ss test/chez/win-parity-smoke.clj
	@JOLT_IO_POLLER=poll $(CHEZ) --script host/chez/cli.ss test/chez/poller-registration.clj
	@JOLT_IO_POLLER=poll $(CHEZ) --script host/chez/cli.ss test/chez/poller-retirement.clj
	@JOLT_IO_POLLER=poll $(CHEZ) --script host/chez/cli.ss test/chez/poller-direct.clj

fibers:
	@$(CHEZ) --script test/chez/fibers-test.ss
	@$(CHEZ) --script test/chez/fibers-state-test.ss
	@$(CHEZ) --script test/chez/fibers-chan-test.ss
	@$(CHEZ) --script test/chez/fibers-go-test.ss
	@$(CHEZ) --script test/chez/go-backend-default-test.ss
	@$(CHEZ) --script test/chez/fibers-pool-test.ss
	@$(CHEZ) --script test/chez/fibers-io-test.ss
	@$(CHEZ) --script test/chez/fiber-force-test.ss
	@$(CHEZ) --script test/chez/collect-safe-syscall-test.ss
	@$(CHEZ) --script test/chez/fibers-process-io-test.ss
	@$(CHEZ) --script test/chez/fibers-sm-test.ss
	@$(CHEZ) --script test/chez/fibers-preempt-test.ss
	@$(CHEZ) --script test/chez/fibers-lock-test.ss
	@$(CHEZ) --script test/chez/fibers-monitor-test.ss
	@$(CHEZ) --script test/chez/fibers-interrupt-test.ss
	@$(CHEZ) --script test/chez/async-io-thread-test.ss
	@out="$$($(CHEZ) --script host/chez/cli.ss test/chez/sync-classes-test.clj 2>&1)"; \
	  if printf '%s' "$$out" | grep -q 'SYNC-CLASSES-TEST OK'; then echo "fibers: sync-classes-test OK"; \
	  else printf '%s\n' "$$out" | tail -20; echo "fibers: sync-classes-test FAILED"; exit 1; fi
	@out="$$($(CHEZ) --script host/chez/cli.ss test/chez/async-executor-factory-test.clj 2>&1)"; \
	  if printf '%s' "$$out" | grep -q 'EXECUTOR-FACTORY-TEST OK'; then echo "fibers: async-executor-factory-test OK"; \
	  else printf '%s\n' "$$out" | tail -20; echo "fibers: async-executor-factory-test FAILED"; exit 1; fi

# The one (timeout ms) timer thread (jolt-pe84): a timeout closes on its own
# deadline however far away the pending ones are, and the thread is forked once.
# Both were broken by the same three lines — a sleep that left the timer off its
# condition variable dropped the wake for a nearer deadline, and a fork guard
# cleared before an idle wait forked a second immortal timer per call.
asynctimer:
	@$(CHEZ) --script test/chez/async-timer-test.ss

# The per-thread tick scheduler (host/chez/ticks.ss): clients keep their own
# cadence on one engine timer, a lone preemption stays a bare set-timer, and the
# state is per thread.
ticks:
	@$(CHEZ) --script test/chez/ticks-test.ss

# A nested run-interruptible extent restores the enclosing polling timer after
# normal return, exception, or interruption, without sharing ownership between
# application threads.
interruptnest:
	@$(CHEZ) --script test/chez/interrupt-nesting-test.ss

# An interrupt (run-interruptible's escape) swept across every check point of a
# monitor enter/body/exit, Object.wait, and jolt-with-mutex never leaves the
# monitor or the mutex held, nor this thread's counted-lock depth raised.
monitorescape:
	@$(CHEZ) --script test/chez/monitor-escape-test.ss

# The same sweep over the runtime's other winds and the back end's finally: an
# interrupt never skips a finally between its body and its cleanup, and never
# leaves a binding frame, *txn*, *out* or a lazy seq's claim behind.
windescape:
	@$(CHEZ) --script test/chez/wind-escape-test.ss

# The dynamic-var binding stack (jolt-3bo): lookup cost against binding DEPTH and
# against the number of vars in one frame, push/pop throughput, and the two
# workloads the trade-off is judged on — N nested fn literals (deep) and a real
# namespace compile (wide and shallow). Opt-in, NOT part of make ci.
dynbench:
	@sh bench/dyn-binding/run.sh

# Fibers R6 (jolt-nvpr.7): the :thread vs :fiber benchmark harness. Opt-in and
# NOT part of the gate — benchmarks do not belong in CI. Runs each measurement
# phase as a subprocess and prints the comparison table; like aba.sh it is
# blind to dev mode (every phase runs the runtime from source).
fibersbench:
	@sh bench/fibers/run.sh

# R0-residue probes (jolt-nvpr.10): the size of a fiber with REAL frames, and
# memory under fiber churn. Opt-in like fibersbench, NOT part of make ci.
fibersresidue:
	@$(CHEZ) --script bench/fibers/residue.ss
	@$(CHEZ) --script bench/fibers/churn.ss

# Corpus conformance vs JVM-sourced expecteds, with and without tracing, and as a
# release build compiles each row: typed as a whole, direct-linked and inlined.
corpus:
	@$(CHEZ) --script host/chez/run-corpus.ss

corpustraced:
	@JOLT_TRACE=1 $(CHEZ) --script host/chez/run-corpus.ss

corpusbuilt:
	@JOLT_CORPUS_BUILT=1 $(CHEZ) --script host/chez/run-corpus.ss

# Host-specific cases on fresh caches and with the cache disabled.
unit:
	@cache=$$(mktemp -d); rc=0; \
	  JOLT_CACHE_DIR="$$cache" $(CHEZ) --script host/chez/run-unit.ss || rc=$$?; \
	  rm -rf "$$cache"; exit $$rc

unittraced:
	@cache=$$(mktemp -d); rc=0; \
	  JOLT_TRACE=1 JOLT_CACHE_DIR="$$cache" $(CHEZ) --script host/chez/run-unit.ss || rc=$$?; \
	  rm -rf "$$cache"; exit $$rc

unituncached:
	@JOLT_AOT_CACHE=0 $(CHEZ) --script host/chez/run-unit.ss

# The jolt half of the known-divergences :documented gate: every entry's :check
# must render exactly its recorded :jolt value, its :jvm and :jolt must differ,
# and an entry with no :check fails. certify.clj runs the JVM half against
# reference Clojure; this half needs no JVM, so it lives in `ci`.
# `make documented-record` prints what jolt currently answers, for recording a
# new entry. Run `make certify` for the JVM side through the pinned oracle.
documented:
	@$(CHEZ) --script host/chez/run-documented.ss

documented-record:
	@$(CHEZ) --script host/chez/run-documented.ss --record

# Real-CLI smoke over bin/jolt.
# The CLI and build gates spawn a jolt process per case; a prebuilt binary boots
# ~10x faster than script mode (0.14s vs 1.5s) and builds an app ~5x faster, so
# they take this as a prerequisite. JOLT_BIN=bin/jolt forces script mode.
#
# Rebuilt only when something it bakes in is newer than the binary. It used to
# rebuild unconditionally, which is free under `make -j ci` (one shared node in
# the graph) but charged every single-gate run 18s — enough to make `make
# buildlibsmoke` slower with the prerequisite than without it. The staleness
# check covers the same inputs build-jolt.ss embeds: the runtime .ss files, the
# install roots, and the launcher stub. JOLT_FORCE_TESTBIN=1 rebuilds anyway.
TESTBIN-INPUTS := host/chez jolt-core stdlib compatibility vendor/fs/src vendor/process/src vendor/cli/src vendor/grenadine/src vendor/grenadine-generated vendor/irregex vendor/mir
testbin:
	@if [ -n "$${JOLT_FORCE_TESTBIN:-}" ] || [ ! -x target/release/jolt ] || \
	   [ host/chez/mir-patches -nt target/release/jolt ] || \
	   [ -n "$$(find $(TESTBIN-INPUTS) -type f -newer target/release/jolt -print -quit 2>/dev/null)" ]; then \
	  $(CHEZ) --script host/chez/build-jolt.ss release target/release/jolt; \
	else \
	  echo "testbin: target/release/jolt up to date"; \
	fi

smoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/smoke.sh

# An escaping throw names the Clojure fn, file and line it came from — including
# when TCO erased the frame — and every exception class inherits the Throwable
# method surface.
tracesmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/trace-smoke.sh

# What a user READS when jolt rejects their program: message, position, ex-data,
# trace and exit status, pinned per case as golden files under test/errors. Every
# other gate asserts that a bad program is rejected; this one asserts what the
# report then says. Regenerate deliberately with:
#   sh host/chez/error-report-check.sh generate
errorreport: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/error-report-check.sh

# Every diagnostic kind the sources raise is registered in
# test/conformance/error-kinds.edn, and every registered kind is still raised.
# Both directions: an unregistered kind is an error with no documented meaning,
# and a registry entry nothing raises is a doc rotting into decoration.
errorkinds:
	@sh host/chez/error-kinds-check.sh

# The IR schema validator (JOLT_IR_VALIDATE) reports no problems on real code.
irvalidate:
	@sh host/chez/ir-validate-smoke.sh

# Every var the minted seed defines exists after the seed loads. The seed's
# forms are emitted guard-wrapped so the MINT can skip one that fails to compile
# (remint.sh fails on a nonzero skip count); the same guard is in the emitted
# text, so it equally swallows a form that raises when the seed LOADS, and that
# half went unchecked -- the var never appears and every read of the name gets
# the truthy unbound sentinel (jolt#879). Run twice: the two compiler trace flags
# are read in such defs, and each run pins them against its own environment, so
# neither "always on" nor "always off" passes both arms.
seeddefs:
	@$(CHEZ) --script host/chez/run-seed-defs.ss
	@JOLT_WP_TRACE=1 JOLT_IR_VALIDATE=1 $(CHEZ) --script host/chez/run-seed-defs.ss

# The build-driving gates take testbin for the same reason smoke and cts do,
# only more so: a `jolt build` costs ~2.5s through the prebuilt binary and
# ~12.5s through the source-mode driver, and buildsmoke alone drives 26 of them
# (343s -> 78s measured). Under `make -j ci` the one testbin build is shared
# with smoke/cts/aotcachesmoke. buildsmoke keeps an explicit bin/jolt build at
# the end so the source-mode driver stays gated; JOLT_BIN=bin/jolt forces the
# whole gate back to script mode.

# `jolt build` produces a working standalone binary.
buildsmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/build-smoke.sh

embeddedresources: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/embedded-resource-smoke.sh
	@set -e; for mode in --url --resource-url --jar-full --jar-base --fs-full --files-full --archive-lifecycle; do \
		JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/embedded-java-smoke.sh "$$mode"; \
	done
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh test/chez/embedded-resource-oracle.sh

# Building the same sources twice gives every compiled unit identical text, the
# ground profile-guided builds stand on (RFC 0015 P1).
reprobuildsmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/repro-build-smoke.sh

# A namespace whose emission the build cache supplies has the text it would have
# been emitted with, after each kind of edit and across build modes (#2401).
emitcachesmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/emit-cache-smoke.sh

# `jolt build --profile-gen` / `--profile-use`: Chez block profiles round trip,
# never share a cache entry with plain units, and a profile that does not fit
# fails naming the unit (RFC 0015 P2).
profilebuildsmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/profile-build-smoke.sh

# `jolt build --library` produces a shared object callable from C/C++/Rust.
buildlibsmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/build-lib-smoke.sh

# `jolt build` cc-links a :jolt/native :static archive into the binary (the
# default), and --dynamic keeps the runtime load-shared-object path.
staticnativesmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/static-native-smoke.sh

# Every binary kind registers its linked zlib as jolt_z_* (java.util.zip binds
# those names) and none exports zlib's own names on Linux.
zlibregistersmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/zlib-register-smoke.sh

# A zlib a built app loads through :jolt/native does not change the zlib
# java.util.zip uses.
zlibnativesmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/zlib-native-smoke.sh

# The runtime runs no program off PATH to answer about its own process:
# (System/getenv) as a map, the environment a ProcessBuilder child inherits and
# os.version hold with PATH empty (they used to spawn `env -0`, `sw_vers` and
# `uname -r`). shelloutcheck is the static half of the same rule.
noexecsmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/no-external-programs-smoke.sh

# tools/ns_audit.clj reports the (ns ...) forms ns refuses, without loading them.
nsaudit: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/ns-audit-check.sh

# clj-kondo over what jolt ships, with tools/clj-kondo-ci.edn. Its own CI job, since
# the gate list runs where clj-kondo is not installed. jolt-core/clojure is left out:
# it defines clojure.core, which clj-kondo reads against its own model of the same
# names, so a deftype method named count reads as a call to core's.
kondocheck:
	@clj-kondo --cache false --config tools/clj-kondo-ci.edn --fail-level error \
	  --lint stdlib compatibility jolt-core/jolt tools

# Duplicate native symbol detection (issue #731): a declared :jolt/native that
# carries its own static copy of another's code — raygui linked against
# libraylib.a — used to go inert with no error. Pins that the footgun build is
# reported AND that a correctly linked one is not.
ffidupsym:
	@sh host/chez/ffi-duplicate-symbol-smoke.sh

# A native that is on disk but fails to load (its own dependency is missing)
# is reported as that, with the loader's reason — not as "not found" (#1127).
ffiloadfail:
	@sh host/chez/ffi-load-failure-smoke.sh

# OPT-IN: jolt.mvn-http cert-verifying HTTPS fetch against Central + Clojars.
# Not in `make test` — needs network + a working system OpenSSL.
httpsfetch:
	@sh host/chez/https-fetch-smoke.sh

# OPT-IN: replay third-party libraries' own clojure.test suites and compare the
# tallies against test/conformance/libs/manifest.edn. Not in `make test` — needs
# the upstream library checkouts ($JOLT_CONFORMANCE_LIBS, default
# conformance-libraries beside the main checkout), which are not vendored, and
# fails without them. `make libconformance LIBS="malli honeysql"` runs a subset,
# without the Migratus check. See test/conformance/libs/README.md.
libconformance: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" \
	 JOLT_NO_USER_DEPS=1 target/release/jolt run test/conformance/libs/run.clj $(LIBS)
	@[ -n "$(LIBS)" ] || \
	 JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/embedded-migratus-upstream-smoke.sh

# OPT-IN: differential fuzzing against JVM Clojure. Generates forms from a
# seed, runs each on jolt and on the oracle certify uses (the Clojure and JDK
# test/conformance/profile.edn pins), and prints every high-severity divergence
# that is neither documented (known-divergences.edn) nor already filed upstream;
# exits 1 when there is one. Not in `make test` — needs the clojure launcher and
# the pinned JDK, and is a search, not a pinned suite. Record in target/fuzz/.
#   make fuzz FUZZ_SEED=7 FUZZ_BATCHES=20       ; a different or longer campaign
#   make fuzz FUZZ_CMD=shrink                   ; minimal forms for the last run
# See test/conformance/fuzz/README.md. `make fuzzcheck` runs its self-tests.
FUZZ_CMD ?= fuzz
FUZZ_SEED ?= 1
FUZZ_BATCHES ?= 4
FUZZ_SIZE ?= 400
FUZZ_PARALLEL ?= 4
fuzz: testbin
	@if [ "$(FUZZ_CMD)" = fuzz ]; then \
		sh test/conformance/fuzz/run.sh fuzz :seed $(FUZZ_SEED) :batches $(FUZZ_BATCHES) :size $(FUZZ_SIZE) :parallel $(FUZZ_PARALLEL); \
	else sh test/conformance/fuzz/run.sh $(FUZZ_CMD); fi

fuzzcheck: testbin
	@sh test/conformance/fuzz/run.sh selftest

# OPT-IN: time the same library suites per test on jolt and on JVM Clojure, and
# list the tests more than JOLT_LIBPERF_THRESHOLD (default 5) times slower on
# jolt. Needs the checkouts and a `clojure` CLI. Report in target/libperf/.
# `make libperf LIBS="malli honeysql"` runs a subset.
libperf: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" \
	 JOLT_NO_USER_DEPS=1 target/release/jolt run test/conformance/libs/timing.clj $(LIBS)

# jolt.mvn-http pure-function tests (URL/redirect/header/body parsing). No
# network, no OpenSSL — runs in the default gate.
mvnhttp:
	@bin/jolt run test/mvn_http_test.clj

# Reading a source file form by form off a java.io reader must cost time LINEAR
# in the source. It was quadratic until v0.7.7 (37s to read clojure/core.clj,
# against the JVM's 0.06s) and nothing caught it, because the corpus rows about
# reading are all about the VALUES a read produces. Asserts the 1x-vs-4x ratio
# measured inside ONE process, so it judges the shape and not the machine.
# Takes the built binary: script mode would measure the same ratio far slower.
readscaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/read_scaling_test.clj

# Lazy realization walks past what it has consumed in constant memory, as the
# JVM does (test/lazy_retention_test.clj): each case in its own process under a
# 256MB ceiling, so one that runs out cannot mask the next. A run of skips used
# to become a recursion pinning the whole run (lazy-bridge.ss, and ^:once thunks
# in backend emit-fn).
lazyretain: testbin
	@t=test/lazy_retention_test.clj; j=target/release/jolt; fails=0; n=0; \
	 for c in $$(JOLT_NO_USER_DEPS=1 $$j run $$t); do for m in run script; do \
	   n=$$((n + 1)); \
	   out=$$(JOLT_NO_USER_DEPS=1 JOLT_MAX_HEAP=256m timeout 60 $$j $$m $$t $$c 2>&1 | tail -1); \
	   case "$$out" in "$$c ok") ;; *) fails=$$((fails + 1)); echo "FAIL lazyretain: jolt $$m, $$c: $${out:-timed out}";; esac; \
	 done; done; \
	 [ "$$fails" = 0 ] || exit 1; \
	 echo "lazyretain: $$n cases in constant memory under a 256MB heap"

# The stack depth limit (rt.ss jolt-install-stack-limit!): runaway recursion
# throws java.lang.StackOverflowError instead of growing the heap until the
# kernel kills the process, legitimately deep recursion still runs, and
# JOLT_STACK_LIMIT sets, disables (-1) or is refused by name. The Scheme half
# pins what a process cannot reach on every host (the default's rlimit
# precedence; macOS will not set RLIMIT_AS).
stacklimit: testbin
	@$(CHEZ) --script test/chez/stack-limit-test.ss
	@sh test/chez/stack-limit-smoke.sh target/release/jolt

# What a process holds beyond its data (test/chez/footprint-test.sh): no boot
# chunk pinned near-empty on a patched kernel (chez-patches/0002), the embedded
# boot arrays in a read-only section (madvise dirtied them in writable data), and
# a GC live baseline measured after a collection rather than over the boot's
# garbage.
footprint: testbin
	@sh test/chez/footprint-test.sh target/release/jolt "$(CHEZ)"

# java.lang.ref.Cleaner (host/chez/java/cleaner.ss): a live referent keeps its
# action registered even when the Cleanable is dropped, clean runs it once
# however explicit and GC-driven cleaning race, and a throwing or blocked
# action leaves the shared daemon and later collections working. Under
# JOLT_GC_POLICY=chez too, whose collections wake it as the policy's do. The
# daemon is forked dormant: only register puts the process on its
# multi-threaded path.
cleaner:
	@$(CHEZ) --script host/chez/cli.ss test/chez/cleaner-test.clj
	@JOLT_GC_POLICY=chez $(CHEZ) --script host/chez/cli.ss test/chez/cleaner-stock-policy.clj
	@$(CHEZ) --script test/chez/cleaner-mt-test.ss

# The nursery follows the collector's time share, bounded by the live set
# (rt.ss jolt-install-gc-policy!): a churning program grows it past the 16MB floor
# and no further than one checked probe past its live-set bound, the bound and
# the check on growth past it decide exactly on supplied readings (the decide
# mode; the fixed-cap policy grew the churn loop to 512MB+), a light program
# leaves it at the floor, and the JVM-named knobs take
# effect: JOLT_GC_TRIP_BYTES pins it, JOLT_MAX_NEW_SIZE caps it, JOLT_MAX_HEAP
# bounds the total heap (not only the live data) within the collector's working
# room -- 10%: Chez cannot compact in place, so a full collection over live data
# near the limit either copies (room for a second copy) or marks in place
# (fragments that cannot go back to the OS), and leaves out the boot image as
# -Xmx leaves out code (a 96m ceiling holds data beside a 93MB image) --
# JOLT_MAX_RAM_PERCENTAGE sets the heap ceiling, and a bad value is refused by
# name. The older generations' allowance and the nursery's bound are sized from
# the program's live set, not one carrying the boot image: data that dies in
# the oldest generation (a server's sessions) is collected within 64MB of the
# live set, not the image's size plus it. The churn loop's live reading is its
# last full collection's, which can land before the window is built and read a
# few MB, so the bound its nursery is checked against is never under the floor,
# as the policy's is. Each mode is its own process, since the policy is per process. The
# ceiling cases run under 196m: the room 256m left beside the 60MB boot image
# they were sized for, so they stay near the ceiling as the image grows.
# Recipes run under bash -e (.cache/makes/init.mk), so a capture whose process is
# meant to fail takes `|| true` and the check after it decides; without it the
# recipe exits there with no FAIL line (macOS's make 3.81 ignores .SHELLFLAGS,
# which is why it only showed on Linux).
gcpolicy: testbin
	@floor=16777216; t=test/gc_policy_test.clj; j=target/release/jolt; \
	 trip() { env JOLT_NO_USER_DEPS=1 "$$@" $$j run $$t churn 2>&1 | sed -n 's/^trip //p'; }; \
	 set -- $$(JOLT_NO_USER_DEPS=1 $$j run $$t churn 2>&1 | sed -n 's/^trip //p;s/^live //p'); churn=$${1:-}; live=$${2:-0}; \
	 light=$$(JOLT_NO_USER_DEPS=1 $$j run $$t light 2>&1 | sed -n 's/^trip //p'); \
	 pinned=$$(trip JOLT_GC_TRIP_BYTES=33554432); \
	 capped=$$(trip JOLT_MAX_NEW_SIZE=24m); \
	 echo "gcpolicy: churn $$churn (live $$live), light $$light, pinned $$pinned, max-new-size 24m -> $$capped"; \
	 [ -n "$$churn" ] && [ "$$churn" -gt "$$floor" ] || { echo "FAIL gcpolicy: a churning program kept the $$floor floor"; exit 1; }; \
	 [ "$$live" -gt 0 ] && [ "$$churn" -le $$(((live > floor ? live : floor) * 8)) ] || { echo "FAIL gcpolicy: a ~40MB-live loop grew its nursery to $$churn, past 8x its bound, the larger of its live set $$live and the $$floor floor (the bound is the live set at the default free ratio, never under the floor, and one checked growth past it reaches 8x)"; exit 1; }; \
	 paths=$$(JOLT_NO_USER_DEPS=1 JOLT_MAX_HEAP=off $$j run $$t decide 2>&1 | sed -n 's/^path //p' | paste -sd' ' -); \
	 echo "gcpolicy: nursery paths (MB) on supplied readings, 64MB live: $$paths"; \
	 [ "$$paths" = "over-target 16,32,64 paid 16,32,64,128 costlier 16,32,64,128,512,64 big-window 16,32,64,128,512" ] || { echo "FAIL gcpolicy: the live-set bound or the check on growth past it decided differently on the same readings: collection over the target stops at the 64MB bound, a doubling past it that pays is kept, one that costs more jumps once to 8x, then comes back and holds unless that paid"; exit 1; }; \
	 [ "$$light" = "$$floor" ] || { echo "FAIL gcpolicy: a light program left the floor ($$light)"; exit 1; }; \
	 [ "$$pinned" = "33554432" ] || { echo "FAIL gcpolicy: JOLT_GC_TRIP_BYTES did not pin the nursery ($$pinned)"; exit 1; }; \
	 [ -n "$$capped" ] && [ "$$capped" -le 25165824 ] || { echo "FAIL gcpolicy: JOLT_MAX_NEW_SIZE=24m did not cap the nursery ($$capped)"; exit 1; }; \
	 full=$$(JOLT_NO_USER_DEPS=1 $$j -e '(print (.maxMemory (Runtime/getRuntime)))'); \
	 tenth=$$(JOLT_NO_USER_DEPS=1 JOLT_MAX_RAM_PERCENTAGE=10 $$j -e '(print (.maxMemory (Runtime/getRuntime)))'); \
	 [ $$((tenth * 25 / 10)) -le $$((full + 1)) ] && [ $$((tenth * 25 / 10)) -ge $$((full - 4)) ] || { echo "FAIL gcpolicy: JOLT_MAX_RAM_PERCENTAGE=10 gave $$tenth against $$full at the default 25"; exit 1; }; \
	 errf=$$(mktemp); \
	 out=$$(JOLT_NO_USER_DEPS=1 JOLT_GC_LOG=1 JOLT_MAX_HEAP=196m $$j run $$t ceiling 2>"$$errf"); \
	 set -- $$(printf '%s\n' "$$out" | sed -n 's/^peak //p'); pk=$$1; mx=$$3; \
	 after=$$(sed -n 's/^gc: .* total \([0-9]*\)MB .*/\1/p' "$$errf" | sort -n | tail -1); rm -f "$$errf"; \
	 echo "gcpolicy: JOLT_MAX_HEAP=196m with ~100MB held -> total after collections $${after}MB, peak $$((pk / 1048576))MB, max $$((mx / 1048576))MB"; \
	 [ -n "$$after" ] && [ $$((after * 1048576 * 10)) -le $$((mx * 11)) ] || { echo "FAIL gcpolicy: a collection left the total heap at $${after}MB, more than 10% over JOLT_MAX_HEAP=196m: the ceiling bounds the TOTAL heap, as -Xmx does, within the collector's working room"; exit 1; }; \
	 [ -n "$$pk" ] && [ $$((pk * 10)) -le $$((mx * 11)) ] || { echo "FAIL gcpolicy: the total heap peaked at $$pk during collections, more than 10% over JOLT_MAX_HEAP=196m (v0.8.12 peaked 23% over)"; exit 1; }; \
	 fdir=$$(mktemp -d); \
	 for pad in 0 512 1024 2048 4096 8192; do \
	   set -- $$(cd "$$fdir" && JOLT_NO_USER_DEPS=1 JOLT_MAX_HEAP=196m "$(CURDIR)/$$j" run "$(CURDIR)/test/gc_ceiling_forced_test.clj" $$pad 2>&1 | sed -n 's/^peak //p'); pk=$$1; mx=$$3; \
	   echo "gcpolicy: a ceiling-forced full collection with ~140MB spread over the older generations, $${pad}KB more at boot -> peak $$(($${pk:-0} / 1048576))MB"; \
	   [ -n "$$pk" ] && [ $$((pk * 10)) -le $$((mx * 11)) ] || { rmdir "$$fdir"; echo "FAIL gcpolicy: the heap peaked at $${pk:-?} near the ceiling with $${pad}KB more at boot, more than 10% over JOLT_MAX_HEAP=196m: a collection under the ceiling copied more than the room left (a whole generation beside its sources; sa-collect-young!, sa-collect-tight; jolt-exoj)"; exit 1; }; \
	 done; rmdir "$$fdir"; \
	 set -- $$(JOLT_NO_USER_DEPS=1 JOLT_MAX_HEAP=96m $$j run $$t boot 2>&1 | sed -n 's/^boot held //p'); \
	 echo "gcpolicy: JOLT_MAX_HEAP=96m beside a $$(($${3:-0} / 1048576))MB boot image held $${1:-nothing}, totalMemory $$(($${7:-0} / 1048576))MB of maxMemory $$(($${5:-0} / 1048576))MB"; \
	 [ "$${1:-}" = 300000 ] && [ "$${5:-}" = 100663296 ] && [ $$(($${7:-0} * 10)) -le $$(($$5 * 11)) ] || { echo "FAIL gcpolicy: the ceiling counted the boot image: under JOLT_MAX_HEAP=96m a program could not hold ~50MB, or totalMemory went past maxMemory (the ceiling leaves the image out, as -Xmx leaves out code and metaspace)"; exit 1; }; \
	 small=$$(JOLT_NO_USER_DEPS=1 JOLT_MAX_HEAP=2m $$j -e '(dotimes [i 20] (count (mapv inc (range 20000)))) (println :ok)' 2>&1 | tail -1); \
	 bare=$$(JOLT_NO_USER_DEPS=1 JOLT_MAX_HEAP=2m $$j -e nil 2>&1; echo "exit $$?"); \
	 echo "gcpolicy: JOLT_MAX_HEAP=2m, the smallest ceiling: jolt -e nil -> $$bare, a modest -e -> $$small"; \
	 [ "$$bare" = "exit 0" ] && [ "$$small" = ":ok" ] || { echo "FAIL gcpolicy: jolt -e under JOLT_MAX_HEAP=2m, the floor the ceiling accepts, did not run (a collection during startup's own loading, whose live data passes 2MB for a moment, raised out of memory)"; exit 1; }; \
	 for h in 4 8 16 32 64; do \
	   set -- $$(JOLT_NO_USER_DEPS=1 JOLT_MAX_HEAP=$${h}m $$j run $$t invariant 2>&1 | sed -n 's/^invariant //p'); \
	   echo "gcpolicy: JOLT_MAX_HEAP=$${h}m, startup then holding data and churning: $${1:-?} readings broke totalMemory <= maxMemory or freeMemory <= totalMemory, largest total $$(($${5:-0} / 1024))KB"; \
	   [ "$${1:-}" = 0 ] || { echo "FAIL gcpolicy: under JOLT_MAX_HEAP=$${h}m Runtime reported a totalMemory over maxMemory or a freeMemory over totalMemory: $$*"; exit 1; }; \
	   [ $$h -lt 32 ] || [ "$${5:-0}" -lt "$${3:-0}" ] || { echo "FAIL gcpolicy: under JOLT_MAX_HEAP=$${h}m the total reached the ceiling ($$5): the total the policy holds counted the runtime's own memory again (gc-boot-overhead, the image in the reserve ratio or the pressure)"; exit 1; }; \
	 done; \
	 set -- $$(JOLT_NO_USER_DEPS=1 $$j run $$t refresh 2>&1 | sed -n 's/^growth //p'); \
	 echo "gcpolicy: older generations' allowance with ~100MB held $$(($${1:-0} / 1048576))MB, after dropping it and System/gc $$(($${2:-0} / 1048576))MB"; \
	 [ -n "$${2:-}" ] && [ "$$1" -gt $$((67108864 + 16777216)) ] && [ "$$2" = 67108864 ] || { echo "FAIL gcpolicy: System/gc did not re-measure the live set the older generations' allowance is sized from"; exit 1; }; \
	 set -- $$(JOLT_NO_USER_DEPS=1 JOLT_GC_TRIP_BYTES=16777216 $$j run test/gc_old_growth_test.clj 2>&1 | sed -n 's/^allowance //p;s/^sessions //p'); al=$${1:-0}; pk=$${2:-0}; lv=$${3:-0}; past=$${4:-0}; \
	 echo "gcpolicy: sessions that die in the oldest generation, 16MB nursery: allowance $$((al / 1048576))MB, heap peaked $$(((pk - lv) / 1048576))MB over the $$((lv / 1048576))MB live, $$(((past - lv) / 1048576))MB over it and the allowance then"; \
	 [ "$$al" = 67108864 ] || { echo "FAIL gcpolicy: a near-empty program's older-generation allowance was $$al, not 64MB: the live set it is sized from counted the boot image, which no collection frees"; exit 1; }; \
	 [ "$$lv" -gt 0 ] && [ "$$past" -gt 0 ] && [ $$((past - lv)) -le $$((2 * 16777216)) ] || { echo "FAIL gcpolicy: dead sessions in the oldest generation carried the heap $$((past - lv)) past the live set and the allowance in force, more than a nursery and slack (0.8.32 reached 130MB, the boot image's size over)"; exit 1; }; \
	 set -- $$(JOLT_NO_USER_DEPS=1 JOLT_GC_TRIP_BYTES=16777216 $$j run test/gc_release_test.clj 2>&1 | sed -n 's/^release //p'); \
	 echo "gcpolicy: a 50MB burst that dies young, then churn: held $$(($${1:-0} / 1048576))MB after it, $$(($${2:-0} / 1048576))MB later"; \
	 [ -n "$${2:-}" ] && [ $$(($$2 * 2)) -le "$$1" ] || { echo "FAIL gcpolicy: the memory a burst made the heap hold was not given back at the young collections after it (it stays until a full collection, which a small live set never triggers; see sa-collect-young!)"; exit 1; }; \
	 st=$$(JOLT_NO_USER_DEPS=1 $$j run $$t startup 2>&1 | sed -n 's/^trip //p'); \
	 echo "gcpolicy: a sub-millisecond first reading then cheap collections -> nursery $$st"; \
	 [ "$$st" = "$$floor" ] || { echo "FAIL gcpolicy: one collection right after startup grew the nursery to $${st:-?} (the share must weigh collections by their time, and wait for five)"; exit 1; }; \
	 set -- $$(JOLT_NO_USER_DEPS=1 JOLT_GC_TRIP_BYTES=16m JOLT_GC_LOG=1 $$j run $$t walk 2>&1 >/dev/null | sed -n 's/^gc: .* heap \([0-9]*\)MB .*/\1/p' | sort -n | sed -n '1p;$$p'); \
	 echo "gcpolicy: a lazy-seq walk's heap after each collection ranged $${1:-?}MB..$${2:-?}MB"; \
	 [ -n "$${2:-}" ] && [ $$(($$2 - $$1)) -le 4 ] || { echo "FAIL gcpolicy: the heap after a lazy-seq walk's collections climbed from $${1:-?}MB to $${2:-?}MB: a dead promoted cell is rooting the cells realized after it (nepotism; see sa-collect-young!)"; exit 1; }; \
	 lg=$$(JOLT_NO_USER_DEPS=1 JOLT_GC_LOG=1 timeout -s KILL 120 $$j run test/gc_log_stderr_test.clj 2>/dev/null | tail -1); \
	 echo "gcpolicy: JOLT_GC_LOG=1 with four threads writing stderr while they allocate -> $${lg:-hung}"; \
	 [ "$$lg" = "done 80000" ] || { echo "FAIL gcpolicy: under JOLT_GC_LOG=1 threads writing to stderr hung (the log line waited, inside the collect handler, on an error-port lock a stopped writer held; see gc-log-emit!)"; exit 1; }; \
	 oh=$$(JOLT_NO_USER_DEPS=1 JOLT_MAX_HEAP=1g JOLT_GC_TIME_LIMIT=0 JOLT_GC_HEAP_FREE_LIMIT=100 $$j run $$t churn 2>&1) || true; \
	 case "$$oh" in *OutOfMemoryError*"GC overhead limit exceeded"*) ;; *) echo "FAIL gcpolicy: with every collection over the limits, the GC overhead limit did not raise: $$(printf '%s' "$$oh" | head -2)"; exit 1;; esac; \
	 off=$$(JOLT_NO_USER_DEPS=1 JOLT_MAX_HEAP=1g JOLT_GC_TIME_LIMIT=0 JOLT_GC_HEAP_FREE_LIMIT=100 JOLT_GC_OVERHEAD_LIMIT=off $$j run $$t churn 2>&1 | sed -n 's/^trip //p'); \
	 [ -n "$$off" ] || { echo "FAIL gcpolicy: JOLT_GC_OVERHEAD_LIMIT=off did not turn the limit off"; exit 1; }; \
	 echo "gcpolicy: the GC overhead limit raises OutOfMemoryError, and JOLT_GC_OVERHEAD_LIMIT=off turns it off"; \
	 for bad in JOLT_GC_TIME_RATIO=0 JOLT_MAX_HEAP_FREE_RATIO=100 JOLT_MAX_RAM_PERCENTAGE=abc JOLT_NEW_SIZE=12q JOLT_GC_TIME_LIMIT=200; do \
	   msg=$$(env JOLT_NO_USER_DEPS=1 $$bad $$j -e '(println :ran)' 2>&1) || true; \
	   case "$$msg" in *"$${bad%%=*}"*"is not valid"*) ;; *) echo "FAIL gcpolicy: $$bad was not refused by name: $$msg"; exit 1;; esac; \
	 done; \
	 echo "gcpolicy: passed"

# Compiling a namespace stays linear in its source, and a quoted form does not
# cost dramatically more than the construction it is. The second half is not
# implied by the first: a per-form cost regression is linear, just linear and
# slow, and one shipped green through the whole gate (see the file).
compilescaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/compile_scaling_test.clj

# One namespace's alias lookups cost the same beside 200 or 3200 other
# namespaces: the alias and refer tables are keyed by namespace first.
nsscaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/ns_scaling_test.clj

# apply must stream a variadic's rest, not materialize it: guards the
# jolt-register-variadic! registration on the native + - * / min max and the
# comparison chains (host/chez/seq.ss). Without it (apply max (range)) realizes
# an unbounded seq until the process dies.
# Both footprint gates below judge the collector's high-water mark against ONE
# collection trip, so the trip is pinned (JOLT_GC_TRIP_BYTES) rather than left to
# the collector policy (rt.ss jolt-install-gc-policy!): a nursery that grows during
# an allocation-heavy arm raises the floor the reading is judged against, and the
# arms that must differ read the same (what failed apply-scaling's control on CI).
applyscaling: testbin
	@JOLT_NO_USER_DEPS=1 JOLT_GC_TRIP_BYTES=16777216 target/release/jolt run test/apply_scaling_test.clj

# Peak memory of the java.util.zip streams: 100 MB through GZIPOutputStream or
# GZIPInputStream peaks within 2 MB of 1 MB. It reads the live heap, not the
# collector's high-water mark applyscaling reads: that mark hides anything under
# one collection trip, and the ceiling here is 2 MB.
zipmemory: testbin
	@JOLT_NO_USER_DEPS=1 JOLT_GC_TRIP_BYTES=16777216 target/release/jolt run test/zip_memory_test.clj

# Lazy realization costs the same whether or not a thread has ever existed: a
# cell publishes its forced tail through one word and reads it lock-free, and the
# once-only mutex is borrowed for the force, never kept per cell. The ratio of one
# workload timed before and after a thread has existed, in ONE process, is the
# judge; a per-cell mutex reads ~5 there (every collection visits a million
# finalized objects), the claim design ~1.5. Also races eight walkers over
# shared unrealized seqs and checks every producer ran exactly once.
lazyscaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/lazyseq_mt_scaling_test.clj

# (into vec vec) and subvec stay O(log n) through core — the raw pvec ops have
# rrbscaling; this catches core falling back to an element-by-element rebuild.
vecscaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/vec_scaling_test.clj

# A record or type costs about the same to build and assoc at 16 and 24 fields
# as at 8: every width keeps its fields inline in one record (records.ss
# define-jrec-family), as a JVM deftype class does. In-process ratio against
# the 8-field arm, like vecscaling.
recwidth: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/record_width_scaling_test.clj

# A piped-stream write costs O(1), not O(bytes queued): the jpipe ring doubles, so
# piping N chunks does O(N) copying under the pipe mutex (the
# ring.util.io/piped-input-stream path). 1x-vs-4x in-process
# ratio, like readscaling.
pipescaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/pipe_scaling_test.clj

# chunk-append (the clojure.core chunk-builder API) costs O(1) amortized per
# item, not O(items-buffered) — filling a chunk-buffer was O(n^2) via a
# re-copied item list, and the cap argument was ignored.
chunkscaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/chunk_scaling_test.clj

# Printing a collection costs O(printed length): jolt-str-join was a right-fold
# of string-append (each element re-copied the whole joined suffix), on every
# pr-str/str/prn of any collection, record, or sorted coll.
printscaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/print_scaling_test.clj

# A user print-method must not tax printing the values it does not reach: the
# lookup answers a plain value of a runtime kind once per method-table
# generation instead of computing its type tag (io-streams.ss user-print-method).
pmoverhead: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/print_method_overhead_test.clj

# Operations that must not be linear in the collection's size: count/drop on a
# vector-backed seq, rseq, first on a sorted collection. Every one of these was
# O(n) here while the reference answers from the shape, and none of it is visible
# to a value test. Judged as a shape (n vs 4n), not an absolute time.
complexity: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/complexity_test.clj

# Draining *in* / with-in-str by lines or forms costs O(input), not
# O(input x items): the IReader buffer atoms re-copied (and read re-parsed) the
# whole remaining input per item until the [string offset] cursor rework.
ioscaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/io_scaling_test.clj

# The constant-factor fast paths, each judged as a RATIO against a reference arm
# the same run measures: reading a form off a stream vs off a string, the
# memory-bounded char[] read vs slurping the file, and the literal-pattern
# recognition that keeps split/replace off the regex engine. Deliberately not a
# scaling gate — every regression here is linear with a terrible constant, which
# a 1x-vs-4x ratio cannot see (see the file's header).
#
# A row that fails is judged once more in a FRESH process, and only a row that
# fails both times fails the gate. The test already re-samples a row over its
# ceiling, but inside the same process, and a CI process can sit in a slow state
# for a row's whole life: instance-site-type read 3.17 on all three of its
# samplings in one shard and host-object-pr 2.35 in another (ceilings 1.9), on
# a binary whose re-run read 1.66 and 1.47. A real regression fails both runs.
# The CPU is printed first: some rows' ratios are a property of the runner's
# microarchitecture (see instance-site-type in the test), not of the moment.
fastpathratio: testbin
	@echo "fastpathratio: cpu $$( (grep -m1 'model name' /proc/cpuinfo 2>/dev/null || sysctl -n machdep.cpu.brand_string 2>/dev/null || uname -m) | sed 's/.*: //')"
	@if JOLT_NO_USER_DEPS=1 target/release/jolt run test/fastpath_ratio_test.clj >target/fastpathratio.out 2>&1; then \
	  cat target/fastpathratio.out; \
	else \
	  cat target/fastpathratio.out; \
	  only=$$(sed -n 's/^  - \([^:]*\): .*/\1/p' target/fastpathratio.out | paste -sd, -); \
	  if [ -z "$$only" ]; then exit 1; fi; \
	  echo; echo "fastpathratio: judging $$only again in a fresh process"; \
	  FASTPATH_ONLY="$$only" JOLT_NO_USER_DEPS=1 target/release/jolt run test/fastpath_ratio_test.clj; \
	fi

# A stdlib fn against the same source compiled from a user file, as a ratio in
# one process. The embedded stdlib fasls and the seed-embedded namespaces are
# compiled by paths a user file never takes; build-jolt once captured the fasls
# with var-cache off (every var ref looked up by name, 2-7x slower). A
# QUIET-GATE: CI runs it after the rest of its shard, not beside it.
stdlibratio: testbin
	@if JOLT_NO_USER_DEPS=1 target/release/jolt run test/stdlib_compile_ratio_test.clj >target/stdlibratio.out 2>&1; then \
	  cat target/stdlibratio.out; \
	else \
	  cat target/stdlibratio.out; \
	  only=$$(sed -n 's/^  - \([^:]*\): ratio .*/\1/p' target/stdlibratio.out | paste -sd, -); \
	  if [ -z "$$only" ]; then exit 1; fi; \
	  echo; echo "stdlibratio: judging $$only again in a fresh process"; \
	  STDLIBRATIO_ONLY="$$only" JOLT_NO_USER_DEPS=1 target/release/jolt run test/stdlib_compile_ratio_test.clj; \
	fi

# The 2026-08 sweep's remaining hot-path shapes in one gate: split-with-limit,
# core.async timeout arming, ArrayDeque/StringTokenizer draining, ns-publics/
# refer var-table independence, set/intersection smaller-side walk.
hotscaling: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt run test/hotpath_scaling_test.clj

# deps.edn alias + CLI semantics (tools.deps args-map keys, -X/-T/-Sdeps, the
# user deps.edn chain, jar/git coordinates) through the real CLI, over local
# fixture projects in test/chez/deps-alias/. Offline.
depssmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/deps-alias-smoke.sh

# bb.edn / deps.edn :tasks through the real CLI: babashka task semantics
# (:depends, :init, :requires, :enter/:leave, :private, :extra-paths/:extra-deps,
# the babashka.tasks API), the `tasks` listing, and exit-code propagation.
# Offline fixture projects in test/chez/tasks/.
taskssmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/tasks-smoke.sh

# Running a FILE as a script through the real CLI, including a
# `#!/usr/bin/env jolt` shebang executed by the kernel: the shebang line as a
# comment, *command-line-args*, *file*, stdin, exit-code propagation, a project's
# roots, -f/--file, and which of a file, a command and a task wins a name.
# Offline, throwaway projects in a temp dir.
scriptsmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/script-smoke.sh

# The process ends when main returns only once every live non-daemon thread has
# finished, with the agent pools' idle holds, as a JVM running clojure.main does:
# each case's outcome was measured on JDK 21.
exitwait: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/exit-wait-smoke.sh

# How a process ends around native code: a library's C exit handlers run on every
# path, as on the JVM, with the status the program asked for, while other threads
# are inside the library the handler tears down (OpenSSL's does) or hold a C stream.
exitteardown: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/exit-native-teardown-smoke.sh

# `jolt watch`: a running program picks up each edit to the project's sources
# through jolt.reload, and survives a broken one.
watchsmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/watch-smoke.sh

# The unit gate's FIFO channel rows on the stock-Chez path, where no signal can
# end a blocked read and the wait polls (JOLT_NO_INTERRUPT_SIGNAL=1 takes it on
# a patched kernel). On it a read once ignored an interrupt for good
# (jolt-k6met), and every CI Chez is patched, so nothing else runs it.
fifofallback: testbin
	@JOLT_NO_INTERRUPT_SIGNAL=1 "$${JOLT_BIN:-target/release/jolt}" test/chez/fifo-fallback-test.clj

# `jolt completions`: the name/doc lines a completing shell asks for, and the
# zsh/bash/fish snippets it installs — parsed by their own shells, and the bash
# one actually run against a project to see what it offers.
completionssmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/completions-smoke.sh

# The resolved-roots cache (.jolt/cpcache): a warm run reuses a project's final
# dependency resolution instead of re-expanding the graph. Offline throwaway
# project in a temp dir; gates the cache key, invalidation, and dev posture.
depscpcache: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/deps-cpcache-smoke.sh

# Maven dependencies load from their jars in place, with no unzip on PATH and
# no extraction (jolt issues #988 and #1005): a :mvn/version jar from an offline
# local repository resolves and loads, its resources answer jar: URLs, a jar
# that is not a whole archive fails loudly and caches nothing, and a damaged
# entry is refused where it is read.
depsnounzip: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/deps-no-unzip-smoke.sh

# Shared Grenadine dependency-expansion integration tests: exclusions, version
# selection, orphan cutting, and the Maven version comparator, driven through
# a fake coordinate type. The cases are ported from tools.deps. Offline.
depsunit:
	@JOLT_NO_USER_DEPS=1 bin/jolt run test/deps_expand_test.clj

# The jolt.cli surface over the vendored babashka.cli: that the re-export
# reaches the parser, the dispatcher and the help renderer, and that *exit-fn*
# (a dynamic var, which import-vars cannot re-export as a delegating fn) is
# deliberately NOT among them. The task runner's own use of babashka.cli is
# covered by taskssmoke. Offline.
clishim:
	@JOLT_NO_USER_DEPS=1 bin/jolt run test/cli_shim_test.clj

# Lexical sentinel-throw lowering: soundness, trace frames, and linear
# emitted code size under nesting. Offline.
sentinelthrow:
	@JOLT_NO_USER_DEPS=1 bin/jolt run test/sentinel_throw_test.clj
	@JOLT_NO_USER_DEPS=1 JOLT_TRACE=1 bin/jolt run test/sentinel_throw_test.clj

# Vendored Grenadine core plus Jolt's effective-POM adapter. Offline.
grenadine:
	@JOLT_NO_USER_DEPS=1 bin/jolt run test/grenadine_test.clj

# Build jolt as a self-contained native binary into target/<profile>/jolt. The
# binary bundles the runtime, compiler, jolt-core + stdlib source, the Chez boots,
# and a launcher stub, so it runs AND compiles jolt apps with no Chez or cc on the
# machine. Built on a dev/CI host that HAS Chez + cc. release = optimize-level 2,
# no inspector info, compressed; debug = optimize-level 0 + inspector + debug info.
# JOLT_CROSS_TARGET (optional) cross-compiles jolt for another Chez machine — it is
# passed as build-jolt.ss's 3rd arg and needs $JOLT_TARGET_PACK (empty = native).
jolt-release:
	@$(CHEZ) --script host/chez/build-jolt.ss release target/release/jolt $(JOLT_CROSS_TARGET)
jolt-debug:
	@$(CHEZ) --script host/chez/build-jolt.ss debug target/debug/jolt
# Re-mint the seed first so the embedded compiler image is current, then both builds.
jolt: selfhost jolt-release jolt-debug
	@echo "OK: target/release/jolt and target/debug/jolt built"

# Self-build smoke: the distributed jolt compiles an app with Chez + cc removed.
joltsmoke:
	@sh host/chez/jolt-selfbuild-smoke.sh

# The embedded per-namespace stdlib fasls (R1): assert that a built jolt serves
# clojure.test (and jolt.time) from the compiled fasl blob rather than
# recompiling from source, that the aot-info line fires (non-vacuous), and that a
# real deftest + LocalDate expression run through the binary. Depends on
# jolt-release having run.
stdlibfasl: testbin
	@sh host/chez/stdlib-fasl-smoke.sh

# The compiler is booted. The prelude tools (#2196) still load on first
# use through a require, qualified call or namespace inspection.
lazyunits: testbin
	@sh host/chez/lazy-units-smoke.sh

# Regression gates for #2590: lazy built units, lazy AOT cache loading, and
# per-class java.time core provider loading.
lazybuildsmoke: testbin
	@sh test/chez/lazy-build-smoke.sh

lazyaotsmoke: testbin
	@sh test/chez/lazy-aot-smoke.sh

lazytimeprovidersmoke: testbin
	@sh test/chez/lazy-time-provider-smoke.sh

# SCI conformance: load borkdude/sci's source through jolt (floor-gated).
sci:
	@$(CHEZ) --script host/chez/run-sci.ss

# A complementary functional gate: load SCI through Jolt's ordinary dependency
# path, then initialize and reuse real contexts. run-sci.ss remains the broad,
# intentionally lenient source-loading compatibility gate.
scifunctional: testbin
	@JOLT_NO_USER_DEPS=1 target/release/jolt -Sdeps '{:deps {borkdude/sci {:local/root "vendor/sci"}}}' run test/chez/sci-functional-test.clj

# clojure-test-suite conformance: run the vendored jank-lang/clojure-test-suite
# per-namespace under jolt, gated on the per-namespace baseline
# (test/chez/cts-known-failures.txt).
cts: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" bash host/chez/cts.sh

# The loader conformance suite: the cases that specify jolt.loader (roots
# per context, isolation, delegation policy, unload). Baselined like certify —
# a case that regresses fails, and a case that starts passing fails until the
# baseline records it, so nothing green quietly goes red again.
#
# Through the BUILT binary, like cts and the other CLI gates: a loader that only
# works against the source tree is not a loader, and jolt.loader ships in the
# stdlib fasl, so the binary is the arrangement the cases have to hold under.
loaderconf: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/loaderconf.sh

# jolt.loader's artifact cache for context-private namespaces (#1653): a second
# context over the same roots, and a second process, load from the cache; an
# edit to the source, a dependency's macro or a file a macro read recompiles;
# code from a shared artifact keeps its defining context. Through the built
# binary for the same reason as loaderconf.
loadercache: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh test/chez/loader-cache-smoke.sh

# FFI: bind native functions (typed foreign-procedure), memory, and that a
# :blocking call is collect-safe (a parked thread doesn't pin the collector).
# The widths gate covers the exact scalar vocabulary across both halves of the
# API: runtime memory access and compiler-emitted procedures/callables, :bool
# included — the one type whose value, not just width, converts at the boundary.
# The layout gate compares declarative struct metadata and field access against
# C; the aggregate gate covers structs passed and returned by C value, and the
# by-value callback gate the same structs arriving at and returned from a jolt
# callback; the pointer-call gate covers jolt.ffi/pointer-fn, calls through a C
# function pointer (from C, find-symbol, a foreign-callable, or a struct's
# callback slot) across the scalar, by-value and option vocabulary, and the null
# refusal; the native error gate covers atomic errno/GetLastError capture and
# option composition.
# The string-argument gate covers a :string argument staying put while C calls
# back into jolt and the callback collects.
# The arena gate covers the allocation-lifetime API (issue #799) and the rest of
# the babashka.ffi-compatible surface built on it — the four arena kinds and who
# closes each, arena-owned blocks/strings/callbacks/views, the pointer
# vocabulary, layout-shaped read and write, places, and the typed array moves.
# The foreign-thread gate covers the other side of the same collect-safety
# contract (issue #973): a callback arriving on the library's OWN thread while
# the caller is parked in an outbound call to that library, where a call that is
# not :blocking pins the collector the callback needs — and the two signatures
# the collect-safe convention cannot carry, which jolt must refuse in its own
# words rather than leave to Chez's expander.
ffi: fficall
	@sh test/chez/ffi-widths-test.sh "$(CHEZ)"
	@sh test/chez/ffi-layout-test.sh "$(CHEZ)"
	@bin/jolt run test/chez/jolt-ffi-scoped-test.clj
	@bin/jolt run test/chez/jolt-ffi-byte-array-pointer-test.clj
	@bin/jolt run test/chez/jolt-ffi-typed-array-test.clj
	@bin/jolt run test/chez/jolt-ffi-callback-preempt-test.clj
	@bin/jolt run test/chez/jolt-ffi-callback-var-test.clj
	@bin/jolt run test/chez/jolt-ffi-string-arg-test.clj
	@bin/jolt run test/chez/jolt-ffi-docs-test.clj
	@sh test/chez/ffi-foreign-thread-test.sh
	@sh test/chez/ffi-gc-stall-test.sh
	@sh test/chez/collect-safe-activation-test.sh "$(CHEZ)"

# The part of ffi that depends on where C looks for an argument, which Apple arm64
# decides its own way: variadic arguments and those past the registers go on the
# stack, packed. Apart so that the macOS job can run it without the rest. The last
# one is the runtime's own variadic calls.
fficall:
	@$(CHEZ) --script test/chez/ffi-binding-test.ss
	@sh test/chez/ffi-aggregate-test.sh "$(CHEZ)"
	@sh test/chez/ffi-pointer-call-test.sh
	@sh test/chez/ffi-callable-by-value-test.sh
	@sh test/chez/ffi-stack-args-test.sh "$(CHEZ)"
	@bin/jolt run test/chez/jolt-ffi-arena-test.clj
	@sh test/chez/ffi-native-error-test.sh "$(CHEZ)"
	@bin/jolt run test/chez/host-variadic-test.clj

# zlib bindings (host/chez/java/zlib.ss): the z_stream layout, entry-point
# resolution, checksums, round trips, error codes, dictionaries, parameter
# changes, close, and the guardian drain.
zlibunit:
	@$(CHEZ) --script test/chez/zlib-test.ss

# UTF-8 bytes -> text against java.nio's decoder (natives-str.ss
# utf8-bytes->string, host-static-classes.ss decode-bytevector): the named
# malformed rows, 2702 JVM-pinned random rows, and the soundness of the guard
# that keeps Chez's C decoder on the well-formed path.
utf8decode:
	@$(CHEZ) --script test/chez/utf8-decode-test.ss

# Escape continuations (jolt.continuations, issue #736): the one-shot contract
# call-cc/letcc expose, what unwinds on an escape, that a park inside ONE fiber
# is not an ownership boundary, and the four misuses. The cross-fiber rows are
# why this gate exists — unguarded, invoking an escape captured on another
# fiber hangs the process rather than raising, so each of those rows runs on a
# watchdog thread and FAILS on a deadline instead of wedging the run.
continuations:
	@bin/jolt run test/chez/continuations-test.clj

# clojure.core.async.flow: the graph end to end (start/pause/resume/ping/inject,
# the error channel, casts) and the j.u.c seams under it — deref of a Future,
# ExecutionException out of .get, instance? Executor, and the workload -> carrier
# mapping. The scale row is the one that would regress silently: :io processes
# run on fibers, so 200 of them do not need 200 threads.
flow:
	@bin/jolt run test/chez/flow-test.clj

# Sorted colls: the lazy tree walk behind seq/rseq/keys/vals/subseq, and hash/=
# answered from the tree. Values pinned to the JVM; scaling pinned as allocation.
sortedcoll:
	@$(CHEZ) --script test/chez/sorted-test.ss

# Transients: mutable backing, snapshot on persistent!, and linear-time builds.
transient:
	@$(CHEZ) --script test/chez/transient-test.ss

# The native-region JIT for a source checkout: MIR (vendor/mir) and jolt's shim
# (host/chez/stub/jolt_mir.c) as one shared object, which bin/jolt loads the
# first time a region's call site does (host/chez/java/natives-array.ss). A
# built jolt links the same objects in (build-jolt.ss) and needs none of this.
#
# The sources are vendor/mir with host/chez/mir-patches applied, in a directory
# mir-source.sh names by their hash. MIR-SRC-STAMP holds that name and changes
# only when it does, so an edited, added or removed patch rebuilds the library.
MIR-SRC-STAMP := target/mir/source-dir
MIR-CC = $(or $(JOLT_CC),cc)
MIR-SO := target/mir/libjoltmir$(if $(filter Darwin,$(shell uname -s)),.dylib,.so)
.PHONY: mir-source
mir-source:
$(MIR-SRC-STAMP): mir-source
	@mkdir -p target/mir
	@d=$$(sh host/chez/mir-source.sh) || exit 1; \
	  [ "$$(cat $@ 2>/dev/null)" = "$$d" ] || echo "$$d" > $@
# The touch tells bin/jolt, which goes by dates, that an unchanged one is current.
mirlib: $(MIR-SO)
	@touch -c $(MIR-SO)
$(MIR-SO): $(MIR-SRC-STAMP) host/chez/stub/jolt_mir.c
	@d=$$(cat $(MIR-SRC-STAMP)); objs=; \
	for f in $$d/mir.c $$d/mir-gen.c $$d/c2mir/c2mir.c host/chez/stub/jolt_mir.c; do \
	  o=target/mir/$$(basename $$f .c).o; objs="$$objs $$o"; \
	  $(MIR-CC) -O2 -DNDEBUG -std=gnu11 -fsigned-char -fPIC -w -Wno-psabi -I$$d -c $$f -o $$o || exit 1; \
	done; \
	$(MIR-CC) -shared -o $@ $$objs -lm -lpthread $(if $(filter Linux,$(shell uname -s)),-ldl)
	@echo "mirlib: wrote $@"

# Native regions (stdlib/jolt/native): every accepted program compiled with a
# tracking allocator twice, by cc and by the JIT (MIR); the two must agree on
# result, exception and input mutation, match the plain Clojure body where it
# means the same and test/native/golden.edn where it does not, and leave no
# live block or bad free; the rejected programs must fail to compile. Needs cc.
# Then the regions whose compile once never ended, under a time limit.
native: mirlib
	@sh test/chez/native-terminates-smoke.sh
	@bin/jolt run test/chez/native-test.clj

# The native gate with cc's regions built under AddressSanitizer and UBSan, and
# with JN_VERIFY_FACTS: every check a range fact dropped is put back, raising
# if it would fire. jolt is not instrumented, so the ASan runtime is preloaded
# (cc names its own: clang's on macOS, gcc's libasan on Linux). Needs cc.
nativesan: mirlib
	@if [ -n "$${TERMUX_VERSION:-}$${ANDROID_ROOT:-}" ]; then \
	  echo "nativesan: skipped on bionic (no preloadable ASan runtime for a termux process)"; exit 0; fi; \
	rt=""; for n in libclang_rt.asan_osx_dynamic.dylib libasan.so \
	  libclang_rt.asan-$$(uname -m).so libclang_rt.asan.so; do \
	  p=$$(cc -print-file-name=$$n); case "$$p" in /*) [ -f "$$p" ] && { rt=$$p; break; } ;; esac; \
	done; \
	[ -n "$$rt" ] || { echo "nativesan: cc has no ASan runtime"; exit 1; }; \
	if [ "$$(uname -s)" = Darwin ]; then pre="JOLT_DYLD_INSERT_LIBRARIES=$$rt"; else pre="LD_PRELOAD=$$rt"; fi; \
	env $$pre ASAN_OPTIONS=detect_leaks=0:abort_on_error=1 NATIVE_SANITIZE=1 \
	  bin/jolt run test/chez/native-test.clj

# What each native region emits, compared between this checkout and BASE (a
# path to another built checkout, e.g. a worktree of main): the same harness
# (this one's) runs in both with NATIVE_EMIT_DUMP, and tools/native-emit-diff.clj
# fails on a region whose C differs unless ALLOW (a regex over the region's
# source) names it, and on a region only the base compiled. The base's run may
# fail (the harness is this checkout's, with rows the base cannot pass); the
# candidate's may not. A change that must not touch the emitted C proves it here.
nativeemitgate: mirlib
	@[ -n "$(BASE)" ] || { echo "nativeemitgate: BASE=<path to the other checkout>"; exit 1; }
	@$(MAKE) --no-print-directory -C "$(BASE)" mirlib >/dev/null
	@rm -rf target/native-emit && mkdir -p target/native-emit
	@NATIVE_EMIT_DUMP=$(CURDIR)/target/native-emit/candidate bin/jolt run test/chez/native-test.clj \
	  > target/native-emit/candidate.log 2>&1; echo $$? > target/native-emit/candidate.exit
	@cd "$(BASE)" && NATIVE_EMIT_DUMP=$(CURDIR)/target/native-emit/base bin/jolt run $(CURDIR)/test/chez/native-test.clj \
	  > $(CURDIR)/target/native-emit/base.log 2>&1 || true
	@bin/jolt run tools/native-emit-diff.clj target/native-emit/base target/native-emit/candidate '$(ALLOW)'
	@st=$$(cat target/native-emit/candidate.exit); [ "$$st" = 0 ] || { \
	  echo "nativeemitgate: the candidate's native gate exited $$st (target/native-emit/candidate.log):"; \
	  tail -20 target/native-emit/candidate.log; exit 1; }

# A program with native regions: C in a jolt build binary, JIT'd under jolt
# run, same output, every region linked in the binary and JIT'd under run.
nativebuild: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/native-build-smoke.sh

# A binary that compiles regions itself: jolt build --jit, and a build with no C
# compiler; what a region made at run time leaves in memory; and that a binary
# built without either has no JIT and does not carry the compiler for one.
nativejitbuild: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/native-jit-build-smoke.sh

# Native regions and MIR in what jolt build --target makes, an executable and a
# library: they are compiled by the target's C compiler. The target here is this
# machine under another name; cross-smoke.yml runs it for a real one.
nativecrossbuild: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/native-cross-smoke.sh

# GPU kernels (stdlib/jolt/gpu): that a check the compiler leaves out is one that
# passes, in kernels interpreted with exact integers; what must not compile; valid
# SPIR-V (where spirv-val is installed); and, on a machine with Metal or a Vulkan
# 1.2 driver, every kernel's answers against native regions and plain Clojure, then
# random kernels over random views against a model of the buffer's cells. Without a
# device the rows that need one are skipped; GPU_REQUIRE=1 makes that a failure.
gpu: mirlib
	@bin/jolt run test/chez/gpu-facts-test.clj
	@bin/jolt run test/chez/gpu-test.clj
	@bin/jolt run test/chez/gpu-views-test.clj
	@bin/jolt run test/chez/gpu-backprop-test.clj

# A jolt build binary runs its kernels as jolt run does.
gpubuild: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/gpu-build-smoke.sh

# The ownership and cast rules native regions rely on, proved with z3 (each file
# must answer unsat). Manual: the CI images do not carry z3.
nativeproofs:
	@for f in test/native/proofs/*.smt2; do \
	  r=$$(z3 "$$f"); [ "$$r" = unsat ] || { echo "FAIL nativeproofs: $$f answered $$r"; exit 1; }; \
	done; echo "native proofs OK"

# RRB vector: catvec/slice against a list model with structural invariants
# (seeded sequences, seed printed on failure), and the n-vs-4n complexity
# ratio measured in one process.
rrbprop:
	@$(CHEZ) --script test/chez/rrb-property-test.ss
rrbscaling:
	@$(CHEZ) --script test/chez/rrb-scaling-test.ss

# State images: value-graph round-trip through jolt.image, plus the Chez fasl
# behaviour the format assumes (machine-independence, what fasl refuses).
stateimage:
	@$(CHEZ) --script test/chez/state-image-test.ss

# Inference / success-type checking: drive jolt.passes.types directly and assert
# diagnostic counts + collected calls/escapes (the optimization pass the other
# gates don't exercise).
infer:
	@$(CHEZ) --script host/chez/run-infer.ss

# What `jolt build` reports of the calls to a program's own fns, constructors and
# protocol methods, each held against running the call.
callcheck:
	@$(CHEZ) --script host/chez/run-callcheck.ss

# The type variables and unification inference runs on
# (jolt.passes.types.constraint), driven directly.
typeconstraint:
	@$(CHEZ) --script host/chez/run-type-constraint.ss

# The optimizing passes stay polynomial in nesting depth: nested loops (the
# loop-var fixpoint and numeric loop-kinds) and nested ^Record-hinted fns
# (guard-declared-records). Ratios of depth n+3 to depth n inside one process.
inferscaling:
	@$(CHEZ) --script host/chez/run-infer-scaling.ss

# A pass that changes nothing hands back the node it was given: every infer arm
# and map-ir-children rebuild only around a changed child (jolt.ir assoc-ir).
iridentity:
	@$(CHEZ) --script host/chez/run-ir-identity.ss

# Whole-program param-type fixpoint: record types flowing across fn boundaries
# (a callee's param picks up its callers' ctor return types), the foundation the
# bare-index field reads + protocol devirtualization build on.
wp:
	@$(CHEZ) --script host/chez/run-wp.ss
	@$(CHEZ) --script host/chez/run-wp-dead.ss
	@$(CHEZ) --script host/chez/run-wp-explain.ss
	@$(CHEZ) --script host/chez/run-wp-converge.ss

# Protocol-call devirtualization: a monomorphic call resolves its impl by the
# inferred record tag (find-protocol-method) instead of routing through the
# protocol var; the result must match ordinary dispatch.
devirt:
	@$(CHEZ) --script host/chez/run-devirt.ss

# Fibers R7 (jolt-nvpr.9): the CPS pass over a go body. Asserts WHICH
# representation each park site got (on the expansion, and on the cheap-park vs
# capture counters), that the fallbacks still work, and that both backends give
# the same values.
gosm:
	@$(CHEZ) --script host/chez/run-gosm.ss

# The runtime's shared side-tables under concurrent access (jolt-3907). Scenario 1
# is a reproducer: with the hasheq caches shared instead of per-thread it faults
# inside the collector on most runs. test/chez/thread-tables.clj (smoke.sh) covers
# the same bug class through a core.async pipeline sweep. A thread lost in a broken
# table never reaches a safe point, so the test's own time limits can hang in a
# collection that waits for it: the script runs under an outside cap.
threadsafety:
	@sh host/chez/cap.sh 600 $(CHEZ) --script test/chez/thread-safety-test.ss

# A lock a fiber park takes with interrupts disabled must not stall a collection
# whose requester holds it (locks.ss jolt-mutex-acquire!), nor may a condition
# wait made with them disabled (locks.ss jolt-condition-wait). The failure is a hang
# of the whole process, so the script runs the gate under an outside deadline.
maskedacquire:
	@sh host/chez/masked-acquire-gate.sh $(CHEZ)

# A read or write the OS refuses is an IOException carrying the errno's text
# ("Invalid argument"), as on the JDK, not Chez's rendering with the port in it.
ioerrno:
	@$(CHEZ) --script test/chez/io-errno-message-test.ss

# compare-and-swap is strong. Chez's $record-cas! is one ldxr/stxr attempt on
# AArch64 and answers #f with the field still holding the expected value when
# the exclusive monitor was cleared under it; sa-record-cas! retries while it
# does. Scenarios 2 and 3 are reproducers: on the weak primitive they count
# spurious refusals on Apple silicon (ring-chez-adapter lost one connection in
# ~1400 to one); on x86 they can only check the semantics.
cas:
	@$(CHEZ) --script test/chez/cas-test.ss

# Native record field reads: a keyword lookup on a statically-known record reads
# the field by its declared slot (jrec-field-at) instead of jolt-get; the value
# must match, and a non-field key / default-arg form keeps the generic path.
fieldread:
	@$(CHEZ) --script host/chez/run-fieldread.ss

# a form compiles to the same text whatever compiled before it (name frames)
emitstable:
	@$(CHEZ) --script host/chez/run-emit-stable.ss

# Inline method body field-read gate: when the optimize pipeline re-infers
# defrecord/deftype inline method bodies with the receiver typed, field reads
# must emit jrec-field-at (bare index) instead of jolt-get.
inline-body:
	@$(CHEZ) --script host/chez/run-inline-body.ss

# Guarded inlining in the open-world spine (#1713): a small fn splices into its
# callers behind a test that its var still holds the fn the body came from, and
# a redefinition, with-redefs, alter-var-root, or a caller replayed after its
# callee was redefined all take the call; ^:dynamic and protocol methods stay calls.
guardedinline:
	@$(CHEZ) --script host/chez/run-guarded-inline.ss

# Runtime specialization of hot protocol sites (#1861): a monomorphic chain of
# deftype reads is recompiled with the inner methods inlined behind a guard,
# answers as before, takes its inlined arm, and takes the call again after a
# redefined type, a redefined method or a with-redefs of the protocol fn.
specialize:
	@$(CHEZ) --script host/chez/run-specialize.ss

# ...and its payoff, as a ratio in one process: tools.reader's indexing reader
# (vendor/tools.reader) specialized against a verbatim copy run unspecialized.
# Untraced, as `jolt run` must be to specialize. A QUIET-GATE.
specializeratio: testbin
	@JOLT_TRACE=0 JOLT_NO_USER_DEPS=1 target/release/jolt -Sdeps '{:paths ["vendor/tools.reader/src/main/clojure"]}' run test/specialize_ratio_test.clj

# DCE reference collection (dce.ss): an app form's refs must union an IR walk
# (:var/:the-var nodes) with a text scan of the emitted Scheme, so a macro-spliced
# (var-deref "ns" "nm") with no :var node still roots its target. Pins both halves.
dcerefs:
	@$(CHEZ) --script host/chez/run-dce-refs.ss

# The closed-world shake of the Scheme host half (host-dce.ss): which top-level
# forms a reference keeps, the registrations a string can and cannot keep, and
# the refusal when the program resolves Scheme names at run time.
hostdce:
	@$(CHEZ) --script test/chez/host-dce-test.ss

# Hintless whole-program double inference: a fn whose every call site passes a
# flonum has its param typed :double by the closed-world fixpoint and unboxed to
# fl-ops with no ^double hint; an integer caller leaves it generic, an escaped fn
# keeps :any.
numwp:
	@$(CHEZ) --script host/chez/run-numwp.ss

# Mandelbrot count-point hot loop: whole-program fixpoint must seed cr/ci as
# :double from caller type, and the numeric pass must emit fl-ops with zero
# jolt-n* generic arith in the double arithmetic path.
mandelbrot-num:
	@$(CHEZ) --script host/chez/run-mandelbrot-num.ss

# Double record fields: a ^double-tagged field reads back as a flonum (coerced at
# construction and set!), so hintless arithmetic over those fields unboxes to fl-ops.
fieldnum:
	@$(CHEZ) --script host/chez/run-fieldnum.ss

# Whole-program record field-type inference: wp-infer! joins the ctor-argument types
# across every (->Ctor ...) site to derive each field's type — all-flonum -> :double
# (reads unbox, protocol-method return concretizes, caller accumulator goes fl+);
# record-or-nil -> nilable record (guarded reads narrow to the direct accessor);
# conflicting/escaping/mutable/map-> -> :any. Portable hint-free code now reaches the
# same emission the ^double hint reaches above.
fieldjoin:
	@$(CHEZ) --script host/chez/run-fieldjoin.ss

# Devirt-gated fl* contagion for :num record fields: a :num field read
# beside a proven :double operand contagion-coerces (exact->inexact) and lowers to
# fl* in a specialized clone resolved only at devirtualized call sites — recovering
# the win Option B gave up without touching the megamorphic/PIC regime. Pins the
# types contagion-specialize API (the invariant: contagion fires only beside a
# proven :double; a pure-:num body stays generic) and the runtime clone registry.
contagion:
	@$(CHEZ) --script host/chez/run-contagion.ss

# Protocol-method return inference: a method whose impls all return the same record
# type has a monomorphic return, so a (method recv ..) call types as that record and
# a field read off the result bare-indexes; a disagreeing impl keeps the generic path.
protoret:
	@$(CHEZ) --script host/chez/run-protoret.ss

# A binding rebound through a feedback loop is not typed from its initial value
# alone: a reduce closure's accumulator seeds from the fixpoint of the init joined
# with the closure's return (reduce-acc-type), so nil?/some?/string? on it stay
# runtime tests, a long the closure returns is not coerced, and the whole-program
# param joins see the converged type — per-form, whole-program, nested, and the
# loop/recur analogue. A 0.0 init whose closure returns a flonum keeps its fl-ops.
accfix:
	@$(CHEZ) --script host/chez/run-accfix.ss

# Protocol-dispatch polymorphic inline cache: a protocol call the inference tags
# :proto/:method but can't prove monomorphic emits a per-site cache keyed on the
# receiver's descriptor identity (eq? scan + a global epoch guard). Pins the
# emission, megamorphic correctness across record types, and that an extend-type at
# runtime invalidates the cache (the epoch bump) so the new impl is served.
pic:
	@$(CHEZ) --script host/chez/run-pic.ss

# Under tracing, the tail-frame ring save/restore goes around calls that can push a
# rib and nowhere else. A site lowering to inline Chez primitives (a proven aget is
# one flvector-ref) can never reach a fn prologue, and wrapping it let-binds the
# result across the restore — which re-boxes an unboxed flonum and cost 19x on an
# array loop. Gates both directions: no wrapper on the primitive branches, wrapper
# still present on the ones that really apply a fn.
traceemit:
	@$(CHEZ) --script host/chez/run-trace-emit.ss

# trace-r2: an eval-path (cache-miss) frame carries a source object, and its
# (source-name . offset) resolves to the original clj line via the eval marker
# registry; with tracing off the eval path registers nothing.
traceeval:
	@$(CHEZ) --script host/chez/run-traceeval.ss

# What tracing adds to Chez's compile of jolt code, as a ratio measured in one
# process: real code (stdlib pprint and test, babashka.cli) loaded traced and
# untraced, both captures compiled, traced within 1.40x of untraced. #1645: a
# per-site save and restore of two slots made it ~1.57x and the HoneySQL suite
# ~40% slower on a cold cache, with every other gate green. Needs vendor/cli.
tracecompilecost: submodules
	@JOLT_AOT_CACHE=0 $(CHEZ) --script test/chez/trace-compile-cost-test.ss

# PSL R6: with introspection suppressed (sa-introspect-enabled? #f), a throw
# still surfaces type+message while the walker entry points return empty and
# the backtrace renders without continuation frames.
degradedbacktrace:
	@$(CHEZ) --script host/chez/run-degraded-backtrace.ss

# Nilable record types + flow-sensitive narrowing: a record-or-nil types as a nilable
# record (some?/nil? don't fold, so a runtime guard stays); inside (if (some? x) ..)
# the then-branch narrows x to non-nil, so its field reads bare-index and unbox.
narrow:
	@$(CHEZ) --script host/chez/run-narrow.ss
	@$(CHEZ) --script host/chez/run-nilable-scalar.ss

# Loop-carried string accumulator lowering: (str acc ...) in a loop becomes
# StringBuilder appends, materialized once at exit; observed/aliased or
# non-bare exits decline the rewrite.
stringloops:
	@$(CHEZ) --script host/chez/run-string-loops.ss

# Builtin result/element/HOF/error-domain/str-prim facts live in op-registry rows
# (jolt.op-registry); the derived tables, verify-op-facts, and that a proven-string
# call emits the proc its row names.
opfacts:
	@$(CHEZ) --script host/chez/run-op-facts.ss

# The direct call shapes of a --direct-link build: seed vars called through a
# load-bound root, the unhinted string/keyword interop guard, the unchecked
# family lowered to its helpers, case on interned constants (run-directcall.ss).
directcall:
	@$(CHEZ) --script host/chez/run-directcall.ss

# A var named in a def's evaluated metadata (every deftest body) is cell-cached.
defmetacells:
	@$(CHEZ) --script host/chez/run-defmetacells.ss

# Class/member sites are emitted with a per-site cache (host-static.ss).
staticsite:
	@$(CHEZ) --script host/chez/run-staticsite.ss

# instance? misses on the runtime's own values stay on the site cache once a
# library has registered an instance check, and an array or a bare Object has a
# per-kind memo key (#2175; test/chez/instance-miss-test.ss).
instancemiss:
	@$(CHEZ) --script test/chez/instance-miss-test.ss

# A scalar ^:const is written in at each reference, as the JVM does (#2176;
# test/chez/const-inline-test.ss).
constinline:
	@$(CHEZ) --script test/chez/const-inline-test.ss

# Array-mode maps are one flat k/v slot vector (PersistentArrayMap), their
# transients a slot buffer, their seq views vector-backed; a hash map's seq view
# is a lazy chunked walk of its trie (test/chez/arraymap-test.ss).
arraymap:
	@$(CHEZ) --script test/chez/arraymap-test.ss

# Hash-mode maps and sets: random assoc/dissoc, persistent and through a
# transient, against an alist model over collision families and nil/false keys;
# the trie must iterate in hash-chunk order and keep its key/value slot-pair
# node layout (test/chez/hamt-test.ss).
hamt:
	@$(CHEZ) --script test/chez/hamt-test.ss

# A plain defrecord (no collection methods of its own) answers count, contains?,
# seq, assoc, reduce-kv, into, = and hash from its slots ahead of the arm walk
# (records-coll.ss jrec-plain?): which types are plain, that no arm claims one,
# and that every op answers what the walk did (#1470).
recfast:
	@$(CHEZ) --script test/chez/recfast-test.ss

# What an optimizing compile emits for (R. …) and for record?/seq? over a proven
# record: the inlined ctor, the defrecord-only folds, and map destructuring that
# keeps reading slots (host/chez/run-recfold.ss, #1470).
recfold:
	@$(CHEZ) --script host/chez/run-recfold.ss

# Array backings: which Chez vector type each element kind stores its elements
# in (fxvector / bytevector / flvector / boxed vector), the fixnum-range
# widening, and that a boxed array of a typed kind still behaves.
arraybacking:
	@$(CHEZ) --script test/chez/array-backing-test.ss

# A large byte array (64KB up) is one the collector marks in place, never copies:
# Chez pins a huge allocation only when it takes fresh segments, and an unpinned
# one in a mostly-free chunk was copied at every full collection (#1225). Pinned
# by address across collections, which is deterministic where a pause is not.
largebytesgc:
	@$(CHEZ) --script test/chez/large-bytes-gc-test.ss

# ...and so is a large long, int or double array's: Chez has no immobile fxvector
# or flvector, so the backing is pinned to its array (lock-object) and released
# when the array is dropped (#1227). Pinned by address, and the release by the
# heap getting the memory back.
largefxgc:
	@$(CHEZ) --script test/chez/large-fx-gc-test.ss

# Direct-linking emission: a closed-world build binds top-level app defs to jv$
# Scheme bindings and routes app->app calls/refs to them, skipping var-deref +
# jolt-invoke; ^:dynamic/^:redef and nested defs opt out.
directlink:
	@$(CHEZ) --script test/chez/directlink-test.ss

# a direct-linked call racing a redefinition of its callee on another thread
linkedrace:
	@$(CHEZ) --script test/chez/linked-call-race-test.ss

# The seed mint's in-order visibility gate: a form that names a var defined
# below it (a binding, a #', a call, a qualified ref) is refused on every remint
# pass, as an in-order load refuses it, instead of compiling against the
# previous seed's copy of the var.
mintgate:
	@$(CHEZ) --script test/chez/mint-gate-test.ss

# Unique anon-fn letrec names + source-form registration (R1): a user-ns anon
# literal registers jfn$<ns>/<def>$<n> -> {form, ns, free-names} and the live
# closure's inspector name must agree; system-ns closures stay unregistered.
fnform:
	@$(CHEZ) --script test/chez/fnform-test.ss

# On-demand analyzer smoke gate: runs every test/chez/ondemand/*.clj
# plain and under JOLT_ON_DEMAND=1, requiring byte-identical
# stdout and verifying via jolt-ondemand-stats that on-demand executed.
ondemand: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh test/chez/ondemand-smoke.sh
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" JOLT_OD_TIER_THRESHOLD=1 sh test/chez/ondemand-smoke.sh

# No read of a local on demand finds the slot its last use emptied, in a sample of the
# corpus with nothing tiered up.
ondemandreads:
	@JOLT_ON_DEMAND=1 JOLT_OD_TIER_THRESHOLD=0 JOLT_CORPUS_READS=1 JOLT_CORPUS_LIMIT=2400 \
	  $(CHEZ) --script host/chez/run-corpus.ss

# Protocol calls on built-in types answer from the flat table (protocols.ss
# proto-host-vtable-ref) as the tag walk would, across extension, redefinition and
# class-graph changes. On demand too, where the call site is ondemand.ss's.
protohost: testbin
	@for t in 0 1; do JOLT_NO_USER_DEPS=1 JOLT_OD_TIER_THRESHOLD=$$t "$${JOLT_BIN:-target/release/jolt}" script test/chez/protocol-host-vtable.clj || exit 1; done
	@JOLT_NO_USER_DEPS=1 "$${JOLT_BIN:-target/release/jolt}" run test/chez/protocol-host-vtable.clj

# StringBuilder's pending pieces and the Iterator over each collection.
sbiter: testbin
	@JOLT_NO_USER_DEPS=1 "$${JOLT_BIN:-target/release/jolt}" script test/chez/sb-and-iterator-fast-paths.clj
	@JOLT_NO_USER_DEPS=1 "$${JOLT_BIN:-target/release/jolt}" run test/chez/sb-and-iterator-fast-paths.clj

# A fiber is not preempted while Chez expands code (rt.ss sa-expand-around!):
# 200 fibers at the tightest quantum each compile code that uses jolt's macros,
# exercising the same expansion path as strict evaluation.
expandpreempt:
	@bin/jolt run test/chez/expand-preempt-test.clj

# A constant pool's scope nesting does not grow with the pool (a let* pool is
# quadratic in Chez's compile; see pool-layers in backend_scheme.clj).
poolshape:
	@$(CHEZ) --script test/chez/pool-shape-test.ss

# Every clojure.core fn must be nameable in value position: the state image
# writes a procedure as its var NAME, and a native that is set!-extended after
# its def-var! leaves a procedure nothing named — so values built from it stop
# being writable, silently. Swept from the var table, so a fn added later is
# covered without anyone remembering.
coreproc:
	@$(CHEZ) --script test/chez/core-proc-name-test.ss

# Compilation-unit context: the emit-session state (mode flags, direct-link
# registries, ctor shapes, gensym, cache cells) is per-unit, so two units are
# isolated (reentrant) and a flag set under one never leaks into another.
unitcontext:
	@$(CHEZ) --script test/chez/unit-context-test.ss

# Every numeric fast-path op at every arity it admits, derived from op-registry:
# the specialized form compiles, agrees with the generic path, and actually emits
# its specialization. op-registry names a proc per kind without saying what arity
# that proc takes, so this is what pins the two together.
oparity:
	@$(CHEZ) --script test/chez/op-arity-test.ss

# Every numeric fast-path op keeps its call's source position: the calls a
# macro's template makes carry the use's position, so a sampled frame stopped at
# one reads at the arithmetic's line, not the fn's def line (jolt-1q1xz). Derived
# from op-registry, and the annotated read must expand as the plain read does.
arithsource:
	@$(CHEZ) --script test/chez/arith-source-test.ss

# A loop's interrupt check carries the position of the loop's jump back to its
# head (chez-patches/0014), so a sampled loop with no out-of-line call reads at
# a line in its body, not its fn's def line. Skips on a stock Chez unless
# JOLT_REQUIRE_LOCKFREE_CHEZ=1 (CI).
loopsource:
	@$(CHEZ) --script test/chez/loop-source-test.ss

# A memory fault writes its context to stderr (the address, the procedure the pc
# is in, the Scheme frames under it) and the error it raises carries those
# frames as a continuation, which is what a jolt stack trace is read from
# (chez-patches/0016; #2259, #2266). JOLT_FAULT=abort and =off. Each case faults
# in a child process. Skips on a stock Chez unless JOLT_REQUIRE_LOCKFREE_CHEZ=1 (CI).
faultcontext:
	@sh test/chez/fault-context-test.sh

# The kernel can claim a terminal, which the REPL's line editor needs. A Chez
# built --disable-curses can't. Strict on macOS; elsewhere it skips on such a
# kernel unless JOLT_REQUIRE_CURSES=1.
termopen:
	@sh test/chez/term-open-test.sh

# A dirty card of old weak pairs or ephemerons records the youngest generation
# its cars reach after a collection (chez-patches/0017; #2266). Stock Chez
# under-recorded both (a weak car marked in place, an ephemeron's reached key),
# the card read clean, and a car was left pointing into a freed segment. The
# probe runs under Chez's heap verifier. Skips on a stock Chez unless
# JOLT_REQUIRE_LOCKFREE_CHEZ=1 (CI).
dirtycard:
	@sh test/chez/dirty-card-youngest-test.sh

# Inspector information asked for with procedure source information keeps the
# source positions and drops the s-expressions Chez prints from the expanded
# code (chez-patches/0015), which were most of a compiled namespace's heap.
# Skips on a stock Chez unless JOLT_REQUIRE_LOCKFREE_CHEZ=1 (CI).
inspectorsexpr:
	@$(CHEZ) --script test/chez/inspector-sexpr-test.ss

# Inlining through a top-level definition (chez-patches/0010): a callee defined
# with sa-define-inlinable! is inlined into a guarded call compiled afterward,
# the guard falls back, and a symbol is defined once. The inlining rows skip on
# a stock Chez unless JOLT_REQUIRE_LOCKFREE_CHEZ=1 (CI).
toplevelinline:
	@$(CHEZ) --script test/chez/top-level-inline-test.ss

# unchecked-add/-subtract/-multiply past the fixnum range: the kernel's 64-bit
# wraparound entries (chez-patches/0008) and seq.ss's fallback without them,
# both against the exact result masked to 64 bits (#1649).
s64wrap:
	@$(CHEZ) --script test/chez/s64-wrap-test.ss

# Hint-directed fast arithmetic: ^double/^long param hints (and float literals)
# lower arithmetic to Chez fl*/fx* ops; un-hinted integer code stays generic.
numeric:
	@$(CHEZ) --script test/chez/numeric-test.ss

# What the types pass and the checker claim of a library fn (its signature, the
# op-registry's flags), run against the actual functions on representative values
# of every kind. A wrong entry is a silent miscompile, or a compile error on a
# program that runs; see rettype-check.clj.
rettype:
	@$(CHEZ) --script test/chez/rettype-test.ss

# Random programs against the same claims: the value is of the type inferred, a
# call the checker rejects did not return, and the optimized program answers the
# same. TYPE_FUZZ_FROM and TYPE_FUZZ_COUNT choose the programs, by number, and
# TYPE_FUZZ_DEFS how many of them have definitions, which their calls are checked by.
typefuzz:
	@$(CHEZ) --script test/chez/type-fuzz-test.ss

# java.lang.Math over proven flonum operands lowers to the native Chez flonum op
# (flsqrt/flatan/…), result typed :double so flonum contagion holds; an untyped
# arg or an all-integer Math/abs stays the generic string-keyed host-static-call.
mathfl:
	@$(CHEZ) --script host/chez/run-mathfl.ss

# The flonum payload probe in scheme-adapter-runtime.ss reads nothing in front of
# the flonum (#1337): run against a flonum at the start of a page after an
# inaccessible one, the old upward probe faults (and kills a MinGW scheme.exe).
flonumdisp:
	@$(CHEZ) --script test/chez/flonum-disp-test.ss

# (aget ^doubles a i): a primitive-array param hint lowers aget to an unboxed
# flvector-ref (jolt-flaget) typed :double, so surrounding arithmetic unboxes to
# fl+; an untyped aget stays the native jolt-nth.
flarr:
	@$(CHEZ) --script host/chez/run-flarr.ss

# IR inlining: a small single-arity defn is spliced at call sites (under optimize
# + direct-link, closed-world guarantee), with ^double/^long entry/return
# coercions carried through via :coerce nodes.
inline:
	@$(CHEZ) --script test/chez/inline-test.ss

# Tree-shake soundness: build example apps (incl. deps.edn git-lib apps) default vs
# --tree-shake and require identical output. Slow (two builds per app); not in the
# default gate. Needs the examples repo beside the main checkout, or $JOLT_EXAMPLES;
# skips without the Chez kernel dev files.
shakesmoke: testbin
	@JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/tree-shake-smoke.sh

# The no-git-dep tree-shake correctness fixtures only (ns-publics/defonce/
# data-reader apps under test/chez) — build in seconds, no examples repo needed,
# so they run in `make test`/ci. The git-dep apps stay in the manual shakesmoke.
shakelocal: testbin
	@SHAKESMOKE_SCOPE=local JOLT_BIN="$${JOLT_BIN:-target/release/jolt}" sh host/chez/tree-shake-smoke.sh

# Runtime load-manifest drift guard: cli.ss (the live entry) and bootstrap.ss
# (the seed rebuilder's reduced set) hand-mirror build.ss's bld-runtime-manifest;
# this diffs them so a load added to one but not the other fails the gate.
manifestcheck:
	@sh host/chez/manifest-check.sh

# README truncation guard. Tools that feed the README to a model cut it at a byte
# budget (15000 is a common default) with no marker, so anything past the cut is
# not "further down the page", it is absent. When "Differences from Clojure" sat
# at the 19KB mark a reader saw the java.* shims, never saw what they are not,
# and reasoned about JVM daemon threads for the rest of a task. So the section
# has to END inside the budget, not begin near it. 12000 leaves room for a 12KB
# cut and for the section to grow.
README-DIFF-CEILING := 12000
readmecheck:
	@end=$$(LC_ALL=C awk '/^## Differences from Clojure$$/ {seen=1; next} \
	                      seen && /^## / {print off; found=1; exit} \
	                      {off += length($$0) + 1} \
	                      END {if (!found) print (seen ? off : -1)}' README.md); \
	 if [ "$$end" -lt 0 ]; then \
	   echo "readmecheck: README.md has no '## Differences from Clojure' section" >&2; exit 1; fi; \
	 if [ "$$end" -gt $(README-DIFF-CEILING) ]; then \
	   echo "readmecheck: 'Differences from Clojure' ends at byte $$end, past the $(README-DIFF-CEILING) ceiling." >&2; \
	   echo "  A truncating fetch would cut it. Move it earlier or shorten what precedes it;" >&2; \
	   echo "  contributor-facing prose belongs in CONTRIBUTING.md." >&2; exit 1; fi; \
	 for f in CONTRIBUTING.md llms.txt; do \
	   [ -f "$$f" ] || { echo "readmecheck: $$f is missing (README links to it)" >&2; exit 1; }; \
	 done; \
	 sh tools/readmeclaims.sh || exit 1; \
	 echo "readmecheck: divergences end at byte $$end (ceiling $(README-DIFF-CEILING))"

# PSL R1 portability lint gate: fails when a blocklisted Chez-only identifier
# appears in a host file that is not allowlisted for it (and on stale allowlist
# lines, and on any line naming a non-target-owned file). Allowlist seeded from
# current reality; the R10 end state is the two target-owned files.
portcheck:
	@sh host/chez/portability-check.sh

# The two hand-mirrored host file pairs (chez/rt.ss <-> gambit/rt-core.ss and the
# two hasheq.ss) must not drift: a procedure defined in BOTH has to be identical
# unless mirror-drift-allowlist.txt records the split as deliberate. Everything
# else the hosts share is generated and gated by its own generator check; these
# two pairs were kept in step by hand with nothing watching. Compares read
# DATA, so reformatting is not drift, and a stale allowlist line fails too.
mirrordrift:
	@sh host/chez/mirror-drift-check.sh

mirrordrift-regen:
	@sh host/chez/mirror-drift-check.sh --regen

# host/chez/regex-dfa.ss holds COPIES of four vendored irregex procedures with
# deliberate changes. Fails when the submodule's original has moved on, so a
# vendor bump cannot leave jolt shadowing a stale copy in silence.
regexdfacheck:
	@sh host/chez/regex-dfa-check.sh

regexdfacheck-regen:
	@sh host/chez/regex-dfa-check.sh --regen

# host/chez/java/regex-anchor-sre.scm is a COPY of one vendored irregex procedure
# (sre->procedure) with one deliberate change. Same staleness gate as the DFA
# shadow: fails when the submodule's original has moved on.
regexanchorcheck:
	@sh host/chez/regex-anchor-check.sh

regexanchorcheck-regen:
	@sh host/chez/regex-anchor-check.sh --regen

# The DFA work budget itself (#945): the pattern that took ~5s / never finished
# takes the backtracker, a small one still gets a DFA, and the two engines agree
# on every match. Deterministic — which engine a pattern got — not a clock.
regexdfa:
	@$(CHEZ) --script test/chez/regex-dfa-test.ss

# Top-level host procedures nothing calls. A definition whose last caller went
# away is still compiled into every binary and still copied forward into the
# Gambit half by gen-records.ss — four of the first batch were dead in BOTH
# copies for exactly that reason. Counts a name referenced when it appears as a
# token anywhere OUTSIDE a comment, string bodies included (the backend emits
# calls as text), or when an identifier inside a string literal is its stem and
# the tail is all digits: (str "jolt-ffi-varargs-proc" k) reaches proc0..proc3,
# and a gate without that rule would have deleted every varargs FFI binding.
deadhost:
	@sh host/chez/dead-host-check.sh

# A top-level define that rebinds a name a define-record-type generated. The
# host files share one top level, so the later define wins silently and every
# reader of the field gets the other procedure (the fiber record's waiter field
# read through fibers-async.ss's handler allocator).
recordshadow:
	@$(CHEZ) --script host/chez/record-shadow-check.ss

# Every head the back end writes into its output must be one munge-name renames
# a user local away from; the list of those names is kept by hand and drifted
# (a local named pair? or fx+ called itself in place of the runtime procedure).
emittedheads:
	@JOLT_NO_USER_DEPS=1 bin/jolt run host/chez/emitted-heads-check.clj

census:
	@sh host/chez/portability-check.sh --census

# PSL R2 adapter contract gate: assert every CONTRACT.txt name is bound in
# (chezscheme). The chez adapter defines nothing — this only fails when the
# contract file lists a name Chez does not provide.
adaptercheck:
	@$(CHEZ) --script host/scheme-adapter/chez.ss

# The derived host properties (sa-os-family / sa-arch / sa-endian, and
# sa-ios-device? where iOS and a Mac differ) are all host logic may ask about
# the platform, so one wrong row is a wrong SIGCHLD, LC_TIME and struct-stat
# offset at once. The row that broke in #796 — a portable-bytecode tag, which
# names no OS — is only reachable from a host we do not build on, so the table is
# pinned per tag rather than per running machine.
hostprops:
	@$(CHEZ) --script test/chez/host-derived-props-test.ss

# java/text-normalize.ss reads every Unicode property it needs back out of the
# running Chez, but one — whether a character composes BACKWARD — can only be
# derived by decomposing the whole code point space, so it is pinned in the
# file. A miss is a wrong answer, not a slow one: the fast path would split a
# Hangul syllable or an Indic vowel sign away from its base. Unicode keeps
# adding these, so this re-derives the set from the Chez in hand and diffs it,
# then runs the fast path against Chez over every code point and ~20k strings.
normalizecheck:
	@$(CHEZ) --script test/chez/normalize-fastpath-test.ss

# The host method registry's tag relations (host-static.ss alias / derive): a
# derivation must agree with the class graph (the child's class a strict
# descendant of the parent's, both tags naming a class), the chain cannot cycle,
# an alias of a derived tag inherits the link, and reflection lists a shadowed
# member once. Also re-checks every derivation the runtime itself registers, and
# that every arm of the class and print walks answers from a value's type or is
# marked live, since the walks keep one value's answer for its whole type.
hostregistry:
	@$(CHEZ) --script test/chez/host-registry-test.ss

apiinventory:
	@bin/jolt run test/chez/api-manifest-test.clj

apiruntime:
	@bin/jolt run test/chez/api-runtime-test.clj

# These two compare against the JDK, so they need the certify oracle, and skip
# without it as certify does (the Termux shards have no JVM).
API-ORACLE := command -v clojure >/dev/null 2>&1 && sh test/conformance/oracle-java.sh >/dev/null 2>&1

apidocs:
	@if $(API-ORACLE); then \
		tools/gen-api-manifest.sh bin/jolt local target/api/jolt-api.edn; \
	else \
		echo "apidocs: clojure or the pinned JDK not found — skipped"; \
	fi

apidocscheck: apiinventory apiruntime
	@if $(API-ORACLE); then \
		tools/gen-api-manifest.sh bin/jolt local target/api-check/1/jolt-api.edn && \
		tools/gen-api-manifest.sh bin/jolt local target/api-check/2/jolt-api.edn && \
		diff -r target/api-check/1 target/api-check/2 && \
		tools/test-api-manifest.sh; \
	else \
		echo "apidocscheck: clojure or the pinned JDK not found — skipped"; \
	fi

# The side tables a namespace load writes (class-graph name tables, callsite
# membership, def-ordinal stamps) answer as the slower structures they replaced.
loadtables:
	@$(CHEZ) --script test/chez/load-tables-test.ss

# Every host member answers the JVM's arities: a member that takes any count is
# a JVM varargs member with a `varargs` row in host-static.ss, every arity row
# names a registered member, and a fixed row narrowed its member. An open member
# passes the invocation layer's arity check for every call, so an extra argument
# was silently dropped (jolt#1020).
hostarity:
	@$(CHEZ) --script test/chez/host-arity-test.ss

# A nil where every overload of a static takes a primitive is the Reflector's
# "No matching method", not a NullPointerException from the shim: each row of
# host-static-nil-prim-rows names a registered member, and refuses (jolt#1928).
hostnilprim:
	@$(CHEZ) --script test/chez/host-nil-prim-test.ss

# Every enum the runtime models is declared through the enum model
# (java/enums.ss): no class reaches java.lang.Enum, or carries the ENUM modifier,
# without values/valueOf, Class.isEnum, Enum/valueOf and Enum's methods.
enummodel:
	@$(CHEZ) --script test/chez/enum-model-test.ss

# Every modelled class the JDK marks Comparable or Number is marked so in the
# class graph, so the default comparator takes its values (sorted-set of a URI);
# test/chez/jdk-comparable.txt is generated by tools/gen-jdk-comparable.clj.
comparablemodel:
	@$(CHEZ) --script test/chez/comparable-model-test.ss

# Host shims that load on first reference (host/chez/lazy-shims.ss, #1517): the
# index is current, every lazy file keeps the rules a late load needs (no
# override, no outside reference, no reordered arm, and a lazy boot whose
# registries match an eager one's), and each kind of reference loads its file.
lazyshims:
	@CHEZ='$(CHEZ)' $(CHEZ) --script tools/lazy-shims-gen.ss --check
	@CHEZ='$(CHEZ)' $(CHEZ) --script test/chez/lazy-shims-test.ss
	@$(CHEZ) --script test/chez/lazy-hoist-test.ss

# Every java.util collection shim round-trips through a state image (its
# contents, order, comparator and class), or is refused naming its class.
imagecoverage:
	@$(CHEZ) --script test/chez/image-coverage-test.ss

# The process's own symbol handle is loaded once per process: Chez walks every
# loaded handle with dlsym before its static "(cs)" table, so the 57 boot-time
# loads made each foreign miss (and inspect/object) a 2 ms walk.
foreignhandles:
	@$(CHEZ) --script test/chez/foreign-handles-test.ss

# A host-object method call site caches what the host-type arm resolved: a
# cached call answers what dispatch does, sees arms and methods registered
# after it, and allocates nothing of its own.
hostsite:
	@$(CHEZ) --script test/chez/jhost-method-site-test.ss

# An unhinted method call allocates its argument vector and at most one arg
# list: no arm converts the rest args before testing the receiver.
dispatchalloc:
	@$(CHEZ) --script test/chez/method-dispatch-alloc-test.ss

# A Matcher owns its match vector and source triple: repeated finds allocate
# the result, not the machinery; .group reads the last match, none after a miss.
regexmatcher:
	@$(CHEZ) --script test/chez/regex-matcher-test.ss

# A one-unit look-behind must stop rescanning from the chunk start (#1062): the
# `^`/`$`/`\A`/`\Z` anchors build on such look-behinds, so the vendored O(position)
# compile made every anchored pattern quadratic / unusable on a whole file. The
# witness is deterministic — the general path calls `wrap-end-chunker`, the fast
# path never does — plus JVM-verified answers, so no clock.
regexanchor:
	@$(CHEZ) --script test/chez/regex-anchor-test.ss

# java.util.regex's `^`/`$`/`\Z` are compiled as zero-width PRIMITIVES
# (host/chez/java/regex-anchors.ss), not as the look-ahead/look-behind SREs they
# are equivalent to. The SREs stay registered as those primitives' expansions, so
# the gate is differential: the same pattern compiled both ways must report the
# same matches over every terminator (\n, \r, \r\n, NEL, LS, PS) in every
# position. Also pins the `or`-to-char-set fold, and what it must refuse.
regexanchorprims:
	@$(CHEZ) --script test/chez/regex-anchor-prims-test.ss

# The backtracking matcher (host/chez/java/regex-anchor-sre.scm) against JDK 21
# answers on the shapes it refused, hung on, or took exponential time over: a
# repetition whose body can match empty, nested quantifiers the JVM's loop memo
# keeps linear, and char-set unions. The exponential rows run under a fixed
# engine-tick budget, so there is no clock.
regexbacktrack:
	@$(CHEZ) --script test/chez/regex-backtrack-test.ss

# clojure.string/replace must emit the replacement for a ZERO-WIDTH match —
# #"" , (?=x), (?m)^/(?m)$ — then advance one char past it, the same rule re-seq
# and the matcher's .find use. re-replace bumped `start` and dropped the
# replacement text, so every zero-width match replaced with nothing.
regexreplace:
	@$(CHEZ) --script test/chez/regex-replace-zero-width-test.ss

# A malformed pattern is a PatternSyntaxException whose message reads exactly
# like the JVM's ("<description> near index N", the pattern, the caret line):
# host/chez/java/regex-translate.ss's java-syntax-check mirrors Pattern's own
# scan. The vectors are JDK getMessage() output captured verbatim, plus the
# refusals jolt makes of patterns the JVM compiles (known-divergences.edn).
regexsyntax:
	@$(CHEZ) --script test/chez/regex-syntax-test.ss
	@$(CHEZ) --script test/chez/regex-compare.ss

# java.io.File/getCanonicalPath's LEXICAL half, per platform (#991). On Windows
# realpath(3) is not bound, so the fallback IS getCanonicalPath there — and its
# POSIX-only spelling rejoined every segment as "/" + segment, answering
# "/C:/Users/x/a.txt" for a drive-absolute path, which no later read or write
# could open. Like hostprops, the rows that broke are unreachable from the host
# CI runs on, so the platform (and realpath itself) is a parameter.
winpath:
	@$(CHEZ) --script test/chez/win-path-test.ss

# The rest of the Windows answers a Linux runner cannot observe (#1074): the
# PATH-LIST separator (";" there, because ":" is the drive suffix, so a ":"-split
# cut every entry in half and fs/which never found anything), the ProcessBuilder
# program resolver (";"-split PATH, drive-rooted and UNC programs, PATHEXT), the
# java.nio.file Path root (a drive path read as relative, so fs/absolute? was
# false and getParent walked off the drive letter), java.io.tmpdir (TMPDIR only,
# which Windows does not set), File/listRoots, and the replace-rename that spit
# and the AOT publish steps depend on — Windows refuses a rename onto an
# existing destination, so the second spit to any path threw. Same arrangement
# as winpath and hostprops: the platform is a parameter, so the rows that broke
# are pinned from the host CI runs on. The end-to-end half, which needs a real
# Windows filesystem, PATH and process table, is the windows-deps job in
# .github/workflows/tests.yml.
winplatform:
	@$(CHEZ) --script test/chez/win-platform-test.ss

# Every name the runtime's Scheme refers to is defined by something it loads, and
# every procedure it calls by name takes that many arguments, including in the
# branches only Windows or macOS takes, which no gate runs here.
unboundnames:
	@$(CHEZ) --script test/chez/unbound-names-test.ss

# The Windows parity reports (#1108 spawn, #1109/#1117 PushbackReader close,
# #1118 file: URLs, #1119 mtimes) as their own repros, end to end through the
# CLI. A POSIX run checks the portable half; the rows it exists for are the
# Windows ones, which run in the windows-deps job and, locally, under Wine
# (tools/wine: `tools/wine/run.sh jolt-nt test/chez/win-parity-smoke.clj`).
winparity:
	@$(CHEZ) --script host/chez/cli.ss test/chez/win-parity-smoke.clj

# The boot image's LZ4 ceiling (jolt-lang/jolt#886). Chez cannot read back a big
# enough LZ4 fasl entry, and 0.8.5's vfasl boot is one entry per input boot file
# rather than one per top-level form — so a large enough app built a binary that
# died in Sbuild_heap. build.ss re-encodes such an image with gzip; this measures
# the ceiling of the kernel in front of it (undefined behaviour, so 2^28 on some
# platforms and 2^29 on others), then pins that jolt's constant sits safely under
# it, plus the entry scanner and both fallbacks. JOLT_MAX_HEAP=off because some
# of the checks have to allocate at the ceiling to ask the question at all, and
# the runtime's own heap bound would otherwise answer first.
vfaslceiling:
	@JOLT_MAX_HEAP=off $(CHEZ) --script test/chez/vfasl-ceiling-test.ss

# Equal string constants share one object in a vfasl image (jolt-50zg,
# chez-patches/0004): compile-file makes every literal its own object, one fasl
# entry per form, and a hello app's heap held 788 copies of "clojure.core". The
# patched converter keeps the first string of each content. Checked on a patched
# kernel (or under JOLT_REQUIRE_LOCKFREE_CHEZ=1); a stock one reports and passes.
vfaslstrings:
	@$(CHEZ) --script test/chez/vfasl-shared-strings-test.ss

# Negative bignum constants keep their value in a vfasl image (chez-patches/
# 0012): stock Chez stored a negative bignum's two's-complement bits as its
# magnitude, so a built binary printed -2^60-1 as -17293822569102704639.
vfaslbignums:
	@$(CHEZ) --script test/chez/vfasl-negative-bignum-test.ss

# A procedure that refers to itself is eq? to itself in a vfasl image (chez-patches
# 0018): stock Chez copied its closure twice, so in a built binary a map keyed by
# a fn missed the fn the fn itself returned.
vfaslselfclosure:
	@$(CHEZ) --script test/chez/vfasl-self-closure-test.ss

# A collection doesn't wait for a thread to make up to 1000 more foreign calls
# (chez-patches/0019).
collecthurry:
	@$(CHEZ) --script test/chez/collect-hurry-test.ss

# The build-side shapes `jolt build`'s back-end cost depends on (#1059): small
# init procedures, the back end's collect trip, a failed vfasl that says so, and
# the per-unit compile/convert caches.
buildscaling:
	@JOLT_MAX_HEAP=off $(CHEZ) --script test/chez/build-scaling-test.ss

# The build driver's :static native plumbing below `jolt build` (#1205, #1207):
# the build-time preload resolves one archive against another (one object from
# all of them, a dependent archive first here), a non-PIC archive in the set is
# skipped on its own, the same archive is linked once, bld-mkdir-p ends its walk
# at a root, and build.ss loads under a bare-name JOLT_CHEZ.
buildnatives:
	@$(CHEZ) --script test/chez/build-natives-test.ss

# Where the runtime's boot image segments end: at top-level form
# boundaries inside a file, not only at file ends, so a segment's image stays
# under a standard chunk; a scanner that loses its place stops the build.
buildsegments:
	@$(CHEZ) --script test/chez/build-segments-test.ss

# The other half of the same rule: knowing the platform is only useful if the
# struct stat offsets it selects are the ones this machine actually uses. The
# gate measures the layout with no identity to go on — the pb case — and then
# reads a file whose mode it just set, which no offset that merely happens to
# carry S_IFDIR would answer correctly.
statlayout:
	@$(CHEZ) --script test/chez/stat-layout-test.ss

# Every lock in the runtime must route through jolt's wrapper, because
# preemption is refused while one is held and that only works if the runtime can
# tell. A wrapper nobody is obliged to use decays into the hand-marked scheme it
# replaced, which is how the previous mechanism kept missing regions. The
# allowlist records today's unmigrated sites and must only ever shrink.
lockcheck:
	@sh host/chez/lock-check.sh

# Two threads writing one Chez hashtable lose entries or link a bucket into a cycle, so
# every table the running program can write needs a mutex, and the same one at each
# write. The gate reads the runtime as data, works out the locks each write holds, and
# fails on a table whose writes share none. A use it cannot follow takes a line with its
# reason in host/chez/table-lock-allowlist.txt.
tablelockcheck:
	@sh host/chez/table-lock-check.sh

# Every multimethod epoch bump goes through mm-epoch-bump!, whose release fence
# (paired with mm-resolve-table's acquire) keeps the dispatch caches from pairing
# a new epoch with an old method on arm64.
mmepochcheck:
	@sh host/chez/mm-epoch-check.sh

# Every parameter of the runtime says which threads its value is for. Chez copies a
# thread parameter into each thread forked while it is set, and a pool's worker that
# a binding, a transaction or a reader's options reached keeps them for good.
threadparamcheck:
	@sh host/chez/thread-param-check.sh

# The other half of the same rule: a fiber never leaves the CPU while its carrier
# holds a counted lock. lockcheck above proves the runtime can TELL that a lock is
# held; this one proves nothing parks while one is. It reads every host .ss as data,
# closes "can park" over the call graph, and fails on a call to anything in that
# closure from inside a jolt-with-mutex region — which is what the previous lexical
# scan could not see, because the park was one call past the region (jolt-04ee). It
# also fails if a switch point stops calling the runtime assertion, so the two
# halves cannot be removed independently.
parkcheck:
	@sh host/chez/park-lock-check.sh

# A guard of the runtime's that takes only some exceptions goes back into the
# raise to hand on the rest, so what it passes on its way out runs twice: a
# program's finally, a load's entry, a lock's release. jolt-catch-when (values.ss)
# is the one to use there; this reads every host .ss as data and fails on a guard
# with no catch-all clause.
guardcheck:
	@$(CHEZ) --script host/chez/guard-check.ss

# jolt.host/sh is Chez's `system`, which is cmd.exe on Windows: `mkdir -p a/b`
# there creates a directory named `-p`, and mv/rm/touch/test/find are not
# commands at all. So the resolver does its filesystem work through filesystem
# calls, and the shell is left for git, which is a real program; jars are read in
# place. The two spellings look alike in the source, so the rule is checked
# rather than remembered.
shelloutcheck:
	@sh host/chez/shellout-check.sh

# errno survives only until the next thing that can set it, and reading it is
# itself a foreign call — so a syscall wrapper must capture it once, at the
# syscall, and branch on the value. See the script for what asking twice cost.
errnocheck:
	@sh host/chez/errno-check.sh

# A java class shows a value as String.valueOf or str does, not as print does,
# whose collections leave their strings unquoted.
strrender:
	@sh host/chez/java-render-check.sh

# Makefile dependency selection: explicit Chez overrides must bypass local
# Makes provisioning so release jobs retain their chosen compiler and libc.
makefilesmoke:
	@bash test/makefile-smoke.sh

# tools/version.sh is the one definition of a checkout's version (bin/jolt,
# build-jolt.ss and the release workflow all read it). The property: release
# tags only, so the rolling `vnightly` tag the nightly moves to main's head is
# never the answer, and a checkout with no release tag reachable answers
# dev-g<sha>, which no :jolt/min-version floor can misread as a version.
versionsmoke:
	@bash test/version-smoke.sh

# ci/apply-chez-patches.sh can be run again on a patched Chez tree, and
# tools/cross-compile/make-pack.sh refuses one that is not patched (#2558).
chezpatches:
	@sh test/chez-patches-smoke.sh

# No AI-assistant attribution in the commits this tree adds to origin/main: a
# session-link trailer, a co-author line, a generated-with footer. Commit
# messages here describe the change and nothing else, and a session link is a
# private URL. tools/attributioncheck.sh scans origin/main..HEAD (HEAD alone
# when the remote branch is unknown); the same script is the commit-msg hook
# `make hooks` installs, and CI's attribution job runs it over the pushed or PR
# range with full history.
attributioncheck:
	@sh tools/attributioncheck.sh

# NOTICE names every third-party work jolt embeds or adapts, with its license
# text in licenses/; this fails when a submodule, a license file, a named
# source's copyright line or the release packaging drifts from it.
noticecheck:
	@sh tools/noticecheck.sh

# The object monitor's lock-free owner word (host/chez/java/concurrency.ss),
# model-checked over every interleaving. Manual: it needs SWI-Prolog, which the CI
# images do not carry. Run it after touching monitor-enter!/monitor-exit!.
monitormodel:
	@command -v swipl >/dev/null || { echo "monitormodel: needs swipl (SWI-Prolog)" >&2; exit 1; }
	@swipl -q -g main -t halt tools/monitor-model.pl

# The enum model's lock-free tables (host/chez/java/enums.ss), model-checked over
# every interleaving of two declaring writers and two readers: no torn read, no
# lost declaration, both mutants caught. Manual, like monitormodel: needs swipl.
enumregistrymodel:
	@command -v swipl >/dev/null || { echo "enumregistrymodel: needs swipl (SWI-Prolog)" >&2; exit 1; }
	@swipl -q -g main -t halt tools/enum-registry-model.pl

# Copy-on-write publication (CopyOnWriteArrayList/Set, ConcurrentSkipListMap/Set):
# no torn read, no deadlock, no lost update over every interleaving, and four
# broken protocols caught. Manual, like monitormodel: needs swipl.
cowpublishmodel:
	@command -v swipl >/dev/null || { echo "cowpublishmodel: needs swipl (SWI-Prolog)" >&2; exit 1; }
	@swipl -q -g main -t halt tools/cow-publish-model.pl

# Fail-fast iteration (ArrayList/LinkedList modCount, the ArrayDeque ring buffer):
# no false or missed ConcurrentModificationException, no element skipped or
# handed out twice, the ring refines a list, and nine broken versions caught.
# Manual, like cowpublishmodel: needs swipl.
failfastmodel:
	@command -v swipl >/dev/null || { echo "failfastmodel: needs swipl (SWI-Prolog)" >&2; exit 1; }
	@swipl -q -g main -t halt tools/failfast-model.pl

# Install the repository's git hooks into .git/hooks (copies, so a clone that
# never runs this is unaffected; re-run after a hook changes).
hooks:
	@for h in tools/git-hooks/*; do cp "$$h" ".git/hooks/$$(basename "$$h")"; chmod +x ".git/hooks/$$(basename "$$h")"; echo "installed .git/hooks/$$(basename "$$h")"; done

# JVM oracle: certify the corpus against reference Clojure. Skips if clojure absent.
# The oracle's Clojure version AND JDK are READ from the committed profile, which
# certify.clj also checks the running oracle against — so each pin has one source,
# and bumping the oracle is a profile edit rather than two edits that can drift
# apart. With JAVA_CMD unset, test/conformance/oracle-java.sh finds the pinned
# JDK and it is handed to the launcher; certify.clj still refuses whatever JDK
# actually runs if it is not the pinned one.
# The reference JVM renders locale-dependent text (zone names in SimpleDateFormat,
# say) for its default locale, which it takes from the machine: on an en_AU Mac
# "zzz" prints GMT-05:00 where en_US prints EST. Pin the locale the corpus was
# recorded in, so certify gives the same verdict on every machine.
CERTIFY_JVM_OPTS = -J-Duser.language=en -J-Duser.country=US

certify:
	@if command -v clojure >/dev/null 2>&1; then \
		v=$$(sed -n 's/^ :clojure-version "\([^"]*\)".*/\1/p' test/conformance/profile.edn); \
		if [ -z "$$v" ]; then echo "certify: no :clojure-version in test/conformance/profile.edn"; exit 1; fi; \
		jdk=$$(sed -n 's/^ :oracle-jdk \([0-9]*\).*/\1/p' test/conformance/profile.edn); \
		if [ -z "$$jdk" ]; then echo "certify: no :oracle-jdk in test/conformance/profile.edn"; exit 1; fi; \
		if [ -z "$$JAVA_CMD" ] && JAVA_CMD=$$(sh test/conformance/oracle-java.sh); then \
			echo "certify: JAVA_CMD=$$JAVA_CMD (profile pins JDK $$jdk)"; export JAVA_CMD; \
		fi; \
		deps="{:deps {org.clojure/clojure {:mvn/version \"$$v\"}}}"; \
		clojure $(CERTIFY_JVM_OPTS) -Sdeps "$$deps" -M test/conformance/certify.clj --self-test && \
		clojure $(CERTIFY_JVM_OPTS) -Sdeps "$$deps" -M test/conformance/certify.clj; \
	else \
		echo "certify: clojure not on PATH — skipped"; \
	fi

# Where the gambit gates find gsi and gsc: GAMBIT_PREFIX/bin, brew's
# gambit-scheme prefix by default (tests.yml builds 4.9.8 from source into
# /opt/gambit and passes GAMBIT_PREFIX=/opt/gambit). NEVER bare gsc/gsi (gsc on
# PATH is Ghostscript): always a prefix's binary. Absolute, because gambitboot
# and unbound-check.sh cd into host/gambit before running it.
GAMBIT_PREFIX ?= $(shell brew --prefix gambit-scheme 2>/dev/null)
GAMBIT_GSI := $(abspath $(GAMBIT_PREFIX))/bin/gsi
GAMBIT_GSC := $(abspath $(GAMBIT_PREFIX))/bin/gsc

# Every gambit gate is detection-gated like certify: no gambit, clean skip. With
# JOLT_REQUIRE_GAMBIT set the skip is a failure instead — tests.yml sets it, so
# an install step that quietly stopped installing cannot turn the gates into
# no-ops that read as green (the boot ran dead for two weeks with every gambit
# gate skipping on the runner). $@ names the gate in the message.
GAMBIT-SKIP = if [ -n "$$JOLT_REQUIRE_GAMBIT" ]; then \
	  echo "$@: no gambit at $(GAMBIT_PREFIX)/bin and JOLT_REQUIRE_GAMBIT is set" >&2; exit 1; \
	else \
	  echo "$@: gambit-scheme not installed (GAMBIT_PREFIX=$(GAMBIT_PREFIX)) — skipped"; \
	fi

# Gambit adapter gate (G1, jolt-mj95.2): loads host/gambit/{prelude-shims,
# scheme-adapter-runtime,hasheq}.ss under native gsi and asserts the
# CONTRACT.txt names + shim behavior.

# host/gambit/records-gambit.ss is GENERATED from the four host/chez records
# files — records.ss, records-coll.ss, protocols.ss, records-dispatch.ss — (the
# define-jrec-family phase wall — see gen-records.ss). Regenerate after every
# change to any of them.
gambitgen:
	$(CHEZ) --script host/gambit/gen-records.ss

# ...and this is what makes that an invariant rather than a note: regenerate into
# a temp file and diff. A records-file change that never reached the generated
# file fails here instead of silently leaving the Gambit host a release behind.
# Runs on Chez alone, so it gates in CI whether or not gambit is installed.
# Grenadine ships four namespaces it generates rather than commits, so half the
# source tree comes from the submodule and half from vendor/grenadine-generated
# (see the README there). Bumping one without refreshing the other mixes two
# Grenadine versions, which breaks far from the cause — so it is checked, not
# documented and hoped for.
# Compares the COMMIT, not the tag: a submodule checkout does not necessarily
# carry tags — CI's does not — so `git describe` fails there and a tag
# comparison would only ever pass on a developer's machine. That is exactly the
# environment-dependent gate that reads as green where it is never really
# checked, so the recorded VERSION carries the sha and this reads that.
grenadinecheck:
	@pinned=$$(git -C vendor/grenadine rev-parse HEAD 2>/dev/null); \
	  vendored=$$(sed -n 's/^[^#].* //p' vendor/grenadine-generated/VERSION 2>/dev/null | tr -d '[:space:]'); \
	  tag=$$(sed -n 's/^\([^# ][^ ]*\) .*/\1/p' vendor/grenadine-generated/VERSION 2>/dev/null); \
	  if [ -z "$$pinned" ]; then \
	    echo "grenadinecheck: vendor/grenadine is not checked out — run 'git submodule update --init'" >&2; \
	    exit 1; \
	  elif [ "$$pinned" = "$$vendored" ]; then \
	    echo "grenadinecheck: generated sources match the pinned submodule ($$tag $$(echo $$pinned | cut -c1-7))"; \
	  else \
	    echo "grenadinecheck: vendor/grenadine is at $$pinned but vendor/grenadine-generated records $$vendored ($$tag)" >&2; \
	    echo "  refresh the generated sources — see vendor/grenadine-generated/README.md" >&2; \
	    exit 1; \
	  fi

gambitgencheck:
	@out=$$(mktemp -d)/records-gambit.ss; \
	  GEN_RECORDS_OUT="$$out" $(CHEZ) --script host/gambit/gen-records.ss >/dev/null; \
	  if diff -q "$$out" host/gambit/records-gambit.ss >/dev/null; then \
	    echo "gambitgencheck: records-gambit.ss is current with the records files"; \
	  else \
	    echo "gambitgencheck: host/gambit/records-gambit.ss is STALE — run 'make gambitgen'" >&2; \
	    diff -u host/gambit/records-gambit.ss "$$out" | head -40 >&2; \
	    rm -f "$$out"; exit 1; \
	  fi; \
	  rm -f "$$out"

# host/gambit/seed/ is generated, not tracked (#2110): gen-seed.ss mints it on
# Chez from the Chez seed and the compiler sources. Every gate that boots or
# reads it depends on gambit-seed-fresh, which mints it when its stamp (the
# Chez seed's stamp and bytes, and gen-seed.ss: host/chez/seed-lib.sh) differs
# from the one it was minted under, so it is never stale against the tree. About
# 20 s when it mints, and only when gambit is installed: the gates it feeds skip
# otherwise.
gambit-seed-fresh:
	@if [ -x "$(GAMBIT_GSI)" ] || [ -x "$(GAMBIT_GSC)" ]; then \
	  sh host/chez/remint.sh --if-stale || exit 1; \
	  want=$$(sh -c '. host/chez/seed-lib.sh && seed_gambit_stamp') || exit 1; \
	  if [ ! -f host/gambit/seed/prelude.ss ] || [ ! -f host/gambit/seed/image.ss ] \
	     || [ "$$(cat host/gambit/seed/.stamp 2>/dev/null)" != "$$want" ]; then \
	    rm -f host/gambit/seed/.stamp; \
	    $(CHEZ) --script host/gambit/gen-seed.ss && printf '%s\n' "$$want" > host/gambit/seed/.stamp; \
	  fi; \
	fi

# Gambit seed-mint gate: mint the gambit seed into a temp dir on Chez. Fails
# when gen-seed.ss cannot run, as when a chez-only construct reaches the
# emission. Runs on Chez alone, so it gates in CI whether or not gambit is
# installed.
gambitseedcheck:
	@out=$$(mktemp -d); \
	  if GEN_SEED_OUT_DIR="$$out" $(CHEZ) --script host/gambit/gen-seed.ss > "$$out/mint.log" 2>&1; then \
	    echo "gambitseedcheck: the gambit seed mints from the current sources"; \
	    rm -rf "$$out"; \
	  else \
	    tail -20 "$$out/mint.log" >&2; \
	    echo "gambitseedcheck: gen-seed.ss FAILED — the gambit seed cannot be minted from current sources" >&2; \
	    rm -rf "$$out"; exit 1; \
	  fi

gambitcheck:
	@if [ -x "$(GAMBIT_GSI)" ]; then \
		"$(GAMBIT_GSI)" host/gambit/gambitcheck.ss; \
	else \
		$(GAMBIT-SKIP); \
	fi

# G2 kernel-test gate (jolt-mj95.4): the full booted manifest on native gsi,
# driven through the real natives. Same detection-gated shape as gambitcheck;
# a second on gsi. Run from the repo root (boot's irregex load is cwd-relative).
gambitkernel: gambit-seed-fresh
	@if [ -x "$(GAMBIT_GSI)" ]; then \
		"$(GAMBIT_GSI)" host/gambit/kernel-test.ss; \
	else \
		$(GAMBIT-SKIP); \
	fi

# G3 eval gate: real jolt source through jolt-compile-eval on the booted
# manifest + cross-minted seed, renders pinned to Chez captures. Detection-
# gated like gambitcheck. In the ci list: it is the only gate that runs
# emitted code on gsi end to end, and while it sat outside ci every row failed
# for two weeks (jolt-cw2p) with nothing red. Run from the repo root.
gambiteval: gambit-seed-fresh
	@if [ -x "$(GAMBIT_GSI)" ]; then \
		"$(GAMBIT_GSI)" host/gambit/eval-test.ss; \
	else \
		$(GAMBIT-SKIP); \
	fi

# Every Scheme global the full-profile boot references is defined — Gambit's
# own linker report over the compiled boot, minus what the record translator
# evals at runtime, against host/gambit/unbound-allowlist.txt (untaken paths;
# a stale line fails). The boot splices most of host/chez, so a Chez-side name
# reaching a shared file is otherwise an unbound global no Chez gate can see;
# mirrordrift only compares names defined on BOTH hosts. ~75s: it compiles the
# seed to js (text only, no C compiler, no node). Detection-gated. Ordered
# after gambitboot: both regenerate boot-full.ss, and under -j a reader must
# not open the file mid-rewrite.
gambitunbound: gambitboot gambit-seed-fresh
	@if [ -x "$(GAMBIT_GSC)" ]; then \
		JOLT_GSC="$(GAMBIT_GSC)" sh host/gambit/unbound-check.sh; \
	else \
		$(GAMBIT-SKIP); \
	fi

gambitunbound-regen: gambit-seed-fresh
	@JOLT_GSC="$(GAMBIT_GSC)" sh host/gambit/unbound-check.sh --regen

# The jolt half of the same question: every var cell the boot interned is
# bound. Emitted code reaches a var through its cell, so after the boot the
# var table holds every var the seed and the compiler image reference — an
# unbound root is a reference nothing this boot defines (clojure.core/
# chunk-first, bound by the excluded natives-array.ss, is how every `defn`
# died). Against host/gambit/unbound-vars-allowlist.txt; a stale line fails.
# One gsi boot, a few seconds. Detection-gated.
gambitvars: gambit-seed-fresh
	@if [ -x "$(GAMBIT_GSI)" ]; then \
		"$(GAMBIT_GSI)" host/gambit/unbound-vars.ss < /dev/null; \
	else \
		$(GAMBIT-SKIP); \
	fi

gambitvars-regen: gambit-seed-fresh
	@JOLT_GAMBITVARS=regen "$(GAMBIT_GSI)" host/gambit/unbound-vars.ss < /dev/null

# The third question: every Class/member call and (new Class) the seed emits
# resolves in the booted statics/constructor registries. The registries are
# host-static-methods.ss's on Chez and host/gambit/host-statics.ss's here, and
# nothing else says which of the seed's statics this target carries — a remint
# reaching a new one degraded silently (parse-long answered "unsupported" with
# every gate green). Reads the seed as text, boots, asks the registries; misses
# against host/gambit/seed-statics-allowlist.txt, a stale line fails. A grep
# and one gsi boot, a few seconds. Detection-gated.
gambitstatics: gambit-seed-fresh
	@if [ -x "$(GAMBIT_GSI)" ]; then \
		JOLT_GSI="$(GAMBIT_GSI)" sh host/gambit/seed-statics.sh; \
	else \
		$(GAMBIT-SKIP); \
	fi

gambitstatics-regen: gambit-seed-fresh
	@JOLT_GSI="$(GAMBIT_GSI)" sh host/gambit/seed-statics.sh --regen

# Every macro the emitter can put in call position (the op registry's :call
# names, the numeric op tables) has a same-named function in eval-fns.ss:
# eval'd code on the Gambit boot cannot see unit macros. grep only, so it
# gates in CI whether or not gambit is installed.
gambittwins:
	@sh host/gambit/eval-twins-check.sh

# Build profiles: generate the reduced repl profile and check that the language
# still works while an excluded feature reports itself instead of failing as an
# unbound name. Cheap (a gsi load, no js compile), so it gates the mechanism.
# Ordered after gambitboot: gen-boot.ss rewrites boot-active.ss for every
# profile, and under -j two writers would race on it.
gambitprofile: gambitboot gambit-seed-fresh
	@if [ -x "$(GAMBIT_GSI)" ]; then \
		$(CHEZ) --script host/gambit/gen-boot.ss repl && \
		"$(GAMBIT_GSI)" host/gambit/profile-test.ss && \
		$(CHEZ) --script host/gambit/gen-boot.ss browser && \
		"$(GAMBIT_GSI)" host/gambit/browser-test.ss; \
	else \
		$(GAMBIT-SKIP); \
	fi

# The full-profile boot comes up on gsi: the js and gsi targets share the boot,
# and NOTHING else runs its top level end to end — the shipped web REPL hung at
# boot for a week of commits (unbound jolt-with-mutex at the first keyword
# intern) while every other gambit gate stayed green. Skipped, like the other
# gambit gates, when gambit-scheme is absent.
gambitboot: gambit-seed-fresh
	@if [ -x "$(GAMBIT_GSI)" ]; then \
	  $(CHEZ) --script host/gambit/gen-boot.ss full; \
	  out=$$(cd host/gambit && "$(GAMBIT_GSI)" boot-probe.scm < /dev/null 2>&1); \
	  case "$$out" in \
	    *BOOT-OK*) echo "gambitboot: full-profile boot OK on gsi";; \
	    *) printf '%s\n' "$$out" | tail -20; echo "gambitboot: FAILED — full-profile boot did not reach BOOT-OK" >&2; exit 1;; \
	  esac; \
	else \
	  $(GAMBIT-SKIP); \
	fi

# The browser bundle: the whole stack (kernel + seed + compiler + a queue-polling
# REPL loop) compiled to one JavaScript file by the Gambit backend, then its
# generated identifiers shortened (host/gambit/shorten-js.ss). A few minutes of
# gsc; the full profile is ~50MB raw / ~7MB gzipped, which is what a web server
# ships. Point GAMBIT_WEB_OUT at
# a site checkout to refresh the live demo:
#   make gambitweb GAMBIT_WEB_OUT=../jolt-lang.github.io/resources/static/js/jolt-web.js
# NEVER bare gsc — that is Ghostscript on a brew machine.
# PROFILE selects how much of the language the bundle carries (host/gambit/
# profiles.ss lists them: full, repl, kernel). gen-boot.ss writes the boot for it
# on Chez — Gambit resolves ##include at expansion time, so this cannot be a
# runtime switch — and binds every name an excluded group owned to a raise that
# names the group.
PROFILE ?= full
GAMBIT_WEB_OUT ?= target/gambit/jolt-web.js
gambitweb: gambit-seed-fresh
	@if [ -x "$(GAMBIT_GSC)" ]; then \
		$(CHEZ) --script host/gambit/gen-boot.ss $(PROFILE); \
		mkdir -p "$$(dirname "$(GAMBIT_WEB_OUT)")"; \
		out="$$(cd "$$(dirname "$(GAMBIT_WEB_OUT)")" && pwd)/$$(basename "$(GAMBIT_WEB_OUT)")"; \
		(cd host/gambit && "$(GAMBIT_GSC)" -target js -exe -o "$$out.gsc.js" repl-main.ss) || exit 1; \
		$(CHEZ) --script host/gambit/shorten-js.ss "$$out.gsc.js" "$$out" || exit 1; \
		rm -f "$$out.gsc.js"; \
		echo "gambitweb: $(GAMBIT_WEB_OUT) ($$(wc -c < "$$out" | tr -d ' ') bytes,\
 $$(gzip -c "$$out" | wc -c | tr -d ' ') gzipped)"; \
	else \
		$(GAMBIT-SKIP); \
	fi

# The compiled bundle, run. The gsi gates interpret the boot, so the declarations
# gen-boot.ss writes and shorten-js.ss's renaming are only ever exercised here:
# builds PROFILE's bundle and drives it under node through the page's own
# joltQueue/joltOut contract (host/gambit/web-smoke.cjs). Several minutes of gsc;
# skipped without gambit-scheme or node.
gambitwebcheck: gambit-seed-fresh
	@if [ -x "$(GAMBIT_GSC)" ] && command -v node > /dev/null; then \
		$(MAKE) --no-print-directory gambitweb PROFILE=$(PROFILE) GAMBIT_WEB_OUT=target/gambit/jolt-web-check.js && \
		node host/gambit/web-smoke.cjs target/gambit/jolt-web-check.js $(PROFILE); \
	else \
		$(GAMBIT-SKIP); \
	fi

# hasheq.ss's hash entry points have a JS body on the js target (on-js-target),
# which only a gsc -target js compile ever runs. Loads the hash section once
# under gsi and once compiled to js under node and diffs the answers
# (host/gambit/hash-js-parity.sh). A small compile, seconds; skipped without
# node or the prefix's lib/_gambit.js (Gambit's js runtime, `make _gambit.js`
# in its source tree), so not in CI-GATES: the runners' Gambit has no js runtime.
gambithashjs:
	@if [ -x "$(GAMBIT_GSC)" ] && [ -f "$(abspath $(GAMBIT_PREFIX))/lib/_gambit.js" ] && command -v node > /dev/null; then \
		JOLT_GSI="$(GAMBIT_GSI)" JOLT_GSC="$(GAMBIT_GSC)" sh host/gambit/hash-js-parity.sh; \
	else \
		echo "gambithashjs: needs gsc, node and Gambit's lib/_gambit.js — skipped"; \
	fi

# G3 compiler-on-gsi (jolt-mj95.4): cross-mint the Gambit seed from the Chez
# seed ON CHEZ with the backend target at :gambit (R9), grep-verifying the
# emission contains no chez-only spelling before writing host/gambit/seed/.
# Runs on CHEZ (gambitseed), not gsi. The gates mint it themselves
# (gambit-seed-fresh); this is for running a gsi script by hand.
gambitseed:
	$(CHEZ) --script host/gambit/gen-seed.ss

# Re-mint the seed now, from the current seed (or stage0 when there is none).
# `make seed` already does this when the sources changed; this forces it.
remint:
	@sh host/chez/remint.sh

# Precompile the runtime to target/dev/flat.so so dev bin/jolt boots ~10x faster
# (loads the .so instead of compiling ~50 .ss files from source every invocation).
devboot: submodules
	@$(CHEZ) --script host/chez/make-devboot.ss

# Precompile the gate boot preamble to target/dev/gate.so so a gate script boots
# in under a second instead of 12-20 s (it spends that loading the same runtime
# files from Chez source). gate-boot.ss uses the image when every input still
# has the content it was built from, and loads from source otherwise. A gate
# run builds it first (GATEBOOT-USERS above); a single gate run by hand does
# not, since one boot from source is cheaper than the build, so run this
# before iterating on one gate. An image that is still fresh is left alone;
# JOLT_FORCE_GATEBOOT=1 rebuilds it anyway.
gateboot: submodules
	@$(CHEZ) --script host/chez/make-gateboot.ss $(if $(JOLT_FORCE_GATEBOOT),,--if-stale)

# Smoke test: the gate boot image's staleness predicate. Drives
# gate-boot-image-fresh? over synthetic input lists, so it boots no runtime,
# touches nothing in the repo, and is safe under parallel make.
# devbootsmoke is a prerequisite for ORDERING, not because this needs anything it
# builds: it touches host/chez/rt.ss and seed/prelude.ss to test its own cache
# invalidation, and both are inputs to the gate boot image whose freshness this
# asserts. Run concurrently under `make -j` the touch lands between this smoke's
# freshness probe and the gate run it guards, and the gate correctly falls back to
# source — failing a check about something else entirely. The two conflict by
# construction, so they are sequenced rather than raced.
gatebootsmoke: gateboot devbootsmoke
	@sh test/chez/gateboot-smoke.sh

# Smoke test: the dev boot cache is used when fresh and invalidated correctly.
# MAKEFLAGS cleared: the script re-invokes make itself, and inheriting the
# jobserver it cannot claim only produces a warning.
devbootsmoke: devboot
	@MAKEFLAGS= sh test/chez/devboot-smoke.sh

# Smoke test: the per-namespace AOT/compile cache (miss/hit/invalidate, edge
# cases, bypass semantics). Drives dev bin/jolt; no Maven jars required. The
# built binary is a second, genuinely different runtime — case (k) needs it to
# check that two runtimes sharing a version string still key separately.
aotcachesmoke: testbin
	@sh test/chez/aot-cache-smoke.sh

# System/in, System/out, System/err: the process streams and the classes the JVM
# reports for them. Needs a real pipe on stdin, so it is a script rather than a
# corpus row.
systemstreams:
	@sh test/chez/system-streams-smoke.sh

# A process stream whose reader has gone away drops writes instead of raising,
# and checkError says so, as the JVM's PrintStream does (#1331). Runs the CLI
# through $(CHEZ), so the windows-deps job runs it too.
closedstdout:
	@sh test/chez/closed-stdout-smoke.sh $(CHEZ)

# stderr is its own descriptor when stdout and stderr are two files (#1331): the
# Windows rows are the point, so it runs the CLI through $(CHEZ) and the
# windows-deps job runs it too.
stderrsplit:
	@sh test/chez/stderr-split-smoke.sh $(CHEZ)

# FileChannel.lock/tryLock exclude other processes: a held lock makes another
# process's tryLock answer nil and its lock() wait until the holder lets go or
# exits. Needs two processes, so it is a script; the single-process rows are in
# unit.edn's nio-filelock suite.
filelock:
	@sh test/chez/file-lock-smoke.sh $(CHEZ)

# Files/newInputStream, newOutputStream and newByteChannel with DELETE_ON_CLOSE
# read and write the file until they close and leave nothing behind, with the
# other open options beside it. Here that is the unlink after open(2); the rows
# it exists for are Windows' (FILE_FLAG_DELETE_ON_CLOSE on a HANDLE), which run
# against jolt.exe in windows-static and under tools/wine.
deleteonclose:
	@$(CHEZ) --script host/chez/cli.ss test/chez/delete-on-close-smoke.clj

# Relative paths under bin/jolt resolve against the caller's directory, not the
# checkout the launcher cd's to: the jolt.host filesystem functions, load-file,
# jolt.host/sh and a bb.edn string task (#1241). Drives bin/jolt from a scratch
# directory, so it is a script rather than a unit row.
userdirpaths:
	@sh test/chez/user-dir-paths-smoke.sh

# Files/probeContentType reads ~/.mime.types before the JDK's own table, the
# way the JDK's default detector does (#1554). HOME is read once per process,
# so it drives bin/jolt with a scratch HOME rather than being a unit row.
mimetypes:
	@sh test/chez/mime-types-smoke.sh

# Smoke test: clojure.core/compile writes artifacts under *compile-path* and a
# later PROCESS loads them — including with the source removed, which is the point
# of compiling. Needs the built binary; each phase is its own jolt run.
compilepathsmoke: testbin
	@sh test/chez/compile-path-smoke.sh

# The content hash under the cache, and the two runtime fingerprints built on it
# (source-tree and baked). Covers what the smoke test can't reach without a full
# jolt rebuild: that a ONE-CHARACTER, length-preserving edit moves the namespace
# key, the source-tree fingerprint, and a built binary's baked fingerprint.
# equal-hash saw ~26 bytes of a source and served stale fasls for everything else.
aotfingerprint:
	@$(CHEZ) --script test/chez/aot-fingerprint-test.ss

# A frame from a CACHED namespace must report a source path that EXISTS. The cache
# used to compile a pid-unique temp and rename it away, so compile-file baked a
# path that died with the rename — which the R3 trace would then fail to resolve
# offsets against.
aotcachepathsmoke: testbin
	@sh test/chez/aot-cache-path-smoke.sh

# A cache hit must report the source path THIS load found the namespace at. The
# artifact bakes that path in (var :file, *file* in a macro), and the cache used to
# be keyed on content alone, so the same source reached through another root or
# from another directory replayed the first load's ./src/... spelling.
aotcachesourcepathsmoke: testbin
	@sh test/chez/aot-cache-source-path-smoke.sh

# Inside a required namespace *file* and *source-path* name its own source, cold
# or from the AOT cache: the compiled entrances bind them as a source load does,
# instead of leaving the requirer's binding in place (#1466).
aotcachestarfilesmoke: testbin
	@sh test/chez/aot-cache-star-file-smoke.sh

# A namespace whose compile read an environment variable (a macro expanding
# System/getenv) recompiles when the variable changes, set or unset (#2178).
aotcacheenvsmoke: testbin
	@sh test/chez/aot-cache-env-smoke.sh

# Perf measurement: cold (recompile) vs warm (cache hit) for a multi-library
# require. Needs Maven jars locally; NOT in the default ci gate (timing budget).
aotcacheperf:
	@sh test/chez/aot-cache-perf.sh

# Perf probe for the print and pr value seams: 200000 values each through
# with-out-str. Guards the per-value *print-readably* override and the printer's
# fast path for runtime-owned types. Manual like aotcacheperf — the repo has no
# wall-clock assertions in its default gates, and a timing floor would be flaky
# on loaded CI. See the header of the script for how to read the numbers.
printperf:
	@$(CHEZ) --script test/chez/print-throughput.ss

# StringBuilder.append must stay amortised O(1). Asserts a SCALING RATIO rather
# than a wall-clock floor — 4x the appends should cost ~4x, not ~16x — so unlike
# the probes above it is meaningful on a loaded machine. Still manual, to keep
# the default gate free of timing. See the script header.
#
# It also bounds a build of 100 40-char pieces against one plain copy of them. That
# bar was 0.7x clojure.string/join until join got 2.3x faster (a189a44f4, v0.8.34)
# and an unchanged builder failed it; the reference is now a copy the script does
# itself, so only the builder moves the ratio.
sbperf:
	@$(CHEZ) --script test/chez/string-builder-perf.ss

# doseq over a chunked seq (a vector, a range) must cost no more than 1.5x a list
# of the same elements, measured as a ratio in one process. Manual, like sbperf.
doseqperf:
	@$(CHEZ) --script test/chez/doseq-perf.ss

# emb-vendor-rtos — fetch the FreeRTOS kernel that the freertos target of
# emb/demo/rtos links against. Like emb-vendor it is gitignored, never committed,
# and not run in CI (the kernel is a fetched dependency); this shallow-clones it
# into emb/demo/rtos/vendor/, idempotently. MIT-licensed; provenance recorded in
# emb/demo/rtos/README.md.
#
#   make emb-vendor-rtos   fetch the FreeRTOS kernel (safe to re-run)
RTOS_VENDOR_DIR := emb/demo/rtos/vendor

emb-vendor-rtos:
	@mkdir -p $(RTOS_VENDOR_DIR)
	@echo "vendor: FreeRTOS-Kernel (MIT)"
	@[ -d $(RTOS_VENDOR_DIR)/FreeRTOS-Kernel ] || git clone --depth 1 https://github.com/FreeRTOS/FreeRTOS-Kernel.git $(RTOS_VENDOR_DIR)/FreeRTOS-Kernel

.PHONY: emb-vendor-rtos

# emb-vendor — fetch the third-party Arduino libraries that the hardware rungs of
# emb/demo/libraries link against. They are gitignored (emb/demo/libraries/
# .gitignore), so a fresh clone and CI never carry them; this shallow-clones each
# into vendor/, idempotently (a library already present is left alone). Run once
# to enable the hardware rungs; the zero-friction ffi-host rung needs none of
# this. Provenance and licenses are recorded in emb/demo/libraries/LIBRARIES.md.
#
#   make emb-vendor    fetch the libraries (safe to re-run)
VENDOR_DIR := emb/demo/libraries/vendor

emb-vendor:
	@mkdir -p $(VENDOR_DIR)
	@echo "vendor: Arduino-PID-Library (br3ttb, MIT)"
	@[ -d $(VENDOR_DIR)/Arduino-PID-Library ] || git clone --depth 1 https://github.com/br3ttb/Arduino-PID-Library.git $(VENDOR_DIR)/Arduino-PID-Library
	@echo "vendor: TinyGPSPlus (mikalhart, LGPL-2.1+)"
	@[ -d $(VENDOR_DIR)/TinyGPSPlus ] || git clone --depth 1 https://github.com/mikalhart/TinyGPSPlus.git $(VENDOR_DIR)/TinyGPSPlus

.PHONY: emb-vendor

# emb-libraries — the friendly entrypoint to the jolt-emb Arduino-library test
# suite (emb/demo/libraries/). It runs each library rung in turn: the
# zero-friction ffi-host proof (needs only jolt and a C compiler), plus the AVR
# rungs when the Arduino toolchain and emulator are installed (they skip with a
# note otherwise — a missing toolchain is never a jolt failure). The summary at
# the end says how many rungs passed, failed, and skipped.
#
#   make emb-libraries              run every rung you have tools for
#   sh tools/emb-test-libraries.sh  the same, directly (also --help / --list)
#
# Prereq: jolt on PATH (the repo's bin/jolt counts). The hardware rungs
# additionally want:  sudo apt install gcc-avr avr-libc simavr
emb-libraries:
	@sh tools/emb-test-libraries.sh

.PHONY: emb-libraries

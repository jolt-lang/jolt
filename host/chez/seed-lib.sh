# Shared by remint.sh and selfcheck.sh; sourced, not run. The caller has cd'd
# to the repo root.
#
# host/chez/seed/ is generated, not tracked (#2110). A checkout with no seed
# mints one from the pinned stage0 (host/chez/stage0.lock); one with a seed
# re-mints it when its inputs change. seed/.stamp holds the hash of the inputs
# the seed was minted from, which is how `make seed` tells a current seed from a
# stale one without remembering to run `make remint`.

# JOLT_CHEZ wins: the Makefile exports it, never CHEZ, so a bare ${CHEZ:-...}
# fallback would silently re-search PATH instead of using the Chez make
# actually selected, and mint (or check) the seed under whichever Chez happens
# to be on PATH.
CHEZ="${JOLT_CHEZ:-${CHEZ:-$(command -v chez || command -v chezscheme || command -v scheme)}}"

SEED_DIR=host/chez/seed
SEED_STAMP="$SEED_DIR/.stamp"

# sha256 of stdin, hex only. sha256sum on Linux, MSYS2 and Nix; shasum on a
# stock Mac.
seed_sha256() {
  if command -v sha256sum >/dev/null 2>&1; then sha256sum | cut -d' ' -f1
  else shasum -a 256 | cut -d' ' -f1
  fi
}

seed_sha256_files() {
  if command -v sha256sum >/dev/null 2>&1; then xargs sha256sum
  else xargs shasum -a 256
  fi
}

# A scratch directory for minting, as a path RELATIVE to the repo root. On
# Windows the shell is MSYS2 and Chez is a native program: an absolute MSYS
# path such as /tmp/x names another place to Chez (\tmp\x on the current
# drive), so bootstrap.ss wrote its output where the shell never looked, and
# every pass read as changed. A relative path means the same file to both.
seed_workdir() {
  mkdir -p .cache
  mktemp -d .cache/seed-work.XXXXXX
}

# seed_lock / seed_unlock: a lock on minting, a directory holding the owner's
# pid. A lock whose owner is gone (killed mid-mint) is taken over.
SEED_LOCK=.cache/seed.lock
seed_lock() {
  mkdir -p .cache
  waited=0
  until mkdir "$SEED_LOCK" 2>/dev/null; do
    owner="$(cat "$SEED_LOCK/pid" 2>/dev/null || true)"
    if [ -n "$owner" ] && ! kill -0 "$owner" 2>/dev/null; then
      rm -rf "$SEED_LOCK"
      continue
    fi
    [ "$waited" -eq 0 ] && echo "seed: waiting for another mint (pid ${owner:-?})" >&2
    waited=$((waited + 1))
    if [ "$waited" -gt 1800 ]; then
      echo "seed: gave up after 30 min waiting on $SEED_LOCK" >&2
      return 1
    fi
    sleep 1
  done
  echo $$ > "$SEED_LOCK/pid"
}
seed_unlock() {
  [ "$(cat "$SEED_LOCK/pid" 2>/dev/null)" = "$$" ] && rm -rf "$SEED_LOCK"
  return 0
}

seed_present() {
  [ -f "$SEED_DIR/prelude.ss" ] && [ -f "$SEED_DIR/image.ss" ]
}

# What the seed is a function of: every file bootstrap.ss can read (the Chez
# runtime it loads, the compiler and core sources it compiles, the embedded
# stdlib namespaces, irregex, which rt.ss loads) and the Chez that runs it,
# since another Chez may emit different bytes. This is wider than the files
# bootstrap.ss actually opens, which only costs a re-mint that changes nothing
# (and rewrites nothing; see seed_install). Narrower would let a stale seed
# through. The stage0 pin is not an input: any seed the sources converge to is
# the same seed.
seed_inputs_hash() {
  {
    printf 'chez %s\n' "$CHEZ"
    "$CHEZ" --version 2>&1
    find host/chez jolt-core stdlib vendor/irregex -type f \
         ! -path "$SEED_DIR/*" ! -name .git ! -name .DS_Store \
      | LC_ALL=C sort | seed_sha256_files
  } | seed_sha256
}

# Fetch the stage0 seed (if not cached) and check it; prints the directory that
# holds its prelude.ss and image.ss. JOLT_STAGE0_DIR names a directory that
# already holds them (Nix fetches them itself: its builds have no network), and
# is checked the same way.
seed_stage0_dir() {
  STAGE0_URL= STAGE0_PRELUDE_SHA256= STAGE0_IMAGE_SHA256=
  . host/chez/stage0.lock
  if [ -n "${JOLT_STAGE0_DIR:-}" ]; then
    dir="$JOLT_STAGE0_DIR"
  else
    dir=".cache/stage0/$STAGE0_IMAGE_SHA256"
    mkdir -p "$dir"
    for f in prelude image; do
      [ -f "$dir/$f.ss" ] && continue
      echo "seed: fetching stage0 $f.ss from $STAGE0_URL" >&2
      if command -v curl >/dev/null 2>&1; then
        curl -fsSL --retry 3 -o "$dir/$f.ss.part.$$" "$STAGE0_URL/$f.ss" || { rm -f "$dir/$f.ss.part.$$"; return 1; }
      elif command -v wget >/dev/null 2>&1; then
        wget -q -O "$dir/$f.ss.part.$$" "$STAGE0_URL/$f.ss" || { rm -f "$dir/$f.ss.part.$$"; return 1; }
      else
        echo "seed: need curl or wget to fetch stage0, or JOLT_STAGE0_DIR naming a directory that holds it" >&2
        return 1
      fi
      mv "$dir/$f.ss.part.$$" "$dir/$f.ss"
    done
  fi
  for f in prelude image; do
    case $f in prelude) want="$STAGE0_PRELUDE_SHA256" ;; *) want="$STAGE0_IMAGE_SHA256" ;; esac
    got="$(seed_sha256 < "$dir/$f.ss")" || return 1
    if [ "$got" != "$want" ]; then
      echo "seed: stage0 $dir/$f.ss has sha256 $got, host/chez/stage0.lock pins $want" >&2
      [ -z "${JOLT_STAGE0_DIR:-}" ] && rm -f "$dir/$f.ss"
      return 1
    fi
  done
  printf '%s\n' "$dir"
}

# seed_converge IN-PRELUDE IN-IMAGE WORK-DIR: run bootstrap.ss from the given
# seed until a pass reproduces its input; the fixpoint is left in
# WORK-DIR/new-p.ss and WORK-DIR/new-i.ss, the pass count in SEED_PASSES.
seed_converge() {
  cp "$1" "$3/cur-p.ss"
  cp "$2" "$3/cur-i.ss"
  : > "$3/skips"
  SEED_PASSES=0
  while [ "$SEED_PASSES" -lt 8 ]; do
    SEED_PASSES=$((SEED_PASSES + 1))
    # stderr is kept so the fixpoint pass can be checked for skipped forms; the
    # skip count is only trustworthy once converged (an earlier pass compiling
    # off an older seed may skip a form that a later pass, off the rebuilt seed,
    # emits). JOLT_MINT_DEBUG puts each skipped form's reason in the log. A form
    # a pass skips is missing from the seed the next pass runs, so when that
    # form is part of the compiler, the pass that fails is a later one and its
    # own error (an unbound jv$ name, say) points nowhere near the cause: show
    # what the passes before it skipped, and why.
    if ! JOLT_MINT_DEBUG=1 "$CHEZ" --script host/chez/bootstrap.ss \
        "$3/cur-p.ss" "$3/cur-i.ss" "$3/new-p.ss" "$3/new-i.ss" >/dev/null 2>"$3/err"; then
      echo "seed: bootstrap pass $SEED_PASSES failed:" >&2
      grep -v '^mint: ' "$3/err" >&2 || true
      if [ -s "$3/skips" ]; then
        echo "seed: forms the earlier passes skipped:" >&2
        cat "$3/skips" >&2
      fi
      return 1
    fi
    if [ ! -f "$3/new-p.ss" ] || [ ! -f "$3/new-i.ss" ]; then
      echo "seed: bootstrap pass $SEED_PASSES exited 0 but wrote no $3/new-p.ss / new-i.ss" >&2
      return 1
    fi
    grep '^mint: .* raised: ' "$3/err" | sed "s/^/pass $SEED_PASSES: /" >>"$3/skips" || true
    if cmp -s "$3/cur-p.ss" "$3/new-p.ss" && cmp -s "$3/cur-i.ss" "$3/new-i.ss"; then
      skipped=$(sed -n 's/^mint: \([0-9][0-9]*\) form(s) skipped$/\1/p' "$3/err" | tail -1)
      if [ -n "$skipped" ] && [ "$skipped" -ne 0 ]; then
        echo "seed: $skipped form(s) failed to compile in the fixpoint pass:" >&2
        grep '^mint: .* raised: ' "$3/err" >&2
        return 1
      fi
      return 0
    fi
    if [ "$SEED_PASSES" -eq 8 ]; then break; fi
    mv "$3/new-p.ss" "$3/cur-p.ss"
    mv "$3/new-i.ss" "$3/cur-i.ss"
  done
  # What still moves between the last two passes says why: output that
  # depends on something besides the sources (an address, a path, a
  # hashtable's order) differs every pass.
  echo "seed: bootstrap did not converge in $SEED_PASSES passes; the last two differ in:" >&2
  for f in p i; do
    diff "$3/cur-$f.ss" "$3/new-$f.ss" | head -20 | cut -c1-300 >&2 || true
  done
  return 1
}

# seed_install WORK-DIR STAMP: put a converged seed in place. A file whose bytes
# did not change is left alone, so its mtime does not invalidate the dev and
# gate boot caches built from it. Each file is written beside its final name
# and renamed, so a reader never sees half a seed file.
seed_install() {
  mkdir -p "$SEED_DIR"
  for pair in p:prelude i:image; do
    src="$1/new-${pair%%:*}.ss"
    dst="$SEED_DIR/${pair#*:}.ss"
    if ! cmp -s "$src" "$dst"; then
      cp "$src" "$dst.tmp"
      mv -f "$dst.tmp" "$dst"
    fi
  done
  printf '%s\n' "$2" > "$SEED_STAMP.tmp"
  mv -f "$SEED_STAMP.tmp" "$SEED_STAMP"
}

# The Gambit seed's stamp: gen-seed.ss cross-mints it from the Chez seed with
# the same runtime and compiler, so it is a function of the Chez seed's own
# stamp, the Chez seed and gen-seed.ss itself.
seed_gambit_stamp() {
  { cat "$SEED_STAMP" "$SEED_DIR/prelude.ss" "$SEED_DIR/image.ss" host/gambit/gen-seed.ss; } | seed_sha256
}

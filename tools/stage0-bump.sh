#!/bin/sh
# Make the current seed the new stage0 (#2110): publish host/chez/seed/{prelude,
# image}.ss as the assets of a `stage0-<date>-<sha>` prerelease and point
# host/chez/stage0.lock at them. Needed when the sources stop building from the
# pinned stage0 (`make selfhost` fails); commit the rewritten lock with the
# change that needed it.
#
#   sh tools/stage0-bump.sh            publish, rewrite the lock, fetch it back
#   sh tools/stage0-bump.sh --dry-run  print what it would publish
#
# Prereleases stay out of `latest` and of the installer's lookups, and
# release.yml only runs on v* tags, so a stage0 release builds nothing.
set -e
root="$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)"
cd "$root"
. host/chez/seed-lib.sh

repo="${JOLT_STAGE0_REPO:-jolt-lang/jolt}"
dry=
case "${1:-}" in "") ;; --dry-run) dry=1 ;; *) echo "usage: stage0-bump.sh [--dry-run]" >&2; exit 2 ;; esac

# The seed must be the fixpoint of this tree, or the pin would name a seed no
# source produced.
sh host/chez/remint.sh --if-stale
head="$(git rev-parse HEAD)"
tag="stage0-$(date -u +%Y%m%d)-$(git rev-parse --short=12 HEAD)"
url="https://github.com/$repo/releases/download/$tag"
p="$(seed_sha256 < "$SEED_DIR/prelude.ss")"
i="$(seed_sha256 < "$SEED_DIR/image.ss")"

if [ -n "$dry" ]; then
  echo "would publish $tag on $repo (seed minted from $head)"
  echo "  STAGE0_URL=$url"
  echo "  STAGE0_PRELUDE_SHA256=$p"
  echo "  STAGE0_IMAGE_SHA256=$i"
  exit 0
fi

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
cp "$SEED_DIR/prelude.ss" "$SEED_DIR/image.ss" "$tmp/"
gh release create "$tag" --repo "$repo" --prerelease \
  --title "$tag" \
  --notes "Bootstrap seed for host/chez/stage0.lock (#2110), minted from $head. Not a jolt release." \
  "$tmp/prelude.ss" "$tmp/image.ss"

sed -e "s|^STAGE0_URL=.*|STAGE0_URL=$url|" \
    -e "s|^STAGE0_PRELUDE_SHA256=.*|STAGE0_PRELUDE_SHA256=$p|" \
    -e "s|^STAGE0_IMAGE_SHA256=.*|STAGE0_IMAGE_SHA256=$i|" \
    -e "s|^# This pin is .*|# This pin is $tag, minted from $(git rev-parse --short=8 HEAD).|" \
    host/chez/stage0.lock > "$tmp/lock"
mv "$tmp/lock" host/chez/stage0.lock

# Fetch it back through the same path a fresh checkout takes.
rm -rf ".cache/stage0/$i"
seed_stage0_dir >/dev/null
echo "stage0 is now $tag; commit host/chez/stage0.lock"

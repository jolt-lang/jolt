#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../experiments/blood-jolt"
db=../../target/blood-jolt/store

# The test shards run on x86-64 Ubuntu. Keep their toolchain local to this
# gate. Developers running make bloodlint use the Blood installation on PATH.
if [[ ${GITHUB_ACTIONS:-} == true ]]; then
  version=0.0.22
  sha256=f2189452575967f00d754e8a9c67dc6a915f9d8e8110b65514dcf52547e20b7b
  dir=$(mktemp -d "$RUNNER_TEMP/blood-lint.XXXXXXXX")
  archive="blood-$version-linux-x86_64.tar.gz"
  curl -fsSL --retry 3 -o "$dir/$archive" \
    "https://github.com/anomalyco/blood/releases/download/v$version/$archive"
  echo "$sha256  $dir/$archive" | sha256sum -c -
  tar -xzf "$dir/$archive" -C "$dir"
  rm "$dir/$archive"
  export PATH="$dir:$PATH"
fi

blood --version
blood pkg fetch
blood --db "$db" check --all-errors

# Blood exits successfully on advice. Require zero findings in project sources,
# including tests, without linting the fetched verify package.
blood --db "$db" --frozen --json lint src/ | jq --unbuffered -er '
  if .count == 0 then "ok: 0 lint findings"
  else
    (.diagnostics[]? | "\(.symbol): \(.severity) [\(.code)] \(.message)"),
    ((.message // "Blood lint failed (warnings=\(.warnings), advice=\(.advice))") + "\n" | halt_error(1))
  end'

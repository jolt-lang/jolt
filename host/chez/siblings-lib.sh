# Sourced, not run. The directory the main jolt checkout sits in: the library
# checkouts, the examples repo and the first-party libraries are its siblings.
# A git worktree has its own root, whose parent holds none of them, so ask git for
# the common dir, which names the main checkout's .git from either kind.
# test/conformance/libs/common.clj has the same rule.
checkout_parent() {
  cp_common="$(git -C "$1" rev-parse --path-format=absolute --git-common-dir 2>/dev/null || true)"
  if [ -n "$cp_common" ]; then dirname -- "$(dirname -- "$cp_common")"
  else dirname -- "$1"
  fi
}

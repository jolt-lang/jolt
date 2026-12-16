#!/bin/sh

# JOLT_WP_EXPLAIN reports through a real release build, and the binary still runs.
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
jolt="${JOLT_BIN:-bin/jolt}"
case "$jolt" in /*) joltabs="$jolt" ;; *) joltabs="$root/$jolt" ;; esac
if [ -z "$JOLT_CHEZ" ]; then
  JOLT_CHEZ="$(command -v chez || command -v chezscheme || true)"
  export JOLT_CHEZ
fi

csv="$JOLT_CHEZ_CSV"
if [ -z "$csv" ]; then
  chez_bin="${JOLT_CHEZ:-$(command -v chez || command -v chezscheme || true)}"
  if [ -n "$chez_bin" ]; then
    base="$(cd "$(dirname "$chez_bin")/.." 2>/dev/null && pwd)"
    for d in "$base"/lib/csv*/*/; do
      [ -f "${d}libkernel.a" ] && csv="${d%/}" && break
    done
  fi
fi
if ! command -v cc >/dev/null 2>&1 || [ -z "$csv" ] || [ ! -f "$csv/scheme.h" ] || [ ! -f "$csv/libkernel.a" ]; then
  echo "wp-explain build smoke: skipped (Chez kernel dev files or C compiler not available)"
  exit 0
fi
export JOLT_CHEZ_CSV="$csv"

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
app="$work/app"
mkdir -p "$app/src/wp_explain"
printf '%s\n' '{:paths ["src"]}' > "$app/deps.edn"
cat > "$app/src/wp_explain/core.clj" <<'EOF'
(ns wp-explain.core)
(defrecord Item [value])
(defn twice [x] (* x 2.0))
(defn make-item [x] (->Item x))
(defn -main [] (println (twice 2.0) (:value (make-item 3.0))))
EOF

if ! JOLT_PWD="$app" JOLT_NO_USER_DEPS=1 JOLT_WP_EXPLAIN=1 \
  "$joltabs" build -m wp-explain.core -o "$work/app-bin" >"$work/stdout" 2>"$work/stderr"; then
  echo "  FAIL: JOLT_WP_EXPLAIN=1 jolt build exited non-zero"
  cat "$work/stderr"
  exit 1
fi
for marker in \
  'whole-program inference explain:' \
  'def wp-explain.core/twice' \
  'param x: :double (seeded)' \
  'record wp-explain.core/->Item' \
  'field :value: :double (inferred)' \
  'def wp-explain.core/-main'
do
  if ! grep -qF "$marker" "$work/stderr"; then
    echo "  FAIL: build report missing: $marker"
    cat "$work/stderr"
    exit 1
  fi
done
[ -x "$work/app-bin" ] || { echo "  FAIL: no executable produced"; exit 1; }
got="$(cd / && "$work/app-bin")"
if [ "$got" != '4.0 3.0' ]; then
  echo "  FAIL: built binary output '$got' (want '4.0 3.0')"
  exit 1
fi
echo "wp-explain build smoke: passed"

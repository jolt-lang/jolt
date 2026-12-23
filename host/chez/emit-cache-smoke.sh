#!/bin/sh

# emit cache smoke (#2401): `jolt build` takes a namespace's emitted text from
# the build cache when nothing its emission reads has changed (emit-cache.ss). A
# stale hit is a wrong binary, so every step here builds one source state twice,
# with one cache shared by the whole run and with JOLT_BUILD_CACHE=0, and wants
# the same text for every unit and the same warnings. It also names the
# namespaces that had to be emitted again: a cache that never hit would pass the
# text comparison as well.
#
# EMIT_CACHE_MATRIX=full makes every edit under every mode instead of the default
# one (about 4 times as long).
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="${JOLT_BIN:-bin/jolt}"
case "$jolt" in /*) ;; *) jolt="$root/$jolt" ;; esac

# Same preflight as build-smoke.sh: a standalone build needs Chez's kernel dev
# files and a C compiler.
csv="$JOLT_CHEZ_CSV"
if [ -z "$csv" ]; then
  chez_bin="${JOLT_CHEZ:-$(command -v chez || command -v chezscheme || command -v scheme || command -v petite || true)}"
  if [ -n "$chez_bin" ]; then
    base="$(cd "$(dirname "$chez_bin")/.." 2>/dev/null && pwd)"
    for d in "$base"/lib/csv*/*/; do
      [ -f "${d}libkernel.a" ] && csv="${d%/}" && break
    done
  fi
fi
if ! command -v cc >/dev/null 2>&1 || [ -z "$csv" ] || [ ! -f "$csv/scheme.h" ] || [ ! -f "$csv/libkernel.a" ]; then
  echo "emit cache smoke: skipped (Chez kernel dev files or C compiler not available)"
  exit 0
fi
export JOLT_CHEZ_CSV="$csv"

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
app="$tmp/app"
cp -R test/chez/emit-cache-app "$app"
export JOLT_PWD="$app" JOLT_CACHE_DIR="$tmp/aot"
JOLT_BUILD_CACHE_DIR="$tmp/cache"; export JOLT_BUILD_CACHE_DIR
fails=0
pass=0
ok() { pass=$((pass + 1)); }
bad() { echo "  FAIL: $*"; fails=$((fails + 1)); }

# jb NAME VAR=VALUE... -- FLAGS... : build into $tmp/NAME, the log in NAME.log
jb() {
  name="$1"; shift
  envs=""
  while [ "$1" != "--" ]; do envs="$envs $1"; shift; done
  shift
  # $envs is deliberately unquoted: it is a list of assignments
  env $envs JOLT_BUILD_PROFILE=1 "$jolt" build -m ec.core -o "$tmp/$name" "$@" >"$tmp/$name.log" 2>&1
}
# what NAME's build said, less the profile and the paths and names of its output
said() { grep -v '\[profile\]' "$tmp/$1.log" | grep -v "$tmp/$1"; }
# the namespaces NAME's build emitted, in order, without their "ec."
emitted() {
  sed -n 's/.*emit cache: .*emitted (\(.*\))$/\1/p' "$tmp/$1.log" | tail -1 | sed 's/ec\.//g'
}
# the units NAME's last build wrote: its launcher unit names how many, and a
# longer earlier build under the same name leaves its extra files behind
units() { (cd "$tmp/$1.build" && find . -name 'app-*.ss' -o -name flat.ss | sort); }
same_units() {
  [ "$(units "$1")" = "$(units "$2")" ] || return 1
  for f in $(units "$1"); do cmp -s "$tmp/$1.build/$f" "$tmp/$2.build/$f" || return 1; done
}

# check WHAT EXPECTED VAR=VALUE... -- FLAGS... : the source as it stands, built
# from the shared cache and without one. EXPECTED: the namespaces the first has
# to emit, "" for none, * for any.
check() {
  what="$1"; want="$2"; shift 2
  if ! jb cached "$@"; then bad "$what: the cached build failed"; tail -5 "$tmp/cached.log"; return; fi
  if ! jb fresh JOLT_BUILD_CACHE=0 "$@"; then bad "$what: the uncached build failed"; tail -5 "$tmp/fresh.log"; return; fi
  got="$(emitted cached)"
  if ! grep -q 'emit cache: ' "$tmp/cached.log"; then bad "$what: the build did not consult the emit cache"
  elif grep -q 'emit cache: ' "$tmp/fresh.log"; then bad "$what: JOLT_BUILD_CACHE=0 consulted the emit cache"
  elif [ "$want" != "*" ] && [ "$got" != "$want" ]; then bad "$what: emitted ($got), expected ($want)"
  else ok; fi
  [ -z "${EMIT_CACHE_DEBUG:-}" ] || echo "  $what: emitted ($got)"
  if same_units cached fresh; then ok
  else
    bad "$what: a unit differs from the uncached build's (emitted: $got)"
    for f in $(units fresh); do
      cmp -s "$tmp/cached.build/$f" "$tmp/fresh.build/$f" || echo "    $f: $(grep -o 'set-chez-ns! "[^"]*"' "$tmp/fresh.build/$f" | head -1)"
    done
  fi
  if [ "$(said cached)" = "$(said fresh)" ]; then ok
  else bad "$what: the cached build reported something else"; said cached | sed 's/^/    c /'; said fresh | sed 's/^/    f /'; fi
}

modes="opt dev no-dl shake untraced no-wp no-growth"
# in_mode MODE WHAT EXPECTED
in_mode() {
  case "$1" in
    release)   check "$2" "$3" -- ;;
    opt)       check "$2 (--opt)" "$3" -- --opt ;;
    dev)       check "$2 (--dev)" "$3" -- --dev ;;
    no-dl)     check "$2 (--no-direct-link)" "$3" -- --no-direct-link ;;
    shake)     check "$2 (--tree-shake)" "$3" -- --tree-shake ;;
    untraced)  check "$2 (JOLT_TRACE=0)" "$3" JOLT_TRACE=0 -- ;;
    no-wp)     check "$2 (JOLT_NO_WP_INFER)" "$3" JOLT_NO_WP_INFER=1 -- ;;
    no-growth) check "$2 (JOLT_INLINE_GROWTH=1)" "$3" JOLT_INLINE_GROWTH=1 -- ;;
  esac
}
step() {
  in_mode release "$1" "$2"
  if [ "${EMIT_CACHE_MATRIX:-}" = full ]; then
    for m in $modes; do in_mode "$m" "$1" "*"; done
  fi
}

# edit NS SED-SCRIPT : change src/ec/NS.clj; a script that changes nothing is a
# broken test
edit() {
  f="$app/src/ec/$1.clj"
  sed "$2" "$f" >"$tmp/edited"
  if cmp -s "$f" "$tmp/edited"; then bad "the edit of $1 ($2) changed nothing"; fi
  cat "$tmp/edited" >"$f"
}
undo() { cp "test/chez/emit-cache-app/src/ec/$1.clj" "$app/src/ec/$1.clj"; }

all="hub help macros mid warn core"
step "cold" "$all"
if grep -q 'ec/warn.clj.*warning: ' "$tmp/fresh.log"; then ok; else bad "the fixture gives no warning to compare"; fi
step "no change" ""
if grep -q 'ec/warn.clj.*warning: ' "$tmp/cached.log"; then ok; else bad "a reused namespace dropped its warning"; fi
echo ';; a comment' >>"$app/src/ec/hub.clj"
step "comment" ""
undo hub

edit core 's/\[1 2 3\]/[1 2 4]/'
step "leaf edit" "core"
undo core

# walk is called, never spliced: its callers' text does not depend on its body
edit hub 's/(conj (walk (dec n)) n)/(conj (walk (dec n)) (inc n))/'
step "hub edit" "hub"
undo hub

edit hub 's/(+ n 11)/(+ n 12)/'
step "edit of a spliced fn" "hub mid core"
undo hub

edit hub 's/(\* 2.0 (double n))/(str n)/'
edit mid 's/(+ 1.5 (hub\/scale n))/(count (hub\/scale n))/'
step "return type, and its caller" "*"
edit hub 's/(str n)/(vector n)/'
step "return type" "*"
undo hub; undo mid

edit hub 's/defn pair \[a b\]/defn pair [a \& b]/;s/(pair (dec a) b)/(pair (dec a))/'
step "arity" "*"
undo hub
edit hub 's/defprotocol Shape/defprotocol Shape :extend-via-metadata true/'
step "protocol option" "*"
undo hub
echo '(defn walk [n] [n n])' >>"$app/src/ec/hub.clj"
step "a fn defined twice" "*"
undo hub

edit hub 's/\^double x \^double y/^long x ^double y/'
step "record field type" "*"
undo hub

edit macros 's/(help\/step-form x)/(list (quote clojure.core\/-) x 7)/'
step "macro edit" "*"
undo macros
edit macros 's/Both results/Three results/'
step "macro docstring" "macros"
undo macros
edit help 's/x 7/x 8/'
step "edit of a fn a macro calls" "*"
undo help
# the same forms, no longer the same objects: a quoted object is one constant
# however often the expansion names it
edit macros 's/ b a\]/ b (apply list form)]/'
step "a macro that copies its argument" "macros mid core"
undo macros

edit hub 's/defn knob/defn ^:redef knob/'
step "^:redef added" "*"
undo hub
step "^:redef removed" ""

edit help 's/^;; run/(alter-meta! (var clojure.core\/vary-meta) assoc :redef true) ;; run/'
step "a core var opted out of linking" "*"
undo help

# hub is as it was, but what it is passed is not: its emission has to follow
edit core 's/(warn\/caught)/(hub\/field-sum {:x n :y 2} 1)/'
step "a caller passing a map where all passed a record" "*"
undo core
edit core 's/(warn\/caught)/(hub\/half n 1)/'
step "a caller passing an integer where all passed a double" "hub mid core"
undo core

# a namespace with a new caller of hub/total and a new Shape
cat >"$app/src/ec/extra.clj" <<'X'
(ns ec.extra (:require [ec.hub :as hub]))
(defrecord Dot [r] hub/Shape (area [_] 0) (label [_] :dot))
(defn go [] [(hub/total [0.5] 0.25) (hub/label (->Dot 1))])
X
edit core 's/\[ec.warn :as warn\]/[ec.warn :as warn] [ec.extra :as extra]/;s/(prn (report 3))/(prn (report 3) (extra\/go))/'
step "namespace added, calling with a new type" "*"
undo core
rm "$app/src/ec/extra.clj"
step "namespace removed" ""

# a value a data reader made is emitted as the call that makes it, so two readers
# that answer the same value are two emissions
echo '{ec/a ec.extra/a ec/b ec.extra/b}' >"$app/src/data_readers.clj"
cat >"$app/src/ec/extra.clj" <<'X'
(ns ec.extra)
(deftype T [x])
(def one (T. 1))
(defn a [_] one)
(defn b [_] one)
X
edit core 's/\[ec.warn :as warn\]/[ec.warn :as warn] [ec.extra :as extra]/;s/(prn (report 3))/(prn (report 3) (.-x #ec\/a 1))/'
step "a data reader's value" "*"
step "a data reader's value, unchanged" ""
edit core 's/#ec\/a 1/#ec\/b 1/'
step "another data reader with the same value" "core"
undo core
rm "$app/src/ec/extra.clj" "$app/src/data_readers.clj"

# every mode against the one cache: its first build may share nothing with
# another mode's, its second emits nothing
for m in $modes; do
  in_mode "$m" "first build" "*"
  in_mode "$m" "second build" ""
done
step "the default again" ""

if jb verified JOLT_BUILD_CACHE_VERIFY=1 --; then ok; else bad "the verify build failed"; tail -5 "$tmp/verified.log"; fi

# entries that hold another namespace's text: whole, so only a verify build can
# tell
cp -R "$tmp/cache" "$tmp/wrong"
first="$(ls "$tmp/wrong"/*.emit | head -1)"
cp "$first" "$tmp/first"
for f in "$tmp/wrong"/*.emit; do cp "$tmp/first" "$f"; done
if jb verified JOLT_BUILD_CACHE_DIR="$tmp/wrong" JOLT_BUILD_CACHE_VERIFY=1 --; then bad "a verify build took a wrong entry"
elif grep -q 'cached emission of .* differs' "$tmp/verified.log"; then ok
else bad "the verify build failed for another reason"; tail -5 "$tmp/verified.log"; fi

# truncated, empty and altered entries are misses, and are replaced
for f in "$tmp/cache"/*.emit; do head -c 200 "$f" >"$tmp/part"; cat "$tmp/part" >"$f"; done
step "truncated entries" "$all"
step "truncated entries replaced" ""
for f in "$tmp/cache"/*.emit; do : >"$f"; done
step "empty entries" "$all"
for f in "$tmp/cache"/*.emit; do LC_ALL=C sed 's/a/b/' "$f" >"$tmp/part"; cat "$tmp/part" >"$f"; done
step "altered entries" "$all"

# an error is reported the same from a warm cache
echo '(defn broken [] (inc "one"))' >>"$app/src/ec/core.clj"
if jb cached --; then bad "a build with a type error passed"; fi
if jb fresh JOLT_BUILD_CACHE=0 --; then bad "an uncached build with a type error passed"; fi
if [ "$(said cached)" = "$(said fresh)" ]; then ok; else bad "a type error is reported differently"; diff "$tmp/cached.log" "$tmp/fresh.log"; fi
undo core

# two builds filling one cache at once
JOLT_BUILD_CACHE_DIR="$tmp/cache2"
(jb left --) & l=$!
(jb right --) & r=$!
wait $l; ls=$?
wait $r; rs=$?
if [ "$ls" = 0 ] && [ "$rs" = 0 ] && same_units left right; then ok; else bad "concurrent builds: $ls $rs, or their units differ"; fi
step "after concurrent builds" ""

echo "emit cache smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

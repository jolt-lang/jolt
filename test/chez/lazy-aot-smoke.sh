#!/bin/sh
# Regression tests for Phase 3 (#2590): lazy AOT namespace loading for `jolt run`
# (`--lazy-ns` / `JOLT_LAZY_NS=1`).

set -e

root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="${JOLT_BIN:-target/release/jolt}"
if [ ! -x "$jolt" ]; then
  echo "FAIL: $jolt not built — run 'make testbin' first" >&2
  exit 1
fi

pass=0
fails=0
tmp="$(mktemp -d)"
cache="$(mktemp -d)"
trap 'rm -rf "$tmp" "$cache"' EXIT

check() {
  name="$1"; want="$2"; got="$3"
  if [ "$got" = "$want" ]; then
    echo "PASS: $name"; pass=$((pass+1))
  else
    echo "FAIL: $name"
    echo "  want: $want"
    echo "  got:  $got"
    fails=$((fails+1))
  fi
}

mkdir -p "$tmp/src/laot"

cat > "$tmp/deps.edn" <<'EDN'
{:paths ["src"]}
EDN

cat > "$tmp/src/laot/dep.clj" <<'CLJ'
(ns laot.dep)

(defn factor [] 10)
CLJ

cat > "$tmp/src/laot/pure.clj" <<'CLJ'
(ns laot.pure
  (:require [laot.dep :as d]))

(def ^:dynamic *bias* 2)
(defn compute [x] (+ (* x (d/factor)) *bias*))
CLJ

cat > "$tmp/src/laot/macros.clj" <<'CLJ'
(ns laot.macros)

(defmacro double-it [x] `(+ ~x ~x))
CLJ

cat > "$tmp/src/laot/dispatch.clj" <<'CLJ'
(ns laot.dispatch)

(defmulti action identity)
(defmethod action :default [_] :none)
CLJ

cat > "$tmp/src/laot/effect.clj" <<'CLJ'
(ns laot.effect
  (:require [laot.dispatch :as d]))

(defmethod d/action :ping [_] :pong)
CLJ

cat > "$tmp/src/laot/impure_prop.clj" <<'CLJ'
(ns laot.impure-prop)

(def set-at-load (System/setProperty "jolt.laot.impure.prop" "yes"))
CLJ

cat > "$tmp/src/laot/impure_iife.clj" <<'CLJ'
(ns laot.impure-iife)

(def iife-flag (atom false))
((fn [] (reset! iife-flag true)))
CLJ

cat > "$tmp/src/laot/impure_rc.clj" <<'CLJ'
(ns laot.impure-rc
  (:require [laot.dispatch :as d]))

#?(:jolt (defmethod d/action :rc [_] :rc-pong))
CLJ

cat > "$tmp/src/laot/impure_iface.clj" <<'CLJ'
(ns laot.impure-iface)

(definterface ILazyIface
  (hello [this]))
CLJ

cat > "$tmp/src/laot/entry.clj" <<'CLJ'
(ns laot.entry
  (:require [laot.pure :as pure]
            [laot.macros :as m]
            [laot.dispatch :as d]
            [laot.effect]
            [laot.impure-prop]
            [laot.impure-iife :as iife]
            [laot.impure-rc]
            [laot.impure-iface]))

(defn -main [& args]
  (case (first args)
    "--version"  (println "laot 1.0")
    "--effect"   (println (pr-str [(d/action :ping)
                                   (d/action :rc)
                                   (System/getProperty "jolt.laot.impure.prop")
                                   @iife/iife-flag]))
    "--macro"    (println (m/double-it 21))
    "--call"     (println (pure/compute 4))
    "--identity" (println (pr-str [(identical? #'laot.pure/compute (resolve 'laot.pure/compute))
                                   (binding [laot.pure/*bias* 5] (pure/compute 4))]))
    "--meta-watch"
    (let [fired (atom 0)
          _ (add-watch #'laot.pure/*bias* :k (fn [_ _ _ _] (swap! fired inc)))
          _ (alter-meta! #'laot.pure/compute assoc :tested true)
          aliases (keys (ns-aliases 'laot.pure))]
      (println (pr-str [@fired (:tested (meta #'laot.pure/compute)) (boolean (some #(= % 'd) aliases))])))
    "--concurrent"
    (let [futs (doall (for [_ (range 8)] (future (pure/compute 4))))]
      (println (pr-str (mapv deref futs))))
    "--reload"   (do (println (pure/compute 4))
                     (spit (second args) "(ns laot.pure (:require [laot.dep :as d])) (def ^:dynamic *bias* 2) (defn compute [x] (+ (* x (d/factor)) 100))")
                     (require 'laot.pure :reload)
                     (println (pure/compute 4)))
    (println "unknown")))
CLJ

run_jolt() {
  (cd "$tmp" && JOLT_NO_USER_DEPS=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$root/$jolt" "$@")
}

# 1. Warm the AOT cache (cold run)
check "cold run warms cache" "laot 1.0" "$(run_jolt run -m laot.entry -- --version)"

# 2. Verify .ct metadata: pure/macro nses marked lazy, impure nses NOT marked lazy
pure_ct="$(find "$cache" -name 'laot.pure*.ct' | head -1)"
effect_ct="$(find "$cache" -name 'laot.effect*.ct' | head -1)"
macros_ct="$(find "$cache" -name 'laot.macros*.ct' | head -1)"
prop_ct="$(find "$cache" -name 'laot.impure-prop*.ct' | head -1)"
iife_ct="$(find "$cache" -name 'laot.impure-iife*.ct' | head -1)"
rc_ct="$(find "$cache" -name 'laot.impure-rc*.ct' | head -1)"
iface_ct="$(find "$cache" -name 'laot.impure-iface*.ct' | head -1)"
check ".ct marks pure ns lazy" "1" "$(grep -c '^lazy$' "$pure_ct" || true)"
check ".ct does NOT mark effect ns lazy" "0" "$(grep -c '^lazy$' "$effect_ct" || true)"
check ".ct marks macro-only ns lazy (skipped by cached consumers)" "1" "$(grep -c '^lazy$' "$macros_ct" || true)"
check ".ct does NOT mark System/setProperty def ns lazy" "0" "$(grep -c '^lazy$' "$prop_ct" || true)"
check ".ct does NOT mark IIFE ns lazy" "0" "$(grep -c '^lazy$' "$iife_ct" || true)"
check ".ct does NOT mark #?(:jolt defmethod) ns lazy" "0" "$(grep -c '^lazy$' "$rc_ct" || true)"
check ".ct does NOT mark definterface ns lazy" "0" "$(grep -c '^lazy$' "$iface_ct" || true)"

# 3. Warm run (lazy by default): --version defers laot.pure and never loads it
ver_out="$(run_jolt run -m laot.entry -- --version)"
check "default warm run --version output" "laot 1.0" "$ver_out"
ver_dbg="$(cd "$tmp" && JOLT_NO_USER_DEPS=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_DEBUG=1 "$root/$jolt" run -m laot.entry -- --version 2>&1 >/dev/null)"
check "default warm run defers laot.pure" "1" "$(printf '%s\n' "$ver_dbg" | grep -c 'defer-lazy laot.pure' || true)"
check "default warm run never loads laot.pure on --version" "0" "$(printf '%s\n' "$ver_dbg" | grep -c 'hit laot.pure' || true)"

# 3b. Opt-out via --no-lazy-ns / JOLT_LAZY_NS=0 loads laot.pure eagerly
eager_dbg="$(cd "$tmp" && JOLT_NO_USER_DEPS=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_LAZY_NS=0 JOLT_DEBUG=1 "$root/$jolt" run -m laot.entry -- --version 2>&1 >/dev/null)"
check "JOLT_LAZY_NS=0 does not defer laot.pure" "0" "$(printf '%s\n' "$eager_dbg" | grep -c 'defer-lazy laot.pure' || true)"
check "JOLT_LAZY_NS=0 hits laot.pure eagerly" "1" "$(printf '%s\n' "$eager_dbg" | grep -c 'hit laot.pure' || true)"
flag_eager_dbg="$(cd "$tmp" && JOLT_NO_USER_DEPS=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_DEBUG=1 "$root/$jolt" --no-lazy-ns run -m laot.entry -- --version 2>&1 >/dev/null)"
check "--no-lazy-ns does not defer laot.pure" "0" "$(printf '%s\n' "$flag_eager_dbg" | grep -c 'defer-lazy laot.pure' || true)"

# 4. Side-effecting defmethod / System/setProperty / IIFE / #? nses execute eagerly
check "default keeps impure namespaces eager" '[:pong :rc-pong "yes" true]' "$(run_jolt run -m laot.entry -- --effect)"

# 5. Calling deferred pure ns forces it and preserves var identity, binding, meta/watch, concurrency
check "default forces laot.pure on call" "42" "$(run_jolt run -m laot.entry -- --call)"
check "default preserves var identity and binding" "[true 45]" "$(run_jolt run -m laot.entry -- --identity)"
check "default add-watch/alter-meta!/ns-aliases force lazy ns cleanly" "[0 true true]" "$(run_jolt run -m laot.entry -- --meta-watch)"
check "default concurrent futures force lazy ns without race" "[42 42 42 42 42 42 42 42]" "$(run_jolt run -m laot.entry -- --concurrent)"

# 6. Macro expansion still works on cache hit AND on consumer cache miss
check "default macro works (cache hit)" "42" "$(run_jolt run -m laot.entry -- --macro)"
sleep 1
sed 's/(m\/double-it 21)/(m\/double-it 25)/' "$tmp/src/laot/entry.clj" > "$tmp/src/laot/entry.clj.tmp" && mv "$tmp/src/laot/entry.clj.tmp" "$tmp/src/laot/entry.clj"
check "default macro works (consumer cache miss forces macro ns)" "50" "$(run_jolt run -m laot.entry -- --macro)"

# 7. Stale cache invalidation when a transitive dep changes
sleep 1
cat > "$tmp/src/laot/dep.clj" <<'CLJ'
(ns laot.dep)

(defn factor [] 20)
CLJ
check "default invalidates stale dep cache" "82" "$(run_jolt run -m laot.entry -- --call)"

# 8. Explicit :reload forces reload from disk even if deferred
sleep 1
reload_out="$(run_jolt run -m laot.entry -- --reload "$tmp/src/laot/pure.clj")"
check "default :reload picks up edited source" "82
180" "$reload_out"

echo "lazy-aot-smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

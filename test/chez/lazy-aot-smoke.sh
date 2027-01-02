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

cat > "$tmp/src/laot/impure_log.clj" <<'CLJ'
(ns laot.impure-log)

(def events (atom []))
CLJ

cat > "$tmp/src/laot/impure_sort.clj" <<'CLJ'
(ns laot.impure-sort
  (:require [laot.impure-log :as log]))

(def sorted (sort (fn [a b] (swap! log/events conj :sort) (compare a b)) [2 1]))
CLJ

cat > "$tmp/src/laot/impure_validator.clj" <<'CLJ'
(ns laot.impure-validator
  (:require [laot.impure-log :as log]))

(def guarded (atom 0 :validator (fn [_] (swap! log/events conj :validator) true)))
CLJ

cat > "$tmp/src/laot/impure_let_shadow.clj" <<'CLJ'
(ns laot.impure-let-shadow
  (:require [laot.impure-log :as log]))

(def v (let [str (fn [x] (swap! log/events conj :let-shadow) x)] (str 1)))
CLJ

cat > "$tmp/src/laot/impure_let_or.clj" <<'CLJ'
(ns laot.impure-let-or
  (:require [laot.impure-log :as log]))

(def v (let [{:keys [a] :or {a (swap! log/events conj :let-or)}} {}] a))
CLJ

cat > "$tmp/src/laot/impure_same_shadow.clj" <<'CLJ'
(ns laot.impure-same-shadow
  (:refer-clojure :exclude [+])
  (:require [laot.impure-log :as log]))

(defn + [a b] (swap! log/events conj :same-shadow) (clojure.core/+ a b))
(def v (+ 1 2))
CLJ

cat > "$tmp/src/laot/impure_refer_src.clj" <<'CLJ'
(ns laot.impure-refer-src
  (:refer-clojure :exclude [str])
  (:require [laot.impure-log :as log]))

(defn str [x] (swap! log/events conj :refer-shadow) x)
CLJ

cat > "$tmp/src/laot/impure_refer.clj" <<'CLJ'
(ns laot.impure-refer
  (:refer-clojure :exclude [str])
  (:require [laot.impure-refer-src :refer [str]]))

(def v (str 1))
CLJ

cat > "$tmp/src/laot/impure_trailing_attr.clj" <<'CLJ'
(ns laot.impure-trailing-attr
  (:require [laot.impure-log :as log]))

(defn f ([x] x) {:side (swap! log/events conj :trailing-attr)})
CLJ

cat > "$tmp/src/laot/impure_ns_attr.clj" <<'CLJ'
(ns laot.impure-ns-attr
  {:side (System/setProperty "jolt.laot.ns.attr" "yes")})

(def x 1)
CLJ

cat > "$tmp/src/laot/impure_proto.clj" <<'CLJ'
(ns laot.impure-proto)

(defprotocol ILaotProto
  (ping [this]))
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
            [laot.impure-iface]
            [laot.impure-log :as log]
            [laot.impure-sort]
            [laot.impure-validator]
            [laot.impure-let-shadow]
            [laot.impure-let-or]
            [laot.impure-same-shadow]
            [laot.impure-refer]
            [laot.impure-trailing-attr]
            [laot.impure-ns-attr]
            [laot.impure-proto]))

(defn -main [& args]
  (case (first args)
    "--version"  (println "laot 1.0")
    "--effect"   (println (pr-str [(d/action :ping)
                                   (d/action :rc)
                                   (System/getProperty "jolt.laot.impure.prop")
                                   @iife/iife-flag
                                   (vec (sort (set @log/events)))
                                   (System/getProperty "jolt.laot.ns.attr")
                                   (.getName (Class/forName "laot.impure_proto.ILaotProto"))]))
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
    "--disj-reload" (do (spit (second args) "(ns laot.pure (:require [laot.dep :as d])) (def ^:dynamic *bias* 2) (defn compute [x] (+ (* x (d/factor)) 200))")
                        (dosync (alter @#'clojure.core/*loaded-libs* disj 'laot.pure))
                        (require 'laot.pure)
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
sort_ct="$(find "$cache" -name 'laot.impure-sort*.ct' | head -1)"
val_ct="$(find "$cache" -name 'laot.impure-validator*.ct' | head -1)"
lsh_ct="$(find "$cache" -name 'laot.impure-let-shadow*.ct' | head -1)"
lor_ct="$(find "$cache" -name 'laot.impure-let-or*.ct' | head -1)"
ssh_ct="$(find "$cache" -name 'laot.impure-same-shadow*.ct' | head -1)"
ref_ct="$(find "$cache" -name 'laot.impure-refer-*.ct' -o -name 'laot.impure-refer.*.ct' | grep -v 'refer-src' | head -1)"
tat_ct="$(find "$cache" -name 'laot.impure-trailing-attr*.ct' | head -1)"
nat_ct="$(find "$cache" -name 'laot.impure-ns-attr*.ct' | head -1)"
pro_ct="$(find "$cache" -name 'laot.impure-proto*.ct' | head -1)"
check ".ct marks pure ns lazy" "1" "$(grep -c '^lazy$' "$pure_ct" || true)"
check ".ct does NOT mark effect ns lazy" "0" "$(grep -c '^lazy$' "$effect_ct" || true)"
check ".ct marks macro-only ns lazy (skipped by cached consumers)" "1" "$(grep -c '^lazy$' "$macros_ct" || true)"
check ".ct does NOT mark System/setProperty def ns lazy" "0" "$(grep -c '^lazy$' "$prop_ct" || true)"
check ".ct does NOT mark IIFE ns lazy" "0" "$(grep -c '^lazy$' "$iife_ct" || true)"
check ".ct does NOT mark #?(:jolt defmethod) ns lazy" "0" "$(grep -c '^lazy$' "$rc_ct" || true)"
check ".ct does NOT mark definterface ns lazy" "0" "$(grep -c '^lazy$' "$iface_ct" || true)"
check ".ct does NOT mark 2-arg sort comparator ns lazy" "0" "$(grep -c '^lazy$' "$sort_ct" || true)"
check ".ct does NOT mark atom :validator ns lazy" "0" "$(grep -c '^lazy$' "$val_ct" || true)"
check ".ct does NOT mark let-shadowed core op ns lazy" "0" "$(grep -c '^lazy$' "$lsh_ct" || true)"
check ".ct does NOT mark let :or default ns lazy" "0" "$(grep -c '^lazy$' "$lor_ct" || true)"
check ".ct does NOT mark same-file shadowed core op ns lazy" "0" "$(grep -c '^lazy$' "$ssh_ct" || true)"
check ".ct does NOT mark :refer shadowed core op ns lazy" "0" "$(grep -c '^lazy$' "$ref_ct" || true)"
check ".ct does NOT mark multi-arity trailing attr-map ns lazy" "0" "$(grep -c '^lazy$' "$tat_ct" || true)"
check ".ct does NOT mark ns attr-map ns lazy" "0" "$(grep -c '^lazy$' "$nat_ct" || true)"
check ".ct does NOT mark defprotocol ns lazy in jolt run" "0" "$(grep -c '^lazy$' "$pro_ct" || true)"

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

# 4. Side-effecting defmethod / System/setProperty / IIFE / #? / shadowed / defprotocol nses execute eagerly
check "default keeps impure namespaces eager" '[:pong :rc-pong "yes" true [:let-or :let-shadow :refer-shadow :same-shadow :sort :trailing-attr :validator] "yes" "laot.impure_proto.ILaotProto"]' "$(run_jolt run -m laot.entry -- --effect)"

# 4b. Direct purity-classifier unit checks (read-eval, custom tags, ns clauses, FFI heads, positive cases)
cls_out="$(JOLT_NO_USER_DEPS=1 "$root/$jolt" -e '
  (require (quote jolt.scheme))
  (println (jolt.scheme/eval-string "
    (let ((cases
            (list
              (cons \"read-eval\"         (cons #f \"(ns a) (def x #=(+ 1 2))\"))
              (cons \"custom-tag\"        (cons #f \"(ns a) (def x #my/effect [1 2])\"))
              (cons \"top-in-ns\"         (cons #f \"(ns a) (in-ns (quote b)) (def x 1)\"))
              (cons \"two-ns\"            (cons #f \"(ns a) (ns b) (def x 1)\"))
              (cons \"ns-use\"            (cons #f \"(ns a (:use [clojure.set])) (def x 1)\"))
              (cons \"ns-refer-all\"      (cons #f \"(ns a (:require [clojure.set :refer :all])) (def x 1)\"))
              (cons \"ns-gen-class\"      (cons #f \"(ns a (:gen-class)) (def x 1)\"))
              (cons \"ns-only-exclude\"   (cons #f \"(ns a (:refer-clojure :only [def])) (def x (+ 1 2))\"))
              (cons \"defcfn\"            (cons #f \"(ns a) (defcfn f [] 1)\"))
              (cons \"defnative\"         (cons #f \"(ns a) (defnative f [] 1)\"))
              (cons \"defextern\"         (cons #f \"(ns a) (defextern f [] 1)\"))
              (cons \"body-ltv\"          (cons #f \"(ns a) (defn f [] (jolt.host/load-time-value 1))\"))
              (cons \"body-native\"       (cons #f \"(ns a) (defn f [] (jolt.native/native 1))\"))
              (cons \"top-require\"       (cons #f \"(ns a) (require (quote clojure.set))\"))
              (cons \"top-import\"        (cons #f \"(ns a) (import (quote java.lang.String))\"))
              (cons \"pure-let\"          (cons #t \"(ns a) (def x (let [{:keys [k] :or {k 1}} {:k 2}] (+ k 3)))\"))
              (cons \"pure-sort-1\"       (cons #t \"(ns a) (def x (sort [3 1 2]))\"))
              (cons \"pure-atom-1\"       (cons #t \"(ns a) (def x (atom 0))\"))
              (cons \"pure-tags\"         (cons #t \"(ns a) (def x [1.5M #\\\"re\\\" #inst \\\"2020-01-01T00:00:00Z\\\" #uuid \\\"f81d4fae-7dec-11d0-a765-00a0c91e6bf6\\\"])\"))
              (cons \"pure-multi-attr\"   (cons #t \"(ns a) (defn f ([x] x) {:doc \\\"ok\\\"})\")))))
      (let ((bad (filter (lambda (c) (not (eq? (aot-source-lazy-safe? (cddr c)) (cadr c)))) cases)))
        (if (null? bad) \"ok\" (apply string-append (map (lambda (c) (string-append (car c) \" \")) bad)))))"))')"
check "purity classifier rejects all impure forms and accepts pure forms" "ok" "$cls_out"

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

# 9. Disj from *loaded-libs* without remove-ns reloads fresh from disk instead of stale T0 snapshot
sleep 1
disj_out="$(run_jolt run -m laot.entry -- --disj-reload "$tmp/src/laot/pure.clj")"
check "default *loaded-libs* disj reloads fresh from disk" "280" "$disj_out"

# 10. Pure consumer (narrow assumed-inert deps, no impure deps) still defers inert pure deps
cat > "$tmp/src/laot/consumer.clj" <<'CLJ'
(ns laot.consumer
  (:require [laot.pure :as pure]))

(defn -main [& args]
  (if (= (first args) "--call")
    (println (pure/compute 3))
    (println "pure-consumer-ok")))
CLJ
check "pure consumer cold run" "pure-consumer-ok" "$(run_jolt run -m laot.consumer)"
pc_dbg="$(JOLT_DEBUG=1 run_jolt run -m laot.consumer 2>&1)"
check "pure consumer warm run defers laot.pure" "1" "$(printf '%s\n' "$pc_dbg" | grep -c 'defer-lazy laot\.pure$' || true)"
check "pure consumer warm run never hits laot.pure eagerly" "0" "$(printf '%s\n' "$pc_dbg" | grep -c 'hit laot\.pure$' || true)"
check "pure consumer forces laot.pure on call" "260" "$(run_jolt run -m laot.consumer -- --call)"

echo "lazy-aot-smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

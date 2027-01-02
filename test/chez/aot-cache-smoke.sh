#!/bin/sh
# aot-cache smoke: verify the per-namespace AOT/compile cache.
#
# The cache fasls a required namespace's emitted Scheme on first load (miss)
# and loads the .so on subsequent loads (hit), keyed by source content hash +
# jolt version. This script drives the fast dev bin/jolt (devcache mode loads
# the same loader.ss, so the hook is exercised) with a temp cache dir.
#
# Phases (added incrementally):
#   1 — core miss/hit/invalidate        (this file)
#   2 — correctness edge cases          (macro/record/data-reader/transitive)
#   3 — bypass semantics                (:reload, install-owned never cached)
#   4 — performance gate                (cold vs warm wall-clock)

set -e

pass=0
fails=0
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="bin/jolt"
cache="$(mktemp -d)"
tmp="$(mktemp -d)"
mkdir -p "$tmp/src/mylib"

# Each run's stdout is judged by its last line, so stderr would only clutter it --
# but a run that prints NOTHING has lost its whole explanation there. The runs
# append stderr here instead; a verdict empties it, and a FAIL prints what the
# case's runs wrote, so the error that ate the output is in the log.
errlog="$(mktemp)"
show_stderr() {
  if [ -s "$errlog" ]; then
    echo "  stderr of this case's runs (last 30 lines):"
    tail -30 "$errlog" | sed 's/^/    /'
  fi
  : > "$errlog"
}

# A program that requires a disk-backed ns via add-deps (the real require path)
# and prints a value computed in it. \$1 = the temp project dir.
run_prog() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps)
    (jolt.deps/add-deps {:deps {'mylib/mylib {:local/root \"$1\"}}})
    (require 'mylib.core)
    (println (mylib.core/answer))" 2>>"$errlog" | tail -1
}

count_cache_files() { find "$cache" -name '*.so' 2>/dev/null | wc -l | tr -d ' '; }

# --- (a) cold load writes a .so and produces correct output -------------------
cat > "$tmp/src/mylib/core.clj" <<'CLJ'
(ns mylib.core)
(defn answer [] 42)
CLJ
out_a="$(run_prog "$tmp")"
n_a="$(count_cache_files)"
if [ "$out_a" = "42" ] && [ "$n_a" -ge 1 ]; then
  echo "PASS: (a) cold load output=42, cache files=$n_a"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (a) cold load output='$out_a' cache files=$n_a (expected output 42, >=1 .so)"; fails=$((fails+1)); show_stderr
fi

# --- (b) warm load produces identical output (cache hit) ----------------------
out_b="$(run_prog "$tmp")"
if [ "$out_b" = "42" ]; then
  echo "PASS: (b) warm load output=42"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (b) warm load output='$out_b' (expected 42)"; fails=$((fails+1)); show_stderr
fi

# --- (c) editing source invalidates: recompiles, output reflects the edit -----
sleep 1  # ensure mtime advances
cat > "$tmp/src/mylib/core.clj" <<'CLJ'
(ns mylib.core)
(defn answer [] 99)
CLJ
out_c="$(run_prog "$tmp")"
n_c="$(count_cache_files)"
if [ "$out_c" = "99" ]; then
  echo "PASS: (c) after edit output=99"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (c) after edit output='$out_c' (expected 99 — cache did not invalidate)"; fails=$((fails+1)); show_stderr
fi

# --- (c2) same-length edit on a realistically-sized source --------------------
# equal-hash samples at most ~26 bytes regardless of length, so a same-length
# edit away from those sampling points produces a collision and serves stale
# code. The fixture is ~4 KB with the value in the middle — far from the small
# test above where the edit happens to land in a sampled byte. 42 -> 99.
c2="$tmp/c2"; mkdir -p "$c2/src/mylib"
# Regenerated rather than sed-edited: `sed -i ''` is BSD-only (GNU sed reads the
# '' as the script and the s/// as a filename, exits 2, and set -e kills the run),
# and both values are two digits so rewriting the file is length-preserving anyway.
gen_c2() {
  {
    # pad: ~2 KB of comment lines above the value
    i=0; while [ "$i" -lt 32 ]; do
      printf ';; padding line %s for cache key size ---------------------------------------\n' "$i"
      i=$((i + 1))
    done
    echo '(ns mylib.core)'
    printf '(defn answer [] %s)\n' "$1"
    # pad: ~2 KB of comment lines below the value
    i=0; while [ "$i" -lt 32 ]; do
      printf ';; padding line %s for cache key size ---------------------------------------\n' "$i"
      i=$((i + 1))
    done
  } > "$c2/src/mylib/core.clj"
}
gen_c2 42
c2_len=$(wc -c < "$c2/src/mylib/core.clj")
if [ "$c2_len" -lt 4096 ]; then
  echo "FAIL: (c2) fixture too small: $c2_len bytes (need >=4096)"; fails=$((fails+1)); show_stderr
else
  sleep 1  # ensure mtime advances
  c2_cold="$(run_prog "$c2")"
  if [ "$c2_cold" != "42" ]; then
    echo "FAIL: (c2) cold output='$c2_cold' (expected 42)"; fails=$((fails+1)); show_stderr
  else
    # length-preserving edit: 42 -> 99
    c2_orig_len=$(wc -c < "$c2/src/mylib/core.clj")
    gen_c2 99
    c2_new_len=$(wc -c < "$c2/src/mylib/core.clj")
    if [ "$c2_orig_len" != "$c2_new_len" ]; then
      echo "FAIL: (c2) edit changed length: $c2_orig_len -> $c2_new_len (expected equal)"; fails=$((fails+1)); show_stderr
    else
      sleep 1
      c2_edit="$(run_prog "$c2")"
      if [ "$c2_edit" = "99" ]; then
        echo "PASS: (c2) large-fixture edit invalidated, output=99"; pass=$((pass+1)); : > "$errlog"
      else
        echo "FAIL: (c2) after edit output='$c2_edit' (expected 99 — equal-hash sampled stale)"; fails=$((fails+1)); show_stderr
      fi
    fi
  fi
fi

# --- Phase 2: correctness the tee must preserve (cold == warm == expected) ----
# case_cold_warm <label> <projdir> <expr-after-add-deps> <expected>
# projdir has src/proj/core.clj (+ siblings); expr requires proj.core and prints
# (proj.core/run). Asserts cold and warm runs both print `expected`.
case_cold_warm() {
  clabel="$1"; cproj="$2"; cexpr="$3"; cexp="$4"
  cmd="(require 'jolt.deps) (jolt.deps/add-deps {:deps {'proj/proj {:local/root \"$cproj\"}}}) $cexpr"
  ccold="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "$cmd" 2>>"$errlog" | tail -1)"
  cwarm="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "$cmd" 2>>"$errlog" | tail -1)"
  if [ "$ccold" = "$cexp" ] && [ "$cwarm" = "$cexp" ]; then
    echo "PASS: ($clabel) cold='$ccold' warm='$cwarm'"; pass=$((pass+1)); : > "$errlog"
  else
    echo "FAIL: ($clabel) cold='$ccold' warm='$cwarm' (expected '$cexp')"; fails=$((fails+1)); show_stderr
  fi
}

# (d) same-file macro def-then-use — the forward ref only works because the tee
# records each form AFTER its eval has marked the macro (so the later form's emit
# has the macro already expanded; the .so replays that).
d="$tmp/d"; mkdir -p "$d/src/proj"
cat > "$d/src/proj/core.clj" <<'CLJ'
(ns proj.core)
(defmacro mx [x] (str "macro-" x))
(defn run [] (mx 42))
CLJ
case_cold_warm "d" "$d" "(require 'proj.core) (println (proj.core/run))" "macro-42"

# (e) defrecord — compile-time type registration must reproduce on cache hit.
e="$tmp/e"; mkdir -p "$e/src/proj"
cat > "$e/src/proj/core.clj" <<'CLJ'
(ns proj.core)
(defrecord Pt [x y])
(defn run [] (:x (->Pt 7 8)))
CLJ
case_cold_warm "e" "$e" "(require 'proj.core) (println (proj.core/run))" "7"

# (f) data reader #tag in a required ns — the reader rewrite is baked into the
# captured emit (post ldr-apply-readers), so the .so carries it. data_readers.clj
# at the source root registers the reader (add-deps' set-source-roots! scans it).
f="$tmp/f"; mkdir -p "$f/src/proj"
cat > "$f/src/data_readers.clj" <<'CLJ'
{greet proj.dr/foo}
CLJ
cat > "$f/src/proj/dr.clj" <<'CLJ'
(ns proj.dr)
(defn foo [v] (str "got-" v))
CLJ
cat > "$f/src/proj/core.clj" <<'CLJ'
(ns proj.core (:require [proj.dr]))
(defn run [] #greet "hi")
CLJ
case_cold_warm "f" "$f" "(require 'proj.core) (println (proj.core/run))" "got-hi"

# (g) transitive require — proj.core requires proj.sub; the cached .so for
# proj.core re-triggers the require, loading proj.sub (from its own cache entry).
g="$tmp/g"; mkdir -p "$g/src/proj"
cat > "$g/src/proj/core.clj" <<'CLJ'
(ns proj.core (:require [proj.sub :as s]))
(defn run [] (s/subval))
CLJ
cat > "$g/src/proj/sub.clj" <<'CLJ'
(ns proj.sub)
(defn subval [] :subval)
CLJ
case_cold_warm "g" "$g" "(require 'proj.core) (println (proj.core/run))" ":subval"

# --- Phase 3: bypass semantics ------------------------------------------------
# (h) :reload bypasses the cache and picks up an edit even when a fresh .so for
# the OLD content exists. The :reload sets force?=#t → aot-load-or-compile takes
# the plain load-jolt-file branch (no read, no write of the cache), so the edited
# source compiles and runs.
h="$tmp/h"; mkdir -p "$h/src/proj"
printf '(ns proj.core)\n(defn answer [] 42)\n' > "$h/src/proj/core.clj"
hcmd="(require 'jolt.deps) (jolt.deps/add-deps {:deps {'proj/proj {:local/root \"$h\"}}})"
# cold: populate the cache with the v1 .so
JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "$hcmd (require 'proj.core) (println (proj.core/answer))" >/dev/null 2>&1
# warm (no reload): cache hit → still 42
warm1="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "$hcmd (require 'proj.core) (println (proj.core/answer))" 2>>"$errlog" | tail -1)"
# edit, then :reload — must show the edit despite the stale v1 .so in the cache
sleep 1
printf '(ns proj.core)\n(defn answer [] 99)\n' > "$h/src/proj/core.clj"
reload_out="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "$hcmd (require 'proj.core :reload) (println (proj.core/answer))" 2>>"$errlog" | tail -1)"
if [ "$warm1" = "42" ] && [ "$reload_out" = "99" ]; then
  echo "PASS: (h) warm=$warm1, :reload-after-edit=$reload_out"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (h) warm='$warm1' (want 42), :reload-after-edit='$reload_out' (want 99)"; fails=$((fails+1)); show_stderr
fi

# (i) install-owned namespaces (stdlib/jolt-core — embedded in the binary) are
# NEVER cached. Run in SOURCE mode (chez --script cli.ss) so clojure.set actually
# loads on demand (the devcache preloads it); ldr-install-file? must bypass it.
# JOLT_CHEZ wins (see host/chez/selfcheck.sh) — otherwise this runs (i) under
# whatever Chez happens to be on PATH, independent of the one the rest of this
# gate actually built with.
chez_bin="${JOLT_CHEZ:-$(command -v chez || command -v scheme || command -v chezscheme)}"
n_i="(not cached)"
if [ -n "$chez_bin" ]; then
  cache_i="$(mktemp -d)"
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_i" JOLT_VERSION=dev "$chez_bin" --script host/chez/cli.ss \
    -e "(require 'clojure.set) (println (clojure.set/union #{1 2} #{2 3}))" >/dev/null 2>&1
  n_i="$(find "$cache_i" -name '*.so' 2>/dev/null | wc -l | tr -d ' ')"
  rm -rf "$cache_i"
fi
if [ "$n_i" = "0" ]; then
  echo "PASS: (i) install-owned clojure.set produced 0 cache files"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (i) install-owned clojure.set produced $n_i cache files (expected 0)"; fails=$((fails+1)); show_stderr
fi

# --- (j) corrupt cache file is recovered, not fatal --------------------------
# A truncated/garbage .so (killed process, concurrent mid-write) must fall back
# to recompile and still produce correct output — not crash the program. Populate
# the cache with a good entry, then overwrite the .so with garbage and run.
j="$tmp/j"; mkdir -p "$j/src/mylib"
printf '(ns mylib.core)\n(defn answer [] 42)\n' > "$j/src/mylib/core.clj"
jrun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'mylib/mylib {:local/root \"$j\"}}})
    (require 'mylib.core) (println (mylib.core/answer))" 2>>"$errlog" | tail -1
}
# cold: populate
jrun >/dev/null 2>&1
# corrupt every cached .so
find "$cache" -name '*.so' -exec sh -c 'printf "GARBAGE-NOT-FASL" > "$1"' sh {} \;
jout="$(jrun)"
jso_after="$(count_cache_files)"
if [ "$jout" = "42" ] && [ "$jso_after" -ge 1 ]; then
  echo "PASS: (j) corrupt cache recovered, output=42, rebuilt .so"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (j) corrupt cache: output='$jout' .so-after=$jso_after (expected 42, >=1 rebuilt)"; fails=$((fails+1)); show_stderr
fi

# The same for the dependency list beside it: a damaged one can name a path the
# OS refuses (a NUL in it), and reading that dependency's source raised on every
# run until the cache was deleted.
printf '(ns mylib.sub)\n(defn six [] 6)\n' > "$j/src/mylib/sub.clj"
printf '(ns mylib.core (:require [mylib.sub :as s]))\n(defn answer [] (* 7 (s/six)))\n' > "$j/src/mylib/core.clj"
jrun >/dev/null 2>&1
jdeps="$(find "$cache" -name 'mylib.core-*.deps' | wc -l | tr -d ' ')"
find "$cache" -name 'mylib.core-*.deps' -exec sh -c 'printf "myl\000/b\n" > "$1"' sh {} \;
jout="$(jrun)"
if [ "$jout" = "42" ] && [ "$jdeps" -ge 1 ]; then
  echo "PASS: (j) corrupt dependency list recovered"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (j) corrupt dependency list: output='$jout' lists=$jdeps (expected 42, >=1)"; fails=$((fails+1)); show_stderr
fi

# --- (k) two runtimes reporting one version don't share a cache namespace ----
# The fasl a namespace compiles to is only valid for the runtime that emitted it,
# and the version string does not pin one: `git describe` reports the same
# "…-dirty" for every edit in a working tree, so a rebuilt jolt used to load its
# predecessor's output. Drive the SAME namespace through two genuinely different
# runtimes — the source tree and the built binary — with the version forced equal,
# and require them to land in separate cache namespaces.
k="$tmp/k"; mkdir -p "$k/src/mylib"
printf '(ns mylib.core)\n(defn answer [] 42)\n' > "$k/src/mylib/core.clj"
cache_k="$(mktemp -d)"
kprog="(require 'jolt.deps)
       (jolt.deps/add-deps {:deps {'mylib/mylib {:local/root \"$k\"}}})
       (require 'mylib.core) (println (mylib.core/answer))"
kbin="target/release/jolt"
n_k="(skipped)"; k_out_src=""; k_out_bin=""
if [ -n "$chez_bin" ] && [ -x "$kbin" ]; then
  # the binary bakes its version, so read it back and hand it to the source run
  kver="$("$kbin" --version 2>/dev/null | sed 's/^jolt //')"
  k_out_src="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_k" JOLT_VERSION="$kver" JOLT_QUIET=1 \
    "$chez_bin" --script host/chez/cli.ss -e "$kprog" 2>>"$errlog" | tail -1)"
  k_out_bin="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_k" JOLT_QUIET=1 \
    "$kbin" -e "$kprog" 2>>"$errlog" | tail -1)"
  n_k="$(find "$cache_k" -mindepth 1 -maxdepth 1 -type d 2>/dev/null | wc -l | tr -d ' ')"
fi
rm -rf "$cache_k"
if [ "$n_k" = "(skipped)" ]; then
  echo "SKIP: (k) needs chez + $kbin (make testbin)"
elif [ "$n_k" = "2" ] && [ "$k_out_src" = "42" ] && [ "$k_out_bin" = "42" ]; then
  echo "PASS: (k) source and binary runtimes keyed separately under one version"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (k) cache namespaces=$n_k (expected 2), source='$k_out_src' binary='$k_out_bin' (expected 42)"; fails=$((fails+1)); show_stderr
fi

# --- (l) editing a REQUIRED namespace invalidates its consumers ---------------
# A namespace's fasl bakes in whatever its dependencies contributed at compile
# time — macro expansions above all — so keying only on its own source leaves it
# serving expansions from a macro definition that no longer exists. The consumer
# is untouched here; only the macro namespace changes.
l="$tmp/l"; mkdir -p "$l/src/dep"
printf '(ns dep.macros)\n(defmacro tag [] "v1")\n' > "$l/src/dep/macros.clj"
printf '(ns dep.core (:require [dep.macros :as m]))\n(defn answer [] (m/tag))\n' > "$l/src/dep/core.clj"
lrun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'dep/dep {:local/root \"$l\"}}})
    (require 'dep.core) (println (dep.core/answer))" 2>>"$errlog" | tail -1
}
l_cold="$(lrun)"
sleep 1
printf '(ns dep.macros)\n(defmacro tag [] "v2")\n' > "$l/src/dep/macros.clj"
l_warm="$(lrun)"
if [ "$l_cold" = "v1" ] && [ "$l_warm" = "v2" ]; then
  echo "PASS: (l) macro-ns edit invalidated its consumer (v1 -> v2)"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (l) cold='$l_cold' (want v1) after-macro-edit='$l_warm' (want v2)"; fails=$((fails+1)); show_stderr
fi

# --- (m) invalidation reaches through a chain, not just direct requires -------
# top -> mid -> low, with the macro at the bottom: top's key has to fold in the
# whole transitive closure, since mid contributes low's expansion to it.
m="$tmp/m"; mkdir -p "$m/src/chain"
printf '(ns chain.low)\n(defmacro tag [] "v1")\n' > "$m/src/chain/low.clj"
printf '(ns chain.mid (:require [chain.low :as l]))\n(defn mid-answer [] (l/tag))\n' > "$m/src/chain/mid.clj"
printf '(ns chain.top (:require [chain.mid :as mid]))\n(defn answer [] (mid/mid-answer))\n' > "$m/src/chain/top.clj"
mrun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'chain/chain {:local/root \"$m\"}}})
    (require 'chain.top) (println (chain.top/answer))" 2>>"$errlog" | tail -1
}
m_cold="$(mrun)"
sleep 1
printf '(ns chain.low)\n(defmacro tag [] "v2")\n' > "$m/src/chain/low.clj"
m_warm="$(mrun)"
if [ "$m_cold" = "v1" ] && [ "$m_warm" = "v2" ]; then
  echo "PASS: (m) transitive dep edit invalidated the chain (v1 -> v2)"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (m) cold='$m_cold' (want v1) after-transitive-edit='$m_warm' (want v2)"; fails=$((fails+1)); show_stderr
fi

# --- (m2) work a load hands to another thread is part of it: what it requires or reads
# there is baked in the same way. The pools' threads all run before the namespaces
# load, so nothing reaches them but what the hand-off carries.
ho="$(mktemp -d)"; mkdir -p "$ho/src/ho"
cat > "$ho/src/ho/via.clj" <<'CLJ'
(ns ho.via
  (:require [clojure.core.async :as a])
  (:import (java.util.concurrent Executors ThreadFactory)))
(def ex (Executors/newFixedThreadPool
          1 (reify ThreadFactory (newThread [_ r] (doto (Thread. r) (.setDaemon true))))))
(def ag (agent nil))
(defn on-future [f] @(future (f)))
(defn on-agent [f] (let [p (promise)] (send-off ag (fn [_] (deliver p (f)) nil)) @p))
(defn on-executor [f] (.get (.submit ex ^Callable f)))
(defn on-go [f] (a/<!! (a/go (f))))
(defn on-a-thread [f] (a/<!! (a/thread (f))))
(defn on-thread [f] (let [p (promise)] (.start (Thread. (fn [] (deliver p (f))))) @p))
(doseq [on [on-future on-agent on-executor on-go on-a-thread on-thread]] (on (fn [] 1)))
CLJ
ho_kinds="future agent executor go a-thread thread"
for ho_k in $ho_kinds; do
  cat > "$ho/src/ho/$(echo "$ho_k" | tr - _).clj" <<CLJ
(ns ho.$ho_k (:require [ho.via :as via]))
(via/on-$ho_k (fn [] (require 'ho.mac)))
(defmacro embed [] (via/on-$ho_k (fn [] (slurp "$ho/side.txt"))))
(defn run [] (str (ho.mac/m) (embed)))
CLJ
done
ho_run() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps)
    (jolt.deps/add-deps {:deps {'ho/ho {:local/root \"$ho\"}}})
    (require 'ho.via)
    (doseq [k '[$ho_kinds]]
      (require (symbol (str \"ho.\" k)))
      (print (str k \"=\" ((resolve (symbol (str \"ho.\" k) \"run\"))) \" \")))
    (println)
    (shutdown-agents)" 2>>"$errlog" | tail -1
}
ho_want() { for ho_k in $ho_kinds; do printf '%s=%s ' "$ho_k" "$1"; done; }
ho_mac() { printf '(ns ho.mac) (defmacro m [] "%s")\n' "$1" > "$ho/src/ho/mac.clj"; }
ho_mac m1; printf s1 > "$ho/side.txt"
ho_got="$(ho_run)
$(ho_run)
$(ho_mac m2; ho_run)
$(printf s2 > "$ho/side.txt"; ho_run)"
ho_exp="$(ho_want m1s1)
$(ho_want m1s1)
$(ho_want m2s1)
$(ho_want m2s2)"
if [ "$ho_got" = "$ho_exp" ]; then
  echo "PASS: (m2) a require or a read on another thread invalidated the load that handed it over"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (m2) cold, warm, macro edited, file edited; expected:"; echo "$ho_exp"; echo "got:"; echo "$ho_got"
  show_stderr; fails=$((fails+1))
fi
rm -rf "$ho"

# --- (n) superseded runtime generations are pruned ---------------------------
# The cache namespace moves whenever the runtime does, so a dev loop that
# rebuilds jolt leaves a full generation behind per build. Plant stale
# generations with old markers and require the run to collect them, keeping the
# few most recently used (the current one always among them).
cache_n="$(mktemp -d)"
i=1
while [ "$i" -le 6 ]; do
  mkdir -p "$cache_n/stale-gen-$i/v1"
  : > "$cache_n/stale-gen-$i/.used"
  touch -t "2020010100$(printf '%02d' "$i")" "$cache_n/stale-gen-$i/.used"
  i=$((i+1))
done
n_before="$(find "$cache_n" -mindepth 1 -maxdepth 1 -type d | wc -l | tr -d ' ')"
out_n="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_n" JOLT_QUIET=1 "$jolt" -e "
  (require 'jolt.deps) (jolt.deps/add-deps {:deps {'mylib/mylib {:local/root \"$k\"}}})
  (require 'mylib.core) (println (mylib.core/answer))" 2>>"$errlog" | tail -1)"
n_after="$(find "$cache_n" -mindepth 1 -maxdepth 1 -type d | wc -l | tr -d ' ')"
n_live="$(find "$cache_n" -name '*.so' | wc -l | tr -d ' ')"
rm -rf "$cache_n"
if [ "$n_before" = "6" ] && [ "$n_after" -le 3 ] && [ "$n_live" -ge 1 ] && [ "$out_n" = "42" ]; then
  echo "PASS: (n) pruned $n_before generations to $n_after, current one live"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (n) generations $n_before -> $n_after (want <=3), live .so=$n_live, output='$out_n'"; fails=$((fails+1)); show_stderr
fi

# --- (o) an artifact holds its OWN namespace, not the ones it requires --------
# The capture teed every form compiled while a namespace loaded. A cacheable
# require redirected it (the nested aot-capture-load opens its own port), but an
# install-owned one bypasses the cache entirely and so never did — the requiring
# namespace's artifact ended up carrying a whole second copy of the stdlib
# namespace, replayed AFTER the require that already loaded it properly.
#
# That is only bloat until a sibling require layers something on top of what the
# stdlib namespace registered: the baked copy replays last and undoes it. Which is
# what jolt.time did — its 14-line ns form cached as 412 KB of eight jolt/time/*
# namespaces, and on a hit jolt.time.local's ISO-only java.time.LocalDate/parse
# landed back on top of jolt.time.fmt's pattern-aware override, so a warm cache
# silently ignored a DateTimeFormatter. Same shape here with clojure.zip:
# top requires the install-owned namespace and then the sibling that overrides it.
o="$tmp/o"; mkdir -p "$o/src/olib"
printf '{}' > "$o/deps.edn"
cat > "$o/src/olib/over.clj" <<'CLJ'
(ns olib.over (:require [clojure.zip :as z]))
(alter-var-root #'clojure.zip/root (constantly (fn [_] :overridden)))
(defn probe [] (z/root nil))
CLJ
cat > "$o/src/olib/top.clj" <<'CLJ'
(ns olib.top (:require [clojure.zip] [olib.over]))
(defn probe [] (olib.over/probe))
CLJ
cache_o="$(mktemp -d)"
run_o() {
  JOLT_DEBUG=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_o" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'olib/olib {:local/root \"$o\"}}})
    (require 'olib.top) (println (olib.top/probe))" 2>>"$errlog" | tail -1
}
o_cold="$(run_o)"
o_warm="$(run_o)"
if [ "$o_cold" = ":overridden" ] && [ "$o_warm" = ":overridden" ] \
   && grep -q 'hit olib.top' "$errlog" && ! grep -q 'recompiling' "$errlog"; then
  echo "PASS: (o) override survives a hit on olib.top"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (o) cold='$o_cold' warm='$o_warm' (expected :overridden on miss and hit)"
  fails=$((fails+1)); show_stderr
fi

# --- Phase 5: files read at compile time invalidate their reader --------------
# A macro that slurps an external file bakes that file's CONTENTS into the
# artifact, exactly the way it bakes a macro expansion. The key folded in the
# source and the required namespaces but nothing the compile read, so editing an
# embedded SQL migration (and nothing else) left every consumer serving the old
# statements out of the cache — silently, since the .clj is untouched and its
# hash still matches (jolt#576).

# (p) slurp of a path at macro-expansion time
p="$tmp/p"; mkdir -p "$p/src/proj"
printf 'v1' > "$p/mig.sql"
cat > "$p/src/proj/core.clj" <<CLJ
(ns proj.core)
(defmacro embed [] (slurp "$p/mig.sql"))
(defn run [] (embed))
CLJ
prun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'proj/proj {:local/root \"$p\"}}})
    (require 'proj.core) (println (proj.core/run))" 2>>"$errlog" | tail -1
}
p_cold="$(prun)"
printf 'v2' > "$p/mig.sql"
p_warm="$(prun)"
if [ "$p_cold" = "v1" ] && [ "$p_warm" = "v2" ]; then
  echo "PASS: (p) slurped file edit invalidated its reader (v1 -> v2)"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (p) cold='$p_cold' (want v1) after-resource-edit='$p_warm' (want v2)"; fails=$((fails+1)); show_stderr
fi

# A file a namespace (load)s is compiled into that namespace's artifact as far as
# anything the artifact expanded from it goes: a macro in the loaded file is baked
# in, so an edit there has to miss though the namespace's own source is untouched.
# (p-load): through (:load ...), a top-level (load), and a load inside a loaded file.
pl="$tmp/pl"; mkdir -p "$pl/src/proj"
cat > "$pl/src/proj/viaclause.clj" <<CLJ
(ns proj.viaclause (:load "viaclause_m"))
(defn run [] (the-macro))
CLJ
cat > "$pl/src/proj/viatop.clj" <<CLJ
(ns proj.viatop)
(load "viatop_m")
(defn run [] (the-macro))
CLJ
cat > "$pl/src/proj/vianested.clj" <<CLJ
(ns proj.vianested)
(load "vianested_outer")
(defn run [] (the-macro))
CLJ
printf "(in-ns 'proj.vianested)\n(load \"vianested_m\")\n" > "$pl/src/proj/vianested_outer.clj"
plwrite() {
  for n in viaclause viatop vianested; do
    printf "(in-ns 'proj.$n)\n(defmacro the-macro [] $1)\n" > "$pl/src/proj/${n}_m.clj"
  done
}
plrun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'proj/proj {:local/root \"$pl\"}}})
    (require 'proj.viaclause 'proj.viatop 'proj.vianested)
    (println [(proj.viaclause/run) (proj.viatop/run) (proj.vianested/run)])" 2>>"$errlog" | tail -1
}
plwrite 1
pl_cold="$(plrun)"
pl_warm="$(plrun)"
plwrite 2
pl_edit="$(plrun)"
if [ "$pl_cold" = "[1 1 1]" ] && [ "$pl_warm" = "[1 1 1]" ] && [ "$pl_edit" = "[2 2 2]" ]; then
  echo "PASS: (p-load) a macro edited in a loaded file invalidated the namespace"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (p-load) cold='$pl_cold' warm='$pl_warm' (want [1 1 1]) after-edit='$pl_edit' (want [2 2 2])"; fails=$((fails+1)); show_stderr
fi

# (q) io/resource — the classpath spelling, resolved against the source roots
q="$tmp/q"; mkdir -p "$q/src/proj" "$q/resources"
printf '{:paths ["src" "resources"]}' > "$q/deps.edn"
printf 'r1' > "$q/resources/mig.sql"
cat > "$q/src/proj/core.clj" <<'CLJ'
(ns proj.core (:require [clojure.java.io :as io]))
(defmacro embed [] (slurp (io/resource "mig.sql")))
(defn run [] (embed))
CLJ
qrun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'proj/proj {:local/root \"$q\"}}})
    (require 'proj.core) (println (proj.core/run))" 2>>"$errlog" | tail -1
}
q_cold="$(qrun)"
printf 'r2' > "$q/resources/mig.sql"
q_warm="$(qrun)"
if [ "$q_cold" = "r1" ] && [ "$q_warm" = "r2" ]; then
  echo "PASS: (q) io/resource edit invalidated its reader (r1 -> r2)"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (q) cold='$q_cold' (want r1) after-resource-edit='$q_warm' (want r2)"; fails=$((fails+1)); show_stderr
fi

# (q2) a resource that did not exist yet — adding one (a new migration) has to
# invalidate the namespace that probed for it and found nothing.
printf '(ns proj.opt (:require [clojure.java.io :as io]))\n(defmacro embed [] (if-let [u (io/resource "opt.sql")] (slurp u) "none"))\n(defn run [] (embed))\n' > "$q/src/proj/opt.clj"
q2run() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'proj/proj {:local/root \"$q\"}}})
    (require 'proj.opt) (println (proj.opt/run))" 2>>"$errlog" | tail -1
}
q2_cold="$(q2run)"
printf 'appeared' > "$q/resources/opt.sql"
q2_warm="$(q2run)"
if [ "$q2_cold" = "none" ] && [ "$q2_warm" = "appeared" ]; then
  echo "PASS: (q2) an added resource invalidated the ns that probed for it"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (q2) cold='$q2_cold' (want none) after-add='$q2_warm' (want appeared)"; fails=$((fails+1)); show_stderr
fi

# (q3) the same probe through a ClassLoader. RT/baseLoader's getResource is the
# other spelling of the same lookup, and libraries that reach the classpath
# rather than clojure.java.io use it — but it walked the roots on its own and
# announced nothing, so a compile-time probe through it was invisible to the key
# and an added resource kept serving the "not there" answer. It resolves through
# io/resource's resolver now, so it announces what that announces.
printf '(ns proj.clopt)\n(defmacro embed [] (if-let [u (.getResource (clojure.lang.RT/baseLoader) "clopt.sql")] (slurp u) "none"))\n(defn run [] (embed))\n' > "$q/src/proj/clopt.clj"
q3run() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'proj/proj {:local/root \"$q\"}}})
    (require 'proj.clopt) (println (proj.clopt/run))" 2>>"$errlog" | tail -1
}
q3_cold="$(q3run)"
printf 'appeared' > "$q/resources/clopt.sql"
q3_warm="$(q3run)"
if [ "$q3_cold" = "none" ] && [ "$q3_warm" = "appeared" ]; then
  echo "PASS: (q3) an added resource invalidated the ns that probed the loader"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (q3) cold='$q3_cold' (want none) after-add='$q3_warm' (want appeared)"; fails=$((fails+1)); show_stderr
fi

# (r) the read happens while compiling the CONSUMER (the macro lives one
# namespace away), so the resource belongs to the consumer's key, and editing it
# has to move that key even though neither .clj changed.
r="$tmp/r"; mkdir -p "$r/src/chain"
printf 'w1' > "$r/mig.sql"
cat > "$r/src/chain/mac.clj" <<CLJ
(ns chain.mac)
(defmacro embed [] (slurp "$r/mig.sql"))
CLJ
cat > "$r/src/chain/top.clj" <<'CLJ'
(ns chain.top (:require [chain.mac :as m]))
(defn run [] (m/embed))
CLJ
rrun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'chain/chain {:local/root \"$r\"}}})
    (require 'chain.top) (println (chain.top/run))" 2>>"$errlog" | tail -1
}
r_cold="$(rrun)"
printf 'w2' > "$r/mig.sql"
r_warm="$(rrun)"
if [ "$r_cold" = "w1" ] && [ "$r_warm" = "w2" ]; then
  echo "PASS: (r) cross-namespace macro read invalidated the consumer (w1 -> w2)"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (r) cold='$r_cold' (want w1) after-resource-edit='$r_warm' (want w2)"; fails=$((fails+1)); show_stderr
fi

# (s) a resource baked into a REQUIRED namespace's own artifact propagates
# through the chain the way an edit to that namespace's source does: deep.low
# expands the slurp into its OWN .so, and deep.top's key has to fold that in.
s="$tmp/s"; mkdir -p "$s/src/deep"
printf 'd1' > "$s/mig.sql"
cat > "$s/src/deep/low.clj" <<CLJ
(ns deep.low)
(defmacro mig [] (slurp "$s/mig.sql"))
(def payload (mig))
CLJ
cat > "$s/src/deep/top.clj" <<'CLJ'
(ns deep.top (:require [deep.low :as l]))
(defn run [] l/payload)
CLJ
srun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'deep/deep {:local/root \"$s\"}}})
    (require 'deep.top) (println (deep.top/run))" 2>>"$errlog" | tail -1
}
s_cold="$(srun)"
printf 'd2' > "$s/mig.sql"
s_warm="$(srun)"
if [ "$s_cold" = "d1" ] && [ "$s_warm" = "d2" ]; then
  echo "PASS: (s) a required ns's resource edit reached the chain (d1 -> d2)"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (s) cold='$s_cold' (want d1) after-resource-edit='$s_warm' (want d2)"; fails=$((fails+1)); show_stderr
fi

# (t) a namespace that reads nothing writes no resource sidecar — the record is
# per-namespace, not a global list every artifact then keys on.
t_res="$(find "$cache" -name 'mylib.core-*.res' 2>/dev/null | wc -l | tr -d ' ')"
p_res="$(find "$cache" -name 'proj.core-*.res' 2>/dev/null | wc -l | tr -d ' ')"
if [ "$t_res" = "0" ] && [ "$p_res" -ge 1 ]; then
  echo "PASS: (t) resource sidecars are per-namespace ($p_res for readers, 0 for mylib.core)"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (t) mylib.core sidecars=$t_res (want 0), proj.core sidecars=$p_res (want >=1)"; fails=$((fails+1)); show_stderr
fi

# --- (u) a fasl cut at a form boundary is detected, not served ----------------
# A valid prefix of a fasl can execute without raising. Recovery must
# detect the truncation before even the first initializer runs.
# After the 12-byte cache header, each compile-to-port chunk starts with
# a fasl header. Drop the last chunk, leaving a valid prefix.
cut_marker() {
  perl -e '
    open my $file, "+<:raw", $ARGV[0] or die "$ARGV[0]: $!";
    local $/;
    my $data = <$file>;
    die "missing cache header\n" unless $data =~ /^JOLT/;
    my $end = rindex($data, substr($data, 12, 12));
    die "missing final fasl chunk\n" unless $end > 12;
    truncate $file, $end or die "truncate: $!";
  ' "$1"
}
u="$tmp/u"; mkdir -p "$u/src/ulib"
printf '(ns ulib.core)\n(println :ulib-init)\n(defn answer [] 42)\n' > "$u/src/ulib/core.clj"
cache_u="$(mktemp -d)"
urun() {
  JOLT_DEBUG="${UDEBUG:-}" JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_u" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'ulib/ulib {:local/root \"$u\"}}})
    (require 'ulib.core) (println (ulib.core/answer))" 2>&1
}
urun >/dev/null 2>&1                                     # cold: populate
u_so="$(find "$cache_u" -name 'ulib.core-*.so' | head -1)"
u_warm="$(UDEBUG=1 urun)"
cut_marker "$u_so"
u_cut="$(UDEBUG=1 urun)"                                 # partial artifact planted
u_heal="$(UDEBUG=1 urun)"                                # must be a clean hit again
if echo "$u_warm" | grep -q '^42$' && echo "$u_warm" | grep -q 'hit ulib.core' \
   && ! echo "$u_warm" | grep -q 'incomplete cache' \
   && [ "$(echo "$u_cut" | grep -c '^:ulib-init$')" = 1 ] \
   && echo "$u_cut" | grep -q '^42$' && echo "$u_cut" | grep -q 'incomplete cache for ulib.core' \
   && echo "$u_heal" | grep -q '^42$' && echo "$u_heal" | grep -q 'hit ulib.core' \
   && ! echo "$u_heal" | grep -q 'incomplete cache'; then
  echo "PASS: (u) truncated fasl healed before any initializer ran twice"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (u) warm-hit=$(echo "$u_warm" | grep -c 'hit ulib.core') cut-detected=$(echo "$u_cut" | grep -c 'incomplete cache') cut-out=$(echo "$u_cut" | tail -1) heal-hit=$(echo "$u_heal" | grep -c 'hit ulib.core')"; fails=$((fails+1)); show_stderr
fi
rm -rf "$cache_u"

# --- (v) a namespace that sets a compiler flag still hits its cache -----------
# (set! *warn-on-reflection* true) at a namespace's top level is the standard
# idiom in ported Clojure libraries. A source load binds that var to a
# thread-local slot for the duration of the file; loading the cached .so has to
# bind it too, or the set! hits the root, raises, and the loader reads the raise
# as a broken artifact — deleting and recompiling the SAME .so on every run, so
# the cache never once takes.
v="$tmp/v"; mkdir -p "$v/src/vlib"
cat > "$v/src/vlib/core.clj" <<'CLJ'
(ns vlib.core)
(set! *warn-on-reflection* true)
(defn answer [] 42)
CLJ
# ...and the frame has to be the NAMESPACE's own. Every entry point binds these
# vars now, so a .so whose set! writes the CALLER's binding loads and hits fine
# — it just escapes into the requiring code. :leak is what fails if the loader
# stops establishing a frame per compiled load.
# Top-level forms on purpose: -e compiles form by form, so vlib.core/answer
# resolves only because the require evaluated in an earlier form. The || true
# matters under set -e — a raising jolt otherwise kills the whole script before
# the FAIL branch can say which case died.
vrun() {
  JOLT_DEBUG=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_v" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'vlib/vlib {:local/root \"$v\"}}})
    (def b0 *warn-on-reflection*)
    (require 'vlib.core)
    (println :leak (not= b0 *warn-on-reflection*))
    (println (vlib.core/answer))" 2>&1
}
cache_v="$(mktemp -d)"
v_cold="$(vrun || true)"
v_warm="$(vrun || true)"
if echo "$v_cold" | grep -q '^42$' \
   && echo "$v_warm" | grep -q '^42$' \
   && echo "$v_warm" | grep -q 'hit vlib.core' \
   && ! echo "$v_warm" | grep -q 'corrupt cache for vlib.core' \
   && echo "$v_cold" | grep -q ':leak false' \
   && echo "$v_warm" | grep -q ':leak false'; then
  echo "PASS: (v) compiler-flag set! namespace hits its cache, set! stays in its own load"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (v) warm run: hit=$(echo "$v_warm" | grep -c 'hit vlib.core') corrupt=$(echo "$v_warm" | grep -c 'corrupt cache for vlib.core') out=$(echo "$v_warm" | grep -c '^42$') cold-leak=$(echo "$v_cold" | grep -c ':leak false') warm-leak=$(echo "$v_warm" | grep -c ':leak false')"; fails=$((fails+1)); show_stderr
fi
rm -rf "$cache_v"

# The requiring file's compiler flags determine the generated code. A hit
# must respect each inherited setting, even after a different one was cached.
mkdir -p "$v/flags"
cat > "$v/src/vlib/flags.clj" <<'CLJ'
(ns vlib.flags)
(println :initializing)
(when (= "throw" (first *command-line-args*))
  (throw (ex-info "init failed" {})))
(when (= "bounds" (first *command-line-args*)) (subs "a" 11))
(defn checked [] (try (assert false) :disabled (catch Throwable _ :enabled)))
(defn add [x] (+ x 1))
CLJ
cat > "$v/check.clj" <<'CLJ'
(set! *assert* (not= "off" (first *command-line-args*)))
(set! *unchecked-math* (= "wrap" (first *command-line-args*)))
(require 'vlib.flags)
(println (vlib.flags/checked) (vlib.flags/add Long/MAX_VALUE))
CLJ
flags_run() {
  JOLT_DEBUG=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$v/flags" JOLT_QUIET=1 \
    "$jolt" -Sdeps "{:paths [\"$v/src\"]}" run "$v/check.clj" "$1" 2>&1
}
off="$(flags_run off)"
wrap="$(flags_run wrap)"
normal="$(flags_run normal)"
again="$(flags_run off)"
if echo "$off" | grep -q '^:disabled 9223372036854775808N$' \
   && echo "$wrap" | grep -q '^:enabled -9223372036854775808$' \
   && echo "$normal" | grep -q '^:enabled 9223372036854775808N$' \
   && echo "$again" | grep -q 'hit vlib.flags' \
   && echo "$again" | grep -q '^:disabled 9223372036854775808N$'; then
  echo "PASS: (v2) inherited assertion and arithmetic settings select distinct artifacts"
  pass=$((pass+1))
else
  echo "FAIL: (v2) off=$off wrap=$wrap normal=$normal again=$again"
  fails=$((fails+1))
fi

# A program failure on a hit must leave the artifact intact. Retrying the
# source would run every earlier effect twice.
status=0
failure="$(flags_run throw)" || status=$?
native_status=0
native_failure="$(flags_run bounds)" || native_status=$?
after="$(flags_run normal)"
if [ "$status" -ne 0 ] && echo "$failure" | grep -q 'hit vlib.flags' \
   && echo "$failure" | grep -q 'init failed' \
   && echo "$failure" | grep -q 'flags.clj:3:1' \
   && [ "$(echo "$failure" | grep -c '^:initializing$')" = 1 ] \
   && [ "$native_status" -ne 0 ] && echo "$native_failure" | grep -q 'StringIndexOutOfBoundsException' \
   && [ "$(echo "$native_failure" | grep -c '^:initializing$')" = 1 ] \
   && echo "$after" | grep -q 'hit vlib.flags'; then
  echo "PASS: (v3) a throwing initializer runs once and preserves the cache"
  pass=$((pass+1))
else
  echo "FAIL: (v3) status=$status failure=$failure native=$native_failure after=$after"
  fails=$((fails+1))
fi

# A require under new bindings still has to notice transitive macro edits.
# The outer consumer exercises propagation through an ordinary require.
cat > "$v/src/vlib/middle.clj" <<'CLJ'
(ns vlib.middle (:require [vlib.deep :as d]))
(defmacro result [] (d/number))
CLJ
cat > "$v/src/vlib/outer.clj" <<'CLJ'
(ns vlib.outer)
(set! *assert* false)
(require '[vlib.middle :as m])
(defmacro result [] (m/result))
CLJ
cat > "$v/src/vlib/app.clj" <<'CLJ'
(ns vlib.app (:require [vlib.outer :as o]))
(defn -main [] (println (o/result)))
CLJ
flags_graph() {
  echo "(ns vlib.deep) (defmacro number [] $1)" > "$v/src/vlib/deep.clj"
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$v/flags" JOLT_QUIET=1 \
    "$jolt" -Sdeps "{:paths [\"$v/src\"]}" run -m vlib.app 2>>"$errlog"
}
first_graph="$(flags_graph 1)"
edited_graph="$(flags_graph 2)"
if [ "$first_graph" = 1 ] && [ "$edited_graph" = 2 ]; then
  echo "PASS: (v4) transitive edits cross compiler bindings"
  pass=$((pass+1))
else
  echo "FAIL: (v4) expected 1 then 2, got $first_graph then $edited_graph"
  fails=$((fails+1)); show_stderr
fi

# (w) A live VALUE a macro put in its expansion has to survive the fasl. jolt
# rebuilds one as CODE rather than stashing it in a process-local table
# (jolt-l7tq), and a table would be invisible here — the cold run would work and
# the warm one would load a .so referring to an index nothing filled. So this
# asserts the WARM run, off the fasl, still answers: a named fn read back
# through its var, and an anonymous literal rebuilt from its source form and its
# captured value.
elib="$(mktemp -d)"; mkdir -p "$elib/src/elib"
printf '{:paths ["src"]}\n' > "$elib/deps.edn"
cat > "$elib/src/elib/core.clj" <<'CLJ'
(ns elib.core)
(defmacro named-fn [] (deref #'clojure.core/memfn))
(defn mk-adder [n] (fn [x] (+ x n)))
(defmacro anon-fn [] (mk-adder 7))
(def a (named-fn))
(def b (anon-fn))
CLJ
erun() {
  JOLT_DEBUG=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_e" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'elib/elib {:local/root \"$elib\"}}})
    (require 'elib.core)
    (println :embedded (fn? elib.core/a) (elib.core/b 35))" 2>&1
}
cache_e="$(mktemp -d)"
e_cold="$(erun || true)"
e_warm="$(erun || true)"
if echo "$e_cold" | grep -q ':embedded true 42' \
   && echo "$e_warm" | grep -q ':embedded true 42' \
   && echo "$e_warm" | grep -q 'hit elib.core'; then
  echo "PASS: (w) an embedded live value round-trips through the fasl"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (w) cold=$(echo "$e_cold" | grep -c ':embedded true 42') warm=$(echo "$e_warm" | grep -c ':embedded true 42') hit=$(echo "$e_warm" | grep -c 'hit elib.core')"
  echo "$e_warm" | tail -4 | sed 's/^/    /'
  fails=$((fails+1)); show_stderr
fi
rm -rf "$cache_e" "$elib"

# --- Phase 6: compile-time-relevance narrowing (JOLT_AOT_NARROW) --------------
# With direct-linking and whole-program inference off (plain `jolt run`), a
# dependency that defines no macros/records/protocols/forwarded vars cannot
# change a consumer's emitted code, so its edit must NOT recompile the consumer
# — while the consumer still reads the new value through the dep's var. A dep
# that GAINS a macro is the case the assumption has to catch: the consumer's
# cached artifact was compiled against an inert dep, so the hit is discarded and
# recompiled after the dep loads (loader.ss aot-check-assumed!).
xlib="$(mktemp -d)"; mkdir -p "$xlib/src/xlib" "$xlib/src/xapp"
printf '{:paths ["src"]}\n' > "$xlib/deps.edn"
printf '(ns xlib.core)\n(defn v [] 1)\n' > "$xlib/src/xlib/core.clj"
printf '(ns xapp.core (:require [xlib.core]))\n(defn run [] (xlib.core/v))\n' > "$xlib/src/xapp/core.clj"
cache_x="$(mktemp -d)"
xrun() {
  JOLT_AOT_NARROW=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_x" JOLT_QUIET=1 JOLT_DEBUG=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'xapp/xapp {:local/root \"$xlib\"}}})
    (require 'xapp.core) (println (xapp.core/run))" 2>&1
}
x_cold="$(xrun || true)"
x_warm="$(xrun || true)"
printf '(ns xlib.core)\n(defn v [] 2)\n' > "$xlib/src/xlib/core.clj"
x_edit="$(xrun || true)"
if echo "$x_cold" | grep -q '^1$' && echo "$x_warm" | grep -q '^1$' \
   && echo "$x_edit" | grep -q '^2$' \
   && echo "$x_edit" | grep -q 'hit xapp.core' \
   && echo "$x_edit" | grep -q 'miss xlib.core'; then
  echo "PASS: (x) inert dep edit recompiles only the dep, consumer hits and sees v2"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (x) cold=$(echo "$x_cold" | tail -1) warm=$(echo "$x_warm" | tail -1) edit=$(echo "$x_edit" | tail -1) hit-consumer=$(echo "$x_edit" | grep -c 'hit xapp.core') miss-dep=$(echo "$x_edit" | grep -c 'miss xlib.core')"
  fails=$((fails+1)); show_stderr
fi
# the dep gains a macro: the consumer's stored assumption (inert) no longer
# holds, and the hit must be turned into a recompile rather than served
printf '(ns xlib.core)\n(defn v [] 2)\n(defmacro m [] :x)\n' > "$xlib/src/xlib/core.clj"
x_gain="$(xrun || true)"
if echo "$x_gain" | grep -q '^2$' \
   && echo "$x_gain" | grep -q 'stale-assumption cache for xapp.core, recompiling'; then
  echo "PASS: (y) a dep that gained a macro invalidated the assumed-inert consumer"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (y) after-gain=$(echo "$x_gain" | tail -1) stale=$(echo "$x_gain" | grep -c 'stale-assumption cache for xapp.core')"
  fails=$((fails+1)); show_stderr
fi
rm -rf "$cache_x" "$xlib"

# An inert dep still decides WHICH vars a consumer's compile can see: a var it
# drops makes a qualified reference a compile error, and under :refer :all a
# var it gains shadows a bare clojure.core symbol. Both must reach the consumer
# — its cached artifact is compiled against the old var set — so an inert dep
# is folded by its var names rather than as a constant.
slib="$(mktemp -d)"; mkdir -p "$slib/src/slib" "$slib/src/sapp"
printf '{:paths ["src"]}\n' > "$slib/deps.edn"
printf '(ns slib.core)\n(defn v [] 1)\n(defn w [] 2)\n' > "$slib/src/slib/core.clj"
printf '(ns sapp.core (:require [slib.core :refer :all]))\n(defn run [] [(inc 1) (slib.core/w)])\n' > "$slib/src/sapp/core.clj"
cache_s="$(mktemp -d)"
srun() {
  JOLT_AOT_NARROW=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_s" JOLT_QUIET=1 JOLT_DEBUG=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'sapp/sapp {:local/root \"$slib\"}}})
    (println (try (require 'sapp.core) (pr-str ((resolve 'sapp.core/run)))
                  (catch Throwable t (str \"threw \" (ex-message t)))))" 2>&1
}
s_cold="$(srun || true)"; s_warm="$(srun || true)"
printf '(ns slib.core)\n(defn v [] 1)\n(defn w [] 2)\n(defn inc [x] :shadowed)\n' > "$slib/src/slib/core.clj"
s_gain="$(srun || true)"
printf '(ns slib.core)\n(defn v [] 1)\n(defn inc [x] :shadowed)\n' > "$slib/src/slib/core.clj"
s_drop="$(srun || true)"
if echo "$s_warm" | grep -q '^\[2 2\]$' \
   && echo "$s_gain" | grep -q '^\[:shadowed 2\]$' \
   && echo "$s_drop" | grep -q '^threw .*slib.core/w'; then
  echo "PASS: (x2) a var an inert dep gains or drops reaches its consumer"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (x2) warm=$(echo "$s_warm" | tail -1) gain=$(echo "$s_gain" | tail -1) drop=$(echo "$s_drop" | tail -1)"
  fails=$((fails+1)); show_stderr
fi
rm -rf "$cache_s" "$slib"

# --- (aa) a warm run reads and hashes each source once (#1161) ---------------
# A dependency's own key is computed while its consumer folds the dep digest, and
# again when the dependency itself loads. The second has to come from the first:
# for a jar root every read is an inflate + CRC + hash of the whole entry. The
# "hash" aot-info line fires once per source actually read for a key.
aa="$tmp/aa"; mkdir -p "$aa/src/exp"
printf '(ns exp.dep)\n(defn v [] 5)\n' > "$aa/src/exp/dep.clj"
printf '(ns exp.top (:require [exp.dep :as d]))\n(defn answer [] (d/v))\n' > "$aa/src/exp/top.clj"
JOLT_PWD="$aa" JOLT_QUIET=1 "$jolt" run "$root/tools/mkjar.clj" "$aa/exp.jar" \
  "exp/dep.clj=$aa/src/exp/dep.clj" "exp/top.clj=$aa/src/exp/top.clj" >/dev/null 2>&1 || true
cache_aa="$(mktemp -d)"
aarun() {
  JOLT_DEBUG=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_aa" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'exp/exp {:local/root \"$1\"}}})
    (require 'exp.top) (println (exp.top/answer))" 2>&1
}
for aaroot in "$aa" "$aa/exp.jar"; do
  rm -rf "$cache_aa"; mkdir -p "$cache_aa"
  aarun "$aaroot" >/dev/null
  aa_warm="$(aarun "$aaroot")"
  aa_dep="$(echo "$aa_warm" | grep -c 'hash exp.dep$' || true)"
  aa_top="$(echo "$aa_warm" | grep -c 'hash exp.top$' || true)"
  if echo "$aa_warm" | grep -q '^5$' && echo "$aa_warm" | grep -q 'hit exp.dep' \
     && [ "$aa_dep" -eq 1 ] && [ "$aa_top" -eq 1 ]; then
    echo "PASS: (aa) warm run from $(basename "$aaroot") hashes each source once"; pass=$((pass+1)); : > "$errlog"
  else
    echo "FAIL: (aa) warm run from $(basename "$aaroot"): out=$(echo "$aa_warm" | tail -1) dep hashed $aa_dep, top hashed $aa_top (want 1 each)"
    fails=$((fails+1)); show_stderr
  fi
done
# ...and a require reads a jar's entries through one open reader, not one per
# entry: the outermost load opens it on first read and closes it on the way out.
rm -rf "$cache_aa"; mkdir -p "$cache_aa"
aarun "$aa/exp.jar" >/dev/null
aa_opens="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_aa" JOLT_QUIET=1 "$jolt" -e "
  (require 'jolt.deps) (jolt.deps/add-deps {:deps {'exp/exp {:local/root \"$aa/exp.jar\"}}})
  (let [before (jolt.host/scheme-eval-string \"zipdir-reader-opens\")]
    (require 'exp.top)
    (println (- (jolt.host/scheme-eval-string \"zipdir-reader-opens\") before)
             (jolt.host/scheme-eval-string \"(zipdir-read-scope)\")))" 2>&1 | tail -1)"
if [ "$aa_opens" = "1 false" ]; then
  echo "PASS: (aa2) a warm require from a jar opens it once and closes it"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (aa2) jar reader opens / scope after the require: '$aa_opens' (want '1 false')"; fails=$((fails+1)); show_stderr
fi
# ...and the scope is the loading thread's alone. A Chez thread starts with its
# creator's thread-parameter values, so a thread forked by a namespace's top level
# used to hold the require's reader table: it read through it unlocked from a
# second thread, and after the require closed it, reopened readers nothing closed.
printf '(ns exp.fork)\n(def seen (promise))\n(doto (Thread. (fn [] (deliver seen (boolean (jolt.host/scheme-eval-string "(zipdir-read-scope)")))))\n  (.start) (.join))\n' > "$aa/fork.clj"
JOLT_PWD="$aa" JOLT_QUIET=1 "$jolt" run "$root/tools/mkjar.clj" "$aa/fork.jar" "exp/fork.clj=$aa/fork.clj" >/dev/null 2>&1 || true
aa_fork="$(JOLT_QUIET=1 "$jolt" -e "
  (require 'jolt.deps) (jolt.deps/add-deps {:deps {'exp/fork {:local/root \"$aa/fork.jar\"}}})
  (require 'exp.fork) (println @exp.fork/seen)" 2>&1 | tail -1)"
if [ "$aa_fork" = "false" ]; then
  echo "PASS: (aa3) a thread forked inside a jar require has no reader scope of its own"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (aa3) forked thread's reader scope inside a jar require: '$aa_fork' (want 'false')"; fails=$((fails+1)); show_stderr
fi
rm -rf "$cache_aa"

# --- (ad) a Maven release jar is keyed by stat, not by reading it ------------
# A release artifact in the local Maven repository never changes in place, so
# its entries' keys are kept per (jar, mtime) and a warm run reads no source at
# all. A SNAPSHOT is republished under the same path and keeps full hashing, and
# a jar rewritten in place (a repaired download) has a new mtime and is re-read.
ad_m2="$tmp/ad-m2"
for v in 1.0.0 1.1.0-SNAPSHOT; do
  mkdir -p "$ad_m2/exp/exp/$v"
  cp "$aa/exp.jar" "$ad_m2/exp/exp/$v/exp-$v.jar"
  printf '<project><modelVersion>4.0.0</modelVersion><groupId>exp</groupId><artifactId>exp</artifactId><version>%s</version></project>\n' "$v" \
    > "$ad_m2/exp/exp/$v/exp-$v.pom"
done
cache_ad="$(mktemp -d)"
adrun() {
  JOLT_MAVEN_REPOSITORY="$ad_m2" JOLT_DEBUG=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_ad" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'exp/exp {:mvn/version \"$1\"}}})
    (require 'exp.top) (println (exp.top/answer))" 2>&1
}
adrun 1.0.0 >/dev/null
ad_rel="$(adrun 1.0.0)"
adrun 1.1.0-SNAPSHOT >/dev/null
ad_snap="$(adrun 1.1.0-SNAPSHOT)"
if echo "$ad_rel" | grep -q '^5$' && echo "$ad_rel" | grep -q 'hit exp.dep' \
   && [ "$(echo "$ad_rel" | grep -c 'hash exp' || true)" -eq 0 ] \
   && echo "$ad_snap" | grep -q '^5$' \
   && [ "$(echo "$ad_snap" | grep -c 'hash exp' || true)" -eq 2 ]; then
  echo "PASS: (ad) a release jar warm-starts on stat alone; a SNAPSHOT still hashes"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (ad) release: out=$(echo "$ad_rel" | tail -1) hashed=$(echo "$ad_rel" | grep -c 'hash exp' || true) (want 0); snapshot: out=$(echo "$ad_snap" | tail -1) hashed=$(echo "$ad_snap" | grep -c 'hash exp' || true) (want 2)"
  fails=$((fails+1)); show_stderr
fi
# the release jar rewritten in place with new content: a new mtime, a new read
sleep 1
printf '(ns exp.dep)\n(defn v [] 6)\n' > "$aa/dep6.clj"
JOLT_PWD="$aa" JOLT_QUIET=1 "$jolt" run "$root/tools/mkjar.clj" "$ad_m2/exp/exp/1.0.0/exp-1.0.0.jar" \
  "exp/dep.clj=$aa/dep6.clj" "exp/top.clj=$aa/src/exp/top.clj" >/dev/null 2>&1 || true
ad_new="$(adrun 1.0.0)"
if echo "$ad_new" | grep -q '^6$'; then
  echo "PASS: (ad2) a release jar rewritten in place is read again"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (ad2) after rewriting the release jar: out=$(echo "$ad_new" | tail -1) (want 6)"; fails=$((fails+1)); show_stderr
fi
rm -rf "$cache_ad" "$ad_m2"

# --- (ab) a reload in the same process still sees an edit --------------------
# The key a load reuses from the dep walk is only good for the source it was read
# from: dropping the namespace from *loaded-libs* and requiring it again after an
# equal-length edit has to read the new source, not serve the old artifact.
ab="$tmp/ab"; mkdir -p "$ab/src/rl"
printf '(ns rl.core)\n(defn v [] 11)\n' > "$ab/src/rl/core.clj"
cache_ab="$(mktemp -d)"
ab_out="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_ab" JOLT_QUIET=1 "$jolt" -e "
  (require 'jolt.deps) (jolt.deps/add-deps {:deps {'rl/rl {:local/root \"$ab\"}}})
  (require 'rl.core) (println (rl.core/v))
  (spit \"$ab/src/rl/core.clj\" \"(ns rl.core)\\n(defn v [] 22)\\n\")
  (dosync (alter @#'clojure.core/*loaded-libs* disj 'rl.core))
  (require 'rl.core) (println (rl.core/v))" 2>&1 | tail -2 | tr '\n' ' ')"
if [ "$ab_out" = "11 22 " ]; then
  echo "PASS: (ab) an in-process reload after an edit loads the edit"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (ab) got '$ab_out' (want '11 22 ')"; fails=$((fails+1)); show_stderr
fi
rm -rf "$cache_ab"

# --- (ac) a library with data readers is cached in one run -------------------
# Every key folds the digest of each data reader's namespace. Computed before
# that namespace had compiled and written its sidecars, it keyed every artifact
# of the first run on a value no later run reproduces, so the whole project
# missed a second time (and the reader namespace a third). Only a reader
# namespace with requires of its own moves: a leaf's digest has no sidecar.
ac="$tmp/ac"; mkdir -p "$ac/src/rd"
printf '{rd/tag rd.readers/read-tag}\n' > "$ac/src/data_readers.clj"
printf '(ns rd.util)\n(defn label [x] (str "tagged:" x))\n' > "$ac/src/rd/util.clj"
printf '(ns rd.readers (:require [rd.util :as u]))\n(defn read-tag [x] (u/label x))\n' > "$ac/src/rd/readers.clj"
printf '(ns rd.plain)\n(defn v [] 7)\n' > "$ac/src/rd/plain.clj"
cache_ac="$(mktemp -d)"
acrun() {
  JOLT_DEBUG=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_ac" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'rd/rd {:local/root \"$ac\"}}})
    (require 'rd.plain) (println (rd.plain/v))" 2>&1
}
# That includes a namespace the reader namespace itself requires: it compiles
# while the reader namespace's own compile is open above it, before that
# namespace's sidecars exist, so its artifact is keyed once they do.
acrun >/dev/null
ac_warm="$(acrun)"
if echo "$ac_warm" | grep -q '^7$' && echo "$ac_warm" | grep -q 'hit rd.plain' \
   && echo "$ac_warm" | grep -q 'hit rd.readers' && echo "$ac_warm" | grep -qE '(hit|defer-lazy) rd\.util' \
   && ! echo "$ac_warm" | grep -q 'miss '; then
  echo "PASS: (ac) a project with data readers hits on its second run"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (ac) second run: $(echo "$ac_warm" | grep -E 'hit |miss ' | tr '\n' ' ')"
  fails=$((fails+1)); show_stderr
fi
rm -rf "$cache_ac"
# ...and two reader namespaces, one requiring the other. The data_readers scan
# loads one before the other exists in the cache, so what it compiled folded a
# digest the next run could not reproduce and missed again. Both name orders,
# since the scan's order follows the table.
for ac2_order in a z; do
  if [ "$ac2_order" = a ]; then ac2_o=ra; ac2_i=rz; else ac2_o=rz; ac2_i=ra; fi
  ac2="$tmp/ac2-$ac2_order"; mkdir -p "$ac2/src/rn"
  printf '{rn/o rn.%s/read-o rn/i rn.%s/read-i}\n' "$ac2_o" "$ac2_i" > "$ac2/src/data_readers.clj"
  printf '(ns rn.leaf)\n(defn label [x] (str "tagged:" x))\n' > "$ac2/src/rn/leaf.clj"
  printf '(ns rn.%s (:require [rn.leaf :as l]))\n(defn read-i [x] (l/label x))\n' "$ac2_i" > "$ac2/src/rn/$ac2_i.clj"
  printf '(ns rn.%s (:require [rn.%s :as i]))\n(defn read-o [x] (i/read-i x))\n' "$ac2_o" "$ac2_i" > "$ac2/src/rn/$ac2_o.clj"
  printf '(ns rn.plain)\n(defn v [] 7)\n' > "$ac2/src/rn/plain.clj"
  cache_ac2="$(mktemp -d)"
  ac2run() {
    JOLT_DEBUG=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_ac2" JOLT_QUIET=1 "$jolt" -e "
      (require 'jolt.deps) (jolt.deps/add-deps {:deps {'rn/rn {:local/root \"$ac2\"}}})
      (require 'rn.plain) (println (rn.plain/v))" 2>&1
  }
  ac2run >/dev/null
  ac2_warm="$(ac2run)"
  if echo "$ac2_warm" | grep -q '^7$' \
     && [ "$(echo "$ac2_warm" | grep -oE '(hit|defer-lazy) rn\.[^ ]+' | awk '{print $2}' | sort -u | wc -l | tr -d ' ')" -eq 4 ] \
     && ! echo "$ac2_warm" | grep -q 'miss '; then
    echo "PASS: (ac2) nested reader namespaces ($ac2_order) hit on the second run"; pass=$((pass+1)); : > "$errlog"
  else
    echo "FAIL: (ac2) nested reader namespaces ($ac2_order), second run: $(echo "$ac2_warm" | grep -E 'hit |miss ' | tr '\n' ' ')"
    fails=$((fails+1)); show_stderr
  fi
  rm -rf "$cache_ac2"
done

# --- (ae) a recovery recompile does not see the failed load's later defs ------
# recover! recompiles in the process the damaged artifact already ran in. That
# load defined the namespace's vars, so a (defn get ...) BELOW a (get m k) was
# visible when the recompile analyzed the earlier form: f bound to the ns's own
# get, and the poisoned artifact was published for every later run (#1219). A
# fresh process resolves that get to clojure.core. Damaged two ways: a truncated
# .so (the load raises or stops short) and one missing its completion marker.
ae="$tmp/ae"; mkdir -p "$ae/src"
printf '(ns shadow-ns)\n\n(defn f []\n  (get {:a 1} :a))\n\n(defn get\n  [url opts]\n  [:shadow url opts])\n' > "$ae/src/shadow_ns.clj"
for ae_mode in truncate unmark; do
  cache_ae="$(mktemp -d)"
  aerun() {
    JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache_ae" JOLT_QUIET=1 "$jolt" -e "
      (require 'jolt.deps) (jolt.deps/add-deps {:deps {'ae/ae {:local/root \"$ae\"}}})
      (require 'shadow-ns) (println (shadow-ns/f))" 2>>"$errlog" | tail -1
  }
  ae_cold="$(aerun)"
  ae_so="$(find "$cache_ae" -name 'shadow-ns-*.so' | head -1)"
  ae_damaged=0
  if [ "$ae_mode" = truncate ] && [ -n "$ae_so" ]; then
    ae_size="$(wc -c < "$ae_so" | tr -d ' ')"
    head -c $((ae_size - 16)) "$ae_so" > "$ae_so.t" && mv "$ae_so.t" "$ae_so" && ae_damaged=1
  elif [ "$ae_mode" = unmark ] && [ -n "$ae_so" ]; then
    cut_marker "$ae_so" && ae_damaged=1
  fi
  ae_recover="$(aerun)"
  ae_next="$(aerun)"
  if [ "$ae_damaged" = 0 ]; then
    echo "SKIP: (ae) $ae_mode: no artifact to damage"
  elif [ "$ae_cold" = "1" ] && [ "$ae_recover" = "1" ] && [ "$ae_next" = "1" ]; then
    echo "PASS: (ae) $ae_mode: recovery recompile resolves get to clojure.core, cache not poisoned"; pass=$((pass+1)); : > "$errlog"
  else
    echo "FAIL: (ae) $ae_mode: cold='$ae_cold' recover='$ae_recover' next='$ae_next' (expected 1 each)"; fails=$((fails+1)); show_stderr
  fi
  rm -rf "$cache_ae"
done

# --- Phase 8: a cache the process cannot write --------------------------------
# The cache is an optimisation, so a cache directory the process may not create
# or write (a sandbox that denies ~/.jolt, a read-only mount) must cost the cache
# and nothing else. A root that could not be created killed the process at its
# first require ("mkdir: cannot create ..."), and so did a read-only generation
# missing its v1 directory, on the first miss. Built binary, like (k): that is
# what runs under a sandbox.
ro_bin="target/release/jolt"
if [ ! -x "$ro_bin" ]; then
  echo "SKIP: (af)/(ag) need $ro_bin (make testbin)"
else
  ro="$(mktemp -d)"; mkdir -p "$ro/proj/src/mylib" "$ro/locked" "$ro/cache"
  printf '(ns mylib.core)\n(defn answer [] 42)\n' > "$ro/proj/src/mylib/core.clj"
  roprog="(require 'jolt.deps) (jolt.deps/add-deps {:deps {'mylib/mylib {:local/root \"$ro/proj\"}}}) (require 'mylib.core) (println (mylib.core/answer))"
  rorun() {  # $1: cache dir. Prints the program's last line and its exit status.
    rc=0
    o="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$1" JOLT_QUIET=1 JOLT_DEBUG=1 \
      "$ro_bin" -e "$roprog" 2>"$ro/err")" || rc=$?
    echo "$(echo "$o" | tail -1) $rc"
  }
  chmod 555 "$ro/locked"
  if [ -w "$ro/locked" ]; then
    echo "SKIP: (af)/(ag) chmod does not restrict this user (root?)"
  else
    # (af) the root cannot be created: the program runs with the cache off
    af="$(rorun "$ro/locked/aot-cache")"
    if [ "$af" = "42 0" ] && [ ! -e "$ro/locked/aot-cache" ] \
       && grep -q 'cache off' "$ro/err"; then
      echo "PASS: (af) uncreatable cache root: output=42, cache off"; pass=$((pass+1)); : > "$errlog"
    else
      echo "FAIL: (af) uncreatable cache root: got '$af' (expected '42 0'); stderr:"
      sed 's/^/  /' "$ro/err" | head -8; fails=$((fails+1)); show_stderr
    fi
    # (ag) a populated cache made read-only: a hit is still served, a miss
    # (edited source) still runs, and so does a generation with no v1 at all
    ag_cold="$(rorun "$ro/cache")"
    chmod -R a-w "$ro/cache"
    ag_hit="$(rorun "$ro/cache")"
    if grep -q 'hit mylib.core' "$ro/err"; then ag_hit_seen=1; else ag_hit_seen=0; fi
    printf '(ns mylib.core)\n(defn answer [] 43)\n' > "$ro/proj/src/mylib/core.clj"
    ag_miss="$(rorun "$ro/cache")"
    chmod -R u+w "$ro/cache"
    for g in "$ro/cache"/*/; do rm -rf "${g}v1"; done
    chmod -R a-w "$ro/cache"
    ag_nov1="$(rorun "$ro/cache")"
    if [ "$ag_cold" = "42 0" ] && [ "$ag_hit" = "42 0" ] && [ "$ag_hit_seen" = 1 ] \
       && [ "$ag_miss" = "43 0" ] && [ "$ag_nov1" = "43 0" ]; then
      echo "PASS: (ag) read-only cache: hit served, a miss and an empty generation still run"; pass=$((pass+1)); : > "$errlog"
    else
      echo "FAIL: (ag) read-only cache: cold='$ag_cold' hit='$ag_hit' (seen=$ag_hit_seen) miss='$ag_miss' no-v1='$ag_nov1' (expected 42/42/43/43, status 0); last stderr:"
      sed 's/^/  /' "$ro/err" | head -8; fails=$((fails+1)); show_stderr
    fi
  fi
  chmod -R u+w "$ro"
  rm -rf "$ro"
fi

# --- (ah) a def replacing a clojure.core refer warns on a hit too ------------
# The warning is printed while the def is analyzed, and a hit analyzes nothing:
# the captured Scheme carries the line, so a warm load prints what the cold one
# did (the JVM prints it on every load, AOT class or source).
rw="$(mktemp -d)"
mkdir -p "$rw/src/mylib"
printf '(ns mylib.core)\n(defn vals [] 7)\n(defn answer [] (vals))\n' > "$rw/src/mylib/core.clj"
rwrun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$rw/cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps)
    (jolt.deps/add-deps {:deps {'mylib/mylib {:local/root \"$rw\"}}})
    (require 'mylib.core)
    (println (mylib.core/answer))" 2>&1
}
rw_want="WARNING: vals already refers to: #'clojure.core/vals in namespace: mylib.core, being replaced by: #'mylib.core/vals
7"
rw_cold="$(rwrun)"
rw_files="$(find "$rw/cache" -name '*.so' 2>/dev/null | wc -l | tr -d ' ')"
rw_warm="$(rwrun)"
if [ "$rw_cold" = "$rw_want" ] && [ "$rw_files" -ge 1 ] && [ "$rw_warm" = "$rw_want" ]; then
  echo "PASS: (ah) refer-replacement warning on a cold load and on a hit"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (ah) refer-replacement warning: cold='$rw_cold' warm='$rw_warm' cache files=$rw_files"; fails=$((fails+1)); show_stderr
fi
rm -rf "$rw"

# --- (ai) a def made by an eval the ns body runs warns once on a hit ---------
# A hit runs the captured Scheme, which re-runs the (eval ...), and that eval
# analyzes its def and warns as it did cold. Only the loader's own forms are
# captured: the eval's analysis used to be teed in too, so a hit printed the
# warning twice (and ran the def twice). A def an eval makes while a MACRO
# expands is different — the captured Scheme does not repeat it — so that one
# is still captured: mylib.core/made exists on the hit.
re="$(mktemp -d)"
mkdir -p "$re/src/mylib"
printf '(ns mylib.core)\n(eval (quote (def keys 1)))\n(defmacro mk [] (eval (quote (def made 5))) nil)\n(mk)\n(defn answer [] 7)\n' > "$re/src/mylib/core.clj"
rerun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$re/cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps)
    (jolt.deps/add-deps {:deps {'mylib/mylib {:local/root \"$re\"}}})
    (require 'mylib.core)
    (println (mylib.core/answer) mylib.core/keys mylib.core/made)" 2>&1
}
re_want="WARNING: keys already refers to: #'clojure.core/keys in namespace: mylib.core, being replaced by: #'mylib.core/keys
7 1 5"
re_cold="$(rerun)"
re_files="$(find "$re/cache" -name '*.so' 2>/dev/null | wc -l | tr -d ' ')"
re_warm="$(rerun)"
if [ "$re_cold" = "$re_want" ] && [ "$re_files" -ge 1 ] && [ "$re_warm" = "$re_want" ]; then
  echo "PASS: (ai) an eval'd def warns once on a cold load and on a hit"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (ai) eval'd def warning: cold='$re_cold' warm='$re_warm' cache files=$re_files"; fails=$((fails+1)); show_stderr
fi
rm -rf "$re"

# --- (aj) two copies of one source keep their own resource reads -------------
# Two checkouts (or two git pins) of a library whose namespace has the same
# bytes in both but bakes in a resource that differs. The list of files a compile
# read used to be named by the source hash alone, so the copy that compiled last
# owned it: the other copy folded digests of files it never read, landed on that
# copy's .so, and an edit to its own resource changed nothing.
aj="$(mktemp -d)"
for p in b c; do
  mkdir -p "$aj/$p/src/twin" "$aj/$p/resources"
  echo '{:paths ["src" "resources"]}' > "$aj/$p/deps.edn"
  printf '(ns twin.core (:require [clojure.java.io :as io]))\n(defmacro baked [] (slurp (io/resource "twin.edn")))\n(def value (baked))\n' > "$aj/$p/src/twin/core.clj"
done
printf 'b1' > "$aj/b/resources/twin.edn"
printf 'c1' > "$aj/c/resources/twin.edn"
ajrun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$aj/cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps)
    (jolt.deps/add-deps {:deps {'twin/twin {:local/root \"$aj/$1\"}}})
    (require 'twin.core) (println twin.core/value)" 2>>"$errlog" | tail -1
}
aj_b1="$(ajrun b)"; aj_c1="$(ajrun c)"
printf 'b2' > "$aj/b/resources/twin.edn"
aj_b2="$(ajrun b)"; aj_c2="$(ajrun c)"
if [ "$aj_b1 $aj_c1 $aj_b2 $aj_c2" = "b1 c1 b2 c1" ]; then
  echo "PASS: (aj) two copies of one source keep their own resource reads"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (aj) copies: got '$aj_b1 $aj_c1 $aj_b2 $aj_c2' (want 'b1 c1 b2 c1')"; fails=$((fails+1)); show_stderr
fi
rm -rf "$aj"

# --- (ak) one library checkout, two classpaths supplying the resource ---------
# The same copy of the library (one location) used by two projects whose
# classpaths each put a different config.edn ahead of it. The list of files
# the compile read was shared by location, so the second project folded the
# first project's files, unchanged, and loaded the first project's build.
ak="$(mktemp -d)"
mkdir -p "$ak/lib/src/twin" "$ak/cfg1" "$ak/cfg2"
echo '{:paths ["src"]}' > "$ak/lib/deps.edn"
printf '(ns twin.core (:require [clojure.java.io :as io]))\n(defmacro baked [] (slurp (io/resource "twin.edn")))\n(def value (baked))\n' > "$ak/lib/src/twin/core.clj"
for c in 1 2; do echo '{:paths ["."]}' > "$ak/cfg$c/deps.edn"; printf "c$c" > "$ak/cfg$c/twin.edn"; done
akrun() {
  JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$ak/cache" JOLT_QUIET=1 "$jolt" -e "
    (require 'jolt.deps)
    (jolt.deps/add-deps {:deps {'twin/cfg {:local/root \"$ak/cfg$1\"} 'twin/twin {:local/root \"$ak/lib\"}}})
    (require 'twin.core) (println twin.core/value)" 2>>"$errlog" | tail -1
}
ak1="$(akrun 1)"; ak2="$(akrun 2)"; ak3="$(akrun 1)"; ak4="$(akrun 2)"
if [ "$ak1 $ak2 $ak3 $ak4" = "c1 c2 c1 c2" ]; then
  echo "PASS: (ak) one checkout under two classpaths keeps each one's resource"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (ak) classpaths: got '$ak1 $ak2 $ak3 $ak4' (want 'c1 c2 c1 c2')"; fails=$((fails+1)); show_stderr
fi
rm -rf "$ak"

# --- (al) a recovery recompile can call what the failed load registered ------
# recover! takes back the defs a cached load made, but not what else it did: a
# fn it handed to another namespace (or to a host hook, as jolt-lang/http-client
# does with __register-instance-check!) stays registered and calls through this
# namespace's vars. The recompile can reach it before it reaches their defs,
# here by firing the hooks at the top of the file; in the wild, a deref the
# compiler makes, routed through a library's protocol check. With the roots
# reset to unbound, that call threw and the recompile died.
al="$(mktemp -d)"; mkdir -p "$al/src/allib" "$al/src/alreg" "$al/src/alapp"
printf '{:paths ["src"]}\n' > "$al/deps.edn"
printf '(ns allib.core)\n(defn v [] 1)\n' > "$al/src/allib/core.clj"
printf '(ns alreg.core)\n(def hooks (atom []))\n(defn register! [f] (swap! hooks conj f))\n(defn fire! [] (doseq [f @hooks] (f)))\n' > "$al/src/alreg/core.clj"
printf '(ns alapp.core (:require [alreg.core :as r] [allib.core]))\n(r/fire!)\n(defn helper [] (allib.core/v))\n(r/register! (fn [] (helper)))\n(defn run [] (helper))\n' > "$al/src/alapp/core.clj"
alrun() {
  JOLT_AOT_NARROW=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$al/cache" JOLT_QUIET=1 JOLT_DEBUG=1 "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'alapp/alapp {:local/root \"$al\"}}})
    (require 'alapp.core) (println :al (alapp.core/run))" 2>&1
}
al_cold="$(alrun || true)"; al_warm="$(alrun || true)"
# the dep gains a macro, so the consumer's cached artifact is stale once loaded
printf '(ns allib.core)\n(defn v [] 2)\n(defmacro m [] :x)\n' > "$al/src/allib/core.clj"
al_gain="$(alrun || true)"
if echo "$al_cold" | grep -q '^:al 1$' && echo "$al_warm" | grep -q 'hit alapp.core' \
   && echo "$al_gain" | grep -q 'stale-assumption cache for alapp.core, recompiling' \
   && echo "$al_gain" | grep -q '^:al 2$'; then
  echo "PASS: (al) a recovery recompile survives a hook its failed load registered"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (al) cold=$(echo "$al_cold" | tail -1) warm-hit=$(echo "$al_warm" | grep -c 'hit alapp.core') stale=$(echo "$al_gain" | grep -c 'stale-assumption cache for alapp.core') gain=$(echo "$al_gain" | tail -1)"
  fails=$((fails+1)); show_stderr
fi
rm -rf "$al"

# Phase 4 (cold-vs-warm speedup) lives in aot-cache-perf.sh — a timing
# measurement doesn't belong in this deterministic correctness gate.

# --- Namespace cache admission and recovery -----------------------------------
#   (t0-a) lifecycle + indistinguishability across uncached / miss / warm .so
#          hit (results, var meta, protocol/record identity,
#          load-order side effects = 1, error reports)
#   (t0-b) namespace load throwing part-way admits nothing
#   (t0-c) corrupt .so heals on the next run
#   (t0-d) source edited after a hit misses, republishes, then hits
#   (t0-e) :reload and :reload-all bypass the cache and see edits
#   (t0-f) concurrent processes racing on one miss all succeed, then hit
#   (t0-g) namespace with FFI forms caches & hits
#   (t0-h) dependency narrowing survives cache misses: an inert body edit to a
#          dep misses only the dep; a macro edit misses its consumer too
#   (t0-i) a miss on a read-only cache skips publication
t0_root="$(mktemp -d)"
# t0_run DIR LIB PROG [env...]: one jolt run against DIR's cache with JOLT_DEBUG
# so the [jolt.aot] hit/miss lines land in the output.
t0_run() {
  _d="$1"; _lib="$2"; _prog="$3"; shift 3
  env JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$_d/cache" \
    JOLT_QUIET=1 JOLT_DEBUG=1 "$@" "$jolt" -e "
    (require 'jolt.deps) (jolt.deps/add-deps {:deps {'$_lib/$_lib {:local/root \"$_d\"}}})
    $_prog" 2>&1
}
t0_count() { find "$1/cache" -name "$2" | wc -l | tr -d ' '; }

# (t0-a) Lifecycle + full semantic indistinguishability
t0a="$t0_root/t0a"; mkdir -p "$t0a/src/t0a" "$t0a/cache"
printf '{:paths ["src"]}\n' > "$t0a/deps.edn"
cat > "$t0a/src/t0a/core.clj" <<'CLJ'
(ns t0a.core)
(def side-effects (atom 0))
(swap! side-effects inc)
(defprotocol PTag (tag-of [this]))
(defrecord Box [v] PTag (tag-of [this] [:box v]))
(defn ^{:doc "adds one" :custom-k :yes} add1 [x] (+ x 1))
(defn boom [x] (+ 1 (throw (ex-info "t0a-boom" {:x x}))))
(defn probe []
(let [b (->Box (add1 41))
      m (meta #'add1)
      err (try (boom 9)
               (catch Exception e
                 [(ex-message e) (ex-data e)]))]
  {:val (tag-of b)
   :rec (record? b)
   :inst (instance? Box b)
   :sat (satisfies? PTag b)
   :se @side-effects
   :doc (:doc m)
   :args (:arglists m)
   :file (:file m)
   :line (:line m)
   :custom (:custom-k m)
   :err err}))
CLJ
t0a_prog="(require 't0a.core) (prn (t0a.core/probe))"
t0a_ref_t0="$(t0_run "$t0a" t0a "$t0a_prog" JOLT_AOT_CACHE=0 | tail -1)"
t0a_r1_all="$(t0_run "$t0a" t0a "$t0a_prog")"
t0a_r1="$(printf '%s\n' "$t0a_r1_all" | tail -1)"
t0a_r1_so="$(t0_count "$t0a" 't0a.core-*.so')"
t0a_r2_all="$(t0_run "$t0a" t0a "$t0a_prog")"
t0a_r2="$(printf '%s\n' "$t0a_r2_all" | tail -1)"
if [ "$t0a_r1" = "$t0a_ref_t0" ] && [ "$t0a_r2" = "$t0a_ref_t0" ] \
   && [ "$t0a_r1_so" -ge 1 ] \
   && printf '%s\n' "$t0a_r1_all" | grep -q 'miss t0a.core' \
   && printf '%s\n' "$t0a_r2_all" | grep -q 'hit t0a.core'; then
  echo "PASS: (t0-a) first miss publishes; parity uncached == miss == warm (compiled) hit"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (t0-a) r1_so=$t0a_r1_so hit=$(printf '%s\n' "$t0a_r2_all" | grep -c 'hit t0a.core')"
  echo "  t0=$t0a_ref_t0"
  echo "  r1=$t0a_r1"
  echo "  r2=$t0a_r2"
  fails=$((fails+1)); show_stderr
fi

# (t0-b) Namespace whose load throws part-way admits nothing
t0b="$t0_root/t0b"; mkdir -p "$t0b/src/t0b" "$t0b/cache"
printf '{:paths ["src"]}\n' > "$t0b/deps.edn"
cat > "$t0b/src/t0b/bad.clj" <<'CLJ'
(ns t0b.bad)
(def before-throw 1)
(throw (ex-info "partial-load-fail" {:step :mid}))
(def after-throw 2)
CLJ
t0b_out="$(t0_run "$t0b" t0b "(require 't0b.bad)" || true)"
t0b_n="$(t0_count "$t0b" 't0b.bad-*')"
if printf '%s\n' "$t0b_out" | grep -q 'partial-load-fail' && [ "$t0b_n" -eq 0 ]; then
  echo "PASS: (t0-b) throwing namespace admits nothing"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (t0-b) files after miss=$t0b_n (want 0)"; fails=$((fails+1)); show_stderr
fi

# (t0-c) Corrupt .so heals
t0c="$t0_root/t0c"; mkdir -p "$t0c/src/t0c" "$t0c/cache"
printf '{:paths ["src"]}\n' > "$t0c/deps.edn"
printf '(ns t0c.core)\n(defn v [] 77)\n' > "$t0c/src/t0c/core.clj"
t0c_prog="(require 't0c.core) (println (t0c.core/v))"
t0_run "$t0c" t0c "$t0c_prog" >/dev/null
t0c_so="$(find "$t0c/cache" -name 't0c.core-*.so' | head -1)"
[ -n "$t0c_so" ] && printf 'GARBAGE-SO' > "$t0c_so"
t0c_rec="$(t0_run "$t0c" t0c "$t0c_prog")"
t0c_heal="$(t0_run "$t0c" t0c "$t0c_prog")"
if [ -n "$t0c_so" ] \
   && printf '%s\n' "$t0c_rec" | grep -q '^77$' && printf '%s\n' "$t0c_rec" | grep -q 'corrupt cache for t0c.core' \
   && printf '%s\n' "$t0c_heal" | grep -q '^77$' && printf '%s\n' "$t0c_heal" | grep -q 'hit t0c.core'; then
  echo "PASS: (t0-c) corrupt .so heals on the next run"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (t0-c) so='$t0c_so' heal_hit=$(printf '%s\n' "$t0c_heal" | grep -c 'hit t0c.core')"
  fails=$((fails+1)); show_stderr
fi

# (t0-d) Source edited after a hit
t0d="$t0_root/t0d"; mkdir -p "$t0d/src/t0d" "$t0d/cache"
printf '{:paths ["src"]}\n' > "$t0d/deps.edn"
printf '(ns t0d.core)\n(defn v [] :v1)\n' > "$t0d/src/t0d/core.clj"
t0d_prog="(require 't0d.core) (println (t0d.core/v))"
t0d_1="$(t0_run "$t0d" t0d "$t0d_prog")"
t0d_2="$(t0_run "$t0d" t0d "$t0d_prog")"
sleep 1
printf '(ns t0d.core)\n(defn v [] :v2)\n' > "$t0d/src/t0d/core.clj"
t0d_3="$(t0_run "$t0d" t0d "$t0d_prog")"
t0d_4="$(t0_run "$t0d" t0d "$t0d_prog")"
if printf '%s\n' "$t0d_1" | grep -q '^:v1$' \
   && printf '%s\n' "$t0d_2" | grep -q '^:v1$' && printf '%s\n' "$t0d_2" | grep -q 'hit t0d.core' \
   && printf '%s\n' "$t0d_3" | grep -q '^:v2$' && printf '%s\n' "$t0d_3" | grep -q 'miss t0d.core' \
   && printf '%s\n' "$t0d_4" | grep -q '^:v2$' && printf '%s\n' "$t0d_4" | grep -q 'hit t0d.core'; then
  echo "PASS: (t0-d) source edit after a hit misses, republishes and hits"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (t0-d) r3_miss=$(printf '%s\n' "$t0d_3" | grep -c 'miss t0d.core') r4_hit=$(printf '%s\n' "$t0d_4" | grep -c 'hit t0d.core')"; fails=$((fails+1)); show_stderr
fi

# (t0-e) :reload and :reload-all bypass the cache and see edits
t0e="$t0_root/t0e"; mkdir -p "$t0e/src/t0e" "$t0e/cache"
printf '{:paths ["src"]}\n' > "$t0e/deps.edn"
printf '(ns t0e.dep)\n(defn d [] 1)\n' > "$t0e/src/t0e/dep.clj"
printf '(ns t0e.top (:require [t0e.dep :as d]))\n(defn t [] (+ 10 (d/d)))\n' > "$t0e/src/t0e/top.clj"
t0e_out1="$(t0_run "$t0e" t0e "(require 't0e.top :reload-all) (println (t0e.top/t))" JOLT_DEBUG= 2>>"$errlog" | tail -1)"
t0e_files1="$(t0_count "$t0e" 't0e.*')"
t0_run "$t0e" t0e "(require 't0e.top)" >/dev/null
t0e_out2="$(t0_run "$t0e" t0e "
  (require 't0e.top)
  (let [a (t0e.top/t)]
    (spit \"$t0e/src/t0e/dep.clj\" \"(ns t0e.dep)\n(defn d [] 2)\n\")
    (spit \"$t0e/src/t0e/top.clj\" \"(ns t0e.top (:require [t0e.dep :as d]))\n(defn t [] (+ 20 (d/d)))\n\")
    (require 't0e.top :reload)
    (let [b (t0e.top/t)]
      (require 't0e.top :reload-all)
      (println a b (t0e.top/t))))" JOLT_DEBUG= 2>>"$errlog" | tail -1)"
if [ "$t0e_out1" = "11" ] && [ "$t0e_files1" -eq 0 ] && [ "$t0e_out2" = "11 21 22" ]; then
  echo "PASS: (t0-e) :reload and :reload-all bypass the cache and reflect edits"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (t0-e) out1='$t0e_out1' files1=$t0e_files1 out2='$t0e_out2' (want '11', 0, '11 21 22')"; fails=$((fails+1)); show_stderr
fi

# (t0-f) Concurrent processes racing on one miss
t0f="$t0_root/t0f"; mkdir -p "$t0f/src/t0f" "$t0f/cache"
printf '{:paths ["src"]}\n' > "$t0f/deps.edn"
printf '(ns t0f.core)\n(defn answer [] 42)\n' > "$t0f/src/t0f/core.clj"
t0f_prog="(require 't0f.core) (println (t0f.core/answer))"
t0f_ok=1
pids=""
for w in 1 2 3 4; do
  ( t0_run "$t0f" t0f "$t0f_prog" JOLT_DEBUG= >"$t0f/w_$w.out" 2>&1 ) &
  pids="$pids $!"
done
for p in $pids; do wait "$p" || t0f_ok=0; done
for w in 1 2 3 4; do
  [ "$(tail -1 "$t0f/w_$w.out" 2>/dev/null)" = "42" ] || t0f_ok=0
done
t0f_hit="$(t0_run "$t0f" t0f "$t0f_prog")"
if [ "$t0f_ok" = 1 ] && printf '%s\n' "$t0f_hit" | grep -q '^42$' && printf '%s\n' "$t0f_hit" | grep -q 'hit t0f.core'; then
  echo "PASS: (t0-f) concurrent processes racing on one miss all succeed and then hit"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (t0-f) ok=$t0f_ok hit=$(printf '%s\n' "$t0f_hit" | grep -c 'hit t0f.core')"; fails=$((fails+1)); show_stderr
fi

# (t0-g) Namespace mixing regular and FFI forms
t0g="$t0_root/t0g"; mkdir -p "$t0g/src/t0g" "$t0g/cache"
printf '{:paths ["src"]}\n' > "$t0g/deps.edn"
cat > "$t0g/src/t0g/core.clj" <<'CLJ'
(ns t0g.core (:require [jolt.ffi :as ffi]))
(ffi/defcfn c-abs "abs" [:int] :int)
(defn compute [x] (+ (c-abs x) 2))
CLJ
t0g_prog="(require 't0g.core) (println (t0g.core/compute -40))"
t0g_1="$(t0_run "$t0g" t0g "$t0g_prog")"
t0g_1_so="$(t0_count "$t0g" 't0g.core-*.so')"
t0g_2="$(t0_run "$t0g" t0g "$t0g_prog")"
if printf '%s\n' "$t0g_1" | grep -q '^42$' && printf '%s\n' "$t0g_1" | grep -q 'miss t0g.core' && [ "$t0g_1_so" -ge 1 ] \
   && printf '%s\n' "$t0g_2" | grep -q '^42$' && printf '%s\n' "$t0g_2" | grep -q 'hit t0g.core'; then
  echo "PASS: (t0-g) namespace with FFI forms caches and hits .so"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (t0-g) r1_so=$t0g_1_so r2_hit=$(printf '%s\n' "$t0g_2" | grep -c 'hit t0g.core')"
  fails=$((fails+1)); show_stderr
fi

# (t0-h) Dependency narrowing survives cache misses. An inert dep's body edit
# (no macro/record/protocol, same var names) misses the dep alone; its
# consumer keeps its key and hits, unless it expands a macro of the program's
# own, which could have called the dep. A dep that defines a macro is not
# inert, so editing it misses the consumer as well.
t0h="$t0_root/t0h"; mkdir -p "$t0h/src/t0h" "$t0h/cache"
printf '{:paths ["src"]}\n' > "$t0h/deps.edn"
printf '(ns t0h.dep)\n(defn d [] 10)\n' > "$t0h/src/t0h/dep.clj"
printf '(ns t0h.mac)\n(defmacro m [] 1)\n' > "$t0h/src/t0h/mac.clj"
printf '(ns t0h.plain (:require [t0h.dep :as d]))\n(defn p [] (let [x (d/d)] x))\n' > "$t0h/src/t0h/plain.clj"
printf '(ns t0h.top (:require [t0h.dep :as d] [t0h.mac :as k] [t0h.plain]))\n(defn t [] (+ (d/d) (k/m) 31))\n' > "$t0h/src/t0h/top.clj"
t0h_prog="(require 't0h.top) (println (t0h.top/t))"
t0_run "$t0h" t0h "$t0h_prog" >/dev/null
t0h_warm="$(t0_run "$t0h" t0h "$t0h_prog")"
sleep 1
printf '(ns t0h.dep)\n(defn d [] 20)\n' > "$t0h/src/t0h/dep.clj"
t0h_inert="$(t0_run "$t0h" t0h "$t0h_prog")"
t0h_inert2="$(t0_run "$t0h" t0h "$t0h_prog")"
sleep 1
printf '(ns t0h.mac)\n(defmacro m [] 2)\n' > "$t0h/src/t0h/mac.clj"
t0h_macro="$(t0_run "$t0h" t0h "$t0h_prog")"
if printf '%s\n' "$t0h_warm" | grep -q '^42$' && printf '%s\n' "$t0h_warm" | grep -q 'hit t0h.top' \
   && printf '%s\n' "$t0h_inert" | grep -q '^52$' \
   && printf '%s\n' "$t0h_inert" | grep -q 'miss t0h.dep' \
   && printf '%s\n' "$t0h_inert" | grep -q 'hit t0h.plain' \
   && printf '%s\n' "$t0h_inert" | grep -q 'miss t0h.top' \
   && printf '%s\n' "$t0h_inert2" | grep -q 'hit t0h.dep' \
   && printf '%s\n' "$t0h_macro" | grep -q '^53$' \
   && printf '%s\n' "$t0h_macro" | grep -q 'miss t0h.mac' \
   && printf '%s\n' "$t0h_macro" | grep -q 'hit t0h.plain' \
   && printf '%s\n' "$t0h_macro" | grep -q 'miss t0h.top'; then
  echo "PASS: (t0-h) narrowing: an inert dep edit misses the dep and its macro-expanding consumer; a macro edit misses its user"; pass=$((pass+1)); : > "$errlog"
else
  echo "FAIL: (t0-h) narrowing under cache misses"
  printf '  inert:\n%s\n  inert2:\n%s\n  macro:\n%s\n' "$t0h_inert" "$t0h_inert2" "$t0h_macro" | grep -E 'hit|miss|^[0-9]|^  ' | sed 's/^/    /'
  fails=$((fails+1)); show_stderr
fi

# (t0-i) A miss on a read-only cache skips publication
t0i="$t0_root/t0i"; mkdir -p "$t0i/src/t0i" "$t0i/cache"
printf '{:paths ["src"]}\n' > "$t0i/deps.edn"
printf '(ns t0i.core)\n(defn v [] 98)\n' > "$t0i/src/t0i/core.clj"
t0i_prog="(require 't0i.core) (println (t0i.core/v))"
t0_run "$t0i" t0i "$t0i_prog" >/dev/null
sleep 1
printf '(ns t0i.core)\n(defn v [] 99)\n' > "$t0i/src/t0i/core.clj"
chmod -R a-w "$t0i/cache"
if [ -w "$t0i/cache" ]; then
  echo "SKIP: (t0-i) chmod does not restrict this user (root?)"
else
  t0i_ro="$(t0_run "$t0i" t0i "$t0i_prog")"
  if printf '%s\n' "$t0i_ro" | grep -q '^99$' \
     && printf '%s\n' "$t0i_ro" | grep -q 'miss-readonly t0i.core' \
     && ! printf '%s\n' "$t0i_ro" | grep -q 'could not cache t0i.core' \
     && ! printf '%s\n' "$t0i_ro" | grep -q '\[jolt\.aot\] miss t0i\.core'; then
    echo "PASS: (t0-i) read-only cache miss skips publication (miss-readonly)"; pass=$((pass+1)); : > "$errlog"
  else
    echo "FAIL: (t0-i) ro_skip=$(printf '%s\n' "$t0i_ro" | grep -c 'miss-readonly t0i.core') could_not=$(printf '%s\n' "$t0i_ro" | grep -c 'could not cache')"
    printf '%s\n' "$t0i_ro" | tail -6 | sed 's/^/    /'
    fails=$((fails+1)); show_stderr
  fi
fi
chmod -R u+w "$t0i/cache"

rm -rf "$t0_root"

# --- Artifacts against live state --------------------------------------------
# An artifact is keyed on everything its compile could have observed, and is
# published or served only while the live namespaces match their sources.
ls_root="$(mktemp -d)"
# ls_new NAME: a fresh project; ls_src FILE: its source from stdin
ls_new() {
  ls_d="$ls_root/$1"; mkdir -p "$ls_d/src" "$ls_d/cache"
  printf '{:paths ["src"]}\n' > "$ls_d/deps.edn"
}
ls_src() { cat > "$ls_d/src/$1"; }
ls_run() { t0_run "$ls_d" lv "$1" 2>&1 || true; }
ls_out() { printf '%s\n' "$1" | grep -v '^\[jolt\.aot\]' | tr '\n' ' ' | sed 's/ *$//'; }
ls_check() { # LABEL GOT WANT
  if [ "$2" = "$3" ]; then echo "PASS: $1"; pass=$((pass+1)); : > "$errlog"
  else echo "FAIL: $1: got '$2' (want '$3')"; fails=$((fails+1)); show_stderr; fi
}
ls_hits() { printf '%s\n' "$1" | sed -n 's/^\[jolt\.aot\] hit //p' | sort | tr '\n' ' ' | sed 's/ $//'; }

# (ls-a) a fn called while a macro expands, behind the macro's namespace
ls_new a
echo '(ns la) (defn gen [] 1)' | ls_src la.clj
echo '(ns lb (:require [la])) (defmacro m [] (la/gen))' | ls_src lb.clj
echo '(ns lc (:require [lb])) (def v (lb/m))' | ls_src lc.clj
echo '(ns ld (:require [lc])) (defn v [] lc/v)' | ls_src ld.clj
ls_p="(require 'ld) (println (ld/v))"
ls_run "$ls_p" >/dev/null; ls_run "$ls_p" >/dev/null
echo '(ns la) (defn gen [] 2)' | ls_src la.clj
ls_1="$(ls_run "$ls_p")"; ls_2="$(ls_run "$ls_p")"
# With lazy AOT loading on by default (#2590), ls_2 hits lc and ld and defers
# the macro-only deps la and lb (zero misses on ls_2).
ls_check "(ls-a) an edit to a fn a macro calls reaches the macro's users, and only them" \
  "$(ls_out "$ls_1") $(ls_out "$ls_2") / $(ls_hits "$ls_1") / $(ls_hits "$ls_2")" "2 2 / lb ld / lc ld"

# (ls-b) ...called by the namespace's own macro, by a ^:const init, and by a
# macro that reads what another required namespace registered
ls_new b
echo '(ns la) (defn gen [] 1)' | ls_src la.clj
echo '(ns lb (:require [la])) (defmacro m [] (la/gen)) (def own (m)) (def ^:const k (la/gen))' | ls_src lb.clj
echo '(ns lc (:require [lb])) (defn k [] lb/k)' | ls_src lc.clj
echo '(ns reg) (def r (atom {})) (defmacro look [k] (get @r k))' | ls_src reg.clj
echo '(ns lp (:require [reg])) (swap! reg/r assoc :x 1)' | ls_src lp.clj
echo '(ns lq (:require [lp] [reg])) (def v (reg/look :x))' | ls_src lq.clj
ls_p="(require 'lc 'lq) (println lb/own (lc/k) lq/v)"
ls_run "$ls_p" >/dev/null
echo '(ns la) (defn gen [] 2)' | ls_src la.clj
echo '(ns lp (:require [reg])) (swap! reg/r assoc :x 2)' | ls_src lp.clj
ls_check "(ls-b) own macros, ^:const inits and registries read by a macro" \
  "$(ls_out "$(ls_run "$ls_p")") $(ls_out "$(ls_run "$ls_p")")" "2 2 2 2 2 2"

# (ls-c) user code clojure.test runs in the expansion of `is`
ls_new c
printf '%s\n' '(ns la (:require [clojure.test :as t]))' \
  "(defmethod t/assert-expr 'odd [msg form] \`(t/do-report {:type :pass :message 1}))" | ls_src la.clj
echo "(ns lb (:require [la] [clojure.test :as t])) (defn go [] (binding [t/report (fn [m] (println (:message m)))] (t/is (odd 1))))" | ls_src lb.clj
ls_p="(require 'lb) (lb/go)"
ls_run "$ls_p" >/dev/null
sed 's/:message 1/:message 2/' "$ls_d/src/la.clj" > "$ls_d/la.new" && mv "$ls_d/la.new" "$ls_d/src/la.clj"
ls_check "(ls-c) an edit to an assert-expr method reaches the tests that use it" "$(ls_out "$(ls_run "$ls_p")")" "2"

# (ls-d) a dep whose var names come from code below it: its own source, and so
# its recorded surface, does not change
ls_new d
echo "(ns la) (def names '[foo])" | ls_src la.clj
echo '(ns lb (:refer-clojure :exclude [inc]) (:require [la])) (defmacro mk [] (cons (quote do) (map (fn [n] (list (quote def) n (list (quote fn) [(quote x)] :shadowed))) la/names))) (mk)' | ls_src lb.clj
echo '(ns lc (:require [lb])) (doseq [[n v] (ns-publics (quote lb)) :when (not (:macro (meta v)))] (intern (quote lc) n @v))' | ls_src lc.clj
echo '(ns le (:require [lc :refer :all])) (def v (inc 1))' | ls_src le.clj
ls_p="(require 'le) (println le/v)"
ls_run "$ls_p" >/dev/null
echo "(ns la) (def names '[foo inc])" | ls_src la.clj
ls_check "(ls-d) a dep whose surface moved without its source" "$(ls_out "$(ls_run "$ls_p" | grep -v WARNING)")" ":shadowed"

# (ls-e) a dep's fn becomes a macro: the consumer's artifact is given up before
# its forms run, so nothing runs twice or against the wrong surface
ls_new e
echo '(ns la) (defn w [x] (+ x 1))' | ls_src la.clj
echo '(ns lb (:require [la])) (println "fx") (def r (la/w 1))' | ls_src lb.clj
ls_p="(println (try (require 'lb) @(resolve 'lb/r) (catch Throwable t (.getMessage t))))"
ls_run "$ls_p" >/dev/null
echo '(ns la) (defmacro w [x] `(+ ~x 100))' | ls_src la.clj
ls_check "(ls-e) a dep's fn becoming a macro recompiles its caller before any of it runs" \
  "$(ls_out "$(ls_run "$ls_p")")" "fx 101"

# (ls-f) direct linking: a callee redefined before a cached caller loads
ls_new f
echo '(ns la) (defmacro same [x] x) (defn area ^double [^double x] (loop [i 0 a x] (if (< i 2) (recur (inc i) (+ a 1.0)) a))) (defn small [x] x)' | ls_src la.clj
echo '(ns lb (:require [la])) (defn go [x] [(la/area x) (la/small x)])' | ls_src lb.clj
ls_req="(println (try (binding [*compiler-options* {:direct-linking true}] (require 'lb)) ((resolve 'lb/go) 1.0) (catch Throwable t (.getMessage t))))"
ls_a="(binding [*compiler-options* {:direct-linking true}] (require 'la))"
ls_run "$ls_a $ls_req" >/dev/null
ls_1="$(ls_out "$(ls_run "$ls_a (alter-var-root #'la/area (constantly (fn [x] 100.0))) $ls_req")")"
ls_2="$(ls_out "$(ls_run "$ls_a (binding [*ns* (the-ns 'la)] (eval '(defn area [x] 200.0)) (eval '(defn small [x] :new))) $ls_req")")"
ls_3="$(ls_out "$(ls_run "$ls_a (binding [*ns* (the-ns 'la) *compiler-options* {:direct-linking true}] (eval '(defn area [x] 300.0))) $ls_req")")"
ls_4="$(ls_run "$ls_a $ls_req")"
ls_check "(ls-f) a cached direct-linked caller of a redefined callee is recompiled" \
  "$ls_1 $ls_2 $ls_3 $(ls_out "$ls_4") / $(ls_hits "$ls_4")" "[100.0 1.0] [200.0 :new] [300.0 1.0] [3.0 1.0] / la lb"

# (ls-g) :inline metadata, gained and then edited
ls_new g
echo '(ns la) (defn h [x] [:call x])' | ls_src la.clj
echo '(ns lb (:require [la])) (defn go [] (la/h 1))' | ls_src lb.clj
ls_p="(require 'lb) (println (lb/go))"
ls_run "$ls_p" >/dev/null
echo '(ns la) (defn h {:inline (fn [x] `[:one ~x])} [x] [:call x])' | ls_src la.clj
ls_1="$(ls_out "$(ls_run "$ls_p")")"
echo '(ns la) (defn h {:inline (fn [x] `[:two ~x])} [x] [:call x])' | ls_src la.clj
ls_check "(ls-g) :inline metadata gained, then edited, reaches cached callers" "$ls_1 $(ls_out "$(ls_run "$ls_p")")" "[:one 1] [:two 1]"

# (ls-h) a REPL edit reaches a namespace required after it, cached or not, and
# nothing compiled against it is published
ls_new h
echo '(ns la) (defn gen [] 1)' | ls_src la.clj
echo '(ns lb (:require [la])) (defmacro m [] (la/gen))' | ls_src lb.clj
echo '(ns lc (:require [lb])) (def v (lb/m))' | ls_src lc.clj
echo '(ns ld (:require [lc])) (defn v [] lc/v)' | ls_src ld.clj
ls_p="(require 'ld) (println (ld/v))"
ls_m="(require 'lb) (binding [*ns* (the-ns 'lb)] (eval '(defmacro m [] 7)))"
ls_g="(require 'lb) (alter-var-root #'la/gen (constantly (fn [] 8)))"
ls_1="$(ls_out "$(ls_run "$ls_m $ls_p")") $(ls_out "$(ls_run "$ls_p")")"
ls_2="$(ls_out "$(ls_run "$ls_m $ls_p")") $(ls_out "$(ls_run "$ls_g $ls_p")")"
ls_3="$(ls_run "$ls_p")"
ls_check "(ls-h) a macro or a fn it calls redefined at the REPL" \
  "$ls_1 $ls_2 $(ls_out "$ls_3") / $(ls_hits "$ls_3")" "7 1 7 8 1 / lc ld"
# ...while a reload from source, a namespace removed and required again, and a
# root changed under a namespace that only calls it leave the cache in use
ls_4="$(ls_run "(require 'lb) (require 'lb :reload) $ls_p")"
ls_5="$(ls_run "$ls_m (remove-ns 'lb) (dosync (alter @#'clojure.core/*loaded-libs* disj 'lb)) $ls_p")"
echo '(ns le (:require [la])) (defn v [] (la/gen))' | ls_src le.clj
ls_run "(require 'le)" >/dev/null
ls_6="$(ls_run "(require 'la) (alter-var-root #'la/gen (constantly (fn [] 8))) (require 'le) (println (le/v))")"
ls_check "(ls-h2) reloads, removals and open-world root changes keep hitting" \
  "$(ls_out "$ls_4") $(ls_hits "$ls_4") / $(ls_out "$ls_5") $(ls_hits "$ls_5") / $(ls_out "$ls_6") $(ls_hits "$ls_6")" \
  "1 la lb lc ld / 1 lb lc ld / 8 la le"

# (ls-i) temp files: a day-old one was abandoned and goes with the next publish;
# a recent one may still be being written, whichever pid it names
ls_new i
echo '(ns la) (defn v [] 1)' | ls_src la.clj
ls_run "(require 'la)" >/dev/null
ls_v1="$(find "$ls_d/cache" -type d -name v1)"
: > "$ls_v1/old.so.part123"; touch -t 200101010000 "$ls_v1/old.so.part123"
: > "$ls_v1/new.so.part123"
echo '(ns la) (defn v [] 2)' | ls_src la.clj
ls_run "(require 'la)" >/dev/null
ls_check "(ls-i) abandoned temp files are swept, recent ones kept" \
  "$(ls "$ls_v1" | grep -F .part | tr '\n' ' ')" "new.so.part123 "
# (ls-j) two namespaces loading at once on two threads, the second outliving the
# first: neither leaves its load's state behind
ls_new j
echo '(ns sy) (def a-in (promise)) (def b-in (promise)) (def a-done (promise))' | ls_src sy.clj
echo '(ns pa (:require [sy])) (deliver sy/a-in 1) @sy/b-in' | ls_src pa.clj
echo '(ns pb (:require [sy])) (deliver sy/b-in 1) @sy/a-done (def file *file*)' | ls_src pb.clj
ls_p="(require 'sy) (let [a (future (require 'pa)) _ @@(resolve 'sy/a-in) b (future (require 'pb))] @a (deliver @(resolve 'sy/a-done) 1) @b)
 (println (map (fn [p] (jolt.host/scheme-eval-string (str \"(let ((v (\" p \"))) (if (or (not v) (null? v)) 0 1))\"))) [\"jolt-load-frames\" \"jolt-form-ordinal\" \"jolt-def-ordinal-sink\" \"jolt-def-capture\" \"aot-loading-file\"])) (shutdown-agents)"
ls_check "(ls-j) loads overlapping on two threads leave no load state behind" \
  "$(ls_out "$(ls_run "$ls_p")") $(ls_out "$(ls_run "$ls_p")")" "(0 0 0 0 0) (0 0 0 0 0)"
# (ls-k) the types a caller reads off its callee's var: a changed return hint
# reaches cached callers, and reading them doesn't cost the caller its narrowing
ls_new k
echo '(ns lb) (defn f ^double [x] (double x)) (defn g [x] x)' | ls_src lb.clj
echo '(ns lc (:require [lb])) (defn r [n] (if (pos? n) (r (dec n)) n)) (defn q [] (let [a (lb/g 1)] (try (/ (lb/f a) 0) (catch ArithmeticException _ :div))))' | ls_src lc.clj
ls_p="(require 'lc) (println (lc/q))"
ls_run "$ls_p" >/dev/null
echo '(ns lb) (defn f ^double [x] (double x)) (defn g [y] (identity y))' | ls_src lb.clj
ls_1="$(ls_run "$ls_p")"
echo '(ns lb) (defn f [x] (long x)) (defn g [y] (identity y))' | ls_src lb.clj
ls_2="$(ls_run "$ls_p")"
ls_check "(ls-k) a changed return hint reaches cached callers, a changed body doesn't touch them" \
  "$(ls_out "$ls_1") $(ls_hits "$ls_1") / $(ls_out "$ls_2")" "##Inf lc / :div"
# (ls-l) only a namespace's own code can use its private macros, so they don't
# tie its callers to what it requires
ls_new l
echo '(ns la) (defn gen [] 1)' | ls_src la.clj
echo '(ns lb (:require [la])) (defmacro ^:private m [] (la/gen)) (defn v [] (m))' | ls_src lb.clj
echo '(ns lc (:require [lb])) (defn w [] (lb/v))' | ls_src lc.clj
ls_p="(require 'lc) (println (lc/w))"
ls_run "$ls_p" >/dev/null
echo '(ns la) (defn gen [] 2)' | ls_src la.clj
ls_1="$(ls_run "$ls_p")"
ls_check "(ls-l) a private macro's namespace recompiles, its callers don't" \
  "$(ls_out "$ls_1") $(ls_hits "$ls_1")" "2 lc"
# (ls-m) a tagged literal is what its reader returned: under a quote, as a
# macro's argument and as code, cached or not (values measured on the JVM). A
# value with no code of its own is made again by the reader, once per literal.
ls_new m
echo '{my/t rd/rt my/s rd/rs my/v rd/rv my/m rd/rm my/i rd/ri my/c rd/rc my/z rd/rz my/o rd/ro}' | ls_src data_readers.clj
ls_src rd.clj <<'CLJ'
(ns rd)
(deftype T [a])
(defn rt [x] [:two x])
(defn rs [x] 'clojure.core/inc)
(defn rv [x] ['(+ 1 2) x])
(defn rm [x] {:k (java.util.Date. (long x))})
(defn ri [x] (T. x))
(def calls (atom 0))
(defn rc [x] (swap! calls inc) String)
(defn rz [xs] (map identity (cons '+ xs)))
(defn ro [x] (case x v #'clojure.core/inc n (the-ns 'clojure.core) r #"a+"))
CLJ
ls_src rc.clj <<'CLJ'
(ns rc)
(defmacro arg [x] (list 'quote [(vector? x) x]))
(defmacro same [x] x)
(defn cls [x] (.getSimpleName (class x)))
(defn one [] #my/i 3)
(defmacro held [] (list 'quote [String #'clojure.core/dec (the-ns 'clojure.core)]))
(defn shared []
  (let [before @rd/calls h (held) c #my/c 1]
    [c (= [String #'clojure.core/dec (the-ns 'clojure.core)] h) (- @rd/calls before)
     #my/z [1 2] '#my/z [1 2] (#my/o v 1) '#my/o v (str #my/o n) (str '#my/o n) (re-matches #my/o r "aa")]))
(def ^{:x #my/t 1} vm 1)
(defn run []
  [#my/t 5 '#my/t 5 '[a #my/t x] (arg #my/t 5) (#my/s 0 41) #my/v 7 '#my/v 7
   (.getTime (:k '#my/m 5)) (.-a (one)) (identical? (one) (one))
   (cls '#my/i 3) (cls (same #my/i 3)) (cls (second '(a #my/i 3))) `(x #my/t 6)
   (:x (meta #'vm)) (meta ^{:x #my/t 2} [#my/t 3])])
CLJ
ls_p="(require 'rc) (prn (rc/run)) (prn (rc/shared))"
ls_want2='[java.lang.String true 0 3 (+ 1 2) 2 #'"'"'clojure.core/inc "clojure.core" "clojure.core" "aa"]'
ls_want='[[:two 5] [:two 5] [a [:two x]] [true [:two 5]] 42 [3 7] [(+ 1 2) 7] 5 3 true "T" "T" "T" (rc/x [:two 6]) [:two 1] {:x [:two 2]}]'
ls_1="$(ls_run "$ls_p")"; ls_2="$(ls_run "$ls_p")"
ls_check "(ls-m) a tagged literal is its reader's value under a quote, in a macro and as code" \
  "$(ls_out "$ls_1") / $(ls_out "$ls_2") $(ls_hits "$ls_2")" "$ls_want $ls_want2 / $ls_want $ls_want2 rc rd"
# (ls-n) a tag that a data_readers file gives to another var of the same namespace
ls_new n
echo '{my/t rd/ra}' | ls_src data_readers.clj
echo '(ns rd) (defn ra [x] [:a x]) (defn rb [x] [:b x])' | ls_src rd.clj
echo '(ns rc) (defn v [] #my/t 1)' | ls_src rc.clj
ls_p="(require 'rc) (prn (rc/v))"
ls_run "$ls_p" >/dev/null
ls_1="$(ls_run "$ls_p")"
echo '{my/t rd/rb}' | ls_src data_readers.clj
ls_2="$(ls_run "$ls_p")"
ls_check "(ls-n) a tag given to another reader is read again" \
  "$(ls_out "$ls_1") $(ls_hits "$ls_1") / $(ls_out "$ls_2")" "[:a 1] rc rd / [:b 1]"
rm -rf "$ls_root"

echo ""
echo "aot-cache smoke: $pass passed, $fails failed"
rm -rf "$cache" "$tmp" "$errlog"
[ "$fails" -eq 0 ]

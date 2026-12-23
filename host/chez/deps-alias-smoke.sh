#!/bin/sh
# deps-alias-smoke.sh — deps.edn alias + CLI semantics through the real CLI.
#
# Fixture projects live in test/chez/deps-alias/: `app` selects aliases over two
# local libs that define the same namespace at different "versions" (liba/libb),
# a third lib (libc), a stand-in jolt.time lib for the roots-autoload gate, and
# provclaim/provsquat/provgone/provmember/provmemberfail for RFC 0014 provider resolution.
# Asserts the tools.deps alias args-map keys jolt supports — :extra-deps /
# :extra-paths / :override-deps / :default-deps / :replace-deps / :replace-paths
# / :main-opts — plus multi-alias combination rules, alias visibility in `path`,
# -A composing with -M, an undeclared alias warning and being skipped, the
# java.time library autoload from the source roots, load-order-independent
# :jolt/provides resolution, and the tools.deps CLI
# surface: -X/-T exec, -Sdeps, the report options (-Spath / -Stree / -Strace /
# -Sdescribe / -P), -Scp, -Srepro, -Sverbose, the accepted-and-ignored options,
# the user deps.edn chain, :local/root jars, :git/tag + short sha, and git cache
# integrity (an interrupted or failed fetch is never trusted as a cached
# checkout).
#
# The expansion engine itself (exclusions, version selection, orphan cutting) is
# unit-tested in test/deps_expand_test.clj — see `make depsunit`.
#
# JOLT_BIN overrides the binary under test (defaults to bin/jolt source mode).
set -u
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"
JOLT="${JOLT_BIN:-bin/jolt}"
APP="$root/test/chez/deps-alias/app"
pass=0; fail=0
# Hermetic: never read the developer's real ~/.clojure/deps.edn (the chain test
# below opts back in with an explicit CLJ_CONFIG).
export JOLT_NO_USER_DEPS=1
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

check() { # label expected actual
  if [ "$2" = "$3" ]; then
    pass=$((pass+1))
  else
    fail=$((fail+1))
    echo "  FAIL: $1" >&2
    echo "    expected: $2" >&2
    echo "    got:      $3" >&2
  fi
}

run() { JOLT_PWD="$APP" JOLT_QUIET=1 "$JOLT" "$@" 2>&1 | tail -1; }
runfull() { JOLT_PWD="$APP" JOLT_QUIET=1 "$JOLT" "$@" 2>&1; }
# stdout only — for the path queries, whose answer a warning on stderr must not
# be able to displace. runall keeps every line (a tree, a describe map).
runout() { JOLT_PWD="$APP" JOLT_QUIET=1 "$JOLT" "$@" 2>/dev/null | tail -1; }
runall() { JOLT_PWD="$APP" JOLT_QUIET=1 "$JOLT" "$@" 2>/dev/null; }
# stdout+stderr with the registry diagnostics on — the RFC 0014 notes are
# JOLT_DEBUG-only, and a note that fires where its advice cannot be taken is as
# much a defect as a missing one.
rundebug() { JOLT_PWD="$APP" JOLT_QUIET=1 JOLT_DEBUG=1 "$JOLT" "$@" 2>&1; }
# stdout+stderr with the runtime's warnings on: they are opt-in (#1292), and
# runfull above runs without them.
runwarn() { JOLT_PWD="$APP" JOLT_QUIET=1 JOLT_WARNINGS=1 "$JOLT" "$@" 2>&1; }
# The separator a printed classpath (path, -Spath) is joined with and -Scp is
# split on: the platform's, as java.class.path uses — `;` on Windows.
SEP="$(JOLT_QUIET=1 "$JOLT" -e '(print java.io.File/pathSeparator)' 2>/dev/null | tail -1)"

# baseline: project deps only
check "project dep resolves (liba)" "liba A" "$(run run -m appver)"

# :extra-deps via -A adds a lib
check "-A :extra-deps adds libc" "libc C" "$(run -A:dev run -m appc)"

# without the alias the extra dep is absent (loader error, not libc C)
out="$(run run -m appc)"
[ "$out" = "libc C" ] && check "no alias => libc absent" "absent" "present" \
                      || check "no alias => libc absent" "absent" "absent"

# a dep directory with no deps.edn of its own contributes its default src path
# (the programmatic add-deps path relies on this too)
check "dep without a deps.edn defaults to src" "libnoedn NOEDN" "$(run -A:noedn run -m appnoedn)"

# :override-deps replaces the coordinate wherever the lib appears
check "-A :override-deps swaps liba for libb" "liba B" "$(run -A:vb run -m appver)"

# :default-deps fills a nil coordinate
check "-A :default-deps fills nil coordinate" "libc C" "$(run -A:defd run -m appc)"

# :replace-deps: the project deps map is replaced (libc in, liba gone)
check "-A :replace-deps keeps libc" "libc C" "$(run -A:bare run -m appc)"
out="$(run -A:bare run -m appver 2>&1)"
[ "$out" = "liba A" ] && check ":replace-deps drops project deps" "dropped" "kept" \
                      || check ":replace-deps drops project deps" "dropped" "dropped"

# :replace-paths: project paths replaced (dev present, src gone)
out="$(run -A:rp path)"
case "$out" in
  *"$APP/src"*) check ":replace-paths drops src" "no src in path" "$out" ;;
  *"$APP/dev"*) check ":replace-paths drops src" ok ok ;;
  *) check ":replace-paths drops src" "dev in path" "$out" ;;
esac

# path honors -A aliases (extra-paths + extra-dep roots visible)
out="$(run -A:dev path)"
case "$out" in
  *"$APP/dev"*libc*|*libc*"$APP/dev"*) check "-A path lists alias roots" ok ok ;;
  *) check "-A path lists alias roots" "dev+libc in path" "$out" ;;
esac

# multi-alias :extra-paths append distinct (dev listed once)
out="$(run -A:dev:dev2 path)"
n="$(printf '%s' "$out" | tr "$SEP" '\n' | grep -c "^$APP/dev$")"
check "multi-alias extra-paths distinct" "1" "$n"

# Path order matches `clojure -Spath`: the aliases' :extra-paths (in selection
# order), then the project's :paths — or an alias's :replace-paths, which
# :extra-paths still precedes — then the dep roots. own_paths keeps only the
# project's own directories; a :local/root dep root is under "$APP/../".
own_paths() { run "$@" path | tr "$SEP" '\n' | grep -E "^$APP/[a-z0-9]+\$" | tr '\n' ' ' | sed 's/ $//'; }
check "extra-paths precede the project paths" "$APP/dev $APP/extra $APP/src" \
      "$(own_paths -A:dev2)"
check "extra-paths follow alias selection order" "$APP/shadow $APP/dev $APP/src" \
      "$(own_paths -A:shadow:dev)"
check "extra-paths precede replace-paths" "$APP/shadow $APP/dev" \
      "$(own_paths -A:rp:shadow)"

# and the order is load-bearing: shadow/appmain.clj and src/appmain.clj both
# define `appmain`, and the loader takes the first root that has it.
check "no alias => the project's own copy loads" "main1" "$(run run -m appmain)"
check ":extra-paths shadow the project's paths" "shadowed" "$(run -A:shadow run -m appmain)"

# :main-opts last-wins across aliases
check "multi-alias main-opts last-wins" "main2" "$(run -M:m1:m2)"

# -A composes with -M (deps from -A, main from -M)
check "-A composes with -M" "main1" "$(run -A:dev -M:m1)"

# an undeclared alias warns and is skipped, like tools.deps — an editor sends a
# fixed alias set (Calva's `-A:test:dev`) and a project that happens not to
# declare one of them still has a classpath, and a program, to run.
out="$(runfull -A:nope path)"
case "$out" in
  *undeclared*) check "undeclared alias warns" ok ok ;;
  *) check "undeclared alias warns" "undeclared-alias warning" "$(printf '%s' "$out" | head -1)" ;;
esac
check "undeclared alias still resolves the project" "$(runout path)" "$(runout -A:nope path)"
check "undeclared alias keeps the declared ones" "$(runout -A:dev path)" "$(runout -A:nope:dev path)"
check "undeclared alias still runs the program" "liba A" "$(run -A:nope run -m appver)"
JOLT_PWD="$APP" JOLT_QUIET=1 "$JOLT" -A:nope path >/dev/null 2>&1
check "undeclared alias exits 0" "0" "$?"

# -Spath — the clj CLI's "print the classpath and run nothing" option (what an
# editor asks with). The alias-selecting forms still count, in either order.
check "-Spath prints the roots" "$(runout path)" "$(runout -Spath)"
check "-A:alias -Spath sees the alias" "$(runout -A:dev path)" "$(runout -A:dev -Spath)"
check "-Spath -A:alias sees the alias" "$(runout -A:dev path)" "$(runout -Spath -A:dev)"
check "-Spath -M:alias sees the alias" "$(runout -A:dev path)" "$(runout -Spath -M:dev)"
check "-Spath -X:alias sees the alias" "$(runout -A:dev path)" "$(runout -Spath -X:dev)"
check "-Spath -Sdeps sees the extra map" "$(runout -A:dev path)" \
      "$(runout -Spath -Sdeps '{:aliases {:inj {:extra-paths ["dev"] :extra-deps {local/libc {:local/root "../libc"}}}}}' -A:inj)"
# -T replaces the project basis, so its -Spath answer does too
out="$(runout -Spath -T:xtool)"
case "$out" in
  *"$APP/src"*) check "-Spath -T replaces the project basis" "no src in path" "$out" ;;
  *tooldep*)    check "-Spath -T replaces the project basis" ok ok ;;
  *)            check "-Spath -T replaces the project basis" "tooldep in path" "$out" ;;
esac
# and nothing runs: no :main-opts, no :exec-fn, no task, no REPL
out="$(runfull -Spath -M:m1)"
case "$out" in
  *main1*) check "-Spath -M runs no program" "no program output" "$out" ;;
  *) check "-Spath -M runs no program" ok ok ;;
esac
out="$(runfull -Spath -X:xbuild)"
case "$out" in
  *exec:*) check "-Spath -X runs no exec-fn" "no exec output" "$out" ;;
  *) check "-Spath -X runs no exec-fn" ok ok ;;
esac
check "-Spath with an undeclared alias still answers" "$(runout -A:dev path)" \
      "$(runout -A:dev:nope -Spath)"

# -Sdescribe — the environment as an edn map, without resolving any dependency
out="$(runall -Sdescribe)"
case "$out" in
  *":config-project \"$APP/deps.edn\""*) check "-Sdescribe names the project deps.edn" ok ok ;;
  *) check "-Sdescribe names the project deps.edn" ":config-project entry" "$out" ;;
esac
out="$(runall -A:dev -Sdescribe -A:dev2)"
case "$out" in
  *":aliases [:dev :dev2]"*) check "-Sdescribe reports the selected aliases" ok ok ;;
  *) check "-Sdescribe reports the selected aliases" ":aliases [:dev :dev2]" "$out" ;;
esac

# -Stree — the dependency tree, tools.deps format: top deps unprefixed, the deps
# they pull in indented under them with a `.`
out="$(runall -Stree)"
case "$out" in
  "local/liba "*) check "-Stree prints the top dep" ok ok ;;
  *) check "-Stree prints the top dep" "local/liba <coord>" "$out" ;;
esac
out="$(runall -A:dev -Stree)"
case "$out" in
  *"local/libc "*) check "-Stree sees the alias's deps" ok ok ;;
  *) check "-Stree sees the alias's deps" "local/libc in the tree" "$out" ;;
esac
# a transitive dep hangs under the dep that pulled it in
mkdir -p "$tmp/treeproj/src" "$tmp/treeparent/src" "$tmp/treechild/src"
printf '{:paths ["src"]}\n' > "$tmp/treechild/deps.edn"
printf '{:paths ["src"] :deps {local/treechild {:local/root "../treechild"}}}\n' > "$tmp/treeparent/deps.edn"
printf '{:paths ["src"] :deps {local/treeparent {:local/root "../treeparent"}}}\n' > "$tmp/treeproj/deps.edn"
out="$(JOLT_PWD="$tmp/treeproj" JOLT_QUIET=1 "$JOLT" -Stree 2>/dev/null)"
case "$out" in
  "local/treeparent "*"
  . local/treechild "*) check "-Stree indents a transitive dep" ok ok ;;
  *) check "-Stree indents a transitive dep" "child under parent" "$out" ;;
esac

# -Sgraph — the same resolution as -Stree, rendered as the indented graph
# grenadine's --expand prints. It answers "what does this depend on", where
# -Stree answers "how did the resolution get here", so the losing candidates
# -Stree marks `X` are absent and a shared library is expanded once.
out="$(runall -Sgraph)"
case "$out" in
  *"── local/liba "*) check "-Sgraph prints the top dep" ok ok ;;
  *) check "-Sgraph prints the top dep" "a branch naming local/liba" "$out" ;;
esac
out="$(runall -A:dev -Sgraph)"
case "$out" in
  *"── local/libc "*) check "-Sgraph sees the alias's deps" ok ok ;;
  *) check "-Sgraph sees the alias's deps" "local/libc in the graph" "$out" ;;
esac
# a transitive dep hangs under the dep that pulled it in, indented by the
# connector rather than by -Stree's two spaces
out="$(JOLT_PWD="$tmp/treeproj" JOLT_QUIET=1 "$JOLT" -Sgraph 2>/dev/null)"
case "$out" in
  *"── local/treeparent "*"
    └── local/treechild "*) check "-Sgraph indents a transitive dep" ok ok ;;
  *) check "-Sgraph indents a transitive dep" "child under parent" "$out" ;;
esac
# A library reached twice is expanded ONCE: the second parent shows it marked
# rather than repeating the subtree, which is what keeps a wide graph readable.
mkdir -p "$tmp/gshare/src"
printf '{:paths ["src"] :deps {local/treeparent {:local/root "../treeparent"}\n
                               local/treechild {:local/root "../treechild"}}}\n' \
  > "$tmp/gshare/deps.edn"
out="$(JOLT_PWD="$tmp/gshare" JOLT_QUIET=1 "$JOLT" -Sgraph 2>/dev/null)"
case "$out" in
  *"local/treechild "*"(already shown)"*) check "-Sgraph expands a shared dep once" ok ok ;;
  *) check "-Sgraph expands a shared dep once" "treechild marked (already shown)" "$out" ;;
esac
# -Stree is NOT the same rendering — the two answer different questions and the
# tools.deps one is what `clojure -Stree` prints, so it stays byte-for-byte.
case "$(runall -Stree)" in
  *"──"*) check "-Stree keeps the tools.deps format" "no box-drawing connectors" "$(runall -Stree)" ;;
  *) check "-Stree keeps the tools.deps format" ok ok ;;
esac
# Both take the aliases around them, like every other report option. Compared
# against the EXPECTED text rather than against each other: two empty outputs
# are equal, so an -Sgraph that printed nothing would pass a side-by-side.
before="$(runall -A:dev -Sgraph | tr '\n' ' ' | sed 's/ $//')"
after="$(runall -Sgraph -A:dev | tr '\n' ' ' | sed 's/ $//')"
case "$before" in
  *"── local/libc "*) check "-Sgraph takes the aliases after it" ok ok ;;
  *) check "-Sgraph takes the aliases after it" "local/libc in the graph" "$before" ;;
esac
check "-Sgraph takes the aliases before it" "$before" "$after"

# accepted-and-ignored options don't change the answer or fail
check "-Sforce is accepted" "$(runout path)" "$(runout -Sforce -Spath)"
check "-Sthreads N is accepted" "$(runout path)" "$(runout -Sthreads 4 -Spath)"
check "-J is accepted (no JVM to pass it to)" "$(runout path)" "$(runout -J-Xmx512m -Spath)"

# -Sverbose says where deps come from — on stderr, so stdout stays the answer
check "-Sverbose leaves stdout alone" "$(runout path)" "$(runout -Sverbose -Spath)"
out="$(JOLT_PWD="$APP" JOLT_QUIET=1 "$JOLT" -Sverbose -Spath 2>&1 >/dev/null)"
case "$out" in
  *project_deps*gitlibs_dir*) check "-Sverbose reports the deps environment" ok ok ;;
  *) check "-Sverbose reports the deps environment" "env lines on stderr" "$out" ;;
esac

# -P resolves everything and runs nothing
check "-P prints nothing" "" "$(runout -P)"
out="$(runfull -P -M:m1)"
case "$out" in
  *main1*) check "-P runs no program" "no program output" "$out" ;;
  *) check "-P runs no program" ok ok ;;
esac

# -Sdescribe answers from the deps.edn files alone: a project whose dependency
# can't be fetched still describes, so an editor can ask cheaply and offline.
mkdir -p "$tmp/baddep/src"
cat > "$tmp/baddep/deps.edn" <<'EOF'
{:paths ["src"]
 :deps {local/nope {:git/url "file:///nonexistent-jolt-smoke-repo"
                    :git/sha "0000000000000000000000000000000000000000"}}}
EOF
JOLT_PWD="$tmp/baddep" JOLT_QUIET=1 "$JOLT" -Sdescribe >/dev/null 2>&1
check "-Sdescribe resolves no dependencies" "0" "$?"

# -Scp — these roots, no expansion. The unfetchable dep above proves the
# expansion is skipped rather than merely overridden.
check "-Scp replaces the roots" "/a$SEP/b" "$(runout -Scp "/a$SEP/b" -Spath)"
check "-Scp round-trips a recorded classpath" "$(runout -A:dev path)" \
      "$(runout -Scp "$(runout -A:dev path)" -Spath)"
# A printed classpath is joined as java.class.path is, which lists the same
# roots and then jolt's own: on Windows `:` would cut every C:\ root in two.
out="$(runout -A:dev path)"
case "$(runout -A:dev -e '(print (System/getProperty "java.class.path"))')" in
  "$out$SEP"*) check "path is joined as java.class.path is" ok ok ;;
  *) check "path is joined as java.class.path is" "java.class.path starting $out$SEP" \
           "$(runout -A:dev -e '(print (System/getProperty "java.class.path"))')" ;;
esac
check "-Scp expands no dependencies" "/a" \
      "$(JOLT_PWD="$tmp/baddep" JOLT_QUIET=1 "$JOLT" -Scp /a -Spath 2>/dev/null)"
# …and the deps.edn is still read, so an alias's :main-opts still run — against
# the given roots, which is the point: a recorded classpath drives a run offline
check "-Scp keeps the deps.edn main-opts" "main1" \
      "$(run -Scp "$APP/src" -M:m1)"
cat > "$tmp/baddep/src/badmain.clj" <<'EOF'
(ns badmain)
(defn -main [& _] (println "ran off the given roots"))
EOF
check "-Scp runs a program with the deps unfetched" "ran off the given roots" \
      "$(JOLT_PWD="$tmp/baddep" JOLT_QUIET=1 "$JOLT" -Scp "$tmp/baddep/src" run -m badmain 2>&1 | tail -1)"

# -Strace writes the expansion to trace.edn beside the deps.edn, and runs nothing
rm -f "$APP/trace.edn"
out="$(runfull -A:dev -Strace)"
case "$out" in
  *"Wrote $APP/trace.edn"*) check "-Strace says where it wrote" ok ok ;;
  *) check "-Strace says where it wrote" "Wrote …/trace.edn" "$out" ;;
esac
if [ -f "$APP/trace.edn" ]; then
  check "-Strace logs the expansion" "libc" \
        "$("$JOLT" -e "(let [t (read-string (slurp \"$APP/trace.edn\"))]
                         (println (some #(when (= 'local/libc (:lib %)) (name (:lib %)))
                                        (:log t))))" 2>/dev/null | tail -1)"
  check "-Strace records the version map" "true" \
        "$("$JOLT" -e "(println (contains? (read-string (slurp \"$APP/trace.edn\")) :vmap))" 2>/dev/null | tail -1)"
else
  fail=$((fail+2)); echo "  FAIL: -Strace wrote no trace.edn" >&2
fi
rm -f "$APP/trace.edn"

# an -S option jolt doesn't have says so, rather than reading as a bad task name
out="$(runfull -Sman)"
case "$out" in
  *"unsupported option: -Sman"*) check "unknown -S option is named as one" ok ok ;;
  *) check "unknown -S option is named as one" "unsupported-option error" "$(printf '%s' "$out" | head -1)" ;;
esac

# java.time library autoload: an unrequired java.time.ZoneId reference loads
# jolt.time from the source roots (the :time alias adds the stand-in lib)
check "java.time library autoloads from roots" "fixture-zone:UTC" "$(run -A:time run -m appzone)"

# ...and the DOT form of the same static call autoloads too. jolt evaluates the
# class name to a class token, so (. Class method args) arrives as a method call
# on that token; anything Class itself does not answer is a static of the class it
# names, and routing it that way is what picks up the autoload. Without it the
# form threw "No matching method of for class" unless an earlier slash-form call
# had already loaded the library — time-literals' data readers, (. LocalDate parse
# x), are written in this form and so could not read at all.
check "the dot form of a static autoloads too" "fixture-zone:UTC" "$(run -A:time run -m appzonedot)"

# ...and so does CONSTRUCTING a library class through an imported simple name.
# host-new does attempt the autoload, but the java.time library's name list is
# hand-maintained and had drifted from what the library actually registers:
# DateTimeFormatterBuilder was missing, so the fully-qualified form autoloaded and
# the imported simple name did not. malli's transform.cljc builds one that way.
check "constructing a library class autoloads" "fixture-builder" "$(run -A:time run -m appzonector)"

# A dependency's claim on a class the runtime now provides — the shape every
# project pinned to an older release of a library meets after the runtime
# grows that class (java.util.zip, jolt#916) — is dropped with a warning that
# names the library, not refused: the runtime's class answers, and the
# library's other claims still autoload it. Refusing made a jolt upgrade fail
# every such project at resolution with nothing the project could change.
out="$(runwarn -A:prov3 run -m appprovstale)"
check "a stale claim is dropped and the runtime's class answers" "crc:891568578 stale-skf:x"       "$(printf '%s\n' "$out" | tail -1)"
case "$out" in
  *"provstale.install claims java.util.zip.CRC32, which this jolt provides"*"upgrade"*)
    check "the dropped claim is reported, naming the library" ok ok ;;
  *) check "the dropped claim is reported, naming the library" "warning naming provstale.install and java.util.zip.CRC32" "$(printf '%s' "$out" | head -2)" ;;
esac
# ...and only when asked: by default the runtime writes nothing to the
# program's stderr, and the program still runs the same.
out="$(runfull -A:prov3 run -m appprovstale)"
check "a stale claim says nothing without JOLT_WARNINGS" "crc:891568578 stale-skf:x" "$out"

# A library can't claim a class the runtime provides, but it can claim members
# it adds to one, as Class#member (jolt#2421: jolt-lang/time adds
# TimeZone.getDisplayName to core's TimeZone). A miss on a claimed method, with
# or without a hint, or on a claimed static loads the library and looks again.
# A claimed member it never registers is still an ordinary miss, the second
# time as well, and member claims raise no stale-claim warning.
out="$(runwarn -A:prov4 run -m appprovmember)"
check "a claimed member of a runtime class loads its library" \
      "provmember-loaded pm:UTC pm:UTC! 7 No matching field found: getNeverName for class java.util.TimeZone No matching field found: getNeverName for class java.util.TimeZone" \
      "$(printf '%s' "$out" | tr '\n' ' ' | sed 's/ $//')"
check "a claimed static of a runtime class loads its library" \
      "provmember-loaded 7 pm:UTC" \
      "$(runall -A:prov4 run -m appprovstatic | tr '\n' ' ' | sed 's/ $//')"
check "a claimed static of a runtime class with no statics loads its library" \
      "provmember-loaded 8" \
      "$(runall -A:prov4 run -m appprovbare | tr '\n' ' ' | sed 's/ $//')"
check "a claimed static of a class another library provides loads its library" \
      "9" "$(runall -A:prov6 run -m appprovshared | tail -1)"
# A provider that throws while loading: the first call gets its error, and every
# later miss of its members names the library as failed, as a failed class
# provider is. Those used to read as members the class doesn't have.
check "a claimed member's failed provider is reported every time" \
      "install-error failed-to-load failed-to-load failed-to-load" \
      "$(runall -A:prov5 run -m appprovmemberfail | tr '\n' ' ' | sed 's/ $//')"
check "threads that waited on a claimed member's failed provider are told" \
      "0 ordinary misses" "$(runall -A:prov5 run -m appprovmemberwait | tail -1)"

# Off the roots the reference reports that nothing provides the class — and
# deliberately does NOT name a library (RFC 0014). Which library supplies
# java.time is not the runtime's to say, and a caller may write the shim
# themselves; naming one would put the removed coupling back as a string.
out="$(runfull run -m appzone)"
case "$out" in
  *"No dependency provides"*) check "library miss reports no provider" ok ok ;;
  *) check "library miss reports no provider" "message saying no dependency provides it" "$(printf '%s' "$out" | head -1)" ;;
esac
# The first line only: the traceback below it carries absolute paths, and this
# checkout lives under a directory called jolt-lang.
case "$(printf '%s' "$out" | head -1)" in
  *jolt-lang/*) check "library miss names no library" "no library named" "$(printf '%s' "$out" | head -1)" ;;
  *) check "library miss names no library" ok ok ;;
esac

# RFC 0014 provider resolution is a property of the GRAPH, not of compile order
# (jolt#914). provclaim declares java.security.Signature; provsquat declares
# javax.crypto.Mac and its install namespace registers Signature too, without
# declaring it. Autoloading a provider only on a registry MISS meant the
# undeclared registration pre-empted the claimer whenever the Mac reference came
# first — same deps.edn, two answers, and no diagnostic. Both orders must resolve
# Signature to the library that declares it.
check "the declared provider resolves a claimed class" "claimer-sig:SHA256withECDSA" \
      "$(run -A:prov run -m appprovsig)"
out="$(runall -A:prov run -m appprovmac)"
check "a squatting registration does not pre-empt the claimer" \
      "squatter-mac:HmacSHA256 claimer-sig:SHA256withECDSA claimer-sig:SHA256withECDSA claimer-sig-ctor squatter-extra" \
      "$(printf '%s' "$out" | tr '\n' ' ' | sed 's/ $//')"
# ...and in the other order, where the claimer is already loaded when the
# squatter's install namespace runs, the late registration is dropped rather than
# allowed to win by being last.
# The last line is the additive half: a MEMBER the provider's shim does not
# answer is not a substitution and still registers, the same posture
# class-extensions.ss takes. The claim is authority over what the provider
# implements, not a reservation on the name.
check "a late squatting registration does not take the class over" \
      "claimer-sig:a squatter-mac:b claimer-sig:c squatter-extra" \
      "$(runall -A:prov run -m appprovboth | tr '\n' ' ' | sed 's/ $//')"
# The drop is reported: the library asked for something it did not get, and the
# symptom would otherwise surface somewhere else entirely.
out="$(runwarn -A:prov run -m appprovboth)"
case "$out" in
  *"dropping a registration for java.security.Signature"*)
    check "the dropped registration is reported" ok ok ;;
  *) check "the dropped registration is reported" "a warning naming the dropped class" \
           "$(printf '%s' "$out" | head -2)" ;;
esac
# The guard is about classes ANOTHER dependency declares. A provider's own
# declared class still resolves to it.
check "a provider still registers what it declares" "squatter-mac:HmacSHA256" \
      "$(run -A:prov run -m appprovsquat)"
# The runtime's own base tier is EXTENDED, not owned: jolt.time.base declares
# java.time.Instant and implements parse, and jolt-lang/time adds a
# DateTimeFormatter arm to members exactly like it. Treating a shipped provider's
# claim as authority over the library that completes it cost the tick suite five
# parse tests to "dropping a registration for LocalDate/from". What jolt ships
# claims the NAME; RFC 0014's guard is about two DEPENDENCIES disagreeing.
check "a library registers over the base tier" \
      "claimer-sig:x claimer-instant" \
      "$(runall -A:prov run -m appprovbase | tr '\n' ' ' | sed 's/ $//')"
# Holding a registration is a wait for the claimer, not a veto. provgone declares
# java.security.KeyPairGenerator and ships no install namespace, so its claim
# settles without ever registering anything — and provsquat's held registration for
# that class has to be released rather than lost with the provider.
check "a provider that never loads releases what it held" \
      "squatter-mac:HmacSHA256 squatter-kpg:RSA" \
      "$(runall -A:prov run -m appprovgone | tr '\n' ' ' | sed 's/ $//')"

# A library that comes in through jolt.deps/add-deps brings its :jolt/provides
# along, the same as one in deps.edn (jolt#1600). From a directory with no
# deps.edn, the class autoloads provclaim.install on first reference.
mkdir -p "$tmp/addprov"
cat > "$tmp/addprov/probe.clj" <<EOF
((requiring-resolve 'jolt.deps/add-deps) '{:deps {local/provclaim {:local/root "$root/test/chez/deps-alias/provclaim"}}})
(prn (try (java.security.Signature/getInstance "RSA") (catch Throwable e (ex-message e))))
EOF
check "add-deps installs the added library's :jolt/provides" '"claimer-sig:RSA"' \
      "$(JOLT_PWD="$tmp/addprov" JOLT_QUIET=1 "$JOLT" "$tmp/addprov/probe.clj" 2>&1 | tail -1)"
# Threads that reach a provided class while another thread is still autoloading
# its provider wait for that load, as JVM threads wait for a class being
# initialized. They used to see the claim already taken and the class not yet
# registered, and all but the first got the message for a class nobody provides.
# A class the provider declares and never registers still misses, on every thread.
# The install namespace waits until all eight have started; how many of them
# actually reach the class during the load does not change the answer.
mkdir -p "$tmp/slowprov"
cat > "$tmp/slowprov/probe.clj" <<EOF
((requiring-resolve 'jolt.deps/add-deps) '{:deps {local/provslow {:local/root "$root/test/chez/deps-alias/provslow"}}})
(def started (java.util.concurrent.CountDownLatch. 8))
(let [fs (doall (for [_ (range 8)] (future (.countDown started) (try (provslow.Clock/now) (catch Throwable e :miss)))))
      gs (doall (for [_ (range 4)] (future (try (provslow.Missing/now) (catch Throwable e (ex-message e))))))]
  (prn (frequencies (map deref fs)))
  (prn (distinct (map deref gs))))
(shutdown-agents)
EOF
out="$(JOLT_PWD="$tmp/slowprov" JOLT_QUIET=1 "$JOLT" "$tmp/slowprov/probe.clj" 2>&1 | tail -2)"
check "concurrent first use of a provided class waits for its provider" \
      '{"slow-clock" 8} ("Unknown class provslow.Missing")' \
      "$(printf '%s' "$out" | tr '\n' ' ' | sed 's/ $//')"
# ...and they wait for the registrations held against the provider's claim too,
# when the class only arrives through those. provheld.extend registers
# provheld.Clock before its provider loads, so the registrations are held and
# replayed when the claim settles. The waiters used to wake when the install
# namespace finished, find the held list already taken by the claimer, and look
# again while it was still replaying: seven of eight missed. jolt-lang/time
# reaches java.time.Instant this way.
mkdir -p "$tmp/heldprov"
cat > "$tmp/heldprov/probe.clj" <<EOF
((requiring-resolve 'jolt.deps/add-deps) '{:deps {local/provheld {:local/root "$root/test/chez/deps-alias/provheld"}}})
(require 'provheld.extend)
(def started (java.util.concurrent.CountDownLatch. 8))
(let [fs (doall (for [_ (range 8)] (future (.countDown started) (try (provheld.Clock/now) (catch Throwable e :miss)))))]
  (prn (frequencies (map deref fs))))
(shutdown-agents)
EOF
check "concurrent first use of a class only held registrations supply waits for their replay" \
      '{"held-clock" 8}' \
      "$(JOLT_PWD="$tmp/heldprov" JOLT_QUIET=1 "$JOLT" "$tmp/heldprov/probe.clj" 2>&1 | tail -1)"
# ...and when a plain require loaded the install namespace before the first use,
# so there is no load to wait on. The claimer replays, and the others used to
# find the held list taken and look again at once: they missed the class, or
# found it holding the fillers but not now yet ("No matching field or method").
mkdir -p "$tmp/heldprov2"
cat > "$tmp/heldprov2/probe.clj" <<EOF
((requiring-resolve 'jolt.deps/add-deps) '{:deps {local/provheld {:local/root "$root/test/chez/deps-alias/provheld"}}})
(require 'provheld.extend)
(require 'provheld.install)
(def started (java.util.concurrent.CountDownLatch. 8))
(let [fs (doall (for [_ (range 8)] (future (.countDown started) (.await started) (try (provheld.Clock/now) (catch Throwable e :miss)))))]
  (prn (frequencies (map deref fs))))
(shutdown-agents)
EOF
check "concurrent first use after a plain require of the install namespace waits for the replay" \
      '{"held-clock" 8}' \
      "$(JOLT_PWD="$tmp/heldprov2" JOLT_QUIET=1 "$JOLT" "$tmp/heldprov2/probe.clj" 2>&1 | tail -1)"
# An install namespace that fails while several threads wait on its load runs
# once: the threads that waited get the provider's failure, not a run of the
# namespace each (the loader's rollback left it free to load again, and every
# waiter loaded it).
mkdir -p "$tmp/failprov"
cat > "$tmp/failprov/probe.clj" <<EOF
((requiring-resolve 'jolt.deps/add-deps) '{:deps {local/provfail {:local/root "$root/test/chez/deps-alias/provfail"}}})
(def runs (atom 0))
(def started (java.util.concurrent.CountDownLatch. 8))
(let [fs (doall (for [_ (range 8)]
                  (future (.countDown started)
                          (try (provfail.Clock/now)
                               (catch Throwable e
                                 (let [m (ex-message e)]
                                   (cond (re-find #"failed to load .*provfail.install broke" m) :failed
                                         (re-find #"Syntax error macroexpanding at .provfail/install" m) :raised
                                         :else m)))))))
      rs (mapv deref fs)]
  (prn @runs (into (sorted-map) (frequencies rs))))
(shutdown-agents)
EOF
check "a provider failing while threads wait on its load runs once" \
      '1 {:failed 7, :raised 1}' \
      "$(JOLT_PWD="$tmp/failprov" JOLT_QUIET=1 "$JOLT" "$tmp/failprov/probe.clj" 2>&1 | tail -1)"
# Work an install namespace starts waits for that namespace's load like any
# other context, and gets the class when the load is done: provself's `bg`
# future, provfib's `bg` fiber. Work the load then BLOCKS on (a top-level deref
# or join) would wait for the load while the load waits for it, the JVM's
# class-initialization deadlock: the loader follows the load through what it is
# blocked on, and the work's wait raises at once. The load watchdog is off, so
# a missed cycle hangs until `bounded` kills it and the check fails; each
# provider is reached through a class miss and through a plain require.
bounded() { # secs cmd... -- run cmd, killed after secs (a hang fails, it does not wedge the gate)
  secs=$1; shift
  "$@" & bpid=$!
  ( sleep "$secs"; kill -9 "$bpid" ) >/dev/null 2>&1 & bwatch=$!
  wait "$bpid"; bst=$?
  kill "$bwatch" 2>/dev/null
  return $bst
}
selfprov_probe() { # provider-dir require-form class ns waited-var join
  cat <<EOF
((requiring-resolve 'jolt.deps/add-deps) '{:deps {local/$1 {:local/root "$root/test/chez/deps-alias/$1"}}})
(require '[jolt.fibers :as f])
@(future 1)
$2
(prn ($3/now))
(prn ($6 @(resolve '$4/bg)))
(prn (boolean (re-find #"^Deadlocked load: .* is about to wait on the load of $4 \(held by .*\), and .* waits on $7" @(resolve '$4/$5))))
(shutdown-agents)
EOF
}
mkdir -p "$tmp/selfprov"
for how in miss require; do
  if [ "$how" = require ]; then req="(require 'provself.install)"; else req=""; fi
  selfprov_probe provself "$req" provself.Clock provself.install from-future deref "a future" > "$tmp/selfprov/$how.clj"
  out="$(JOLT_LOAD_WAIT_LIMIT_SECS=0 JOLT_PWD="$tmp/selfprov" JOLT_QUIET=1 bounded 120 "$JOLT" "$tmp/selfprov/$how.clj" 2>&1 | tail -3)"
  check "an install namespace's futures wait for its load; a deref'd one raises ($how)" \
        '"self-clock" "self-clock" true' \
        "$(printf '%s' "$out" | tr '\n' ' ' | sed 's/ $//')"
  if [ "$how" = require ]; then req="(require 'provfib.install)"; else req=""; fi
  selfprov_probe provfib "$req" provfib.Tick provfib.install from-fiber f/join "a fiber it joins" > "$tmp/selfprov/fib-$how.clj"
  out="$(JOLT_LOAD_WAIT_LIMIT_SECS=0 JOLT_PWD="$tmp/selfprov" JOLT_QUIET=1 bounded 120 "$JOLT" "$tmp/selfprov/fib-$how.clj" 2>&1 | tail -3)"
  check "an install namespace's fibers wait for its load; a joined one raises ($how)" \
        '"fib-tick" "fib-tick" true' \
        "$(printf '%s' "$out" | tr '\n' ' ' | sed 's/ $//')"
done
# Adding a library the project already resolved must not claim its classes a
# second time: once provclaim.install has registered Signature, a fresh claim
# reads as one on a class "this jolt provides" and warns about a stale library.
out="$(runwarn -A:prov -e "(jolt.deps/add-deps '{:deps {local/provclaim {:local/root \"../provclaim\"}}}) (prn (java.security.Signature/getInstance \"RSA\")) (jolt.deps/add-deps '{:deps {local/provclaim {:local/root \"../provclaim\"}}}) (prn :done)")"
check "re-adding a resolved provider claims nothing twice" '"claimer-sig:RSA" :done' \
      "$(printf '%s' "$out" | tr '\n' ' ' | sed 's/ $//')"
# The runtime judges each class, so the same install namespace re-added under
# another coordinate must not re-claim what it already registered either.
out="$(runwarn -A:prov -e "(prn (java.security.Signature/getInstance \"RSA\")) (jolt.deps/add-deps '{:deps {other/provclaim {:local/root \"../provclaim\"}}}) (prn :done)")"
check "re-adding a provider under another coordinate claims nothing twice" '"claimer-sig:RSA" :done' \
      "$(printf '%s' "$out" | tr '\n' ' ' | sed 's/ $//')"
# ...and the one-provider-per-class rule covers what add-deps brings in: a
# library claiming a class the project's deps already provide is refused, naming
# both claimants.
mkdir -p "$tmp/provrival/src"
printf '{:paths ["src"] :jolt/provides {provrival.install ["java.security.Signature"]}}\n' > "$tmp/provrival/deps.edn"
out="$(runfull -A:prov -e "(try (jolt.deps/add-deps '{:deps {local/provrival {:local/root \"$tmp/provrival\"}}}) (catch Throwable e (println (ex-message e))))")"
case "$out" in
  *"both claim to provide the host class java.security.Signature"*"local/provclaim"*"local/provrival"*)
    check "add-deps refuses a second provider for a class" ok ok ;;
  *) check "add-deps refuses a second provider for a class" "a conflict naming both claimants" \
           "$(printf '%s' "$out" | tail -2)" ;;
esac
# A refused add-deps changes nothing: the library's roots stay off the loader,
# so its namespaces don't half-load with its classes unregistered.
out="$(runfull -A:prov -e "(try (jolt.deps/add-deps '{:deps {local/provrival {:local/root \"$tmp/provrival\"}}}) (catch Throwable _)) (prn (boolean (some #(clojure.string/includes? % \"provrival\") (jolt.host/source-roots))))")"
check "a refused add-deps adds no roots" false "$(printf '%s' "$out" | tail -1)"

# A provider reached from ANOTHER provider's install namespace is still its own
# (jolt#926). provnest declares javax.crypto.Cipher and requires provinner.install,
# which declares and registers java.security.KeyFactory. Marking the whole load
# with the OUTER provider left KeyFactory owned by nobody, so the app's squatting
# registration was accepted instead of dropped — jolt#914 one level down.
check "a nested provider owns the class it declares" \
      "outer-cipher:AES inner-kf:RSA" \
      "$(runall -A:prov2 run -m appprovnest | tr '\n' ' ' | sed 's/ $//')"
out="$(rundebug -A:prov2 run -m appprovnest)"
case "$out" in
  *"provnest.install registers java.security.KeyFactory"*)
    check "the nested registration is not blamed on the outer provider" \
          "no note naming provnest.install" \
          "$(printf '%s' "$out" | grep 'without declaring it' | head -1)" ;;
  *) check "the nested registration is not blamed on the outer provider" ok ok ;;
esac

# The undeclared-registration note is advice: declare the class in :jolt/provides.
# It fires for a class nothing implements and nothing declares...
# ...even when a user type in the same process happens to share its simple name:
# a deftype writes the host ctor table, a defrecord that table AND the statics
# one (its `create`), and both are keyed under the bare name as well as the
# qualified one, so recording either as the RUNTIME's would silence the note for
# an unrelated class. KeyStore is preceded by a deftype and MessageDigest by a
# defrecord, so the ctor half of that fails on its own.
out="$(rundebug -A:prov run -m appprovsquat)"
case "$out" in
  *"registers java.security.KeyStore without declaring it"*)
    check "an undeclared registration is reported" ok ok ;;
  *) check "an undeclared registration is reported" "a note naming java.security.KeyStore" \
           "$(printf '%s' "$out" | grep 'without declaring it' | head -1)" ;;
esac
case "$out" in
  *"registers java.security.MessageDigest without declaring it"*)
    check "a user type of the same simple name does not silence the note" ok ok ;;
  *) check "a user type of the same simple name does not silence the note" \
           "a note naming java.security.MessageDigest" \
           "$(printf '%s' "$out" | grep 'MessageDigest' | head -1)" ;;
esac
# ...and not for one the RUNTIME implements, where register-class-provider! refuses
# the claim the note asks for and extending the class member by member at install
# is the only route there is (jolt#926).
case "$out" in
  *"java.util.Base64 without declaring it"*)
    check "no note where the declaration would be refused" \
          "no note naming java.util.Base64" \
          "$(printf '%s' "$out" | grep 'without declaring it' | head -1)" ;;
  *) check "no note where the declaration would be refused" ok ok ;;
esac

# io/resource answers an ABSOLUTE file: URL for a file on a source root, like the
# JVM classloader. The roots here are relative ("./src"), and "file:./src/x" is
# not a valid absolute URL — Selmer stores the URL from (io/resource "templates/…")
# and resolves template names against it, which threw MalformedURLException
# "no protocol" off the relative form.
check "io/resource answers an absolute file: URL" "absolute: true clean: true" \
      "$(run run -m appres)"

# A provider that IS on the roots but does not compile is not a missing
# dependency. The autoload latch is one-shot, so after the load raises every
# later miss falls back to the message — which must not send someone to edit a
# deps.edn that already declares the library.
out="$(run -A:timebroken run -m appzonebroken)"
case "$out" in
  *"failed to load"*) check "broken provider says it failed to load" ok ok ;;
  *) check "broken provider says it failed to load" "message saying failed to load" "$(printf '%s' "$out" | head -1)" ;;
esac
# The two cases must not read alike: "declared but broken" is fixed by repairing
# the library, "nothing provides it" by supplying one. Asserting the absence of
# the no-provider wording is what keeps them apart now that neither names a
# coordinate.
case "$out" in
  *"No dependency provides"*)
    check "broken provider is not reported as missing" "no missing-provider wording" "$(printf '%s' "$out" | head -1)" ;;
  *) check "broken provider is not reported as missing" ok ok ;;
esac
# "See the earlier error" pointed at nothing when the first miss was caught
# (tick reaches jolt.time through a require that a caller may catch), so the
# second miss carries the original error itself.
case "$out" in
  *"undefined-helper-var"*) check "broken provider names its own load error" ok ok ;;
  *) check "broken provider names its own load error" "message naming undefined-helper-var" "$(printf '%s' "$out" | head -1)" ;;
esac
# A provider that throws as it loads reaches the latch as the CompilerException
# the throw arrives in, "Syntax error macroexpanding at (jolt/time.clj:7:1)." —
# the form, not what went wrong. The root cause's class and message follow it,
# and the period that would have ended up as ".)" is dropped.
out="$(run -A:timethrows run -m appzonebroken)"
case "$out" in
  *"(jolt.time: Syntax error macroexpanding at (jolt/time.clj:7:1), caused by java.lang.RuntimeException: boom-rte). This is not a missing dependency.")
    check "a provider that throws names the root cause" ok ok ;;
  *) check "a provider that throws names the root cause" \
       "message ending with the RuntimeException's class and message" "$(printf '%s' "$out" | head -1)" ;;
esac

# org.clojure/clojure is intrinsic here — jolt IS Clojure — but on the JVM that
# artifact depends on spec.alpha and core.specs.alpha, so a project declaring only
# Clojure is terminal, while directly declared spec.alpha and core.specs.alpha
# remain ordinary Maven dependencies. This needs the network for the two small
# artifacts, so it is skipped when they cannot be fetched rather than failing.
# The whole output is matched, not its last line: a fetch failure is an error
# report whose last line is a stack frame ("resolve-project"), so a skip pattern
# looking at that line missed it and the row failed on a network blip.
SPECPROJ="$root/test/chez/deps-alias/specproj"
full="$(JOLT_PWD="$SPECPROJ" JOLT_QUIET=1 \
      JOLT_MAVEN_REPOSITORY="$tmp/spec-m2" \
      "$JOLT" run -m specapp 2>&1)"
out="$(printf '%s\n' "$full" | tail -1)"
case "$out" in
  "spec: true false") check "explicit spec.alpha dependency loads" ok ok ;;
  *)
    case "$full" in
      *"could not be resolved"*|*"Could not locate"*|*"could not"*|*"no such"*)
        echo "  SKIP: spec.alpha transitivity (spec artifacts not fetchable offline)" >&2 ;;
      *) check "explicit spec.alpha dependency loads" "spec: true false" "$(printf '%s' "$full" | head -3)" ;;
    esac ;;
esac

# --- tools.deps CLI surface -------------------------------------------------

# -Sdeps merges an extra deps.edn map last into the chain (deps and aliases)
check "-Sdeps adds a dep" "libc C" \
      "$(run -Sdeps '{:deps {local/libc {:local/root "../libc"}}}' run -m appc)"
check "-Sdeps adds an alias" "libc C" \
      "$(run -Sdeps '{:aliases {:inj {:extra-deps {local/libc {:local/root "../libc"}}}}}' -A:inj run -m appc)"

# -e in a project resolves deps.edn first, so the expression can require the
# project's namespaces and its deps — and it composes with -Sdeps/-A/-M, which
# used to fail with "unknown command or task: -e".
check "-e sees the project's namespaces" "main1" "$(run -e "(require 'appmain) (appmain/-main)")"
check "-Sdeps + -e" "libc C" \
      "$(run -Sdeps '{:deps {local/libc {:local/root "../libc"}}}' -e "(require 'appc) (appc/-main)")"
check "-A + -e" "devmain" "$(run -A:dev2 -e "(require 'devmain) (devmain/-main)")"
check "bare -M -e uses the command line as main-opts" "main1" \
      "$(run -M -e "(require 'appmain) (appmain/-main)")"
check "bare -M -m uses the command line as main-opts" "main1" "$(run -M -m appmain)"
check ":main-opts may be an -e expression" "main1" "$(run -M:e1)"
check "-M:alias main-opts precede the command line" "main1" "$(run -M:m1 -m appmain2)"
check "-e passes the rest as *command-line-args*" '(a b)' \
      "$(run -e '(println *command-line-args*)' a b)"
check "-e - reads the expression from stdin" "main1" \
      "$(printf "(require 'appmain) (appmain/-main)" | JOLT_PWD="$APP" JOLT_QUIET=1 "$JOLT" -e - 2>&1 | tail -1)"
check "- runs a stdin program against the project" "main1" \
      "$(printf "(require 'appmain) (appmain/-main)" | JOLT_PWD="$APP" JOLT_QUIET=1 "$JOLT" - 2>&1 | tail -1)"
# -M is clojure.main: with no :main-opts anywhere and nothing on the command
# line it starts a REPL (`clj -M:dev` is how a REPL over an alias's deps is
# started), and -r / --repl ask for one explicitly. Resolved WITH the alias:
# libc is on the roots only through :dev. Piped stdin drives the REPL.
repl() { expr="$1"; shift; printf '%s\n' "$expr" | JOLT_PWD="$APP" JOLT_QUIET=1 "$JOLT" "$@" 2>&1; }
replcheck() { # label expected-fragment out
  case "$3" in
    *"$2"*) check "$1" ok ok ;;
    *) check "$1" "$2" "$(printf '%s' "$3" | head -3)" ;;
  esac
}
replcheck "bare -M with nothing to run starts a REPL" "user=> 3" "$(repl '(+ 1 2)' -M)"
replcheck "-M:alias without :main-opts starts a REPL over the alias" "libc C" \
          "$(repl "(require 'appc) (appc/-main)" -M:dev)"
replcheck ":main-opts [\"-r\"] starts a REPL" "user=> 42" "$(repl '(+ 40 2)' -M:r1)"
replcheck "-M:alias -r starts a REPL over the alias" "libc C" \
          "$(repl "(require 'appc) (appc/-main)" -M:dev --repl)"
# an option jolt's clojure.main does not take says what it does take
replcheck "unsupported :main-opts names the accepted forms" "accepted: init options -i PATH and -e EXPR, then -m NS, -r, or a script FILE" \
          "$(runfull -M:bad)"
# clojure.main's init options: -i and -e run in order before the main option
check "-M -i FILE -e EXPR runs the init then the expression" "init-ran 42" \
      "$(run -M -i init.clj -e "(println 'init-ran user/init-x)")"
check "-M -e EXPR -m NS runs the expression, then -main" "pre main1" \
      "$(run -M -e '(print "pre ")' -m appmain)"

# A data_readers entry whose namespace fails to load is a WARNING (the project
# still loads), and the warning has to be actionable: which namespace, why,
# WHERE it failed, and which tags are now unreadable. And the position the
# failed load was at must not stick: it used to blame every later, unrelated
# error on that file ("at .../clj_time/core.clj:254:1" under a CLI arg error).
RB="$root/test/chez/deps-alias/rdrbroken"
runrb() { JOLT_PWD="$RB" JOLT_QUIET=1 JOLT_WARNINGS=1 "$JOLT" "$@" 2>&1; }
after_report() { printf '%s\n' "$1" | sed -n '/^Unhandled exception/,$p'; }
warning_block() { printf '%s\n' "$1" | sed '/^Unhandled exception/,$d'; }
out="$(runrb -X:x)"
replcheck "data-reader load warning names the namespace and cause" \
          "data-reader namespace rb.rdr failed to load: Unknown class NoSuchHostClass" "$out"
replcheck "data-reader load warning says where it failed" "rb/rdr.clj:3:" "$(warning_block "$out")"
replcheck "data-reader load warning names the tags it takes down" "#rb/up" "$out"
replcheck "the CLI's own error still reports after the warning" "No function to execute" "$out"
# without JOLT_WARNINGS (#1292) the CLI's error is all there is
out_quiet="$(JOLT_PWD="$RB" JOLT_QUIET=1 "$JOLT" -X:x 2>&1)"
check "data-reader load warning is opt-in" "0" \
      "$(printf '%s\n' "$out_quiet" | grep -c 'data-reader namespace')"
replcheck "the CLI's error reports without the warning" "No function to execute" "$out_quiet"
check "a caught data-reader load leaves no stale 'at' location" "0" \
      "$(after_report "$out" | grep -cE '^  (at|--> )')"
# same leak through a require caught in user code
out="$(runrb run -m rb.app)"
replcheck "an error after a caught require is reported" "after a caught load" "$out"
check "a caught require leaves no stale 'at' location" "0" "$(after_report "$out" | grep -cE '^  (at|--> )')"
# …while a load error that PROPAGATES still names the form that failed
out="$(runrb run -m rb.boom)"
replcheck "a propagating load error names its form" "rb/boom.clj:3:1" "$(after_report "$out")"

# -X: :exec-fn / :exec-args from the alias, k v overrides, a trailing map, an
# explicit ns/fn argument, and :ns-aliases qualification
check "-X runs :exec-fn with :exec-args" 'exec: {:greeting "hi"}' "$(run -X:xbuild)"
check "-X k v overrides merge over :exec-args" 'exec: {:greeting "yo", :n 3}' \
      "$(run -X:xbuild :greeting '"yo"' :n 3)"
check "-X trailing map merges" 'exec: {:greeting "hi", :z 9}' "$(run -X:xbuild '{:z 9}')"
check "-X explicit ns/fn wins over :exec-fn" 'exec: {:greeting "hi", :a 1}' \
      "$(run -X:xbuild xtool/hello :a 1)"
check "-X :ns-aliases qualifies the fn" 'exec: {}' "$(run -X:xqual)"
out="$(runfull -X:dev)"
case "$out" in
  *"No function to execute"*) check "-X without :exec-fn errors" ok ok ;;
  *) check "-X without :exec-fn errors" "no-exec-fn error" "$(printf '%s' "$out" | head -1)" ;;
esac

# -T is -X with the project's own paths/deps replaced by the tool alias's
check "-T replaces the project basis" "tool: project-src-on-roots? false" "$(run -T:xtool)"
check "-X keeps the project basis" "tool: project-src-on-roots? true" "$(run -X:xtool)"

# user deps.edn chain: CLJ_CONFIG points at a user config whose alias is merged
# under the project's; JOLT_NO_USER_DEPS (exported above) opts out.
mkdir -p "$tmp/userconf"
sed "s|LIBC|$root/test/chez/deps-alias/libc|" \
  > "$tmp/userconf/deps.edn" <<'EOF'
{:aliases {:useralias {:extra-deps {local/libc {:local/root "LIBC"}}}}}
EOF
check "user deps.edn alias resolves" "libc C" \
      "$(JOLT_PWD="$APP" JOLT_QUIET=1 CLJ_CONFIG="$tmp/userconf" JOLT_NO_USER_DEPS= "$JOLT" -A:useralias run -m appc 2>&1 | tail -1)"
out="$(JOLT_PWD="$APP" JOLT_QUIET=1 CLJ_CONFIG="$tmp/userconf" "$JOLT" -A:useralias run -m appc 2>&1)"
case "$out" in
  *undeclared*) check "JOLT_NO_USER_DEPS opts out of the user chain" ok ok ;;
  *) check "JOLT_NO_USER_DEPS opts out of the user chain" "undeclared-alias warning" "$(printf '%s' "$out" | head -1)" ;;
esac
# -Srepro opts out the same way, per run rather than per environment
out="$(JOLT_PWD="$APP" JOLT_QUIET=1 CLJ_CONFIG="$tmp/userconf" JOLT_NO_USER_DEPS= "$JOLT" -Srepro -A:useralias run -m appc 2>&1)"
case "$out" in
  *undeclared*) check "-Srepro ignores the user deps.edn" ok ok ;;
  *) check "-Srepro ignores the user deps.edn" "undeclared-alias warning" "$(printf '%s' "$out" | head -1)" ;;
esac
out="$(JOLT_PWD="$APP" JOLT_QUIET=1 CLJ_CONFIG="$tmp/userconf" JOLT_NO_USER_DEPS= "$JOLT" -Srepro -Sdescribe 2>/dev/null)"
case "$out" in
  *":repro true"*) check "-Srepro reports itself in -Sdescribe" ok ok ;;
  *) check "-Srepro reports itself in -Sdescribe" ":repro true" "$out" ;;
esac

# :local/root pointing at a jar extracts it and uses the extraction as a root
mkdir -p "$tmp/jarsrc/jarlib" "$tmp/jarproj/src"
cat > "$tmp/jarsrc/jarlib/core.clj" <<'EOF'
(ns jarlib.core)
(def version "from-jar")
EOF
( cd "$tmp/jarsrc" && zip -q -r ../mylib.jar jarlib )
cat > "$tmp/jarproj/deps.edn" <<'EOF'
{:paths ["src"] :deps {local/jarred {:local/root "../mylib.jar"}}}
EOF
cat > "$tmp/jarproj/src/japp.clj" <<'EOF'
(ns japp (:require [jarlib.core :as j]))
(defn -main [& _] (println "jar dep:" j/version))
EOF
check ":local/root jar loads in place" "jar dep: from-jar" \
      "$(JOLT_PWD="$tmp/jarproj" JOLT_QUIET=1 "$JOLT" run -m japp 2>&1 | tail -1)"

# :git/tag + short :git/sha — the tag resolves to its commit and the short sha
# is verified as a prefix of it. Uses a local repo so the gate stays offline.
mkdir -p "$tmp/gitrepo/src/gitlib" "$tmp/gitproj/src"
# The identity is set repo-locally rather than passed per command: `git tag -a`
# needs a tagger too, and a CI runner has no global git config.
( cd "$tmp/gitrepo" \
  && git init -q . \
  && git config user.email t@example.com \
  && git config user.name t \
  && printf '{:paths ["src"]}\n' > deps.edn \
  && printf '(ns gitlib.core)\n(def version "tagged")\n' > src/gitlib/core.clj \
  && git add -A \
  && git commit -qm v1 \
  && git tag -a v1.0 -m v1.0 ) >/dev/null 2>&1
git -C "$tmp/gitrepo" rev-parse v1.0^{} >/dev/null 2>&1 || {
  echo "  FAIL: fixture git repo has no v1.0 tag (git identity/config problem)" >&2
  fail=$((fail+1)); }
short="$(git -C "$tmp/gitrepo" rev-parse --short=7 HEAD)"
cat > "$tmp/gitproj/src/gapp.clj" <<'EOF'
(ns gapp (:require [gitlib.core :as g]))
(defn -main [& _] (println "git dep:" g/version))
EOF
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/gitrepo" :git/tag "v1.0" :git/sha "$short"}}}
EOF
check ":git/tag + short sha resolves" "git dep: tagged" \
      "$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs" "$JOLT" run -m gapp 2>&1 | tail -1)"

# git runs with an argument list, not a shell line: a URL is passed as written.
# Each argument was wrapped in double quotes for sh, where $ and backticks still
# expand, so this one cloned "$tmp/git" plus the runner's home directory.
odd="$tmp/git\$HOME-\`echo x\`-repo"
cp -R "$tmp/gitrepo" "$odd"
mkdir -p "$tmp/gitproj2/src"
cp "$tmp/gitproj/src/gapp.clj" "$tmp/gitproj2/src/"
printf '{:paths ["src"]\n :deps {local/gitdep {:git/url "file://%s" :git/tag "v1.0" :git/sha "%s"}}}\n' \
  "$odd" "$short" > "$tmp/gitproj2/deps.edn"
check "a :git/url with \$ and a backtick is passed to git as written" "git dep: tagged" \
      "$(JOLT_PWD="$tmp/gitproj2" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs2" "$JOLT" run -m gapp 2>&1 | tail -1)"

# An annotated tag carries two shas: the tag object's own, and the commit it
# peels to. `git ls-remote` prints the tag object for refs/tags/X, so that is
# what a deps.edn written from ls-remote output pins — cognitect-labs/test-runner
# v0.5.0 is exactly this, and tools.deps accepts either. Rejecting the tag object
# left an unmodified upstream library unable to resolve its own test runner.
tagobj="$(git -C "$tmp/gitrepo" rev-parse --short=7 v1.0)"
if [ "$tagobj" = "$short" ]; then
  echo "  FAIL: fixture tag is not annotated (tag object sha == commit sha)" >&2
  fail=$((fail+1))
fi
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/gitrepo" :git/tag "v1.0" :git/sha "$tagobj"}}}
EOF
check ":git/tag + annotated tag object sha resolves" "git dep: tagged" \
      "$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs-tagobj" "$JOLT" run -m gapp 2>&1 | tail -1)"

# The legacy tools.deps spellings, :sha and :tag, still appear in deps.edn files
# in the wild — malli's spec-alpha2 dependency is written {:git/url … :sha …} —
# and tools.deps accepts them alongside the namespaced keys. Rejecting them left
# an unmodified upstream library unable to resolve its own test dependencies.
legacy_sha="$(git -C "$tmp/gitrepo" rev-parse HEAD)"
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/gitrepo" :sha "$legacy_sha"}}}
EOF
check "the legacy :sha spelling resolves" "git dep: tagged" \
      "$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs-legacy" "$JOLT" run -m gapp 2>&1 | tail -1)"
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/gitrepo" :tag "v1.0" :sha "$short"}}}
EOF
check "the legacy :tag + :sha pair resolves" "git dep: tagged" \
      "$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs-legacy2" "$JOLT" run -m gapp 2>&1 | tail -1)"

# and not off a stale tag cache: an older jolt recorded only the commit, so a
# one-token cache file must be re-resolved rather than trusted — otherwise the
# tag object is unknown and the tag-object coordinate is rejected again. Writes
# its own deps.edn rather than inheriting the previous block's, so inserting a
# case above cannot quietly turn this into a different test.
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/gitrepo" :git/tag "v1.0" :git/sha "$tagobj"}}}
EOF
stalesan="$(printf '%s' "file://$tmp/gitrepo" | sed 's/[^A-Za-z0-9.-]/_/g')"
mkdir -p "$tmp/gitlibs-stale/tags/$stalesan"
git -C "$tmp/gitrepo" rev-parse "v1.0^{}" > "$tmp/gitlibs-stale/tags/$stalesan/v1.0"
check "a legacy one-token tag cache is re-resolved" "git dep: tagged" \
      "$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs-stale" "$JOLT" run -m gapp 2>&1 | tail -1)"
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/gitrepo" :git/tag "v1.0" :git/sha "deadbee"}}}
EOF
out="$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs2" "$JOLT" run -m gapp 2>&1)"
case "$out" in
  *"does not match tag"*) check "short sha not matching the tag errors" ok ok ;;
  *) check "short sha not matching the tag errors" "sha/tag mismatch error" "$(printf '%s' "$out" | head -1)" ;;
esac

# "the tag is not there" and "we could not go look" are different answers, and
# saying the first when the second happened sends you to the repo and the pin
# instead of to the fetch. The v0.7.7 release failed exactly this way: a
# transient `git ls-remote` failure against github reported a tag that had
# existed for two weeks as missing. Both cases are offline here — a real repo
# without the tag, and a URL that is not a repo at all.
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/gitrepo" :git/tag "v9.9" :git/sha "$short"}}}
EOF
out="$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs-notag" "$JOLT" run -m gapp 2>&1)"
case "$out" in
  *"tag v9.9 not found"*) check "a tag the repo does not have is reported as not found" ok ok ;;
  *) check "a tag the repo does not have is reported as not found" "tag v9.9 not found" "$(printf '%s' "$out" | head -2)" ;;
esac

mkdir -p "$tmp/notarepo"
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/notarepo" :git/tag "v1.0" :git/sha "$short"}}}
EOF
out="$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs-noremote" "$JOLT" run -m gapp 2>&1)"
case "$out" in
  *"not found"*) check "a failed ls-remote is not reported as a missing tag" \
                       "a fetch failure, not 'not found'" "$(printf '%s' "$out" | head -2)" ;;
  *"could not list"*) check "a failed ls-remote is not reported as a missing tag" ok ok ;;
  *) check "a failed ls-remote is not reported as a missing tag" \
           "could not list …" "$(printf '%s' "$out" | head -2)" ;;
esac

# ...and a transient one is retried rather than reported. A `git` shim ahead of
# the real one on PATH fails the first ls-remote the way a reset does, then gets
# out of the way — so the dep resolves only if the failure was retried. The
# counter file is what makes it observable: an unretried run leaves it at 1.
mkdir -p "$tmp/fakebin"
cat > "$tmp/fakebin/git" <<'SHIM'
#!/bin/sh
# Count ls-remote invocations; fail the first one, delegate the rest.
for a in "$@"; do
  if [ "$a" = "ls-remote" ]; then
    n=$(cat "$FAKE_GIT_COUNT" 2>/dev/null || echo 0)
    n=$((n+1)); printf '%s' "$n" > "$FAKE_GIT_COUNT"
    if [ "$n" -le "${FAKE_GIT_FAILS:-1}" ]; then
      echo "fatal: unable to access: Connection reset by peer" >&2
      exit 128
    fi
    break
  fi
done
exec "$REAL_GIT" "$@"
SHIM
chmod +x "$tmp/fakebin/git"
export REAL_GIT="$(command -v git)"
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/gitrepo" :git/tag "v1.0" :git/sha "$short"}}}
EOF
export FAKE_GIT_COUNT="$tmp/fakegit.count"; : > "$FAKE_GIT_COUNT"
check "a transient ls-remote failure is retried" "git dep: tagged" \
      "$(PATH="$tmp/fakebin:$PATH" FAKE_GIT_FAILS=1 JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 \
         JOLT_GITLIBS_DIR="$tmp/gitlibs-retry" "$JOLT" run -m gapp 2>&1 | tail -1)"
check "  and the retry actually happened (ls-remote ran twice)" "2" "$(cat "$FAKE_GIT_COUNT")"

# The cap is real: a failure that outlasts it reports, it does not spin.
: > "$FAKE_GIT_COUNT"
out="$(PATH="$tmp/fakebin:$PATH" FAKE_GIT_FAILS=99 JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 \
       JOLT_GITLIBS_DIR="$tmp/gitlibs-retry2" "$JOLT" run -m gapp 2>&1)"
case "$out" in
  *"could not list"*) check "a persistent ls-remote failure reports after the cap" ok ok ;;
  *) check "a persistent ls-remote failure reports after the cap" "could not list …" \
           "$(printf '%s' "$out" | head -2)" ;;
esac
check "  and it stopped at the attempt cap" "3" "$(cat "$FAKE_GIT_COUNT")"
unset REAL_GIT FAKE_GIT_COUNT

# git cache integrity: only a finished checkout counts as cached. An interrupted
# fetch used to leave the pre-created sha directory behind empty, and every later
# run took it for a valid checkout — the dep contributed no source root and the
# failure surfaced as a "Could not locate" on one of its namespaces.
sha="$(git -C "$tmp/gitrepo" rev-parse HEAD)"
san="$(printf '%s' "file://$tmp/gitrepo" | sed 's/[^A-Za-z0-9.-]/_/g')"
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/gitrepo" :git/sha "$sha"}}}
EOF
mkdir -p "$tmp/gitlibs3/$san/$sha"
check "an empty cached checkout is re-fetched" "git dep: tagged" \
      "$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs3" "$JOLT" run -m gapp 2>&1 | tail -1)"
# and the re-fetch is durable: the second run reuses it without cloning again
out="$(JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_DEBUG=1 JOLT_GITLIBS_DIR="$tmp/gitlibs3" "$JOLT" run -m gapp 2>&1)"
case "$out" in
  *fetching*) check "a complete checkout is reused" "no re-fetch" "$(printf '%s' "$out" | grep fetching)" ;;
  *) check "a complete checkout is reused" ok ok ;;
esac

# a failed fetch leaves nothing the next run would trust
cat > "$tmp/gitproj/deps.edn" <<EOF
{:paths ["src"]
 :deps {local/gitdep {:git/url "file://$tmp/not-a-repo" :git/sha "$sha"}}}
EOF
JOLT_PWD="$tmp/gitproj" JOLT_QUIET=1 JOLT_GITLIBS_DIR="$tmp/gitlibs4" "$JOLT" run -m gapp >/dev/null 2>&1
check "a failed fetch caches no checkout" "" \
      "$(find "$tmp/gitlibs4" -mindepth 2 -maxdepth 2 2>/dev/null)"

echo "deps-alias smoke: $pass passed, $fail failed"
[ "$fail" -eq 0 ]

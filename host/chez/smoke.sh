#!/bin/sh
# CLI smoke: exercise the real jolt process end to end — core eval, runtime
# eval/load-string, runtime defmacro, futures, and the numeric tower. The in-process
# corpus/unit gates cover semantics in depth; this confirms the CLI entry itself.
root="$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root" || exit 1

# JOLT_BIN overrides the jolt under test (make test points it at the freshly
# built target/release/jolt — 10x faster boot than script mode; the explicit
# script-mode case below keeps the source-load path covered).
jolt="${JOLT_BIN:-bin/jolt}"
# The same default, kept unwrapped: the cases that need an ABSOLUTE path to the
# binary (they cd elsewhere first) resolved $JOLT_BIN directly, so running this
# script without JOLT_BIN set built "<repo>/" — a directory — and failed three
# cases that the make gate never saw, because the gate always sets JOLT_BIN.
jolt_bin="${JOLT_BIN:-bin/jolt}"

# Temp root for the cases that write real files. TMPDIR is the POSIX spelling and
# the only one set on Termux, where /tmp does not exist; /tmp is the fallback
# when it is unset.
tmp="${TMPDIR:-/tmp}"

# Every case here is a sub-second jolt invocation, so a case that does not finish
# has hung — and a hung case is invisible: `make -Oline` shows nothing for a target
# until it completes, so a CI gate sits silent until the 6-hour job limit with no
# clue which case it was. Cap each invocation instead: the case then FAILS and names
# itself. JOLT_SMOKE_TIMEOUT=0 disables the cap (for a debugger on a live case).
#
# --foreground matters, it is not a detail: without it GNU timeout runs the command
# in its OWN PROCESS GROUP so it can signal the whole group. The jolt.process case
# spawns children and asserts on destroy / alive? / a 143 SIGTERM exit, all of which
# read the process group — under a plain `timeout` that case dies with no output on
# Linux while still passing on macOS. --foreground leaves the group alone.
#
# coreutils' timeout is not on a stock macOS, and falling back to running UNCAPPED
# there meant the one host most likely to run this by hand was the one host where a
# hang could not report itself: a `make test` here sat on the poller-registration
# case for over ninety minutes behind a one-line note nobody was watching for
# (jolt-8tma). cap.sh is the same cap in POSIX sh, so every host has one.
smoke_timeout="${JOLT_SMOKE_TIMEOUT:-120}"
if [ "$smoke_timeout" = "0" ]; then
  jolt_timeout=""
  cap_cmd=""
else
  for t in timeout gtimeout; do
    if command -v "$t" >/dev/null 2>&1 && "$t" --foreground 1 true >/dev/null 2>&1; then
      cap_cmd="$t --foreground"
      break
    fi
  done
  if [ -z "${cap_cmd:-}" ]; then
    cap_cmd="sh $root/host/chez/cap.sh"
  fi
  jolt_timeout="$cap_cmd $smoke_timeout"
fi
jolt="$jolt_timeout $jolt"

fails=0
check() {
  got="$($jolt -e "$1" 2>/dev/null | tail -1)"
  if [ "$got" = "$2" ]; then
    pass=$((pass + 1))
  else
    echo "  FAIL: $1"
    echo "    want \`$2\` got \`$got\`"
    fails=$((fails + 1))
  fi
}
# Two separate jolt processes must not produce the same random draw. Chez seeds
# its PRNG identically at every process start, so anything built on `random` —
# rand, rand-int, Math/random, random-uuid — replayed one fixed stream: every
# process agreed on "random" and every UUID a fleet minted collided.
check_varies() {
  a="$($jolt -e "$1" 2>/dev/null | tail -1)"
  b="$($jolt -e "$1" 2>/dev/null | tail -1)"
  if [ "$a" != "$b" ] && [ -n "$a" ]; then
    pass=$((pass + 1))
  else
    echo "  FAIL (varies): $1"
    echo "    two processes both produced \`$a\`"
    fails=$((fails + 1))
  fi
}
pass=0

# An uncaught error reports the source location of the top-level form (stderr).
check_loc() {
  err="$($jolt -e "$1" 2>&1 >/dev/null)"
  if printf '%s' "$err" | grep -q "$2"; then
    pass=$((pass + 1))
  else
    echo "  FAIL (loc): $1"
    echo "    want stderr to contain \`$2\`, got \`$err\`"
    fails=$((fails + 1))
  fi
}

# The complement of check_loc: stderr must NOT contain $2. For diagnostics whose
# value is in what they leave out.
check_no() {
  err="$($jolt -e "$1" 2>&1 >/dev/null)"
  if printf '%s' "$err" | grep -q "$2"; then
    echo "  FAIL (no): $1"
    echo "    want stderr NOT to contain \`$2\`, got \`$err\`"
    fails=$((fails + 1))
  else
    pass=$((pass + 1))
  fi
}

# An uncaught error's stack trace must name the runtime-eval'd fn frames that
# survive TCO (the non-tail spine), even though the eval path registers no source
# map — "print what is available". Asserts a substring appears under "  trace:".
check_trace() {
  err="$($jolt -e "$1" 2>&1 >/dev/null)"
  if printf '%s' "$err" | grep -q '  trace:' && printf '%s' "$err" | grep -q "$2"; then
    pass=$((pass + 1))
  else
    echo "  FAIL (trace): $1"
    echo "    want stderr trace to contain \`$2\`, got \`$err\`"
    fails=$((fails + 1))
  fi
}

# A frame whose fn was loaded from a FILE must resolve to ns/name (file:line), not
# a bare name — the runtime eval path registers each def's source, so a trace off
# the live continuation reads the same as one from an AOT build. Every $2 (an ERE)
# must match. Tracing stays OFF here: this is the default `jolt run` experience.
check_trace_src() {
  err="$($jolt -e "$1" 2>&1 >/dev/null)"
  ok=1
  printf '%s' "$err" | grep -q '  trace:' || ok=0
  shift
  for want in "$@"; do
    printf '%s' "$err" | grep -Eq "$want" || ok=0
  done
  if [ "$ok" = 1 ]; then
    pass=$((pass + 1))
  else
    echo "  FAIL (trace-src): want [$*] in trace, got \`$err\`"
    fails=$((fails + 1))
  fi
}

# JOLT_TRACE opts into the tail-frame history (the ring of rings): every $2 (an
# ERE) must match the "  trace:" block. Used to assert TCO-elided frames are
# recovered and non-tail caller context survives a tail loop.
check_trace_on() {
  err="$(JOLT_TRACE=1 $jolt -e "$1" 2>&1 >/dev/null)"
  ok=1
  printf '%s' "$err" | grep -q '  trace:' || ok=0
  shift
  for want in "$@"; do
    printf '%s' "$err" | grep -Eq "$want" || ok=0
  done
  if [ "$ok" = 1 ]; then
    pass=$((pass + 1))
  else
    echo "  FAIL (trace-on): want [$*] in trace, got \`$err\`"
    fails=$((fails + 1))
  fi
}

check '(+ 1 2)' '3'
check '(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) (fib 15)' '610'
check '(->> (range 10) (filter even?) (map (fn [x] (* x x))) (reduce +))' '120'
check '(let [{:keys [a b] :or {b 99}} {:a 1}] [a b])' '[1 99]'
check '(map inc [1 2 3])' '(2 3 4)'
check '(require [clojure.string :as s]) (s/upper-case "hello")' '"HELLO"'
# the feature set is {:jolt :clj :default}; :bb is not in it, and a :jolt branch
# placed before :clj is how a library overrides the JVM one. Clause order wins.
check '#?(:bb :bb-branch :clj :clj-branch)' ':clj-branch'
check '#?(:clj :clj-first :bb :bb-second)' ':clj-first'
check '#?(:jolt :jolt-branch :clj :clj-branch)' ':jolt-branch'
# -M with a bare script path runs it the way clojure.main does: the file loads,
# the remaining args become *command-line-args* (jolt-s9zc).
mfile_dir="$(mktemp -d)"
printf '(println (str "script-ran:" (pr-str *command-line-args*)))' > "$mfile_dir/script.clj"
mfile_out="$($jolt -M "$mfile_dir/script.clj" a b 2>&1 | tail -1)"
if [ "$mfile_out" = 'script-ran:("a" "b")' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: -M script path"
  echo "    want \`script-ran:(\"a\" \"b\")\` got \`$mfile_out\`"
  fails=$((fails + 1))
fi
rm -rf "$mfile_dir"
# resolve returns the class for a class mapping, the var for a var
check '[(class? (resolve (quote String))) (= (resolve (quote java.util.Map)) java.util.Map) (var? (resolve (quote map)))]' '[true true true]'

# Cold-process static-field access through an IMPORTED simple name: import only
# interns a Class token, so the analyzer cannot classify the name as a class and
# the access reaches the runtime class-token arm — which must strip the -field
# spelling, fire the provider autoload, and answer a FIELD value without
# applying it as a procedure. Each check is a fresh process, which is the point:
# any earlier slash-form touch warms the registry and hides the bug (jolt-o3sw.1).
check '(import (quote (java.time LocalDate))) (str (. LocalDate -MIN))' '"-999999999-01-01"'
check '(import (quote (java.time LocalDate))) (str (. LocalDate MIN))' '"-999999999-01-01"'
check '(let [c java.time.LocalDate] (str (. c -MIN)))' '"-999999999-01-01"'
check '(let [c java.time.LocalDate] (str (. c MIN)))' '"-999999999-01-01"'

# X/from over the CORE java.time value types (no time library on deps — the
# base autoload alone must serve these; the jolt-lang/time library re-registers
# them with the zoned/offset types added). Certified on OpenJDK 20.
check '(let [ldt (java.time.LocalDateTime/parse "2020-01-02T03:04")] [(str (java.time.LocalDate/from ldt)) (str (java.time.LocalTime/from ldt)) (str (java.time.LocalDateTime/from ldt))])' '["2020-01-02" "03:04" "2020-01-02T03:04"]'
check '(try (java.time.LocalDate/from (java.time.Instant/parse "2020-01-01T00:00:00Z")) (catch java.time.DateTimeException e :dte))' ':dte'
# java.lang.Object is the root of the hierarchy, and NO registered instance?
# arm can answer it — not the java.time value-semantics seam's, not one a
# library installs through __register-instance-check!. An arm answers a
# definitive false for every class its own value does not list, so before this
# the root rule (registered first, hence asked last) never spoke: a java.time
# value was not an Object and (.cast Object v) threw, which is what killed every
# SCI-interpreted interop call passing one — box-arg casts each argument to its
# reflected parameter type, and jolt reports every parameter as Object (#985).
# Each check is its own process, so the deliberately-wrong arm below cannot leak.
check '(let [d (java.time.LocalDate/of 2020 3 5)] [(instance? java.lang.Object d) (instance? Object d) (identical? d (.cast Object d))])' '[true true true]'
check '(do (clojure.core/__register-instance-check! (fn [c v] false)) [(instance? java.lang.Object "x") (instance? Object 1) (instance? java.lang.Object nil)])' '[true true false]'
# find on a transient map answers without asking the Map check, so a library
# check that denies it is not consulted; one that claims a transient SET as a
# Map still makes it findable. Warm the call sites before registering.
check '(let [m (transient {:a nil}) s (transient #{:a})
             find-entry (fn [x] (find x :a))
             unsupported (fn [] (try (find-entry s) (catch IllegalArgumentException _ :unsupported)))
             accepts-set (atom false)
             before [(find-entry m) (unsupported)]]
         (clojure.core/__register-instance-check!
           (fn [c v]
             (when (= c "java.util.Map")
               (cond (identical? v m) false
                     (identical? v s) @accepts-set))))
         [before (find-entry m) (apply find [m :a]) (unsupported)
          (do (reset! accepts-set true) (find-entry s))])' '[[[:a nil] :unsupported] [:a nil] [:a nil] :unsupported [:a :a]]'
# The source a binary serves for a namespace is jolt's own, not a same-named one
# from a later install root — the vendored Grenadine ships a jolt.deps facade for
# embedders. Roots are first-wins and the bake matches, but only for source: the
# ns itself is AOT-emitted and would keep working, so what a swap actually breaks
# is io/resource, which is how orchard resolves a namespace to a file. Get it
# backwards and an editor jumps to the wrong jolt/deps.clj.
check '(require [clojure.java.io :as io] [clojure.string :as s])
       (s/includes? (slurp (io/resource "jolt/deps.clj")) "defn resolve-project")' 'true'
# (The URL io/resource answers for a file on a source root must be ABSOLUTE; that
# is asserted in deps-alias-smoke.sh, which has fixture projects with real roots.
# Here jolt-core/stdlib are baked into the binary, so this takes the embedded-
# resource branch instead and never builds a file: URL at all.)
# With nothing embedded there is no archive, so the empty resource name is never
# a jar: URL -- the archive's root is not an entry a lookup can find.
check '(let [u (clojure.java.io/resource "")] (or (nil? u) (= "file" (.getProtocol u))))' 'true'
check '(every? #(= "file" (.getProtocol %)) (enumeration-seq (.getResources (clojure.lang.RT/baseLoader) "")))' 'true'
check '(eval (quote (+ 1 2)))' '3'
check '(load-string "(def y 5) (* y y)")' '25'
check '(defmacro add1 [x] (list (quote +) x 1)) (add1 10)' '11'
check '(let [r (deref (future (+ 1 2)))] (shutdown-agents) r)' '3'
check '(/ 1 2)' '1/2'
check '(= 3 3.0)' 'false'
check '(== 3 3.0)' 'true'
# a deftype whose simple name collides with a built-in host class must not shadow
# the java class: (java.io.PushbackReader. …) still builds the java reader (has
# .read), while the bare name in the deftype's own ns is the deftype. (Fresh -e
# process per check, so the deftype doesn't leak.)
check '(do (deftype PushbackReader [x]) (.read (java.io.PushbackReader. (java.io.StringReader. "A") 1)))' '65'
check '(do (deftype PushbackReader [x]) (.-x (PushbackReader. 42)))' '42'
check_loc '(throw (ex-info "boom" {}))' '  at 1:'

# A throw that crosses the eval boundary (eval / load-string) must surface its
# ex-info :message, not Chez's "attempt to apply non-procedure" noise from
# re-wrapping a raw value raised through `eval`.
check '(try (eval (read-string "(throw (ex-info \"boom\" {}))")) (catch :default e (ex-message e)))' '"boom"'
check '(try (load-string "(+") (catch :default e (ex-message e)))' '"EOF while reading, starting at line 1"'
# An uncaught throw prints the ex-info message alongside its source location.
check_loc '(throw (ex-info "boom" {}))' 'boom'
check_loc '(do (+ 1 1) (/ 1 0))' '  at 1:'

# An unresolved symbol offers the nearest in-scope names ("did you mean?").
check_loc '(prinltn 1)' 'did you mean'
check_loc '(prinltn 1)' 'println'
# A symbol with no close match gets the bare message, no spurious suggestion.
check_loc '(zzzptqx 1)' 'Unable to resolve symbol: zzzptqx'

# A compile-time diagnostic names the line of the OFFENDING EXPRESSION, not of the
# enclosing top-level form. `bogusxyz` is on line 3; the defn opens on line 1, and
# reporting 1:1 for it is useless in a long fn (a real case pointed 280 lines up).
nested_unresolved='(defn nestedf []
  (let [a 1]
    (bogusxyz a)))'
check_loc "$nested_unresolved" '  --> 3:'
# The position must reach the machine-readable diagnostic too, not just the text.
#
# READ the line rather than grep it. Every key in the map is :jolt.error/-
# namespaced, so the printer emits the namespaced-map form #:jolt.error{:line 3}
# — the same data a reader gives back either way, and the shape flips to the flat
# spelling the moment a thrower's own ex-data key joins it. A gate that matches
# text is asserting the printer's choice; a tool consuming this reads it.
diag_dir="$(mktemp -d)"
JOLT_DIAG=edn $jolt -e "$nested_unresolved" 2>"$diag_dir/nested.edn" >/dev/null
diag_nested="$(cat "$diag_dir/nested.edn")"
diag_nested_line="$($jolt -e "(:jolt.error/line (read-string (slurp \"$diag_dir/nested.edn\")))" 2>/dev/null)"
if [ "$diag_nested_line" = "3" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_DIAG=edn carries the nested line"
  echo "    got \`$diag_nested\`"
  fails=$((fails + 1))
fi

# A diagnostic also carries the reference's :clojure.error/* keys (phase and
# position, for clojure.main/ex-triage). They are machinery like the
# :jolt.error/* keys and stay out of the report the same way.
check_no "$nested_unresolved" 'clojure.error'
check_no '(read-string "(")' 'clojure.error'

# A form load-string reads is not the file that called load-string. The loader
# binds the reader's file around a whole file load, and load-string used to read
# under it: a diagnostic in the string named the SCRIPT's path with a snippet of
# the script's line 2 (the position is the string's), and *file* inside the
# string was the script where the JVM binds nil. read-string had this fix
# already (reader.ss jolt-read-form-raw); load-string is source, so it keeps the
# :read-source phase and only drops the file.
ls_dir="$(mktemp -d)"; ls_prog="$ls_dir/outer.clj"
printf '%s\n' \
  '(println "F" (pr-str (load-string "*file*")) (pr-str (load-string "*source-path*")))' \
  '(load-string "(defn f []\n  (let [a 1]\n    zzz))")' > "$ls_prog"
ls_err="$($jolt run "$ls_prog" 2>&1 >/dev/null)"
ls_out="$($jolt run "$ls_prog" 2>/dev/null)"
if printf '%s' "$ls_err" | grep -q -- '--> 2:3' && ! printf '%s' "$ls_err" | grep -q 'outer.clj' \
   && ! printf '%s' "$ls_err" | grep -q 'println' && [ "$ls_out" = 'F nil "NO_SOURCE_FILE"' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: load-string positions are the string's, not the calling file's"
  echo "    stdout: $ls_out"
  printf '%s\n' "$ls_err" | head -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi
rm -rf "$ls_dir"

# ...and it does not dump the analyzer's own recursion as a "stack trace". Those
# frames are jolt compiling the form, never the user's program: the error is raised
# while ANALYZING, so there is no user call stack to show.
check_no "$nested_unresolved" '  trace:'
check_no "$nested_unresolved" 'analyze-list'
check_no '(prinltn 1)' '  trace:'
# A RUNTIME error still keeps its trace — only compile-time diagnostics drop it.
check_trace '(do (defn keepstrace [x] (inc (/ x 0))) (keepstrace 1))' 'keepstrace'

# JOLT_DIAG=edn emits one machine-readable EDN diagnostic line (valid EDN with
# quoted strings) carrying the structured kind/suggestions plus source position.
# The keys are namespaced (:jolt.error/...) so a diagnostic's own metadata cannot
# collide with a thrower's ex-data; :kind is the specific handle on the error and
# :type is the phase that raised it. Read back as data, for the reason above.
JOLT_DIAG=edn $jolt -e '(prinltn 1)' 2>"$diag_dir/sugg.edn" >/dev/null
diag_out="$(cat "$diag_dir/sugg.edn")"
diag_fields="$($jolt -e "(let [d (read-string (slurp \"$diag_dir/sugg.edn\"))] (pr [(:jolt.error/kind d) (vec (:jolt.error/suggestions d)) (:jolt.error/line d)]))" 2>/dev/null)"
if [ "$diag_fields" = '[:analyze/unresolved-symbol ["print" "printf" "println"] 1]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_DIAG=edn structured diagnostic"
  echo "    got \`$diag_out\` -> \`$diag_fields\`"
  fails=$((fails + 1))
fi
rm -rf "$diag_dir"

# The success-type check: a call that can never succeed fails the compile with a
# located :analyze/type-error, and JOLT_CHECK=0 turns the check off.
chk_err="$($jolt -e '(first 42)' 2>&1 >/dev/null)"; chk_rc=$?
if [ "$chk_rc" != 0 ] && printf '%s' "$chk_err" | grep -q 'always throws' \
   && printf '%s' "$chk_err" | grep -q 'first'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a provably-wrong call is a compile error"
  echo "    got rc=$chk_rc \`$chk_err\`"
  fails=$((fails + 1))
fi
# A warning (a likely mistake that could still be meant) is jolt build's to
# print; at -e, the REPL and jolt run it would be noise, so only JOLT_CHECK shows it.
chk_warn="$($jolt -e '(fn [^String s] (+ s 1))' 2>&1 >/dev/null)"; chk_rc=$?
if [ "$chk_rc" = 0 ] && ! printf '%s' "$chk_warn" | grep -q 'warning:'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a warning stays quiet outside jolt build"
  echo "    got rc=$chk_rc \`$chk_warn\`"
  fails=$((fails + 1))
fi
chk_warn="$(JOLT_CHECK=1 $jolt -e '(fn [^String s] (+ s 1))' 2>&1 >/dev/null)"; chk_rc=$?
if [ "$chk_rc" = 0 ] && printf '%s' "$chk_warn" | grep -q 'warning:.*hinted as a string'; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_CHECK=1 shows a hinted-only type mismatch as a warning"
  echo "    got rc=$chk_rc \`$chk_warn\`"
  fails=$((fails + 1))
fi
chk_off="$(JOLT_CHECK=0 $jolt -e '(fn [] (first 42))' 2>&1 >/dev/null)"; chk_rc=$?
if [ "$chk_rc" = 0 ] && ! printf '%s' "$chk_off" | grep -q 'always throws'; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_CHECK=0 skips the success-type check"
  echo "    got rc=$chk_rc \`$chk_off\`"
  fails=$((fails + 1))
fi

# A missing dependency required in an ns form is blamed on the requiring file,
# not the last form of a sibling dependency that loaded first: the loader
# restores the source position after each nested load, and a throw keeps the
# failing form's own position. `outer` requires `depa` (loads) then `missing.dep`
# (fails); the error location must be outer.clj, never depa.clj.
check_loc '(do (require (quote [jolt.fs :as fs])) (def r (str (fs/create-temp-dir))) (spit (str r "/depa.clj") "(ns depa)\n(def a 1)\n(def b 2)\n(def z 9)\n") (spit (str r "/outer.clj") "(ns outer (:require depa missing.dep))\n") (jolt.host/set-source-roots! (vec (distinct (concat [r] (jolt.host/source-roots))))) (require (quote outer)))' 'outer.clj:1'

# Runtime-eval'd fns aren't source-mapped, but their native frame names survive on
# the non-tail spine; the trace must show them. deepest/+ are tail calls (erased);
# middle and outer wait on a non-tail (inc …) so their frames are live at the throw.
# clojure.core.protocols is the extension point libraries reach for when they
# implement reduce/reduce-kv over their own types (instaparse :refer's IKVReduce),
# so the namespace has to be loadable and its protocol vars resolvable.
check '(do (require (quote clojure.core.protocols)) [(some? (resolve (quote clojure.core.protocols/coll-reduce))) (some? (resolve (quote clojure.core.protocols/kv-reduce))) (some? (resolve (quote clojure.core.protocols/datafy)))])' '[true true true]'

trace_prog='(defn deepest [x] (+ x 1)) (defn middle [x] (inc (deepest x))) (defn outer [x] (inc (middle x))) (outer :nan)'
check_trace "$trace_prog" 'middle'
check_trace "$trace_prog" 'outer'

# The same spine, but loaded from a file: each frame must carry its namespace and
# the def's file:line, with tracing off. A `jolt run` trace used to print bare
# frame names because nothing registered a source map outside AOT/trace builds.
trace_src_prog='(do (require (quote [jolt.fs :as fs])) (def r (str (fs/create-temp-dir))) (spit (str r "/tracesrc.clj") "(ns tracesrc)\n(declare mx)\n(defn deepest [x] (+ x mx))\n(defn middle [x] (inc (deepest x)))\n(defn outer [x] (inc (middle x)))\n") (jolt.host/set-source-roots! (vec (distinct (concat [r] (jolt.host/source-roots))))) (require (quote tracesrc)) (tracesrc/outer 1))'
check_trace_src "$trace_src_prog" 'tracesrc/middle \(.*tracesrc\.clj:4\)' 'tracesrc/outer \(.*tracesrc\.clj:5\)'

# The trace fixtures below throw through (+ x @(atom :boom)): an operand the
# compiler can type would be a compile-time :analyze/type-error, and these test
# the trace a RUNTIME throw leaves.
# Two namespaces defining the same short fn name used to key the source registry
# to 'ambiguous, so the colliding frame printed a bare name instead of a location.
# Every project hit this on -main, since jolt.main has one too. Each def now
# registers under a per-var key, so collideb/middle resolves to its OWN file:line
# and never to collidea/middle.
collide_prog='(do (require (quote [jolt.fs :as fs])) (def r (str (fs/create-temp-dir))) (spit (str r "/collidea.clj") "(ns collidea)\n(defn middle [x] (inc x))\n") (spit (str r "/collideb.clj") "(ns collideb)\n(defn deepest [x] (+ x @(atom :boom)))\n(defn middle [x] (inc (deepest x)))\n(defn outer [x] (inc (middle x)))\n") (jolt.host/set-source-roots! (vec (distinct (concat [r] (jolt.host/source-roots))))) (require (quote collidea)) (require (quote collideb)) (collideb/outer 1))'
check_trace_src "$collide_prog" 'collideb/middle \(.*collideb\.clj:3\)' 'collideb/outer \(.*collideb\.clj:4\)'
# The same collision with the tail-frame history on. (Whether the TCO-erased
# `deepest` shows depends on ring-vs-continuation, which the ring tests below
# cover; what matters here is that the colliding frame still resolves.)
check_trace_on "$collide_prog" 'collideb/middle'

# Ambiguity fallback. A per-var key removes the ordinary collision, but two
# registrations under ONE key must still degrade to the bare frame name rather
# than a guessed location. Both fns wrap their call in (inc ...) so the frames
# survive TCO. The ns differs by host (user under bin/jolt, jolt.main under a
# built binary), so match the frame SHAPE: a bare line with no " (file:line)".
ambig_prog='(do (defn amb [x] (inc (+ x @(atom :boom)))) (defn wrap [x] (inc (amb x))) (def k (str (ns-name *ns*) "/amb")) (jolt.host/register-source! k "ns1" "amb" "a.clj" 10) (jolt.host/register-source! k "ns2" "amb" "b.clj" 20) (inc (wrap 1)))'
ambig_err="$($jolt -e "$ambig_prog" 2>&1 >/dev/null)"
if printf '%s' "$ambig_err" | grep -Eq '^    [A-Za-z0-9._-]+/amb$' && ! printf '%s' "$ambig_err" | grep -q 'a[.]clj' && ! printf '%s' "$ambig_err" | grep -q 'b[.]clj'; then
  pass=$((pass + 1))
else
  echo "  FAIL (trace ambiguity): want a bare <ns>/amb frame citing no file"
  fails=$((fails + 1))
fi

# JOLT_TRACE (tail-frame history / ring of rings). An all-tail chain is entirely
# TCO-erased from the continuation, but the history recovers every frame — incl.
# `deepest`, the actual error site.
check_trace_on '(defn deepest [x] (+ x 1)) (defn middle [x] (deepest x)) (defn outer [x] (middle x)) (outer :nan)' \
  'deepest' 'middle' 'outer'
# A tail loop (a<->b) under a NON-tail caller: the loop is confined to one rib's
# bounded inner ring, so the caller context (`driver`, `top`) is NOT flushed out —
# the point of the ring of rings.
check_trace_on '(declare b) (defn a [n] (if (zero? n) (+ @(atom :x) 1) (b (dec n)))) (defn b [n] (a n)) (defn driver [] (inc (a 6))) (defn top [] (inc (driver))) (top)' \
  'driver' 'top'
# A ^long/^double return hint wraps the body in a coercion, so the hinted fn's call
# is NOT a tail call — its own frame is still live and must appear (not be elided).
check_trace_on '(defn g [n] (+ @(atom :x) n)) (defn ^long f [n] (g n)) (f 3)' 'f' 'g'
# History is per top-level form: a later form's error trace shows its own frames
# (h2/u2), not frames from an earlier, already-returned form (h1/u1).
check_trace_on '(defn h1 [x] (inc x)) (defn u1 [] (inc (h1 5))) (u1) (defn h2 [x] (+ @(atom :x) x)) (defn u2 [] (inc (h2 5))) (u2)' \
  'h2' 'u2'
err_stale="$(JOLT_TRACE=1 $jolt -e '(defn h1 [x] (inc x)) (defn u1 [] (inc (h1 5))) (u1) (defn h2 [x] (+ @(atom :x) x)) (defn u2 [] (inc (h2 5))) (u2)' 2>&1 >/dev/null)"
if printf '%s' "$err_stale" | grep -q 'h1'; then
  echo "  FAIL (trace-on): stale frame h1 from an earlier form leaked into the trace"
  fails=$((fails + 1))
else
  pass=$((pass + 1))
fi
# A file-backed project run maps each runtime-compiled frame to ns/name (file:line)
# — the eval path registers source in trace mode, so the trace isn't bare names.
tr_proj="$(mktemp -d)"
mkdir -p "$tr_proj/src/tp"
printf '{:paths ["src"] :aliases {:run {:main-opts ["-m" "tp.core"]}}}\n' > "$tr_proj/deps.edn"
printf '(ns tp.core)\n(defn deep [x] (+ x 1))\n(defn mid [x] (inc (deep x)))\n(defn -main [& _] (mid :nan))\n' > "$tr_proj/src/tp/core.clj"
tr_out="$(JOLT_TRACE=1 JOLT_PWD="$tr_proj" $jolt -M:run 2>&1)"
if printf '%s' "$tr_out" | grep -Eq 'tp\.core/deep \(.*/tp/core\.clj:2\)'; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_TRACE trace should map a frame to ns/name (file:line)"
  printf '%s\n' "$tr_out" | sed 's/^/    | /'
  fails=$((fails + 1))
fi
rm -rf "$tr_proj"

# .jolt is a source extension alongside .clj/.cljc — the same language, marking a
# file that uses jolt-specific interop instead of portable Clojure. It resolves
# first, so a .jolt shadows a .clj of the same namespace, and it works everywhere
# a .clj does: require, a bare FILE argument, clojure.core/load, data_readers.
jx="$(mktemp -d)"
mkdir -p "$jx/src/jx"
printf '{:paths ["src"]}\n' > "$jx/deps.edn"
printf '(ns jx.util)\n(defn greet [n] (str "jolt " n))\n' > "$jx/src/jx/util.jolt"
printf '(ns jx.core (:require [jx.util :as u]))\n(defn -main [& _] (println (u/greet "ok")))\n' > "$jx/src/jx/core.jolt"
jx_check() { # label expected actual
  if [ "$2" = "$3" ]; then pass=$((pass + 1))
  else echo "  FAIL: $1"; echo "    want \`$2\` got \`$3\`"; fails=$((fails + 1)); fi
}
jx_check "require resolves a .jolt namespace" "jolt ok" \
         "$(JOLT_PWD="$jx" $jolt run -m jx.core 2>&1 | tail -1)"
# a .clj of the same namespace loses to the .jolt
printf '(ns jx.util)\n(defn greet [n] (str "clj " n))\n' > "$jx/src/jx/util.clj"
jx_check ".jolt wins over a .clj of the same ns" "jolt ok" \
         "$(JOLT_PWD="$jx" $jolt run -m jx.core 2>&1 | tail -1)"
rm "$jx/src/jx/util.jolt"
jx_check "falls back to .clj when there is no .jolt" "clj ok" \
         "$(JOLT_PWD="$jx" $jolt run -m jx.core 2>&1 | tail -1)"
# a bare FILE.jolt runs without `run`, like a bare FILE.clj
printf '(println "script" (+ 1 2))\n' > "$jx/s.jolt"
jx_check "a bare FILE.jolt runs as a script" "script 3" \
         "$(JOLT_PWD="$jx" $jolt "$jx/s.jolt" 2>&1 | tail -1)"
# clojure.core/load finds a .jolt sibling
printf "(in-ns 'jx.ld)\n(def n 7)\n" > "$jx/src/jx/incl.jolt"
printf '(ns jx.ld)\n(load "incl")\n(defn -main [& _] (println "loaded" n))\n' > "$jx/src/jx/ld.clj"
jx_check "clojure.core/load finds a .jolt" "loaded 7" \
         "$(JOLT_PWD="$jx" $jolt run -m jx.ld 2>&1 | tail -1)"
# data_readers.jolt registers tags like data_readers.clj
printf '(ns jx.rdrs (:require [clojure.string :as s]))\n(defn up [x] (s/upper-case x))\n' > "$jx/src/jx/rdrs.jolt"
printf '{jx/up jx.rdrs/up}\n' > "$jx/src/data_readers.jolt"
printf '(ns jx.rd (:require [jx.rdrs]))\n(defn -main [& _] (println #jx/up "shout"))\n' > "$jx/src/jx/rd.clj"
jx_check "data_readers.jolt registers a tag" "SHOUT" \
         "$(JOLT_PWD="$jx" $jolt run -m jx.rd 2>&1 | tail -1)"
# a data_readers file with every entry commented out
printf '{\n ;jx/up jx.rdrs/up\n}\n' > "$jx/src/data_readers.jolt"
jx_check "an empty data_readers map loads" "loaded 7" \
         "$(JOLT_PWD="$jx" $jolt run -m jx.ld 2>&1 | tail -1)"
# A RELATIVE file: URL resolves against the project directory, like the JVM
# resolving one against user.dir. Only visible with JOLT_PWD set: the launcher
# cd's to the jolt root, so a bare relative path here used to read from THERE and
# the URL came back FileNotFoundException for a file sitting in the project.
printf 'relative-url-ok\n' > "$jx/rel-probe.txt"
jx_check "a relative file: URL resolves against the project dir" "relative-url-ok" \
         "$(JOLT_PWD="$jx" $jolt -e '(print (slurp (java.net.URL. "file:rel-probe.txt")))' 2>&1 | tail -1)"
jx_check "and through openStream, which is a byte stream" "relative-url-ok" \
         "$(JOLT_PWD="$jx" $jolt -e '(print (.readLine (java.io.BufferedReader. (java.io.InputStreamReader. (.openStream (java.net.URL. "file:rel-probe.txt")) "UTF-8"))))' 2>&1 | tail -1)"
# a missing namespace names .jolt in the error, so the extension is discoverable
miss="$(JOLT_PWD="$jx" $jolt -e "(require 'jx.nope)" 2>&1 | head -1)"
case "$miss" in
  *jx/nope.jolt*) pass=$((pass + 1)) ;;
  *) echo "  FAIL: a missing ns should name .jolt in the error"
     echo "    got \`$miss\`"; fails=$((fails + 1)) ;;
esac
rm -rf "$jx"

# CLI trailing-args / POSIX end-of-options. After -e EXPR the remaining argv are
# *command-line-args* (nil when empty); a leading "--" terminates option parsing
# and is consumed, so everything after it is literal program data.
cla_check() {
  out="$(eval "$1" 2>/dev/null | tail -1)"
  if [ "$out" = "$2" ]; then pass=$((pass + 1))
  else echo "  FAIL: $1"; echo "    want \`$2\` got \`$out\`"; fails=$((fails + 1)); fi
}
cla_check "$jolt -e '(println *command-line-args*)' one two three" '(one two three)'
cla_check "$jolt -e '(println *command-line-args*)' -- one two"      '(one two)'
cla_check "$jolt -e '(println *command-line-args*)' -- -e"           '(-e)'
cla_check "$jolt -e '(println *command-line-args*)' a -- b -- c"     '(a b -- c)'
cla_check "$jolt -e '(println *command-line-args*)'"                 'nil'
# run FILE -- ... : the "--" is consumed, "-e" stays a program arg.
rc_dir="$(mktemp -d)"; rc="$rc_dir/rc.clj"; printf '(prn *command-line-args*)\n' > "$rc"
cla_check "$jolt run \"$rc\" -- -e x" '("-e" "x")'
rm -rf "$rc_dir"
# read-string does not inherit the file being loaded. rdr-source-file is bound
# around a WHOLE file load, so a (read-string s) the file's own code runs at
# runtime used to come back with forms tagged :file "<that file>", and a read
# error then carried a position into the STRING rendered against that file — a
# framed snippet of a line that had nothing to do with it. Only reachable from
# inside a real load, which is the one place the parameter is set. Nor any
# :line: the JVM's read-string records no position at all, and neither does this
# one; a LineNumberingPushbackReader read does, and still names no file.
rs_dir="$(mktemp -d)"
printf '%s\n' '(ns p)' \
  '(prn [(:file (meta (read-string "(foo)"))) (:line (meta (read-string "(foo)"))) (meta (read (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. "(foo)"))))])' \
  > "$rs_dir/p.clj"
cla_check "$jolt run \"$rs_dir/p.clj\"" '[nil nil {:line 1, :column 1}]'
rm -rf "$rs_dir"
# -m NS -- ... : same end-of-options rule for a namespace -main.
mp="$(mktemp -d)"; mkdir -p "$mp/src"
printf '{:paths ["src"]}\n' > "$mp/deps.edn"
printf '(ns mcmd) (defn -main [& a] (prn *command-line-args*))\n' > "$mp/src/mcmd.clj"
cla_check "JOLT_PWD=\"$mp\" $jolt -m mcmd -- a b" '("a" "b")'
rm -rf "$mp"

# stdin `-`: an (ns …) switch is honored for later forms, so a runtime refer
# into the switched-to ns is visible to a following form's analysis — the same
# as loading a file. Was lost when `-`/-e compiled every form in a hardcoded
# "user" ns (broke `ys -T jolt prog.ys | jolt -`).
ns_dir="$(mktemp -d)"; ns_prog="$ns_dir/p.clj"
printf "(intern (create-ns 'aux) 'AAA 42)\n(ns main)\n(refer 'aux :only '[AAA])\n(println AAA)\n" > "$ns_prog"
cla_check "$jolt - < \"$ns_prog\"" '42'
rm -rf "$ns_dir"

# A dialect-defined use macro owns the quoting of its arguments. The stdin
# evaluator must not quote them first and turn one module spec into (quote ...).
use_dir="$(mktemp -d)"; use_prog="$use_dir/p.clj"
printf '%s\n' \
  '(defmacro use [& specs] `(println (quote ~specs)))' \
  '(use (demo :as d))' > "$use_prog"
cla_check "$jolt - < \"$use_prog\"" '((demo :as d))'
# ... and the same for a dialect-defined require, which shadows core's just as
# a use macro does.
printf '%s\n' \
  '(defmacro require [& specs] `(println (quote ~specs)))' \
  '(require (demo :as d))' > "$use_prog"
cla_check "$jolt - < \"$use_prog\"" '((demo :as d))'
# Shadowing is what turns the convenience off, not the name: an UNshadowed
# top-level use still gets its args auto-quoted, the way require does.
printf '%s\n' \
  '(use [clojure.set :only [union]])' \
  '(prn (union #{1} #{2}))' > "$use_prog"
cla_check "$jolt - < \"$use_prog\"" '#{1 2}'
# The last value of a stdin program is not echoed, and so not looked at: a lazy seq there
# does not run (and an endless one hung).
printf '%s\n' \
  '(println :a)' \
  '(map (fn [x] (println :realized x)) [1 2])' > "$use_prog"
cla_check "$jolt - < \"$use_prog\"" ':a'
# The program reads on in the stdin it came from: a form runs once it and the blank text
# after it are read, whichever way standard input is named, in a project and outside one.
mkdir -p "$use_dir/proj"; printf '{:paths ["."]}\n' > "$use_dir/proj/deps.edn"
printf '%s\n' '(println "line" (read-line))' 'second line' \
  '(println (read) *file* *command-line-args*) :z' '(set! *read-eval* false)' '(println :w' ' (.getLineNumber *in*))' '' ' (foo' > "$use_prog"
dash_want="$(printf 'line second line\n:z nil (a b)\n:w 8\nerror[read/eof]: EOF while reading, starting at line 8\n  --> 9:1')"
for how in "-" "-M -" "run -" "-f -"; do
  for dir in "$use_dir" "$use_dir/proj"; do
    got="$(JOLT_PWD="$dir" $jolt $how a b < "$use_prog" 2>&1)"
    if [ "$got" = "$dash_want" ]; then pass=$((pass + 1)); else
      echo "  FAIL: a program on stdin that reads it too (jolt $how in $dir)"
      echo "    want \`$dash_want\` got \`$got\`"; fails=$((fails + 1)); fi
  done
done
printf '%s\n' '(println :init *command-line-args*) (ns dash.i)' > "$use_prog"
cla_check "$jolt -M -i - -e '(println :main (str *ns*))' a < \"$use_prog\"" ':main user'
rm -rf "$use_dir"

# REPL with trailing discard at EOF exits cleanly without crashing on nil source.
repl_discard_out="$(printf '(+ 1 2)\n#_ 1\n' | $jolt repl 2>&1)"
repl_discard_rc=$?
if [ "$repl_discard_rc" -eq 0 ] && printf '%s' "$repl_discard_out" | grep -q '3' && ! printf '%s' "$repl_discard_out" | grep -qi 'error\|exception'; then
  pass=$((pass + 1))
else
  echo "  FAIL: repl trailing #_ at EOF should exit 0 cleanly (rc=$repl_discard_rc, out=$repl_discard_out)"
  fails=$((fails + 1))
fi

# help prints usage (bare `help` and --help/-h are synonyms) and lists the
# nREPL server as a bare command.
help_out="$($jolt help 2>/dev/null)"
if printf '%s' "$help_out" | grep -q 'nrepl-server'; then
  pass=$((pass + 1))
else
  echo "  FAIL: help should list nrepl-server"
  fails=$((fails + 1))
fi
if [ "$($jolt --help 2>/dev/null)" = "$help_out" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: --help should print the same usage as help"
  fails=$((fails + 1))
fi
# CMD -h / --help prints that command's usage and runs nothing: each command
# parsed its own args and none knew the flag, so nrepl-server --help started a
# server on the default port and repl --help a REPL (#1152).
help_dir="$(mktemp -d)"
help_jolt="$jolt_timeout $(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
for c in run script repl nrepl-server path tasks completions build; do
  out="$(cd "$help_dir" && JOLT_PWD="$help_dir" JOLT_NREPL_PORT=45991 $help_jolt $c --help </dev/null 2>&1)"; rc=$?
  if [ $rc -eq 0 ] && printf '%s' "$out" | grep -q "^  $c " && [ ! -e "$help_dir/.nrepl-port" ]; then
    pass=$((pass + 1))
  else
    echo "  FAIL: $c --help should print its usage and run nothing (exit $rc): $(printf '%s' "$out" | head -2)"
    fails=$((fails + 1))
  fi
done
rm -rf "$help_dir"
# nrepl-server --no-port-file writes no .nrepl-port, and --port-file PATH writes
# the bound port there (relative to the caller's directory) and deletes it on
# the way out. The PATH is not read as the port: `--port-file p.txt 0` binds 0.
nr_dir="$(mktemp -d)"
mkdir -p "$nr_dir/sub"
nr_jolt="$(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
# nr_start waits for the banner while the server is alive, and stops waiting
# the moment it dies, keeping its exit status. A row that fails says which of
# the three it was — the server exited (with what), it was still running with
# no banner, or the banner came — and shows the server's whole output, which
# is stdout and stderr together. CI once saw an empty output with nothing else
# to go on (jolt-qr7o5).
nr_start() {
  rm -f "$nr_dir/out"
  (cd "$nr_dir" && JOLT_PWD="$nr_dir" exec "$nr_jolt" nrepl-server "$@" </dev/null >"$nr_dir/out" 2>&1) &
  nr_pid=$!
  nr_status=""
  nr_i=0
  while [ $nr_i -lt 240 ] && ! grep -q 'started on port' "$nr_dir/out" 2>/dev/null; do
    if ! kill -0 "$nr_pid" 2>/dev/null; then
      wait "$nr_pid" 2>/dev/null; nr_status=$?
      break
    fi
    sleep 0.5; nr_i=$((nr_i + 1))
  done
}
nr_why() {
  if [ -n "$nr_status" ]; then
    printf 'server exited %s after %s polls' "$nr_status" "$nr_i"
  elif kill -0 "$nr_pid" 2>/dev/null; then
    printf 'server still running after %s polls' "$nr_i"
  else
    printf 'server gone after %s polls' "$nr_i"
  fi
  printf '; output: [%s]' "$(cat "$nr_dir/out" 2>/dev/null)"
}
# a server that hung before its banner may not answer TERM either; KILL it
# rather than let the wait wedge the gate
nr_stop() {
  kill "$nr_pid" 2>/dev/null
  nr_j=0
  while [ $nr_j -lt 40 ] && kill -0 "$nr_pid" 2>/dev/null; do sleep 0.5; nr_j=$((nr_j + 1)); done
  kill -9 "$nr_pid" 2>/dev/null
  wait "$nr_pid" 2>/dev/null
}
nr_start 0 --no-port-file
if grep -q 'started on port' "$nr_dir/out" && [ ! -e "$nr_dir/.nrepl-port" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: nrepl-server --no-port-file should start and write no .nrepl-port: $(nr_why)"
  fails=$((fails + 1))
fi
nr_stop
nr_start --port-file sub/p.txt 0
nr_port="$(sed -n 's/.*started on port \([0-9]*\).*/\1/p' "$nr_dir/out")"
if [ -n "$nr_port" ] && [ "$nr_port" != 0 ] && [ "$(cat "$nr_dir/sub/p.txt" 2>/dev/null)" = "$nr_port" ] \
   && [ ! -e "$nr_dir/.nrepl-port" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: nrepl-server --port-file sub/p.txt 0 should write the bound port there: $(nr_why); sub/p.txt: [$(cat "$nr_dir/sub/p.txt" 2>/dev/null)]"
  fails=$((fails + 1))
fi
nr_stop
if [ ! -e "$nr_dir/sub/p.txt" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: nrepl-server should delete its --port-file on the way out"
  fails=$((fails + 1))
fi
# a port file that cannot be written (its directory is missing) still starts
# the server, and says so instead of starting as if nothing were wrong
nr_start --port-file nodir/p.txt 0
if grep -q 'started on port' "$nr_dir/out" && grep -q 'could not write nodir/p.txt' "$nr_dir/out" \
   && ! grep -q 'p.txt written' "$nr_dir/out"; then
  pass=$((pass + 1))
else
  echo "  FAIL: nrepl-server --port-file into a missing directory should warn: $(nr_why)"
  fails=$((fails + 1))
fi
nr_stop
if (cd "$nr_dir" && JOLT_PWD="$nr_dir" $jolt_timeout "$nr_jolt" nrepl-server --port-file </dev/null 2>&1) | grep -q -- '--port-file needs a path'; then
  pass=$((pass + 1))
else
  echo "  FAIL: nrepl-server --port-file with no PATH should say so"
  fails=$((fails + 1))
fi
rm -rf "$nr_dir"
# version / --version are synonyms and name the version.
if $jolt version 2>/dev/null | grep -q '^jolt ' \
   && [ "$($jolt version 2>/dev/null)" = "$($jolt --version 2>/dev/null)" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: version / --version"
  fails=$((fails + 1))
fi
# bare jolt starts a REPL (bb/clj parity): piped stdin evaluates and exits.
repl_out="$(printf '(+ 1 2)\n' | $jolt 2>/dev/null)"
if printf '%s' "$repl_out" | grep -q '3'; then
  pass=$((pass + 1))
else
  echo "  FAIL: bare jolt should start a REPL (got \`$repl_out\`)"
  fails=$((fails + 1))
fi

# Every CLI entry starts in user, like clojure.main's. The image bakes jolt.main
# at heap build, and loading a namespace leaves it current, so -e, the REPL and a
# run's -main all evaluated in jolt.main: a REPL def landed as #'jolt.main/x
# under a prompt that said user.
ns_e="$($jolt -e '(defn h [] 1) (println (str *ns*) (str #'"'"'h))' 2>/dev/null)"
if printf '%s' "$ns_e" | grep -q "^user #'user/h"; then
  pass=$((pass + 1))
else
  echo "  FAIL: -e should evaluate in user (got \`$ns_e\`)"
  fails=$((fails + 1))
fi
repl_ns="$(printf '(in-ns (quote foo))\n(str *ns*)\n' | $jolt repl 2>/dev/null)"
if printf '%s' "$repl_ns" | grep -q '^foo=> "foo"'; then
  pass=$((pass + 1))
else
  echo "  FAIL: the REPL prompt should name the current namespace (got \`$repl_ns\`)"
  fails=$((fails + 1))
fi
# load-string binds *ns* for its load (Compiler.load), so the REPL and nREPL no
# longer get their namespace switch from it leaking: an (ns …) entry still has
# to switch the session, and -e still evaluates its forms in one namespace.
repl_nsf="$(printf '(ns foo)\n(str *ns*)\n(load-string "(ns bar)")\n(str *ns*)\n' | $jolt repl 2>/dev/null)"
if printf '%s' "$repl_nsf" | grep -q '^foo=> "foo"' && ! printf '%s' "$repl_nsf" | grep -q '^bar=>'; then
  pass=$((pass + 1))
else
  echo "  FAIL: an (ns foo) REPL entry should switch the session, a load-string should not (got \`$repl_nsf\`)"
  fails=$((fails + 1))
fi
# A throw while a require loads a namespace leaves the load's CompilerException
# ("Syntax error macroexpanding at ..."), with the throw as its cause. The REPL
# reports the cause's class and message under the form's position, as
# clojure.main's REPL does, instead of the wrapper's message alone (#1627).
rle="$(mktemp -d)"; mkdir -p "$rle/src/rle"
printf '{:paths ["src"]}\n' > "$rle/deps.edn"
printf '(ns rle.boom)\n(throw (ex-info "the real reason" {:k 1}))\n' > "$rle/src/rle/boom.clj"
repl_le="$(printf "(require 'rle.boom)\n(load-string \"(/ 1 0)\")\n(throw (ex-info \"plain\" {}))\n" \
  | JOLT_PWD="$rle" JOLT_TRACE=0 $jolt repl 2>/dev/null)"
if printf '%s\n' "$repl_le" | grep -qx 'user=> error: Execution error (ExceptionInfo) at (rle/boom.clj:2:1).' \
   && printf '%s\n' "$repl_le" | grep -qx 'the real reason' \
   && printf '%s\n' "$repl_le" | grep -qx 'user=> error: Execution error (ArithmeticException) at (1:1).' \
   && printf '%s\n' "$repl_le" | grep -qx 'Divide by zero' \
   && printf '%s\n' "$repl_le" | grep -qx 'user=> error: plain'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a load error at the REPL should report its cause (got \`$repl_le\`)"
  fails=$((fails + 1))
fi
rm -rf "$rle"
e_nsf="$($jolt -e '(ns foo) (println *ns*)' 2>/dev/null | tail -1)"
# println writes a namespace as the JVM does, Object's #object form with the
# name unquoted
case "$e_nsf" in
  "#object[clojure.lang.Namespace 0x"*" foo]") e_nsf_ok=1 ;;
  *) e_nsf_ok= ;;
esac
if [ -n "$e_nsf_ok" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: -e \"(ns foo) (println *ns*)\" should print foo's #object form (got \`$e_nsf\`)"
  fails=$((fails + 1))
fi
check '(do (require (quote jolt.nrepl)) (let [r1 (jolt.nrepl/evaluate "(ns nr-sw.a)" "user") r2 (jolt.nrepl/evaluate "(str *ns*)" (:ns r1)) r3 (jolt.nrepl/evaluate "(in-ns (quote nr-sw.b))" (:ns r2)) r4 (jolt.nrepl/evaluate "(str *ns*)" (:ns r3))] [(:ns r1) (:value r2) (:ns r3) (:value r4) (str *ns*)]))' '["nr-sw.a" "\"nr-sw.a\"" "nr-sw.b" "\"nr-sw.b\"" "user"]'
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "load-file" "file" "(ns nr-lf.a) (def z 3)" "ns" "user" :reply #(swap! sent conj %)}) [(some #(get % "ns") @sent) @(resolve (quote nr-lf.a/z))]))' '["user" 3]'
# completions decode prefix and ns from the wire's latin1 as UTF-8 when no
# middleware has (jolt-lang/nrepl#27's wrap-utf8 marks a request it decoded,
# and that one is taken as it is)
check '(do (require (quote jolt.nrepl)) (create-ns (quote nr-ütf)) (intern (quote nr-ütf) (quote café-x) 1) (let [w (fn [s] (String. (.getBytes s "UTF-8") "ISO-8859-1")) c (fn [req] (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) (assoc req "op" "completions" :reply #(swap! sent conj %))) (mapv #(get % "candidate") (get (first @sent) "completions"))))] [(c {"prefix" (w "café") "ns" (w "nr-ütf")}) (c {"prefix" "café" "ns" "nr-ütf" :nrepl.middleware.utf8/decoded true})]))' '[["café-x"] ["café-x"]]'
# a prefix with a dot in it completes to a class's full name, once
check '(do (require (quote jolt.nrepl)) (jolt.nrepl/completions "java.io.FileR" "user"))' '[{"candidate" "java.io.FileReader", "type" "class"}]'
nsm="$(mktemp -d)"
mkdir -p "$nsm/src/nsm"
printf '{:paths ["src"]}\n' > "$nsm/deps.edn"
printf '(ns nsm.core)\n(defn -main [& _] (println (str *ns*)))\n' > "$nsm/src/nsm/core.clj"
nsm_out="$(JOLT_PWD="$nsm" $jolt run -m nsm.core 2>/dev/null | tail -1)"
if [ "$nsm_out" = "user" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: run -m should invoke -main in user (got \`$nsm_out\`)"
  fails=$((fails + 1))
fi
rm -rf "$nsm"

# The runtime's shared side-tables (metadata, the variadic fixed-arity registry)
# must survive concurrent access: a Chez hashtable is not thread-safe, and
# unsynchronized mutation corrupts it into a SIGSEGV inside the collector or a
# hang. This runs a core.async pipeline sweep with a hand-rolled VARIADIC
# transducer, which is what actually reproduced — the built-in (map f) does not.
tt_out="$($jolt run test/chez/thread-tables.clj 2>&1)"
if printf '%s' "$tt_out" | grep -q 'THREAD-TABLES OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: shared side-tables under concurrent access"
  echo "    $(printf '%s' "$tt_out" | tail -1)"
  fails=$((fails + 1))
fi

# A thread starts with nothing of what its creator was in the middle of (Chez copies
# every thread parameter into it), and a pool's worker lives as long as the process.
ts_out="$($jolt run test/chez/thread-start-test.clj 2>&1)"
if printf '%s' "$ts_out" | grep -q 'THREAD START OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: what a new thread starts with"
  printf '%s\n' "$ts_out" | tail -20 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# System/exit ends the PROCESS from whichever thread calls it, with that thread's
# status, the way System.exit does on the JVM (checked against Clojure 1.12.3).
# Chez's exit unwinds only the calling thread, so this used to be a silent no-op
# off the main thread: the program carried on and nothing said a thread had asked
# it to stop. A watchdog is the shape that wants it — it could name the hang it
# found and not end it (jolt-7xls).
ex_dir="$(mktemp -d)"
{ echo '(.start (Thread. (fn [] (Thread/sleep 100) (println "child exiting") (System/exit 3))))'
  echo '(Thread/sleep 5000)'
  echo '(println "MAIN STILL ALIVE")'
} > "$ex_dir/x.clj"
ex_out="$($jolt run "$ex_dir/x.clj" 2>&1)"; ex_st=$?
if [ "$ex_st" = "3" ] && ! printf '%s' "$ex_out" | grep -q 'MAIN STILL ALIVE'; then
  pass=$((pass + 1))
else
  echo "  FAIL: System/exit on a spawned thread should end the process with its status"
  echo "    exit $ex_st: $(printf '%s' "$ex_out" | tail -1)"
  fails=$((fails + 1))
fi
# Its own buffered output survives: the hard exit does not run Chez's exit
# handlers, so it owes the flush they would have done.
printf '(.start (Thread. (fn [] (print "partial-line") (System/exit 4))))\n(Thread/sleep 5000)\n' > "$ex_dir/y.clj"
exf_out="$($jolt run "$ex_dir/y.clj" 2>&1)"; exf_st=$?
if [ "$exf_st" = "4" ] && [ "$exf_out" = "partial-line" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: unflushed output from an exiting thread was lost (exit $exf_st, got \`$exf_out\`)"
  fails=$((fails + 1))
fi
rm -rf "$ex_dir"

# The process ends when -main returns AND every non-daemon Thread the program
# started has finished, as on the JVM; a daemon thread does not hold it open.
# .setDaemon used to be accepted and ignored, and the process ended the moment
# -main returned, so work handed to a started Thread was lost at exit.
dm_dir="$(mktemp -d)"
printf '(.start (Thread. (fn [] (Thread/sleep 300) (println "worker done"))))\n(println "main done")\n' > "$dm_dir/nd.clj"
dm_out="$($jolt run "$dm_dir/nd.clj" 2>&1)"
if [ "$dm_out" = "main done
worker done" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: a non-daemon thread should keep the process alive after -main returns"
  echo "    got \`$(printf '%s' "$dm_out" | tr '\n' '|')\`"
  fails=$((fails + 1))
fi
# Timed in milliseconds (date +%s is whole seconds, so "< 4" meant anywhere from
# 3 to 4 s) against a daemon that sleeps 20 s: a run that waited for it takes
# 20 s, one that did not takes well under a second, so a 10 s cap sits far from
# both and a loaded machine slowing jolt's startup cannot reach it.
printf '(doto (Thread. (fn [] (Thread/sleep 20000) (println "DAEMON STILL ALIVE"))) (.setDaemon true) (.start))\n(println "main done")\n' > "$dm_dir/d.clj"
dm_now_ms() { perl -MTime::HiRes=time -e 'printf "%d\n", time * 1000'; }
dm_t0=$(dm_now_ms)
dm_out="$($jolt run "$dm_dir/d.clj" 2>&1)"
dm_dt=$(( $(dm_now_ms) - dm_t0 ))
if [ "$dm_out" = "main done" ] && [ "$dm_dt" -lt 10000 ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: a daemon thread should not keep the process alive (took ${dm_dt}ms, got \`$(printf '%s' "$dm_out" | tr '\n' '|')\`)"
  fails=$((fails + 1))
fi
rm -rf "$dm_dir"

# A report names a file the way jank does: ./ relative to the directory the
# program was started from, ~/ under the home directory, else in full. A
# ./-prefixed argument used to come back as ././x.clj, and an absolute path
# under the current directory was printed whole.
pp_dir="$(mktemp -d)"
pp_jolt="$(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
printf '(throw (ex-info "boom" {}))\n' > "$pp_dir/x.clj"
pp_out="$(cd "$pp_dir" && JOLT_PWD="$pp_dir" "$pp_jolt" run ./x.clj 2>&1)"
if printf '%s' "$pp_out" | grep -q 'at \./x\.clj:1:1'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a ./-prefixed script should be reported as ./x.clj"
  echo "    $(printf '%s' "$pp_out" | grep 'at ' | head -1)"
  fails=$((fails + 1))
fi
pp_out="$(cd "$pp_dir" && JOLT_PWD="$pp_dir" "$pp_jolt" run "$pp_dir/x.clj" 2>&1)"
if printf '%s' "$pp_out" | grep -q 'at \./x\.clj:1:1'; then
  pass=$((pass + 1))
else
  echo "  FAIL: an absolute script path under the current directory should be reported as ./x.clj"
  echo "    $(printf '%s' "$pp_out" | grep 'at ' | head -1)"
  fails=$((fails + 1))
fi
pp_home="$(mktemp -d "$HOME/.jolt-smoke-XXXXXX")"
printf '(throw (ex-info "boom" {}))\n' > "$pp_home/y.clj"
pp_out="$(cd "$pp_dir" && JOLT_PWD="$pp_dir" "$pp_jolt" run "$pp_home/y.clj" 2>&1)"
if printf '%s' "$pp_out" | grep -q "at ~/$(basename "$pp_home")/y\.clj:1:1"; then
  pass=$((pass + 1))
else
  echo "  FAIL: a script under the home directory should be reported as ~/…"
  echo "    $(printf '%s' "$pp_out" | grep 'at ' | head -1)"
  fails=$((fails + 1))
fi
rm -rf "$pp_dir" "$pp_home"

# Starting jolt where there is no project and naming a namespace it cannot find
# says so: the old report was only "Could not locate app/core", which reads as a
# missing namespace when the real problem is the directory.
np_dir="$(mktemp -d)"
np_jolt="$(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
np_out="$(cd "$np_dir" && JOLT_PWD="$np_dir" "$np_jolt" run -m app.core 2>&1)"
if printf '%s' "$np_out" | grep -q 'No project found in .* (no deps.edn or bb.edn)'; then
  pass=$((pass + 1))
else
  echo "  FAIL: run -m outside a project should say no project was found"
  echo "    $(printf '%s' "$np_out" | head -1)"
  fails=$((fails + 1))
fi
rm -rf "$np_dir"

# A readiness registration must never be lost. jolt.io-poller drained its pending
# registrations in two critical sections, so one landing in between was erased
# before reaching the kqueue/epoll set and the fiber waiting on that fd never
# resumed — unfixed this workload loses ~11% of its registrations.
pr_out="$($jolt run test/chez/poller-registration.clj 2>&1)"
if printf '%s' "$pr_out" | grep -q 'POLLER-REGISTRATION OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: readiness registrations lost under concurrent parking"
  # Print every POLLER line, not just the verdict. The case deliberately prints
  # POLLER-DEBUG — jolt.io-poller/debug-state captured BEFORE the round's closes
  # tear the evidence down — to say which stage dropped the wakeup: still :pending
  # (never drained), waiters parked with no event (kernel set), or fired with no
  # waiters left (resume lost). `tail -1` kept only the verdict and discarded exactly
  # that, which is why the first occurrence on record could not be attributed to
  # a stage.
  #
  # WHAT THIS ACTUALLY CAUGHT (2026-08-30). Not a lost registration: the poller
  # was innocent every time. jolt.socket's io-call read errno AFTER the syscall,
  # and twice -- once for EINTR, once for EAGAIN. errno survives only until the
  # next thing that can set it, and reading it is itself a foreign call, so under
  # load recv's EAGAIN (35) read back as ENOMEM (12): the retry branch was missed,
  # the -1 fell through, and do-recv answered EOF on a live connection. The go
  # block then threw on (String. b 0 -1 "UTF-8"), its channel closed empty, and
  # alts!! returned nil instantly -- which this case reports as a lost
  # registration. 13 of 60 runs under load; 0 of 100 with errno captured at the
  # syscall. Guarded now by host/chez/errno-check.sh.
  #
  # Two things worth keeping from the hunt. The failing run is FASTER than a
  # passing one (it stops at the losing round) and no timeout elapses -- that is
  # what says "channel closed empty", not "wakeup lost". And the exception was in
  # the captured output all along; the tail -1 that this block replaced is what
  # hid it.
  #
  # To reproduce the class: saturate the CPU (eight background
  # `jolt -e '(reduce + (map inc (range 3000000)))'` loops) and run this case in a
  # loop. On an idle machine it is ~0 in 145 runs, which is why it only ever
  # appeared inside a parallel `make test`. Instrumenting the case itself changes
  # the answer -- a probe in one-round took 6-of-60 to 0-of-60 -- so measure the
  # rate before concluding anything from a quiet run, and probe the runtime
  # rather than the workload.

  # EVERYTHING, not just the POLLER lines. The cause turned out to be an
  # exception printed by the go block ("Exception in go/fiber body (channel
  # closed)"), which a ^POLLER filter drops on the floor — the same mistake as
  # the tail -1 this replaced, one level up.
  printf '%s\n' "$pr_out" | sed 's/^/    /' 
  fails=$((fails + 1))
fi

# Retiring a registration must not cost the poller its ability to report readiness.
# Two holes, one per platform, both invisible to the case above (which is read-only
# on eight distinct fds, so no fd carries two filters and none closes with a delete
# for it in flight): on kqueue a refused EV_DELETE was re-issued forever, and since
# kevent returns as soon as a changelist entry errors and reports only the error, one
# closed socket stopped every readiness report in the process; on epoll, which has no
# per-direction delete, retiring one direction of an fd took the other one with it.
# A park is one wait and one poller round, and a registration made directly with the
# kernel wakes the direction it should and ends a wait the kernel refuses.
pd_out="$($jolt run test/chez/poller-direct.clj 2>&1)"
if printf '%s' "$pd_out" | grep -q 'POLLER-DIRECT OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: poller-direct"
  printf '%s\n' "$pd_out" | grep "^POLLER" | sed "s/^/    /"
  fails=$((fails + 1))
fi

# A fiber wait registers its direction once, edge-triggered, until forget!: an edge
# nobody heard ends the next wait once, forget! leaves the number clean, every
# waiter on a direction hears the edge, and a busy run loses no wakeup.
pp_out="$($jolt run test/chez/poller-persistent.clj 2>&1)"
if printf '%s' "$pp_out" | grep -q 'POLLER-PERSISTENT OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: poller-persistent"
  printf '%s\n' "$pp_out" | grep "^POLLER" | sed "s/^/    /"
  fails=$((fails + 1))
fi

# A compile that starts inside another form's emit (a nested eval) gets
# emit state of its own: nothing it hoists lands in the outer form (#2193).
nc_out="$($jolt run test/chez/nested-compile.clj 2>&1)"
if printf '%s' "$nc_out" | grep -q 'NESTED-COMPILE OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: nested-compile"
  printf '%s\n' "$nc_out" | grep "^NESTED-COMPILE" | sed "s/^/    /"
  fails=$((fails + 1))
fi

# A memory fault's stack trace is the program's frames where it faulted, not the
# catch's (chez-patches/0016; #2259, #2266). The fault's own report goes to
# stderr; only the verdict line is read. A kernel without the patch skips,
# unless JOLT_REQUIRE_LOCKFREE_CHEZ=1 says it must carry the patches (CI).
ft_out="$($jolt run test/chez/fault-trace.clj 2>/dev/null)"
if printf '%s' "$ft_out" | grep -q 'FAULT-TRACE OK' \
   || { printf '%s' "$ft_out" | grep -q 'FAULT-TRACE SKIP' && [ "${JOLT_REQUIRE_LOCKFREE_CHEZ:-}" != "1" ]; }; then
  pass=$((pass + 1))
else
  echo "  FAIL: fault-trace"
  printf '%s\n' "$ft_out" | grep "^FAULT-TRACE" | sed "s/^/    /"
  fails=$((fails + 1))
fi

# A ReferenceQueue polled from four threads while its referents are collected
# hands out every reference exactly once (#2259): its guardian is drained under
# the queue's lock, where two unlocked drains could corrupt it for good.
rq_out="$($jolt run test/chez/refqueue-pollers.clj 2>&1)"
if printf '%s' "$rq_out" | grep -q 'REFQUEUE-POLLERS OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: refqueue-pollers"
  printf '%s\n' "$rq_out" | grep -m3 "REFQUEUE-POLLERS\|invalid memory" | sed "s/^/    /"
  fails=$((fails + 1))
fi

# A reference makes one trip through its queue with the collector in the loop:
# a cleared one is not enqueued, a hand-enqueued one is not enqueued again when
# its referent goes, and remove() blocks for the collector and ends on an
# interrupt (#2259 follow-up).
rl_out="$($jolt run test/chez/refqueue-lifecycle.clj 2>&1)"
if printf '%s' "$rl_out" | grep -q 'REFQUEUE-LIFECYCLE OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: refqueue-lifecycle"
  printf '%s\n' "$rl_out" | grep -m3 "REFQUEUE-LIFECYCLE\|invalid memory" | sed "s/^/    /"
  fails=$((fails + 1))
fi

pt_out="$($jolt run test/chez/poller-retirement.clj 2>&1)"
if printf '%s' "$pt_out" | grep -q 'POLLER-RETIREMENT OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: retiring a registration cost the poller a readiness report"
  # Same reasoning as the case above: print every POLLER line, since the
  # POLLER-DEBUG table says which direction of which fd was left parked. NO-SHAPE
  # is its own verdict — the round could not build the two-directions-parked state
  # it exists to test, so a pass would have meant nothing.
  if printf '%s' "$pt_out" | grep -q '^POLLER'; then
    printf '%s\n' "$pt_out" | grep '^POLLER' | sed 's/^/    /'
  else
    printf '%s\n' "$pt_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# One monitor, contended by a real thread and by fibers at once (jolt-dfuo). This
# case lives HERE rather than in `make fibers` because a regression wedges every
# thread in the process, so the report has to come from outside it: the per-case
# cap above turns the wedge into a named failing case, which is the whole reason
# cap.sh exists (jolt-8tma). The case checks exclusion as well as liveness — its
# counter is a plain array element, so a lost increment is a lost monitor.
mc_out="$($jolt run test/chez/monitor-contention.clj 2>&1)"
if printf '%s' "$mc_out" | grep -q 'MONITOR-CONTENTION OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a monitor contended by a thread and fibers did not complete"
  echo "    $(printf '%s' "$mc_out" | tail -1)"
  fails=$((fails + 1))
fi

# A fiber must never block or occupy its carrier (jolt-x1no). Sixteen checks —
# promise and future deref, Thread.join, CountDownLatch.await, a task Future's get,
# awaitTermination, a piped stream read, agent await, .waitFor on a subprocess,
# read-line and Object.wait — each exercised by two fibers on ONE carrier: a waiter
# and, behind it in the queue, the releaser or sibling that only runs if the waiter
# gave the carrier up. If the waiter keeps it, that second fiber never runs at all,
# so every case is a hang rather than a stall. Four have no releaser and check the
# other half, that a fiber parked with a DEADLINE is woken at it. Unfixed this
# reports 12 of 12.
fb_out="$($jolt run test/chez/fiber-blocking.clj 2>&1)"
if printf '%s' "$fb_out" | grep -q 'FIBER-BLOCKING OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a fiber blocked its carrier on a condition variable"
  echo "    $(printf '%s' "$fb_out" | tail -1)"
  fails=$((fails + 1))
fi

# A fiber that parks, or whose time slice ends, inside a host operation resumes with
# that operation's file and buffers intact. Unfixed the copies fail on a closed port
# and the iconv decode aborts the process.
fc_out="$($jolt run test/chez/fiber-cleanup.clj 2>&1)"
if printf '%s' "$fc_out" | grep -q 'FIBER-CLEANUP OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a park ran the cleanup of a host operation still in progress"
  printf '%s\n' "$fc_out" | tail -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# The same shape one lock over: a namespace whose load PARKS, required at once by
# fibers spread across eight carriers and by a thread (jolt-04ee). Here for the same
# reason as the case above — a regression used to wedge the process, so the cap is
# the report — and at eight carriers for the same reason too, since the hazard needs
# several of them rewinding parked waiters at once. concurrent-require.clj covers the
# parked load in depth but pins ONE carrier, which is the configuration where this
# cannot happen. Now that the rule is checked at the switch, a regression fails this
# deterministically (16 of 17 askers, verified by reverting the loader) rather than
# on some fraction of runs.
rc_out="$($jolt run test/chez/require-contention.clj 2>&1)"
if printf '%s' "$rc_out" | grep -q 'REQUIRE-CONTENTION OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a parked load contended by fibers on many carriers and a thread"
  echo "    $(printf '%s' "$rc_out" | tail -1)"
  fails=$((fails + 1))
fi

# A require on another thread does not move this thread's *ns* (jolt-1gk): the
# loader binds *ns* for the load, so a conveyed frame is never written. The
# contention case above hit it on some runs; this one pins it every run.
ni_out="$($jolt run test/chez/require-ns-isolation.clj 2>&1)"
if printf '%s' "$ni_out" | grep -q 'REQUIRE-NS-ISOLATION OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a require on another thread moved this thread's *ns*"
  echo "    $(printf '%s' "$ni_out" | tail -1)"
  fails=$((fails + 1))
fi

# Object.wait's release zeroes the monitor's count BEFORE it frees the word
# (jolt-are): zeroed after, it could clobber a fast enter's count, and that
# owner's exit left the monitor held for good. One-key ConcurrentHashMap.merge
# from four threads hung within a few rounds before the fix.
mw_out="$($jolt run test/chez/monitor-wait-count.clj 2>&1)"
if printf '%s' "$mw_out" | grep -q 'MONITOR-WAIT-COUNT OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a monitor wait clobbered the next owner's hold count"
  echo "    $(printf '%s' "$mw_out" | tail -1)"
  fails=$((fails + 1))
fi

# tryLock on a free lock never refuses: the claim retries a weak CAS that
# failed spuriously (arm64) instead of answering false.
tl_out="$($jolt run test/chez/trylock-free.clj 2>&1)"
if printf '%s' "$tl_out" | grep -q 'TRYLOCK-FREE OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: tryLock refused a free lock"
  echo "    $(printf '%s' "$tl_out" | tail -1)"
  fails=$((fails + 1))
fi

# Monitor hand-off (jolt#1654): a release signals one thread, so a stranded waiter
# shows as a deadline failure.
mh_out="$($jolt run test/chez/monitor-handoff.clj 2>&1)"
if printf '%s' "$mh_out" | grep -q 'MONITOR-HANDOFF OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a monitor release stranded a waiting thread"
  echo "    $(printf '%s' "$mh_out" | tail -1)"
  fails=$((fails + 1))
fi

# The same hand-off with threads and fibers queued on one monitor together.
mtf_out="$($jolt run test/chez/monitor-threads-fibers.clj 2>&1)"
if printf '%s' "$mtf_out" | grep -q 'MONITOR-THREADS-FIBERS OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a monitor shared by threads and fibers lost a waiter or an increment"
  echo "    $(printf '%s' "$mtf_out" | tail -1)"
  fails=$((fails + 1))
fi

# One paren too many must FAIL the file, not truncate it. The loader read forms
# with the non-top-level reader, which parks on a stray `)` rather than raising,
# and the loop read a parked position as end of input: everything after the paren
# was dropped and the run exited 0. A test file that lost its entire body that way
# still looked like a pass, which is how this was found (jolt-3amm).
stray_dir="$(mktemp -d)"
printf '(println "before")\n)\n(println "after")\n' > "$stray_dir/stray.clj"
stray_out="$($jolt run "$stray_dir/stray.clj" 2>&1)"; stray_st=$?
if [ "$stray_st" != "0" ] && printf '%s' "$stray_out" | grep -q 'Unmatched delimiter'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a stray close paren should fail the load, not drop the rest of the file"
  echo "    exit $stray_st: $(printf '%s' "$stray_out" | tail -1)"
  fails=$((fails + 1))
fi
if printf '%s' "$stray_out" | grep -q 'after'; then
  echo "  FAIL: forms after the stray paren ran anyway"
  fails=$((fails + 1))
else
  pass=$((pass + 1))
fi
rm -rf "$stray_dir"

# Two threads requiring one namespace must load it once, and neither may return
# from require until it is whole. Nothing serialized load-namespace* before, so
# both ran the target's top level, and the mark-before-load that terminates a
# require cycle told the second thread "loaded" while the file was still running.
# The loader follows JLS 12.4.2 per namespace now; unfixed this reports 7 of 8
# threads returning early. Two passes over one AOT cache: a load that parks has to
# resume from the cached artifact as it does from source.
cr_cache="$(mktemp -d)"
for cr_pass in cold warm; do
  cr_out="$(JOLT_CACHE_DIR="$cr_cache" $jolt run test/chez/concurrent-require.clj 2>&1)"
  if printf '%s' "$cr_out" | grep -q 'CONCURRENT-REQUIRE OK'; then
    pass=$((pass + 1))
  else
    echo "  FAIL: concurrent require of one namespace, $cr_pass cache"
    echo "    $(printf '%s' "$cr_out" | tail -1)"
    fails=$((fails + 1))
  fi
done
rm -rf "$cr_cache"

# One require of several unloaded namespaces loads them in the order written, on
# the requiring thread, each to its end before the next starts: a failing target
# stops the require where it failed, and a target that requires a namespace the
# caller is loading, or another target, is re-entry. Two passes over one AOT
# cache and one set of files: the second loads from the cache what the first
# compiled, and must leave what the first left.
mr_cache="$(mktemp -d)"
mr_root="$(mktemp -d)"
for mr_pass in cold warm; do
  mr_out="$(JOLT_CACHE_DIR="$mr_cache" MULTIREQ_ROOT="$mr_root" $jolt run test/chez/multi-require.clj 2>&1)"
  if printf '%s' "$mr_out" | grep -q 'MULTI-REQUIRE OK'; then
    pass=$((pass + 1))
  else
    echo "  FAIL: require of several namespaces ($mr_pass)"
    printf '%s\n' "$mr_out" | grep -E 'FAIL|rror' | head -8 | sed 's/^/    /'
    fails=$((fails + 1))
  fi
done
rm -rf "$mr_cache" "$mr_root" 2>/dev/null || true

# A dynamic var must still read its binding after the read path learned to skip
# the walk for vars nobody binds (jolt-3bo). The gate is the two push sites that
# do NOT go through push-thread-bindings — the loader's per-file vars and the
# agent's *agent* — because the ordinary binding path keeps working when those
# forget to flag the cell, and the var then silently reads its root.
db_out="$($jolt run test/chez/dyn-binding.clj 2>&1)"
if printf '%s' "$db_out" | grep -q 'DYN-BINDING OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: dynamic var binding semantics"
  printf '%s\n' "$db_out" | tail -4 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# clojure.test extension points (assert-expr / do-report / report) need separate
# top-level forms — assert-expr must register before `is` expands — so this is a
# multi-form `jolt run`, not an -e one-liner. The file self-checks its tallies.
ct_out="$($jolt run test/chez/clojure-test.clj 2>/dev/null)"
if printf '%s' "$ct_out" | grep -q 'CLOJURE-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.test extension points"
  echo "    $(printf '%s' "$ct_out" | grep CLOJURE-TEST | tail -1)"
  fails=$((fails + 1))
fi

# The rest of clojure.test's public surface — *test-out*/with-test-out,
# successful?, compose/join-fixtures, assert-predicate/assert-any/try-expr,
# function?, *load-tests*, set-test/deftest-, test-ns/test-all-vars/run-test-var.
# Test runners and reporters reach for these; every expectation is certified
# against reference clojure.test.
cta_out="$($jolt run test/chez/clojure-test-api.clj 2>/dev/null)"
if printf '%s' "$cta_out" | grep -q 'CLOJURE-TEST-API OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.test public surface"
  echo "    $(printf '%s' "$cta_out" | grep CLOJURE-TEST-API-RESULT | tail -1)"
  printf '%s' "$cta_out" | grep 'clojure-test-api FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# Thread.getStackTrace / StackTraceElement: frames reconstructed the way an
# uncaught error's backtrace is, named like the JVM's (ns$fn). test.check's
# clojure-test reporter walks this stack for an assertion's file:line.
st_out="$($jolt run test/chez/stack-trace-test.clj 2>/dev/null)"
if printf '%s' "$st_out" | grep -q 'STACK-TRACE OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: Thread.getStackTrace"
  echo "    $(printf '%s' "$st_out" | grep STACK-TRACE-RESULT | tail -1)"
  printf '%s' "$st_out" | grep 'stack-trace FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# clojure.zip + clojure.data: the surface data.zip and cider-nrepl drive, including
# the SHAPE of a diff result (its map arm is a seq, its vector/set arms are
# vectors). Both load on require, so they cannot be corpus rows.
zd_out="$($jolt run test/chez/zip-data-test.clj 2>/dev/null)"
if printf '%s' "$zd_out" | grep -q 'ZIP-DATA OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.zip / clojure.data"
  echo "    $(printf '%s' "$zd_out" | grep ZIP-DATA-RESULT | tail -1)"
  printf '%s' "$zd_out" | grep 'zip-data FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# clojure.datafy: cannot be corpus rows (a qualified reference in the same form
# as its require compiles before the require runs), and the arms only fire if the
# value reports a class more specific than Object — which is what an atom, a
# throwable and a namespace now do. The file runs unchanged on reference Clojure
# and prints the same DATAFY OK there.
df_out="$($jolt run test/chez/datafy-test.clj 2>/dev/null)"
if printf '%s' "$df_out" | grep -q 'DATAFY OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.datafy"
  printf '%s' "$df_out" | grep 'datafy FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# datafy on core.async channels and buffers. Unchanged on reference Clojure with
# core.async 1.9.865 on the classpath.
da_out="$($jolt run test/chez/datafy-async-test.clj 2>/dev/null)"
if printf '%s' "$da_out" | grep -q 'DATAFY-ASYNC OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.datafy on core.async"
  printf '%s' "$da_out" | grep 'datafy-async FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# clojure.core.protocols' reduce protocols called directly. The file runs
# unchanged on reference Clojure and prints the same CORE-PROTOCOLS OK there.
cp_out="$($jolt run test/chez/core-protocols-test.clj 2>/dev/null)"
if printf '%s' "$cp_out" | grep -q 'CORE-PROTOCOLS OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.core.protocols"
  printf '%s' "$cp_out" | grep 'core-protocols FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# into and vec resumed by a continuation a mapping fn or a source's reduce
# captured: jolt.scheme's call/cc, so a file rather than corpus rows.
ir_out="$($jolt run test/chez/into-reentry-test.clj 2>&1)"
if printf '%s' "$ir_out" | grep -q 'INTO-REENTRY OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: into/vec continuation re-entry"
  printf '%s\n' "$ir_out" | sed 's/^/    /'
  fails=$((fails + 1))
fi

# A long lazy source of few keys into a map or set holds no more than the target
# and a bounded batch, as the JVM's transient fold does.
irt_out="$($jolt run test/chez/into-retention-test.clj 2>&1)"
if printf '%s' "$irt_out" | grep -q 'INTO-RETENTION OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: into/set/frequencies retention over a long lazy source"
  printf '%s\n' "$irt_out" | sed 's/^/    /'
  fails=$((fails + 1))
fi

# A multi-shot continuation resumed after the I/O it was captured in moved on:
# data.json refuses a resumed key-fn/value-fn, and a lazy seq ends at a chunk
# whose realization was escaped, as the JVM's does after a throw.
cio_out="$($jolt run test/chez/continuation-io-test.clj 2>&1)"
if printf '%s' "$cio_out" | grep -q 'CONTINUATION-IO OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: continuation re-entry across I/O and lazy seq realization"
  printf '%s\n' "$cio_out" | sed 's/^/    /'
  fails=$((fails + 1))
fi

# jsonista.core (compatibility/): a file rather than corpus rows, so the
# functions it calls have a caller code readers can see.
jsn_test_out="$($jolt run test/chez/jsonista-test.clj 2>/dev/null)"
if printf '%s' "$jsn_test_out" | grep -q 'JSONISTA OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jsonista.core"
  printf '%s' "$jsn_test_out" | grep -A2 'jsonista FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# The same data.json reader cases run unchanged on JVM Clojure with data.json 2.5.2.
if json_read_out="$($jolt run test/chez/data-json-read-test.clj 2>&1)"; then
  pass=$((pass + 1))
else
  echo "  FAIL: data.json read-str callbacks"
  printf '%s\n' "$json_read_out" | sed 's/^/    /'
  fails=$((fails + 1))
fi

# Protocol identity across namespaces. Two namespaces each define a protocol named
# Greet and extend it to Object; they are distinct interfaces, so each namespace
# keeps its own impl, and a record in one namespace does not answer instance? for
# a same-named protocol in the other. Keying by the SIMPLE name made the second
# extend replace the first — a silent wrong answer rather than a crash, and it
# needs two namespaces, so it is a fixture rather than a corpus row.
pc_want="A=:from-A B=:from-B reified=:reified-A cross-instance=false own-instance=true satisfies=true"
pc_jolt="$(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
pc_out="$(cd "$root/test/chez/proto-collision-app" && "$pc_jolt" -M -m app.core 2>/dev/null)"
if [ "$pc_out" = "$pc_want" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: protocol identity fixture"
  echo "    want: $pc_want"
  echo "    got:  $pc_out"
  fails=$((fails + 1))
fi

# clojure.stacktrace: the surface test runners print an errored test with (kaocha
# calls print-cause-trace, clojure.test's reporter print-stack-trace). Loads on
# require, so it cannot be a corpus row either. The frame list is empty on jolt —
# tail calls leave nothing to report — but the throwable line, the ex-data and the
# Caused by chain match reference Clojure exactly, and that is what is pinned.
st_out="$($jolt run test/chez/stacktrace-test.clj 2>/dev/null)"
if printf '%s' "$st_out" | grep -q 'STACKTRACE OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.stacktrace"
  echo "    $(printf '%s' "$st_out" | grep STACKTRACE-RESULT | tail -1)"
  printf '%s' "$st_out" | grep 'stacktrace FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# clojure.pprint cl-format: a representative, JVM-certified subset of the upstream
# test_cl_format suite (~A ~S ~D ~F ~$ ~% ~& ~C ~( ~) ~{ ~} ~[ ~] ~< ~> ~T ~* ~R).
# The file tallies per-case pass/fail and emits a PPRINT OK / PPRINT FAIL sentinel.
pp_out="$($jolt run test/chez/pprint-test.clj 2>/dev/null)"
if printf '%s' "$pp_out" | grep -q 'PPRINT OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.pprint cl-format suite"
  echo "    $(printf '%s' "$pp_out" | grep PPRINT-RESULT | tail -1)"
  printf '%s' "$pp_out" | grep 'pprint FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# clojure.instant: RFC3339 parsing + the #inst reader constructors. Gated here
# rather than in the corpus because the corpus runner loads no loader, so a
# load-on-require namespace cannot be required there. Every expectation in the
# file is certified against reference Clojure.
inst_out="$($jolt run test/chez/instant-test.clj 2>/dev/null)"
if printf '%s' "$inst_out" | grep -q 'INSTANT OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.instant suite"
  echo "    $(printf '%s' "$inst_out" | grep INSTANT-RESULT | tail -1)"
  printf '%s' "$inst_out" | grep 'instant FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# clojure.pprint dispatch-fn gate: simple-dispatch and code-dispatch must be real
# multimethods on class so libraries can extend them (core.logic's nominal
# namespace does (. clojure.pprint/simple-dispatch addMethod …)). Gated here for
# the same reason clojure.instant is: it requires loading clojure.pprint and
# registering methods, which the corpus runner never does.
pdm_out="$($jolt run test/chez/pprint-dispatch-test.clj 2>/dev/null)"
if printf '%s' "$pdm_out" | grep -q 'PPRINT-DISPATCH OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: clojure.pprint dispatch-fn suite"
  echo "    $(printf '%s' "$pdm_out" | grep PPRINT-DISPATCH-RESULT | tail -1)"
  printf '%s' "$pdm_out" | grep 'pprint-dispatch FAIL' | sed 's/^/    /'
  fails=$((fails + 1))
fi

# clojure.core.async is not in all-ns / find-ns until it is REQUIRED. Its
# channel primitives are native and interned at boot, which used to be enough to
# make the namespace exist -- with 34 of its 130 vars. A tool that snapshots
# namespaces out of all-ns (an SCI context copying ns-interns, a completion
# index) then captured that subset and stood in for the real namespace with it.
# A fresh process is the only place this is visible, hence a smoke case.
check "[(some? (find-ns 'clojure.core.async)) (boolean (some #(= 'clojure.core.async (ns-name %)) (all-ns)))]" \
      "[false false]"
check "(do (require 'clojure.core.async) [(some? (find-ns 'clojure.core.async)) (contains? (ns-interns 'clojure.core.async) 'alts!!) (boolean (some #(= 'clojure.core.async (ns-name %)) (all-ns)))])" \
      "[true true true]"
# …and the primitives still resolve fully qualified without a require, as they
# have since they were native: hiding the namespace from the ENUMERATION is the
# whole change.
check "(let [c (clojure.core.async/chan 1)] (clojure.core.async/>!! c 42) (clojure.core.async/<!! c))" "42"
# ...and DESCRIBING one of those vars does not publish the namespace either.
# (.ns v) and a var's :ns metadata both materialize the jns object for the name,
# and printing a var goes through them -- so (pr-str (resolve 'clojure.core.async/chan))
# used to put the three-quarters-empty namespace into all-ns, which is the exact
# snapshot the deferral exists to prevent. Only a load / in-ns / create-ns lifts it.
check "(do (pr-str (resolve 'clojure.core.async/chan)) (.ns (resolve 'clojure.core.async/chan)) (:ns (meta (resolve 'clojure.core.async/chan))) [(some? (find-ns 'clojure.core.async)) (boolean (some #(= 'clojure.core.async (ns-name %)) (all-ns)))])" \
      "[false false]"

# A channel transducer's ex-handler receives the ORIGINAL throwable, so ex-data
# and ex-message survive. It used to be handed the raw raised condition, which
# reaches jolt code as an opaque #object[:object] with all three nil.
exh_out="$($jolt -e "(do (require '[clojure.core.async :as a]) (let [seen (atom nil) c (a/chan 1 (map (fn [x] (throw (ex-info \"err\" {:data x})))) (fn [e] (reset! seen e) :err))] (a/>!! c 3) (pr [(ex-data @seen) (ex-message @seen)])))" 2>/dev/null)"
if [ "$exh_out" = '[{:data 3} "err"]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: transducer ex-handler should get the original ex-info"
  echo "    got \`$exh_out\`"
  fails=$((fails + 1))
fi

# A throwing go/thread body reports to stderr (the JVM's uncaught-exception
# handler behavior) while the channel still just closes: <!! stays nil.
thr_out="$($jolt -e "(do (require '[clojure.core.async :as a]) (pr (a/<!! (a/thread (/ 1 0)))))" 2>"$tmp/jolt-smoke-thr-err")"
if [ "$thr_out" = "nil" ] && grep -q "Exception in go/thread body" "$tmp/jolt-smoke-thr-err"; then
  pass=$((pass + 1))
else
  echo "  FAIL: throwing (thread ...) should print an uncaught report and <!! nil"
  echo "    stdout \`$thr_out\`; stderr: $(head -1 "$tmp/jolt-smoke-thr-err")"
  fails=$((fails + 1))
fi
# Same for a raw Thread body.
$jolt -e '(do (.start (Thread. (fn [] (throw (ex-info "boom" {}))))) (Thread/sleep 200))' 2>"$tmp/jolt-smoke-thr2-err" >/dev/null
if grep -q "Exception in Thread body" "$tmp/jolt-smoke-thr2-err"; then
  pass=$((pass + 1))
else
  echo "  FAIL: a throwing Thread body should print an uncaught report"
  fails=$((fails + 1))
fi

# A reader error in a required source file names the file and position.
rp="$(mktemp -d)/rproj"; mkdir -p "$rp/src"
printf '{:paths ["src"]}\n' > "$rp/deps.edn"
printf '(ns app)\n(def broken "unterminated\n' > "$rp/src/app.clj"
rerr="$(JOLT_PWD="$rp" $jolt run -m app 2>&1)"
if printf '%s' "$rerr" | grep -q 'src/app.clj:'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a reader error in a file should name file:line:col"
  echo "    got: $(printf '%s' "$rerr" | head -1)"
  fails=$((fails + 1))
fi

# A malformed PROJECT deps.edn is a hard error naming the file; a git dep
# without :git/sha names the coordinate.
bp="$(mktemp -d)/badproj"; mkdir -p "$bp/src"
printf '{:paths ["src" :oops\n' > "$bp/deps.edn"
berr="$(JOLT_PWD="$bp" $jolt run -m app 2>&1)"
if printf '%s' "$berr" | grep -q 'deps.edn'; then
  pass=$((pass + 1))
else
  echo "  FAIL: malformed project deps.edn should be a hard error naming the file"
  fails=$((fails + 1))
fi
gp="$(mktemp -d)/gitproj"; mkdir -p "$gp/src"
printf '{:paths ["src"] :deps {some/dep {:git/url "https://example.com/x.git"}}}\n' > "$gp/deps.edn"
printf '(ns app)\n(defn -main [& _] (println :ok))\n' > "$gp/src/app.clj"
gerr="$(JOLT_PWD="$gp" $jolt run -m app 2>&1)"
if printf '%s' "$gerr" | grep -q 'needs :git/sha'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a git dep without :git/sha should say so"
  echo "    got: $(printf '%s' "$gerr" | head -1)"
  fails=$((fails + 1))
fi

# *compiler-options* {:direct-linking true} on the runtime compile spine
# (#1377): direct calls, inlining and inference for the forms compiled under
# it, and every way a later def can invalidate what they assumed.
dl_out="$($jolt run test/chez/repl-direct-link-test.clj 2>&1)"
if printf '%s' "$dl_out" | grep -q 'REPL-DL OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: direct-linking on the runtime spine"
  printf '%s\n' "$dl_out" | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# context-bound dynamic vars: *file*/*source-path* during a load,
# *command-line-args*, *agent* inside an action, ns-map/ns-refers visibility.
ctx_out="$($jolt run test/chez/ctxvars-test.clj a1 a2 2>/dev/null)"
if printf '%s' "$ctx_out" | grep -q 'CTXVARS OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: context vars"
  printf '%s\n' "$ctx_out" | grep FAIL | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# STM (refs) threaded tests: isolation, txn-leak, io! in future.
stm_out="$($jolt run test/chez/stm-test.clj 2>/dev/null)"
if printf '%s' "$stm_out" | grep -q 'STM OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: STM threaded tests"
  printf '%s\n' "$stm_out" | grep FAIL | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# tap system + agent API: async delivery, error modes, held nested sends.
ta_out="$($jolt run test/chez/tap-agents-test.clj 2>/dev/null)"
if printf '%s' "$ta_out" | grep -q 'TAP-AGENTS OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: tap/agent threaded tests"
  printf '%s\n' "$ta_out" | grep FAIL | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# A project root must not shadow a namespace Jolt provides as a host built-in.
# A built binary already resolves Jolt's copy first because install sources are
# embedded; this asserts source mode answers the same file, so a project that
# happens to pull babashka.fs in as a dependency gets one babashka.fs and not
# two. babashka does not let a classpath copy shadow a built-in either. The
# decoy would load fine on its own — it is Jolt's copy winning that makes
# list-dir resolve.
bbs_jolt="$(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
bbshadow="$(mktemp -d)"; mkdir -p "$bbshadow/src/babashka"
printf '(ns babashka.fs)\n(def marker :decoy)\n' > "$bbshadow/src/babashka/fs.cljc"
printf '{:paths ["src"]}\n' > "$bbshadow/deps.edn"
bbs_out="$(cd "$bbshadow" && JOLT_NO_DEVCACHE=1 "$bbs_jolt" -e '(do (require (quote babashka.fs)) [(nil? (resolve (quote babashka.fs/marker))) (boolean (some-> (resolve (quote babashka.fs/list-dir)) deref fn?))])' 2>&1 | tail -1)"
if [ "$bbs_out" = '[true true]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: a project root shadowed babashka.fs"
  echo "    want \`[true true]\` got \`$bbs_out\`"
  fails=$((fails + 1))
fi

# clojure.data.json is bundled the same way: jolt's copy escapes a character
# above U+FFFF as its surrogate pair, which upstream's per-.charAt escaper cannot
# do over code-point strings. A project pulling org.clojure/data.json in still
# gets jolt's copy, so the JSON it writes stays valid.
mkdir -p "$bbshadow/src/clojure/data"
printf '(ns clojure.data.json)\n(def marker :decoy)\n' > "$bbshadow/src/clojure/data/json.clj"
djs_out="$(cd "$bbshadow" && JOLT_NO_DEVCACHE=1 "$bbs_jolt" -e '(do (require (quote [clojure.data.json :as j])) [(nil? (resolve (quote clojure.data.json/marker))) (j/write-str (str "a" (char 128077) (char 233)))])' 2>&1 | tail -1)"
if [ "$djs_out" = '[true "\"a\\ud83d\\udc4d\\u00e9\""]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: bundled clojure.data.json (shadowed, or an astral char not escaped as a pair)"
  echo "    want \`[true \"\\\"a\\\\ud83d\\\\udc4d\\\\u00e9\\\"\"]\` got \`$djs_out\`"
  fails=$((fails + 1))
fi
rm -f "$bbshadow/src/clojure/data/json.clj"; rmdir "$bbshadow/src/clojure/data" "$bbshadow/src/clojure" 2>/dev/null

# cheshire.core is bundled too, over that data.json, for babashka scripts that
# name it: real cheshire wraps Jackson, so a project's copy could never load.
# Its writer keeps a keyword key's namespace, as cheshire does, where data.json
# writes {:a/b 1} as {"b":1}.
mkdir -p "$bbshadow/src/cheshire"
printf '(ns cheshire.core)\n(def marker :decoy)\n' > "$bbshadow/src/cheshire/core.clj"
chs_out="$(cd "$bbshadow" && JOLT_NO_DEVCACHE=1 "$bbs_jolt" -e '(do (require (quote [cheshire.core :as c])) [(nil? (resolve (quote cheshire.core/marker))) (c/generate-string {:a/b [1 1/2]}) (c/parse-string "{\"k\":[1]}" true)])' 2>&1 | tail -1)"
if [ "$chs_out" = '[true "{\"a/b\":[1,0.5]}" {:k [1]}]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: bundled cheshire.core (shadowed, or not cheshire's output)"
  echo "    want \`[true \"{\\\"a/b\\\":[1,0.5]}\" {:k [1]}]\` got \`$chs_out\`"
  fails=$((fails + 1))
fi
rm -f "$bbshadow/src/cheshire/core.clj"; rmdir "$bbshadow/src/cheshire" 2>/dev/null

# jsonista.core is bundled the same way, for muuntaja and other libraries
# written against it (#1683). A project that depends on metosin/jsonista still
# gets jolt's copy: the real one is Jackson and could never load. A mapper
# answers instance? ObjectMapper, as muuntaja tests it.
mkdir -p "$bbshadow/src/jsonista"
printf '(ns jsonista.core)\n(def marker :decoy)\n' > "$bbshadow/src/jsonista/core.clj"
jsn_out="$(cd "$bbshadow" && JOLT_NO_DEVCACHE=1 "$bbs_jolt" -e '(do (require (quote [jsonista.core :as j])) [(nil? (resolve (quote jsonista.core/marker))) (j/write-value-as-string {:a/b [1 1/2]}) (j/read-value "{\"k\":[1]}" j/keyword-keys-object-mapper) (instance? com.fasterxml.jackson.databind.ObjectMapper (j/object-mapper))])' 2>&1 | tail -1)"
if [ "$jsn_out" = '[true "{\"a/b\":[1,0.5]}" {:k [1]} true]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: bundled jsonista.core (shadowed, or not jsonista's output)"
  echo "    want \`[true \"{\\\"a/b\\\":[1,0.5]}\" {:k [1]} true]\` got \`$jsn_out\`"
  fails=$((fails + 1))
fi
rm -f "$bbshadow/src/jsonista/core.clj"; rmdir "$bbshadow/src/jsonista" 2>/dev/null

# bencode.core is bundled like babashka does. It's the library's own file, so a
# project declaring nrepl/bencode keeps its own copy.
bnc_dir="$(mktemp -d)"
printf '%s\n' "(require '[bencode.core :as b])" \
  '(let [o (java.io.ByteArrayOutputStream.)]' \
  '  (b/write-bencode o {"op" "eval" :id 7})' \
  '  (let [m (b/read-bencode (java.io.PushbackInputStream. (java.io.ByteArrayInputStream. (.toByteArray o))))]' \
  '    (println (String. (.toByteArray o) "UTF-8") (get m "id") (String. (get m "op") "UTF-8"))))' > "$bnc_dir/client.clj"
bnc_out="$(cd "$bnc_dir" && JOLT_NO_DEVCACHE=1 "$bbs_jolt" client.clj 2>&1 | tail -1)"
if [ "$bnc_out" = 'd2:idi7e2:op4:evale 7 eval' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: a bare script requiring bencode.core"
  echo "    want \`d2:idi7e2:op4:evale 7 eval\` got \`$bnc_out\`"
  fails=$((fails + 1))
fi
rm -rf "$bnc_dir"

# ...and the escape hatch: a project that DECLARES it supplies the namespace
# itself gets its own copy, with no supplement interned over it. Without one,
# "jolt always wins" would be a thing a project could not get out of.
printf '{:paths ["src"] :jolt/replaces [babashka.fs]}\n' > "$bbshadow/deps.edn"
bbr_out="$(cd "$bbshadow" && JOLT_NO_DEVCACHE=1 "$bbs_jolt" -e '(do (require (quote babashka.fs)) [(= :decoy @(resolve (quote babashka.fs/marker))) (nil? (resolve (quote babashka.fs/list-dir)))])' 2>&1 | tail -1)"
if [ "$bbr_out" = '[true true]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: :jolt/replaces did not reach the project's own babashka.fs"
  echo "    want \`[true true]\` got \`$bbr_out\`"
  fails=$((fails + 1))
fi

# :jolt/features widens the reader-conditional set for the PROJECT's own source.
# jolt does not match :bb (#893); a script ported from babashka whose :bb
# branches are the ones its author wants asks for them here. Additive only, so
# :clj still reads and the project's own :jolt branch still wins over both.
printf '{:paths ["src"] :jolt/features [:bb]}\n' > "$bbshadow/deps.edn"
rm -f "$bbshadow/src/babashka/fs.cljc"; rmdir "$bbshadow/src/babashka" 2>/dev/null
feat_out="$(cd "$bbshadow" && JOLT_NO_DEVCACHE=1 "$bbs_jolt" -e '[#?(:bb :bb-branch :clj :clj-branch) #?(:jolt :jolt-first :bb :bb-second) (vec (sort (clojure.core/__reader-features)))]' 2>&1 | tail -1)"
if [ "$feat_out" = '[:bb-branch :jolt-first ["bb" "clj" "default" "jolt"]]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: :jolt/features did not widen the reader feature set"
  echo "    want \`[:bb-branch :jolt-first [\"bb\" \"clj\" \"default\" \"jolt\"]]\` got \`$feat_out\`"
  fails=$((fails + 1))
fi
# ...and without the key, the same expression reads :clj.
printf '{:paths ["src"]}\n' > "$bbshadow/deps.edn"
nofeat_out="$(cd "$bbshadow" && JOLT_NO_DEVCACHE=1 "$bbs_jolt" -e '[#?(:bb :bb-branch :clj :clj-branch) (vec (sort (clojure.core/__reader-features)))]' 2>&1 | tail -1)"
if [ "$nofeat_out" = '[:clj-branch ["clj" "default" "jolt"]]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: the default reader feature set is not {:jolt :clj :default}"
  echo "    want \`[:clj-branch [\"clj\" \"default\" \"jolt\"]]\` got \`$nofeat_out\`"
  fails=$((fails + 1))
fi
rm -rf "$bbshadow"

# jolt.profile — execution counts from the compile-profile counters, mapped back
# to the fixture's lines and fns. The file self-checks and prints one marker.
profile_out="$($jolt run test/chez/profile-test.clj 2>/dev/null)"
if printf '%s' "$profile_out" | grep -q 'PROFILE-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.profile"
  printf '%s\n' "$profile_out" | grep FAIL | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# JOLT_PROFILE instruments the whole run and prints the report on stderr at exit:
# fib(10) is 177 calls, so the fixture's fn row carries that count. The fixture
# is required, and a first run without the profiler leaves its fasl in the AOT
# cache (synchronously and on its first miss, so it is there): the profiled run has to compile it
# again with counters instead of loading that.
profile_cache="$(mktemp -d)"
profile_roots='{:paths ["test/chez/fixtures"]}'
JOLT_CACHE_DIR="$profile_cache" \
  $jolt -Sdeps "$profile_roots" run test/chez/fixtures/profile_env_main.clj >/dev/null 2>&1
profile_env_err="$(JOLT_CACHE_DIR="$profile_cache" JOLT_PROFILE=1 \
  $jolt -Sdeps "$profile_roots" run test/chez/fixtures/profile_env_main.clj 2>&1 >/dev/null)"
rm -rf "$profile_cache"
if printf '%s' "$profile_env_err" | grep 'profile-fixture/fib' | grep -q '177'; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_PROFILE report at exit"
  printf '%s\n' "$profile_env_err" | head -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# jolt.debug — frames with their locals for a caught throwable, from code loaded
# under jolt.profile's :debug mode, and the break hook. The file self-checks.
debug_out="$($jolt run test/chez/debug-test.clj 2>/dev/null)"
if printf '%s' "$debug_out" | grep -q 'DEBUG-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.debug"
  printf '%s\n' "$debug_out" | grep FAIL | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# JOLT_PROFILE=debug compiles the whole run for jolt.debug. As with the counters,
# a fasl of the fixture an earlier plain run left in the AOT cache must not stand
# in for the debug compile, or the throwing frame has no locals.
debug_cache="$(mktemp -d)"
JOLT_CACHE_DIR="$debug_cache" \
  $jolt -Sdeps "$profile_roots" run test/chez/fixtures/debug_env_main.clj >/dev/null 2>&1
debug_env_out="$(JOLT_CACHE_DIR="$debug_cache" JOLT_PROFILE=debug \
  $jolt -Sdeps "$profile_roots" run test/chez/fixtures/debug_env_main.clj 2>&1)"
rm -rf "$debug_cache"
if [ "$debug_env_out" = '{x 21, y 42}' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_PROFILE=debug keeps locals"
  printf '%s\n' "$debug_env_out" | head -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# jolt.profile's sampler — the sample client of the tick scheduler. hot spins three
# times as long as cold, and the gate compares their shares with each other.
sample_out="$($jolt run test/chez/sample-test.clj 2>/dev/null)"
if printf '%s' "$sample_out" | grep -q 'SAMPLE-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.profile sampling"
  printf '%s\n' "$sample_out" | grep FAIL | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# JOLT_PROFILE=sample samples the whole run and prints the report on stderr at
# exit. Nothing is recompiled, so the AOT cache is left alone.
sample_env_err="$(JOLT_PROFILE=sample $jolt -Sdeps '{:paths ["test/chez/fixtures"]}' \
  run test/chez/fixtures/sample_env_main.clj 2>&1 >/dev/null)"
if printf '%s' "$sample_env_err" | grep -q 'sample-fixture/spin'; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_PROFILE=sample report at exit"
  printf '%s\n' "$sample_env_err" | head -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# Code from -e has no file to find its defs by; its fns are named from the
# def forms themselves.
profile_e_err="$(JOLT_PROFILE=1 $jolt -e '(defn f [n] (if (< n 2) n (+ (f (- n 1)) (f (- n 2))))) (f 10)' 2>&1 >/dev/null)"
if printf '%s' "$profile_e_err" | grep -q 'user/f  '; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_PROFILE names fns from -e"
  printf '%s\n' "$profile_e_err" | head -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# Instrumenting turns trace frames on, which its counters resolve against;
# turning it off puts JOLT_TRACE=0's setting back.
profile_tf="$(JOLT_TRACE=0 $jolt -e "(require 'jolt.profile) (jolt.profile/instrument!) (jolt.profile/instrument! false) (prn (#'jolt.backend-scheme/trace-frames?))" 2>&1)"
if [ "$profile_tf" = "false" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: instrument! false restores trace frames (got $profile_tf)"
  fails=$((fails + 1))
fi

# jolt.fs — the stdlib file-system API against a scratch temp dir (glob, copy-tree,
# move, mtime round-trip, which). The file self-checks and prints one marker.
fs_out="$($jolt run test/chez/fs-test.clj 2>/dev/null)"
if printf '%s' "$fs_out" | grep -q 'FS-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.fs"
  printf '%s\n' "$fs_out" | grep FAIL | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# java.io.File/getCanonicalPath — realpath semantics: symlinks, "." and ".."
# resolve, and a path that does not exist still canonicalizes. Self-checks, one
# marker. stderr is captured so a run that dies before its first check says why.
canon_out="$($jolt run test/chez/canonical-path-test.clj 2>&1)"
if printf '%s' "$canon_out" | grep -q 'CANONICAL-PATH OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: File.getCanonicalPath"
  printf '%s\n' "$canon_out" | tail -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# java.io.File path normalization — every JVM constructor collapses duplicate
# separators and drops a trailing one, so a File's path is always normalized.
# "." and ".." are left alone; resolving those is getCanonicalPath's job above.
norm_out="$($jolt run test/chez/path-normalize-test.clj 2>&1)"
if printf '%s' "$norm_out" | grep -q 'PATH-NORMALIZE OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: File path normalization"
  printf '%s\n' "$norm_out" | tail -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# The FILE argument's path classification: relative paths belong to the project
# directory, everything rooted is used as given. The Windows spellings (C:/x,
# C:\x, //server/share, /x, C:x) are driven per platform — recognizing only a
# leading "/" made `jolt C:/…/hello.clj` open "./C:/…/hello.clj" (#992).
filearg_out="$($jolt run test/chez/file-arg-test.clj 2>&1)"
if printf '%s' "$filearg_out" | grep -q 'FILE-ARG OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: FILE argument path classification"
  printf '%s\n' "$filearg_out" | tail -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# java.net autoloads jolt.socket, in a FRESH process with no require: a program
# reaching for InetAddress or NetworkInterface should not have to know which
# namespace installs them, any more than it does on the JVM. Each of these is a
# cold first touch of the class in its own process.
check '(boolean (re-matches #"\d+\.\d+\.\d+\.\d+" (.getHostAddress (java.net.InetAddress/getLocalHost))))' 'true'
check '(pos? (count (enumeration-seq (java.net.NetworkInterface/getNetworkInterfaces))))' 'true'
check '(= "class java.net.Inet4Address" (str (class (java.net.InetAddress/getLoopbackAddress))))' 'true'
# System properties read through the Properties API, not just as a map.
check '(= (.getProperty (System/getProperties) "os.name") (System/getProperty "os.name"))' 'true'

# user.home is the passwd entry's home directory, as on the JVM, so neither an
# unset HOME nor one pointing elsewhere moves it. An unset HOME used to answer
# "", and fs/expand-home then turned ~/.config into the relative path .config.
# Android is skipped: bionic's passwd entry is made up, so HOME wins there.
home_want=""
if [ ! -e /system/bin/linker64 ] && [ ! -e /system/bin/linker ]; then
  home_want="$(getent passwd "$(id -u)" 2>/dev/null | cut -d: -f6)"
  if [ -z "$home_want" ] && command -v dscl >/dev/null 2>&1; then
    home_want="$(dscl . -read "/Users/$(id -un)" NFSHomeDirectory 2>/dev/null | sed 's/^NFSHomeDirectory: //')"
  fi
fi
if [ "${#home_want}" -gt 1 ]; then
  # Run from a scratch dir: with HOME unset, jolt's caches fall back to ./.jolt.
  home_tmp="$(mktemp -d "$tmp/jolt-home.XXXXXX")"
  home_jolt="$jolt_timeout $(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
  home_prop='[(System/getProperty "user.home") (get (System/getProperties) "user.home")]'
  for home_env in "env -u HOME" "env HOME=$home_tmp"; do
    got="$(cd "$home_tmp" && $home_env JOLT_PWD="$home_tmp" $home_jolt -e "$home_prop" 2>/dev/null | tail -1)"
    if [ "$got" = "[\"$home_want\" \"$home_want\"]" ]; then
      pass=$((pass + 1))
    else
      echo "  FAIL: user.home under $home_env"
      echo "    want \`$home_want\` twice got \`$got\`"
      fails=$((fails + 1))
    fi
  done
  # user.name is the same entry's pw_name: an unset or borrowed USER/LOGNAME
  # does not change it (burinc/jolt#19)
  name_want="$(id -un)"
  name_prop='[(System/getProperty "user.name") (get (System/getProperties) "user.name")]'
  for name_env in "env -u USER -u LOGNAME" "env USER=someoneelse LOGNAME=someoneelse"; do
    got="$(cd "$home_tmp" && $name_env JOLT_PWD="$home_tmp" $home_jolt -e "$name_prop" 2>/dev/null | tail -1)"
    if [ "$got" = "[\"$name_want\" \"$name_want\"]" ]; then
      pass=$((pass + 1))
    else
      echo "  FAIL: user.name under $name_env"
      echo "    want \`$name_want\` twice got \`$got\`"
      fails=$((fails + 1))
    fi
  done
  rm -rf "$home_tmp"
fi

# jolt.socket — the java.net.Socket/ServerSocket surface over real loopback TCP
# (roundtrip, EOF, broken pipe, ephemeral ports, class model). Self-checks, one marker.
# stderr goes into the capture: a run that dies before its first check must leave
# the exception, not an empty log.
sock_out="$($jolt run test/chez/socket-test.clj 2>&1)"
if printf '%s' "$sock_out" | grep -q 'SOCKET-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.socket"
  if printf '%s\n' "$sock_out" | grep -q '^FAIL'; then
    printf '%s\n' "$sock_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$sock_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$sock_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# jolt.scheme — the Scheme escape hatch (call/proc/eval-string/defsfn, raw
# value contract, catchable errors). Self-checks, one marker.
scm_out="$($jolt run test/chez/jolt-scheme-test.clj 2>&1)"
if printf '%s' "$scm_out" | grep -q 'JOLT-SCHEME-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.scheme"
  if printf '%s\n' "$scm_out" | grep -q '^FAIL'; then
    printf '%s\n' "$scm_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$scm_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$scm_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# System properties — the JVM-standard keys (os.arch in JVM spelling,
# user.name, os.version) plus the deliberate nils. Self-checks, one marker.
props_out="$($jolt run test/chez/sysprops-test.clj 2>&1)"
if printf '%s' "$props_out" | grep -q 'SYSPROPS-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: system properties"
  if printf '%s\n' "$props_out" | grep -q '^FAIL'; then
    printf '%s\n' "$props_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$props_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$props_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# Class enumeration (#1663): jolt.host/class-names and all-classes.
enum_out="$($jolt run test/chez/class-enum-test.clj 2>&1)"
if printf '%s' "$enum_out" | grep -q 'CLASS-ENUM-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: class enumeration"
  if printf '%s\n' "$enum_out" | grep -q '^FAIL'; then
    printf '%s\n' "$enum_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$enum_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$enum_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# Class reflection — getSuperclass/getInterfaces/isAssignableFrom/isInterface
# over the jch graph, and the static-miss fallback to Class instance methods
# (JVM Clojure's (.getName String) shape). Self-checks, one marker.
refl_out="$($jolt run test/chez/class-reflect-test.clj 2>&1)"
if printf '%s' "$refl_out" | grep -q 'CLASS-REFLECT-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: class reflection"
  if printf '%s\n' "$refl_out" | grep -q '^FAIL'; then
    printf '%s\n' "$refl_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$refl_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$refl_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# jolt.ffi errno — the public thread-correct errno accessor (per-platform
# thread-local slot; ENOENT/EBADF after failing syscalls, from threads and
# fibers). Self-checks, one marker; same capture rules as the socket gate.
errno_out="$($jolt run test/chez/jolt-ffi-errno-test.clj 2>&1)"
if printf '%s' "$errno_out" | grep -q 'JOLT-FFI-ERRNO-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.ffi errno"
  if printf '%s\n' "$errno_out" | grep -q '^FAIL'; then
    printf '%s\n' "$errno_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$errno_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$errno_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# jolt.host's libc timezone probe must not leave TZ set. It is process global,
# and the capability check at boot ends on "UTC", so an unrestored write left
# every jolt process answering UTC from localtime() while the machine was
# somewhere else. Self-checks, one marker; same capture rules as the gates above.
# TZ is scrubbed for this one: the gate's first check is that the BOOT probe left
# no TZ behind, and an inherited TZ (a container's ENV TZ=UTC, an exporting shell)
# is indistinguishable from that leak from inside the process — the test skips the
# check rather than fail on it, so unsetting here is what keeps it covered. The
# subshell is the command substitution's own, so nothing below sees the unset.
tzprobe_out="$(unset TZ; $jolt run test/chez/jolt-tz-probe-test.clj 2>&1)"
if printf '%s' "$tzprobe_out" | grep -q 'JOLT-TZ-PROBE-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.host tz probe"
  if printf '%s\n' "$tzprobe_out" | grep -q '^FAIL'; then
    printf '%s\n' "$tzprobe_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$tzprobe_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$tzprobe_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# The default zone is the machine's, as on the JVM: TimeZone/setDefault, else
# TZ when set (empty TZ is UTC, as libc reads it), else the zone the system's
# /etc/localtime link (or /etc/timezone) names, else a registered provider,
# else UTC. It was UTC
# here unless jolt.time happened to load first, so a zone-less
# SimpleDateFormat parse moved by five hours depending on whether some
# java.time class had been touched. The machine's zone is worked out the way
# libc finds it, and a run with TZ unset must match one with TZ naming it.
machine_zone_link="$(readlink /etc/localtime 2>/dev/null)"
case "$machine_zone_link" in
  (*/zoneinfo/*) machine_zone="${machine_zone_link##*/zoneinfo/}" ;;
  (*) if [ -f /etc/timezone ]; then machine_zone="$(tr -d ' \n' < /etc/timezone)"; else machine_zone=; fi ;;
esac
# with no zone named by the system, core answers a provider's, else UTC
machine_found="${machine_zone:+yes}"
machine_zone="${machine_zone:-UTC}"
tzmachine_expr='[(.getID (java.util.TimeZone/getDefault)) (.format (java.text.SimpleDateFormat. "yyyy-MM-dd HH:mm zzz Z") (java.util.Date. 1393632000000)) (.getHours (java.util.Date. 1393632000000)) (.get (doto (java.util.Calendar/getInstance) (.setTime (java.util.Date. 1393632000000))) java.util.Calendar/HOUR_OF_DAY) (.getTime (.parse (java.text.SimpleDateFormat. "dd-MM-yyyy HH:mm:ss") "24-03-2006 15:49:00")) (.getTimezoneOffset (java.util.Date. 0))]'
tzmachine_out="$(unset TZ; $jolt -e "$tzmachine_expr" 2>&1 | tail -1)"
tzmachine_ref="$(TZ="$machine_zone" $jolt -e "$tzmachine_expr" 2>&1 | tail -1)"
case "$tzmachine_out" in
  "[\"$machine_zone\" "*)
    if [ "$tzmachine_out" = "$tzmachine_ref" ]; then pass=$((pass + 1))
    else echo "  FAIL: default zone with TZ unset differs from TZ=$machine_zone: $tzmachine_out vs $tzmachine_ref"; fails=$((fails + 1)); fi ;;
  *) echo "  FAIL: default zone with TZ unset is not the machine's ($machine_zone): $tzmachine_out"; fails=$((fails + 1)) ;;
esac

# A set but empty TZ is UTC (libc's reading), not the machine's zone. A
# registered provider answers only where the system names no zone; TZ beats
# it, and TimeZone/setDefault beats TZ.
tzdefault_out="$(TZ= $jolt -e '[(.getID (java.util.TimeZone/getDefault)) (.format (java.text.SimpleDateFormat. "HH:mm zzz") (java.util.Date. 0))]' 2>&1 | tail -1)"
tzprov_out="$(unset TZ; $jolt -e '(do (jolt.host/set-default-zone-provider! (fn [] "Asia/Tokyo")) (.getID (java.util.TimeZone/getDefault)))' 2>&1 | tail -1)"
tzprovtz_out="$(TZ=UTC $jolt -e '(do (jolt.host/set-default-zone-provider! (fn [] "Asia/Tokyo")) (.getID (java.util.TimeZone/getDefault)))' 2>&1 | tail -1)"
tzset_out="$(TZ=UTC $jolt -e '(do (java.util.TimeZone/setDefault (java.util.TimeZone/getTimeZone "Asia/Tokyo")) [(.getID (java.util.TimeZone/getDefault)) (.format (java.text.SimpleDateFormat. "HH:mm zzz") (java.util.Date. 0)) (do (java.util.TimeZone/setDefault nil) (.getID (java.util.TimeZone/getDefault)))])' 2>&1 | tail -1)"
if [ -n "$machine_found" ]; then tzprov_want="\"$machine_zone\""; else tzprov_want='"Asia/Tokyo"'; fi
if [ "$tzdefault_out" = '["UTC" "00:00 UTC"]' ] && [ "$tzprov_out" = "$tzprov_want" ] && [ "$tzprovtz_out" = '"UTC"' ] \
   && [ "$tzset_out" = '["Asia/Tokyo" "09:00 JST" "UTC"]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: empty TZ is UTC, the machine over a provider, TZ over both, setDefault over TZ: $tzdefault_out / $tzprov_out (want $tzprov_want) / $tzprovtz_out / $tzset_out"
  fails=$((fails + 1))
fi

# TZ names the default zone (the process's own setting): under it the deprecated Date getters,
# SimpleDateFormat and Calendar read that zone's clock, its short name and
# offset render, and a zone-less parse lands on the instant it names there.
tzdef_out="$(TZ=America/New_York $jolt -e '[(.format (java.text.SimpleDateFormat. "yyyy-MM-dd HH:mm zzz Z") (java.util.Date. 1393632000000)) (.getHours (java.util.Date. 1393632000000)) (.getID (java.util.TimeZone/getDefault)) (.get (doto (java.util.Calendar/getInstance) (.setTime (java.util.Date. 1393632000000))) java.util.Calendar/HOUR_OF_DAY) (.getTime (.parse (java.text.SimpleDateFormat. "yyyy-MM-dd HH:mm") "2014-02-28 19:00")) (.getDate (java.util.Date. 114 2 1))]' 2>&1 | tail -1)"
if [ "$tzdef_out" = '["2014-02-28 19:00 EST -0500" 19 "America/New_York" 19 1393632000000 1]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: default zone under TZ=America/New_York: $tzdef_out"
  fails=$((fails + 1))
fi

# A TZ the JDK has no zone for is POSIX's spelling, which counts the hours behind
# UTC, and its id is the offset it comes to; GMT+3 is an id of the JDK's own, which
# counts them ahead. The last value is what java.time's local clocks add to UTC.
tzspell_expr='[(.getID (java.util.TimeZone/getDefault)) (.format (java.text.SimpleDateFormat. "HH:mm Z") (java.util.Date. 0)) (jolt.host/default-zone-offset 0)]'
tzposix_out="$(TZ=UTC+3 $jolt -e "$tzspell_expr" 2>&1 | tail -1)"
tzgmt_out="$(TZ=GMT+3 $jolt -e "$tzspell_expr" 2>&1 | tail -1)"
if [ "$tzposix_out" = '["GMT-03:00" "21:00 -0300" -10800]' ] && [ "$tzgmt_out" = '["GMT+03:00" "03:00 +0300" 10800]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: TZ=UTC+3 is three hours behind UTC, TZ=GMT+3 three ahead: $tzposix_out / $tzgmt_out"
  fails=$((fails + 1))
fi

# Unparseable TZ values (nosuch, :UTC+3, :) fall back to GMT, as on the JDK (#2597).
tznosuch_out="$(TZ=nosuch $jolt -e '(.getID (java.util.TimeZone/getDefault))' 2>&1 | tail -1)"
tzcolon_out="$(TZ=:UTC+3 $jolt -e '(.getID (java.util.TimeZone/getDefault))' 2>&1 | tail -1)"
tzbarecolon_out="$(TZ=: $jolt -e '(.getID (java.util.TimeZone/getDefault))' 2>&1 | tail -1)"
if [ "$tznosuch_out" = '"GMT"' ] && [ "$tzcolon_out" = '"GMT"' ] && [ "$tzbarecolon_out" = '"GMT"' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: unparseable TZ should answer GMT: $tznosuch_out / $tzcolon_out / $tzbarecolon_out"
  fails=$((fails + 1))
fi

# Cold startup checks for #2597 (Date/from autoload, on-demand quot/rem) and #2598 (clojure.instant/uuid loaded at startup).
cold_2597_out="$($jolt -e '[(try (java.util.Date/from 1) (catch ClassCastException _ :cce)) (boolean (find-ns (quote clojure.instant))) (boolean (find-ns (quote clojure.uuid))) (= 1577836800000 (.getTime (clojure.instant/read-instant-date "2020-01-01"))) (instance? java.util.UUID (clojure.uuid/default-uuid-reader "550e8400-e29b-41d4-a716-446655440000")) (var? (get default-data-readers (quote inst))) (var? (get default-data-readers (quote uuid)))]' 2>&1 | tail -1)"
od_quot_out="$(JOLT_ON_DEMAND=1 $jolt -e '[(try (quot 1 0) (catch ArithmeticException e (.getMessage e))) (try (rem 1 0) (catch ArithmeticException e (.getMessage e)))]' 2>&1 | tail -1)"
if [ "$cold_2597_out" = '[:cce true true true true true true]' ] && [ "$od_quot_out" = '["/ by zero" "/ by zero"]' ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: cold Date/from + startup clojure.instant/uuid + on-demand quot/rem: $cold_2597_out / $od_quot_out"
  fails=$((fails + 1))
fi

# The same file's OTHER libc probe: LC_TIME is process global just like TZ, and
# both the boot capability check and locale-name itself write it. An unrestored
# write left every jolt process in en_US.UTF-8 and moved to "C" on the first
# format call. Also gates that a locale the OS lacks reads as nil rather than
# borrowing a name from whichever locale was current.
localeprobe_out="$($jolt run test/chez/jolt-locale-probe-test.clj 2>&1)"
if printf '%s' "$localeprobe_out" | grep -q 'JOLT-LOCALE-PROBE-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.host locale probe"
  if printf '%s\n' "$localeprobe_out" | grep -q '^FAIL'; then
    printf '%s\n' "$localeprobe_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$localeprobe_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$localeprobe_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# jolt.ffi :string <-> NULL. Chez's `string` type carries NULL as #f in both
# directions; these gates prove jolt's nil translates to it and back, so a C
# API where NULL is a real argument (setlocale) or a real result (getenv of an
# unset name) reads as nil in Clojure rather than raising or answering false.
strnull_out="$($jolt run test/chez/jolt-ffi-string-null-test.clj 2>&1)"
if printf '%s' "$strnull_out" | grep -q 'JOLT-FFI-STRING-NULL-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.ffi :string NULL"
  if printf '%s\n' "$strnull_out" | grep -q '^FAIL'; then
    printf '%s\n' "$strnull_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$strnull_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$strnull_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# InputStream's fuller surface: readNBytes (both arities), transferTo, and
# mark/reset that actually mark. Every value checked against JVM Clojure,
# including the edges the JVM is specific about — readNBytes clamps to what
# remains and throws on a negative count, transferTo answers 0 at EOF, and
# markSupported is TRUE for ByteArrayInputStream but FALSE for FileInputStream
# (where reset() throws rather than silently not rewinding, which is what made a
# caller believe it had gone back to the start).
check '(seq (.readNBytes (java.io.ByteArrayInputStream. (byte-array [1 2 3])) 2))' '(1 2)'
check '(seq (.readNBytes (java.io.ByteArrayInputStream. (byte-array [1 2])) 9))' '(1 2)'
check '(try (.readNBytes (java.io.ByteArrayInputStream. (byte-array [1])) -1) :no-throw (catch Throwable _ :threw))' ':threw'
check '(let [b (byte-array 4)] [(.readNBytes (java.io.ByteArrayInputStream. (byte-array [1 2 3])) b 1 2) (seq b)])' '[2 (0 1 2 0)]'
check '(let [o (java.io.ByteArrayOutputStream.)] [(.transferTo (java.io.ByteArrayInputStream. (byte-array [4 5 6])) o) (seq (.toByteArray o))])' '[3 (4 5 6)]'
check '(.transferTo (java.io.ByteArrayInputStream. (byte-array 0)) (java.io.ByteArrayOutputStream.))' '0'
check '(.markSupported (java.io.ByteArrayInputStream. (byte-array [1])))' 'true'
check '(let [s (java.io.ByteArrayInputStream. (byte-array [7 8 9]))] (.read s) (.mark s 0) (.read s) (.reset s) (.read s))' '8'
check '(.markSupported (java.io.FileInputStream. "Makefile"))' 'false'
check '(let [s (java.io.FileInputStream. "Makefile")] (try (.reset s) :no-throw (catch Throwable _ :threw)))' ':threw'

# A library replacing a HOST class constructor is a process-wide substitution
# every other namespace inherits, and the symptoms land far from the cause
# (jolt-lang/http-client swaps its shim in for java.io.ByteArrayInputStream, and
# an unrelated namespace then finds .readAllBytes unresolvable). JOLT_DEBUG must
# name the class that was replaced. Registering a class the host does NOT model
# is the intended use and must stay silent.
override_out="$(JOLT_DEBUG=1 $jolt -e '(do (clojure.core/__register-class-ctor! "java.io.ByteArrayInputStream" (fn [& _] :shim)) (clojure.core/__register-class-ctor! "com.example.NotAHostClass" (fn [& _] :ok)) nil)' 2>&1)"
if printf '%s' "$override_out" | grep -q 'replaced the host constructor for java.io.ByteArrayInputStream' &&
   ! printf '%s' "$override_out" | grep -q 'com.example.NotAHostClass'; then
  pass=$((pass + 1))
else
  echo "  FAIL: host-class override is not reported under JOLT_DEBUG"
  printf '%s\n' "$override_out" | tail -3 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# jolt.host/extend-class! (jolt#575) end to end, in a real process: the extend
# tier fills a gap in the shim jolt already has for java.io.File, does NOT take a
# method the shim answers, and :override does. The whole point of the seam is
# that the class keeps its OTHER methods, so each case reads a shim method back
# alongside the extension.
check '(do (jolt.host/extend-class! "java.io.File" {:methods {"shout" (fn [self] (.toUpperCase (.getName self)))}}) [(.shout (java.io.File. "a/b.txt")) (.getName (java.io.File. "a/b.txt"))])' '["B.TXT" "b.txt"]'
check '(do (jolt.host/extend-class! "java.io.File" {:methods {"getName" (fn [_] "hijacked")}}) (.getName (java.io.File. "a/b.txt")))' '"b.txt"'
check '(do (jolt.host/extend-class! "java.io.File" {:methods {"getName" (fn [_] "overridden")} :override true}) [(.getName (java.io.File. "a/b.txt")) (.getPath (java.io.File. "a/b.txt"))])' '["overridden" "a/b.txt"]'
# file-seq lowers (.isDirectory f) through jolt-host-call rather than the arm
# chain, so an override has to reach that spelling too or one method would have
# two behaviours in the same program.
check '(do (jolt.host/extend-class! "java.io.File" {:methods {"isDirectory" (fn [_] false)} :override true}) (count (file-seq (java.io.File. "host/chez/java"))))' '1'

# An override is a process-wide substitution the same way a replaced constructor
# is, so it is reported under JOLT_DEBUG and stays silent for the additive tier.
extend_out="$(JOLT_DEBUG=1 $jolt -e '(do (jolt.host/extend-class! "java.io.File" {:methods {"getName" (fn [_] "x")} :override true}) (jolt.host/extend-class! "java.io.File" {:methods {"quietlyAdded" (fn [_] :ok)}}) nil)' 2>&1)"
if printf '%s' "$extend_out" | grep -q 'overrode java.io.File/getName' &&
   ! printf '%s' "$extend_out" | grep -q 'quietlyAdded'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a class-method override is not reported under JOLT_DEBUG"
  printf '%s\n' "$extend_out" | tail -3 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# jolt.ffi bulk byte buffers — the foreign<->bytevector block moves under
# read-array / read-into! / write-array / read-bytes / write-bytes. Binary
# faithfulness across the unsigned-octet/signed-byte fold, offsets, and bounds.
# Self-checks, one marker; same capture rules as the errno gate.
ffibytes_out="$($jolt run test/chez/jolt-ffi-bytes-test.clj 2>&1)"
if printf '%s' "$ffibytes_out" | grep -q 'JOLT-FFI-BYTES-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.ffi bulk byte buffers"
  if printf '%s\n' "$ffibytes_out" | grep -q '^FAIL'; then
    printf '%s\n' "$ffibytes_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$ffibytes_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$ffibytes_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# jolt.ffi typed array moves — read-array / write-array wider than a byte,
# decoded straight into the array's flvector or fxvector backing, held to the
# element loop they replaced. Self-checks, one marker; same capture rules.
ffityped_out="$($jolt run test/chez/jolt-ffi-typed-array-test.clj 2>&1)"
if printf '%s' "$ffityped_out" | grep -q 'JOLT-FFI-TYPED-ARRAY-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.ffi typed array moves"
  if printf '%s\n' "$ffityped_out" | grep -q '^FAIL'; then
    printf '%s\n' "$ffityped_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$ffityped_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$ffityped_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# jolt.fibers — the public lower-level fiber API (spawn/join/monitor!, states,
# knobs) over the carrier pool. Self-checks, one marker; same capture rules as
# the socket gate above.
fib_out="$($jolt run test/chez/jolt-fibers-test.clj 2>&1)"
if printf '%s' "$fib_out" | grep -q 'JOLT-FIBERS-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.fibers"
  if printf '%s\n' "$fib_out" | grep -q '^FAIL'; then
    printf '%s\n' "$fib_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$fib_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$fib_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# jolt.fibers pools — carrier pools besides the default one: spawn into one,
# shut it down, and a carrier pinned by a blocking foreign call holding up only
# its own pool's fibers.
pools_out="$($jolt run test/chez/jolt-fiber-pools-test.clj 2>&1)"
if printf '%s' "$pools_out" | grep -q 'JOLT-FIBER-POOLS-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.fibers pools"
  if printf '%s\n' "$pools_out" | grep -q '^FAIL'; then
    printf '%s\n' "$pools_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ -n "$pools_out" ]; then
    echo "    (no verdict; last check reached was:)"
    printf '%s\n' "$pools_out" | tail -3 | sed 's/^/    /'
  fi
  fails=$((fails + 1))
fi

# jolt.process — the stdlib sub-process API against real programs (capture, pipes,
# stdin, :dir/:env, exit codes, signals). The file self-checks and prints a marker.
#
# Captured to a FILE, not with $(…), unlike every other case here: this is the one
# case that spawns child processes, and a command substitution does not return until
# every writer has closed the pipe — not just until the command exits. A child that
# inherits that pipe and outlives jolt (the destroy/signal case leaves a `sleep`
# behind if destroy does not take) therefore blocks the read forever, which is how
# this case hung the gate for hours with nothing to show for it. Redirecting to a
# file gives the children a file descriptor with no reader to wait on.
# stderr goes INTO the log, not to /dev/null: if the run dies before it can print a
# single check, "FAIL: jolt.process" with nothing under it is all the gate says, and
# the reason — the exception — is exactly what was thrown away.
process_log="$(mktemp)"
# JOLT_EXE names the jolt under test for the cases that spawn a child jolt, so a
# built binary tests itself rather than whatever `jolt` is on PATH.
#
# The 120s cap above is sized for a sub-second invocation. This one is a file of
# two hundred checks, most of them spawning a child jolt and many sleeping for a
# signal to land: 31s on an idle Mac, ~50s on the Android runner inside its
# shard. When the cap or anything else ended it mid-check, `|| true` threw the
# exit status away and all the gate could say was "no verdict". It gets a cap of
# its own, and the status of a run that ends without a verdict is reported.
process_cap="${JOLT_SMOKE_PROCESS_TIMEOUT:-600}"
if [ -n "$cap_cmd" ]; then
  process_jolt="$cap_cmd $process_cap $jolt_bin"
else
  process_jolt="$jolt_bin"
fi
JOLT_EXE="$(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")" \
  $process_jolt run test/chez/process-test.clj >"$process_log" 2>&1
process_rc=$?
process_out="$(cat "$process_log")"
if printf '%s' "$process_out" | grep -q 'PROCESS-TEST OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.process"
  # the case's own FAILs if it got that far, else the last of whatever it did say —
  # an exception, or the "  .. <label>" the test prints before each check, whose LAST
  # line then names the check that blocked. Never nothing.
  if printf '%s\n' "$process_out" | grep -q '^FAIL'; then
    printf '%s\n' "$process_out" | grep '^FAIL' | head -5 | sed 's/^/    /'
  elif [ "$process_rc" = 124 ]; then
    echo "    (timed out after ${process_cap}s; the check running then was the last below)"
    printf '%s\n' "$process_out" | tail -6 | sed 's/^/    /'
  elif [ -n "$process_out" ]; then
    echo "    (no verdict, exit $process_rc; last check reached was:)"
    printf '%s\n' "$process_out" | tail -6 | sed 's/^/    /'
  else
    echo "    (no output at all, exit $process_rc — died or was killed before its first check)"
  fi
  fails=$((fails + 1))
fi
rm -f "$process_log"

# A jolt that spawns has to restore SIG_DFL for SIGCHLD before its first spawn: the
# disposition survives exec, so jolt can arrive with SIG_IGN through no choice of
# its own (a CI runner, a supervisor), and with it in place the kernel reaps every
# child and no exit status is knowable. The case sets SIG_IGN itself rather than
# inheriting it from a `trap ''` here — a shell may keep SIGCHLD for its own job
# control and not pass the ignore through exec, which is the difference between
# macOS and Linux and made the shell version vacuous in CI. Its own process because
# the restore is once-per-process, on the first spawn: process-test.clj sets
# SIG_IGN AFTER a spawn on purpose, so it cannot reach this path at all.
sigchld_log="$(mktemp)"
$jolt run test/chez/sigchld-test.clj >"$sigchld_log" 2>&1 || true
if grep -q 'SIGCHLD-TEST OK' "$sigchld_log"; then
  pass=$((pass + 1))
else
  echo "  FAIL: SIGCHLD restored before the first spawn"
  tail -3 "$sigchld_log" | sed 's/^/    /'
  fails=$((fails + 1))
fi
rm -f "$sigchld_log"

# Runtime.availableProcessors reports the host's real usable CPU count. The value
# is machine-dependent, so the expectation comes from the OS rather than a literal
# — nproc first, because it honours the CPU affinity mask the way this does (and
# the way the JVM does), where sysctl only counts the cores that exist. A wrong
# answer here is invisible to any value-comparing gate: it returned a plausible
# 1 for as long as it was hardcoded, which silently serialised pmap.
# nproc also honours OMP_NUM_THREADS / OMP_THREAD_LIMIT, which the affinity mask
# does not — unset them here or a CI runner that exports either makes this disagree
# with a perfectly correct answer.
cpu_want="$(env -u OMP_NUM_THREADS -u OMP_THREAD_LIMIT nproc 2>/dev/null \
            || sysctl -n hw.logicalcpu 2>/dev/null || echo '')"
if [ -n "$cpu_want" ]; then
  check '(.availableProcessors (Runtime/getRuntime))' "$cpu_want"
  check '(jolt.host/available-processors)' "$cpu_want"
  # pmap sizes its look-ahead window from it, so a broken count degrades pmap
  # rather than failing it — assert the seam is wired, not just present.
  check '(let [n (count (pmap inc (range 100)))] (shutdown-agents) n)' '100'
fi

# jolt.parser — the general parser-combinator core, running rm-hull/jasentaa's
# own suite for the adopted pieces plus jolt's added combinators. Self-checks.
parser_out="$($jolt run test/chez/parser-test.clj 2>/dev/null)"
if printf '%s' "$parser_out" | grep -q 'PARSER OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.parser"
  printf '%s\n' "$parser_out" | grep FAIL | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# jolt.infix — jolt's built-in infix math notation, running rm-hull/infix's own
# suite (macros/grammar/core tests). The file self-checks and prints one marker.
infix_out="$($jolt run test/chez/infix-test.clj 2>/dev/null)"
if printf '%s' "$infix_out" | grep -q 'INFIX OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: infix"
  printf '%s\n' "$infix_out" | grep FAIL | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# jolt.parinfer — the parinfer.js port, replaying parinfer.js's own case suite
# (indent, paren and smart mode). The file self-checks and prints one marker.
parinfer_out="$($jolt run test/chez/parinfer-test.clj 2>/dev/null)"
if printf '%s' "$parinfer_out" | grep -q 'PARINFER OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: parinfer"
  printf '%s\n' "$parinfer_out" | grep -v OK | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# jolt.reload — the clj-reload port, running clj-reload's own parse, core and
# keep suites. They rewrite fixture files and restore them, so they run from a
# scratch copy of test/chez/reload with that copy as the working directory.
reload_dir="$(mktemp -d)"
cp -R test/chez/reload/. "$reload_dir"
reload_jolt="$jolt_timeout $(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
reload_out="$(cd "$reload_dir" && JOLT_PWD="$reload_dir" JOLT_RELOAD_AUTO_INIT=false $reload_jolt run run.clj 2>&1)"
if printf '%s' "$reload_out" | grep -q 'RELOAD OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: jolt.reload"
  printf '%s\n' "$reload_out" | grep -E 'FAIL|ERROR|expected|actual' | head -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi
rm -rf "$reload_dir"

# jolt.line-editor — the interactive REPL's editing model, driven without a
# terminal: parinfer-balanced typing and deleting, the Enter rule, newline
# indentation, key decoding and layout. The file self-checks.
line_editor_out="$($jolt run test/chez/line-editor-test.clj 2>/dev/null)"
if printf '%s' "$line_editor_out" | grep -q 'LINE-EDITOR OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: line-editor"
  printf '%s\n' "$line_editor_out" | grep -v OK | head -5 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# A data reader that returns a CODE form (deps.edn data_readers.clj -> reader fn)
# must have its result spliced in and COMPILED, like Clojure — #code [:x] becomes
# (+ 40 2) and evaluates to 42, not the literal list. A project run so the source
# root's data_readers files are picked up, .clj and .cljc. The #fnr lines cover a
# *data-readers* entry that holds the reader FUNCTION rather than a file's var: a form
# result compiles, a value result is spliced. The last ones cover the table as the
# program sees it, which has vars and serves clojure.edn as its :readers.
dr_out="$(JOLT_PWD="$root/test/chez/datareader-app" $jolt run -m drtest.main 2>/dev/null)"
dr_want="42
olleh!
3
shout-value
[java.math.BigDecimal clojure.lang.PersistentHashSet java.util.Date]
[[:private 1] [:cljc 2] [:clj 3]]
clojure.lang.Var
[olleh! [:private 1] [:cljc 2] [:clj 3]]"
if [ "$dr_out" = "$dr_want" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: data readers — got \`$dr_out\`, want \`$dr_want\` (#code compiled; transitive reader-ns require; fn-valued table entries; reader fns get values; a private reader; data_readers.cljc; the table as edn's :readers)"
  fails=$((fails + 1))
fi

# Reader macros (jolt.reader): a source file registers a #<char> reader and uses
# it BELOW in the same file, which only works because jolt reads and evaluates a
# file one top-level form at a time. Covers both tiers (form and :raw), the
# baked-in #$ interpolation, and clojure.core.strint's << over the same grammar.
rm_out="$(JOLT_PWD="$root/test/chez/readermacro-app" $jolt run -m rmtest.main 2>/dev/null)"
rm_want="[3 3]
C:\\new
interp 3 4
strint 3 4
($ % |)"
if [ "$rm_out" = "$rm_want" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: reader macros — got \`$rm_out\`, want \`$rm_want\`"
  fails=$((fails + 1))
fi

# A required namespace's own :as aliases must not leak into the requirer: fix.main
# aliases clojure.string as ss and requires fix.lib (which aliases clojure.set as
# ss); (ss/upper-case "hi") in main must stay clojure.string -> "HI #{1 2}".
al_out="$(JOLT_PWD="$root/test/chez/alias-leak-app" $jolt run -m fix.main 2>/dev/null | tail -1)"
if [ "$al_out" = "HI #{1 2}" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: a loaded ns's alias leaked into its requirer — got \`$al_out\`, want \`HI #{1 2}\`"
  fails=$((fails + 1))
fi

# Loader: require :reload / :reload-all, failed-load rollback, a data-reader fn
# whose var resolves surfaces a throw (not silently degraded), the LIST-libspec
# superset (use '(ns :only [x])), the prefix-list form ((require '(pfx [c :as s])))
# and that a require fired under a (binding [*ns* ..]) still interns each loaded
# file's defs into its own namespace.
# The fixture writes its own scratch ns files under a temp dir and requires them.
loader_out="$($jolt run test/chez/loader-test.clj 2>/dev/null)"
if printf '%s' "$loader_out" | grep -q 'LOADER OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: loader reload/rollback/reader-throw"
  printf '%s\n' "$loader_out" | grep FAIL | head -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# Static member sites (Class/member) cache their resolution; a member added or
# replaced later, a mutable static set later, and the uncached path's errors must
# all still come through a warm site.
static_site_out="$($jolt run test/chez/static-site-test.clj 2>/dev/null)"
if printf '%s' "$static_site_out" | grep -q 'STATIC SITES OK'; then
  pass=$((pass + 1))
else
  echo "  FAIL: static member site caching"
  printf '%s\n' "$static_site_out" | grep FAIL | head -8 | sed 's/^/    /'
  fails=$((fails + 1))
fi

# The REPL evaluates and prints a form at a time, as clojure.main's does, and what is
# left of the input is for the form it runs to read.
repl_check() { # label input expected, both for printf, the banner left out
  jx_check "repl: $1" "$(printf "$3")" "$(printf "$2" | JOLT_TRACE=0 $jolt repl 2>&1 | sed 1d)"
}
repl_check "each form of a line" '1 2 3\n' 'user=> 1\n2\n3\nuser=> '
repl_check "a comment and a discarded form are none" '42\n; hi\n*1\n#_ 6\n*1\n' \
  'user=> 42\nuser=> user=> 42\nuser=> 42\nuser=> '
repl_check "a form goes on over lines" "'\\nx\\n\\n[1\\n 2] 3 ; c\\n" 'user=> x\nuser=> user=> [1 2]\n3\nuser=> '
repl_check "the forms after one that throws" '(/ 1 0) 5\n(+ 1 ] (class *e)\n6\n' \
  'user=> error: Divide by zero\n5\nuser=> error: Unmatched delimiter: ]\njava.lang.RuntimeException\nuser=> 6\nuser=> '
repl_check "a form reads the rest of its line" '(read-line) :z\n"abc" (read-line)\nrest\n' \
  'user=> " :z"\nuser=> "abc"\n"rest"\nuser=> '
repl_check "the names a session has for itself" '[*file* *source-path* (:file (meta (def x 1)))]\n(doc x)\n(+ 1' \
  'user=> ["NO_SOURCE_PATH" "NO_SOURCE_FILE" "NO_SOURCE_PATH"]\nuser=> -------------------------\nuser/x\nnil\nuser=> error: EOF while reading, starting at line 3\nuser=> '

# REPL must exit on :repl/quit / :exit — a reliable exit that works in any
# terminal, unlike ^D (which some terminals/editors don't deliver as EOF).
# Pipe: an evaluable form, the quit keyword, then a sentinel that must NOT run.
repl_out="$(printf '(+ 1000 23)\n:repl/quit\n(* 999 9)\n' | $jolt repl 2>/dev/null)"
if printf '%s' "$repl_out" | grep -q '1023' && ! printf '%s' "$repl_out" | grep -q '8991'; then
  pass=$((pass + 1))
else
  echo "  FAIL: repl should exit on :repl/quit before later forms"
  printf '%s\n' "$repl_out" | sed 's/^/    | /'
  fails=$((fails + 1))
fi

repl_out="$(printf '(- 2024 1)\n:exit\n(* 999 9)\n' | $jolt repl 2>/dev/null)"
if printf '%s' "$repl_out" | grep -q '2023' && ! printf '%s' "$repl_out" | grep -q '8991'; then
  pass=$((pass + 1))
else
  echo "  FAIL: repl should exit on :exit before later forms"
  printf '%s\n' "$repl_out" | sed 's/^/    | /'
  fails=$((fails + 1))
fi

# A form split across lines is accumulated and evaluated once complete, with a
# secondary continuation prompt before each continued line.
repl_out="$(printf '(+ 1\n2)\n:exit\n' | $jolt repl 2>/dev/null)"
if printf '%s' "$repl_out" | grep -q '3' && ! printf '%s' "$repl_out" | grep -q 'error'; then
  pass=$((pass + 1))
else
  echo "  FAIL: repl should accumulate multi-line forms to 3"
  printf '%s\n' "$repl_out" | sed 's/^/    | /'
  fails=$((fails + 1))
fi

# A single-line regex literal is complete on its own — the #" opens a regex whose
# body (delimiters, quotes and all) must not be miscounted as unbalanced parens.
repl_out="$(printf '(re-find #"(a)(b)" "ab")\n:exit\n' | $jolt repl 2>/dev/null)"
if printf '%s' "$repl_out" | grep -q 'ab' && ! printf '%s' "$repl_out" | grep -q 'error'; then
  pass=$((pass + 1))
else
  echo "  FAIL: repl should evaluate a one-line regex literal, not wait for more input"
  printf '%s\n' "$repl_out" | sed 's/^/    | /'
  fails=$((fails + 1))
fi

# REPL-driven development traces by default: an error in an evaluated form shows a
# tail-frame backtrace with no JOLT_TRACE set. rb tail-calls ra tail-calls +, all
# TCO-elided from the continuation — only the history recovers them.
repl_err="$(printf '(defn ra [x] (+ x 1))\n(defn rb [x] (ra x))\n(rb :nan)\n:exit\n' | $jolt repl 2>&1)"
if printf '%s' "$repl_err" | grep -q '  trace:' && printf '%s' "$repl_err" | grep -q 'rb'; then
  pass=$((pass + 1))
else
  echo "  FAIL: a REPL error should show a tail-frame trace by default"
  printf '%s\n' "$repl_err" | sed 's/^/    | /'
  fails=$((fails + 1))
fi
# JOLT_TRACE=0 opts out — no trace in the REPL.
repl_off="$(printf '(defn ra [x] (+ x 1))\n(defn rb [x] (ra x))\n(rb :nan)\n:exit\n' | JOLT_TRACE=0 $jolt repl 2>&1)"
if printf '%s' "$repl_off" | grep -q '  trace:'; then
  echo "  FAIL: JOLT_TRACE=0 should suppress the REPL trace"
  fails=$((fails + 1))
else
  pass=$((pass + 1))
fi

# -A:alias adds paths/deps then dispatches the remaining argv. An alias that
# adds a source root must NOT be clobbered by a later cmd-run re-resolving the
# project without aliases — *aliased-resolve* guards against that.
ad="$(mktemp -d)"
mkdir -p "$ad/src/app" "$ad/dev-src/app"
printf '{:paths ["src"] :aliases {:dev {:extra-paths ["dev-src"]}}}\n' > "$ad/deps.edn"
printf '(ns app.core)\n' > "$ad/src/app/core.clj"
printf '(ns app.devtool)\n(defn -main [& _] (println "adev-ok"))\n' > "$ad/dev-src/app/devtool.clj"
# run -m via -A:dev
ad_out="$(JOLT_PWD="$ad" $jolt -A:dev run -m app.devtool 2>/dev/null | tail -1)"
if [ "$ad_out" = "adev-ok" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: -A:dev run -m app.devtool — got \`$ad_out\`, want \`adev-ok\`"
  fails=$((fails + 1))
fi
# file dispatch via -A:dev — loading a file runs its top-level forms only (JVM
# semantics), so the script prints at load; it requires the alias-added ns to
# prove the alias roots survived into the load.
printf '(require (quote app.devtool))\n(app.devtool/-main)\n' > "$ad/run.clj"
ad_out2="$(JOLT_PWD="$ad" $jolt -A:dev "$ad/run.clj" 2>/dev/null | tail -1)"
if [ "$ad_out2" = "adev-ok" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: -A:dev <file> — got \`$ad_out2\`, want \`adev-ok\`"
  fails=$((fails + 1))
fi
rm -rf "$ad"

# script-mode boot: bin/jolt (chez --script over the seed source) must still
# work even when the rest of the smoke runs against a prebuilt JOLT_BIN.
if [ "$(bin/jolt -e '(+ 20 22)' 2>/dev/null | tail -1)" = "42" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: script-mode bin/jolt boot"
  fails=$((fails + 1))
fi

# bin/jolt changes to the checkout before loading the CLI. A relative script
# still names a file in the directory from which the user invoked it, carried
# across that chdir as JOLT_PWD.
relative_script_dir="$(mktemp -d)"
printf '(println "relative-script-ok")\n' > "$relative_script_dir/probe.clj"
relative_script_out="$(cd "$relative_script_dir" && "$root/bin/jolt" probe.clj 2>/dev/null | tail -1)"
if [ "$relative_script_out" = "relative-script-ok" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: script-mode bin/jolt relative file — got \`$relative_script_out\`"
  fails=$((fails + 1))
fi
rm -rf "$relative_script_dir"

# bare-directory build: the standalone binary must build an app with NO jolt
# checkout on disk (embedded runtime sources only). The v0.4.0 release smoke
# failed on all three platforms because the flat.ss inliner missed the
# bytevector-embed arm and fell through to a disk read — every other gate runs
# inside the repo, where the disk read accidentally works.
bare="$(mktemp -d)"
mkdir -p "$bare/app/src/app"
printf '{:paths ["src"]}\n' > "$bare/app/deps.edn"
printf '(ns app.core)\n(defn -main [& _] (println "bare:" (+ 40 2)))\n' > "$bare/app/src/app/core.clj"
abs_jolt="$(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
if ( cd "$bare/app" && "$abs_jolt" build -m app.core -o app >/dev/null 2>&1 )    && [ "$("$bare/app/app" 2>/dev/null | tail -1)" = "bare: 42" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: bare-directory standalone build (embedded runtime sources)"
  fails=$((fails + 1))
fi
# JOLT_PROFILE=sample in a built binary: the launcher starts the sampler, and the
# report prints at exit without jolt.profile, which this app does not require.
if [ -x "$bare/app/app" ] \
   && JOLT_PROFILE=sample "$bare/app/app" 2>&1 >/dev/null | grep -q '^jolt.profile: '; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_PROFILE=sample in a built binary"
  fails=$((fails + 1))
fi
rm -rf "$bare"

# A stale PWD does not decide where relative paths resolve. PWD is a shell
# convention, not the process's working directory: a child started elsewhere (a
# jolt.process :dir, or any parent that chdirs) inherits the parent's PWD, and
# trusting it sent every relative path — the project's own deps.edn included —
# to the parent's directory. This is what broke `make libconformance`, which runs
# each library's suite with :dir set to that library's root.
stale="$(mktemp -d)"
mkdir -p "$stale/proj/src/sp"
printf '{:paths ["src"] :aliases {:run {:main-opts ["-m" "sp.core"]}}}\n' > "$stale/proj/deps.edn"
printf '(ns sp.core)\n(defn -main [& _] (println "cwd-wins:" (System/getProperty "user.dir")))\n' > "$stale/proj/src/sp/core.clj"
abs_jolt2="$(cd "$(dirname "$jolt_bin")" && pwd)/$(basename "$jolt_bin")"
stale_out="$( cd "$stale/proj" && PWD=/definitely/not/here "$abs_jolt2" -M:run 2>&1 )"
if printf '%s' "$stale_out" | grep -q "cwd-wins:.*/proj"; then
  pass=$((pass + 1))
else
  echo "  FAIL: a stale PWD should not override the process's own working directory"
  printf '%s\n' "$stale_out" | sed 's/^/    | /'
  fails=$((fails + 1))
fi
# JOLT_PWD still wins — that is how bin/jolt reports the user's cwd after cd'ing
# to the repo root.
jp_out="$( cd "$stale" && JOLT_PWD="$stale/proj" "$abs_jolt2" -M:run 2>&1 )"
if printf '%s' "$jp_out" | grep -q "cwd-wins:.*/proj"; then
  pass=$((pass + 1))
else
  echo "  FAIL: JOLT_PWD should still name the project directory"
  printf '%s\n' "$jp_out" | sed 's/^/    | /'
  fails=$((fails + 1))
fi
rm -rf "$stale"

# --- randomness is per-process and per-thread -------------------------------
# Clojure on the JVM seeds Math/random from the clock, so every process draws a
# different stream. jolt must match: a fixed seed makes rand-int, random-uuid
# and Math/random agree across unrelated processes.
check_varies '(rand-int 1000000000)'
check_varies '(rand)'
check_varies '(Math/random)'
check_varies '(str (random-uuid))'
check_varies '(str (java.util.UUID/randomUUID))'
# Chez keeps the PRNG state per thread, and a forked thread started from the same
# default seed — so two threads in ONE process drew identical "random" values.
check '(let [t (atom nil) th (Thread. (fn [] (reset! t (rand-int 1000000000))))] (.start th) (.join th) (= @t (rand-int 1000000000)))' 'false'
check '(let [n 8 out (atom []) ths (doall (map (fn [_] (Thread. (fn [] (swap! out conj (str (random-uuid)))))) (range n)))] (doseq [t ths] (.start t)) (doseq [t ths] (.join t)) (count (distinct @out)))' '8'
# (java.util.Random.) with no seed fed a time OBJECT to truncate and always threw.
check '(int? (.nextInt (java.util.Random.) 1000))' 'true'
check_varies '(.nextInt (java.util.Random.) 1000000000)'
# An explicit seed must still reproduce the JVM's exact LCG stream (values taken
# from a real JVM, not derived from jolt's own implementation).
check '(let [r (java.util.Random. 42)] [(.nextInt r 100) (.nextInt r 100) (.nextInt r 100)])' '[30 63 48]'
check '(let [r (java.util.Random. 42)] [(.nextInt r 64) (.nextInt r 64)])' '[46 3]'
check '(.nextLong (java.util.Random. 12345))' '6674089274190705457'
# random-uuid draws from the OS CSPRNG, not the seeded PRNG. The fallback is
# deliberately loud, so its absence is the assertion that entropy was reached —
# a silent degradation here ships guessable session ids.
check_no '(dotimes [_ 100] (random-uuid))' 'no OS entropy'
check '(let [u (str (random-uuid))] [(count u) (nth u 14) (contains? #{\8 \9 \a \b} (nth u 19))])' '[36 \4 true]'

# The nREPL listen socket must be close-on-exec. Without it every subprocess
# spawned from a process running an nREPL inherits a duplicate, and the port
# stays bound for as long as any of them lives — so killing the server leaves the
# next start unable to bind, against a server that is already gone. Nothing else
# checked it, and the failure surfaces much later as a port that outlived its
# server, which nobody attributes to the right change.
#
# Asks the descriptor itself, on an ephemeral port, so no subprocess and no fixed
# port number are involved: native/close-on-exec? reads FD_CLOEXEC on POSIX and
# HANDLE_FLAG_INHERIT on Windows.
# nREPL eval streams *out* as it is flushed (#1153): the eval itself sees the
# chunk its first println sent before it returns, and the built-in op sends
# each flush as its own `out` ahead of the value. A trailing print that never
# flushed still goes out before `done`. The two-argument evaluate still
# captures and returns :out whole, for middleware written against it.
check '(do (require (quote jolt.nrepl)) (def seen (atom [])) (let [r (jolt.nrepl/evaluate "(println :a) (let [n (count @user/seen)] (println :b) n)" "user" {:out #(swap! seen conj %)})] [(:value r) (:out r) @seen]))' '["1" "" [":a\n" ":b\n"]]'
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "eval" "code" "(print \"a\") (println \"b\") (print \"c\") :v" :reply #(swap! sent conj %)}) (mapv #(or (get % "out") (get % "value") (get % "status")) @sent)))' '["a" "nil" "b\n" "nil" "c" "nil" ":v" ["done"]]'
# Each form of the code answers by itself, one that throws too, and *1 is the one before;
# after text that does not read there is nothing more to evaluate.
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "eval" "code" "1 (/ 1 0)\n (inc *1) ; c\n ) 5" :reply #(swap! sent conj %)}) (mapv #(or (get % "value") (get % "err") (get % "status")) @sent)))' '["1" "Execution error (ArithmeticException) at (REPL:1).\nDivide by zero\n" ["eval-error"] "2" "Syntax error reading source at (REPL:3:2).\nUnmatched delimiter: )\n" ["eval-error"] ["done"]]'
check '(do (require (quote jolt.nrepl)) (:value (jolt.nrepl/evaluate "1 2 3" "user")))' '"3"'
check '(do (require (quote jolt.nrepl)) (:out (jolt.nrepl/evaluate "(println 1) 2" "user")))' '"1\n"'
# A lazy result is realized while it is printed, and what it prints along the
# way is the eval's output: it used to be printed after the *out* capture had
# ended, so it went to the server's own stdout and the client never saw it. An
# error while printing is the eval's error (JVM nREPL's :print-eval-result),
# not a crash of the handler; *1 still holds the value, as on the JVM.
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "eval" "code" "(map (fn [x] (println \"side\" x) x) [1 2])" :reply #(swap! sent conj %)}) (mapv #(or (get % "out") (get % "value")) @sent)))' '["side 1\n" "side 2\n" "(1 2)" nil]'
check '(do (require (quote jolt.nrepl)) ((juxt :value :out) (jolt.nrepl/evaluate "(map (fn [x] (println \"side\" x) x) [1 2])" "user")))' '["(1 2)" "side 1\nside 2\n"]'
check '(do (require (quote jolt.nrepl)) (let [r (jolt.nrepl/evaluate "(map (fn [x] (/ 1 x)) [0])" "user")] [(:value r) (first (clojure.string/split-lines (:err r))) (identical? (:ex r) *e) (class *e) (seq? *1) (:err-msg r)]))' '[nil "Divide by zero" true java.lang.ArithmeticException true "Error printing return value (ArithmeticException) at (REPL:1).\nDivide by zero\n"]'
# The trace on an eval error is the error's own, cut where the eval began: a
# reader error in the eval'd text has none (cli-core.ss omits it too), where it
# used to show whatever the thread had last called (the chunk writer, or an
# unrelated middleware fn). A runtime error keeps the user frames, without
# jolt.nrepl's or the CLI's below them, and last-error-backtrace agrees.
check '(do (require (quote jolt.nrepl)) (jolt.host/enable-trace!) (jolt.nrepl/evaluate "(defn bt-f [x] (/ x 0)) (defn bt-g [x] (inc (bt-f x)))" "user" {:out (fn [_])}) (let [r1 (jolt.nrepl/evaluate "(bt-g 1)" "user" {:out (fn [_])}) bt1 (jolt.nrepl/last-error-backtrace) r2 (jolt.nrepl/evaluate "(defn broken [x]" "user" {:out (fn [_])})] [(boolean (re-find #"user/bt-f" (:err r1))) (boolean (re-find #"user/bt-g" (:err r1))) (boolean (re-find #"jolt\.nrepl/|jolt\.main/" (:err r1))) (= (:err r1) (str "Divide by zero\n" bt1)) (:err r2) (jolt.nrepl/last-error-backtrace)]))' '[true true false true "EOF while reading, starting at line 1" nil]'
# A fn eval'd over the connection that fails in a tail call is named the way
# clojure.main names it, from the frames the trace recovers.
check '(do (require (quote jolt.nrepl)) (jolt.host/enable-trace!) (jolt.nrepl/evaluate "(defn nf [x] (/ x 0))" "user") (:err-msg (jolt.nrepl/evaluate "(nf 1)" "user")))' '"Execution error (ArithmeticException) at user/nf (REPL:1).\nDivide by zero\n"'
# a frame with no line names its fn's definition line, as the JVM's frame does, not the call site's
check '(do (require (quote jolt.nrepl)) (:err-msg (jolt.nrepl/evaluate "\n\n(defn nf3 [x] (/ x 0))\n\n(nf3 1)" "user")))' '"Execution error (ArithmeticException) at user/nf3 (REPL:3).\nDivide by zero\n"'
# an error while printing the value: the trace stops at the server's pr-str
check '(do (require (quote jolt.nrepl)) (boolean (some #(= "pr-str" (clojure.string/trim %)) (clojure.string/split-lines (:err (jolt.nrepl/evaluate "(map (fn [x] (/ 1 x)) [0])" "user"))))))' 'false'
# An eval error goes out as JVM nREPL sends it: err in clojure.main/err->msg's
# words, then ex / root-ex as the CLASS of the exception and of its root cause
# with eval-error, then done on its own. A read error is wrapped in an
# ExceptionInfo there, so that is what ex names.
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "eval" "code" "(throw (ex-info \"outer\" {} (ArithmeticException. \"inner\")))" :reply #(swap! sent conj %)}) (mapv #(into (sorted-map) %) @sent)))' '[{"err" "Execution error (ArithmeticException) at (REPL:1).\ninner\n"} {"ex" "class clojure.lang.ExceptionInfo", "root-ex" "class java.lang.ArithmeticException", "status" ["eval-error"]} {"status" ["done"]}]'
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "eval" "code" "(defn broken [x]" :reply #(swap! sent conj %)}) (mapv #(into (sorted-map) %) @sent)))' '[{"err" "Syntax error reading source at (REPL:1:17).\nEOF while reading, starting at line 1\n"} {"ex" "class clojure.lang.ExceptionInfo", "root-ex" "class java.lang.RuntimeException", "status" ["eval-error"]} {"status" ["done"]}]'
check '(do (require (quote jolt.nrepl)) (let [r (jolt.nrepl/evaluate "1\n\n(/ 1 0)" "user")] [(:err r) (:err-msg r) (:ex-class r) (:root-ex-class r)]))' '["Divide by zero" "Execution error (ArithmeticException) at (REPL:3).\nDivide by zero\n" "class java.lang.ArithmeticException" "class java.lang.ArithmeticException"]'
# Called from a fn that keeps its frame, as an nREPL server's session worker
# does. evaluate's own frames don't always make it into the trace, so a cut at
# them missed: the caller's frame then named the error's location.
check '(do (require (quote jolt.nrepl)) (defn ev-caller [] (let [r (jolt.nrepl/evaluate "(/ 1 0)" "user")] r)) (let [r (ev-caller)] [(:err-msg r) (:err r)]))' '["Execution error (ArithmeticException) at (REPL:1).\nDivide by zero\n" "Divide by zero"]'
check '(do (require (quote jolt.nrepl)) (defn ev-caller [] (let [r (jolt.nrepl/evaluate "(/ 1 0)" "user" {:out (fn [_])})] r)) (let [r (ev-caller)] [(:err-msg r) (:err r)]))' '["Execution error (ArithmeticException) at (REPL:1).\nDivide by zero\n" "Divide by zero"]'
check '(do (require (quote jolt.nrepl)) (jolt.nrepl/evaluate "(defn nf [x] (/ x 0))" "user") (defn ev-caller [] (let [r (jolt.nrepl/evaluate "(nf 1)" "user" {:out (fn [_])})] r)) (:err-msg (ev-caller)))' '"Execution error (ArithmeticException) at user/nf (REPL:1).\nDivide by zero\n"'
# A fn the caller's stack also holds is still the eval'd code's frame when the
# code calls it: only the trace's outer end is the caller's.
# Anonymous fns (ns/fn--n) are left out of the comparison.
check '(do (require (quote jolt.nrepl)) (jolt.nrepl/evaluate "(defn nf [x] (let [r (/ x 0)] r))" "user") (defn g [f] (let [r (f)] r)) (defn ev-caller [] (let [r (jolt.nrepl/evaluate "(let [v (g (fn [] (let [q (nf 1)] q)))] v)" "user" {:out (fn [_])})] r)) (let [r (g ev-caller)] (vec (remove #(re-find #"\$|/fn--" %) (map clojure.string/trim (rest (clojure.string/split-lines (:err r))))))))' '["trace:" "user/nf" "user/g"]'
check '(do (require (quote jolt.nrepl)) (let [r (jolt.nrepl/evaluate "(let [a] a)" "user")] [(:err-msg r) (:ex-class r)]))' '["Syntax error macroexpanding clojure.core/let at (REPL:1:1).\nBad binding form, expected matched symbol expression pairs\n" "class clojure.lang.Compiler$CompilerException"]'
check '(do (require (quote jolt.nrepl)) (let [e (ex-info "boom" {:a 1})] [(jolt.nrepl/err->msg e) (jolt.nrepl/err->msg e {:line 4})]))' '["Execution error (ExceptionInfo).\nboom\n" "Execution error (ExceptionInfo) at (REPL:4).\nboom\n"]'
# An undefined name is a compile error over nREPL as it is on the JVM and in
# `jolt -e` / `jolt repl`. evaluate used to bind *allow-unresolved-vars* true,
# so `x` interned an unbound var and returned it, and (defn f [] later) compiled
# a reference to nothing. A forward reference across evals takes a declare.
check '(do (require (quote jolt.nrepl)) (let [r (jolt.nrepl/evaluate "(zqx-undefined 1)" "user") d (jolt.nrepl/evaluate "(defn zqx-f [] zqx-later)" "user") ok (jolt.nrepl/evaluate "(declare zqx-fwd) (defn zqx-g [] zqx-fwd)" "user")] [(:value r) (:err r) (:value d) (some? (:err d)) (:value ok) (:err ok) (some? (resolve (quote user/zqx-undefined)))]))' '[nil "Unable to resolve symbol: zqx-undefined in this context" nil true "#'"'"'user/zqx-g" nil false]'
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "eval" "code" "(zqx-undefined 1)" :reply #(swap! sent conj %)}) (mapv #(into (sorted-map) %) @sent)))' '[{"err" "Syntax error compiling at (REPL:1:1).\nUnable to resolve symbol: zqx-undefined in this context\n"} {"ex" "class clojure.lang.Compiler$CompilerException", "root-ex" "class clojure.lang.Compiler$CompilerException", "status" ["eval-error"]} {"status" ["done"]}]'
# *eval-wrapper*: evaluate calls it with a thunk of the evaluation, for an eval
# and a load, inside its *ns* binding and its own try, so a throw reaches the
# wrapper before evaluate catches it (a break handler before the stack unwinds
# sits there). Unbound, nil, it evaluates directly.
check '(do (require (quote jolt.nrepl)) (def seen (atom [])) (binding [jolt.nrepl/*eval-wrapper* (fn [thunk] (swap! user/seen conj (str *ns*)) (thunk))] [(:value (jolt.nrepl/evaluate "(+ 1 2)" "user")) (:value (jolt.nrepl/evaluate "(+ 2 2)" "user" {:load true})) @user/seen]))' '["3" "4" ["user" "user"]]'
check '(do (require (quote jolt.nrepl)) (def seen (atom nil)) (let [r (binding [jolt.nrepl/*eval-wrapper* (fn [thunk] (try (thunk) (catch Throwable t (reset! user/seen (ex-message t)) (throw t))))] (jolt.nrepl/evaluate "(/ 1 0)" "user"))] [@user/seen (first (clojure.string/split-lines (:err r)))]))' '["Divide by zero" "Divide by zero"]'
check '(do (require (quote jolt.nrepl)) (nil? jolt.nrepl/*eval-wrapper*))' 'true'
# eval-string / load-string with a source path, as Compiler.load takes one: the
# forms carry it as :file and *file* / *source-path* are the path and its name;
# without one they are the session's. clojure.core/load-string still takes the string
# alone. evaluate's :file and the load-file op's file-path go the same way.
check '(do (jolt.host/eval-string "(defn nes-f [] 1)" "/tmp/nes/a.clj") [(:file (meta (var user/nes-f))) (:line (meta (var user/nes-f))) (jolt.host/eval-string "*file*" "/tmp/nes/a.clj") (jolt.host/eval-string "*source-path*" "/tmp/nes/a.clj")])' '["/tmp/nes/a.clj" 1 "/tmp/nes/a.clj" "a.clj"]'
check '(do (jolt.host/eval-string "(defn nes-g [] 1)") [(:file (meta (var user/nes-g))) (jolt.host/eval-string "*file*")])' '["NO_SOURCE_PATH" "NO_SOURCE_PATH"]'
check '(do (jolt.host/load-string "(ns nes.b) (defn h [] 2)" "/tmp/nes/b.clj") [(:file (meta (resolve (quote nes.b/h)))) (str *ns*)])' '["/tmp/nes/b.clj" "user"]'
check '(try (load-string "1" "/tmp/nes/c.clj") :no-throw (catch Throwable _ :arity))' ':arity'
check '(do (require (quote jolt.nrepl)) (jolt.nrepl/evaluate "(ns nes.d) (defn k [] 3)" "user" {:load true :file "/tmp/nes/d.clj"}) (:file (meta (resolve (quote nes.d/k)))))' '"/tmp/nes/d.clj"'
check '(do (require (quote jolt.nrepl)) ((var jolt.nrepl/built-in-handler) {"op" "load-file" "file" "(ns nes.e) (defn m [] 4)" "file-path" "/tmp/nes/e.clj" "file-name" "e.clj" :reply (fn [_])}) (:file (meta (resolve (quote nes.e/m)))))' '"/tmp/nes/e.clj"'
# A third argument names the source, as Compiler.load's sourceName: *source-path*
# is that name, nil included. The load-file op passes the request's file-name, as
# JVM nREPL does, rather than a name cut from file-path.
check '[(jolt.host/eval-string "*source-path*" "/tmp/nes/a.clj" "zz.clj") (jolt.host/eval-string "*source-path*" "/tmp/nes/a.clj" nil) (jolt.host/load-string "[*file* *source-path*]" "src/nes/b.clj" "b2.clj")]' '["zz.clj" nil ["src/nes/b.clj" "b2.clj"]]'
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "load-file" "file" "[*file* *source-path*]" "file-path" "src/nes/f.clj" "file-name" "zz.clj" :reply #(swap! sent conj %)}) ((var jolt.nrepl/built-in-handler) {"op" "load-file" "file" "[*file* *source-path*]" "file-path" "/tmp/nes/g.clj" :reply #(swap! sent conj %)}) (keep #(get % "value") @sent)))' '("[\"src/nes/f.clj\" \"zz.clj\"]" "[\"/tmp/nes/g.clj\" nil]")'
# Compiler.load wraps what a form's RUN throws in a CompilerException under
# :execution, at the reader's position before the form (whitespace and commas
# skipped, comments not), with the throw as its cause: load-string, load-reader
# and load-file do, eval and eval-string do not. A compile diagnostic and a
# CompilerException a nested load raised go through as they are.
check '(try (load-string "nil\n (let [x 0] (/ 1 x))") (catch Throwable e [(str (class e)) (ex-message e) (ex-data e) (str (class (ex-cause e))) (ex-message (ex-cause e))]))' '["class clojure.lang.Compiler$CompilerException" "Syntax error macroexpanding at (2:2)." #:clojure.error{:phase :execution, :line 2, :column 2} "class java.lang.ArithmeticException" "Divide by zero"]'
check '[(try (load-string "(/ 1 0)") (catch ArithmeticException e :arith) (catch RuntimeException e :rte)) (try (load-string "(/ 1 0)") (catch clojure.lang.Compiler$CompilerException e :ce)) (try (load-string "(/ 1 0)") (catch clojure.lang.ExceptionInfo e :ei) (catch Exception e :ex)) (instance? clojure.lang.IExceptionInfo (try (load-string "(/ 1 0)") (catch Exception e e)))]' '[:rte :ce :ex true]'
check '[(str (try (load-string "(throw (ex-info \"boom\" {}))") (catch Exception e e))) (str (try (load-string "(/ 1 0)") (catch Exception e e))) (ex-data (try (load-string "\r\n;; c\n,, (/ 1 0)") (catch Exception e e))) (ex-message (try (load-string "1 2 (/ 1 0)") (catch Exception e e)))]' '["Syntax error macroexpanding at (1:1).\nboom" "Syntax error macroexpanding at (1:1)." #:clojure.error{:phase :execution, :line 2, :column 1} "Syntax error macroexpanding at (1:5)."]'
check '[(try (load-string "(zqx)") (catch Throwable e (:clojure.error/phase (ex-data e)))) (try (eval (quote (/ 1 0))) (catch ArithmeticException e :arith)) (try (jolt.host/eval-string "(/ 1 0)") (catch ArithmeticException e :arith)) (let [e (try (load-string "1\n(load-string \"\\n(/ 1 0)\")") (catch Exception e e))] [(ex-message e) (str (class (ex-cause e)))]) (try (load-string "(ns zz)\n(/ 1 0)") (catch Exception e (str *ns*))) (try (load-reader (java.io.StringReader. "\n(/ 1 0)")) (catch Exception e (ex-message e)))]' '[:compile-syntax-check :arith :arith ["Syntax error macroexpanding at (2:1)." "class java.lang.ArithmeticException"] "user" "Syntax error macroexpanding at (2:1)."]'
check '(let [f (java.io.File/createTempFile "lfw" ".clj") p (.getAbsolutePath f)] (spit f "(ns lfw)\n(/ 1 0)") (let [e (try (load-file p) (catch Exception e e))] [(= (ex-message e) (str "Syntax error macroexpanding at (" p ":2:1).")) (= p (:clojure.error/source (ex-data e))) (:clojure.error/phase (ex-data e)) (str (class (ex-cause e)))]))' '[true true :execution "class java.lang.ArithmeticException"]'
check '(do (require (quote clojure.main)) (let [e (try (load-string "nil\n(/ 1 0)") (catch Exception e e))] [(str (class (clojure.main/root-cause e))) (subs (clojure.main/err->msg e) 0 36)]))' '["class clojure.lang.Compiler$CompilerException" "Execution error (ArithmeticException"]'
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "load-file" "file" "(ns nrx.a)\n(defn f [] (/ 1 0))\n(f)" "file-path" "/tmp/nrx/a.clj" "file-name" "a.clj" :reply #(swap! sent conj %)}) (mapv #(into (sorted-map) %) @sent)))' '[{"err" "Execution error (ArithmeticException) at nrx.a/f (a.clj:2).\nDivide by zero\n"} {"ex" "class clojure.lang.Compiler$CompilerException", "root-ex" "class clojure.lang.Compiler$CompilerException", "status" ["eval-error"]} {"status" ["done"]}]'
check '(do (require (quote jolt.nrepl)) (let [stop (with-out-str (def st (jolt.nrepl/start 0 nil {:port-file nil}))) port (:port (meta st)) s (java.net.Socket. "127.0.0.1" (int port)) out (.getOutputStream s) in (.getInputStream s) code "(zqx-undefined 1)" msg (str "d4:code" (count code) ":" code "2:op4:evale") buf (byte-array 4096)] (.write out (.getBytes msg "ISO-8859-1")) (Thread/sleep 500) (let [n (.read in buf) r (String. buf 0 (max 0 n) "ISO-8859-1")] (.close s) (st) [(boolean (re-find #"Syntax error compiling at \(REPL:1:1\)\.\nUnable to resolve symbol: zqx-undefined in this context\n" r)) (boolean (re-find #"2:ex45:class clojure\.lang\.Compiler\$CompilerException" r)) (boolean (re-find #"5:value" r))])))' '[true true false]'
# load-string reads with the *data-readers* it is bound to, and what a reader makes
# takes the metadata before the tag, or refuses it (JVM). Not a corpus row: that
# harness runs without the loader, which applies the readers.
check '(binding [*data-readers* {(quote my/v) (fn [x] [x]) (quote my/m) (fn [x] (with-meta [x] {:own 1})) (quote my/i) inc}] (mapv (fn [s] (try (load-string s) (catch Throwable e (loop [e e] (if-let [c (.getCause e)] (recur c) (ex-message e)))))) ["(meta ^:a #my/v 1)" "(meta (quote ^:a #my/m 1))" "^:a #my/i 1" "^:a #inst \"2020\"" "(meta (quote ^{:b #my/v 2} [1]))"]))' '[{:a true} {:own 1, :a true} "Metadata can only be applied to IMetas" "Metadata can only be applied to IMetas" {:b [2]}]'
# ...whatever IFn the reader is, and *default-data-reader-fn* gets the tags that have
# none, but for the built-in ones. What either makes is code.
check "(binding [*data-readers* (sorted-map 'a/kw :k 'a/map {1 :one} 'a/obj (reify clojure.lang.IFn (invoke [_ x] [:obj x])) 'a/set #{1} 'a/sym 'k 'a/var #'inc 'a/vec [10 20])] (load-string \"[#a/var 1 #a/map 1 #a/set 1 #a/kw {:k 2} #a/sym {k 3} #a/vec 1 #a/obj (+ 1 2) '#a/obj (+ 1 2)]\"))" '[2 :one 1 2 3 20 [:obj 3] [:obj (+ 1 2)]]'
check "(let [t (fn [s] (try (load-string s) (catch Throwable e (loop [e e] (if-let [c (.getCause e)] (recur c) [(.getSimpleName (class e)) (subs (ex-message e) 0 30)])))))] (conj (mapv (fn [r] (binding [*data-readers* {'n r}] (t \"#n 1\"))) [5 \"s\"]) (binding [*default-data-reader-fn* 5] (t \"#zz/a 1\"))))" '[["ClassCastException" "class java.lang.Long cannot be"] ["ClassCastException" "class java.lang.String cannot "] ["ClassCastException" "class java.lang.Long cannot be"]]'
check "(binding [*default-data-reader-fn* (fn [t v] [:dflt (str t) (class t) v]) *data-readers* {'my/id identity}] (load-string \"[#zz/a 1 '#zz/b x #zz/c #{1} #my/id 7 (inst? #inst \\\"2020\\\") (uuid? #uuid \\\"00000000-0000-0000-0000-000000000001\\\")]\"))" '[[:dflt "zz/a" clojure.lang.Symbol 1] [:dflt "zz/b" clojure.lang.Symbol x] [:dflt "zz/c" clojure.lang.Symbol #{1}] 7 true true]'
check "(binding [*default-data-reader-fn* (fn [t v] (list 'inc v))] [(load-string \"#zz/a 1\") (load-string \"'#zz/a 1\") (binding [*default-data-reader-fn* {'zz/a :found}] (load-string \"[#zz/a 1 #zz/q 1]\"))])" '[2 (inc 1) [:found 1]]'
check "(binding [*default-data-reader-fn* (fn [t v] (throw (ex-info \"no\" {:tag t})))] (try (load-string \"#zz/a 1\") (catch Throwable e (loop [e e] (if-let [c (.getCause e)] (recur c) [(ex-message e) (ex-data e)])))))" '["no" {:tag zz/a}]'
# A diagnostic in text evaluated under a source path shows that text in its
# snippet, not what the file on disk holds (an editor's unsaved buffer).
check_loc '(let [f (java.io.File/createTempFile "esnip" ".clj")] (spit f "(ns es)\n\n(defn old-content [] 1)\n") (jolt.host/eval-string "(ns es)\n\n(defn h [] (zqx-snip 1))" (.getPath f)))' ' 3 | (defn h \[\] (zqx-snip 1))'
check_no '(let [f (java.io.File/createTempFile "esnip" ".clj")] (spit f "(ns es)\n\n(defn old-content [] 1)\n") (jolt.host/eval-string "(ns es)\n\n(defn h [] (zqx-snip 1))" (.getPath f)))' 'old-content'
# require is RT.load, which wraps the same way, naming the classpath file; a
# required ns's own failure reaches its requirer's requirer as it is.
rq="$(mktemp -d)"; mkdir -p "$rq/src/rqa"
printf '{:paths ["src"]}\n' > "$rq/deps.edn"
printf '(ns rqa.b)\n\n(/ 1 0)\n' > "$rq/src/rqa/b.clj"
printf '(ns rqa.c (:require [rqa.b]))\n' > "$rq/src/rqa/c.clj"
printf '%s\n' '(ns rqa.main (:require [clojure.main]))' '(defn -main [& _]' '  (let [e (try (require (quote rqa.b)) (catch Throwable e e))]' '    (prn [(str (class e)) (ex-message e) (ex-data e) (str (class (ex-cause e))) (str (class (clojure.main/root-cause e)))]))' '  (prn (try (require (quote rqa.b) :reload) (catch ArithmeticException _ :arith) (catch Exception _ :ex))))' > "$rq/src/rqa/main.clj"
printf '%s\n' '(ns rqa.nest)' '(defn -main [& _] (prn (ex-message (try (require (quote rqa.c)) (catch Throwable e e)))))' > "$rq/src/rqa/nest.clj"
rq_want='["class clojure.lang.Compiler$CompilerException" "Syntax error macroexpanding at (rqa/b.clj:3:1)." #:clojure.error{:phase :execution, :line 3, :column 1, :source "rqa/b.clj"} "class java.lang.ArithmeticException" "class clojure.lang.Compiler$CompilerException"]
:ex'
jx_check "require wraps a form's runtime throw" "$rq_want" \
         "$(JOLT_CACHE_DIR="$rq/cache" JOLT_PWD="$rq" $jolt run -m rqa.main 2>/dev/null)"
jx_check "a nested require's wrapper passes through" '"Syntax error macroexpanding at (rqa/b.clj:3:1)."' \
         "$(JOLT_CACHE_DIR="$rq/cache" JOLT_PWD="$rq" $jolt run -m rqa.nest 2>/dev/null | tail -1)"
# A namespace the AOT cache holds from a clean load, failing on a later run: the
# hit throws, the namespace recompiles from source, and that load wraps.
printf '(ns rqa.env)\n\n(when (System/getenv "RQ_BOOM") (/ 1 0))\n' > "$rq/src/rqa/env.clj"
printf '%s\n' '(ns rqa.envm)' '(defn -main [& _] (let [e (try (require (quote rqa.env)) :ok (catch Throwable e e))] (prn (if (keyword? e) e [(ex-message e) (str (class (ex-cause e)))]))))' > "$rq/src/rqa/envm.clj"
jx_check "a clean load fills the cache" ':ok' \
         "$(JOLT_CACHE_DIR="$rq/cache" JOLT_PWD="$rq" $jolt run -m rqa.envm 2>/dev/null | tail -1)"
jx_check "a warm hit that throws still wraps" '["Syntax error macroexpanding at (rqa/env.clj:3:1)." "class java.lang.ArithmeticException"]' \
         "$(RQ_BOOM=1 JOLT_CACHE_DIR="$rq/cache" JOLT_PWD="$rq" $jolt run -m rqa.envm 2>/dev/null | tail -1)"
rm -rf "$rq"
# nREPL's err for a load's failure with no frame of the user's names the failing
# form in the loaded text, from the wrapper: (REPL:2) for line 2 of the string.
check '(do (require (quote jolt.nrepl)) (let [sent (atom [])] ((var jolt.nrepl/built-in-handler) {"op" "eval" "code" "(load-string \"nil\\n(/ 1 0)\")" :reply #(swap! sent conj %)}) (get (first @sent) "err")))' '"Execution error (ArithmeticException) at (REPL:2).\nDivide by zero\n"'
# The err text is the JVM's: jolt's "(did you mean …?)" stays on :err and the
# exception's message, and is left out of err->msg.
check '(do (require (quote jolt.nrepl)) (let [r (jolt.nrepl/evaluate "(mapp inc [1])" "user")] [(:err-msg r) (boolean (re-find #"did you mean map" (:err r)))]))' '["Syntax error compiling at (REPL:1:1).\nUnable to resolve symbol: mapp in this context\n" true]'
# A stray closing delimiter after the forms is a read error, raised once the
# forms before it have run, by load-string, -e and an nREPL eval alike. It was
# silently dropped. read-string reads one form and stops, so it still answers.
check '(do (def ls-stray (atom 0)) [(try (load-string "(swap! ls-stray inc))") (catch :default e (ex-message e))) @ls-stray])' '["Unmatched delimiter: )" 1]'
check '(read-string "1)")' '1'
check_loc '(+ 1 2))' 'Unmatched delimiter: )'
check '(do (require (quote jolt.nrepl)) (def ev-stray (atom 0)) (let [r (jolt.nrepl/evaluate "(swap! user/ev-stray inc) ]" "user")] [(:err r) @ev-stray]))' '["Unmatched delimiter: ]" 1]'
stray_out="$($jolt -e '(println :ran) (+ 1 2))' 2>/dev/null)"; stray_rc=$?
if [ "$stray_rc" -ne 0 ] && [ "$stray_out" = ":ran" ]; then
  pass=$((pass + 1))
else
  echo "  FAIL: -e with a stray ) runs the forms before it, then fails"
  echo "    want exit != 0 and stdout \`:ran\`, got $stray_rc and \`$stray_out\`"
  fails=$((fails + 1))
fi
# Over the socket: the lazy result's output reaches the client as `out`.
check '(do (require (quote jolt.nrepl)) (let [stop (with-out-str (def st (jolt.nrepl/start 0 nil {:port-file nil}))) port (:port (meta st)) s (java.net.Socket. "127.0.0.1" (int port)) out (.getOutputStream s) in (.getInputStream s) code "(map (fn [x] (println :side x) x) [1 2])" msg (str "d4:code" (count code) ":" code "2:op4:evale") buf (byte-array 4096)] (.write out (.getBytes msg "ISO-8859-1")) (Thread/sleep 500) (let [n (.read in buf) r (String. buf 0 (max 0 n) "ISO-8859-1")] (.close s) (st) [(boolean (re-find #"3:out\d+::side 1" r)) (boolean (re-find #"5:value5:\(1 2\)" r))])))' '[true true]'
check '(do (require (quote jolt.nrepl) (quote [jolt.socket.native :as n])) (let [fd ((var jolt.nrepl/listen-socket) 0) c (n/close-on-exec? fd)] (n/c-close fd) (if c :close-on-exec :inheritable)))' ':close-on-exec'
# The server end to end: an eval over TCP, then stop, then a second server on the
# SAME port. stop used to close the listen fd under a blocked accept(), which on
# Linux leaves the thread in accept() on a freed number; now it waits for the
# accept loop to leave, and the restart is what proves the port came back.
check '(do (require (quote jolt.nrepl)) (let [port (let [ss (java.net.ServerSocket. 0)] (try (.getLocalPort ss) (finally (.close ss)))) round (fn [] (let [stop (with-out-str (def st (jolt.nrepl/start port nil {:port-file nil}))) s (java.net.Socket. "127.0.0.1" (int port)) out (.getOutputStream s) in (.getInputStream s) msg "d4:code7:(+ 1 2)2:op4:evale" buf (byte-array 4096)] (.write out (.getBytes msg "ISO-8859-1")) (Thread/sleep 300) (let [n (.read in buf) r (String. buf 0 (max 0 n) "ISO-8859-1")] (.close s) (st) (boolean (re-find #"5:value1:3" r)))))] [(round) (round)]))' '[true true]'
# Port 0: the kernel picks the port, and the banner, port file and the stop
# fn's :port metadata all name the one it bound. They used to report 0.
check '(do (require (quote jolt.nrepl)) (let [pf (str (System/getProperty "java.io.tmpdir") "/jolt-smoke-nrepl-" (System/nanoTime) ".port") banner (with-out-str (def st (jolt.nrepl/start 0 nil {:port-file pf}))) port (:port (meta st)) file (slurp pf) s (java.net.Socket. "127.0.0.1" (int port)) out (.getOutputStream s) in (.getInputStream s) buf (byte-array 4096)] (.write out (.getBytes "d4:code7:(+ 1 2)2:op4:evale" "ISO-8859-1")) (Thread/sleep 300) (let [n (.read in buf) r (String. buf 0 (max 0 n) "ISO-8859-1")] (.close s) (st) [(pos? port) (= file (str port)) (boolean (re-find (re-pattern (str "on port " port " ")) banner)) (boolean (re-find #"5:value1:3" r))])))' '[true true true true]'

# jolt.ffi/load-library's per-OS map form — documented since the FFI docs
# existed, implemented only in 0.7.10 (it rendered the map to a string and
# dlopen'd garbage). The spec map names a library present on both gate
# platforms (libsqlite3 ships with macOS and the Ubuntu runners); a map with
# no entry for the running platform must raise naming the missing key, not
# silently load nothing.
check '(do (require (quote jolt.ffi)) (jolt.ffi/load-library {:darwin "libsqlite3.0.dylib" :linux "libsqlite3.so.0" :windows "winsqlite3.dll"}) :map-form-ok)' ':map-form-ok'
check '(do (require (quote jolt.ffi)) (try (jolt.ffi/load-library {:no-such-os "x.so"}) :no-raise (catch Exception e (if (clojure.string/includes? (ex-message e) "entry in the per-OS spec") :named-raise :wrong-message))))' ':named-raise'

# clojure.main wraps repl / -e / -m in with-bindings, so a top-level
# (set! *warn-on-reflection* true) — the standard idiom in ported libraries —
# has a thread-local slot to write. jolt's REPL bound them and -e did not, so
# the same expression worked from a file and raised "Can't change/establish
# root binding" here. Each of the three flags, and the write must be visible to
# a later form in the same -e.
check '(do (set! *warn-on-reflection* true) *warn-on-reflection*)' 'true'
# ...as are the rest of clojure.main/with-bindings, in a script and on stdin too;
# *read-eval* is a load's, so a script has it and -e does not
entry_dir="$(mktemp -d)"
cat > "$entry_dir/entry.clj" <<'CLJ'
(defmacro ok [v x] `(try (set! ~v ~x) true (catch IllegalStateException _# false)))
(println (ok *print-length* 3) (ok *print-level* 9) (ok *print-meta* false) (ok *print-namespace-maps* true)
         (ok *math-context* nil) (ok *data-readers* {'e/t (fn [x] [:e x])}) (ok *default-data-reader-fn* nil)
         (ok *compile-path* "classes") (ok *flush-on-newline* true) (ok *read-eval* true)
         (range 9))
(println #e/t 5)
CLJ
entry_want="$(printf 'true true true true true true true true false true (0 1 2 ...)\n[:e 5]')"
for how in file stdin; do
  if [ "$how" = file ]; then got="$($jolt run "$entry_dir/entry.clj" 2>&1)"; else got="$($jolt - < "$entry_dir/entry.clj" 2>&1)"; fi
  if [ "$got" = "$entry_want" ]; then pass=$((pass + 1)); else
    echo "  FAIL: the vars a script may set! ($how)"; echo "    want \`$entry_want\` got \`$got\`"; fails=$((fails + 1)); fi
done
rm -rf "$entry_dir"
# ...and binds them once: for all of a command line's options, and for a REPL's whole
# session, so what is set! is there for whatever runs after it. *ns* is one of them.
ev="$(mktemp -d)"; mkdir -p "$ev/src/clojure/spec"
printf '{:paths ["src"]}\n' > "$ev/deps.edn"
printf '(set! *print-length* 2)\n' > "$ev/init.clj"
printf '(println *print-length* (range 5))\n' > "$ev/s.clj"
cat > "$ev/src/evm.clj" <<'CLJ'
(ns evm)
(defn -main [& _]
  (println *print-length* (range 5))
  (set! *ns* (create-ns 'zark))
  (println (str *ns*)))
CLJ
cat > "$ev/src/evset.clj" <<'CLJ'
(ns evset)
(set! *print-length* 3)
(alter-var-root #'*data-readers* assoc 'ev/tag (fn [x] [:ev x]))
(defn -main [& _]
  (println *print-length* (range 9)))
CLJ
printf '%s\n' '(set! *print-length* 2)' '(range 10)' '(set! *warn-on-reflection* true)' '*warn-on-reflection*' \
  '(set! *unchecked-math* true)' '*unchecked-math*' '(set! *read-eval* false)' '*read-eval*' \
  "(do (set! *ns* (create-ns 'y.z)) nil)" '(clojure.core/str clojure.core/*ns*)' > "$ev/repl.txt"
# clojure.spec.alpha is a library: its *explain-out* is bound with the others
cat > "$ev/src/clojure/spec/alpha.clj" <<'CLJ'
(ns clojure.spec.alpha)
(def ^:dynamic *explain-out* println)
(defn explain [x] (*explain-out* x))
CLJ
cat > "$ev/spec.clj" <<'CLJ'
(require '[clojure.spec.alpha :as s])
(defn custom [x] (println "custom" x))
(set! s/*explain-out* custom)
(s/explain 1)
(binding [s/*explain-out* prn] (s/explain "b") (set! s/*explain-out* pr) (s/explain "c") (newline))
@(future (s/explain 2))
(.join (doto (Thread. #(s/explain 3)) (.start)))
CLJ
ev_run() { (cd "$ev" && JOLT_PWD="$ev" "$nr_jolt" "$@" 2>&1); }
jx_check "an init file's set! reaches the script" '2 (0 1 ...)' "$(ev_run -M -i init.clj s.clj)"
jx_check "an -e's set! reaches the next" "$(printf '2\n(0 1 ...)')" \
         "$(ev_run -M -e '(set! *print-length* 2)' -e '(range 5)')"
jx_check "...and -m, whose -main may set! *ns*" "$(printf '2\n2 (0 1 ...)\nzark')" \
         "$(ev_run -M -e '(set! *print-length* 2)' -m evm)"
jx_check "...and -r" "$(printf 'user=> (0 1 ...)\nuser=> ')" \
         "$(printf '(range 5)\n' | ev_run -M -i init.clj -r | sed 1d)"
jx_check "set! *ns* in one -e, read in the next" 'zork' \
         "$(ev_run -M -e "(set! *ns* (create-ns 'zork))" -e '(clojure.core/ns-name clojure.core/*ns*)' | tail -1)"
jx_check "a set! at a REPL holds for the next entry" \
         "$(printf 'user=> 2\nuser=> (0 1 ...)\nuser=> true\nuser=> true\nuser=> true\nuser=> true\nuser=> false\nuser=> true\nuser=> nil\ny.z=> "y.z"\ny.z=> ')" \
         "$(ev_run repl < "$ev/repl.txt" | sed 1d)"
jx_check "a namespace's top-level set! reaches -main" '3 (0 1 2 ...)' "$(ev_run run -m evset)"
jx_check "set! of clojure.spec.alpha/*explain-out*" "$(printf 'custom 1\n"b"\n"c"\ncustom 2\n3')" "$(ev_run spec.clj)"
# a program on stdin is a load in a project too
ev_stdin="(set! *read-eval* false) (set! *ns* (create-ns 'y.z)) (clojure.core/println (clojure.core/str clojure.core/*ns*) clojure.core/*read-eval*)"
jx_check "set! *read-eval* and *ns* on stdin, in a project" 'y.z false' "$(printf '%s' "$ev_stdin" | ev_run -)"
jx_check "...and outside one" 'y.z false' "$(cd "$ev/src" && printf '%s' "$ev_stdin" | "$nr_jolt" - 2>&1)"
rm -rf "$ev"
# *ns* is the entry thread's: another may not set it, and one that starts with no
# bindings has the root of each, *print-namespace-maps*' too
check "(try @(future (in-ns 'zz)) (catch Exception e (.getMessage (.getCause e))))" '"Can'"'"'t set!: *ns* from non-binding thread"'
check '(let [p (promise)] (.start (Thread. (fn [] (deliver p (pr-str {:a/b 1 :a/c 2}))))) [@p (pr-str {:a/b 1 :a/c 2})])' '["{:a/b 1, :a/c 2}" "#:a{:b 1, :c 2}"]'
# an nREPL session keeps what its evals set!, and hands it to a clone
check '(do (require (quote jolt.nrepl)) (let [sent (atom []) h (var jolt.nrepl/built-in-handler) op (fn [m] (reset! sent []) (h (assoc m :reply #(swap! sent conj %))) @sent) clone (fn [sid] (get (first (op {"op" "clone" "session" sid})) "new-session")) ev (fn [sid code] (some #(get % "value") (op {"op" "eval" "code" code "session" sid}))) a (clone nil)] [(ev a "(set! *print-length* 2)") (ev a "(range 5)") (ev a "(set! *warn-on-reflection* true)") (ev a "*warn-on-reflection*") (ev nil "(range 5)") (let [b (clone a)] [(ev b "(range 5)") (ev b "(set! *print-length* nil)") (ev a "*print-length*")]) *print-length*]))' '["2" "(0 1 ...)" "true" "true" "(0 1 2 3 4)" ["(0 1 ...)" "nil" "2"] nil]'
check '(do (set! *print-length* 3) [(try (set! *read-eval* false) (catch IllegalStateException _ :no)) (count (get (read-string "{:a [1 2 3 4]}") :a))])' '[:no 4]'
check "(load-string \"(set! *data-readers* {'e/t (fn [x] [:e x])}) #e/t 5\")" '[:e 5]'
check "(set! *data-readers* {'e/t (fn [x] [:e x])}) #e/t 5" '[:e 5]'
check '(do (load-string "(set! *data-readers* {}) (set! *read-eval* false)") *read-eval*)' 'true'
check '(do (set! *unchecked-math* true) *unchecked-math*)' 'true'
check '(do (set! *assert* false) *assert*)' 'false'
# ...and load-string scopes its own set! the way a file load does. This listed
# two of the three vars by hand, so *unchecked-math* escaped into the caller.
check '(do (load-string "(set! *unchecked-math* true) :x") *unchecked-math*)' 'false'
check '(do (load-string "(set! *warn-on-reflection* true) :x") *warn-on-reflection*)' 'false'
check '(do (load-string "(set! *assert* false) :x") *assert*)' 'true'

# ...and the other direction, which is the one that was wrong: a nested load
# INHERITS the enclosing frame's flags. Compiler.load pushes
# WARN_ON_REFLECTION.deref(), not the var's root, so a file loaded from inside
# another file sees the outer file's set! and stops seeing it only where that
# outer frame ends. jolt bound the ROOT, which reset every nested load to the
# defaults: an outer (set! *unchecked-math* true) was invisible to load-string,
# load-file and require alike, so arithmetic under a require compiled
# differently from the arithmetic above it (jolt-8sf).
check '(do (set! *unchecked-math* true) (load-string "*unchecked-math*"))' 'true'
check '(do (set! *warn-on-reflection* true) (load-string "*warn-on-reflection*"))' 'true'
check '(do (set! *assert* false) (load-string "*assert*"))' 'false'
# Both directions in one form: the inner set! is visible to the rest of the
# inner load and gone once it returns, and the value it started from was the
# enclosing frame's rather than the root.
check '(do (set! *unchecked-math* true) [(load-string "(set! *unchecked-math* false) *unchecked-math*") *unchecked-math*])' '[false true]'
# A real file, which is the other frame: load-string scopes through
# compile-eval.ss, load-file and require through loader.ss ldr-with-file-vars,
# and both read the value the same way now. The file PRINTS what it saw rather
# than yielding it, because jolt's load-file answers nil where the reference
# answers the last form's value (jolt-5gx) -- reading the value back through
# the return would be testing that instead of this.
inh_dir="$(mktemp -d)"
printf '(println [*unchecked-math* *warn-on-reflection* *assert*])\n' > "$inh_dir/finner.clj"
check "(do (set! *unchecked-math* true) (set! *warn-on-reflection* true) (set! *assert* false) (load-file \"$inh_dir/finner.clj\"))" '[true true false]'
check "(load-file \"$inh_dir/finner.clj\")" '[false false true]'
# ...and it reads its tags with the *data-readers* bound around the load, which no
# cached artifact may answer for: a second load under other readers reads again
printf '#my/tag 5\n' > "$inh_dir/ftag.clj"
check "(mapv (fn [k] (binding [*data-readers* {'my/tag (fn [x] [k x])}] (load-file \"$inh_dir/ftag.clj\"))) [:a :b])" '[[:a 5] [:b 5]]'
mkdir -p "$inh_dir/src/rtag"; printf '(ns rtag.core)\n(def v #my/tag 5)\n' > "$inh_dir/src/rtag/core.clj"
printf '{:paths ["src"]}\n' > "$inh_dir/deps.edn"
for k in :a :b; do
  printf "(set! *data-readers* (assoc *data-readers* 'my/tag (fn [x] [%s x])))\n(require 'rtag.core)\n(println @(resolve 'rtag.core/v))\n" "$k" > "$inh_dir/m.clj"
  got="$(cd "$inh_dir" && JOLT_PWD="$inh_dir" "$nr_jolt" run m.clj 2>&1)"
  if [ "$got" != "[$k 5]" ]; then echo "  FAIL: require under a program's *data-readers* — want \`[$k 5]\`, got \`$got\`"; fails=$((fails+1)); fi
done
rm -rf "$inh_dir"

# ...and -m/run -m carry the same frame: -main is code running AFTER the
# require's load frame popped, so a -main that set! a flag used to throw where
# the same form at the file's top level worked. The entry frame also reaches
# what -main evaluates at runtime — a jolt.loader source dep opens with the
# same idiom — and the loader brackets it per file, so the dep's set! does not
# escape into the entry's frame (checked here as *assert* staying at its root).
ef_dir="$(mktemp -d)"
mkdir -p "$ef_dir/src"
printf '(ns eflags) (defn -main [& _] (set! *warn-on-reflection* true) (println "ENTRY-FLAGS" *warn-on-reflection*))\n' \
  > "$ef_dir/src/eflags.clj"
printf '(ns fdep) (set! *assert* false) (def v :from-dep)\n' > "$ef_dir/src/fdep.clj"
printf '(ns xeflags) (defn go [_] (set! *assert* false) (println "XF-FLAGS" *assert*))\n' \
  > "$ef_dir/src/xeflags.clj"
printf '{:paths ["src"] :tasks {flg {:task (do (set! *warn-on-reflection* true) (println "TASK-FLAGS" *warn-on-reflection*))}}}\n' \
  > "$ef_dir/deps.edn"
printf '(ns lflags (:require [jolt.loader :as jl]))\n(defn -main [& _]\n  (set! *unchecked-math* true)\n  (let [r (jl/load (jl/classpath ["%s/src"]) {:kind :ns :name "fdep"})]\n    (println "LOADER-FLAGS" *unchecked-math* *assert* (str (:handle r)))))\n' "$ef_dir" \
  > "$ef_dir/src/lflags.clj"
ef_check() { # label expected actual
  if [ "$2" = "$3" ]; then pass=$((pass + 1))
  else echo "  FAIL: $1"; echo "    want \`$2\` got \`$3\`"; fails=$((fails + 1)); fi
}
ef_check "-m: a set! in -main has a frame" "ENTRY-FLAGS true" \
  "$(JOLT_PWD="$ef_dir" $jolt -m eflags 2>&1 | tail -1)"
ef_check "run -m: the same" "ENTRY-FLAGS true" \
  "$(JOLT_PWD="$ef_dir" $jolt run -m eflags 2>&1 | tail -1)"
ef_check "-m + jolt.loader: the entry's set! holds and the loaded file's stays scoped" \
  "LOADER-FLAGS true true fdep" \
  "$(JOLT_PWD="$ef_dir" $jolt -m lflags 2>&1 | tail -1)"
ef_check "a task body: an entry like any other" "TASK-FLAGS true" \
  "$(JOLT_PWD="$ef_dir" $jolt flg 2>&1 | tail -1)"
ef_check "-X exec fn: the same" "XF-FLAGS false" \
  "$(JOLT_PWD="$ef_dir" $jolt -X xeflags/go 2>&1 | tail -1)"
rm -rf "$ef_dir"

# The runtime's own boot must not read as registry drift. A class registered
# under BOTH its qualified and its simple name shares one member table, so a
# fresh closure per spelling re-registers the member with a different value and
# JOLT_DEBUG reports two sources fighting over one static — the diagnostic that
# is supposed to find a library squatting on a host class. java.security.
# SecureRandom, clojure.lang.RT/iter and a dead short-name java.nio.charset.
# Charset block all did, so five such lines were there to be scrolled past in
# every debug session (jolt#926). Nothing but the runtime is loaded here, so any
# such line is the host disagreeing with itself.
dbg_err="$(JOLT_DEBUG=1 $jolt -e '(do (Charset/forName "UTF-8") (java.security.SecureRandom/getInstance) (clojure.lang.RT/iter [1]) :ok)' 2>&1 >/dev/null)"
if printf '%s' "$dbg_err" | grep -q 'registered twice with different values'; then
  echo "  FAIL (no): the runtime's own boot reports registry drift"
  echo "    got \`$(printf '%s' "$dbg_err" | grep 'registered twice with different values')\`"
  fails=$((fails + 1))
else
  pass=$((pass + 1))
fi

echo "cli smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]

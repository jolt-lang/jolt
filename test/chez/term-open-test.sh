#!/bin/sh
# The Chez under jolt can claim a terminal, which `jolt repl`'s line editor needs.
#
# A kernel configured --disable-curses still has the "(cs)ee_init_term" entry,
# but it answers #f on every terminal, and the REPL then reads plain lines.
# provision-chez.sh passed that flag, so no jolt built with `make` had the
# editor. This asks the kernel under a pty from script(1). macOS always has
# curses, so there #f is a failure; on Linux it takes the development headers,
# so there it is one only with JOLT_REQUIRE_CURSES=1.
#
#   JOLT_CHEZ=<scheme> sh test/chez/term-open-test.sh
set -u
chez="${JOLT_CHEZ:-${CHEZ:-scheme}}"
command -v script >/dev/null 2>&1 || { echo "termopen: skipped (no script command)"; exit 0; }
tmp=$(mktemp -d "${TMPDIR:-/tmp}/term-open.XXXXXX")
trap 'rm -rf "$tmp"' EXIT

cat > "$tmp/probe.ss" <<'EOF'
(call-with-output-file (getenv "TERM_OPEN_OUT")
  (lambda (o)
    (write (and (foreign-entry? "(cs)ee_init_term")
                ((foreign-procedure "(cs)ee_init_term" (iptr iptr) boolean) -1 -1))
           o)))
EOF
cat > "$tmp/run.sh" <<EOF
exec "$chez" --script "$tmp/probe.ss"
EOF
TERM=xterm TERM_OPEN_OUT="$tmp/out"
export TERM TERM_OPEN_OUT
case "$(uname -s)" in
  Darwin) script -q /dev/null sh "$tmp/run.sh" </dev/null >"$tmp/log" 2>&1; need=1 ;;
  *) script -qc "sh '$tmp/run.sh'" /dev/null </dev/null >"$tmp/log" 2>&1
     need="${JOLT_REQUIRE_CURSES:-0}" ;;
esac

case "$(cat "$tmp/out" 2>/dev/null)" in
  '#t') echo "termopen: OK" ;;
  '#f') if [ "$need" = 1 ]; then
          echo "termopen: FAIL: $chez cannot open a terminal, so jolt repl has no line editor"
          exit 1
        fi
        echo "termopen: skipped ($chez has no curses)" ;;
  *) echo "termopen: FAIL: the probe gave no answer"; cat "$tmp/log"; exit 1 ;;
esac

set -eu
export JOLT_NO_USER_DEPS=1 JOLT_CACHE_DIR="$PWD/check-cache" JOLT_BIN="$PWD/lean" JOLT_BUILD_CACHE_DIR="$PWD/check-build"
cd src
python3 - <<'PY'
from pathlib import Path
a=Path('test/chez/aot-cache-smoke.sh').read_text().splitlines(True)
def take(i,j):
    return ''.join(a[i-1:j])
s=take(1,58).replace('jolt="bin/jolt"','jolt="target/release/jolt"')+take(637,831)+take(910,len(a))
s=s[:s.index('u_scm=')]+'''u_so="$(find "$cache_u" -name 'ulib.core-*.so' | head -1)"
cut_marker() {
python3 - "$1" <<'CUT'
from pathlib import Path
import sys
p=Path(sys.argv[1])
b=p.read_bytes()
pos=b.rfind(b[:12])
assert pos>0
p.write_bytes(b[:pos])
CUT
}
u_marked="$(UDEBUG=1 urun | grep -c 'hit ulib.core')"
u_warm="$(UDEBUG=1 urun)"
cut_marker "$u_so"
'''+s[s.index('u_cut='):]
s=s[:s.index('    ae_scm=')]+'''    cut_marker "$ae_so" && ae_damaged=1
'''+s[s.index('  fi\n  ae_recover='):]
Path('test/chez/rest.sh').write_text(s)
PY
for f in stack-trace-test stacktrace-test; do "$JOLT_BIN" run "test/chez/$f.clj"; done
bash test/chez/rest.sh

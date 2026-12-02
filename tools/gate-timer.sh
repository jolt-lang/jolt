#!/bin/sh
# The SHELL `make ci-shard` runs a gate's recipe lines through: it runs the
# line as /bin/sh would and appends "<gate> <seconds>" to the times file, so a
# shard can report what each of its gates cost (tools/gate-times.sh sums them).
# Usage, as make calls it: gate-timer.sh GATE TIMES-FILE -c 'recipe line'
gate=$1 times=$2
shift 2
start=$(date +%s)
/bin/sh "$@"
st=$?
echo "$gate $(( $(date +%s) - start ))" >> "$times"
exit $st

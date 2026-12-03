#!/bin/sh
# Deal gate names (one per line on stdin) into SHARDS shards by measured cost
# and print shard SHARD's. Costs come from WEIGHTS, lines of "<gate> <seconds>"
# as `make gate-times` prints them; a gate with no line there costs the median
# of the known ones, so a new gate lands somewhere without an edit here.
#
# Heaviest gate first, each to the shard with the least so far (ties to the
# lower shard). Every gate goes to exactly one shard, and the deal depends only
# on the names and the weights file, so the shards of one run agree.
#
# SERIAL names gates that run one at a time after the rest (the Makefile's
# QUIET-GATES): nothing else of the shard overlaps them, so each costs its
# seconds times JOBS, the parallelism the other gates share, not its seconds.
# Usage: shard-gates.sh SHARD SHARDS WEIGHTS [SERIAL [JOBS]] < gates
shard=$1 shards=$2 weights=$3 serial=${4:-} jobs=${5:-4}
[ -f "$weights" ] || weights=/dev/null
awk -v shard="$shard" -v shards="$shards" -v wf="$weights" -v serial="$serial" -v jobs="$jobs" '
  BEGIN { ns = split(serial, sl, " "); for (i = 1; i <= ns; i++) ser[sl[i]] = 1 }
  FILENAME == wf { if ($1 != "" && $1 !~ /^#/) w[$1] = $2 + 0; next }
  $1 != "" { g[++n] = $1 }
  END {
    k = 0
    for (x in w) v[++k] = w[x]
    # median of the known weights (insertion sort; k is a few hundred)
    for (i = 2; i <= k; i++) { t = v[i]; for (j = i - 1; j >= 1 && v[j] > t; j--) v[j + 1] = v[j]; v[j + 1] = t }
    dflt = k ? v[int((k + 1) / 2)] : 1
    for (i = 1; i <= n; i++) { c[i] = (g[i] in w) ? w[g[i]] : dflt; if (g[i] in ser) c[i] *= jobs }
    # order: cost descending, then name, so equal costs deal the same way everywhere
    for (i = 1; i <= n; i++) o[i] = i
    for (i = 2; i <= n; i++) {
      t = o[i]
      for (j = i - 1; j >= 1 && (c[o[j]] < c[t] || (c[o[j]] == c[t] && g[o[j]] > g[t])); j--) o[j + 1] = o[j]
      o[j + 1] = t
    }
    for (s = 1; s <= shards; s++) load[s] = 0
    for (i = 1; i <= n; i++) {
      best = 1
      for (s = 2; s <= shards; s++) if (load[s] < load[best]) best = s
      load[best] += c[o[i]]
      if (best == shard) print g[o[i]]
    }
  }' "$weights" -

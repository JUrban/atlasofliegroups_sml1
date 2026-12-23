#!/bin/bash
# usage: shard_worker.sh NAME MODE PART       (called by run_shards.sh)
# Runs one part; leaves results/NAME.MODE/PART.out only if the run finished.
#
# Memory: the checker gets a CakeML heap of CML_HEAP_SIZE megabytes (256 by
# default here; E8 needs about 24000), and the atlas process is replaced by
# a new one when it has grown beyond FPP_ATLAS_MAXRSS megabytes (1500 by
# default here), so that a part needs about 2 GB at most.  It is also
# replaced after an answer that took more than FPP_ATLAS_MAXSEC seconds (8
# by default here): after a large computation atlas answers later questions
# many times more slowly than a new process does.  For the same reason the
# questions at an integral infinitesimal character have an atlas process
# of their own (FPP_ATLAS_SPLIT), so a part has two atlas processes.
name=$1; mode=$2; part=$3
here=$(cd "$(dirname "$0")" && pwd); root=$(dirname "$here")
res="$here/results/$name.$mode/$part"
if [ -s "$res.out" ] && tail -n 1 "$res.out" | grep -q '^count '; then exit 0; fi
# one worker per part: several runners may go through the same list of parts
exec 9> "$res.lock"
flock -n 9 || exit 0
export FPP_ATLAS_CMD="cd '$root' && exec ./atlas --path=atlas-scripts --path=verified-fpp/atlas --path=verified-fpp/gen all.at fpp_$name.at"
export FPP_CACHE_DIR="$here/cache/$name" FPP_CACHE_NAME="$part" FPP_STATS=1 FPP_SLOW=${FPP_SLOW:-30}
export CML_HEAP_SIZE=${CML_HEAP_SIZE:-256} FPP_ATLAS_MAXRSS=${FPP_ATLAS_MAXRSS:-1500}
export FPP_ATLAS_MAXSEC=${FPP_ATLAS_MAXSEC:-8} FPP_ATLAS_SPLIT=${FPP_ATLAS_SPLIT:-1}
start=$(date +%s)
# (the lock is not passed on: an atlas process that outlives a stopped
# checker must not keep the part locked)
if "$here/bin/fpp2" "$mode" "$here/shards/$name/head" "$here/shards/$name/$part.kgb" > "$res.tmp" 2> "$res.err" 9>&- &&
   tail -n 1 "$res.tmp" | grep -q '^count '; then
  mv "$res.tmp" "$res.out"
  echo "seconds $(( $(date +%s) - start ))" >> "$res.err"
else
  echo "part $part of $name failed (see $res.err)" >&2
  rm -f "$res.tmp"
fi
exit 0

#!/bin/bash
# usage: shard_worker.sh NAME MODE PART       (called by run_shards.sh)
# Runs one part; leaves results/NAME.MODE/PART.out only if the run finished.
name=$1; mode=$2; part=$3
here=$(cd "$(dirname "$0")" && pwd); root=$(dirname "$here")
res="$here/results/$name.$mode/$part"
if [ -s "$res.out" ] && tail -n 1 "$res.out" | grep -q '^count '; then exit 0; fi
export FPP_ATLAS_CMD="cd '$root' && ./atlas --path=atlas-scripts --path=verified-fpp/atlas --path=verified-fpp/gen all.at fpp_$name.at"
export FPP_CACHE_DIR="$here/cache/$name" FPP_CACHE_NAME="$part" FPP_STATS=1 FPP_SLOW=${FPP_SLOW:-30}
start=$(date +%s)
if "$here/bin/fpp2" "$mode" "$here/shards/$name/head" "$here/shards/$name/$part.kgb" > "$res.tmp" 2> "$res.err" &&
   tail -n 1 "$res.tmp" | grep -q '^count '; then
  mv "$res.tmp" "$res.out"
  echo "seconds $(( $(date +%s) - start ))" >> "$res.err"
else
  echo "part $part of $name failed (see $res.err)" >&2
  rm -f "$res.tmp"
fi
exit 0

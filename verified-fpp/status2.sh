#!/bin/bash
# usage: status2.sh REALFORM [MODE]      how far a run of run_shards.sh is
G=$1; MODE=${2:-lazy}
here=$(cd "$(dirname "$0")" && pwd)
name=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
sh="$here/shards/$name"; res="$here/results/$name.$MODE"
total=$(ls "$sh" 2>/dev/null | grep -c '\.kgb$')
fin=$(ls "$res" 2>/dev/null | grep -c '\.out$')
run=$(ls "$res" 2>/dev/null | grep -c '\.tmp$')
echo "parts: $fin finished, $run running, $total in all"
echo "answers of the unitarity test on disk: $(cat "$here/cache/$name"/*.log 2>/dev/null | wc -l)"
echo "unitary parameters found in finished parts: $(cat "$res"/*.out 2>/dev/null | grep -v '^count ' | LC_ALL=C sort -u | wc -l)"
secs=$(cat "$res"/*.err 2>/dev/null | sed -n 's/^seconds //p' | paste -sd+ | bc 2>/dev/null)
echo "process time of finished parts: ${secs:-0} s"
grep -h '^slow ' "$res"/*.err 2>/dev/null | sort -k2 -n -r | head -n 5 | cut -c1-160

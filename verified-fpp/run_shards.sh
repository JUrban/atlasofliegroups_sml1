#!/bin/bash
# usage: run_shards.sh REALFORM NPROC [SLICES [MODE]]
#        e.g.  run_shards.sh E7_s 20 500
#
# Runs the lazy checker on a large group in parts, NPROC at a time.
#
#   1. tables/NAME.t2 is generated if it is not there (gentables.sh).
#   2. It is split into shards/NAME/head and parts of at most SLICES lambdas
#      (default 500), and the split is checked against the table.
#   3. Every part that has no finished result is run:  bin/fpp2 MODE head part
#      (MODE is lazy by default), each with its own atlas process.  The
#      answers of the unitarity test are kept in cache/NAME and shared by all
#      parts, so a part that is run again does not ask atlas again.
#   4. When all parts are finished their results are merged into
#      results/NAME.MODE.out (sorted, without repetitions, then "count N").
#      By the theorem fast2_parts this is the result for the whole table.
#
# The script can be stopped and started again at any time; status2.sh shows
# how far it is.
set -e
G=$1; NPROC=$2; SLICES=${3:-500}; MODE=${4:-lazy}
[ -n "$G" ] && [ -n "$NPROC" ] || { sed -n '2,19p' "$0" | sed 's/^# \{0,1\}//' >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd)
name=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
tab="$here/tables/$name.t2"
[ -s "$tab" ] || "$here/gentables.sh" "$G" "$NPROC"
sh="$here/shards/$name"
if [ ! -s "$sh/head" ]; then
  python3 "$here/shards.py" split "$tab" "$sh" "$SLICES"
fi
python3 "$here/shards.py" check "$tab" "$sh"
mkdir -p "$here/cache/$name" "$here/results/$name.$MODE" "$here/gen"
printf 'set G = %s\n<fpp_oracle.at\n' "$G" > "$here/gen/fpp_$name.at"
# in a fixed pseudo-random order, so that the part of the work that is done
# is close to the part of the parts that is done
ls "$sh" | grep '\.kgb$' | sed 's/\.kgb$//' | shuf --random-source=<(yes) |
  xargs -P "$NPROC" -n 1 "$here/shard_worker.sh" "$name" "$MODE"
# only the results of the parts of the split count (a part that was split
# again may have left a result behind)
parts() { ls "$sh" | grep '\.kgb$' | sed 's/\.kgb$//'; }
total=$(parts | wc -l)
done=$(parts | while read -r p; do f="$here/results/$name.$MODE/$p.out"; [ -e "$f" ] && tail -n 1 "$f"; done | grep -c '^count ' || true)
if [ "$done" -ne "$total" ]; then
  echo "$done of $total parts finished; run the script again" >&2; exit 1
fi
out="$here/results/$name.$MODE.out"
parts | while read -r p; do cat "$here/results/$name.$MODE/$p.out"; done | grep -v '^count ' | LC_ALL=C sort -u > "$out.tmp"
echo "count $(wc -l < "$out.tmp")" >> "$out.tmp"
mv "$out.tmp" "$out"
echo "$out: $(tail -n 1 "$out")"

#!/bin/bash
# usage: v2_chunks.sh REALFORM NPROC [CHUNK]         e.g.  v2_chunks.sh E7_s 20 50
#        v2_chunks.sh --one REALFORM LO HI            (used by the script itself)
#
# Runs the real atlas V2 routine FPP_unitary_hash_bottom_layer from scratch
# on all KGB elements of a large group, CHUNK consecutive elements (default
# 50) per atlas process, NPROC processes at a time, and merges the lists of
# unitary parameters into results/NAME.v2.out (sorted, without repetitions,
# then "count N"), the format of results/NAME.lazy.out.  Finished chunks are
# kept in results/NAME.v2/, so the script can be stopped and started again.
here=$(cd "$(dirname "$0")" && pwd); root=$(dirname "$here")
if [ "$1" = "--one" ]; then
  G=$2; lo=$3; hi=$4
  name=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
  res="$here/results/$name.v2/$(printf '%06d' "$lo")"
  [ -s "$res.out" ] && exit 0
  start=$(date +%s)
  { sed -n '/^revert_flag/,/^final_verbose/p' "$here/atlas/v2_reference.at"
    echo "FPP_unitary_hash_bottom_layer(for i: $hi - $lo from $lo do KGB(G,i) od)"
    echo 'for p in big_unitary_hash.uhash(G).list() do prints("P ", fpp_text(p)) od'
    echo 'prints("V2COUNT ", #big_unitary_hash.uhash(G).list())'
    echo quit; } |
    sh -c "cd '$root' && ./atlas --path=atlas-scripts --path=verified-fpp/atlas --path=verified-fpp/gen all.at fpp_$name.at" > "$res.raw" 2>&1
  if grep -q '^V2COUNT ' "$res.raw"; then
    { sed -n 's/^P //p' "$res.raw" | LC_ALL=C sort -u; echo "count $(grep -c '^P ' "$res.raw")"; echo "seconds $(( $(date +%s) - start ))"; } > "$res.tmp"
    mv "$res.tmp" "$res.out"; rm -f "$res.raw"
  else
    echo "chunk $lo of $G failed (see $res.raw)" >&2
  fi
  exit 0
fi
G=$1; NPROC=$2; CHUNK=${3:-50}
[ -n "$G" ] && [ -n "$NPROC" ] || { sed -n '2,10p' "$0" | sed 's/^# \{0,1\}//' >&2; exit 2; }
name=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
tab="$here/tables/$name.t2"
[ -s "$tab" ] || "$here/gentables.sh" "$G" "$NPROC"
n=$(( $(grep '^X ' "$tab" | awk '{print $2}' | sort -n | tail -n 1) + 1 ))
mkdir -p "$here/results/$name.v2" "$here/gen"
printf 'set G = %s\n<fpp_oracle.at\n' "$G" > "$here/gen/fpp_$name.at.$$" && mv "$here/gen/fpp_$name.at.$$" "$here/gen/fpp_$name.at"
for ((lo = 0; lo < n; lo += CHUNK)); do hi=$((lo + CHUNK)); [ $hi -gt $n ] && hi=$n; echo "$lo $hi"; done |
  shuf --random-source=<(yes) | xargs -P "$NPROC" -n 2 "$0" --one "$G"
total=$(( (n + CHUNK - 1) / CHUNK ))
done=$(ls "$here/results/$name.v2" | grep -c '\.out$')
if [ "$done" -ne "$total" ]; then echo "$done of $total chunks finished; run the script again" >&2; exit 1; fi
out="$here/results/$name.v2.out"
cat "$here/results/$name.v2"/*.out | grep -v '^count \|^seconds ' | LC_ALL=C sort -u > "$out.tmp"
echo "count $(wc -l < "$out.tmp")" >> "$out.tmp"
mv "$out.tmp" "$out"
echo "$out: $(tail -n 1 "$out")"

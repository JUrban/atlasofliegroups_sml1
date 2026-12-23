#!/bin/bash
# usage: whatif.sh DIR
# Runs the verified checker on the last pair of E7 (x = 20925, lambda = rho)
# four times, with the stored answers and each of the four possible answers
# to its two open questions.  The assumed answers live only in DIR.  The
# oracle of these runs is atlas behind a filter that drops every question
# of unitarity (the checker stops with an error when one gets no answer),
# so a run finishes only if it needs no answer beyond the stored and the
# assumed ones.
dir=$1
here=$(cd "$(dirname "$0")" && pwd); root=$(dirname "$here")
piece=005063_019_006
mkdir -p "$dir"
tmpl=$(cat "$here"/cache/E7_s/*.log | grep -F 'fpp_uni(20925,[ 1, 1, 1, 1, 1, 1, 1 ]/1,[ 1, 1, 1, 0, 1, 0, 1 ]/1))' | head -n 1 | cut -f1)
[ -n "$tmpl" ] || { echo "no template line"; exit 1; }
qa=${tmpl/\[ 1, 1, 1, 0, 1, 0, 1 \]\/1))/[ 1, 1, 1, 0, 1, 1, 1 ]/1))}
qb=${tmpl/\[ 1, 1, 1, 0, 1, 0, 1 \]\/1))/[ 1, 1, 1, 1, 1, 1, 1 ]/1))}
echo "a: $qa"; echo "b: $qb"
if cat "$here"/cache/E7_s/*.log | grep -qF -e "$qa" -e "$qb"; then echo "one of the two has an answer on disk already"; fi
for c in tt tf ft ff; do
  d="$dir/$c"; rm -rf "$d"; mkdir -p "$d"
  for f in "$here"/cache/E7_s/*.log; do ln -s "$f" "$d/"; done
  a=true; b=true
  [ "${c:0:1}" = f ] && a=false
  [ "${c:1:1}" = f ] && b=false
  printf '%s\t%s\n%s\t%s\n' "$qa" "$a" "$qb" "$b" > "$d/assumed.log"
  : > "$dir/asked_$c.txt"
  ( export FPP_ATLAS_CMD="cd '$root' && awk '/fpp_uni/ {print >> \"$dir/asked_$c.txt\"; fflush(\"$dir/asked_$c.txt\"); next} {print; fflush()}' | ./atlas --path=atlas-scripts --path=verified-fpp/atlas --path=verified-fpp/gen all.at fpp_E7_s.at" FPP_CACHE_DIR="$d" FPP_CACHE_NAME=whatif FPP_STATS=1 CML_HEAP_SIZE=256
    timeout 900 "$here/bin/fpp2" lazy "$here/shards/E7_s/head" "$here/shards/E7_s/$piece.kgb" > "$dir/out_$c.txt" 2> "$dir/err_$c.txt"
    echo "exit $?" >> "$dir/err_$c.txt" ) &
done
wait
for c in tt tf ft ff; do
  echo "$c: $(tail -n 1 "$dir/out_$c.txt"); $(tail -n 1 "$dir/err_$c.txt"); questions put to the oracle: $(grep -c fpp_uni "$dir/asked_$c.txt" 2>/dev/null || echo 0); answers written: $(cat "$dir/$c/whatif.log" 2>/dev/null | wc -l)"
done

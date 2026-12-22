#!/bin/bash
# usage: compare_v2_x.sh REALFORM X [TIMEOUT_SECONDS [NPROC]]     e.g.  compare_v2_x.sh E7_s 523
#
# For groups too large to compare with atlas V2 as a whole.  Runs the real
# atlas V2 routine on the single KGB element X, from scratch, and the lazy
# checker on the slices of X, and compares the two lists of parameters.
#
# The two programs credit a parameter that lives on another KGB element X'
# (the parameters of X that are not final) to different elements: V2 leaves
# out some pairs (X, lambda) all of whose parameters live elsewhere, and
# lists every term of a parameter that is a sum.  So when the lists differ,
# the parameters living on X itself are compared, and every other parameter
# that one program has and the other has not is looked up in the other
# program's list for the element X' it lives on.
G=$1; X=$2; T=${3:-3600}; NP=${4:-4}
[ -n "$G" ] && [ -n "$X" ] || { sed -n '2,13p' "$0" | sed 's/^# \{0,1\}//' >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd)
name=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
[ -s "$here/tables/$name.t2" ] || "$here/gentables.sh" "$G" >&2
w="$here/gen/v2x"; mkdir -p "$w"; export LC_ALL=C
"$here/v2x_list.sh" "$G" mine "$X" "$T" || { echo "$G x=$X: the checker did not finish"; exit 1; }
"$here/v2x_list.sh" "$G" v2 "$X" "$T" || { echo "$G x=$X: atlas V2 did not finish"; exit 1; }
A="$w/$name.$X.mine"; B="$w/$name.$X.v2"
head="$G x=$X: checker $(wc -l < "$A") ($(cat "$A.done") s), atlas V2 $(wc -l < "$B") ($(cat "$B.done") s)"
if cmp -s "$A" "$B"; then echo "$head: IDENTICAL"; exit 0; fi
ownA=$(grep -c "^$X," "$A"); ownB=$(grep -c "^$X," "$B")
if [ "$(grep "^$X," "$A")" = "$(grep "^$X," "$B")" ]; then own="the $ownA living on x are identical"; bad=0
else own="the parameters living on x DIFFER ($ownA and $ownB)"; bad=1; fi
comm -23 "$A" "$B" | grep -v "^$X," > "$w/$name.$X.onlymine"
comm -13 "$A" "$B" | grep -v "^$X," > "$w/$name.$X.onlyv2"
# the other program on the elements these parameters live on
{ cut -d, -f1 "$w/$name.$X.onlymine" | sort -u | sed 's/^/v2 /'
  cut -d, -f1 "$w/$name.$X.onlyv2" | sort -u | sed 's/^/mine /'; } |
  xargs -r -P "$NP" -n 2 sh -c '"$0" "$1" "$3" "$4" "$2" || true' "$here/v2x_list.sh" "$G" "$T"
found=0; lost=0
while IFS= read -r q; do x=${q%%,*}
  if [ -s "$w/$name.$x.v2.done" ] && grep -qxF -- "$q" "$w/$name.$x.v2"; then found=$((found+1)); else lost=$((lost+1)); echo "  not in V2 for x=$x: $q"; fi
done < "$w/$name.$X.onlymine"
found2=0; lost2=0
while IFS= read -r q; do x=${q%%,*}
  if [ -s "$w/$name.$x.mine.done" ] && grep -qxF -- "$q" "$w/$name.$x.mine"; then found2=$((found2+1)); else lost2=$((lost2+1)); echo "  not in the checker's list for x=$x: $q"; fi
done < "$w/$name.$X.onlyv2"
echo "$head: $own; living elsewhere: $((found+lost)) only in the checker's list, $found of them in V2's list for their own element; $((found2+lost2)) only in V2's list, $found2 of them in the checker's list for their own element"
[ $bad = 0 ] && [ $lost = 0 ] && [ $lost2 = 0 ]

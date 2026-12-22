#!/bin/bash
# usage: v2x_list.sh REALFORM mine|v2 X [TIMEOUT_SECONDS]
#
# Writes the sorted list of unitary parameters found from the single KGB
# element X to gen/v2x/NAME.X.mine (the lazy checker on the slices of X) or
# gen/v2x/NAME.X.v2 (the real atlas V2 routine FPP_unitary_hash_bottom_layer
# on [X], from scratch).  Does nothing if the list is already there.
G=$1; P=$2; X=$3; T=${4:-3600}
here=$(cd "$(dirname "$0")" && pwd); root=$(dirname "$here")
name=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
tab="$here/tables/$name.t2"; w="$here/gen/v2x"; mkdir -p "$w"
out="$w/$name.$X.$P"
[ -s "$out.done" ] && exit 0
[ -s "$here/gen/fpp_$name.at" ] || printf 'set G = %s\n<fpp_oracle.at\n' "$G" > "$here/gen/fpp_$name.at"
atlas="cd '$root' && ./atlas --path=atlas-scripts --path=verified-fpp/atlas --path=verified-fpp/gen all.at fpp_$name.at"
start=$(date +%s)
case $P in
mine)
  { grep -E '^(D|R|A|V) ' "$tab"; awk -v x="$X" '$1=="X"{on=($2==x)} on' "$tab"; } > "$w/$name.$X.t2"
  FPP_ATLAS_CMD="$atlas" timeout "$T" "$here/bin/fpp2" lazy "$w/$name.$X.t2" > "$out.raw" || exit 1
  grep -q '^count ' "$out.raw" || exit 1
  grep -v '^count ' "$out.raw" | LC_ALL=C sort -u > "$out" ;;
v2)
  { sed -n '/^revert_flag/,/^final_verbose/p' "$here/atlas/v2_reference.at"
    echo "FPP_unitary_hash_bottom_layer([KGB(G,$X)])"
    echo 'for p in big_unitary_hash.uhash(G).list() do prints("P ", fpp_text(p)) od'
    echo 'prints("V2COUNT ", #big_unitary_hash.uhash(G).list())'
    echo quit; } | timeout "$T" sh -c "$atlas" > "$out.raw" 2>&1
  grep -q '^V2COUNT ' "$out.raw" || exit 1
  sed -n 's/^P //p' "$out.raw" | LC_ALL=C sort -u > "$out" ;;
*) exit 2 ;;
esac
echo "$(( $(date +%s) - start ))" > "$out.done"

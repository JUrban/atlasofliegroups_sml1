#!/bin/bash
# usage: run2.sh REALFORM (lazy|lazyf|slow|audit|cover|coverf|faces)
#        e.g.  run2.sh F4_s lazy
#
# Runs the lazy checker bin/fpp2 on the whole table of a real form, in one
# process.  For the large groups use run_shards.sh instead.
#
#   lazy    the unitary parameters, found by the lazy search over the blocks
#           (fixed vertices and swapped pairs) of every slice
#   lazyf   the same with the fixed vertices only
#   slow    the unitary parameters, by testing every face of every slice
#   audit   checks the closedness assumption on all faces
#   cover   checks that every face of a slice is a union of its blocks
#   coverf  the same for the fixed vertices only
#   faces   prints the faces (sets of pairwise non-separated vertices)
#
# lazy, lazyf and slow print the parameters, one per line as "x,lambda,nu",
# then "count N".
set -e
G=$1; MODE=$2
[ -n "$G" ] && [ -n "$MODE" ] || { sed -n '2,19p' "$0" | sed 's/^# \{0,1\}//' >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd); root=$(dirname "$here")
name=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
tab="$here/tables/$name.t2"
[ -s "$tab" ] || "$here/gentables.sh" "$G" >&2
printf 'set G = %s\n<fpp_oracle.at\n' "$G" > "$here/gen/fpp_$name.at"
export FPP_ATLAS_CMD="cd '$root' && ./atlas --path=atlas-scripts --path=verified-fpp/atlas --path=verified-fpp/gen all.at fpp_$name.at"
exec "$here/bin/fpp2" "$MODE" "$tab"

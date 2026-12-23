#!/bin/bash
# usage: unipotent_answers.sh NAME PART        e.g.  unipotent_answers.sh E7_s 005063_019_006
#
# Runs the checker on one part with atlas/fpp_unipotent.at loaded after the
# oracle: a question that has no stored answer and is about a parameter in
# atlas's table of unipotent representations is answered "true" from the
# table, without a test.  The answers of this run are stored apart from all
# others, in cache/NAME/unipotent_table.log, and the output of the run is
# not kept; a run of the part itself (run_shards.sh) then finds the answers
# there.  Not part of an ordinary run: see README.md, E7.
name=$1; part=$2
[ -n "$name" ] && [ -n "$part" ] || { sed -n '2,10p' "$0" | sed 's/^# \{0,1\}//' >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd); root=$(dirname "$here")
export FPP_ATLAS_CMD="cd '$root' && exec ./atlas --path=atlas-scripts --path=verified-fpp/atlas --path=verified-fpp/gen all.at fpp_$name.at fpp_unipotent.at"
export FPP_CACHE_DIR="$here/cache/$name" FPP_CACHE_NAME=unipotent_table FPP_STATS=1
export CML_HEAP_SIZE=${CML_HEAP_SIZE:-256}
"$here/bin/fpp2" lazy "$here/shards/$name/head" "$here/shards/$name/$part.kgb" | tail -n 1
echo "answers of this run:"
cat "$FPP_CACHE_DIR/unipotent_table.log"

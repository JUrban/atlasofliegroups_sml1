#!/bin/bash
# usage: compare_v2.sh REALFORM
#
# Runs the verified checker (fast) and the real atlas V2 routine from scratch
# on the same real form and compares the two parameter lists.
set -e
G=$1; [ -n "$G" ] || { echo "usage: $0 REALFORM" >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd); root=$(dirname "$here")
name=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
out="$here/gen"; mkdir -p "$out"
s=$(date +%s.%N)
"$here/run.sh" "$G" fast | grep -v '^count ' | sort > "$out/$name.checker"
m=$(date +%s.%N)
(cd "$root" && printf '<v2_reference.at\nquit\n' | ./atlas --path=atlas-scripts --path=verified-fpp/atlas --path=verified-fpp/gen all.at "fpp_$name.at") | grep '^P ' | cut -c3- | sort > "$out/$name.v2"
e=$(date +%s.%N)
printf '%s: checker %s parameters (%.1fs), atlas V2 %s parameters (%.1fs): ' "$G" "$(wc -l < "$out/$name.checker")" "$(echo "$m - $s" | bc)" "$(wc -l < "$out/$name.v2")" "$(echo "$e - $m" | bc)"
if cmp -s "$out/$name.checker" "$out/$name.v2"; then echo "IDENTICAL"; else echo "DIFFERENT"; exit 1; fi

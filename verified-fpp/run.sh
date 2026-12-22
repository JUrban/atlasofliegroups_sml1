#!/bin/bash
# usage: run.sh REALFORM (fast|slow|audit)        e.g.  run.sh F4_s fast
#
# REALFORM is an atlas expression for a real form (F4_s, G2_s, Sp(4,R), ...).
# Generates the table file for the group on first use, starts atlas as the
# oracle, and runs the verified checker.  fast and slow print the unitary
# parameters, one per line as "x,lambda,nu", then "count N"; audit checks
# the closedness assumption exhaustively and prints "audit passed".
set -e
G=$1; MODE=$2
[ -n "$G" ] && { [ "$MODE" = fast ] || [ "$MODE" = slow ] || [ "$MODE" = audit ]; } || { echo "usage: $0 REALFORM (fast|slow|audit)" >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd); root=$(dirname "$here")
name=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
mkdir -p "$here/gen" "$here/tables"
printf 'set G=%s\n<fpp_oracle.at\n' "$G" > "$here/gen/fpp_$name.at"
atlas_cmd="cd '$root' && ./atlas --path=atlas-scripts --path=verified-fpp/atlas --path=verified-fpp/gen all.at fpp_$name.at"
tab="$here/tables/$name.tables"
if [ ! -s "$tab" ]; then
  printf 'fpp_tables()\nquit\n' | sh -c "$atlas_cmd" | grep -E '^(D|R|V|F|X|L|C) ' > "$tab"
fi
grep -q '^C 0$' "$tab" || { echo "table file $tab is incomplete or inconsistent" >&2; exit 1; }
export FPP_ATLAS_CMD="$atlas_cmd"
exec "$here/bin/fpp" "$MODE" "$tab"

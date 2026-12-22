#!/bin/sh
# usage: gentables.sh REALFORM [PARTS]
# Writes tables/<name>.t2 (vertices, coroots, KGB data; no faces) with PARTS
# atlas processes in parallel (default 1).
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
G="$1"; PARTS="${2:-1}"
[ -n "$G" ] || { echo "usage: $0 REALFORM [PARTS]" >&2; exit 2; }
NAME=$(printf '%s' "$G" | tr -c 'A-Za-z0-9_' '_')
mkdir -p "$HERE/gen" "$HERE/tables"
printf 'set G = %s\n<fpp_oracle.at\n' "$G" > "$HERE/gen/fpp_$NAME.at"
ATLAS="cd /project && ./atlas --path=atlas-scripts --path=$HERE/atlas --path=$HERE/gen all.at fpp_$NAME.at"
N=$(printf 'prints("N ",#KGB(G))\nquit\n' | sh -c "$ATLAS" 2>/dev/null | sed -n 's/^N //p')
[ -n "$N" ] || { echo "cannot start atlas for $G" >&2; exit 1; }
T="$HERE/gen/$NAME.t2"
printf 'fpp_head()\nquit\n' | sh -c "$ATLAS" 2>/dev/null | grep -E '^(D|R|A|V|E) ' > "$T.head" &
STEP=$(( (N + PARTS - 1) / PARTS ))
i=0
while [ $i -lt $PARTS ]; do
  LO=$(( i * STEP )); HI=$(( LO + STEP ))
  printf 'fpp_kgb(%d,%d)\nquit\n' $LO $HI | sh -c "$ATLAS" 2>/dev/null | grep -E '^(X|L|E) ' > "$T.part$i" &
  i=$(( i + 1 ))
done
wait
OUT="$HERE/tables/$NAME.t2"
cat "$T.head" > "$OUT.tmp"
i=0
while [ $i -lt $PARTS ]; do cat "$T.part$i" >> "$OUT.tmp"; i=$(( i + 1 )); done
NE=$(grep -c '^E 0$' "$OUT.tmp" || true)
NX=$(grep -c '^X ' "$OUT.tmp" || true)
if [ "$NE" -ne $(( PARTS + 1 )) ] || [ "$NX" -ne "$N" ]; then
  echo "table for $G is incomplete or inconsistent ($NE of $(( PARTS + 1 )) parts, $NX of $N KGB elements)" >&2; exit 1
fi
grep -v '^E ' "$OUT.tmp" > "$OUT"; rm -f "$OUT.tmp" "$T.head" "$T".part*
echo "$OUT: $(grep -c '^V ' "$OUT") vertices, $(grep -c '^A ' "$OUT") coroots, $NX KGB elements, $(grep -c '^L ' "$OUT") lambdas"

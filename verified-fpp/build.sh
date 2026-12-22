#!/bin/bash
# Builds everything: checks the proofs, translates to CakeML, compiles inside
# the logic, links the binary bin/fpp.   About 3 minutes.
set -e
cd "$(dirname "$0")"
. ./env.sh
# --no_prereqs: never rebuild anything inside the HOL4 / CakeML checkouts.
Holmake --no_prereqs fppSpecTheory.uo fppProgTheory.uo
(cd compile && Holmake --no_prereqs fppCompileTheory.uo)
mkdir -p bin
gcc -O2 -o bin/fpp compile/fpp.S "$CAKEMLDIR/basis/basis_ffi.c" ffi/atlas_ffi.c -lm
echo "built bin/fpp"

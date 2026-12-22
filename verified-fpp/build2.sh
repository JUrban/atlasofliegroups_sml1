#!/bin/bash
# Builds the lazy checker: checks the proofs, translates to CakeML, compiles
# inside the logic, links the binary bin/fpp2.   About 4 minutes.
set -e
cd "$(dirname "$0")"
. ./env.sh
# --no_prereqs: never rebuild anything inside the HOL4 / CakeML checkouts.
Holmake --no_prereqs fppSpecTheory.uo fppLazyTheory.uo fppLazyProgTheory.uo
(cd compile2 && Holmake --no_prereqs fpp2CompileTheory.uo)
mkdir -p bin
gcc -O2 -o bin/fpp2 compile2/fpp2.S "$CAKEMLDIR/basis/basis_ffi.c" ffi/atlas_ffi2.c -lm
echo "built bin/fpp2"

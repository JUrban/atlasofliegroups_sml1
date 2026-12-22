# Source this file:  . ./env.sh
# Local HOL4 / CakeML / Poly/ML toolchain used by this directory.
export HOLDIR=/project/hol/HOL
export CAKEMLDIR=/project/hol/cakeml
export PATH=/project/hol/polyml/bin:$HOLDIR/bin:$PATH
export LD_LIBRARY_PATH=/project/hol/polyml/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}

# common variables for tests
# usage: source common.bash


# set the environment variable PREFIX to the installation prefix
#
# The tests and the variables here assume that the hole files were
# installed with `make PREFIX=$PREFIX install` and that executables
# are found in PREFIX/bin and the radii under PREFIX/share/hole2/rad.
#
# (The semi-hardcoded paths will NOT work if the sources were just
# compiled in the checked out repository; files MUST be installed
# before running the tests.)

: ${PREFIX:="/usr/local"}


# reference files for comparison
REFERENCE=${PWD}/reference
DATA=${PWD}/data

BIN=$PREFIX/bin

HOLE=$BIN/hole
SPH_PROCESS=$BIN/sph_process
SOS_TRIANGLE=$BIN/sos_triangle
QPT_CONV=$BIN/qpt_conv

HOLE_INPUT=hole.inp
HOLE_OUTPUT=hole.out

SPH=hole_out.sph

# Windows executables write CRLF line endings; ignore them when
# comparing to the reference files.
DIFF="diff"
case "$(uname -s)" in
    MINGW*|MSYS*|CYGWIN*) DIFF="diff --strip-trailing-cr";;
esac

# test file from PDB is included https://www.rcsb.org/structure/1GRM
PDB="1grm.pdb"

# version information that the build writes into the program header
VERSION_FILE=${PWD}/../source.apache
EXPECTED_HOLE_VERSION=$(sed -n 's/^export HoleVersion="\(.*\)"/\1/p' "${VERSION_FILE}")
EXPECTED_HOLE_DATE=$(sed -n 's/^export HoleDate="\(.*\)"/\1/p' "${VERSION_FILE}")

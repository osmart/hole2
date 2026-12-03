failed () {
    local msg="$1" err="${2:1}"
    echo "FAILED $msg"
    return $err
}

passed () {
    local msg="$1"
    echo "PASSED $msg"
    return 0
}

# reference files for comparison
REFERENCE=${PWD}/reference
DATA=${PWD}/data


# set PREFIX to the installation prefix. The radii are
# under PREFIX/share/hole2/rad
# (This does not work from the compile directory.)

: ${PREFIX:="/usr/local"}

BIN=$PREFIX/bin

HOLE=$BIN/hole
SPH_PROCESS=$BIN/sph_process
SOS_TRIANGLE=$BIN/sos_triangle


HOLE_INPUT=hole.inp
HOLE_OUTPUT=hole.out

SPH=hole_out.sph

# Windows executables write CRLF line endings; ignore them when
# comparing to the reference files.
DIFF="diff"
case "$(uname -s)" in
    MINGW*|MSYS*|CYGWIN*) DIFF="diff --strip-trailing-cr";;
esac

# get test file from PDB if necessary
PDB="1grm.pdb"

function download_pdb () {
    if ! test -e $DATA/$PDB; then
	echo "Downloading PDB file ${PDB}..."    
	curl https://files.rcsb.org/download/1grm.pdb.gz | gzip -dc > $DATA/$PDB \
	    || failed "Failed to get PDB test file $PDB" 10
    fi
}

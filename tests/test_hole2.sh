#! /usr/bin/env bash
# -*- coding: utf-8 -*-
source bash_test_tools

source common.sh

# Uncompressed copies of bzip2'd ASCII references, plus binary qpt as-is.
# Populated in setup(); paths are relative to WORKDIR.
REFDIR=ref

function setup () {
    WORKDIR=$(mktemp -d "${TMPDIR:-/tmp}/hole2.XXXXXX")
    echo "Setting up work directory ${WORKDIR}"
    cd "${WORKDIR}"
    echo "Copying PDB input file ${PDB}"
    cp "${DATA}/${PDB}" .
    echo "Copying uncompressed reference files to ${REFDIR}"
    mkdir -p "${REFDIR}"
    for f in "${HOLE_OUTPUT}" "${SPH}" solid_surface.sos solid_surface.vmd_plot dotsurface.vmd_plot; do
        bunzip2 -c "${REFERENCE}/${f}.bz2" > "${REFDIR}/${f}"
    done
    cp "${REFERENCE}/dotsurface.qpt" "${REFDIR}/dotsurface.qpt"
}

function teardown () {
    WORKDIR=${PWD}
    cd ..
    rm -r "${WORKDIR}"
}

# assert runs "$1" via word-splitting (not eval), so -I patterns that
# contain spaces must live in a function body rather than an assert string.
function hole_output_matches_reference () {
    ${DIFF} -U2 \
         -I "rad/simple\.rad" \
         -I "HOLE release" \
         -I "3rd party build" -I "Not to be used without" \
         -I "usage subject to Apache License" -I "see http://www.apache.org/licenses/LICENSE-2.0" \
         "${REFDIR}/${HOLE_OUTPUT}" "${HOLE_OUTPUT}"
}

function hole_sph_matches_reference () {
    ${DIFF} -U2 "${REFDIR}/${SPH}" "${SPH}"
}

function test_hole2 () {
    # setup for hole run  
    echo "Creating hole input file ${HOLE_INPUT}"
    cat > "${HOLE_INPUT}" <<EOF
RADIUS ${PREFIX}/share/hole2/rad/simple.rad
COORD ${PDB}
SPHPDB ${SPH}
ENDRAD 5.
RASEED 1993
EOF
    # Capture stdout/stderr via run (no shell redirects in the command string
    # so $output / $error are populated for asserts).
    run "${HOLE} < ${HOLE_INPUT}"
    assert_success
    assert_has_output
    # Persist captured stdout for optional manual inspection / diffs.
    printf '%s\n' "${output}" > "${HOLE_OUTPUT}"
    assert_file_exists "${HOLE_OUTPUT}"
    assert_file_exists "${SPH}"
    assert hole_output_matches_reference
    assert hole_sph_matches_reference
}

function test_version_header () {
    # hole prints the header and exits when there is no input
    run "${HOLE} < /dev/null"
    assert_output_contains "HOLE release ${EXPECTED_HOLE_VERSION} (${EXPECTED_HOLE_DATE})"
}

function test_hole2_wildcard () {
    # COORD with a wildcard runs hole on all matching files
    cp "${PDB}" wild_1.pdb
    cp "${PDB}" wild_2.pdb
    cat > hole_wildcard.inp <<EOF
RADIUS ${PREFIX}/share/hole2/rad/simple.rad
COORD wild_*.pdb
ENDRAD 5.
RASEED 1993
EOF
    run "${HOLE} < hole_wildcard.inp"
    assert_success
    assert_output_contains "'wild_1.pdb'"
    assert_output_contains "'wild_2.pdb'"
    assert_output_not_contains "ERROR"
}

function sph_process_sos_matches_reference () {
    ${DIFF} -U2 "${REFDIR}/solid_surface.sos" "solid_surface.sos"
}

function sph_process_qpt_matches_reference () {
    ${DIFF} -U2 "${REFDIR}/dotsurface.qpt" "dotsurface.qpt"
}

function test_sph_process_SOS () {
    run "${SPH_PROCESS} -sos -dotden 15 -color ${REFDIR}/${SPH} solid_surface.sos"
    assert_success
    assert_has_output
    assert_file_exists "solid_surface.sos"
    assert sph_process_sos_matches_reference
}

function test_sph_process_QPT () {
    run "${SPH_PROCESS} -dotden 15  -color ${REFDIR}/${SPH} dotsurface.qpt"
    assert_success
    assert_has_output
    assert_file_exists "dotsurface.qpt"
    assert sph_process_qpt_matches_reference
}

function sos_triangle_vmd_plot_matches_reference () {
    ${DIFF} -U2 "${REFDIR}/solid_surface.vmd_plot" "solid_surface.vmd_plot"
}

function test_sos_triangle () {
    run "${SOS_TRIANGLE} -s < ${REFDIR}/solid_surface.sos"
    # sos_triangle always writes info to stderr; skip assert_no_error.
    assert_terminated_normally
    assert_exit_success
    assert_has_output
    printf '%s\n' "${output}" > "solid_surface.vmd_plot"
    assert_file_exists "solid_surface.vmd_plot"
    assert sos_triangle_vmd_plot_matches_reference
}

function qpt_conv_output_vmd_matches_reference () {
    ${DIFF} -U2 "${REFDIR}/dotsurface.vmd_plot" "dotsurface.vmd_plot"
}

function test_qpt_conv_output_VMD () {
    run "printf \"D\n${REFDIR}/dotsurface.qpt\ndotsurface.vmd_plot\n1\n\" | ${QPT_CONV}" 
    # qpt_conv writes info to stderr; skip assert_no_error.
    assert_terminated_normally
    assert_exit_success
    assert_has_output
    assert_file_exists "dotsurface.vmd_plot"
    assert qpt_conv_output_vmd_matches_reference
}


testrunner

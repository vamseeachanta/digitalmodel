#!/usr/bin/env bash
# Build and run one ONERA M6 case from the template.
#   run_case.sh mesh <case_dir> <wing.msh>          convert mesh, set patch types, checkMesh
#   run_case.sh solve <case_dir> <n_iter> [ranks]   decompose (first time), run solver, reconstruct latest
# Needs OPENFOAM_BASHRC (default: /usr/lib/openfoam/openfoam2606/etc/bashrc).
here=$(cd "$(dirname "$0")/.." && pwd)
args=("$@")
set --   # OpenFOAM's bashrc parses positional arguments as settings files
# shellcheck disable=SC1090
source "${OPENFOAM_BASHRC:-/usr/lib/openfoam/openfoam2606/etc/bashrc}"
set -euo pipefail -- "${args[@]}"
mode=$1 case=$2
case "$mode" in
mesh)
    msh=$3
    mkdir -p "$case"
    cp -r "$here/case_template/." "$case/"
    cd "$case"
    # -keepOrientation: gmshToFoam's centre-based orientation test flips valid,
    # thin and curved hexes at the rounded tip (10,627 cells on the 1.1 M test grid).
    gmshToFoam -keepOrientation "$msh" > log.gmshToFoam 2>&1
    foamDictionary constant/polyMesh/boundary -entry entry0.wing.type -set wall > /dev/null 2>&1
    foamDictionary constant/polyMesh/boundary -entry entry0.wing.inGroups -set '1(wall)' > /dev/null 2>&1
    foamDictionary constant/polyMesh/boundary -entry entry0.symmetry.type -set symmetry > /dev/null 2>&1
    foamDictionary constant/polyMesh/boundary -entry entry0.symmetry.inGroups -set '1(symmetry)' > /dev/null 2>&1
    rm -rf constant/polyMesh/sets 0.orig/.placeholder
    checkMesh > log.checkMesh 2>&1 || true
    grep -E "cells:|Max aspect|non-orthogonality Max|Max skewness|Failed|Mesh OK" log.checkMesh
    ;;
solve)
    # run_case.sh solve <case> "<end1>:<maxCo1>:<order1> <end2>:<maxCo2>:<order2> ..." [ranks]
    # Runs LTS segments up to each end iteration at the given maxCo (a ramp) and
    # convection order (1 = upwind, uncorrected Laplacian; 2 = linearUpwind, limited 0.5),
    # restarting from the latest decomposed time; reconstructs at the end.
    plan=$3 np=${4:-12}
    cd "$case"
    [ -d 0 ] || cp -r 0.orig 0
    foamDictionary system/decomposeParDict -entry numberOfSubdomains -set "$np" > /dev/null 2>&1
    if [ ! -d processor0 ]; then decomposePar -force > log.decomposePar 2>&1; fi
    for seg in $plan; do
        IFS=: read -r n co order <<< "$seg"
        [ $((n % 50)) -eq 0 ] || { echo "segment end $n is not a multiple of 50" >&2; exit 2; }
        if [ "$order" = 1 ]; then cs="Gauss upwind"; ls="Gauss linear uncorrected"; sn=uncorrected
        else cs="Gauss linearUpwind limited"; ls="Gauss linear limited corrected 0.5"; sn="limited corrected 0.5"; fi
        foamDictionary system/fvSchemes -entry divSchemes.div\(phi,U\) -set "$cs" > /dev/null 2>&1
        for k in energy "div(phi,e)" "div(phi,h)" "div(phi,K)"; do
            foamDictionary system/fvSchemes -entry "divSchemes.$k" -set "$cs" > /dev/null 2>&1
        done
        foamDictionary system/fvSchemes -entry laplacianSchemes.default -set "$ls" > /dev/null 2>&1
        foamDictionary system/fvSchemes -entry snGradSchemes.default -set "$sn" > /dev/null 2>&1
        foamDictionary system/controlDict -entry endTime -set "$n" > /dev/null 2>&1
        foamDictionary system/fvSolution -entry PIMPLE.maxCo -set "$co" > /dev/null 2>&1
        start=$(date +%s)
        mpirun -np "$np" --bind-to core rhoPimpleFoam -parallel >> log.rhoPimpleFoam 2>&1 || {
            echo "solver failed in segment $seg" >&2; exit 1; }
        end=$(date +%s)
        echo "$start $end $((end-start)) $n $co $order $np" >> wallclock.txt
        echo "segment to $n at maxCo $co order $order: $((end-start)) s"
    done
    reconstructPar -latestTime > log.reconstructPar 2>&1
    ;;
*) echo "unknown mode $mode" >&2; exit 2 ;;
esac

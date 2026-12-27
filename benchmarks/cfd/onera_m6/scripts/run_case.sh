#!/usr/bin/env bash
# Build and run one ONERA M6 case from the template.
#   run_case.sh mesh <case_dir> <wing.msh>          convert mesh, set patch types, checkMesh
#   run_case.sh solve <case_dir> "<end>:<maxCo>:<order> ..." [ranks]   decompose (first time), run solver, reconstruct latest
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
    msh=$(realpath "$3")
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
    checkMesh > log.checkMesh 2>&1
    grep -E "cells:|Max aspect|non-orthogonality Max|Max skewness|Failed|Mesh OK" log.checkMesh
    # The thin M6 wall layers can exceed v2606's aspect ratio threshold.
    # Match checkClosedCells itself: open cells can also write the aspect set.
    awk '
        /^[[:space:]]*[*][*][*]High aspect ratio cells found, Max aspect ratio:/ { aspect++ }
        /^[[:space:]]*Mesh OK[.][[:space:]]*$/ { ok++ }
        /^[[:space:]]*Failed [0-9]+ mesh checks[.][[:space:]]*$/ { failed++; count = $2 }
        END {
            if (ok == 1 && !failed && !aspect) exit 0
            if (!ok && failed == 1 && count == 1 && aspect == 1) {
                print "Continuing with high aspect ratio cells on the M6 grid. Inspect log.checkMesh."
                exit 0
            }
            exit 1
        }
    ' log.checkMesh
    ;;
solve)
    # run_case.sh solve <case> "<end1>:<maxCo1>:<order1> <end2>:<maxCo2>:<order2> ..." [ranks]
    # Runs LTS segments up to each end iteration at the given maxCo (a ramp) and
    # convection order (1 = upwind, uncorrected Laplacian; 2 = linearUpwind, limited 0.5),
    # restarting from the latest decomposed time; reconstructs at the end.
    plan=$3 np=${4-12}
    # MPI takes an int rank count. read consumes only the first line of a plan.
    [[ $np =~ ^[1-9][0-9]*$ ]] && [ "$np" -le 2147483647 ] || exit 2
    [[ $plan =~ [^[:space:]] && $plan != *$'\n'* ]] || exit 2
    read -ra segments <<< "$plan"
    previous=0
    for seg in "${segments[@]}"; do
        IFS=: read -r n co order <<< "$seg"
        # The test builtin rejects overflow before Bash arithmetic can wrap n.
        if ! [[ $seg =~ ^[1-9][0-9]*:[^:]+:[12]$ ]] ||
            ! [ "$n" -gt "$previous" ] || ((n % 50 != 0)) ||
            ! awk -v co="$co" 'BEGIN {exit !(co ~ /^[0-9]*[.]?[0-9]+([eE][+-]?[0-9]+)?$/ && co+0 > 0 && co+0 <= 1.7976931348623157e308)}'; then
            echo "invalid segment $seg: increasing multiples of 50, positive maxCo and order 1 or 2 required" >&2
            exit 2
        fi
        previous=$n
    done
    cd "$case"
    [ -d 0 ] || cp -r 0.orig 0
    foamDictionary system/decomposeParDict -entry numberOfSubdomains -set "$np" > /dev/null 2>&1
    if [ ! -d processor0 ]; then decomposePar -force > log.decomposePar 2>&1; fi
    for seg in "${segments[@]}"; do
        IFS=: read -r n co order <<< "$seg"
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

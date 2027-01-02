#!/usr/bin/env bash
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/lib/cfd_help.sh"
# Usage: run_chain.sh CASE
# Run one fresh case directory from scripts/reusable/run_chain.py build.
# Requires the project Python environment and OpenCFD v2606 on the desk.
set -euo pipefail
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
. "$here/lib/cfd_chain.sh"
[[ $# == 1 && -d $1 ]] || cfd_die "usage: run_chain.sh CASE"
reader="$here/../reusable/run_chain.py"
python_exe=$(command -v python)
cd -- "$1"
sha256sum --quiet -c SHA256SUMS || cfd_die "case input mismatch"
[[ ! -e constant/polyMesh && ! -e postProcessing && ! -e 0 ]] || cfd_die "case already used"
plan=$("$python_exe" "$reader" plan .)
read -r method passes gb <<< "$plan"
[[ $gb =~ ^[1-9][0-9]*$ && $gb -le 15 ]] || cfd_die "invalid disk budget"
free=$(df -B1 --output=avail . | tail -1)
(( free >= gb * 1000000000 )) || cfd_die "need $gb GB free"
export OPENFOAM_VERSION=2606
cfd_load_openfoam
mkdir logs || cfd_die "refusing to overwrite a previous attempt"

stage() {
    local log="logs/$1" used
    shift
    "$@" > "$log" 2>&1 < /dev/null || cfd_die "stage failed, see $log"
    used=$(du -sb . | cut -f1)
    (( used <= 15000000000 )) || cfd_die "case exceeds 15 GB after $log"
}

stage surfaceCheck surfaceCheck constant/triSurface/hull.stl
grep -q 'Surface is closed' logs/surfaceCheck || cfd_die "open hull"
case "$method" in
    snappy)
        stage surfaceFeatureExtract surfaceFeatureExtract
        stage blockMesh blockMesh
        for ((i=1; i<=passes; i++)); do
            stage "topoSet.$i" topoSet -dict "system/topoSetDict.$i"
            stage "refineMesh.$i" refineMesh -dict system/refineMeshDict -overwrite
        done
        stage snappyHexMesh snappyHexMesh -overwrite
        ;;
    fitted)
        stage blockMesh blockMesh
        stage fit "$python_exe" "$reader" fit .
        stage subsetMesh subsetMesh -overwrite -patch hull water
        ;;
    *) cfd_die "unknown mesh method" ;;
esac

# One verdict rule for the DTC baseline and every case (lib/cfd_chain.sh).
stage checkMesh checkMesh
verdict=$(cfd_mesh_verdict logs/checkMesh logs/snappyHexMesh) ||
    cfd_die "mesh rejected: $verdict"
echo "$verdict" > logs/meshVerdict
awk '$1 == "hull" && $2 > 0 {ok=1} END {exit !ok}' logs/checkMesh ||
    cfd_die "no hull faces in checkMesh"
# refineMesh -overwrite leaves a folder 0; cp -r would then nest 0.orig in it.
rm -rf -- 0
cp -r 0.orig 0
stage setFields setFields
# setFields exits zero when a field file is missing.
! grep -q 'not found' logs/setFields || cfd_die "setFields field not found, see logs/setFields"
stage decomposePar decomposePar
stage renumberMesh mpirun -np 8 renumberMesh -parallel -overwrite
stage interFoam mpirun -np 8 interFoam -parallel
"$python_exe" "$reader" read . | tee result.txt

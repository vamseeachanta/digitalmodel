#!/usr/bin/env bash
# Mesh and solve one JBC case on the local host (no lane, no mesh store).
#
#   run_jbc_case.sh CASE_DIR RANKS [mesh|solve|all]
#
# Same stage order as stage45_driver.sh: surfaceFeatureExtract, blockMesh,
# topoSet/refineMesh per staged box, snappyHexMesh, checkMesh (verdict read
# from the text), restore 0/, setFields when the case has a phase fraction,
# decomposePar, renumberMesh, then the solver named in controlDict. Every
# stage's wall time goes to CASE/timing.csv; the solve writes RUN_DONE or
# RUN_FAILED. OpenFOAM is the newest install, recorded in CASE/run_env.txt.
set -uo pipefail

CASE="$(cd "$1" && pwd)"
RANKS="$2"
PHASE="${3:-all}"
FOAM_BASHRC="${FOAM_BASHRC:-$(ls -d /usr/lib/openfoam/openfoam*/etc/bashrc | sort -V | tail -1)}"
set +u
# shellcheck disable=SC1090
source "$FOAM_BASHRC"
set -u
cd "$CASE" || exit 1
TIMING="$CASE/timing.csv"
[ -f "$TIMING" ] || echo "stage,seconds,exit" > "$TIMING"
{
  echo "openfoam=$WM_PROJECT_VERSION bashrc=$FOAM_BASHRC"
  echo "host=$(hostname) cpu=$(lscpu | awk -F: '/Model name/ {gsub(/^ +/,"",$2); print $2}')"
  echo "cores=$(nproc) ranks=$RANKS mpi=$(mpirun --version 2>&1 | head -1)"
} > "$CASE/run_env.txt"

stage() {  # stage NAME cmd...
  local name="$1"; shift
  local t0=$SECONDS
  "$@" > "log.$name" 2>&1 < /dev/null
  local rc=$?
  echo "$name,$((SECONDS - t0)),$rc" >> "$TIMING"
  if [ "$rc" -ne 0 ]; then echo "FAILED at $name (rc=$rc)" | tee "$CASE/RUN_FAILED"; exit "$rc"; fi
}

set_ranks() {
  foamDictionary -entry numberOfSubdomains -set "$RANKS" system/decomposeParDict > /dev/null
  foamDictionary -entry method -set scotch system/decomposeParDict > /dev/null
}

do_mesh() {
  rm -rf processor* constant/polyMesh
  stage surfaceFeatureExtract surfaceFeatureExtract
  stage blockMesh blockMesh
  for dict in $(ls system/topoSetDict.* 2>/dev/null | sort -V); do
    i="${dict##*.}"
    stage "topoSet.$i" topoSet -dict "$dict"
    stage "refineMesh.$i" refineMesh -dict system/refineMeshDict -overwrite
  done
  stage snappyHexMesh snappyHexMesh -overwrite
  stage checkMesh checkMesh
  if grep -q "^Mesh OK" log.checkMesh && ! grep -q "Failed .* mesh checks" log.checkMesh; then
    echo "checkMesh: PASS" > CHECKMESH_VERDICT
  else
    echo "checkMesh: FAIL $(grep -c '\*\*\*' log.checkMesh) flagged line(s)" > CHECKMESH_VERDICT
  fi
  rm -rf 0 && cp -r 0.orig 0
  if [ -f system/setFieldsDict ] && compgen -G "0.orig/alpha.*" > /dev/null; then
    stage setFields setFields
  fi
}

do_solve() {
  local solver
  solver="$(awk '/^application/ {gsub(/;/,"",$2); print $2; exit}' system/controlDict)"
  # Self-propulsion cases carry the propeller zone as an extra topoSet.
  [ -f system/topoSetDict.propeller ] && stage topoSet.propeller topoSet -dict system/topoSetDict.propeller
  rm -f RUN_DONE RUN_FAILED
  if [ "$RANKS" -eq 1 ]; then
    stage "$solver" "$solver"
  else
    set_ranks
    rm -rf processor*
    stage decomposePar decomposePar -force
    stage renumberMesh mpirun -np "$RANKS" --bind-to none renumberMesh -overwrite -parallel
    stage "$solver" mpirun -np "$RANKS" --bind-to none "$solver" -parallel
  fi
  touch RUN_DONE
}

case "$PHASE" in
  mesh) do_mesh ;;
  solve) do_solve ;;
  all) do_mesh; do_solve ;;
  *) echo "unknown phase $PHASE" >&2; exit 2 ;;
esac

#!/usr/bin/env bash
# Build and run the Betts and Bokhari tall cavity on three meshes, then reduce.
#
# usage: run_all.sh [mesh ...]          meshes: coarse medium fine (default: all)
#
# Environment:
#   FOAM_BASHRC     OpenFOAM bashrc (default /usr/lib/openfoam/openfoam2606/etc/bashrc)
#   CAV02_RUN_ROOT  where the raw cases go (default ~/ws/_runs/cfd/cav-02); not in git
#   CAV02_PYTHON    python with numpy (default python3); matplotlib is optional
#   CAV02_TIMEOUT   wall-clock limit per solver run in seconds (default 900)
#
# Each mesh: copy case/ -> set cells and partition -> blockMesh -> checkMesh ->
# [mapFields from the next coarser mesh] -> decomposePar -> buoyantSimpleFoam (parallel) -> reconstructPar -> sample.
# Then postprocess.py writes results/*.csv, results/results.md and profiles.png.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
FOAM_BASHRC="${FOAM_BASHRC:-/usr/lib/openfoam/openfoam2606/etc/bashrc}"
RUN_ROOT="${CAV02_RUN_ROOT:-$HOME/ws/_runs/cfd/cav-02}"
PY="${CAV02_PYTHON:-python3}"
LIMIT="${CAV02_TIMEOUT:-900}"

# mesh: cells across (x, 76 mm), up (y, 2.18 m), deep (z, 0.52 m); MPI ranks.
# coarse is the tutorial mesh. Each step refines by about 1.42 in every direction.
# nz stays odd so the measured plane z = 0 passes through cell centres.
declare -A CELLS=([coarse]="35 150 15" [medium]="49 210 21" [fine]="70 300 31")
declare -A RANKS=([coarse]=8 [medium]=12 [fine]=16)
declare -A PREV=([medium]=coarse [fine]=medium)   # initial field, mapped
# Iterations. Fine starts from the medium solution, so 2000 are enough: its hot-wall
# heat flow changed 0.1 % between iterations 250 and 1000 in a trial run.
declare -A ITERS=([coarse]=3000 [medium]=3000 [fine]=2000)

meshes=("$@")
[ ${#meshes[@]} -eq 0 ] && meshes=(coarse medium fine)

# OpenFOAM's bashrc reads unset variables and returns non-zero, so relax -eu while sourcing it.
set +eu
# shellcheck disable=SC1090
. "$FOAM_BASHRC"
set -eu
command -v buoyantSimpleFoam >/dev/null || { echo "buoyantSimpleFoam not found" >&2; exit 1; }

mkdir -p "$RUN_ROOT" "$HERE/results"
TIMES="$HERE/results/run_times.csv"
[ -f "$TIMES" ] || echo "mesh,cells,ranks,iterations,mesh_s,solver_s,total_s,host_cpu,date" > "$TIMES"
cpu="$(lscpu | awk -F: '/Model name/{gsub(/^ +/,"",$2); print $2; exit}' | tr ',' ' ')"

for m in "${meshes[@]}"; do
    [ -n "${CELLS[$m]:-}" ] || { echo "unknown mesh $m" >&2; exit 1; }
    read -r nx ny nz <<<"${CELLS[$m]}"
    np="${RANKS[$m]}"
    dir="$RUN_ROOT/$m"
    echo "== $m: $nx x $ny x $nz cells, $np ranks -> $dir"
    rm -rf "$dir"                      # raw run folder only, rebuilt from case/
    cp -r "$HERE/case" "$dir"
    cp -r "$dir/0.orig" "$dir/0"
    sed -i "s/(35 150 15) simpleGrading/($nx $ny $nz) simpleGrading/" "$dir/system/blockMeshDict"
    sed -i "s/^numberOfSubdomains 8;/numberOfSubdomains $np;/; s/n           (1 8 1);/n           (1 $np 1);/" \
        "$dir/system/decomposeParDict"
    sed -i "s/^endTime         3000;/endTime         ${ITERS[$m]};/" "$dir/system/controlDict"
    grep -q "($nx $ny $nz) simpleGrading" "$dir/system/blockMeshDict"
    grep -q "^endTime         ${ITERS[$m]};" "$dir/system/controlDict"

    t0=$(date +%s.%N)
    (cd "$dir" && blockMesh > log.blockMesh 2>&1 && checkMesh > log.checkMesh 2>&1)
    # Start medium from coarse and fine from medium: from a uniform start the fine
    # mesh still drifts after 3000 iterations (wall heat flow -1 % per 500).
    src="${PREV[$m]:-}"
    if [ -n "$src" ] && [ -d "$RUN_ROOT/$src/postProcessing/sample" ]; then
        (cd "$dir" && mapFields "../$src" -consistent -sourceTime latestTime > log.mapFields 2>&1)
        echo "   started from $src"
    fi
    (cd "$dir" && decomposePar > log.decomposePar 2>&1)
    t1=$(date +%s.%N)
    (cd "$dir" && timeout "$LIMIT" mpirun --oversubscribe -np "$np" buoyantSimpleFoam -parallel \
        > log.buoyantSimpleFoam 2>&1)
    t2=$(date +%s.%N)
    (cd "$dir" && reconstructPar > log.reconstructPar 2>&1 \
        && postProcess -func sample > log.sample 2>&1)
    t3=$(date +%s.%N)

    iters=$(awk '/^Time = /{t=$3} END{print t}' "$dir/log.buoyantSimpleFoam")
    printf '%s,%d,%d,%s,%.1f,%.1f,%.1f,%s,%s\n' "$m" $((nx*ny*nz)) "$np" "$iters" \
        "$(echo "$t1 - $t0" | bc)" "$(echo "$t2 - $t1" | bc)" "$(echo "$t3 - $t0" | bc)" \
        "$cpu" "$(date -u +%Y-%m-%dT%H:%MZ)" >> "$TIMES"
    tail -1 "$TIMES"
done

"$PY" "$HERE/postprocess.py" --run-root "$RUN_ROOT"

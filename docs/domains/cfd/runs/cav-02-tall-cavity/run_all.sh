#!/usr/bin/env bash
# Build and run the Betts and Bokhari tall cavity on three meshes, then reduce.
#
# usage: run_all.sh [mesh ...]          meshes: coarse medium fine (default: all)
#
# Environment:
#   FOAM_BASHRC     OpenFOAM bashrc (default /usr/lib/openfoam/openfoam2606/etc/bashrc)
#   CAV02_RUN_ROOT  where the raw cases go (default ~/ws/_runs/cfd/cav-02); not in git
#   CAV02_PYTHON    python with numpy (default python3); matplotlib is optional
#   CAV02_TIMEOUT   wall-clock limit per solver run in seconds (default 900); it covers the
#                   solver only, not meshing, mapping, reconstruction or sampling
#   CAV02_RESULTS   where run_times.csv and the tables go (default results/ next to this script)
#   CAV02_EXPT_DIR  measured profiles (default: postprocess.py's, the installed tutorial's exptData)
#
# Each mesh: copy case/ -> set cells and partition -> blockMesh -> checkMesh ->
# [mapFields from the next coarser mesh] -> decomposePar -> buoyantSimpleFoam (parallel) -> reconstructPar -> sample.
# Then postprocess.py writes the results tables and profiles.png.
#
# Existing data: each mesh is built in a staging folder $RUN_ROOT/.<mesh>.building and
# replaces $RUN_ROOT/<mesh> only after `postprocess.py --check` finds the staged run
# complete: a checkMesh cell count matching the mesh; at the last sampled time (after 0),
# a finite profile at the nx + 1 uniform face positions at every measured height; wall heat
# flow and y+ rows at that same time; the solver log ending there; and a full reduction of
# the staged case (so the earlier write used for drift is read too) returning no nan or inf. A zero exit from
# postProcess is not enough, since it can warn on a read error and still return 0.
# So a failed, timed-out or incompletely sampled run keeps the previous result. Folders
# this script made carry the file .cav02-run; the script refuses to replace a folder without it.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
FOAM_BASHRC="${FOAM_BASHRC:-/usr/lib/openfoam/openfoam2606/etc/bashrc}"
RUN_ROOT="${CAV02_RUN_ROOT:-$HOME/ws/_runs/cfd/cav-02}"
RESULTS="${CAV02_RESULTS:-$HERE/results}"
MARK=.cav02-run
PY="${CAV02_PYTHON:-python3}"
LIMIT="${CAV02_TIMEOUT:-900}"

# mesh: cells across (x, 76 mm), up (y, 2.18 m), deep (z, 0.52 m); MPI ranks.
# coarse is the tutorial mesh. By cells^(1/3) the steps refine by 1.400 (coarse to medium) and 1.444 (medium to fine).
# nz stays odd so the measured plane z = 0 passes through cell centres.
declare -A CELLS=([coarse]="35 150 15" [medium]="49 210 21" [fine]="70 300 31")
declare -A RANKS=([coarse]=8 [medium]=12 [fine]=16)
declare -A PREV=([medium]=coarse [fine]=medium)   # initial field, mapped
# Iterations. Fine starts from the medium solution, so 2000 are enough: its hot-wall
# heat flow changed 0.1 % between iterations 250 and 1000 in a trial run.
declare -A ITERS=([coarse]=3000 [medium]=3000 [fine]=2000)

meshes=("$@")
[ ${#meshes[@]} -eq 0 ] && meshes=(coarse medium fine)

# Check every target before running anything: never replace a folder this script did not make.
for m in "${meshes[@]}"; do
    [ -n "${CELLS[$m]:-}" ] || { echo "unknown mesh $m" >&2; exit 1; }
    for d in "$RUN_ROOT/$m" "$RUN_ROOT/.$m.building" "$RUN_ROOT/.$m.old"; do
        if [ -e "$d" ] && [ ! -f "$d/$MARK" ]; then
            echo "refusing to replace $d: it has no $MARK marker, so it was not made by run_all.sh" >&2
            exit 1
        fi
    done
done

# OpenFOAM's bashrc reads unset variables and returns non-zero, so relax -eu while sourcing it.
set +eu
# shellcheck disable=SC1090
. "$FOAM_BASHRC"
set -eu
command -v buoyantSimpleFoam >/dev/null || { echo "buoyantSimpleFoam not found" >&2; exit 1; }

mkdir -p "$RUN_ROOT" "$RESULTS"
TIMES="$RESULTS/run_times.csv"
[ -f "$TIMES" ] || echo "mesh,cells,ranks,iterations,mesh_s,solver_s,total_s,host_cpu,date" > "$TIMES"
expt=()
[ -n "${CAV02_EXPT_DIR:-}" ] && expt=(--expt-dir "$CAV02_EXPT_DIR")
cpu="$(lscpu | awk -F: '/Model name/{gsub(/^ +/,"",$2); print $2; exit}' | tr ',' ' ')"

for m in "${meshes[@]}"; do
    read -r nx ny nz <<<"${CELLS[$m]}"
    np="${RANKS[$m]}"
    dir="$RUN_ROOT/$m"
    build="$RUN_ROOT/.$m.building"     # staging folder; $dir is replaced only after success
    echo "== $m: $nx x $ny x $nz cells, $np ranks -> $dir"
    rm -rf "$build"                    # a marked, failed earlier attempt (checked above)
    cp -r "$HERE/case" "$build"
    touch "$build/$MARK"
    cp -r "$build/0.orig" "$build/0"
    sed -i "s/(35 150 15) simpleGrading/($nx $ny $nz) simpleGrading/" "$build/system/blockMeshDict"
    sed -i "s/^numberOfSubdomains 8;/numberOfSubdomains $np;/; s/n           (1 8 1);/n           (1 $np 1);/" \
        "$build/system/decomposeParDict"
    sed -i "s/^endTime         3000;/endTime         ${ITERS[$m]};/" "$build/system/controlDict"
    grep -q "($nx $ny $nz) simpleGrading" "$build/system/blockMeshDict"
    grep -q "^endTime         ${ITERS[$m]};" "$build/system/controlDict"

    t0=$(date +%s.%N)
    (cd "$build" && blockMesh > log.blockMesh 2>&1 && checkMesh > log.checkMesh 2>&1)
    # Start medium from coarse and fine from medium: from a uniform start the fine
    # mesh still drifts after 3000 iterations (wall heat flow -1 % per 500).
    src="${PREV[$m]:-}"
    if [ -n "$src" ] && [ -d "$RUN_ROOT/$src/postProcessing/sample" ]; then
        (cd "$build" && mapFields "../$src" -consistent -sourceTime latestTime > log.mapFields 2>&1)
        echo "   started from $src" | tee "$build/start.txt"
    else
        echo "   started from rest" | tee "$build/start.txt"
    fi
    (cd "$build" && decomposePar > log.decomposePar 2>&1)
    t1=$(date +%s.%N)
    (cd "$build" && timeout "$LIMIT" mpirun --oversubscribe -np "$np" buoyantSimpleFoam -parallel \
        > log.buoyantSimpleFoam 2>&1) \
        || { echo "solver failed or passed ${LIMIT} s: previous result kept in $dir, this attempt in $build" >&2; exit 1; }
    t2=$(date +%s.%N)
    (cd "$build" && reconstructPar > log.reconstructPar 2>&1 \
        && postProcess -func sample > log.sample 2>&1)
    t3=$(date +%s.%N)
    "$PY" "$HERE/postprocess.py" --check "$build" "${expt[@]}" \
        || { echo "staged run incomplete: previous result kept in $dir, this attempt in $build" >&2; exit 1; }

    # Success: swap the new run in, then drop the old one (both carry the marker).
    [ -e "$dir" ] && mv "$dir" "$RUN_ROOT/.$m.old"
    mv "$build" "$dir"
    rm -rf "$RUN_ROOT/.$m.old"

    iters=$(awk '/^Time = /{t=$3} END{print t}' "$dir/log.buoyantSimpleFoam")
    printf '%s,%d,%d,%s,%.1f,%.1f,%.1f,%s,%s\n' "$m" $((nx*ny*nz)) "$np" "$iters" \
        "$(echo "$t1 - $t0" | bc)" "$(echo "$t2 - $t1" | bc)" "$(echo "$t3 - $t0" | bc)" \
        "$cpu" "$(date -u +%Y-%m-%dT%H:%MZ)" >> "$TIMES"
    tail -1 "$TIMES"
done

"$PY" "$HERE/postprocess.py" --run-root "$RUN_ROOT" --out "$RESULTS" "${expt[@]}"

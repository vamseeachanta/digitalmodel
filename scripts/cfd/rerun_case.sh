#!/usr/bin/env bash
# rerun_case.sh: run one OpenFOAM case under the CFD rerun rules, keep only the
# extracted results, and delete the rest. See docs/domains/cfd/rerun-rules.md.
#
#   usage: rerun_case.sh --case <template dir> --out <results root> --np <ranks>
#                        [--name <run name>] [--end-time <N>] [--work <scratch root>]
#                        [--functions <file>] [--keep-final] [--pin <version>]
#                        [--partition <cellDecomposition file>]
#
# The template is any case directory with an Allrun (for example an OpenFOAM
# tutorial). It is copied, never edited in place. The script:
#   1. refuses to run unless the loaded OpenFOAM version equals --pin;
#   2. sets the decomposition (scotch, --np ranks; or, with --partition, method
#      manual on that stored cell-to-rank map) and the write policy (only the
#      final time is written; forces, residuals and probes every step);
#   3. adds residuals (solverInfo), yPlus and any named function objects from
#      --functions (one per line: <name>|<dictionary body in braces>);
#   4. runs the template's Allrun once, timed;
#   5. records the partition the run used (cellDecomposition, rebuilt from
#      processor*/cellProcAddressing) and decomposition-record.json (mesh and
#      partition hashes, solver build; issue #4832);
#   6. extracts forces, residuals, probes, y+, mesh size, wall times, build
#      identity and disk use into <out>/<name>/ (manifest.json, summary.json,
#      results.tar.zst), optionally final.tar.zst (mesh + final fields);
#   7. deletes the scratch case, processor directories included.
#
# Scotch is not repeatable: three fresh scotch decompositions of the 400-cell
# cavity tutorial on one host under v2606 gave two different partitions. Pass
# the first run's <out>/<name>/cellDecomposition as --partition to later runs
# on the same mesh, and compare runs with
#   python -m digitalmodel.solvers.openfoam.decomposition_record compare A B
#
# Environment: FOAM_BASHRC (default /usr/lib/openfoam/openfoam2606/etc/bashrc).
# No set -u: the OpenFOAM bashrc dereferences unset variables.
set -o pipefail

CASE_SRC=""; OUT_ROOT=""; NP=""; NAME=""; END_TIME=""; WORK_ROOT="${TMPDIR:-/tmp}/cfd-rerun"
FUNCS=""; PARTITION=""; KEEP_FINAL=0; PIN="${DM_CFD_PIN_VERSION:-v2606}"
FOAM_BASHRC="${FOAM_BASHRC:-/usr/lib/openfoam/openfoam2606/etc/bashrc}"

while [ $# -gt 0 ]; do
  case "$1" in
    --case) CASE_SRC="$2"; shift ;;
    --out) OUT_ROOT="$2"; shift ;;
    --np) NP="$2"; shift ;;
    --name) NAME="$2"; shift ;;
    --end-time) END_TIME="$2"; shift ;;
    --work) WORK_ROOT="$2"; shift ;;
    --functions) FUNCS="$2"; shift ;;
    --partition) PARTITION="$2"; shift ;;
    --keep-final) KEEP_FINAL=1 ;;
    --pin) PIN="$2"; shift ;;
    -h|--help) sed -n '2,33p' "$0"; exit 0 ;;
    *) echo "unknown argument: $1" >&2; exit 64 ;;
  esac; shift
done
die() { echo "rerun_case: $*" >&2; exit 1; }
[ -d "$CASE_SRC" ] && [ -f "$CASE_SRC/Allrun" ] || die "--case must be a directory with an Allrun"
[ -n "$OUT_ROOT" ] && [ -n "$NP" ] || die "--out and --np are required"
NAME="${NAME:-$(basename "$CASE_SRC")-$(date -u +%Y%m%dT%H%MZ)}"
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
OUT="$(mkdir -p "$OUT_ROOT" && cd "$OUT_ROOT" && pwd)/$NAME"
[ -e "$OUT" ] && die "$OUT exists; results are never overwritten"
if [ -n "$FUNCS" ]; then
  [ -f "$FUNCS" ] || die "no functions file $FUNCS"
  FUNCS="$(cd "$(dirname "$FUNCS")" && pwd)/$(basename "$FUNCS")"
fi
if [ -n "$PARTITION" ]; then
  [ -f "$PARTITION" ] || die "no partition file $PARTITION"
  PARTITION="$(cd "$(dirname "$PARTITION")" && pwd)/$(basename "$PARTITION")"
fi
DECOMP="$(cd "$HERE/../.." && pwd)/src/digitalmodel/solvers/openfoam/decomposition_record.py"
[ -f "$DECOMP" ] || die "cannot find $DECOMP"

# shellcheck disable=SC1090
. "$FOAM_BASHRC" || die "cannot source $FOAM_BASHRC"
[ "$WM_PROJECT_VERSION" = "$PIN" ] || die "OpenFOAM $WM_PROJECT_VERSION loaded, study pinned to $PIN"

mkdir -p "$WORK_ROOT" && WORK_ROOT="$(cd "$WORK_ROOT" && pwd)" || die "cannot use --work $WORK_ROOT"
WORK="$WORK_ROOT/$NAME"
[ -e "$WORK" ] && die "$WORK exists"
mkdir -p "$WORK" "$OUT" || die "cannot create $WORK or $OUT"
cp -r "$CASE_SRC/." "$WORK/" || die "cannot copy template"
cd "$WORK" || die "cannot enter $WORK"
( md5sum Allrun system/* constant/* 0.orig/* 2>/dev/null ) > "$OUT/template-md5.txt"

# Write policy: final time only; function objects carry the history.
CD=system/controlDict
[ -n "$END_TIME" ] && foamDictionary -entry endTime -set "$END_TIME" $CD > /dev/null
END_TIME="$(foamDictionary -entry endTime -value $CD)"
foamDictionary -entry writeControl -set timeStep $CD > /dev/null
foamDictionary -entry writeInterval -set "$END_TIME" $CD > /dev/null
foamDictionary -entry purgeWrite -set 0 $CD > /dev/null
foamDictionary -entry functions/residuals -set \
  "{ type solverInfo; libs (utilityFunctionObjects); fields (\".*\"); writeResidualFields no; }" $CD > /dev/null
PATCHES="$(foamDictionary -entry functions/forces/patches -value $CD 2>/dev/null || echo '(".*")')"
foamDictionary -entry functions/yPlus -set \
  "{ type yPlus; libs (fieldFunctionObjects); patches $PATCHES; writeControl writeTime; }" $CD > /dev/null
if [ -n "$FUNCS" ]; then
  while IFS='|' read -r fname fbody; do
    case "$fname" in ''|\#*) continue ;; esac
    foamDictionary -entry "functions/$fname" -set "$fbody" $CD > /dev/null || die "bad function $fname"
  done < "$FUNCS"
fi

# Decomposition: fixed rank count; scotch, or the pinned map with --partition.
DP=system/decomposeParDict
foamDictionary -entry numberOfSubdomains -set "$NP" $DP > /dev/null
if [ -n "$PARTITION" ]; then
  [ -e constant/cellDecomposition ] && die "template already holds constant/cellDecomposition"
  cp "$PARTITION" constant/cellDecomposition || die "cannot copy $PARTITION"
  foamDictionary -entry method -set manual $DP > /dev/null
  foamDictionary -entry manualCoeffs -set '{ dataFile "cellDecomposition"; }' $DP > /dev/null
else
  foamDictionary -entry method -set scotch $DP > /dev/null
fi

T0=$(date +%s)
./Allrun > log.Allrun 2>&1 < /dev/null
RC=$?
T1=$(date +%s)

# Record the partition the run solved on. A failure is reported, not fatal:
# the results are kept and the run reads as not comparable.
if [ -d processor0 ]; then
  BANNER_LOG="$(ls log.decomposePar 2>/dev/null || ls log.* 2>/dev/null | head -1)"
  if python3 -I "$DECOMP" from-processors "$WORK" > /dev/null \
     && { [ -n "$BANNER_LOG" ] && python3 -I "$DECOMP" record "$WORK" --log "$BANNER_LOG" > /dev/null \
          || python3 -I "$DECOMP" record "$WORK" --solver-version "$WM_PROJECT_VERSION" > /dev/null; }; then
    cp constant/cellDecomposition decomposition-record.json "$OUT/"
  else
    echo "rerun_case: partition not recorded; this run is not comparable" >&2
  fi
else
  echo "rerun_case: no processor0; partition not recorded" >&2
fi

PEAK_BYTES=$(du -sb "$WORK" | cut -f1)
PROC_BYTES=$(du -scb "$WORK"/processor* 2>/dev/null | tail -1 | cut -f1)
python3 -I "$HERE/rerun_extract.py" --case "$WORK" --out "$OUT" --np "$NP" --rc "$RC" \
  --wall "$((T1 - T0))" --peak-bytes "$PEAK_BYTES" --proc-bytes "${PROC_BYTES:-0}" \
  --template "$CASE_SRC" || die "extraction failed; scratch case kept at $WORK"

tar -C "$WORK" -cf - log.* postProcessing system constant/*Properties constant/g \
    constant/hRef 2>/dev/null | zstd -q -19 -o "$OUT/results.tar.zst"
if [ "$KEEP_FINAL" = 1 ]; then
  LAST="$(foamListTimes -latestTime 2>/dev/null | tail -1)"
  tar -C "$WORK" -cf - constant/polyMesh "$LAST" 2>/dev/null | zstd -q -19 -T0 -o "$OUT/final.tar.zst"
fi

# Clean-up: the scratch case goes entirely, processor directories included.
case "$WORK" in "$WORK_ROOT"/?*) rm -rf -- "$WORK" ;; *) die "refusing to delete $WORK" ;; esac
AFTER_BYTES=$(du -sb "$OUT" | cut -f1)
python3 -I "$HERE/rerun_extract.py" --finalise "$OUT" --after-bytes "$AFTER_BYTES"
echo "rerun_case: rc=$RC wall=$((T1 - T0))s peak=${PEAK_BYTES}B kept=${AFTER_BYTES}B -> $OUT"
exit "$RC"

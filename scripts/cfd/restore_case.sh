#!/usr/bin/env bash
# restore_case.sh: rebuild one archived rerun from its archive and compare it
# with its index row. See docs/domains/cfd/study-archive.md.
#
#   usage: restore_case.sh --archive <run folder> --case <template dir>
#                          --out <results root> --index <study-index.jsonl>
#                          --study <study> --machine-class <A|B|C|D>
#                          --quantity <dotted path> --spread-pct <p>
#                          --spread-source <text> [--np <ranks>] [--name <run>]
#                          [--archive-root <store>] [--same-class-ok]
#
# Steps:
#   1. verifies the archived files against the index row (study_archive verify);
#   2. copies the template and checks it against the archived template-md5.txt;
#      any listed file that differs or is missing refuses the restore;
#   3. lays the archived system/ and physical-property dictionaries over the
#      copy, so the run settings (end time, write policy, function objects,
#      decomposition) are the archived ones;
#   4. runs rerun_case.sh on it, pinned to the archived OpenFOAM version, with
#      the archived rank count unless --np is given; the mesh is rebuilt by the
#      template's Allrun from the inputs;
#   5. compares mesh cells and the named result with the row (study_archive
#      compare) and writes restore-comparison.json beside the restored results.
#
# Environment: FOAM_BASHRC as for rerun_case.sh; RERUN_CASE overrides the run
# script (tests use a stub); PYTHON (default python3).
set -o pipefail

ARCHIVE=""; CASE_SRC=""; OUT_ROOT=""; INDEX=""; STUDY=""; MCLASS=""; QUANTITY=""
SPREAD=""; SPREAD_SRC=""; NP=""; NAME=""; ARCHIVE_ROOT=""; SAME_CLASS=""
while [ $# -gt 0 ]; do
  case "$1" in
    --archive) ARCHIVE="$2"; shift ;;
    --case) CASE_SRC="$2"; shift ;;
    --out) OUT_ROOT="$2"; shift ;;
    --index) INDEX="$2"; shift ;;
    --study) STUDY="$2"; shift ;;
    --machine-class) MCLASS="$2"; shift ;;
    --quantity) QUANTITY="$2"; shift ;;
    --spread-pct) SPREAD="$2"; shift ;;
    --spread-source) SPREAD_SRC="$2"; shift ;;
    --np) NP="$2"; shift ;;
    --name) NAME="$2"; shift ;;
    --archive-root) ARCHIVE_ROOT="$2"; shift ;;
    --same-class-ok) SAME_CLASS="--same-class-ok" ;;
    -h|--help) sed -n '2,27p' "$0"; exit 0 ;;
    *) echo "unknown argument: $1" >&2; exit 64 ;;
  esac; shift
done
die() { echo "restore_case: $*" >&2; exit 1; }
for v in ARCHIVE CASE_SRC OUT_ROOT INDEX STUDY MCLASS QUANTITY SPREAD SPREAD_SRC; do
  [ -n "${!v}" ] || die "required: --archive --case --out --index --study --machine-class --quantity --spread-pct --spread-source"
done
[ -d "$ARCHIVE" ] || die "no archive folder $ARCHIVE"
[ -d "$CASE_SRC" ] && [ -f "$CASE_SRC/Allrun" ] || die "--case must be a directory with an Allrun"
command -v zstd > /dev/null || die "zstd is required to unpack results.tar.zst"
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PY="${PYTHON:-python3}"
RERUN="${RERUN_CASE:-$HERE/rerun_case.sh}"
ARCHIVE="$(cd "$ARCHIVE" && pwd)"
RUN="$(basename "$ARCHIVE")"
ARCHIVE_ROOT="${ARCHIVE_ROOT:-$(dirname "$ARCHIVE")}"
NAME="${NAME:-$RUN-restore-$(date -u +%Y%m%dT%H%MZ)}"
# Standard library only: run by path, so the host needs no digitalmodel install.
SA="$HERE/../../src/digitalmodel/solvers/openfoam/study_archive.py"
[ -f "$SA" ] || die "cannot find $SA"

# 1. Archive against the index row (only this run's row decides).
"$PY" -I "$SA" verify --index "$INDEX" --archive-root "$ARCHIVE_ROOT" --study "$STUDY" --run "$RUN" \
  || die "archive does not match its index row"
VERSION="$("$PY" -c 'import json,sys; print(json.load(open(sys.argv[1]))["openfoam"]["version"])' "$ARCHIVE/manifest.json")" \
  || die "cannot read the archived OpenFOAM version"
[ -n "$NP" ] || NP="$("$PY" -c 'import json,sys; print(json.load(open(sys.argv[1]))["decomposition"]["ranks"])' "$ARCHIVE/manifest.json")" \
  || die "cannot read the archived rank count"

# 2. Template copy, checked file by file against the archived MD5 list.
STAGE="$(mktemp -d "${TMPDIR:-/tmp}/cfd-restore.XXXXXX")" || die "cannot create a staging folder"
trap 'rm -rf -- "$STAGE"' EXIT
TEMPLATE="$STAGE/template"
mkdir -p "$TEMPLATE" "$STAGE/results"
cp -r "$CASE_SRC/." "$TEMPLATE/" || die "cannot copy template"
( cd "$TEMPLATE" && md5sum --quiet -c "$ARCHIVE/template-md5.txt" ) \
  || die "template differs from the archived template-md5.txt"
echo "template: $(grep -c . "$ARCHIVE/template-md5.txt") listed files match"

# 3. Archived run settings over the template.
zstd -dc "$ARCHIVE/results.tar.zst" | tar -x -C "$STAGE/results" || die "cannot unpack results.tar.zst"
[ -d "$STAGE/results/system" ] || die "results.tar.zst holds no system/"
cp -r "$STAGE/results/system/." "$TEMPLATE/system/" || die "cannot lay system/ over the template"
for f in "$STAGE"/results/constant/*; do
  [ -f "$f" ] && cp "$f" "$TEMPLATE/constant/"
done

# 4. Run, pinned to the archived version; the mesh is rebuilt by Allrun.
"$RERUN" --case "$TEMPLATE" --out "$OUT_ROOT" --np "$NP" --name "$NAME" --pin "$VERSION"
RC=$?
[ "$RC" = 0 ] || die "rerun_case returned $RC; no comparison made"

# 5. Compare with the index row.
"$PY" -I "$SA" compare "$OUT_ROOT/$NAME" --index "$INDEX" --study "$STUDY" --run "$RUN" \
  --machine-class "$MCLASS" --quantity "$QUANTITY" --spread-pct "$SPREAD" \
  --spread-source "$SPREAD_SRC" $SAME_CLASS

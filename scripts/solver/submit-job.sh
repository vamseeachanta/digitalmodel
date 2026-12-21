#!/usr/bin/env bash
set -eu
if (( $# < 3 )); then
    echo 'usage: submit-job.sh ID SOLVER INPUT [ATTACHMENT ...]' >&2
    exit 2
fi
exec "${SOLVER_PYTHON:-python3}" "$(dirname "$0")/validate_manifest.py" --submit "$1" "$2" --files "${@:3}"

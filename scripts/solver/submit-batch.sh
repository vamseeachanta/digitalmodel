#!/usr/bin/env bash
set -eu
if (( $# < 2 )); then
    echo 'usage: submit-batch.sh SOLVER INPUT ...  (uses each input stem as job ID)' >&2
    exit 2
fi
solver=$1
shift
for file in "$@"; do
    name=${file##*/}
    "$(dirname "$0")/submit-job.sh" "${name%.*}" "$solver" "$file"
done

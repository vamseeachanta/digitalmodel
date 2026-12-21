#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")/../.."
exec "${SOLVER_PYTHON:-python3}" -m scripts.solver.poll ingest "$@"

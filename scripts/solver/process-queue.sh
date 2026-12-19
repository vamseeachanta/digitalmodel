#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")/../.."
exec "${SOLVER_PYTHON:-python}" -m scripts.solver.poll process "$@"

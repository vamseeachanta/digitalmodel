#!/usr/bin/env bash
# Run the solver-enabled collection separately from the ordinary specialized gate.
# The slope searches are independent and take nearly all of the time, so they are
# spread over the runner's cores; worksteal keeps two long ones off one worker.
PYTHONPATH=src exec uv run --no-sources --with-editable '.[test]' \
  --with 'xslope==1.0.3' --with 'gmsh>=4.15' \
  python -m pytest tests/geotechnical -q -rA -p no:cacheprovider \
  -n auto --dist worksteal "$@"

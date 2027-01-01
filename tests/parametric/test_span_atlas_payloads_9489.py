# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The free span and span rectification default grids hold current values (#9489).

The atlas refresh for the scour-diameter note gave new atlas ids but, by
design, no new values: each default grid.parquet is the previous default's file
byte for byte. This test reads every stored cell, recomputes it with the
response the refresh uses and checks the bytes the provenance record binds.
"""
import hashlib
import json
from pathlib import Path

import pandas as pd
import pytest

from digitalmodel.parametric.generate import RESPONSE_FUNCS

ROOT = Path(__file__).resolve().parents[2]
ATLASES = ROOT / "atlases"

# (basename, default id, previous default id, rows, response column)
CASES = [
    ("free_span", "9722f9226b0a", "ea5847b4e1f4", 700, "span_utilisation"),
    ("span_rectification", "48513a6b8944", "4fe598404439", 25, "governing_utilisation"),
]


def provenance_artifacts():
    record = json.loads((ATLASES / "historical-provenance.json").read_text(encoding="utf-8"))
    artifacts = {}
    for entry in record["atlases"]:
        artifacts.update(entry["artifacts"])
    return artifacts


@pytest.mark.parametrize("basename,atlas_id,previous,rows,response", CASES)
def test_default_grid_bytes_are_bound_and_unchanged(basename, atlas_id, previous, rows, response):
    assert (ATLASES / basename / "default.txt").read_text(encoding="utf-8").strip() == atlas_id
    grid = ATLASES / basename / atlas_id / "grid.parquet"
    digest = hashlib.sha256(grid.read_bytes()).hexdigest()
    assert provenance_artifacts()[f"atlases/{basename}/{atlas_id}/grid.parquet"] == digest
    old = ATLASES / basename / previous / "grid.parquet"
    assert hashlib.sha256(old.read_bytes()).hexdigest() == digest


@pytest.mark.parametrize("basename,atlas_id,previous,rows,response", CASES)
def test_every_default_grid_cell_matches_the_response(basename, atlas_id, previous, rows, response):
    frame = pd.read_parquet(ATLASES / basename / atlas_id / "grid.parquet")
    assert len(frame) == rows
    axes = [column for column in frame.columns if column != response]
    function = RESPONSE_FUNCS[basename]
    for row in frame.to_dict("records"):
        point = {axis: row[axis] for axis in axes}
        assert row[response] == pytest.approx(function(point), rel=1e-12, abs=0.0), point

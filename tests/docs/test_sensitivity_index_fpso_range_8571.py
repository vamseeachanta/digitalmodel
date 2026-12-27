"""The production vessel mooring row of the sensitivity index matches the current atlas (#8571).

The row used to quote 5.16-8.56 MN, the extrema of an atlas built before the
surge current force moved to a length x draft reference area (#6099). The
current default atlas spans 6.75-11.75 MN.
"""

from __future__ import annotations

import math
import re
from pathlib import Path

import pandas as pd
import pytest

REPO = Path(__file__).resolve().parents[2]
DOC = REPO / "docs" / "domains" / "sensitivity-index.md"
ATLAS = REPO / "atlases" / "fpso_mooring_full"
ROW = "| Production vessel mooring |"


def _grid() -> pd.DataFrame:
    atlas_id = (ATLAS / "default.txt").read_text(encoding="utf-8").strip()
    return pd.read_parquet(ATLAS / atlas_id / "grid.parquet")


def _published_range_mn() -> tuple[float, float]:
    rows = [line for line in DOC.read_text(encoding="utf-8").splitlines() if line.startswith(ROW)]
    assert len(rows) == 1, rows
    match = re.search(r"spans (\d+\.\d+)\u2013(\d+\.\d+) MN", rows[0])
    assert match, rows[0]
    return float(match.group(1)), float(match.group(2))


def test_published_range_is_rounded_extrema_of_default_atlas():
    tension = _grid()["max_line_tension_N"]
    assert len(tension) == 36 and tension.notna().all()
    low, high = _published_range_mn()
    assert math.isclose(low, round(tension.min() / 1e6, 2), rel_tol=1e-9), low
    assert math.isclose(high, round(tension.max() / 1e6, 2), rel_tol=1e-9), high


@pytest.mark.parametrize("pick", ["idxmin", "idxmax"])
def test_atlas_extremum_matches_live_workflow(pick):
    from digitalmodel.parametric.generate import _fpso_max_line_tension_N

    grid = _grid()
    node = grid.loc[getattr(grid["max_line_tension_N"], pick)()]
    point = {k: float(node[k]) for k in ("Hs", "Tp", "water_depth_m")}
    live = _fpso_max_line_tension_N(point)
    assert math.isclose(live, float(node["max_line_tension_N"]), rel_tol=1e-9), (point, live)

"""The committed weather-window atlas grid equals a fresh run of its generator.

Closing round for #8860: the grid parquet is a binary payload, so this test
reads it and checks every one of its 25 cells against
``_weather_window_operability_pct`` (the response the refresh writes), and
checks that the grid axes are the manifest's axes in row-major order.
"""

from __future__ import annotations

import math
from pathlib import Path

import pandas as pd
import pytest
import yaml

from digitalmodel.parametric.generate import _weather_window_operability_pct

ATLAS = Path(__file__).resolve().parents[2] / "atlases" / "weather_window" / "c6fe450a9411"


@pytest.fixture(scope="module")
def grid():
    return pd.read_parquet(ATLAS / "grid.parquet")


def test_grid_axes_are_the_manifest_axes(grid):
    manifest = yaml.safe_load((ATLAS / "manifest.yaml").read_text(encoding="utf-8"))
    hs, hours = (axis["grid"] for axis in manifest["axes"])
    assert list(grid.columns) == ["hs_limit_m", "required_window_hours", "operability_pct"]
    assert len(grid) == len(hs) * len(hours) == 25
    assert list(grid["hs_limit_m"]) == [h for h in hs for _ in hours]
    assert list(grid["required_window_hours"]) == [d for _ in hs for d in hours]


def test_every_grid_cell_equals_the_generator(grid):
    for row in grid.itertuples(index=False):
        point = {"hs_limit_m": row.hs_limit_m, "required_window_hours": row.required_window_hours}
        assert row.operability_pct == pytest.approx(
            _weather_window_operability_pct(point), rel=1e-12, abs=0), point


def test_grid_corners_are_pinned(grid):
    cell = grid.set_index(["hs_limit_m", "required_window_hours"])["operability_pct"]
    assert cell[(2.0, 12.0)] == pytest.approx(19.804693, abs=1e-6)
    assert cell[(2.0, 72.0)] == pytest.approx(3.193729, abs=1e-6)
    assert cell[(4.0, 12.0)] == pytest.approx(85.308068, abs=1e-6)
    assert cell[(4.0, 72.0)] == pytest.approx(59.180814, abs=1e-6)
    # operability = workability * exp(-D / mean window): within one Hs row the
    # ratio of two durations gives the mean window, which must be the same.
    row = cell.loc[4.0]
    mean_a = (72 - 12) / math.log(row[12.0] / row[72.0])
    mean_b = (48 - 24) / math.log(row[24.0] / row[48.0])
    assert mean_a == pytest.approx(mean_b, rel=1e-9)

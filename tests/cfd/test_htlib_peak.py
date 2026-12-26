"""htlib.profile_peak: the peak fit uses its own maximum, bracketed by samples or a no-slip wall (#5958)."""

from __future__ import annotations

import importlib
import sys
import warnings
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
ht = importlib.import_module("htlib")

CELLS = [0.125, 0.375, 0.625, 0.875]  # four cell centres across a unit cavity
WALLS = (0.0, 1.0)
# Largest sample at the first cell. Clipping the index inward fits cells 1-3:
# CONCAVE gave a vertex at x = -2.25 (outside the cavity), CONVEX gave 1.0 for a 3.0 peak.
CONCAVE = [3.0, 2.0, 0.9, 0.2]
CONVEX = [3.0, 1.0, 0.5, 0.2]


def mirror(val):
    """The same profile seen from the other wall."""
    return [1.0 - x for x in reversed(CELLS)], list(reversed(val))


def test_interior_peak_is_the_parabola_vertex():
    x = np.linspace(0.05, 0.95, 10)
    p = ht.profile_peak(x, 2.0 - 5.0 * (x - 0.43) ** 2, walls=WALLS)
    assert p[0] == pytest.approx(0.43)
    assert p[1] == pytest.approx(2.0)
    assert p.fitted


@pytest.mark.parametrize("val", [CONCAVE, CONVEX], ids=["concave", "convex"])
@pytest.mark.parametrize("wall", ["low", "high"])
def test_peak_next_to_a_wall_is_bracketed_by_the_wall(val, wall):
    pos = CELLS
    if wall == "high":
        pos, val = mirror(val)
    p = ht.profile_peak(pos, val, walls=WALLS)
    near = (0.0, 0.375) if wall == "low" else (0.625, 1.0)
    assert near[0] <= p[0] <= near[1], "the vertex lies between the wall and the second cell"
    assert p[1] >= 3.0, "the fitted peak is not below the largest sample"
    assert p.fitted


@pytest.mark.parametrize("wall", ["low", "high"])
def test_end_peak_without_a_wall_keeps_the_sampled_maximum(wall):
    pos, val = (CELLS, CONVEX) if wall == "low" else mirror(CONVEX)
    p = ht.profile_peak(pos, val)
    assert (p[0], p[1]) == (pos[0] if wall == "low" else pos[-1], 3.0)
    assert not p.fitted


def test_negative_profile_at_a_wall_is_not_bracketed():
    p = ht.profile_peak(CELLS, [-0.1, -0.5, -0.9, -1.0], walls=WALLS)
    assert (p[0], p[1], p.fitted) == (0.125, -0.1, False)


def test_still_fluid_has_no_vertex():
    p = ht.profile_peak(CELLS, [0.0, 0.0, 0.0, 0.0], walls=WALLS)
    assert (p[0], p[1], p.fitted) == (0.125, 0.0, False)


@pytest.mark.parametrize("dtype", [float, np.int32])
@pytest.mark.parametrize("wall", ["low", "high"])
def test_zero_end_sample_at_a_wall_is_not_bracketed(wall, dtype):
    # A zero end sample ties the zero wall. The old fit through (0, 0), (1/8, 0), (3/8, -1) was
    # -(32/3) x (x - 1/8), vertex (1/16, 1/24): a positive peak in a profile that is never positive.
    val = [0, -1, -2, -3] if wall == "low" else [-3, -2, -1, 0]
    p = ht.profile_peak(CELLS, np.array(val, dtype=dtype), walls=WALLS)
    assert (p[0], p[1], p.fitted) == ((0.125 if wall == "low" else 0.875), 0.0, False)


def test_fit_close_to_a_wall_is_made_in_local_coordinates():
    # With t = (x - 0.99999999) / 1e-8 the points are (-1, 2), (0, 3) and the wall (1, 0):
    # 3 - t - 2 t^2 peaks at t = -1/4, so x = 0.9999999875 and the value is 3.125.
    # A fit in absolute x warned RankWarning and put the vertex at x = 4e-9 with value 5e7.
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        p = ht.profile_peak([0.99999998, 0.99999999], [2.0, 3.0], walls=WALLS)
    assert 0.99999998 <= p[0] <= 1.0
    assert p[0] == pytest.approx(0.9999999875, abs=1e-14)
    assert p[1] == pytest.approx(3.125, rel=1e-6)
    assert p.fitted


def test_sign_finds_a_minimum_next_to_the_far_wall():
    pos, val = mirror(CONCAVE)
    p = ht.profile_peak(pos, [-v for v in val], sign=-1.0, walls=WALLS)
    assert 0.625 <= p[0] <= 1.0 and p[1] >= 3.0 and p.fitted


def test_numpy_integer_inputs():
    p = ht.profile_peak(np.array([1, 2, 3, 4], dtype=np.int32), np.array([0, 3, 4, 1], dtype=np.int32))
    # Parabola through (2, 3), (3, 4), (4, 1): vertex at x = 2.75, value 4.125.
    assert (p[0], p[1]) == (pytest.approx(2.75), pytest.approx(4.125))
    assert p.fitted and isinstance(p[0], float) and isinstance(p[1], float)


@pytest.mark.parametrize("pos, val, walls", [
    (CELLS, [3.0, np.nan, 0.9, 0.2], WALLS),      # one missing value
    (CELLS, [np.nan] * 4, WALLS),                 # a fully missing column
    ([0.125, np.nan, 0.625, 0.875], CONVEX, WALLS),
    (CELLS, [3.0, 1.0, np.inf, 0.2], WALLS),
    ([], [], (None, None)),
    (CELLS, CONVEX[:3], WALLS),                   # length mismatch
    (list(reversed(CELLS)), CONVEX, (None, None)),  # positions not increasing
    (CELLS, CONVEX, (0.2, 1.0)),                  # wall inside the samples
    (CELLS, CONVEX, (0.0, 0.875)),
    # A float cast reads NaT as -9.2e18 and complex(3, nan) as 3.0, so these got past the NaN check.
    (np.array(["NaT", 1, 2, 3], dtype="timedelta64[s]"), [1, 3, 2, 1], (None, None)),
    (np.array(["NaT", "2026-01-02", "2026-01-03"], dtype="datetime64[D]"), [1, 3, 2], (None, None)),
    (CELLS, np.array([1, "NaT", 2, 1], dtype="timedelta64[s]"), (None, None)),
    ([0, 1, 2], np.array([1, complex(3, np.nan), 1]), (None, None)),
    ([0, 1, 2], [True, False, True], (None, None)),          # bool is not a number here
    ([0, 1, 2], [1.0, None, 1.0], (None, None)),             # None in a list (object array)
])
def test_bad_profiles_are_rejected(pos, val, walls):
    with pytest.raises(ValueError):
        ht.profile_peak(pos, val, walls=walls)


@pytest.mark.parametrize("k", [1.0, 1e-180, np.float32(1.0), 1e160])
def test_fitted_height_survives_tiny_and_large_scales(k):
    # Points (0, 0), (1, k), (2, -8k): with t = x - 1 the parabola is k(1 - 4t - 5t^2),
    # vertex t = -0.4 (x = 0.6), height k(1 + 0.8) = 1.8k. b^2 underflows at k = 1e-180 (1.6e-359) and overflows at 1e160 (1.6e321).
    k = float(k)
    p = ht.profile_peak([0, 1, 2], [0, k, -8 * k])
    assert p.fitted
    assert p.position == pytest.approx(0.6, rel=1e-12)
    assert p.value / k == pytest.approx(1.8, rel=1e-12)

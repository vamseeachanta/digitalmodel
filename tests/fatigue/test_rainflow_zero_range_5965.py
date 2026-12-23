"""A history with no stress range counts no cycle and no damage (#5965).

Comparator class ``hand``: a constant or one-point history has no reversal
(ASTM E1049-85, Sec. 5.4.4), so no range is counted and the Miner sum is 0.
fatpack 0.8.3 (exact reversals, residue as half cycles) also counts no cycle.

Before the fix, ``rainflow_count`` returned one half cycle of range 0.0, and
``stress_histogram`` moved that zero range into a positive bin (centre 0.025
for the default bins, 2.5 for edges [0, 5, 10]), so ``fatigue_life`` reported
damage 1.2096787390787527e-24 for 100 samples of 50.0 MPa, class D in air.
"""
from __future__ import annotations

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue.rainflow import (
    fatigue_life,
    rainflow_count,
    stress_histogram,
)

FLAT_HISTORIES = {
    "one_point": np.array([3.0]),
    "constant_10": np.full(10, 5.0),
    "constant_100": np.full(100, 50.0),
    "two_equal": np.array([2.0, 2.0]),
    "int32_constant": np.full(8, 7, dtype=np.int32),
    "series_constant": pd.Series([4.0] * 6),
}


@pytest.mark.parametrize("name", sorted(FLAT_HISTORIES))
def test_flat_history_counts_no_cycle(name):
    result = rainflow_count(FLAT_HISTORIES[name])
    assert result.empty
    assert list(result.columns) == ["stress_range", "mean_stress", "cycles"]


@pytest.mark.parametrize("name", sorted(FLAT_HISTORIES))
def test_flat_history_has_zero_damage(name):
    r = fatigue_life(FLAT_HISTORIES[name], "D")
    assert r["damage"] == 0.0
    assert r["histogram"].empty
    assert r["years_to_failure"] == float("inf")
    assert r["pass_fail"] == "PASS"


@pytest.mark.parametrize("edges", [None, [0.0, 5.0, 10.0]])
def test_zero_range_row_is_not_moved_into_a_positive_bin(edges):
    cycles = pd.DataFrame({"stress_range": [0.0, 10.0], "cycles": [0.5, 1.0]})
    hist = stress_histogram(cycles, bin_edges=edges)
    assert hist["cycles"].sum() == 1.0
    assert hist["stress_range"].min() > 5.0


@pytest.mark.parametrize("dtype", [np.float64, np.int32, np.int64])
def test_all_zero_ranges_give_an_empty_histogram(dtype):
    cycles = pd.DataFrame(
        {"stress_range": np.zeros(3, dtype=dtype), "cycles": [0.5, 1.0, 0.5]}
    )
    for edges in (None, [0.0, 1.0]):
        hist = stress_histogram(cycles, bin_edges=edges)
        assert hist.empty
        assert list(hist.columns) == ["stress_range", "cycles"]


def test_moving_history_counts_are_unchanged():
    # ASTM E1049-85 Sec. 5.4.4 Fig. 6: 3 x 0.5 + 1 x 1.0 + 3 x 0.5 = 4.0 cycles.
    fig6 = np.array([-2.0, 1.0, -3.0, 5.0, -1.0, 3.0, -4.0, 4.0, -2.0])
    result = rainflow_count(fig6)
    assert result["cycles"].sum() == 4.0
    assert (result["stress_range"] > 0.0).all()


def test_plateau_history_keeps_its_cycles():
    # Plateaus are not reversals: range 5 x 1.0 (two half cycles), 8 x 0.5.
    result = rainflow_count(np.array([0, 5, 5, 5, -3, -3, 2, 2], dtype=np.int32))
    got = sorted(zip(result["stress_range"], result["cycles"]))
    assert got == [(5.0, 0.5), (5.0, 0.5), (8.0, 0.5)]


def test_nan_in_flat_history_is_still_refused():
    with pytest.raises(ValueError, match="NaN"):
        rainflow_count(np.array([5.0, np.nan, 5.0]))


def test_missing_stress_range_column_is_named():
    with pytest.raises(ValueError, match="stress_range"):
        stress_histogram(pd.DataFrame({"cycles": [0.5]}))

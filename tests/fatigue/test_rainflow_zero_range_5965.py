"""A history with no stress range counts no cycle and no damage (#5965).

Comparator class ``hand``: a constant or one-point history has no reversal
(ASTM E1049-85, Sec. 5.4.4), so no range is counted and the Miner sum is 0.
The local fatpack wrapper also returns no cycle, but only because it stops
before calling ``fatpack.find_rainflow_cycles`` when fewer than two reversals
remain, so fatpack does not check this result independently (see
``test_fatpack_wrapper_does_not_count_a_flat_history``).

The callers that sum damage from a rainflow count give 0 for a flat history:
``assess_fatigue`` (and so ``assess_jumper_fatigue``) and the mooring workflow.
Those two assessment APIs still refuse a history of fewer than two samples
(``HistoryCase.stress_history_mpa`` has ``min_length=2``; the connector
refuses fewer than two radii), so a one-point history reaches only
``rainflow_count``, ``stress_histogram``, ``fatigue_life`` and the mooring
workflow. The mooring workflow refuses a bin count below 1.

Before the fix, ``rainflow_count`` returned one half cycle of range 0.0, and
``stress_histogram`` moved that zero range into a positive bin (centre 0.025
for the default bins, 2.5 for edges [0, 5, 10]), so ``fatigue_life`` reported
damage 1.2096787390787527e-24 for 100 samples of 50.0 MPa, class D in air.
"""
from __future__ import annotations

import sys
from unittest.mock import MagicMock, patch

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue.assessment import AssessmentInput, assess_fatigue
from digitalmodel.fatigue.counting_contract import CROSS_CHECK_PATHS
from digitalmodel.fatigue.rainflow import (
    fatigue_life,
    rainflow_count,
    stress_histogram,
)
from digitalmodel.mooring_fatigue.workflow import router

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


def _assess(*histories):
    return assess_fatigue(AssessmentInput(
        block_years=1.0, design_years=25.0, design_fatigue_factor=3.0,
        sn_curve_name="D", environment="air",
        load_cases=[{"name": f"c{i}", "kind": "history", "stress_history_mpa": h}
                    for i, h in enumerate(histories)],
    ))


def test_assessment_of_a_flat_history_has_zero_damage():
    # Before the fix miner_damage refused the empty count ("non-empty bins").
    r = _assess([10.0, 10.0, 10.0])
    assert r.block_damage == 0.0
    assert r.life_years is None
    assert r.utilisation == 0.0
    assert r.passed
    assert r.cases[0].cycles == []


def test_assessment_still_refuses_a_one_point_history():
    # Input contract kept (second reader, round 3): two samples minimum.
    with pytest.raises(ValueError, match="at least 2"):
        _assess([3.0])


def test_assessment_mixes_flat_and_moving_histories():
    # The flat case adds 0; the moving case is the same as when assessed alone.
    alone = _assess([0.0, 100.0, 0.0])
    mixed = _assess([7.0, 7.0], [0.0, 100.0, 0.0])
    assert alone.block_damage > 0.0
    assert mixed.block_damage == alone.block_damage
    assert mixed.cases[0].block_damage == 0.0
    assert mixed.governing_load_case == "c1"


_MOORING_BASE = {"design_life_years": 25.0, "dff": 10.0,
                 "sn_curve": {"curve": "DNVGL-OS-E301:studless_chain"}}


@pytest.mark.parametrize("line", [
    {"material": "CHAIN", "stress_history_MPa": [50.0, 50.0, 50.0], "n_repeats": 1000},
    {"material": "CHAIN", "area_mm2": 1000.0, "n_repeats": 1000,
     "tension_history_kN": np.full(4, 300, dtype=np.int32).tolist()},
])
def test_mooring_flat_history_has_zero_damage(tmp_path, line):
    # Before the fix the empty count raised "at least one cycle bin".
    cfg = {**_MOORING_BASE, "output_dir": str(tmp_path / "r"), "lines": [line]}
    out = router({"mooring_fatigue": cfg})["mooring_fatigue"]
    assert out["governing_damage"] == 0.0


def test_mooring_flat_history_nan_is_still_refused(tmp_path):
    line = {"material": "CHAIN", "stress_history_MPa": [5.0, np.nan, 5.0], "n_repeats": 10}
    cfg = {**_MOORING_BASE, "output_dir": str(tmp_path / "r"), "lines": [line]}
    with pytest.raises(ValueError, match="history samples"):
        router({"mooring_fatigue": cfg})


@pytest.mark.parametrize("history", [[3.0], [50.0] * 100])
def test_fatpack_wrapper_does_not_count_a_flat_history(history):
    # The wrapper stops before fatpack's counter, so fatpack is not an
    # independent check of the flat-history result (second reader, round 2).
    fake = MagicMock()
    with patch.dict(sys.modules, {"fatpack": fake}):
        result = CROSS_CHECK_PATHS["fatpack_core"].count(history)
    assert result.counts.size == 0
    fake.find_rainflow_cycles.assert_not_called()


def _mooring_moving(tmp_path, bins):
    line = {"material": "CHAIN", "stress_history_MPa": [0.0, 100.0, 0.0],
            "n_repeats": 100_000, "n_bins": bins}
    cfg = {**_MOORING_BASE, "output_dir": str(tmp_path / "r"), "lines": [line]}
    return router({"mooring_fatigue": cfg})["mooring_fatigue"]


def test_mooring_moving_history_fails_with_default_bins(tmp_path):
    # Two half cycles of 100 MPa per repeat; 20 bins centre the range at
    # 100.025 MPa: 1e5 * 100.025**3 / 6e10 = 1.667917 (second reader, round 3).
    out = _mooring_moving(tmp_path, 20)
    assert out["governing_damage"] == pytest.approx(1e5 * 100.025**3 / 6e10, rel=1e-9)
    assert out["screening_status"] != "pass"


@pytest.mark.parametrize("bins", [0, -1, np.int32(0), np.nan, 2.5, True, "x", None])
def test_mooring_moving_history_refuses_a_nonpositive_bin_count(tmp_path, bins):
    # Before the fix n_bins=0 gave zero bins, the zero row, damage 0 and a pass.
    with pytest.raises(ValueError, match="n_bins"):
        _mooring_moving(tmp_path, bins)


@pytest.mark.parametrize("bins", [np.int32(20), 20.0])
def test_mooring_accepts_whole_bin_counts(tmp_path, bins):
    out = _mooring_moving(tmp_path, bins)
    assert out["governing_damage"] == pytest.approx(1e5 * 100.025**3 / 6e10, rel=1e-9)


def test_mooring_empty_history_is_refused(tmp_path):
    line = {"material": "CHAIN", "stress_history_MPa": [], "n_repeats": 10}
    cfg = {**_MOORING_BASE, "output_dir": str(tmp_path / "r"), "lines": [line]}
    with pytest.raises(ValueError):
        router({"mooring_fatigue": cfg})

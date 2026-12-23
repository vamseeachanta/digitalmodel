"""Mooring pretension balance: hand-checked cases for the scipy path (#5871)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.pretension_balance import balance_pretension

# Two opposed lines on the x axis. Lines 1 and 2 pull toward +x and -x.
# A +20 kN surge load needs T1 - T2 = -20 kN; the nearest point to the
# 100 kN target is T1 = 90 kN, T2 = 110 kN (hand calculation).
OPPOSED = {"x": [50.0, -50.0], "y": [0.0, 0.0], "heading_deg": [0.0, 180.0]}

# Four corner lines pointing outward on the diagonals; with no load the
# symmetric layout balances with every line at the target.
CORNERS = {
    "x": [60.0, 60.0, -60.0, -60.0],
    "y": [15.0, -15.0, 15.0, -15.0],
    "heading_deg": [45.0, -45.0, 135.0, -135.0],
}


def test_opposed_lines_hand_value():
    out = balance_pretension(OPPOSED, target=100.0, t_min=10.0, t_max=200.0, load=(20.0, 0.0, 0.0))
    assert out["feasible"]
    assert out["tension"] == pytest.approx([90.0, 110.0], abs=1e-6)
    assert out["residual"] == pytest.approx(0.0, abs=1e-6)


def test_upper_bound_active_hand_value():
    # T2 <= 105 kN with T1 - T2 = -20 kN gives T1 = 85 kN, T2 = 105 kN.
    out = balance_pretension(OPPOSED, target=100.0, t_min=10.0, t_max=105.0, load=(20.0, 0.0, 0.0))
    assert out["tension"] == pytest.approx([85.0, 105.0], abs=1e-5)


def test_symmetric_corners_stay_at_target():
    out = balance_pretension(CORNERS, target=250.0, t_min=50.0, t_max=500.0)
    assert out["tension"] == pytest.approx([250.0] * 4, abs=1e-6)
    assert out["solver"] == "scipy"


def test_infeasible_load_is_reported():
    out = balance_pretension(OPPOSED, target=100.0, t_min=10.0, t_max=15.0, load=(20.0, 0.0, 0.0))
    assert out["feasible"] is False
    assert out["residual"] > 1.0


def test_numpy_integer_inputs():
    lines = {k: np.asarray(v, dtype=np.int32) for k, v in OPPOSED.items()}
    out = balance_pretension(
        lines, target=np.int32(100), t_min=np.int64(10), t_max=np.int32(200), load=(np.int32(20), 0, 0)
    )
    assert out["tension"] == pytest.approx([90.0, 110.0], abs=1e-6)


def test_nan_input_rejected():
    lines = dict(OPPOSED, x=[50.0, math.nan])
    with pytest.raises(ValueError, match=r"x\[1\]"):
        balance_pretension(lines, target=100.0, t_min=10.0, t_max=200.0)
    with pytest.raises(ValueError, match="target"):
        balance_pretension(OPPOSED, target=math.nan, t_min=10.0, t_max=200.0)


def test_missing_column_rejected():
    lines = {"x": [1.0, 2.0], "y": [0.0, 0.0]}
    with pytest.raises(ValueError, match="heading_deg"):
        balance_pretension(lines, target=100.0, t_min=10.0, t_max=200.0)


def test_bad_bounds_and_solver_rejected():
    with pytest.raises(ValueError, match="t_max"):
        balance_pretension(OPPOSED, target=100.0, t_min=50.0, t_max=40.0)
    with pytest.raises(ValueError, match="solver"):
        balance_pretension(OPPOSED, target=100.0, t_min=10.0, t_max=200.0, solver="excel")


def test_gekko_matches_scipy():
    pytest.importorskip("gekko")
    ref = balance_pretension(OPPOSED, target=100.0, t_min=10.0, t_max=105.0, load=(20.0, 0.0, 0.0))
    out = balance_pretension(
        OPPOSED, target=100.0, t_min=10.0, t_max=105.0, load=(20.0, 0.0, 0.0), solver="gekko"
    )
    assert out["tension"] == pytest.approx(ref["tension"], abs=1e-3)

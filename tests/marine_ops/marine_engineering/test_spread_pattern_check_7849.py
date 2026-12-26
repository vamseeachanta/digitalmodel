"""F1 of the marine_engineering module report (#7849): pattern balance and anchor checks.

A one-sided spread (all four lines within 30 degrees) does not balance its
pretensions at zero offset, and under load the platform passes its own anchors.
Revision A returned that result with no warning. Invented inputs.
"""

import math

import pytest

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen

DEPTH, LENGTH, W, R, PRE = 200.0, 1000.0, 1500.0, 30.0, 1.0e6
RISE = DEPTH - 10.0


def _spread(azimuths, load=4.0e5):
    lines = [{"name": f"L{i + 1}",
              "fairlead": [R * math.cos(math.radians(az)), R * math.sin(math.radians(az)), -10.0],
              "segments": [{"name": "chain", "length": LENGTH, "weight_per_length": W, "ea": 1e15,
                            "mbl": 8.0e6}],
              "pretension": PRE} for i, az in enumerate(azimuths)]
    return {"water_depth": DEPTH, "lines": lines, "load": {"magnitude": load, "heading_deg": 0.0}}


def test_balanced_spread_reports_no_pattern_warning():
    out = screen(_spread((0.0, 90.0, 180.0, 270.0)))
    check = out["pattern_check"]
    assert check["zero_load_residual_N"] == pytest.approx(0.0, abs=1e-3)
    assert check["balanced"] is True
    assert out["intact"]["lines_past_anchor"] == []
    assert all(case["lines_past_anchor"] == [] for case in out["line_removed"])
    assert out["warnings"] == []


def test_one_sided_spread_is_flagged_not_returned_silently():
    out = screen(_spread((0.0, 10.0, 20.0, 30.0)))
    check = out["pattern_check"]
    # Hand: H0 = PRE - w h = 715 000 N on each line; the zero-offset resultant is
    # H0 * |sum of unit vectors at 0, 10, 20 and 30 degrees|.
    h0 = PRE - W * RISE
    sx = sum(math.cos(math.radians(a)) for a in (0.0, 10.0, 20.0, 30.0))
    sy = sum(math.sin(math.radians(a)) for a in (0.0, 10.0, 20.0, 30.0))
    assert check["zero_load_residual_N"] == pytest.approx(h0 * math.hypot(sx, sy), rel=1e-6)
    assert check["balanced"] is False
    assert out["intact"]["lines_past_anchor"] == ["L1", "L2", "L3", "L4"]
    assert any("does not balance" in w for w in out["warnings"])
    assert any("intact: platform has passed the anchor of L1, L2, L3, L4" in w for w in out["warnings"])

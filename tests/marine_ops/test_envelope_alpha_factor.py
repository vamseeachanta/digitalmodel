# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Wave alpha factor selection, DNV-OS-H101 (October 2011) Sec.4 B700 (#2769).

Expected values are read from the public October 2011 PDF, Tables 4-1 to 4-3,
and the worked example in Note 2 of B705; interpolated values are by hand.
"""

import datetime
from decimal import Decimal

import numpy as np
import pytest


def _alpha(*args, **kwargs):
    from digitalmodel.marine_ops.alpha_factor import wave_alpha_factor

    return wave_alpha_factor(*args, **kwargs)["value"]


def test_note_2_worked_example():
    """B705 Note 2: T_POP 36 h, Hs 4 m gives 0.79, 0.76 and 0.73 by 12 h block."""
    assert _alpha(12, 4.0) == pytest.approx(0.79, rel=0, abs=1e-12)
    assert _alpha(24, 4.0) == pytest.approx(0.76, rel=0, abs=1e-12)
    assert _alpha(36, 4.0) == pytest.approx(0.73, rel=0, abs=1e-12)


@pytest.mark.parametrize("level, period, hs, expected", [
    ("C", 12, 1.0, 0.65), ("C", 72, 6.0, 0.72), ("C", 48, 2.0, 0.68),
    ("B", 12, 1.0, 0.68), ("B", 36, 4.0, 0.77), ("B", 72, 6.0, 0.76),
    ("A", 12, 6.0, 0.88), ("A", 48, 2.0, 0.75), ("A", 72, 1.0, 0.61),
])
def test_table_corners(level, period, hs, expected):
    assert _alpha(period, hs, level) == pytest.approx(expected, rel=0, abs=1e-12)


@pytest.mark.parametrize("period, hs, expected", [
    (12, 3.0, 0.775),   # (0.76 + 0.79) / 2
    (12, 1.5, 0.705),   # (0.65 + 0.76) / 2
    (72, 5.0, 0.70),    # (0.68 + 0.72) / 2
    (12, 10.0, 0.80),   # Hs >= 6 m column
    (12.5, 2.0, 0.73),  # steps to the 24 h row; no row interpolation
    (0.5, 2.0, 0.76),   # any T_POP up to 12 h uses the 12 h row
])
def test_interpolation_and_row_steps_by_hand(period, hs, expected):
    assert _alpha(period, hs) == pytest.approx(expected, rel=0, abs=1e-12)


def test_rounding_to_48_hours_does_not_shorten_the_selection_period():
    """Table 4-1 at 2 m uses the 72 h row for any period above 48 h."""
    from digitalmodel.marine_ops.alpha_factor import wave_alpha_factor

    record = wave_alpha_factor(Decimal("48.000000000000001"), 2)
    assert record["value"] == pytest.approx(0.63, rel=0, abs=1e-12)
    assert 48 < record["dependencies"]["planned_operation_period_h"] <= 72


def test_tables_order_by_forecast_level_period_and_hs():
    """A >= B >= C; alpha falls with T_POP and rises with Hs in every table."""
    periods, heights = (6, 18, 30, 42, 60, 72), (1.0, 1.7, 3.0, 5.5, 8.0)
    grid = {level: np.array([[_alpha(p, h, level) for h in heights] for p in periods])
            for level in "ABC"}
    assert (grid["A"] >= grid["B"]).all() and (grid["B"] >= grid["C"]).all()
    for values in grid.values():
        assert (np.diff(values, axis=0) <= 0).all()
        assert (np.diff(values, axis=1) >= 0).all()


def test_citation_record_and_numpy_integers():
    from digitalmodel.marine_ops.alpha_factor import wave_alpha_factor

    record = wave_alpha_factor(np.int32(24), np.int64(4), "B")
    assert record["value"] == pytest.approx(0.80, rel=0, abs=1e-12)
    assert record["alpha_table"] == "Table 4-2"
    assert record["standard_designation"] == "DNV-OS-H101"
    assert record["standard_edition"] == "October 2011"
    assert record["dependencies"] == {"planned_operation_period_h": 24.0,
                                      "design_hs_m": 4.0, "forecast_level": "B"}
    assert type(record["dependencies"]["planned_operation_period_h"]) is float


BAD_NUMBERS = [0, -1.0, float("nan"), float("inf"), None, True, np.bool_(True), "12",
               12 + 0j, datetime.timedelta(hours=12), np.timedelta64(12, "h"),
               datetime.datetime(2026, 1, 1), np.ma.masked, np.array([12.0])]


@pytest.mark.parametrize("bad", BAD_NUMBERS + [72.01, Decimal("72.000000000000001")])
def test_bad_period_is_refused(bad):
    with pytest.raises((TypeError, ValueError), match="planned_operation_period_h"):
        _alpha(bad, 2.0)


@pytest.mark.parametrize("bad", BAD_NUMBERS + [0.99, Decimal("0.99999999999999999")])
def test_bad_design_hs_is_refused(bad):
    with pytest.raises((TypeError, ValueError), match="design_hs_m"):
        _alpha(12, bad)


@pytest.mark.parametrize("bad", ["D", "c", "", None, 1, True, ["C"]])
def test_bad_forecast_level_is_refused(bad):
    with pytest.raises((TypeError, ValueError), match="forecast_level"):
        _alpha(12, 2.0, bad)


def test_long_operation_halted_under_b506_uses_b703_period():
    """B506/B703: an 84 h operation that can be halted, forecasts every 12 h
    and 6 h to a safe condition, selects alpha with T_POP = 12 + 6 = 18 h,
    the 24 h row of Table 4-1: 0.76 at 4 m."""
    from digitalmodel.marine_ops.alpha_factor import wave_alpha_factor

    assert _alpha(12 + 6, 4.0, "C") == pytest.approx(0.76, rel=0, abs=1e-12)
    doc = " ".join(wave_alpha_factor.__doc__.split())
    assert "unrestricted" not in doc
    assert "B506" in doc and "B703" in doc
    assert "above 72 h is outside these tables" in doc

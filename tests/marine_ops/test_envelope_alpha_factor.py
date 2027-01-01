# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Wave alpha factor selection, DNV-OS-H101 (October 2011) Sec.4 B700 (#2769).

Expected values are read from the public October 2011 PDF, Tables 4-1 to 4-5,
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
                                      "design_hs_m": 4.0, "forecast_level": "B",
                                      "monitoring": False}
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


# Monitoring, B709/B710 with D300 (#6760 item 3). Values from the public
# October 2011 PDF: Table 4-4 rows 4/12/24 h are 0.9 0.95 1.0 1.0,
# 0.72 0.84 0.87 0.88 and 0.66 0.77 0.80 0.82; Table 4-5 rows are
# 0.9 0.95 1.0 1.0, 0.78 0.91 0.95 0.96 and 0.72 0.84 0.87 0.90.
@pytest.mark.parametrize("level, period, hs, expected, table", [
    ("C", 4, 1.0, 0.9, "Table 4-4"), ("B", 0.5, 6.0, 1.0, "Table 4-4"),
    ("C", 12, 1.0, 0.72, "Table 4-4"), ("B", 12, 6.0, 0.88, "Table 4-4"),
    ("C", 24, 2.0, 0.77, "Table 4-4"), ("C", 24, 10.0, 0.82, "Table 4-4"),
    ("A", 4, 2.0, 0.95, "Table 4-5"), ("A", 12, 4.0, 0.95, "Table 4-5"),
    ("A", 24, 6.0, 0.90, "Table 4-5"), ("A", 24, 1.0, 0.72, "Table 4-5"),
])
def test_monitoring_table_values(level, period, hs, expected, table):
    from digitalmodel.marine_ops.alpha_factor import wave_alpha_factor

    record = wave_alpha_factor(period, hs, level, monitoring=True, b710_confirmed=level == "A")
    assert record["value"] == pytest.approx(expected, rel=0, abs=1e-12)
    assert record["alpha_table"] == table
    assert record["dependencies"]["monitoring"] is True
    assert "D300" in record["alpha_clause"]


def test_monitored_level_a_requires_confirmation_for_table_4_5():
    """B709 and B710 at 12 h and 4 m put a 3.60 m forecast on opposite sides."""
    from digitalmodel.marine_ops.alpha_factor import wave_alpha_factor

    fallback = wave_alpha_factor(np.int32(12), np.int32(4), "A", monitoring=True)
    assert fallback["value"] == pytest.approx(0.87)
    assert fallback["alpha_table"] == "Table 4-4"
    assert fallback["dependencies"]["b710_confirmed"] is False
    assert "B709" in fallback["alpha_clause"] and "B710" not in fallback["alpha_clause"]
    assert wave_alpha_factor(**fallback["dependencies"]) == fallback

    confirmed = wave_alpha_factor(12, 4, "A", monitoring=True, b710_confirmed=True)
    assert confirmed["value"] == pytest.approx(0.95)
    assert confirmed["alpha_table"] == "Table 4-5"
    assert confirmed["dependencies"]["b710_confirmed"] is True
    assert "B710" in confirmed["alpha_clause"]
    assert wave_alpha_factor(**confirmed["dependencies"]) == confirmed
    assert 4 * fallback["value"] < 3.60 < 4 * confirmed["value"]


@pytest.mark.parametrize("level, monitoring", [("A", False), ("B", True), ("C", True)])
def test_b710_confirmation_requires_monitored_level_a(level, monitoring):
    with pytest.raises(ValueError, match="b710_confirmed"):
        _alpha(12, 4, level, monitoring=monitoring, b710_confirmed=True)


@pytest.mark.parametrize("bad", [
    None, 1, np.int32(1), np.bool_(True), "True", np.nan, 1j, np.ma.masked,
    np.full((3, 1), np.nan), np.timedelta64(1, "h"), np.datetime64("2026-01-01"),
    datetime.timedelta(hours=1), datetime.datetime(2026, 1, 1),
])
def test_bad_b710_confirmation_is_refused(bad):
    with pytest.raises(TypeError, match="b710_confirmed must be"):
        _alpha(12, 4, "A", monitoring=True, b710_confirmed=bad)


@pytest.mark.parametrize("period, hs, expected", [
    (4 + 1e-6, 2.0, 0.84),          # steps past the 4 h row to the 12 h row
    (3.0, 3.0, 0.975),              # (0.95 + 1.0) / 2
    (0.1 * 40, 1.5, 0.925),         # 4 h built from 0.1 steps stays on the 4 h row
    (12, 1.5, 0.78),                # (0.72 + 0.84) / 2
    (Decimal("4.000000000000001"), 2.0, 0.84),
])
def test_monitoring_rows_and_interpolation_by_hand(period, hs, expected):
    assert _alpha(period, hs, "C", monitoring=True) == pytest.approx(expected, rel=0, abs=1e-12)


@pytest.mark.parametrize("level, table, expected", [
    ("C", "Table 4-1", 0.73), ("B", "Table 4-2", 0.77), ("A", "Table 4-3", 0.80)])
def test_monitoring_above_24_hours_uses_the_forecast_table(level, table, expected):
    """Table 4-4/4-5, T_POP > 24 h: according to Table 4-1, 4-2 or 4-3."""
    from digitalmodel.marine_ops.alpha_factor import wave_alpha_factor

    record = wave_alpha_factor(24.000001, 4.0, level, monitoring=True)
    assert record["value"] == pytest.approx(expected, rel=0, abs=1e-12)
    assert record["alpha_table"] == table
    ordinary = wave_alpha_factor(24.000001, 4.0, level)
    assert record == {**ordinary, "dependencies": {
        **ordinary["dependencies"], "monitoring": True, "b710_confirmed": False}}
    if level == "A":
        confirmed = wave_alpha_factor(24.000001, 4.0, level, monitoring=True, b710_confirmed=True)
        assert confirmed == {**record, "dependencies": {
            **record["dependencies"], "b710_confirmed": True}}


def test_monitored_level_a_without_b710_can_lower_alpha():
    """At 24 h and 4 m, Table 4-4 gives a lower factor than Table 4-3."""
    assert _alpha(24, 4, "A", monitoring=True) == pytest.approx(0.80)
    assert _alpha(24, 4, "A") == pytest.approx(0.84)


def test_monitoring_preserves_or_raises_alpha_for_b_c_and_confirmed_a():
    periods, heights = (2, 4, 8, 12, 18, 24, 30, 48, 72), (1.0, 1.7, 3.0, 5.5, 8.0)
    for level in "ABC":
        on = np.array([[_alpha(p, h, level, monitoring=True, b710_confirmed=level == "A")
                        for h in heights] for p in periods])
        off = np.array([[_alpha(p, h, level) for h in heights] for p in periods])
        assert (on >= off).all()
        assert (np.diff(on, axis=0) <= 0).all() and (np.diff(on, axis=1) >= 0).all()


def test_monitoring_default_is_off_and_recorded():
    from digitalmodel.marine_ops.alpha_factor import wave_alpha_factor

    record = wave_alpha_factor(4, 2.0)
    assert record["value"] == pytest.approx(0.76, rel=0, abs=1e-12)
    assert record["dependencies"]["monitoring"] is False
    assert "D300" not in record["alpha_clause"]


@pytest.mark.parametrize("bad", [None, 1, 0, np.bool_(True), "True", 1.0, np.ma.masked,
                                 float("nan"), [True]])
def test_bad_monitoring_is_refused(bad):
    with pytest.raises(TypeError, match="monitoring"):
        _alpha(12, 2.0, "C", monitoring=bad)


@pytest.mark.parametrize("period, hs, level, monitoring, expected", [
    (12 * 0.1 * 10, 2.0, "C", False, 0.76),   # 12.000000000000002 h is on the 12 h row
    (48 * 0.1 * 10, 2.0, "C", False, 0.68),   # 48.00000000000001 h is on the 48 h row
    (72 + 1e-14, 2.0, "C", False, 0.63),  # on the 72 h limit, not above it
    (24 * 0.1 * 10, 2.0, "C", True, 0.77),    # 24.000000000000004 h stays in Table 4-4
    (12, 1 - 1e-12, "C", False, 0.65),    # on the 1 m limit, not below it
    (np.float32(12.0), np.float32(2.0), "C", False, 0.76),
])
def test_binary_float_on_an_edge_counts_as_on_it(period, hs, level, monitoring, expected):
    assert _alpha(period, hs, level, monitoring=monitoring) == pytest.approx(expected, rel=0, abs=1e-12)


def test_exact_inputs_just_past_an_edge_are_not_snapped():
    from fractions import Fraction

    assert _alpha(Fraction(12 * 10**15 + 1, 10**15), 2.0) == pytest.approx(0.73, rel=0, abs=1e-12)
    assert _alpha(Decimal("24.000000001"), 2.0, "C", monitoring=True) == pytest.approx(
        0.71, rel=0, abs=1e-12)  # above 24 h: Table 4-1, 36 h row, 2 m
    with pytest.raises(ValueError, match="design_hs_m"):
        _alpha(12, Fraction(10**15 - 1, 10**15))

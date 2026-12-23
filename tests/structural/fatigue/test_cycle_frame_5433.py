"""#5433 D2: the three structural/fatigue accumulators read cycle input alike.

Before this fix ``LinearDamageAccumulation`` took a DataFrame without a
``count`` column as one cycle per row, while ``ModifiedMinersRule`` and
``NonlinearDamageAccumulation`` failed with a bare ``KeyError``. A histogram
that names its counts ``cycles`` (the ``digitalmodel.fatigue.damage``
convention) therefore lost its counts silently in the linear rule. A 1-D
array of ranges worked in the linear rule only.
"""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue.damage_accumulation import (
    LinearDamageAccumulation,
    ModifiedMinersRule,
    NonlinearDamageAccumulation,
)
from digitalmodel.structural.fatigue.sn_curves import SNCurveBase


class _Curve(SNCurveBase):
    """N = 1e12 / S^3 (hand-checkable)."""

    def __init__(self):
        super().__init__("stub")

    def get_allowable_cycles(self, stress_range):
        return 1e12 / float(stress_range) ** 3

    def get_stress_range(self, cycles):
        return (1e12 / float(cycles)) ** (1 / 3)


ACCUMULATORS = [
    pytest.param(LinearDamageAccumulation, id="linear"),
    pytest.param(ModifiedMinersRule, id="modified"),
    pytest.param(lambda: NonlinearDamageAccumulation("double_linear"), id="nonlinear"),
]


@pytest.mark.parametrize("make", ACCUMULATORS)
def test_missing_count_column_is_refused(make):
    # Counts under another name must not become one cycle per row.
    df = pd.DataFrame({"range": [100.0, 50.0], "cycles": [1e4, 1e5]})
    with pytest.raises(ValueError, match="count"):
        make().calculate_damage(df, _Curve())


@pytest.mark.parametrize("make", ACCUMULATORS)
def test_missing_range_column_is_refused(make):
    df = pd.DataFrame({"stress_range": [100.0], "count": [1e4]})
    with pytest.raises(ValueError, match="range"):
        make().calculate_damage(df, _Curve())


def test_linear_one_d_ranges_are_one_cycle_each():
    # 100 MPa: N = 1e6, 50 MPa: N = 8e6 -> D = 1e-6 + 1.25e-7 = 1.125e-6
    result = LinearDamageAccumulation().calculate_damage(np.array([100.0, 50.0]), _Curve())
    assert result["total_damage"] == pytest.approx(1.125e-6, rel=1e-12)


def test_modified_accepts_one_d_ranges_like_linear():
    ranges = np.array([100.0, 50.0])
    linear = LinearDamageAccumulation().calculate_damage(ranges, _Curve())
    modified = ModifiedMinersRule().calculate_damage(ranges, _Curve())
    assert modified["total_damage"] == pytest.approx(linear["total_damage"], rel=1e-12)


@pytest.mark.parametrize("make", ACCUMULATORS)
def test_int32_counts_match_float_counts(make):
    # 1e4 cycles at 100 MPa (N = 1e6) and 1e5 at 50 MPa (N = 8e6): D = 0.0225
    as_float = pd.DataFrame({"range": [100.0, 50.0], "count": [1e4, 1e5]})
    as_int32 = as_float.astype({"range": np.float64, "count": np.int32})
    d_float = make().calculate_damage(as_float, _Curve())["total_damage"]
    d_int32 = make().calculate_damage(as_int32, _Curve())["total_damage"]
    assert d_int32 == pytest.approx(d_float, rel=1e-12)


def test_linear_hand_value():
    df = pd.DataFrame({"range": [100.0, 50.0], "count": [1e4, 1e5]})
    result = LinearDamageAccumulation().calculate_damage(df, _Curve())
    assert result["total_damage"] == pytest.approx(0.0225, rel=1e-12)


@pytest.mark.parametrize("dtype", [np.float64, np.int32])
def test_modified_one_d_failure(dtype):
    # Codex Acma round 2, point 1. 5000 MPa: N = 1e12 / 5000^3 = 8. Cycles 1-3 add
    # 1/8 each (D = 3/8 > 0.3); cycles 4-7 add 1.5/8 each: D = 3/8 + 6/8 = 9/8.
    r = ModifiedMinersRule().calculate_damage(np.full(7, 5000, dtype=dtype), _Curve())
    assert r["total_damage"] == 1.125
    assert r["safety_factor"] == pytest.approx(8 / 9)
    assert r["life_fraction_used"] == 1.125
    assert r["life_fraction_remaining"] == 0
    assert r["estimated_remaining_cycles"] == 0


def test_modified_table_life_fields_use_modified_total():
    # 5000 MPa: N = 8; 2500 MPa: N = 1e12 / 2500^3 = 64. Sorted high to low:
    # 3/8 = 0.375 (> 0.3), then 1.5 * 16/64 = 0.375, so D = 0.75 over 19 cycles.
    # Life left 0.25 at 0.75/19 per cycle: 19/3 cycles. (Linear D = 0.625.)
    df = pd.DataFrame({"range": [2500.0, 5000.0], "count": np.array([16, 3], dtype=np.int32)})
    r = ModifiedMinersRule().calculate_damage(df, _Curve())
    assert r["total_damage"] == pytest.approx(0.75, rel=1e-12)
    assert r["safety_factor"] == pytest.approx(4 / 3, rel=1e-12)
    assert r["life_fraction_used"] == pytest.approx(0.75, rel=1e-12)
    assert r["life_fraction_remaining"] == pytest.approx(0.25, rel=1e-12)
    assert r["cycles_processed"] == 19
    assert r["estimated_remaining_cycles"] == pytest.approx(19 / 3, rel=1e-12)


@pytest.mark.parametrize("make", ACCUMULATORS)
def test_nan_range_in_one_d_array_is_refused(make):
    with pytest.raises(ValueError):
        make().calculate_damage(np.array([5000.0, np.nan]), _Curve())


@pytest.mark.parametrize("make", ACCUMULATORS)
def test_nan_count_is_refused(make):
    df = pd.DataFrame({"range": [100.0], "count": [np.nan]})
    with pytest.raises(ValueError):
        make().calculate_damage(df, _Curve())

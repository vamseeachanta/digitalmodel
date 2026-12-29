"""S-N allowable cycles refuse a stress range that is not a real range (#6564 item 5).

Before the fix a NaN range gave inf (two-slope curves such as DNV D) or 0.0
(single-slope power law and BilinearSNCurve), so a missing range read as
infinite life or as instant failure. The accepted domain is a finite, non-negative real stress
range in MPa, scalar or array.
"""

import datetime
from decimal import Decimal

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue.sn_curves import (
    BilinearSNCurve,
    PowerLawSNCurve,
    get_dnv_curve,
)


def _curves():
    return {
        "dnv_d_two_slope": get_dnv_curve("D"),
        "power_law_no_limit": PowerLawSNCurve(name="P", A=1e12, m=3),
        "power_law_limit": PowerLawSNCurve(name="L", A=1e12, m=3, fatigue_limit=20.0),
        "bilinear": BilinearSNCurve(name="B", A1=1e12, m1=3, A2=1e16, m2=5,
                                    transition_cycles=1e6),
    }


CURVES = sorted(_curves())

BAD = [
    float("nan"),
    np.float32("nan"),
    float("inf"),
    -float("inf"),
    -1.0,
    np.int32(-5),
    True,
    np.bool_(False),
    None,
    1 + 2j,
    "100",
    "abc",
    bytearray(b"100"),
    pytest.param(memoryview(b"100"), id="memoryview"),
    [bytearray(b"100")],
    [[np.ma.array([100], mask=[True])]],
    Decimal("-1e-400"),
    np.array([Decimal("-1e-400")], dtype=object),
    1e308,  # even the final life underflows
    datetime.timedelta(seconds=1),
    np.datetime64("2026-01-01"),
    np.timedelta64(1, "s"),
    np.array([50.0, np.nan]),
    np.array([np.nan, 50.0]),
    np.ma.masked_array([50.0, 60.0], mask=[False, True]),
    [50.0, None],
    [50.0, True],
    # Text held in an object array: np.asarray(dtype=float) would parse it.
    pd.Series(["100", "50"]),
    pd.Series(["100"], dtype="string"),
    pd.Series(["100"], dtype="category"),
    np.array(["100"], dtype=object),
    np.array([b"100"], dtype=object),
    np.array("100", dtype=object),
    np.array([50.0, "100"], dtype=object),
]


@pytest.mark.parametrize("name", CURVES)
@pytest.mark.parametrize("value", BAD, ids=repr)
def test_bad_stress_range_is_refused(name, value):
    curve = _curves()[name]
    with pytest.raises(ValueError, match="stress_range"):
        curve.get_allowable_cycles(value)


@pytest.mark.parametrize("name", CURVES)
def test_valid_ranges_keep_their_values(name):
    curve = _curves()[name]
    # int32, a float and zero (no damage, infinite life) are accepted.
    assert curve.get_allowable_cycles(0.0) == np.inf
    as_int = curve.get_allowable_cycles(np.int32(100))
    assert as_int == pytest.approx(curve.get_allowable_cycles(100.0), rel=1e-12)
    arr = curve.get_allowable_cycles(np.array([0.0, 100, 200], dtype=np.int32))
    assert arr[0] == np.inf and arr[-1] == pytest.approx(
        curve.get_allowable_cycles(200.0), rel=1e-12)


def test_power_law_value_by_hand():
    # N = 1e12 / 100**3 = 1e6; first, last and single-element arrays.
    curve = PowerLawSNCurve(name="P", A=1e12, m=3)
    assert curve.get_allowable_cycles(100.0) == pytest.approx(1e6, rel=1e-12)
    np.testing.assert_allclose(curve.get_allowable_cycles(np.array([100.0])), [1e6])
    np.testing.assert_allclose(
        curve.get_allowable_cycles(np.array([100.0, 50.0])), [1e6, 8e6])


def test_stress_exactly_on_fatigue_limit_is_infinite_life():
    # Limit built from decimal input the way callers build it: 0.1 * 200.
    curve = PowerLawSNCurve(name="L", A=1e12, m=3, fatigue_limit=20.0)
    assert curve.get_allowable_cycles(0.1 * 200) == np.inf


@pytest.mark.parametrize("values", [[100, 50], (100, 50), pd.Series([100, 50], dtype="Int32")])
def test_bilinear_numeric_sequences_keep_both_segments(values):
    # The two synthetic lines intersect at 100 MPa and 1e6 cycles.
    curve = _curves()["bilinear"]
    assert curve.transition_stress == pytest.approx(100)
    assert curve.get_allowable_cycles(curve.transition_stress) == pytest.approx(1e6)
    np.testing.assert_allclose(curve.get_allowable_cycles(values), [1e6, 3.2e7])


@pytest.mark.parametrize("name", CURVES)
def test_large_stress_keeps_representable_life(name):
    # S**-3 alone underflows. A/S**3 still fits in a float.
    expected = 1.458814e-318 if name == "dnv_d_two_slope" else 1e-318
    cycles = _curves()[name].get_allowable_cycles(1e110)
    assert cycles == pytest.approx(expected, rel=1e-5, abs=0)


@pytest.mark.parametrize("name", ["dnv_d_two_slope", "bilinear"])
def test_uncapped_overflow_is_not_infinite_life(name):
    with pytest.raises(ValueError, match="stress_range"):
        _curves()[name].get_allowable_cycles(1e-100)


def test_dnv_d_air_both_segments_and_knee():
    # DNV-RP-C203 (2011), Table 2-1. Hand values for 10**12.164 / 100**3
    # and 10**15.606 / 50**5, with the first line at the 1e7-cycle knee.
    curve = get_dnv_curve("D")
    assert curve.knee_stress == pytest.approx(52.6421154541)
    np.testing.assert_allclose(
        curve.get_allowable_cycles([100, curve.knee_stress, 50]),
        [1458814.260275, 1e7, 12916652.574963], rtol=1e-10,
    )


# Coefficient from the design point 200 MPa at 10**6 cycles, slope 6, as a
# Python int: 10**6 * 200**6 = 6.4e19, beyond int64, so NumPy would make an
# object array unless the coefficient is converted to float first.
INT_A6 = 10**6 * 200**6
INT_A3 = 10**6 * 200**3  # 8e12


@pytest.mark.parametrize("coef_type", [int, np.int64])
def test_integer_coefficient_power_law(coef_type):
    A = INT_A6 if coef_type is int else np.int64(INT_A3)
    m = 6 if coef_type is int else np.int32(3)
    p = PowerLawSNCurve("P", A=A, m=m, cutoff_cycles=float("inf"))
    # 6.4e19 / 200**6 = 1e6; 8e12 / 200**3 = 1e6.
    assert p.get_allowable_cycles(200.0) == pytest.approx(1e6, rel=1e-12)
    assert p.get_allowable_cycles(0.0) == float("inf")
    assert isinstance(p.get_allowable_cycles(200.0), float)


def test_integer_coefficient_bilinear_mixed_segments():
    b = BilinearSNCurve("B", INT_A3, 3, INT_A6, 6, 10**6)
    # Transition 200 MPa. 6.4e19 / 100**6 = 6.4e7; 8e12 / 400**3 = 1.25e5.
    assert b.get_allowable_cycles(100.0) == pytest.approx(6.4e7, rel=1e-12)
    assert b.get_allowable_cycles(0.0) == float("inf")
    out = b.get_allowable_cycles(np.array([400.0, 100.0, 0.0]))
    assert out.dtype == float
    np.testing.assert_allclose(out, [1.25e5, 6.4e7, np.inf], rtol=1e-12)


@pytest.mark.parametrize("A", [True, np.bool_(True), float("nan"), float("inf"), -1e12, 0, 1e12 + 0j, np.timedelta64(5, "s")])
def test_bad_coefficient_is_refused_at_evaluation(A):
    with pytest.raises((TypeError, ValueError)):
        PowerLawSNCurve("P", A=A, m=3).get_allowable_cycles(100.0)

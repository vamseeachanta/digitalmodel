"""S-N allowable cycles refuse a stress range that is not a real range (#6564 item 5).

Before the fix a NaN range gave inf (two-slope curves such as DNV D) or 0.0
(single-slope power law and BilinearSNCurve), so a missing range read as
infinite life or as instant failure. The accepted domain is a finite, non-negative real stress
range in MPa, scalar or array.
"""

import datetime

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
                                    transition_cycles=1e7),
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
    with pytest.raises(ValueError):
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

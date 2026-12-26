# ABOUTME: RangeValidator with one limit, and refusal of bad limits and values (#2313)
"""A RangeValidator with only one limit raised a pydantic error on a breach,
because ``expected_range`` was typed as two floats and got ``None``. NaN data
passed silently, because ``nan < 0.0`` and ``nan > 1.0`` are both False.
Hand check: with min_value = 0.0, the value -1.0 is below the limit, so one
ERROR issue with expected_range (0.0, None) is reported."""

from datetime import datetime, timedelta
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pandas as pd
import pytest

from digitalmodel.infrastructure.validation.pipeline import (
    RangeValidator,
    ValidationSeverity,
)


def test_min_only_breach_reports_issue():
    result = RangeValidator("v", min_value=0.0).validate({"v": -1.0})
    assert result.passed is False
    assert len(result.issues) == 1
    assert result.issues[0].severity == ValidationSeverity.ERROR
    assert result.issues[0].expected_range == (0.0, None)


def test_max_only_breach_reports_issue():
    result = RangeValidator("v", max_value=1.0).validate({"v": np.array([0.5, 2.0])})
    assert result.passed is False
    assert result.issues[0].expected_range == (None, 1.0)
    assert "1 value(s) above maximum 1.0" in result.issues[0].message


def test_numpy_integer_limits_and_data_accepted():
    v = RangeValidator("v", min_value=np.int32(0), max_value=np.int64(10))
    assert v.min_value == 0 and type(v.min_value) is int
    assert v.validate({"v": np.array([1, 9], dtype=np.int32)}).passed is True
    assert v.validate({"v": pd.Series([1.0, 11.0])}).passed is False
    assert v.validate({"v": [1, 2, 3]}).passed is True


BAD_LIMITS = [True, np.bool_(False), float("nan"), float("inf"), 1 + 0j, "1",
              datetime(2026, 1, 1), timedelta(1), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("bad", BAD_LIMITS, ids=repr)
@pytest.mark.parametrize("which", ["min_value", "max_value"])
def test_bad_limit_refused(which, bad):
    with pytest.raises((TypeError, ValueError)):
        RangeValidator("v", **{which: bad})


@pytest.mark.parametrize("bad", [None, 1, b"v", True])
def test_bad_field_name_refused(bad):
    with pytest.raises(TypeError):
        RangeValidator(bad, min_value=0.0)


@pytest.mark.parametrize("bad", [None, 1, "yes"])
def test_bad_cacheable_refused(bad):
    with pytest.raises(TypeError):
        RangeValidator("v", min_value=0.0, cacheable=bad)


BAD_VALUES = {
    "nan": float("nan"),
    "nan_in_array": np.array([0.5, np.nan]),
    "inf": np.inf,
    "bool": True,
    "numpy_bool": np.bool_(True),
    "bool_array": np.array([True, False]),
    "masked": np.ma.masked_array([0.5, 5.0], mask=[False, True]),
    "complex": 0.5 + 0j,
    "none": None,
    "text": "0.5",
    "datetime": datetime(2026, 1, 1),
    "timedelta": timedelta(seconds=1),
    "datetime64": np.array(["2026-01-01"], dtype="datetime64[D]"),
    "nan_column": pd.Series([np.nan, np.nan]),
}


@pytest.mark.parametrize("bad", BAD_VALUES.values(), ids=BAD_VALUES.keys())
def test_bad_value_fails_validation(bad):
    result = RangeValidator("v", min_value=0.0, max_value=1.0).validate({"v": bad})
    assert result.passed is False
    assert result.issues[0].severity == ValidationSeverity.ERROR
    assert "finite real" in result.issues[0].message


# Exact limits: one float ulp at 2**53 is 2, so float(2**53 + 1) == 2**53; one
# ulp at 1.7e18 is 256, so +100 ns rounds back onto the limit; both 20-digit
# Decimals below round to 1.0. A float comparison passes all five breaches.
NS = 1_700_000_000_000_000_000
EXACT_BREACHES = {
    "int_above_2_53": (0, 2**53, 2**53 + 1, "above maximum 9007199254740992"),
    "int64_above_2_53": (0, 2**53, np.array([2**53 + 1], dtype=np.int64), "above maximum"),
    "int64_ns_epoch": (0, NS, np.array([NS + 100], dtype=np.int64), "above maximum"),
    "decimal_20_digit": (Decimal(0), Decimal("1.00000000000000000001"),
                         Decimal("1.00000000000000000002"), "above maximum"),
    "int_below_minus_2_53": (-(2**53), 0, -(2**53) - 1, "below minimum -9007199254740992"),
}


@pytest.mark.parametrize("lo,hi,value,text", EXACT_BREACHES.values(), ids=EXACT_BREACHES.keys())
def test_breach_beyond_float_precision_is_reported(lo, hi, value, text):
    result = RangeValidator("v", min_value=lo, max_value=hi).validate({"v": value})
    assert result.passed is False
    assert len(result.issues) == 1
    assert text in result.issues[0].message


def test_min_above_max_beyond_float_precision_refused():
    with pytest.raises(ValueError):
        RangeValidator("v", min_value=2**53 + 1, max_value=2**53)


def test_exact_limits_kept_and_reported_as_floats():
    v = RangeValidator("v", min_value=Fraction(1, 3), max_value=Decimal("0.1") * 10)
    assert v.min_value == Fraction(1, 3) and v.max_value == Decimal("1.0")
    assert v.validate({"v": [0.5, 1.0]}).passed is True
    # 1/3 is not a float: the nearest float, 0.33333333333333331483, lies
    # below it and so breaches the minimum; the next float up passes.
    result = v.validate({"v": np.array([float(Fraction(1, 3))])})
    assert result.passed is False
    assert v.validate({"v": np.nextafter(float(Fraction(1, 3)), 1.0)}).passed is True
    assert result.issues[0].expected_range == (float(Fraction(1, 3)), 1.0)
    assert RangeValidator("v", min_value=np.array(Decimal("0.1"), dtype=object).item()).validate(
        {"v": 0.1}).passed is True  # float 0.1 is above Decimal("0.1")
    assert RangeValidator("v", max_value=Decimal("0.1")).validate({"v": 0.1}).passed is False


@pytest.mark.parametrize("dtype", [np.int8, np.int32, np.uint8, np.uint64])
def test_integer_dtypes_compare_exactly(dtype):
    v = RangeValidator("v", min_value=Fraction(1, 2), max_value=Decimal("100.5"))
    assert v.validate({"v": np.array([1, 100], dtype=dtype)}).passed is True
    assert v.validate({"v": np.array([101], dtype=dtype)}).passed is False
    assert v.validate({"v": np.array([0, 1], dtype=dtype)}).passed is False
    # A limit beyond the dtype range: nothing is above 2**70, everything is below.
    assert RangeValidator("v", max_value=2**70).validate(
        {"v": np.array([1], dtype=dtype)}).passed is True
    assert RangeValidator("v", min_value=2**70).validate(
        {"v": np.array([1], dtype=dtype)}).passed is False


def test_object_and_big_int_values_compare_exactly():
    v = RangeValidator("v", min_value=0, max_value=2**64)
    assert v.validate({"v": [2**64]}).passed is True
    assert v.validate({"v": [2**64 + 1]}).passed is False
    mixed = np.array([np.int32(1), Decimal("2"), Fraction(1, 2), 2**63], dtype=object)
    assert v.validate({"v": mixed}).passed is True
    assert v.validate({"v": pd.Series([1, 2], dtype="Int64")}).passed is True
    assert v.validate({"v": pd.Series([1, None], dtype="Int64")}).passed is False


WIDE = np.dtype(np.longdouble).itemsize > 8 and np.finfo(np.longdouble).eps < 2.0**-52


@pytest.mark.skipif(not WIDE, reason="np.longdouble is float64 on this platform")
def test_wide_float_data_compare_exactly():
    # 1 + eps(longdouble) is above 1, but its float64 cast is exactly 1.0
    # (eps <= 2**-63 is below half a float64 step at 1, 2**-53), a tie.
    eps = np.finfo(np.longdouble).eps
    above = np.array([1], dtype=np.longdouble) + eps
    assert float(above[0]) == 1.0 and above[0] > 1
    v = RangeValidator("v", min_value=0, max_value=1)
    result = v.validate({"v": above})
    assert result.passed is False
    assert "1 value(s) above maximum 1" in result.issues[0].message
    assert v.validate({"v": pd.Series(above)}).passed is False
    below = np.array([0, 1], dtype=np.longdouble) - eps  # 0 - eps < 0
    result = RangeValidator("v", min_value=0, max_value=2).validate({"v": below})
    assert result.passed is False and "1 value(s) below minimum 0" in result.issues[0].message
    assert v.validate({"v": np.array([[0, 1]], dtype=np.longdouble)}).passed is True
    nan = np.array([0.5, np.nan], dtype=np.longdouble)
    assert v.validate({"v": nan}).passed is False


@pytest.mark.skipif(not WIDE, reason="np.longdouble is float64 on this platform")
def test_wide_float_limits_kept_exactly():
    # L = 1 - epsneg and M = 1 + eps are longdouble values whose float64
    # casts are both 1.0 (epsneg <= 2**-64 and eps <= 2**-63 are below half
    # a float64 step at 1, 2**-54 below and 2**-53 above).
    info = np.finfo(np.longdouble)
    L = np.longdouble(1) - info.epsneg
    M = np.longdouble(1) + info.eps
    assert float(L) == 1.0 and float(M) == 1.0 and L < 1 < M
    one = np.array([1], dtype=np.longdouble)
    assert RangeValidator("v", max_value=L).validate({"v": one}).passed is False
    assert RangeValidator("v", min_value=M).validate({"v": one}).passed is False
    with pytest.raises(ValueError):
        RangeValidator("v", min_value=M, max_value=1)
    # float64 and integer data are compared with the exact limit too.
    for data in ([1.0], np.array([1]), np.array([1], dtype=np.int32)):
        assert RangeValidator("v", max_value=L).validate({"v": data}).passed is False
        assert RangeValidator("v", min_value=M).validate({"v": data}).passed is False
    assert RangeValidator("v", min_value=L, max_value=M).validate({"v": one}).passed is True
    # A longdouble limit that a float holds exactly is stored as that float.
    half = RangeValidator("v", max_value=np.longdouble(0.5)).max_value
    assert half == 0.5 and type(half) is float
    # 1 - epsneg is a tie at float64 1.0 that only the exact check sends below.
    tie = np.array([L, 1], dtype=np.longdouble)
    result = RangeValidator("v", min_value=1).validate({"v": tie})
    assert result.passed is False and "1 value(s) below minimum 1" in result.issues[0].message


@pytest.mark.parametrize("limit", [Decimal("0.5"), Fraction(1, 2), 1])
def test_zero_d_object_array_limit_accepted(limit):
    v = RangeValidator("v", max_value=np.array(limit, dtype=object))
    assert v.max_value == limit and not isinstance(v.max_value, np.ndarray)
    assert v.validate({"v": [limit]}).passed is True
    assert v.validate({"v": [Fraction(limit) + Fraction(1, 10**30)]}).passed is False
    with pytest.raises((TypeError, ValueError)):
        RangeValidator("v", max_value=np.array(Decimal("NaN"), dtype=object))

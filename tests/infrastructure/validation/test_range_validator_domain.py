# ABOUTME: RangeValidator with one limit, and refusal of bad limits and values (#2313)
"""A RangeValidator with only one limit raised a pydantic error on a breach,
because ``expected_range`` was typed as two floats and got ``None``. NaN data
passed silently, because ``nan < 0.0`` and ``nan > 1.0`` are both False.
Hand check: with min_value = 0.0, the value -1.0 is below the limit, so one
ERROR issue with expected_range (0.0, None) is reported."""

from datetime import datetime, timedelta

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
    assert v.min_value == 0.0 and type(v.min_value) is float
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

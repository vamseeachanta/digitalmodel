"""Issue #6289: the shared tug input check must refuse numpy booleans.

Under NumPy 2 ``type(np.True_).__name__`` is ``"bool"``, not ``"bool_"``, so a
name test let ``np.True_`` through as 1.0 in fendering, towline and bollard pull.
"""

import math

import numpy as np
import pytest

from digitalmodel.tug._inputs import _finite, _number
from digitalmodel.tug.towline import towline_load


@pytest.mark.parametrize("check", [_number, _finite])
@pytest.mark.parametrize("flag", [True, False, np.True_, np.False_, np.bool_(1)])
def test_boolean_refused(check, flag):
    with pytest.raises(ValueError, match="x must be a number, not a boolean"):
        check("x", flag)


@pytest.mark.parametrize(
    "value", [np.int32(7), np.int64(7), np.float32(7.0), 7, 7.0]
)
def test_numbers_accepted_as_plain_float(value):
    out = _finite("x", value)
    assert type(out) is float and out == 7.0


@pytest.mark.parametrize("value", [None, "7", b"7", "abc", [7], object()])
def test_non_numbers_refused(value):
    with pytest.raises(ValueError, match="x must be a number"):
        _number("x", value)


@pytest.mark.parametrize("value", [float("nan"), np.nan, math.inf, -np.inf])
def test_finite_refuses_nan_and_inf(value):
    with pytest.raises(ValueError, match="x must be finite"):
        _finite("x", value)


def test_towline_refuses_numpy_bool():
    with pytest.raises(ValueError, match="bollard_pull_t must be a number, not a boolean"):
        towline_load(np.True_)

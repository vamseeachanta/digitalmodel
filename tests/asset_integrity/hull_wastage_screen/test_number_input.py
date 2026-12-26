"""Input checks for hull_wastage_screen.screen.number and the Z7 source (#6242)."""
import math

import numpy as np
import pytest

from digitalmodel.hull_wastage_screen.screen import Z7_SOURCE, number


@pytest.mark.parametrize(
    "value",
    [np.int32(5), np.int64(5), np.uint8(5), np.float32(5.0), np.float64(5.0), 5, 5.0],
)
def test_numpy_and_python_numbers_accepted(value):
    result = number({"k": value}, "k", positive=True)
    assert result == 5.0
    assert type(result) is float


@pytest.mark.parametrize(
    "value",
    [True, np.bool_(True), "5", None, float("nan"), np.float64("nan"), np.inf, 1 + 0j],
)
def test_non_finite_or_non_real_rejected(value):
    with pytest.raises(ValueError):
        number({"k": value}, "k")


def test_missing_key_rejected():
    with pytest.raises(ValueError, match="k must be a finite number"):
        number({}, "k")


def test_numpy_integer_sign_checks():
    assert number({"k": np.int32(0)}, "k") == 0.0
    with pytest.raises(ValueError, match="positive"):
        number({"k": np.int32(0)}, "k", positive=True)
    with pytest.raises(ValueError, match="nonnegative"):
        number({"k": np.int64(-1)}, "k")
    assert not math.isnan(number({"k": np.int64(3)}, "k"))


def test_z7_source_points_at_iacs():
    assert "https://iacs.org.uk/" in Z7_SOURCE
    assert "turkloydu" not in Z7_SOURCE

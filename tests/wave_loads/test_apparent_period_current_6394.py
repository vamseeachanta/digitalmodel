"""Issue #6394: ``apparent_period`` must refuse a current that is not a finite
real number, naming the current, instead of reporting NaN as wave blocking or
failing inside NumPy for +inf. A profile whose effective in-line speed is not
finite is refused the same way. Finite currents, including NumPy scalars, are
unchanged.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wave_loads.theory import apparent_period


@pytest.mark.parametrize("current", [float("nan"), float("inf"), float("-inf"), np.float64("nan"), np.float32("inf")])
def test_non_finite_uniform_current_refused(current):
    with pytest.raises(ValueError, match="current must be"):
        apparent_period(10.0, 50.0, current)


@pytest.mark.parametrize("current", [True, False, np.bool_(True), None, "1.0", b"1.0", [1.0]])
def test_non_number_uniform_current_refused(current):
    with pytest.raises(ValueError, match="current must be"):
        apparent_period(10.0, 50.0, current)


@pytest.mark.parametrize("value", [float("nan"), float("inf"), float("-inf")])
def test_profile_with_non_finite_speed_refused(value):
    with pytest.raises(ValueError, match="current profile"):
        apparent_period(10.0, 50.0, lambda s: value)


@pytest.mark.parametrize("current", [1, np.int32(1), np.int64(1), np.float32(1.0), 1.0])
def test_finite_number_types_match_float(current):
    expected = apparent_period(10.0, 50.0, 1.0)
    got = apparent_period(10.0, 50.0, current)
    assert got == pytest.approx(expected, rel=1e-12)
    assert all(isinstance(v, float) for v in got)


def test_genuine_blocking_still_reported():
    # deep water, T = 4 s: blocking limit U = -g/(4 omega) = -9.80665 / (4 * 1.5708) = -1.561 m/s
    with pytest.raises(ValueError, match="block"):
        apparent_period(4.0, 500.0, -2.0)
    t_app, _, vi = apparent_period(4.0, 500.0, -1.0)
    assert vi == -1.0 and math.isfinite(t_app) and t_app < 4.0

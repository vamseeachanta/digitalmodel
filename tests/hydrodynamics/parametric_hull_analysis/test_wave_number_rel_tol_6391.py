"""#6391: wave_number stops on a relative Newton step, not an absolute one.

With the old absolute test (max |delta k| < 1e-10 rad/m) a wave number near
1e-7 rad/m stopped at a relative step of about 1e-3 and missed the dispersion
relation omega^2 = g k tanh(k h) by up to 7.1e-8 (relative).  Every case below
broke the 1e-9 relative residual on the absolute test.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    wave_number,
)

G = 9.81  # the function's default g


def _rel_residual(w, k, h, g=G):
    return abs(w * w - g * k * math.tanh(k * h)) / (w * w)


@pytest.mark.parametrize(
    "period, depth",
    [
        (79432.8, 6000.0),  # the issue example (7.1e-8 before the fix)
        (79432.8, 500.0),
        (50000.0, 3000.0),
        (50000.0, 12000.0),
        (25000.0, 12000.0),
    ],
)
def test_long_period_meets_1e9_residual(period, depth):
    w = 2 * math.pi / period
    k = float(wave_number(np.array([w]), depth)[0])
    assert _rel_residual(w, k, depth) <= 1e-9


def test_mixed_array_with_zero_omega():
    # omega = 0 sits beside a long period: the relative stop must not divide
    # by zero, and the small k must still converge.
    periods = np.array([79432.8, 20.0])
    w = np.concatenate([[0.0], 2 * np.pi / periods])
    k = wave_number(w, 6000.0)
    assert np.all(np.isfinite(k))
    for wi, ki in zip(w[1:], k[1:]):
        assert _rel_residual(float(wi), float(ki), 6000.0) <= 1e-9


def test_numpy_integer_depth():
    w = 2 * math.pi / 79432.8
    k = float(wave_number(np.array([w]), np.int32(6000))[0])
    assert _rel_residual(w, k, 6000.0) <= 1e-9

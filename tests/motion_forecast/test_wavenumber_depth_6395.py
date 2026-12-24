"""#6395: ``wavenumber`` refuses a NaN, zero, negative or non-numeric depth.

Accepted depth domain: ``None`` or ``+inf`` (deep water), or a finite real
number > 0 (Python or NumPy scalar, integer or float). Everything else raises
``ValueError`` instead of silently returning the deep-water ``omega^2 / g``.
"""

import math

import numpy as np
import pytest

from digitalmodel.motion_forecast.models import GRAVITY
from digitalmodel.motion_forecast.reconstruct import wavenumber

OMEGA = 1.0
K_DEEP = OMEGA * OMEGA / GRAVITY  # 1 / 9.80665 = 0.10197 rad/m


@pytest.mark.parametrize(
    "depth",
    [math.nan, np.float64("nan"), 0.0, 0, -0.0, -5.0, np.int32(-5),
     -math.inf, True, False, "100", np.bool_(True), [10.0], 1 + 0j],
    ids=["nan", "np-nan", "zero", "int-zero", "neg-zero", "negative",
         "int32-negative", "neg-inf", "true", "false", "text", "np-bool",
         "list", "complex"],
)
def test_bad_depth_is_refused(depth):
    with pytest.raises(ValueError, match="water_depth"):
        wavenumber(OMEGA, depth)


@pytest.mark.parametrize("depth", [math.nan, 0.0, -5.0])
def test_bad_depth_is_refused_even_at_zero_frequency(depth):
    with pytest.raises(ValueError, match="water_depth"):
        wavenumber(0.0, depth)


@pytest.mark.parametrize("depth", [None, math.inf, np.float64("inf")])
def test_none_and_inf_are_deep_water(depth):
    assert wavenumber(OMEGA, depth) == pytest.approx(K_DEEP, rel=1e-15)


@pytest.mark.parametrize("depth", [np.int32(10), np.int64(10), 10, np.float32(10.0)])
def test_numpy_and_integer_depths_match_float(depth):
    # h = 10 m, omega = 1 rad/s: k satisfies omega^2 = g k tanh(k h).
    k = wavenumber(OMEGA, depth)
    assert k == pytest.approx(wavenumber(OMEGA, 10.0), rel=1e-12)
    assert GRAVITY * k * math.tanh(k * 10.0) == pytest.approx(OMEGA * OMEGA, rel=1e-9)


@pytest.mark.parametrize("omega", [True, np.bool_(True)])
def test_boolean_frequency_is_refused(omega):
    with pytest.raises(ValueError, match="omega"):
        wavenumber(omega, 10.0)

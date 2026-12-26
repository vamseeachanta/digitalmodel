"""wind.vortex helpers refuse NaN / non-finite inputs instead of returning NaN (#6237)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wind.vortex import critical_speed, scruton_number, shedding_frequency

NAN = float("nan")
INF = float("inf")


def test_controls_unchanged():
    assert shedding_frequency(0.2, 10.0, 0.5) == pytest.approx(4.0)
    assert critical_speed(1.0, 0.5, 0.2) == pytest.approx(2.5)
    assert scruton_number(100.0, 0.05, 1.25, 0.5) == pytest.approx(32.0)
    # still-air speed stays valid: f_s = 0
    assert shedding_frequency(0.2, 0.0, 0.5) == 0.0
    # zero damping stays valid: Sc = 0
    assert scruton_number(100.0, 0.0, 1.25, 0.5) == 0.0


@pytest.mark.parametrize("bad", [NAN, INF, -INF])
@pytest.mark.parametrize("pos", [1, 2])
def test_shedding_frequency_refuses_nonfinite(pos, bad):
    args = [0.2, 10.0, 0.5]
    args[pos] = bad
    with pytest.raises(ValueError):
        shedding_frequency(*args)


def test_shedding_frequency_refuses_negative_speed():
    with pytest.raises(ValueError, match="speed"):
        shedding_frequency(0.2, -1.0, 0.5)


@pytest.mark.parametrize("bad", [NAN, INF])
@pytest.mark.parametrize("pos", [0, 1])
def test_critical_speed_refuses_nonfinite(pos, bad):
    args = [1.0, 0.5, 0.2]
    args[pos] = bad
    with pytest.raises(ValueError):
        critical_speed(*args)


@pytest.mark.parametrize("bad", [NAN, INF])
@pytest.mark.parametrize("pos", [0, 1, 3])
def test_scruton_number_refuses_nonfinite(pos, bad):
    args = [100.0, 0.05, 1.25, 0.5]
    args[pos] = bad
    with pytest.raises(ValueError):
        scruton_number(*args)


def test_numpy_types_accepted():
    f = shedding_frequency(np.float32(0.2), np.int32(10), np.float64(0.5))
    assert math.isclose(f, 4.0, rel_tol=1e-6)
    assert critical_speed(np.int32(1), np.float64(0.5), 0.2) == pytest.approx(2.5)
    assert scruton_number(np.int32(100), np.float64(0.05), 1.25, np.float64(0.5)) == pytest.approx(32.0)


def test_numpy_nan_refused():
    with pytest.raises(ValueError):
        shedding_frequency(0.2, 10.0, np.float64("nan"))
    with pytest.raises(ValueError):
        scruton_number(np.float32("nan"), 0.05, 1.25, 0.5)

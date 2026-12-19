"""Fail-closed regressions for planing-hull findings PS-13 and PS-14 (PRO-05, #4979)."""

import math

import pytest

from digitalmodel.hydrodynamics.planing_hull.geometry import PlaningHullGeometry
from digitalmodel.hydrodynamics.planing_hull.solver import compute_rao


@pytest.fixture
def hull():
    return PlaningHullGeometry(
        length=2.0, beam=0.5, deadrise=20, chine_height=0.1, lcg=1.2
    )


@pytest.mark.parametrize("n_periods", [3, 2])
def test_ps13_short_steady_state_window_is_not_a_zero_rao(hull, n_periods):
    with pytest.raises(ValueError, match="n_periods"):
        compute_rao(
            hull,
            speed=4.0,
            wave_freq=4.0,
            wave_steepness=0.05,
            dt=0.02,
            n_periods=n_periods,
        )


def test_ps13_window_shorter_than_four_samples_raises(hull):
    # One steady-state period at wave_freq=4 rad/s is ~1.57 s; dt=1.0 s leaves
    # fewer than 4 samples after the 3 transient periods.
    with pytest.raises(ValueError):
        compute_rao(
            hull, speed=4.0, wave_freq=4.0, wave_steepness=0.05, dt=1.0, n_periods=4
        )


@pytest.mark.parametrize(
    "kwargs",
    [
        dict(speed=4.0, wave_freq=4.0, wave_steepness=-0.05),
        dict(speed=float("nan"), wave_freq=4.0, wave_steepness=0.05),
        dict(speed=4.0, wave_freq=4.0, wave_steepness=float("nan")),
    ],
)
def test_ps14_invalid_rao_inputs_raise(hull, kwargs):
    kwargs.setdefault("dt", 0.02)
    valid = compute_rao(
        hull, speed=4.0, wave_freq=4.0, wave_steepness=0.05, dt=0.02, n_periods=5
    )
    assert math.isfinite(valid.heave_rao) and valid.heave_rao > 0.0
    with pytest.raises(ValueError):
        compute_rao(hull, n_periods=5, **kwargs)


# NaN length and lcg already fail the existing lcg range check on main.
@pytest.mark.parametrize("field", ["beam", "chine_height"])
def test_ps14_nan_geometry_rejected(field):
    kw = dict(length=2.0, beam=0.5, deadrise=20, chine_height=0.1, lcg=1.0)
    kw[field] = math.nan
    with pytest.raises(ValueError, match=field):
        PlaningHullGeometry(**kw)

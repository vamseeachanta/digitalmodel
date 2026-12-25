"""Current profiles refuse a non-finite depth (#6213).

Control, from the metocean benchmark case profile-current-power-law-integral:
Vs 1.2 m/s, d 100 m, alpha 1/7. Over 0..d, integral V^2 ds = Vs^2 d / (1 + 2/7)
= 112.0 m3/s2 and integral s V^2 ds = Vs^2 d^2 (7/9 - 7/16) = 4900.0 m4/s2.
"""

import math

import pytest

from digitalmodel.current_loads.profiles import PowerLawProfile, TabulatedProfile

PROFILE = PowerLawProfile(surface_speed=1.2, water_depth=100.0)


@pytest.mark.parametrize("depth", [math.nan, math.inf, -math.inf])
def test_non_finite_depth_is_refused(depth):
    with pytest.raises(ValueError, match="depth must be finite"):
        PROFILE.speed(depth)
    with pytest.raises(ValueError, match="depth must be finite"):
        PROFILE.integrals(0.0, depth)


def test_check_is_shared_by_the_tabulated_profile():
    table = TabulatedProfile(depths=(0.0, 100.0), speeds_table=(1.2, 0.2), water_depth=100.0)
    with pytest.raises(ValueError, match="depth must be finite"):
        table.speed(math.nan)


def test_depth_outside_the_water_column_still_refused():
    with pytest.raises(ValueError, match="outside 0..100.0 m"):
        PROFILE.speed(150.0)


def test_control_integrals():
    i0, i1 = PROFILE.integrals(0.0, 100.0)
    assert (i0, i1) == (pytest.approx(112.0, rel=1e-9), pytest.approx(4900.0, rel=1e-9))

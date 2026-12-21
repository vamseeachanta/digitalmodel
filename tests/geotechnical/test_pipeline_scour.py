# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Pipeline scour depth against the source's worked example and hand arithmetic.

Source: Larsen, Fuhrman and Sumer (2016), public author version.
"""

import math

import pytest

from digitalmodel.geotechnical.pipeline_scour import (
    pipeline_equilibrium_scour,
    wave_factor,
)


def scour(**kwargs):
    return pipeline_equilibrium_scour(**({"pipe_diameter_m": 0.3} | kwargs))


def test_published_worked_example():
    """Pages 29 to 31: D 0.3 m, Um 0.86 m/s, Tw 10 s, Uc 0.43 m/s.

    Printed: m 0.34, KC 28.5, F 0.80, Se/D 0.48 +/- 0.16, Se 0.14 +/- 0.05 m.
    The printed m and KC come from unrounded velocities, so the rounded
    velocities used here give 0.333 and 28.7.
    """
    result = scour(current_velocity_ms=0.43, wave_velocity_ms=0.86, wave_period_s=10)
    assert result.current_ratio == pytest.approx(0.34, abs=0.01)
    assert result.keulegan_carpenter == pytest.approx(28.5, abs=0.2)
    assert result.wave_factor == pytest.approx(0.80, abs=0.01)
    assert result.scour_depth_m / 0.3 == pytest.approx(0.48, abs=0.005)
    assert result.standard_deviation_m / 0.3 == pytest.approx(0.16, abs=0.005)
    assert result.scour_depth_m == pytest.approx(0.14, abs=0.005)
    assert result.in_checked_range
    assert wave_factor(28.5, 0.34) == pytest.approx(0.80, abs=0.005)


def test_current_alone():
    """Equation 4: 0.6 * 0.3 = 0.18 m and 0.2 * 0.3 = 0.06 m."""
    result = scour(current_velocity_ms=0.5)
    assert (result.scour_depth_m, result.standard_deviation_m) == pytest.approx((0.18, 0.06))
    assert (result.current_ratio, result.wave_factor, result.in_checked_range) == (1, 1, True)


def test_waves_alone_reduce_to_the_square_root_of_kc():
    """m = 0: a = 0.557 - 0.912/16 = 0.5 and b = -1.14 + 2.24/16 = -1.

    S/D = 0.6 * 5/3 * KC**0.5 * exp(-2.3) = 0.100259 * KC**0.5; KC = 2*5/0.4 = 25.
    """
    result = scour(pipe_diameter_m=0.4, current_velocity_ms=0, wave_velocity_ms=2,
                   wave_period_s=5)
    assert result.keulegan_carpenter == pytest.approx(25)
    assert result.scour_depth_m / 0.4 == pytest.approx(0.501294, rel=1e-5)


def test_factor_in_the_upper_branch_and_above_it():
    """m = 0.5: a = 0.39, b = -0.85; F = 5/3 * 10**0.39 * exp(-1.955) = 0.57916."""
    assert wave_factor(10, 0.5) == pytest.approx(0.57916, rel=1e-4)
    assert wave_factor(10, 0.71) == 1


def test_published_fits_step_between_branches():
    """The printed fits do not join exactly; the step is theirs, not corrected here.

    At m = 0.4, a goes from 0.53648 to 0.604 and b from -1.0896 to -1.18. For
    KC = 5.6: exp(0.06752*ln(5.6) - 2.3*0.0904) = exp(0.11632 - 0.20792) = 0.9125.
    At m = 0.7, a = -0.038 and b = -0.19, so for KC = 5.6
    F = 5/3 * 5.6**-0.038 * exp(-0.437) = 1.0084, against 1 above it.
    """
    assert wave_factor(5.6, 0.4 + 1e-9) / wave_factor(5.6, 0.4) == pytest.approx(0.9125, abs=1e-4)
    assert wave_factor(5.6, 0.7) == pytest.approx(1.0084, abs=1e-4)


def test_outside_the_checked_range_is_flagged():
    # KC = 0.2 * 5 / 0.3 = 3.33, below 5.6.
    assert not scour(current_velocity_ms=0, wave_velocity_ms=0.2,
                     wave_period_s=5).in_checked_range
    # The current dominates (m = 0.8), so KC has no effect.
    assert scour(current_velocity_ms=0.8, wave_velocity_ms=0.2, wave_period_s=5).in_checked_range


def test_no_flow_gives_no_scour():
    result = scour(current_velocity_ms=0)
    assert result.scour_depth_m == result.standard_deviation_m == 0


@pytest.mark.parametrize("kwargs, name", [
    ({"pipe_diameter_m": 0}, "pipe_diameter_m"),
    ({"current_velocity_ms": -1}, "current_velocity_ms"),
    ({"current_velocity_ms": math.nan}, "current_velocity_ms"),
    ({"current_velocity_ms": True}, "current_velocity_ms"),
    ({"wave_velocity_ms": math.inf, "wave_period_s": 5}, "wave_velocity_ms"),
    ({"wave_velocity_ms": 1}, "wave_period_s is required"),
    ({"wave_velocity_ms": 1, "wave_period_s": 0}, "wave_period_s"),
])
def test_invalid_inputs(kwargs, name):
    with pytest.raises(ValueError, match=name):
        scour(**({"current_velocity_ms": 0.5} | kwargs))


@pytest.mark.parametrize("kc, ratio", [(0, 0.5), (10, 1.1), (-1, 0.5)])
def test_invalid_factor_inputs(kc, ratio):
    with pytest.raises(ValueError):
        wave_factor(kc, ratio)

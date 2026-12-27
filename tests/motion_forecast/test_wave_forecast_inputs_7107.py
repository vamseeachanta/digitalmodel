"""wave_forecast review for #7107 (report revision E): hand case and input refusals F14-F16."""

import math

import pytest

from digitalmodel.motion_forecast.models import GRAVITY, WaveComponent
from digitalmodel.motion_forecast.wave_forecast import (
    dpz_horizon,
    synthesize_directional_forecast,
)

TWO = [WaveComponent(omega=0.5, amplitude=1.0, phase=0.0, heading=0.0),
       WaveComponent(omega=1.0, amplitude=1.0, phase=0.0, heading=0.0)]


def test_dpz_two_components_by_hand():
    """cg = g / (2 omega): 1/cg = 2 omega / g, so tau = L (2 x 1.0 - 2 x 0.5) / g = L / g."""
    assert dpz_horizon(TWO, aperture=1000.0) == pytest.approx(1000.0 / GRAVITY, rel=1e-12)


@pytest.mark.parametrize("n", [0, -1, 2.5, True])
def test_frequency_count_below_one_or_not_an_integer_is_refused(n):
    """F14: n_freq = 0 returned a forecast with no components for a 2 m sea."""
    with pytest.raises(ValueError, match="n_freq"):
        synthesize_directional_forecast(2.0, 8.0, n_freq=n)


@pytest.mark.parametrize("n_dir", [1, 7])
@pytest.mark.parametrize("heading", [math.nan, math.inf])
def test_non_finite_mean_heading_is_refused(heading, n_dir):
    """F15: with n_dir = 1 a NaN mean heading was put on every component."""
    with pytest.raises(ValueError, match="mean_heading"):
        synthesize_directional_forecast(2.0, 8.0, mean_heading=heading, n_dir=n_dir)


@pytest.mark.parametrize("aperture", [math.nan, math.inf])
def test_non_finite_aperture_is_refused(aperture):
    """F16: a NaN aperture passed the > 0 check and returned a NaN horizon."""
    with pytest.raises(ValueError, match="aperture"):
        dpz_horizon(TWO, aperture=aperture)


@pytest.mark.parametrize("fraction", [0.0, -0.5, 1.5, math.nan])
def test_energetic_fraction_outside_zero_one_is_refused(fraction):
    """F16: a fraction of 0 kept one component and returned a zero horizon."""
    with pytest.raises(ValueError, match="energetic_fraction"):
        dpz_horizon(TWO, aperture=1000.0, energetic_fraction=fraction)

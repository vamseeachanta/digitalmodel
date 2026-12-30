"""wave_source review for #7107 (report revision D): hand case and input refusals F12, F13."""

import math

import pytest

from digitalmodel.motion_forecast.wave_source import synthesize_forecast


def test_one_component_carries_the_whole_variance():
    """Hand case: one bin holds m0 = Hs^2 / 16, so a = sqrt(2 m0) = Hs / (2 sqrt 2)."""
    f = synthesize_forecast(2.0, 8.0, n_components=1, omega_range=(0.5, 1.0))
    (c,) = f.components
    assert c.omega == pytest.approx(0.75, abs=1e-12)  # bin centre
    assert c.amplitude == pytest.approx(2.0 / (2.0 * math.sqrt(2.0)), abs=1e-12)  # 0.707107 m


def test_component_variance_sums_to_hs_squared_over_16():
    f = synthesize_forecast(3.0, 10.0)
    assert sum(0.5 * c.amplitude**2 for c in f.components) == pytest.approx(9.0 / 16.0, rel=1e-12)


@pytest.mark.parametrize("n", [0, -2, 2.5, True])
def test_component_count_below_one_or_not_an_integer_is_refused(n):
    """F12: n_components = 0 returned an empty forecast for a 2 m sea."""
    with pytest.raises(ValueError, match="n_components"):
        synthesize_forecast(2.0, 8.0, n_components=n)


@pytest.mark.parametrize("heading", [math.nan, math.inf])
def test_non_finite_heading_is_refused(heading):
    """F13: a NaN heading was put on all 48 components."""
    with pytest.raises(ValueError, match="heading"):
        synthesize_forecast(2.0, 8.0, heading=heading)


@pytest.mark.parametrize("bounds", [(.5, .5), (.01, .02)])
def test_positive_sea_needs_nonzero_bin_energy(bounds):
    # Hs = 2 m requires variance 0.25 m² even for a custom band.
    with pytest.raises(ValueError):
        synthesize_forecast(2, 8, omega_range=bounds)

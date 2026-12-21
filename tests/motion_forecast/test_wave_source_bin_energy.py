"""Synthesized components carry exactly Hs^2/16 (#4275 item 27).

The amplitudes use bin-width weights a_i = sqrt(2 S_i d_omega_i), so the
normalisation must use the same weights: sum(0.5 a_i^2) = Hs^2/16.
"""

import numpy as np
import pytest

from digitalmodel.motion_forecast import synthesize_forecast
from digitalmodel.motion_forecast.wave_forecast import synthesize_directional_forecast


@pytest.mark.parametrize("n_components", [2, 3, 48])
def test_component_variance_equals_hs_squared_over_16(n_components):
    hs, tp = 4.0, 10.0
    fc = synthesize_forecast(hs, tp, n_components=n_components)
    a = np.array([c.amplitude for c in fc.components])
    m0 = float(np.sum(0.5 * a**2))
    np.testing.assert_allclose(m0, hs**2 / 16.0, rtol=1e-12)
    np.testing.assert_allclose(4.0 * np.sqrt(m0), hs, rtol=1e-12)


@pytest.mark.parametrize("n_freq,n_dir", [(2, 1), (3, 5), (32, 7)])
def test_directional_component_variance_equals_hs_squared_over_16(n_freq, n_dir):
    hs, tp = 2.5, 9.0
    fc = synthesize_directional_forecast(hs, tp, n_freq=n_freq, n_dir=n_dir)
    a = np.array([c.amplitude for c in fc.components])
    np.testing.assert_allclose(np.sum(0.5 * a**2), hs**2 / 16.0, rtol=1e-12)


def test_two_bin_forecast_does_not_double_variance():
    # Before the fix two bins carried twice the target variance (Hs 5.657 m).
    fc = synthesize_forecast(4.0, 10.0, n_components=2)
    a = np.array([c.amplitude for c in fc.components])
    assert 4.0 * np.sqrt(np.sum(0.5 * a**2)) == pytest.approx(4.0, rel=1e-12)

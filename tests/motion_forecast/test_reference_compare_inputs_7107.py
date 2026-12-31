"""reference_compare review for #7107 (report revision H): hand cases and finding F20."""

import math

import numpy as np
import pytest

from digitalmodel.motion_forecast.models import WaveComponent, WaveForecast
from digitalmodel.motion_forecast.reference_compare import error_vs_lead
from digitalmodel.motion_forecast.wave_forecast import surface_elevation

OMEGA = 2 * math.pi / 10.0  # 10 s period
T = np.arange(0.0, 40.0, 0.5)  # 80 samples, two whole periods per 20 s bin
EDGES = [0.0, 20.0, 40.0]


def _forecast(**component):
    params = {"omega": OMEGA, "amplitude": 1.0, "phase": 0.0, "heading": 0.0, **component}
    return WaveForecast([WaveComponent(**params)], horizon=40.0)


@pytest.mark.parametrize("scale, expected", [(0.0, 1.0), (1.0, 0.0), (-1.0, 2.0), (0.5, 0.5)])
def test_single_component_by_hand(scale, expected):
    """A 1 m, 10 s cosine has m0 = 0.5 m^2 and rms 1/sqrt(2) m over whole periods.

    A reference of s x eta leaves an error (1 - s) eta, so nrmse = |1 - s|:
    1 against a flat sea, 0 against itself, 2 against its negative, 0.5 at half height.
    """
    f = _forecast()
    eta = surface_elevation(f, 0.0, 0.0, T)
    out = error_vs_lead(f, scale * eta, 0.0, 0.0, T, lead_edges=EDGES)
    np.testing.assert_allclose(out["nrmse"], [expected, expected], atol=1e-12)
    assert out["count"].tolist() == [40, 40]
    assert out["lead"].tolist() == [10.0, 30.0]
    assert out["inside_horizon"].tolist() == [True, True]


@pytest.mark.parametrize("component", [
    {"phase": math.nan}, {"phase": math.inf}, {"heading": math.nan},
    {"amplitude": math.inf}, {"amplitude": True},
])
def test_non_finite_component_is_refused(component):
    """F20: a NaN phase or heading or an infinite amplitude gave NaN nrmse in a bin
    holding 40 samples, which reads like an empty bin."""
    with pytest.raises((TypeError, ValueError), match=next(iter(component))):
        error_vs_lead(_forecast(**component), np.zeros_like(T), 0.0, 0.0, T, lead_edges=EDGES)

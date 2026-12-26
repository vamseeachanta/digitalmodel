"""Error vs lead against a closed-form nonlinear reference (#1357).

The reference is the deep-water third-order Stokes regular wave, the limit a
HOS-class solver converges to for a regular sea:

    eta = a {[1 + (ka)^2/8] cos th + (ka/2) cos 2th + (3/8)(ka)^2 cos 3th}
    omega = sqrt(g k) (1 + (ka)^2 / 2),    th = k x - omega t

The linear forecast keeps the first-harmonic amplitude a1 = a [1 + (ka)^2/8]
and the linear frequency omega0 = sqrt(g k). Worked by hand, the binned
normalized error is

    nrmse^2 = 4 <sin^2(d_omega t / 2)>_bin + (h2^2 + h3^2) / a1^2

with d_omega = omega - omega0, h2 = a (ka)/2, h3 = (3/8) a (ka)^2: a phase
drift that grows with lead on top of a constant bound-harmonic floor. The
table in ``motion_forecast/docs/reference-compare.md`` comes from this test.
"""

import numpy as np
import pytest

from digitalmodel.motion_forecast.models import GRAVITY, WaveComponent, WaveForecast
from digitalmodel.motion_forecast.reference_compare import error_vs_lead

OMEGA0 = 2.0 * np.pi / 10.0                 # 10 s linear period
K = OMEGA0**2 / GRAVITY                     # deep-water wavenumber
T = np.arange(0.0, 300.0, 0.05)
EDGES = np.arange(0.0, 301.0, 30.0)         # 3 whole linear periods per bin


def _stokes_case(ka):
    a = ka / K
    a1 = a * (1.0 + ka**2 / 8.0)
    h2, h3 = a * ka / 2.0, 3.0 / 8.0 * a * ka**2
    omega = OMEGA0 * (1.0 + ka**2 / 2.0)
    th = -omega * T                          # at x = 0
    ref = a1 * np.cos(th) + h2 * np.cos(2 * th) + h3 * np.cos(3 * th)
    fc = WaveForecast(components=[WaveComponent(OMEGA0, a1, 0.0)], horizon=60.0)
    return fc, ref, a1, h2, h3, omega - OMEGA0


def _hand_nrmse(a1, h2, h3, d_omega):
    al = d_omega / 2.0
    t1, t2 = EDGES[:-1], EDGES[1:]
    mean_sin2 = 0.5 - (np.sin(2 * al * t2) - np.sin(2 * al * t1)) / (
        4.0 * al * (t2 - t1))
    return np.sqrt(4.0 * mean_sin2 + (h2**2 + h3**2) / a1**2)


@pytest.mark.parametrize("ka", [0.05, 0.1, 0.2])
def test_stokes_reference_error_matches_hand_formula(ka):
    fc, ref, a1, h2, h3, d_omega = _stokes_case(ka)
    res = error_vs_lead(fc, ref, 0.0, 0.0, T, lead_edges=EDGES)
    hand = _hand_nrmse(a1, h2, h3, d_omega)
    # Cross terms between harmonics do not average out exactly over a bin.
    np.testing.assert_allclose(res["nrmse"], hand, rtol=0.01, atol=0.01)
    rising = np.diff(hand) > 0                      # until drift reaches pi
    assert np.all(np.diff(res["nrmse"])[rising] > 0)
    assert list(res["inside_horizon"]) == [True, True] + [False] * 8


def test_stokes_first_bin_hand_value():
    # ka = 0.1: floor^2 = (0.05^2 + 0.00375^2) / 1.00125^2 = 0.002508;
    # drift d_omega = 0.005 * 0.6283 = 0.003142 rad/s, so over 0-30 s
    # 4 <sin^2(d_omega t/2)> ~ <(d_omega t)^2> = (0.003142 * 30)^2 / 3 = 0.002961;
    # nrmse = sqrt(0.002508 + 0.002961) = 0.0740.
    fc, ref, *_ = _stokes_case(0.1)
    res = error_vs_lead(fc, ref, 0.0, 0.0, T, lead_edges=EDGES)
    assert res["nrmse"][0] == pytest.approx(0.0740, abs=0.004)

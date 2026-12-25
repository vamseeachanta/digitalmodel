"""Forecast-vs-reference surface harness tests (digitalmodel #1357)."""

import numpy as np
import pytest

from digitalmodel.motion_forecast.models import WaveComponent, WaveForecast
from digitalmodel.motion_forecast.reference_compare import error_vs_lead
from digitalmodel.motion_forecast.wave_forecast import (
    surface_elevation,
    synthesize_directional_forecast,
)

OMEGA = 2.0 * np.pi / 10.0          # 10 s period
T = np.arange(0.0, 60.0, 0.05)      # 6 whole periods
EDGES = [0.0, 20.0, 40.0, 60.0]     # 2 whole periods per bin


def _one(phase=0.0, horizon=30.0, origin=0.0):
    return WaveForecast(components=[WaveComponent(OMEGA, 1.5, phase)],
                        horizon=horizon, origin_time=origin)


def test_identical_reference_gives_zero_error():
    fc = synthesize_directional_forecast(2.5, 9.0, n_dir=5)
    eta = surface_elevation(fc, 30.0, -10.0, T)
    res = error_vs_lead(fc, eta, 30.0, -10.0, T, lead_edges=EDGES)
    np.testing.assert_allclose(res["nrmse"], 0.0, atol=1e-12)


def test_antiphase_reference_hand_value():
    # ref = -eta, so err = 2 eta; over whole periods rms(eta) = a/sqrt2 = sqrt(m0)
    # and the normalized error is exactly 2.
    fc = _one()
    ref = -surface_elevation(fc, 0.0, 0.0, T)
    res = error_vs_lead(fc, ref, 0.0, 0.0, T, lead_edges=EDGES)
    np.testing.assert_allclose(res["nrmse"], 2.0, rtol=1e-9)
    np.testing.assert_allclose(res["lead"], [10.0, 30.0, 50.0])
    assert list(res["count"]) == [400, 400, 400]


def test_dispersion_mismatch_error_grows_with_lead():
    # Stand-in for a nonlinear reference: the reference runs 2 % faster (an
    # amplitude-dispersion shift), so the phase error grows with lead time.
    fc = _one()
    ref = 1.5 * np.cos(1.02 * OMEGA * T)
    res = error_vs_lead(fc, ref, 0.0, 0.0, T, lead_edges=EDGES)
    e = res["nrmse"]
    assert e[0] < 0.15 and np.all(np.diff(e) > 0)


def test_inside_horizon_flags_bins_and_empty_bin_is_nan():
    fc = _one(horizon=40.0, origin=5.0)
    t = 5.0 + T[T < 40.0]
    res = error_vs_lead(fc, surface_elevation(fc, 0.0, 0.0, t), 0.0, 0.0, t,
                        lead_edges=EDGES)
    assert list(res["inside_horizon"]) == [True, True, False]
    assert res["count"][2] == 0 and np.isnan(res["nrmse"][2])


def test_numpy_integer_inputs_accepted():
    fc = _one()
    t = np.arange(0, 60, dtype=np.int32)
    ref = surface_elevation(fc, 0.0, 0.0, t)
    res = error_vs_lead(fc, ref, np.int32(0), np.int64(0), t,
                        lead_edges=np.array(EDGES, dtype=np.int32))
    np.testing.assert_allclose(res["nrmse"], 0.0, atol=1e-12)


@pytest.mark.parametrize("bad", [
    {"reference": np.full(T.shape, np.nan)},
    {"reference": np.zeros(5)},                       # shape mismatch
    {"reference": np.ma.masked_array(np.zeros(T.shape), mask=T > 50)},
    {"reference": np.zeros(T.shape, dtype=bool)},
    {"reference": np.zeros(T.shape, dtype=complex)},
    {"reference": None},
    {"reference": "abc"},
    {"x": True}, {"x": np.bool_(False)}, {"x": None}, {"x": np.nan},
    {"x": 1 + 0j}, {"x": "1"}, {"y": np.timedelta64(1, "s")},
    {"y": np.datetime64("2026-01-01")},
    {"t": T - 1.0},                                   # before origin_time
    {"t": T.astype("timedelta64[s]")},
    {"t": np.where(T > 10, np.nan, T)},
    {"lead_edges": [0.0, 20.0, 20.0]},                # not increasing
    {"lead_edges": [-1.0, 20.0]},
    {"lead_edges": [0.0]},
    {"lead_edges": [0.0, np.inf]},
    {"lead_edges": [False, True]},
])
def test_bad_inputs_refused(bad):
    fc = _one()
    kw = dict(reference=surface_elevation(fc, 0.0, 0.0, T), x=0.0, y=0.0, t=T,
              lead_edges=EDGES)
    kw.update(bad)
    with pytest.raises((ValueError, TypeError)):
        error_vs_lead(fc, kw["reference"], kw["x"], kw["y"], kw["t"],
                      lead_edges=kw["lead_edges"])


def test_zero_energy_forecast_refused():
    fc = WaveForecast(components=[WaveComponent(OMEGA, 0.0, 0.0)], horizon=30.0)
    with pytest.raises(ValueError, match="energy"):
        error_vs_lead(fc, np.zeros(T.shape), 0.0, 0.0, T, lead_edges=EDGES)

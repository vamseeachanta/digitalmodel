"""Time-domain IRF path tests (digitalmodel #1358).

Asset model: a damped single-DOF heave oscillator driven by the wave,
``x'' + 2*zeta*wn*x' + wn^2*x = wn^2*eta``. Its transfer under the
``e^{+i w t}`` convention is ``H = 1 / (1 - r^2 + 2i*zeta*r)`` (r = w/wn) and
its impulse response is ``h(tau) = wn^2/wd * exp(-zeta*wn*tau) * sin(wd*tau)``
for tau >= 0 and 0 before (wd = wn*sqrt(1 - zeta^2)). Textbook result for a
viscously damped single-degree-of-freedom system.
"""

import math

import numpy as np
import pytest

from digitalmodel.motion_forecast import (
    AnalyticRAO,
    WaveComponent,
    WaveForecast,
    reconstruct_motion,
)
from digitalmodel.motion_forecast.irf import motion_irf, reconstruct_motion_irf

WN, ZETA = 0.6, 0.2
WD = WN * math.sqrt(1.0 - ZETA**2)


def _osc(w, b):
    r = w / WN
    return 1.0 / (1.0 - r * r + 2j * ZETA * r)


RAO = AnalyticRAO({"heave": _osc})


def test_irf_matches_analytic_oscillator_response():
    tau, h = motion_irf(RAO, "heave", tau_max=40.0, dtau=0.1, omega_max=60.0, n_omega=60001)
    exact = np.where(tau >= 0, WN**2 / WD * np.exp(-ZETA * WN * tau) * np.sin(WD * tau), 0.0)
    # Cutting H off above omega_max leaves a tail of about
    # wn^2 / (pi * omega_max) = 0.36 / (pi * 60) = 0.0019.
    assert np.max(np.abs(h - exact)) < 0.003
    # Hand check at tau = 2 s: 0.36/0.58788 * exp(-0.24) * sin(1.17576)
    # = 0.61237 * 0.78663 * 0.92298 = 0.4446
    i = int(np.argmin(np.abs(tau - 2.0)))
    assert h[i] == pytest.approx(0.4446, abs=0.003)


def test_regular_wave_matches_frequency_domain_path():
    fc = WaveForecast([WaveComponent(0.7, 1.3, 0.4)], horizon=200.0)
    loc = (150.0, 0.0)
    mf = reconstruct_motion_irf(fc, RAO, asset_location=loc, dt=0.1, tau_max=50.0)
    ref = reconstruct_motion(fc, RAO, asset_location=loc, t_grid=mf.t)
    assert mf.t[0] == pytest.approx(50.0) and mf.t[-1] == pytest.approx(150.0)
    assert np.max(np.abs(mf.dof["heave"] - ref.dof["heave"])) < 0.01 * 1.3 * abs(_osc(0.7, 0))


def test_irregular_sea_matches_frequency_domain_path():
    rng = np.random.default_rng(3)
    comps = [
        WaveComponent(w, 0.3, p, heading=30.0)
        for w, p in zip(np.linspace(0.3, 1.2, 25), rng.uniform(0, 2 * np.pi, 25))
    ]
    fc = WaveForecast(comps, horizon=300.0, origin_time=10.0, water_depth=80.0)
    mf = reconstruct_motion_irf(fc, RAO, asset_location=(60.0, 40.0), dt=0.2, tau_max=60.0)
    ref = reconstruct_motion(fc, RAO, asset_location=(60.0, 40.0), t_grid=mf.t)
    err = mf.dof["heave"] - ref.dof["heave"]
    assert np.std(err) < 0.02 * np.std(ref.dof["heave"])


def test_numpy_integer_inputs_accepted():
    fc = WaveForecast([WaveComponent(0.7, 1.0, 0.0)], horizon=np.int32(120))
    mf = reconstruct_motion_irf(fc, RAO, dt=np.float32(0.5), tau_max=np.int64(40),
                                n_omega=np.int32(4001))
    assert mf.t.size > 0 and np.all(np.isfinite(mf.dof["heave"]))


def test_horizon_shorter_than_irf_window_fails_closed():
    fc = WaveForecast([WaveComponent(0.7, 1.0, 0.0)], horizon=59.9)
    with pytest.raises(ValueError, match="predictable"):
        reconstruct_motion_irf(fc, RAO, dt=0.1, tau_max=30.0)


def _spread_rao():
    """Heave from the oscillator, scaled by a heading-dependent factor."""
    return AnalyticRAO({"heave": lambda w, b: _osc(w, b) * (1.0 + 0.5 * math.cos(math.radians(b)))})


def test_spread_sea_matches_frequency_domain_path():
    # Short-crested sea: 3 headings x 12 frequencies, one IRF per heading.
    rng = np.random.default_rng(7)
    comps = [
        WaveComponent(w, 0.2, p, heading=b)
        for b in (-30.0, 0.0, 45.0)
        for w, p in zip(np.linspace(0.35, 1.1, 12), rng.uniform(0, 2 * np.pi, 12))
    ]
    fc = WaveForecast(comps, horizon=300.0, water_depth=60.0)
    rao = _spread_rao()
    mf = reconstruct_motion_irf(fc, rao, asset_location=(80.0, -50.0), dt=0.2, tau_max=60.0)
    ref = reconstruct_motion(fc, rao, asset_location=(80.0, -50.0), t_grid=mf.t)
    err = mf.dof["heave"] - ref.dof["heave"]
    assert np.std(err) < 0.02 * np.std(ref.dof["heave"])
    assert mf.metadata["headings"] == (-30.0, 0.0, 45.0)


def test_two_heading_regular_waves_superpose():
    # Two unit waves at 0 and 90 deg; asset at the reference point.
    fc = WaveForecast([WaveComponent(0.7, 1.0, 0.0, 0.0), WaveComponent(0.7, 1.0, 0.0, 90.0)],
                      horizon=200.0)
    rao = _spread_rao()
    mf = reconstruct_motion_irf(fc, rao, dt=0.1, tau_max=50.0)
    h0, h90 = _osc(0.7, 0) * 1.5, _osc(0.7, 0) * 1.0
    exact = np.abs(h0) * np.cos(0.7 * mf.t + np.angle(h0)) + np.abs(h90) * np.cos(0.7 * mf.t + np.angle(h90))
    assert np.max(np.abs(mf.dof["heave"] - exact)) < 0.01 * 2.5 * abs(_osc(0.7, 0))


BAD = [float("nan"), float("inf"), -1.0, 0.0, True, np.bool_(True), None, "1.0",
       1 + 0j, np.timedelta64(1, "s"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("name", ["dt", "tau_max", "omega_max"])
def test_bad_scalars_refused(name, bad):
    fc = WaveForecast([WaveComponent(0.7, 1.0, 0.0)], horizon=200.0)
    kw = {"dt": 0.2, "tau_max": 30.0, name: bad}
    with pytest.raises((TypeError, ValueError)):
        reconstruct_motion_irf(fc, RAO, **kw)


@pytest.mark.parametrize("bad", [1, 2.5, True, None, "11", float("nan")], ids=repr)
def test_bad_n_omega_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        motion_irf(RAO, "heave", tau_max=10.0, dtau=0.1, n_omega=bad)


@pytest.mark.parametrize(
    "loc", [(np.nan, 0.0), (0.0,), (True, 0.0), ("0", "0"), (1j, 0.0),
            np.ma.masked_array([0.0, 0.0], mask=[True, False])], ids=repr,
)
def test_bad_asset_location_refused(loc):
    fc = WaveForecast([WaveComponent(0.7, 1.0, 0.0)], horizon=200.0)
    with pytest.raises((TypeError, ValueError)):
        reconstruct_motion_irf(fc, RAO, asset_location=loc, dt=0.2, tau_max=30.0)


@pytest.mark.parametrize("field", ["omega", "amplitude", "phase", "heading"])
@pytest.mark.parametrize("bad", [float("nan"), True, None, "0.5"], ids=repr)
def test_bad_component_fields_refused(field, bad):
    kw = {"omega": 0.7, "amplitude": 1.0, "phase": 0.0, "heading": 0.0, field: bad}
    fc = WaveForecast([WaveComponent(**kw)], horizon=200.0)
    with pytest.raises((TypeError, ValueError)):
        reconstruct_motion_irf(fc, RAO, dt=0.2, tau_max=30.0)


def test_unknown_dof_and_non_finite_rao_refused():
    fc = WaveForecast([WaveComponent(0.7, 1.0, 0.0)], horizon=200.0)
    with pytest.raises(ValueError, match="dof"):
        reconstruct_motion_irf(fc, RAO, dt=0.2, tau_max=30.0, dofs=("bob",))
    nan_rao = AnalyticRAO({"heave": lambda w, b: complex(np.nan, 0.0)})
    with pytest.raises(ValueError, match="finite"):
        reconstruct_motion_irf(fc, nan_rao, dt=0.2, tau_max=30.0)

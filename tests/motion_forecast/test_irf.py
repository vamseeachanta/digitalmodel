"""Time-domain IRF path tests (digitalmodel #1358).

Asset model: a damped single-DOF heave oscillator driven by the wave,
``x'' + 2*zeta*wn*x' + wn^2*x = wn^2*eta``. Its transfer under the
``e^{+i w t}`` convention is ``H = 1 / (1 - r^2 + 2i*zeta*r)`` (r = w/wn) and
its impulse response is ``h(tau) = wn^2/wd * exp(-zeta*wn*tau) * sin(wd*tau)``
for tau >= 0 and 0 before (wd = wn*sqrt(1 - zeta^2)). Textbook result for a
viscously damped single-degree-of-freedom system.
"""

import math
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.motion_forecast import (
    AnalyticRAO,
    GridRAO,
    RAOSource,
    WaveComponent,
    WaveForecast,
    reconstruct_motion,
)
from digitalmodel.motion_forecast.irf import _check_omega_step, motion_irf, reconstruct_motion_irf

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


# After-merge read of #7036: accuracy and band checks (fail-closed).


def _light_rao(zeta):
    return AnalyticRAO({"heave": lambda w, b: 1.0 / (1.0 - (w / WN) ** 2 + 2j * zeta * w / WN)})


def test_light_damping_at_defaults_refused_not_returned_low():
    # zeta = 0.03 at w = wn: |H| = 1/(2*0.03) = 16.667. With tau_max = 60 the
    # IRF keeps 1 - exp(-0.03*0.6*60) = 1 - 0.3396 of it, 34 % low on main.
    fc = WaveForecast([WaveComponent(WN, 1.0, 0.0)], horizon=600.0)
    with pytest.raises(ValueError, match="misses the RAO"):
        reconstruct_motion_irf(fc, _light_rao(0.03))


def test_light_damping_with_long_window_matches_frequency_domain_path():
    # tau_max = 300: exp(-0.03*0.6*300) = exp(-5.4) = 0.0045 < transfer_tol 0.01.
    fc = WaveForecast([WaveComponent(WN, 1.0, 0.0)], horizon=1200.0)
    rao = _light_rao(0.03)
    mf = reconstruct_motion_irf(fc, rao, tau_max=300.0)
    ref = reconstruct_motion(fc, rao, t_grid=mf.t)
    assert np.max(np.abs(mf.dof["heave"])) == pytest.approx(1.0 / 0.06, rel=0.01)
    assert np.max(np.abs(mf.dof["heave"] - ref.dof["heave"])) < 0.01 * (1.0 / 0.06)
    assert 0.0 < mf.metadata["transfer_error"] < 0.01


def test_dt_above_nyquist_refused():
    # pi/omega_max = pi/6 = 0.5236 s; dt = 1.0 gave 0.5380 against 0.5267 on main.
    fc = WaveForecast([WaveComponent(1.0, 1.0, 0.0)], horizon=600.0)
    with pytest.raises(ValueError, match="pi/omega_max"):
        reconstruct_motion_irf(fc, RAO, dt=1.0)


@pytest.mark.parametrize("omega, omega_max, match", [
    (0.7, 0.7, "below omega_max"),    # 0.891 against 1.6947 on main
    (6.0, 6.0, "below omega_max"),    # half amplitude at the band edge on main
    (0.7, 0.8, "misses the RAO"),     # 0.7 < 0.8 - pi/60 = 0.7476: caught by D-H
])
def test_component_at_band_edge_refused(omega, omega_max, match):
    fc = WaveForecast([WaveComponent(omega, 1.0, 0.0)], horizon=600.0)
    with pytest.raises(ValueError, match=match):
        reconstruct_motion_irf(fc, RAO, omega_max=omega_max)


def test_coarse_frequency_step_refused():
    # n_omega = 61: domega = 0.1 >= pi/60 = 0.0524 (period 63 s, window 120 s).
    fc = WaveForecast([WaveComponent(0.7, 1.0, 0.0)], horizon=600.0)
    with pytest.raises(ValueError, match="n_omega"):
        reconstruct_motion_irf(fc, RAO, n_omega=61)
    with pytest.raises(ValueError, match="n_omega"):
        motion_irf(RAO, "heave", tau_max=60.0, dtau=0.2, n_omega=2)
    # Threshold: 6*60/pi = 114.6, so n_omega - 1 = 115 is the smallest accepted step.
    motion_irf(RAO, "heave", tau_max=60.0, dtau=0.2, n_omega=116)
    with pytest.raises(ValueError, match="n_omega"):
        motion_irf(RAO, "heave", tau_max=60.0, dtau=0.2, n_omega=115)


@pytest.mark.parametrize("kw", [
    {"dofs": "heave"}, {"dofs": None}, {"dofs": (True,)}, {"dofs": (["heave"],)},
    {"transfer_tol": 0.0}, {"transfer_tol": 1.5}, {"transfer_tol": float("nan")},
    {"transfer_tol": True}, {"transfer_tol": np.bool_(True)}, {"transfer_tol": None},
    {"transfer_tol": "0.01"}, {"transfer_tol": 0.01j}, {"transfer_tol": np.timedelta64(1, "s")},
    {"omega_max": True, "dofs": ()}, {"n_omega": np.timedelta64(7001, "s"), "dofs": ()},
    {"dt": np.ma.masked},
], ids=repr)
def test_bad_options_refused_before_work(kw):
    fc = WaveForecast([WaveComponent(0.7, 1.0, 0.0)], horizon=200.0)
    with pytest.raises((TypeError, ValueError)):
        reconstruct_motion_irf(fc, RAO, **kw)


@pytest.mark.parametrize("ref", [(0.0, 0.0, 99.0), (), (0.0,)], ids=repr)
def test_bad_phase_reference_location_refused(ref):
    fc = WaveForecast([WaveComponent(0.7, 1.0, 0.0)], horizon=200.0,
                      phase_reference_location=ref)
    with pytest.raises(ValueError, match="phase_reference_location"):
        reconstruct_motion_irf(fc, RAO)


def test_numpy_integer_transfer_tol_and_dc_component_accepted():
    # The w = 0 bin: phase 0 gave 1.00062 against 1.0 on main, within 1 %.
    fc = WaveForecast([WaveComponent(0.0, 1.0, 0.0), WaveComponent(0.7, 1.0, 1.0)],
                      horizon=200.0)
    mf = reconstruct_motion_irf(fc, RAO, transfer_tol=np.int64(1))
    assert mf.metadata["transfer_tol"] == 1.0
    assert mf.metadata["transfer_error"] < 0.01


# After-merge read of #8139. The five quadrature nodes are multiples of pi/4,
# so only the independent component lookup can see a missing value at 1.5.
@pytest.mark.parametrize("missing_at", [1.5, 0.0], ids=["component", "quadrature"])
@pytest.mark.parametrize("hidden", [1.0, 2.0, 1 + 0j])
@pytest.mark.parametrize("analytic", [False, True], ids=["direct", "analytic"])
def test_masked_rao_refused_before_conversion(missing_at, hidden, analytic):
    def response(w, heading):
        return np.ma.array(hidden, mask=True) if w == missing_at else 1.0

    rao = (AnalyticRAO({"heave": response}) if analytic else
           SimpleNamespace(H=lambda dof, w, heading: response(w, heading)))
    fc = WaveForecast([WaveComponent(1.5, 1, 0)], horizon=8)
    with pytest.raises(ValueError, match="masked"):
        reconstruct_motion_irf(fc, rao, dt=1, tau_max=2, omega_max=math.pi, n_omega=5)


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.masked, np.nan, None,
                                  np.timedelta64(1, "ns"), np.datetime64("2026-01-01"),
                                  "1", "bad", complex(1, np.nan)], ids=repr)
def test_analytic_response_must_be_a_finite_number(bad):
    rao = AnalyticRAO({"heave": lambda w, heading: bad})
    with pytest.raises((TypeError, ValueError), match="RAO for heave"):
        rao.H("heave", np.int32(1), np.uint32(0))


@pytest.mark.parametrize("dof", [None, True, "bad"])
def test_analytic_unknown_dof_is_not_a_zero_transfer(dof):
    with pytest.raises(ValueError, match="dof"):
        RAO.H(dof, 1)


@pytest.mark.parametrize("w_bad", [1.5, 0.0])
@pytest.mark.parametrize("bad", [True, "1", np.timedelta64(1, "ns")], ids=repr)
def test_direct_response_cannot_coerce_to_unit_gain(w_bad, bad):
    rao = SimpleNamespace(H=lambda d, w, h: bad if w == w_bad else 1)
    fc = WaveForecast([WaveComponent(1.5, 1, 0)], horizon=8)
    with pytest.raises((TypeError, ValueError), match="RAO for heave"):
        reconstruct_motion_irf(fc, rao, dt=1, tau_max=2, omega_max=math.pi, n_omega=5)


@pytest.mark.parametrize("key", ["omega", "heading"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.array(1, mask=True),
                                  np.nan, None, np.timedelta64(1, "ns"),
                                  np.datetime64("2026-01-01"), 1j, "1", "bad"], ids=repr)
def test_analytic_coordinates_checked_even_for_absent_dof(key, bad):
    with pytest.raises((TypeError, ValueError), match=key):
        RAO.H("yaw", **{"omega": 1, key: bad})


@pytest.mark.parametrize("field", ["amplitude", "phase"])
@pytest.mark.parametrize("column", ["masked", "nan", "absent"])
def test_rao_grid_requires_every_heading_column(field, column):
    values = np.ma.ones((2, 2))
    if column == "absent":
        values = values[:, :1]
    else:
        values[:, 1] = np.ma.masked if column == "masked" else np.nan
    data = SimpleNamespace(amplitude=np.ones((2, 2)), phase=np.zeros((2, 2)))
    setattr(data, field, values)
    grid = SimpleNamespace(frequencies=[0, 1], headings=[0, 90], get_dof_data=lambda _: data)
    with pytest.raises(ValueError, match=field):
        GridRAO(grid, RAOSource.CANONICAL)


def test_irf_depth_refuses_time_ticks_as_metres():
    fc = WaveForecast([WaveComponent(1.5, 1, 0)], horizon=8, water_depth=np.timedelta64(80, "ns"))
    with pytest.raises((TypeError, ValueError), match="water_depth"):
        reconstruct_motion_irf(fc, RAO, dt=1, tau_max=2, omega_max=math.pi, n_omega=5, dofs=())


@pytest.mark.parametrize("field", ["omega_max", "n_omega", "half_window"])
def test_frequency_step_refuses_nan(field):
    with pytest.raises(ValueError, match=field):
        _check_omega_step(**{"omega_max": 6, "n_omega": 116, "half_window": 60, field: np.nan})


def test_frequency_step_requires_integer_count():
    with pytest.raises((TypeError, ValueError), match="n_omega"):
        _check_omega_step(6, np.array(116.0), 60)


def test_irf_requires_a_provider_even_without_dofs():
    fc = WaveForecast([WaveComponent(1.5, 1, 0)], horizon=8)
    with pytest.raises(TypeError, match="rao.H"):
        reconstruct_motion_irf(fc, None, dt=1, tau_max=2, omega_max=math.pi, n_omega=5, dofs=())


def test_component_cutoff_uses_sampled_half_window():
    # round(1.75 / 1) = 2. The unit transfer gives a unit centre tap,
    # so 1.5 rad/s passes below pi - pi/2 even though it exceeds pi - pi/1.75.
    rao = AnalyticRAO({"heave": lambda w, heading: np.int64(1)})
    options = dict(dt=np.int32(1), tau_max=1.75, omega_max=math.pi, n_omega=np.uint64(5))
    fc = WaveForecast([WaveComponent(1.5, 1, 0)], horizon=8)
    mf = reconstruct_motion_irf(fc, rao, **options)
    np.testing.assert_array_equal(mf.t, [2, 3, 4, 5, 6])
    np.testing.assert_allclose(mf.dof["heave"], np.cos(1.5 * mf.t), atol=1e-14)
    edge = WaveForecast([WaveComponent(math.pi / 2, 1, 0)], horizon=8)
    with pytest.raises(ValueError, match="omega_max - pi/T") as exc:
        reconstruct_motion_irf(edge, rao, **options)
    assert f"pi/T = {math.pi / 2} rad/s" in str(exc.value)
    assert "T = 2.0 s" in str(exc.value)


def test_frequency_step_limit_uses_sampled_half_window():
    # 120.48 steps round down to 120. pi/60.24 < 6/115 < pi/60 < 6/114.
    fc = WaveForecast([WaveComponent(0.7, 1, 0)], horizon=200)
    mf = reconstruct_motion_irf(fc, RAO, dt=0.5, tau_max=60.24, n_omega=116)
    assert mf.metadata["tau_max"] == 60
    with pytest.raises(ValueError, match="pi/T") as exc:
        motion_irf(RAO, "heave", dtau=0.5, tau_max=60.24, n_omega=115)
    assert f"pi/T = {math.pi / 60} rad/s" in str(exc.value)
    assert "T = 60.0 s" in str(exc.value)


def test_horizon_reports_full_sampled_window():
    fc = WaveForecast([WaveComponent(1.5, 1, 0)], horizon=3.5)
    with pytest.raises(ValueError, match=r"2\*T = 4.0 s"):
        reconstruct_motion_irf(fc, RAO, dt=1, tau_max=1.75, omega_max=math.pi, n_omega=5)

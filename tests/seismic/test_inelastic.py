"""Elastoplastic SDOF response (#1182), closed-form and limiting-case checks.

Expected values are analytical (energy balance) or come from the separately
tested linear integrator, never from the implementation under test.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.seismic.inelastic import (
    constant_ductility_spectrum,
    integrate_elastoplastic_sdof,
)
from digitalmodel.seismic.sdof import integrate_sdof
from digitalmodel.seismic.mdof import integrate_mdof


def _free(duration=3.0, dt=1e-4):
    t = np.arange(0.0, duration + 0.5 * dt, dt)
    return t, np.zeros_like(t)


def test_free_vibration_peak_matches_energy_balance():
    # Undamped, no ground motion, initial velocity v0. Elastic energy up to
    # yield is k*uy²/2; the rest, m*v0²/2 - k*uy²/2, is dissipated at force
    # fy = k*uy, so u_max = (v0²/(w²*uy) + uy)/2. With v0 = 2*w*uy the
    # ductility is (4 + 1)/2 = 2.5, then the system rings elastically about
    # the permanent set u_max - uy = 1.5*uy with amplitude uy.
    period, uy = 1.0, 0.01
    w = 2.0 * math.pi / period
    t, ag = _free()
    r = integrate_elastoplastic_sdof(
        t, ag, natural_period_s=period, yield_displacement_m=uy,
        initial_velocity_m_s=2.0 * w * uy,
    )
    assert r.ductility_demand == pytest.approx(2.5, rel=1e-3)
    assert r.relative_displacement_m.max() == pytest.approx(2.5 * uy, rel=1e-3)
    late = r.relative_displacement_m[t > 1.5]
    assert late.min() == pytest.approx(0.5 * uy, rel=2e-3)
    assert r.plastic_displacement_m[-1] == pytest.approx(1.5 * uy, rel=1e-3)


def test_restoring_force_never_exceeds_yield():
    period, uy = 0.5, 0.002
    t = np.arange(0.0, 10.0, 0.001)
    ag = 3.0 * np.sin(2.0 * math.pi / 0.7 * t)
    r = integrate_elastoplastic_sdof(
        t, ag, natural_period_s=period, yield_displacement_m=uy, damping_ratio=0.05
    )
    w2 = (2.0 * math.pi / period) ** 2
    assert np.max(np.abs(r.restoring_force_per_mass_m_s2)) <= w2 * uy * (1 + 1e-12)
    assert r.ductility_demand > 1.0
    # Equilibrium: u'' + 2*zeta*w*u' + fs/m = -ag at every sample.
    residual = (
        r.relative_acceleration_m_s2
        + 2.0 * 0.05 * math.sqrt(w2) * r.relative_velocity_m_s
        + r.restoring_force_per_mass_m_s2 + ag
    )
    assert np.max(np.abs(residual)) < 1e-9


def test_large_yield_reproduces_linear_integrator():
    t = np.arange(0.0, 5.0, 0.005)
    ag = np.sin(2.0 * math.pi * t) * np.exp(-0.2 * t)
    linear = integrate_sdof(t, ag, natural_period_s=0.8, damping_ratio=0.02)
    r = integrate_elastoplastic_sdof(
        t, ag, natural_period_s=0.8, yield_displacement_m=1e6, damping_ratio=0.02
    )
    np.testing.assert_allclose(
        r.relative_displacement_m, linear.relative_displacement_m, rtol=0, atol=1e-12
    )
    np.testing.assert_allclose(
        r.absolute_acceleration_m_s2, linear.absolute_acceleration_m_s2, rtol=0, atol=1e-9
    )
    assert r.ductility_demand < 1.0
    assert np.all(r.plastic_displacement_m == 0.0)


def test_numpy_integer_inputs_are_accepted():
    t = np.arange(0, 200, dtype=np.int32)
    ag = np.zeros(200, dtype=np.int32)
    r = integrate_elastoplastic_sdof(
        t, ag, natural_period_s=np.int32(20), yield_displacement_m=np.int64(1)
    )
    assert np.all(r.relative_displacement_m == 0.0)
    assert r.ductility_demand == 0.0


_BAD_VALUES = [
    True, np.bool_(True), float("nan"), None, 1 + 2j, "1.0",
    datetime.timedelta(seconds=1), datetime.datetime(2020, 1, 1),
    np.timedelta64(1, "s"),
]


@pytest.mark.parametrize("name", [
    "natural_period_s", "yield_displacement_m", "damping_ratio",
    "initial_displacement_m", "initial_velocity_m_s",
])
@pytest.mark.parametrize("bad", _BAD_VALUES, ids=repr)
def test_scalar_inputs_refuse_non_real(name, bad):
    t, ag = _free(0.1, 0.01)
    kwargs = dict(natural_period_s=1.0, yield_displacement_m=0.01)
    kwargs[name] = bad
    with pytest.raises((TypeError, ValueError)):
        integrate_elastoplastic_sdof(t, ag, **kwargs)


@pytest.mark.parametrize("name", ["natural_period_s", "yield_displacement_m"])
@pytest.mark.parametrize("bad", [0.0, -1.0, float("inf")])
def test_scalar_inputs_refuse_non_positive(name, bad):
    t, ag = _free(0.1, 0.01)
    kwargs = dict(natural_period_s=1.0, yield_displacement_m=0.01)
    kwargs[name] = bad
    with pytest.raises(ValueError):
        integrate_elastoplastic_sdof(t, ag, **kwargs)


def test_negative_damping_refused():
    t, ag = _free(0.1, 0.01)
    with pytest.raises(ValueError):
        integrate_elastoplastic_sdof(
            t, ag, natural_period_s=1.0, yield_displacement_m=0.01, damping_ratio=-0.01
        )


_BAD_ARRAYS = [
    [0.0, float("nan"), 0.0],
    [0.0, True, 0.0],
    [0.0, None, 0.0],
    [0.0, 1j, 0.0],
    ["0", "1", "2"],
    np.ma.masked_array([0.0, 1.0, 2.0], mask=[0, 1, 0]),
    np.array([0, 1, 2], dtype="timedelta64[s]"),
    np.array(["2020-01-01", "2020-01-02", "2020-01-03"], dtype="datetime64[D]"),
]


@pytest.mark.parametrize("which", ["time", "ground"])
@pytest.mark.parametrize("bad", _BAD_ARRAYS, ids=range(len(_BAD_ARRAYS)))
def test_array_inputs_refuse_non_real(which, bad):
    good = [0.0, 0.01, 0.02]
    t, ag = (bad, good) if which == "time" else (good, bad)
    with pytest.raises(ValueError):
        integrate_elastoplastic_sdof(
            t, ag, natural_period_s=1.0, yield_displacement_m=0.01
        )


@pytest.mark.parametrize("t", [
    [0.0], [0.0, 0.0, 0.0], [0.0, 0.01, 0.03], [[0.0, 0.01]],
])
def test_time_must_be_uniform_increasing_1d(t):
    with pytest.raises(ValueError):
        integrate_elastoplastic_sdof(
            t, np.zeros(np.size(t)), natural_period_s=1.0, yield_displacement_m=0.01
        )


def test_mismatched_lengths_refused():
    with pytest.raises(ValueError):
        integrate_elastoplastic_sdof(
            [0.0, 0.01, 0.02], [0.0, 0.0], natural_period_s=1.0, yield_displacement_m=0.01
        )


def test_inputs_not_modified():
    t, ag = _free(0.1, 0.01)
    ag[3] = 1.0
    t0, ag0 = t.copy(), ag.copy()
    integrate_elastoplastic_sdof(t, ag, natural_period_s=1.0, yield_displacement_m=1e-4)
    assert np.array_equal(t, t0) and np.array_equal(ag, ag0)


def _step(accel=2.0, duration=3.0, dt=1e-3):
    t = np.arange(round(duration / dt) + 1) * dt
    return t, np.full_like(t, accel)


@pytest.mark.parametrize("mu", [2.0, 4.0])
def test_constant_ductility_step_matches_energy_balance(mu):
    # Undamped step ag = A from rest: elastic peak u0 = 2A/w². Work A*um
    # equals k*uy²/2 + fy*(um - uy), so mu = fybar/(2*fybar - 1) and
    # fybar = mu/(2*mu - 1): 2/3 for mu = 2, 4/7 for mu = 4. Ay = fybar*2A.
    accel = 2.0
    t, ag = _step(accel)
    s = constant_ductility_spectrum(
        t, ag, [1.0], target_ductility=mu, damping_ratio=0.0
    )
    fybar = mu / (2.0 * mu - 1.0)
    assert s.strength_ratio[0] == pytest.approx(fybar, rel=2e-3)
    assert s.reduction_factor[0] == pytest.approx(1.0 / fybar, rel=2e-3)
    assert s.yield_pseudo_acceleration_m_s2[0] == pytest.approx(fybar * 2 * accel, rel=2e-3)
    assert s.elastic_sd_m[0] == pytest.approx(2 * accel / (2 * math.pi) ** 2, rel=1e-4)
    assert s.achieved_ductility[0] == pytest.approx(mu, rel=1e-6)


@pytest.mark.parametrize("mu", [1.0, 1.0 + 1e-12, 1.0 - 1e-12, np.int32(1)])
def test_unit_ductility_is_elastic_strength(mu):
    t, ag = _step()
    s = constant_ductility_spectrum(t, ag, [1.0], target_ductility=mu)
    assert s.strength_ratio[0] == 1.0 and s.reduction_factor[0] == 1.0
    assert s.target_ductility == 1.0


def test_returned_strength_is_largest_and_array_ends_match_single_runs():
    dt = 0.002
    t = np.arange(4000) * dt
    ag = 3.0 * np.sin(2 * math.pi / 0.7 * t) * np.exp(-0.3 * t)
    periods = [0.3, 0.7, 1.5]
    s = constant_ductility_spectrum(t, ag, periods, target_ductility=np.int32(3))
    for j, period in enumerate(periods):
        uy = s.yield_displacement_m[j]
        at = integrate_elastoplastic_sdof(
            t, ag, natural_period_s=period, yield_displacement_m=uy, damping_ratio=0.05
        ).ductility_demand
        above = integrate_elastoplastic_sdof(
            t, ag, natural_period_s=period, yield_displacement_m=uy * 1.001,
            damping_ratio=0.05,
        ).ductility_demand
        assert at == pytest.approx(3.0, rel=1e-6) and above < 3.0
    for j in (0, -1):
        one = constant_ductility_spectrum(t, ag, [periods[j]], target_ductility=3.0)
        assert one.strength_ratio[0] == s.strength_ratio[j]


def test_time_step_exactly_t_over_ten_is_accepted():
    dt = 0.01
    t = np.arange(301) * dt
    s = constant_ductility_spectrum(
        t, np.full_like(t, 1.0), [10 * 0.01], target_ductility=2.0, damping_ratio=0.0
    )
    assert s.strength_ratio[0] == pytest.approx(2.0 / 3.0, rel=2e-2)
    with pytest.raises(ValueError, match="T/10"):
        constant_ductility_spectrum(t, np.ones_like(t), [0.099], target_ductility=2.0)


_BAD_SCALARS = [True, np.bool_(True), None, 2 + 0j, "2", datetime.timedelta(1),
                np.datetime64("2020-01-01")]


@pytest.mark.parametrize("bad", _BAD_SCALARS)
@pytest.mark.parametrize("field", ["target_ductility", "damping_ratio",
                                   "min_strength_ratio", "grid_points"])
def test_constant_ductility_refuses_non_real_scalars(field, bad):
    t, ag = _step(duration=1.0)
    kwargs = {"target_ductility": 2.0, field: bad}
    with pytest.raises(TypeError):
        constant_ductility_spectrum(t, ag, [1.0], **kwargs)


@pytest.mark.parametrize("kwargs", [
    {"target_ductility": math.nan}, {"target_ductility": math.inf},
    {"target_ductility": 0.5}, {"damping_ratio": -0.01},
    {"damping_ratio": math.nan}, {"min_strength_ratio": 0.0},
    {"min_strength_ratio": 1.0}, {"grid_points": 1},
    {"target_ductility": 10.0, "min_strength_ratio": 0.9},
])
def test_constant_ductility_refuses_out_of_domain_scalars(kwargs):
    t, ag = _step(duration=1.0)
    with pytest.raises(ValueError):
        constant_ductility_spectrum(t, ag, [1.0], **{"target_ductility": 2.0, **kwargs})


@pytest.mark.parametrize("periods", [
    [], [math.nan], [-1.0], [0.0], [True], np.ma.masked_array([1.0], mask=[True]),
    [1 + 0j], np.array([1], dtype="timedelta64[s]"),
])
def test_constant_ductility_refuses_bad_periods(periods):
    t, ag = _step(duration=1.0)
    with pytest.raises((TypeError, ValueError)):
        constant_ductility_spectrum(t, ag, periods, target_ductility=2.0)


@pytest.mark.parametrize("ag_fill", [0.0, math.nan])
def test_constant_ductility_refuses_null_or_nan_record(ag_fill):
    t, ag = _step(duration=1.0)
    ag[:] = 0.0
    ag[-1] = ag_fill
    with pytest.raises(ValueError):
        constant_ductility_spectrum(t, ag, [1.0], target_ductility=2.0)


# Bilinear (post-yield stiffness) hysteresis. Expected values are closed-form
# energy balances or come from the linear and elastoplastic integrators.
def test_bilinear_first_peak_matches_energy_balance():
    # Undamped free vibration from v0 = 2*w*uy. Up to the first peak the
    # kinetic energy v0²/2 = 2*w²*uy² goes into w²*uy²/2 + w²*uy*d
    # + alpha*w²*d²/2, d = um - uy. With x = d/uy and alpha = 0.1:
    # 0.05*x² + x - 1.5 = 0, x = 10*(sqrt(1.3) - 1) = 1.401754, so
    # mu = 2.401754 (2.5 for alpha = 0).
    period, uy, alpha = 1.0, 0.01, 0.1
    w = 2.0 * math.pi / period
    t, ag = _free()
    r = integrate_elastoplastic_sdof(
        t, ag, natural_period_s=period, yield_displacement_m=uy,
        initial_velocity_m_s=2.0 * w * uy, post_yield_stiffness_ratio=alpha,
    )
    x = 10.0 * (math.sqrt(1.3) - 1.0)
    first = r.relative_displacement_m[t < 0.5]
    assert first.max() == pytest.approx((1.0 + x) * uy, rel=1e-3)
    assert r.ductility_demand == pytest.approx(1.0 + x, rel=1e-3)
    # Force at the first peak is fy + alpha*k*d = w²*uy*(1 + alpha*x).
    k_peak = int(np.argmax(first))
    assert r.restoring_force_per_mass_m_s2[k_peak] == pytest.approx(
        w * w * uy * (1.0 + alpha * x), rel=1e-3
    )


def test_force_stays_in_the_kinematic_band_and_balances():
    period, uy, alpha, zeta = 0.5, 0.002, 0.05, 0.05
    t = np.arange(10000) * 0.001
    ag = 3.0 * np.sin(2.0 * math.pi / 0.7 * t)
    r = integrate_elastoplastic_sdof(
        t, ag, natural_period_s=period, yield_displacement_m=uy,
        damping_ratio=zeta, post_yield_stiffness_ratio=alpha,
    )
    k = (2.0 * math.pi / period) ** 2
    u, fs = r.relative_displacement_m, r.restoring_force_per_mass_m_s2
    half = k * uy * (1.0 - alpha)
    assert np.all(np.abs(fs - alpha * k * u) <= half * (1 + 1e-12))
    assert r.ductility_demand > 1.0
    # Hardening lets the force pass fy, which the elastoplastic spring cannot.
    assert np.max(np.abs(fs)) > k * uy
    residual = (
        r.relative_acceleration_m_s2 + 2.0 * zeta * math.sqrt(k) * r.relative_velocity_m_s
        + fs + ag
    )
    assert np.max(np.abs(residual)) < 1e-9
    np.testing.assert_allclose(r.plastic_displacement_m, u - fs / k, rtol=0, atol=1e-15)


def test_alpha_one_reproduces_linear_integrator():
    t = np.arange(1000) * 0.005
    ag = 5.0 * np.sin(2.0 * math.pi * t) * np.exp(-0.2 * t)
    linear = integrate_sdof(t, ag, natural_period_s=0.8, damping_ratio=0.02)
    r = integrate_elastoplastic_sdof(
        t, ag, natural_period_s=0.8, yield_displacement_m=1e-4,
        damping_ratio=0.02, post_yield_stiffness_ratio=1.0,
    )
    assert r.ductility_demand > 10.0
    np.testing.assert_allclose(
        r.relative_displacement_m, linear.relative_displacement_m, rtol=0, atol=1e-12
    )


def test_alpha_zero_is_bit_identical_to_default():
    t = np.arange(4000) * 0.001
    ag = 3.0 * np.sin(2.0 * math.pi / 0.7 * t)
    kw = dict(natural_period_s=0.5, yield_displacement_m=0.002, damping_ratio=0.05)
    a = integrate_elastoplastic_sdof(t, ag, **kw)
    b = integrate_elastoplastic_sdof(t, ag, post_yield_stiffness_ratio=np.int32(0), **kw)
    assert np.array_equal(a.relative_displacement_m, b.relative_displacement_m)
    assert a.ductility_demand == b.ductility_demand


@pytest.mark.parametrize("edge, snapped", [
    (0.7 + 0.3, 1.0), (0.1 * 10, 1.0), (1.0 - 1e-12, 1.0),
    (0.3 - 0.1 - 0.2, 0.0), (np.float32(1.0), 1.0),
])
def test_alpha_values_on_the_edges_count_as_on_them(edge, snapped):
    t = np.arange(400) * 0.005
    ag = 5.0 * np.sin(2.0 * math.pi * t)
    kw = dict(natural_period_s=0.8, yield_displacement_m=1e-3)
    a = integrate_elastoplastic_sdof(t, ag, post_yield_stiffness_ratio=edge, **kw)
    b = integrate_elastoplastic_sdof(t, ag, post_yield_stiffness_ratio=snapped, **kw)
    np.testing.assert_allclose(a.relative_displacement_m, b.relative_displacement_m,
                               rtol=0, atol=1e-12)


_BAD_ALPHA = [
    True, np.bool_(False), float("nan"), float("inf"), None, 1 + 2j, "0.1",
    datetime.timedelta(seconds=1), datetime.datetime(2020, 1, 1),
    np.timedelta64(1, "s"), np.ma.masked, -0.01, 1.01,
]


@pytest.mark.parametrize("bad", _BAD_ALPHA, ids=repr)
def test_alpha_out_of_domain_refused(bad):
    t, ag = _free(0.1, 0.01)
    with pytest.raises((TypeError, ValueError)):
        integrate_elastoplastic_sdof(
            t, ag, natural_period_s=1.0, yield_displacement_m=0.01,
            post_yield_stiffness_ratio=bad,
        )
    with pytest.raises((TypeError, ValueError)):
        constant_ductility_spectrum(
            t, ag, [1.0], target_ductility=2.0, post_yield_stiffness_ratio=bad,
        )


@pytest.mark.parametrize("mu, alpha", [(2.0, 0.1), (4.0, 0.1), (4.0, 0.0)])
def test_bilinear_constant_ductility_matches_energy_balance(mu, alpha):
    # Undamped step ag = A from rest, u0 = 2A/w². At the first peak the work
    # A*um = w²*uy²/2 + w²*uy*d + alpha*w²*d²/2 with um = mu*uy, which gives
    # fybar = mu / (2*mu - 1 + alpha*(mu - 1)²): 2/3.1 = 0.645161 (mu 2) and
    # 4/7.9 = 0.506329 (mu 4) for alpha = 0.1; 4/7 for alpha = 0.
    accel = 2.0
    t = np.arange(3001) * 1e-3
    ag = np.full_like(t, accel)
    s = constant_ductility_spectrum(
        t, ag, [1.0], target_ductility=mu, damping_ratio=0.0,
        post_yield_stiffness_ratio=alpha,
    )
    fybar = mu / (2.0 * mu - 1.0 + alpha * (mu - 1.0) ** 2)
    assert s.strength_ratio[0] == pytest.approx(fybar, rel=2e-3)
    assert s.achieved_ductility[0] == pytest.approx(mu, rel=1e-6)


def test_resonant_ramps_yield():
    t = .02 * np.arange(101)
    w = 10 * np.pi
    ag = np.sin(w * t)
    # Ten cycles, with the triangular interpolation kernel's sinc² attenuation.
    psa = w * np.sinc(.1)**2
    for r in (integrate_sdof(t, ag, natural_period_s=.2),
              integrate_mdof(t, ag, mass_kg=[[1]], stiffness_n_m=[[w*w]])):
        assert float(r.relative_displacement_m.ravel()[-1]) * w*w == pytest.approx(psa, rel=.001)
    r = integrate_elastoplastic_sdof(t, ag, natural_period_s=.2,
                                     yield_displacement_m=.025, damping_ratio=0)
    assert r.ductility_demand == pytest.approx(1.0482, rel=.001)  # 64 subdivisions
    assert np.any(r.plastic_displacement_m)


def test_strongest_crossing():
    t = .01 * np.arange(501)
    ag = np.sin(8 * np.pi * t)
    s = constant_ductility_spectrum(t, ag, [.2], target_ductility=5)
    assert s.achieved_ductility[0] == pytest.approx(5, rel=1e-6)
    # A 64-substep scan on [0.15, 0.22] spaced by 0.000025 gives 0.1541.
    assert s.strength_ratio[0] == pytest.approx(.1541, rel=.001)
    assert s.yield_pseudo_acceleration_m_s2[0] == pytest.approx(.5711, rel=.001)
    direct = integrate_elastoplastic_sdof(t, ag, natural_period_s=.2, damping_ratio=.05,
                                         yield_displacement_m=s.yield_displacement_m[0])
    assert direct.ductility_demand == pytest.approx(5, rel=1e-6)


def test_scan_returns_the_strongest_crossing_on_a_fine_grid():
    # The returned strength is the largest at which mu = 5 is reached: no
    # strength between it and the elastic one reaches mu on a 2001-point grid.
    # An independent 64-substep integration crosses at Ay = 0.57117037 m/s2.
    from digitalmodel.seismic import inelastic
    t = .01 * np.arange(501)
    ag = np.sin(8*np.pi*t)
    s = constant_ductility_spectrum(t, ag, [.2], target_ductility=5)
    assert s.yield_pseudo_acceleration_m_s2[0] == pytest.approx(.57117037, rel=3e-5)
    u0 = s.elastic_sd_m[0]
    ratios = np.linspace(s.strength_ratio[0] * (1 + 1e-6), 1, 2001)
    demand = inelastic._response(ag, .01, .2, .05, ratios*u0, 0.) / (ratios*u0)
    assert demand.max() < 5


def _fine_newmark(ground, dt, period, zeta, uy, alpha, refine):
    """Independent check: main's one-step return mapping on refined ramps."""
    g = np.interp(np.arange((len(ground)-1)*refine + 1) / refine,
                  np.arange(len(ground)), ground)
    h = dt / refine
    w = 2*np.pi/period
    k, c, fy = w*w, 2*zeta*w, w*w*uy
    a_eff = 4/h**2 + 2*c/h
    x = v = up = peak = 0.
    a = -g[0]
    samples = [0.]
    for i in range(1, len(g)):
        u_pred, v_pred = x + h*v + .25*h*h*a, v + .5*h*a
        rhs = -g[i] - c*v_pred + a_eff*u_pred
        x = (rhs + k*up) / (a_eff + k)
        offset = k*(x - up) - alpha*k*x
        if abs(offset) > (1-alpha)*fy:
            side = (1-alpha)*np.copysign(fy, offset)
            x = (rhs - side) / (a_eff + alpha*k)
            up = x - (alpha*k*x + side)/k
        a = (x - u_pred) / (.25*h*h)
        v = v_pred + .5*h*a
        peak = max(peak, abs(x))
        if i % refine == 0:
            samples.append(x)
    return peak / uy, np.array(samples)


def test_yielding_history_matches_a_fine_independent_integration():
    # Round 3, point 1: the event-located exact branches agree with a
    # 1024-fold refined Newmark integration (phase error ~1e-8 rad).
    t = .02 * np.arange(101)
    ag = np.sin(10*np.pi*t)
    r = integrate_elastoplastic_sdof(t, ag, natural_period_s=.2, yield_displacement_m=.025)
    mu, history = _fine_newmark(ag, .02, .2, 0., .025, 0., 1024)
    assert r.ductility_demand == pytest.approx(mu, rel=1e-6)
    assert np.max(np.abs(r.relative_displacement_m - history)) < 1e-7


def test_linear_history_is_consistent_with_the_yield_decision():
    # Round 3, point 1: near resonance over 1200 cycles the response, the
    # yield decision and the ductility come from one phase-exact history.
    t = .005 * np.arange(12001)
    ag = .01 * np.sin(2*np.pi*1199.5*t/60)
    uy = .0015
    r = integrate_elastoplastic_sdof(t, ag, natural_period_s=.05, yield_displacement_m=uy)
    linear = integrate_sdof(t, ag, natural_period_s=.05)
    k = (2*np.pi/.05)**2
    assert r.ductility_demand < 1
    assert not np.any(r.plastic_displacement_m)
    assert np.max(np.abs(r.relative_displacement_m)) <= r.ductility_demand * uy
    assert np.max(np.abs(r.restoring_force_per_mass_m_s2)) <= k * uy
    assert np.max(np.abs(r.relative_displacement_m - linear.relative_displacement_m)) < 1e-9 * uy

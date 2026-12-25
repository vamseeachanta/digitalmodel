"""Bilinear (post-yield stiffness) SDOF hysteresis (#1182).

Expected values are closed-form energy balances or come from the separately
tested linear and elastoplastic integrators, never from the code under test.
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

ALPHA = "post_yield_stiffness_ratio"


def _free(duration=3.0, dt=1e-4):
    t = np.arange(round(duration / dt) + 1) * dt
    return t, np.zeros_like(t)


def test_first_peak_matches_energy_balance():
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
def test_values_on_the_edges_count_as_on_them(edge, snapped):
    t = np.arange(400) * 0.005
    ag = 5.0 * np.sin(2.0 * math.pi * t)
    kw = dict(natural_period_s=0.8, yield_displacement_m=1e-3)
    a = integrate_elastoplastic_sdof(t, ag, post_yield_stiffness_ratio=edge, **kw)
    b = integrate_elastoplastic_sdof(t, ag, post_yield_stiffness_ratio=snapped, **kw)
    np.testing.assert_allclose(a.relative_displacement_m, b.relative_displacement_m,
                               rtol=0, atol=1e-12)


_BAD = [
    True, np.bool_(False), float("nan"), float("inf"), None, 1 + 2j, "0.1",
    datetime.timedelta(seconds=1), datetime.datetime(2020, 1, 1),
    np.timedelta64(1, "s"), np.ma.masked, -0.01, 1.01,
]


@pytest.mark.parametrize("bad", _BAD, ids=repr)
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
def test_constant_ductility_step_matches_energy_balance(mu, alpha):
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

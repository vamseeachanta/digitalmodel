"""Elastoplastic SDOF response (#1182), closed-form and limiting-case checks.

Expected values are analytical (energy balance) or come from the separately
tested linear integrator, never from the implementation under test.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.seismic.inelastic import integrate_elastoplastic_sdof
from digitalmodel.seismic.sdof import integrate_sdof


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

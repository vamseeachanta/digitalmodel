"""Tests for roll damping extraction from forced-roll and decay histories."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.forced_roll_damping import (
    ForcedRollCase,
    ForcedRollDataError,
    decay_coefficients,
    forced_roll_coefficients,
)


def test_linear_damper_recovered_with_phase_offset_and_transient():
    omega, amp, b, a_eff = 0.9, 0.08, 3.5e8, 2.0e9
    t = np.linspace(0.0, 12 * 2 * math.pi / omega, 6001)
    phi = amp * np.sin(omega * t + 0.4)
    dphi = amp * omega * np.cos(omega * t + 0.4)
    ddphi = -amp * omega**2 * np.sin(omega * t + 0.4)
    moment = -b * dphi - a_eff * ddphi + 1e7 * np.exp(-t)  # decaying start-up
    res = forced_roll_coefficients(t, phi, moment, omega)
    assert res.damping == pytest.approx(b, rel=2e-3)
    assert res.amplitude == pytest.approx(amp, rel=1e-3)
    assert res.added_inertia() == pytest.approx(a_eff, rel=2e-3)
    assert res.cycles == 10


def test_quadratic_damper_linearised_by_equal_energy():
    omega, amp, b2 = 1.2, 0.1, 5.0e9
    t = np.linspace(0.0, 10 * 2 * math.pi / omega, 20001)
    phi = amp * np.sin(omega * t)
    dphi = amp * omega * np.cos(omega * t)
    moment = -b2 * np.abs(dphi) * dphi
    res = forced_roll_coefficients(t, phi, moment, omega)
    assert res.damping == pytest.approx(8 / (3 * math.pi) * b2 * omega * amp, rel=2e-3)


def test_pressure_and_viscous_parts_add_up():
    omega = 1.0
    t = np.linspace(0.0, 8 * 2 * math.pi, 4001)
    phi = 0.05 * np.sin(t)
    dphi = 0.05 * np.cos(t)
    pressure, viscous = -100.0 * dphi, -2.0 * dphi
    total = forced_roll_coefficients(t, phi, pressure + viscous, omega).damping
    parts = sum(forced_roll_coefficients(t, phi, m, omega).damping for m in (pressure, viscous))
    assert total == pytest.approx(parts)


def test_decay_fit_recovers_linear_plus_quadratic_damping():
    # Integrate phi'' + 2 zeta(phi_a) wn phi' + wn^2 phi = 0 with a quadratic term.
    wn, z1, b2 = 2 * math.pi / 1.2, 0.01, 0.15
    dt, n = 1e-3, 24000
    phi, v = math.radians(15.0), 0.0
    t, x = [], []
    for i in range(n):
        acc = -2 * z1 * wn * v - b2 * abs(v) * v - wn**2 * phi
        v += acc * dt
        phi += v * dt
        t.append(i * dt)
        x.append(phi)
    fit = decay_coefficients(t, x)
    # Equal energy: zeta_q = 8 b2 wn phi_a / (3 pi * 2 wn) = 4 b2 phi_a / (3 pi).
    assert fit.r == pytest.approx(z1, abs=1.5e-3)
    assert fit.s == pytest.approx(4 * b2 / (3 * math.pi), rel=0.1)
    assert fit.period == pytest.approx(1.2, rel=0.01)


def test_errors():
    t = np.linspace(0, 1, 100)
    with pytest.raises(ForcedRollDataError):
        forced_roll_coefficients(t, np.sin(t), np.sin(t), 1.0)
    with pytest.raises(ForcedRollDataError):
        forced_roll_coefficients(t[:10], t[:10], t[:10], 1.0)
    with pytest.raises(ForcedRollDataError):
        decay_coefficients(t, np.linspace(1, 0, 100))


def test_case_numbers_and_dynamic_mesh_dict():
    case = ForcedRollCase(beam=30.0, draft=5.0, roll_axis_height=2.0, amplitude=math.radians(5), period=8.46)
    assert case.bilge_lever == pytest.approx(math.hypot(15, 7))
    assert case.bilge_speed == pytest.approx(case.omega * math.radians(5) * math.hypot(15, 7))
    assert case.keulegan_carpenter == pytest.approx(2 * math.pi * math.radians(5) * math.hypot(15, 7) / 5)
    assert case.corner_cell() == pytest.approx(0.05)
    assert 0 < case.time_step() <= case.period / 400
    text = case.dynamic_mesh_dict()
    assert "oscillatingRotatingMotion" in text
    assert "(5 0 0)" in text
    assert "(0 0 2)" in text
    with pytest.raises(ForcedRollDataError):
        ForcedRollCase(30, 5, 2, math.radians(50), 8)


def test_constant_moment_does_not_bias_damping_between_samples():
    # 7.3 samples per unit phase: no sample falls on a cycle boundary.
    omega, b44, offset = 1.3, 0.7, 50.0
    t = np.arange(0.0, 30.0, 0.0371)
    roll = 0.1 * np.sin(omega * t)
    moment = offset - b44 * 0.1 * omega * np.cos(omega * t)
    assert forced_roll_coefficients(t, roll, moment, omega).damping == pytest.approx(b44, rel=2e-2)


def test_rounded_decay_extrema():
    t = np.arange(0, 60.01, 0.1)
    omega = 2 * math.pi / 10
    fit = decay_coefficients(t, np.round(10 * np.exp(-0.03*t) * np.cos(omega*t), 2))
    assert fit.period == pytest.approx(10, rel=0.005)
    assert fit.r == pytest.approx(0.03 / math.hypot(0.03, omega), rel=0.01)


def test_interrupted_harmonic_with_constant_moment():
    # The 0.6 s gap is below T/16 but biases a separate sine/cosine projection.
    t = np.delete(np.linspace(0, 60, 601), np.s_[300:305])
    omega = 2 * math.pi / 10
    result = forced_roll_coefficients(
        t, 0.1 * np.sin(omega*t), 1000 - 10 * omega * np.cos(omega*t), omega
    )
    assert result.damping == pytest.approx(10 / 0.1)


def test_stationary_roll():
    t = np.linspace(0, 60, 601)
    with pytest.raises(ForcedRollDataError, match="first-harmonic"):
        forced_roll_coefficients(t, np.full_like(t, 0.1), np.full_like(t, 50), math.pi / 5)


def test_adaptive_quadratic_damping_weights_elapsed_time():
    omega = math.pi / 5
    t = np.arange(1201) * 0.05
    t = t[(np.arange(len(t)) % 2 == 0) | (abs(np.cos(omega*t)) > 0.7)]
    v = 0.1 * omega * np.cos(omega*t)
    result = forced_roll_coefficients(t, 0.1 * np.sin(omega*t), -1875*v*abs(v), omega)
    # ITTC 7.5-02-07-04.5 rev. 02, eq. (26), also integral |cos|^3 / integral cos^2.
    expected = 1875 * 8 / (3 * math.pi) * 0.1 * omega
    assert result.damping == pytest.approx(expected, rel=1e-4)


def test_roll_fit_refuses_hidden_samples_and_invalid_scalars():
    t = np.linspace(0, 60, 601)
    roll = np.sin(t)
    moment = -np.cos(t)
    args = [t, roll, moment, np.int32(1), np.int32(2)]
    assert forced_roll_coefficients(*args).damping == pytest.approx(1)
    for bad in (True, np.bool_(True), np.ma.masked, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), None, np.nan, 1j, "1"):
        for i in range(len(args)):
            values = args.copy()
            if i < 3:
                values[i] = list(values[i])
                values[i][10] = bad
            else:
                values[i] = bad
            with pytest.raises(ForcedRollDataError):
                forced_roll_coefficients(*values)
    with pytest.raises(ForcedRollDataError):
        forced_roll_coefficients(t, roll, np.full_like(t, np.nan), 1)

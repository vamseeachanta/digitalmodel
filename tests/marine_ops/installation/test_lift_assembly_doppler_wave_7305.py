"""Doppler-shifted Airy wave on a uniform current at the lumped parts (#7305).

Comparator, written here without the code under test: for a wave of
absolute period T (at a fixed point) travelling along heading beta on a
uniform current U, the in-line current is V = U . (cos beta, sin beta) and
the wave number k solves (omega - k V)^2 = g k tanh(k d), omega = 2 pi / T,
g = 9.80665 m/s^2, on the branch sigma = omega - k V > 0. The orbital
velocity amplitude is sigma H/2 cosh(k(z+d))/sinh(kd) and the phase at a
fixed point is k x - omega t. The root is found here by bisection.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    airy_surface_elevation,
    assembly_lumped_hydrodynamics,
    assembly_wave_drag,
    assembly_wave_kinematics,
    doppler_airy_wave,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
G = 9.80665
H, T, D = 2.0, 8.0, 100.0


def _hand_k(period, depth, v):
    omega = 2.0 * math.pi / period

    def f(k):
        return (omega - k * v) ** 2 - G * k * math.tanh(k * depth)

    lo, hi = 1e-9, (omega / v * (1 - 1e-12)) if v > 0 else 10.0
    # first sign change from f(0+) > 0
    n = 4000
    prev = lo
    for i in range(1, n + 1):
        k = lo + (hi - lo) * i / n
        if f(k) <= 0:
            lo, hi = prev, k
            break
        prev = k
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        lo, hi = (mid, hi) if f(mid) > 0 else (lo, mid)
    return 0.5 * (lo + hi)


@pytest.mark.parametrize("current, heading, v", [
    ([1.0, 0.0, 0.0], 0.0, 1.0),        # following current
    ([-0.8, 0.0, 0.0], 0.0, -0.8),      # opposing current
    ([1.0, 1.0, 0.0], 45.0, math.sqrt(2.0)),
])
def test_wave_number_and_intrinsic_period_solve_the_doppler_relation(current, heading, v):
    shifted = doppler_airy_wave(H, T, D, current_m_s=current, heading_deg=heading)
    k = _hand_k(T, D, v)
    sigma = 2.0 * math.pi / T - k * v
    assert shifted["inline_current_m_s"] == pytest.approx(v, rel=1e-12)
    assert shifted["wave_number_rad_m"] == pytest.approx(k, rel=1e-9)
    assert shifted["intrinsic_period_s"] == pytest.approx(2.0 * math.pi / sigma, rel=1e-9)
    assert shifted["wave"].k == pytest.approx(k, rel=1e-9)
    assert shifted["wave"].period == pytest.approx(2.0 * math.pi / sigma, rel=1e-9)
    assert shifted["absolute_period_s"] == T
    # A following current lengthens the intrinsic period, an opposing one shortens it.
    assert (shifted["intrinsic_period_s"] > T) == (v > 0)


def test_no_current_and_cross_current_leave_the_wave_unshifted():
    still = doppler_airy_wave(H, T, D, current_m_s=[0.0, 0.0, 0.0])
    cross = doppler_airy_wave(H, T, D, current_m_s=[0.0, 1.2, 0.0], heading_deg=0.0)
    for shifted in (still, cross):
        assert shifted["intrinsic_period_s"] == pytest.approx(T, rel=1e-12)
        assert shifted["time_factor"] == pytest.approx(1.0, rel=1e-12)
        assert shifted["inline_current_m_s"] == pytest.approx(0.0, abs=1e-15)


def test_fixed_point_phase_runs_at_the_absolute_frequency():
    shifted = doppler_airy_wave(H, T, D, current_m_s=[1.0, 0.0, 0.0])
    k, omega = shifted["wave_number_rad_m"], 2.0 * math.pi / T
    for t in (0.0, 1.3, 5.7):
        eta = airy_surface_elevation(shifted["wave"], time_s=shifted["time_factor"] * t)
        for x in (0.0, 12.0, -30.0):
            assert eta(x, 0.0) == pytest.approx(0.5 * H * math.cos(k * x - omega * t),
                                                rel=1e-9, abs=1e-12)


def test_part_velocity_uses_the_intrinsic_frequency_and_drag_adds_the_current():
    current = [1.0, 0.0, 0.0]
    shifted = doppler_airy_wave(H, T, D, current_m_s=current, stretching="none")
    wave, t = shifted["wave"], shifted["time_factor"] * 0.9
    hydro = assembly_lumped_hydrodynamics(
        MANIFOLD, "Main Buoy", parent_depth_m=5.0,
        surface_elevation_m=airy_surface_elevation(wave, time_s=t))
    kin = assembly_wave_kinematics(hydro, wave, time_s=t)
    b = kin["by_part"]["Block B"]
    x, _, z = b["point_m"]
    k = _hand_k(T, D, 1.0)
    sigma = 2.0 * math.pi / T - k
    theta = k * x - 2.0 * math.pi / T * 0.9
    u = sigma * 0.5 * H * math.cosh(k * (z + D)) / math.sinh(k * D) * math.cos(theta)
    assert b["velocity_m_s"][0] == pytest.approx(u, rel=1e-9, abs=1e-12)
    drag = assembly_wave_drag(hydro, kin, current_m_s=shifted["current_m_s"])
    rel = drag["relative_velocity_by_part_m_s"]["Block B"]
    assert rel[0] == pytest.approx(u + 1.0, rel=1e-9)


@pytest.mark.parametrize("kwargs, match", [
    ({"current_m_s": [0.0, 0.0, 0.1]}, "vertical"),
    ({"current_m_s": [-20.0, 0.0, 0.0]}, "block"),
    ({"current_m_s": [math.nan, 0.0, 0.0]}, "current_m_s"),
    ({"current_m_s": [1.0, 0.0]}, "current_m_s"),
])
def test_refusals(kwargs, match):
    with pytest.raises(ValueError, match=match):
        doppler_airy_wave(H, T, D, **kwargs)

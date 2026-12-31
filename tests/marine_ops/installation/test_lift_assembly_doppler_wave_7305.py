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


@pytest.mark.parametrize("speed, expected", [
    (1.0, [-0.23861641582, 0.0, -0.33831721999]),
    (-0.8, [-0.23618614717, 0.0, -0.35772683935]),
])
def test_block_b_fixed_point_and_intrinsic_acceleration(speed, expected):
    # Assumed H, T, current and parent depth. Orcina F01 Manifold block (11.5e),
    # includes/08_buoys.yml (Block B) and 03_environment.yml (WaterDepth).
    # At t = 0.9 s, U = 1, k = 0.054479545, sigma = 0.730918618,
    # theta = 1.7 k - 0.9 omega = -0.614243121. At z = -6 m,
    # ax = omega sigma cosh(94 k) sin(theta) / sinh(100 k) = -0.2386164.
    # az = -omega sigma sinh(94 k) cos(theta) / sinh(100 k) = -0.3383172.
    shifted = doppler_airy_wave(H, T, D, current_m_s=[speed, 0, 0], stretching="none")
    wave, t = shifted["wave"], shifted["time_factor"] * 0.9
    hydro = assembly_lumped_hydrodynamics(
        MANIFOLD, "Main Buoy", parent_depth_m=5,
        surface_elevation_m=airy_surface_elevation(wave, time_s=t))
    b = assembly_wave_kinematics(hydro, wave, time_s=t)["by_part"]["Block B"]
    assert b["point_m"] == pytest.approx([1.7, -1.8, -6.0])
    assert b["fixed_point_acceleration_m_s2"] == pytest.approx(expected, rel=1e-9)
    omega = 2 * math.pi / T
    sigma = omega - speed * _hand_k(T, D, speed)
    assert b["acceleration_m_s2"] == pytest.approx([a * sigma / omega for a in expected], rel=1e-9)


def _linear_profile(depth):
    return [{"z_m": -depth, "velocity_m_s": [0, 0, 0]},
            {"z_m": 0, "velocity_m_s": [0, 1, 0]}]


def test_linear_shear_matches_published_effective_current():
    # Public benchmarks/hydrodynamics/cases.yaml, doppler-effective-current-linear-profile.
    # For k = 0.04154100063032464, d = 50, integration by parts gives
    # V = 1 - tanh(kd)/(2kd) = 0.7667158921. Set the absolute period
    # to 2 pi / (2 pi / 10 + k V) so this k solves the shifted dispersion.
    shifted = doppler_airy_wave(2, 9.517545340863933, 50, heading_deg=90,
                                current_profile=_linear_profile(50))
    assert shifted["inline_current_m_s"] == pytest.approx(0.7667158921, rel=1e-9)
    assert shifted["wave_number_rad_m"] == pytest.approx(0.04154100063032464, rel=1e-9)
    assert shifted["intrinsic_period_s"] == pytest.approx(10, rel=1e-9)
    assert "assumed" in shifted["method"]


def test_profile_drag_uses_local_current_and_fixed_point_derivative_matches_velocity():
    shifted = doppler_airy_wave(H, T, D, current_profile=_linear_profile(D),
                                heading_deg=45, stretching="none")
    wave = shifted["wave"]

    def snapshot(t):
        args = dict(heading_deg=45, time_s=shifted["time_factor"] * t)
        hydro = assembly_lumped_hydrodynamics(
            MANIFOLD, "Main Buoy", parent_depth_m=5,
            surface_elevation_m=airy_surface_elevation(wave, **args))
        return hydro, assembly_wave_kinematics(hydro, wave, **args)

    hydro, kin = snapshot(1.0)
    drag = assembly_wave_drag(hydro, kin, current_profile=shifted["current_profile"])
    assert drag["current_by_part_m_s"]["Block B"] == pytest.approx([0, 0.94, 0])
    dt = 1e-5
    left, right = [snapshot(t)[1]["by_part"]["Block B"]["velocity_m_s"]
                   for t in (1 - dt, 1 + dt)]
    derivative = [(after - before) / (2 * dt) for before, after in zip(left, right)]
    assert kin["by_part"]["Block B"]["fixed_point_acceleration_m_s2"] == pytest.approx(
        derivative, abs=1e-9)


def test_uniform_profile_matches_public_doppler_benchmark():
    # benchmarks/hydrodynamics/cases.yaml, doppler-following-current-T10-d50-U1.
    profile = [{"z_m": z, "velocity_m_s": [1, 0, 0]} for z in (0, -5, -50)]
    shifted = doppler_airy_wave(2, 10, 50, current_profile=profile)
    assert shifted["intrinsic_period_s"] == pytest.approx(10.63208135, rel=1e-9)
    assert shifted["wave_number_rad_m"] == pytest.approx(0.03735377966, rel=1e-9)


@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, "1"])
def test_invalid_doppler_numbers(bad):
    for key in ("height_m", "depth_m", "period_s", "heading_deg", "current_m_s"):
        kwargs = dict(height_m=H, period_s=T, depth_m=D, current_m_s=[1, 0, 0])
        kwargs[key] = bad
        with pytest.raises(ValueError, match=key):
            doppler_airy_wave(**kwargs)
    for key, value in [("z_m", bad), ("velocity_m_s", [bad, 0, 0]), ("velocity_m_s", bad)]:
        profile = _linear_profile(D)
        profile[0][key] = value
        with pytest.raises(ValueError, match=key):
            doppler_airy_wave(H, T, D, current_profile=profile)


@pytest.mark.parametrize("kwargs, match", [
    ({"current_profile": _linear_profile(80)}, "seabed"),
    ({"current_profile": _linear_profile(0)}, "same depth"),
    ({"current_profile": _linear_profile(D), "current_m_s": [1, 0, 0]}, "both"),
    ({"current_profile": [{"z_m": 0, "velocity_m_s": [0, 0, 1]},
                          {"z_m": -D, "velocity_m_s": [0, 0, 0]}]}, "vertical"),
    ({"current_profile": [{"z_m": 0, "velocity_m_s": [-20, 0, 0]},
                          {"z_m": -D, "velocity_m_s": [-10, 0, 0]}]}, "block"),
])
def test_doppler_profile_limits(kwargs, match):
    with pytest.raises(ValueError, match=match):
        doppler_airy_wave(H, T, D, **kwargs)


@pytest.mark.parametrize("height, period, depth", [(0, T, D), (H, -1, D), (H, T, 0), (50, T, D)])
def test_invalid_or_breaking_wave(height, period, depth):
    with pytest.raises(ValueError):
        doppler_airy_wave(height, period, depth, current_m_s=[0, 0, 0])


def test_two_slopes_match_independent_depth_integration():
    # Assumed surface jet over a reversing current. Integrate the original
    # kernel directly, independently of the production slope formula.
    from scipy.integrate import quad

    profile = [{"z_m": z, "velocity_m_s": [u, 0, 0]}
               for z, u in [(0, 1.5), (-D, 0.5), (-2, -0.3)]]
    result = doppler_airy_wave(H, T, D, current_profile=profile)
    k = result["wave_number_rad_m"]

    def integrand(z):
        speed = 1.5 + 0.9 * z if z >= -2 else -0.3 - 0.8 * (z + 2) / 98
        return 2 * k * speed * math.cosh(2 * k * (D + z)) / math.sinh(2 * k * D)

    mean, _ = quad(integrand, -D, 0, points=[-2])
    assert result["inline_current_m_s"] == pytest.approx(mean, abs=1e-11)
    assert 2 * math.pi / T - k * mean == pytest.approx(
        math.sqrt(G * k * math.tanh(k * D)), rel=1e-10)


def test_still_water_quarter_phase_matches_public_acceleration_benchmark():
    # benchmarks/hydrodynamics/cases.yaml, airy-acceleration-quarter-phase.
    # DNV-RP-C205 (October 2010) Sec. 3.2.2 Table 3-1. At z=0, theta=pi/2,
    # ax = (2 pi / 10)^2 x 2 / tanh(50 k) = 0.8147561077 m/s^2.
    wave = doppler_airy_wave(4, 10, 50, current_m_s=[0, 0, 0], stretching="none")["wave"]
    hydro = {"parent": "assumed", "parent_depth_m": 0, "water_depth_m": 50,
             "surface_elevation_by_part": {"point": 0},
             "lumped_drag_parts": [{"name": "point", "load_point_m": [0, 0, 0],
                                    "proportion_wet": 0.5}]}
    part = assembly_wave_kinematics(hydro, wave, time_s=-2.5)["by_part"]["point"]
    assert part["fixed_point_acceleration_m_s2"] == pytest.approx(
        [0.8147561077, 0, 0], rel=1e-9, abs=1e-12)
    assert part["acceleration_m_s2"] == part["fixed_point_acceleration_m_s2"]


def test_refuse_a_different_direction_after_projecting_current():
    wave = doppler_airy_wave(H, T, D, current_m_s=[1, 0, 0])["wave"]
    with pytest.raises(ValueError, match="heading_deg"):
        airy_surface_elevation(wave, heading_deg=90)(0, 0)


def test_opposing_profile_solves_the_coupled_relation_before_declaring_blocking():
    # The second reader's repro: H 0.5 m, T 4 s, d 20 m, opposing current
    # -1 m/s at z = 0 and -2 m/s from z = -2 m to the seabed. The effective
    # current at the still-water k blocks a uniform solve, but the coupled
    # relation sigma(k) = omega - k V(k) = sqrt(g k tanh(kd)) has a root.
    # Comparator: V(k) from Gauss-Legendre quadrature of the original kernel
    # on each segment, root by bisection of the first sign change from k = 0+.
    import numpy as np

    d, period = 20.0, 4.0
    omega = 2 * math.pi / period
    x, w = np.polynomial.legendre.leggauss(64)

    def mean(k):
        total = 0.0
        for top, bottom, u_top, u_bottom in [(0, -2, -1, -2), (-2, -d, -2, -2)]:
            z = 0.5 * (top - bottom) * x + 0.5 * (top + bottom)
            u = u_top + (u_bottom - u_top) * (z - top) / (bottom - top)
            kern = 2 * k * np.cosh(2 * k * (z + d)) / np.sinh(2 * k * d)
            total += 0.5 * (top - bottom) * float(np.sum(w * u * kern))
        return total

    def g(k):
        return omega - k * mean(k) - math.sqrt(G * k * math.tanh(k * d))

    grid = [1e-6 * 1.01 ** i for i in range(2000)]
    lo = next(a for a, b in zip(grid, grid[1:]) if g(b) <= 0)
    hi = lo * 1.01
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        lo, hi = (mid, hi) if g(mid) > 0 else (lo, mid)
    k = 0.5 * (lo + hi)
    v = mean(k)
    profile = [{"z_m": z, "velocity_m_s": [u, 0, 0]} for z, u in [(0, -1), (-2, -2), (-20, -2)]]
    result = doppler_airy_wave(0.5, period, d, current_profile=profile)
    assert k == pytest.approx(0.5709799651, rel=1e-9)
    assert v == pytest.approx(-1.3932344404, rel=1e-9)
    assert result["wave_number_rad_m"] == pytest.approx(k, rel=1e-9)
    assert result["inline_current_m_s"] == pytest.approx(v, rel=1e-9)
    assert result["intrinsic_period_s"] == pytest.approx(2.655272489, rel=1e-9)


def test_method_cites_wheeler_stretching_in_section_3_3_3():
    # DNV-RP-C205 (October 2010): Stokes theory is Sec. 3.2.3; Wheeler
    # stretching is Secs. 3.3.3.1-3.3.3.2, which recommend nonlinear input.
    wave = doppler_airy_wave(4, 10, 50, current_m_s=[0, 0, 0])["wave"]
    hydro = {"parent": "assumed", "parent_depth_m": 0, "water_depth_m": 50,
             "surface_elevation_by_part": {"point": 0},
             "lumped_drag_parts": [{"name": "point", "load_point_m": [0, 0, -1],
                                    "proportion_wet": 1}]}
    method = assembly_wave_kinematics(hydro, wave, time_s=-2.5)["method"]
    assert "Wheeler stretching Section 3.3.3.1, with Section 3.3.3.2," in method
    assert "3.2.3" not in method
    assert "assumption" in method

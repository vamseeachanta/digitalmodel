"""Current-profile lock-in screen and power-law reference depth (#4274 items 7, 20).

Velocity scale from a hand calculation, independent of the frequency
calculator. Pinned-pinned Euler-Bernoulli beam: y = sin(pi x / L) satisfies
EI d4y/dx4 + m d2y/dt2 = 0 and both pinned end conditions, so

    f_1 = (pi / (2 L**2)) * sqrt(E I / m),  m = rho_s A + Ca rho_w pi D**2 / 4

L = 50 m, D = 0.5 m, t = 0.02 m, E = 207 GPa, rho_s = 7850 kg/m3,
Ca = 1.0, rho_w = 1025 kg/m3. A reduced velocity Vr corresponds to the
current U = Vr f_1 D. The profile-algorithm tests pass the band [4, 8]
explicitly (the C205 wind exposed band); the screen's default is [3, 16] (#5287).
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.viv_analysis.models import (
    BoundaryCondition,
    CurrentProfile,
    CurrentProfileType,
    FluidProperties,
    MaterialProperties,
    TubularMember,
)
from digitalmodel.subsea.viv_analysis.screening import VIVScreening

L, D, T = 50.0, 0.5, 0.02
E, RHO_S, RHO_W, CA = 207e9, 7850.0, 1025.0, 1.0
BAND = dict(vr_min=4.0, vr_max=8.0)


def _hand_f1() -> float:
    d_i = D - 2 * T
    area = math.pi / 4 * (D**2 - d_i**2)
    inertia = math.pi / 64 * (D**4 - d_i**4)
    mass = RHO_S * area + CA * RHO_W * math.pi * D**2 / 4
    return math.pi / (2 * L**2) * math.sqrt(E * inertia / mass)


F1 = _hand_f1()


def _u(vr: float) -> float:
    return vr * F1 * D


@pytest.fixture
def member():
    return TubularMember(
        name="pinned", length=L, outer_diameter=D, wall_thickness=T,
        material=MaterialProperties(youngs_modulus=207000.0, density=RHO_S),
        boundary_condition=BoundaryCondition.PINNED_PINNED,
    )


@pytest.fixture
def screen():
    return VIVScreening(FluidProperties(density=RHO_W, added_mass_coefficient=CA))


def test_hand_frequency_matches_screen(member, screen):
    result = screen.screen_member(member, _u(6.0))
    assert result.natural_frequency == pytest.approx(F1, rel=1e-9)
    assert result.reduced_velocity == pytest.approx(6.0, rel=1e-9)


def test_linear_profile_crossing_band_is_lock_in(member, screen):
    # Audit reproduction: Vr from 5 at the top to 10 at the bottom. The
    # maximum alone (10) is outside the band; the top 60 % is inside it.
    profile = CurrentProfile(
        CurrentProfileType.LINEAR, surface_velocity=_u(5.0),
        velocity_gradient=(_u(10.0) - _u(5.0)) / L,
    )
    result = screen.screen_with_current_profile(member, profile, **BAND)
    assert result.lock_in_status == "lock-in"
    assert 4.0 <= result.reduced_velocity <= 8.0
    details = result.details["current_profile_screen"]
    (start, end), = details["lock_in_depth_intervals"]
    assert start == pytest.approx(0.0, abs=1e-9)
    assert end == pytest.approx(0.6 * L, rel=1e-9)  # Vr = 8 at (8-5)/(10-5) L
    assert details["reduced_velocity_range"] == pytest.approx((5.0, 10.0), rel=1e-9)


def test_custom_peak_between_samples_is_lock_in(member, screen):
    # Vr 2 at 24 m and 26 m, 6 at 25 m: inside [4, 8] from 24.5 m to 25.5 m.
    profile = CurrentProfile(
        CurrentProfileType.CUSTOM, surface_velocity=_u(2.0),
        depths=[0.0, 24.0, 25.0, 26.0, 50.0],
        velocities=[_u(2.0), _u(2.0), _u(6.0), _u(2.0), _u(2.0)],
    )
    result = screen.screen_with_current_profile(member, profile, **BAND)
    assert result.lock_in_status == "lock-in"
    (start, end), = result.details["current_profile_screen"]["lock_in_depth_intervals"]
    assert (start, end) == pytest.approx((24.5, 25.5), rel=1e-9)


def test_custom_knot_touching_band_edge_is_lock_in(member, screen):
    # An exact interior extremum at the inclusive edge Vr = 4. The edge speed
    # is built from the screen's own f_n*D so that it is exactly 4 in floating
    # point; test_hand_frequency_matches_screen checks f_n against the hand value.
    scale = screen.screen_member(member, 1.0).natural_frequency * D
    profile = CurrentProfile(
        CurrentProfileType.CUSTOM, surface_velocity=2.0 * scale,
        depths=[24.0, 25.0, 26.0],
        velocities=[2.0 * scale, 4.0 * scale, 2.0 * scale],
    )
    result = screen.screen_with_current_profile(member, profile, **BAND)
    assert result.lock_in_status == "lock-in"
    assert result.reduced_velocity == 4.0
    assert result.details["current_profile_screen"]["lock_in_depth_intervals"] == [(25.0, 25.0)]


def test_default_band_locks_whole_linear_profile_5287(member, screen):
    # Vr 5 to 10 lies inside the default [3, 16] over the whole length.
    profile = CurrentProfile(
        CurrentProfileType.LINEAR, surface_velocity=_u(5.0),
        velocity_gradient=(_u(10.0) - _u(5.0)) / L,
    )
    result = screen.screen_with_current_profile(member, profile)
    assert result.lock_in_status == "lock-in"
    (start, end), = result.details["current_profile_screen"]["lock_in_depth_intervals"]
    assert (start, end) == pytest.approx((0.0, L), rel=1e-9)


def test_default_band_flags_power_law_surface_point_5287(member, screen):
    # Surface Vr = 10 is outside [4, 8] but inside the default [3, 16].
    profile = CurrentProfile(
        CurrentProfileType.POWER_LAW, surface_velocity=_u(10.0),
        reference_depth=500.0, power_exponent=1.0,
    )
    result = screen.screen_with_current_profile(member, profile)
    assert result.lock_in_status == "lock-in"
    assert result.reduced_velocity == pytest.approx(10.0, rel=1e-9)


def test_power_law_surface_point_screened_separately(member, screen):
    # Surface Vr = 10; below the surface V = Vs (z / 500)**1 <= 0.1 Vs, Vr <= 1.
    # No attained velocity is in [4, 8]; the nearest is the surface value 10.
    profile = CurrentProfile(
        CurrentProfileType.POWER_LAW, surface_velocity=_u(10.0),
        reference_depth=500.0, power_exponent=1.0,
    )
    result = screen.screen_with_current_profile(member, profile, **BAND)
    assert result.lock_in_status != "lock-in"
    assert result.reduced_velocity == pytest.approx(10.0, rel=1e-9)
    assert result.details["current_profile_screen"]["lock_in_depth_intervals"] == []


def test_power_law_reaching_band_near_surface_is_lock_in(member, screen):
    # Reference depth 1 m, exponent 1: Vr = 10 z, inside [4, 8] for 0.4-0.8 m.
    profile = CurrentProfile(
        CurrentProfileType.POWER_LAW, surface_velocity=_u(10.0),
        reference_depth=1.0, power_exponent=1.0,
    )
    result = screen.screen_with_current_profile(member, profile, **BAND)
    assert result.lock_in_status == "lock-in"
    (start, end), = result.details["current_profile_screen"]["lock_in_depth_intervals"]
    assert (start, end) == pytest.approx((0.4, 0.8), rel=1e-9)


def test_profile_below_band_reports_nearest_value(member, screen):
    profile = CurrentProfile(
        CurrentProfileType.LINEAR, surface_velocity=_u(1.0),
        velocity_gradient=(_u(2.0) - _u(1.0)) / L,
    )
    result = screen.screen_with_current_profile(member, profile, **BAND)
    assert result.lock_in_status == "safe"
    assert result.reduced_velocity == pytest.approx(2.0, rel=1e-9)
    assert result.details["lock_in_margin"] == pytest.approx(-2.0, rel=1e-9)


@pytest.mark.parametrize("bad", [math.inf, math.nan, -0.1])
def test_invalid_custom_speed_rejected(member, screen, bad):
    profile = CurrentProfile(
        CurrentProfileType.CUSTOM, surface_velocity=_u(10.0),
        depths=[0.0, 50.0], velocities=[_u(10.0), bad],
    )
    with pytest.raises(ValueError, match="velocit"):
        screen.screen_with_current_profile(member, profile, **BAND)


def test_linear_profile_reaching_negative_speed_rejected(member, screen):
    profile = CurrentProfile(
        CurrentProfileType.LINEAR, surface_velocity=0.1, velocity_gradient=-0.01,
    )
    with pytest.raises(ValueError, match="velocit"):
        screen.screen_with_current_profile(member, profile, **BAND)


def test_unordered_custom_depths_rejected(member, screen):
    profile = CurrentProfile(
        CurrentProfileType.CUSTOM, surface_velocity=0.1,
        depths=[10.0, 0.0], velocities=[0.1, 0.2],
    )
    with pytest.raises(ValueError, match="depths"):
        screen.screen_with_current_profile(member, profile, **BAND)


# --- item 20: power-law reference depth -----------------------------------

def test_power_law_returns_reference_speed_at_reference_depth():
    profile = CurrentProfile(
        CurrentProfileType.POWER_LAW, surface_velocity=1.0,
        reference_depth=0.25, power_exponent=0.143,
    )
    assert profile.velocity_at_depth(0.25) == pytest.approx(1.0, rel=1e-12)
    assert profile.velocity_at_depth(0.5) == pytest.approx(2.0**0.143, rel=1e-12)


def test_power_law_zero_reference_depth_keeps_one_metre_convention():
    profile = CurrentProfile(
        CurrentProfileType.POWER_LAW, surface_velocity=1.0, power_exponent=0.143,
    )
    assert profile.velocity_at_depth(1.0) == pytest.approx(1.0, rel=1e-12)
    assert profile.velocity_at_depth(4.0) == pytest.approx(4.0**0.143, rel=1e-12)


@pytest.mark.parametrize("bad", [-1.0, math.nan, math.inf])
def test_power_law_invalid_reference_depth_rejected(bad):
    profile = CurrentProfile(
        CurrentProfileType.POWER_LAW, surface_velocity=1.0, reference_depth=bad,
    )
    with pytest.raises(ValueError, match="reference_depth"):
        profile.velocity_at_depth(2.0)

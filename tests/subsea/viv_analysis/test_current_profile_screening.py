"""Current-profile screening checks the whole profile range against the
finite lock-in band (#4274 item 7).

Each case sets a linear profile in reduced-velocity units of the member's
own first-mode frequency, V = V_r * f_n * D, so the expected disposition
follows from the band [4, 8] alone.
"""
import pytest

from digitalmodel.viv_analysis import (
    BoundaryCondition,
    CurrentProfile,
    CurrentProfileType,
    FluidProperties,
    MaterialProperties,
    TubularMember,
    VIVScreening,
)


@pytest.fixture
def member():
    return TubularMember(
        name="ProfileRiser",
        length=50.0,
        outer_diameter=0.5,
        wall_thickness=0.025,
        material=MaterialProperties(youngs_modulus=207000.0, density=7850.0),
        boundary_condition=BoundaryCondition.PINNED_PINNED,
    )


@pytest.fixture
def screening():
    return VIVScreening(fluid=FluidProperties())


def _linear_profile(screening, member, vr_top, vr_bottom):
    f_n = screening.freq_calc.calculate_natural_frequency(
        member, mode=1, include_added_mass=True
    ).frequency
    scale = f_n * member.outer_diameter
    return CurrentProfile(
        profile_type=CurrentProfileType.LINEAR,
        surface_velocity=vr_top * scale,
        velocity_gradient=(vr_bottom - vr_top) * scale / member.length,
    ), scale


def test_profile_crossing_band_reports_lock_in(screening, member):
    """V_r from 5 to 10: the maximum (10) is 2 above the band, but the
    profile passes through V_r 5 to 8, so lock-in governs. Before the fix
    the screen used the maximum and returned 'safe'."""
    profile, scale = _linear_profile(screening, member, 5.0, 10.0)
    result = screening.screen_with_current_profile(member, profile)
    assert result.lock_in_status == "lock-in"
    assert result.is_susceptible is True
    assert result.reduced_velocity == pytest.approx(6.0, rel=1e-9)
    v_lo, v_hi = result.details["profile_velocity_range"]
    assert v_lo == pytest.approx(5.0 * scale, rel=1e-9)
    assert v_hi == pytest.approx(10.0 * scale, rel=1e-9)


def test_profile_below_band_screens_its_maximum(screening, member):
    """V_r from 1 to 2: entirely below the band, so the maximum governs
    (V_r = 2, margin 2, safety factor 4 / 2 = 2)."""
    profile, _ = _linear_profile(screening, member, 1.0, 2.0)
    result = screening.screen_with_current_profile(member, profile)
    assert result.reduced_velocity == pytest.approx(2.0, rel=1e-9)
    assert result.lock_in_status == "safe"
    assert result.safety_factor == pytest.approx(2.0, rel=1e-9)


def test_profile_above_band_screens_its_minimum(screening, member):
    """V_r from 8.5 to 12: entirely above the band, so the lowest speed is
    nearest to it (V_r = 8.5, 0.5 above the upper bound: marginal)."""
    profile, _ = _linear_profile(screening, member, 12.0, 8.5)
    result = screening.screen_with_current_profile(member, profile)
    assert result.reduced_velocity == pytest.approx(8.5, rel=1e-9)
    assert result.lock_in_status == "marginal"

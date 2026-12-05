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


def test_crossing_profile_reports_lock_in_depths(screening, member):
    """V_r 5 at the top to 10 at 50 m enters the band at the top and leaves
    it at V_r 8, which is 3/5 of the way down: 0 to 30 m."""
    profile, _ = _linear_profile(screening, member, 5.0, 10.0)
    result = screening.screen_with_current_profile(member, profile)
    (interval,) = result.details["lock_in_depth_intervals"]
    assert interval == pytest.approx((0.0, 30.0), abs=1e-9)


def test_custom_profile_peak_between_samples_reports_lock_in(screening, member):
    """Custom knots V_r 2 at 24 m, 6 at 25 m, 2 at 26 m (2 elsewhere). The
    peak lies between the old 20 equally spaced samples, which returned
    'safe'. Lock-in from V_r 4: enters at 24.5 m, leaves at 25.5 m."""
    _, scale = _linear_profile(screening, member, 1.0, 1.0)
    profile = CurrentProfile(
        profile_type=CurrentProfileType.CUSTOM,
        surface_velocity=2.0 * scale,
        depths=[24.0, 25.0, 26.0],
        velocities=[2.0 * scale, 6.0 * scale, 2.0 * scale],
    )
    result = screening.screen_with_current_profile(member, profile)
    assert result.lock_in_status == "lock-in"
    assert result.reduced_velocity == pytest.approx(6.0, rel=1e-9)
    (interval,) = result.details["lock_in_depth_intervals"]
    assert interval == pytest.approx((24.5, 25.5), abs=1e-9)


def _power_law(scale, reference_depth):
    # V(0) = V_r 10 at the surface; below it V_r 10 * z / z_ref (exponent 1).
    return CurrentProfile(
        profile_type=CurrentProfileType.POWER_LAW,
        surface_velocity=10.0 * scale,
        reference_depth=reference_depth,
        power_exponent=1.0,
    )


def test_power_law_does_not_bridge_the_surface_jump(screening, member):
    """z_ref 500 m: submerged V_r is at most 10 * 50 / 500 = 1, and the surface
    point is 10. No depth reaches the band; the old screen bridged 1 to 10
    and reported lock-in at V_r 6."""
    _, scale = _linear_profile(screening, member, 1.0, 1.0)
    result = screening.screen_with_current_profile(member, _power_law(scale, 500.0))
    assert result.lock_in_status != "lock-in"
    assert result.reduced_velocity == pytest.approx(10.0, rel=1e-9)
    assert result.details["lock_in_depth_intervals"] == []


def test_power_law_reaching_band_below_surface_reports_lock_in(screening, member):
    """z_ref 1 m: V_r = 10 z below the surface, so V_r 4 to 8 at 0.4 to 0.8 m.
    The old screen saw only the sampled 10 and above and returned 'safe'."""
    _, scale = _linear_profile(screening, member, 1.0, 1.0)
    result = screening.screen_with_current_profile(member, _power_law(scale, 1.0))
    assert result.lock_in_status == "lock-in"
    assert result.reduced_velocity == pytest.approx(6.0, rel=1e-9)
    (interval,) = result.details["lock_in_depth_intervals"]
    assert interval == pytest.approx((0.4, 0.8), abs=1e-9)

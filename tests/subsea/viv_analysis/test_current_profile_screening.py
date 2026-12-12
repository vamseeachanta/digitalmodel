"""Current-profile screening checks the whole profile range against the
finite lock-in band (#4274 item 7).

Profile currents use an independent first-mode frequency for the pinned
beam, so a frequency error in screening changes the predicted crossings.
"""
import numpy as np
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


# Pinned beam: f1 = pi / (2 L^2) * sqrt(EI / m), with steel and added mass in kg/m.
# L = 50 m, OD/ID = 0.50/0.45 m, E = 207 GPa, densities = 7850/1025 kg/m^3, Ca = 1.
PINNED_FREQUENCY_HZ = 0.41772712275
SPEED_PER_UNIT_VR = PINNED_FREQUENCY_HZ * 0.5  # f1 * OD, in m/s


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


def _linear_profile(member, vr_top, vr_bottom):
    return CurrentProfile(
        profile_type=CurrentProfileType.LINEAR,
        surface_velocity=vr_top * SPEED_PER_UNIT_VR,
        velocity_gradient=(vr_bottom - vr_top) * SPEED_PER_UNIT_VR / member.length,
    )


def test_profile_crossing_band_reports_lock_in(screening, member):
    """V_r from 5 to 10: the maximum (10) is 2 above the band, but the
    profile passes through V_r 5 to 8, so lock-in governs. Before the fix
    the screen used the maximum and returned 'safe'."""
    profile = _linear_profile(member, 5.0, 10.0)
    result = screening.screen_with_current_profile(member, profile)
    assert result.lock_in_status == "lock-in"
    assert result.is_susceptible is True
    assert result.reduced_velocity == pytest.approx(6.0, rel=1e-9)
    v_lo, v_hi = result.details["profile_velocity_range"]
    assert v_lo == pytest.approx(5.0 * SPEED_PER_UNIT_VR, rel=1e-9)
    assert v_hi == pytest.approx(10.0 * SPEED_PER_UNIT_VR, rel=1e-9)


def test_profile_below_band_screens_its_maximum(screening, member):
    """V_r from 1 to 2: entirely below the band, so the maximum governs
    (V_r = 2, margin 2, safety factor 4 / 2 = 2)."""
    profile = _linear_profile(member, 1.0, 2.0)
    result = screening.screen_with_current_profile(member, profile)
    assert result.reduced_velocity == pytest.approx(2.0, rel=1e-9)
    assert result.lock_in_status == "safe"
    assert result.safety_factor == pytest.approx(2.0, rel=1e-9)


def test_profile_above_band_screens_its_minimum(screening, member):
    """V_r from 8.5 to 12: entirely above the band, so the lowest speed is
    nearest to it (V_r = 8.5, 0.5 above the upper bound: marginal)."""
    profile = _linear_profile(member, 12.0, 8.5)
    result = screening.screen_with_current_profile(member, profile)
    assert result.reduced_velocity == pytest.approx(8.5, rel=1e-9)
    assert result.lock_in_status == "marginal"


def test_crossing_profile_reports_lock_in_depths(screening, member):
    """V_r 5 at the top to 10 at 50 m enters the band at the top and leaves
    it at V_r 8, which is 3/5 of the way down: 0 to 30 m."""
    profile = _linear_profile(member, 5.0, 10.0)
    result = screening.screen_with_current_profile(member, profile)
    (interval,) = result.details["lock_in_depth_intervals"]
    assert interval == pytest.approx((0.0, 30.0), abs=1e-9)


def test_custom_profile_peak_between_samples_reports_lock_in(screening, member):
    """Custom knots V_r 2 at 24 m, 6 at 25 m, 2 at 26 m (2 elsewhere). The
    peak lies between the old 20 equally spaced samples, which returned
    'safe'. Lock-in from V_r 4: enters at 24.5 m, leaves at 25.5 m."""
    scale = SPEED_PER_UNIT_VR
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


def test_custom_step_profile_does_not_bridge_the_step(screening, member):
    """Repeated knot depth 25 m: V_r 2 above it and 10 from it down. No depth
    reaches the band [4, 8]; joining V_r 2 at 0 m to 10 at 25 m reported
    lock-in at V_r 6 between 6.25 and 18.75 m, where the speed is V_r 2."""
    scale = SPEED_PER_UNIT_VR
    profile = CurrentProfile(
        profile_type=CurrentProfileType.CUSTOM,
        surface_velocity=2.0 * scale,
        depths=[0.0, 25.0, 25.0, 50.0],
        velocities=[2.0 * scale, 2.0 * scale, 10.0 * scale, 10.0 * scale],
    )
    result = screening.screen_with_current_profile(member, profile)
    assert result.lock_in_status == "safe"
    assert result.reduced_velocity in (
        pytest.approx(2.0, rel=1e-9), pytest.approx(10.0, rel=1e-9)
    )
    assert result.details["lock_in_depth_intervals"] == []


def _power_law(reference_depth):
    # V(0) = V_r 10 at the surface; below it V_r 10 * z / z_ref (exponent 1).
    return CurrentProfile(
        profile_type=CurrentProfileType.POWER_LAW,
        surface_velocity=10.0 * SPEED_PER_UNIT_VR,
        reference_depth=reference_depth,
        power_exponent=1.0,
    )


def test_power_law_does_not_bridge_the_surface_jump(screening, member):
    """z_ref 500 m: submerged V_r is at most 10 * 50 / 500 = 1, and the surface
    point is 10. No depth reaches the band; the old screen bridged 1 to 10
    and reported lock-in at V_r 6."""
    result = screening.screen_with_current_profile(member, _power_law(500.0))
    assert result.lock_in_status != "lock-in"
    assert result.reduced_velocity == pytest.approx(10.0, rel=1e-9)
    assert result.details["profile_velocity_range"] == pytest.approx(
        (0.0, 10.0 * SPEED_PER_UNIT_VR)
    )
    assert result.details["lock_in_depth_intervals"] == []


def test_power_law_reaching_band_below_surface_reports_lock_in(screening, member):
    """z_ref 1 m: V_r = 10 z below the surface, so V_r 4 to 8 at 0.4 to 0.8 m.
    The old screen saw only the sampled 10 and above and returned 'safe'."""
    result = screening.screen_with_current_profile(member, _power_law(1.0))
    assert result.lock_in_status == "lock-in"
    assert result.reduced_velocity == pytest.approx(6.0, rel=1e-9)
    (interval,) = result.details["lock_in_depth_intervals"]
    assert interval == pytest.approx((0.4, 0.8), abs=1e-9)


@pytest.mark.parametrize("use_max_current", [True, False], ids=["governing", "rms"])
@pytest.mark.parametrize("bad_speed", [np.inf, np.nan, -1.0])
def test_invalid_custom_speed_rejected(screening, member, bad_speed, use_max_current):
    profile = CurrentProfile(
        profile_type=CurrentProfileType.CUSTOM,
        surface_velocity=10 * SPEED_PER_UNIT_VR,
        depths=[0.0, 50.0],
        velocities=[10 * SPEED_PER_UNIT_VR, bad_speed],
    )
    with pytest.raises(ValueError, match="finite and nonnegative"):
        screening.screen_with_current_profile(member, profile, use_max_current=use_max_current)


def test_invalid_knot_outside_span_rejected(screening, member):
    profile = CurrentProfile(
        profile_type=CurrentProfileType.CUSTOM,
        surface_velocity=1.0,
        depths=[0.0, 50.0, 60.0],
        velocities=[1.0, 1.0, np.inf],
    )
    with pytest.raises(ValueError, match="finite and nonnegative"):
        screening.screen_with_current_profile(member, profile)


def test_negative_linear_endpoint_rejected(screening, member):
    with pytest.raises(ValueError, match="finite and nonnegative"):
        screening.screen_with_current_profile(member, _linear_profile(member, 10.0, -1.0))


def test_power_law_with_unbounded_surface_limit(screening, member):
    profile = CurrentProfile(
        profile_type=CurrentProfileType.POWER_LAW,
        surface_velocity=2 * SPEED_PER_UNIT_VR,
        reference_depth=1.0,
        power_exponent=-1.0,
    )
    result = screening.screen_with_current_profile(member, profile)
    assert result.lock_in_status == "lock-in"
    assert result.details["profile_velocity_range"][1] == np.inf
    (interval,) = result.details["lock_in_depth_intervals"]
    assert interval == pytest.approx((0.25, 0.5), abs=1e-9)


@pytest.mark.parametrize("use_max_current", [True, False], ids=["governing", "rms"])
def test_numpy_custom_knots(screening, member, use_max_current):
    profile = CurrentProfile(
        profile_type=CurrentProfileType.CUSTOM,
        surface_velocity=2 * SPEED_PER_UNIT_VR,
        depths=np.array([0.0, 50.0]),
        velocities=np.full(2, 2 * SPEED_PER_UNIT_VR),
    )
    result = screening.screen_with_current_profile(member, profile, use_max_current=use_max_current)
    assert result.reduced_velocity == pytest.approx(2.0, rel=1e-9)
    assert result.lock_in_status == "safe"
    assert result.details["lock_in_depth_intervals"] == []


def test_maximum_inside_lower_half_of_band_governs(screening, member):
    result = screening.screen_with_current_profile(member, _linear_profile(member, 2.0, 5.0))
    assert result.lock_in_status == "lock-in"
    assert result.reduced_velocity == pytest.approx(5.0, rel=1e-9)
    (interval,) = result.details["lock_in_depth_intervals"]
    assert interval == pytest.approx((100.0 / 3.0, 50.0), abs=1e-9)

import numpy as np
import pytest

from digitalmodel.marine_ops.w2w_gangway import LandingPoint, compute_relative_rao

POINT = LandingPoint(sov_xyz_m=(10, 2, 3), floater_xyz_m=(0, 5, 0))


def test_zero_floater_motion_reduces_to_vessel(make_rao):
    sov = make_rao(surge=1, sway=2, heave=3, roll=1, pitch=2, yaw=3)
    result = compute_relative_rao(sov, make_rao(), POINT)
    # (1,2,3) cross (10,2,3) = (0,27,-18) before conversion to radians.
    expected = [1, 2 + np.deg2rad(27), 3 - np.deg2rad(18)]
    np.testing.assert_allclose(result.xyz, np.broadcast_to(expected, (4, 2, 3)))


def test_floater_arm_and_phase_lag(make_rao):
    spar = make_rao(roll=1)
    spar.roll.phase[:] = 90
    result = compute_relative_rao(make_rao(heave=1), spar, POINT)
    np.testing.assert_allclose(result.xyz[..., 2], 1 + 5j * np.pi / 180)


def test_common_motion_cancels_and_opposing_motion_adds(make_rao):
    target = make_rao(heave=1)
    target.heave.phase[:, 1] = 180
    result = compute_relative_rao(make_rao(heave=1), target, POINT)
    np.testing.assert_allclose(result.xyz[:, 0, 2], 0)
    np.testing.assert_allclose(result.xyz[:, 1, 2], 2)


def test_body_origins_add_the_spatial_wave_phase(make_rao):
    """Equal unit heave at origins 25 m apart along the 0 deg wave direction.

    The fixture depth is 200 m, so at 1 rad/s the wave is in deep water:
    k = 1 / 9.80665 = 0.10197 rad/m and the lag over 25 m is 2.5493 rad. The
    difference of two unit phasors is 2 sin(lag / 2) = 1.9129. Waves at 90 deg
    reach both origins together and the motions cancel.
    """
    result = compute_relative_rao(
        make_rao(heave=1), make_rao(heave=1), POINT,
        sov_origin_xy_m=(0, 0), floater_origin_xy_m=(25, 0),
    )
    at_1_rad_s = result.xyz[list(result.omega_rad_s).index(1.0), :, 2]
    assert abs(at_1_rad_s[0]) == pytest.approx(1.9129, abs=1e-4)
    # SOV minus a target that lags: 1 - exp(-i lag) has a positive imaginary part.
    assert at_1_rad_s[0] == pytest.approx(1 - np.exp(-2.5493j), abs=1e-4)
    assert abs(at_1_rad_s[1]) == pytest.approx(0, abs=1e-12)


def test_moving_both_origins_together_changes_phase_only(make_rao):
    sov, spar = make_rao(heave=1, pitch=1), make_rao(sway=2)
    reference = compute_relative_rao(sov, spar, POINT)
    moved = compute_relative_rao(
        sov, spar, POINT, sov_origin_xy_m=(12, -7), floater_origin_xy_m=(12, -7)
    )
    np.testing.assert_allclose(abs(moved.xyz), abs(reference.xyz), atol=1e-12)
    np.testing.assert_allclose(abs(moved.sov_pitch_rad_per_m), abs(reference.sov_pitch_rad_per_m))


def test_nonfinite_origin_rejected(make_rao):
    with pytest.raises(ValueError, match="origins"):
        compute_relative_rao(make_rao(), make_rao(), POINT, sov_origin_xy_m=(np.nan, 0))


@pytest.mark.parametrize("defect", ["phase", "frequencies", "headings", "unit"])
def test_invalid_rao_rejected(make_rao, defect):
    spar = make_rao()
    if defect == "phase":
        spar.heave.phase[0, 0] = np.nan
    elif defect == "unit":
        spar.pitch.unit = "rad/m"
    else:
        getattr(spar.heave, defect).values[1] += 0.1
    with pytest.raises(ValueError):
        compute_relative_rao(make_rao(), spar, POINT)

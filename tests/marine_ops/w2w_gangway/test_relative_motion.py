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

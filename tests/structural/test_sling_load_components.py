"""Hand-worked checks of the DNV 2.7-1 pad-eye sling load and its components."""
import math

import numpy as np
import pytest

from digitalmodel.structural import sling_load_components as S


def test_resultant_sling_load_dnv_2_7_1():
    # RSL = 3 W / ((n - 1) cos v)
    assert S.resultant_sling_load(10.0, 4, 0.0) == pytest.approx(10.0)
    assert S.resultant_sling_load(10.0, 4, math.radians(45.0)) == pytest.approx(10.0 * math.sqrt(2.0))
    assert S.resultant_sling_load(10.0, 2, 0.0) == pytest.approx(30.0)
    # more than four legs count as four
    assert S.resultant_sling_load(10.0, 6, 0.0) == pytest.approx(10.0)


def test_angle_and_components():
    v = S.sling_angle_from_vertical(3.0, 4.0, 10.0)
    assert math.degrees(v) == pytest.approx(30.0)
    fx, fv, fz = S.sling_force_components(10.0, v, 3.0, 4.0)
    assert (fx, fv, fz) == pytest.approx((3.0, 10 * math.cos(v), 4.0))
    assert S.sling_force_components(10.0, 0.0, 0.0, 0.0) == (0.0, 10.0, 0.0)


def test_invalid_inputs():
    with pytest.raises(ValueError):
        S.resultant_sling_load(10.0, 1, 0.0)
    with pytest.raises(ValueError):
        S.sling_angle_from_vertical(30.0, 40.0, 10.0)
    # DNV 2.7-1 stops at 45 degrees from vertical; geometry alone does not
    for deg in (45.5, 60.0, 120.0):
        with pytest.raises(ValueError):
            S.resultant_sling_load(10.0, 4, math.radians(deg))
    v = S.sling_angle_from_vertical(8.0, 0.0, 10.0)
    assert math.degrees(v) > 45.0
    assert S.sling_force_components(10.0, v, 8.0, 0.0)[0] == pytest.approx(8.0)


@pytest.mark.parametrize(
    "weight",
    [math.nan, math.inf, -math.inf, 0.0, 0, -100.0, True, False, np.bool_(True), np.nan, None, "100"],
)
def test_resultant_sling_load_refuses_bad_weight(weight):
    # issue #6349: NaN, zero, negative and boolean weights returned a number
    with pytest.raises((ValueError, TypeError)):
        S.resultant_sling_load(weight, 3, math.radians(30.0))


@pytest.mark.parametrize(
    "n_legs",
    [2.5, 3.0, math.nan, math.inf, True, np.bool_(True), np.float64(3.0), None, "3"],
)
def test_resultant_sling_load_refuses_non_integer_legs(n_legs):
    # issue #6349: 2.5 legs gave 230.9 and NaN legs gave NaN
    with pytest.raises((ValueError, TypeError)):
        S.resultant_sling_load(100.0, n_legs, math.radians(30.0))


@pytest.mark.parametrize("angle", [True, np.bool_(False), None])
def test_resultant_sling_load_refuses_bad_angle(angle):
    with pytest.raises((ValueError, TypeError)):
        S.resultant_sling_load(100.0, 3, angle)


def test_resultant_sling_load_accepts_numpy_scalars():
    # 3 * 100 / (2 * cos 30 deg) = 173.2050808
    expected = 150.0 / math.cos(math.radians(30.0))
    assert expected == pytest.approx(173.2050808)
    v = math.radians(30.0)
    for n in (3, np.int32(3), np.int64(3), np.uint8(3)):
        assert S.resultant_sling_load(100.0, n, v) == pytest.approx(expected)
    for w in (100, np.int32(100), np.float32(100.0), np.float64(100.0)):
        assert S.resultant_sling_load(w, 3, v) == pytest.approx(expected)
    assert S.resultant_sling_load(100.0, 3, np.float64(v)) == pytest.approx(expected)


@pytest.mark.parametrize("args", [(math.nan, 0, 10), (True, 0, 10), (0, 0, True), (10, 0, 10)])
def test_geometry_needs_real_offsets_and_vertical_rise(args):
    with pytest.raises((TypeError, ValueError)):
        S.sling_angle_from_vertical(*args)


@pytest.mark.parametrize("args", [
    (100, math.pi / 3, 0, 0), (100, 0, 1, 0),
    (100, math.pi / 2, 1, 0), (100, -0.2, 1, 0),
    (False, 0, 0, 0), (-100, 0, 0, 0), (100, 0, math.nan, 0),
])
def test_components_require_consistent_tension_and_direction(args):
    # A 100 kN sling at 60 degrees needs 50 sqrt(3) kN horizontally.
    assert math.hypot(*S.sling_force_components(100, math.pi / 3, 1, 0)) == pytest.approx(100)
    with pytest.raises((TypeError, ValueError)):
        S.sling_force_components(*args)


def test_duration_is_not_a_leg_count():
    # With two legs at zero angle, 3 * 100 / (2 - 1) = 300 kN.
    assert S.resultant_sling_load(100, 2, 0) == 300
    with pytest.raises(TypeError, match="n_legs"):
        S.resultant_sling_load(100, np.timedelta64(4, "ns"), 0)

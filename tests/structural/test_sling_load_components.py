"""Hand-worked checks of the DNV 2.7-1 pad-eye sling load and its components."""
import math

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

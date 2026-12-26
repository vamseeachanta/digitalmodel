"""Hand-worked checks of the rudder force and yaw-moment steps."""
import pytest

from digitalmodel.marine_ops import rudder_forces as RF


def test_area_and_centroid():
    assert RF.rudder_area_estimate(1.7, 200.0, 10.0) == pytest.approx(34.0)
    total, xc = RF.composite_area_centroid([2.0, 1.0], [0.0, 3.0])
    assert total == 3.0 and xc == pytest.approx(1.0)
    with pytest.raises(ValueError):
        RF.composite_area_centroid([1.0], [])


def test_speed_and_forces():
    # 10 kn ship into a 2 kn head current (180 deg): 12 kn through water
    assert RF.speed_through_water(10.0, 2.0, 180.0) == pytest.approx(12 * 0.51444)
    f = RF.rudder_force(580.0, 30.0, 5.0, 1.0)
    assert f == pytest.approx(435000.0)
    # #5743 review: rudder_force takes m/s. 5 kn -> 5 x 0.51444 = 2.5722 m/s ->
    # 580 x 30 x 2.5722^2 = 115,122.10 N; passing 5 as if knots overstates by 3.779 times.
    v5kn = RF.speed_through_water(5.0, 0.0, 0.0)
    assert v5kn == pytest.approx(2.5722, rel=1e-12)
    assert RF.rudder_force(580.0, 30.0, v5kn) == pytest.approx(115122.10, rel=1e-6)
    assert f / RF.rudder_force(580.0, 30.0, v5kn) == pytest.approx(3.779, rel=1e-3)
    assert "m/s" in RF.rudder_force.__doc__
    assert RF.rudder_normal_force(f, 30.0) == pytest.approx(217500.0)
    assert RF.rudder_transverse_force(f, 45.0) == pytest.approx(217500.0)
    assert RF.yaw_moment(100.0, 120.0) == 12000.0

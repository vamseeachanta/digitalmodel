"""Plan radius of a surveyed pipeline route (#7299).

The radius at an interior survey point is that of the circle through it and
its two neighbours (circumscribed circle, derived here, no clause cited):
    R = a b c / (4 K),  K = |cross(B - A, C - B)| / 2
with side lengths a, b, c of the triangle A, B, C. Three collinear points
have no circle: the route is straight there (R infinite).

Hand cases:
- A (0, 0), B (300, 0), C (300, 400): right angle at B, so R is half the
  hypotenuse AC = 500 m, R = 250 m; the route turns left (cross product
  300 x 400 = 120 000 > 0). Chainage 0, 300, 700 m.
- (0, 0), (100, 0), (200, 0): straight, R infinite.
- Points every 5 deg on a circle of 2000 m: every interior R is 2000 m.
- F110 Eq. (14), S_LB = fL_LB R_LB, with fL_LB 5000 N/m on the 250 m bend:
  1 250 000 N (radius_capacity).
"""
import math

import pytest

from digitalmodel.subsea.pipeline.global_buckling.f110_step1b import radius_capacity
from digitalmodel.subsea.pipeline.global_buckling.route_profile import plan_route_radius


def test_right_angle_bend_has_half_the_hypotenuse():
    out = plan_route_radius([0.0, 300.0, 300.0], [0.0, 0.0, 400.0])
    assert out["chainage_m"] == pytest.approx([0.0, 300.0, 700.0])
    assert out["radius_m"][0] is None and out["radius_m"][2] is None
    assert out["radius_m"][1] == pytest.approx(250.0, rel=1e-12)
    assert out["turn"] == [None, "left", None]
    assert out["min_radius_m"] == pytest.approx(250.0, rel=1e-12)
    assert out["min_radius_chainage_m"] == pytest.approx(300.0)
    cap = radius_capacity(lateral_resistance_lb_n_per_m=5000.0,
                          lower_bound_radius_m=out["min_radius_m"])
    assert cap["capacity_n"] == pytest.approx(1_250_000.0, rel=1e-12)


def test_straight_route_has_no_finite_radius():
    out = plan_route_radius([0.0, 100.0, 200.0], [0.0, 0.0, 0.0])
    assert out["radius_m"][1] == math.inf
    assert out["turn"][1] == "straight"
    assert out["min_radius_m"] == math.inf
    assert out["min_radius_chainage_m"] is None


def test_points_on_a_circle_give_its_radius_and_turn_side():
    angles = [math.radians(5.0 * k) for k in range(10)]
    x = [2000.0 * math.cos(a) for a in angles]
    y = [2000.0 * math.sin(a) for a in angles]
    left = plan_route_radius(x, y)
    for r in left["radius_m"][1:-1]:
        assert r == pytest.approx(2000.0, rel=1e-9)
    assert set(left["turn"][1:-1]) == {"left"}
    right = plan_route_radius(x[::-1], y[::-1])
    assert set(right["turn"][1:-1]) == {"right"}


@pytest.mark.parametrize("x, y, message", [
    ([0.0, 1.0], [0.0, 1.0], "at least three"),
    ([0.0, 1.0, 2.0], [0.0, 1.0], "one northing"),
    ([0.0, 0.0, 2.0], [0.0, 0.0, 1.0], "repeats"),
    ([0.0, math.nan, 2.0], [0.0, 1.0, 1.0], "finite"),
    ([0.0, True, 2.0], [0.0, 1.0, 1.0], "finite"),
    ("abc", [0.0, 1.0, 2.0], "ordered sequence"),
])
def test_bad_survey_is_refused(x, y, message):
    with pytest.raises(ValueError, match=message):
        plan_route_radius(x, y)

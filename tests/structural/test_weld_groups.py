"""Hand-worked checks of the fillet weld group (weld-as-a-line) functions."""
import math

import pytest

from digitalmodel.structural import weld_groups as W


def test_fillet_throat_default_and_exact():
    assert W.fillet_throat(10.0) == pytest.approx(7.07)
    assert W.fillet_throat(10.0, 1 / math.sqrt(2)) == pytest.approx(7.0710678)


def test_effective_length_area_and_required_length():
    assert W.effective_weld_length(25.0, 12.5) == 37.5
    assert W.weld_throat_area(7.07, 37.5, 2) == pytest.approx(530.25)
    # 1000 N at 50 MPa on a 2 mm throat needs 10 mm of weld
    assert W.required_weld_length(1000.0, 50.0, 2.0) == pytest.approx(10.0)
    assert W.weld_load_capacity(50.0, 2.0, 10.0) == pytest.approx(1000.0)


def test_angle_weld_split_balances_moments():
    # l = 300, leg 200, centroid 150 from top weld and 50 from bottom weld
    top, bottom = W.angle_weld_lengths(300.0, 200.0, 150.0, 50.0)
    assert (top, bottom) == pytest.approx((75.0, 225.0))
    assert top * 150.0 == pytest.approx(bottom * 50.0)


def test_box_unit_properties():
    p = W.box(50.0, 75.0)
    assert p.length == 250.0
    assert p.unit_polar == pytest.approx(125.0**3 / 6.0)  # 325520.83
    assert p.unit_modulus_top == pytest.approx(50 * 75 + 75**2 / 3)  # 5625
    assert p.section_modulus(2.0) == pytest.approx(11250.0)


def test_c_shape_unit_properties():
    p = W.c_shape(50.0, 100.0)
    assert p.length == 200.0
    assert p.x_bar == pytest.approx(12.5)
    # (2b + d)^3/12 - b^2 (b + d)^2 / (2b + d) = 666666.67 - 281250
    assert p.unit_polar == pytest.approx(385416.6667, rel=1e-9)
    assert p.unit_modulus_top == pytest.approx(5000 + 10000 / 6)


def test_l_shape_unit_properties():
    p = W.l_shape(100.0, 100.0)
    assert p.x_bar == pytest.approx(25.0) and p.y_bar == pytest.approx(25.0)
    assert p.unit_polar == pytest.approx((200**4 - 6e8) / 2400)  # 416666.67
    assert p.unit_modulus_top == pytest.approx(50000 / 6)
    assert p.unit_modulus_bottom == pytest.approx(10000 * 500 / 1800)


def test_lines_and_circle():
    assert W.single_line(60.0).unit_polar == pytest.approx(60**3 / 12)
    assert W.two_vertical_lines(0.0, 60.0).unit_modulus_top == pytest.approx(1200.0)
    assert W.two_vertical_lines(40.0, 60.0).unit_polar == pytest.approx(60 * (3 * 1600 + 3600) / 6)
    assert W.two_horizontal_lines(40.0, 60.0).unit_polar == pytest.approx(40 * (1600 + 3 * 3600) / 6)
    c = W.circle(100.0)
    assert c.length == pytest.approx(math.pi * 100)
    assert c.polar_moment(1.0) == pytest.approx(math.pi * 1e6 / 4)


def test_stress_combinations():
    assert W.direct_stress(1000.0, 250.0) == 4.0
    assert W.bending_stress(1.0e6, 5000.0) == 200.0
    assert W.torsional_shear(1.0e6, 50.0, 1.0e6) == 50.0
    assert W.couple_shear_two_welds(1000.0, 100.0, 2.0, 5.0) == pytest.approx(1.0)
    r, c = W.radius_and_cosine(3.0, 4.0)
    assert (r, c) == pytest.approx((5.0, 0.6))
    assert W.resultant_shear(3.0, 4.0, 0.0) == pytest.approx(5.0)
    assert W.resultant_shear(3.0, 4.0, 1.0) == pytest.approx(7.0)
    assert W.max_normal_stress(30.0, 20.0) == pytest.approx(40.0)
    assert W.max_shear_stress(30.0, 20.0) == pytest.approx(25.0)
    assert W.factor_of_safety(400.0, 100.0) == 4.0


def test_invalid_inputs():
    with pytest.raises(ValueError):
        W.resultant_shear(1.0, 1.0, 1.5)
    with pytest.raises(ValueError):
        W.box(0.0, 10.0)
    with pytest.raises(ValueError):
        W.weld_throat_area(1.0, 1.0, 0)

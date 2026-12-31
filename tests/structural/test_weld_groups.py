"""Hand-worked checks of the fillet weld group (weld-as-a-line) functions."""
import math
from dataclasses import replace

import numpy as np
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


@pytest.mark.parametrize("function, args", [
    (W.angle_weld_lengths, (300, 200, 50, 50)),  # Would allocate only 150 of 300.
    (W.weld_throat_area, (2, 10, 1.5)),
    (W.weld_load_capacity, (50, 2, 10, True)),
    (W.fillet_throat, (True,)), (W.fillet_throat, (None,)),
    (W.required_weld_length, (-1000, 50, 2)),
    (W.weld_load_capacity, (-50, 2, 10)),
    (W.direct_stress, (False, 250)), (W.bending_stress, (math.nan, 5000)),
    (W.torsional_shear, (100, -5, 100)),
    (W.couple_shear_two_welds, (True, 100, 2, 5)),
    (W.radius_and_cosine, (True, 0)),
    (W.resultant_shear, (3, 4, False)),
    (W.max_normal_stress, (30, False)), (W.max_shear_stress, (30, False)),
    (W.factor_of_safety, (400, True)), (W.factor_of_safety, (-400, -100)),
])
def test_invalid_weld_inputs(function, args):
    with pytest.raises(ValueError):
        function(*args)


def test_weld_integer_products():
    # Integral of y² over [-100, 100], rectangle perimeter, area and pure tension.
    b, d = np.int16(200), np.int16(100)
    assert W.single_line(b).unit_polar == pytest.approx(200**3 / 12)
    assert W.box(b, d).unit_polar == pytest.approx(300**3 / 6)
    assert W.c_shape(b, d).x_bar == 40000 / 500
    assert W.l_shape(b, d).x_bar == 40000 / 600
    assert W.weld_throat_area(np.int16(10), np.int16(5000)) == 50000
    assert W.max_shear_stress(np.int16(300), 0) == 150


@pytest.mark.parametrize("field", [
    "length", "x_bar", "y_bar", "unit_polar", "unit_modulus_top", "unit_modulus_bottom",
])
@pytest.mark.parametrize("value", [True, None, math.nan, "10"])
def test_custom_line_properties_require_real_values(field, value):
    with pytest.raises(ValueError, match=field):
        replace(W.single_line(60), **{field: value})


@pytest.mark.parametrize("field", ["length", "unit_polar", "unit_modulus_top", "unit_modulus_bottom"])
@pytest.mark.parametrize("value", [0, -1])
def test_custom_line_properties_require_positive_sizes(field, value):
    # Single line, 60 mm long. A = tL, J = tL³/12 and Z = tL²/6.
    line = W.WeldLineProperties(60, 0, 30, 18000, 600, 600)
    assert (line.area(4), line.polar_moment(4), line.section_modulus(4)) == (240, 72000, 2400)
    with pytest.raises(ValueError, match=field):
        replace(line, **{field: value})


def test_opposing_shears_cancel():
    # Collinear vectors give |a - b|, including for a reversed signed component.
    assert W.resultant_shear(141.73, 141.73, -1) == 0
    assert W.resultant_shear(100, -99.999999, 1) == pytest.approx(1e-6, abs=1e-13)


def test_principal_stress_under_compression_with_small_shear():
    # Mohr's circle gives principal stresses with product -tau².
    # The compressive principal stress is -100 MPa to working precision.
    assert W.max_normal_stress(-100, 1e-6) == pytest.approx(1e-14, rel=1e-12, abs=0)


def test_reversed_shear_has_same_safety_factor():
    # Reversing a 25 kN shear on 250 mm² still gives |tau| = 100 MPa.
    assert W.factor_of_safety(400, W.direct_stress(-25000, 250)) == 4

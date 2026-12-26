"""Issue #7103 revision W: lateral_soil_springs by hand and its input refusals (F43 to F45).

The soil points are synthetic; no site data, soil table or published case is used.
"""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.lateral_soil_response import ClayPoint, SandPoint
from digitalmodel.geotechnical.lateral_soil_springs import (
    SpringPoint,
    clay_resistance_fraction_one,
    clay_spring_curve,
    sand_spring_curve,
    symmetric_spring_points,
)

# z 5 m, D 1 m, gamma' 8000 N/m3, Su 20 kPa, eps50 0.01, J 0.5.
CLAY = ClayPoint(5, 1, 8000, 20000, 0.01, 0.5)
# z 1 m, D 1 m, gamma' 10000 N/m3, C1 3, C2 3.5, C3 60, k 1e7 N/m3.
SAND = SandPoint(1, 1, 10000, 3, 3.5, 60, 1.0e7)
CLAY_KW = {"positive_displacement_ratios_one": (1, 8), "cyclic": False,
           "tributary_length_m": 2, "tail_displacement_m": 0.5, "tail_factor_one": 1}
SAND_KW = {"displacement_fractions_one": (0.5, 1), "target_resistance_fraction_one": 0.9,
           "cyclic": False, "tributary_length_m": 2, "tail_displacement_m": 0.05,
           "tail_factor_one": 1}


def pairs(curve):
    return [(p.displacement_m, p.force_n) for p in curve]


def test_hand_cube_root_fraction():
    # 0.5 r^(1/3): 0.5 at r = 1, 1.0 at r = 8, 1.5 at r = 27.
    assert clay_resistance_fraction_one(1) == 0.5
    assert clay_resistance_fraction_one(8) == pytest.approx(1.0, rel=1e-15)
    assert clay_resistance_fraction_one(27) == pytest.approx(1.5, rel=1e-15)


def test_hand_symmetric_points_with_tail():
    curve = symmetric_spring_points(
        (SpringPoint(0.01, 100), SpringPoint(0.02, 150)),
        tail_displacement_m=0.1, tail_factor_one=1.2)
    assert pairs(curve) == [(-0.1, -180), (-0.02, -150), (-0.01, -100), (0.0, 0.0),
                            (0.01, 100), (0.02, 150), (0.1, 180)]


def test_hand_static_clay_curve():
    # yc = 2.5 x 0.01 x 1 = 0.025 m; pu = min(3c + g z + J c z / D, 9c)
    # = min(60 + 40 + 50, 180) kPa = 150 kPa; scale pu D h = 300 kN.
    curve = clay_spring_curve(CLAY, **CLAY_KW)
    got = pairs(curve)[3:]
    hand = [(0.0, 0.0), (0.025, 150000), (0.2, 300000), (0.5, 300000)]
    for (gy, gf), (hy, hf) in zip(got, hand):
        assert gy == pytest.approx(hy, rel=1e-12)
        assert gf == pytest.approx(hf, rel=1e-12)


def test_hand_cyclic_clay_curve():
    # XR = max(6 D c / (g D + J c), 2.5 D) = max(120000 / 18000, 2.5) = 6.667 m;
    # z / XR = 0.75. Fractions 0.5, 0.72 (capped), 0.72 (1 - 0.25 x 0.5) = 0.63,
    # 0.72 x 0.75 = 0.54 and 0.54 at r = 1, 3, 9, 15 and 20.
    kw = dict(CLAY_KW, positive_displacement_ratios_one=(1, 3, 9, 15, 20), cyclic=True,
              tail_displacement_m=1.0)
    got = pairs(clay_spring_curve(CLAY, **kw))[7:]
    hand = [(0.025, 150000), (0.075, 216000), (0.225, 189000), (0.375, 162000),
            (0.5, 162000), (1.0, 162000)]
    assert len(got) == len(hand)
    for (gy, gf), (hy, hf) in zip(got, hand):
        assert gy == pytest.approx(hy, rel=1e-12)
        assert gf == pytest.approx(hf, rel=1e-12)


def test_hand_static_sand_curve():
    # pu = min((3 x 1 + 3.5 x 1) x 10000 x 1, 60 x 1 x 10000 x 1) = 65000 N/m;
    # A = 3 - 0.8 z / D = 2.2; A pu = 143000 N/m. At the target fraction 0.9 the
    # spring is 0.9 A pu h; at half its displacement, tanh(atanh(0.9) / 2)
    # = 0.9 / (1 + sqrt(1 - 0.81)).
    y_target = 143000 * math.atanh(0.9) / (1.0e7 * 1)
    half = 0.9 / (1 + math.sqrt(0.19))
    got = pairs(sand_spring_curve(SAND, **SAND_KW))[3:]
    hand = [(0.0, 0.0), (0.5 * y_target, 2 * 143000 * half), (y_target, 2 * 0.9 * 143000),
            (0.05, 2 * 0.9 * 143000)]
    for (gy, gf), (hy, hf) in zip(got, hand):
        assert gy == pytest.approx(hy, rel=1e-12)
        assert gf == pytest.approx(hf, rel=1e-12)
    assert got[2][1] == pytest.approx(257400, rel=1e-12)


def test_list_of_points_gives_the_tuple_result():
    # F43: a list of SpringPoint raised TypeError ("can only concatenate list").
    points = (SpringPoint(0.01, 100), SpringPoint(0.02, 150))
    as_tuple = symmetric_spring_points(points, tail_displacement_m=0.1, tail_factor_one=1)
    as_list = symmetric_spring_points(list(points), tail_displacement_m=0.1, tail_factor_one=1)
    assert as_list == as_tuple


@pytest.mark.parametrize("value", [None, 5, 0.01, ((0.01, 100),), (SpringPoint(0.01, 1), "x")])
def test_positive_points_that_are_not_spring_points_are_value_error(value):
    # F43: TypeError or AttributeError before.
    with pytest.raises(ValueError, match="positive_points"):
        symmetric_spring_points(value, tail_displacement_m=1, tail_factor_one=1)


@pytest.mark.parametrize("value", [None, 2, 2.0])
def test_clay_ratios_that_are_not_a_sequence_are_value_error(value):
    # F43: TypeError ("object is not iterable") before.
    kw = dict(CLAY_KW, positive_displacement_ratios_one=value)
    with pytest.raises(ValueError, match="positive_displacement_ratios_one"):
        clay_spring_curve(CLAY, **kw)


@pytest.mark.parametrize("value", [None, 1, 0.5])
def test_sand_fractions_that_are_not_a_sequence_are_value_error(value):
    # F43: TypeError ("object is not iterable") before.
    kw = dict(SAND_KW, displacement_fractions_one=value)
    with pytest.raises(ValueError, match="displacement_fractions_one"):
        sand_spring_curve(SAND, **kw)


@pytest.mark.parametrize("point", ["x", None, SAND, (5, 1, 8000, 20000, 0.01, 0.5)])
def test_clay_curve_with_wrong_point_class_is_value_error(point):
    # F44: AttributeError before.
    with pytest.raises(ValueError, match="ClayPoint"):
        clay_spring_curve(point, **CLAY_KW)


@pytest.mark.parametrize("point", ["x", None, CLAY])
def test_sand_curve_with_wrong_point_class_is_value_error(point):
    # F44: AttributeError before.
    with pytest.raises(ValueError, match="SandPoint"):
        sand_spring_curve(point, **SAND_KW)


@pytest.mark.parametrize("call", [
    lambda: SpringPoint(10 ** 400, 1.0),
    lambda: clay_resistance_fraction_one(10 ** 400),
    lambda: symmetric_spring_points((SpringPoint(0.01, 1),), tail_displacement_m=10 ** 400,
                                    tail_factor_one=1),
    lambda: clay_spring_curve(CLAY, **dict(CLAY_KW, tributary_length_m=10 ** 400)),
    lambda: sand_spring_curve(SAND, **dict(SAND_KW, tail_factor_one=10 ** 400)),
])
def test_integer_too_large_for_a_float_is_value_error(call):
    # F45: OverflowError ("int too large to convert to float") before.
    with pytest.raises(ValueError, match="finite"):
        call()


def test_reflection_of_unsigned_force():
    curve = symmetric_spring_points([SpringPoint(0.01, np.uint16(100))],
                                    tail_displacement_m=0.1, tail_factor_one=1.2)
    assert pairs(curve) == [(-0.1, -120), (-0.01, -100), (0, 0), (0.01, 100), (0.1, 120)]

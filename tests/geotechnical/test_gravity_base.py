# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Gravity base checks against hand statics and the printed handbook example."""

import math

import pytest

from digitalmodel.geotechnical.gravity_base import (
    BaseLoads, BaseSoil, GravityBase, SafetyFactors,
    check_gravity_base, circular_effective_area, size_gravity_base,
)

FT, LB = 0.3048, 4.4482216e-3  # m, kN
PSF, PCF = LB / FT**2, LB / FT**3  # kPa, kN/m3
CLAY = BaseSoil("undrained", 8.0, undrained_strength_kpa=20.0)
SAND = BaseSoil("drained", 9.0, friction_angle_deg=35.0, interface_friction_angle_deg=30.0)
FACTORS = SafetyFactors(bearing=2.0, sliding=1.5, overturning=1.5)


def test_rectangle_on_clay_by_hand():
    """10 x 20 m, V 4000, H 400 kN at 5 m, M 2000 kNm.

    Base moment 2000 + 2000 = 4000 kNm, e = 1 m, B' = 8 m, A' = 160 m2.
    Sliding 20 * 160 = 3200 kN, /400 = 8.0. Overturning 4000 * 5 / 4000 = 5.0.
    Bearing: (2 + pi) * (1 + 0.2*8/20) * (0.5 + 0.5 sqrt(1 - 400/3200)) * 20 * 160
    = 5.14159 * 1.08 * 0.967707 * 3200 = 17195.5 kN, /4000 = 4.299.
    """
    result = check_gravity_base(
        GravityBase(10.0, 20.0), BaseLoads(4000.0, 400.0, 2000.0, 5.0), CLAY, FACTORS)
    assert result.eccentricity_m == 1.0
    assert (result.effective_width_m, result.effective_area_m2) == (8.0, 160.0)
    assert result.effective_area_ratio == pytest.approx(0.8)
    assert result.sliding_ratio == pytest.approx(8.0)
    assert result.overturning_ratio == pytest.approx(5.0)
    assert result.bearing_capacity_kn == pytest.approx(17195.5, abs=1.0)
    assert result.passes and result.notes == ()


def test_drained_sliding_by_hand():
    """V tan(30) = 1000 * 0.57735 = 577.35 kN against 400 kN: 1.443, below 1.5."""
    result = check_gravity_base(GravityBase(10.0, 10.0), BaseLoads(1000.0, 400.0), SAND, FACTORS)
    assert result.sliding_ratio == pytest.approx(1.4434, abs=1e-4)
    assert not result.sliding_pass and not result.passes
    assert result.overturning_ratio == math.inf


def test_handbook_problem_with_mooring_line_load():
    """NAVFAC SP-2209-OCN (2012), Section 4.4, Problem 1: 13 ft square base on clay.

    Printed e = 1.55 ft, A' = 128.8 ft2 and Qu = 259,260 lb, of which 3,898 lb is side
    friction that is not modelled here. Allow 3 %: the handbook uses other factor forms.
    """
    soil = BaseSoil("undrained", 28 * PCF, undrained_strength_kpa=359 * PSF)
    result = check_gravity_base(
        GravityBase(13 * FT, 13 * FT, 1.3 * FT),
        BaseLoads(67_500 * LB, 20_000 * LB, 104_320 * LB * FT), soil, FACTORS)
    assert result.eccentricity_m / FT == pytest.approx(1.55, abs=0.005)
    assert result.effective_area_m2 / FT**2 == pytest.approx(128.8, rel=0.001)
    assert result.bearing_capacity_kn / LB == pytest.approx(259_260 - 3_898, rel=0.03)


def test_circle_without_eccentricity_is_a_square_of_equal_area():
    area, width, length = circular_effective_area(10.0, 0.0)
    assert area == pytest.approx(math.pi * 25)
    assert width == length == pytest.approx(math.sqrt(math.pi * 25))


@pytest.mark.parametrize("e", [0.5, 2.0, 4.0])
def test_circle_effective_area_is_two_segments_beyond_the_load(e):
    """Integrate the chord from e to R numerically; the lens is two such segments."""
    steps, radius = 20_000, 5.0
    h = (radius - e) / steps
    segment = sum(2 * math.sqrt(radius**2 - (e + (i + 0.5) * h) ** 2) * h for i in range(steps))
    area, width, length = circular_effective_area(10.0, e)
    assert area == pytest.approx(2 * segment, rel=1e-5)
    assert width * length == pytest.approx(area)
    assert width / length == pytest.approx((5 - e) / math.sqrt(25 - e**2))


def test_circular_base_on_clay_by_hand():
    """D 10 m, centred, V only: square factor 1.2, so 5.14159 * 1.2 * 20 * 78.5398 kN."""
    result = check_gravity_base(GravityBase(10.0), BaseLoads(1000.0), CLAY, FACTORS)
    assert result.bearing_capacity_kn == pytest.approx(5.14159 * 1.2 * 20 * 78.5398, rel=1e-5)
    assert result.sliding_ratio == math.inf


@pytest.mark.parametrize("base", [GravityBase(10.0, 20.0), GravityBase(10.0)])
def test_load_outside_the_base_fails_every_check(base):
    """e = 5000 / 1000 = 5 m, at the edge: restoring 5000 equals the moment."""
    result = check_gravity_base(base, BaseLoads(1000.0, moment_knm=5000.0), CLAY, FACTORS)
    assert result.overturning_ratio == 1.0
    assert not (result.bearing_pass or result.sliding_pass or result.overturning_pass)
    assert "overturns" in result.notes[0]


def test_horizontal_load_beyond_sliding_resistance_leaves_no_bearing():
    result = check_gravity_base(GravityBase(5.0, 5.0), BaseLoads(1000.0, 501.0), CLAY, FACTORS)
    assert result.sliding_ratio == pytest.approx(500 / 501)
    assert result.bearing_capacity_kn == 0.0 and "slides" in result.notes[0]


def test_embedment_raises_bearing_by_the_depth_factor_and_overburden():
    """D/B = 0.2: dc = 1.08; overburden 8 * 2 = 16 kPa on 100 m2 adds 1600 kN."""
    loads = BaseLoads(1000.0)
    surface = check_gravity_base(GravityBase(10.0, 10.0), loads, CLAY, FACTORS)
    buried = check_gravity_base(GravityBase(10.0, 10.0, 2.0), loads, CLAY, FACTORS)
    assert buried.bearing_capacity_kn == pytest.approx(1.08 * surface.bearing_capacity_kn + 1600)


def test_sizing_returns_the_first_passing_width_and_every_row():
    """Overturning: V B / 2 / M = 1000 B / 2 / 2000 >= 1.5 needs B >= 6 m."""
    loads = BaseLoads(1000.0, moment_knm=2000.0)
    chosen, rows = size_gravity_base(GravityBase(1.0, 2.0), [3.0, 4.0, 5.0, 6.0, 7.0],
                                     loads, CLAY, FACTORS)
    assert [row.overturning_pass for row in rows] == [False, False, False, True, True]
    assert chosen is rows[3] and chosen.base == GravityBase(6.0, 12.0)
    assert "overturns" in rows[0].notes[0]


def test_sizing_keeps_a_circle_and_reports_no_candidate():
    chosen, rows = size_gravity_base(GravityBase(1.0, embedment_m=0.5), [1.0, 2.0],
                                     BaseLoads(1e6), CLAY, FACTORS)
    assert chosen is None and [row.base.length_m for row in rows] == [None, None]
    assert all(row.base.embedment_m == 0.5 for row in rows)


@pytest.mark.parametrize("widths", [[], [2.0, 2.0], [3.0, 2.0], [0.0], [True], [math.nan]])
def test_bad_width_lists_are_refused(widths):
    with pytest.raises(ValueError, match="width_candidates_m"):
        size_gravity_base(GravityBase(1.0), widths, BaseLoads(1.0), CLAY, FACTORS)


@pytest.mark.parametrize("build", [
    lambda: GravityBase(0.0), lambda: GravityBase(5.0, 4.0), lambda: GravityBase(5.0, None, 5.1),
    lambda: GravityBase(math.nan), lambda: BaseLoads(0.0), lambda: BaseLoads(1.0, -1.0),
    lambda: BaseLoads(1.0, True), lambda: BaseSoil("partly", 8.0),
    lambda: BaseSoil("undrained", 8.0), lambda: BaseSoil("undrained", 8.0, 20.0, 30.0),
    lambda: BaseSoil("drained", 8.0), lambda: BaseSoil("drained", 8.0, 20.0, 30.0),
    lambda: BaseSoil("drained", 8.0, None, 30.0, 0.0, 31.0), lambda: BaseSoil("drained", 8.0, None, 50.0),
    lambda: SafetyFactors(0.0, 1.0, 1.0), lambda: circular_effective_area(2.0, 1.0),
])
def test_invalid_inputs_are_refused(build):
    with pytest.raises(ValueError):
        build()

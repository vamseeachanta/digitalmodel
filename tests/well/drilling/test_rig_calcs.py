"""Hand calculations for #4705. The survey comparison is a separate cross-check."""

import doctest
from math import cos, hypot, inf, nan, pi, radians, sin, sqrt
from pathlib import Path

import pytest

from digitalmodel.well.drilling import rig_calcs as rig
from digitalmodel.well.drilling.hydraulics import WellboreHydraulics
from digitalmodel.well.wellpath.workflow import _minimum_curvature_survey


def test_worked_example():
    page = (
        Path(__file__).resolve().parents[3]
        / "docs/domains/drilling/rig-site-calculators.md"
    )
    result = doctest.testfile(str(page), module_relative=False, encoding="utf-8")
    assert result.attempted > 0 and result.failed == 0


@pytest.mark.parametrize(
    "unit, field, si",
    [
        # NIST SP 811 and HB 44. A US gallon occupies 231 cubic inches.
        ("ppg", 1, 0.45359237 / 0.003785411784),
        ("psi/ft", 1, 6.89475729316836 / 0.3048),
        ("bbl", 1, 42 * 0.003785411784),
        ("gpm", 10, 37.85411784),
        ("spm", 120, 2),
        ("psi", 1, 6.89475729316836),
        ("ft*lbf", 1, 0.3048 * 0.45359237 * 9.80665),
        ("ft", 100, 30.48),
        ("in", 10, 254),
    ],
)
def test_unit_definitions(unit, field, si):
    assert rig.to_si(field, unit) == pytest.approx(si, rel=1e-12)
    assert rig.from_si(si, unit) == pytest.approx(field, rel=1e-12)


@pytest.mark.parametrize(
    "kind, rod, swept",
    [
        ("triplex", None, 291.6 * pi),  # 3 pistons of area 9π × 12 × 0.9
        ("duplex", 2, 367.2 * pi),  # 2 pairs of 9π and 8π × 12 × 0.9
    ],
)
def test_field_pumps(kind, rod, swept):
    output = rig.pump_output(6, 12, 0.9, 100, kind=kind, rod_diameter=rod)
    assert output.volume_per_stroke == pytest.approx(swept / 9702)
    assert output.flow_rate == pytest.approx(100 * swept / 231)
    assert rig.flow_from_spm(0.1, 100) == pytest.approx(420)


@pytest.mark.parametrize(
    "kind, rod, volume",
    [
        ("triplex", None, 0.0072 * pi),  # 3 × 0.01π m² × 0.3 m × 0.8
        ("duplex", 100, 0.0084 * pi),  # 2 × (0.01 + 0.0075)π m² × 0.24 m
    ],
)
def test_si_pumps(kind, rod, volume):
    output = rig.pump_output(200, 300, 0.8, 50, kind=kind, rod_diameter=rod, units="si")
    assert output.volume_per_stroke == pytest.approx(volume)
    assert output.flow_rate == pytest.approx(50_000 * volume)
    assert rig.flow_from_spm(0.01, 50, units="si") == pytest.approx(500)


def test_stopped_pump_retains_displacement():
    output = rig.pump_output(4, 10, 1, 0)
    assert output.volume_per_stroke == pytest.approx(120 * pi / 9702)
    assert output.flow_rate == 0


def test_field_capacities_and_two_sizes_of_pipe_and_hole():
    # Each square inch of diameter squared gives 3π in³ per foot.
    unit = 3 * pi / 9702
    assert rig.pipe_capacity(4) == pytest.approx(16 * unit)
    assert rig.annular_capacity(10, 5) == pytest.approx(75 * unit)
    assert rig.open_hole_capacity(8, washout_factor=1.125) == pytest.approx(72 * unit)
    assert rig.annular_capacity(8, 6, washout_factor=1.125) == pytest.approx(36 * unit)
    assert rig.pipe_displacement(5, 4) == pytest.approx(9 * unit)
    assert rig.pipe_displacement(5, 4, closed_end=True) == pytest.approx(25 * unit)
    # 100 ft of 10/5/4 followed by 50 ft of 8/6/2 with 12.5% gross excess.
    # Length-weighted squares are 10,000 + 3,600 hole, 2,500 + 1,800
    # closed displacement, and 1,600 + 200 bore. Surface holds 20 bbl.
    rows = [rig.Section(100, 10, 5, 4), rig.Section(50, 8, 6, 2, 1.125)]
    result = rig.system_volumes(rows, surface_volume=20)
    assert result.hole == pytest.approx(13_600 * unit)
    assert result.pipe == pytest.approx(1800 * unit)
    assert result.annulus == pytest.approx(9300 * unit)
    assert result.open_end == pytest.approx(2500 * unit)
    assert result.closed_end == pytest.approx(4300 * unit)
    assert result.total == pytest.approx(11_100 * unit + 20)


def test_si_capacities_and_system_volumes():
    # Radii 0.10, 0.05 and 0.04 m. Gross hole area is 1.2 × 0.01π m².
    assert rig.pipe_capacity(80, units="si") == pytest.approx(0.0016 * pi)
    assert rig.open_hole_capacity(200, units="si", washout_factor=1.2) == pytest.approx(
        0.012 * pi
    )
    assert rig.annular_capacity(
        200, 100, units="si", washout_factor=1.2
    ) == pytest.approx(0.0095 * pi)
    assert rig.pipe_displacement(100, 80, units="si") == pytest.approx(0.0009 * pi)
    assert rig.pipe_displacement(100, 80, closed_end=True, units="si") == pytest.approx(
        0.0025 * pi
    )
    row = rig.Section(100, 200, 100, 80, 1.2)
    result = rig.system_volumes([row], surface_volume=3, units="si")
    assert result == pytest.approx(
        (1.2 * pi, 0.16 * pi, 0.95 * pi, 0.09 * pi, 0.25 * pi, 3 + 1.11 * pi)
    )


def test_circulation_with_and_without_a_return_line():
    # 0.1 bbl/stroke × 50 SPM = 5 bbl/min. 2.5 bbl to the shaker adds 25 strokes.
    times = rig.circulation_times(20, 75, 0.1, 50, return_line_volume=2.5)
    assert times.surface_to_bit == (200, 4)
    assert times.bottoms_up == (750, 15)
    assert times.lag == (775, 15.5)
    # 0.02 m³/stroke × 25 SPM = 0.5 m³/min. Retain fractional strokes.
    metric = rig.circulation_times(1.25, 5, 0.02, 25)
    assert metric.surface_to_bit == pytest.approx((62.5, 2.5))
    assert metric.bottoms_up == metric.lag == (250, 10)


def test_field_head_and_ecd():
    # 10 ppg × 0.052 = 0.52 psi/ft. 260 psi extra over 5000 ft adds 1 ppg.
    assert rig.pressure_gradient(10) == pytest.approx(0.52)
    assert rig.hydrostatic_pressure(10, 5000) == pytest.approx(2600)
    assert rig.hydrostatic_pressure(10, 0) == 0
    assert rig.equivalent_mud_weight(2860, 5000) == pytest.approx(11)
    assert rig.ecd(10, 5000, 0) == 10
    assert rig.ecd(10, 5000, 260) == pytest.approx(11)
    section = WellboreHydraulics(5, 4, 10, 10, 400, 5000, 20, 10)
    assert rig.ecd(10, 5000, 260) == section.ecd(260)


def test_si_head_and_ecd():
    # 1000 kg/m³ × 9.80665 m/s² × 100 m = 980665 Pa. 10% extra head
    # adds 100 kg/m³ of equivalent density.
    assert rig.pressure_gradient(1000, units="si") == pytest.approx(9.80665)
    assert rig.hydrostatic_pressure(1000, 100, units="si") == pytest.approx(980.665)
    assert rig.equivalent_mud_weight(980.665, 100, units="si") == pytest.approx(1000)
    assert rig.ecd(1000, 100, 98.0665, units="si") == pytest.approx(1100)


def test_field_rounding_is_separate_from_unit_conversion():
    # 1 ppg gives 12/231 psi/ft at standard gravity. 0.052 / (12/231) = 1.001.
    si = rig.hydrostatic_pressure(rig.to_si(10, "ppg"), 1524, units="si")
    assert rig.from_si(si, "psi") == pytest.approx(600_000 / 231)
    assert rig.hydrostatic_pressure(10, 5000) / rig.from_si(si, "psi") == pytest.approx(
        1.001
    )


def test_motor_speed_and_torque_in_both_unit_systems():
    # Field. Rotary plus 400 gpm × 1/4 rev/gal, or a slide with rotary stopped.
    assert rig.bit_rpm(60, 400, 0.25) == 160
    assert rig.bit_rpm(0, 400, 0.25) == 100
    curve = rig.EXAMPLE_TORQUE_TABLE_PSI_FT_LBF
    assert rig.motor_torque(0, curve) == 0
    assert rig.motor_torque(200, curve) == 1000
    assert rig.motor_torque(300, curve) == 1400  # halfway from 1000 to 1800 ft·lbf
    assert rig.motor_torque(400, curve) == 1800
    # SI. 1200 L/min × 0.1 rev/L, and a quarter of a 1200 N·m rise.
    assert rig.bit_rpm(30, 1200, 0.1) == 150
    assert rig.motor_torque(1250, [(1000, 500), (2000, 1700)]) == 800


def test_high_side_build_from_vertical_by_circular_arc():
    # 30° in 100 m with 9°/30 m. Radius 100/(π/6), TVD = R sin 30°,
    # departure = R(1 − cos 30°). The vertical reference points east.
    start = rig.SurveyStation(1000, 0, 90, tvd=1000)
    end = rig.project_slide(start, 9, 0, 100, units="si")
    radius = 600 / pi
    assert end.md == 1100
    assert end.inclination_deg == pytest.approx(30)
    assert end.azimuth_deg == pytest.approx(90)
    assert end.tvd == pytest.approx(1000 + radius / 2)
    assert end.north == pytest.approx(0, abs=1e-12)
    assert end.east == pytest.approx(radius * (1 - sqrt(3) / 2))
    assert rig.inverse_slide(start, 30, 90, 9, units="si") == pytest.approx((100, 0))


def test_horizontal_right_turn_across_north():
    # Heading 350° to 20°. Integrate dN/ds = cos A and dE/ds = sin A
    # over 300 ft at 10°/100 ft, giving radius 1800/π ft.
    start = rig.SurveyStation(5000, 90, 350, tvd=4000, north=120, east=-20)
    end = rig.project_slide(start, 10, 90, 300)
    radius = 1800 / pi
    assert end.md == 5300
    assert end.inclination_deg == pytest.approx(90)
    assert end.azimuth_deg == pytest.approx(20)
    assert end.tvd == pytest.approx(4000)
    assert end.north == pytest.approx(
        120 + radius * (sin(radians(20)) + sin(radians(10)))
    )
    assert end.east == pytest.approx(
        -20 + radius * (cos(radians(10)) - cos(radians(20)))
    )
    assert rig.inverse_slide(start, 90, 20, 10) == pytest.approx((300, 90))


def test_quarter_circle_in_an_inclined_plane():
    # An initial tangent (N,E,down) = (1/2,0,√3/2) turns toward east.
    # The quarter circle advances one radius along each of these axes.
    start = rig.SurveyStation(0, 30, 0)
    end = rig.project_slide(start, 9, 90, 1000)
    radius = 2000 / pi
    assert (end.inclination_deg, end.azimuth_deg) == pytest.approx((90, 90))
    assert (end.north, end.east, end.tvd) == pytest.approx(
        (radius / 2, radius, radius * sqrt(3) / 2)
    )
    assert rig.inverse_slide(start, 90, 90, 9) == pytest.approx((1000, 90))


@pytest.mark.parametrize(
    "units, length, motor_yield, face",
    [
        ("field", 125, 8, 45),
        ("si", 36, 5, 225),
        ("si", 24, 3, 270),
        ("field", 75, 8, 180),
    ],
)
def test_oblique_slide_round_trip_against_minimum_curvature(
    units, length, motor_yield, face
):
    start = rig.SurveyStation(2000, 40, 358, tvd=1700, north=-10, east=50)
    end = rig.project_slide(start, motor_yield, face, length, units=units)
    plan = rig.inverse_slide(
        start, end.inclination_deg, end.azimuth_deg, motor_yield, units=units
    )
    assert plan == pytest.approx((length, face), abs=1e-10)
    # The workflow expects measured depths in metres and starts at local zero.
    metres = 0.3048 if units == "field" else 1
    interval_m = 30.48 if units == "field" else 30
    stations = [
        dict(
            measured_depth_m=s.md * metres,
            inclination_deg=s.inclination_deg,
            azimuth_deg=s.azimuth_deg,
        )
        for s in (start, end)
    ]
    row = _minimum_curvature_survey(stations, interval_m)[-1]
    assert row["dls"] == pytest.approx(motor_yield, abs=1e-10)
    for name in ("north", "east", "tvd"):
        delta_m = (getattr(end, name) - getattr(start, name)) * metres
        assert delta_m == pytest.approx(row[name], abs=1e-10)


def test_zero_and_very_small_doglegs():
    start = rig.SurveyStation(100, 45, 10)
    assert rig.project_slide(start, 5, 270, 0) == start
    assert rig.inverse_slide(start, 45, 10, 5) == (0, 0)
    # 0.0000001° of pure build at 5°/100 ft takes 0.000002 ft.
    assert rig.inverse_slide(start, 45.0000001, 10, 5) == pytest.approx(
        (2e-6, 0), abs=1e-12
    )


def test_north_and_high_side_wrap_to_zero():
    start = rig.SurveyStation(0, 45, 0)
    assert rig.inverse_slide(start, 55, 360, 10) == pytest.approx((100, 0))
    end = rig.project_slide(start, 10, 360, 100)
    assert (end.inclination_deg, end.azimuth_deg) == pytest.approx((55, 0))


def test_near_half_circle_chord():
    # The chord of a circle subtending π − 1.745e−11 rad equals two radii
    # to within 4e−23 relative. A tilted arc stresses tangent cancellation.
    start = rig.SurveyStation(0, 20, 0)
    angle = 179.999999999
    end = rig.project_slide(start, angle, 0, 100)
    assert hypot(end.north, end.east, end.tvd) == pytest.approx(
        200 / radians(angle), rel=1e-12
    )


@pytest.mark.parametrize(
    "calculate",
    [
        lambda: rig.pump_output(0, 12, 1, 10),
        lambda: rig.pump_output(6, -1, 1, 10),
        lambda: rig.pump_output(6, 12, 0, 10),
        lambda: rig.pump_output(6, 12, 1.1, 10),
        lambda: rig.pump_output(6, 12, 1, -1),
        lambda: rig.pump_output(6, 12, 1, 10, kind="other"),
        lambda: rig.pump_output(6, 12, 1, 10, rod_diameter=1),
        lambda: rig.pump_output(6, 12, 1, 10, kind="duplex"),
        lambda: rig.pump_output(6, 12, 1, 10, kind="duplex", rod_diameter=6),
        lambda: rig.pump_output(6, 12, 1, 10, kind="duplex", rod_diameter=0),
        lambda: rig.pipe_capacity(-1),
        lambda: rig.open_hole_capacity(10, washout_factor=0.99),
        lambda: rig.annular_capacity(5, 5, washout_factor=1.5),
        lambda: rig.annular_capacity(5, 6),
        lambda: rig.pipe_displacement(5, 5, closed_end=True),
        lambda: rig.pipe_displacement(4, 5),
        lambda: rig.system_volumes([]),
        lambda: rig.system_volumes([rig.Section(-1, 8, 5, 4)]),
        lambda: rig.system_volumes([rig.Section(10, 8, 5, 4)], surface_volume=-1),
        lambda: rig.circulation_times(10, 20, 0.1, 0),
        lambda: rig.circulation_times(10, 20, 0, 100),
        lambda: rig.circulation_times(10, -1, 0.1, 100),
        lambda: rig.circulation_times(10, 20, 0.1, 100, return_line_volume=-1),
        lambda: rig.pressure_gradient(0),
        lambda: rig.hydrostatic_pressure(10, -1),
        lambda: rig.equivalent_mud_weight(-100, 10),
        lambda: rig.equivalent_mud_weight(100, 0),
        lambda: rig.ecd(10, 0, 10),
        lambda: rig.ecd(10, 100, -1),
        lambda: rig.bit_rpm(-1, 100, 0.1),
        lambda: rig.bit_rpm(50, -1, 0.1),
        lambda: rig.bit_rpm(50, 100, 0),
        lambda: rig.motor_torque(100, [(0, 0)]),
        lambda: rig.motor_torque(100, [(0, 0), (100, 5), (100, 6)]),
        lambda: rig.motor_torque(100, [(0, 0), (100, 5), (200, 4)]),
        lambda: rig.motor_torque(100, [(0, -1), (200, 1)]),
        lambda: rig.motor_torque(100, [(110, 0), (200, 5)]),
        lambda: rig.motor_torque(401, rig.EXAMPLE_TORQUE_TABLE_PSI_FT_LBF),
        lambda: rig.SurveyStation(-1, 45, 0),
        lambda: rig.SurveyStation(1, 181, 0),
        lambda: rig.SurveyStation(1, 0, -1),
        lambda: rig.project_slide(rig.SurveyStation(0, 0, 0), 0, 90, 100),
        lambda: rig.project_slide(rig.SurveyStation(0, 0, 0), 9, 90, -1),
        lambda: rig.project_slide(rig.SurveyStation(0, 0, 0), 9, 361, 100),
        lambda: rig.project_slide(rig.SurveyStation(0, 0, 0), 9, 90, 2000),
        lambda: rig.inverse_slide(rig.SurveyStation(0, 45, 0), 135, 180, 5),
        lambda: rig.inverse_slide(rig.SurveyStation(0, 45, 0), -1, 30, 5),
        lambda: rig.inverse_slide(rig.SurveyStation(0, 45, 0), 60, 40, -5),
        lambda: rig.to_si(1, "oz"),
        lambda: rig.from_si(-1, "bbl"),
        lambda: rig.pipe_capacity(10, units="metric"),
        lambda: rig.pump_output(6, 12, nan, 100),
        lambda: rig.pipe_capacity(inf),
        lambda: rig.open_hole_capacity(10, washout_factor=nan),
        lambda: rig.circulation_times(1, 2, inf, 3),
        lambda: rig.pressure_gradient(nan),
        lambda: rig.motor_torque(100, [(0, 0), (200, inf)]),
        lambda: rig.SurveyStation(0, nan, 0),
        lambda: rig.to_si(inf, "gpm"),
    ],
)
def test_invalid_inputs(calculate):
    with pytest.raises(ValueError):
        calculate()


def test_flags_are_distinct_from_numbers():
    with pytest.raises(TypeError):
        rig.pump_output(6, 12, True, 100)
    with pytest.raises(TypeError):
        rig.pipe_displacement(5, 4, closed_end="open")

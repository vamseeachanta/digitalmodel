# ABOUTME: Hand-verified tests for sail thrust, side force and heeling moment
# ABOUTME: from the apparent-wind triangle (alt_fuel_ship_sizing.sail_forces).
"""Tests for ``digitalmodel.alt_fuel_ship_sizing.sail_forces``.

The coefficients below are round synthetic numbers chosen so that every
expected value can be checked by hand. They are not data for any real rig.
Air density 1.2 kg/m3 is a round test input, not a recommended value.
"""

import math
from dataclasses import asdict

import numpy as np
import pytest
import yaml

from digitalmodel.alt_fuel_ship_sizing import (
    SailCoefficients,
    ThrustMatrix,
    WindRoseBin,
    apparent_wind,
    sail_forces_apparent,
    sail_forces_true,
    thrust_matrix_from_sail,
    thrust_per_area_table,
    wind_assist_saving,
)
from digitalmodel.alt_fuel_ship_sizing.constants import KNOT_MPS
from digitalmodel.alt_fuel_ship_sizing.workflow import _wind_inputs

RHO = 1.2
SYNTH = SailCoefficients.from_lists(
    rig="synthetic test rig",
    awa_deg=[0.0, 90.0, 180.0],
    cl=[0.0, 1.0, 0.0],
    cd=[0.1, 0.5, 1.0],
    source="round synthetic values for unit tests",
)


class TestApparentWind:
    def test_head_wind_adds_to_ship_speed(self):
        aw = apparent_wind(5.0, 10.0, 0.0)
        assert aw.aws_mps == pytest.approx(15.0)
        assert aw.awa_deg == pytest.approx(0.0)

    def test_beam_wind_equal_to_ship_speed_gives_45_deg(self):
        aw = apparent_wind(10.0, 10.0, 90.0)
        assert aw.aws_mps == pytest.approx(10.0 * math.sqrt(2.0))
        assert aw.awa_deg == pytest.approx(45.0)

    def test_following_wind_faster_than_ship(self):
        aw = apparent_wind(4.0, 10.0, 180.0)
        assert aw.aws_mps == pytest.approx(6.0)
        assert aw.awa_deg == pytest.approx(180.0)

    def test_following_wind_slower_than_ship_comes_from_ahead(self):
        aw = apparent_wind(10.0, 4.0, 180.0)
        assert aw.aws_mps == pytest.approx(6.0)
        assert aw.awa_deg == pytest.approx(0.0, abs=1e-9)

    def test_port_and_starboard_are_symmetric(self):
        a = apparent_wind(6.0, 9.0, 60.0)
        b = apparent_wind(6.0, 9.0, -60.0)
        assert (a.aws_mps, a.awa_deg) == pytest.approx((b.aws_mps, b.awa_deg))

    def test_negative_speed_rejected(self):
        with pytest.raises(ValueError):
            apparent_wind(-1.0, 5.0, 90.0)


class TestSailForces:
    def test_beam_apparent_wind_thrust_is_lift_side_is_drag(self):
        """AWA 90: q*A = 0.5*1.2*10^2*100 = 6000 N; L = 6000, D = 3000;
        X = L = 6000 N, Y = D = 3000 N, heel = 3000 * 20 = 60000 N m."""
        f = sail_forces_apparent(SYNTH, 100.0, 10.0, 90.0, RHO, 20.0)
        assert f.lift_n == pytest.approx(6000.0)
        assert f.drag_n == pytest.approx(3000.0)
        assert f.thrust_n == pytest.approx(6000.0)
        assert f.side_force_n == pytest.approx(3000.0)
        assert f.heeling_moment_nm == pytest.approx(60000.0)

    def test_head_apparent_wind_is_pure_drag(self):
        """AWA 0: CL 0, CD 0.1 -> X = -600 N, Y = 0."""
        f = sail_forces_apparent(SYNTH, 100.0, 10.0, 0.0, RHO)
        assert f.thrust_n == pytest.approx(-600.0)
        assert f.side_force_n == pytest.approx(0.0, abs=1e-9)

    def test_interpolated_angle_hand_verified(self):
        """AWA 45: CL 0.5, CD 0.3; q*A = 6000 N; L = 3000, D = 1800;
        X = (3000 - 1800) * sin45 = 848.528 N; Y = (3000 + 1800) * sin45
        = 3394.113 N."""
        f = sail_forces_apparent(SYNTH, 100.0, 10.0, 45.0, RHO)
        assert (f.cl, f.cd) == pytest.approx((0.5, 0.3))
        assert f.thrust_n == pytest.approx(1200.0 * math.sqrt(0.5))
        assert f.side_force_n == pytest.approx(4800.0 * math.sqrt(0.5))

    def test_true_wind_path_matches_apparent(self):
        """Ship 10 m/s, true beam wind 10 m/s -> AWS 14.142, AWA 45."""
        a = sail_forces_true(SYNTH, 100.0, 10.0, 10.0, 90.0, RHO, 15.0)
        b = sail_forces_apparent(SYNTH, 100.0, 10.0 * math.sqrt(2.0), 45.0, RHO, 15.0)
        assert a.thrust_n == pytest.approx(b.thrust_n)
        assert a.heeling_moment_nm == pytest.approx(b.heeling_moment_nm)

    def test_forces_scale_with_area_and_density(self):
        base = sail_forces_apparent(SYNTH, 100.0, 8.0, 70.0, RHO)
        scaled = sail_forces_apparent(SYNTH, 300.0, 8.0, 70.0, 2.0 * RHO)
        assert scaled.thrust_n == pytest.approx(6.0 * base.thrust_n)

    def test_angle_outside_polar_raises(self):
        narrow = SailCoefficients.from_lists(
            "narrow", [30.0, 150.0], [1.0, 1.0], [0.2, 0.2], "synthetic"
        )
        with pytest.raises(ValueError, match="outside"):
            sail_forces_apparent(narrow, 100.0, 10.0, 20.0, RHO)

    def test_missing_source_rejected(self):
        with pytest.raises(ValueError, match="source"):
            SailCoefficients.from_lists("x", [0.0, 180.0], [0.0, 0.0], [1.0, 1.0], " ")

    def test_non_positive_density_rejected(self):
        with pytest.raises(ValueError):
            sail_forces_apparent(SYNTH, 100.0, 10.0, 90.0, 0.0)


class TestTables:
    def test_thrust_per_area_table(self):
        """Row AWS 10: q = 60 N/m2; AWA 0 -> -6, AWA 90 -> 60, AWA 180
        -> CD 1.0 * 60 = 60 N/m2 (drag pushes the ship from astern)."""
        table = thrust_per_area_table(SYNTH, [0.0, 10.0], [0.0, 90.0, 180.0], RHO)
        assert table[0] == pytest.approx([0.0, 0.0, 0.0])
        assert table[1] == pytest.approx([-6.0, 60.0, 60.0])

    def test_matrix_feeds_route_saving(self):
        """Ship 10 kn; single bin TWS 10 m/s at TWA 90, probability 1.
        Saving = T [kN] * V [m/s] / eta_D, T from the true-wind forces."""
        v = 10.0 * KNOT_MPS
        matrix = thrust_matrix_from_sail(
            SYNTH, 1000.0, v, [5.0, 10.0, 15.0], [0.0, 90.0, 180.0], RHO
        )
        expected_kn = (
            sail_forces_true(SYNTH, 1000.0, v, 10.0, 90.0, RHO).thrust_n / 1000.0
        )
        assert matrix.thrust_kn[1][1] == pytest.approx(expected_kn)
        result = wind_assist_saving(
            matrix, [WindRoseBin(10.0, 90.0, 1.0)], 10.0, 5000.0, 0.7
        )
        assert result.expected_power_saving_kw == pytest.approx(expected_kn * v / 0.7)


def test_sail_matrix_is_speed_specific():
    def saving(speed_mps):
        matrix = thrust_matrix_from_sail(SYNTH, 1000, speed_mps, [10, 12], [90, 180], RHO)
        return wind_assist_saving(matrix, [WindRoseBin(12, 180, 1)], 15, 500, .65)

    v = 15 * KNOT_MPS
    for speed in (v, 7.717):  # 15 kn rounded to three decimal places in m/s
        expected = .5 * RHO * (12 - speed)**2 * v / .65
        assert saving(speed).expected_power_saving_kw == pytest.approx(expected)
    for speed in (v * 1.0011, 10 * KNOT_MPS):
        with pytest.raises(ValueError, match="speed"):
            saving(speed)


def test_following_wind_cannot_use_a_nearby_ship_speed():
    def demand(speed_mps, knots=np.int32(15)):
        matrix = thrust_matrix_from_sail(SYNTH, 1000, speed_mps, [14, 16], [90, 180], RHO)
        return wind_assist_saving(
            matrix, [WindRoseBin(16, 180, 1)], knots, np.int32(500), 0.65
        ).effective_shaft_power_kw

    # Synthetic following wind, CD = 1. At 15 kn the remaining demand is
    # 500 - 0.6 * (16 - v)**2 * v / 0.65 kW, with v = 15 * 1852 / 3600.
    v = 15 * 1852 / 3600
    assert demand(v) == pytest.approx(11.25997008547)
    for speed in (14.99 * KNOT_MPS, 15.01 * KNOT_MPS, v - 0.0001, 7.716):
        with pytest.raises(ValueError, match="speed"):
            demand(speed)

    # The two ways of converting 12 kn differ by one floating-point step.
    converted = 12 * 1852 / 3600
    assert demand(converted, 12) == 0  # saving exceeds the 500 kW cap
    with pytest.raises(ValueError, match="speed"):
        demand(converted - math.ulp(converted), 12)


def test_sail_speed_and_wind_inputs_require_real_numbers():
    grid = ([14, 16], [90, 180], [[1, 2], [3, 4]])
    rose = [WindRoseBin(16, 180, 1)]
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(1, "ns"),
                np.datetime64("2026-01-01"), 1j, "bad"):
        with pytest.raises(ValueError, match="ship_speed_mps"):
            ThrustMatrix(*grid, ship_speed_mps=bad)
        for i in range(4):
            values = [15, 500, 0.65, 0]
            values[i] = bad
            with pytest.raises(ValueError):
                wind_assist_saving(ThrustMatrix(*grid), rose, *values)
    with pytest.raises(ValueError, match="matrix"):
        wind_assist_saving(None, rose, 15, 500, 0.65)
    with pytest.raises(ValueError, match="thrust_kn"):
        ThrustMatrix([14, 16], [90, 180], [[1, None], [2, None]])
    with pytest.raises(ValueError, match="thrust_kn"):
        ThrustMatrix([14, 16], [90, 180], [[1, np.ma.masked], [2, np.ma.masked]])


def test_sail_matrix_yaml_round_trip_keeps_speed():
    matrix = thrust_matrix_from_sail(
        SYNTH, 1000, 10 * KNOT_MPS, [10, 12], [90, 180], RHO
    )
    settings = dict(
        thrust_matrix=asdict(matrix),
        wind_rose=[dict(tws_mps=12, twa_deg=180, probability=1)],
        propulsive_efficiency=0.65,
    )
    wind = _wind_inputs(yaml.safe_load(yaml.safe_dump(settings)))
    with pytest.raises(ValueError, match="different ship speed"):
        wind_assist_saving(wind.matrix, wind.wind_rose, 15, 500, wind.propulsive_efficiency)
    assert wind.matrix == matrix


def test_yaml_matrix_inputs_distinguish_absent_and_invalid_speed():
    matrix = dict(tws_mps=[10, 12], twa_deg=[90, 180], thrust_kn=[[1, 2], [3, 4]])
    settings = dict(
        thrust_matrix=matrix,
        wind_rose=[dict(tws_mps=12, twa_deg=180, probability=1)],
        propulsive_efficiency=0.65,
    )
    assert _wind_inputs(settings).matrix.ship_speed_mps is None
    matrix["ship_speed_mps"] = np.int32(5)
    assert _wind_inputs(settings).matrix.ship_speed_mps == 5
    for bad in (None, -1, True, np.bool_(False), np.nan, np.inf, np.ma.masked,
                np.timedelta64(5, "ns"), np.datetime64("NaT"), 5j, "bad"):
        matrix["ship_speed_mps"] = bad
        with pytest.raises((TypeError, ValueError), match="ship_speed_mps"):
            _wind_inputs(settings)
    matrix.update(ship_speed_mps=5, thrust_kn=[[1, None], [3, None]])
    with pytest.raises((TypeError, ValueError), match="thrust_kn"):
        _wind_inputs(settings)


def test_sail_matrix_inputs_refuse_non_numeric_data_before_calculation():
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None,
                np.timedelta64(1, "s"), np.datetime64("NaT"), 1j, "bad"):
        for index in range(5):
            values = [np.int32(1000), np.int32(5), [10, 12], [90, 180], RHO]
            if index in (2, 3):
                values[index][0] = bad
            else:
                values[index] = bad
            with pytest.raises((TypeError, ValueError)):
                thrust_matrix_from_sail(SYNTH, *values)
    with pytest.raises(ValueError, match="coefficients"):
        thrust_matrix_from_sail(None, 1000, 5, [10, 12], [90, 180], RHO)

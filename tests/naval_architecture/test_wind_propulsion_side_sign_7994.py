"""Fix F4 of the wind_propulsion module report (#7994): the side force keeps its side.

Before F4, folding mirrored winds onto one angle gave both winds the
same side force and heel moment.

Hand values: CL = 1.0, CD = 0.1, A = 100 m^2, rho = 1.225 kg/m^3,
AWS = 10 m/s, |AWA| = 60 deg: q = 61.25 Pa, L = 6125 N, D = 612.5 N,
Y = L cos 60 + D sin 60 = 3062.5 + 530.440560 = 3592.940560 N,
X = L sin 60 - D cos 60 = 5304.405598 - 306.25 = 4998.155598 N,
M = 15 m * Y = 53894.108397 N m.
"""
import math

import numpy as np
import pytest

from digitalmodel.wind_propulsion.aero import (
    AngleCoefficients, Rig, heel_angle_deg, sail_forces, sail_forces_true_wind, side_sign,
)
from digitalmodel.wind_propulsion.sources import Source

SRC = Source("synthetic polar", "test table", "to verify")
POLAR = AngleCoefficients((0.0, 180.0), (1.0, 1.0), (0.1, 0.1), SRC)
RIG = Rig(rig_type="wing_sail", area_m2=100.0, coefficients=POLAR, z_ref_m=20.0, heel_lever_m=15.0)

Y_HAND = 6125.0 * 0.5 + 612.5 * math.sqrt(3.0) / 2.0
X_HAND = 6125.0 * math.sqrt(3.0) / 2.0 - 612.5 * 0.5


def test_starboard_wind_hand_values_unchanged():
    f = sail_forces(RIG, 10.0, 60.0)
    assert f.side_force_n == pytest.approx(Y_HAND, rel=1e-12)
    assert f.side_force_n == pytest.approx(3592.940560, abs=1e-6)
    assert f.thrust_n == pytest.approx(X_HAND, rel=1e-12)
    assert f.heel_moment_nm == pytest.approx(15.0 * Y_HAND, rel=1e-12)


@pytest.mark.parametrize("port_awa", [-60.0, 300.0, -420.0])
def test_port_wind_reverses_side_force_and_heel_moment(port_awa):
    f = sail_forces(RIG, 10.0, port_awa)
    assert f.awa_deg == pytest.approx(60.0)
    assert f.side_force_n == pytest.approx(-Y_HAND, rel=1e-12)
    assert f.heel_moment_nm == pytest.approx(-15.0 * Y_HAND, rel=1e-12)
    assert f.thrust_n == pytest.approx(X_HAND, rel=1e-12)


@pytest.mark.parametrize("awa", [0.0, 180.0])
def test_head_and_stern_winds_keep_the_same_projection(awa):
    f = sail_forces(RIG, 10.0, awa)
    assert f.side_force_n == pytest.approx(sail_forces(RIG, 10.0, -awa).side_force_n, rel=1e-12)


def test_true_wind_route_keeps_the_side():
    stbd = sail_forces_true_wind(RIG, 6.0, 10.0, 90.0)
    port = sail_forces_true_wind(RIG, 6.0, 10.0, -90.0)
    assert stbd.side_force_n > 0.0
    assert port.side_force_n == pytest.approx(-stbd.side_force_n, rel=1e-12)
    assert port.heel_moment_nm == pytest.approx(-stbd.heel_moment_nm, rel=1e-12)
    assert port.thrust_n == pytest.approx(stbd.thrust_n, rel=1e-12)
    assert port.awa_deg == pytest.approx(stbd.awa_deg, rel=1e-12)


def test_port_heel_angle_is_negative():
    m = sail_forces(RIG, 10.0, -60.0).heel_moment_nm
    assert heel_angle_deg(m, 1000.0, 2.0) == pytest.approx(-heel_angle_deg(-m, 1000.0, 2.0))
    assert heel_angle_deg(m, 1000.0, 2.0) < 0.0


@pytest.mark.parametrize("awa", [60.0, -60.0, 300.0])
def test_unit_coefficient_table_rebuilds_the_signed_side_force(awa):
    from digitalmodel.wind_propulsion.performance import unit_coefficient_table

    row = unit_coefficient_table([10.0], [awa])[0]
    y = 100.0 * (1.0 * row["side_per_cl_n_m2"] + 0.1 * row["side_per_cd_n_m2"])
    assert y == pytest.approx(sail_forces(RIG, 10.0, awa).side_force_n, rel=1e-12)


@pytest.mark.parametrize("dtype", [int, np.float32])
def test_unit_coefficient_table_accepts_numpy_angles(dtype):
    from digitalmodel.wind_propulsion.performance import unit_coefficient_table

    rows = unit_coefficient_table([10.0], np.arange(0, 181, 90, dtype=dtype))
    # Y/A per unit CL = q cos(AWA), with q = 0.5 * 1.225 * 10² Pa.
    assert [row["side_per_cl_n_m2"] for row in rows] == pytest.approx([61.25, 0.0, -61.25])


@pytest.mark.parametrize("angle", [math.nan, math.inf, -math.inf, True, np.bool_(True), "90"])
def test_side_sign_requires_a_finite_direction(angle):
    with pytest.raises(ValueError, match="angle_deg"):
        side_sign(angle)


def test_projection_can_reverse_aft_of_the_beam():
    y = -6125.0 / 2 + 612.5 * math.sqrt(3) / 2
    for angle, expected in [(120, y), (-120, -y), (-300, Y_HAND)]:
        forces = sail_forces(RIG, 10.0, angle)
        assert forces.side_force_n == pytest.approx(expected, rel=1e-12)
        assert forces.heel_moment_nm == pytest.approx(15 * expected, rel=1e-12)

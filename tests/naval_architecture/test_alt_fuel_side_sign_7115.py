"""Fix F5 of the alt_fuel_ship_sizing module report (#7115): the side force keeps its sign.

On the reviewed revision ``sail_forces_apparent`` returned ``abs(Y)``, so a side
force towards the wind (a negative lift coefficient, or a broad apparent wind
angle where the lift points to windward) looked the same as one to leeward.
The sign convention after the fix: angles are still folded to [0, 180] deg by
port/starboard symmetry, and ``side_force_n`` and ``heeling_moment_nm`` are
positive to leeward (away from the side the wind comes from), negative to
windward.

Hand values: A = 100 m^2, rho = 1.225 kg/m^3, AWS = 10 m/s, so
q A = 0.5 x 1.225 x 100 x 100 = 6125 N.
* CL = -1.0, CD = 0.1, AWA = 60 deg: L = -6125 N, D = 612.5 N,
  Y = L cos 60 + D sin 60 = -3062.5 + 530.440560 = -2532.059440 N,
  X = L sin 60 - D cos 60 = -5304.405598 - 306.25 = -5610.655598 N,
  M = 30 m x Y = -75961.783 N m.
* CL = 1.0, CD = 0.1, AWA = 150 deg: Y = 6125 cos 150 + 612.5 sin 150
  = -5304.405598 + 306.25 = -4998.155598 N.
* CL = 1.0, CD = 0.1, AWA = 60 deg: Y = 3062.5 + 530.440560 = 3592.940560 N.
"""

import math

import pytest

from digitalmodel.alt_fuel_ship_sizing import SailCoefficients, sail_forces_apparent

NEG = SailCoefficients.from_lists(
    "synthetic rig", [0.0, 180.0], [-1.0, -1.0], [0.1, 0.1], "synthetic test polar")
POS = SailCoefficients.from_lists(
    "synthetic rig", [0.0, 180.0], [1.0, 1.0], [0.1, 0.1], "synthetic test polar")

S60, C60 = math.sqrt(3.0) / 2.0, 0.5


def test_negative_lift_gives_a_windward_side_force():
    f = sail_forces_apparent(NEG, 100.0, 10.0, 60.0, 1.225, 30.0)
    assert f.lift_n == pytest.approx(-6125.0, rel=1e-12)
    assert f.side_force_n == pytest.approx(-6125.0 * C60 + 612.5 * S60, rel=1e-12)
    assert f.side_force_n == pytest.approx(-2532.059440, abs=1e-6)
    assert f.heeling_moment_nm == pytest.approx(30.0 * f.side_force_n, rel=1e-12)
    assert f.heeling_moment_nm == pytest.approx(-75961.783, abs=1e-3)
    assert f.thrust_n == pytest.approx(-5610.655598, abs=1e-6)


def test_broad_angle_lift_points_to_windward():
    f = sail_forces_apparent(POS, 100.0, 10.0, 150.0, 1.225, 30.0)
    assert f.side_force_n == pytest.approx(-6125.0 * S60 + 612.5 * C60, rel=1e-12)
    assert f.side_force_n == pytest.approx(-4998.155598, abs=1e-6)
    assert f.heeling_moment_nm < 0.0


def test_leeward_side_force_unchanged():
    f = sail_forces_apparent(POS, 100.0, 10.0, 60.0, 1.225, 30.0)
    assert f.side_force_n == pytest.approx(3592.940560, abs=1e-6)
    assert f.heeling_moment_nm == pytest.approx(30.0 * 3592.940560, abs=1e-3)


@pytest.mark.parametrize("awa", [-60.0, 300.0])
def test_port_wind_folds_with_the_same_leeward_sign(awa):
    f = sail_forces_apparent(NEG, 100.0, 10.0, awa, 1.225, 30.0)
    assert f.awa_deg == pytest.approx(60.0)
    assert f.side_force_n == pytest.approx(-2532.059440, abs=1e-6)

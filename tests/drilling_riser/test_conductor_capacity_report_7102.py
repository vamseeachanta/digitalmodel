"""conductor_capacity: hand-worked values and input refusals (#7102).

Comparators are hand arithmetic on synthetic inputs, written out below with
``math`` only; no rig, soil or project data are used.

Defects fixed here:
- F24: an integer too large for a float, or finite inputs whose powers or
  products leave the float range, raised ``OverflowError`` or returned an
  infinite result; each now raises ``ValueError``.
- F25: a boolean section length in ``submerged_string_weight_to_depth`` was
  read as 1 m (``True``); it is now refused.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.drilling_riser import conductor_capacity as cc


def test_weights_by_hand():
    # 0.9144 m OD, 0.8636 m ID (25.4 mm wall), steel 7850 kg/m3.
    do, di = 0.9144, 0.8636
    steel = math.pi / 4 * (do**2 - di**2) * 7850.0
    assert cc.tubular_mass_per_length(do, di, 7850.0) == pytest.approx(steel, rel=1e-12)
    # pi/4 x (0.83612736 - 0.74580496) m2 x 7850 kg/m3 = 0.0709390 m2 x 7850 kg/m3.
    assert steel == pytest.approx(556.8715, rel=1e-6)
    # Seawater 1025 kg/m3 inside and out: steel mass less the steel volume's buoyancy.
    apparent = cc.apparent_mass_per_length(do, di, 7850.0, 1025.0, 1025.0)
    assert apparent == pytest.approx(steel * (1 - 1025.0 / 7850.0), rel=1e-12)
    # Two segments: 100 kg/m x 5 m and 50 kg/m x 4 m -> 700 kg -> 6867 N at g = 9.81.
    assert cc.string_weight([(100.0, 5.0), (50.0, 4.0)]) == pytest.approx(6867.0, rel=1e-12)
    # 3 m stick-up, 2 m below mudline: 5 m of the first section only, plus a 10 kg top mass.
    assert cc.submerged_string_weight_to_depth(
        2.0, 3.0, [(100.0, 5.0), (50.0, math.inf)], top_mass=10.0
    ) == pytest.approx(510.0 * 9.81, rel=1e-12)
    assert cc.weight_on_bit(1000.0, 0.8) == pytest.approx(800.0, rel=1e-12)


def test_soil_profiles_by_hand():
    z = [0.0, 10.0, 20.0]
    # Constant 6 kN/m3 submerged unit weight: 60 and 120 kPa.
    assert cc.effective_overburden_profile(z, [6.0, 6.0, 6.0]) == pytest.approx([0.0, 60.0, 120.0])
    # Su = 2 + 1.5 z: running averages 2, 9.5 and 17 kPa (linear profile, mean of the ends).
    assert cc.depth_averaged_profile(z, [2.0, 17.0, 32.0]) == pytest.approx([2.0, 9.5, 17.0])
    assert cc.unit_end_bearing_clay(20.0) == pytest.approx(180.0, rel=1e-12)
    # Unit resistance 10, 20, 30 on a constant width 2: increments 30 and 50 per metre x 10 m.
    shaft = cc.cumulative_shaft_resistance(z, [10.0, 20.0, 30.0], [2.0, 2.0, 2.0])
    assert shaft.increments == pytest.approx((0.0, 300.0, 500.0))
    assert shaft.cumulative == pytest.approx((0.0, 300.0, 800.0))
    assert cc.factored_resistance(800.0, 2.0) == pytest.approx(400.0)


def test_cement_jetting_lateral_and_torsion_by_hand():
    assert cc.cement_bonded_length(80.0, 30.0) == 50.0
    assert cc.cement_bonded_length(80.0, 90.0) == 0.0
    # pi x 0.508 m x 100 kPa (1e5 Pa) x 50 m.
    assert cc.cement_bond_capacity(0.508, 1e5, 50.0) == pytest.approx(
        math.pi * 0.508 * 1e5 * 50.0, rel=1e-12
    )
    # SPE 77357 form at t = 1 day: 2 + log10(1) = 2.
    q = cc.jetted_conductor_capacity(500.0, 10.0, 0.9144, 60.0, 1.0)
    assert q == pytest.approx(500.0 + 0.055 * 10.0 * 2.0 * math.pi * 0.9144 * 60.0, rel=1e-12)
    # The time cap: 100 days is read as 10 days (2 + 1 = 3).
    assert cc.jetted_conductor_capacity(0.0, 10.0, 1.0, 1.0, 100.0) == pytest.approx(
        0.055 * 10.0 * 3.0 * math.pi, rel=1e-12
    )
    # Matlock: Su 10 kPa, sigma'v 30 kPa, z 5 m, D 1 m, J 0.5: 30 + 30 + 25 = 85 kPa < 9 Su = 90 kPa.
    # At z 10 m the wedge gives 110 kPa, so the 90 kPa flow-around limit governs.
    assert cc.matlock_shallow_pressure(10.0, 30.0, 5.0, 1.0) == pytest.approx(85.0)
    assert cc.matlock_ultimate_pressure(10.0, 30.0, 5.0, 1.0) == pytest.approx(85.0)
    assert cc.matlock_ultimate_pressure(10.0, 30.0, 10.0, 1.0) == pytest.approx(90.0)
    torsion = cc.shaft_torsional_resistance([0.0, 300.0, 500.0], [2.0, 2.0, 2.0])
    assert torsion.cumulative == pytest.approx((0.0, 300.0, 800.0))
    # Solid 0.1 m bar at 100 MPa: T = tau pi D^3 / 16.
    assert cc.tube_torsional_yield_torque(0.1, 0.0, 100e6) == pytest.approx(
        100e6 * math.pi * 0.1**3 / 16, rel=1e-12
    )


@pytest.mark.parametrize(
    "call",
    [
        lambda: cc.tubular_mass_per_length(10**400, 0.5, 7850.0),
        lambda: cc.tubular_mass_per_length(1e200, 0.0, 7850.0),
        lambda: cc.apparent_mass_per_length(1e200, 0.0, 7850.0, 1025.0, 1025.0),
        lambda: cc.cement_bond_capacity(1e200, 1e200, 1e200),
        lambda: cc.tube_torsional_yield_torque(1e100, 0.0, 1.0),
        lambda: cc.string_weight([(1e300, 1e300)]),
        lambda: cc.jetted_conductor_capacity(0.0, 1e300, 1e300, 1e300, 1.0),
        lambda: cc.cumulative_shaft_resistance([0.0, 1e300], [1e300, 1e300], [1.0, 1.0]),
        lambda: cc.effective_overburden_profile([0.0, 1e300], [1e300, 1e300]),
    ],
)
def test_f24_out_of_range_inputs_raise_value_error(call):
    with pytest.raises(ValueError):
        call()


def test_f25_boolean_section_length_is_refused():
    with pytest.raises(ValueError):
        cc.submerged_string_weight_to_depth(5.0, 0.0, [(100.0, True), (50.0, math.inf)])


@pytest.mark.parametrize("depth", [5.0, 6.0])
@pytest.mark.parametrize("length", [True, False])
def test_f25_checks_lengths_beyond_requested_depth(depth, length):
    with pytest.raises(ValueError, match="section length"):
        cc.submerged_string_weight_to_depth(depth, 0.0, [(100.0, 6.0), (50.0, length)])

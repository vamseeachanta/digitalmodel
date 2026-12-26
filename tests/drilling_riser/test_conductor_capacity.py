"""Hand-worked checks of the conductor axial/lateral/torsional capacity building blocks."""
import math

import pytest

from digitalmodel.drilling_riser import conductor_capacity as C


def test_masses_and_weights():
    assert C.tubular_mass_per_length(1.0, 0.0, 1000.0) == pytest.approx(250 * math.pi)
    assert C.fluid_column_mass_per_length(2.0, 1000.0) == pytest.approx(1000 * math.pi)
    # same fluid inside and out: steel mass less the displaced steel volume
    m = C.apparent_mass_per_length(1.0, 0.8, 7850.0, 1025.0, 1025.0)
    assert m == pytest.approx(math.pi / 4 * 0.36 * (7850 - 1025))
    assert C.string_weight([(100.0, 10.0), (50.0, 20.0)], gravity=10.0) == pytest.approx(20000.0)
    # 30 m below mudline + 5 m stick-up through a 20 m section and an open-ended one
    w = C.submerged_string_weight_to_depth(30.0, 5.0, [(100.0, 20.0), (50.0, math.inf)], top_mass=500.0, gravity=10.0)
    assert w == pytest.approx((500 + 2000 + 750) * 10)
    assert C.weight_on_bit(1000.0, 0.8) == pytest.approx(800.0)


def test_soil_profiles():
    z = [0.0, 10.0, 30.0]
    assert C.effective_overburden_profile(z, [6.0, 6.0, 8.0]) == pytest.approx([0.0, 60.0, 200.0])
    # Su from 0 to 20 kPa over 10 m then 20 to 40 over 20 m: averages 10 and (100 + 600)/30
    assert C.depth_averaged_profile(z, [0.0, 20.0, 40.0]) == pytest.approx([0.0, 10.0, 700 / 30])
    assert C.unit_end_bearing_clay(50.0) == pytest.approx(450.0)


def test_shaft_resistance_and_factors():
    res = C.cumulative_shaft_resistance([0.0, 10.0, 20.0], [0.0, 10.0, 20.0], [2.0, 2.0, 2.0])
    assert res.cumulative == pytest.approx((0.0, 100.0, 400.0))
    assert C.factored_resistance(300.0, 1.5) == pytest.approx(200.0)
    tq = C.shaft_torsional_resistance([0.0, 100.0, 300.0], [1.0, 1.0, 1.0])
    assert tq.cumulative == pytest.approx((0.0, 50.0, 200.0))


def test_cement_bond():
    assert C.cement_bonded_length(80.0, 30.0) == 50.0
    assert C.cement_bonded_length(20.0, 30.0) == 0.0
    assert C.cement_bond_capacity(0.5, 100.0, 10.0) == pytest.approx(500 * math.pi)


def test_jetted_capacity_set_up():
    # at t = 0.01 day the set-up term vanishes
    assert C.jetted_conductor_capacity(1000.0, 20.0, 0.9, 60.0, 0.01) == pytest.approx(1000.0)
    q = C.jetted_conductor_capacity(1000.0, 20.0, 0.9, 60.0, 1.0)
    assert q == pytest.approx(1000 + 0.055 * 20 * 2 * math.pi * 0.9 * 60)
    # capped at 10 days by default
    assert C.jetted_conductor_capacity(1000.0, 20.0, 0.9, 60.0, 100.0) == pytest.approx(
        C.jetted_conductor_capacity(1000.0, 20.0, 0.9, 60.0, 10.0))
    assert C.jetted_conductor_capacity(weight_on_bit_kn=1000.0, average_undrained_shear_strength=20.0,
                                       diameter=0.9, penetration=60.0, time_days=0.01) == pytest.approx(1000.0)


def test_weight_on_bit_newtons_to_jetted_capacity_kilonewtons():
    # 1,250 kN submerged string weight in N, R = 0.8: Q0 = 1,000,000 N = 1,000 kN
    wob_n = C.weight_on_bit(1.25e6, 0.8)
    assert wob_n == pytest.approx(1.0e6)
    q = C.jetted_conductor_capacity(wob_n / 1000.0, 20.0, 0.9, 60.0, 1.0)
    # 1,000 + 0.055 * 20 * 2 * pi * 0.9 * 60 = 1,373.22 kN
    assert q == pytest.approx(1000.0 + 2.2 * math.pi * 0.9 * 60.0)
    assert q == pytest.approx(1373.22, abs=0.01)


def test_skin_friction_profile_alpha_method():
    # alpha = 0.5 psi^-0.5 for psi = Su/sigma' <= 1 and 0.5 psi^-0.25 above, capped at 1
    f = C.skin_friction_profile([20.0, 40.0, 60.0], [80.0, 40.0, 10.0])
    assert f[0] == pytest.approx(0.5 * 0.25**-0.5 * 20.0)  # psi 0.25: alpha 1.0 -> 20 kPa
    assert f[1] == pytest.approx(0.5 * 40.0)  # psi 1: alpha 0.5
    assert f[2] == pytest.approx(0.5 * 6.0**-0.25 * 60.0)  # psi 6: alpha 0.3195
    f_soft = C.skin_friction_profile([10.0], [160.0])  # psi 1/16: alpha would be 2, capped at 1
    assert f_soft[0] == pytest.approx(10.0)
    with pytest.raises(ValueError):
        C.skin_friction_profile([20.0, 40.0], [80.0])


def test_matlock_and_tube_torsion():
    assert C.matlock_shallow_pressure(20.0, 30.0, 4.0, 1.0) == pytest.approx(60 + 30 + 40)
    assert C.matlock_deep_pressure(20.0) == 180.0
    assert C.matlock_ultimate_pressure(20.0, 30.0, 4.0, 1.0) == pytest.approx(130.0)
    assert C.matlock_ultimate_pressure(20.0, 300.0, 40.0, 1.0) == pytest.approx(180.0)
    j = math.pi / 32 * (1.0 - 0.8**4)
    assert C.tube_torsional_yield_torque(1.0, 0.8, 100.0) == pytest.approx(100 * j / 0.5)

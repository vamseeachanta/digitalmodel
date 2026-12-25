"""conductor_capacity revision L hand values and F24-F26 refusals (report revision L, #7102)."""
import math

import pytest

from digitalmodel.drilling_riser import conductor_capacity as C

# Synthetic jetted conductor: 0.9144 m (36 in) OD, 60 m penetration, Su 2 kPa at
# the mudline rising 1.5 kPa/m, submerged unit weight 6 kN/m3. Not field data.
Z = [0.0, 20.0, 40.0, 60.0]
SU = [2.0 + 1.5 * z for z in Z]
GAMMA = [6.0] * 4
D = 0.9144


def test_worked_jetted_conductor_by_hand():
    sv = C.effective_overburden_profile(Z, GAMMA, surface_stress=0.0)
    assert sv == pytest.approx([0.0, 120.0, 240.0, 360.0], rel=1e-12)
    su_avg = C.depth_averaged_profile(Z, SU)
    # linear Su: the running average is the mid-depth value 2 + 0.75 z
    assert su_avg == pytest.approx([2.0, 17.0, 32.0, 47.0], rel=1e-12)
    # psi = Su / sigma' = 32/120, 62/240, 92/360, all <= 1: alpha = 0.5 psi^-0.5
    f = C.skin_friction_profile(SU, [1.0e-9] + sv[1:])
    for su, s, fi in zip(SU[1:], sv[1:], f[1:]):
        assert fi == pytest.approx(min(0.5 * (su / s) ** -0.5, 1.0) * su, rel=1e-12)
    q0 = C.weight_on_bit(1.25e6, 0.8) / 1000.0
    assert q0 == pytest.approx(1000.0, rel=1e-12)
    q1 = C.jetted_conductor_capacity(q0, su_avg[-1], D, Z[-1], 1.0)
    assert q1 == pytest.approx(1000.0 + 0.055 * 47.0 * 2.0 * math.pi * D * 60.0, rel=1e-12)
    q10 = C.jetted_conductor_capacity(q0, su_avg[-1], D, Z[-1], 10.0)
    assert q10 - q0 == pytest.approx(1.5 * (q1 - q0), rel=1e-12)
    # Matlock at 2 m (Su 5 kPa, sigma' 12 kPa): the shallow wedge 15 + 12 + 5.468 = 32.468 kPa
    # governs over 9 Su = 45 kPa; at 10 m (Su 17, sigma' 60) the shallow form is 203.957 kPa,
    # so the flow-around 9 Su = 153 kPa governs.
    p2 = C.matlock_ultimate_pressure(5.0, 12.0, 2.0, D)
    assert p2 == pytest.approx(15.0 + 12.0 + 0.5 * 5.0 * 2.0 / D, rel=1e-12)
    assert p2 == pytest.approx(32.468, abs=5e-4)
    assert C.matlock_ultimate_pressure(17.0, 60.0, 10.0, D) == pytest.approx(153.0, rel=1e-12)


def test_f24_huge_integer_raises_value_error():
    with pytest.raises(ValueError, match="outer_diameter"):
        C.tubular_mass_per_length(10**400, 0.0, 7850.0)
    with pytest.raises(ValueError, match="mass_per_length"):
        C.string_weight([(10**400, 1.0)])


@pytest.mark.parametrize("length", [True, -math.inf])
def test_f25_bad_section_length_raises_value_error(length):
    with pytest.raises(ValueError, match="section length"):
        C.submerged_string_weight_to_depth(30.0, 5.0, [(100.0, length), (50.0, math.inf)])


def test_f26_negative_width_or_diameter_raises_value_error():
    with pytest.raises(ValueError, match="widths"):
        C.cumulative_shaft_resistance([0.0, 10.0], [5.0, 5.0], [-2.0, -2.0])
    with pytest.raises(ValueError, match="diameters"):
        C.shaft_torsional_resistance([0.0, 100.0], [-1.0, -1.0])

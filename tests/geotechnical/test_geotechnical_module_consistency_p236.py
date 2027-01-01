"""Whole-module checks from the combined geotechnical PR (pilot P236).

One case, every function that calculates it: mudmat bearing in mudmat.py,
mudmat_vhm.py and mudmat_sizing.py; clay pile friction in piles.py,
pile_capacity.py and pile_axial_cases.py. Plus the input-check faults found
in the module review that none of the thirteen source PRs had.
Synthetic inputs; no site data.
"""
import decimal
import math

import numpy as np
import pytest

from digitalmodel.geotechnical import mudmat_sizing, mudmat_vhm, pile_capacity, piles, pisa_py
from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
from digitalmodel.geotechnical.pile_axial_cases import evaluate_case, expand_cases

# Undrained square base B = L = 5 m at the seabed, su 20 kPa, V 1000 kN, H 100 kN.
# A' = 25 m2; Nc = 2 + pi = 5.141593; sc = 1 + 0.2 B'/L' = 1.2; dc = 1 (D = 0);
# ic = 0.5 + 0.5 sqrt(1 - H/(A' su)) = 0.5 + 0.5 sqrt(0.8) = 0.947214;
# q = 20 x 5.141593 x 1.2 x 0.947214 = 116.884475 kPa; V_ult = 25 q = 2922.112 kN;
# sliding su A' = 500 kN.
HAND_V_ULT = 25 * 20 * (2 + math.pi) * 1.2 * (0.5 + 0.5 * math.sqrt(0.8))


def test_hand_value_is_what_the_hand_calculation_says():
    assert HAND_V_ULT == pytest.approx(2922.112, abs=1e-3)


def test_mudmat_bearing_is_the_same_from_all_three_entry_points():
    direct = mudmat_bearing_capacity(
        width_b_m=5, length_l_m=5, embedment_depth_m=0, condition="undrained",
        submerged_unit_weight_kn_m3=6, vertical_load_kn=1000,
        undrained_shear_strength_kpa=20, horizontal_load_kn=100)
    clay = {"name": "c", "status": "synthetic", "basis": "generic", "condition": "undrained",
            "submerged_unit_weight_kn_m3": 6.0, "undrained_shear_strength_kpa": 20.0}
    (case,) = mudmat_vhm.expand_cases(
        widths_m=[5.0], lengths_m=[5.0], embedments_m=[0.0], soil_profiles=[clay],
        load_cases=[{"name": "v", "vertical_kn": 1000.0, "horizontal_kn": 100.0,
                     "moment_knm": 0.0}])
    vhm = mudmat_vhm.evaluate_case(case)
    sized = mudmat_sizing.size_mudmat(
        width_candidates_m=[5.0], aspect_ratio=1.0, vertical_load_kn=1000,
        horizontal_load_kn=100, undrained_shear_strength_kpa=20,
        submerged_unit_weight_kn_m3=6, factor_of_safety=1.0).evaluations[0]
    assert direct.vertical_capacity_kn == pytest.approx(HAND_V_ULT, rel=1e-12)
    assert 1000 / vhm["bearing_utilisation"] == pytest.approx(HAND_V_ULT, rel=1e-12)
    assert sized.vertical_capacity_kn == pytest.approx(HAND_V_ULT, rel=1e-12)
    assert direct.sliding_capacity_kn == sized.sliding_capacity_kn == 500.0
    assert 100 / vhm["sliding_utilisation"] == pytest.approx(500.0, rel=1e-12)


def test_clay_pile_friction_is_the_same_from_all_three_entry_points():
    # D 1 m closed, L 20 m, su 50 kPa, gamma' 5 kN/m3, 1 m slices at mid-depth stress.
    # Hand: alpha = min(1, 0.5 psi^-0.5) for psi = su/sigma' <= 1, else 0.5 psi^-0.25;
    # Qs = sum(alpha su pi D h) = 1587.899 kN; tip 9 x 50 x pi/4 = 353.429 kN.
    su, gamma, d, length = 50.0, 5.0, 1.0, 20.0
    hand = 0.0
    for i in range(20):
        psi = su / (gamma * (i + 0.5))
        alpha = min(1.0, 0.5 * psi ** -0.5 if psi <= 1 else 0.5 * psi ** -0.25)
        hand += alpha * su * math.pi * d
    assert hand == pytest.approx(1587.899, abs=1e-3)
    profile = {"name": "c", "status": "s", "basis": "g", "type": "clay",
               "submerged_unit_weight_kn_m3": gamma, "su_mudline_kpa": su,
               "su_gradient_kpa_per_m": 0.0}
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[d], penetrations_m=[length],
                           soil_profiles=[profile], tip_condition="closed")
    rows = [(1.0, su, gamma * (i + 0.5)) for i in range(20)]
    layers = [dict(type="clay", thickness_m=t, su_kpa=s, sigma_v_kpa=v) for t, s, v in rows]
    by_case = evaluate_case(case)
    by_layers = piles.axial_capacity(d, length, layers, tip_condition="closed")
    by_alpha = pile_capacity.alpha_method_capacity_multilayer(d, rows, tip_condition="closed")
    for shaft in (by_case["skin_friction_kn"], by_layers.skin_friction_kn, by_alpha.skin_friction_kn):
        assert shaft == pytest.approx(hand, rel=1e-12)
    assert by_case["end_bearing_kn"] == pytest.approx(9 * 50 * math.pi / 4, rel=1e-12)


def test_end_bearing_clay_does_not_wrap_fixed_width_integers():
    # #6171: 9 x 50 = 450 kPa; uint8 arithmetic gave 194 and int8 gave -62 on main.
    for kind in (np.uint8, np.int8, np.int32):
        assert piles.end_bearing_clay(kind(50), kind(9)).unit_bearing_kpa == 450.0


@pytest.mark.parametrize("value", [np.int32(1000), np.float32(1000.0), decimal.Decimal("1000")])
def test_mudmat_sizing_accepts_real_scalars_through_common_validate(value):
    # Found in the module review: sizing had its own numbers.Real check, so a
    # Decimal was refused there and accepted by mudmat_bearing_capacity.
    result = mudmat_sizing.size_mudmat(
        width_candidates_m=[5.0], aspect_ratio=1.0, vertical_load_kn=value,
        horizontal_load_kn=100, undrained_shear_strength_kpa=20,
        submerged_unit_weight_kn_m3=6, factor_of_safety=1.0)
    assert result.evaluations[0].vertical_capacity_kn == pytest.approx(HAND_V_ULT, rel=1e-12)


@pytest.mark.parametrize("bad", [math.nan, math.inf, True, np.bool_(True), None, "1000",
                                 np.timedelta64(1, "s"), 1 + 0j])
def test_mudmat_sizing_refuses_unusual_inputs(bad):
    with pytest.raises(ValueError, match="vertical_load_kn"):
        mudmat_sizing.size_mudmat(
            width_candidates_m=[5.0], aspect_ratio=1.0, vertical_load_kn=bad,
            horizontal_load_kn=100, undrained_shear_strength_kpa=20,
            submerged_unit_weight_kn_m3=6, factor_of_safety=1.0)


def _dunkirk(dr):
    return pisa_py.pisa_dunkirk_sand_py(depth_m=5.0, sigma_v_kpa=50.0, relative_density=dr,
                                        g0_kpa=50000.0, diameter_m=5.0, embedded_length_m=20.0)


def test_pisa_density_accepts_numpy_floats_like_python_floats():
    # Found in the module review: isinstance(dr, (int, float)) refused np.float32
    # and NumPy integers while every other PISA input went through common.validate.
    assert _dunkirk(np.float64(0.75)) == _dunkirk(0.75)
    assert _dunkirk(np.float32(0.5)) == _dunkirk(0.5)  # 0.5 is exact in float32


@pytest.mark.parametrize("bad", [True, np.bool_(True), math.nan, None, "0.6", 1.2, -0.1])
def test_pisa_density_refuses_unusual_inputs(bad):
    with pytest.raises(ValueError, match="relative_density"):
        _dunkirk(bad)

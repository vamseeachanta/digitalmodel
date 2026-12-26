"""Head rotation and displacement and moment profiles of run_lateral_pile_case (#7317).

Comparator: Hetenyi (1946) semi-infinite beam on a linear Winkler foundation, the
deflection line already used for equation 19a in test_lateral_pile_cases_7317.py.
End force H: y = (2 H beta / k) exp(-beta z) cos(beta z), so y'(0) = -2 H beta^2 / k.
End couple M: y = -(2 M beta^2 / k) exp(-beta z) (cos(beta z) - sin(beta z)), so
|y'(0)| = 4 M beta^3 / k. beta = (k / 4 EI)^(1/4).
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.geotechnical.lateral_pile_cases import run_lateral_pile_case

K, EI = 40000.0, 10000.0
BETA = (K / (4 * EI)) ** 0.25  # 1 1/m


def winkler(shear: float, moment: float) -> dict:
    return {
        "geometry": {"diameter_m": 1.0, "embedded_length_m": 12.0, "ei_kn_m2": EI},
        "soil": {"method": "linear_winkler", "modulus_kn_m2": K},
        "load_case": {"head_shear_kn": shear, "head_moment_kn_m": moment, "cyclic": False},
        "numerics": {"nodes": 481},
    }


def test_head_rotation_under_shear_matches_hetenyi():
    result = run_lateral_pile_case(winkler(100.0, 0.0))
    assert result["head_rotation_rad"] == pytest.approx(-2 * 100.0 * BETA**2 / K, rel=0.005)


def test_head_rotation_under_moment_matches_hetenyi():
    result = run_lateral_pile_case(winkler(0.0, 50.0))
    assert abs(result["head_rotation_rad"]) == pytest.approx(4 * 50.0 * BETA**3 / K, rel=0.005)


def test_profiles_are_returned_at_every_node_and_agree_with_the_summary():
    result = run_lateral_pile_case(winkler(100.0, 0.0))
    depths = result["depths_m"]
    displacement = result["displacement_profile_m"]
    moment = result["moment_profile_kn_m"]
    assert len(depths) == len(displacement) == len(moment) == 481
    assert depths[0] == 0.0 and depths[-1] == pytest.approx(12.0)
    assert displacement[0] == result["head_displacement_m"]
    peak = max(range(len(moment)), key=lambda i: abs(moment[i]))
    assert abs(moment[peak]) == result["max_moment_kn_m"]
    assert depths[peak] == result["max_moment_depth_m"]
    # Closed-form deflection line at beta z = pi/4 (z = 0.785 m, node 31 at h = 0.025 m).
    z = depths[31]
    expected = 2 * 100.0 * BETA / K * math.exp(-BETA * z) * math.cos(BETA * z)
    assert displacement[31] == pytest.approx(expected, rel=0.02)


# Invented inputs: the soft-clay base case of test_lateral_pile_cases_7317.py and the
# 8 m monopile (L/D = 4) of test_lateral_pile_pisa_7317.py.
@pytest.mark.parametrize("geometry, soil", [
    ({"diameter_m": 1.0, "embedded_length_m": 30.0, "ei_kn_m2": 2.0e6},
     {"method": "matlock_1970_soft_clay",
      "layers": [{"top_m": 0.0, "bottom_m": 30.0, "su_kpa": 20.0,
                  "effective_unit_weight_kn_m3": 6.0, "eps50": 0.02, "j": 0.5}]}),
    ({"diameter_m": 8.0, "embedded_length_m": 32.0, "ei_kn_m2": 3.0e9},
     {"method": "pisa_cowden_clay_py",
      "layers": [{"top_m": 0.0, "bottom_m": 32.0, "su_kpa": 80.0, "g0_kpa": 5.0e4}]}),
])
def test_every_method_returns_head_rotation_and_profiles(geometry, soil):
    spec = {"geometry": geometry, "soil": soil,
            "load_case": {"head_shear_kn": 100.0, "head_moment_kn_m": 0.0}}
    result = run_lateral_pile_case(spec)
    assert result["head_rotation_rad"] < 0.0
    assert len(result["displacement_profile_m"]) == len(result["depths_m"]) == 121
    assert len(result["moment_profile_kn_m"]) == 121

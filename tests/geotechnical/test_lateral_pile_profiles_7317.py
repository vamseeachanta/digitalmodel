"""Head rotation and displacement and moment profiles of run_lateral_pile_case (#7317).

Comparator: Hetenyi (1946) semi-infinite beam on a linear Winkler foundation, the
deflection line already used for equation 19a in test_lateral_pile_cases_7317.py.
End force H: y = (2 H beta / k) exp(-beta z) cos(beta z), so y'(0) = -2 H beta^2 / k.
End couple M: y = -(2 M beta^2 / k) exp(-beta z) (cos(beta z) - sin(beta z)), so
|y'(0)| = 4 M beta^3 / k. beta = (k / 4 EI)^(1/4).
End-couple moment line: EI y'' = -M exp(-beta z) (cos(beta z) + sin(beta z)), so
EI y''(0) = -M (the natural boundary condition; M is conjugate to +dy/dz).
End-force moment line: EI y'' = (H / beta) exp(-beta z) sin(beta z), zero at z = 0.
"""

from __future__ import annotations

import datetime
import math

import numpy as np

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
    # Closed-form deflection line at node 31 (h = 0.025 m, so z = 0.775 m and beta z = 0.775).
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


def _couple_line(moment: float, z: float) -> float:
    return -moment * math.exp(-BETA * z) * (math.cos(BETA * z) + math.sin(BETA * z))


def _force_line(shear: float, z: float) -> float:
    return shear / BETA * math.exp(-BETA * z) * math.sin(BETA * z)


@pytest.mark.parametrize("shear, moment", [(0.0, 50.0), (100.0, 50.0), (0.0, -50.0)])
def test_head_moment_profile_is_the_applied_couple(shear, moment):
    # beta = 1 1/m, h = 12/480 = 0.025 m. M only: EI y''(0) = -50, EI y''(0.025) = -49.969.
    result = run_lateral_pile_case(winkler(shear, moment))
    profile, depths = result["moment_profile_kn_m"], result["depths_m"]
    assert profile[0] == -moment
    for node in (1, 31):
        z = depths[node]
        assert profile[node] == pytest.approx(
            _couple_line(moment, z) + _force_line(shear, z), rel=2e-3, abs=5e-3)
    # The free toe of a non-PISA method carries no moment.
    assert profile[-1] == 0.0


def test_peak_moment_under_a_head_couple_is_at_the_head():
    # H = 100, M = 50: EI y'' = 50 exp(-z) (sin z - cos z); |.| peaks at z = 0 (50 kN m);
    # the interior extremum is 50 exp(-pi/2) = 10.39 kN m at z = pi/2.
    for nodes, shear in ((121, 0.0), (481, 100.0)):
        spec = winkler(shear, 50.0) | {"numerics": {"nodes": nodes}}
        result = run_lateral_pile_case(spec)
        assert result["max_moment_kn_m"] == 50.0
        assert result["max_moment_depth_m"] == 0.0


def test_unloaded_ends_are_positive_zero():
    result = run_lateral_pile_case(winkler(100.0, 0.0))
    profile = result["moment_profile_kn_m"]
    assert math.copysign(1.0, profile[0]) == 1.0 and profile[0] == 0.0
    assert math.copysign(1.0, profile[-1]) == 1.0 and profile[-1] == 0.0


def test_numpy_integer_and_missing_head_moment_match_floats():
    base = run_lateral_pile_case(winkler(100.0, 50.0))
    spec = winkler(np.int64(100), np.int32(50))
    spec["numerics"] = {"nodes": np.int64(481)}
    assert run_lateral_pile_case(spec)["moment_profile_kn_m"] == base["moment_profile_kn_m"]
    spec = winkler(100.0, 0.0)
    del spec["load_case"]["head_moment_kn_m"]
    assert run_lateral_pile_case(spec) == run_lateral_pile_case(winkler(100.0, 0.0))


_REFUSED = [True, np.bool_(True), np.ma.masked, float("nan"), float("inf"), None,
            np.timedelta64(5), np.datetime64("2026-12-26"), datetime.timedelta(seconds=5),
            datetime.datetime(2026, 12, 26), complex(50.0, 0.0), "50", "fifty"]


@pytest.mark.parametrize("value", _REFUSED, ids=repr)
@pytest.mark.parametrize("block, key", [
    ("load_case", "head_shear_kn"), ("load_case", "head_moment_kn_m"),
    ("geometry", "embedded_length_m"), ("geometry", "ei_kn_m2"), ("geometry", "diameter_m"),
    ("geometry", "shear_rigidity_kn"),
    ("soil", "modulus_kn_m2"), ("numerics", "nodes"), ("numerics", "relaxation"),
    ("numerics", "max_iterations"), ("numerics", "force_tolerance_kn"),
])
def test_malformed_inputs_are_refused(block, key, value):
    spec = winkler(100.0, 50.0)
    spec[block][key] = value
    with pytest.raises((TypeError, ValueError)):
        run_lateral_pile_case(spec)


def test_timoshenko_winkler_profiles_converge():
    # Synthetic semi-infinite solution with u = exp(-z), y = .04u² - .01u.
    # V' = 40000 y, M' = -V, M = 10000 theta', V = 8000 (y' - theta).
    # V(0) = -400, M(0) = 0. The far end has negligible effect at the head.
    spec = winkler(400, 0)
    spec["geometry"]["shear_rigidity_kn"] = np.int32(8000)
    errors = []
    for n in (121, 241, 481):
        spec["numerics"]["nodes"] = n
        r = run_lateral_pile_case(spec)
        errors.append(abs(r["head_displacement_m"] - 0.03))
    assert errors[0] > errors[1] > errors[2]
    assert errors[-1] < 2e-5
    h = r["depths_m"][1]
    u = np.exp(-np.array(r["depths_m"]))
    mid = u[:-1] * math.exp(-h / 2)
    theta = np.array(r["element_rotation_rad"])
    shear = 8000 * (np.diff(r["displacement_profile_m"]) / h - theta)
    assert r["head_rotation_rad"] == pytest.approx(-0.02, abs=2e-5)
    np.testing.assert_allclose(theta, 0.02 * mid**2 - 0.04 * mid, atol=2e-5)
    np.testing.assert_allclose(shear, 400 * mid - 800 * mid**2, atol=0.3)
    np.testing.assert_allclose(r["moment_profile_kn_m"], 400 * (u - u**2), atol=0.15)


@pytest.mark.parametrize("key, value", [("nodes", 4), ("nodes", 121.5), ("relaxation", 0.0),
                                        ("relaxation", 1.5), ("grid_ratio", 1.0),
                                        ("max_iterations", 0)])
def test_numerics_outside_their_domain_are_refused(key, value):
    spec = winkler(100.0, 0.0)
    spec["numerics"][key] = value
    with pytest.raises(ValueError):
        run_lateral_pile_case(spec)


@pytest.mark.parametrize("value", _REFUSED, ids=repr)
def test_malformed_layer_fields_and_cyclic_flag_are_refused(value):
    spec = {"geometry": {"diameter_m": 1.0, "embedded_length_m": 30.0, "ei_kn_m2": 2.0e6},
            "soil": {"method": "matlock_1970_soft_clay",
                     "layers": [{"top_m": 0.0, "bottom_m": 30.0, "su_kpa": value,
                                 "effective_unit_weight_kn_m3": 6.0, "eps50": 0.02, "j": 0.5}]},
            "load_case": {"head_shear_kn": 100.0, "cyclic": False}}
    with pytest.raises((TypeError, ValueError)):
        run_lateral_pile_case(spec)
    spec["soil"]["layers"][0]["su_kpa"] = 20.0
    if not isinstance(value, (bool, np.bool_)):
        spec["load_case"]["cyclic"] = value
        with pytest.raises(TypeError, match="cyclic"):
            run_lateral_pile_case(spec)


def test_missing_head_shear_and_missing_layer_column_are_refused():
    spec = winkler(100.0, 0.0)
    del spec["load_case"]["head_shear_kn"]
    with pytest.raises(KeyError, match="head_shear_kn"):
        run_lateral_pile_case(spec)
    spec = {"geometry": {"diameter_m": 8.0, "embedded_length_m": 32.0, "ei_kn_m2": 3.0e9},
            "soil": {"method": "pisa_cowden_clay_py",
                     "layers": [{"top_m": 0.0, "bottom_m": 32.0, "su_kpa": 80.0}]},
            "load_case": {"head_shear_kn": 100.0}}
    with pytest.raises((KeyError, ValueError), match="g0_kpa"):
        run_lateral_pile_case(spec)

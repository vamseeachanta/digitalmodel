# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Lateral pile (p-y) method catalogue, case generator and worked matrix (#7317).

Independent check: Beams on Elastic Foundation (1946), section 9, equation 19a,
printed page 24: y0 = 2 H beta / k, beta = (k / (4 EI))**0.25.
All pile, soil and load values in the matrix are assumed examples, not data.
"""

import math

import pytest
import yaml

from digitalmodel.geotechnical.lateral_pile_cases import (
    expand_case_matrix,
    load_py_methods,
    run_lateral_pile_case,
    write_case_specs,
)
from digitalmodel.geotechnical.lateral_soil_response import SandPoint, sand_loading_factor_one
from digitalmodel.geotechnical.py_curves import SoftClay, soft_clay_py


def base_case():
    return {
        "geometry": {"diameter_m": 1.0, "embedded_length_m": 30.0, "ei_kn_m2": 2.0e6},
        "soil": {"method": "matlock_1970_soft_clay", "layers": [
            {"top_m": 0.0, "bottom_m": 30.0, "su_kpa": 20.0,
             "effective_unit_weight_kn_m3": 6.0, "eps50": 0.02, "j": 0.5},
        ]},
        "load_case": {"head_shear_kn": 100.0, "head_moment_kn_m": 0.0, "cyclic": False},
        "numerics": {"nodes": 121},
    }


def test_catalogue_validates_and_states_gaps():
    methods = load_py_methods()
    assert set(methods) >= {"matlock_1970_soft_clay", "api_sand", "linear_winkler",
                            "reese_1975_stiff_clay", "pisa_monopile"}
    for row in methods.values():
        assert row["source_ids"], row["id"]
        if row["status"] == "implemented":
            assert row["function"].startswith("digitalmodel.geotechnical.")
        else:
            assert row["status"] == "not_established"
            assert "not established" in row["gap"]
            assert row["constants"] == {}


def test_catalogue_constants_match_the_implemented_curves():
    """API RP 2A-WSD (2000) 6.8.2/6.8.3; OpenPile matlock_1970 and api_sand notes."""
    clay = load_py_methods()["matlock_1970_soft_clay"]["constants"]
    soil = SoftClay(20.0, 6.0, 0.02, 0.5)
    deep = soft_clay_py(soil, depth_m=40.0, diameter_m=1.0, displacements_m=(0, 1.0))
    assert deep.ultimate_kn_m == clay["deep_su_coefficient"] * 20.0 * 1.0
    shallow = soft_clay_py(soil, depth_m=0.0, diameter_m=1.0, displacements_m=(0, 1.0))
    assert shallow.ultimate_kn_m == clay["shallow_su_coefficient"] * 20.0
    assert deep.y50_m == pytest.approx(clay["y50_eps50_factor"] * 0.02 * 1.0)
    peak = clay["static_peak_y_over_y50"] * deep.y50_m
    at_peak = soft_clay_py(soil, depth_m=40.0, diameter_m=1.0, displacements_m=(0, peak))
    assert at_peak.curve.resistances[1] == pytest.approx(deep.ultimate_kn_m)
    sand = load_py_methods()["api_sand"]["constants"]
    point = SandPoint(10.0, 1.0, 9000.0, 2.0, 3.0, 40.0, 1.0e7)
    assert sand_loading_factor_one(point, cyclic=True) == sand["cyclic_factor_a"]
    assert sand_loading_factor_one(point, cyclic=False) == sand["minimum_static_factor_a"]


def test_worked_matrix_has_eighteen_unique_cases_and_round_trips(tmp_path):
    cases = expand_case_matrix(base_case(), {
        "geometry.diameter_m": [1.0, 2.0],
        "soil.layers.0.su_kpa": [10.0, 20.0, 40.0],
        "load_case.head_shear_kn": [50.0, 100.0, 200.0],
    })
    assert len(cases) == 18
    assert len({case["case_id"] for case in cases}) == 18
    assert cases[0]["schema"] == "lateral-pile-case/1"
    assert base_case()["geometry"]["diameter_m"] == 1.0
    paths = write_case_specs(cases, tmp_path)
    assert len(paths) == 18
    assert yaml.safe_load(paths[5].read_text()) == cases[5]


def test_linear_winkler_case_reproduces_hetenyi_equation_19a():
    """k=40000 kN/m², EI=10000 kN m²: beta=1 1/m, y0=2*100*1/40000=0.005 m."""
    spec = {
        "geometry": {"diameter_m": 1.0, "embedded_length_m": 12.0, "ei_kn_m2": 10000.0},
        "soil": {"method": "linear_winkler", "modulus_kn_m2": 40000.0},
        "load_case": {"head_shear_kn": 100.0, "head_moment_kn_m": 0.0, "cyclic": False},
        "numerics": {"nodes": 481},
    }
    result = run_lateral_pile_case(spec)
    beta = (40000.0 / (4 * 10000.0)) ** 0.25
    assert result["head_displacement_m"] == pytest.approx(2 * 100.0 * beta / 40000.0, rel=0.02)
    # From the same deflection line y=y0 exp(-beta z) cos(beta z), M=-EI y'' =
    # (H/beta) exp(-beta z) sin(beta z): peak at beta z = pi/4.
    expected_moment = 100.0 / beta * math.exp(-math.pi / 4) * math.sin(math.pi / 4)
    assert result["max_moment_kn_m"] == pytest.approx(expected_moment, rel=0.02)
    assert result["max_moment_depth_m"] == pytest.approx(math.pi / 4 / beta, abs=0.1)


def test_soft_clay_matrix_responds_in_the_expected_direction():
    cases = expand_case_matrix(base_case(), {
        "soil.layers.0.su_kpa": [10.0, 40.0],
        "load_case.head_shear_kn": [50.0, 200.0],
    })
    results = {(c["soil"]["layers"][0]["su_kpa"], c["load_case"]["head_shear_kn"]):
               run_lateral_pile_case(c) for c in cases}
    assert results[(10.0, 50.0)]["head_displacement_m"] > results[(40.0, 50.0)]["head_displacement_m"]
    assert results[(10.0, 200.0)]["head_displacement_m"] > results[(10.0, 50.0)]["head_displacement_m"]
    for result in results.values():
        assert abs(result["force_balance_kn"]) < 1e-3
        assert result["method"] == "matlock_1970_soft_clay"


def test_not_established_method_is_refused_with_its_gap():
    spec = base_case()
    spec["soil"]["method"] = "pisa_monopile"
    with pytest.raises(ValueError, match="not established"):
        run_lateral_pile_case(spec)


def test_matrix_rejects_unknown_paths_and_empty_axes():
    with pytest.raises(KeyError):
        expand_case_matrix(base_case(), {"geometry.length": [1.0]})
    with pytest.raises(ValueError):
        expand_case_matrix(base_case(), {"geometry.diameter_m": []})

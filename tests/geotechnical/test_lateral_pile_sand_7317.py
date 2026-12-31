# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""API sand spring builder in the lateral pile case generator (#7317).

Independent check: a free-head long pile on springs whose modulus rises
linearly with depth (E = n_h z) has a closed-form nondimensional head
deflection y0 = Ay H T**3 / EI with T = (EI / n_h)**0.2. Ay is computed here
with an independent collocation solver (scipy solve_bvp): 2.4292 at
L/T = 8 and 12. Matlock and Reese (1960, free-head long pile, z/T = 0) give
2.435; that table was not read in this run, so the recalled value is held
only to 0.5 % and the solver comparison uses the collocation value.
At small displacement the API sand law A pu tanh(k z y / (A pu)) reduces to
p = k z y, i.e. n_h = k.
All pile, soil and load values below are assumed examples, not data; C1, C2,
C3 and k are caller inputs, not values read from the API figures.
"""

import math

import numpy as np
import pytest
from scipy.integrate import solve_bvp

from digitalmodel.geotechnical.lateral_pile_cases import (
    expand_case_matrix,
    load_py_methods,
    run_lateral_pile_case,
)
from digitalmodel.geotechnical.lateral_soil_response import SandPoint, sand_resistance_n_per_m

EI = 1.0e6  # kN m2
K = 1.0e4  # kN/m3, assumed


def sand_case(head_shear_kn=10.0, nodes=481):
    return {
        "geometry": {"diameter_m": 1.0, "embedded_length_m": 30.0, "ei_kn_m2": EI},
        "soil": {"method": "api_sand", "layers": [
            {"top_m": 0.0, "bottom_m": 30.0, "effective_unit_weight_kn_m3": 10.0,
             "c1": 3.0, "c2": 3.5, "c3": 50.0, "subgrade_modulus_kn_m3": K},
        ]},
        "load_case": {"head_shear_kn": head_shear_kn, "head_moment_kn_m": 0.0, "cyclic": False},
        "numerics": {"nodes": nodes},
    }


def _collocation_ay(length_over_t=12.0):
    """Ay from EI y'''' + n_h z y = 0 in nondimensional form (H=EI=n_h=1)."""
    def ode(z, y):
        return np.vstack([y[1], y[2], y[3], -z * y[0]])

    def bc(ya, yb):
        # Head: zero moment, unit shear; toe: zero moment and shear.
        return np.array([ya[2], ya[3] + 1.0, yb[2], yb[3]])

    z = np.linspace(0.0, length_over_t, 400)
    guess = np.zeros((4, z.size))
    sol = solve_bvp(ode, bc, z, guess, tol=1e-8, max_nodes=100000)
    assert sol.success
    return abs(float(sol.sol(0.0)[0]))


def test_catalogue_row_names_the_generator_and_has_no_open_builder_gap():
    row = load_py_methods()["api_sand"]
    assert row["status"] == "implemented"
    assert "does not yet build sand springs" not in row["gap"]
    assert {"c1", "c2", "c3", "subgrade_modulus_kn_m3",
            "effective_unit_weight_kn_m3"} <= set(row["required_inputs"])


def test_sand_case_reproduces_linear_modulus_closed_form():
    ay = _collocation_ay()
    assert ay == pytest.approx(2.435, rel=0.005)
    t = (EI / K) ** 0.2
    result = run_lateral_pile_case(sand_case(10.0))
    expected = ay * 10.0 * t**3 / EI
    assert result["method"] == "api_sand"
    assert result["head_displacement_m"] == pytest.approx(expected, rel=0.02)
    assert abs(result["force_balance_kn"]) < 1e-3


def test_sand_springs_soften_under_larger_load():
    small = run_lateral_pile_case(sand_case(10.0, nodes=241))
    large = run_lateral_pile_case(sand_case(1000.0, nodes=241))
    assert large["head_displacement_m"] / 1000.0 > 1.05 * small["head_displacement_m"] / 10.0
    assert abs(large["force_balance_kn"]) < 1e-2


def test_spring_values_match_the_sand_law_in_si_units():
    from digitalmodel.geotechnical.lateral_pile_cases import _curves, DEFAULT_NUMERICS
    spec = sand_case()
    depths = (0.0, 2.0, 10.0)
    curves = _curves(spec, depths, DEFAULT_NUMERICS)
    point = SandPoint(10.0, 1.0, 10.0e3, 3.0, 3.5, 50.0, K * 1e3)
    y = curves[2].displacements_m[60]
    assert curves[2].resistance_at(y) == pytest.approx(
        sand_resistance_n_per_m(point, y, cyclic=False) / 1e3, rel=1e-12)
    assert curves[0].resistances[-1] == 0.0
    assert curves[2].symmetric


def test_sand_matrix_expands_over_inputs():
    cases = expand_case_matrix(sand_case(), {
        "geometry.diameter_m": [1.0, 2.0],
        "soil.layers.0.subgrade_modulus_kn_m3": [5.0e3, 1.0e4, 2.0e4],
        "load_case.cyclic": [False, True],
    })
    assert len(cases) == 12
    assert len({c["case_id"] for c in cases}) == 12


@pytest.mark.parametrize("missing", ["c1", "c2", "c3", "subgrade_modulus_kn_m3",
                                     "effective_unit_weight_kn_m3"])
def test_sand_inputs_have_no_defaults(missing):
    spec = sand_case()
    del spec["soil"]["layers"][0][missing]
    with pytest.raises(ValueError, match=missing):
        run_lateral_pile_case(spec)


def _two_layer_case(lower_gamma=9.0):
    spec = sand_case()
    first = dict(spec["soil"]["layers"][0], bottom_m=10.0)
    second = dict(first, top_m=10.0, bottom_m=30.0, effective_unit_weight_kn_m3=lower_gamma)
    spec["soil"]["layers"] = [second, first]  # order in the spec does not matter
    return spec


def test_layered_sand_uses_integrated_vertical_effective_stress():
    """OpenPile 1.0.3 api_sand: Pmax = min(C3 s D, C1 s X + C2 s D), s = sigma'_v.

    Hand values: sigma'_v(20 m) = 10 kN/m3 x 10 m + 9 kN/m3 x 10 m = 190 kPa.
    """
    from digitalmodel.geotechnical.lateral_pile_cases import _curves, DEFAULT_NUMERICS
    curves = _curves(_two_layer_case(), (0.0, 5.0, 20.0), DEFAULT_NUMERICS)
    for depth, curve, sigma_kpa in ((5.0, curves[1], 50.0), (20.0, curves[2], 190.0)):
        pu = min((3.0 * depth + 3.5 * 1.0) * sigma_kpa, 50.0 * 1.0 * sigma_kpa)
        a = max(3.0 - 0.8 * depth / 1.0, 0.9)
        for y in (curve.displacements_m[30], curve.displacements_m[-1]):
            expected = a * pu * math.tanh(K * depth * y / (a * pu))
            assert curve.resistance_at(y) == pytest.approx(expected, rel=1e-9)
    assert curves[0].resistances[-1] == 0.0


def test_equal_unit_weight_layers_match_the_single_layer_case():
    split = run_lateral_pile_case(_two_layer_case(lower_gamma=10.0) | {"numerics": {"nodes": 241}})
    single = run_lateral_pile_case(sand_case(nodes=241))
    assert split["head_displacement_m"] == pytest.approx(single["head_displacement_m"], rel=1e-12)


def test_lighter_lower_layer_softens_the_response_at_large_load():
    light = run_lateral_pile_case(_two_layer_case(lower_gamma=5.0) | {"numerics": {"nodes": 241}})
    uniform = run_lateral_pile_case(sand_case(1000.0, nodes=241))
    light_large = run_lateral_pile_case(
        _two_layer_case(lower_gamma=5.0) | {"numerics": {"nodes": 241},
                                            "load_case": {"head_shear_kn": 1000.0,
                                                          "head_moment_kn_m": 0.0,
                                                          "cyclic": False}})
    assert light["head_displacement_m"] > 0
    assert light_large["head_displacement_m"] > uniform["head_displacement_m"]
    assert abs(light_large["force_balance_kn"]) < 1e-2


@pytest.mark.parametrize("top, bottom", [(12.0, 30.0), (8.0, 30.0)])
def test_layer_gaps_and_overlaps_are_refused(top, bottom):
    spec = _two_layer_case()
    spec["soil"]["layers"][0].update(top_m=top, bottom_m=bottom)
    with pytest.raises(ValueError, match="contiguous"):
        run_lateral_pile_case(spec)


def test_layers_must_cover_the_embedded_length():
    spec = sand_case()
    spec["soil"]["layers"][0]["bottom_m"] = 20.0
    with pytest.raises(ValueError, match="cover"):
        run_lateral_pile_case(spec)

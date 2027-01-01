# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""PISA distributed-load springs in the lateral pile case runner (#7317).

Independent check (clay): at small displacement the PISA conic reduces to its
initial slope, p_bar = k v_bar, so p = k G0 v with no dependence on su. With
the Cowden calibration k = k_p1 + k_p2 z/D (OpenPile 1.0.3 cowden_clay, as
recorded in data/lateral_pile/data.json), the soil modulus is
E(z) = G0 (k_p1 + k_p2 z/D). The head deflection of a free-head, free-toe beam
EI y'''' + E(z) y = 0 is computed here with an independent collocation solver
(scipy solve_bvp), not with the finite-difference solver under test.

All pile, soil and load values are assumed examples, not data.
"""

import math

import numpy as np
import pytest
from scipy.integrate import solve_bvp

from digitalmodel.geotechnical.lateral_pile_cases import (
    DEFAULT_NUMERICS,
    _curves,
    _layer_at,
    expand_case_matrix,
    load_py_methods,
    run_lateral_pile_case,
)
from digitalmodel.geotechnical.pisa_py import pisa_cowden_clay_py, pisa_dunkirk_sand_py

D = 8.0  # m, assumed
L = 32.0  # m, assumed (L/D = 4)
EI = 3.0e9  # kN m2, assumed
G0 = 5.0e4  # kPa, assumed


def clay_case(head_shear_kn=50.0, nodes=481):
    return {
        "geometry": {"diameter_m": D, "embedded_length_m": L, "ei_kn_m2": EI},
        "soil": {"method": "pisa_cowden_clay_py", "layers": [
            {"top_m": 0.0, "bottom_m": 12.0, "su_kpa": 80.0, "g0_kpa": G0},
            {"top_m": 12.0, "bottom_m": L, "su_kpa": 120.0, "g0_kpa": G0},
        ]},
        "load_case": {"head_shear_kn": head_shear_kn, "head_moment_kn_m": 0.0},
        "numerics": {"nodes": nodes},
    }


def sand_case(head_shear_kn=2000.0, nodes=161):
    return {
        "geometry": {"diameter_m": D, "embedded_length_m": L, "ei_kn_m2": EI},
        "soil": {"method": "pisa_dunkirk_sand_py", "layers": [
            {"top_m": 0.0, "bottom_m": 10.0, "effective_unit_weight_kn_m3": 9.0,
             "relative_density": 0.6, "g0_kpa": 4.0e4},
            {"top_m": 10.0, "bottom_m": L, "effective_unit_weight_kn_m3": 10.0,
             "relative_density": 0.8, "g0_kpa": 8.0e4},
        ]},
        "load_case": {"head_shear_kn": head_shear_kn, "head_moment_kn_m": 0.0},
        "numerics": {"nodes": nodes},
    }


def _collocation_head_deflection(head_shear_kn):
    row = load_py_methods()["pisa_cowden_clay_py"]["constants"]

    def ode(z, y):
        modulus = G0 * (row["k_p1"] + row["k_p2"] * z / D)
        return np.vstack([y[1], y[2], y[3], -modulus * y[0] / EI])

    def bc(ya, yb):
        return np.array([ya[2], ya[3] + head_shear_kn / EI, yb[2], yb[3]])

    z = np.linspace(0.0, L, 400)
    sol = solve_bvp(ode, bc, z, np.zeros((4, z.size)), tol=1e-10, max_nodes=100000)
    assert sol.success
    return abs(float(sol.sol(0.0)[0]))


def test_clay_small_load_matches_independent_collocation():
    # Near the mudline the Cowden conic leaves its initial slope within
    # v_bar ~ 1e-3 (secant/initial = 0.92 at v_bar = 0.002, z = 0), so the
    # check uses a head load that keeps v_bar near 1e-5 and a conic sampled
    # from 1e-8 of v_pu. Tolerances are solver bookkeeping for that scale.
    spec = clay_case(0.5)
    # The comparator carries the distributed lateral load only; the four
    # components together are checked in test_pisa_beam_terms_7317.py.
    spec["soil"]["pisa_components"] = "distributed_load"
    spec["numerics"] |= {
        "pisa_normalized_displacements": [1e-8, 1e-7, 1e-6, 1e-5, 1e-4, 1e-3, 0.01, 0.1, 1.0],
        "displacement_tolerance_m": 1e-12, "force_tolerance_kn": 1e-6,
    }
    expected = _collocation_head_deflection(0.5)
    result = run_lateral_pile_case(spec)
    assert result["head_displacement_m"] == pytest.approx(expected, rel=0.005)
    assert result["method"] == "pisa_cowden_clay_py"
    assert abs(result["force_balance_kn"]) < 1e-5


def test_clay_springs_are_the_pisa_curves_of_each_layer():
    spec = clay_case()
    depths = (0.0, 6.0, 12.0, 20.0, L)
    curves = _curves(spec, depths, DEFAULT_NUMERICS)
    # Interfaces belong to the upper layer, as in the api_sand builder.
    for depth, su in zip(depths, (80.0, 80.0, 80.0, 120.0, 120.0)):
        assert curves[depths.index(depth)] == pisa_cowden_clay_py(
            depth_m=depth, su_kpa=su, g0_kpa=G0, diameter_m=D)


def test_pisa_sampling_is_recorded_in_generated_specs():
    case = expand_case_matrix(clay_case(), {"geometry.diameter_m": [8.0]})[0]
    assert case["numerics"]["pisa_normalized_displacements"][0] == 0.0001
    assert case["numerics"]["pisa_normalized_displacements"][-1] == 1.0


def test_sand_springs_use_integrated_effective_stress_and_layer_values():
    spec = sand_case()
    curves = _curves(spec, (0.0, 5.0, 20.0), DEFAULT_NUMERICS)
    assert curves[0].resistances == (0.0, 0.0)  # sigma'_v = 0 at the mudline
    assert curves[1] == pisa_dunkirk_sand_py(
        depth_m=5.0, sigma_v_kpa=45.0, relative_density=0.6, g0_kpa=4.0e4,
        diameter_m=D, embedded_length_m=L)
    assert curves[2] == pisa_dunkirk_sand_py(
        depth_m=20.0, sigma_v_kpa=90.0 + 100.0, relative_density=0.8, g0_kpa=8.0e4,
        diameter_m=D, embedded_length_m=L)


def test_sand_case_solves_with_equilibrium_and_names_its_scope():
    result = run_lateral_pile_case(sand_case())
    assert result["head_displacement_m"] > 0
    assert abs(result["force_balance_kn"]) < 1e-2
    assert result["pisa_components"] == "all"
    assert "Burd et al. (2020) Table 6" in result["not_established"]


@pytest.mark.parametrize("change, message", [
    (lambda s: s["soil"]["layers"][0].pop("g0_kpa"), "g0_kpa"),
    (lambda s: s["soil"]["layers"][0].update(relative_density=60.0), "fraction"),
    (lambda s: s["soil"]["layers"][1].update(top_m=11.0), "contiguous"),
])
def test_sand_inputs_are_refused_without_defaults(change, message):
    spec = sand_case()
    change(spec)
    with pytest.raises(ValueError, match=message):
        run_lateral_pile_case(spec)


def test_clay_missing_su_is_refused():
    spec = clay_case()
    spec["soil"]["layers"][1].pop("su_kpa")
    with pytest.raises(ValueError, match="su_kpa"):
        run_lateral_pile_case(spec)


def test_worked_pisa_clay_matrix_count():
    cases = expand_case_matrix(clay_case(nodes=121), {
        "geometry.diameter_m": [6.0, 8.0, 10.0],
        "load_case.head_shear_kn": [500.0, 2000.0],
    })
    assert len(cases) == 6
    results = [run_lateral_pile_case(case) for case in cases]
    assert all(math.isfinite(r["head_displacement_m"]) for r in results)
    # Larger head shear gives larger head displacement for each diameter.
    for i in range(0, 6, 2):
        assert results[i + 1]["head_displacement_m"] > results[i]["head_displacement_m"]


def test_pisa_roundoff_at_layer_interface():
    spec = clay_case(500, 161)
    spec["geometry"]["embedded_length_m"] = 35.2
    upper, lower = spec["soil"]["layers"]
    upper.update(bottom_m=5.5, g0_kpa=10000)
    lower.update(top_m=5.5, bottom_m=35.2, g0_kpa=100000)
    # Node 25 is exactly 5.5 m by hand. A real offset must still use the lower layer.
    depths = (5.5, 35.2 * 25 / 160, 5.5 + 1e-8)
    exact, rounded, deeper = _curves(spec, depths, DEFAULT_NUMERICS)
    assert rounded.resistances == pytest.approx(exact.resistances)
    assert deeper.resistances != pytest.approx(exact.resistances)
    assert rounded.displacements_m == pytest.approx(exact.displacements_m)
    # Replay the #7421 interface check on its original distributed spring grid.
    spec["soil"]["pisa_components"] = "distributed_load"
    spec["numerics"]["pisa_normalized_displacements"] = [
        0.0001, 0.001, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0,
    ]
    assert run_lateral_pile_case(spec)["head_displacement_m"] == pytest.approx(0.0002896139, rel=1e-5)


@pytest.mark.parametrize("build", [clay_case, sand_case])
def test_pisa_covered_toe_and_real_shortfall(build):
    spec = build(500, 121)
    spec["geometry"]["embedded_length_m"] = 30.03
    last = spec["soil"]["layers"][-1]
    last["bottom_m"] = 30.03
    assert run_lateral_pile_case(spec)["head_displacement_m"] > 0
    last["bottom_m"] -= 1e-8
    with pytest.raises(ValueError, match="cover depth"):
        run_lateral_pile_case(spec)


def test_layer_lookup_checks_depth_and_limits_roundoff_to_pisa():
    soil = clay_case()["soil"]
    layers = soil["layers"]
    upper, lower = layers
    interface = np.int32(upper["bottom_m"])
    step = math.ulp(float(interface))
    assert _layer_at(layers, interface, soil["method"]) is upper
    assert _layer_at(layers, interface + 2 * step, soil["method"]) is upper
    assert _layer_at(layers, interface + 3 * step, soil["method"]) is lower
    assert _layer_at(layers, interface + step, "reese_1997_weak_rock") is lower
    for bad in (True, np.bool_(False), np.ma.masked, math.nan, None, 1j, "bad",
                np.timedelta64(1, "s"), np.datetime64("2026-01-01")):
        with pytest.raises((TypeError, ValueError), match="depth"):
            _layer_at(layers, bad, soil["method"])


def test_generated_clay_case_replays_default_and_explicit_sampling():
    spec = clay_case(500, 121)
    spec["soil"]["pisa_components"] = "distributed_load"
    axis = {"geometry.diameter_m": [D]}
    automatic, = expand_case_matrix(spec, axis)
    default = run_lateral_pile_case(spec)["head_displacement_m"]
    assert run_lateral_pile_case(automatic)["head_displacement_m"] == pytest.approx(default)
    spec["numerics"]["pisa_normalized_displacements"] = list(
        DEFAULT_NUMERICS["pisa_normalized_displacements"])
    explicit, = expand_case_matrix(spec, axis)
    fixed = run_lateral_pile_case(spec)["head_displacement_m"]
    assert run_lateral_pile_case(explicit)["head_displacement_m"] == pytest.approx(fixed)
    assert fixed > default  # A chord underestimates the concave resistance.


@pytest.mark.parametrize("grid", [
    list(DEFAULT_NUMERICS["pisa_normalized_displacements"]),
    [0.0001, 0.001, 0.01, 0.1, np.int32(1)],
], ids=["default", "five-fractions"])
def test_clay_grid_axis_matches_direct_sampling(grid):
    spec = clay_case(500, 121)
    spec["soil"]["pisa_components"] = "distributed_load"
    key = "pisa_normalized_displacements"
    path = f"numerics.{key}"
    case, = expand_case_matrix(spec, {path: [grid]})
    spec["numerics"][key] = grid
    direct = run_lateral_pile_case(spec)
    # Direct fixed-grid result for this assumed case, in mm.
    assert 1000 * direct["head_displacement_m"] == pytest.approx(0.235833301, abs=1e-9)
    result = run_lateral_pile_case(case)
    assert result["head_displacement_m"] == direct["head_displacement_m"]
    assert result["numerics"]["pisa_clay_grid"] == "fixed"
    assert case["numerics"][key] == case["matrix"][path] == grid
    assert type(case["matrix"][path][-1]) is float


@pytest.mark.parametrize("replay", [False, True])
def test_clay_fraction_axis_overrides_automatic_sampling(replay):
    spec = clay_case(500, 121)
    spec["soil"]["pisa_components"] = "distributed_load"
    key = "pisa_normalized_displacements"
    base = expand_case_matrix(spec, {})[0] if replay else spec
    case, = expand_case_matrix(base, {f"numerics.{key}.0": [0.0002]})
    spec["numerics"][key] = [0.0002, *DEFAULT_NUMERICS[key][1:]]
    assert case["numerics"][key] == spec["numerics"][key]
    assert run_lateral_pile_case(case)["head_displacement_m"] == (
        run_lateral_pile_case(spec)["head_displacement_m"])


def test_clay_numerics_axis_records_only_supplied_controls():
    key = "pisa_normalized_displacements"
    controls = {"nodes": 121, key: [0.0001, 0.01, 1.0]}
    case, = expand_case_matrix(clay_case(), {"numerics": [controls]})
    assert case["matrix"] == {"numerics": controls}
    assert case["numerics"]["pisa_clay_grid"] == "fixed"


@pytest.mark.parametrize("container", [tuple, np.array])
def test_fraction_axis_can_edit_a_direct_grid_without_mutating_it(container):
    spec = clay_case()
    key = "pisa_normalized_displacements"
    spec["numerics"][key] = container([0.0001, 0.01, 1.0])
    case, = expand_case_matrix(spec, {f"numerics.{key}.1": [0.02]})
    assert case["numerics"][key] == [0.0001, 0.02, 1.0]
    assert spec["numerics"][key][1] == 0.01


def test_grid_expansion_validates_optional_shear_rigidity():
    spec = clay_case()
    spec["geometry"]["shear_rigidity_kn"] = np.timedelta64(1, "s")
    with pytest.raises(TypeError, match="shear_rigidity_kn"):
        expand_case_matrix(spec, {"numerics.pisa_normalized_displacements.0": [0.0002]})


@pytest.mark.parametrize("grid", [
    [], [None, None], [0.0], [1.1], [0.5, 0.5], [0.1, True], [np.bool_(True)],
    [np.ma.masked], [math.nan], [math.inf], [1j], ["bad"], [np.timedelta64(1, "s")],
    [np.datetime64("2026-01-01")],
], ids=repr)
def test_clay_grid_axis_refuses_invalid_fractions(grid):
    with pytest.raises(ValueError, match="normalized_displacements"):
        expand_case_matrix(clay_case(), {"numerics.pisa_normalized_displacements": [grid]})

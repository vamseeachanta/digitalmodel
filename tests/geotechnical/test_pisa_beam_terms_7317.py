# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""PISA distributed moment, base shear and base moment in the beam solver (#7317).

Independent check: the energy of a beam with lateral springs k(z), distributed
moment springs km(z), a base shear spring kH and a base moment spring kM is

    1/2 int (EI y''^2 + k y^2 + km y'^2) dz + 1/2 kH y(L)^2 + 1/2 kM y'(L)^2
    - H y(0) - M y'(0).

Its Euler equation is EI y'''' - (km y')' + k y = 0 with the natural boundary
conditions EI y''(0) = -M, EI y'''(0) = H + km(0) y'(0),
EI y''(L) + kM y'(L) = 0 and -EI y'''(L) + km(L) y'(L) + kH y(L) = 0.
It is solved here with scipy solve_bvp (collocation), not with the
finite-difference solver under test.

For the small-load PISA clay check the springs are the initial slopes of the
Cowden calibration as recorded in data/lateral_pile/data.json
(OpenPile 1.0.3 cowden_clay; py, mt, Hb and Mb curves):
k = G0 (k_p1 + k_p2 z/D), km = G0 D^2 (k_m1 + k_m2 z/D),
kH = G0 D (k_h1 + k_h2 L/D), kM = G0 D^3 (k_m1 + k_m2 L/D) (base moment row).

All pile, soil and load values are assumed examples, not data.
"""

import math

import numpy as np
import pytest
from scipy.integrate import solve_bvp

from digitalmodel.geotechnical.lateral_pile_cases import run_lateral_pile_case
from digitalmodel.geotechnical.pisa_py import (
    COWDEN_CLAY,
    COWDEN_CLAY_HB,
    COWDEN_CLAY_MB,
    COWDEN_CLAY_MT,
    PisaSpring,
    pisa_cowden_clay_hb,
    pisa_cowden_clay_mb,
    pisa_dunkirk_sand_mt,
)
from digitalmodel.geotechnical.py_curves import Curve, solve_lateral_pile

D = 8.0  # m, assumed
L = 32.0  # m, assumed (L/D = 4)
EI = 3.0e9  # kN m2, assumed
G0 = 5.0e4  # kPa, assumed


def _collocation(k, km, dkm, kh, kmb, shear, moment, length, ei, rotation_at=0.0):
    """Head displacement, and rotation at ``rotation_at``, of the beam in the module docstring."""
    sol = _collocation_solution(k, km, dkm, kh, kmb, shear, moment, length, ei)
    return float(sol.sol(0.0)[0]), float(sol.sol(rotation_at)[1])


def _collocation_solution(k, km, dkm, kh, kmb, shear, moment, length, ei):
    """solve_bvp solution (y and its first three derivatives) of the beam in the module docstring."""

    def ode(z, s):
        y, t, c, v = s
        return np.vstack([t, c, v, (dkm(z) * t + km(z) * c - k(z) * y) / ei])

    def bc(a, b):
        return np.array([
            ei * a[2] + moment,
            ei * a[3] - shear - km(0.0) * a[1],
            ei * b[2] + kmb * b[1],
            -ei * b[3] + km(length) * b[1] + kh * b[0],
        ])

    z = np.linspace(0.0, length, 400)
    sol = solve_bvp(ode, bc, z, np.zeros((4, z.size)), tol=1e-10, max_nodes=200000)
    assert sol.success
    return sol


def _linear_rotation_spring(component, stiffness, unit):
    return PisaSpring(component, (0.0, 10.0), (0.0, 10.0 * stiffness), "rad", unit)


def _linear_case(nodes, length=20.0, ei=2.0e6, k=3.0e3, km=4.0e4, kh=5.0e4, kmb=6.0e5,
                 shear=100.0, moment=250.0, force_tolerance_kn=1e-5):
    depths = tuple(length * i / (nodes - 1) for i in range(nodes))
    lateral = (Curve((0.0, 10.0), (0.0, 10.0 * k), "kN/m", True),) * nodes
    moments = (_linear_rotation_spring("distributed_moment", km, "kN*m/m"),) * (nodes - 1)
    base_shear = PisaSpring("base_shear", (0.0, 10.0), (0.0, 10.0 * kh), "m", "kN")
    base_moment = _linear_rotation_spring("base_moment", kmb, "kN*m")
    result = solve_lateral_pile(
        depths_m=depths, ei_kn_m2=ei, curves=lateral, head_shear_kn=shear,
        head_moment_kn_m=moment, displacement_tolerance_m=1e-12,
        force_tolerance_kn=force_tolerance_kn,
        max_iterations=200, relaxation=1.0, moment_springs=moments,
        base_shear_spring=base_shear, base_moment_spring=base_moment,
    )
    expected = _collocation(lambda z: k + 0 * z, lambda z: km + 0 * z, lambda z: 0 * z,
                            kh, kmb, shear, moment, length, ei,
                            rotation_at=0.5 * length / (nodes - 1))
    return result, expected


def test_solver_with_moment_and_base_springs_matches_collocation():
    # The tolerance is round-off bookkeeping: EI/h**3 is 1.3e11 kN/m at 801 nodes.
    result, (y0, t0) = _linear_case(nodes=801, force_tolerance_kn=1e-3)
    assert result.displacements_m[0] == pytest.approx(y0, rel=2e-3)
    # (y1 - y0)/h is the rotation of the first element, compared at its midpoint.
    h = result.depths_m[1]
    rotation = (result.displacements_m[1] - result.displacements_m[0]) / h
    assert rotation == pytest.approx(t0, rel=2e-3)


def test_solver_equilibrium_carries_the_moment_and_base_terms():
    result, _ = _linear_case(nodes=201)
    y, depths = result.displacements_m, result.depths_m
    h = depths[1]
    assert result.base_shear_kn == pytest.approx(5.0e4 * y[-1], rel=1e-12)
    assert result.base_moment_kn_m == pytest.approx(6.0e5 * (y[-1] - y[-2]) / h, rel=1e-12)
    assert len(result.distributed_moment_kn_m_per_m) == len(depths) - 1
    assert result.distributed_moment_kn_m_per_m[0] == pytest.approx(
        4.0e4 * (y[1] - y[0]) / h, rel=1e-12)
    weights = [h] * len(depths)
    weights[0] = weights[-1] = h / 2
    lateral = math.fsum(w * p for w, p in zip(weights, result.soil_reaction_kn_m))
    assert lateral + result.base_shear_kn == pytest.approx(100.0, abs=1e-6)
    assert abs(result.force_balance_kn) < 1e-6
    assert abs(result.moment_balance_kn_m) < 1e-5
    # The soil moment and base terms carry part of the head moment.
    assert abs(result.base_moment_kn_m) > 0
    assert abs(math.fsum(result.distributed_moment_kn_m_per_m)) > 0


def test_solver_refuses_moment_springs_of_the_wrong_count():
    nodes = 11
    depths = tuple(2.0 * i for i in range(nodes))
    lateral = (Curve((0.0, 10.0), (0.0, 1.0e4), "kN/m", True),) * nodes
    with pytest.raises(ValueError, match="one moment spring per element"):
        solve_lateral_pile(
            depths_m=depths, ei_kn_m2=1e6, curves=lateral, head_shear_kn=1.0,
            displacement_tolerance_m=1e-9, force_tolerance_kn=1e-6, max_iterations=50,
            relaxation=1.0,
            moment_springs=(_linear_rotation_spring("distributed_moment", 1.0, "kN*m/m"),) * nodes)


def clay_case(head_shear_kn=0.5, components=None, tight=True):
    soil = {"method": "pisa_cowden_clay_py", "layers": [
        {"top_m": 0.0, "bottom_m": 12.0, "su_kpa": 80.0, "g0_kpa": G0},
        {"top_m": 12.0, "bottom_m": L, "su_kpa": 120.0, "g0_kpa": G0},
    ]}
    if components is not None:
        soil["pisa_components"] = components
    numerics = {
        "nodes": 481,
        "pisa_normalized_displacements": [1e-8, 1e-7, 1e-6, 1e-5, 1e-4, 1e-3, 0.01, 0.1, 1.0],
    }
    if tight:
        # Solver bookkeeping for the 0.5 kN small-load check (head ~1e-7 m).
        numerics |= {"displacement_tolerance_m": 1e-12, "force_tolerance_kn": 1e-6}
    else:
        # At 2000 kN, 481 nodes put EI/h**3 near 1e13 kN/m and the default
        # 1e-5 kN residual below round-off, with or without the new terms.
        numerics["nodes"] = 121
    return {
        "geometry": {"diameter_m": D, "embedded_length_m": L, "ei_kn_m2": EI},
        "soil": soil,
        "load_case": {"head_shear_kn": head_shear_kn, "head_moment_kn_m": 0.0},
        "numerics": numerics,
    }


def test_clay_case_with_all_four_pisa_components_matches_collocation():
    p, mt, hb, mb = COWDEN_CLAY, COWDEN_CLAY_MT, COWDEN_CLAY_HB, COWDEN_CLAY_MB
    ld = L / D
    expected, _ = _collocation(
        k=lambda z: G0 * (p["k_p1"] + p["k_p2"] * z / D),
        km=lambda z: G0 * D**2 * (mt["k_m1"] + mt["k_m2"] * z / D),
        dkm=lambda z: G0 * D * mt["k_m2"] + 0 * z,
        kh=G0 * D * (hb["k_h1"] + hb["k_h2"] * ld),
        kmb=G0 * D**3 * (mb["k_m1"] + mb["k_m2"] * ld),
        shear=0.5, moment=0.0, length=L, ei=EI,
    )
    result = run_lateral_pile_case(clay_case())
    assert result["pisa_components"] == "all"
    assert result["head_displacement_m"] == pytest.approx(expected, rel=0.005)
    assert abs(result["force_balance_kn"]) < 1e-5
    assert abs(result["moment_balance_kn_m"]) < 1e-5 * L


def _cowden_small_load_springs():
    p, mt, hb, mb = COWDEN_CLAY, COWDEN_CLAY_MT, COWDEN_CLAY_HB, COWDEN_CLAY_MB
    ld = L / D
    return {"k": lambda z: G0 * (p["k_p1"] + p["k_p2"] * z / D),
            "km": lambda z: G0 * D**2 * (mt["k_m1"] + mt["k_m2"] * z / D),
            "dkm": lambda z: G0 * D * mt["k_m2"] + 0 * z,
            "kh": G0 * D * (hb["k_h1"] + hb["k_h2"] * ld),
            "kmb": G0 * D**3 * (mb["k_m1"] + mb["k_m2"] * ld)}


@pytest.mark.parametrize("head_moment", [0.0, 10.0])
def test_clay_case_moment_profile_ends_carry_the_boundary_moments(head_moment):
    # Natural boundary conditions: EI y''(0) = -M and EI y''(L) = -kM y'(L) = -M_b.
    # Collocation at H = 0.5 kN: EI y''(L) = 0.012697 kN m (M = 0) and 0.017713 kN m
    # (M = 10 kN m); the finite-difference toe values are 0.012705 and 0.017714.
    spec = clay_case()
    spec["load_case"]["head_moment_kn_m"] = head_moment
    result = run_lateral_pile_case(spec)
    profile = result["moment_profile_kn_m"]
    sol = _collocation_solution(**_cowden_small_load_springs(), shear=0.5,
                                moment=head_moment, length=L, ei=EI)
    assert profile[0] == -head_moment
    assert profile[-1] == -result["base_moment_kn_m"]
    assert result["base_moment_kn_m"] != 0.0
    assert profile[-1] == pytest.approx(EI * float(sol.sol(L)[2]), rel=2e-3)


def test_clay_case_without_base_spring_has_a_free_toe():
    result = run_lateral_pile_case(clay_case(components="distributed_load"))
    assert result["base_moment_kn_m"] == 0.0
    assert result["moment_profile_kn_m"][-1] == 0.0


def test_clay_case_moment_and_base_terms_stiffen_the_response():
    full = run_lateral_pile_case(clay_case(head_shear_kn=2000.0, tight=False))
    lateral_only = run_lateral_pile_case(clay_case(head_shear_kn=2000.0, tight=False,
                                                   components="distributed_load"))
    assert lateral_only["pisa_components"] == "distributed_load"
    assert full["head_displacement_m"] < lateral_only["head_displacement_m"]
    assert full["base_shear_kn"] != 0.0 and lateral_only["base_shear_kn"] == 0.0
    assert "distributed moment" in lateral_only["not_established"]
    assert "not carried" not in full["not_established"]


def test_clay_base_springs_use_the_bottom_layer():
    result = run_lateral_pile_case(clay_case(head_shear_kn=2000.0, tight=False))
    hb = pisa_cowden_clay_hb(su_kpa=120.0, g0_kpa=G0, diameter_m=D, embedded_length_m=L,
                             normalized_displacements=clay_case()["numerics"]
                             ["pisa_normalized_displacements"])
    assert result["base_shear_kn"] == pytest.approx(hb.resistance_at(result["toe_displacement_m"]))
    mb = pisa_cowden_clay_mb(su_kpa=120.0, g0_kpa=G0, diameter_m=D, embedded_length_m=L,
                             normalized_displacements=clay_case()["numerics"]
                             ["pisa_normalized_displacements"])
    assert result["base_moment_kn_m"] == pytest.approx(mb.resistance_at(result["toe_rotation_rad"]))


def sand_case(head_shear_kn=2000.0):
    return {
        "geometry": {"diameter_m": D, "embedded_length_m": L, "ei_kn_m2": EI},
        "soil": {"method": "pisa_dunkirk_sand_py", "layers": [
            {"top_m": 0.0, "bottom_m": 10.0, "effective_unit_weight_kn_m3": 9.0,
             "relative_density": 0.6, "g0_kpa": 4.0e4},
            {"top_m": 10.0, "bottom_m": L, "effective_unit_weight_kn_m3": 10.0,
             "relative_density": 0.8, "g0_kpa": 8.0e4},
        ]},
        "load_case": {"head_shear_kn": head_shear_kn, "head_moment_kn_m": 0.0},
        "numerics": {"nodes": 161},
    }


def test_sand_moment_spring_follows_the_lateral_reaction():
    result = run_lateral_pile_case(sand_case())
    assert result["pisa_components"] == "all"
    assert abs(result["force_balance_kn"]) < 1e-2
    assert abs(result["moment_balance_kn_m"]) < 1e-2 * L
    # Element 40 spans 8.0 m to 8.2 m (layer 1, sigma'_v = 9 x 8.1 kPa at the midpoint).
    i = 40
    unit = pisa_dunkirk_sand_mt(depth_m=8.1, sigma_v_kpa=9.0 * 8.1, relative_density=0.6,
                                g0_kpa=4.0e4, p_kn_per_m=1.0, diameter_m=D,
                                embedded_length_m=L)
    p = result["soil_reaction_kn_m"]
    reaction = 0.5 * (abs(p[i]) + abs(p[i + 1]))
    theta = result["element_rotation_rad"][i]
    assert result["distributed_moment_kn_m_per_m"][i] == pytest.approx(
        reaction * unit.resistance_at(theta), rel=1e-6)


def test_unknown_pisa_components_value_is_refused():
    spec = clay_case(components="moment_only")
    with pytest.raises(ValueError, match="pisa_components"):
        run_lateral_pile_case(spec)


def test_pisa_spring_interpolation_is_odd_with_a_constant_tail():
    spring = PisaSpring("base_shear", (0.0, 1.0, 2.0), (0.0, 10.0, 15.0), "m", "kN")
    assert spring.resistance_at(0.5) == 5.0
    assert spring.resistance_at(-1.5) == -12.5
    assert spring.resistance_at(9.0) == 15.0


def test_solver_checks_component_and_units_at_each_spring_position():
    args = dict(depths_m=range(5), ei_kn_m2=100000, head_shear_kn=100,
                curves=[Curve((0, 0.1), (0, 1000), "kN/m", True)] * 5,
                displacement_tolerance_m=1e-10, force_tolerance_kn=1e-6,
                max_iterations=200, relaxation=1.0)
    moment = PisaSpring("base_moment", (0, 0.01), (0, 1000), "rad", "kN*m")
    result = solve_lateral_pile(**args, base_moment_spring=moment)
    assert result.base_shear_kn == 0
    # Toe rotational spring, stiffness 100000 kN m/rad, last element 1 m.
    assert result.base_moment_kn_m == pytest.approx(-79.888, abs=0.001)
    wrong_unit = PisaSpring("base_moment", (0, 0.01), (0, 1000), "m", "kN*m")
    for change in (dict(base_shear_spring=moment), dict(base_moment_spring=wrong_unit),
                   dict(moment_springs=[moment] * 4)):
        with pytest.raises(ValueError, match="spring"):
            solve_lateral_pile(**args, **change)

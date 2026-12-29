# ABOUTME: Compare four-component Dunkirk sand runs with published 1D and 3D models (#5773).
# ABOUTME: The homogeneous C1 cases cover both endpoints of the relative density calibration.
"""Published reference response for the General Dunkirk Sand Model (#5773).

Source: Burd et al. (2020), Geotechnique 70(11), 1048-1066,
doi:10.1680/jgeot.18.P.277 (open access, CC-BY).

- Table 4, p. 1053: C1 D 10 m, h 50 m, L 20 m, t 91 mm; C4 the same with L 60 m.
- p. 1052: gamma' = 10.09 kN/m3, K0 = 0.4, hydrostatic pore pressure; Table 2:
  e0 = 0.629 at DR = 75 %; eq. (7) G0 = B p'ref / (0.3 + 0.7 e0^2) sqrt(p'/p'ref)
  with B = 875.0 and p'ref = 101.3 kPa (Table 3); p' = sigma'_v (1 + 2 K0) / 3.
- p. 1053: pile steel E = 200 GPa.
- Table 7, p. 1060, finest mesh: H_sd at v_G = D/10 000 and H_ult at v_G = D/10.
  C1: 0.5384 and 25.5510 MN; C4: 0.7556 and 174.3406 MN.

Burd's 1D model uses Timoshenko beam elements; ``solve_lateral_pile`` is
Euler-Bernoulli by default. With that default the short pile C1 (L/D 2)
is 0.16 % (H_sd) and 0.17 % (H_ult) below Table 7; C4 (L/D 6) is 1.43 % and
1.66 % above it. Timoshenko on the same annular sections and meshes puts C1
5.10 % and 0.34 % below, C4 4.44 % and 1.43 % below. Doubling C4 elements
from 120 to 240 shifts the ultimate shear effect from -3.09 to -3.10 percentage
points. Shear more than offsets the C4 excess. The residual is unexplained.

The 3D finite-element baselines come from Burd et al. (2020), Geotechnique
70(11), 1067-1082, doi:10.1680/jgeot.20.PISA.009, Tables 1 and 2.
For homogeneous Dunkirk sand use the void ratios from the marine sand
paper above (Table 2). The solver uses midpoint G0 and exact annular EI.
"""
import math

import pytest

from digitalmodel.common import validate
from digitalmodel.geotechnical.lateral_pile_cases import load_py_methods, run_lateral_pile_case

GAMMA, K0, E0, B, PREF = 10.09, 0.4, 0.629, 875.0, 101.3
E_STEEL = 2.0e8  # kN/m2
PILES = {  # D, L, t, h (m), H_sd, H_ult (kN), DR, e0
    "C1": (10.0, 20.0, 0.091, 50.0, 538.4, 25551.0, 0.75, E0),
    "C4": (10.0, 60.0, 0.091, 50.0, 755.6, 174340.6, 0.75, E0),
    "C1-45": (10.0, 20.0, 0.091, 50.0, 500.7, 14065.1, 0.45, 0.741),
    "C1-90": (10.0, 20.0, 0.091, 50.0, 604.4, 30587.1, 0.90, 0.573),
}


def g0_kpa(z, e0=E0):
    """Equation (7) for finite non-negative depth in m and positive void ratio."""
    z = validate.non_negative("z", z)
    e0 = validate.positive("e0", e0)
    p_mean = GAMMA * z * (1 + 2 * K0) / 3
    return B * PREF / (0.3 + 0.7 * e0**2) * math.sqrt(p_mean / PREF)


def ground_displacement(pile, shear_kn, nodes, beam="euler"):
    """Tabulated case, finite kN, integer nodes >= 5, euler or timoshenko."""
    d, length, t, h, _, _, dr, e0 = PILES[pile]
    shear_kn = validate.finite("shear_kn", shear_kn)
    nodes = validate.positive("nodes", nodes)
    if not nodes.is_integer() or nodes < 5:
        raise ValueError("nodes must be an integer >= 5")
    nodes = int(nodes)
    ei = E_STEEL * math.pi / 64 * (d**4 - (d - 2 * t) ** 4)
    n = nodes - 1
    layers = [{"top_m": length * i / n, "bottom_m": length * (i + 1) / n,
               "effective_unit_weight_kn_m3": GAMMA, "relative_density": dr,
               "g0_kpa": g0_kpa(length * (i + 0.5) / n, e0)} for i in range(n)]
    spec = {"geometry": {"diameter_m": d, "embedded_length_m": length, "ei_kn_m2": ei},
            "soil": {"method": "pisa_dunkirk_sand_py", "pisa_components": "all",
                     "layers": layers},
            "load_case": {"head_shear_kn": shear_kn, "head_moment_kn_m": -shear_kn * h},
            # 1e-2 kN: the default 1e-5 kN is below round-off at 25 MN.
            "numerics": {"nodes": nodes, "force_tolerance_kn": 1e-2}}
    if not isinstance(beam, str) or beam not in ("euler", "timoshenko"):
        raise ValueError("expected euler or timoshenko")
    if beam == "timoshenko":
        # Burd et al. (2020), 1D formulation and pile material. G = E / (2(1+nu)).
        area = math.pi * t * (d - t)
        spec["geometry"]["shear_rigidity_kn"] = 0.5 * area * E_STEEL / (2 * (1 + 0.3))
    return run_lateral_pile_case(spec)["head_displacement_m"]


def shear_at(pile, target_m, nodes, beam="euler"):
    """Positive finite target in m, case and nodes as in ground_displacement."""
    target_m = validate.positive("target_m", target_m)
    # Start at the tabulated small-displacement or ultimate load.
    small = target_m < 0.01 and not math.isclose(target_m, 0.01, rel_tol=1e-9)
    a = PILES[pile][4 if small else 5]
    b = 1.05 * a
    fa = ground_displacement(pile, a, nodes, beam) - target_m
    for _ in range(20):
        displacement = ground_displacement(pile, b, nodes, beam)
        if math.isclose(displacement, target_m, rel_tol=1e-6):
            return b
        fb = displacement - target_m
        a, fa, b = b, fb, b - fb * (b - a) / (fb - fa)
    pytest.fail(f"{pile} secant iteration did not reach {target_m} m")


def test_g0_hand_value_at_10_m():
    # p' = 10.09 * 10 * 1.8 / 3 = 60.54 kPa; 0.3 + 0.7 * 0.629**2 = 0.5769487;
    # 875 * 101.3 / 0.5769487 = 153631.6; sqrt(60.54 / 101.3) = 0.7730658
    assert g0_kpa(10.0) == pytest.approx(118767.3, rel=1e-6)


@pytest.mark.parametrize("pile, coarse, tol", [("C1", 81, 0.0025), ("C4", 121, 0.02)])
def test_small_displacement_load_matches_burd_2020_table_7(pile, coarse, tol):
    # First-order mesh error: Richardson extrapolation from h and h/2.
    h1, h2 = shear_at(pile, 1e-3, coarse), shear_at(pile, 1e-3, 2 * coarse - 1)
    assert 2 * h2 - h1 == pytest.approx(PILES[pile][4], rel=tol)
    t1, t2 = (shear_at(pile, 1e-3, n, "timoshenko") for n in (coarse, 2 * coarse - 1))
    assert 2 * t2 - t1 < 2 * h2 - h1
    error_pct = 100 * ((2 * t2 - t1) / PILES[pile][4] - 1)
    assert error_pct == pytest.approx({"C1": -5.10, "C4": -4.44}[pile], abs=0.01)


@pytest.mark.parametrize("pile, nodes, tol", [("C1", 81, 0.0025), ("C4", 121, 0.02)])
def test_ultimate_load_matches_burd_2020_table_7(pile, nodes, tol):
    assert shear_at(pile, 1.0, nodes) == pytest.approx(PILES[pile][5], rel=tol)
    timoshenko = shear_at(pile, 1.0, nodes, "timoshenko")
    error_pct = 100 * (timoshenko / PILES[pile][5] - 1)
    assert error_pct == pytest.approx({"C1": -0.34, "C4": -1.43}[pile], abs=0.01)


@pytest.mark.parametrize("pile", ["C1-45", "C1-90"])
def test_c1_shear_against_burd_3d_baselines(pile):
    # The 10% band is an assumed regression bound for these two cases.
    d = PILES[pile][0]
    sd, ult = PILES[pile][4:6]
    h_sd = shear_at(pile, d / 10000, 81)
    h_ult = shear_at(pile, d / 10, 81)
    assert h_sd < sd and h_sd == pytest.approx(sd, rel=0.10)
    assert h_ult > ult and h_ult == pytest.approx(ult, rel=0.10)
    row = load_py_methods()["pisa_monopile"]
    assert "burd-pisa-layered" in row["source_ids"] and "Table 2" in row["locator"]


def _scope(method, layer):
    layers = [{"top_m": 0.0, "bottom_m": 32.0, "g0_kpa": 5.0e4} | layer]
    spec = {"geometry": {"diameter_m": 8.0, "embedded_length_m": 32.0, "ei_kn_m2": 3.0e9},
            "soil": {"method": method, "pisa_components": "all", "layers": layers},
            "load_case": {"head_shear_kn": 500.0}, "numerics": {"nodes": 41}}
    return run_lateral_pile_case(spec)["not_established"]


def test_scope_names_each_calibration_source():
    sand = _scope("pisa_dunkirk_sand_py",
                  {"effective_unit_weight_kn_m3": 10.0, "relative_density": 0.75})
    cowden = _scope("pisa_cowden_clay_py", {"su_kpa": 100.0})
    bothkennar = _scope("pisa_bothkennar_clay_py", {"su_kpa": 30.0})
    assert "Burd et al. (2020) Table 6" in sand and "Table 7" in sand
    assert "3D finite element" in sand and "Table 2" in sand and "C1" in sand
    assert "45%" in sand and "90%" in sand and "10%" in sand
    assert "OpenPile" not in sand
    assert "Byrne et al. (2020) Table 4" in cowden and "OpenPile" not in cowden
    assert "OpenPile 1.0.3" in bothkennar
    for text in (sand, cowden, bothkennar):
        assert "field test" in text

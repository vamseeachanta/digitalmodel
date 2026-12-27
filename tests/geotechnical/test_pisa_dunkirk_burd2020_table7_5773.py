# ABOUTME: Four-component GDSM pile runs against Burd et al. (2020) Table 7, piles C1 and C4, DR 75 % (#5773).
# ABOUTME: Inputs are the paper's: Table 4 geometry, gamma' 10.09 kN/m3, K0 0.4, e0 0.629 and G0 from eq. (7).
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
Euler-Bernoulli, which is stiffer in bending. The short pile C1 (L/D 2)
is 0.16 % (H_sd) and 0.17 % (H_ult) below Table 7; C4 (L/D 6) is 1.43 % and
1.66 % above it (stiffer). That the
Timoshenko term explains the C4 gap is assumed, not established.
"""
import math

import pytest

from digitalmodel.geotechnical.lateral_pile_cases import run_lateral_pile_case

GAMMA, K0, E0, B, PREF = 10.09, 0.4, 0.629, 875.0, 101.3
E_STEEL = 2.0e8  # kN/m2
PILES = {  # D, L, t, h (m); Table 7 H_sd, H_ult (kN)
    "C1": (10.0, 20.0, 0.091, 50.0, 538.4, 25551.0),
    "C4": (10.0, 60.0, 0.091, 50.0, 755.6, 174340.6),
}


def g0_kpa(z):
    p_mean = GAMMA * z * (1 + 2 * K0) / 3
    return B * PREF / (0.3 + 0.7 * E0**2) * math.sqrt(p_mean / PREF)


def ground_displacement(pile, shear_kn, nodes):
    d, length, t, h = PILES[pile][:4]
    ei = E_STEEL * math.pi / 64 * (d**4 - (d - 2 * t) ** 4)
    n = nodes - 1
    layers = [{"top_m": length * i / n, "bottom_m": length * (i + 1) / n,
               "effective_unit_weight_kn_m3": GAMMA, "relative_density": 0.75,
               "g0_kpa": g0_kpa(length * (i + 0.5) / n)} for i in range(n)]
    spec = {"geometry": {"diameter_m": d, "embedded_length_m": length, "ei_kn_m2": ei},
            "soil": {"method": "pisa_dunkirk_sand_py", "pisa_components": "all",
                     "layers": layers},
            "load_case": {"head_shear_kn": shear_kn, "head_moment_kn_m": -shear_kn * h},
            # 1e-2 kN: the default 1e-5 kN is below round-off at 25 MN.
            "numerics": {"nodes": nodes, "force_tolerance_kn": 1e-2}}
    return run_lateral_pile_case(spec)["head_displacement_m"]


def shear_at(pile, target_m, nodes):
    """Head shear giving v_G = target_m (secant iteration on H)."""
    a = PILES[pile][4 if target_m < 0.01 else 5]
    b = 1.05 * a
    fa = ground_displacement(pile, a, nodes) - target_m
    fb = ground_displacement(pile, b, nodes) - target_m
    while abs(fb) > 1e-6 * target_m:
        a, fa, b = b, fb, b - fb * (b - a) / (fb - fa)
        fb = ground_displacement(pile, b, nodes) - target_m
    return b


def test_g0_hand_value_at_10_m():
    # p' = 10.09 * 10 * 1.8 / 3 = 60.54 kPa; 0.3 + 0.7 * 0.629**2 = 0.5769487;
    # 875 * 101.3 / 0.5769487 = 153631.6; sqrt(60.54 / 101.3) = 0.7730658
    assert g0_kpa(10.0) == pytest.approx(118767.3, rel=1e-6)


@pytest.mark.parametrize("pile, coarse, tol", [("C1", 81, 0.0025), ("C4", 121, 0.02)])
def test_small_displacement_load_matches_burd_2020_table_7(pile, coarse, tol):
    # First-order mesh error: Richardson extrapolation from h and h/2.
    h1, h2 = shear_at(pile, 1e-3, coarse), shear_at(pile, 1e-3, 2 * coarse - 1)
    assert 2 * h2 - h1 == pytest.approx(PILES[pile][4], rel=tol)


@pytest.mark.parametrize("pile, nodes, tol", [("C1", 81, 0.0025), ("C4", 121, 0.02)])
def test_ultimate_load_matches_burd_2020_table_7(pile, nodes, tol):
    assert shear_at(pile, 1.0, nodes) == pytest.approx(PILES[pile][5], rel=tol)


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
    assert "OpenPile" not in sand
    assert "Byrne et al. (2020) Table 4" in cowden and "OpenPile" not in cowden
    assert "OpenPile 1.0.3" in bothkennar
    for text in (sand, cowden, bothkennar):
        assert "field test" in text

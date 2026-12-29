# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Reese et al. (1975) stiff clay below the water surface, static p-y (#7317).

Comparator: the equations of FHWA-SA-91-048 (COM624P manual, August 1993,
via ROSA P, reproduction subject to approval per p. 2)
pp. 328-333, Eqs. 3.14-3.22, evaluated by hand here with
``math`` only. The soil and pile values are assumed examples, not site data;
A_s (Fig. 3.7) and k (Table 3.2) are caller inputs.
"""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.geotechnical.lateral_pile_cases import (
    DEFAULT_NUMERICS,
    _curves,
    load_py_methods,
    run_lateral_pile_case,
)
from digitalmodel.geotechnical.reese_stiff_clay_py import (
    ReeseStiffClay,
    reese_1975_stiff_clay_static_py,
)

# Assumed example: uniform su = 100 kPa, gamma' = 8 kN/m3, b = 1 m.
CLAY = ReeseStiffClay(su_kpa=100.0, effective_unit_weight_kn_m3=8.0, eps50=0.005,
                      a_s=0.5, k_kn_m3=135_000.0)
B = 1.0
X = 3.0
Y50 = 0.005 * B                                   # Eq. 3.17
PC = min(2 * 100 * B + 8 * B * X + 2.83 * 100 * X,  # Eq. 3.14: 1073 kN/m
         11 * 100 * B)                            # Eq. 3.15: 1100 kN/m
AY = 0.5 * Y50


def _hand(y):
    """Eqs. 3.16 and 3.18-3.21, smallest of the linear and curved branches."""
    if y <= AY:
        curve = 0.5 * PC * math.sqrt(y / Y50)
    elif y <= 6 * AY:
        curve = 0.5 * PC * math.sqrt(y / Y50) - 0.055 * PC * ((y - AY) / AY) ** 1.25
    elif y <= 18 * AY:
        curve = (0.5 * PC * math.sqrt(6 * 0.5) - 0.411 * PC
                 - 0.0625 / Y50 * PC * (y - 6 * AY))
    else:
        curve = 0.5 * PC * math.sqrt(6 * 0.5) - 0.411 * PC - 0.75 * PC * 0.5
    return min(135_000.0 * X * y, curve)


GRID = (0.0, 1e-4, AY, 2 * AY, 6 * AY, 10 * AY, 18 * AY, 0.1)


def test_ultimate_resistance_is_the_smaller_of_eqs_3_14_and_3_15():
    out = reese_1975_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                          displacements_m=GRID)
    assert out.ultimate_kn_m == pytest.approx(1073.0, rel=1e-12)
    assert out.y50_m == pytest.approx(0.005, rel=1e-12)
    deep = reese_1975_stiff_clay_static_py(CLAY, depth_m=10.0, diameter_m=B,
                                           displacements_m=GRID)
    assert deep.ultimate_kn_m == pytest.approx(1100.0, rel=1e-12)  # Eq. 3.15 governs


def test_curve_matches_hand_evaluation_of_fhwa_equations():
    out = reese_1975_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                          displacements_m=GRID)
    expected = tuple(_hand(y) for y in GRID)
    assert out.curve.resistances == pytest.approx(expected, rel=1e-12, abs=1e-12)
    # The first point lies on the initial straight line (Eq. 3.16), the others
    # on the curved branches.
    assert out.curve.resistances[1] == pytest.approx(135_000.0 * X * 1e-4, rel=1e-12)


def test_final_branch_equals_eq_3_22_to_its_printed_rounding():
    out = reese_1975_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                          displacements_m=(0.0, 0.5))
    eq_3_22 = PC * (1.225 * math.sqrt(0.5) - 0.75 * 0.5 - 0.411)
    # 1.225 is 0.5 sqrt(6) = 1.22474 rounded; the gap is 0.00026 sqrt(A_s) p_c.
    assert out.curve.resistances[1] == pytest.approx(eq_3_22, abs=2.6e-4 * PC)


def test_average_strength_over_depth_enters_eq_3_14():
    out = reese_1975_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                          displacements_m=GRID, average_su_kpa=80.0,
                                          effective_stress_kpa=30.0)
    assert out.ultimate_kn_m == pytest.approx(2 * 80 + 30 + 2.83 * 80 * 3, rel=1e-12)


def test_mudline_initial_modulus_is_zero():
    out = reese_1975_stiff_clay_static_py(CLAY, depth_m=0.0, diameter_m=B,
                                          displacements_m=GRID)
    assert out.curve.resistances == (0.0,) * len(GRID)


@pytest.mark.parametrize("bad", [{"depth_m": -1.0}, {"diameter_m": 0.0},
                                 {"depth_m": float("nan")}])
def test_invalid_inputs_are_refused(bad):
    kwargs = {"depth_m": X, "diameter_m": B, "displacements_m": GRID, **bad}
    with pytest.raises(ValueError):
        reese_1975_stiff_clay_static_py(CLAY, **kwargs)


@pytest.mark.parametrize("field", ["su_kpa", "eps50", "a_s", "k_kn_m3"])
def test_non_positive_soil_inputs_are_refused(field):
    values = {"su_kpa": 100.0, "effective_unit_weight_kn_m3": 8.0, "eps50": 0.005,
              "a_s": 0.5, "k_kn_m3": 135_000.0, field: 0.0}
    with pytest.raises(ValueError):
        reese_1975_stiff_clay_static_py(ReeseStiffClay(**values), depth_m=X,
                                        diameter_m=B, displacements_m=GRID)


def test_catalogue_row_and_case_generator():
    row = load_py_methods()["reese_1975_stiff_clay"]
    assert row["status"] == "implemented"
    assert row["function"] == ("digitalmodel.geotechnical.reese_stiff_clay_py."
                               "reese_1975_stiff_clay_static_py")
    layer = {"top_m": 0.0, "bottom_m": 30.0, "su_kpa": 100.0,
             "effective_unit_weight_kn_m3": 8.0, "eps50": 0.005, "a_s": 0.5,
             "k_kn_m3": 135_000.0}
    spec = {"geometry": {"diameter_m": B},
            "soil": {"method": "reese_1975_stiff_clay", "layers": [layer]},
            "load_case": {"cyclic": False}}
    curves = _curves(spec, (X,), DEFAULT_NUMERICS)
    # Final straight line (Eq. 3.21) holds beyond 18 A_s y50 = 0.045 m.
    assert curves[0].resistance_at(0.5) == pytest.approx(_hand(0.5), rel=1e-9)
    spec["load_case"]["cyclic"] = True
    with pytest.raises(ValueError, match="cyclic"):
        _curves(spec, (X,), DEFAULT_NUMERICS)
    spec["load_case"]["cyclic"] = False
    del layer["a_s"]
    with pytest.raises(ValueError, match="a_s"):
        _curves(spec, (X,), DEFAULT_NUMERICS)


def test_layered_average_strength_in_case_generator():
    layers = [{"top_m": 0.0, "bottom_m": 2.0, "su_kpa": 60.0,
               "effective_unit_weight_kn_m3": 8.0, "eps50": 0.007, "a_s": 0.5,
               "k_kn_m3": 135_000.0},
              {"top_m": 2.0, "bottom_m": 30.0, "su_kpa": 120.0,
               "effective_unit_weight_kn_m3": 9.0, "eps50": 0.005, "a_s": 0.5,
               "k_kn_m3": 135_000.0}]
    spec = {"geometry": {"diameter_m": B},
            "soil": {"method": "reese_1975_stiff_clay", "layers": layers},
            "load_case": {"cyclic": False}}
    curves = _curves(spec, (4.0,), DEFAULT_NUMERICS)
    ca = (60 * 2 + 120 * 2) / 4.0         # 90 kPa average over 0-4 m
    sigma = 8 * 2 + 9 * 2                 # 34 kPa at 4 m
    pc = min(2 * ca * B + sigma * B + 2.83 * ca * 4.0, 11 * 120 * B)
    assert curves[0].resistance_at(0.5) == pytest.approx(
        0.5 * pc * math.sqrt(6 * 0.5) - 0.411 * pc - 0.75 * pc * 0.5, rel=1e-9)


def _pile_case():
    layer = {"top_m": 0.0, "bottom_m": 20.0, "su_kpa": 100.0,
             "effective_unit_weight_kn_m3": 8.0, "eps50": 0.005, "a_s": 0.5,
             "k_kn_m3": 135_000.0}
    spec = {"geometry": {"diameter_m": B, "embedded_length_m": 20.0, "ei_kn_m2": 1.0e6},
            "soil": {"method": "reese_1975_stiff_clay", "layers": [layer]},
            "load_case": {"head_shear_kn": 200.0, "cyclic": False}}
    return spec


def test_solved_case_is_in_equilibrium():
    out = run_lateral_pile_case(_pile_case())
    assert out["method"] == "reese_1975_stiff_clay"
    assert abs(out["force_balance_kn"]) < 1e-3
    assert abs(out["moment_balance_kn_m"]) < 1e-2
    assert out["head_displacement_m"] > 0


def test_branch_points_and_layered_pile_displacement():
    spec = _pile_case()
    curve, = _curves(spec, (X,), DEFAULT_NUMERICS)
    for y in (AY, 6 * AY, 18 * AY):
        assert curve.resistance_at(y) == pytest.approx(_hand(y), rel=1e-10)
    layer, = spec["soil"]["layers"]
    spec["soil"]["layers"] = [dict(layer, bottom_m=3, a_s=0.45),
                              dict(layer, top_m=3, a_s=0.6)]
    spec["load_case"]["head_shear_kn"] = 970
    # Grid ratios 1.005 and 1.0025 give 54.9187 and 54.9185 mm.
    assert run_lateral_pile_case(spec)["head_displacement_m"] == pytest.approx(
        0.0549185, rel=0.0005)


@pytest.mark.parametrize("strength", [0, -10])
def test_thin_layer_strength_checked_between_nodes(strength):
    spec = _pile_case()
    layer, = spec["soil"]["layers"]
    spec["soil"]["layers"] = [dict(layer, bottom_m=1),
                              dict(layer, top_m=1, bottom_m=1.1, su_kpa=strength),
                              dict(layer, top_m=1.1)]
    with pytest.raises(ValueError, match="su_kpa"):
        run_lateral_pile_case(spec)


def test_com624p_access_and_rights():
    path = Path(__file__).resolve().parents[2] / "data/lateral_pile/sources.yml"
    source = yaml.safe_load(path.read_text(encoding="utf-8"))["sources"]["fhwa-sa-91-048"]
    assert "rosap.ntl.bts.gov" in source["url"]
    assert "approval" in source["licence"] and "p. 2" in source["licence"]


def test_static_factor_outside_figure_3_7():
    # FHWA-SA-91-048, Fig. 3.7. At 5 m, pc = min(1655, 1100) kN/m.
    with pytest.raises(ValueError, match="a_s"):
        reese_1975_stiff_clay_static_py(
            ReeseStiffClay(100, 8, 0.005, 3, 271447),
            depth_m=5, diameter_m=1, displacements_m=[0, 0.03])

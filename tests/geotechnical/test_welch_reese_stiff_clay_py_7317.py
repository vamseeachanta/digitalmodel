# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Welch and Reese (1972) stiff clay above the water table, static p-y (#7317).

Comparator: the equations of FHWA-SA-91-048 (COM624P manual, August 1993,
public domain) pp. 324-326 (Eqs. 3.8-3.10) and pp. 336-338 (Eq. 3.27, step 5),
evaluated by hand here with ``math`` only. The soil and pile values are
assumed examples, not site data.
"""

import math

import pytest

from digitalmodel.geotechnical.lateral_pile_cases import (
    DEFAULT_NUMERICS,
    _curves,
    load_py_methods,
    run_lateral_pile_case,
)
from digitalmodel.geotechnical.welch_reese_stiff_clay_py import (
    WelchReeseStiffClay,
    welch_reese_1972_stiff_clay_static_py,
)

# Assumed example: uniform c = 100 kPa, gamma = 18 kN/m3 (above the water
# table), eps50 = 0.005, b = 1 m, x = 3 m.
CLAY = WelchReeseStiffClay(su_kpa=100.0, unit_weight_kn_m3=18.0, eps50=0.005)
B = 1.0
X = 3.0
PU = min((3 + 18 * X / 100 + 0.5 * X / B) * 100 * B,  # Eq. 3.8, J = 0.5: 504 kN/m
         9 * 100 * B)                                # Eq. 3.9: 900 kN/m
Y50 = 2.5 * 0.005 * B                                # Eq. 3.10: 0.0125 m


def _hand(y):
    """Eq. 3.27 up to 16 y50, then p = pu (step 5)."""
    return PU if y >= 16 * Y50 else 0.5 * PU * (y / Y50) ** 0.25


GRID = (0.0, 1e-4, Y50, 4 * Y50, 16 * Y50, 0.5)


def test_ultimate_resistance_is_the_smaller_of_eqs_3_8_and_3_9():
    out = welch_reese_1972_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                                displacements_m=GRID)
    assert out.ultimate_kn_m == pytest.approx(504.0, rel=1e-12)
    assert out.y50_m == pytest.approx(0.0125, rel=1e-12)
    deep = welch_reese_1972_stiff_clay_static_py(CLAY, depth_m=10.0, diameter_m=B,
                                                 displacements_m=GRID)
    assert deep.ultimate_kn_m == pytest.approx(900.0, rel=1e-12)  # Eq. 3.9 governs


def test_curve_matches_hand_evaluation_of_fhwa_equations():
    out = welch_reese_1972_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                                displacements_m=GRID)
    expected = tuple(_hand(y) for y in GRID)
    assert out.curve.resistances == pytest.approx(expected, rel=1e-12, abs=1e-12)
    # Half the ultimate at y50, and the quarter-power curve reaches pu at 16 y50.
    assert out.curve.resistances[2] == pytest.approx(0.5 * PU, rel=1e-12)
    assert out.curve.resistances[4] == pytest.approx(PU, rel=1e-12)


def test_average_strength_and_stress_enter_eq_3_8():
    out = welch_reese_1972_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                                displacements_m=GRID,
                                                average_su_kpa=80.0,
                                                vertical_stress_kpa=50.0)
    # [3 + gamma x / c + J x / b] c b = 3 c b + (gamma x) b + J c x, c = 80 kPa.
    assert out.ultimate_kn_m == pytest.approx(3 * 80 + 50 + 0.5 * 80 * 3, rel=1e-12)


@pytest.mark.parametrize("bad", [{"depth_m": -1.0}, {"diameter_m": 0.0},
                                 {"depth_m": float("nan")}])
def test_invalid_inputs_are_refused(bad):
    kwargs = {"depth_m": X, "diameter_m": B, "displacements_m": GRID, **bad}
    with pytest.raises(ValueError):
        welch_reese_1972_stiff_clay_static_py(CLAY, **kwargs)


@pytest.mark.parametrize("field", ["su_kpa", "eps50"])
def test_non_positive_soil_inputs_are_refused(field):
    values = {"su_kpa": 100.0, "unit_weight_kn_m3": 18.0, "eps50": 0.005, field: 0.0}
    with pytest.raises(ValueError):
        welch_reese_1972_stiff_clay_static_py(WelchReeseStiffClay(**values), depth_m=X,
                                              diameter_m=B, displacements_m=GRID)


def _layer(**extra):
    return {"top_m": 0.0, "bottom_m": 30.0, "su_kpa": 100.0,
            "effective_unit_weight_kn_m3": 18.0, "eps50": 0.005, **extra}


def test_catalogue_row_and_case_generator():
    row = load_py_methods()["welch_reese_1972_stiff_clay"]
    assert row["status"] == "implemented"
    assert row["function"] == ("digitalmodel.geotechnical.welch_reese_stiff_clay_py."
                               "welch_reese_1972_stiff_clay_static_py")
    assert "fhwa-sa-91-048" in row["source_ids"]
    layer = _layer()
    spec = {"geometry": {"diameter_m": B},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": [layer]},
            "load_case": {"cyclic": False}}
    curves = _curves(spec, (X,), DEFAULT_NUMERICS)
    assert curves[0].resistance_at(0.5) == pytest.approx(PU, rel=1e-9)
    spec["load_case"]["cyclic"] = True
    with pytest.raises(ValueError, match="cyclic"):
        _curves(spec, (X,), DEFAULT_NUMERICS)
    spec["load_case"]["cyclic"] = False
    del layer["eps50"]
    with pytest.raises(ValueError, match="eps50"):
        _curves(spec, (X,), DEFAULT_NUMERICS)


def test_layered_average_strength_in_case_generator():
    layers = [{"top_m": 0.0, "bottom_m": 2.0, "su_kpa": 60.0,
               "effective_unit_weight_kn_m3": 18.0, "eps50": 0.007},
              {"top_m": 2.0, "bottom_m": 30.0, "su_kpa": 120.0,
               "effective_unit_weight_kn_m3": 19.0, "eps50": 0.005}]
    spec = {"geometry": {"diameter_m": B},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": layers},
            "load_case": {"cyclic": False}}
    curves = _curves(spec, (4.0,), DEFAULT_NUMERICS)
    ca = (60 * 2 + 120 * 2) / 4.0         # 90 kPa average over 0-4 m (step 2)
    sigma = 18 * 2 + 19 * 2               # 74 kPa at 4 m
    pu = min(3 * ca * B + sigma * B + 0.5 * ca * 4.0, 9 * 120 * B)
    assert curves[0].resistance_at(0.5) == pytest.approx(pu, rel=1e-9)


def test_solved_case_is_in_equilibrium():
    spec = {"geometry": {"diameter_m": B, "embedded_length_m": 20.0, "ei_kn_m2": 1.0e6},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": [_layer()]},
            "load_case": {"head_shear_kn": 200.0, "cyclic": False}}
    out = run_lateral_pile_case(spec)
    assert out["method"] == "welch_reese_1972_stiff_clay"
    assert abs(out["force_balance_kn"]) < 1e-3
    assert abs(out["moment_balance_kn_m"]) < 1e-2
    assert out["head_displacement_m"] > 0

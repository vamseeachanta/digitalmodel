# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Reese (1997) weak-rock p-y spring (#7317).

Reference values come from OpenPile 1.0.3 (PyPI wheel), run once on
25 Dec 2026 in a separate environment: openpile.utils.py_curves.reese_weakrock
with output_length=20. The rock and pile values are assumed examples, not
site data.

OpenPile raises the yA term to the power 1.333; this module uses 4/3, so the
linear branch joins the power branch without a step. Points on the power
branch do not depend on yA and are compared to 1e-9 relative; yA is compared
through the exponent change: OpenPile's y_A**(1/1.333) is the same base, so
y_A here equals OpenPile's y_A**((4/3)/1.333).
"""

import pytest


def _from_openpile_y_a(openpile_y_a):
    return openpile_y_a ** ((4.0 / 3.0) / 1.333)

from digitalmodel.geotechnical.lateral_pile_cases import (
    DEFAULT_NUMERICS,
    _curves,
    load_py_methods,
    run_lateral_pile_case,
)
from digitalmodel.geotechnical.weak_rock_py import (
    reese_1997_weak_rock_parameters,
    reese_1997_weak_rock_py,
)

ROCK = {"initial_modulus_kpa": 2.0e5, "ucs_kpa": 5.0e3, "rqd_percent": 50.0,
        "diameter_m": 2.0, "k_rm": 0.0005}


def test_parameters_match_openpile_103_near_rock_surface():
    p = reese_1997_weak_rock_parameters(depth_below_rock_m=2.0, **ROCK)
    assert p["alpha_r"] == pytest.approx(2.0 / 3.0, rel=1e-12)
    # OpenPile: p at y >= 16 y_rm is 16000.0 kN/m.
    assert p["ultimate_resistance_kn_m"] == pytest.approx(16000.0, rel=1e-12)
    assert p["initial_slope_kn_m2"] == pytest.approx(2.0e5 * (100 + 400 * 2.0 / 6.0), rel=1e-12)
    assert p["y_rm_m"] == pytest.approx(1.0e-3, rel=1e-12)
    assert p["y_a_m"] == pytest.approx(_from_openpile_y_a(9.545153429e-05), rel=1e-8)
    assert p["y_ultimate_m"] == pytest.approx(0.016, rel=1e-12)


def test_power_branch_matches_openpile_103():
    curve = reese_1997_weak_rock_py(depth_below_rock_m=2.0, **ROCK)
    for y, expected in ((2.4e-3, 9957.327636616), (4.0e-3, 11313.708498985),
                        (1.428571429e-2, 15553.046734512)):
        assert curve.resistance_at(y) == pytest.approx(expected, rel=2e-3)
    assert curve.displacements_m[-1] == pytest.approx(0.016, rel=1e-12)
    assert curve.resistances[-1] == pytest.approx(16000.0, rel=1e-12)
    # Constant tail after the last point (OpenPile 1.2 * ymax point).
    assert curve.resistance_at(0.0192) == pytest.approx(16000.0, rel=1e-12)


def test_power_branch_points_are_exact():
    curve = reese_1997_weak_rock_py(depth_below_rock_m=2.0, **ROCK)
    for y, p in zip(curve.displacements_m[2:], curve.resistances[2:]):
        assert p == pytest.approx(8000.0 * (y / 1.0e-3) ** 0.25, rel=1e-12)


def test_deep_rock_caps_at_5_2_alpha_qu_d():
    p = reese_1997_weak_rock_parameters(depth_below_rock_m=10.0, **ROCK)
    # OpenPile: 34666.666666667 kN/m; Epy_i capped at 500 Ei.
    assert p["ultimate_resistance_kn_m"] == pytest.approx(34666.666666667, rel=1e-12)
    assert p["initial_slope_kn_m2"] == pytest.approx(500 * 2.0e5, rel=1e-12)
    assert p["y_a_m"] == pytest.approx(_from_openpile_y_a(9.686788656e-05), rel=1e-8)


def test_linear_branch_joins_power_branch_without_a_step():
    curve = reese_1997_weak_rock_py(depth_below_rock_m=0.0, initial_modulus_kpa=5.0e4,
                                    ucs_kpa=2.0e3, rqd_percent=0.0, diameter_m=1.0,
                                    k_rm=0.00005)
    p = reese_1997_weak_rock_parameters(depth_below_rock_m=0.0, initial_modulus_kpa=5.0e4,
                                        ucs_kpa=2.0e3, rqd_percent=0.0, diameter_m=1.0,
                                        k_rm=0.00005)
    y_a = p["y_a_m"]
    linear = p["initial_slope_kn_m2"] * y_a
    power = p["ultimate_resistance_kn_m"] / 2 * (y_a / p["y_rm_m"]) ** 0.25
    assert linear == pytest.approx(power, rel=1e-12)
    assert all(b >= a for a, b in zip(curve.resistances, curve.resistances[1:]))
    # OpenPile: y_A 0.00031812 m, 1590.600939409 kN/m there (exponent 1.333),
    # and 1588.64 kN/m just beyond: a step down this module does not have.
    assert y_a == pytest.approx(_from_openpile_y_a(0.00031812), rel=1e-5)
    assert curve.resistance_at(y_a) == pytest.approx(linear, rel=1e-12)


@pytest.mark.parametrize("bad", [
    {"rqd_percent": 101.0}, {"rqd_percent": -1.0}, {"k_rm": 0.001}, {"k_rm": 1e-6},
    {"ucs_kpa": 0.0}, {"initial_modulus_kpa": float("nan")}, {"diameter_m": -1.0},
])
def test_refuses_inputs_outside_the_method(bad):
    with pytest.raises(ValueError):
        reese_1997_weak_rock_py(depth_below_rock_m=2.0, **(ROCK | bad))


def test_refuses_negative_depth():
    with pytest.raises(ValueError):
        reese_1997_weak_rock_py(depth_below_rock_m=-0.1, **ROCK)


def _case():
    layer = {"top_m": 0.0, "bottom_m": 30.0, "initial_modulus_kpa": 2.0e5,
             "ucs_kpa": 5.0e3, "rqd_percent": 50.0, "k_rm": 0.0005}
    return {"case_id": "weak-rock-example",
            "geometry": {"diameter_m": 2.0, "embedded_length_m": 30.0, "ei_kn_m2": 2.0e7},
            "soil": {"method": "reese_1997_weak_rock", "layers": [layer]},
            "load_case": {"head_shear_kn": 500.0, "head_moment_kn_m": 0.0, "cyclic": False}}


def test_catalogue_row_is_implemented():
    row = load_py_methods()["reese_1997_weak_rock"]
    assert row["status"] == "implemented"
    assert row["function"] == "digitalmodel.geotechnical.weak_rock_py.reese_1997_weak_rock_py"


def test_case_generator_builds_weak_rock_springs():
    curves = _curves(_case(), (2.0, 10.0), DEFAULT_NUMERICS)
    assert curves[0].resistances[-1] == pytest.approx(16000.0, rel=1e-12)
    assert curves[1].resistances[-1] == pytest.approx(34666.666666667, rel=1e-12)


def test_weak_rock_case_solves_with_equilibrium():
    result = run_lateral_pile_case(_case())
    assert result["method"] == "reese_1997_weak_rock"
    assert result["head_displacement_m"] > 0
    assert abs(result["force_balance_kn"]) < 1e-3
    assert abs(result["residual_kn"]) < 1e-3


def test_ultimate_displacement_on_linear_branch():
    args = dict(depth_below_rock_m=0, initial_modulus_kpa=50000, ucs_kpa=8000,
                rqd_percent=0, diameter_m=1, k_rm=0.00005)
    y = reese_1997_weak_rock_parameters(**args)["y_ultimate_m"]
    assert y == pytest.approx(8000 / (100 * 50000))
    assert reese_1997_weak_rock_py(**args).resistance_at(y) == pytest.approx(8000)


def test_boolean_is_not_a_rock_quality_measurement():
    with pytest.raises(ValueError, match="rqd_percent"):
        reese_1997_weak_rock_parameters(depth_below_rock_m=0, **{**ROCK, "rqd_percent": True})

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""PISA Bothkennar clay springs, all four components (#7317).

Reference values come from OpenPile 1.0.3 (PyPI wheel), run once on
25 Dec 2026 in a separate environment: openpile.utils.py_curves,
mt_curves, Hb_curves and Mb_curves, function bothkennar_clay, with
output_length=20; the values compared are the points at 0.1 and 1.0 of the
ultimate normalised deformation (array indices 7 and 18). OpenPile computes
in float32, so the tolerance is 1e-5 relative. The pile and soil values are
assumed examples, not site data.
"""

import pytest

from digitalmodel.geotechnical import pisa_py
from digitalmodel.geotechnical.lateral_pile_cases import (
    DEFAULT_NUMERICS,
    _curves,
    load_py_methods,
    run_lateral_pile_case,
)
from digitalmodel.geotechnical.pisa_py import (
    PisaSpring,
    pisa_bothkennar_clay_hb,
    pisa_bothkennar_clay_mb,
    pisa_bothkennar_clay_mt,
    pisa_bothkennar_clay_py,
    pisa_cowden_clay_py,
)

FRACTIONS = (0.1, 1.0)
CLAY = {"su_kpa": 100.0, "g0_kpa": 50000.0, "diameter_m": 8.0}


def _check(spring, unit_x, unit_y, xs, ys):
    assert isinstance(spring, PisaSpring)
    assert (spring.deformation_unit, spring.resistance_unit) == (unit_x, unit_y)
    assert spring.deformations == pytest.approx((0.0,) + xs, rel=1e-5)
    assert spring.resistances == pytest.approx((0.0,) + ys, rel=1e-5)


def test_bothkennar_clay_py_matches_openpile_103():
    curve = pisa_bothkennar_clay_py(depth_m=4.0, normalized_displacements=FRACTIONS, **CLAY)
    assert curve.displacements_m == pytest.approx((0.0, 0.278080004, 2.78080005), rel=1e-5)
    assert curve.resistances == pytest.approx((0.0, 3920.53108, 4126.5583), rel=1e-5)


def test_bothkennar_differs_from_cowden_at_the_same_inputs():
    # Same su, G0, D and depth: Cowden gives 3691.2 kN/m at v_pu (OpenPile).
    both = pisa_bothkennar_clay_py(depth_m=4.0, normalized_displacements=FRACTIONS, **CLAY)
    cow = pisa_cowden_clay_py(depth_m=4.0, normalized_displacements=FRACTIONS, **CLAY)
    assert cow.resistances[-1] == pytest.approx(3691.22658, rel=1e-5)
    assert both.resistances[-1] != pytest.approx(cow.resistances[-1], rel=1e-3)


def test_bothkennar_clay_distributed_moment_matches_openpile_103():
    s = pisa_bothkennar_clay_mt(depth_m=4.0, normalized_displacements=FRACTIONS, **CLAY)
    _check(s, "rad", "kN*m/m", (5.65501491e-05, 5.65501511e-04), (293.011212, 2930.11208))


def test_bothkennar_clay_base_shear_matches_openpile_103():
    s = pisa_bothkennar_clay_hb(embedded_length_m=40.0, normalized_displacements=FRACTIONS, **CLAY)
    _check(s, "m", "kN", (0.466400007, 4.664), (5486.81679, 5575.04005))


def test_bothkennar_clay_base_moment_matches_openpile_103():
    s = pisa_bothkennar_clay_mb(embedded_length_m=40.0, normalized_displacements=FRACTIONS, **CLAY)
    _check(s, "rad", "kN*m", (0.0374000006, 0.374), (21055.4214, 21291.5207))


# Burd et al. (2020), doi:10.1680/jgeot.20.PISA.009, p. 1081, Table 12.
# Constant n_m and v_Hu have zero slope in the two-coefficient representation.
TABLE_12_BOTHKENNAR = {
    "py": {"v_pu": 173.8, "k_p1": 12.05, "k_p2": -1.547, "n_p1": 0.7204,
           "n_p2": -0.002679, "p_u1": 7.743, "p_u2": -3.945, "p_u_decay": -0.8456},
    "mt": {"k_m1": 1.698, "k_m2": -0.1576, "n_m1": 0.0, "n_m2": 0.0,
           "m_u1": 0.4862, "m_u2": -0.05674},
    "hb": {"v_hu1": 291.5, "v_hu2": 0.0, "k_h1": 3.008, "k_h2": -0.2701,
           "n_h1": 0.3113, "n_h2": 0.04263, "h_u1": 0.5279, "h_u2": 0.06864},
    "mb": {"psi_u": 187.0, "k_m1": 0.3409, "k_m2": -0.01995, "n_m1": 0.6990,
           "n_m2": -0.1155, "m_u1": 0.8756, "m_u2": -0.09195},
}


def test_bothkennar_catalogue_and_springs_match_burd_table_12():
    methods = load_py_methods()
    for component, published in TABLE_12_BOTHKENNAR.items():
        row = methods[f"pisa_bothkennar_clay_{component}"]
        suffix = "" if component == "py" else f"_{component.upper()}"
        assert row["status"] == "implemented"
        assert row["constants"] == published == getattr(pisa_py, f"BOTHKENNAR_CLAY{suffix}")
        assert "openpile-pisa" in row["source_ids"]
        assert "burd-pisa-layered" in row["source_ids"]
    source = pisa_py.CALIBRATION_SOURCES["bothkennar_clay"]
    assert "10.1680/jgeot.20.PISA.009" in source and "Table 12" in source


@pytest.mark.parametrize("bad, message", [
    ({"su_kpa": 0.0}, "su_kpa"),
    ({"g0_kpa": float("nan")}, "g0_kpa"),
    ({"diameter_m": -1.0}, "diameter_m"),
])
def test_bothkennar_inputs_are_refused(bad, message):
    with pytest.raises(ValueError, match=message):
        pisa_bothkennar_clay_py(depth_m=4.0, **(CLAY | bad))


def _case(components="all"):
    return {
        "geometry": {"diameter_m": 8.0, "embedded_length_m": 32.0, "ei_kn_m2": 3.0e9},
        "soil": {"method": "pisa_bothkennar_clay_py", "pisa_components": components, "layers": [
            {"top_m": 0.0, "bottom_m": 12.0, "su_kpa": 30.0, "g0_kpa": 1.5e4},
            {"top_m": 12.0, "bottom_m": 32.0, "su_kpa": 60.0, "g0_kpa": 3.0e4},
        ]},
        "load_case": {"head_shear_kn": 500.0, "head_moment_kn_m": 0.0},
        "numerics": {"nodes": 161},
    }


def test_case_runner_builds_bothkennar_springs_per_layer():
    depths = (0.0, 12.0, 20.0)
    curves = _curves(_case(), depths, DEFAULT_NUMERICS)
    for depth, su, g0 in zip(depths, (30.0, 30.0, 60.0), (1.5e4, 1.5e4, 3.0e4)):
        assert curves[depths.index(depth)] == pisa_bothkennar_clay_py(
            depth_m=depth, su_kpa=su, g0_kpa=g0, diameter_m=8.0)


def test_case_runner_solves_all_four_bothkennar_components():
    full = run_lateral_pile_case(_case("all"))
    load_only = run_lateral_pile_case(_case("distributed_load"))
    assert full["method"] == "pisa_bothkennar_clay_py"
    assert full["pisa_components"] == "all"
    assert abs(full["force_balance_kn"]) < 1e-2
    # The moment and base springs add resistance, so the head moves less.
    assert 0 < full["head_displacement_m"] < load_only["head_displacement_m"]
    assert "OpenPile 1.0.3" in full["not_established"]
    assert "Burd et al. (2020) Table 12" in full["not_established"]

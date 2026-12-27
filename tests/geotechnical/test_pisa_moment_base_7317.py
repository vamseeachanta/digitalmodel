# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""PISA distributed moment, base shear and base moment springs (#7317).

Reference values come from OpenPile 1.0.3 (PyPI wheel), run once on
25 Dec 2026 in a separate environment: openpile.utils.mt_curves,
Hb_curves and Mb_curves, functions cowden_clay and dunkirk_sand, with
output_length=20; the values compared are the points at 0.1 and 1.0 of the
ultimate normalised deformation (array indices 7 and 18). OpenPile computes
in float32, so the tolerance is 1e-5 relative. The pile, soil and load
values are assumed examples, not site data.
"""

import pytest

from digitalmodel.geotechnical.pisa_py import (
    PisaSpring,
    pisa_conic,
    pisa_cowden_clay_hb,
    pisa_cowden_clay_mb,
    pisa_cowden_clay_mt,
    pisa_dunkirk_sand_hb,
    pisa_dunkirk_sand_mb,
    pisa_dunkirk_sand_mt,
)

FRACTIONS = (0.1, 1.0)
CLAY = {"su_kpa": 100.0, "g0_kpa": 50000.0, "diameter_m": 8.0}
SAND = {"relative_density": 0.75, "g0_kpa": 60000.0, "diameter_m": 8.0}


def _check(spring, unit_x, unit_y, xs, ys):
    assert isinstance(spring, PisaSpring)
    assert (spring.deformation_unit, spring.resistance_unit) == (unit_x, unit_y)
    assert spring.deformations == pytest.approx((0.0,) + xs, rel=1e-5)
    assert spring.resistances == pytest.approx((0.0,) + ys, rel=1e-5)


def test_cowden_clay_distributed_moment_matches_openpile_103():
    s = pisa_cowden_clay_mt(depth_m=4.0, normalized_displacements=FRACTIONS, **CLAY)
    _check(s, "rad", "kN*m/m", (3.8785233e-05, 3.8785231e-04), (170.256007, 1702.560043))


def test_cowden_clay_base_shear_matches_openpile_103():
    s = pisa_cowden_clay_hb(embedded_length_m=40.0, normalized_displacements=FRACTIONS, **CLAY)
    _check(s, "m", "kN", (0.37712, 3.7712), (3893.519592, 4124.160004))


def test_cowden_clay_base_moment_matches_openpile_103():
    s = pisa_cowden_clay_mb(embedded_length_m=40.0, normalized_displacements=FRACTIONS, **CLAY)
    _check(s, "rad", "kN*m", (0.03462, 0.3462), (18115.721130, 19957.760620))


def test_dunkirk_sand_distributed_moment_matches_openpile_103():
    s = pisa_dunkirk_sand_mt(depth_m=4.0, sigma_v_kpa=40.0, p_kn_per_m=1000.0,
                             embedded_length_m=32.0, normalized_displacements=FRACTIONS, **SAND)
    _check(s, "rad", "kN*m/m", (9.9829659e-07, 9.9829659e-06), (203.652501, 2036.525011))


def test_dunkirk_sand_base_shear_matches_openpile_103():
    s = pisa_dunkirk_sand_hb(sigma_v_kpa=320.0, embedded_length_m=32.0,
                             normalized_displacements=FRACTIONS, **SAND)
    _check(s, "m", "kN", (0.0053326934, 0.0533269348), (4173.439331, 7719.731445))


def test_dunkirk_sand_base_moment_matches_openpile_103():
    s = pisa_dunkirk_sand_mb(sigma_v_kpa=320.0, embedded_length_m=32.0,
                             normalized_displacements=FRACTIONS, **SAND)
    _check(s, "rad", "kN*m", (0.0239413337, 0.2394133301), (25943.186035, 30597.119141))


def test_springs_are_frozen_and_hold_the_ultimate_value_beyond_the_grid():
    s = pisa_cowden_clay_hb(embedded_length_m=40.0, **CLAY)
    with pytest.raises(AttributeError):
        s.resistances = ()
    assert s.resistances[-1] == pytest.approx(0.4038 * 100.0 * 64.0 + 0.04812 * 5 * 100.0 * 64.0)


def test_cowden_base_shear_is_refused_where_the_calibrated_stiffness_turns_negative():
    # k_h = 2.717 - 0.3575 L/D is below the secant for L/D = 8: no defined conic.
    with pytest.raises(ValueError, match="not established"):
        pisa_cowden_clay_hb(embedded_length_m=64.0, **CLAY)


def test_cowden_base_moment_is_refused_where_curvature_exceeds_one():
    # n_mb = 1.079 - 0.1087 L/D exceeds 1 for L/D = 0.5.
    with pytest.raises(ValueError, match="not established"):
        pisa_cowden_clay_mb(embedded_length_m=4.0, **CLAY)


def test_secant_limit_is_linear_even_near_ultimate():
    assert pisa_conic(1 / 3, x_u=1, y_u=1, n=0.75, k=1) == pytest.approx(1 / 3)
    spring = pisa_dunkirk_sand_mt(depth_m=4, sigma_v_kpa=40, p_kn_per_m=1000,
                                  embedded_length_m=32, normalized_displacements=(0.9999999999,),
                                  **SAND)
    assert spring.resistances[1] == pytest.approx(2036.525 * 0.9999999999, rel=1e-12)


def test_partial_grid_reaches_ultimate_before_constant_tail():
    spring = pisa_cowden_clay_mt(depth_m=4, normalized_displacements=(0.1, 0.5), **CLAY)
    assert spring.resistances[2] == pytest.approx(851.28)
    assert spring.resistance_at(0.001) == pytest.approx(1702.56)


def test_zero_lateral_load_gives_zero_moment():
    # Burd et al. (2020), Eq. 6, dimensional moment scales with |p| D.
    spring = pisa_dunkirk_sand_mt(depth_m=4, sigma_v_kpa=40, p_kn_per_m=0,
                                  embedded_length_m=32, normalized_displacements=FRACTIONS, **SAND)
    assert spring.resistances == (0.0, 0.0, 0.0)


@pytest.mark.parametrize("bad", [{"p_kn_per_m": float("inf")}, {"p_kn_per_m": float("nan")},
                                 {"relative_density": 75.0}, {"depth_m": 40.0}])
def test_dunkirk_distributed_moment_refuses_bad_inputs(bad):
    args = {"depth_m": 4.0, "sigma_v_kpa": 40.0, "p_kn_per_m": 1000.0,
            "embedded_length_m": 32.0} | SAND | bad
    with pytest.raises(ValueError):
        pisa_dunkirk_sand_mt(**args)


def test_catalogue_rows_match_the_implemented_constants():
    import importlib

    from digitalmodel.geotechnical import pisa_py
    from digitalmodel.geotechnical.lateral_pile_cases import load_py_methods

    methods = load_py_methods()
    for row_id in ("pisa_cowden_clay_mt", "pisa_cowden_clay_hb", "pisa_cowden_clay_mb",
                   "pisa_dunkirk_sand_mt", "pisa_dunkirk_sand_hb", "pisa_dunkirk_sand_mb"):
        row = methods[row_id]
        soil, component = row_id.split("_")[1:3], row_id.rsplit("_", 1)[1]
        table = getattr(pisa_py, f"{'COWDEN_CLAY' if soil[0] == 'cowden' else 'DUNKIRK_SAND'}_{component.upper()}")
        assert row["status"] == "implemented" and row["constants"] == table
        module, name = row["function"].rsplit(".", 1)
        assert callable(getattr(importlib.import_module(module), name))

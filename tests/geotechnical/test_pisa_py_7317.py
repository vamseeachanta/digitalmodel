# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""PISA conic p-y springs: Cowden clay and General Dunkirk Sand Model (#7317).

Reference values come from OpenPile 1.0.3 (PyPI wheel), run once on
25 Dec 2026 in a separate environment: openpile.utils.py_curves.cowden_clay
and dunkirk_sand with output_length=20. OpenPile computes in float32, so the
comparison tolerance is 1e-5 relative. The pile, soil and load values are
assumed examples, not site data.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.lateral_pile_cases import load_py_methods
from digitalmodel.geotechnical.pisa_py import (
    COWDEN_CLAY,
    DUNKIRK_SAND,
    pisa_conic,
    pisa_cowden_clay_py,
    pisa_dunkirk_sand_py,
)


def test_conic_with_zero_curvature_is_the_bilinear_form():
    # n = 0 reduces the conic to min(k x, y_u): Byrne et al. (2020) bilinear limit.
    for x in (0.0, 0.1, 0.25, 0.5, 0.9, 1.0, 2.0):
        assert pisa_conic(x, x_u=1.0, n=0.0, k=4.0, y_u=1.0) == pytest.approx(min(4.0 * x, 1.0))


def test_conic_starts_at_slope_k_and_ends_at_the_ultimate_point():
    y_small = pisa_conic(1e-7, x_u=10.0, n=0.9, k=5.0, y_u=2.0)
    assert y_small / 1e-7 == pytest.approx(5.0, rel=1e-4)
    assert pisa_conic(10.0, x_u=10.0, n=0.9, k=5.0, y_u=2.0) == pytest.approx(2.0)
    assert pisa_conic(15.0, x_u=10.0, n=0.9, k=5.0, y_u=2.0) == 2.0


@pytest.mark.parametrize("bad", [
    {"n": 1.0}, {"n": -0.1}, {"k": 0.1}, {"y_u": 0.0}, {"x_u": 0.0},
])
def test_conic_refuses_parameters_outside_its_definition(bad):
    args = {"x_u": 10.0, "n": 0.5, "k": 5.0, "y_u": 2.0} | bad
    with pytest.raises(ValueError):
        pisa_conic(1.0, **args)


@pytest.mark.parametrize("field", ["x", "x_u", "n", "k", "y_u"])
@pytest.mark.parametrize("bad", [
    False, True, np.bool_(True), np.ma.masked, math.nan, math.inf, None, 1 + 0j,
    np.timedelta64(1, "s"), np.datetime64("2020-01-01"), datetime.timedelta(1),
    datetime.datetime(2020, 1, 1), "1", "bad",
])
def test_conic_requires_finite_real_inputs(field, bad):
    args = dict(x=0.5, x_u=1, n=0, k=1, y_u=1)
    with pytest.raises((TypeError, ValueError), match=field):
        pisa_conic(**(args | {field: bad}))


def test_cowden_clay_matches_openpile_103():
    curve = pisa_cowden_clay_py(depth_m=4.0, su_kpa=100.0, g0_kpa=50000.0, diameter_m=8.0,
                                normalized_displacements=(0.1, 1.0))
    assert curve.resistance_unit == "kN/m" and curve.symmetric
    assert curve.displacements_m == pytest.approx((0.0, 0.38624, 3.8624), rel=1e-6)
    assert curve.resistances == pytest.approx((0.0, 3184.462166, 3691.226578), rel=1e-5)


def test_dunkirk_sand_matches_openpile_103():
    curve = pisa_dunkirk_sand_py(depth_m=4.0, sigma_v_kpa=40.0, relative_density=0.75,
                                 g0_kpa=60000.0, diameter_m=8.0, embedded_length_m=32.0,
                                 normalized_displacements=(0.1, 1.0))
    assert curve.displacements_m == pytest.approx((0.0, 0.041076, 0.41076), rel=1e-6)
    assert curve.resistances == pytest.approx((0.0, 2187.457886, 6077.443848), rel=1e-5)


def test_cowden_ultimate_resistance_recomputed_from_the_calibration():
    c = COWDEN_CLAY
    p_u = (c["p_u1"] + c["p_u2"] * math.exp(c["p_u_decay"] * 0.5)) * 100.0 * 8.0
    curve = pisa_cowden_clay_py(depth_m=4.0, su_kpa=100.0, g0_kpa=50000.0, diameter_m=8.0)
    assert curve.resistances[-1] == pytest.approx(p_u)


def test_springs_refuse_depths_where_the_calibrated_stiffness_is_not_positive():
    # Cowden k = 10.6 - 1.650 z/D is below p_u/v_u for z/D near 6.4 and deeper.
    with pytest.raises(ValueError, match="not established"):
        pisa_cowden_clay_py(depth_m=60.0, su_kpa=100.0, g0_kpa=50000.0, diameter_m=8.0)
    with pytest.raises(ValueError):
        pisa_dunkirk_sand_py(depth_m=4.0, sigma_v_kpa=40.0, relative_density=75.0,
                             g0_kpa=60000.0, diameter_m=8.0, embedded_length_m=32.0)
    with pytest.raises(ValueError):
        pisa_dunkirk_sand_py(depth_m=40.0, sigma_v_kpa=40.0, relative_density=0.75,
                             g0_kpa=60000.0, diameter_m=8.0, embedded_length_m=32.0)


def test_catalogue_rows_carry_the_same_calibration():
    methods = load_py_methods()
    assert methods["pisa_cowden_clay_py"]["status"] == "implemented"
    assert methods["pisa_cowden_clay_py"]["constants"] == COWDEN_CLAY
    assert methods["pisa_dunkirk_sand_py"]["constants"] == DUNKIRK_SAND
    for component in ("py", "mt", "hb", "mb"):
        limits = methods[f"pisa_dunkirk_sand_{component}"]["gap"]
        assert "45% <= DR <= 90%" in limits and "2 <= L/D <= 6" in limits
    assert methods["pisa_monopile"]["status"] == "not_established"


@pytest.mark.parametrize("method", ["pisa_cowden_clay_py", "pisa_dunkirk_sand_py"])
def test_case_runner_refuses_pisa_rows_without_layers(method):
    # The springs are wired into run_lateral_pile_case (see
    # test_lateral_pile_pisa_7317.py); a case with no soil layer is refused.
    from digitalmodel.geotechnical.lateral_pile_cases import run_lateral_pile_case

    spec = {"geometry": {"diameter_m": 8.0, "embedded_length_m": 32.0, "ei_kn_m2": 1.0e9},
            "soil": {"method": method, "layers": []},
            "load_case": {"head_shear_kn": 1000.0}, "numerics": {"nodes": 41}}
    with pytest.raises(ValueError, match="needs at least one layer"):
        run_lateral_pile_case(spec)


def test_bilinear_knee():
    # Byrne et al. (2020), Eq. 17 at n = 0, k x = y_u.
    assert pisa_conic(9 / 11, x_u=2, n=0, k=11, y_u=9) == 9


@pytest.mark.parametrize("density, length", [(0.95, 32), (0.44, 32), (0.75, 56), (0.75, 15)])
def test_dunkirk_calibration_refuses_extrapolation(density, length):
    # Burd et al. (2020), Table 6 and accompanying calibration limits.
    from digitalmodel.geotechnical import pisa_py

    args = dict(sigma_v_kpa=40.0, relative_density=density, g0_kpa=60000.0,
                diameter_m=8.0, embedded_length_m=length)
    for spring, extra in [(pisa_dunkirk_sand_py, {"depth_m": 4}),
                          (pisa_py.pisa_dunkirk_sand_mt, {"depth_m": 4, "p_kn_per_m": 1}),
                          (pisa_py.pisa_dunkirk_sand_hb, {}),
                          (pisa_py.pisa_dunkirk_sand_mb, {})]:
        with pytest.raises(ValueError, match="not established"):
            spring(**args, **extra)


@pytest.mark.parametrize("density, length", [(0.45, 16), (0.90, 48)])
def test_dunkirk_calibration_boundaries(density, length):
    curve = pisa_dunkirk_sand_py(depth_m=4, sigma_v_kpa=40, relative_density=density,
                                 g0_kpa=60000, diameter_m=8, embedded_length_m=length)
    p_u = 0.3667 + 25.89 * density + (0.3375 - 8.9 * density) * 4 / length
    assert curve.resistances[-1] == pytest.approx(320 * p_u)

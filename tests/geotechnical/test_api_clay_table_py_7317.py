# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""API RP 2A-WSD soft-clay p-y point table as a lateral pile method (#7317).

Reference values come from OpenPile 1.0.3 (PyPI wheel), run once on
25 Dec 2026 in a separate environment: openpile.utils.py_curves.api_clay(
sig, X, Su=30, eps50=0.01, D=1.0, J=0.5, kind, ymax=20 y50,
output_length=8), with sig = 6 kN/m3 x X, read at the fixed points
y/y50 = 0.1, 0.3, 1, 3, 8 and 15. OpenPile evaluates Matlock's
0.5 (y/y50)**0.33 at the static points and uses 0.7185 for the cyclic
plateau; the API point table rounds these to two figures (0.23, 0.33, 0.72).
The comparison therefore allows 0.007 Pmax, the largest rounding step
(0.33 against 0.3361 at 0.3 y50). The soil and pile values are assumed
examples, not site data.
"""

import pytest

from digitalmodel.geotechnical.api_clay_table_py import (
    CYCLIC_POINTS,
    STATIC_POINTS,
    api_soft_clay_table_py,
)
from digitalmodel.geotechnical.lateral_pile_cases import (
    DEFAULT_NUMERICS,
    _curves,
    load_py_methods,
    run_lateral_pile_case,
)
from digitalmodel.geotechnical.py_curves import SoftClay, soft_clay_py

CLAY = SoftClay(su_kpa=30.0, effective_unit_weight_kn_m3=6.0, eps50=0.01, j=0.5)
D = 1.0
Y50 = 2.5 * 0.01 * D  # 0.025 m
RATIOS = (0.1, 0.3, 1.0, 3.0, 8.0, 15.0)
GRID = tuple(r * Y50 for r in RATIOS)

# OpenPile 1.0.3 api_clay at GRID, kN/m: depth -> (Pmax, static, cyclic).
OPENPILE = {
    2.0: (132.0, (30.87052, 44.360245, 66.0, 94.840523, 132.0, 132.0),
          (30.87052, 44.360245, 66.0, 94.842003, 64.54525, 22.129801)),
    8.0: (258.0, (60.337833, 86.704117, 129.0, 185.370117, 258.0, 258.0),
          (60.337833, 86.704117, 129.0, 185.373001, 180.223755, 173.014801)),
    20.0: (270.0, (63.144245, 90.73687, 135.0, 193.991989, 270.0, 270.0),
           (63.144245, 90.73687, 135.0, 193.994995, 193.994995, 193.994995)),
}


def _resistances(depth, cyclic):
    out = api_soft_clay_table_py(CLAY, depth_m=depth, diameter_m=D, cyclic=cyclic)
    return out, tuple(out.curve.resistance_at(y) for y in GRID)


@pytest.mark.parametrize("depth", sorted(OPENPILE))
@pytest.mark.parametrize("cyclic", [False, True])
def test_table_matches_openpile_103_within_rounding(depth, cyclic):
    pmax, static, cyc = OPENPILE[depth]
    out, values = _resistances(depth, cyclic)
    assert out.ultimate_kn_m == pytest.approx(pmax, rel=1e-12)
    assert out.y50_m == pytest.approx(Y50, rel=1e-12)
    for p, expected in zip(values, cyc if cyclic else static):
        assert abs(p - expected) <= 0.007 * pmax


def test_static_points_are_the_api_table():
    assert STATIC_POINTS == ((0.0, 0.0), (0.1, 0.23), (0.3, 0.33), (1.0, 0.50),
                             (3.0, 0.72), (8.0, 1.00))
    out, values = _resistances(8.0, False)
    assert values == pytest.approx(tuple(258.0 * f for _, f in STATIC_POINTS[1:]) + (258.0,),
                                   rel=1e-12)
    # Constant tail beyond 8 y50.
    assert out.curve.resistance_at(100 * Y50) == pytest.approx(258.0, rel=1e-12)


def test_cyclic_residual_below_transition_depth_by_hand():
    out, values = _resistances(2.0, True)
    # X_R = 6 D / (gamma' D / su + J) = 6 / 0.7 m; residual 0.72 Pmax z / X_R at 15 y50.
    assert out.transition_depth_m == pytest.approx(6.0 / 0.7, rel=1e-12)
    residual = 0.72 * 132.0 * 2.0 / (6.0 / 0.7)
    assert values[-1] == pytest.approx(residual, rel=1e-12)
    assert out.curve.resistance_at(40 * Y50) == pytest.approx(residual, rel=1e-12)
    assert [r for r, _ in CYCLIC_POINTS] == [0.0, 0.1, 0.3, 1.0, 3.0, 15.0]


def test_cyclic_plateau_at_and_below_transition_depth():
    _, values = _resistances(20.0, True)
    assert values[3:] == pytest.approx((0.72 * 270.0,) * 3, rel=1e-12)


def test_curve_is_odd_symmetric():
    out, _ = _resistances(8.0, False)
    assert out.curve.resistance_at(-Y50) == pytest.approx(-129.0, rel=1e-12)


@pytest.mark.parametrize("bad", [{"depth_m": -1.0}, {"diameter_m": 0.0},
                                 {"depth_m": float("nan")}, {"cyclic": "yes"}])
def test_invalid_inputs_are_refused(bad):
    kwargs = {"depth_m": 2.0, "diameter_m": D, "cyclic": False, **bad}
    with pytest.raises(ValueError):
        api_soft_clay_table_py(CLAY, **kwargs)


def _spec(cyclic=False):
    return {"geometry": {"diameter_m": D, "embedded_length_m": 30.0, "ei_kn_m2": 4.0e5},
            "soil": {"method": "api_rp2a_soft_clay_table", "layers": [
                {"top_m": 0.0, "bottom_m": 30.0, "su_kpa": 30.0,
                 "effective_unit_weight_kn_m3": 6.0, "eps50": 0.01, "j": 0.5}]},
            "load_case": {"head_shear_kn": 60.0, "cyclic": cyclic}}


def test_catalogue_row_and_case_generator():
    row = load_py_methods()["api_rp2a_soft_clay_table"]
    assert row["status"] == "implemented"
    assert row["function"] == ("digitalmodel.geotechnical.api_clay_table_py."
                               "api_soft_clay_table_py")
    curves = _curves(_spec(), (2.0, 20.0), DEFAULT_NUMERICS)
    assert curves[0].resistance_at(Y50) == pytest.approx(66.0, rel=1e-9)
    assert max(curves[1].resistances) == pytest.approx(270.0, rel=1e-9)
    missing = _spec()
    del missing["soil"]["layers"][0]["eps50"]
    with pytest.raises(ValueError, match="no defaults"):
        _curves(missing, (2.0,), DEFAULT_NUMERICS)


def test_table_lies_on_or_below_the_matlock_cube_root():
    """Chords of the concave cube root and values rounded down: never stiffer."""
    out, _ = _resistances(8.0, False)
    grid = tuple(Y50 * k / 100 for k in range(0, 1001))
    smooth = soft_clay_py(CLAY, depth_m=8.0, diameter_m=D, displacements_m=grid)
    for y, p in zip(grid, smooth.curve.resistances):
        assert out.curve.resistance_at(y) <= p + 1e-9


def test_solved_case_is_in_equilibrium_and_bounded_by_the_matlock_curve():
    """Softer than Matlock at small load (linear below 0.1 yc); close at large load."""
    def head(method, shear):
        spec = _spec()
        spec["soil"]["method"] = method
        spec["load_case"]["head_shear_kn"] = shear
        return run_lateral_pile_case(spec)

    small = head("api_rp2a_soft_clay_table", 60.0)
    assert abs(small["force_balance_kn"]) < 1e-3
    assert abs(small["moment_balance_kn_m"]) < 1e-2
    assert small["head_displacement_m"] > head("matlock_1970_soft_clay", 60.0)["head_displacement_m"]
    large = head("api_rp2a_soft_clay_table", 600.0)["head_displacement_m"]
    assert large == pytest.approx(head("matlock_1970_soft_clay", 600.0)["head_displacement_m"],
                                  rel=0.05)
    cyclic = run_lateral_pile_case(_spec(cyclic=True))
    assert cyclic["head_displacement_m"] >= small["head_displacement_m"]

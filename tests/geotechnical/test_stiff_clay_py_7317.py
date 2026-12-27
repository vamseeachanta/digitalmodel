# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Modified Matlock cyclic p-y spring for stiff clay (#7317).

Reference values come from OpenPile 1.0.3 (PyPI wheel), run once on
25 Dec 2026 in a separate environment: openpile.utils.py_curves.
modified_Matlock(sig, X, Su=120, eps50=0.005, D=1.5, J=0.5, kind="cyclic",
output_length=8), with sig = 6 kN/m3 x X. OpenPile cites Bhattacharya,
Carrington and Aldridge (2006), OTC 17861; the paper was not read in this
run. The soil and pile values are assumed examples, not site data.

OpenPile writes the initial branch exponent as 0.33; this module uses 1/3,
as soft_clay_py does. Points beyond y50 do not use the exponent and are
compared to the OpenPile float32 output; points below y50 are compared
through the exponent change: (p / (Pmax / 2))**(0.33 * 3) is the
OpenPile ratio.
"""

import pytest

from digitalmodel.geotechnical.lateral_pile_cases import (
    DEFAULT_NUMERICS,
    _curves,
    load_py_methods,
)
from digitalmodel.geotechnical.py_curves import SoftClay, soft_clay_py
from digitalmodel.geotechnical.stiff_clay_py import modified_matlock_stiff_clay_py

CLAY = SoftClay(su_kpa=120.0, effective_unit_weight_kn_m3=6.0, eps50=0.005, j=0.5)
D = 1.5
Y50 = 2.5 * 0.005 * D  # 0.01875 m
GRID = (0.0, 1.875e-4, 1.875e-3, 1.875e-2, 5.625e-2, 1.5e-1, 2.8125e-1, 3.0e-1)

# OpenPile 1.0.3 modified_Matlock, kind="cyclic", at the GRID points.
OPENPILE = {
    2.0: (0.0, 74.165123, 158.562210, 339.0, 296.759521, 191.158325, 43.316666, 43.316666),
    8.0: (0.0, 119.451782, 255.383392, 546.0, 507.866669, 412.533325, 279.066681, 279.066681),
    20.0: (0.0, 177.208694, 378.865448, 810.0, 810.0, 810.0, 810.0, 810.0),
}


@pytest.mark.parametrize("depth", sorted(OPENPILE))
def test_cyclic_curve_matches_openpile_103(depth):
    out = modified_matlock_stiff_clay_py(CLAY, depth_m=depth, diameter_m=D,
                                         displacements_m=GRID)
    half = out.ultimate_kn_m / 2.0
    assert out.y50_m == pytest.approx(Y50, rel=1e-12)
    for y, p, expected in zip(GRID, out.curve.resistances, OPENPILE[depth]):
        if y == 0.0:
            assert p == 0.0
        elif y >= Y50:
            assert p == pytest.approx(expected, rel=1e-6)
        else:
            assert (p / half) ** 0.99 == pytest.approx(expected / half, rel=1e-6)


def test_ultimate_and_transition_depth_by_hand():
    out = modified_matlock_stiff_clay_py(CLAY, depth_m=2.0, diameter_m=D, displacements_m=GRID)
    # Pmax = min((3 su + sigma') D + J su z, 9 su D) = min(678, 1620) kN/m.
    assert out.ultimate_kn_m == pytest.approx(678.0, rel=1e-12)
    # X_R = 6 D / (gamma' D / su + J) = 9 / 0.575 m.
    assert out.transition_depth_m == pytest.approx(9.0 / 0.575, rel=1e-12)


def test_cyclic_plateau_is_half_of_ultimate_below_transition_depth():
    out = modified_matlock_stiff_clay_py(CLAY, depth_m=20.0, diameter_m=D,
                                         displacements_m=(0.0, Y50, 15 * Y50, 30 * Y50))
    assert out.curve.resistances[1:] == pytest.approx((810.0,) * 3, rel=1e-12)


def test_residual_beyond_15_y50_is_half_pmax_times_depth_ratio():
    out = modified_matlock_stiff_clay_py(CLAY, depth_m=8.0, diameter_m=D,
                                         displacements_m=(0.0, 15 * Y50, 20 * Y50))
    residual = 0.5 * out.ultimate_kn_m * 8.0 / out.transition_depth_m
    assert out.curve.resistances[1] == pytest.approx(residual, rel=1e-12)
    assert out.curve.resistances[2] == pytest.approx(residual, rel=1e-12)


def test_curve_differs_from_matlock_cyclic_beyond_y50():
    """The stiff-clay curve peaks at Pmax/2 at y50 and softens from there."""
    grid = (0.0, Y50, 3 * Y50)
    stiff = modified_matlock_stiff_clay_py(CLAY, depth_m=8.0, diameter_m=D, displacements_m=grid)
    soft = soft_clay_py(CLAY, depth_m=8.0, diameter_m=D, displacements_m=grid, cyclic=True)
    assert stiff.curve.resistances[1] == pytest.approx(soft.curve.resistances[1], rel=1e-12)
    assert stiff.curve.resistances[2] < soft.curve.resistances[2]


@pytest.mark.parametrize("bad", [{"depth_m": -1.0}, {"diameter_m": 0.0},
                                 {"depth_m": float("nan")}])
def test_invalid_inputs_are_refused(bad):
    kwargs = {"depth_m": 2.0, "diameter_m": D, "displacements_m": GRID, **bad}
    with pytest.raises(ValueError):
        modified_matlock_stiff_clay_py(CLAY, **kwargs)


def test_catalogue_row_and_case_generator():
    row = load_py_methods()["bhattacharya_2006_stiff_clay_cyclic"]
    assert row["status"] == "implemented"
    assert row["function"] == ("digitalmodel.geotechnical.stiff_clay_py."
                               "modified_matlock_stiff_clay_py")
    assert row["constants"] == {"cyclic_peak_y_over_y50": 1, "cyclic_peak_fraction": 0.5,
                                "cyclic_residual_y_over_y50": 15}
    spec = {"geometry": {"diameter_m": D},
            "soil": {"method": "bhattacharya_2006_stiff_clay_cyclic", "layers": [
                {"top_m": 0.0, "bottom_m": 30.0, "su_kpa": 120.0,
                 "effective_unit_weight_kn_m3": 6.0, "eps50": 0.005, "j": 0.5}]},
            "load_case": {"cyclic": True}}
    curves = _curves(spec, (2.0, 20.0), DEFAULT_NUMERICS)
    assert max(curves[1].resistances) == pytest.approx(810.0, rel=1e-9)
    spec["load_case"]["cyclic"] = False
    with pytest.raises(ValueError, match="cyclic"):
        _curves(spec, (2.0,), DEFAULT_NUMERICS)

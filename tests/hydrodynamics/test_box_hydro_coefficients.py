"""Box subsea structure hydrodynamic coefficients (#7737).

Golden values are the issue's table: the legacy workbook's own formulas
evaluated with synthetic inputs (Python ``formulas`` 1.3.4), rounded to six
decimals; the absolute tolerance is 1e-6. Case 3 is out of table T1 for y drag
(W/sqrt(L H) = 0.6588 < 1) and must raise, naming the table and the ratio.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics.box_hydro_coefficients import (
    box_added_mass,
    box_drag,
    box_hydro_coefficients,
    box_mass_inertia,
)

INPUTS = ("W_air", "W_wat", "L", "W", "H", "p", "xg", "yg", "zg")
CASES = {
    1: dict(zip(INPUTS, (6.0, 5.2, 6.0, 4.0, 0.5, 0.0, 0.0, 0.0, 0.25))),
    2: dict(zip(INPUTS, (2.0, 1.74, 3.0, 3.0, 0.3, 20.0, 0.1, -0.1, 0.15))),
    3: dict(zip(INPUTS, (15.0, 13.0, 12.0, 2.5, 1.2, 40.0, 0.0, 0.0, 0.6))),
    4: dict(zip(INPUTS, (4.0, 3.4, 2.0, 2.0, 1.8, 0.0, 0.0, 0.0, 0.9))),
}
NA = None
GOLDEN = {
    "Ad_x": (2.0, 0.9, 3.0, 3.6),
    "Ad_y": (3.0, 0.9, 14.4, 3.6),
    "Ad_z": (24.0, 7.2, 18.0, 4.0),
    "CDS_x": (0.95, 0.933246, 0.950097, 1.130527),
    "CDS_y": (0.888564, 0.933246, NA, 1.130527),
    "CDS_z": (1.165, 1.16, 1.198, 1.16),
    "Cd_splash_x": (2.85, 2.799737, 2.850291, 3.39158),
    "Cd_splash_z": (3.495, 3.48, 3.594, 3.48),
    "CA_plate_x": (0.934, 0.947, 0.764333, 0.607),
    "CA_plate_y": (0.947107, 0.947, 0.947, 0.607),
    "CA_plate_z": (0.69, 0.579, 0.892, 0.579),
    "lambda_x": (0.190744, 0.240253, 0.126132, 0.486833),
    "lambda_z": (0.90739, 0.909091, 0.820285, 0.526316),
    "A_x": (1.264571, 0.343217, 3.756738, 4.924963),
    "A_y": (1.881625, 0.343217, 19.538781, 4.924963),
    "A_z": (65.06172, 11.574754, 24.215149, 5.712892),
    "Ca_x": (1.580713, 1.320064, 1.878369, 8.208272),
    "Ca_y": (2.352031, 1.320064, 9.76939, 8.208272),
    "Ca_z": (81.32715, 44.518283, 12.107574, 9.521487),
    "dI_x": (1.083333, 0.19695, 1.281667, 0.362),
    "dI_y": (2.416667, 0.19695, 24.24, 0.362),
    "dI_z": (3.466667, 0.39, 25.041667, 0.4),
    "CArot_x": (0.588905, 0.434979, 0.7742, 0.006321),
    "CArot_y": (0.251473, 0.434979, 0.190213, 0.006321),
    "CArot_z": (4.545145, 4.64506, 1.865745, 0.035325),
    "I_cog_x": (9.625, 1.715, 31.2125, 15.373333),
    "I_cog_y": (19.625, 1.715, 203.4, 15.373333),
    "I_cog_z": (26.0, 3.04, 187.8125, 2.666667),
}
DRAG = {"Ad", "CDS", "Cd_splash"}


def _kwargs(case):
    c = CASES[case]
    return dict(weight_air_te=c["W_air"], weight_water_te=c["W_wat"], length_m=c["L"],
                width_m=c["W"], height_m=c["H"], perforation_pct=c["p"],
                xg_m=c["xg"], yg_m=c["yg"], zg_m=c["zg"])


def _flat(result):
    out = {}
    for group in result.values():
        if isinstance(group, dict):
            for key, val in group.items():
                if isinstance(val, dict):
                    out.update({f"{key}_{axis}": v for axis, v in val.items()})
    return out


def _check(flat, case, keys):
    for key in keys:
        expected = GOLDEN[key][case - 1]
        assert round(flat[key], 6) == pytest.approx(expected, abs=1e-6), (case, key)


@pytest.mark.parametrize("case", [1, 2, 4])
def test_golden_cases_all_outputs(case):
    flat = _flat(box_hydro_coefficients(**_kwargs(case)))
    _check(flat, case, GOLDEN)
    for axis in "xyz":
        assert flat[f"Cd_deep_{axis}"] == flat[f"CDS_{axis}"]


def test_case_3_y_drag_is_out_of_table_and_raises():
    with pytest.raises(ValueError, match=r"T1.*0\.6588"):
        box_hydro_coefficients(**_kwargs(3))
    with pytest.raises(ValueError, match=r"T1.*0\.6588"):
        box_drag(**{k: v for k, v in _kwargs(3).items()
                    if k in ("length_m", "width_m", "height_m", "perforation_pct")})


def test_case_3_non_drag_outputs():
    kw = _kwargs(3)
    flat = _flat({"added_mass": box_added_mass(**kw), "mass_inertia": box_mass_inertia(**kw)})
    _check(flat, 3, [k for k in GOLDEN if k.rsplit("_", 1)[0] not in DRAG])


def test_rotation_threshold_is_a_parameter():
    # Case 1, x: r = sqrt(W H / pi) / (L / 2) = 0.266; a threshold of 1/6 sends it to
    # the lower branch and changes the coefficient.
    kw = _kwargs(1)
    default = box_added_mass(**kw)["CArot"]["x"]
    other = box_added_mass(**kw, rotation_branch_ratio=1 / 6)["CArot"]["x"]
    assert round(default, 6) == pytest.approx(0.588905, abs=1e-6)
    assert not math.isclose(default, other)


@pytest.mark.parametrize("field,value", [("length_m", 0.0), ("height_m", -1.0),
                                         ("perforation_pct", 51.0), ("weight_water_te", 7.0)])
def test_invalid_inputs_are_refused(field, value):
    kw = _kwargs(1)
    kw[field] = value
    with pytest.raises(ValueError):
        box_hydro_coefficients(**kw)

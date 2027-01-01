"""Box subsea structure hydrodynamic coefficients (#7737).

Golden values are the issue's table: the legacy workbook's own formulas
evaluated with synthetic inputs (Python ``formulas`` 1.3.4), rounded to six
decimals; the absolute tolerance is 1e-6. Case 3 is out of table T1 for y drag
(W/sqrt(L H) = 0.6588 < 1) and must raise, naming the table and the ratio.
"""
from __future__ import annotations

import datetime
import math

import numpy as np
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


def test_negative_rotation_fit_is_refused():
    # Case 1, x: r = sqrt(2/pi)/3. With the label threshold CArot = -4.03385.
    kw = _kwargs(1)
    assert box_added_mass(**kw)["CArot"]["x"] == pytest.approx(0.588905, abs=1e-6)
    with pytest.raises(ValueError, match="negative.*CArot.*x"):
        box_added_mass(**kw, rotation_branch_ratio=1 / 6)


def test_rotation_threshold_override_is_distinct_from_workbook_formula():
    result = box_hydro_coefficients(**_kwargs(4), rotation_branch_ratio=1 / 6)
    assert result["added_mass"]["CArot"]["x"] == pytest.approx(0.003030, abs=1e-6)
    assumptions = " ".join(result["assumptions"])
    assert "override" in assumptions and str(1 / 6) in assumptions
    assert "workbook formula r < 1.6" in assumptions and "label r < 1/6" in assumptions


def test_offset_inertia_uses_assumed_centroidal_reference():
    result = box_hydro_coefficients(**dict(
        _kwargs(1), length_m=3, width_m=2, height_m=1, zg_m=0.15,
    ))
    inertia = result["mass_inertia"]
    # Parallel-axis theorem (OpenStax University Physics 1, section 10.5).
    assert inertia["I_centre"]["x"] == 6 * (2**2 + 1**2) / 12
    assert inertia["I_bottom"]["x"] == pytest.approx(2.5 + 6 * 0.65**2)
    assert inertia["I_cog"] == inertia["I_bottom"]
    assert "I_centre is the assumed centroidal inertia" in " ".join(result["assumptions"])


def test_bottom_face_inertia_includes_parallel_axis_shift():
    result = box_hydro_coefficients(**dict(_kwargs(1), zg_m=0.0))
    inertia = result["mass_inertia"]
    # 6 (4² + 0.5²) / 12 at the centre, plus 6 (0.5 / 2)² at the bottom.
    assert inertia["I_centre"]["x"] == 8.125
    assert inertia["I_bottom"]["x"] == 8.5
    assert inertia["I_cog"] == inertia["I_bottom"]
    assert "I_cog is a legacy alias" in " ".join(result["assumptions"])


@pytest.mark.parametrize("field,value", [("length_m", 0.0), ("height_m", -1.0),
                                         ("perforation_pct", 51.0), ("weight_water_te", 7.0)])
def test_invalid_inputs_are_refused(field, value):
    kw = _kwargs(1)
    kw[field] = value
    with pytest.raises(ValueError):
        box_hydro_coefficients(**kw)


# DNV-RP-H103 (April 2011), free edition from DNV, read 25 Dec 2026. Values only,
# transcribed as numbers with their table locators; infinity is the workbook's 1000.
H103_B2_SQUARE_ROD_PARALLEL = ((1.0, 1.15), (1.5, 0.97), (2.0, 0.87), (2.5, 0.90),
                               (3.0, 0.93), (4.0, 0.95), (5.0, 0.95))
H103_B2_RECT_PLATE_NORMAL = ((1.0, 1.16), (5.0, 1.20), (10.0, 1.50), (1000.0, 1.90))
H103_A2_RECT_PLATE = ((1.0, 0.579), (1.25, 0.642), (1.5, 0.690), (1.59, 0.704),
                      (2.0, 0.757), (2.5, 0.801), (3.0, 0.830), (3.17, 0.840),
                      (4.0, 0.872), (5.0, 0.897), (6.25, 0.917), (8.0, 0.934),
                      (10.0, 0.947), (1000.0, 1.0))


def test_workbook_tables_match_dnv_rp_h103_2011_points():
    from digitalmodel.infrastructure.base_solvers.hydrodynamics import box_hydro_coefficients as m

    assert m.T2_PLATE_CDS == H103_B2_RECT_PLATE_NORMAL
    assert m.T3_PLATE_CA == H103_A2_RECT_PLATE
    # T1 is Table B-2 up to L/D = 5; its last point is the workbook's own extension.
    assert m.T1_PRISM_CDS[:-1] == H103_B2_SQUARE_ROD_PARALLEL
    src = m.TABLE_SOURCES
    assert src["T1"]["locator"] == "DNV-RP-H103 (April 2011) Table B-2, square rod parallel to flow"
    assert src["T1"]["workbook_extension"] == [[1000.0, 1.0]]
    assert src["T2"]["workbook_extension"] == []
    assert src["T3"]["locator"].startswith("DNV-RP-H103 (April 2011) Table A-2")


def test_references_carry_checked_h103_locators():
    result = box_hydro_coefficients(**_kwargs(1))
    text = " ".join(result["references"])
    assert "TO CONFIRM" not in text
    for locator in ("4.6.2.2", "4.6.2.4", "4.6.3.3", "4.6.4.1", "Table A-2", "Table B-2"):
        assert locator in text, locator
    # The 3D correction is stated for heave in 4.6.3.3; the workbook also applies it
    # in x and y, and that extension is said, not hidden.
    assert any("x and y" in a and "4.6.3.3" in a for a in result["assumptions"])
    assert "not established" in text  # rotational polynomials: no published source


# Input domain and edges. Every input is checked with digitalmodel.common.validate:
# a non-real type (bool, NumPy bool, None, str, complex, datetime, timedelta, masked)
# raises TypeError; NaN, an infinity or a value out of its domain raises ValueError.
NON_REAL = [True, np.bool_(False), None, "6", 6 + 0j, datetime.datetime(2026, 1, 1),
            datetime.timedelta(days=1), np.ma.masked]
FIELDS = ("weight_air_te", "weight_water_te", "length_m", "width_m", "height_m",
          "perforation_pct", "xg_m", "yg_m", "zg_m", "rotation_branch_ratio")


@pytest.mark.parametrize("field", FIELDS)
@pytest.mark.parametrize("value", NON_REAL, ids=repr)
def test_non_real_inputs_raise_type_error(field, value):
    kw = dict(_kwargs(1), **{field: value})
    with pytest.raises(TypeError, match=field):
        box_hydro_coefficients(**kw)


@pytest.mark.parametrize("field", FIELDS)
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf])
def test_non_finite_inputs_raise_value_error(field, value):
    kw = dict(_kwargs(1), **{field: value})
    with pytest.raises(ValueError, match=field):
        box_hydro_coefficients(**kw)


def test_numpy_integer_and_zero_dim_inputs_match_floats():
    kw = _kwargs(4)
    as_numpy = dict(kw, weight_air_te=np.int32(4), length_m=np.int64(2), width_m=np.int32(2),
                    height_m=np.array(1.8), perforation_pct=np.int32(0), xg_m=np.int32(0),
                    yg_m=np.float32(0.0), rotation_branch_ratio=np.float64(1.6))
    assert _flat(box_hydro_coefficients(**as_numpy)) == _flat(box_hydro_coefficients(**kw))


def test_t1_lower_edge_built_from_decimals_counts_as_on_the_table():
    # L / sqrt(W H) = 0.6 / sqrt(0.9 * 0.4) = 1 exactly; in floats it is 0.9999999999999998.
    drag = box_drag(length_m=0.6, width_m=0.9, height_m=0.4, perforation_pct=0.0)
    assert drag["CDS"]["x"] == pytest.approx(1.15, abs=1e-12)


def test_table_upper_edge_counts_as_on_the_table():
    # A ratio one ulp past the first or last table point is on that point.
    from digitalmodel.infrastructure.base_solvers.hydrodynamics import box_hydro_coefficients as m
    assert m._lookup(m.T2_PLATE_CDS, "T2", math.nextafter(1000.0, math.inf)) == 1.90
    assert m._lookup(m.T3_PLATE_CA, "T3", math.nextafter(1.0, 0.0)) == 0.579
    with pytest.raises(ValueError, match="T3"):
        m._lookup(m.T3_PLATE_CA, "T3", 0.999)


def test_perforation_on_34_and_50_counts_as_on_the_edge():
    kw = _kwargs(3)
    on_34 = box_added_mass(**dict(kw, perforation_pct=34.0))["A"]["z"]
    below_34 = box_added_mass(**dict(kw, perforation_pct=math.nextafter(34.0, 0.0)))["A"]["z"]
    assert below_34 == pytest.approx(on_34, rel=1e-12)
    on_50 = box_added_mass(**dict(kw, perforation_pct=50.0))["A"]["z"]
    above_50 = box_added_mass(**dict(kw, perforation_pct=math.nextafter(50.0, 100.0)))["A"]["z"]
    assert above_50 == pytest.approx(on_50, rel=1e-12)
    with pytest.raises(ValueError, match="perforation_pct"):
        box_added_mass(**dict(kw, perforation_pct=50.001))


def test_rotation_threshold_on_the_edge_takes_the_lower_branch():
    # Workbook P_lo(1/1.6) with the inertia scale, at and just below r = 1.6.
    for length in (1.25, math.nextafter(1.25, 2.0)):
        kw = dict(_kwargs(4), length_m=length, width_m=math.pi, height_m=1.0)
        assert box_added_mass(**kw)["CArot"]["x"] == pytest.approx(0.145402112, abs=1e-9)


def test_custom_rotation_threshold_is_strict():
    # r_x = 2 sqrt(2.606 * 0.311 / pi) / 6.095 < 1/6. Workbook P_up(r_x).
    kw = dict(_kwargs(1), length_m=6.095, width_m=2.606, height_m=0.311)
    mass = box_added_mass(**kw, rotation_branch_ratio=1 / 6)
    assert mass["CArot"]["x"] == pytest.approx(0.767475758780, abs=1e-12)

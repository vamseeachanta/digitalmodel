"""A missing or unsupported input cannot pass the hull-girder screen (#3285).

Each test is a probe from the audit. The fixture is a 100 m box barge with W
over its middle half and uniform buoyancy, so by statics the peak shear is W/4
at the quarter points and the peak sagging moment is W L/16 at midship. The
guards on numeric input are in ``test_screening_numeric_guards.py``.
"""

import copy
import math

import pytest

from digitalmodel.hull_girder_screening.workflow import router
from digitalmodel.naval_architecture.hull_girder_screening import (
    HydroStation,
    SectionElement,
    section_properties,
)
from digitalmodel.naval_architecture.hull_girder_strength import material_factor_k

W, L = 1600.0, 100.0
PEAK_BM = W * L / 16.0  # 10 000 t m, sagging
WAVE = {"beam_m": 20.0, "block_coefficient": 0.8}
SECTION = {"yield_mpa": 235.0, "approved_sm": {"deck_m3": 5.0, "keel_m3": 6.0}}


def _curve(first, second, value, x_m=(0.0, L)):
    return {"x_m": list(x_m), first: [value] * len(x_m), second: [value] * len(x_m)}


def _shear(value=1e3, **kw):
    return _curve("positive_t", "negative_t", value, **kw)


def _bending(value=2e4, **kw):
    return _curve("hogging_t_m", "sagging_t_m", value, **kw)


STILL = {"shear_force": _shear(), "bending_moment": _bending()}
TOTAL = {"total_shear_force": _shear(1e4), "total_bending_moment": _bending(2e5)}


def _run(tmp_path, *, length=L, weights=None, **changes):
    settings = {
        "length_m": length,
        "weights": {
            "lightship": [{"name": "block", "weight_t": W, "x_start_m": length / 4,
                           "x_end_m": 3 * length / 4}],
            "tanks": [], "point_weights": [], **(weights or {}),
        },
        "buoyancy": {"method": "box"},
        "allowables": STILL,
        "output_dir": str(tmp_path / "results"),
        **changes,
    }
    cfg = router({"hull_girder_screening": copy.deepcopy(settings),
                  "_config_dir_path": str(tmp_path)})
    return cfg["screening_status"], cfg["hull_girder_screening"]


def _without(mapping, key):
    return {k: v for k, v in mapping.items() if k != key}


def test_complete_case_passes_without_reasons(tmp_path):
    status, result = _run(tmp_path)
    assert (status, result["status_reasons"]) == ("pass", [])
    assert result["max_bending_utilization"] == pytest.approx(PEAK_BM / 2e4, rel=1e-3)
    assert result["demand_scope"] == "still water"
    status, result = _run(tmp_path, wave_loads=WAVE, allowables={**STILL, **TOTAL},
                          section_modulus=SECTION)
    assert (status, result["status_reasons"]) == ("pass", [])
    assert result["demand_scope"] == "still water and S11 wave"


@pytest.mark.parametrize("allowables, missing", [  # H01
    (None, ["shear_force", "bending_moment"]),
    (_without(STILL, "bending_moment"), ["bending_moment"]),
    (_without(STILL, "shear_force"), ["shear_force"]),
])
def test_missing_allowable_is_not_a_pass(tmp_path, allowables, missing):
    status, result = _run(tmp_path, allowables=allowables)
    assert status == "not_evaluated"
    assert result["status_reasons"] == [
        f"allowables.{key} is not supplied" for key in missing]
    assert all(row["status"] == "no-allowable" for row in result["utilization"])


@pytest.mark.parametrize("missing", list(TOTAL))  # H01
def test_wave_case_needs_both_total_allowables(tmp_path, missing):
    status, result = _run(tmp_path, wave_loads=WAVE,
                          allowables={**STILL, **_without(TOTAL, missing)})
    assert status == "not_evaluated"
    assert result["status_reasons"] == [f"allowables.{missing} is not supplied"]


def test_failed_check_governs_over_a_missing_one(tmp_path):  # H01
    status, result = _run(tmp_path, allowables={"bending_moment": _bending(5e3)})
    assert status == "fail"
    assert "bending utilization 2.0" in result["status_reasons"][0]
    assert "allowables.shear_force is not supplied" in result["status_reasons"]


def test_peak_between_reporting_frames_fails(tmp_path):  # H02
    ends = [{"name": "AP", "x_m": 0.0}, {"name": "FP", "x_m": L}]
    status, result = _run(tmp_path, frames=ends, allowables={
        **STILL, "bending_moment": _bending(1.0)})
    assert [row["status"] for row in result["utilization"]] == ["pass", "pass"]
    assert status == "fail"
    assert result["max_bending_utilization"] == pytest.approx(PEAK_BM, rel=1e-3)
    assert result["x_max_bending_utilization_m"] == pytest.approx(L / 2)


def test_default_frames_do_not_hide_the_shear_peak(tmp_path):  # H02
    # Knots at the ends and midship only, where the shear is zero by symmetry.
    x_m = (0.0, 50.0, L)
    status, result = _run(tmp_path, allowables={
        "shear_force": _shear(300.0, x_m=x_m), "bending_moment": _bending(x_m=x_m)})
    assert status == "fail"
    assert result["max_shear_utilization"] == pytest.approx(W / 4 / 300.0, rel=1e-2)


def test_allowable_knot_between_stations_is_assessed(tmp_path):  # H02
    # 10 m stations; the allowable dips only at x = 45 m, between two of them.
    dip = {"x_m": [0.0, 44.0, 45.0, 46.0, L], "hogging_t_m": [2e4] * 5,
           "sagging_t_m": [2e4, 2e4, 1e3, 2e4, 2e4]}
    status, result = _run(tmp_path, n_stations=11,
                          allowables={**STILL, "bending_moment": dip})
    assert status == "fail"
    assert result["x_max_bending_utilization_m"] == 45.0


def test_wave_total_peak_between_frames_fails(tmp_path):  # H02
    status, result = _run(
        tmp_path, frames=[{"name": "AP", "x_m": 0.0}], wave_loads=WAVE,
        allowables={**STILL, **TOTAL, "total_bending_moment": _bending(1e3)})
    assert status == "fail"
    assert "total bending utilization" in result["status_reasons"][0]


def test_allowable_must_cover_the_hull(tmp_path):  # H02
    status, result = _run(tmp_path, allowables={
        **STILL, "bending_moment": _bending(x_m=(20.0, 80.0))})
    assert status == "not_evaluated"
    assert result["status_reasons"] == [
        "allowables.bending_moment covers 20 to 80 m of the hull, 0 to 100 m"]


@pytest.mark.parametrize("group", ["tanks", "point_weights"])  # H05
def test_undeclared_load_group_is_not_a_pass(tmp_path, group):
    status, result = _run(tmp_path, weights={group: None})
    assert status == "not_evaluated"
    assert result["status_reasons"] == [
        f"weights.{group} is not declared; give its loads, or [] for none"]


def test_misspelled_load_group_is_refused(tmp_path):  # H05
    tank = {"name": "wb", "weight_t": 500.0, "x_start_m": 0.0, "x_end_m": 20.0}
    with pytest.raises(ValueError, match=r"unknown groups \['tank'\]"):
        _run(tmp_path, weights={"tank": [tank]})


def test_missing_keel_modulus_is_not_a_pass(tmp_path):  # H11
    status, result = _run(tmp_path, section_modulus={
        "yield_mpa": 235.0, "approved_sm": {"deck_m3": 5.0}})
    assert {row["location"] for row in result["section_modulus"]} == {"deck"}
    assert status == "not_evaluated"
    assert "keel_m3 is not supplied" in result["status_reasons"][0]


def test_section_depth_is_required():  # H14
    elements = [SectionElement("bottom", 1.0, 10.0), SectionElement("deck", 9.0, 1.0)]
    # z_na = 19/11 m and I = 640/11 m4: 7.03 m3 to a 10 m deck, 8.0 m3 to the centroid.
    for depth in (None, math.nan, math.inf, 0.0, -1.0):
        with pytest.raises(ValueError, match="depth_m is required"):
            section_properties(elements, depth_m=depth)
    assert section_properties(elements, 10.0)["sm_deck_m3"] == pytest.approx(640.0 / 91.0)
    # A depth below the top element cannot raise the modulus above its 8.0 m3.
    assert section_properties(elements, 5.0)["sm_deck_m3"] == pytest.approx(8.0)


@pytest.mark.parametrize("key, field", [  # H17
    ("bending_moment", "sagging_t_m"), ("bending_moment", "hogging_t_m"),
    ("shear_force", "negative_t"), ("shear_force", "positive_t"),
])
def test_one_sided_allowable_is_not_mirrored(tmp_path, key, field):
    one_sided = _without(STILL[key], field)
    with pytest.raises(ValueError, match=f"allowables.{key}.{field} is required"):
        _run(tmp_path, allowables={**STILL, key: one_sided})
    with pytest.raises(ValueError, match="must be true or false"):
        _run(tmp_path, allowables={**STILL, key: {**one_sided, "symmetric": "yes"}})
    declared = {**one_sided, "symmetric": True}
    assert _run(tmp_path, allowables={**STILL, key: declared})[0] == "pass"
    with pytest.raises(ValueError, match="symmetric applies only"):
        _run(tmp_path, allowables={**STILL, key: {**STILL[key], "symmetric": True}})


@pytest.mark.parametrize("length, status", [  # H18
    (80.0, "not_evaluated"), (90.0, "pass"), (500.0, "pass"), (501.0, "not_evaluated"),
])
def test_rule_wave_outside_its_length_range_is_not_a_pass(tmp_path, length, status):
    ends = (0.0, length)
    actual, result = _run(
        tmp_path, length=length, wave_loads=WAVE,
        allowables={"shear_force": _shear(1e6, x_m=ends),
                    "bending_moment": _bending(1e8, x_m=ends),
                    "total_shear_force": _shear(1e6, x_m=ends),
                    "total_bending_moment": _bending(1e8, x_m=ends)})
    assert actual == status
    assert ("applicability range" in " ".join(result["status_reasons"])) == (status != "pass")


@pytest.mark.parametrize("value", [True, "0.8"])
@pytest.mark.parametrize("section", [False, True])
def test_wave_inputs_reach_validation_without_coercion(tmp_path, value, section):
    wave = {**WAVE, "block_coefficient": value}
    settings = ({"section_modulus": {**SECTION, "wave": wave}} if section
                else {"wave_loads": wave, "allowables": {**STILL, **TOTAL}})
    with pytest.raises(ValueError, match="block_coefficient"):
        _run(tmp_path, **settings)


def test_section_wave_block_has_the_same_length_range(tmp_path):  # H18
    status, result = _run(tmp_path, section_modulus={
        **SECTION, "wave": {**WAVE, "length_m": 80.0}})
    assert status == "not_evaluated"
    assert "L = 80 m is outside" in result["status_reasons"][0]


@pytest.mark.parametrize("yield_mpa, k", [  # H19
    (235.0, 1.00), (300.0, 1.00), (314.9, 1.00), (315.0, 0.78), (345.0, 0.78),
    (355.0, 0.72), (360.0, 0.72), (390.0, 0.68),
])
def test_yield_never_takes_a_stronger_grade(yield_mpa, k):
    assert material_factor_k(yield_mpa) == k


@pytest.mark.parametrize("yield_mpa", [1.0, 234.9, 460, 500, math.nan, math.inf])  # H19
def test_unsupported_yield_is_refused(tmp_path, yield_mpa):
    with pytest.raises(ValueError, match="yield_mpa must be finite"):
        material_factor_k(yield_mpa)
    with pytest.raises(ValueError, match="yield_mpa must be finite"):
        _run(tmp_path, section_modulus={**SECTION, "yield_mpa": yield_mpa})


@pytest.mark.parametrize("values", [
    (math.nan, (0.0, 5.0), (0.0, 90.0)), (0.0, (0.0, math.nan), (0.0, 90.0)),
    (0.0, (0.0, 5.0), (0.0, math.inf)),
])
def test_hydrostatic_station_values_are_finite(values):
    with pytest.raises(ValueError, match="values must be finite"):
        HydroStation(*values)


@pytest.mark.parametrize("density", [0.0, -1.0, math.nan, math.inf])
def test_water_density_is_positive(tmp_path, density):
    station = {"drafts_m": [0.0, 10.0], "areas_m2": [0.0, 200.0]}
    buoyancy = {"method": "hydrostatics_table",
                "stations": [{"x_m": 0.0, **station}, {"x_m": L, **station}]}
    assert _run(tmp_path, buoyancy=buoyancy)[0] == "pass"
    with pytest.raises(ValueError, match="water_density_t_m3 must be finite"):
        _run(tmp_path, buoyancy=buoyancy, water_density_t_m3=density)

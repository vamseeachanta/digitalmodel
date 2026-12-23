"""Numeric guards in the stability and hull-girder screens (#3284, #3285).

Each case is a probe from the audit: the input used to remove a limit or a load
and so produce a pass. Values are arithmetic fixtures, not a design basis.
"""

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.hull_girder_screening.workflow import router as hull_girder
from digitalmodel.naval_architecture.damage_stability_screening import (
    DamageCriteria,
    DirectDamageCondition,
    damage_gz_analysis,
)
from digitalmodel.naval_architecture.hull_girder_screening import (
    DistributedWeight,
    PointWeight,
    SectionElement,
    buoyancy_direct,
)
from digitalmodel.naval_architecture.hull_girder_strength import (
    bending_stress_mpa,
    wave_bending_moment,
)
from digitalmodel.naval_architecture.vessel_stability_screening import (
    Citation,
    CraneHeelingCase,
    GZCurve,
    ImoIntactCriteria,
    LiftingCriteria,
    WeatherCriterion,
    imo_intact_criteria,
    lifting_check,
    max_kg_screening,
    weather_criterion_cfr_170_170,
)
from digitalmodel.vessel_stability_screening.workflow import _citation, _limit_angle

NONFINITE = (math.nan, math.inf, -math.inf)
NOT_POSITIVE = (0.0, -1.0, *NONFINITE)
CITE = Citation("Synthetic basis", "2026", "1")
HEEL = (0.0, 10.0, 20.0, 30.0, 40.0)
CURVE = GZCurve(heel_deg=HEEL, gz_m=tuple(math.sin(math.radians(a)) for a in HEEL))
LIFT = CraneHeelingCase(name="lift", heeling_moment_t_m=100.0)
LIFTING = LiftingCriteria(max_equilibrium_heel_deg=5.0, citation=CITE)
WEATHER = WeatherCriterion(0.05, 100.0, 5.0, CITE)


# -- stability (#3284) ---------------------------------------------------------


@pytest.mark.parametrize("angle", NOT_POSITIVE)  # S08, S09
def test_supplied_limit_angles_are_never_ignored(angle):
    with pytest.raises(ValueError, match="downflooding_angle_deg"):
        imo_intact_criteria(CURVE, 1.0, downflooding_angle_deg=angle)
    with pytest.raises(ValueError, match="half_freeboard_immersion_deg"):
        weather_criterion_cfr_170_170(
            WEATHER, 1000.0, 1.0, half_freeboard_immersion_deg=angle
        )
    for name in ("downflooding_angle_deg", "deck_edge_immersion_deg"):
        with pytest.raises(ValueError, match=name):
            lifting_check(CURVE, LIFT, 1000.0, LIFTING, **{name: angle})


def test_half_freeboard_angle_still_governs_when_it_is_lower():
    free = weather_criterion_cfr_170_170(WEATHER, 1000.0, 1.0)
    limited = weather_criterion_cfr_170_170(
        WEATHER, 1000.0, 1.0, half_freeboard_immersion_deg=7.0
    )
    # GM required varies as 1 / tan(heel); the weather default is 14 deg.
    ratio = math.tan(math.radians(14.0)) / math.tan(math.radians(7.0))
    assert limited.required == pytest.approx(free.required * ratio, rel=1e-12)


def test_nan_damage_limit_does_not_hide_the_lower_one():  # S08
    with pytest.raises(ValueError, match="downflooding_angle_deg must be finite"):
        _limit_angle({"downflooding_angle_deg": math.nan, "margin_line_immersion_deg": 12.0}, None)
    assert _limit_angle({"margin_line_immersion_deg": 12.0}, 30.0) == 12.0


@pytest.mark.parametrize("value", NOT_POSITIVE)  # S10
@pytest.mark.parametrize("name", ["area_0_30_min_m_rad", "gz_30_min_m", "gm0_min_m"])
def test_intact_threshold_domain(name, value):
    with pytest.raises(ValueError, match=name):
        ImoIntactCriteria(**{name: value})


@pytest.mark.parametrize("changes", [  # S12
    {"max_equilibrium_heel_deg": math.inf}, {"max_equilibrium_heel_deg": 90.0},
    {"max_equilibrium_heel_deg": math.nan}, {"residual_area_ratio_min": math.nan},
    {"residual_area_ratio_min": math.inf}, {"residual_range_limit_deg": math.inf},
    {"residual_range_limit_deg": math.nan},
])
def test_lifting_threshold_domain(changes):
    with pytest.raises(ValueError, match=next(iter(changes))):
        replace(LIFTING, **changes)


@pytest.mark.parametrize("tolerance", NOT_POSITIVE)  # S16
def test_max_kg_tolerance_domain(tolerance):
    with pytest.raises(ValueError, match="tolerance_m"):
        max_kg_screening(list(HEEL), [0.0, 1.0, 2.0, 3.0, 4.0], 5.0, 1000.0, tolerance_m=tolerance)


def test_max_kg_bisection_ends_below_float_resolution():  # S16
    # KN = 5 sin(phi) gives GZ = (5 - KG) sin(phi) and GM = 5 - KG.
    kn = [5.0 * math.sin(math.radians(angle)) for angle in HEEL]
    coarse, fine = (
        {row.key: row.kg_limit_m for row in
         max_kg_screening(list(HEEL), kn, 5.0, 1000.0, tolerance_m=tolerance)}
        for tolerance in (1e-6, 1e-300)
    )
    gm_rows = [key for key in fine if "gm0" in key]
    assert len(gm_rows) == 1
    assert fine[gm_rows[0]] == pytest.approx(5.0 - ImoIntactCriteria().gm0_min_m, abs=1e-12)
    assert coarse == pytest.approx(fine, abs=1e-5)


@pytest.mark.parametrize("value", NONFINITE)  # S20
@pytest.mark.parametrize("name", [
    "displacement_t", "transverse_moment_t_m", "wind_heeling_arm_m", "limit_angle_deg",
    "static_heel_deg",
])
def test_damage_analysis_loads_are_finite(name, value):
    with pytest.raises(ValueError, match=f"{name} must be finite"):
        damage_gz_analysis(CURVE, **{"displacement_t": 1000.0, name: value})


@pytest.mark.parametrize("value", NONFINITE)  # S24
@pytest.mark.parametrize("name", [
    "displacement_t", "gm_fluid_m", "heel_deg", "trim_m", "kg_fluid_m", "draft_m",
])
def test_direct_damaged_condition_is_finite(name, value):
    with pytest.raises(ValueError, match=f"{name} must be finite"):
        DirectDamageCondition(**{"displacement_t": 1000.0, "gm_fluid_m": 1.0, name: value})


@pytest.mark.parametrize("value", NOT_POSITIVE)  # S25
def test_damage_gm_threshold_cannot_accept_negative_stability(value):
    with pytest.raises(ValueError, match="damage criteria"):
        DamageCriteria(citation=CITE, min_gm_m=value)


@pytest.mark.parametrize("name", ["standard", "edition", "clause"])  # S26
def test_null_citation_field_is_not_the_text_none(name):
    raw = {"standard": "Synthetic basis", "edition": "2026", "clause": "1", name: None}
    with pytest.raises(ValueError, match=f"citation.{name}"):
        _citation(raw, "criteria")
    with pytest.raises(ValueError, match=f"citation.{name}"):
        Citation(**raw)


# -- hull girder (#3285) -------------------------------------------------------


def _hull(tmp_path, **changes):
    return hull_girder({"hull_girder_screening": {
        "length_m": 100.0,
        "weights": {"lightship": [
            {"name": "hull", "weight_t": 1000.0, "x_start_m": 0.0, "x_end_m": 100.0}],
            "tanks": [], "point_weights": []},
        "buoyancy": {"method": "box"},
        "allowables": {
            "shear_force": {"x_m": [0.0, 100.0], "positive_t": [500.0, 500.0],
                            "negative_t": [500.0, 500.0]},
            "bending_moment": {"x_m": [0.0, 100.0], "hogging_t_m": [9000.0, 9000.0],
                               "sagging_t_m": [9000.0, 9000.0]},
        },
        "output_dir": str(tmp_path / "results"), **changes,
    }, "_config_dir_path": str(tmp_path)})


def _refused(tmp_path, message, **changes):
    with pytest.raises(ValueError, match=message):
        _hull(tmp_path, **changes)
    assert not (tmp_path / "results").exists()


def test_complete_hull_case_still_runs(tmp_path):
    section = {"yield_mpa": 235.0, "approved_sm": {"deck_m3": 5.0, "keel_m3": 6.0}}
    assert _hull(tmp_path, section_modulus=section)["screening_status"] == "pass"


@pytest.mark.parametrize("limit", NOT_POSITIVE)  # H04
def test_utilisation_limit(tmp_path, limit):
    _refused(tmp_path, "utilization_limit", utilization_limit=limit)


@pytest.mark.parametrize("value", NONFINITE)  # H06, H07
def test_weight_geometry_is_finite(value):
    for name in ("weight_t", "x_start_m", "x_end_m", "lcg_m"):
        with pytest.raises(ValueError, match=f"{name} must be finite"):
            DistributedWeight(**{"name": "a", "weight_t": 1.0, "x_start_m": 0.0, "x_end_m": 9.0,
                                 name: value})
    for name in ("weight_t", "x_m", "extent_m"):
        with pytest.raises(ValueError, match=f"{name} must be finite"):
            PointWeight(**{"name": "a", "weight_t": 1.0, "x_m": 1.0, name: value})


@pytest.mark.parametrize("extent", [0.0, -1.0])  # H07
def test_point_weight_extent_is_positive(extent):
    with pytest.raises(ValueError, match="extent_m must be positive"):
        PointWeight("a", 1.0, 1.0, extent)


@pytest.mark.parametrize("positions, values, message", [  # H08
    ([0.0, 50.0], [1.0, 1.0], "cover the whole hull"),
    ([10.0, 100.0], [1.0, 1.0], "cover the whole hull"),
    ([0.0, 60.0, 50.0, 100.0], [1.0] * 4, "must ascend"),
    ([0.0, 100.0], [1.0, math.nan], "must be finite"),
    ([0.0, math.inf], [1.0, 1.0], "must be finite"),
])
def test_direct_buoyancy_table(positions, values, message):
    grid = np.linspace(0.0, 100.0, 11)
    with pytest.raises(ValueError, match=message):
        buoyancy_direct(grid, np.array(positions), np.array(values))
    curve, _ = buoyancy_direct(grid, np.array([0.0, 100.0]), np.array([2.0, 4.0]))
    assert curve[5] == pytest.approx(3.0)


@pytest.mark.parametrize("tolerance", [*NOT_POSITIVE, 1.0])  # H09
def test_closure_tolerance(tmp_path, tolerance):
    _refused(tmp_path, "closure_tolerance",
             buoyancy={"method": "box", "closure_tolerance": tolerance})


@pytest.mark.parametrize("modulus", NOT_POSITIVE)  # H10
def test_section_modulus_is_positive(tmp_path, modulus):
    with pytest.raises(ValueError, match="section_modulus_m3"):
        bending_stress_mpa(1000.0, modulus)
    for key in ("deck_m3", "keel_m3"):
        _refused(tmp_path, f"approved_sm.{key}", section_modulus={
            "yield_mpa": 235.0, "approved_sm": {"deck_m3": 5.0, "keel_m3": 6.0, key: modulus}})


def test_empty_wave_block_does_not_drop_the_wave_load(tmp_path):  # H12
    section = {"yield_mpa": 235.0, "approved_sm": {"deck_m3": 5.0, "keel_m3": 6.0}}
    _refused(tmp_path, "section_modulus.wave", section_modulus={**section, "wave": {}},
             wave_loads={"beam_m": 20.0, "block_coefficient": 0.8})


@pytest.mark.parametrize("value", NOT_POSITIVE)  # H13
@pytest.mark.parametrize("name", ["length_m", "beam_m", "block_coefficient"])
def test_wave_moment_inputs(name, value):
    valid = {"length_m": 200.0, "beam_m": 30.0, "block_coefficient": 0.8}
    assert wave_bending_moment(**valid).hogging_kn_m > 0.0
    with pytest.raises(ValueError, match=name):
        wave_bending_moment(**{**valid, name: value})


@pytest.mark.parametrize("values", [  # H15
    (1.0, 0.0, 0.0), (1.0, math.inf, 0.0), (1.0, 1.0, -1.0), (math.nan, 1.0, 0.0),
])
def test_section_element_values(values):
    with pytest.raises(ValueError, match="'bad'"):
        SectionElement("bad", *values)


def test_two_negative_strake_dimensions_do_not_cancel():  # H15
    for build in (SectionElement.horizontal, SectionElement.vertical):
        with pytest.raises(ValueError, match="strake dimensions"):
            build("bad", -1.0, -0.01, 2.0)


@pytest.mark.parametrize("extra", [  # H16
    {"area_m2": 1.0, "breadth_m": 10.0, "thickness_m": 0.02},
    {"area_m2": 1.0, "thickness_m": 0.02},
    {"breadth_m": 10.0, "height_m": 5.0, "thickness_m": 0.02},
])
def test_one_geometry_per_element(tmp_path, extra):
    _refused(tmp_path, "one geometry", section_modulus={
        "yield_mpa": 235.0, "scantlings": {"elements": [{"name": "deck", "z_m": 10.0, **extra}]}})

"""Dynamic power cable case generator (#7296, slice 1).

Spot values are COREWIND D3.1 (2020) Table 3.3-2, p. 27, as transcribed in
data/cross_sections/power_cable_source_catalogue.yaml.
"""

import math
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.marine_analysis.catenary.simplified import SimplifiedCatenarySolver
from digitalmodel.subsea.umbilicals.cable_cases import (
    CASE_SCHEMA,
    DEFAULT_CATALOGUE,
    GRAVITY_M_S2,
    dynamic_cable_sets,
    evaluate_case,
    expand_cases,
)

ROOT = Path(__file__).resolve().parents[3]


def _matrix():
    return expand_cases(water_depths_m=[100.0, 200.0, 300.0],
                        horizontal_tensions_n=[10e3, 20e3, 40e3])


def test_catalogue_is_the_default():
    assert DEFAULT_CATALOGUE == ROOT / "data" / "cross_sections" / "power_cable_source_catalogue.yaml"


def test_spot_values_match_the_cited_table():
    sets = {row["conductor_mm2"]: row for row in dynamic_cable_sets()}
    assert sorted(sets) == [150, 800]
    small, large = sets[150], sets[800]
    assert small["outer_diameter_m"] == pytest.approx(0.146)
    assert small["mass_in_air_kg_m"] == 36.5
    assert small["mass_in_seawater_kg_m"] == 22.4
    assert small["axial_stiffness_n"] == pytest.approx(439e6)
    assert small["working_load_limit_n"] == pytest.approx(125e3)
    assert large["outer_diameter_m"] == pytest.approx(0.192)
    assert large["working_load_limit_n"] == pytest.approx(155e3)
    assert small["source"] == "COREWIND D3.1 (2020), Table 3.3-2, p. 27"


def test_a_catalogue_that_breaks_its_schema_is_refused(tmp_path):
    text = DEFAULT_CATALOGUE.read_text(encoding="utf-8")
    bad = tmp_path / DEFAULT_CATALOGUE.name
    bad.write_text(text.replace("value: 22.4", "value: -22.4", 1), encoding="utf-8")
    (tmp_path / "power_cable_source_catalogue.schema.json").write_text(
        DEFAULT_CATALOGUE.with_suffix(".schema.json").read_text(encoding="utf-8"),
        encoding="utf-8")
    with pytest.raises(ValueError):
        dynamic_cable_sets(bad)


def test_worked_matrix_has_18_cases_with_the_neutral_keys():
    cases = _matrix()
    assert len(cases) == 2 * 3 * 3 == 18
    assert len({case["case_id"] for case in cases}) == 18
    assert all(tuple(case) == CASE_SCHEMA for case in cases)
    assert all(case["status"] == "incomplete" for case in cases)
    assert cases[0]["case_id"] == "c150-d100-h10"


def test_evaluation_matches_the_closed_form_catenary():
    case = _matrix()[-1]  # 800 mm2, 300 m, 40 kN
    result = evaluate_case(case)
    w = 45.4 * GRAVITY_M_S2
    top = 40e3 + w * 300.0
    reference = SimplifiedCatenarySolver().solve_from_force(top, w, 300.0)
    assert result["top_tension_n"] == pytest.approx(top)
    assert result["suspended_length_m"] == pytest.approx(reference.arc_length)
    assert result["horizontal_span_m"] == pytest.approx(reference.horizontal_distance)
    # s = sqrt(d (d + 2 H / w)), touchdown horizontal.
    assert result["suspended_length_m"] == pytest.approx(math.sqrt(300.0 * (300.0 + 2 * 40e3 / w)))
    assert result["top_angle_from_vertical_deg"] == pytest.approx(
        math.degrees(math.atan2(40e3, w * reference.arc_length)))
    # 173.6 kN against the 155 kN terminated axial working load limit.
    assert result["wll_ratio"] == pytest.approx(top / 155e3)
    assert result["within_wll"] is False
    assert any("bending stiffness" in gap for gap in result["gaps"])


def test_top_tension_rises_with_depth_and_horizontal_tension():
    tension = {}
    for case in _matrix():
        key = (case["geometry"]["conductor_mm2"], case["environment"]["water_depth_m"],
               case["load_case"]["horizontal_tension_n"])
        tension[key] = evaluate_case(case)["top_tension_n"]
    for size in (150, 800):
        for depth in (100.0, 200.0, 300.0):
            row = [tension[(size, depth, h)] for h in (10e3, 20e3, 40e3)]
            assert row == sorted(row)
        for h in (10e3, 20e3, 40e3):
            column = [tension[(size, d, h)] for d in (100.0, 200.0, 300.0)]
            assert column == sorted(column)


@pytest.mark.parametrize("bad", [
    {"water_depths_m": []},
    {"water_depths_m": [0.0]},
    {"horizontal_tensions_n": [True]},
    {"conductors_mm2": [300]},
])
def test_bad_inputs_are_refused(bad):
    kwargs = dict(water_depths_m=[100.0], horizontal_tensions_n=[10e3])
    kwargs.update(bad)
    with pytest.raises(ValueError):
        expand_cases(**kwargs)


@pytest.mark.parametrize("limit", [-125000, 0, True, float("inf")])
def test_working_load_limit_must_be_positive_and_finite(limit):
    from digitalmodel.subsea.umbilicals.cable_cases import evaluate_case

    with pytest.raises((TypeError, ValueError), match="working_load_limit"):
        evaluate_case({"case_id": "synthetic", "method": "static",
                       "environment": {"water_depth_m": 500},
                       "load_case": {"horizontal_tension_n": 20000},
                       "material": {"mass_in_seawater_kg_m": 22.4},
                       "criteria": {"working_load_limit_n": limit}})


@pytest.mark.parametrize("section,key", [
    ("load_case", "horizontal_tension_n"), ("material", "mass_in_seawater_kg_m"),
    ("environment", "water_depth_m"),
])
def test_boolean_cannot_clear_an_overload(section, key):
    case = _matrix()[-1]
    case[section][key] = True
    with pytest.raises((TypeError, ValueError), match=key):
        evaluate_case(case)


@pytest.mark.parametrize("field,bad,match", [
    ("limit", math.inf, "working_load_limit"), ("limit", math.nan, "working_load_limit"),
    ("conductor_mm2", math.inf, "conductor_mm2"), ("source_id", 16, "source_id.*16"),
])
def test_catalogue_rejects_nonfinite_values_or_unknown_source(tmp_path, field, bad, match):
    path = tmp_path / DEFAULT_CATALOGUE.name
    shutil.copy(DEFAULT_CATALOGUE.with_suffix(".schema.json"), tmp_path)
    data = yaml.safe_load(DEFAULT_CATALOGUE.read_text(encoding="utf-8"))
    row = data["dynamic_cable_66kv"]["property_sets"][1]
    if field == "limit":
        row["properties"]["terminated_axial_working_load_limit"]["value"] = bad
    else:
        row[field] = bad
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match=match):
        dynamic_cable_sets(path)


def test_case_ids_cannot_hide_an_overload():
    # COREWIND 800 mm² at 300 m, just above and below the 155 kN limit.
    with pytest.raises(ValueError, match="case_id"):
        expand_cases(conductors_mm2=[800], water_depths_m=[300],
                     horizontal_tensions_n=[21433.44, 21433.42])

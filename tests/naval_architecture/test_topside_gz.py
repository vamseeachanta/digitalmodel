"""Righting arm by direct integration of the heeled section (#4704).

Closed forms: the wall-sided formula for a box barge up to deck-edge
immersion, a box heeled 90 degrees worked by hand, and a circular section
whose GZ is (z_centre - KG) sin(phi) at every angle.
"""

from math import atan, degrees, radians, sin, tan
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.hull_library.parametric_form import (
    MonohullFormParameters,
)
from digitalmodel.naval_architecture.topside_gz import (
    SectionStability,
    box_section,
    circle_section,
    topside_case,
    topside_kg_shift,
    topside_section,
    topside_study,
)

STUDY = (
    Path(__file__).resolve().parents[2]
    / "examples/naval_architecture/topside_study.yml"
)

# Box: B 20 m, D 10 m, T 6 m, KG 7 m.
# KB = 3, BM = B^2 / (12 T) = 400 / 72 = 5.5556, GM = 3 + 5.5556 - 7 = 1.5556 m.
# Deck edge immerses at atan((D - T) / (B / 2)) = atan(0.4) = 21.801 deg.
BOX = SectionStability(box_section(20.0, 10.0), 6.0, 7.0)


def test_box_upright_properties():
    assert BOX.immersed_area_m2 == pytest.approx(120.0)
    assert (BOX.kb_m, BOX.bm_m, BOX.gm_m) == pytest.approx(
        (3.0, 400 / 72, 400 / 72 - 4)
    )


@pytest.mark.parametrize("heel", [1, 5, 10, 15, 20, 21.5])
def test_box_matches_wall_sided_formula_before_deck_immersion(heel):
    phi = radians(heel)
    expected = sin(phi) * (BOX.gm_m + 0.5 * BOX.bm_m * tan(phi) ** 2)
    assert BOX.state(heel).gz_m == pytest.approx(expected, rel=1e-9)


def test_box_departs_from_wall_sided_formula_after_deck_immersion():
    phi = radians(30)
    wall_sided = sin(phi) * (BOX.gm_m + 0.5 * BOX.bm_m * tan(phi) ** 2)
    assert BOX.state(30).gz_m < 0.8 * wall_sided


def test_box_deck_edge_immersion_angle():
    assert BOX.immersion_angle((10.0, 10.0), range(0, 91)) == pytest.approx(
        degrees(atan(0.4)), abs=1e-6
    )


def test_box_heeled_90_degrees_by_hand():
    # On its side the box is 10 m wide (keel line to deck) and 20 m high.
    # 120 m2 immersed over 10 m width puts the waterline 12 m above the low
    # side, 2 m above the old centreline. The immersed centroid is 5 m from
    # the keel line and G is 7 m from it, so GZ = 5 - 7 = -2.0 m.
    state = BOX.state(90)
    assert state.gz_m == pytest.approx(-2.0, abs=1e-9)
    assert state.waterline_m == pytest.approx(2.0, abs=1e-9)


@pytest.mark.parametrize("heel", [5, 30, 60, 90, 135, 180])
def test_circle_gz_is_metacentric_at_every_angle(heel):
    # R 5 m, centre 5 m above the keel, half immersed, KG 3 m: GZ = 2 sin(phi).
    circle = SectionStability(circle_section(5.0), 5.0, 3.0)
    assert circle.gm_m == pytest.approx(2.0, rel=1e-5)
    assert circle.state(heel).gz_m == pytest.approx(2 * sin(radians(heel)), abs=1e-5)


def _hull():
    return MonohullFormParameters(
        length_bp=120, beam=20, draft=6.5, depth=12, cb=0.7, bilge_radius_fraction=0.2
    )


def test_topside_angle_leaves_the_underwater_form_unchanged():
    hull = _hull()
    upright = [
        SectionStability(topside_section(hull, t), 6.5, 8.0) for t in (-10, 0, 20)
    ]
    areas = {round(s.immersed_area_m2, 9) for s in upright}
    gms = {round(s.gm_m, 9) for s in upright}
    assert len(areas) == len(gms) == 1


def test_vertical_topside_deck_and_immersion_angle():
    case = topside_case(_hull(), 0.0, 8.0, range(0, 91))
    assert case["deck_breadth_m"] == pytest.approx(20.0)
    # Deck edge (10, 12) on a 20 m wall-sided topside, 5.5 m freeboard: the
    # wall-sided waterline stays through the centreline, so immersion is at
    # atan(5.5 / 10) = 28.811 deg; the curved bilge moves it slightly.
    assert case["deck_edge_immersion_deg"] == pytest.approx(
        degrees(atan(0.55)), abs=0.1
    )


def test_tumblehome_deck_breadth_and_flare_order():
    hull = _hull()
    tumble = topside_case(hull, -10.0, 8.0, range(0, 91))
    flare = topside_case(hull, 20.0, 8.0, range(0, 91))
    # 20 + 2 x 5.5 x tan(-10 deg) = 18.060 m; 20 + 2 x 5.5 x tan(20 deg) = 24.004 m
    assert tumble["deck_breadth_m"] == pytest.approx(20 + 11 * tan(radians(-10)))
    assert flare["deck_breadth_m"] == pytest.approx(20 + 11 * tan(radians(20)))
    assert flare["max_gz_m"] > tumble["max_gz_m"]
    assert flare["deck_edge_immersion_deg"] < tumble["deck_edge_immersion_deg"]


def test_criteria_without_downflooding_angle_give_no_pass():
    case = topside_case(_hull(), 0.0, 8.0, range(0, 91))
    criteria = case["imo_part_a_2_2"]
    assert criteria["status"] == "not_evaluated"
    assert all(row["status"] != "pass" for row in criteria["criteria"][:-1])


def test_kg_shift_hand_value():
    hull = _hull()
    # Per metre: flare 20 deg adds side 2 x 5.5 x (1/cos 20 - 1) = 0.70590 m2 at
    # z 9.25 m and deck 2 x 5.5 x tan 20 = 4.00367 m2 at z 12 m. With 0.1 t/m2
    # and displacement 1.025 x A per metre, KG rises by the moment over it.
    area = SectionStability(topside_section(hull, 0.0), 6.5, 8.0).immersed_area_m2
    side, deck = 11 * (1 / np.cos(radians(20)) - 1), 11 * tan(radians(20))
    expected = 8.0 + (0.1 * side * (9.25 - 8.0) + 0.1 * deck * 4.0) / (1.025 * area)
    assert topside_kg_shift(
        hull, 20.0, 8.0, side_mass_t_per_m2=0.1, deck_mass_t_per_m2=0.1
    ) == pytest.approx(expected)
    assert topside_kg_shift(
        hull, 0.0, 8.0, side_mass_t_per_m2=0.1, deck_mass_t_per_m2=0.1
    ) == pytest.approx(8.0)


@pytest.mark.parametrize(
    "kwargs, message",
    [
        ({"topside_deg": 50.0}, "within"),
        ({"topside_deg": float("nan")}, "finite"),
    ],
)
def test_invalid_topside_angles_are_refused(kwargs, message):
    with pytest.raises(ValueError, match=message):
        topside_section(_hull(), **kwargs)


def test_study_yaml_reproduces_both_sets():
    config = yaml.safe_load(STUDY.read_text(encoding="utf-8"))
    result = topside_study(config)
    assert [c["topside_deg"] for c in result["equal_kg"]] == config["topside_deg"]
    assert len(result["adjusted_kg"]) == len(config["topside_deg"])
    assert all(len(c["gz_m"]) == 91 for c in result["equal_kg"])
    flat = next(c for c in result["adjusted_kg"] if c["topside_deg"] == 0)
    assert flat["kg_m"] == pytest.approx(8.0)


def _run_script(config, tmp_path):
    import importlib.util

    script = STUDY.with_suffix(".py")
    spec = importlib.util.spec_from_file_location("topside_study_script", script)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    study = tmp_path / "study.yml"
    study.write_text(yaml.safe_dump(config), encoding="utf-8")
    module.main(study, tmp_path / "out")
    return (tmp_path / "out" / "topside-study-tables.md").read_text(encoding="utf-8")


def test_script_runs_without_topside_weight(tmp_path):
    config = yaml.safe_load(STUDY.read_text(encoding="utf-8"))
    config.pop("topside_weight")
    config["topside_deg"] = [0]
    text = _run_script(config, tmp_path)
    assert "### Equal KG" in text and "adjusted" not in text
    assert (tmp_path / "out" / "topside-gz-family.png").is_file()


def test_script_table_when_gz_at_30_is_below_the_criterion(tmp_path):
    # At KG 8.6 m the -10 deg case has GZ below 0.2 m at 30 deg, so the
    # criterion is named after a later angle; the table reads the curve.
    config = yaml.safe_load(STUDY.read_text(encoding="utf-8"))
    config.pop("topside_weight")
    config.update(kg_m=8.6, topside_deg=[-10])
    text = _run_script(config, tmp_path)
    case = topside_case(_hull(), -10.0, 8.6, range(0, 91))
    assert case["gz_m"][30] < 0.2
    assert f"| {case['gz_m'][30]:.3f} |" in text

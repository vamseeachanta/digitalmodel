"""Synthetic metrology checks in a common east, north, up survey frame."""

import json
import math
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.installation.jumper_installation import workflow
from digitalmodel.installation.jumper_installation.calculations import TIE_IN_TOLERANCE_MM
from digitalmodel.installation.jumper_installation.metrology import check_metrology


def pose(x, y, z, heading=0, inclination=0):
    return dict(position_m=[x, y, z], heading_deg=heading, inclination_deg=inclination)


@pytest.fixture
def survey():
    hubs = [pose(0, 0, 0), pose(6, 0, 1)]
    for hub in hubs:
        hub.update(sigma_position_m=[0, 0, 0], sigma_heading_deg=0,
                   sigma_inclination_deg=0, angular_tolerance_deg=2)
    return dict(shape="inverted-U", crown_z_m=5, hubs=hubs, samples=32, seed=41)


def test_u_tilted_survey_and_unequal_legs(survey):
    # Westward 3-4-5 leg from B reaches the shoulder (3, 0, 5).
    survey["hubs"][1].update(heading_deg=270, inclination_deg=math.degrees(math.atan2(3, 4)))
    result = check_metrology(survey)
    geometry = result["geometry"]
    assert geometry["basis"] == "survey_target"
    assert geometry["vertices_m"][2] == pytest.approx([3, 0, 5])
    assert geometry["horizontal_span_m"] == 6
    assert geometry["segment_lengths_m"] == pytest.approx([5, 3, 5])
    assert geometry["bend_angles_deg"] == pytest.approx([90, 53.13010235])
    assert all(end["position_error_mm"] == 0 for end in result["connectors"])
    assert result["monte_carlo"]["either_exceedances"] == 0


def test_m_trough_and_deflection_angles(survey):
    survey.update(shape="M", trough_drop_m=4)
    geometry = check_metrology(survey)["geometry"]
    assert geometry["vertices_m"][2] == pytest.approx([3, 0, 1])
    assert geometry["segment_lengths_m"] == pytest.approx([5, 5, 5, 4])
    assert geometry["bend_angles_deg"] == pytest.approx([143.13010235, 106.26020471, 143.13010235])


def test_shop_boundary_and_independent_end_rotation(survey):
    survey["shop_ends"] = [pose(0.03, 0.04, 0, 345), pose(6, 0, 1, 0, 5)]
    result = check_metrology(survey)
    a, b = result["connectors"]
    assert result["geometry"]["basis"] == "shop_end_poses"
    assert a["position_tolerance_mm"] == TIE_IN_TOLERANCE_MM
    assert a["position_error_mm"] == pytest.approx(50)
    assert a["axis_error_deg"] == 0
    assert a["exceeds"] is False
    assert b["position_error_mm"] == 0
    assert b["axis_error_deg"] == pytest.approx(5)
    assert b["exceeds"] is True
    assert result["monte_carlo"]["either_exceedances"] == 32


def test_equality_with_nonzero_datum_and_angular_limit(survey):
    survey["hubs"][1].update(position_tolerance_mm=25, angular_tolerance_deg=3)
    survey["shop_ends"] = [pose(0, 0, 0), pose(6.025, 0, 1, 90, 3)]
    result = check_metrology(survey)
    assert result["connectors"][1]["exceeds"] is False
    assert result["monte_carlo"]["either_exceedances"] == 0
    survey["shop_ends"][1]["position_m"][0] += 0.000001
    assert check_metrology(survey)["monte_carlo"]["either_probability"] == 1


def test_seeded_union_against_one_sigma_normal_tail(survey):
    survey.update(samples=30000)
    survey["hubs"][0]["sigma_position_m"][1] = 0.05
    survey["hubs"][1]["sigma_inclination_deg"] = 2
    result = check_metrology(survey)
    risk = result["monte_carlo"]
    p = math.erfc(1 / math.sqrt(2))
    for count, probability in zip(risk["connector_exceedances"], risk["connector_probabilities"]):
        assert probability == count / survey["samples"]
        assert probability == pytest.approx(p, abs=0.012)
    assert risk["either_probability"] == pytest.approx(1 - (1 - p)**2, abs=0.012)
    assert risk == check_metrology(survey)["monte_carlo"]
    survey["seed"] += 1
    assert risk["connector_exceedances"] != check_metrology(survey)["monte_carlo"]["connector_exceedances"]


def test_heading_wrap_and_heading_sigma_on_inclined_end(survey):
    survey["hubs"][0].update(heading_deg=359, inclination_deg=30, sigma_heading_deg=5)
    survey["shop_ends"] = [pose(0, 0, 0, 1, 30), pose(6, 0, 1)]
    result = check_metrology(survey)
    # Equal tilts give sin(error / 2) = sin(tilt) * sin(delta_heading / 2).
    expected = 2 * math.degrees(math.asin(0.5 * math.sin(math.radians(1))))
    assert result["connectors"][0]["axis_error_deg"] == pytest.approx(expected)
    assert 0 < result["monte_carlo"]["either_probability"] < 1


@pytest.mark.parametrize("update", [
    {"shape": "Z"}, {"samples": 0}, {"shape": "M"}, {"trough_drop_m": 2},
    {"crown_z_m": 1}, {"shop_ends": [pose(0, 0, 0, 90, 60), pose(6, 0, 1)]},
    {"shop_ends": [pose(0, 0, 0, 0, 90), pose(6, 0, 1)]},
])
def test_invalid_geometry_or_sampling(survey, update):
    survey.update(update)
    with pytest.raises(ValueError):
        check_metrology(survey)


@pytest.mark.parametrize(("headings", "tilt", "crown", "drop"), [
    ((270, 90), 45, 3, 6),  # Both shoulders reverse along the terminal legs.
    ((270, 270), math.degrees(math.atan2(10, 5)), 5, 4),  # Nonadjacent crossing.
])
def test_rejects_intersecting_m(survey, headings, tilt, crown, drop):
    survey.update(shape="M", crown_z_m=crown, trough_drop_m=drop,
                  shop_ends=[pose(0, 0, 0, headings[0], tilt), pose(6, 0, 0, headings[1], tilt)])
    with pytest.raises(ValueError, match="intersect|overlap"):
        check_metrology(survey)


@pytest.mark.parametrize(("east", "north"), [(0, 0), (500000, 6000000)])
def test_rejects_diagonal_m_crossing_at_either_origin(survey, east, north):
    heading = math.degrees(math.atan2(-3, -4))
    tilt = math.degrees(math.atan2(9, 5))
    survey.update(shape="M", trough_drop_m=4)
    for hub, dx, dy in zip(survey["hubs"], (0, 3), (0, 4)):
        hub.update(pose(east + dx, north + dy, 0, heading, tilt))
    with pytest.raises(ValueError, match="Nonadjacent jumper centreline segments intersect"):
        check_metrology(survey)


def test_m_vertices_reported_in_survey_frame(survey):
    survey.update(shape="M", crown_z_m=105, trough_drop_m=4)
    survey["hubs"][0].update(pose(500000, 6000000, 100))
    survey["hubs"][1].update(pose(500006, 6000000, 101))
    assert check_metrology(survey)["geometry"]["vertices_m"] == [
        [500000, 6000000, 100], [500000, 6000000, 105], [500003, 6000000, 101],
        [500006, 6000000, 105], [500006, 6000000, 101],
    ]


@pytest.mark.parametrize(("field", "value"), [
    ("position_m", "[0, false, 0]"), ("heading_deg", "true"),
    ("inclination_deg", "false"), ("sigma_position_m", "[0, 0, false]"),
    ("sigma_heading_deg", "false"), ("sigma_inclination_deg", "false"),
    ("angular_tolerance_deg", "true"), ("position_tolerance_mm", "true"),
    ("crown_z_m", "true"), ("trough_drop_m", "true"),
])
def test_rejects_yaml_boolean_measurements(survey, field, value):
    survey.update(shape="M", trough_drop_m=1)
    target = survey if field in survey else survey["hubs"][0]
    target[field] = yaml.safe_load(value)
    with pytest.raises(ValidationError, match=field):
        check_metrology(survey)


@pytest.mark.parametrize("update", [
    {"sigma_position_m": [0, -1, 0]}, {"sigma_heading_deg": float("nan")},
    {"angular_tolerance_deg": 0}, {"position_m": [1, 2]},
])
def test_invalid_survey(survey, update):
    survey["hubs"][0].update(update)
    with pytest.raises(ValueError):
        check_metrology(survey)


@pytest.mark.parametrize("enabled", [True, False])
def test_workflow_readback(survey, tmp_path, enabled):
    root = Path(__file__).resolve().parents[2]
    example = root / "examples/workflows/jumper-installation/input.yml"
    cfg = yaml.safe_load(example.read_text(encoding="utf-8"))
    cfg["_config_dir_path"] = str(example.parent)
    settings = cfg["jumper_installation"]
    settings["output_dir"] = str(tmp_path)
    if enabled:
        survey["shop_ends"] = [pose(0, 0.025, 0), pose(6, 0, 1)]
        settings["constants"]["tie_in_tolerance_mm"] = 20
        settings["metrology"] = survey
    summary = workflow.router(cfg)["jumper_installation"]["summary"]
    saved = json.loads(next(tmp_path.glob("*summary.json")).read_text())["summary"]
    assert saved == summary
    if enabled:
        connector = saved["metrology"]["connectors"][0]
        assert connector["position_tolerance_mm"] == 20
        assert connector["position_error_mm"] == 25
        assert connector["exceeds"]
    else:
        assert "metrology" not in summary

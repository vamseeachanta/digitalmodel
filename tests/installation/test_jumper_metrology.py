"""Synthetic metrology checks in a common east, north, up survey frame."""

import json
import math
from itertools import repeat
from pathlib import Path
from statistics import NormalDist

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.installation.jumper_installation import metrology, workflow
from digitalmodel.installation.jumper_installation.metrology import check_metrology


def pose(x, y, z, heading=0, inclination=0):
    return dict(position_m=[x, y, z], heading_deg=heading, inclination_deg=inclination)


@pytest.fixture
def survey():
    hubs = [pose(0, 0, 0), pose(6, 0, 1)]
    for hub in hubs:
        hub.update(sigma_position_m=[0, 0, 0], sigma_heading_deg=0,
                   sigma_inclination_deg=0, angular_tolerance_deg=2,
                   position_tolerance_mm=50, position_tolerance_basis="Synthetic connector test limit")
    return dict(shape="inverted-U", crown_z_m=5, pipe_od_m=0.3, clearance_margin_m=0.1,
                hubs=hubs, samples=32, seed=41)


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


def test_skew_u_with_backward_crown_projection(survey):
    survey["hubs"][0].update(pose(0, 0, 0, 45, 45))
    survey["hubs"][1].update(pose(3, 0, 0))
    geometry = check_metrology(survey)["geometry"]
    assert geometry["minimum_nonadjacent_distance_m"] == pytest.approx(3 / math.sqrt(2))
    assert geometry["required_clearance_m"] == pytest.approx(0.4)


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
    assert a["position_tolerance_mm"] == 50
    assert a["position_tolerance_basis"] == "Synthetic connector test limit"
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


def test_connector_counts_cross_int32_boundary(survey, monkeypatch):
    survey["samples"] = 2**31
    survey["hubs"][0]["position_tolerance_mm"] = 20
    survey["shop_ends"] = [pose(0, 0.025, 0), pose(6, 0, 1)]
    sample_batches = metrology._batch_exceedance_counts

    def identical_batches(*args):
        # Zero uncertainty makes every draw identical. Reuse one real batch.
        counts, either = next(sample_batches(*args))
        assert either == 8192
        return repeat((counts, either), survey["samples"] // 8192)

    monkeypatch.setattr(metrology, "_batch_exceedance_counts", identical_batches)
    risk = check_metrology(survey)["monte_carlo"]
    assert risk["connector_exceedances"] == [2**31, 0]
    assert risk["connector_probabilities"] == [1.0, 0.0]
    assert risk["either_exceedances"] == 2**31
    assert risk["either_probability"] == 1.0


def test_seeded_union_against_one_sigma_normal_tail(survey):
    survey.update(samples=30000)
    survey["hubs"][0]["sigma_position_m"][1] = 0.05
    survey["hubs"][1]["sigma_inclination_deg"] = 2
    result = check_metrology(survey)
    risk = result["monte_carlo"]
    p = math.erfc(1 / math.sqrt(2))
    expected = [p, p, 1 - (1 - p)**2]
    probabilities = [*risk["connector_probabilities"], risk["either_probability"]]
    counts = [*risk["connector_exceedances"], risk["either_exceedances"]]
    # Binomial normal approximation; 99.9% simultaneous confidence using
    # Bonferroni across three two-sided comparisons (two tails and union).
    alpha = 0.001
    z = NormalDist().inv_cdf(1 - alpha / (2 * len(expected)))
    for count, probability, analytical in zip(counts, probabilities, expected):
        assert probability == count / survey["samples"]
        standard_error = math.sqrt(analytical * (1 - analytical) / survey["samples"])
        assert abs(probability - analytical) <= z * standard_error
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
    with pytest.raises(ValueError, match="clearance|overlap"):
        check_metrology(survey)


@pytest.mark.parametrize(("east", "north"), [(0, 0), (500000, 0), (500000, 6000000)])
def test_rejects_reversing_bend_at_any_origin(survey, east, north):
    # Outward 45 degree legs reach (-3, 3) and (9.2, 3); the trough 6.1 m below the
    # shoulders is 6.1 m inboard of each, so both falling segments retrace the legs.
    survey.update(shape="M", crown_z_m=3, trough_drop_m=6.1)
    for hub, dx, heading in zip(survey["hubs"], (0, 6.2), (270, 90)):
        hub.update(pose(east + dx, north, 0, heading, 45))
    with pytest.raises(ValueError, match="reversing bend"):
        check_metrology(survey)


@pytest.mark.parametrize(("east", "north"), [(0, 0), (500000, 6000000)])
@pytest.mark.parametrize("scale", [1, 1.1, 1.2])
def test_rejects_diagonal_m_crossing_at_either_origin(survey, east, north, scale):
    heading = math.degrees(math.atan2(-3, -4))
    tilt = math.degrees(math.atan2(9, 5))
    survey.update(shape="M", trough_drop_m=4)
    for hub, dx, dy in zip(survey["hubs"], (0, 3 * scale), (0, 4 * scale)):
        hub.update(pose(east + dx, north + dy, 0, heading, tilt))
    with pytest.raises(ValueError, match="Nonadjacent jumper centreline clearance"):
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
    ("pipe_od_m", "true"), ("clearance_margin_m", "false"),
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


@pytest.mark.parametrize("field", ["position_m", "sigma_position_m"])
@pytest.mark.parametrize("collection", [set, frozenset])
def test_rejects_unordered_triples(survey, field, collection):
    survey["hubs"][0][field] = collection([2.0, 3.0, 1.0])
    with pytest.raises(ValidationError, match=field):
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
        settings["constants"]["tie_in_tolerance_mm"] = 50
        survey["hubs"][0]["position_tolerance_mm"] = 20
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


@pytest.mark.parametrize(("east", "north"), [(0, 0), (500000, 6000000)])
@pytest.mark.parametrize(("heading_delta", "reject"), [(0.05, True), (5, False)])
def test_skew_m_pipe_clearance(survey, east, north, heading_delta, reject):
    # A small heading change separates crossing centrelines by about 6 mm.
    heading = math.degrees(math.atan2(-6, -8))
    tilt = math.degrees(math.atan2(11, 5))
    survey.update(shape="M", trough_drop_m=4)
    survey["hubs"][0].update(pose(east, north, 0, heading, tilt))
    survey["hubs"][1].update(pose(east + 6, north + 8, 0, heading + heading_delta, tilt))
    if reject:
        with pytest.raises(ValueError, match="Nonadjacent jumper centreline"):
            check_metrology(survey)
    else:
        geometry = check_metrology(survey)["geometry"]
        # The larger rotation leaves over 0.4 m between every nonadjacent pair.
        assert geometry["minimum_nonadjacent_distance_m"] > 0.4


@pytest.mark.parametrize("constant", [20, 50, True])
def test_requires_connector_limit_instead_of_load_allowance(survey, constant):
    from types import SimpleNamespace

    survey["hubs"][0].pop("position_tolerance_mm", None)
    with pytest.raises(ValidationError, match="position_tolerance_mm"):
        check_metrology(survey, config=SimpleNamespace(tie_in_tolerance_mm=constant))


@pytest.mark.parametrize("basis", [None, "", "   "])
def test_requires_connector_limit_basis(survey, basis):
    survey["hubs"][0]["position_tolerance_mm"] = 50
    if basis is not None:
        survey["hubs"][0]["position_tolerance_basis"] = basis
    else:
        survey["hubs"][0].pop("position_tolerance_basis", None)
    with pytest.raises(ValidationError, match="position_tolerance_basis"):
        check_metrology(survey)


@pytest.mark.parametrize("field", ["angular_tolerance_deg", "position_tolerance_mm"])
@pytest.mark.parametrize("value", [np.bool_(True), np.bool_(False), np.array(True)])
def test_rejects_numpy_boolean_limits(survey, field, value):
    survey["hubs"][0][field] = value
    with pytest.raises(ValidationError, match="boolean"):
        check_metrology(survey)


@pytest.mark.parametrize("value", [True, np.bool_(True), False, np.bool_(False)])
def test_workflow_rejects_boolean_load_limit(value):
    root = Path(__file__).resolve().parents[2]
    cfg = yaml.safe_load((root / "examples/workflows/jumper-installation/input.yml").read_text())
    cfg["jumper_installation"]["constants"]["tie_in_tolerance_mm"] = value
    with pytest.raises(ValueError, match="boolean"):
        workflow._workflow_config(cfg["jumper_installation"])


@pytest.mark.parametrize(("a", "b", "expected"), [
    ([[0, 0, 0], [2, 0, 0]], [[1, -1, 0], [1, 1, 0]], 0),
    ([[0, 0, 0], [2, 0, 0]], [[1, -1, 0.25], [1, 1, 0.25]], 0.25),
    ([[0, 0, 0], [2, 0, 0]], [[3, 1, 0], [3, 2, 0]], math.sqrt(2)),
    ([[0, 0, 0], [2, 0, 0]], [[0, 0.5, 0], [2, 0.5, 0]], 0.5),
    ([[0, 0, 0], [2, 0, 0]], [[1, 0, 0], [3, 0, 0]], 0),
    ([[0, 0, 0], [2, 0, 0]], [[3, 0, 0], [4, 0, 0]], 1),
    ([[0, 0, 0], [2, 0, 0]], [[2, 0, 0], [2, 1, 0]], 0),
    ([[0, 0, 0], [2, 0, 0]], [[0, 0.5, 0], [2, 0.5 + 1e-12, 0]], 0.5),
])
def test_finite_segment_distance_independent_geometry(a, b, expected):
    from digitalmodel.installation.jumper_installation.metrology import _segment_distance

    a, b = np.array(a, dtype=float), np.array(b, dtype=float)
    assert _segment_distance(a[0], a[1], b[0], b[1]) == pytest.approx(expected, abs=1e-12)
    assert _segment_distance(b[1], b[0], a[1], a[0]) == pytest.approx(expected, abs=1e-12)


@pytest.mark.parametrize(("gap", "reject"), [(0.599999, True), (0.6, True), (0.600001, False)])
@pytest.mark.parametrize(("east", "north"), [(0, 0), (500000, 6000000)])
def test_physical_clearance_boundary_and_resolvable_near_miss(survey, gap, reject, east, north):
    survey.update(pipe_od_m=0.5, clearance_margin_m=0.1)
    survey["hubs"][0].update(pose(east, north, 0))
    survey["hubs"][1].update(pose(east + gap, north, 0))
    if reject:
        with pytest.raises(ValueError, match="Nonadjacent jumper centreline"):
            check_metrology(survey)
    else:
        geometry = check_metrology(survey)["geometry"]
        assert geometry["required_clearance_m"] == pytest.approx(0.6)
        assert geometry["minimum_nonadjacent_distance_m"] == pytest.approx(gap)


@pytest.mark.parametrize("constant", [20, 50])
def test_explicit_connector_limit_is_independent_of_load_allowance(survey, constant):
    from types import SimpleNamespace

    survey["hubs"][0]["position_tolerance_mm"] = 20
    survey["shop_ends"] = [pose(0, 0.025, 0), pose(6, 0, 1)]
    result = check_metrology(survey, config=SimpleNamespace(tie_in_tolerance_mm=constant))
    assert result["nominal_fit_status"] == "fail"
    assert result["connectors"][0]["position_tolerance_mm"] == 20
    assert result["connectors"][0]["position_error_mm"] == 25


@pytest.mark.parametrize("field", ["pipe_od_m", "clearance_margin_m"])
def test_requires_explicit_clearance_inputs(survey, field):
    del survey[field]
    with pytest.raises(ValidationError, match=field):
        check_metrology(survey)


@pytest.mark.parametrize(("field", "value"), [
    ("pipe_od_m", 0), ("pipe_od_m", -0.3), ("clearance_margin_m", -0.1),
    ("pipe_od_m", float("inf")), ("clearance_margin_m", float("nan")),
])
def test_rejects_invalid_clearance_inputs(survey, field, value):
    survey[field] = value
    with pytest.raises(ValidationError, match=field):
        check_metrology(survey)


@pytest.mark.parametrize("margin", [0, 0.0])
def test_numeric_zero_clearance_margin_remains_valid(survey, margin):
    survey["clearance_margin_m"] = margin
    assert check_metrology(survey)["geometry"]["required_clearance_m"] == 0.3

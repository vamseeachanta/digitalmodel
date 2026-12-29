"""MJ02, public model revision 5d3f3c9f9, and independent geometry arithmetic."""

import json
import math
from datetime import datetime, timedelta
from pathlib import Path
from shutil import copytree

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.subsea.jumper_tools.jumper_cases import (
    CASE_SCHEMA,
    DEFAULT_CATALOGUE,
    expand_cases,
    family_vertices,
    load_families,
    mj02_case,
)

MODEL = (Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/library/model_library"
         / "mj02_zhu2022_m_jumper_fullscale/spec.yml")


def test_mj02_hand_check_and_provenance():
    case = mj02_case()
    assert tuple(case) == CASE_SCHEMA
    assert yaml.safe_load(yaml.safe_dump(case)) == case
    assert case["status"] == "incomplete"
    assert "sharp corners" not in case["method"]
    assert case["material"]["section"].startswith("not established")
    assert case["end_connections"].startswith("not established")
    assert case["environment"]["water_depth_m"] is None
    g = case["geometry"]
    assert g["citation_id"] == "digitalmodel-mj02"
    assert "Table 1" in g["citation"]["table"] and "Figure 1" in g["citation"]["table"]
    # Figure 1 dimensions L1-L4 between bend tangent points, so each corner
    # adds R (end legs) or 2R (interior runs): R = 2 x 0.27 = 0.54 m.
    assert g["dimensions_m"] == pytest.approx(
        {"span_m": 19.24, "leg_height_m": 4.54, "horizontal_m": 4.08, "dip_m": 7.08}, abs=1e-12)
    assert g["vertices_m"][3:5] == [pytest.approx([4.08, 0, -2.54], abs=1e-12),
                                    pytest.approx([15.16, 0, -2.54], abs=1e-12)]
    assert g["pipe"]["od_m"] == 0.27
    assert g["pipe"]["wt_m"] == pytest.approx(0.030)
    assert g["bend_radius_over_od"] == 2
    assert g["bend_radius_m"] == pytest.approx(0.54)
    assert g["length_m"] == pytest.approx(36 + 12 * 0.54, abs=1e-12)
    assert g["bend_count"] == 6
    assert g["mesh_node_count"] == 1 + 7 + 6 * 4
    # The seven straights are the Table 1 lengths; six quarter circles add 0.27 pi each.
    segments = [math.dist(p, q) for p, q in zip(g["vertices_m"], g["vertices_m"][1:])]
    trims = [1, 2, 2, 2, 2, 2, 1]  # bend tangents on each segment
    straights = [s - n * g["bend_radius_m"] for s, n in zip(segments, trims, strict=True)]
    assert straights == pytest.approx([4, 3, 6, 10, 6, 3, 4], abs=1e-12)
    assert g["minimum_straight_m"] == pytest.approx(3, abs=1e-12)
    assert g["bent_length_m"] == pytest.approx(36 + 1.62 * math.pi, abs=1e-12)
    assert g["bent_length_m"] == pytest.approx(41.0893801, abs=5e-8)


def test_public_mj02_model_reads_table_1_corner_to_corner():
    """The MJ02 model at 5d3f3c9f9 puts Table 1 lengths between corners.

    Its arcs and pipe match this case; its spline is 12 R = 6.48 m shorter.
    """
    model = yaml.safe_load(MODEL.read_text(encoding="utf-8"))["generic"]
    line = model["lines"][0]["properties"]
    pipe = model["line_types"][0]
    points = line["SplineControlPointX, SplineControlPointY, SplineControlPointZ"]
    sections = line["LineType, Length, TargetSegmentLength"]
    g = mj02_case(elements_per_segment=2, elements_per_bend=8)["geometry"]
    assert g["mesh_node_count"] == 1 + 7 * 2 + 6 * 8
    family = load_families()["m"]
    corner_reading = family_vertices(
        family, {"span_m": 16, "leg_height_m": 4, "horizontal_m": 3, "dip_m": 6},
        m_dip_position="below_hubs")
    assert [list(p) for p in corner_reading] == [
        [x, y, z - points[0][2]] for x, y, z in points]
    assert g["pipe"]["od_m"] == pipe["outer_diameter"]
    assert g["pipe"]["od_m"] - 2 * g["pipe"]["wt_m"] == pytest.approx(pipe["inner_diameter"])
    assert len(sections) == 13
    # The library rounds each arc to five decimal places in metres.
    for bend, section in zip(g["bends"], sections[1::2], strict=True):
        assert bend["deflection_deg"] == 90
        assert bend["arc_length_m"] == pytest.approx(section[1], abs=5e-6)
    model_length = sum(s[1] for s in sections)
    assert model_length == pytest.approx(34.609, abs=0.0005)
    assert g["bent_length_m"] - model_length == pytest.approx(12 * 0.54, abs=6 * 5e-6)


@pytest.mark.parametrize("position, dip", [
    ("above_hubs", 6), ("below_hubs", 4), ("below_hubs", 3),
    (True, 6), (None, 6), ("below", 6), (math.nan, 6),
])
def test_m_dip_position_is_explicit(position, dip):
    with pytest.raises(ValueError, match="dip"):
        expand_cases(families=["m"], pipes=[{"name": "test", "od_m": 0.27, "wt_m": 0.03}],
                     spans_m=[16], leg_heights_m=[4], fixed={"horizontal_m": 3, "dip_m": dip},
                     m_dip_position=position)


@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, "4", 0, -1, 1.5, 10_001])
@pytest.mark.parametrize("field", ["elements_per_segment", "elements_per_bend"])
def test_mesh_counts_required(field, bad):
    with pytest.raises(ValueError, match="element count"):
        mj02_case(**{field: bad})


@pytest.mark.parametrize("field, bad", [
    ("horizontal_m", math.nan), ("dip_m", math.inf), ("id_m", None),
    ("od_m", True), ("bend_radius_over_od", "2"), ("bottom_run_m", -1),
    ("leg_height_m", 0), ("id_m", 0.27), ("dip_m", 3.46), ("dip_m", 3),
    ("bend_radius_over_od", 0.5), ("horizontal_m", 1e308),
])
def test_invalid_catalogue_example_fails_before_expansion(tmp_path, field, bad):
    directory = copytree(DEFAULT_CATALOGUE, tmp_path / "catalogue")
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["family"] == "m")
    row["example"][field] = bad
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_families(directory)


def _edit_m_vertices(tmp_path, edit):
    directory = copytree(DEFAULT_CATALOGUE, tmp_path / "catalogue")
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["family"] == "m")
    edit(row["vertices"])
    path.write_text(json.dumps(data), encoding="utf-8")
    return directory


def _drop_bottom_leg_height(vertices):
    for vertex in vertices[3:5]:
        del vertex[2]["leg_height_m"]


@pytest.mark.parametrize("edit", [
    lambda v: v.pop(),  # second hub missing: five bends ending at (16, 0, 4)
    _drop_bottom_leg_height,  # bottom run at -6 m, not -2 m
    lambda v: v[4][0].update(span_m=2),  # wrong coefficient
    lambda v: v.insert(4, [{"horizontal_m": 1}, {}, {"leg_height_m": 1, "dip_m": -1}]),
    lambda v: v[2][1].update(span_m=0.5),  # out of plane
])
def test_incomplete_or_wrong_m_template_is_refused(tmp_path, edit):
    directory = _edit_m_vertices(tmp_path, edit)
    with pytest.raises(CatalogueValidationError, match="MJ02"):
        load_families(directory)
    with pytest.raises(CatalogueValidationError, match="MJ02"):
        mj02_case(catalogue=directory)


def test_equivalent_m_template_with_zero_coefficient_is_accepted(tmp_path):
    directory = _edit_m_vertices(tmp_path, lambda v: v[2][1].update(span_m=0))
    assert mj02_case(catalogue=directory)["geometry"]["bent_length_m"] == pytest.approx(
        36 + 1.62 * math.pi, abs=1e-12)


@pytest.mark.parametrize("field, value, length", [
    # The bottom corner is at L1 - L3 - R = 4 - 3.4601 - 0.54 < 0, below the hubs.
    ("dip_m", 3.4601, 36 - 2 * (6 - 3.4601) + 1.62 * math.pi),
    # Straights shorter than 2R are tube lengths, so they fit.
    ("bottom_run_m", 1, 27 + 1.62 * math.pi),
    ("bend_radius_over_od", 6, 36 + 18 * 0.27 * math.pi),
])
def test_table_lengths_are_straights_so_short_runs_fit(tmp_path, field, value, length):
    directory = copytree(DEFAULT_CATALOGUE, tmp_path / "catalogue")
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["family"] == "m")
    row["example"][field] = value
    path.write_text(json.dumps(data), encoding="utf-8")
    assert mj02_case(catalogue=directory)["geometry"]["bent_length_m"] == pytest.approx(
        length, abs=1e-9)


def test_m_template_without_horizontal_m_expands(tmp_path):
    """A caller M template with shoulders at span/4 and 3 span/4 (no horizontal_m)."""
    directory = copytree(DEFAULT_CATALOGUE, tmp_path / "catalogue")
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["family"] == "m")
    del row["example"]
    row["parameters"] = ["span_m", "leg_height_m", "dip_m"]
    for index, share in ((2, 0.25), (3, 0.25), (4, 0.75), (5, 0.75)):
        row["vertices"][index][0] = {"span_m": share}
    path.write_text(json.dumps(data), encoding="utf-8")
    (case,) = expand_cases(families=["m"], pipes=[{"name": "p", "od_m": 0.27, "wt_m": 0.03}],
                           spans_m=[16], leg_heights_m=[4], fixed={"dip_m": 2},
                           catalogue=directory)
    g = case["geometry"]
    # Legs 4 + 4, shoulders 4 + 4, dip sides 2 + 2, bottom 12 - 4 = 8: 28 m.
    assert g["vertices_m"][3:5] == [[4, 0, 2], [12, 0, 2]]
    assert g["length_m"] == pytest.approx(28, abs=1e-12)
    assert g["bend_count"] == 6
    assert g["mesh_node_count"] == 8


_M_DIMS = {"span_m": 16, "leg_height_m": 4, "horizontal_m": 3, "dip_m": 2}


@pytest.mark.parametrize("bad", [
    math.nan, math.inf, None, True, np.bool_(True), "4", 4 + 0j, 0, -1,
    np.timedelta64(4, "s"), timedelta(seconds=4), datetime(2026, 1, 1),
    np.ma.masked,
])
def test_family_vertices_refuses_bad_dimension(bad):
    with pytest.raises(ValueError, match="^leg_height_m must be"):
        family_vertices(load_families()["m"], {**_M_DIMS, "leg_height_m": bad})


def test_family_vertices_needs_every_parameter_and_takes_numpy_integers():
    family = load_families()["m"]
    with pytest.raises(ValueError, match="needs 'dip_m'"):
        family_vertices(family, {k: v for k, v in _M_DIMS.items() if k != "dip_m"})
    typed = {k: np.int32(v) for k, v in _M_DIMS.items()}
    assert family_vertices(family, typed) == family_vertices(family, _M_DIMS)
    # Shoulders 2 x 8 = span 16 are still refused when horizontal_m is declared.
    with pytest.raises(ValueError, match="shorter than span_m"):
        family_vertices(family, {**_M_DIMS, "horizontal_m": 8})

"""MJ02, public model revision 5d3f3c9f9, and independent geometry arithmetic."""

import json
import math
from pathlib import Path
from shutil import copytree

import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.subsea.jumper_tools.jumper_cases import (
    CASE_SCHEMA,
    DEFAULT_CATALOGUE,
    expand_cases,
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
    assert "Table 1" in g["citation"]["table"] and "assumed" in g["citation"]["table"]
    assert g["dimensions_m"] == {"span_m": 16, "leg_height_m": 4, "horizontal_m": 3, "dip_m": 6}
    assert g["vertices_m"][3:5] == [[3, 0, -2], [13, 0, -2]]
    assert g["pipe"]["od_m"] == 0.27
    assert g["pipe"]["wt_m"] == pytest.approx(0.030)
    assert g["bend_radius_over_od"] == 2
    assert g["bend_radius_m"] == pytest.approx(0.54)
    assert g["length_m"] == 36
    assert g["bend_count"] == 6
    assert g["mesh_node_count"] == 1 + 7 + 6 * 4
    # Seven tangent straights and six quarter circles, each of length 0.27 pi.
    assert g["minimum_straight_m"] == pytest.approx(1.92)
    assert g["bent_length_m"] == pytest.approx(29.52 + 1.62 * math.pi, abs=1e-12)


def test_against_public_mj02_spline_pipe_and_section_chain():
    model = yaml.safe_load(MODEL.read_text(encoding="utf-8"))["generic"]
    line = model["lines"][0]["properties"]
    pipe = model["line_types"][0]
    points = line["SplineControlPointX, SplineControlPointY, SplineControlPointZ"]
    sections = line["LineType, Length, TargetSegmentLength"]
    g = mj02_case(elements_per_segment=2, elements_per_bend=8)["geometry"]
    assert g["mesh_node_count"] == 1 + 7 * 2 + 6 * 8
    assert g["vertices_m"] == [[x, y, z - points[0][2]] for x, y, z in points]
    assert g["pipe"]["od_m"] == pipe["outer_diameter"]
    assert g["pipe"]["od_m"] - 2 * g["pipe"]["wt_m"] == pytest.approx(pipe["inner_diameter"])
    assert len(sections) == 13
    # The library rounds each arc to five decimal places in metres.
    for bend, section in zip(g["bends"], sections[1::2], strict=True):
        assert bend["deflection_deg"] == 90
        assert bend["arc_length_m"] == pytest.approx(section[1], abs=5e-6)
    assert g["bent_length_m"] == pytest.approx(sum(s[1] for s in sections), abs=6 * 5e-6)
    assert g["bent_length_m"] == pytest.approx(34.609, abs=0.0005)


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
    ("leg_height_m", 0), ("id_m", 0.27), ("dip_m", 4), ("dip_m", 3),
    ("bend_radius_over_od", 0.5), ("bend_radius_over_od", 6),
    ("leg_height_m", 0.53), ("bottom_run_m", 1), ("horizontal_m", 1e308),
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
        29.52 + 1.62 * math.pi, abs=1e-12)

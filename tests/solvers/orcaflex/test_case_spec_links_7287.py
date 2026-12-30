"""Buoys, links and tensioners in the riser bridge (#7287, slice 4).

The neutral values are those of two checked-in modular specs: the typed
buoy-supported riser (one lumped 6D buoy held by two tethers) and the typed
top-tensioned riser (four linear tensioners on a free End A). The bridged
blocks must equal the references after validation, so no value is dropped or
changed.
"""
import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.parametrics.case_spec import CaseSpecError
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_dict, to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

from tests.solvers.orcaflex.test_case_spec_bridge_7287 import BASIS

ROOT = Path(__file__).resolve().parents[3]
BUOY_SUPPORTED = ROOT / "docs/domains/orcaflex/examples/modular/typed/riser_buoy_supported/spec.yml"
TOP_TENSIONED = ROOT / "docs/domains/orcaflex/library/typed/riser_top_tensioned/spec.yml"

LINE_TYPE = {"name": "pipe", "outer_diameter_m": 0.2731, "inner_diameter_m": 0.2223,
             "mass_per_length_te_m": 0.1552, "bending_stiffness_kn_m2": 32169,
             "axial_stiffness_kn": 4150772}
VESSEL = {"name": "FPSO", "type_name": "Vessel Type1", "position_m": [0, 0, 0]}
BUOY = {"name": "SupportBuoy", "connection": "Free", "position_m": [-200, 0, -100],
        "mass_te": 150, "moments_of_inertia_te_m2": [1245.2, 1245.2, 1590.5],
        "volume_m3": 400, "height_m": 6, "drag_area_m2": [55.3, 55.3, 66.6],
        "drag_coefficient": [1.0, 1.0, 1.0], "added_mass_coefficient": [1.0, 1.0, 1.0]}


def _tether(name, y):
    return {"name": name, "link_type": "tether",
            "connections": [{"object_name": "SupportBuoy", "x_m": 0, "y_m": y, "z_m": -3},
                            {"object_name": "Anchored", "x_m": -200, "y_m": y, "z_m": 0}],
            "unstretched_length_m": 396.544, "stiffness_kn": 780000}


def _case(structure_extra, lines):
    return {
        "case_id": "riser-links", "basis": BASIS,
        "structure": {"type": "riser", "vessel": VESSEL, "lines": lines, **structure_extra},
        "line_types": [LINE_TYPE],
        "environment": {"water_depth_m": 500},
        "soil": {"type": "not established"},
        "load_case": {"name": "static", "type": "static"},
        "analysis": {"solver": "orcaflex"},
    }


def _line(name, end_a, end_b):
    return {"name": name, "end_a": end_a, "end_b": end_b,
            "sections": [{"line_type": "pipe", "length_m": 500, "segment_length_m": 5}]}


BUOY_CASE = _case(
    {"buoys": [BUOY], "links": [_tether("Tether1", 3), _tether("Tether2", -3)]},
    [_line("SCR", {"type": "buoy", "name": "SupportBuoy", "position_m": [0, 0, -3]},
           {"type": "anchor", "position_m": [-1250.6, 0, 0]})],
)
TENSIONER = {"name": "Tensioner", "line": "TTR", "count": 4, "total_tension_kn": 1000,
             "stiffness_kn_m": 50, "damping_kn_s_m": 0, "radius_m": 3, "vessel_z_m": 20,
             "start_angle_deg": 45}
TTR_CASE = _case(
    {"tensioners": [TENSIONER]},
    [_line("TTR", {"type": "free", "position_m": [0, 0, 12], "declination_deg": 180},
           {"type": "anchor", "position_m": [0, 0, 0], "declination_deg": 180})],
)


def _reference(path):
    return ProjectInputSpec(**yaml.safe_load(path.read_text(encoding="utf-8"))).riser


def test_buoy_and_tethers_rebuild_the_buoy_supported_example():
    riser = to_modular_spec(BUOY_CASE).riser
    reference = _reference(BUOY_SUPPORTED)
    assert [b.model_dump() for b in riser.buoys] == [b.model_dump() for b in reference.buoys]
    assert [k.model_dump() for k in riser.links] == [k.model_dump() for k in reference.links]
    assert riser.links[0].stiffness == 780000


def test_tensioners_rebuild_the_top_tensioned_example():
    riser = to_modular_spec(TTR_CASE).riser
    reference = _reference(TOP_TENSIONED)
    assert [t.model_dump() for t in riser.tensioners] == \
        [t.model_dump() for t in reference.tensioners]
    assert riser.tensioners[0].total_tension == 1000


def test_spring_damper_takes_stiffness_per_metre():
    case = copy.deepcopy(BUOY_CASE)
    link = case["structure"]["links"][0]
    link["link_type"] = "spring_damper"
    link["stiffness_kn_m"] = link.pop("stiffness_kn")
    riser = to_modular_spec(case).riser
    assert riser.links[0].link_type.value == "spring_damper"
    assert riser.links[0].stiffness == 780000


@pytest.mark.parametrize("link_type, key", [("tether", "stiffness_kn_m"),
                                            ("spring_damper", "stiffness_kn")])
def test_link_stiffness_in_the_other_unit_is_refused(link_type, key):
    case = copy.deepcopy(BUOY_CASE)
    link = case["structure"]["links"][0]
    link["link_type"] = link_type
    link.pop("stiffness_kn")
    link[key] = 50
    with pytest.raises(CaseSpecError, match=f"links.0.{key}"):
        to_modular_spec(case)


def test_link_without_type_is_refused():
    case = copy.deepcopy(BUOY_CASE)
    del case["structure"]["links"][0]["link_type"]
    with pytest.raises(CaseSpecError, match="links.0.link_type is required"):
        to_modular_spec(case)


@pytest.mark.parametrize("path, key", [
    (("buoys", 0), "mass_kg"),
    (("links", 0, "connections", 1), "z_ft"),
    (("tensioners", 0), "total_tension_lbf"),
])
def test_wrong_unit_is_refused(path, key):
    case = copy.deepcopy(TTR_CASE if path[0] == "tensioners" else BUOY_CASE)
    obj = case["structure"]
    for step in path:
        obj = obj[step]
    obj[key] = 1.0
    with pytest.raises(CaseSpecError, match=key):
        to_modular_spec(case)


def test_tether_to_an_undefined_buoy_is_refused():
    case = copy.deepcopy(BUOY_CASE)
    case["structure"]["buoys"] = []
    with pytest.raises(CaseSpecError, match="structure.buoys: expected a non-empty list"):
        to_modular_spec(case)
    del case["structure"]["buoys"]
    with pytest.raises(CaseSpecError, match="refused"):
        to_modular_spec(case)


@pytest.mark.parametrize("block, key, value", [
    ("links", "unstretched_length_m", float("inf")),
    ("links", "stiffness_kn", float("inf")),
    ("links", "stiffness_kn", True),
    ("links", "release_stage", True),
    ("buoys", "position_m", [-200, False, -100]),
])
def test_refuses_invalid_link_and_buoy_numbers(block, key, value):
    case = copy.deepcopy(BUOY_CASE)
    case["structure"][block][0][key] = value
    with pytest.raises(CaseSpecError, match=rf"structure\.{block}\.0\.{key}"):
        to_modular_spec(case)


@pytest.mark.parametrize("block, key, value", [
    ("links", "release_stage", None),
    ("links", "stiffness_kn", [1]),
    ("buoys", "position_m", 1),
])
def test_bridge_checks_supplied_scalars_and_vectors_before_conversion(block, key, value):
    case = copy.deepcopy(BUOY_CASE)
    case["structure"][block][0][key] = value
    with pytest.raises(CaseSpecError, match=rf"structure\.{block}\.0\.{key}"):
        to_modular_dict(case)


@pytest.mark.parametrize("convert", [to_modular_dict, to_modular_spec])
@pytest.mark.parametrize("bad", [["tether"], {}])
def test_refuses_non_text_link_type(convert, bad):
    case = copy.deepcopy(BUOY_CASE)
    case["structure"]["links"][0]["link_type"] = bad
    with pytest.raises(CaseSpecError, match=r"structure\.links\.0\.link_type"):
        convert(case)

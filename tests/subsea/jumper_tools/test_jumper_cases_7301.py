"""Rigid jumper and spool geometry families, case generator and worked matrix (#7301)."""
import json
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues
from digitalmodel.subsea.jumper_tools import SectionInputs, calculate_section_properties
from digitalmodel.subsea.jumper_tools.jumper_cases import (
    CASE_SCHEMA,
    NOT_ESTABLISHED,
    expand_cases,
    family_vertices,
    load_families,
)

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/rigid_jumpers"

PIPES = [{"name": "j1", "od_m": 0.2731, "wt_m": 0.0183},
         {"name": "j2", "od_m": 0.3239, "wt_m": 0.0206}]
DIMENSIONS = {"span_m": 30.0, "leg_height_m": 4.0, "horizontal_m": 8.0,
              "dip_m": 2.0, "offset_m": 6.0}


def test_catalogue_loads_with_shared_citation_contract():
    rows = catalogues.load_rigid_jumpers(DIRECTORY)
    assert {row["family"] for row in rows} == {"inverted_u", "m", "u", "z_spool"}
    schema = json.loads((DIRECTORY / "schema.json").read_text(encoding="utf-8"))
    reference = json.loads((ROOT / "data/line_pipe/schema.json").read_text(encoding="utf-8"))
    assert schema["$defs"]["sources"] == reference["$defs"]["sources"]


def test_inverted_u_vertices():
    families = load_families(DIRECTORY)
    assert family_vertices(families["inverted_u"], DIMENSIONS) == [
        (0.0, 0.0, 0.0), (0.0, 0.0, 4.0), (30.0, 0.0, 4.0), (30.0, 0.0, 0.0)]


def test_m_vertices_and_length():
    families = load_families(DIRECTORY)
    vertices = family_vertices(families["m"], DIMENSIONS)
    assert vertices == [
        (0.0, 0.0, 0.0), (0.0, 0.0, 4.0), (8.0, 0.0, 4.0), (8.0, 0.0, 2.0),
        (22.0, 0.0, 2.0), (22.0, 0.0, 4.0), (30.0, 0.0, 4.0), (30.0, 0.0, 0.0)]
    length = sum(math.dist(p, q) for p, q in zip(vertices, vertices[1:]))
    assert length == pytest.approx(2 * 4 + 2 * 8 + 2 * 2 + 14)


def test_horizontal_families_stay_in_plane():
    families = load_families(DIRECTORY)
    for name in ("u", "z_spool"):
        vertices = family_vertices(families[name], DIMENSIONS)
        assert {p[2] for p in vertices} == {0.0}
        assert vertices[0] == (0.0, 0.0, 0.0)
        assert vertices[-1][0] == 30.0


def test_missing_dimension_is_refused():
    families = load_families(DIRECTORY)
    with pytest.raises(ValueError, match="dip_m"):
        family_vertices(families["m"], {"span_m": 30.0, "leg_height_m": 4.0,
                                        "horizontal_m": 8.0})


def test_m_dip_must_stay_above_hubs():
    families = load_families(DIRECTORY)
    with pytest.raises(ValueError, match="dip"):
        family_vertices(families["m"], {**DIMENSIONS, "dip_m": 4.0})


def _matrix(**extra):
    return expand_cases(
        families=["inverted_u", "m"],
        pipes=PIPES,
        spans_m=[20.0, 30.0, 40.0],
        leg_heights_m=[3.0, 5.0],
        fixed={"horizontal_m": 6.0, "dip_m": 1.5},
        catalogue=DIRECTORY,
        **extra,
    )


def test_worked_matrix_case_count_and_neutral_keys():
    cases = _matrix()
    assert len(cases) == 2 * 2 * 3 * 2 == 24
    assert len({case["case_id"] for case in cases}) == 24
    for case in cases:
        assert tuple(case) == CASE_SCHEMA
        assert case["status"] == "incomplete"
        assert case["material"]["section"].startswith(NOT_ESTABLISHED)
        yaml.safe_load(yaml.safe_dump(case))


def test_case_geometry_and_mesh():
    case = next(c for c in _matrix(elements_per_segment=4)
                if c["case_id"] == "inverted_u-j1-s20-h3")
    geometry = case["geometry"]
    assert geometry["vertices_m"][2] == [20.0, 0.0, 3.0]
    assert geometry["length_m"] == pytest.approx(26.0)
    assert geometry["bend_count"] == 2
    assert geometry["mesh_node_count"] == 3 * 4 + 1


def test_section_from_caller_inputs_with_source():
    section = {"coating_thickness_m": 0.0, "pipe_density_kg_m3": 7850.0,
               "coating_density_kg_m3": 0.0, "contents_density_kg_m3": 1025.0,
               "water_density_kg_m3": 1025.0, "youngs_modulus_pa": 207e9,
               "gravity_m_s2": 9.80665, "source": "caller test inputs"}
    case = _matrix(section=section)[0]
    expected = calculate_section_properties(SectionInputs(
        outer_diameter_m=0.2731, wall_thickness_m=0.0183, coating_thickness_m=0.0,
        pipe_density_kg_m3=7850.0, coating_density_kg_m3=0.0,
        contents_density_kg_m3=1025.0, water_density_kg_m3=1025.0,
        youngs_modulus_pa=207e9, gravity_m_s2=9.80665))
    material = case["material"]
    assert material["section"]["source"] == "caller test inputs"
    assert material["section"]["submerged_weight_n_m"] == pytest.approx(
        expected.submerged_weight_n_m)
    assert material["section"]["bending_stiffness_n_m2"] == pytest.approx(
        expected.bending_stiffness_n_m2)


def test_section_without_source_is_refused():
    with pytest.raises(ValueError, match="source"):
        _matrix(section={"coating_thickness_m": 0.0})


@pytest.mark.parametrize("field,value", [("spans_m", []), ("leg_heights_m", [math.inf])])
def test_bad_ranges_are_refused(field, value):
    kwargs = dict(families=["inverted_u"], pipes=PIPES, spans_m=[20.0],
                  leg_heights_m=[3.0], catalogue=DIRECTORY)
    kwargs[field] = value
    with pytest.raises(ValueError):
        expand_cases(**kwargs)


def test_unknown_family_is_refused():
    with pytest.raises(ValueError, match="family"):
        expand_cases(families=["s"], pipes=PIPES, spans_m=[20.0], leg_heights_m=[3.0],
                     catalogue=DIRECTORY)


def test_seabed_family_is_not_repeated_over_leg_heights():
    cases = expand_cases(families=["u"], pipes=PIPES[:1], spans_m=[20.0, 30.0],
                         leg_heights_m=[3.0, 5.0], fixed={"offset_m": 5.0},
                         catalogue=DIRECTORY)
    assert [c["case_id"] for c in cases] == ["u-j1-s20", "u-j1-s30"]
    assert cases[0]["geometry"]["length_m"] == pytest.approx(30.0)


def test_catalogue_refuses_template_naming_an_unlisted_parameter(tmp_path):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((DIRECTORY / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    data = json.loads((DIRECTORY / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["parameters"] = ["span_m"]  # inverted_u also uses leg_height_m
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError, match="parameter"):
        catalogues.load_rigid_jumpers(tmp_path)

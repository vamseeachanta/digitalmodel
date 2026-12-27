"""SLWR input catalogue, neutral case specs and OrcaFlex bridge (#7290).

Spot values are read back from the converted public OrcaFlex example A05
"Lazy wave with FPSO" held in docs/domains/orcaflex/examples/modular/A05/.
"""

from __future__ import annotations

import copy
import json
import math
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database.slwr_cases import (
    DATABASE_DIR,
    SOURCE_FIELDS,
    expand_cases,
    homogeneous_line_properties,
    load_slwr_rows,
    source_value,
    to_modular_spec,
)

ROOT = Path(__file__).resolve().parents[2]


@pytest.fixture(scope="module")
def rows():
    return load_slwr_rows(DATABASE_DIR)


def _get(row, dotted):
    value = row
    for part in dotted.split("."):
        value = value[int(part)] if part.isdigit() else value[part]
    return value


def test_catalogue_loads_with_citation(rows):
    assert [row["id"] for row in rows] == ["orcina-a05-slwr-fpso"]
    assert rows[0]["citation"]["catalogue_number"] == "A05"
    assert (ROOT / rows[0]["source_dir"]).is_dir()


@pytest.mark.parametrize("field", sorted(SOURCE_FIELDS))
def test_every_value_equals_the_example_file(rows, field):
    row = rows[0]
    expected = source_value(ROOT / row["source_dir"], field)
    assert _get(row, field) == pytest.approx(expected, rel=2e-5, abs=1e-9)


def test_spot_values_in_si(rows):
    row = rows[0]
    # A05 07_lines.yml: water depth 2950 ft, 9 deg hang-off (declination 171), 5625 ft line.
    assert row["water_depth_m"] == pytest.approx(2950 * 0.3048)
    assert row["hang_off"]["angle_from_vertical_deg"] == 180.0 - row["hang_off"]["declination_deg"]
    assert sum(s["length_m"] for s in row["sections"]) == pytest.approx(5625 * 0.3048)
    # 05_line_types.yml: 12 in OD x 10 in ID steel (1 in = 25.400 mm wall), E 4.4277e6 ksf = 212 GPa, 490.06 lb/ft3 = 7850 kg/m3.
    assert row["pipe"]["youngs_modulus_pa"] == pytest.approx(212.0e9, rel=1e-6)
    assert row["pipe"]["steel_density_kg_m3"] == pytest.approx(7850.0, rel=1e-6)
    assert (row["pipe"]["outer_diameter_m"] - row["pipe"]["inner_diameter_m"]) / 2 == pytest.approx(0.0254)


def test_buoyed_section_stiffness_matches_bare_steel(rows):
    # The example's smeared buoyed line carries the bare steel EA and EI:
    # EA = E pi/4 (OD^2 - ID^2) = 4.7266e9 N, EI = E pi/64 (OD^4 - ID^4) = 4.6503e7 N.m2.
    pipe, buoyed = rows[0]["pipe"], rows[0]["buoyed_section"]
    od, id_ = pipe["outer_diameter_m"], pipe["inner_diameter_m"]
    ea = pipe["youngs_modulus_pa"] * math.pi / 4 * (od**2 - id_**2)
    ei = pipe["youngs_modulus_pa"] * math.pi / 64 * (od**4 - id_**4)
    assert ea == pytest.approx(4.7266e9, rel=1e-4)
    assert buoyed["axial_stiffness_n"] == pytest.approx(ea, rel=1e-4)
    assert buoyed["bending_stiffness_nm2"] == pytest.approx(ei, rel=1e-4)


def test_homogeneous_line_mass_by_layers(rows):
    bare = homogeneous_line_properties(rows[0], "bare")
    # Steel 7850 x pi/4 (0.3048^2 - 0.254^2) = 175.018 kg/m; coating 6.096 mm at
    # 800.92 kg/m3 = 4.769 kg/m; lining 3.048 mm at 480.55 kg/m3 = 1.155 kg/m.
    assert bare["mass_per_length_kg_m"] == pytest.approx(175.018 + 4.769 + 1.155, abs=0.01)
    assert bare["outer_diameter_m"] == pytest.approx(0.3048 + 2 * 0.006096)
    assert bare["inner_diameter_m"] == pytest.approx(0.247904)
    assert bare["stress_od_m"] == 0.3048


def test_worked_matrix_3_depths_3_waves_2_contents(rows):
    waves = [{"name": "source", "height_m": 7.62, "period_s": 18.0},
             {"name": "h10", "height_m": 10.0, "period_s": 13.0},
             {"name": "h15", "height_m": 15.0, "period_s": 15.0}]
    contents = [{"name": "operating", "density_kg_m3": None},
                {"name": "flooded", "density_kg_m3": "seawater"}]
    cases = expand_cases(rows, water_depths_m=[899.16, 1200.0, 1500.0],
                         waves=waves, contents=contents)
    assert len(cases) == 18
    assert len({case["case_id"] for case in cases}) == 18
    first = cases[0]
    assert set(first) >= {"geometry", "materials", "environment", "soil", "load_case", "sources"}
    assert first["geometry"]["total_length_m"] == pytest.approx(1714.5)
    deep = next(c for c in cases if c["environment"]["water_depth_m"] == 1500.0)
    scale = 1500.0 / 899.16
    assert deep["geometry"]["total_length_m"] == pytest.approx(2.7432 + (1714.5 - 2.7432) * scale)
    flooded = next(c for c in cases if c["load_case"]["contents"] == "flooded")
    assert flooded["materials"]["contents"]["density_kg_m3"] == pytest.approx(1025.18)
    assert first["soil"]["soil_type"].startswith("not established")


def test_modular_spec_validates(rows):
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    case = expand_cases(rows, water_depths_m=[899.16],
                        waves=[{"name": "source", "height_m": 7.62, "period_s": 18.0}],
                        contents=[{"name": "operating", "density_kg_m3": None}])[0]
    spec = to_modular_spec(case)
    model = ProjectInputSpec.model_validate(spec)
    line = model.riser.lines[0]
    assert line.get_total_length() == pytest.approx(1714.5)
    assert line.end_a.declination == 171.0
    buoyed = next(lt for lt in model.riser.line_types if lt.name == "buoyed")
    assert buoyed.mass_per_length == pytest.approx(0.295585, rel=1e-5)  # te/m
    assert buoyed.axial_stiffness == pytest.approx(4.72657e6, rel=1e-5)  # kN
    assert model.environment.water.depth == pytest.approx(899.16)


def test_expand_rejects_bad_inputs(rows):
    good = dict(waves=[{"name": "a", "height_m": 1.0, "period_s": 5.0}],
                contents=[{"name": "operating", "density_kg_m3": None}])
    with pytest.raises(ValueError):
        expand_cases(rows, water_depths_m=[], **good)
    with pytest.raises(ValueError):
        expand_cases(rows, water_depths_m=[-5.0], **good)
    with pytest.raises(ValueError):
        expand_cases(rows, water_depths_m=[float("nan")], **good)


def _copy_catalogue(tmp_path):
    target = tmp_path / "steel_lazy_wave_risers"
    shutil.copytree(DATABASE_DIR, target)
    return target


def test_unresolved_citation_is_refused(tmp_path):
    target = _copy_catalogue(tmp_path)
    data = json.loads((target / "data.json").read_text())
    data["records"][0]["citation_id"] = "missing"
    (target / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        load_slwr_rows(target)


def test_schema_violation_is_refused(tmp_path):
    target = _copy_catalogue(tmp_path)
    data = json.loads((target / "data.json").read_text())
    bad = copy.deepcopy(data)
    bad["records"][0]["water_depth_m"] = -1
    (target / "data.json").write_text(json.dumps(bad))
    with pytest.raises(CatalogueValidationError):
        load_slwr_rows(target)


def test_sections_equal_the_example_line(rows):
    from digitalmodel.riser_database.slwr_cases import source_sections

    expected = source_sections(ROOT / rows[0]["source_dir"])
    assert [s["line_type"] for s in rows[0]["sections"]] == [s["line_type"] for s in expected]
    for got, want in zip(rows[0]["sections"], expected):
        assert got["length_m"] == pytest.approx(want["length_m"], rel=1e-9)


def test_modular_generator_writes_the_riser(rows, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    case = expand_cases(rows, water_depths_m=[899.16],
                        waves=[{"name": "source", "height_m": 7.62, "period_s": 18.0}],
                        contents=[{"name": "operating", "density_kg_m3": None}])[0]
    spec = ProjectInputSpec.model_validate(to_modular_spec(case))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    import yaml

    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text())
    text = (tmp_path / "includes" / "07_riser_lines.yml").read_text()
    assert "buoyed" in text and "362.712" in text
    assert lines


def test_flex_joint_stiffness_table_equals_the_example(rows):
    from digitalmodel.riser_database.slwr_cases import source_flex_joint_stiffness

    row = rows[0]
    table = row["flex_joint_stiffness"]
    angles, moments = source_flex_joint_stiffness(ROOT / row["source_dir"])
    assert table["end"] == "A"
    assert table["angle_deg"] == angles
    assert table["moment_n_m"] == pytest.approx(moments, rel=2e-6)
    # A05 02_var_data.yml "Flexjoint Stiffness": 20.301771 kip.ft at 1 deg and
    # 140.313621 kip.ft at 15 deg; 1 kip.ft = 4448.2216152605 N x 0.3048 m.
    assert table["moment_n_m"][angles.index(1.0)] == pytest.approx(20.301771 * 4448.2216152605 * 0.3048, rel=2e-6)
    assert table["moment_n_m"][-1] == pytest.approx(140.313621 * 4448.2216152605 * 0.3048, rel=2e-6)
    assert (angles[0], table["moment_n_m"][0]) == (0.0, 0.0)
    assert not any("flex-joint rotational stiffness" in gap for gap in row["gaps"])


def test_neutral_spec_carries_the_end_a_stiffness_table(rows):
    case = expand_cases(rows, water_depths_m=[rows[0]["water_depth_m"]],
                        waves=[{"name": "cited", "height_m": 7.62, "period_s": 18.0}],
                        contents=[{"name": "cited", "density_kg_m3": None}])[0]
    end_a = case["geometry"]["end_a_bending_stiffness"]
    assert end_a["angle_deg"] == rows[0]["flex_joint_stiffness"]["angle_deg"]
    assert end_a["moment_n_m"] == rows[0]["flex_joint_stiffness"]["moment_n_m"]
    # The bridge writes the table at End A (test_slwr_flexjoint_bridge_7290.py).
    spec = to_modular_spec(case)
    (table,) = spec["riser"]["end_stiffness_tables"]
    assert spec["riser"]["lines"][0]["end_a"]["bending_stiffness_table"] == table["name"]
    assert table["angle"] == end_a["angle_deg"]


@pytest.mark.parametrize("change", [
    lambda t: t["moment_n_m"].pop(),
    lambda t: t["moment_n_m"].__setitem__(0, 1.0),
    lambda t: t["angle_deg"].__setitem__(2, t["angle_deg"][1]),
])
def test_bad_flex_joint_stiffness_table_is_refused(tmp_path, change):
    target = _copy_catalogue(tmp_path)
    data = json.loads((target / "data.json").read_text())
    change(data["records"][0]["flex_joint_stiffness"])
    (target / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="flex-joint stiffness"):
        load_slwr_rows(target)


def _expand(rows, depths=(1500,), waves=None):
    return expand_cases(rows, water_depths_m=depths,
                        waves=waves or [dict(name="storm", height_m=6, period_s=18)],
                        contents=[dict(name="oil", density_kg_m3=None),
                                  dict(name="wet", density_kg_m3="seawater")])


def test_scale_about_rotated_hang_off(rows):
    row = copy.deepcopy(rows[0])
    row.update(water_depth_m=1000, touchdown_anchor_m=[600, 800, 0])
    row["hang_off"].update(host_position_m=[0, -10, 0], position_on_host_m=[10, 0, 0],
                           host_heading_deg=90)
    assert _expand([row])[0]["geometry"]["touchdown_anchor_m"] == pytest.approx([900, 1200, 0])


def test_independent_geometry(rows):
    a, b = [c["geometry"] for c in _expand(copy.deepcopy(rows))]
    original = copy.deepcopy(b)
    a["sections"][1]["length_m"] += 200
    a["touchdown_anchor_m"][1] += 20
    a["hang_off"]["host_position_m"][0] += 10
    assert b == original


def test_distinct_depths_and_repeated_wave_names(rows):
    assert len({c["case_id"] for c in _expand(rows, [1000.001, 1000.003])}) == 4
    with pytest.raises(ValueError, match="duplicate"):
        _expand(rows, waves=[dict(name="storm", height_m=h, period_s=18) for h in (6, 12)])


@pytest.mark.parametrize("raw", ["true", "false", ".nan", "-1", "0"])
def test_source_water_depth_is_a_positive_measurement(tmp_path, raw):
    (tmp_path / "includes").mkdir()
    (tmp_path / "includes/03_environment.yml").write_text(f"Environment: {{WaterDepth: {raw}}}")
    with pytest.raises((ValueError, TypeError), match="water_depth"):
        source_value(tmp_path, "water_depth_m")

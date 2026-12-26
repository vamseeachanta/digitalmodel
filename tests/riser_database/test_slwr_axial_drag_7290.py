"""Axial drag and the buoyed drag diameter of the SLWR row in the bridge (#7290).

The A05 "Lazy wave with FPSO" example (Orcina, OrcaFlex 11.5e; converted copy
in ``docs/domains/orcaflex/examples/modular/A05/``, ``includes/05_line_types.yml``)
gives axial drag Cdz 0.008 for the Flex joint and Lazy Bare line types and
0.25 for Lazy Straked; the Lazy Buoyed line type has axial Cd
0.100807126929134 (``Cd`` index 2) and NormalDragLiftDiameter and
AxialDragLiftDiameter 1.04 ft, against an OD of 2.22863108489382 ft.
"""

from __future__ import annotations

import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database.slwr_cases import (
    DATABASE_DIR,
    SOURCE_FIELDS,
    expand_cases,
    load_slwr_rows,
    source_value,
    to_modular_spec,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[2]
FT = 0.3048
FIELDS = ["drag_axial.flex_joint", "drag_axial.straked", "drag_axial.bare",
          "drag_axial.buoyed", "buoyed_section.drag_diameter_m"]


@pytest.fixture(scope="module")
def rows():
    return load_slwr_rows()


@pytest.fixture(scope="module")
def case(rows):
    return expand_cases(rows, water_depths_m=[rows[0]["water_depth_m"]],
                        waves=[{"name": "cited", "height_m": 7.62, "period_s": 18.0}],
                        contents=[{"name": "cited", "density_kg_m3": None}])[0]


@pytest.mark.parametrize("field", FIELDS)
def test_fields_are_read_back_from_the_example(rows, field):
    assert field in SOURCE_FIELDS
    head, key = field.split(".")
    got = rows[0][head][key]
    assert got == pytest.approx(source_value(ROOT / rows[0]["source_dir"], field), rel=1e-9)


def test_spot_values(rows):
    row = rows[0]
    assert row["drag_axial"] == {"flex_joint": 0.008, "straked": 0.25, "bare": 0.008,
                                 "buoyed": 0.100807126929134}
    assert row["buoyed_section"]["drag_diameter_m"] == pytest.approx(1.04 * FT, rel=1e-12)


def test_neutral_spec_carries_axial_drag_and_drag_diameter(case):
    types = case["materials"]["line_types"]
    assert {k: v["axial_drag_coefficient"] for k, v in types.items()} == {
        "flex_joint": 0.008, "straked": 0.25, "bare": 0.008, "buoyed": 0.100807126929134}
    assert types["buoyed"]["drag_diameter_m"] == pytest.approx(1.04 * FT, rel=1e-12)
    for kind in ("flex_joint", "straked", "bare"):
        assert types[kind]["drag_diameter_m"] is None  # OrcaFlex default: the OD


def test_bridge_writes_axial_drag_and_drag_diameter(case):
    spec = ProjectInputSpec.model_validate(to_modular_spec(case))
    by_name = {lt.name: lt for lt in spec.riser.line_types}
    assert by_name["straked"].axial_drag_coefficient == 0.25
    assert by_name["buoyed"].axial_drag_coefficient == 0.100807126929134
    assert by_name["buoyed"].drag_diameter == pytest.approx(1.04 * FT, rel=1e-12)
    assert by_name["bare"].drag_diameter is None


def test_generated_line_types_hold_the_example_values(case, tmp_path):
    spec = ProjectInputSpec.model_validate(to_modular_spec(case))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    text = (tmp_path / "includes" / "05_riser_line_types.yml").read_text()
    types = {lt["Name"]: lt for lt in yaml.safe_load(text)["LineTypes"]}
    assert types["straked"]["Cd"][2] == 0.25
    assert types["buoyed"]["Cd"] == ["Lazy Buoyed drag", None, 0.100807126929134]
    assert types["buoyed"]["NormalDragLiftDiameter"] == pytest.approx(1.04 * FT, rel=1e-12)
    assert types["buoyed"]["AxialDragLiftDiameter"] == pytest.approx(1.04 * FT, rel=1e-12)
    assert types["bare"]["NormalDragLiftDiameter"] is None


def test_drag_diameter_must_be_positive():
    from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import RiserLineType
    base = {"name": "x", "outer_diameter": 0.5, "inner_diameter": 0.3,
            "mass_per_length": 0.1, "bending_stiffness": 1.0, "axial_stiffness": 1.0}
    assert RiserLineType(**base).drag_diameter is None
    with pytest.raises(ValueError):
        RiserLineType(**base, drag_diameter=0.0)


def test_negative_axial_drag_is_refused(tmp_path):
    target = tmp_path / "catalogue"
    shutil.copytree(DATABASE_DIR, target)
    data = json.loads((target / "data.json").read_text())
    data["records"][0]["drag_axial"]["straked"] = -0.25
    (target / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        load_slwr_rows(target)


@pytest.mark.parametrize("field,value", [
    ("drag_diameter", True), ("drag_diameter", float("inf")),
    ("axial_added_mass_coefficient", True), ("axial_added_mass_coefficient", False),
    ("axial_added_mass_coefficient", float("inf")),
])
def test_invalid_buoyed_hydrodynamics_rejected_from_yaml(case, tmp_path, field, value):
    spec = to_modular_spec(case)
    buoyed = next(lt for lt in spec["riser"]["line_types"] if lt["name"] == "buoyed")
    buoyed[field] = value
    path = tmp_path / "spec.yml"
    path.write_text(yaml.safe_dump(spec), encoding="utf-8")
    with pytest.raises(ValueError, match=field):
        ModularModelGenerator(path).generate(tmp_path / "output")

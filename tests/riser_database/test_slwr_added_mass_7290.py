"""Added mass of the SLWR row in the bridge (#7290).

The A05 "Lazy wave with FPSO" example (Orcina, OrcaFlex 11.5e; converted copy
in ``docs/domains/orcaflex/examples/modular/A05/``, ``includes/05_line_types.yml``)
gives Can 1 and Caz 0 for the Flex joint, Lazy Straked and Lazy Bare line
types; the Lazy Buoyed line type has ``Ca`` [0.598266961162241, ~,
0.401733038837759] (normal x, normal y same as x, axial).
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
KINDS = ("flex_joint", "straked", "bare", "buoyed")
FIELDS = [f"added_mass_{d}.{k}" for d in ("normal", "axial") for k in KINDS]
BUOYED_CAN, BUOYED_CAZ = 0.598266961162241, 0.401733038837759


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
    assert got == pytest.approx(source_value(ROOT / rows[0]["source_dir"], field), rel=1e-12)


def test_spot_values(rows):
    row = rows[0]
    assert row["added_mass_normal"] == {"flex_joint": 1, "straked": 1, "bare": 1,
                                        "buoyed": BUOYED_CAN}
    assert row["added_mass_axial"] == {"flex_joint": 0, "straked": 0, "bare": 0,
                                       "buoyed": BUOYED_CAZ}


def test_neutral_spec_carries_added_mass(case):
    types = case["materials"]["line_types"]
    assert {k: v["added_mass_coefficient"] for k, v in types.items()} == {
        "flex_joint": 1, "straked": 1, "bare": 1, "buoyed": BUOYED_CAN}
    assert {k: v["axial_added_mass_coefficient"] for k, v in types.items()} == {
        "flex_joint": 0, "straked": 0, "bare": 0, "buoyed": BUOYED_CAZ}


def test_generated_line_types_hold_the_example_added_mass(case, tmp_path):
    spec = ProjectInputSpec.model_validate(to_modular_spec(case))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    text = (tmp_path / "includes" / "05_riser_line_types.yml").read_text()
    types = {lt["Name"]: lt for lt in yaml.safe_load(text)["LineTypes"]}
    assert types["buoyed"]["Ca"] == [BUOYED_CAN, None, BUOYED_CAZ]
    for kind in ("flex_joint", "straked", "bare"):
        assert types[kind]["Ca"] == [1, None, 0]


def test_axial_added_mass_defaults_to_zero():
    from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import RiserLineType
    base = {"name": "x", "outer_diameter": 0.5, "inner_diameter": 0.3,
            "mass_per_length": 0.1, "bending_stiffness": 1.0, "axial_stiffness": 1.0}
    assert RiserLineType(**base).axial_added_mass_coefficient == 0
    with pytest.raises(ValueError):
        RiserLineType(**base, axial_added_mass_coefficient=-0.1)


def test_negative_added_mass_is_refused(tmp_path):
    target = tmp_path / "catalogue"
    shutil.copytree(DATABASE_DIR, target)
    data = json.loads((target / "data.json").read_text())
    data["records"][0]["added_mass_axial"]["buoyed"] = -0.4
    (target / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        load_slwr_rows(target)

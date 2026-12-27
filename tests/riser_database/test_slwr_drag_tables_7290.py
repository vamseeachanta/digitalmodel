"""Reynolds-number drag tables of the SLWR row written as OrcaFlex variable data (#7290).

The A05 "Lazy wave with FPSO" example (Orcina, OrcaFlex 11.5e; converted copy
in ``docs/domains/orcaflex/examples/modular/A05/``) gives the Flex joint and
Lazy Bare line types the normal drag table "Generic Drag" and the Lazy Buoyed
line type the table "Lazy Buoyed drag" (``02_var_data.yml``, VariableData
Dragcoefficient, Reynolds number against Cd). The Lazy Straked line type has a
constant Cdn of 1.6. The Reynolds number uses the environment's kinematic
viscosity, 15e-6 ft2/s, calculated in the flow direction (``03_environment.yml``).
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
    expand_cases,
    load_slwr_rows,
    source_drag_table,
    to_modular_spec,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[2]
FT2 = 0.3048**2


@pytest.fixture(scope="module")
def rows():
    return load_slwr_rows()


@pytest.fixture(scope="module")
def case(rows):
    return expand_cases(rows, water_depths_m=[rows[0]["water_depth_m"]],
                        waves=[{"name": "cited", "height_m": 7.62, "period_s": 18.0}],
                        contents=[{"name": "cited", "density_kg_m3": None}])[0]


@pytest.mark.parametrize(("kind", "name"), [("bare", "Generic Drag"),
                                            ("buoyed", "Lazy Buoyed drag")])
def test_row_tables_equal_the_example_tables(rows, kind, name):
    row = rows[0]
    table = row["drag_reynolds_tables"][kind]
    assert table["source_name"] == name
    reynolds, cdn = source_drag_table(ROOT / row["source_dir"], name)
    assert table["reynolds_number"] == pytest.approx(reynolds, rel=1e-12)
    assert table["cdn"] == pytest.approx(cdn, rel=1e-12)


def test_spot_values_of_the_tables(rows):
    tables = rows[0]["drag_reynolds_tables"]
    # A05 02_var_data.yml "Generic Drag": Cd 1.2 to Re 240e3, 0.4 at Re 510e3.
    bare = dict(zip(tables["bare"]["reynolds_number"], tables["bare"]["cdn"]))
    assert bare[240e3] == 1.2 and bare[510e3] == 0.4 and bare[25e6] == 0.7
    # "Lazy Buoyed drag": 1.44286712598425 to Re 240e3, 0.720867125984252 at Re 510e3.
    buoyed = dict(zip(tables["buoyed"]["reynolds_number"], tables["buoyed"]["cdn"]))
    assert buoyed[240e3] == 1.44286712598425 and buoyed[510e3] == 0.720867125984252


def test_reynolds_basis_equals_the_example_environment(rows):
    tables = rows[0]["drag_reynolds_tables"]
    assert tables["kinematic_viscosity_m2_s"] == pytest.approx(15e-6 * FT2, rel=1e-9)
    assert tables["reynolds_number_calculation"] == "Flow direction"


def test_neutral_spec_names_a_table_per_line_type(case):
    types = case["materials"]["line_types"]
    assert types["flex_joint"]["drag_table"] == types["bare"]["drag_table"] == "Generic Drag"
    assert types["buoyed"]["drag_table"] == "Lazy Buoyed drag"
    assert types["straked"]["drag_table"] is None
    assert types["straked"]["drag_coefficient"] == 1.6
    names = [t["name"] for t in case["materials"]["drag_tables"]]
    assert names == ["Generic Drag", "Lazy Buoyed drag"]
    env = case["environment"]
    assert env["kinematic_viscosity_m2_s"] == pytest.approx(15e-6 * FT2, rel=1e-9)
    assert env["reynolds_number_calculation"] == "Flow direction"


def test_bridge_writes_the_tables_and_the_viscosity(case):
    spec = to_modular_spec(case)
    riser = spec["riser"]
    assert [t["name"] for t in riser["drag_tables"]] == ["Generic Drag", "Lazy Buoyed drag"]
    cd = {lt["name"]: lt["drag_coefficient"] for lt in riser["line_types"]}
    assert cd == {"flex_joint": "Generic Drag", "straked": 1.6, "bare": "Generic Drag",
                  "buoyed": "Lazy Buoyed drag"}
    raw = spec["environment"]["raw_properties"]
    assert raw["KinematicViscosity"] == pytest.approx(15e-6 * FT2, rel=1e-9)
    assert raw["ReynoldsNumberCalculation"] == "Flow direction"
    ProjectInputSpec.model_validate(spec)


def test_generated_model_holds_the_tables(case, tmp_path):
    spec = ProjectInputSpec.model_validate(to_modular_spec(case))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    includes = tmp_path / "includes"
    var_data = yaml.safe_load((includes / "02_var_data.yml").read_text())["VariableData"]
    tables = {t["Name"]: t["IndependentValue, DependentValue"]
              for t in var_data["Dragcoefficient"]}
    assert set(tables) == {"Generic Drag", "Lazy Buoyed drag"}
    assert tables["Generic Drag"][7] == [425e3, 0.42]
    environment = yaml.safe_load((includes / "03_environment.yml").read_text())["Environment"]
    assert environment["KinematicViscosity"] == pytest.approx(15e-6 * FT2, rel=1e-9)


def _copy(tmp_path):
    target = tmp_path / "catalogue"
    shutil.copytree(DATABASE_DIR, target)
    return target


def _write_change(target, change):
    data = json.loads((target / "data.json").read_text())
    change(data["records"][0]["drag_reynolds_tables"], data["records"][0])
    (target / "data.json").write_text(json.dumps(data))


@pytest.mark.parametrize("change", [
    lambda t, r: t["bare"]["reynolds_number"].reverse(),          # Re not increasing
    lambda t, r: t["bare"]["cdn"].pop(),                          # lengths differ
    lambda t, r: t["buoyed"]["cdn"].__setitem__(0, 1.3),           # first Cd is not the plateau
    lambda t, r: r["drag_subcritical"].__setitem__("bare", 1.0),  # plateau differs from table
])
def test_bad_drag_table_is_refused(tmp_path, change):
    target = _copy(tmp_path)
    _write_change(target, change)
    with pytest.raises(CatalogueValidationError, match="drag"):
        load_slwr_rows(target)


def test_negative_drag_is_refused_by_the_schema(tmp_path):
    target = _copy(tmp_path)
    _write_change(target, lambda t, r: t["bare"]["cdn"].__setitem__(5, -0.1))
    with pytest.raises(CatalogueValidationError):
        load_slwr_rows(target)


def test_swapped_drag_tables_refused(tmp_path):
    target = _copy(tmp_path)

    def swap(tables, row):
        bare, buoyed = tables["bare"], tables["buoyed"]
        bare["line_types"], buoyed["line_types"] = buoyed["line_types"], bare["line_types"]

    _write_change(target, swap)
    with pytest.raises(CatalogueValidationError, match="drag"):
        load_slwr_rows(target)

"""SCR modular case carries the Reynolds-number normal drag table (#7289).

Comparator: the public Orcina A05 model files under
``docs/domains/orcaflex/examples/modular/A05/<model>/includes``, read here and
not from the catalogue: the ``Dragcoefficient`` variable-data table of
``02_var_data.yml`` (Reynolds number against Cdn, both dimensionless), the Cdn
of each line type in ``05_line_types.yml`` and the environment's
``KinematicViscosity`` (ft^2/s) and ``ReynoldsNumberCalculation`` in
``03_environment.yml``. 1 ft^2 = 0.09290304 m^2 (exact, 1 ft = 0.3048 m).
"""

from __future__ import annotations

import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.scr_cases import modular_case
from digitalmodel.parametrics.case_spec import CaseSpecError
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

from .test_scr_modular_case_7289 import _layout_from_example

ROOT = Path(__file__).resolve().parents[2]
A05 = ROOT / "docs/domains/orcaflex/examples/modular/A05"
FT2_IN_M2 = 0.3048**2
MODELS = {
    "a05-semisub-flexjoint": "A05 Catenary with semisub",
    "a05-spar-flexjoint": "A05 Catenary with spar",
}
# Modular line type -> source line type it stands for.
SOURCE_LINE_TYPE = {"flex_joint": "Flexjoint", "straked": "Straked", "riser_pipe": "Riser Pipe",
                    "flowline": "Flowline"}


def _inc(row_id):
    return A05 / MODELS[row_id] / "includes"


def _load(row_id, name):
    return yaml.safe_load((_inc(row_id) / name).read_text(encoding="utf-8"))


def _source_drag(row_id):
    (table,) = _load(row_id, "02_var_data.yml")["VariableData"]["Dragcoefficient"]
    pairs = table["IndependentValue, DependentValue"]
    return table["Name"], [float(r) for r, _ in pairs], [float(c) for _, c in pairs]


def _source_cdn(row_id):
    return {lt["Name"]: lt["Cdn"] for lt in _load(row_id, "05_line_types.yml")["LineTypes"]}


@pytest.mark.parametrize("row_id", sorted(MODELS))
def test_drag_table_matches_the_source_file(row_id):
    out = modular_case(row_id, layout=_layout_from_example())
    name, reynolds, cdn = _source_drag(row_id)
    (table,) = out["structure"]["drag_tables"]
    assert table == {"name": name, "reynolds_number": reynolds, "drag_coefficient": cdn}


@pytest.mark.parametrize("row_id", sorted(MODELS))
def test_each_line_type_takes_the_source_cdn(row_id):
    out = modular_case(row_id, layout=_layout_from_example())
    cdn = _source_cdn(row_id)
    got = {lt["name"]: lt["drag_coefficient"] for lt in out["line_types"]}
    assert got == {name: cdn[src] for name, src in SOURCE_LINE_TYPE.items()}


@pytest.mark.parametrize("row_id", sorted(MODELS))
def test_viscosity_and_reynolds_basis_from_the_source(row_id):
    out = modular_case(row_id, layout=_layout_from_example())
    env = _load(row_id, "03_environment.yml")["Environment"]
    assert out["environment"]["kinematic_viscosity_m2_s"] == pytest.approx(
        float(env["KinematicViscosity"]) * FT2_IN_M2, rel=1e-12)
    # 15e-6 ft^2/s x 0.09290304 m^2/ft^2
    assert out["environment"]["kinematic_viscosity_m2_s"] == pytest.approx(1.3935456e-6, rel=1e-12)
    assert out["environment"]["reynolds_number_calculation"] == env["ReynoldsNumberCalculation"]


def test_drag_table_is_no_longer_listed_as_not_carried():
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    gaps = " ".join(out["not_established"])
    assert "drag table" not in gaps
    assert "straked sections are not carried" not in gaps and "current" in gaps


def test_generated_model_writes_table_cd_and_viscosity(tmp_path):
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    name, reynolds, cdn = _source_drag("a05-semisub-flexjoint")
    ModularModelGenerator.from_spec(to_modular_spec(out)).generate(tmp_path)
    inc = tmp_path / "includes"
    var = yaml.safe_load((inc / "02_var_data.yml").read_text(encoding="utf-8"))["VariableData"]
    (table,) = var["Dragcoefficient"]
    assert table["Name"] == name
    assert table["IndependentValue, DependentValue"] == [[r, c] for r, c in zip(reynolds, cdn)]
    assert [t["Name"] for t in var["Bendingconnectionstiffness"]] == ["Flexjoint Stiffness"]
    types = yaml.safe_load((inc / "05_riser_line_types.yml").read_text(encoding="utf-8"))["LineTypes"]
    assert {lt["Name"]: lt["Cd"][0] for lt in types} == {
        "flex_joint": name, "straked": 1.6, "riser_pipe": name, "flowline": name}
    env = yaml.safe_load((inc / "03_environment.yml").read_text(encoding="utf-8"))["Environment"]
    assert env["KinematicViscosity"] == pytest.approx(1.3935456e-6, rel=1e-12)
    assert env["ReynoldsNumberCalculation"] == "Flow direction"


def test_line_type_naming_an_unknown_drag_table_is_refused():
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    out["line_types"][1]["drag_coefficient"] = "no such table"
    with pytest.raises(Exception, match="no such table"):
        to_modular_spec(out)


@pytest.mark.parametrize("edit, match", [
    (lambda t: t.update(drag_coefficient=t["drag_coefficient"][:-1]), "Reynolds numbers but"),
    (lambda t: t["reynolds_number"].reverse(), "increase"),
    (lambda t: t["drag_coefficient"].__setitem__(0, -0.1), "negative"),
])
def test_malformed_drag_table_is_refused(edit, match):
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    edit(out["structure"]["drag_tables"][0])
    with pytest.raises(Exception, match=match):
        to_modular_spec(out)


@pytest.mark.parametrize("value", [0, -1e-6, float("nan"), None, True])
def test_invalid_viscosity_is_refused(value):
    case = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    case["environment"]["kinematic_viscosity_m2_s"] = value
    with pytest.raises(CaseSpecError, match="kinematic_viscosity_m2_s"):
        to_modular_spec(case)


@pytest.mark.parametrize("value", ["typo", None, 1])
def test_unknown_reynolds_basis_is_refused(value):
    case = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    case["environment"]["reynolds_number_calculation"] = value
    with pytest.raises(CaseSpecError, match="reynolds_number_calculation"):
        to_modular_spec(case)


@pytest.mark.parametrize("mode", ["Nominal", "Cross flow", "Flow direction"])
def test_reynolds_basis_is_preserved(mode, tmp_path):
    case = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    case["environment"]["reynolds_number_calculation"] = mode
    spec = to_modular_spec(case)
    assert spec.environment.raw_properties["ReynoldsNumberCalculation"] == mode

    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    path = tmp_path / "includes" / "03_environment.yml"
    env = yaml.safe_load(path.read_text(encoding="utf-8"))["Environment"]
    assert env["ReynoldsNumberCalculation"] == mode


@pytest.mark.parametrize("column, value", [("reynolds_number", True), ("drag_coefficient", False)])
def test_boolean_drag_table_entry_is_refused(column, value):
    case = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    case["structure"]["drag_tables"][0][column][0] = value
    with pytest.raises(CaseSpecError, match=column):
        to_modular_spec(case)


@pytest.mark.parametrize("edit, error", [
    ("duplicate", "duplicate.*Riser Pipe"),
    ("missing", "a05-semisub-flexjoint.*normal_drag"),
])
def test_modular_case_needs_unambiguous_normal_drag(tmp_path, edit, error):
    directory = tmp_path / "catalogue"
    shutil.copytree(ROOT / "data/scr_configurations", directory)
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "a05-semisub-flexjoint")
    if edit == "missing":
        del row["normal_drag"]
    else:
        # Keep both drag lists in the same order so the only ambiguity is Cdn.
        row["normal_drag"]["line_type_cdn"].append({"line_type": "Riser Pipe", "cdn": 0.9})
        axial = row["axial_drag"]["line_type_cdz"]
        axial.append(next(item for item in axial if item["line_type"] == "Riser Pipe"))
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match=error):
        modular_case(row["id"], layout=_layout_from_example(), directory=directory)


def test_real_catalogue_rows_pass_the_normal_drag_rules():
    """Every committed catalogue row carries normal_drag, one Cdn per line type.

    The catalogue loader applies the duplicate-line-type check, so a load of
    the committed ``data/scr_configurations`` is the check on the real rows.
    The two flex-joint rows are also compared with the A05 source files above.
    """
    from digitalmodel.data_systems.engineering_databases import load_scr_configurations

    rows = load_scr_configurations(ROOT / "data/scr_configurations")
    assert sorted(r["id"] for r in rows) == [
        "a05-semisub-flexjoint", "a05-semisub-tsj", "a05-spar-flexjoint"]
    for row in rows:
        names = [item["line_type"] for item in row["normal_drag"]["line_type_cdn"]]
        assert len(names) == len(set(names)) == 4, row["id"]
        cdn = {item["line_type"]: item["cdn"] for item in row["normal_drag"]["line_type_cdn"]}
        assert cdn["Riser Pipe"] == row["normal_drag"]["reynolds_table"]["source_name"], row["id"]
        assert cdn["Straked"] == 1.6, row["id"]

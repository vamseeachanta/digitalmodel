# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""SCR normal drag inputs in the catalogue (#7289).

Comparator: each A05 line type names its normal drag coefficient ``Cdn`` in
``05_line_types.yml``: either a constant or the variable-data table "Generic
Drag", held in ``02_var_data.yml`` as Reynolds number against Cdn (both
dimensionless, so no unit conversion). ``03_environment.yml`` sets how the
solver forms the Reynolds number (``ReynoldsNumberCalculation``). The
catalogue records the table, that setting and the Cdn of each line type the
row's line uses, in the order of first use along the line.
"""

import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/scr_configurations"
A05 = ROOT / "docs/domains/orcaflex/examples/modular/A05"
FT2 = 0.3048**2  # 1 ft^2 in m^2 (NIST SP 811, 2008, Appendix B)
ROWS = {
    "a05-semisub-flexjoint": ("A05 Catenary with semisub", "Riser with Flexjoint"),
    "a05-semisub-tsj": ("A05 Catenary with semisub", "Riser with TSJ"),
    "a05-spar-flexjoint": ("A05 Catenary with spar", "Riser"),
}


def _model(name, part):
    return yaml.safe_load((A05 / name / "includes" / part).read_text(encoding="utf-8"))


def _source(row_id):
    name, line_name = ROWS[row_id]
    (line,) = [x for x in _model(name, "07_lines.yml")["Lines"] if x["Name"] == line_name]
    used = list(dict.fromkeys(s[0] for s in line["LineType, Length, TargetSegmentLength"]))
    types = {t["Name"]: t["Cdn"] for t in _model(name, "05_line_types.yml")["LineTypes"]}
    (table,) = _model(name, "02_var_data.yml")["VariableData"]["Dragcoefficient"]
    pairs = table["IndependentValue, DependentValue"]
    environment = _model(name, "03_environment.yml")["Environment"]
    return {
        "line_type_cdn": [{"line_type": t, "cdn": types[t]} for t in used],
        "table": {
            "source_name": table["Name"],
            "reynolds_number": [float(r) for r, _ in pairs],
            "cdn": [float(c) for _, c in pairs],
        },
        "reynolds_number_calculation": environment["ReynoldsNumberCalculation"],
        # The models' LengthUnits are ft, so KinematicViscosity is in ft^2/s.
        "kinematic_viscosity_m2_per_s": float(environment["KinematicViscosity"]) * FT2,
    }


def rows():
    return {row["id"]: row for row in catalogues.load_scr_configurations(DIRECTORY)}


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_normal_drag_equals_the_source_model(row_id):
    drag = rows()[row_id]["normal_drag"]
    source = _source(row_id)
    assert drag["reynolds_number_calculation"] == source["reynolds_number_calculation"]
    assert drag["line_type_cdn"] == source["line_type_cdn"]
    assert drag["reynolds_table"] == source["table"]
    assert drag["kinematic_viscosity_m2_per_s"] == pytest.approx(source["kinematic_viscosity_m2_per_s"], rel=1e-12)


def test_spot_values():
    drag = rows()["a05-semisub-flexjoint"]["normal_drag"]
    table = drag["reynolds_table"]
    # Generic Drag: 16 points from Re 1e4 (Cdn 1.2) to 2.5e7 (Cdn 0.7); minimum 0.4 at Re 5.1e5.
    assert len(table["reynolds_number"]) == 16
    assert (table["reynolds_number"][0], table["cdn"][0]) == (1.0e4, 1.2)
    assert (table["reynolds_number"][-1], table["cdn"][-1]) == (2.5e7, 0.7)
    assert min(table["cdn"]) == 0.4
    assert table["reynolds_number"][table["cdn"].index(0.4)] == 5.1e5
    # The straked sections take a constant Cdn of 1.6 instead of the table.
    assert {"line_type": "Straked", "cdn": 1.6} in drag["line_type_cdn"]
    assert drag["reynolds_number_calculation"] == "Flow direction"
    # 15e-6 ft^2/s in the source model.
    assert drag["kinematic_viscosity_m2_per_s"] == pytest.approx(1.3935456e-6, rel=1e-9)


@pytest.mark.parametrize("edit", ["length", "order", "zero_re", "negative_cd", "unknown_table"])
def test_bad_drag_inputs_refused(tmp_path, edit):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "a05-semisub-flexjoint")
    drag = row["normal_drag"]
    table = drag["reynolds_table"]
    if edit == "length":
        table["cdn"].pop()
    elif edit == "order":
        table["reynolds_number"][2] = table["reynolds_number"][1]
    elif edit == "zero_re":
        table["reynolds_number"][0] = 0.0
    elif edit == "negative_cd":
        table["cdn"][3] = -0.1
    else:
        drag["line_type_cdn"][0]["cdn"] = "Other Drag"
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_scr_configurations(directory)

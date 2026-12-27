# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""SCR flex-joint stiffness tables in the catalogue (#7289).

Comparator: the End A ``ConnectionxBendingStiffness`` of each A05 flex-joint
line names the variable-data table "Flexjoint Stiffness" (``07_lines.yml``),
held in ``02_var_data.yml`` as deflection angle (deg) against restoring moment
(kip.ft; the models' ``ForceUnits: kpf`` and ``LengthUnits: ft``). The
catalogue holds the moment in N.m: 1 kip.ft = 4448.2216152605 N x 0.3048 m
(NIST SP 811, 2008, Appendix B). The stress-joint row's End A is ``Infinity``
(no table), so that row carries none.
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
KIP_FT = 4448.2216152605 * 0.3048
FLEX_ROWS = {
    "a05-semisub-flexjoint": ("A05 Catenary with semisub", "Riser with Flexjoint"),
    "a05-spar-flexjoint": ("A05 Catenary with spar", "Riser"),
}


def _model(name, part):
    return yaml.safe_load((A05 / name / "includes" / part).read_text(encoding="utf-8"))


def _source_table(row_id):
    name, line_name = FLEX_ROWS[row_id]
    (line,) = [x for x in _model(name, "07_lines.yml")["Lines"] if x["Name"] == line_name]
    end_a = line["ConnectionxBendingStiffness, ConnectionyBendingStiffness"][0]
    assert end_a == ["Flexjoint Stiffness", None]
    tables = _model(name, "02_var_data.yml")["VariableData"]["Bendingconnectionstiffness"]
    (table,) = [t for t in tables if t["Name"] == end_a[0]]
    pairs = table["IndependentValue, DependentValue"]
    return [float(a) for a, _ in pairs], [float(m) * KIP_FT for _, m in pairs]


def rows():
    return {row["id"]: row for row in catalogues.load_scr_configurations(DIRECTORY)}


@pytest.mark.parametrize("row_id", sorted(FLEX_ROWS))
def test_flex_joint_table_equals_the_source_model(row_id):
    table = rows()[row_id]["flex_joint_stiffness"]
    angles, moments = _source_table(row_id)
    assert table["end"] == "A"
    assert table["source_name"] == "Flexjoint Stiffness"
    assert table["angle_deg"] == angles
    assert table["moment_n_m"] == pytest.approx(moments, rel=1e-8)


def test_spot_values_in_kip_ft():
    loaded = rows()
    semi = loaded["a05-semisub-flexjoint"]["flex_joint_stiffness"]
    spar = loaded["a05-spar-flexjoint"]["flex_joint_stiffness"]
    # Semisubmersible: 30 points to 14.99 deg, 133.63202 kip.ft at 14.99 deg,
    # 19.33502 kip.ft at 0.99 deg.
    assert len(semi["angle_deg"]) == 30
    assert semi["moment_n_m"][-1] / KIP_FT == pytest.approx(133.63202, rel=1e-9)
    assert semi["moment_n_m"][semi["angle_deg"].index(0.99)] / KIP_FT == pytest.approx(19.33502)
    # Spar: 25 points to 15 deg, 140.313621 kip.ft at 15 deg.
    assert len(spar["angle_deg"]) == 25
    assert spar["moment_n_m"][-1] / KIP_FT == pytest.approx(140.313621, rel=1e-9)


def test_stress_joint_row_has_no_table():
    assert "flex_joint_stiffness" not in rows()["a05-semisub-tsj"]


@pytest.mark.parametrize("edit", ["length", "order", "origin", "negative"])
def test_bad_tables_refused(tmp_path, edit):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "a05-semisub-flexjoint")
    table = row["flex_joint_stiffness"]
    if edit == "length":
        table["moment_n_m"].pop()
    elif edit == "order":
        table["angle_deg"][2] = table["angle_deg"][1]
    elif edit == "origin":
        table["moment_n_m"][0] = 1.0
    else:
        table["moment_n_m"][3] = -1.0
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_scr_configurations(directory)

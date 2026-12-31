# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""SCR tapered stress-joint profile in the catalogue (#7289).

Comparator: the A05 semisub model's line "Riser with TSJ" starts at End A with
a section of line type ``TSJ`` (``07_lines.yml``). That line type's OD names
the variable-data table "TSJ Profile" (``05_line_types.yml``), held in
``02_var_data.yml`` under ``Linetypediameter`` as arc length along the section
against OD. The models' LengthUnits are ft (``01_general.yml``); values are
converted at 1 ft = 0.3048 m (NIST SP 811, 2008, Appendix B).
"""

import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/scr_configurations"
MODEL = ROOT / "docs/domains/orcaflex/examples/modular/A05/A05 Catenary with semisub/includes"
FT = 0.3048
ROW = "a05-semisub-tsj"


def _model(part):
    return yaml.safe_load((MODEL / part).read_text(encoding="utf-8"))


def _source():
    (line,) = [x for x in _model("07_lines.yml")["Lines"] if x["Name"] == "Riser with TSJ"]
    first_type, length, segment = line["LineType, Length, TargetSegmentLength"][0]
    (line_type,) = [t for t in _model("05_line_types.yml")["LineTypes"] if t["Name"] == first_type]
    (profile,) = [
        p for p in _model("02_var_data.yml")["VariableData"]["Linetypediameter"]
        if p["Name"] == line_type["OD"]
    ]
    pairs = profile["IndependentValue, DependentValue"]
    return {
        "end": "A",
        "line_type": first_type,
        "length_m": length * FT,
        "target_segment_length_m": segment * FT,
        "source_name": profile["Name"],
        "arc_length_m": [s * FT for s, _ in pairs],
        "od_m": [d * FT for _, d in pairs],
        "id_m": line_type["ID"] * FT,
        "coating_thickness_m": line_type["CoatingThickness"] * FT,
    }


def rows():
    return {row["id"]: row for row in catalogues.load_scr_configurations(DIRECTORY)}


def test_stress_joint_equals_the_source_model():
    joint = rows()[ROW]["stress_joint"]
    source = _source()
    assert joint.keys() == source.keys()
    for key, value in source.items():
        if isinstance(value, str):
            assert joint[key] == value, key
        else:
            assert joint[key] == pytest.approx(value, rel=1e-12, abs=1e-15), key


def test_spot_values():
    row = rows()[ROW]
    joint = row["stress_joint"]
    # 30 ft section, 1.8 ft segments; OD 1.14 ft at End A tapering to the 0.760416667 ft riser pipe.
    assert joint["line_type"] == "TSJ"
    assert joint["length_m"] == pytest.approx(9.144, abs=1e-9)
    assert joint["target_segment_length_m"] == pytest.approx(0.54864, abs=1e-9)
    assert joint["od_m"][0] == pytest.approx(0.347472, abs=1e-9)
    assert joint["od_m"][-1] == pytest.approx(row["od_m"], abs=1e-9)
    assert joint["id_m"] == pytest.approx(row["riser_pipe_id_m"], abs=1e-12)
    # Wall at End A: (347.472 - 180.975) / 2 = 83.249 mm.
    assert (joint["od_m"][0] - joint["id_m"]) / 2 * 1000 == pytest.approx(83.2485, abs=1e-6)


def test_flex_joint_rows_carry_no_stress_joint():
    data = rows()
    assert "stress_joint" not in data["a05-semisub-flexjoint"]
    assert "stress_joint" not in data["a05-spar-flexjoint"]


@pytest.mark.parametrize("edit", ["missing", "length", "order", "end_arc", "bore", "on_flex_joint"])
def test_bad_stress_joint_refused(tmp_path, edit):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == ROW)
    joint = row["stress_joint"]
    if edit == "missing":
        del row["stress_joint"]
    elif edit == "length":
        joint["od_m"].pop()
    elif edit == "order":
        joint["arc_length_m"][1] = 0.0
    elif edit == "end_arc":
        joint["arc_length_m"][-1] = joint["length_m"] - 1.0
    elif edit == "bore":
        joint["id_m"] = joint["od_m"][-1]
    else:
        flex = next(r for r in data["records"] if r["id"] == "a05-semisub-flexjoint")
        flex["stress_joint"] = joint
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_scr_configurations(directory)

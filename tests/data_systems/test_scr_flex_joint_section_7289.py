"""SCR flex-joint section at End A: catalogue and modular case (#7289).

Comparator: the first section of each public Orcina A05 flex-joint line
(``07_lines.yml``, ``LineType, Length, TargetSegmentLength``) and its line type
(``05_line_types.yml``: OD, ID, MaterialDensity, E, CoatingThickness), read
here from the model files and not from the catalogue. The models' units are
ft, lb and kip (``01_general.yml``); 1 ft = 0.3048 m, 1 lb = 0.45359237 kg,
1 kip = 4448.2216152605 N (NIST SP 811, 2008, Appendix B).
"""

from __future__ import annotations

import json
import math
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues
from digitalmodel.data_systems.scr_cases import modular_case
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

from .test_scr_modular_case_7289 import _layout_from_example

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/scr_configurations"
A05 = ROOT / "docs/domains/orcaflex/examples/modular/A05"
FT = 0.3048
LB_PER_FT3_IN_KG_M3 = 0.45359237 / FT**3
KSF_IN_PA = 4448.2216152605 / FT**2
SOURCES = {
    "a05-semisub-flexjoint": ("A05 Catenary with semisub", "Riser with Flexjoint"),
    "a05-spar-flexjoint": ("A05 Catenary with spar", "Riser"),
}


def _model(row_id, part):
    return yaml.safe_load((A05 / SOURCES[row_id][0] / "includes" / part).read_text(encoding="utf-8"))


def _source(row_id):
    (line,) = [x for x in _model(row_id, "07_lines.yml")["Lines"] if x["Name"] == SOURCES[row_id][1]]
    name, length, segment = line["LineType, Length, TargetSegmentLength"][0]
    (lt,) = [t for t in _model(row_id, "05_line_types.yml")["LineTypes"] if t["Name"] == name]
    return {
        "end": "A",
        "line_type": name,
        "length_m": length * FT,
        "target_segment_length_m": segment * FT,
        "od_m": lt["OD"] * FT,
        "id_m": lt["ID"] * FT,
        "coating_thickness_m": lt["CoatingThickness"] * FT,
    }, lt


def rows():
    return {row["id"]: row for row in catalogues.load_scr_configurations(DIRECTORY)}


@pytest.mark.parametrize("row_id", sorted(SOURCES))
def test_flex_joint_section_equals_the_source_model(row_id):
    section = rows()[row_id]["flex_joint_section"]
    source, _ = _source(row_id)
    assert section.keys() == source.keys()
    for key, value in source.items():
        if isinstance(value, str):
            assert section[key] == value, key
        else:
            assert section[key] == pytest.approx(value, rel=1e-12, abs=1e-15), key


def test_spot_values():
    data = rows()
    semisub = data["a05-semisub-flexjoint"]["flex_joint_section"]
    # 9 ft section with 1.8 ft segments (semisub) and 1 ft segments (spar), bare steel.
    assert semisub["line_type"] == "Flexjoint"
    assert semisub["length_m"] == pytest.approx(2.7432, abs=1e-12)
    assert semisub["target_segment_length_m"] == pytest.approx(0.54864, abs=1e-12)
    assert semisub["coating_thickness_m"] == 0.0
    assert data["a05-spar-flexjoint"]["flex_joint_section"]["target_segment_length_m"] == pytest.approx(
        0.3048, abs=1e-12)


def test_stress_joint_row_carries_no_flex_joint_section():
    assert "flex_joint_section" not in rows()["a05-semisub-tsj"]


@pytest.mark.parametrize("edit", ["missing", "od", "bore", "on_tsj"])
def test_bad_flex_joint_section_refused(tmp_path, edit):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "a05-semisub-flexjoint")
    section = row["flex_joint_section"]
    if edit == "missing":
        del row["flex_joint_section"]
    elif edit == "od":
        section["od_m"] = row["od_m"] * 1.1
    elif edit == "bore":
        section["id_m"] = section["od_m"]
    else:
        tsj = next(r for r in data["records"] if r["id"] == "a05-semisub-tsj")
        tsj["flex_joint_section"] = section
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_scr_configurations(directory)


@pytest.mark.parametrize("row_id", sorted(SOURCES))
def test_modular_case_starts_with_the_source_flex_joint_section(row_id):
    row = rows()[row_id]
    out = modular_case(row_id, layout=_layout_from_example())
    source, lt = _source(row_id)
    (line,) = out["structure"]["lines"]
    first, straked, rest, flowline = line["sections"]
    assert first["line_type"] == "flex_joint"
    assert first["length_m"] == pytest.approx(source["length_m"], rel=1e-12)
    assert first["segment_length_m"] == pytest.approx(source["target_segment_length_m"], rel=1e-12)
    assert (straked["line_type"], rest["line_type"]) == ("straked", "riser_pipe")
    assert sum(s["length_m"] for s in line["sections"]) == pytest.approx(row["line_length_m"], rel=1e-12)
    types = {t["name"]: t for t in out["line_types"]}
    flex = types["flex_joint"]
    od, bore = lt["OD"] * FT, lt["ID"] * FT
    area = math.pi / 4 * (od**2 - bore**2)
    # Bare steel: no coating on the source Flexjoint line type.
    assert flex["outer_diameter_m"] == pytest.approx(od, rel=1e-12)
    assert flex["inner_diameter_m"] == pytest.approx(bore, rel=1e-12)
    assert flex["mass_per_length_te_m"] == pytest.approx(
        lt["MaterialDensity"] * LB_PER_FT3_IN_KG_M3 * area / 1000, rel=1e-9)
    assert flex["axial_stiffness_kn"] == pytest.approx(float(lt["E"]) * KSF_IN_PA * area / 1000, rel=1e-6)
    assert flex["bending_stiffness_kn_m2"] == pytest.approx(
        float(lt["E"]) * KSF_IN_PA * math.pi / 64 * (od**4 - bore**4) / 1000, rel=1e-6)
    assert flex["mass_per_length_te_m"] < types["riser_pipe"]["mass_per_length_te_m"]
    assert not any("flex-joint section" in gap for gap in out["not_established"])


def test_generated_model_starts_with_the_flex_joint_section(tmp_path):
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    ModularModelGenerator.from_spec(to_modular_spec(out)).generate(tmp_path)
    (line,) = yaml.safe_load(
        (tmp_path / "includes" / "07_riser_lines.yml").read_text(encoding="utf-8"))["Lines"]
    key = next(k for k in line if k.startswith("LineType, Length"))
    sections = line[key]
    assert [s[0] for s in sections] == ["flex_joint", "straked", "riser_pipe", "flowline"]
    assert sections[0][1] == pytest.approx(9 * FT, rel=1e-12)
    assert sum(s[1] for s in sections) == pytest.approx(10610 * FT, rel=1e-12)

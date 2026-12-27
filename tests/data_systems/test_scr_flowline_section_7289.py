"""SCR flowline section at End B: catalogue and modular case (#7289).

Comparator: the ``Flowline`` sections at End B of each public Orcina A05 line
(``07_lines.yml``, ``LineType, Length, TargetSegmentLength``) and the
``Flowline`` line type (``05_line_types.yml``: OD, ID, CoatingThickness,
CoatingMaterialDensity), read here from the model files and not from the
catalogue. The models' units are ft and lb (``01_general.yml``);
1 ft = 0.3048 m, 1 lb = 0.45359237 kg (NIST SP 811, 2008, Appendix B).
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
SOURCES = {
    "a05-semisub-flexjoint": ("A05 Catenary with semisub", "Riser with Flexjoint"),
    "a05-semisub-tsj": ("A05 Catenary with semisub", "Riser with TSJ"),
    "a05-spar-flexjoint": ("A05 Catenary with spar", "Riser"),
}


def _model(row_id, part):
    return yaml.safe_load((A05 / SOURCES[row_id][0] / "includes" / part).read_text(encoding="utf-8"))


def _source(row_id):
    (line,) = [x for x in _model(row_id, "07_lines.yml")["Lines"] if x["Name"] == SOURCES[row_id][1]]
    sections = line["LineType, Length, TargetSegmentLength"]
    names = [s[0] for s in sections]
    first = names.index("Flowline")
    # The Flowline sections are the last run of the line, at End B.
    assert set(names[first:]) == {"Flowline"}
    (lt,) = [t for t in _model(row_id, "05_line_types.yml")["LineTypes"] if t["Name"] == "Flowline"]
    return {
        "end": "B",
        "line_type": "Flowline",
        "length_m": sum(s[1] for s in sections[first:]) * FT,
        "od_m": lt["OD"] * FT,
        "id_m": lt["ID"] * FT,
        "coating_thickness_m": lt["CoatingThickness"] * FT,
        "coating_density_kg_per_m3": lt["CoatingMaterialDensity"] * LB_PER_FT3_IN_KG_M3,
    }


def rows():
    return {row["id"]: row for row in catalogues.load_scr_configurations(DIRECTORY)}


@pytest.mark.parametrize("row_id", sorted(SOURCES))
def test_flowline_section_equals_the_source_model(row_id):
    section = rows()[row_id]["flowline_section"]
    source = _source(row_id)
    assert section.keys() == source.keys()
    for key, value in source.items():
        if isinstance(value, str):
            assert section[key] == value, key
        else:
            assert section[key] == pytest.approx(value, rel=1e-12, abs=1e-15), key


def test_spot_values():
    data = rows()
    # Semisub: 600 ft + 800 ft of Flowline; spar: 410 ft + 1600 ft.
    assert data["a05-semisub-flexjoint"]["flowline_section"]["length_m"] == pytest.approx(426.72, abs=1e-9)
    assert data["a05-spar-flexjoint"]["flowline_section"]["length_m"] == pytest.approx(612.648, abs=1e-9)
    for row in data.values():
        assert row["flowline_section"]["id_m"] == pytest.approx(row["flowline_id_m"], rel=1e-12)
        assert row["flowline_section"]["od_m"] == pytest.approx(row["od_m"], rel=1e-12)


@pytest.mark.parametrize("edit", ["missing", "od", "bore", "length"])
def test_bad_flowline_section_refused(tmp_path, edit):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "a05-semisub-flexjoint")
    section = row["flowline_section"]
    if edit == "missing":
        del row["flowline_section"]
    elif edit == "od":
        section["od_m"] = row["od_m"] * 1.1
    elif edit == "bore":
        section["id_m"] = row["riser_pipe_id_m"]
    else:
        section["length_m"] = row["line_length_m"]
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_scr_configurations(directory)


@pytest.mark.parametrize("row_id", ["a05-semisub-flexjoint", "a05-spar-flexjoint"])
def test_modular_case_ends_with_the_source_flowline_section(row_id):
    row = rows()[row_id]
    layout = _layout_from_example()
    out = modular_case(row_id, layout=layout)
    source = _source(row_id)
    (line,) = out["structure"]["lines"]
    flex, straked, riser, flowline = line["sections"]
    assert [s["line_type"] for s in line["sections"]] == ["flex_joint", "straked", "riser_pipe", "flowline"]
    assert flowline["length_m"] == pytest.approx(source["length_m"], rel=1e-12)
    assert flowline["segment_length_m"] == layout["segment_length_m"]
    assert sum(s["length_m"] for s in line["sections"]) == pytest.approx(row["line_length_m"], rel=1e-12)
    types = {t["name"]: t for t in out["line_types"]}
    fl = types["flowline"]
    od, bore, tc = source["od_m"], source["id_m"], source["coating_thickness_m"]
    steel = row["steel_density_kg_per_m3"] * math.pi / 4 * (od**2 - bore**2)
    coating = source["coating_density_kg_per_m3"] * math.pi / 4 * ((od + 2 * tc) ** 2 - od**2)
    e = row["youngs_modulus_pa"]
    # OD over the coating (buoyancy and drag); steel OD and bore for stress
    assert fl["outer_diameter_m"] == pytest.approx(od + 2 * tc, rel=1e-12)
    assert fl["stress_od_m"] == pytest.approx(od, rel=1e-12)
    assert fl["stress_id_m"] == pytest.approx(bore, rel=1e-12)
    assert fl["inner_diameter_m"] == pytest.approx(bore, rel=1e-12)
    assert fl["mass_per_length_te_m"] == pytest.approx((steel + coating) / 1000, rel=1e-12)
    assert fl["axial_stiffness_kn"] == pytest.approx(e * math.pi / 4 * (od**2 - bore**2) / 1000, rel=1e-12)
    assert fl["bending_stiffness_kn_m2"] == pytest.approx(
        e * math.pi / 64 * (od**4 - bore**4) / 1000, rel=1e-12)
    # Larger bore, thinner wall: lighter than the riser pipe.
    assert fl["mass_per_length_te_m"] < types["riser_pipe"]["mass_per_length_te_m"]
    assert not any("flowline" in gap for gap in out["not_established"])


def test_generated_model_ends_with_the_flowline_section(tmp_path):
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    ModularModelGenerator.from_spec(to_modular_spec(out)).generate(tmp_path)
    (line,) = yaml.safe_load(
        (tmp_path / "includes" / "07_riser_lines.yml").read_text(encoding="utf-8"))["Lines"]
    key = next(k for k in line if k.startswith("LineType, Length"))
    sections = line[key]
    assert [s[0] for s in sections] == ["flex_joint", "straked", "riser_pipe", "flowline"]
    assert sections[3][1] == pytest.approx(1400 * FT, rel=1e-12)
    assert sum(s[1] for s in sections) == pytest.approx(10610 * FT, rel=1e-12)

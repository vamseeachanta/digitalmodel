"""SCR straked sections below End A: catalogue and modular case (#7289).

Comparator: the run of ``Straked`` sections that follows the End A section of
each public Orcina A05 line (``07_lines.yml``, ``LineType, Length,
TargetSegmentLength``), the ``Straked`` line type (``05_line_types.yml``: OD,
ID, Cdn, Cdz, CoatingThickness) and the ``Coating and Strake`` coating it names
(``02_var_data.yml``, ``Coatingsorlinings``: ``LayerThickness,
LayerMaterialDensity``), read here from the model files and not from the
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
    first = names.index("Straked")
    last = len(names) - names[::-1].index("Straked")
    # One unbroken run of Straked sections, straight after the End A section.
    assert first == 1 and set(names[first:last]) == {"Straked"} and "Straked" not in names[last:]
    (lt,) = [t for t in _model(row_id, "05_line_types.yml")["LineTypes"] if t["Name"] == "Straked"]
    (coating,) = [c for c in _model(row_id, "02_var_data.yml")["VariableData"]["Coatingsorlinings"]
                  if c["Name"] == lt["CoatingThickness"]]
    return {
        "line_type": "Straked",
        "start_arc_length_m": sections[0][1] * FT,
        "length_m": sum(s[1] for s in sections[first:last]) * FT,
        "od_m": lt["OD"] * FT,
        "id_m": lt["ID"] * FT,
        "coating_name": coating["Name"],
        "coating_layers": [
            {"thickness_m": t * FT, "density_kg_per_m3": rho * LB_PER_FT3_IN_KG_M3}
            for t, rho in coating["LayerThickness, LayerMaterialDensity"]
        ],
        "cdn": lt["Cdn"],
        "cdz": lt["Cdz"],
    }


def rows():
    return {row["id"]: row for row in catalogues.load_scr_configurations(DIRECTORY)}


@pytest.mark.parametrize("row_id", sorted(SOURCES))
def test_straked_section_equals_the_source_model(row_id):
    section = rows()[row_id]["straked_section"]
    source = _source(row_id)
    assert section.keys() == source.keys()
    for key, value in source.items():
        if key == "coating_layers":
            assert len(section[key]) == len(value)
            for got, want in zip(section[key], value):
                assert got.keys() == want.keys()
                for k in want:
                    assert got[k] == pytest.approx(want[k], rel=1e-12), k
        elif isinstance(value, str):
            assert section[key] == value, key
        else:
            assert section[key] == pytest.approx(value, rel=1e-12, abs=1e-15), key


def test_spot_values():
    data = rows()
    # Semisub flex joint: 11 + 50 + 40 + 3820 + 40 + 40 = 4001 ft; TSJ line 3980 ft;
    # spar: 1 + 10 + 20 + 10 + 20 + 40 + 3800 + 40 + 20 + 10 + 20 + 10 = 4001 ft.
    assert data["a05-semisub-flexjoint"]["straked_section"]["length_m"] == pytest.approx(1219.5048, abs=1e-9)
    assert data["a05-semisub-tsj"]["straked_section"]["length_m"] == pytest.approx(1213.104, abs=1e-9)
    assert data["a05-spar-flexjoint"]["straked_section"]["length_m"] == pytest.approx(1219.5048, abs=1e-9)
    for row in data.values():
        section = row["straked_section"]
        # Coating and Strake: 0.02 ft at 57.6 lb/ft3, then 0.08 ft at 80 lb/ft3.
        assert [x["thickness_m"] for x in section["coating_layers"]] == pytest.approx([0.006096, 0.024384])
        assert section["coating_layers"][1]["density_kg_per_m3"] == pytest.approx(1281.4770, abs=1e-3)
        assert (section["cdn"], section["cdz"]) == (1.6, 0.25)
        assert section["od_m"] == pytest.approx(row["od_m"], rel=1e-12)
        assert section["id_m"] == pytest.approx(row["riser_pipe_id_m"], rel=1e-12)


def _four_run_sections(row):
    """One source section per run, consistent with the edited section lengths."""
    top, straked, flowline = row["flex_joint_section"], row["straked_section"], row["flowline_section"]
    pipe = row["line_length_m"] - top["length_m"] - straked["length_m"] - flowline["length_m"]
    row["source_sections"] = [
        {"line_type": top["line_type"], "length_m": top["length_m"],
         "target_segment_length_m": top["target_segment_length_m"]},
        {"line_type": straked["line_type"], "length_m": straked["length_m"], "target_segment_length_m": 0.3048},
        {"line_type": "Riser Pipe", "length_m": pipe, "target_segment_length_m": min(0.3048, pipe)},
        {"line_type": flowline["line_type"], "length_m": flowline["length_m"], "target_segment_length_m": 0.3048},
    ]


def test_spar_requires_positive_riser_length_beyond_roundoff(tmp_path):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "a05-spar-flexjoint")
    # 2990.088 - 2.7432 - 600 = 2387.3448 m, leaving no riser pipe.
    row["flowline_section"]["length_m"] = 600
    row["straked_section"]["length_m"] = 2387.3448
    _four_run_sections(row)
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError, match="leave riser pipe"):
        catalogues.load_scr_configurations(directory)
    row["straked_section"]["length_m"] -= 0.001
    _four_run_sections(row)
    path.write_text(json.dumps(data), encoding="utf-8")
    catalogues.load_scr_configurations(directory)


@pytest.mark.parametrize("edit", ["missing", "od", "bore", "start", "length", "cdn", "layer"])
def test_bad_straked_section_refused(tmp_path, edit):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "a05-semisub-flexjoint")
    section = row["straked_section"]
    if edit == "missing":
        del row["straked_section"]
    elif edit == "od":
        section["od_m"] = row["od_m"] * 1.1
    elif edit == "bore":
        section["id_m"] = row["flowline_id_m"]
    elif edit == "start":
        section["start_arc_length_m"] = 0.0
    elif edit == "length":
        section["length_m"] = row["line_length_m"] - row["flowline_section"]["length_m"]
    elif edit == "cdn":
        section["cdn"] = 1.2
    else:
        section["coating_layers"] = []
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_scr_configurations(directory)


@pytest.mark.parametrize("row_id", ["a05-semisub-flexjoint", "a05-spar-flexjoint"])
def test_modular_case_carries_the_straked_section(row_id):
    row = rows()[row_id]
    layout = _layout_from_example()
    out = modular_case(row_id, layout=layout)
    source = _source(row_id)
    (line,) = out["structure"]["lines"]
    flex, straked, riser, flowline = line["sections"]
    assert [s["line_type"] for s in line["sections"]] == ["flex_joint", "straked", "riser_pipe", "flowline"]
    assert flex["length_m"] == pytest.approx(source["start_arc_length_m"], rel=1e-12)
    assert straked["length_m"] == pytest.approx(source["length_m"], rel=1e-12)
    assert straked["segment_length_m"] == layout["segment_length_m"]
    assert sum(s["length_m"] for s in line["sections"]) == pytest.approx(row["line_length_m"], rel=1e-12)
    types = {t["name"]: t for t in out["line_types"]}
    st = types["straked"]
    od, bore = source["od_m"], source["id_m"]
    coated, coating = od, 0.0
    for layer in source["coating_layers"]:
        outer = coated + 2 * layer["thickness_m"]
        coating += layer["density_kg_per_m3"] * math.pi / 4 * (outer**2 - coated**2)
        coated = outer
    steel = row["steel_density_kg_per_m3"] * math.pi / 4 * (od**2 - bore**2)
    e = row["youngs_modulus_pa"]
    # Hydrodynamic and buoyancy diameter over both layers; stress on the steel.
    assert st["outer_diameter_m"] == pytest.approx(od + 2 * (0.02 + 0.08) * FT, rel=1e-12)
    assert st["outer_diameter_m"] == pytest.approx(coated, rel=1e-12)
    assert (st["stress_od_m"], st["stress_id_m"]) == (pytest.approx(od, rel=1e-12), pytest.approx(bore, rel=1e-12))
    assert st["inner_diameter_m"] == pytest.approx(bore, rel=1e-12)
    assert st["mass_per_length_te_m"] == pytest.approx((steel + coating) / 1000, rel=1e-12)
    assert st["axial_stiffness_kn"] == pytest.approx(e * math.pi / 4 * (od**2 - bore**2) / 1000, rel=1e-12)
    assert st["bending_stiffness_kn_m2"] == pytest.approx(e * math.pi / 64 * (od**4 - bore**4) / 1000, rel=1e-12)
    assert (st["drag_coefficient"], st["axial_drag_coefficient"]) == (1.6, 0.25)
    # The strake layers outweigh the riser pipe's single 6 mm coating.
    assert st["mass_per_length_te_m"] > types["riser_pipe"]["mass_per_length_te_m"]
    assert not any("straked sections are not carried" in gap for gap in out["not_established"])


def test_generated_model_writes_the_straked_line_type(tmp_path):
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    ModularModelGenerator.from_spec(to_modular_spec(out)).generate(tmp_path)
    includes = tmp_path / "includes"
    (line,) = yaml.safe_load((includes / "07_riser_lines.yml").read_text(encoding="utf-8"))["Lines"]
    key = next(k for k in line if k.startswith("LineType, Length"))
    sections = line[key]
    assert [s[0] for s in sections] == ["flex_joint", "straked", "riser_pipe", "flowline"]
    assert sections[1][1] == pytest.approx(4001 * FT, rel=1e-12)
    assert sum(s[1] for s in sections) == pytest.approx(10610 * FT, rel=1e-12)
    (straked,) = [
        t for p in sorted(includes.glob("*.yml"))
        for t in (yaml.safe_load(p.read_text(encoding="utf-8")) or {}).get("LineTypes", [])
        if t["Name"] == "straked"]
    assert straked["Cd"] == [1.6, None, 0.25]
    assert straked["StressOD"] == pytest.approx(0.760416666666667 * FT, rel=1e-12)

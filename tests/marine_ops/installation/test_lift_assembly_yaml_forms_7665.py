"""YAML forms the assembly totals must read (#7665 after-merge read, PR 8310 round 2).

1. PyYAML (YAML 1.1) reads an exponent without a decimal point or sign, such
   as OrcaFlex's ``1e-6`` or ``14.84375e3``, as text. Before the range checks
   these went through ``float()``; they are read again as numbers. Other text
   stays refused.

   F07 Suction anchor lowering, parent ``Suction anchor`` (spar, 190 te,
   MomentsOfInertia ``'14.84375e3', '14.84375e3', 1187.5`` te.m2, centre of
   mass z = 15 m; two massless lumped children). Hand sums:

   - mass 190 x 1000 = 190 000 kg;
   - volume pi/4 (5^2 x 0.05 + (5^2 - 4.9^2) x (0.95 + 29 x 1))
     = pi/4 x 30.9005 = 24.26920 m3;
   - weight in water (190 000 - 1025 x 24.26920) x 9.80665 = 1 619 314.0 N;
   - Ixx = Iyy = 14 843 750, Izz = 1 187 500 kg.m2 (the children are massless).

   F01 Trapped water, parent ``Lumped Buoy3`` (169.55 te) with child
   ``Trapped Water`` (Mass ``'1e-6'`` te): 169 550.001 kg.

2. OrcaFlex writes a line's end table under a key that lists its columns;
   the key differs between examples (L04: ``Connection, ConnectionX,
   ConnectionY, ConnectionZ, ConnectionzRelativeTo``). It is read by column
   name, so a line in that form that does not touch the parent is skipped.
"""

from __future__ import annotations

import math
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import assembly_totals

ROOT = Path(__file__).resolve().parents[3]
MODULAR = ROOT / "docs/domains/orcaflex/examples/modular"
MANIFOLD = MODULAR / "F01/F01 Manifold block"
F07 = MODULAR / "F07/F07 Suction anchor lowering"
TRAPPED = MODULAR / "F01/F01 Trapped water"
KEY = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
       "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo")
SHORT_KEY = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
MANIFOLD_MASS_KG = 125186.46360057799


def test_f07_suction_anchor_reads_exponent_inertia():
    result = assembly_totals(F07, "Suction anchor")
    volume = math.pi / 4 * (5**2 * 0.05 + (5**2 - 4.9**2) * (0.95 + 29 * 1.0))
    assert result["mass_kg"] == pytest.approx(190000.0, rel=1e-12)
    assert result["displaced_volume_m3"] == pytest.approx(volume, rel=1e-12)
    assert volume == pytest.approx(24.26920, abs=5e-6)
    assert result["submerged_weight_n"] == pytest.approx(1619314.0, abs=0.05)
    assert result["centre_of_mass_m"] == pytest.approx([0.0, 0.0, 15.0], abs=1e-12)
    assert [result["inertia_kg_m2"][i][i] for i in range(3)] == pytest.approx(
        [14843750.0, 14843750.0, 1187500.0], rel=1e-12)


def test_f01_trapped_water_reads_exponent_mass():
    assert assembly_totals(TRAPPED, "Lumped Buoy3")["mass_kg"] == pytest.approx(
        169550.001, rel=1e-12)
    assert assembly_totals(TRAPPED, "Trapped Water")["mass_kg"] == pytest.approx(
        0.001, rel=1e-12)


def _edited(tmp_path: Path, name: str, edit) -> Path:
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / name
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    edit(data)
    # PyYAML writes text that looks like a number in quotes; OrcaFlex does not.
    text = yaml.safe_dump(data)
    for value in ("31.4e0", "3e0", "2e-1", "1025e-3", "785e-2", "1e0"):
        text = text.replace(f"'{value}'", value)
    path.write_text(text, encoding="utf-8")
    return copy


def _block_b(d):
    return next(b for b in d["6DBuoys"] if b["Name"] == "Block B")


def _steel_tube_2(d):
    return next(t for t in d["LineTypes"] if t["Name"] == "Steel Tube#2")


@pytest.mark.parametrize("name, edit", [
    ("08_buoys.yml", lambda d: _block_b(d).__setitem__("Mass", "31.4e0")),
    ("07_lines.yml", lambda d: d["Lines"][0]["Sections"][0].__setitem__("Length", "3e0")),
    ("07_lines.yml", lambda d: d["Lines"][0]["Sections"][0].__setitem__("NumberOfSegments", "1e0")),
    ("07_lines.yml", lambda d: d["Lines"][0].__setitem__("ContentsDensity", "1025e-3")),
    ("05_line_types.yml", lambda d: _steel_tube_2(d).__setitem__("OD", "2e-1")),
    ("05_line_types.yml", lambda d: _steel_tube_2(d).__setitem__("MaterialDensity", "785e-2")),
])
def test_exponent_text_is_read_as_its_number(tmp_path, name, edit):
    copy = _edited(tmp_path, name, edit)
    raw = (copy / "includes" / name).read_text(encoding="utf-8")
    assert any(f": {v}\n" in raw for v in ("31.4e0", "3e0", "1e0", "1025e-3", "2e-1", "785e-2"))
    assert assembly_totals(copy, "Main Buoy")["mass_kg"] == pytest.approx(
        MANIFOLD_MASS_KG, rel=1e-12)


@pytest.mark.parametrize("value", ["31.4", "nan", "inf", "1e", "e3", "1e999", "1e3 ", "\u0663e0", "0x1f"])
def test_other_text_is_still_refused(tmp_path, value):
    def edit(d):
        _block_b(d)["Mass"] = value
    with pytest.raises((TypeError, ValueError)):
        assembly_totals(_edited(tmp_path, "08_buoys.yml", edit), "Main Buoy")


def _short_form(line):
    """Rewrite a line's end table in the L04 column set."""
    ends = line.pop(KEY)
    line[SHORT_KEY] = [[e[0], e[1], e[2], e[3], e[8] if len(e) > 8 else None] for e in ends]


def test_line_in_another_column_set_off_the_parent_is_skipped(tmp_path):
    def edit(d):
        strut = {"Name": "Strut", SHORT_KEY: [["Shackle", 0, 0, 0, None], ["Fixed", 0, 0, -10, None]]}
        d["Lines"].append(strut)
    result = assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")
    assert result["line_totals"]["line_count"] == 30
    assert result["mass_kg"] == pytest.approx(MANIFOLD_MASS_KG, rel=1e-12)


def test_frame_in_another_column_set_is_read_the_same(tmp_path):
    def edit(d):
        for line in d["Lines"]:
            _short_form(line)
    result = assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")
    assert result["line_totals"]["line_count"] == 30
    assert result["mass_kg"] == pytest.approx(MANIFOLD_MASS_KG, rel=1e-12)


def test_row_without_trailing_columns_is_read(tmp_path):
    def edit(d):
        for line in d["Lines"]:
            line[KEY] = [row[:8] for row in line[KEY]]
    assert assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")[
        "mass_kg"] == pytest.approx(MANIFOLD_MASS_KG, rel=1e-12)


@pytest.mark.parametrize("edit, match", [
    (lambda d: d["Lines"][0].pop(KEY), "end table"),
    (lambda d: d["Lines"][0].__setitem__("Connection, ConnectionX, ConnectionZ",
                                         [["Main Buoy", 0, 0]] * 2), "end table"),
    (lambda d: d["Lines"][0][KEY].pop(), "two end rows"),
    (lambda d: d["Lines"][0][KEY][0].__delitem__(slice(3, None)), "does not match"),
    (lambda d: d["Lines"][0][KEY][0].extend([None] * 2), "does not match"),
    (lambda d: d["Lines"][0][KEY].__setitem__(0, "Main Buoy"), "does not match"),
])
def test_malformed_end_table_is_refused(tmp_path, edit, match):
    with pytest.raises(ValueError, match=match):
        assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")


@pytest.mark.parametrize("text", ["", "# no lines\n", "Lines:\n"])
def test_empty_lines_file_gives_the_buoy_sums(tmp_path, text):
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    (copy / "includes" / "07_lines.yml").write_text(text, encoding="utf-8")
    result = assembly_totals(copy, "Main Buoy")
    assert result["lines"] == [] and result["lines_not_summed"] == []
    assert result["mass_kg"] == pytest.approx(119281.0, rel=1e-12)

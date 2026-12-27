"""F01 Manifold block: blank names and a malformed line table are refused (PR 8380 after-merge read).

1. A line end with an empty or whitespace-only ``Connection`` matched no
   object, so ``assembly_totals`` skipped the line and left its mass out
   with ``lines_not_summed == []``. Blanking both ends of Frame 1 gave
   125 058.099597 kg instead of 125 186.463601 kg (Frame 1: 128.364003 kg).
   Blank names now raise ``ValueError``; so does a blank buoy ``Connection``,
   which would drop a child buoy the same way.
2. ``Lines: false`` or ``Lines: 0`` was read as no lines (``or []``), giving
   the buoy-only 119 281 kg and losing the 5 905.463601 kg of framework.
   A ``Lines`` value that is not a list now raises ``ValueError``; an absent
   file, an empty file, an absent key, ``Lines:`` (null) and ``[]`` still
   mean no lines.
"""

from __future__ import annotations

import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    assembly_lumped_hydrodynamics,
    assembly_totals,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
KEY = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
       "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo")
BUOYS_KG = 119281.0
WITH_FRAMES_KG = 125186.46360057799


def _copy(tmp_path: Path) -> Path:
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    return copy


def _edited(tmp_path: Path, name: str, edit) -> Path:
    copy = _copy(tmp_path)
    path = copy / "includes" / name
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    edit(data)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return copy


def _write_lines(tmp_path: Path, text: str) -> Path:
    copy = _copy(tmp_path)
    (copy / "includes" / "07_lines.yml").write_text(text, encoding="utf-8")
    return copy


@pytest.mark.parametrize("blank", ["", " ", "\t", "   \n"])
@pytest.mark.parametrize("which", [(0,), (1,), (0, 1)])
@pytest.mark.parametrize("line", [0, 14, 29])
def test_blank_line_end_name_is_refused(tmp_path, blank, which, line):
    def edit(d):
        for i in which:
            d["Lines"][line][KEY][i][0] = blank
    with pytest.raises(ValueError, match="blank Connection"):
        assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")


@pytest.mark.parametrize("value", [None, True, np.nan, 0, 1.5, [], {}])
def test_non_text_line_end_name_is_refused(tmp_path, value):
    def edit(d):
        d["Lines"][0][KEY][0][0] = value
    with pytest.raises(ValueError, match="end connections"):
        assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")


@pytest.mark.parametrize("blank", ["", " ", "\t"])
@pytest.mark.parametrize("function", [assembly_totals, assembly_lumped_hydrodynamics])
def test_blank_buoy_connection_is_refused(tmp_path, blank, function):
    def edit(d):
        next(b for b in d["6DBuoys"] if b["Name"] == "Block B")["Connection"] = blank
    with pytest.raises(ValueError, match="non-blank"):
        function(_edited(tmp_path, "08_buoys.yml", edit), "Main Buoy")


@pytest.mark.parametrize("value", [None, True, 0, np.nan])
def test_non_text_buoy_connection_is_refused(tmp_path, value):
    def edit(d):
        next(b for b in d["6DBuoys"] if b["Name"] == "Block B")["Connection"] = value
    with pytest.raises(ValueError, match="non-blank"):
        assembly_totals(_edited(tmp_path, "08_buoys.yml", edit), "Main Buoy")


@pytest.mark.parametrize("text", [
    "Lines: false\n", "Lines: 0\n", "Lines: 1\n", "Lines: true\n", "Lines: ''\n",
    "Lines: x\n", "Lines: {}\n", "Lines: .nan\n", "false\n", "0\n", "[]\n", "text\n",
])
def test_malformed_line_table_is_refused(tmp_path, text):
    with pytest.raises(ValueError, match="07_lines.yml"):
        assembly_totals(_write_lines(tmp_path, text), "Main Buoy")


@pytest.mark.parametrize("text", ["", "Lines: []\n", "Lines:\n", "Other: 1\n"])
def test_empty_line_table_means_no_lines(tmp_path, text):
    totals = assembly_totals(_write_lines(tmp_path, text), "Main Buoy")
    assert totals["lines"] == [] and totals["lines_not_summed"] == []
    assert totals["mass_kg"] == pytest.approx(BUOYS_KG, rel=1e-12)


def test_absent_line_file_means_no_lines(tmp_path):
    copy = _copy(tmp_path)
    (copy / "includes" / "07_lines.yml").unlink()
    assert assembly_totals(copy, "Main Buoy")["mass_kg"] == pytest.approx(BUOYS_KG, rel=1e-12)


def test_unchanged_example_keeps_its_total():
    totals = assembly_totals(MANIFOLD, "Main Buoy")
    assert len(totals["lines"]) == 30
    assert totals["mass_kg"] == pytest.approx(WITH_FRAMES_KG, rel=1e-12)

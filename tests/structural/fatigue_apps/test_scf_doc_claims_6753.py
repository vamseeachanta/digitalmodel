"""The SCF paragraph of INPUT_FILE_STRUCTURE.md states what the code does (#6753 r2 point 2).

#6669 made process_batch and the command-line run warn when a cycle file
matches no SCF location; a direct convert_tension_to_stress call stays silent.
"""

import logging
import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")

import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps import tension_stress_conversion
from digitalmodel.structural.fatigue_apps.tension_stress_conversion import TensionStressConverter

DOC = (Path(tension_stress_conversion.__file__).parent / "INPUT_FILE_STRUCTURE.md")
WARNING = "matches no SCF location; SCF 1.0 is used"


def _paragraph():
    text = DOC.read_text(encoding="utf-8")
    start = text.index("The column names must be exactly `location` and `scf`")
    return text[start:text.index("\n", start)]


def _inputs(tmp_path, scf_text, names):
    lookup = tmp_path / "lookup.csv"
    lookup.write_text("tension_kn,stress_mpa\n0,0\n100,40\n", encoding="utf-8")
    scf = tmp_path / "scf.csv"
    scf.write_text(scf_text, encoding="utf-8")
    cycles = tmp_path / "in"
    cycles.mkdir()
    for name in names:
        (cycles / name).write_text("range,cycles\n100,1\n", encoding="utf-8")
    out = tmp_path / "out"
    return lookup, scf, cycles, out


def test_doc_no_longer_says_an_unmatched_location_is_silent():
    paragraph = _paragraph()
    assert "without a message" not in paragraph
    assert WARNING in paragraph
    assert "process_batch" in paragraph and "--single-file" in paragraph
    assert "convert_tension_to_stress" in paragraph


def test_doc_says_a_pattern_mapped_to_a_missing_location_is_silent():
    """r3 point 1: process_batch checks the patterns, not the SCF file."""
    paragraph = _paragraph()
    assert "none of the `locations` patterns" in paragraph
    assert "not in the SCF file gets SCF 1.0 with no message" in paragraph


def test_direct_call_with_unknown_location_is_silent(tmp_path, caplog):
    lookup, scf, _, out = _inputs(tmp_path, "location,scf\nA,2.0\n", [])
    conv = TensionStressConverter(str(lookup), str(scf), str(out))
    with caplog.at_level(logging.WARNING):
        # 100 kN on the line (0,0)-(100,40) is 40 MPa; B has no SCF, so 40 x 1.0
        assert float(conv.convert_tension_to_stress(100.0, "B")) == pytest.approx(40.0)
        assert float(conv.convert_tension_to_stress(100.0, "A")) == pytest.approx(80.0)
    assert caplog.records == []


def test_batch_warns_for_unmatched_file(tmp_path, caplog):
    lookup, scf, cycles, out = _inputs(tmp_path, "location,scf\nA,2.0\n", ["FC001_B_cycles.csv"])
    conv = TensionStressConverter(str(lookup), str(scf), str(out))
    with caplog.at_level(logging.WARNING):
        conv.process_batch(cycles, "*_cycles.csv", {"A": "A"})
    assert f"FC001_B_cycles.csv {WARNING}" in caplog.text


def test_batch_is_silent_when_pattern_maps_to_location_missing_from_scf(tmp_path, caplog):
    names = ["FC001_B_cycles.csv", "FC002_A_cycles.csv"]
    lookup, scf, cycles, out = _inputs(tmp_path, "location,scf\nA,2.0\n", names)
    conv = TensionStressConverter(str(lookup), str(scf), str(out))
    with caplog.at_level(logging.WARNING):
        conv.process_batch(cycles, "*_cycles.csv", {"B": "B", "A": "A"})
    assert WARNING not in caplog.text
    # B matches its pattern but has no SCF row: 100 kN x 0.4 MPa/kN x 1.0 = 40 MPa;
    # A has SCF 2.0: 100 x 0.4 x 2.0 = 80 MPa
    for name, expected in (("FC001_B_cycles", 40.0), ("FC002_A_cycles", 80.0)):
        stress = pd.read_csv(out / f"{name}_stress.csv", comment="#")
        assert stress.iloc[:, 0].max() == pytest.approx(expected)


@pytest.mark.parametrize("single", [None, "FC001_A_cycles.csv"])
def test_cli_warns_for_every_file_when_headers_are_capitalised(tmp_path, monkeypatch, caplog, single):
    names = ["FC001_A_cycles.csv", "FC002_A_cycles.csv"]
    lookup, scf, cycles, out = _inputs(tmp_path, "Location,SCF\nA,2.0\n", names)
    argv = ["prog", "--lookup-table", str(lookup), "--scf-file", str(scf),
            "--input-dir", str(cycles), "--output-dir", str(out)]
    if single:
        argv += ["--single-file", str(cycles / single)]
    monkeypatch.setattr(sys, "argv", argv)
    with caplog.at_level(logging.WARNING):
        tension_stress_conversion.main()
    expected = [single] if single else names
    for name in expected:
        assert f"{name} {WARNING}" in caplog.text
    # the SCF 2.0 is ignored: 100 kN gives 40 MPa, not 80
    stress = pd.read_csv(out / f"{Path(expected[0]).stem}_stress.csv", comment="#")
    assert stress.iloc[:, 0].max() == pytest.approx(40.0)

from __future__ import annotations

import hashlib
import math
from pathlib import Path

import pytest

from digitalmodel.hydrodynamics import roll_damping_report as rr
from digitalmodel.hydrodynamics import roll_damping_screening as rs


ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/hydrodynamics/roll_damping/generic_barge_screening.yml"
CITATIONS = ROOT / "tests/citations/fixtures"


@pytest.mark.parametrize("style", ['sv-s1"', "sv-s5", 1])
def test_bar_style_rejects_unknown_classes(style):
    with pytest.raises(ValueError, match="style"):
        rr.hbar([("label", 1, style, "tip")], "Title", "x", (0, 2))


@pytest.mark.parametrize("style", ['1"', "1", 1.0, True, 5])
def test_line_style_requires_documented_integer(style):
    with pytest.raises(ValueError, match="style"):
        rr.line_chart([("name", [(0, 1)], style, False, 0)], "x", "y", "t", (0, 2), (0, 2))


def test_ticks_retain_decimal_axis_endpoint():
    assert rr.nice_ticks(0.0, 0.3) == [0.0, 0.1, 0.2, 0.3]


def test_ticks_at_adjacent_float_values_terminate(monkeypatch):
    # Bound the old additive loop so that a regression cannot hang CI.
    calls = 0

    def guarded_round(value, digits):
        nonlocal calls
        calls += 1
        assert calls < 100, "tick loop stalled"
        return round(value, digits)

    monkeypatch.setattr(rr, "round", guarded_round, raising=False)
    high = math.nextafter(1.0, math.inf)
    assert rr.nice_ticks(1.0, high) == [1.0, high]


@pytest.mark.parametrize("legacy", [False, True])
def test_note_rejects_mismatched_or_unsigned_results(tmp_path, legacy):
    data = rs.load_input(EXAMPLE)
    results = rs.screening(data, CITATIONS)
    if legacy:
        results.pop("calculation_input_sha256", None)
    else:
        data["mass"]["kxx"] = 11.55
    with pytest.raises(ValueError, match="digest"):
        rr.build_note(data, results, tmp_path / "unused.md", tmp_path / "unused.html")


def test_rendered_page_records_source_bytes(tmp_path):
    pytest.importorskip("markdown")
    note = tmp_path / "note.md"
    note.write_text("# Test report", encoding="utf-8")
    study = tmp_path / "study.json"
    study.write_bytes(b'{"values": [1]}')
    page = rr.build(note, tmp_path / "note.html", {}, "Test", source_paths=(study,))
    assert 'id="provenance"' in page
    for path in (note, study):
        assert path.name in page
        assert hashlib.sha256(path.read_bytes()).hexdigest() in page
    assert "Validated path: screening" in page


def test_note_shows_flags_at_affected_sweep_and_grid_values(tmp_path):
    pytest.importorskip("markdown")
    data = rs.load_input(EXAMPLE)
    data["sensitivity_grid"] = {"bilge_radius": [0.3]}
    results = rs.screening(data, CITATIONS)
    md = tmp_path / "note.md"
    md.write_text("{{FIG:amp}}", encoding="utf-8")
    page = rr.build_note(data, results, md, tmp_path / "note.html")
    for key in ("12", "15"):
        assert f"{key} deg" in page
    assert "amplitude_above_paper_examples" in page
    assert results["grid"][0]["flags"]
    for flag in results["grid"][0]["flags"]:
        assert flag in page
    assert "Grid row 1" in page


def test_flag_table_covers_single_cases_and_solved_targets():
    data = rs.load_input(EXAMPLE)
    data["cases"] = {"rounded": {"bilge_radius": "1.5 m"}}
    data["targets"] = {"damping_pct": 25, "roll_period_s": data["targets"]["roll_period_s"]}
    results = rs.screening(data, CITATIONS)
    assert results["cases"]["rounded"]["flags"]
    assert results["target_damping"]["flags"]
    table = rr._flagged_values(results)
    assert "Case rounded" in table and "Target damping," in table
    assert "Target damping at the target period" in table

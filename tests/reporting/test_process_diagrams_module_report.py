# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the process_diagrams module report (#7985).

Expected values are the hand derivations H1 to H6 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_process_diagrams_module_report.py"


def builder():
    spec = importlib.util.spec_from_file_location("process_diagrams_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def delivered():
    """The built report files: the report folder commits only README.md and history rows."""
    module = builder()
    return module.kit.delivered(module.SPEC, module.build)


def assert_hand_values(data):
    t = data["tags"]
    # H1: first letter, modifier, functions, function modifier.
    assert [t["PDIC-1204"][k] for k in ("variable", "variable_modifier", "functions", "function_modifier")] == ["P", "D", "IC", None]
    assert [t["LSHH-102"][k] for k in ("variable_modifier", "functions", "function_modifier")] == [None, "S", "HH"]
    assert t["LSHH-102"]["describe"] == "level, switch, high-high"
    assert t["LSHH-102"]["hh_ll"] and not t["LSHH-102"]["safety"]
    assert [t["PSV-101"][k] for k in ("variable_modifier", "functions")] == ["S", "V"]
    assert [t["PZHH-401"][k] for k in ("variable_modifier", "functions", "function_modifier", "safety", "hh_ll")] == ["Z", "", "HH", True, True]
    assert [t["FQI-416"][k] for k in ("variable_modifier", "functions")] == ["Q", "I"]
    # H2: 12, 1 + 1/2 and 3/4 in; zero size and zero denominator refused (F2).
    ln = data["line_numbers"]
    assert ln['12"-PG-1001-A1A-IH']["size_in"] == 12.0
    assert ln['1-1/2"-FG-2001-C1A']["size_in"] == 1.5
    assert ln['3/4"-VT-9001-A1A']["size_in"] == 0.75
    assert ln['12"-PG-1001-A1A-IH']["insulation"] == "IH"
    assert all(v.startswith("TagError") for v in data["refused_line_numbers"].values())
    # H3: hop from x - 7 to x + 7 in the direction of travel.
    runs = data["runs"]
    assert runs["one_hop"] == "M0,50 L33,50 A7,7 0 0 1 47,50 L100,50"
    assert runs["two_hops"] == "M0,50 L33,50 A7,7 0 0 1 47,50 L63,50 A7,7 0 0 1 77,50 L100,50"
    assert runs["reversed"] == "M100,50 L47,50 A7,7 0 0 1 33,50 L0,50"
    assert runs["endpoint"] == "M0,50 L100,50"
    assert runs["vertical_one_hop"] == "M50,0 L50,33 A7,7 0 0 1 50,47 L50,100"
    # F3 (open): the path runs behind its start and doubles back.
    assert runs["near_start_F3"] == "M0,50 L-4,50 A7,7 0 0 1 10,50 L100,50"
    assert runs["close_pair_F3"] == "M0,50 L33,50 A7,7 0 0 1 47,50 L38,50 A7,7 0 0 1 52,50 L100,50"
    # H4: 30 + 40 + 50.
    assert data["run_length"] == pytest.approx(30 + 40 + math.hypot(30, 40), rel=1e-12, abs=0)
    assert data["run_length"] == 120.0
    # H5: one finding per rule that the synthetic sheet triggers.
    assert data["check_findings"] == [
        ["missing-from-index", "V2"], ["duplicate-tag", "I2"], ["missing-from-sheet", "PT-103"],
        ["missing-controller", "102"], ["size-mismatch", "V2"], ["unmarked-spec-break", "L1 / L2"]]
    # H6: one valve without fail action; case and suffix duplicates found (F4 fixed).
    sheet = data["sheet"]
    assert sheet["lint"] == ["control valve LV-101 has no fail action annotated",
                             "tag LIC-101 is used 2 times", "tag PZHH-102 is used 2 times"]
    assert sheet["loops"] == {"101": ["LIC-101", "lic-101", "LV-101"], "102": ["PZHH-102 (SIS)", "PZHH-102"]}
    assert sheet["svg_starts_with_svg"] is True
    # F5 (#8198): the bubble shows the parsed loop, not "102 (SIS)".
    assert sheet["suffix_drawn_on_loop_line_F5"] is False


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((delivered() / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["line_numbers"]['1-1/2"-FG-2001-C1A']["size_in"] = 0.5
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_in_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_reviewed_revision_holds_the_bound_source_bytes():
    module = builder()
    manifest = json.loads((delivered() / "manifest.json").read_text(encoding="utf-8"))
    try:
        module.kit.check_reviewed_revision(module.SPEC, manifest)
    except LookupError as error:
        pytest.skip(str(error))


def test_report_describes_the_inline_sheet():
    html = (delivered() / "index.html").read_text(encoding="utf-8")
    assert "inline SVG" in html
    assert "standalone SVG" not in html


def test_review_282_pzhh_trip_is_unknown():
    from digitalmodel.process_diagrams.tags import parse_tag

    tag = parse_tag("PZHH-401")
    assert tag.is_safety_function and tag.has_hh_ll and tag.is_trip is None
    page = (delivered() / "index.html").read_text(encoding="utf-8")
    example = page.split("[H1] HH", 1)[1].split("PZHH-401", 1)[1].split("FQI-416", 1)[0]
    assert "safety-system high-high threshold" in example
    assert "trip action remains unknown" in example
    assert "both safety and trip" not in page

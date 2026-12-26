# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the fatigue_apps module report (#3322).

Expected values are the hand calculations H1 to H5 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_fatigue_apps_module_report.py"
REPORT = ROOT / "docs/reports/modules/fatigue_apps"
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("fatigue_apps_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: wind 80 deg nearest wind02 (90 deg); Tp 7 s nearest wave02 (8 s).
    assert data["selected_references"] == ["wind02", "wave02"]
    assert data["wind_factor"] == pytest.approx((20 / 10) ** 2, **EXACT)
    assert data["wave_factor"] == pytest.approx(1.0 / 0.5, **EXACT)
    # H2: 4 x [200, 220, 180] + 2 x [30, 20, 10].
    assert data["scaled_tension_kN"] == pytest.approx([860.0, 920.0, 740.0], **EXACT)
    assert data["time_s"] == pytest.approx([0.0, 0.5, 1.0], **EXACT)
    # H3: reversals 860 -> 920 -> 740: half cycles of 60 and 180 kN.
    assert data["rainflow_ranges_kN"] == pytest.approx([60.0, 180.0], **EXACT)
    assert data["rainflow_counts"] == pytest.approx([0.5, 0.5], **EXACT)
    # H4: uniform bar 2500 mm^2, 0.4 MPa per kN.
    assert data["stress_ranges_MPa"] == pytest.approx([24.0, 72.0], **EXACT)
    # H5: N = 1e12 S^-3; D = 0.5 (24^3 + 72^3) / 1e12.
    assert data["cycles_to_failure"] == pytest.approx([1e12 / 24**3, 1e12 / 72**3], **EXACT)
    assert data["miner_damage"] == pytest.approx(1.93536e-7, **EXACT)
    # F1: a missing lookup table is refused.
    assert data["f1_refused"] == ["missing lookup table"]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["miner_damage"] = 3.0e-7
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_nonfinite_result_and_scratch_in_checkout_are_refused():
    module = builder()
    with pytest.raises(ValueError, match="finite"):
        module.kit.canonical({"x": math.inf})
    with pytest.raises(ValueError, match="outside the checkout"):
        module.calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_existing_scratch_files_survive_and_do_not_feed_the_run(tmp_path):
    # A scratch tree that already holds files of the builder's names: a
    # sentinel config.yml and an absent.csv that would defeat the missing-file probe.
    scratch = tmp_path / "shared"
    scratch.mkdir()
    (scratch / "config.yml").write_text("sentinel", encoding="utf-8")
    (scratch / "absent.csv").write_text("tension_kn,stress_mpa\n0,0\n100,40\n", encoding="utf-8")
    before = {p.name: p.read_bytes() for p in scratch.iterdir()}
    data = builder().calculate(scratch)
    assert {p.name: p.read_bytes() for p in scratch.iterdir() if p.is_file()} == before
    assert_hand_values(data)


def test_rainflow_reference_names_the_edition_once():
    # #6753 r2 note: "rainflow counting" was repeated, and the 2017 edition's status was not given.
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    item = html.split("<li>[R] ", 1)[1].split("</li>", 1)[0]
    assert item.count("rainflow counting") == 1
    assert "E1049-85 (reapproved 2017)" in item and "5.4.4 is assumed" in item
    assert "historical" in item and "E1049-85(2023) as active" in item


def test_f3_is_corrected_and_f2_links_its_issue():
    # #6753 r3 point 1: after #6854 the report shall not call F3 open or #6750 unresolved.
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "F3 (corrected, #6750)" in html and "F3 (open" not in html
    assert '<a href="https://github.com/vamseeachanta/digitalmodel/issues/6749">F2 (open, issue #6749)</a>' in html
    revisions = [c["revision"] for c in json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))]
    assert revisions == ["A", "B", "C"]

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the hull_library module report (#3317).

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
SCRIPT = ROOT / "scripts/reports/build_hull_library_module_report.py"
REPORT = ROOT / "docs/reports/modules/hull_library"
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("hull_library_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: d = sqrt((dL/200)^2 + (dB/40)^2 + (dT/12)^2), score = exp(-d).
    lk = data["lookup"]
    assert [m["hull_id"] for m in lk] == ["FPSO-260", "LNGC-250", "LNGC-300"]
    assert {m["source"] for m in lk} == {"builtin"}
    assert lk[0]["score"] == pytest.approx(math.exp(-math.hypot(2 / 40, 1 / 12)), **EXACT)
    assert lk[1]["score"] == pytest.approx(math.exp(-math.sqrt(0.05**2 + 0.025**2 + 0.125**2)), **EXACT)
    assert lk[2]["score"] == pytest.approx(math.exp(-0.25), **EXACT)
    assert lk[0]["factors"]["beam"] == pytest.approx(44 / 46, **EXACT)
    assert lk[0]["factors"]["draft"] == pytest.approx(13 / 14, **EXACT)
    assert lk[0]["displacement_ratio"] == pytest.approx(100000 / 110000, **EXACT)
    refused = math.exp(-math.sqrt(3.4**2 + 0.4**2 + (5 / 12) ** 2))
    assert refused < 0.05
    assert "FPSO-320" in data["lookup_refused"] and f"{refused:.2g}" in data["lookup_refused"]
    # H2: box 100 x 20 x 5 m to 150 x 25 x 7 m.
    assert data["scale_factors"] == pytest.approx([1.5, 1.25, 1.4], **EXACT)
    assert data["box_areas_m2"]["source"] == pytest.approx([2000, 500, 500, 100, 100], **EXACT)
    assert data["box_areas_m2"]["scaled"] == pytest.approx([3750, 1050, 1050, 175, 175], **EXACT)
    assert data["box_areas_m2"]["uniform"] == pytest.approx(4 * 3200, **EXACT)
    v = data["validation"]
    assert v["bounding_box_ok"] and v["no_degenerate_panels"] and v["normals_consistent"]
    assert v["max_aspect_ratio"] == pytest.approx(150 / 7, **EXACT)
    assert v["high_aspect_panels"] == 2
    # F1 counterexample: keel at z = 0 reads draft 0 (#6746).
    assert data["keel_at_zero"] == {"draft_m": 0.0, "bounding_box_ok": False}
    # F2: built-in Cb = displacement / (1.025 L B T) (#6747).
    assert data["builtin_cb"]["BOX-50"] == pytest.approx(300 / (1.025 * 50 * 12 * 2), **EXACT)
    assert data["builtin_cb"]["FST-100"] == pytest.approx(3000 / (1.025 * 100 * 18 * 5.5), **EXACT)
    # H3: inclusive bounds.
    assert data["rao_query_hits"] == ["v0", "v1"]
    # H4: 4 sqrt(m0) = Hs, so 2 sqrt(m0) = Hs / 2 for a unit RAO.
    mo = data["motions"]
    assert mo["heave_sig"] == pytest.approx(2.0, rel=1e-9, abs=0)
    assert mo["pitch_sig"] == pytest.approx(0.02, rel=1e-9, abs=0)
    assert mo["surge_sig"] == mo["sway_sig"] == mo["roll_sig"] == mo["yaw_sig"] == 0.0
    # H5: |pitch * dx| = 0.3 relative to unit heave; deg/m converted to rad/m.
    acc = data["acc_vertical_m_s2"]
    assert acc["pitch_rad"] / acc["heave"] == pytest.approx(0.3, rel=1e-9, abs=0)
    assert acc["pitch_deg"] == pytest.approx(acc["pitch_rad"], rel=1e-9, abs=0)


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["lookup"][0]["score"] = 0.9
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_reviewed_revision_holds_bound_sources():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    try:
        module.kit.check_reviewed_revision(module.SPEC, manifest)
    except LookupError as exc:
        pytest.skip(str(exc))


def test_findings_name_their_issues():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    findings = page.split('<h2 id="s8">', 1)[1].split('<h2 id="s9">', 1)[0]
    for label, issue in (("F1", 6746), ("F2", 6747), ("F3", 6748)):
        assert f"{label} (open, <a href=\"https://github.com/vamseeachanta/digitalmodel/issues/{issue}\">#{issue}</a>)" in findings

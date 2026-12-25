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


def _trapezoid(y, x):
    return sum((x[i + 1] - x[i]) * (y[i + 1] + y[i]) / 2 for i in range(len(x) - 1))


def hand_vertical_acceleration(hs=4.0, tp=10.0, gamma=3.3, w_min=0.02, w_max=8.0, n=400):
    """2 sqrt(m0) of w^4 S(w) for a unit heave RAO, JONSWAP rescaled to 4 sqrt(m0) = Hs."""
    wp = 2 * math.pi / tp
    w = [w_min + (w_max - w_min) * i / (n - 1) for i in range(n)]
    shape = [x**-5 * math.exp(-1.25 * (wp / x) ** 4)
             * gamma ** math.exp(-((x - wp) ** 2) / (2 * (0.07 if x <= wp else 0.09) ** 2 * wp**2)) for x in w]
    scale = hs**2 / 16 / _trapezoid(shape, w)
    return 2 * math.sqrt(_trapezoid([x**4 * s * scale for x, s in zip(w, shape)], w))


def hand_refusal():
    """H1 refusal: target (1000, 44, 13) m against FPSO-320 (320, 60, 18) m."""
    d = math.sqrt((680 / 200) ** 2 + (16 / 40) ** 2 + (5 / 12) ** 2)
    return d, math.exp(-d)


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
    assert lk[1]["factors"] == pytest.approx({"loa": 260 / 250, "beam": 44 / 43, "draft": 13 / 11.5}, **EXACT)
    assert lk[2]["factors"] == pytest.approx({"loa": 260 / 300, "beam": 44 / 50, "draft": 1.0}, **EXACT)
    _, refused = hand_refusal()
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
    # F1 fix on main (#6847): the same box with waterline_z = 5 m reads draft 5 m.
    assert data["keel_at_zero_waterline_5"] == {"draft_m": 5.0, "bounding_box_ok": True}
    # F2: built-in Cb = displacement / (1.025 L B T) (#6747).
    assert data["builtin_cb"]["BOX-50"] == pytest.approx(300 / (1.025 * 50 * 12 * 2), **EXACT)
    assert data["builtin_cb"]["FST-100"] == pytest.approx(3000 / (1.025 * 100 * 18 * 5.5), **EXACT)
    assert data["builtin_cb"]["FST-150"] == pytest.approx(8000 / (1.025 * 150 * 25 * 7), **EXACT)
    assert data["builtin_cb"]["LNGC-250"] == pytest.approx(90000 / (1.025 * 250 * 43 * 11.5), **EXACT)
    assert data["builtin_cb"]["FPSO-320"] == pytest.approx(220000 / (1.025 * 320 * 60 * 18), **EXACT)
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
    assert acc["heave"] == pytest.approx(hand_vertical_acceleration(), rel=1e-9, abs=0)
    assert acc["pitch_rad"] == pytest.approx(0.3 * hand_vertical_acceleration(), rel=1e-9, abs=0)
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
    url = "https://github.com/vamseeachanta/digitalmodel"
    assert f"F2 (open, <a href=\"{url}/issues/6747\">#6747</a>)" in findings
    for label, issue, fix in (("F1", 6746, 6847), ("F3", 6748, 6848)):
        assert (f"{label} (fixed on main, <a href=\"{url}/issues/{issue}\">#{issue}</a>, "
                f"by <a href=\"{url}/pull/{fix}\">#{fix}</a>)") in findings
    assert "(open, " not in findings.replace("F2 (open, ", "")


def test_page_prints_hand_refusal_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    d, score = hand_refusal()
    assert f"= {d:.6f}, score = {score:.6f} &lt; 0.05, refused" in page

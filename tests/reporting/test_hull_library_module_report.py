# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the hull_library module report (#3317).

Expected values are the hand calculations H1 to H5 of the report, section 5,
never builder output.
"""
import copy
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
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


def hand_vertical_acceleration():
    """H5, fixed JONSWAP case. The constant frequency step cancels in m4/m0."""
    hs, tp, gamma, w_min, w_max, n = 4.0, 10.0, 3.3, 0.02, 8.0, 400
    wp = 2 * math.pi / tp
    w = [w_min + (w_max - w_min) * i / (n - 1) for i in range(n)]
    shape = [x**-5 * math.exp(-1.25 * (wp / x) ** 4)
             * gamma ** math.exp(-((x - wp) ** 2) / (2 * (0.07 if x <= wp else 0.09) ** 2 * wp**2)) for x in w]
    shape[0] *= 0.5
    shape[-1] *= 0.5
    m4_over_m0 = math.fsum(x**4 * s for x, s in zip(w, shape)) / math.fsum(shape)
    return hs / 2 * math.sqrt(m4_over_m0)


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
    assert lk[0]["factors"] == pytest.approx({"loa": 1.0, "beam": 44 / 46, "draft": 13 / 14}, **EXACT)
    # #6853 screening assumptions. Hydrostatic mass = rho * Cb * L * B * T.
    masses = (1.025 * .85 * 260 * 46 * 14, 1.025 * .75 * 250 * 43 * 11.5, 1.025 * .75 * 300 * 50 * 13)
    assert [m["displacement_ratio"] for m in lk] == pytest.approx([100000 / d for d in masses], **EXACT)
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
    assert v["degenerate_count"] == 0
    assert v["actual_dims"] == {"length_m": 150, "beam_m": 25, "draft_m": 7}
    # F1 counterexample: keel at z = 0 reads draft 0 (#6746).
    assert data["keel_at_zero"] == {"draft_m": 0.0, "bounding_box_ok": False}
    # F1 fix on main (#6847): the same box with waterline_z = 5 m reads draft 5 m.
    assert data["keel_at_zero_waterline_5"] == {"draft_m": 5.0, "bounding_box_ok": True}
    # #7220: the keel is 5 m ABOVE the waterline. Absolute depth would pass.
    assert data["keel_above_waterline"] == {"draft_m": -5.0, "bounding_box_ok": False}
    # F2: infer Cb from the calculated masses, compare to the stated assumptions.
    assert data["builtin_cb"]["SEMI-100"] is None
    assert data["builtin_cb"] == pytest.approx({
        "BOX-50": 1.0, "FST-100": .85, "FST-150": .85, "FPSO-260": .85, "FPSO-320": .85,
        "LNGC-250": .75, "LNGC-300": .75, "SEMI-100": None,
    }, **EXACT)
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
    from digitalmodel.parametric.fingerprint import code_text

    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    path = "src/digitalmodel/hydrodynamics/wave_spectra.py"
    reviewed = manifest["reviewed_sources"]
    assert set(reviewed) == set(module.SPEC.sources)
    assert {p for p in reviewed if reviewed[p] != manifest["sources"][p]} == {path}
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    checks = page.split('<h2 id="s6">', 1)[1].split('<h2 id="s7">', 1)[0]
    assert ("Of the package sources in <code>reviewed_sources</code>, "
            "only <code>wave_spectra.py</code> differs from that revision.") in checks
    assert "The report test [Q] has also changed" in checks
    current = (ROOT / path).read_bytes()
    assert hashlib.sha256(current).hexdigest() == manifest["sources"][path]
    try:
        module.kit.check_reviewed_revision(module.SPEC, {**manifest, "sources": reviewed})
    except LookupError as exc:
        pytest.skip(str(exc))
    baseline = module.kit._git("show", f"{module.SPEC.reviewed_revision}:{path}")
    baseline.check_returncode()
    assert code_text(current) == code_text(baseline.stdout)
    report_test = module.SPEC.report_test
    assert report_test not in reviewed
    original = module.kit._git("show", f"{module.SPEC.reviewed_revision}:{report_test}")
    original.check_returncode()
    assert hashlib.sha256(original.stdout).hexdigest() != manifest["sources"][report_test]


def test_findings_name_their_issues():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    findings = page.split('<h2 id="s8">', 1)[1].split('<h2 id="s9">', 1)[0]
    url = "https://github.com/vamseeachanta/digitalmodel"
    for label, issue, fix in (("F1", 6746, 6847), ("F2", 6747, 6853), ("F3", 6748, 6848)):
        assert (f"{label} (fixed on main, <a href=\"{url}/issues/{issue}\">#{issue}</a>, "
                f"by <a href=\"{url}/pull/{fix}\">#{fix}</a>)") in findings
    assert "(open, " not in findings
    assert "waterline_z − z_min" in findings and "/pull/7220" in findings
    assert "SEMI-100" in findings and "not established" in findings
    assert "100 000/145 882.1 = 0.685485" in page
    assert "max_uncovered_m0_fraction" in page and "heading_tolerance_deg" in page


def test_page_prints_hand_refusal_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    d, score = hand_refusal()
    assert f"= {d:.6f}, score = {score:.6f} &lt; 0.05, refused" in page


@pytest.mark.parametrize("value", [math.nan, math.inf, None, True, False, "5", "", [], 0, -1, 1e308])
def test_box_refuses_invalid_geometry(value):
    module = builder()
    for index in range(4):
        if index == 3 and type(value) is int:  # top elevation can be zero or negative
            continue
        dims = [100, 20, 5, 0]
        dims[index] = value
        with pytest.raises((TypeError, ValueError)):
            module._box(*dims)


def test_returned_hull_cannot_be_reported_as_refused():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["lookup_refused"] = "returned"
    with pytest.raises(ValueError, match="refusal"):
        builder().sections(data)


@pytest.mark.parametrize("value", [
    math.nan, math.inf, None, True, np.bool_(False), np.ma.masked, 1j,
    np.timedelta64(1, "s"), np.datetime64("2027-01-01"), "bad", "1",
])
def test_sections_refuse_invalid_display_values(value):
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["acc_vertical_m_s2"]["heave"] = value
    with pytest.raises((TypeError, ValueError), match="heave"):
        module.sections(data)


def test_sections_check_numeric_columns_before_rendering():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    expected = module.sections(data)
    data["validation"]["high_aspect_panels"] = np.int32(data["validation"]["high_aspect_panels"])
    assert module.sections(data) == expected
    with pytest.raises(ValueError, match="scale_factors"):
        module.sections({**data, "scale_factors": []})
    for match in data["lookup"]:
        match["score"] = None
    with pytest.raises((TypeError, ValueError), match="score"):
        module.sections(data)


def test_empty_output_cannot_overwrite_checkout_readme(tmp_path, monkeypatch):
    module = builder()
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(module.kit, "ROOT", tmp_path)
    for output in ("", Path(".")):
        with pytest.raises(ValueError, match="output"):
            module.build(tmp_path.parent / "scratch", output)
    assert not (tmp_path / "README.md").exists()


def test_empty_scratch_outside_checkout_is_refused(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    with pytest.raises(ValueError, match="scratch"):
        builder().calculate("")


@pytest.mark.parametrize("key, value", [
    ("heave_m_per_m", True), ("pitch_rad_per_m", "0.01"), ("pitch_deg_per_m", -0.5),
    ("heave_m_per_m", None), ("pitch_rad_per_m", math.nan), ("heave_m_per_m", 1e308),
])
def test_rao_amplitudes_cannot_be_coerced_or_overflow(tmp_path, key, value):
    module = builder()
    module.INPUTS["rao"][key] = value
    with pytest.raises((TypeError, ValueError), match="heave|pitch"):
        module.calculate(tmp_path)

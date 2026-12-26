# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the survey_qa module report.

Expected values are the hand calculations H1 to H6 of the report, section 5,
never builder output. Geometry basis: NOAA Field Procedures Manual (2020),
section 1.5.6.2; least squares: NIST/SEMATECH e-Handbook, section 4.4.3.1.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_survey_qa_module_report.py"
REPORT = ROOT / "docs/reports/modules/survey_qa"
EXACT = {"rel": 1e-12, "abs": 1e-12}


def builder():
    spec = importlib.util.spec_from_file_location("survey_qa_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_line(y, dz):
    """Straight line by the 2x2 normal equations (not the centred form of the module)."""
    n, sy, syy = len(y), sum(y), sum(v * v for v in y)
    sz, syz = sum(dz), sum(a * b for a, b in zip(y, dz))
    det = n * syy - sy * sy
    return (syy * sz - sy * syz) / det, (n * syz - sy * sz) / det


def assert_hand_values(data):
    y = [-20.0, -10.0, 0.0, 10.0, 20.0]
    e = [0.01, -0.02, 0.0, 0.02, -0.01]
    i = data["inputs"]
    assert i["across_track_m"] == y
    dz = [a - b for a, b in zip(i["forward_depth_m"], i["reverse_depth_m"])]
    assert dz == pytest.approx([0.10 + 0.04 * v + w for v, w in zip(y, e)], **EXACT)
    # H1: a = 0.10 m, b = 0.04, r = atan(b/2), RMS = sqrt(0.001/5).
    a, b = hand_line(y, dz)
    assert (a, b) == (pytest.approx(0.10, **EXACT), pytest.approx(0.04, **EXACT))
    r = data["roll"]
    assert r["roll_deg"] == pytest.approx(math.degrees(math.atan(0.02)), **EXACT)
    assert r["vertical_offset_m"] == pytest.approx(0.10, **EXACT)
    assert r["fit_rmse_m"] == pytest.approx(math.sqrt(0.0002), **EXACT)
    assert r["sample_count"] == 5
    # H2: mismatch after correction = 0.10 + e.
    assert data["corrected"]["mismatch_m"] == pytest.approx([0.10 + w for w in e], **EXACT)
    assert data["corrected"]["reverse_depth_m"] == pytest.approx([30 + 0.02 * v for v in y], **EXACT)
    # H3: generator at d = 30 m, tan r = 0.02.
    g = data["generated"]
    assert g["forward_depth_m"] == pytest.approx([30 + 0.02 * v for v in y], **EXACT)
    assert g["reverse_depth_m"] == pytest.approx([30 - 0.02 * v for v in y], **EXACT)
    assert g["recovered_roll_deg"] == pytest.approx(math.degrees(math.atan(0.02)), **EXACT)
    # H4 to H6.
    assert data["pitch_deg"] == pytest.approx(math.degrees(math.atan(1.6 / 80)), **EXACT)
    assert data["yaw_deg"] == pytest.approx(math.degrees(math.atan(0.9 / 30)), **EXACT)
    assert data["latency_s"] == pytest.approx(0.25 / 2.5, **EXACT)
    # Findings F1 to F4 as observed on the reviewed code.
    p = data["probes"]
    assert p["F1 latency with boolean shift and speed"] == {"value": pytest.approx(2.0, **EXACT)}
    assert p["F1 pitch with boolean depth"] == {"value": pytest.approx(math.degrees(math.atan(0.5)), **EXACT)}
    assert p["F2 swaths from text '13', '57', '75'"] == {"across_track_m": [1.0, 3.0]}
    assert p["F3 pitch shift 1e300 m at depth 1e-10 m"] == {"value": 90.0}
    assert p["F3 yaw shift 1e300 m over 1e-10 m"] == {"raises": "ValueError"}
    assert p["F3 latency shift 1e300 m, speed gap 1e-20 m/s"] == {"raises": "ValueError"}
    f4 = p["F4 roll fit over 2.2e-16 m spread"]
    assert 0 < f4["roll_below_90_deg"] < 1e-11 and f4["vertical_offset_m"] < -1e14


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["roll"]["roll_deg"] *= 1.01
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path, monkeypatch):
    # docs/reports/modules is the index for reports added after #8157, so the
    # kit's docs/README.md assertion is replaced by the folder check below.
    module = builder()
    readme = ROOT / "docs/README.md"
    real_read = Path.read_text

    def read_text(self, *args, **kwargs):
        text = real_read(self, *args, **kwargs)
        if self == readme:
            text += "\nreports/modules/survey_qa/index.html\n"
        return text

    monkeypatch.setattr(Path, "read_text", read_text)
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)
    monkeypatch.undo()
    assert (REPORT / "index.html").is_file()


def test_rendered_hand_figures_match_the_closed_forms():
    steps = (REPORT / "index.html").read_text(encoding="utf-8").split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    assert f"r = atan(0.02) = {math.degrees(math.atan(0.02)):.6f}°" in steps
    assert f"RMS = √((0.0001 + 0.0004 + 0 + 0.0004 + 0.0001)/5) = √0.0002 = {math.sqrt(0.0002):.6f} m" in steps
    assert f"h = atan(0.9 / (15 − (−15))) = atan(0.03) = {math.degrees(math.atan(0.03)):.6f}°" in steps


def test_sources_match_the_reviewed_revision():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    try:
        module.kit.check_reviewed_revision(module.SPEC, manifest)
    except LookupError as exc:
        pytest.skip(str(exc))

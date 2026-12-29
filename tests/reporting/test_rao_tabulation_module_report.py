# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the rao_tabulation module report (#8003).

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
SCRIPT = ROOT / "scripts/reports/build_rao_tabulation_module_report.py"
REPORT = ROOT / "docs/reports/modules/rao_tabulation"
EXACT = {"rel": 1e-12, "abs": 0}
PHASE = {"rel": 1e-9, "abs": 1e-9}


def builder():
    spec = importlib.util.spec_from_file_location("rao_tabulation_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    q1, q2 = data["table"]
    # H1: cell centre, heave (1 + 2 + 3 + 4) / 4; phasor (0.5, 0.5) -> 45 deg; T = 2 pi / 0.75.
    assert q1["heave"] == pytest.approx(2.5, **EXACT)
    assert q1["heave_phase_deg"] == pytest.approx(45.0, **PHASE)
    assert q1["period_s"] == pytest.approx(2 * math.pi / 0.75, **EXACT)
    # H2: t_omega = 0.2, t_beta = 1/3; phasor (0.8, 0.2).
    heave = 0.8 * (2 / 3) * 1 + 0.8 * (1 / 3) * 2 + 0.2 * (2 / 3) * 3 + 0.2 * (1 / 3) * 4
    assert q2["heave"] == pytest.approx(heave, **EXACT)
    assert q2["heave_phase_deg"] == pytest.approx(math.degrees(math.atan2(0.2, 0.8)), **PHASE)
    assert q2["period_s"] == pytest.approx(2 * math.pi / 0.6, **EXACT)
    # H3: the router peak is Q1.
    assert data["summary"]["peak_heave_amplitude"] == pytest.approx(2.5, **EXACT)
    assert data["summary"]["peak_heave_period_s"] == pytest.approx(2 * math.pi / 0.75, **EXACT)
    assert data["summary"]["peak_heave_heading_deg"] == 45.0
    # H4: 350 deg between 315 deg (heave 8) and 360 deg (heave 1); the workflow refuses it (F2).
    assert data["wrap_heave_350"] == pytest.approx(8 + (1 - 8) * 35 / 45, **EXACT)
    assert "outside" in data["refusals"]["heading 350 on a 0 to 315 deg table"]
    # H5: strictly below 0.3 rad/s is an artifact; earlier labels are kept.
    assert [row["status"] for row in data["screen"]] == [
        "low_freq_artifact", "screening_range", "screening_range"]
    assert data["screen"][2]["reliability"] == "irregular_frequency"
    assert data["screen_without_policy"] == "NOT_EVALUATED"
    # F1: booleans are refused.
    for case in ("boolean heading", "boolean frequency", "boolean heading axis"):
        assert "boolean" in data["refusals"][case]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["table"][0]["heave"] = 2.4
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_results_carry_no_local_path():
    # F4: the router's rao_csv may be an absolute path; it stays out of the evidence.
    text = (REPORT / "results.json").read_text(encoding="utf-8")
    assert "rao_csv" not in text and "/tmp" not in text and "/home" not in text


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_published_phase_cutoff():
    from digitalmodel.hydrodynamics.rao_tabulation import workflow

    data = copy.deepcopy(builder().DATABASE)
    data["amplitudes"][0][0][2] = 1e-9
    query = {"frequency": 0.75, "heading_deg": 0, "period_s": 2 * math.pi / 0.75}
    row = workflow._interpolated_rows(workflow._rao_data(data), [query], "linear")[0]
    assert row["heave_phase_deg"] == pytest.approx(90)  # only the 3 m/m sample contributes
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "at or below 10⁻⁹ times the peak" in text and "translation or rotation" in text

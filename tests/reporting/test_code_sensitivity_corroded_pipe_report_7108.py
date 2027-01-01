# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision K of the code_sensitivity report: corroded pipe pressure worked by hand (#7108).

A synthetic pipe: OD 508 mm, wall 12.7 mm (D/t 40), one blunt defect 5.08 mm deep
(d/t 0.4) and 254 mm long, SMYS 358.5 MPa, SMTS 455 MPa, design factor 0.72, modified
B31G chosen. z = L^2 / (D t) = 254^2 / (508 x 12.7) = 10 exactly. The closed forms are
written out here from the module docstrings; no module output is used as the oracle.
"""
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/code_sensitivity"
ORIG, MOD, F101 = ("ASME B31G (2012), original", "ASME B31G (2012), modified (0.85 dL)",
                   "DNV-RP-F101 (2010), Part B")
D, T, DEPTH, L, SMYS, SMTS, F = 508.0, 12.7, 5.08, 254.0, 358.5, 455.0, 0.72
Z = L**2 / (D * T)
KSI10_MPA = 10_000 * 6894.757293168361 / 1e6  # 10 ksi, exact inch and pound

# Original: flow 1.1 SMYS, parabolic area 2/3 d/t, M = sqrt(1 + 0.8 z).
FLOW_O = 1.1 * SMYS
M_O = math.sqrt(1 + 0.8 * Z)
A_O = 2 / 3 * DEPTH / T
FAIL_O = 2 * FLOW_O * T / D * (1 - A_O) / (1 - A_O / M_O)
# Modified: flow SMYS + 10 ksi, 0.85 d/t, M = sqrt(1 + 0.6275 z - 0.003375 z^2) for z <= 50.
FLOW_M = SMYS + KSI10_MPA
M_M = math.sqrt(1 + 0.6275 * Z - 0.003375 * Z**2)
A_M = 0.85 * DEPTH / T
FAIL_M = 2 * FLOW_M * T / D * (1 - A_M) / (1 - A_M / M_M)
# DNV-RP-F101 Part B: SMTS on (D - t), Q = sqrt(1 + 0.31 z), then F1 = 0.9 times F2 = F.
Q = math.sqrt(1 + 0.31 * Z)
CAP = 2 * T * SMTS / (D - T) * (1 - DEPTH / T) / (1 - DEPTH / T / Q)


def assert_corroded_pipe_oracle(cp):
    assert Z == pytest.approx(10.0, rel=1e-15)
    rows = {r["code"]: r for r in cp["codes"]}
    o, m, f = rows[ORIG], rows[MOD], rows[F101]
    assert o["flow_stress_mpa"] == pytest.approx(394.35, rel=1e-12)
    assert o["bulging_factor"] == pytest.approx(3.0, rel=1e-12)
    assert o["failure_pressure_mpa"] == pytest.approx(FAIL_O, rel=1e-12)
    assert FAIL_O == pytest.approx(15.870183, rel=1e-7)
    assert o["value"] == pytest.approx(F * FAIL_O, rel=1e-12)
    assert m["flow_stress_mpa"] == pytest.approx(FLOW_M, rel=1e-12)
    assert m["bulging_factor"] == pytest.approx(math.sqrt(6.9375), rel=1e-12)
    assert m["failure_pressure_mpa"] == pytest.approx(FAIL_M, rel=1e-12)
    assert m["value"] == pytest.approx(F * FAIL_M, rel=1e-12)
    assert f["bulging_factor"] == pytest.approx(math.sqrt(4.1), rel=1e-12)
    assert f["defect_free_pressure_mpa"] == pytest.approx(2 * T * SMTS / (D - T), rel=1e-12)
    assert f["failure_pressure_mpa"] == pytest.approx(CAP, rel=1e-12)
    assert f["value"] == pytest.approx(0.9 * F * CAP, rel=1e-12)
    assert cp["spread_ratio"] == pytest.approx(F * FAIL_M / (0.9 * F * CAP), rel=1e-12)
    assert cp["most_onerous_code"] == F101
    # MAOP 11.4 MPa lies between the DNV row (11.305) and both B31G rows (11.427, 11.661).
    v = {r["code"]: r["verdict"] for r in cp["maop_11_4"]["codes"]}
    assert v == {ORIG: True, MOD: True, F101: False}
    assert cp["maop_11_4"]["verdict_changes"] is True
    # At 5 MPa both numerical passes are withheld at d/t 0.82. DNV still judges.
    deep = {r["code"]: r for r in cp["deep_defect"]["codes"]}
    assert deep[ORIG]["verdict"] is None and deep[MOD]["verdict"] is None
    assert any("validity limit 0.80" in n for n in deep[ORIG]["notes"])
    assert deep[F101]["verdict"] is False


def results():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def builder():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "code_sensitivity_report", ROOT / "scripts/reports/build_code_sensitivity_module_report.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_committed_corroded_pipe_results_match_hand_calculation():
    assert_corroded_pipe_oracle(results()["corroded_pipe"])


def test_api_replay_matches_corroded_pipe_hand_calculation():
    assert_corroded_pipe_oracle(builder().calculate_corroded_pipe())


def test_area_factor_swapped_fails_corroded_pipe_oracle():
    case = builder().calculate_corroded_pipe()
    row = next(r for r in case["codes"] if r["code"] == MOD)
    row["value"] = F * 2 * FLOW_M * T / D * (1 - A_O) / (1 - A_O / M_M)  # 2/3 d/t in the modified row
    with pytest.raises(AssertionError):
        assert_corroded_pipe_oracle(case)


def test_report_shows_revision_k():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "5.10 Corroded pipe allowable pressure (revision K)" in text and "Table 24." in text
    (rev_k,) = [c for c in json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
                if c["revision"] == "K"]
    assert "corroded_pipe" in rev_k["change"]


def test_deep_b31g_screen_retains_failures():
    report = builder()
    for maop, expected in [(5.0, (None, None)), (7.0, (None, False)), (8.0, (False, False))]:
        report.CORRODED["deep_maop_mpa"] = maop
        rows = report.calculate_corroded_pipe()["deep_defect"]["codes"]
        verdicts = {row["code"]: row["verdict"] for row in rows}
        assert (verdicts[ORIG], verdicts[MOD]) == expected
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Above d/t 0.80, B31G withholds numerical passes and retains failures" in page

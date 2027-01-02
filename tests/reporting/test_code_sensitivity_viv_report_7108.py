# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision J of the code_sensitivity report: free-span VIV onset worked by hand (#7108).

A synthetic pinned-pinned span: OD 0.3239 m, wall 0.0159 m, 25 m long, E 207 GPa,
steel 7850, content 200 and sea water 1025 kg/m3, current 0.6 m/s, gap 0.5 m
(e/D >= 0.8, so Ca = 1 and psi_proxi = 1), structural damping 0.01, gamma_on_IL 1.1,
gamma_on_CF 1.2, gamma_k 1.3, DNV-RP-F105 chosen. The closed forms are written out
here from the module docstrings; no module output is used as the oracle.
"""
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/code_sensitivity"
F105, C205 = "DNV-RP-F105 (2006), free-span onset", "DNV-RP-C205 (2010), submerged onset boundary"
D, WT, L, E, U = 0.3239, 0.0159, 25.0, 207e9, 0.6
DI = D - 2 * WT
EI = E * math.pi / 64 * (D**4 - DI**4)
M_E = (7850 * math.pi / 4 * (D**2 - DI**2) + 200 * math.pi / 4 * DI**2
       + 1.0 * 1025 * math.pi / 4 * D**2)  # steel + content + added mass, Ca = 1
FN = 9.87 / (2 * math.pi * L**2) * math.sqrt(EI / M_E)  # module C1 = 9.87 for pinned-pinned
KS = 4 * math.pi * M_E * 0.01 / (1025 * D**2)
VR = U / (FN * D)


def assert_viv_oracle(vv):
    assert EI == pytest.approx(37_864_772.2, rel=1e-9)
    assert M_E == pytest.approx(218.6317, rel=1e-6)
    il = {r["code"]: r for r in vv["in_line"]["codes"]}
    cf = {r["code"]: r for r in vv["cross_flow"]["codes"]}
    for rows in (il, cf):
        for r in rows.values():
            assert r["natural_frequency_hz"] == pytest.approx(FN, rel=1e-12)
            assert r["effective_mass_kgm"] == pytest.approx(M_E, rel=1e-12)
            assert r["characteristic_ks"] == pytest.approx(KS, rel=1e-12)
            assert r["reduced_velocity"] == pytest.approx(VR, rel=1e-12)
    # Replacing 9.87 with pi^2 lowers the frequency by about 4.19234e-5 Hz.
    assert vv["fn_with_pi_squared_hz"] / FN == pytest.approx(math.pi**2 / 9.87, rel=1e-12)
    # F105 IL: Ks / gamma_k = 0.1965 < 0.4, so onset 1.0 / 1.1; C205 IL onset 1.0, unfactored.
    assert KS / 1.3 < 0.4
    assert il[F105]["onset_vr"] == pytest.approx(1.0 / 1.1, rel=1e-12)
    assert il[F105]["value"] == pytest.approx(VR * 1.1, rel=1e-12)
    assert il[C205]["value"] == pytest.approx(VR, rel=1e-12)
    assert il[F105]["verdict"] is False and il[C205]["verdict"] is False
    assert vv["in_line"]["spread_ratio"] == pytest.approx(1.1, rel=1e-12)
    assert vv["in_line"]["verdict_changes"] is False
    # CF: psi_proxi = 1 at e/D >= 0.8, so F105 onset 3.0 / 1.2 = 2.5; C205 onset 3.0.
    assert 0.5 / D >= 0.8
    assert cf[F105]["onset_vr"] == pytest.approx(2.5, rel=1e-12)
    assert cf[F105]["value"] == pytest.approx(VR / 2.5, rel=1e-12)
    assert cf[C205]["value"] == pytest.approx(VR / 3.0, rel=1e-12)
    assert cf[F105]["verdict"] is True and cf[C205]["verdict"] is True
    assert vv["cross_flow"]["spread_ratio"] == pytest.approx(1.2, rel=1e-12)
    # Onset current of the F105 IL row: (1 / 1.1) fn D.
    assert il[F105]["onset_current_ms"] == pytest.approx(FN * D / 1.1, rel=1e-12)
    # F8: damping 0.1 puts Ks above the C205 pure in-line onset limit.
    hi = vv["c205_il_damping_0_1"]
    assert hi["characteristic_ks"] == pytest.approx(10 * KS, rel=1e-12) and hi["characteristic_ks"] > 1.8
    assert hi["verdict"] is None and hi["value"] is None
    assert "not established" in hi["reason"]


def results():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def builder():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "code_sensitivity_report", ROOT / "scripts/reports/build_code_sensitivity_module_report.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_committed_viv_results_match_hand_calculation():
    assert_viv_oracle(results()["viv"])


def test_api_replay_matches_viv_hand_calculation():
    assert_viv_oracle(builder().calculate_viv())


def test_added_mass_dropped_fails_viv_oracle():
    case = builder().calculate_viv()
    for row in case["in_line"]["codes"]:
        row["natural_frequency_hz"] *= math.sqrt(M_E / (M_E - 84.457))  # Ca = 0
    with pytest.raises(AssertionError):
        assert_viv_oracle(case)


def test_report_shows_revision_j():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    delta_hz = FN * (1 - math.pi**2 / 9.87)
    assert f"{FN:.12f} Hz" in text
    assert f"{FN - delta_hz:.12f} Hz" in text
    assert f"{delta_hz:.10f} Hz lower" in text
    assert "5.9 Free-span VIV onset (revision J)" in text and "Table 23." in text
    assert "viv.py</code> (revision J)" in text
    assert "F8, fixed." in text
    assert "C205 pure in-line onset not established" in text

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision G of the code_sensitivity report: Morison base shear worked by hand (#7108).

A synthetic vertical cylinder, D = 1.5 m in d = 40 m, Airy wave H = 5 m, T = 9 s,
uniform in-line current 0.6 m/s, marine growth k = 0.02 m (rough), extratropical
storm, API/ISO F_k = 0.95, four legs end-on (blockage 0.80), no stretching,
DNV-RP-C205 chosen. The closed forms are written out here from the dispersion
relation and the integrals of tests/code_sensitivity/test_morison_codes.py; no
module output is used as the oracle.
"""
import copy
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/code_sensitivity"
DNV, API, ISO = "DNV-RP-C205 (2010)", "API RP 2A-WSD (21st ed.)", "ISO 19902 with ISO 19901-1"
G, RHO, NU = 9.80665, 1025.0, 1.19e-6
D, DEPTH, A_W, T, U = 1.5, 40.0, 2.5, 9.0, 0.6
OMEGA = 2 * math.pi / T


def wavenumber():
    k = OMEGA**2 / G
    for _ in range(200):  # fixed point of omega^2 = g k tanh(k d)
        k = OMEGA**2 / (G * math.tanh(k * DEPTH))
    return k


K = wavenumber()
S1 = OMEGA * A_W / K
S2 = (OMEGA * A_W) ** 2 / math.sinh(K * DEPTH) ** 2 * (DEPTH / 2 + math.sinh(2 * K * DEPTH) / (4 * K))
SI = G * A_W * math.tanh(K * DEPTH)
U_M = OMEGA * A_W / math.tanh(K * DEPTH)
KC = U_M * T / D
C_PI = 1.50 - 0.024 * (12 / 1.05 - 10)
PSI = C_PI + 0.10 * (KC - 12)
CD_DNV = 1.05 * PSI
CM_DNV = max(2.0 - 0.044 * (KC - 3), 1.6 - (1.05 - 0.65))


def peak(cd, cm, fk, b, n=20_000):
    """Grid maximum over 0 to pi/2, then a golden-section refinement."""
    ad, ai = 0.5 * RHO * cd * D, RHO * cm * math.pi * D**2 / 4 * fk * SI

    def f(t):
        c = math.cos(t)
        return ad * (fk * fk * S2 * c * c + 2 * fk * b * U * S1 * c + b * b * U * U * DEPTH) + ai * math.sin(t)

    i = max(range(n + 1), key=lambda j: f(j * (math.pi / 2) / n))
    lo, hi = max(0.0, (i - 1) * math.pi / 2 / n), min(math.pi / 2, (i + 1) * math.pi / 2 / n)
    for _ in range(100):
        m1, m2 = lo + (hi - lo) * 0.382, lo + (hi - lo) * 0.618
        lo, hi = (m1, hi) if f(m1) < f(m2) else (lo, m2)
    return f((lo + hi) / 2)


def assert_morison_oracle(mo):
    assert K == pytest.approx(0.0513598994561719, rel=1e-12)
    rows = {r["code"]: r for r in mo["codes"]}
    dnv, api, iso = rows[DNV], rows[API], rows[ISO]
    assert dnv["u_m_ms"] == pytest.approx(U_M, rel=1e-9)
    assert dnv["kc"] == pytest.approx(KC, rel=1e-9)
    assert dnv["reynolds"] == pytest.approx((U_M + U) * D / NU, rel=1e-9)
    assert dnv["cd"] == pytest.approx(CD_DNV, rel=1e-9) and dnv["cm"] == pytest.approx(CM_DNV, rel=1e-9)
    assert dnv["value"] == pytest.approx(peak(CD_DNV, CM_DNV, 1.0, 1.0), rel=1e-7)
    assert api["kc"] == pytest.approx(0.95 * KC, rel=1e-9)
    assert (api["cd"], api["cm"], api["kinematics_factor"], api["blockage"]) == (1.05, 1.2, 0.95, 0.80)
    assert api["value"] == pytest.approx(peak(1.05, 1.2, 0.95, 0.80), rel=1e-7)
    assert iso["value"] == pytest.approx(api["value"], rel=1e-12)
    assert api["ratio_to_chosen"] == pytest.approx(api["value"] / dnv["value"], rel=1e-9)
    assert mo["spread_ratio"] == pytest.approx(dnv["value"] / api["value"], rel=1e-9)
    assert mo["most_onerous_code"] == DNV
    assert api["main_cause"] == "inertia coefficient"
    assert mo["refusals"]["kinematics_factor"].startswith("kinematics_factor 1.2 outside")
    assert mo["refusals"]["surface"].startswith("surface 'smooth' with k/D")


def results():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def builder():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "code_sensitivity_report", ROOT / "scripts/reports/build_code_sensitivity_module_report.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_committed_morison_results_match_hand_calculation():
    assert_morison_oracle(results()["morison"])


def test_api_replay_matches_morison_hand_calculation():
    assert_morison_oracle(builder().calculate()["morison"])


def test_morison_report_ignores_last_bit_roundoff(tmp_path, monkeypatch):
    report = builder()
    raw = report.calculate()
    monkeypatch.setattr(report, "calculate", lambda: copy.deepcopy(raw))
    report.build(tmp_path / "first")
    mo = raw["morison"]
    for row in [*mo["codes"], mo["highest"], mo["lowest"], mo]:
        for key in ("value", "drag_only_n", "inertia_only_n", "ratio_to_chosen", "spread_ratio"):
            if key in row:
                row[key] = row[key] + 6 * math.ulp(row[key])
    report.build(tmp_path / "second")
    for name in ("results.json", "index.html", "manifest.json"):
        assert (tmp_path / "first" / name).read_bytes() == (tmp_path / "second" / name).read_bytes(), name


def test_wrong_morison_value_fails_oracle():
    case = builder().calculate()["morison"]
    case["codes"][0]["value"] *= 0.95**2  # F_k applied to the DNV row
    with pytest.raises(AssertionError):
        assert_morison_oracle(case)


def test_report_shows_revision_g():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "5.6 Morison base shear" in text and "Table 18." in text


def test_drag_expansion_is_limited_to_positive_velocity():
    # At theta = pi the orbital velocity opposes the current. Integrate signed drag.
    dz = DEPTH / 10000
    velocities = (U - OMEGA * A_W * math.cosh(K * (i + 0.5) * dz) / math.sinh(K * DEPTH)
                  for i in range(10000))
    force = 0.5 * RHO * CD_DNV * D * dz * sum(v * abs(v) for v in velocities)
    assert force == pytest.approx(-8768.8, abs=0.05)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "v|v|" in page and "For 0 ≤ θ ≤ π/2" in page
    assert "base shear over the cycle is" not in page


def test_storm_comparison_labels_assumptions():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split("5.6 Morison")[1].split("</h3>", 1)[-1].split("<h3>")[0]
    assert f"KC = {0.95 * KC:.3f}" in section
    assert "assumes the unadjusted" in section and "assumed for ISO" in section
    assert "ISO 19902 holds the API values" not in page
    assert "holds no Table A.2 values" in section

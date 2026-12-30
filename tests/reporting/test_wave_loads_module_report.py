# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7111)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_wave_loads_module_report.py"
REPORT = ROOT / "docs/reports/modules/wave_loads"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
G, RHO = 9.80665, 1025.0
H, T, D_WATER, DIAM = 2.0, 8.0, 30.0, 1.0


def builder():
    spec = importlib.util.spec_from_file_location("wave_loads_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-9):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


def wave_number():
    """Bisection on omega^2 = g k tanh(k d), independent of the module's Newton solver."""
    omega2 = (2 * math.pi / T) ** 2
    lo, hi = 1e-6, 10.0
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if G * mid * math.tanh(mid * D_WATER) < omega2:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


def peak(f_d, f_i):
    """max over theta of F_D cos|cos| + F_I sin."""
    return f_i if f_d < f_i / 2 else f_d + f_i**2 / (4 * f_d)


def assert_oracle(data):
    w = data["worked"]
    k = wave_number()
    omega, a, kd, d = 2 * math.pi / T, H / 2, k * D_WATER, D_WATER
    close(w["k_per_m"], k)
    close(w["wavelength_m"], 2 * math.pi / k)
    u_m = omega * a / math.tanh(kd)
    close(w["u_max_m_s"], u_m)
    kc = u_m * T / DIAM
    close(w["kc"], kc)
    assert 2.0 <= kc < 12.0
    c_pi = 1.50 - 0.024 * (12 / 0.65 - 10)
    psi = c_pi + 0.10 * (kc - 12)
    cd, cm = 0.65 * psi, max(2.0 - 0.044 * (kc - 3), 1.6)
    close(w["dnv_smooth"]["psi"], psi)
    close(w["dnv_smooth"]["cd"], cd)
    close(w["dnv_smooth"]["cm"], cm)
    assert (w["api_rough"]["cd"], w["api_rough"]["cm"]) == (1.05, 1.2)
    scale = (omega * a / math.sinh(kd)) ** 2
    f_d = 0.5 * RHO * cd * DIAM * scale * (math.sinh(2 * kd) / (4 * k) + d / 2)
    f_i = RHO * cm * math.pi * DIAM**2 / 4 * omega**2 * a / k
    m_d = 0.5 * RHO * cd * DIAM * scale * (
        d**2 / 4 + d * math.sinh(2 * kd) / (4 * k) - (math.cosh(2 * kd) - 1) / (8 * k**2))
    m_i = RHO * cm * math.pi * DIAM**2 / 4 * omega**2 * a / math.sinh(kd) * (
        d * math.sinh(kd) / k - (math.cosh(kd) - 1) / k**2)
    close(w["drag_only"]["base_shear_N"], f_d)
    close(w["inertia_only"]["base_shear_N"], f_i)
    close(w["drag_only"]["overturning_moment_Nm"], m_d)
    close(w["inertia_only"]["overturning_moment_Nm"], m_i)
    close(w["load_dnv_smooth"]["base_shear_N"], peak(f_d, f_i))
    close(w["load_dnv_smooth"]["overturning_moment_Nm"], peak(m_d, m_i))

    s = data["summary"]
    code_rows = [r for r in data["spread"] if not r["sensitivity"]]
    shears = [r["combined"]["base_shear_N"] for r in code_rows]
    close(s["combined_shear_ratio"], max(shears) / min(shears), rel=1e-7)
    assert len(data["spread"]) == 9 and len(code_rows) == 6


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["load_dnv_smooth"]["base_shear_N"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def test_chart_selections_and_solver_overrides():
    data = builder().calculate()
    assert data["worked"]["reynolds"] == pytest.approx(686557, abs=1)
    rows = data["spread"]
    shifted = [r for r in rows if r["period_used_s"] != 12.6]
    assert len({r["period_used_s"] for r in shifted}) == 2
    assert {r["chart_region"] for r in rows} == {"stream_function"}
    assert {r["combined_chart_region"] for r in shifted} == {"stokes_5th"}
    assert {r["combined"]["theory"] for r in rows} == {"airy", "stream_function"}
    assert "stokes_5th" in (REPORT / "index.html").read_text(encoding="utf-8")

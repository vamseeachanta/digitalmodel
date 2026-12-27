# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7124)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_seismic_module_report.py"
REPORT = ROOT / "docs/reports/modules/seismic"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("seismic_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12, abs_=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=abs_)


def assert_oracle(data):
    i, w = data["inputs"], data["worked"]
    s = i["step"]
    assert (s["dt_s"], s["samples"], s["natural_period_s"]) == (0.005, 401, 1.0)
    omega = 2.0 * math.pi
    static = 1.0 / omega ** 2
    theta = 32 * 2.0 * math.atan(omega * (0.005 / 32) / 2.0)
    # Closed form of the average-acceleration recurrence: u_n = -(a/w²)(1 - cos n theta).
    trough = min(math.cos(n * theta) for n in range(401))
    close(w["step_undamped_min_displacement_m"], -static * (1.0 - trough), rel=1e-10)
    close(w["step_undamped_final_displacement_m"], -static * (1.0 - math.cos(400 * theta)), rel=1e-10)
    close(w["step_undamped_sd_m"], static * (1.0 - trough), rel=1e-10)
    close(w["step_undamped_psa_m_s2"], 1.0 - trough, rel=1e-10)
    # Continuous solution: SD = 2 a / w², SA = PSA = 2 a (sampling check, not exact).
    close(w["step_undamped_sd_m"], 2.0 * static, rel=1e-6)
    close(w["step_undamped_sa_m_s2"], 2.0, rel=1e-6)
    z = s["damping_ratio"]
    close(w["step_damped_psa_m_s2"], 1.0 + math.exp(-math.pi * z / math.sqrt(1.0 - z * z)), rel=1e-4)
    close(w["pga_m_s2"], 2.0)
    close(w["arias_intensity_m_s"], math.pi / (2.0 * 9.80665) * 4.0 * 10.0)
    close(w["cav_m_s"], 20.0)
    close(w["d5_95_s"], 9.0)
    close(w["asce7_t0_s"], 0.12)
    close(w["asce7_ts_s"], 0.6)
    for got, want in zip(w["asce7_sa_g"], [0.4, 0.7, 1.0, 1.0, 1.0, 0.6, 0.075, 0.048], strict=True):
        close(got, want)
    for got, want in zip(w["ec8_sa_g"], [0.345, 0.60375, 0.8625, 0.8625, 0.5175, 0.25875, 0.115,
                                         0.8625 * 0.6 * 2.0 / 16.0], strict=True):
        close(got, want)
    close(w["ec8_eta"], 1.0)
    close(w["ec8_10pct_eta"], math.sqrt(10.0 / 15.0))
    close(w["ec8_10pct_sa_g"], 2.5 * 0.3 * 1.15 * math.sqrt(10.0 / 15.0))
    for p in data["ground_sweep"]:
        plateau = 2.5 * 0.3 * p["soil_factor"]
        close(p["se_g"][0], 0.3 * p["soil_factor"])
        close(p["se_g"][1], plateau * min(1.0, p["tc_s"] / 0.5))


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["arias_intensity_m_s"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_sweep_holds_recommended_type_1_ground_c():
    sweep = {(p["spectrum_type"], p["ground_type"]): p for p in builder().calculate()["ground_sweep"]}
    assert len(sweep) == 10
    c = sweep[(1, "C")]
    assert (c["soil_factor"], c["tb_s"], c["tc_s"], c["td_s"]) == (1.15, 0.2, 0.6, 2.0)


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

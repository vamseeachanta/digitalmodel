# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7992)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_installation_pamphlet_module_report.py"
REPORT = ROOT / "docs/reports/modules/installation_pamphlet"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("installation_pamphlet_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_hs(tp, area=10.0, w_kn=500.0):
    """Root of k_q (pi Hs/Tp + 0.5)^2 + k_i 2 pi^2 Hs/Tp^2 = W/1.3 (rho 1025)."""
    k_q, k_i, target = 0.5 * 1025 * 5.0 * area, 1025 * 2.0 * 2.0, w_kn * 1000 / 1.3
    c1, c2 = math.pi / tp, 2 * math.pi**2 / tp**2
    if k_q == 0:
        return max(target / (k_i * c2), 0.0)
    a, b, c = k_q * c1**2, 2 * k_q * c1 * 0.5 + k_i * c2, k_q * 0.25 - target
    return max((-b + math.sqrt(b * b - 4 * a * c)) / (2 * a), 0.0)


def assert_oracle(data):
    i, k = data["inputs"], data["constants"]
    assert (i["Cs"], i["Cd"], i["Ca"], i["bottom_m2"], i["volume_m3"]) == (3.0, 2.0, 1.0, 10.0, 2.0)
    assert i["submerged_weight_kn"] == 500.0
    assert (k["seawater_density_kg_m3"], k["v_lowering_ms"], k["snap_daf"]) == (1025.0, 0.5, 1.3)
    for key, hs in data["envelope"]["hs_by_tp"].items():
        assert hs == pytest.approx(hand_hs(float(key)), abs=0.005 + 1e-9), key
    assert data["envelope"]["hs_by_tp"]["8.0"] == 8.45
    assert data["linear_case"]["hs_by_tp"]["8.0"] == pytest.approx(304.154, abs=0.005)
    for w, env in zip(i["sweep_weight_kn"], data["weight_sweep"], strict=True):
        assert env["hs_by_tp"]["8.0"] == pytest.approx(hand_hs(8.0, w_kn=w), abs=0.005 + 1e-9)
    combined = data["combined_set"]
    assert len(combined) == 1
    for key, hs in combined[0]["combined_hs_by_tp"].items():
        assert hs == round(min(data["envelope"]["hs_by_tp"][key],
                               i["vessel_heavy_lift_hs_m"][key]), 2)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["envelope"]["hs_by_tp"]["8.0"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_refusals_raise():
    refusals = builder().calculate()["refusals"]
    assert refusals and all(r["raised"] in ("ValueError", "TypeError") for r in refusals)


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


def test_summary_distinguishes_displayed_height_from_unrounded_root():
    summary = (REPORT / "index.html").read_text(encoding="utf-8").split('id="s2"')[0]
    force = 25625 * (math.pi * 8.45 / 8 + 0.5)**2 + 4100 * 2 * math.pi**2 * 8.45 / 64
    assert f"{force / 1000:.3f} kN" in summary
    assert "unrounded root" in summary and "384.615 kN" in summary


def test_vessel_inputs_reference_the_combined_limit_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "vessel heavy-lift limits in Table 4" in text
    assert "Table 4. Splash-zone limit" in text


def test_index_points_to_report():
    assert (ROOT / "docs/reports/modules/installation_pamphlet/index.html").is_file()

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
RHO, V_LOW, DAF = 1025.0, 0.5, 1.30


def builder():
    spec = importlib.util.spec_from_file_location("installation_pamphlet_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_hs(tp, w_kn, area=10.0):
    """Positive root of the slack-sling balance for the synthetic structure:
    Cs 5.0, Cd 2.5, Ca 1.0, V 2 m^3, written out independently of the module."""
    k_q = 0.5 * RHO * (5.0 + 2.5) * area
    k_i = RHO * 2.0 * 2.0
    allowed = w_kn * 1000.0 / DAF
    vw, aw = math.pi / tp, 2.0 * math.pi**2 / tp**2
    if k_q == 0.0:
        return allowed / (k_i * aw)
    a, b, c = k_q * vw**2, 2 * k_q * vw * V_LOW + k_i * aw, k_q * V_LOW**2 - allowed
    return (-b + math.sqrt(b * b - 4 * a * c)) / (2 * a)


def assert_oracle(data):
    i = data["inputs"]
    assert data["module_constants"] == {
        "seawater_density_kg_m3": RHO, "lowering_speed_ms": V_LOW, "snap_daf": DAF}
    assert i["structure"]["mass_properties"] == {
        "displaced_volume_m3": 2.0, "submerged_weight_kn": 500.0}
    assert data["worked"]["hs_by_tp"]["8.0"] == round(hand_hs(8.0, 500.0), 2) == 6.69
    for tp in i["tp_grid_s"]:
        assert data["period_sweep"]["hs_by_tp"][f"{tp:.1f}"] == round(hand_hs(tp, 500.0), 2)
    for w, env in zip(i["sweep_weight_kn"], data["weight_sweep"], strict=True):
        assert env["hs_by_tp"]["8.0"] == round(hand_hs(8.0, w), 2)
    assert data["no_bottom_area"]["hs_by_tp"]["8.0"] == round(hand_hs(8.0, 500.0, 0.0), 2)
    assert data["no_bottom_area"]["gov_by_tp"]["8.0"] == "inertia"
    f = data["worked_forces_at_limit"]
    total = f["f_slam_n"] + f["f_drag_n"] + f["f_inertia_n"]
    # The rounded Hs sits within 0.005 m of the root, so the balance holds to about 0.2 %.
    assert total == pytest.approx(500_000.0 / DAF, rel=2e-3)
    assert f["f_slam_n"] > max(f["f_drag_n"], f["f_inertia_n"])
    combined = data["combined_set"][0]
    for key, hs in combined["hs_by_tp"].items():
        assert combined["combined_hs_by_tp"][key] == min(hs, i["vessel_heavy_lift_hs_by_tp"][key])


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["period_sweep"]["hs_by_tp"]["12.0"] += 0.01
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

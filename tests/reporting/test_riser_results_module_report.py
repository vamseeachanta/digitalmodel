# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the riser_results module report (#7991).

Expected values are the hand calculations H1 to H4 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_riser_results_module_report.py"
REPORT = ROOT / "docs/reports/modules/riser_results"
EXACT = {"rel": 1e-12, "abs": 1e-15}


def builder():
    spec = importlib.util.spec_from_file_location("riser_results_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    s, f = data["strength"], data["fatigue"]
    # H1: allowable 450 * 2/3 * 1.2; governing max(static, max); utilisation stress / allowable.
    assert s["allowable_MPa"] == pytest.approx(360.0, **EXACT)
    assert s["von_mises_stress_MPa"] == pytest.approx([120.0, 150.0, 180.0, 0.0], **EXACT)
    assert s["von_mises_utilisation"] == pytest.approx([120 / 360, 150 / 360, 0.5, 0.0], **EXACT)
    assert s["max_utilisation"]["value"] == pytest.approx(0.5, **EXACT)
    assert s["max_utilisation"]["arc_length_m"] == 20
    assert s["max_utilisation"]["location"] == "touchdown"
    # H2: N -> kN, N.m -> kN.m, rad -> deg.
    assert s["effective_tension_kN"] == pytest.approx([3.0, 2.5, 2.0, 0.5], **EXACT)
    assert s["effective_tension_min_kN"][2] == pytest.approx(-0.1, **EXACT)
    assert s["bending_moment_kNm"] == pytest.approx([0.0, 2.0, 4.0, 0.0], **EXACT)
    assert s["top_angle_deg"]["static"] == pytest.approx(10.0, **EXACT)
    assert s["top_angle_deg"]["dynamic_max"] == pytest.approx(20.0, **EXACT)
    assert s["hang_off_tension_kN"]["dynamic_max"] == pytest.approx(3.0, **EXACT)
    # H3: one 40 MPa cycle per 3600 s, 1.5 % of an 8760 h year, FAT80 m = 3, SCF 1.2.
    cycles = 8760 * 3600 / 3600 * 0.015
    damage = cycles * (40 * 1.2) ** 3 / (2e6 * 80**3)
    assert s["touchdown"]["stress_range_MPa"] == pytest.approx(40.0, **EXACT)
    assert len(f["hot_spots"]) == 4
    for hot in f["hot_spots"]:
        assert hot["cycles_per_year"] == pytest.approx(cycles, **EXACT)
        assert hot["damage_per_year"] == pytest.approx(damage, **EXACT)
    assert f["damage_per_year"] == pytest.approx(damage, **EXACT)
    assert f["life_years"] == pytest.approx(1 / damage, **EXACT)
    assert f["sn_curve"]["log_a"] == pytest.approx(math.log10(2e6 * 80**3), **EXACT)
    # H4: last grounded run 30 to 40 m; 10 m is earlier contact.
    assert data["final_touchdown"] == {"arc_length_m": 30, "earlier_contacts_m": [10]}
    # Fixes F1 and F2, and the open finding F3.
    assert "invalid numeric value" in data["refusals"]["integer 10**400 as a contact arc (F1)"]
    assert "boolean" in data["refusals"]["boolean outside diameter in the case row (F2)"]
    assert all(msg != "accepted" for msg in data["refusals"].values())
    assert data["tampered_tension_validation"] == "accepted"
    assert data["export"]["adapter_reads"] == 1
    assert data["export"]["written_matches_built"] is True


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["strength"]["max_utilisation"]["value"] = 0.45
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_results_carry_no_local_path():
    text = (REPORT / "results.json").read_text(encoding="utf-8")
    assert "/tmp" not in text and "/home" not in text and "module-report-" not in text


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)

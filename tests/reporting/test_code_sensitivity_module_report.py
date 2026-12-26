# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7108)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_code_sensitivity_module_report.py"
REPORT = ROOT / "docs/reports/modules/code_sensitivity"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
D20, D10, ABS = ("DNVGL-RU-SHIP Pt.5 Ch.10 (2020)", "DNV Rules for Ships Pt.5 Ch.7 (2010)",
                 "ABS Steel Vessels Under 90 m (2014)")


def builder():
    spec = importlib.util.spec_from_file_location("code_sensitivity_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def factors(bp_t):
    """Hand factors of the three rules as tug.towline states them (Tb in kN for DNV 2020)."""
    tb_kn = bp_t * 9.80665
    k20 = 2.5 if tb_kn <= 200.0 else (2.625 - tb_kn / 1600.0 if tb_kn <= 1000.0 else 2.0)
    k10 = 3.0 if bp_t < 40.0 else (3.64 - 0.8 * bp_t / 50.0 if bp_t <= 90.0 else 2.2)
    return {D20: k20, D10: k10, ABS: 2.0}


def assert_oracle(data):
    i = data["inputs"]
    assert (i["bollard_pull_t"], i["dynamic_factor"], i["selected_mbl_t"]) == (60.0, 1.0, 150.0)
    assert i["chosen_code"] == D20
    rows = {r["code"]: r for r in data["codes"]}
    k = factors(60.0)
    close(k[D20], 2.625 - 588.399 / 1600.0)
    for code, factor in k.items():
        close(rows[code]["class_factor"], factor)
        close(rows[code]["design_load_t"], 60.0)
        close(rows[code]["value"], 60.0 * factor)
    close(rows[D10]["value"], 160.8)
    assert [rows[c]["verdict"] for c in (D20, D10, ABS)] == [True, False, True]  # 150 t line
    close(rows[D10]["ratio_to_chosen"], 160.8 / (60.0 * k[D20]))
    close(rows[ABS]["ratio_to_chosen"], 120.0 / (60.0 * k[D20]))
    assert rows[D20]["main_cause"] is None
    assert rows[D10]["main_cause"] == rows[ABS]["main_cause"] == "class factor on the design load"
    assert data["lowest"] == {"code": ABS, "value": 120.0}
    assert data["highest"]["code"] == D10
    close(data["spread_ratio"], 160.8 / 120.0)
    assert data["most_onerous_code"] == D10
    assert data["verdict_changes"] is True and data["codes_with_another_verdict"] == [D10]
    assert [n["code"] for n in data["not_comparable"]] == ["Lloyd's Register"]
    for p in data["sweep"]:
        hand = {c: p["bollard_pull_t"] * f for c, f in factors(p["bollard_pull_t"]).items()}
        for code, value in hand.items():
            close(p["required_mbl_t"][code], value)
        close(p["spread_ratio"], max(hand.values()) / min(hand.values()))
    assert set(data["wind_boolean_refusals"]) == {"speed_m_s", "period_s", "rho", "area_m2", "cf"}
    for name, message in data["wind_boolean_refusals"].items():
        assert message == f"{name} must be a finite number, not True"
    assert "no spread to show" in data["refusals"]["one_code"]
    assert "unknown code" in data["refusals"]["unknown_code"]
    assert "unknown inputs ['speed_kn']" in data["refusals"]["unknown_input"]


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["codes"][1]["value"] *= 1.001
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


def test_report_describes_required_wall_input_check():
    from digitalmodel.code_sensitivity import REGISTRY

    with pytest.raises(ValueError, match="internal pressure"):
        REGISTRY["required_wall_thickness"].check_inputs(
            {"zone": "pipeline", "internal_pressure_mpa": 1, "external_pressure_mpa": 1}
        )
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<code>required_wall_thickness</code> checks" in page
    assert f"registers {len(REGISTRY)} comparisons" in page


def test_sweep_records_the_tied_minimum():
    sweep = builder().calculate()["sweep"]
    assert [p["bollard_pull_t"] for p in sweep] == [20, 40, 60, 90, 120]
    assert sweep[-1]["lowest"] == {"code": D20, "value": 240.0}
    assert sweep[-1]["required_mbl_t"][ABS] == 240.0


def test_missing_verdict_cannot_be_rendered_as_a_decision():
    report = builder()
    data = report.calculate()
    data["codes"][0]["verdict"] = None
    with pytest.raises(ValueError, match="verdict"):
        report.render(data)

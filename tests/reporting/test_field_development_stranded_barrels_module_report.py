# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the stranded barrels report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_stranded_barrels_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_stranded_barrels"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_stranded_barrels_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    # Field A: OOIP 500, observed 0.25, analog 0.30 to 0.40.
    # Field B: OOIP 200, observed 0.45, analog 0.40 to 0.50, deferred 3.
    s = data["stranded"]
    assert s["per_field"]["A"] == pytest.approx([0.05 * 500, 0.15 * 500], rel=1e-12)  # 25, 75
    assert s["per_field"]["B"] == pytest.approx([0.0, 0.05 * 200], rel=1e-12, abs=1e-12)  # 0, 10
    assert s["stranded_low_mmbbl"] == pytest.approx(25.0, rel=1e-12)
    assert s["stranded_high_mmbbl"] == pytest.approx(85.0, rel=1e-12)
    assert s["deferred_mmbbl"] == 3.0
    assert s["value_low_busd"] == pytest.approx(25.0 * 50.0 / 1e3, rel=1e-12)  # 1.25
    assert s["value_high_busd"] == pytest.approx(85.0 * 80.0 / 1e3, rel=1e-12)  # 6.8
    c = data["resource_check"]
    assert c["share_low"] == pytest.approx(25.0 / 900.0, rel=1e-12)  # 0.027778
    assert c["share_high"] == pytest.approx(85.0 / 400.0, rel=1e-12)  # 0.2125
    assert c["exceeds_resource"] is False
    r = data["refusals"]
    for key in ("f1_value_overflow", "f1_volume_sum_overflow", "f1_share_overflow"):
        assert r[key].startswith("ValueError") and "not finite" in r[key], key
    for key in ("analog_low_above_high", "recovery_above_one", "duplicate_name",
                "price_low_above_high", "no_fields", "resource_low_above_high"):
        assert r[key].startswith("ValueError"), key


def test_report_describes_loader_decimal_syntax(tmp_path):
    from digitalmodel.field_development.stranded_barrels import load_field_recoveries

    path = tmp_path / "fields.yaml"
    field = ("fields:\n  - name: A\n    ooip_mmbbl: {}\n    observed_recovery: 0.25\n"
             "    analog_recovery_low: 0.30\n    analog_recovery_high: 0.40\n")
    for number in ("1_000", "1.0e+3"):
        path.write_text(field.format(number), encoding="utf-8")
        assert load_field_recoveries(path)[0].ooip_mmbbl == 1000
    path.write_text(field.format("1e3"), encoding="utf-8")
    with pytest.raises(TypeError):
        load_field_recoveries(path)

    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "YAML 1.2" not in page
    assert "1_000" in page and "1.0e+3" in page and "rejects 1e3" in page


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_negative_gap_offsetting_fails_oracle():
    data = builder().calculate()
    data["stranded"]["per_field"]["B"][0] = -0.05 * 200  # gap allowed to go negative
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_unfixed_overflow_fails_oracle():
    data = builder().calculate()
    data["refusals"]["f1_value_overflow"] = "accepted"  # the unfixed module returned inf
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

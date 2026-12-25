# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7105)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_floating_wind_module_report.py"
REPORT = ROOT / "docs/reports/modules/floating_wind"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("floating_wind_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_lcoe(d, i=0.02, n=20):
    """Synthetic 100 MW project by closed-form annuities (the engine sums year by year)."""
    kw = 100_000.0
    aep = 100.0 * 8760.0 * 0.4
    energy = aep * (1 - (1 + d) ** -n) / d
    capex = 4000.0 * kw
    opex = 100.0 * kw * (1 - ((1 + i) / (1 + d)) ** n) / (d - i)
    decom = 200.0 * kw * (1 + d) ** -n
    return {"aep_mwh": aep, "energy_discounted_mwh": energy, "capex_usd": capex,
            "opex_discounted_usd": opex, "decomex_discounted_usd": decom,
            "totex_discounted_usd": capex + opex + decom,
            "lcoe_usd_per_mwh": (capex + opex + decom) / energy}


def assert_result(result, expected):
    for key, value in expected.items():
        assert result[key] == pytest.approx(value, rel=1e-12), key
    split = result["capex_per_mwh"] + result["opex_per_mwh"] + result["decomex_per_mwh"]
    assert split == pytest.approx(result["lcoe_usd_per_mwh"], rel=1e-12)


def assert_oracle(data):
    w = data["worked"]
    assert w["capex_per_kw"] == 4000.0
    assert_result(w["result"], hand_lcoe(0.05))
    assert w["opex_year_20_usd"] == pytest.approx(100.0 * 100_000.0 * 1.02**19, rel=1e-12)
    for d, row in zip(data["inputs"]["discount_sweep"], data["discount_sweep"], strict=True):
        assert_result(row, hand_lcoe(d))
    # regression value of the packaged base case, which the module ties to its public source
    assert data["base_case"]["result"]["lcoe_usd_per_mwh"] == pytest.approx(184.0, abs=0.01)
    assert data["f1_boolean_life"].startswith("ValidationError")


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["result"]["opex_discounted_usd"] *= 1.001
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

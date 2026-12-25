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


def hand_lcoe(d, i=0.02, n=20, cf=0.4, capex_kw=4000.0, opex_kw=100.0, mw=100.0):
    """Synthetic project by closed-form annuities (the engine sums year by year)."""
    kw = mw * 1000.0
    aep = mw * 8760.0 * cf
    energy = aep * (1 - (1 + d) ** -n) / d
    capex = capex_kw * kw
    opex = opex_kw * kw * (1 - ((1 + i) / (1 + d)) ** n) / (d - i)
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
    assert_revision_b(data)


def assert_revision_b(data):
    """Revision B: reliability (H8) and scaling (H9) drivers on the synthetic project."""
    rel = data["reliability"]
    # H8: r = 0.5, phi = 0.93, lambda = 0.033: OPEX x (1 - 0.93 x 0.5), CF x (1 + lambda r / (1 - lambda)).
    opex = 100.0 * (1 - 0.93 * 0.5)
    cf = 0.4 * (1 + 0.033 * 0.5 / (1 - 0.033))
    assert rel["opex_per_kw_year"] == pytest.approx(53.5, rel=1e-12)
    assert rel["capacity_factor"] == pytest.approx(cf, rel=1e-12)
    assert_result(rel["result"], hand_lcoe(0.05, cf=cf, opex_kw=opex))
    # H9: reference 10 MW, 100 MW farm; target 20 MW x 10 (unit and farm ratios 0.5).
    # substructure 1000 x (0.5 + 0.5 x 0.5) = 750; installation 500 x (0.4 + 0.6 x 0.5) = 350;
    # OPEX 100 x (0.6 + 0.4 x 0.5) = 80; CAPEX 4000 - 250 - 150 = 3600 $/kW.
    sc = data["scaling"]
    assert sc["capex_per_kw"] == pytest.approx(3600.0, rel=1e-12)
    assert sc["opex_per_kw_year"] == pytest.approx(80.0, rel=1e-12)
    assert_result(sc["result"], hand_lcoe(0.05, capex_kw=3600.0, opex_kw=80.0, mw=200.0))
    assert sc["identity_lcoe"] == pytest.approx(hand_lcoe(0.05)["lcoe_usd_per_mwh"], rel=1e-12)
    # Regression values of the packaged calibration; the module ties them to its public source.
    deck = data["packaged_calibration"]
    assert deck["scale_20mw_x33"] == pytest.approx(161.9, abs=0.05)
    assert deck["scale_20mw_x25"] == pytest.approx(171.0, abs=0.05)
    for key, value in (("reliability_25", 173.0), ("reliability_50", 162.0), ("reliability_100", 139.0)):
        assert deck[key] == pytest.approx(value, rel=5e-3), key
    assert data["f6_boolean_count"].startswith("ValidationError")
    assert data["f7_boolean_reduction"].startswith("ValidationError")


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["result"]["opex_discounted_usd"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_revision_b_value_fails_oracle():
    data = builder().calculate()
    data["scaling"]["result"]["opex_discounted_usd"] *= 1.001
    with pytest.raises(AssertionError):
        assert_revision_b(data)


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
